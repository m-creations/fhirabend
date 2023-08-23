;;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:fhirabend)

(defparameter *http-port* 8888)

(defparameter *db-spec*
  (list "fj"                              ; database
        (or (uiop:getenv "USER") "darabi") ; user
        nil                               ; password
        (or (uiop:getenv "PGHOST")
            "/tmp/pgrun")
        :port (or (and (uiop:getenv "PGPORT")
                       (parse-integer (uiop:getenv "PGPORT")))
                  5444)))

(defparameter *table* "fhir_resources")

(defparameter *migrations-dir*
  (asdf:system-relative-pathname "fhirabend" "db/migrations/"))

(defun migrate ()
  (destructuring-bind (database user password host &key (port 5432))
      *db-spec*
    (let* ((provider (migratum.provider.local-path:make-provider
                      (list *migrations-dir*)))
           (driver (migratum.driver.postmodern-postgresql:make-driver
                    provider
                    (list :database database :user-name user
                          :password password :host host :port port))))
      (migratum:driver-init driver)
      (unwind-protect
           (migratum:apply-pending driver)
        (migratum:driver-shutdown driver)))))

(defun ingest (body-string)
  (let* ((doc (jaysimd:parse-document body-string))
         (root (jaysimd:document-root doc))
         (resource-type
           (let ((node (and (eq :object (jaysimd:json-type root))
                            (jaysimd:json-get root "resourceType"))))
             (and node (eq :string (jaysimd:json-type node))
                  (jaysimd:json-value node)))))
    (unless resource-type
      (error "not a FHIR resource: no resourceType member"))
    ;; stamp ingestion metadata through the overlay, without
    ;; materialising the document
    (jaysimd:json-set root "meta"
                      (let ((meta (make-hash-table :test #'equal)))
                        (setf (gethash "source" meta) "fhirabend")
                        meta))
    (let ((datum (jaysimd:serialize-jsonb doc))
          (entries (let ((node (jaysimd:json-get root "entry")))
                     (if (and node (eq :array (jaysimd:json-type node)))
                         (jaysimd:json-count node)
                         0))))
      (postmodern:with-connection *db-spec*
        (values
         (postmodern:query
          (format nil "INSERT INTO ~a (j) VALUES (binary_jsonb($1)) ~
                       RETURNING id" *table*)
          datum :single)
         resource-type
         entries)))))

(defun %json-escape (string)
  (with-output-to-string (s)
    (loop for ch across string
          do (case ch
               (#\" (write-string "\\\"" s))
               (#\\ (write-string "\\\\" s))
               (t (if (< (char-code ch) #x20)
                      (format s "\\u~4,'0x" (char-code ch))
                      (write-char ch s)))))))

(defun fhir-handler (pool)
  (lambda (req)
    (if (not (equal "POST" (hclo:request-method req)))
        (hclo:respond req 405 "Method Not Allowed"
                      :headers '(("Content-Type" . "application/json"))
                      :body "{\"error\":\"POST a FHIR resource\"}")
        (let ((body (hclo:request-body req)))
          (hclo:defer-async
           pool req
           (lambda ()
             ;; worker thread: the whole pipeline
             (handler-case (multiple-value-list (ingest body))
               (jaysimd:json-parse-error (c)
                 (list :client-error (princ-to-string c)))
               (error (c)
                 (list :client-error (princ-to-string c)))))
           (lambda (pending result)
             (destructuring-bind (status . value) result
               (cond
                 ((not (eq status :ok))
                  (hclo:complete-response
                   pending 500 "Internal Server Error"
                   :headers '(("Content-Type" . "application/json"))
                   :body (format nil "{\"error\":~s}"
                                 (%json-escape (princ-to-string value)))))
                 ((eq (first value) :client-error)
                  (hclo:complete-response
                   pending 400 "Bad Request"
                   :headers '(("Content-Type" . "application/json"))
                   :body (format nil "{\"error\":\"~a\"}"
                                 (%json-escape (second value)))))
                 (t
                  (destructuring-bind (id resource-type entries) value
                    (if (equal "Bundle" resource-type)
                        ;; FHIR transaction: 200 OK with a transaction-response bundle;
                        ;; all entries are stored in one transaction
                        (hclo:complete-response
                         pending 200 "OK"
                         :headers '(("Content-Type" . "application/fhir+json"))
                         :body (%transaction-response id entries))
                        (hclo:complete-response
                         pending 201 "Created"
                         :headers '(("Content-Type" . "application/json"))
                         :body (format nil
                                       "{\"id\":~d,\"resourceType\":\"~a\"}"
                                       id (%json-escape resource-type))))))))))))))

(defun %transaction-response (id entries)
  (with-output-to-string (s)
    (format s "{\"resourceType\":\"Bundle\",\"id\":\"~d\",~
               \"type\":\"transaction-response\",\"entry\":[" id)
    (dotimes (i entries)
      (when (plusp i) (write-char #\, s))
      (write-string "{\"response\":{\"status\":\"201 Created\"}}" s))
    (write-string "]}" s)))

(defparameter *capability-statement*
  "{\"resourceType\":\"CapabilityStatement\",\"status\":\"active\",\"date\":\"2026-07-24\",\"kind\":\"instance\",\"software\":{\"name\":\"FHIRAbend\"},\"fhirVersion\":\"4.0.1\",\"format\":[\"application/fhir+json\"],\"rest\":[{\"mode\":\"server\",\"interaction\":[{\"code\":\"transaction\"}]}]}")

(defun metadata-handler (req)
  (if (equal "GET" (hclo:request-method req))
      (hclo:respond req 200 "OK"
                    :headers '(("Content-Type" . "application/fhir+json"))
                    :body *capability-statement*)
      (hclo:respond req 405 "Method Not Allowed" :body "")))

(defun start (&key (port *http-port*) (workers 4))
  (migrate)
  (let* ((server (hclo:make-server))
         (host (hclo:add-host server "default" port))
         (pool (hclo:start-async-worker-pool server workers)))
    (hclo:register-handler host "/fhir/metadata" #'metadata-handler)
    (hclo:register-handler host "/fhir" (fhir-handler pool))
    (unless (zerop (hclo:listen-on server "127.0.0.1" port))
      (error "could not listen on port ~d" port))
    (format t "~&FHIRAbend listening on http://127.0.0.1:~d/fhir~%" port)
    (sb-thread:make-thread (lambda () (hclo:run server))
                           :name "fhirabend-evloop")))

(defun main ()
  (sb-thread:join-thread (start)))
