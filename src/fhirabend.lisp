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

(defparameter *r4-types*
  (let ((table (make-hash-table :test #'equal)))
    (with-open-file (s (asdf:system-relative-pathname
                        "fhirabend" "db/r4-resource-types.txt"))
      (loop for line = (read-line s nil)
            while line
            do (let ((type (string-trim '(#\Space #\Newline #\Return)
                                        line)))
                 (unless (zerop (length type))
                   (setf (gethash type table)
                         (string-downcase type))))))
    table))

(defun %r4-table (resource-type)
  (or (gethash resource-type *r4-types*)
      (error "unknown FHIR R4 resource type: ~a" resource-type)))

(defvar *uuid-lock* (sb-thread:make-mutex :name "fhirabend-uuid"))

(defun %v4-uuid ()
  ;; global lock: the uuid random state is shared between threads
  (sb-thread:with-mutex (*uuid-lock*)
    (format nil "~(~a~)" (uuid:make-v4-uuid))))

(defun %string-member (node key)
  (let ((v (and node (eq :object (jaysimd:json-type node))
                (jaysimd:json-get node key))))
    (and v (eq :string (jaysimd:json-type v)) (jaysimd:json-value v))))

(defun %resource-type (node)
  (%string-member node "resourceType"))

(defun %rewrite-references (node idmap)
  (case (jaysimd:json-type node)
    (:object
     (let ((members '()))
       (jaysimd:map-json-object
        (lambda (key value) (push (cons key value) members))
        node)
       (dolist (member (nreverse members))
         (destructuring-bind (key . value) member
           (if (and (equal key "reference")
                    (eq :string (jaysimd:json-type value)))
               (let ((new (gethash (jaysimd:json-value value) idmap)))
                 (when new
                   (jaysimd:json-set node "reference" new)))
               (%rewrite-references value idmap))))))
    (:array
     (jaysimd:map-json-array
      (lambda (element) (%rewrite-references element idmap))
      node))))

(defun %ingest-bundle (root)
  (let ((entries (jaysimd:json-get root "entry"))
        (idmap (make-hash-table :test #'equal))
        (planned '()))
    (unless (and entries (eq :array (jaysimd:json-type entries)))
      (error "Bundle without entry array"))
    ;; pass 1 — mint server ids, record fullUrl/Type-id mappings
    (jaysimd:map-json-array
     (lambda (entry)
       (let* ((resource (and (eq :object (jaysimd:json-type entry))
                             (jaysimd:json-get entry "resource")))
              (rtype (%resource-type resource))
              (request (and (eq :object (jaysimd:json-type entry))
                            (jaysimd:json-get entry "request")))
              (method (or (%string-member request "method") "POST"))
              (full-url (%string-member entry "fullUrl")))
         (unless rtype
           (error "bundle entry without resource.resourceType"))
         (unless (equal "POST" method)
           (error "bundle entry method ~a not supported yet ~
                   (only POST)" method))
         (let* ((table (%r4-table rtype))
                (id (%v4-uuid))
                (location (concatenate 'string rtype "/" id))
                (old-id (%string-member resource "id")))
           (when full-url
             (setf (gethash full-url idmap) location))
           (when old-id
             (setf (gethash (concatenate 'string rtype "/" old-id)
                            idmap)
                   location))
           (jaysimd:json-set resource "id" id)
           (push (list table id resource location) planned))))
     entries)
    (setf planned (nreverse planned))
    ;; pass 2 — rewrite bundle-local references
    (dolist (p planned)
      (%rewrite-references (third p) idmap))
    ;; store — the whole bundle in one transaction (atomicity)
    (postmodern:with-connection *db-spec*
      (postmodern:with-transaction ()
        (dolist (p planned)
          (destructuring-bind (table id resource location) p
            (declare (ignore location))
            (postmodern:query
             (format nil "INSERT INTO r4.\"~a\" (id, j) ~
                          VALUES ($1, binary_jsonb($2))" table)
             id (jaysimd:serialize-jsonb-node resource))))))
    (mapcar #'fourth planned)))

(defun %ingest-resource (doc root rtype)
  (let ((table (%r4-table rtype))
        (id (%v4-uuid)))
    (jaysimd:json-set root "id" id)
    ;; stamp ingestion metadata through the overlay, without
    ;; materialising the document
    (jaysimd:json-set root "meta"
                      (let ((meta (make-hash-table :test #'equal)))
                        (setf (gethash "source" meta) "fhirabend")
                        meta))
    (postmodern:with-connection *db-spec*
      (postmodern:query
       (format nil "INSERT INTO r4.\"~a\" (id, j) ~
                    VALUES ($1, binary_jsonb($2))" table)
       id (jaysimd:serialize-jsonb doc)))
    id))

(defun ingest (body-string)
  (let* ((doc (jaysimd:parse-document body-string))
         (root (jaysimd:document-root doc))
         (rtype (%resource-type root)))
    (unless rtype
      (error "not a FHIR resource: no resourceType member"))
    (if (equal "Bundle" rtype)
        (values :bundle (%ingest-bundle root))
        (values :resource rtype (%ingest-resource doc root rtype)))))

(defun %json-escape (string)
  (with-output-to-string (s)
    (loop for ch across string
          do (case ch
               (#\" (write-string "\\\"" s))
               (#\\ (write-string "\\\\" s))
               (t (if (< (char-code ch) #x20)
                      (format s "\\u~4,'0x" (char-code ch))
                      (write-char ch s)))))))

(defun %transaction-response (locations)
  (with-output-to-string (s)
    (format s "{\"resourceType\":\"Bundle\",\"id\":\"~a\",~
               \"type\":\"transaction-response\",\"entry\":["
            (%v4-uuid))
    (loop for location in locations
          for i from 0
          do (when (plusp i) (write-char #\, s))
             (format s "{\"response\":{\"status\":\"201 Created\",~
                        \"location\":\"~a\"}}" location))
    (write-string "]}" s)))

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
                 ((eq (first value) :bundle)
                  ;; FHIR transaction: 200 OK with a transaction-response bundle;
                  ;; all entries are stored in one transaction
                  (hclo:complete-response
                   pending 200 "OK"
                   :headers '(("Content-Type" . "application/fhir+json"))
                   :body (%transaction-response (second value))))
                 (t
                  (destructuring-bind (kind resource-type id) value
                    (declare (ignore kind))
                    (hclo:complete-response
                     pending 201 "Created"
                     :headers '(("Content-Type" . "application/json"))
                     :body (format nil
                                   "{\"id\":\"~a\",\"resourceType\":\"~a\"}"
                                   id (%json-escape resource-type)))))))))))))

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
