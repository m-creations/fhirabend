;;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:fhirabend/test)

(in-suite fhirabend-tests)

(defparameter *test-port* 18888)

(defvar *server-thread* nil)

(defun db-available-p ()
  (handler-case
      (postmodern:with-connection fhirabend:*db-spec*
        (postmodern:query "SELECT 1" :single)
        t)
    (error () nil)))

(defun ensure-server ()
  (unless *server-thread*
    (setf *server-thread* (fhirabend:start :port *test-port*))
    (sleep 0.2))
  *server-thread*)

(defun curl-post (body-file)
  (let ((out (with-output-to-string (s)
               (uiop:run-program
                (list "curl" "-s" "-w" "\\n%{http_code}"
                      "-X" "POST" "--data-binary"
                      (format nil "@~a" (namestring body-file))
                      (format nil "http://127.0.0.1:~d/fhir" *test-port*))
                :output s))))
    (let ((nl (position #\Newline out :from-end t)))
      (values (parse-integer out :start (1+ nl))
              (subseq out 0 nl)))))

(defun post-string (text)
  (uiop:with-temporary-file (:pathname p :stream s :direction :output)
    (write-string text s)
    (close s)
    (curl-post p)))

(defun count-substring (needle haystack)
  (loop with n = 0 with start = 0
        for pos = (search needle haystack :start2 start)
        while pos
        do (incf n) (setf start (1+ pos))
        finally (return n)))

(defun fetch-json-string (key response-body)
  (let* ((marker (format nil "\"~a\":\"" key))
         (start (search marker response-body)))
    (when start
      (let ((vstart (+ start (length marker))))
        (subseq response-body vstart
                (position #\" response-body :start vstart))))))

(defun response-locations (response-body)
  (loop with results = '() with start = 0
        for pos = (search "\"location\":\"" response-body :start2 start)
        while pos
        do (let* ((vstart (+ pos (length "\"location\":\"")))
                  (vend (position #\" response-body :start vstart)))
             (push (subseq response-body vstart vend) results)
             (setf start vend))
        finally (return (nreverse results))))

(defun location-row-exists-p (location)
  (let* ((slash (position #\/ location))
         (rtype (subseq location 0 slash))
         (id (subseq location (1+ slash))))
    (postmodern:with-connection fhirabend:*db-spec*
      (postmodern:query
       (format nil "SELECT count(*) FROM r4.\"~a\" WHERE id = $1"
               (string-downcase rtype))
       id :single))))

(deftest test-end-to-end-small-resource ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED — PostgreSQL not reachable")
      (progn
        (ensure-server)
        (multiple-value-bind (status body)
            (post-string "{\"resourceType\":\"Patient\",\"id\":\"p1\",\"active\":true,\"score\":0.30}")
          (is (= 201 status))
          (is (search "\"resourceType\":\"Patient\"" body))
          (let ((id (fetch-json-string "id" body)))
            (is (= 36 (length id)))    ; server-assigned v4 uuid
            (postmodern:with-connection fhirabend:*db-spec*
              ;; stored value = jsonb_in of the doc with the server id, plus the
              ;; overlay meta stamp
              (is (postmodern:query
                   "SELECT j = jsonb_set(jsonb_set(
                      '{\"resourceType\":\"Patient\",\"id\":\"p1\",\"active\":true,\"score\":0.30}'::jsonb,
                      '{id}', to_jsonb($1::text)),
                      '{meta}', '{\"source\":\"fhirabend\"}'::jsonb, true)
                    FROM r4.patient WHERE id = $1::uuid"
                   id :single)))
            ;; the client-supplied id never lands anywhere
            (is (zerop (postmodern:with-connection fhirabend:*db-spec*
                         (postmodern:query
                          "SELECT count(*) FROM r4.patient WHERE j->>'id' = 'p1'"
                          :single)))))))))

(deftest test-end-to-end-bundle-split ()
  ;; two-entry transaction bundle with an urn:uuid cross-reference:
  ;; reference rewritten to the server-assigned Patient id
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED — PostgreSQL not reachable")
      (progn
        (ensure-server)
        (multiple-value-bind (status body)
            (post-string
             "{\"resourceType\":\"Bundle\",\"type\":\"transaction\",\"entry\":[
                {\"fullUrl\":\"urn:uuid:11111111-1111-1111-1111-111111111111\",
                 \"resource\":{\"resourceType\":\"Patient\",\"name\":[{\"family\":\"Doe\"}]},
                 \"request\":{\"method\":\"POST\",\"url\":\"Patient\"}},
                {\"fullUrl\":\"urn:uuid:22222222-2222-2222-2222-222222222222\",
                 \"resource\":{\"resourceType\":\"Observation\",\"status\":\"final\",
                               \"subject\":{\"reference\":\"urn:uuid:11111111-1111-1111-1111-111111111111\"}},
                 \"request\":{\"method\":\"POST\",\"url\":\"Observation\"}}]}")
          (is (= 200 status))
          (is (search "\"type\":\"transaction-response\"" body))
          (is (= 2 (count-substring "201 Created" body)))
          (let ((locations (response-locations body)))
            (is (= 2 (length locations)))
            (is (eql 0 (search "Patient/" (first locations))))
            (is (eql 0 (search "Observation/" (second locations))))
            (dolist (location locations)
              (is (= 1 (location-row-exists-p location))))
            ;; the observation's subject now references the minted Patient id
            (let ((obs-id (subseq (second locations)
                                  (1+ (position #\/ (second locations))))))
              (is (equal (first locations)
                         (postmodern:with-connection fhirabend:*db-spec*
                           (postmodern:query
                            "SELECT j->'subject'->>'reference'
                             FROM r4.observation WHERE id = $1::uuid"
                            obs-id :single))))))))))

(deftest test-end-to-end-synthea-bundle ()
  (let ((bundle (first (directory
                        (merge-pathnames "*.json"
                                         (or (uiop:getenvp "FHIRABEND_SYNTHEA_DIR")
                                             "/nonexistent/"))))))
    (cond
      ((not (db-available-p))
       (warn "fhirabend end-to-end tests SKIPPED — PostgreSQL not reachable"))
      ((null bundle)
       (warn "Synthea corpus not present — bundle test skipped"))
      (t
       (ensure-server)
       (multiple-value-bind (status body) (curl-post bundle)
         ;; 200 OK + transaction-response bundle, one 201 entry per input
         (is (= 200 status))
         (is (search "\"type\":\"transaction-response\"" body))
         (let ((entry-count
                 (postmodern:with-connection fhirabend:*db-spec*
                   (postmodern:query
                    "SELECT jsonb_array_length($1::jsonb->'entry')"
                    (uiop:read-file-string bundle) :single)))
               (locations (response-locations body)))
           (is (= (count-substring "201 Created" body) entry-count))
           (is (= (length locations) entry-count))
           ;; spot-check: first and last entry landed in their tables
           (is (= 1 (location-row-exists-p (first locations))))
           (is (= 1 (location-row-exists-p
                     (first (last locations)))))))))))

(deftest test-end-to-end-errors ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED — PostgreSQL not reachable")
      (progn
        (ensure-server)
        ;; malformed JSON -> 400
        (multiple-value-bind (status body) (post-string "{not json")
          (declare (ignore body))
          (is (= 400 status)))
        ;; valid JSON, not FHIR -> 400
        (multiple-value-bind (status body) (post-string "{\"a\":1}")
          (is (= 400 status))
          (is (search "resourceType" body)))
        ;; unknown resource type -> 400 (registry gate)
        (multiple-value-bind (status body)
            (post-string "{\"resourceType\":\"NotAThing\",\"x\":1}")
          (is (= 400 status))
          (is (search "unknown FHIR R4 resource type" body)))
        ;; GET -> 405
        (let ((out (with-output-to-string (s)
                     (uiop:run-program
                      (list "curl" "-s" "-o" "/dev/null" "-w" "%{http_code}"
                            (format nil "http://127.0.0.1:~d/fhir"
                                    *test-port*))
                      :output s))))
          (is (equal "405" out))))))
