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

(defun fetch-id (response-body)
  (let* ((key "\"id\":")
         (start (+ (search key response-body) (length key))))
    (parse-integer response-body :start start :junk-allowed t)))

(deftest test-end-to-end-small-resource ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED — PostgreSQL not reachable")
      (progn
        (ensure-server)
        (multiple-value-bind (status body)
            (post-string "{\"resourceType\":\"Patient\",\"id\":\"p1\",\"active\":true,\"score\":0.30}")
          (is (= 201 status))
          (is (search "\"resourceType\":\"Patient\"" body))
          (let ((id (fetch-id body)))
            (postmodern:with-connection fhirabend:*db-spec*
              ;; stored value = jsonb_in of the same doc + the overlay meta stamp
              (is (postmodern:query
                   (format nil
                           "SELECT j = jsonb_set(
                              '{\"resourceType\":\"Patient\",\"id\":\"p1\",\"active\":true,\"score\":0.30}'::jsonb,
                              '{meta}', '{\"source\":\"fhirabend\"}'::jsonb, true)
                            FROM ~a WHERE id = $1" fhirabend:*table*)
                   id :single))))))))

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
         (is (= (count-substring "201 Created" body)
                (postmodern:with-connection fhirabend:*db-spec*
                  (postmodern:query
                   "SELECT jsonb_array_length($1::jsonb->'entry')"
                   (uiop:read-file-string bundle) :single))))
         (let ((id (parse-integer body
                                  :start (+ (search "\"id\":\"" body) 6)
                                  :junk-allowed t)))
           (postmodern:with-connection fhirabend:*db-spec*
             ;; entry count preserved through the whole pipeline
             (is (equal
                  (postmodern:query
                   (format nil "SELECT jsonb_array_length(j->'entry')
                                FROM ~a WHERE id = $1" fhirabend:*table*)
                   id :single)
                  (postmodern:query
                   "SELECT jsonb_array_length($1::jsonb->'entry')"
                   (uiop:read-file-string bundle) :single))))))))))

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
        ;; GET -> 405
        (let ((out (with-output-to-string (s)
                     (uiop:run-program
                      (list "curl" "-s" "-o" "/dev/null" "-w" "%{http_code}"
                            (format nil "http://127.0.0.1:~d/fhir"
                                    *test-port*))
                      :output s))))
          (is (equal "405" out))))))
