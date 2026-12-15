;;; SPDX-FileCopyrightText: © 2024 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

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

(defun profile-available-p (url)
  (ensure-server)
  (let ((fhirabend::*tenant* (fhirabend::%effective-tenant)))
    (and fhirabend::*tenant*
         (fhirabend::%schematicl-profile url)
         t)))

(defmacro requiring-profiles (urls &body body)
  `(let ((missing (remove-if #'profile-available-p ,urls)))
     (if missing
         (warn "fhirabend profile tests SKIPPED - the endpoint does not ~
                serve ~{~a~^, ~}" missing)
         (progn ,@body))))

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
  (let* ((marker (format nil "\"~a\":" key))
         (start (search marker response-body)))
    (when start
      (let ((vstart (position #\" response-body
                              :start (+ start (length marker)))))
        (when vstart
          (subseq response-body (1+ vstart)
                  (position #\" response-body :start (1+ vstart))))))))

(defun blank-json-string (key text)
  (let ((marker (format nil "\"~a\":" key)))
    (with-output-to-string (s)
      (loop with start = 0
            for pos = (search marker text :start2 start)
            while pos
            do (let* ((vstart (position #\" text
                                        :start (+ pos (length marker))))
                      (vend (position #\" text :start (1+ vstart))))
                 (write-string text s :start start :end (1+ vstart))
                 (setf start vend))
            finally (write-string text s :start start)))))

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

(defun patients-named (family)
  (postmodern:with-connection fhirabend:*db-spec*
    (postmodern:query
     "SELECT count(*) FROM r4.patient
      WHERE j->'name'->0->>'family' = $1"
     family :single)))
(defun create-patient (&optional (family "Roe"))
  (multiple-value-bind (status body)
      (post-string (format nil "{\"resourceType\":\"Patient\",\"name\":[{\"family\":\"~a\"}]}"
                           family))
    (assert (= 201 status))
    (fetch-json-string "id" body)))

(defun put-bundle (rtype id resource-json &optional if-match)
  (post-string
   (format nil
           "{\"resourceType\":\"Bundle\",\"type\":\"transaction\",\"entry\":[
              {\"resource\":~a,
               \"request\":{\"method\":\"PUT\",\"url\":\"~a/~a\"~@[,\"ifMatch\":\"W/\\\"~d\\\"\"~]}}]}"
           resource-json rtype id if-match)))
(defun curl-rest (method path &optional body headers)
  (let ((out (with-output-to-string (s)
               (uiop:run-program
                (append (list "curl" "-s" "-D" "-" "-X" method)
                        (loop for h in headers append (list "-H" h))
                        (when body (list "--data-binary" body))
                        (list (format nil "http://127.0.0.1:~d~a"
                                      *test-port* path)))
                :output s))))
    ;; headers block ends at the blank line
    (let* ((sep (search (format nil "~c~c~c~c" #\Return #\Newline
                                #\Return #\Newline)
                        out))
           (headers (subseq out 0 sep))
           (body (subseq out (+ sep 4)))
           (status (parse-integer headers
                                  :start (1+ (position #\Space headers))
                                  :junk-allowed t)))
      (values status body headers))))
(defun fetch-total (body)
  (let ((pos (search "\"total\":" body)))
    (parse-integer body :start (+ pos 8) :junk-allowed t)))

(defun url-encode (string)
  (with-output-to-string (s)
    (loop for ch across string
          do (if (or (alphanumericp ch) (find ch "-_.~"))
                 (write-char ch s)
                 (format s "%~2,'0X" (char-code ch))))))
