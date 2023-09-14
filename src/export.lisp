;;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:fhirabend)

(defvar *export-spool-dir* nil)

(defparameter *patient-compartment*
  (let ((table (make-hash-table :test #'equal)))
    (with-open-file (s (asdf:system-relative-pathname
                        "fhirabend" "db/r4-patient-compartment.txt"))
      (loop for line = (read-line s nil)
            while line
            do (destructuring-bind (rtype params)
                   (%split-string (string-right-trim '(#\Return) line)
                                  #\|)
                 (setf (gethash rtype table)
                       (%split-string params #\;)))))
    table))

(defvar *export-jobs* (make-hash-table :test #'equal))
(defvar *export-jobs-lock* (sb-thread:make-mutex :name "export-jobs"))

(defun %job (job-id)
  (sb-thread:with-mutex (*export-jobs-lock*)
    (gethash job-id *export-jobs*)))

(defun %job-update (job-id &rest updates)
  (sb-thread:with-mutex (*export-jobs-lock*)
    (let ((job (gethash job-id *export-jobs*)))
      (when job
        (loop for (k v) on updates by #'cddr
              do (setf (getf job k) v))
        (setf (gethash job-id *export-jobs*) job)))))

(defun %iso-now ()
  (multiple-value-bind (sec min hour day month year)
      (decode-universal-time (get-universal-time) 0)
    (format nil "~4,'0d-~2,'0d-~2,'0dT~2,'0d:~2,'0d:~2,'0dZ"
            year month day hour min sec)))

(defun %valid-since-p (value)
  (and (plusp (length value))
       (every (lambda (ch)
                (or (digit-char-p ch)
                    (member ch '(#\- #\: #\T #\Z #\+ #\.))))
              value)))

;;; Job execution.

(defun %compartment-where (rtype)
  (let ((params (gethash rtype *patient-compartment*))
        (frags '()))
    (dolist (code params)
      (let ((entry (%search-param rtype code)))
        (when (and entry (eq (first entry) :reference))
          (dolist (path (second entry))
            (push
             (if (%single-segment-p path)
                 (format nil "j->'~a'->>'reference' LIKE 'Patient/%'"
                         path)
                 (format nil "jsonb_path_exists(j, '$.~a.reference ? (@ starts with \"Patient/\")'::jsonpath)"
                         path))
             frags)))))
    (when frags
      (format nil "(~{~a~^ OR ~})" frags))))

(defun %export-types (kind type-filter)
  (let ((types '()))
    (flet ((want (rtype)
             (or (null type-filter)
                 (member rtype type-filter :test #'equal))))
      (ecase kind
        (:system
         (loop for rtype being the hash-keys of *r4-types*
               when (want rtype)
                 do (push (cons rtype nil) types)))
        (:patient
         (when (want "Patient")
           (push (cons "Patient" nil) types))
         (loop for rtype being the hash-keys of *patient-compartment*
               do (when (and (want rtype)
                             (not (equal rtype "Patient"))
                             (gethash rtype *r4-types*))
                    (let ((where (%compartment-where rtype)))
                      (when where
                        (push (cons rtype where) types))))))))
    (sort types #'string< :key #'car)))

(defun %export-run-job (job-id types since)
  (let ((dir (merge-pathnames (format nil "~a/" job-id)
                              *export-spool-dir*))
        (outputs '())
        (done 0))
    (ensure-directories-exist dir)
    (handler-case
        (postmodern:with-connection *db-spec*
          (dolist (entry types)
            (when (eq (getf (%job job-id) :status) :cancelled)
              (return))
            (destructuring-bind (rtype . where) entry
              (let* ((conditions
                       (append (when since
                                 (list (format nil "received >= '~a'"
                                               since)))
                               (when where (list where))))
                     ;; CSV mode with unreachable quote and delimiter bytes emits the rows
                     ;; verbatim; text format would double every backslash
                     (sql (format nil "COPY (SELECT j::text FROM r4.\"~a\" ~@[WHERE ~{~a~^ AND ~}~]) TO STDOUT WITH (FORMAT csv, QUOTE E'\\x01', DELIMITER E'\\x02')"
                                  (gethash rtype *r4-types*)
                                  conditions))
                     (file (merge-pathnames
                            (format nil "~a.ndjson" rtype) dir))
                     (count 0))
                (with-open-file (out file :direction :output
                                          :if-exists :supersede
                                          :external-format :utf-8)
                  (setf count
                        (cl-postgres:exec-copy-out
                         postmodern:*database* sql
                         (lambda (line) (write-line line out)))))
                (if (plusp count)
                    (push (list rtype count) outputs)
                    (delete-file file))
                (incf done)
                (%job-update job-id :types-done done))))
          (unless (eq (getf (%job job-id) :status) :cancelled)
            (%job-update job-id
                         :status :complete
                         :outputs (nreverse outputs))))
      (error (c)
        (%job-update job-id :status :error
                            :message (princ-to-string c))))))

(defun %rest-export-kickoff (kind query-string)
  (let ((type-filter nil)
        (since nil))
    (dolist (pair (%parse-query-string query-string))
      (destructuring-bind (name . value) pair
        (cond
          ((equal name "_type")
           (dolist (rtype (%split-string value #\,))
             (unless (gethash rtype *r4-types*)
               (fhir-error 400 "unknown resource type in _type: ~a"
                           rtype))
             (push rtype type-filter)))
          ((equal name "_since")
           (unless (%valid-since-p value)
             (fhir-error 400 "invalid _since ~a" value))
           (setf since value))
          (t (fhir-error 400 "unsupported $export parameter ~a"
                         name)))))
    (let* ((job-id (%v4-uuid))
           (types (%export-types kind type-filter))
           (request (format nil "~a/~:[~;Patient/~]$export~@[?~a~]"
                            *public-url* (eq kind :patient)
                            query-string)))
      (sb-thread:with-mutex (*export-jobs-lock*)
        (setf (gethash job-id *export-jobs*)
              (list :status :running
                    :transaction-time (%iso-now)
                    :request request
                    :types-done 0
                    :types-total (length types)
                    :outputs '())))
      (sb-thread:make-thread
       (lambda () (%export-run-job job-id types since))
       :name (format nil "fhirabend-export-~a" job-id))
      (list :status 202 :reason "Accepted"
            :headers (list (cons "Content-Location"
                                 (format nil "~a/$export-status/~a"
                                         *public-url* job-id)))
            :body ""))))

(defun %rest-export-status (job-id)
  (let ((job (%job job-id)))
    (unless job
      (fhir-error 404 "no such export job"))
    (ecase (getf job :status)
      (:running
       (list :status 202 :reason "Accepted"
             :headers (list (cons "X-Progress"
                                  (format nil "~d/~d resource types"
                                          (getf job :types-done)
                                          (getf job :types-total))))
             :body ""))
      (:cancelled (fhir-error 404 "export job cancelled"))
      (:error
       (list :status 500 :reason "Internal Server Error"
             :headers '(("Content-Type" . "application/json"))
             :body (format nil "{\"error\":\"~a\"}"
                           (%json-escape (getf job :message)))))
      (:complete
       (list :status 200 :reason "OK"
             :headers '(("Content-Type" . "application/json"))
             :body
             (with-output-to-string (s)
               (format s "{\"transactionTime\":\"~a\",\"request\":\"~a\",~
                          \"requiresAccessToken\":false,\"output\":["
                       (getf job :transaction-time)
                       (%json-escape (getf job :request)))
               (loop for (rtype count) in (getf job :outputs)
                     for i from 0
                     do (when (plusp i) (write-char #\, s))
                        (format s "{\"type\":\"~a\",\"url\":\"~a/$export-files/~a/~a.ndjson\",\"count\":~d}"
                                rtype *public-url* job-id rtype count))
               (write-string "],\"error\":[]}" s)))))))

(defun %rest-export-cancel (job-id)
  (let ((job (%job job-id)))
    (unless job
      (fhir-error 404 "no such export job"))
    (%job-update job-id :status :cancelled)
    (let ((dir (merge-pathnames (format nil "~a/" job-id)
                                *export-spool-dir*)))
      (when (probe-file dir)
        (uiop:delete-directory-tree dir :validate t)))
    (list :status 202 :reason "Accepted" :headers '() :body "")))

(defun %rest-export-file (job-id filename)
  (let ((job (%job job-id)))
    (unless (and job (eq (getf job :status) :complete))
      (fhir-error 404 "no such export file"))
    (let* ((rtype (and (> (length filename) 7)
                       (string= ".ndjson" filename
                                :start2 (- (length filename) 7))
                       (subseq filename 0 (- (length filename) 7))))
           (output (assoc rtype (getf job :outputs) :test #'equal)))
      (unless output
        (fhir-error 404 "no such export file"))
      (let ((path (merge-pathnames
                   (format nil "~a/~a.ndjson" job-id rtype)
                   *export-spool-dir*)))
        (list :status 200 :reason "OK"
              :headers '(("Content-Type" . "application/fhir+ndjson"))
              :body (uiop:read-file-string path))))))

(defun %sweep-export-spool ()
  (when (probe-file *export-spool-dir*)
    (dolist (entry (uiop:subdirectories *export-spool-dir*))
      (uiop:delete-directory-tree entry :validate t))))
