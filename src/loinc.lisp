;;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:fhirabend)

(defparameter +loinc-uri+ "http://loinc.org")

(defun %csv-map-rows (stream fn)
  (let ((row '())
        (field (make-string-output-stream))
        (quoted nil))
    (loop for line = (read-line stream nil)
          while line
          do (let ((end (length line))
                   (i 0))
               (when (and (plusp end)
                          (char= #\Return (char line (1- end))))
                 (decf end))
               (loop while (< i end)
                     for ch = (char line i)
                     do (incf i)
                        (cond (quoted
                               (cond ((char/= ch #\")
                                      (write-char ch field))
                                     ((and (< i end)
                                           (char= #\" (char line i)))
                                      (write-char #\" field)
                                      (incf i))
                                     (t (setf quoted nil))))
                              ((char= ch #\") (setf quoted t))
                              ((char= ch #\,)
                               (push (get-output-stream-string field) row))
                              (t (write-char ch field))))
               (if quoted
                   ;; the field continues on the next line
                   (write-char #\Newline field)
                   (progn
                     (push (get-output-stream-string field) row)
                     (funcall fn (nreverse row))
                     (setf row '())))))))

(defun %column-indexes (header names)
  (mapcar (lambda (name)
            (position name header :test #'string-equal))
          names))

(defun %loinc-file-version (path)
  (let* ((name (or (pathname-name (pathname path)) ""))
         (end (length name))
         (start nil))
    (loop for i to end
          for ch = (and (< i end) (char name i))
          do (cond ((and ch (or (digit-char-p ch) (char= #\. ch)))
                    (unless start (setf start i)))
                   (start
                    (let ((run (subseq name start i)))
                      (when (and (find #\. run)
                                 (digit-char-p (char run 0)))
                        (return run)))
                    (setf start nil))))))

(defun load-loinc (path &key version)
  (let ((version (or version (%loinc-file-version path) ""))
        (count 0))
    (format t "~&[loinc] ~a ~a~%" +loinc-uri+ version)
    (postmodern:with-connection *db-spec*
      (let ((system-id (%ensure-uri +loinc-uri+ version "LOINC" "active")))
        (dolist (table '("term_refset" "term_rel" "term_edge"
                         "term_concept"))
          (%dynamic-query
           (format nil "DELETE FROM ~a.~a WHERE system_id = $1"
                   *schema* table)
           (list system-id)))
        (let ((writer (cl-postgres:open-db-writer
                       postmodern:*database*
                       (format nil "~a.term_concept" *schema*)
                       '("system_id" "code" "display")))
              (code-col nil) (long-col nil) (short-col nil)
              (component-col nil) (status-col nil)
              (seen (make-hash-table :test #'equal)))
          (flet ((column (fields index)
                   (let ((value (and index (nth index fields))))
                     (when (and value (plusp (length value))) value))))
            (with-open-file (stream path :external-format :utf-8)
              (%csv-map-rows
               stream
               (lambda (fields)
                 (let ((first-field (first fields)))
                   (cond
                     ;; blank lines and the fixture's `#` comment
                     ((or (null first-field)
                          (zerop (length first-field))
                          (char= #\# (char first-field 0))))
                     ((null code-col)   ; the header row
                      (destructuring-bind (code long short component status)
                          (%column-indexes fields
                                           '("LOINC_NUM" "LONG_COMMON_NAME"
                                             "SHORTNAME" "COMPONENT"
                                             "STATUS"))
                        (setf code-col (or code
                                           (error "no LOINC_NUM column in ~a"
                                                  path))
                              long-col long short-col short
                              component-col component status-col status)))
                     (t
                      (let ((code (column fields code-col))
                            (status (column fields status-col)))
                        (when (and code
                                   (not (string-equal "DEPRECATED" status))
                                   (not (gethash code seen)))
                          (setf (gethash code seen) t)
                          (incf count)
                          (cl-postgres:db-write-row
                           writer
                           (list system-id code
                                 (or (column fields long-col)
                                     (column fields short-col)
                                     (column fields component-col)
                                     :null))))))))))))
          (cl-postgres:close-db-writer writer))))
    (format t "~&[loinc] ~d concepts loaded~%" count)
    (values count version)))
