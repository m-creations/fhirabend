;;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:fhirabend)

(defparameter +loinc-uri+ "http://loinc.org")

(defparameter +loinc-properties+ '("SCALE_TYP" "CLASS" "CLASSTYPE"))

(defun %csv-map-rows (stream fn)
  (let ((row '())
        (field (make-string-output-stream))
        (quoted nil))
    (loop for line = (read-line stream nil)
          for first-line = t then nil
          while line
          do (when (and first-line (plusp (length line))
                        (char= (code-char #xfeff) (char line 0)))
               (setf line (subseq line 1)))
             (let ((end (length line))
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
                     (setf row '()))))
          finally (when quoted
                    (error "CSV ends inside a quoted field: the last ~
                            row is incomplete")))))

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

(defun %load-loinc-answers (path system-id seen)
  (let ((writer (cl-postgres:open-db-writer
                 postmodern:*database*
                 (format nil "~a.term_concept" *schema*)
                 '("system_id" "code" "display")))
        (answer-col nil) (display-col nil) (ext-display-col nil)
        (list-col nil) (list-name-col nil)
        (members (make-array 0 :adjustable t :fill-pointer t))
        (pairs (make-hash-table :test #'equal))
        (count 0)
        (closed nil))
    (labels ((column (fields index)
               (let ((value (and index (nth index fields))))
                 (when (and value (plusp (length value))) value)))
             (add (code display)
               (when (and code (not (gethash code seen)))
                 (setf (gethash code seen) t)
                 (incf count)
                 (cl-postgres:db-write-row
                  writer (list system-id code (or display :null))))))
      (unwind-protect
           (progn
             (with-open-file (stream path :external-format :utf-8)
               (%csv-map-rows
                stream
                (lambda (fields)
                  (let ((first-field (first fields)))
                    (cond
                      ((or (null first-field)
                           (zerop (length first-field))
                           (char= #\# (char first-field 0))))
                      ((null answer-col) ; the header row
                       (destructuring-bind (list-id list-name answer
                                            display ext)
                           (%column-indexes fields
                                            '("AnswerListId"
                                              "AnswerListName"
                                              "AnswerStringId"
                                              "DisplayText"
                                              "ExtCodeDisplayName"))
                         (setf answer-col
                               (or answer
                                   (error "no AnswerStringId column ~
                                           in ~a" path))
                               display-col display
                               ext-display-col ext
                               list-col list-id
                               list-name-col list-name)))
                      (t
                       (let ((answer (column fields answer-col))
                             (list-id (column fields list-col)))
                         (add answer (or (column fields display-col)
                                         (column fields ext-display-col)))
                         (add list-id (column fields list-name-col))
                         (when (and answer list-id)
                           (let ((pair (cons list-id answer)))
                             ;; term_refset's key is the triple: a code listed twice under one
                             ;; list is one row
                             (unless (gethash pair pairs)
                               (setf (gethash pair pairs) t)
                               (vector-push-extend
                                (list system-id list-id answer)
                                members)))))))))))
             (unless answer-col
               (error "no header row in ~a: no line carried an ~
                       AnswerStringId column" path))
             (cl-postgres:close-db-writer writer)
             (setf closed t)
             (let ((refsets (cl-postgres:open-db-writer
                             postmodern:*database*
                             (format nil "~a.term_refset" *schema*)
                             '("system_id" "refset_code" "member_code"))))
               (loop for row across members
                     do (cl-postgres:db-write-row refsets row))
               (cl-postgres:close-db-writer refsets)))
        (unless closed
          (ignore-errors (cl-postgres:close-db-writer writer)))))
    (format t "~&[loinc] ~d answer-list concepts, ~d memberships~%"
            count (length members))
    count))

(defun %loinc-answer-list-valueset (url)
  (let* ((prefix (concatenate 'string +loinc-uri+ "/vs/"))
         (n (length prefix)))
    (when (and (> (length url) n)
               (string= prefix url :end2 n))
      (values +loinc-uri+ (subseq url n)))))

(defun %load-loinc-answer-links (path system-id prop-rows)
  (let ((code-col nil) (list-col nil) (type-col nil)
        (seen (make-hash-table :test #'equal))
        (count 0))
    (flet ((column (fields index)
             (let ((value (and index (nth index fields))))
               (when (and value (plusp (length value))) value))))
      (with-open-file (stream path :external-format :utf-8)
        (%csv-map-rows
         stream
         (lambda (fields)
           (let ((first-field (first fields)))
             (cond
               ((or (null first-field)
                    (zerop (length first-field))
                    (char= #\# (char first-field 0))))
               ((null code-col)        ; the header row
                (destructuring-bind (code list-id type)
                    (%column-indexes fields
                                     '("LoincNumber" "AnswerListId"
                                       "AnswerListLinkType"))
                  (setf code-col
                        (or code
                            (error "no LoincNumber column in ~a" path))
                        list-col
                        (or list-id
                            (error "no AnswerListId column in ~a" path))
                        type-col type)))
               (t
                (let* ((code (column fields code-col))
                       (list-id (column fields list-col))
                       (type (column fields type-col))
                       (property (if (string-equal "EXAMPLE" type)
                                     "answer-list-example"
                                     "answer-list"))
                       (key (list code property list-id)))
                  (when (and code list-id (not (gethash key seen)))
                    (setf (gethash key seen) t)
                    (incf count)
                    (vector-push-extend
                     (list system-id code property list-id)
                     prop-rows)))))))))
      (unless code-col
        (error "no header row in ~a: no line carried a LoincNumber ~
                column" path)))
    (format t "~&[loinc] ~d answer-list links~%" count)
    count))

(defun %load-loinc-parts (path system-id seen)
  (let ((writer (cl-postgres:open-db-writer
                 postmodern:*database*
                 (format nil "~a.term_concept" *schema*)
                 '("system_id" "code" "display")))
        (code-col nil) (name-col nil) (display-col nil) (status-col nil)
        (count 0)
        (closed nil))
    (flet ((column (fields index)
             (let ((value (and index (nth index fields))))
               (when (and value (plusp (length value))) value))))
      (unwind-protect
           (progn
             (with-open-file (stream path :external-format :utf-8)
               (%csv-map-rows
                stream
                (lambda (fields)
                  (let ((first-field (first fields)))
                    (cond
                      ((or (null first-field)
                           (zerop (length first-field))
                           (char= #\# (char first-field 0))))
                      ((null code-col) ; the header row
                       (destructuring-bind (code name display status)
                           (%column-indexes fields
                                            '("PartNumber" "PartName"
                                              "PartDisplayName" "Status"))
                         (setf code-col
                               (or code
                                   (error "no PartNumber column in ~a"
                                          path))
                               name-col name
                               display-col display
                               status-col status)))
                      (t
                       (let ((code (column fields code-col)))
                         (when (and code
                                    (not (string-equal
                                          "DEPRECATED"
                                          (column fields status-col)))
                                    (not (gethash code seen)))
                           (setf (gethash code seen) t)
                           (incf count)
                           (cl-postgres:db-write-row
                            writer
                            (list system-id code
                                  (or (column fields display-col)
                                      (column fields name-col)
                                      :null)))))))))))
             (unless code-col
               (error "no header row in ~a: no line carried a ~
                       PartNumber column" path))
             (cl-postgres:close-db-writer writer)
             (setf closed t))
        (unless closed
          (ignore-errors (cl-postgres:close-db-writer writer)))))
    (format t "~&[loinc] ~d part concepts~%" count)
    count))

(defun load-loinc (path &key version answer-lists answer-list-links parts)
  (let ((version (or version (%loinc-file-version path) ""))
        (count 0))
    (format t "~&[loinc] ~a ~a~%" +loinc-uri+ version)
    (postmodern:with-connection *db-spec*
      (let ((system-id (%ensure-uri +loinc-uri+ version "LOINC" "active")))
        (dolist (table +term-tables+)
          (%dynamic-query
           (format nil "DELETE FROM ~a.~a WHERE system_id = $1"
                   *schema* table)
           (list system-id)))
        (let ((writer (cl-postgres:open-db-writer
                       postmodern:*database*
                       (format nil "~a.term_concept" *schema*)
                       '("system_id" "code" "display")))
              ;; buffered: one connection carries one COPY at a time
              (prop-rows (make-array 0 :adjustable t :fill-pointer t))
              (code-col nil) (long-col nil) (short-col nil)
              (component-col nil) (status-col nil)
              (prop-cols '())
              (rows 0)
              (closed nil)
              (seen (make-hash-table :test #'equal)))
          (flet ((column (fields index)
                   (let ((value (and index (nth index fields))))
                     (when (and value (plusp (length value))) value))))
            (unwind-protect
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
                          ((null code-col) ; the header row
                           (destructuring-bind (code long short component
                                                status)
                               (%column-indexes fields
                                                '("LOINC_NUM"
                                                  "LONG_COMMON_NAME"
                                                  "SHORTNAME" "COMPONENT"
                                                  "STATUS"))
                             (setf code-col (or code
                                                (error "no LOINC_NUM ~
                                                        column in ~a"
                                                       path))
                                   long-col long short-col short
                                   component-col component
                                   status-col status))
                           (setf prop-cols
                                 (loop for name in +loinc-properties+
                                       for index in (%column-indexes
                                                     fields
                                                     +loinc-properties+)
                                       when index collect (cons name index))))
                          (t
                           (incf rows)
                           (let ((code (column fields code-col))
                                 (status (column fields status-col)))
                             (when (and code
                                        (not (string-equal "DEPRECATED"
                                                           status))
                                        (not (gethash code seen)))
                               (setf (gethash code seen) t)
                               (incf count)
                               (cl-postgres:db-write-row
                                writer
                                (list system-id code
                                      (or (column fields long-col)
                                          (column fields short-col)
                                          (column fields component-col)
                                          :null)))
                               (loop for (name . index) in prop-cols
                                     for value = (column fields index)
                                     when value
                                       do (vector-push-extend
                                           (list system-id code name value)
                                           prop-rows)))))))))
                   ;; a table that yields nothing is not a successful load; a CR-only
                   ;; export is the usual cause
                   (cond ((null code-col)
                          (error "no header row in ~a: no line carried ~
                                  a LOINC_NUM column - a CR-only ~
                                  (classic Mac) line ending is the ~
                                  usual cause" path))
                         ((zerop rows)
                          (error "no data rows in ~a: the header parsed ~
                                  but nothing followed it - a CR-only ~
                                  (classic Mac) line ending is the ~
                                  usual cause" path)))
                   (cl-postgres:close-db-writer writer)
                   (setf closed t))
              ;; an error inside the walk would leave the COPY open on the
              ;; connection
              (unless closed
                (ignore-errors (cl-postgres:close-db-writer writer)))))
          (when answer-lists
            (incf count (%load-loinc-answers answer-lists system-id
                                             seen)))
          (when parts
            (incf count (%load-loinc-parts parts system-id seen)))
          ;; links are property rows, not concepts: they are not counted
          (when answer-list-links
            (%load-loinc-answer-links answer-list-links system-id
                                      prop-rows))
          (let ((props (cl-postgres:open-db-writer
                        postmodern:*database*
                        (format nil "~a.term_property" *schema*)
                        '("system_id" "code" "property" "value"))))
            (loop for row across prop-rows
                  do (cl-postgres:db-write-row props row))
            (cl-postgres:close-db-writer props)
            (format t "~&[loinc] ~d property rows~%"
                    (length prop-rows))))))
    (format t "~&[loinc] ~d concepts loaded~%" count)
    (values count version)))
