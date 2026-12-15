;;; SPDX-FileCopyrightText: © 2025 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:fhirabend)

(defparameter +rxnorm-uri+ "http://www.nlm.nih.gov/research/umls/rxnorm")

(defun %rrf-map-rows (path fn)
  (with-open-file (stream path :external-format :utf-8)
    (loop for line = (read-line stream nil)
          while line
          do (let ((end (length line)))
               (when (and (plusp end)
                          (char= #\Return (char line (1- end))))
                 (setf line (subseq line 0 (1- end))))
               (when (plusp (length line))
                 (funcall fn (%split-on #\| line)))))))

(defparameter +rxnconso-columns+
  '("RXCUI" "LAT" "TS" "LUI" "STT" "SUI" "ISPREF" "RXAUI" "SAUI" "SCUI"
    "SDUI" "SAB" "TTY" "CODE" "STR" "SRL" "SUPPRESS" "CVF"))

(defun %rxnconso (fields name)
  (let ((value (nth (position name +rxnconso-columns+ :test #'string=)
                    fields)))
    (when (and value (plusp (length value))) value)))

(defparameter +rxnorm-tty-rank+
  '("SCD" "SBD" "GPCK" "BPCK" "SCDG" "SBDG" "SCDF" "SBDF" "SCDC" "SBDC"
    "IN" "PIN" "MIN" "BN" "DF" "DFG" "PSN" "SY" "TMSY"))

(defun %rxnorm-file-version (path)
  (let ((name (namestring path))
        (found nil))
    (loop with start = nil
          for i to (length name)
          for ch = (and (< i (length name)) (char name i))
          do (cond ((and ch (digit-char-p ch))
                    (unless start (setf start i)))
                   (start
                    (let ((run (subseq name start i)))
                      (when (= 8 (length run))
                        (let ((month (parse-integer run :end 2))
                              (day (parse-integer run :start 2 :end 4)))
                          (when (and (<= 1 month 12) (<= 1 day 31))
                            (setf found
                                  (format nil "~a-~a-~a"
                                          (subseq run 4) (subseq run 0 2)
                                          (subseq run 2 4)))))))
                    (setf start nil))))
    found))

(defun load-rxnorm (path &key version)
  (let ((version (or version (%rxnorm-file-version path) ""))
        (best (make-hash-table :test #'equal))
        (ttys (make-hash-table :test #'equal))
        (current (make-hash-table :test #'equal))
        (codes (make-array 0 :adjustable t :fill-pointer t))
        (rows 0)
        (kept 0))
    (format t "~&[rxnorm] ~a ~a~%" +rxnorm-uri+ version)
    (%rrf-map-rows
     path
     (lambda (fields)
       (incf rows)
       (let ((code (%rxnconso fields "RXCUI")))
         (when (and code
                    (equal "RXNORM" (%rxnconso fields "SAB"))
                    (equal "ENG" (%rxnconso fields "LAT")))
           (incf kept)
           (let* ((tty (%rxnconso fields "TTY"))
                  (rank (or (position tty +rxnorm-tty-rank+ :test #'equal)
                            most-positive-fixnum))
                  (seen (gethash code best)))
             (unless seen (vector-push-extend code codes))
             (when (or (null seen) (< rank (car seen)))
               (setf (gethash code best)
                     (cons rank (%rxnconso fields "STR"))))
             (when tty
               (pushnew tty (gethash code ttys) :test #'equal)))
           (unless (equal "O" (%rxnconso fields "SUPPRESS"))
             (setf (gethash code current) t))))))
    (when (zerop rows)
      (error "no rows in ~a" path))
    (when (zerop kept)
      (error "no SAB=RXNORM, LAT=ENG rows among the ~d rows of ~a: ~
              that is RXNCONSO.RRF's shape, and a file with another ~
              one is not this release file" rows path))
    (postmodern:with-connection *db-spec*
      (let ((system-id (%ensure-uri +rxnorm-uri+ version "RxNorm"
                                   "active"))
            (props (make-array 0 :adjustable t :fill-pointer t))
            (inactive 0)
            (closed nil))
        (%reset-term-system system-id)
        (let ((writer (cl-postgres:open-db-writer
                       postmodern:*database*
                       (format nil "~a.term_concept" *schema*)
                       '("system_id" "code" "display"))))
          (unwind-protect
               (progn
                 (loop for code across codes
                       for display = (cdr (gethash code best))
                       do (cl-postgres:db-write-row
                           writer (list system-id code (or display :null)))
                          (dolist (tty (gethash code ttys))
                            (vector-push-extend
                             (list system-id code "tty" tty) props))
                          (unless (gethash code current)
                            (incf inactive)
                            (vector-push-extend
                             (list system-id code "inactive" "true")
                             props)))
                 (cl-postgres:close-db-writer writer)
                 (setf closed t))
            ;; an error in the walk would leave the COPY open on the connection
            (unless closed
              (ignore-errors (cl-postgres:close-db-writer writer)))))
        (%copy-term-properties props)
        (format t "~&[rxnorm] ~d rows read, ~d RXNORM rows, ~d tty rows, ~
                   ~d inactive~%"
                rows kept (- (length props) inactive) inactive)))
    (format t "~&[rxnorm] ~d concepts loaded~%" (length codes))
    (values (length codes) version)))
