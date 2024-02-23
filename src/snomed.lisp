;;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:fhirabend)

(defparameter +snomed-uri+ "http://snomed.info/sct")
(defparameter +snomed-intl-module+ "900000000000207008")
(defparameter +snomed-is-a+ "116680003")
(defparameter +snomed-inferred+ "900000000000011006")
(defparameter +snomed-synonym+ "900000000000013009")
(defparameter +snomed-fsn+ "900000000000003001")
(defparameter +snomed-preferred+ "900000000000548007")
(defparameter +snomed-us-lang-refset+ "900000000000509007")

(defun %rf2-file (directory pattern)
  (find-if (lambda (path)
             (search pattern (file-namestring path)))
           (append (directory (merge-pathnames "*.zst" directory))
                   (directory (merge-pathnames "*.txt" directory)))))

(defun %rf2-map-lines (path fn)
  (flet ((walk (stream)
           (read-line stream nil)       ; header
           (loop for line = (read-line stream nil)
                 while line
                 do (let ((end (length line)))
                      ;; RF2 lines are CRLF-terminated
                      (when (and (plusp end)
                                 (char= #\Return (char line (1- end))))
                        (setf line (subseq line 0 (1- end))))
                      (funcall fn (%split-on #\Tab line))))))
    (if (string= "zst" (pathname-type path))
        (let ((process (uiop:launch-program
                        (list "zstd" "-dc" (namestring path))
                        :output :stream)))
          (unwind-protect
               (walk (uiop:process-info-output process))
            (uiop:wait-process process)))
        (with-open-file (stream path)
          (walk stream)))))

(defun %rf2-release-date (path)
  (let ((name (file-namestring path)))
    (loop for i from 0 to (- (length name) 8)
          for candidate = (subseq name i (+ i 8))
          when (%all-digits-p candidate)
            return candidate)))

(defun load-snomed (directory &key (module +snomed-intl-module+)
                                   (language-refset +snomed-us-lang-refset+))
  (let ((concept-file (or (%rf2-file directory "sct2_Concept_Snapshot")
                          (error "no concept snapshot under ~a"
                                 directory)))
        (relationship-file (or (%rf2-file directory
                                          "sct2_Relationship_Snapshot")
                               (error "no relationship snapshot under ~a"
                                      directory)))
        (description-file (or (%rf2-file directory
                                         "sct2_Description_Snapshot")
                              (error "no description snapshot under ~a"
                                     directory)))
        (language-file (or (%rf2-file directory "der2_cRefset_Language")
                           (error "no language refset under ~a"
                                  directory))))
    (let* ((date (or (%rf2-release-date concept-file)
                     (error "no release date in ~a" concept-file)))
           (version (format nil "~a/~a/version/~a"
                            +snomed-uri+ module date))
           (preferred (make-hash-table :test #'equal))
           (displays (make-hash-table :test #'equal))
           (fsns (make-hash-table :test #'equal))
           (concepts (make-hash-table :test #'equal))
           (count 0))
      (format t "~&[snomed] ~a~%" version)
      ;; pass 1: preferred description ids of the chosen language
      (%rf2-map-lines
       language-file
       (lambda (fields)
         ;; id effectiveTime active moduleId refsetId
         ;; referencedComponentId acceptabilityId
         (when (and (equal "1" (nth 2 fields))
                    (equal language-refset (nth 4 fields))
                    (equal +snomed-preferred+ (nth 6 fields)))
           (setf (gethash (nth 5 fields) preferred) t))))
      ;; pass 2: concept -> preferred synonym (FSN as fallback)
      (%rf2-map-lines
       description-file
       (lambda (fields)
         ;; id effectiveTime active moduleId conceptId languageCode
         ;; typeId term caseSignificanceId
         (when (equal "1" (nth 2 fields))
           (let ((concept (nth 4 fields))
                 (type (nth 6 fields))
                 (term (nth 7 fields)))
             (cond ((and (equal type +snomed-synonym+)
                         (gethash (nth 0 fields) preferred))
                    (setf (gethash concept displays) term))
                   ((equal type +snomed-fsn+)
                    (setf (gethash concept fsns) term)))))))
      (postmodern:with-connection *db-spec*
        (let ((system-id (%ensure-uri +snomed-uri+ version
                                      "SNOMED CT" "active")))
          (%dynamic-query
           (format nil "DELETE FROM ~a.term_edge ~
                        WHERE system_id = $1" *schema*)
           (list system-id))
          (%dynamic-query
           (format nil "DELETE FROM ~a.term_concept ~
                        WHERE system_id = $1" *schema*)
           (list system-id))
          ;; pass 3: active concepts -> term_concept (COPY)
          (let ((writer (cl-postgres:open-db-writer
                         postmodern:*database*
                         (format nil "~a.term_concept" *schema*)
                         '("system_id" "code" "display"))))
            (%rf2-map-lines
             concept-file
             (lambda (fields)
               ;; id effectiveTime active moduleId definitionStatusId
               (when (equal "1" (nth 2 fields))
                 (let ((code (nth 0 fields)))
                   (setf (gethash code concepts) t)
                   (incf count)
                   (cl-postgres:db-write-row
                    writer
                    (list system-id code
                          (or (gethash code displays)
                              (gethash code fsns)
                              :null)))))))
            (cl-postgres:close-db-writer writer))
          ;; pass 4: active inferred is-a rows -> term_edge (COPY); edges
          ;; naming inactive concepts are dropped, duplicates deduplicated
          (let ((writer (cl-postgres:open-db-writer
                         postmodern:*database*
                         (format nil "~a.term_edge" *schema*)
                         '("system_id" "child_code" "parent_code")))
                (seen (make-hash-table :test #'equal)))
            (%rf2-map-lines
             relationship-file
             (lambda (fields)
               ;; id effectiveTime active moduleId sourceId
               ;; destinationId relationshipGroup typeId
               ;; characteristicTypeId modifierId
               (when (and (equal "1" (nth 2 fields))
                          (equal +snomed-is-a+ (nth 7 fields))
                          (equal +snomed-inferred+ (nth 8 fields)))
                 (let* ((child (nth 4 fields))
                        (parent (nth 5 fields))
                        (key (cons child parent)))
                   (when (and (gethash child concepts)
                              (gethash parent concepts)
                              (not (gethash key seen)))
                     (setf (gethash key seen) t)
                     (cl-postgres:db-write-row
                      writer (list system-id child parent)))))))
            (cl-postgres:close-db-writer writer))))
      (format t "~&[snomed] ~d concepts loaded~%" count)
      (values count version))))
