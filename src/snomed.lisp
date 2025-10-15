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
                                  directory)))
        ;; optional: simple refsets (ECL memberOf, phase E2)
        (refset-file (%rf2-file directory "der2_Refset_Simple")))
    (let* ((date (or (%rf2-release-date concept-file)
                     (error "no release date in ~a" concept-file)))
           (version (format nil "~a/~a/version/~a"
                            +snomed-uri+ module date))
           (preferred (make-hash-table :test #'equal))
           (displays (make-hash-table :test #'equal))
           (designations (make-hash-table :test #'equal))
           (fsns (make-hash-table :test #'equal))
           (concepts (make-hash-table :test #'equal))
           (count 0))
      (format t "~&[snomed] ~a~%" version)
      ;; pass 1: preferred description ids: :display for the chosen
      ;; language refset, T for a preference in any other
      (%rf2-map-lines
       language-file
       (lambda (fields)
         ;; id effectiveTime active moduleId refsetId
         ;; referencedComponentId acceptabilityId
         (when (and (equal "1" (nth 2 fields))
                    (equal +snomed-preferred+ (nth 6 fields)))
           (let ((description (nth 5 fields)))
             (if (equal language-refset (nth 4 fields))
                 (setf (gethash description preferred) :display)
                 (unless (gethash description preferred)
                   (setf (gethash description preferred) t)))))))
      ;; pass 2: concept -> preferred synonym (FSN as fallback); an
      ;; inactive concept takes its inactive FSN
      (%rf2-map-lines
       description-file
       (lambda (fields)
         ;; id effectiveTime active moduleId conceptId languageCode
         ;; typeId term caseSignificanceId
         (let* ((active (equal "1" (nth 2 fields)))
                (concept (nth 4 fields))
                (language (nth 5 fields))
                (type (nth 6 fields))
                (term (nth 7 fields))
                (rank (and active (equal type +snomed-synonym+)
                           (gethash (nth 0 fields) preferred))))
           (when rank
             ;; one designation per concept per language: the first
             ;; preferred synonym the file offers in that language
             (let ((key (cons concept language)))
               (unless (gethash key designations)
                 (setf (gethash key designations) term))))
           (cond ((eq :display rank)
                  (setf (gethash concept displays) term))
                 ((and (equal type +snomed-fsn+)
                       (or active (not (gethash concept fsns))))
                  (setf (gethash concept fsns) term))))))
      (postmodern:with-connection *db-spec*
        (let ((system-id (%ensure-uri +snomed-uri+ version
                                      "SNOMED CT" "active")))
          (dolist (table +term-tables+)
            (%dynamic-query
             (format nil "DELETE FROM ~a.~a WHERE system_id = $1"
                     *schema* table)
             (list system-id)))
          ;; pass 3: every concept -> term_concept (COPY), inactive ones
          ;; flagged in term_property. CONCEPTS stays the active set.
          (let ((writer (cl-postgres:open-db-writer
                         postmodern:*database*
                         (format nil "~a.term_concept" *schema*)
                         '("system_id" "code" "display")))
                (inactive '()))
            (%rf2-map-lines
             concept-file
             (lambda (fields)
               ;; id effectiveTime active moduleId definitionStatusId
               (let ((code (nth 0 fields)))
                 (if (equal "1" (nth 2 fields))
                     (setf (gethash code concepts) t)
                     (push code inactive))
                 (incf count)
                 (cl-postgres:db-write-row
                  writer
                  (list system-id code
                        (or (gethash code displays)
                            (gethash code fsns)
                            :null))))))
            (cl-postgres:close-db-writer writer)
            (when inactive
              (let ((props (cl-postgres:open-db-writer
                            postmodern:*database*
                            (format nil "~a.term_property" *schema*)
                            '("system_id" "code" "property" "value"))))
                (dolist (code inactive)
                  (cl-postgres:db-write-row
                   props (list system-id code "inactive" "true")))
                (cl-postgres:close-db-writer props))
              (format t "~&[snomed] ~d inactive concepts flagged~%"
                      (length inactive)))
            ;; the designations pass 2 collected, in a COPY of their own
            (when (plusp (hash-table-count designations))
              (let ((writer (cl-postgres:open-db-writer
                             postmodern:*database*
                             (format nil "~a.term_designation" *schema*)
                             '("system_id" "code" "lang" "value"))))
                (maphash (lambda (key term)
                           (cl-postgres:db-write-row
                            writer (list system-id (car key) (cdr key)
                                         term)))
                         designations)
                (cl-postgres:close-db-writer writer))
              (format t "~&[snomed] ~d designations~%"
                      (hash-table-count designations))))
          ;; pass 4: active inferred rows: is-a into term_edge, other
          ;; attributes into term_rel; inactive and duplicate rows are dropped
          (let ((edge-writer (cl-postgres:open-db-writer
                              postmodern:*database*
                              (format nil "~a.term_edge" *schema*)
                              '("system_id" "child_code"
                                "parent_code")))
                (seen (make-hash-table :test #'equal))
                (rels '()))
            (%rf2-map-lines
             relationship-file
             (lambda (fields)
               ;; id effectiveTime active moduleId sourceId
               ;; destinationId relationshipGroup typeId
               ;; characteristicTypeId modifierId
               (when (and (equal "1" (nth 2 fields))
                          (equal +snomed-inferred+ (nth 8 fields)))
                 (let* ((source (nth 4 fields))
                        (target (nth 5 fields))
                        (group (nth 6 fields))
                        (type (nth 7 fields))
                        (key (list source type target group)))
                   (when (and (gethash source concepts)
                              (gethash target concepts)
                              (not (gethash key seen)))
                     (setf (gethash key seen) t)
                     (if (equal type +snomed-is-a+)
                         (cl-postgres:db-write-row
                          edge-writer (list system-id source target))
                         (push key rels)))))))
            (cl-postgres:close-db-writer edge-writer)
            (let ((writer (cl-postgres:open-db-writer
                           postmodern:*database*
                           (format nil "~a.term_rel" *schema*)
                           '("system_id" "source_code" "type_code"
                             "target_code" "rel_group"))))
              (dolist (rel rels)
                (destructuring-bind (source type target group) rel
                  (cl-postgres:db-write-row
                   writer (list system-id source type target
                                (parse-integer group)))))
              (cl-postgres:close-db-writer writer)))
          ;; pass 5: active simple-refset members -> term_refset
          (when refset-file
            (let ((writer (cl-postgres:open-db-writer
                           postmodern:*database*
                           (format nil "~a.term_refset" *schema*)
                           '("system_id" "refset_code" "member_code")))
                  (seen (make-hash-table :test #'equal)))
              (%rf2-map-lines
               refset-file
               (lambda (fields)
                 ;; id effectiveTime active moduleId refsetId
                 ;; referencedComponentId
                 (when (equal "1" (nth 2 fields))
                   (let* ((refset (nth 4 fields))
                          (member (nth 5 fields))
                          (key (cons refset member)))
                     (when (and (gethash member concepts)
                                (not (gethash key seen)))
                       (setf (gethash key seen) t)
                       (cl-postgres:db-write-row
                        writer (list system-id refset member)))))))
              (cl-postgres:close-db-writer writer)))))
      (format t "~&[snomed] ~d concepts loaded~%" count)
      (values count version))))
