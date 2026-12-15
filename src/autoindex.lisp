;;; SPDX-FileCopyrightText: © 2023 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:fhirabend)

(defvar *auto-index* t)
(defvar *auto-index-threshold* 25)
(defvar *auto-index-min-rows* 1000)

(defstruct (index-candidate (:constructor %make-index-candidate))
  (name nil :type string :read-only t)   ; index name (unique per schema)
  (schema nil :type string :read-only t) ; tenant schema
  (table nil :type string :read-only t)
  (ddl nil :type string :read-only t)    ; CREATE INDEX CONCURRENTLY …
  ;; core expression as PostgreSQL renders it in pg_get_indexdef, used
  ;; to detect an equivalent index under a different name
  (signature nil :type (or null string) :read-only t))

(defun %candidate-key (candidate)
  (format nil "~a.~a" (index-candidate-schema candidate)
          (index-candidate-name candidate)))

(defvar *auto-analyze* t)
(defvar *auto-analyze-rows* 1000)

(defvar *index-usage* (make-hash-table :test #'equal))
(defvar *index-inflight* (make-hash-table :test #'equal))
(defvar *analyze-pending* (make-hash-table :test #'equal))
(defvar *analyze-inflight* (make-hash-table :test #'equal))
(defvar *index-created* '())
(defvar *index-lock* (sb-thread:make-mutex :name "fhirabend-autoindex"))

(defun %ident (element)
  (string-downcase (remove-if-not #'alphanumericp element)))

(defun %index-candidate (rtype ptype path)
  (let* ((table (gethash rtype *resource-types*))
         (path (if (eq ptype :date) (%date-base path) path))
         (deep (not (%single-segment-p path))))
    (when (and table
               (or (not deep)
                   (member ptype '(:token :uri :reference :quantity))))
      (flet ((cand (key suffix ddl-body signature)
               (let ((name (format nil "~a_~a_~a" table (%ident key)
                                   suffix)))
                 (%make-index-candidate
                  :name name :schema *schema* :table table
                  :signature signature
                  :ddl (format nil "CREATE INDEX CONCURRENTLY IF NOT EXISTS ~a ON ~a.\"~a\" ~a"
                               name *schema* table ddl-body)))))
        (ecase ptype
          ;; :uri and :reference compile to the same @? form as a token code;
          ;; a deeper path is indexed by its head
          ((:token :uri :reference)
           ;; no signature: the GIN names are consistent, so the name check
           ;; settles it
           (let ((head (%path-split path)))
             (cand head "gin"
                   (format nil "USING gin ((j->'~a') jsonb_path_ops)" head)
                   nil)))
          (:date
           ;; the stored interval, which every prefix compares as a range
           (cand path "range"
                 (format nil "USING gist (~a)"
                         (%date-element-expr "j" path))
                 (format nil "fhirabend.fhir_date_range(COALESCE(~{~a~^,~}))"
                         (mapcar (lambda (spelling)
                                   (format nil "(j->'~a~a'::text)"
                                           path spelling))
                                 (cons "" *date-choice-spellings*)))))
          (:string
           ;; no signature: the name check suffices. The f_unaccent wrapper
           ;; must match the compiler's predicate.
           (cand path "trgm"
                 (format nil "USING gin ((fhirabend.f_unaccent(jsonb_path_query_array(j, '$.~a.** ? (@.type() == \"string\")')::text)) gin_trgm_ops)"
                         path)
                 nil))
          (:number
           (cand path "num"
                 (format nil "(((j->>'~a')::numeric))" path)
                 (format nil "(j->>'~a'::text)" path)))
          (:quantity
           ;; the interval the stored quantity spans, compared as a range; for a
           ;; repeating path, the ladder keys of every instance
           (if deep
               (cand path "qkeys"
                     (format nil "USING gin (~a)"
                             (%quantity-keys-expr "j" path))
                     nil)
               (cand path "qrange"
                     (format nil "USING gist (fhirabend.fhir_quantity_range(j->'~a'))"
                             path)
                     (format nil "fhirabend.fhir_quantity_range((j->'~a'::text))"
                             path))))
          ;; a composite notes its candidates through its components' types
          (:composite nil))))))

(defun %quantity-bound-candidates (rtype path)
  (let ((table (gethash rtype *resource-types*)))
    (when (and table (not (%single-segment-p path)))
      (mapcar (lambda (bound)
                (let ((name (format nil "~a_~a_q~a" table (%ident path)
                                    bound)))
                  (%make-index-candidate
                   :name name :schema *schema* :table table
                   :ddl (format nil "CREATE INDEX CONCURRENTLY IF NOT EXISTS ~a ON ~a.\"~a\" USING btree (~a)"
                                name *schema* table
                                (%quantity-bound-expr bound "j" path)))))
              '("lo" "hi")))))

(defun %composite-index-candidate (rtype code token-path quantity-path)
  (let ((table (gethash rtype *resource-types*)))
    (when table
      (let ((name (format nil "~a_~a_qcomposite" table (%ident code))))
        (%make-index-candidate
         :name name :schema *schema* :table table
         :ddl (format nil "CREATE INDEX CONCURRENTLY IF NOT EXISTS ~a ON ~a.\"~a\" USING gin ((j->'~a') jsonb_path_ops, ~a)"
                      name *schema* table (%path-split token-path)
                      (%quantity-keys-expr "j" quantity-path)))))))

(defun %content-candidate (rtype)
  (let ((table (gethash rtype *resource-types*)))
    (when table
      (%make-index-candidate
       :name (format nil "~a_content_tsv" table) :schema *schema*
       :table table
       :ddl (format nil "CREATE INDEX CONCURRENTLY IF NOT EXISTS ~a_content_tsv ON ~a.\"~a\" USING gin (to_tsvector('~a', ~a))"
                    table *schema* table *text-search-config*
                    (if (equal "r.content_text" (%content-expression rtype))
                        "content_text"
                        "jsonb_path_query_array(j, '$.** ? (@.type() == \"string\")')::text"))))))

(defun %profile-index-candidate (rtype)
  (let ((table (gethash rtype *resource-types*)))
    (when table
      (let ((name (format nil "~a_metaprofile_gin" table)))
        (%make-index-candidate
         :name name :schema *schema* :table table
         :ddl (format nil "CREATE INDEX CONCURRENTLY IF NOT EXISTS ~a ON ~a.\"~a\" USING gin ((j->'meta'->'profile') jsonb_path_ops)"
                      name *schema* table))))))

(defun %maintenance-connection ()
  (destructuring-bind (db user password host &key (port 5432)
                       &allow-other-keys)
      *db-spec*
    (cl-postgres:open-database db user password host port)))

(defun %analyze-table (table)
  (handler-case
      (let ((conn (%maintenance-connection)))
        (unwind-protect
             (cl-postgres:exec-query
              conn (format nil "ANALYZE ~a" table))
          (cl-postgres:close-database conn)))
    (error (c)
      (format t "~&[autoanalyze] failed ~a: ~a~%" table c)))
  (sb-thread:with-mutex (*index-lock*)
    (remhash table *analyze-inflight*)))

(defun %note-writes (table n)
  (when (and *auto-analyze* table (plusp n))
    (let ((fire nil))
      (sb-thread:with-mutex (*index-lock*)
        (let ((total (+ n (gethash table *analyze-pending* 0))))
          (if (and (>= total *auto-analyze-rows*)
                   (not (gethash table *analyze-inflight*)))
              (setf (gethash table *analyze-pending*) 0
                    (gethash table *analyze-inflight*) t
                    fire t)
              (setf (gethash table *analyze-pending*) total))))
      (when fire
        (sb-thread:make-thread (lambda () (%analyze-table table))
                               :name (format nil "autoanalyze-~a" table))))))

(defun %fts-path-candidate (rtype path)
  (let ((table (gethash rtype *resource-types*)))
    (when table
      (let ((name (format nil "~a_~a_tsv" table (%ident path))))
        (%make-index-candidate
         :name name :schema *schema* :table table
         :ddl (format nil "CREATE INDEX CONCURRENTLY IF NOT EXISTS ~a ON ~a.\"~a\" USING gin (to_tsvector('~a', jsonb_path_query_array(j, '$.~a.** ? (@.type() == \"string\")')::text))"
                      name *schema* table *text-search-config* path))))))

(defun %build-index (candidate)
  (handler-case
      (let ((conn (%maintenance-connection)))
        (unwind-protect
             (progn
               (cl-postgres:exec-query conn (index-candidate-ddl candidate))
               ;; ANALYZE, so that the planner has statistics for the new index
               (cl-postgres:exec-query
                conn (format nil "ANALYZE ~a.\"~a\""
                             (index-candidate-schema candidate)
                             (index-candidate-table candidate)))
               (sb-thread:with-mutex (*index-lock*)
                 (pushnew (%candidate-key candidate) *index-created*
                          :test #'equal))
               (format t "~&[autoindex] created ~a~%"
                       (index-candidate-name candidate)))
          (cl-postgres:close-database conn)))
    (error (c)
      (format t "~&[autoindex] failed ~a: ~a~%"
              (index-candidate-name candidate) c)
      (sb-thread:with-mutex (*index-lock*)
        (remhash (%candidate-key candidate) *index-inflight*)))))

(defun %table-rows (candidate)
  (let ((n (postmodern:with-connection *db-spec*
             (postmodern:query
              "SELECT reltuples::bigint FROM pg_class
               WHERE oid = ($1 || '.\"' || $2 || '\"')::regclass"
              (index-candidate-schema candidate)
              (index-candidate-table candidate) :single))))
    (max 0 (or n 0))))

(defun %note-index-candidate (candidate)
  (when (and *auto-index* candidate)
    (let ((name (%candidate-key candidate))
          (fire nil))
      (sb-thread:with-mutex (*index-lock*)
        (let ((n (1+ (gethash name *index-usage* 0))))
          (setf (gethash name *index-usage*) n)
          (when (and (>= n *auto-index-threshold*)
                     (not (gethash name *index-inflight*)))
            (setf (gethash name *index-inflight*) t
                  fire t))))
      (when fire
        (sb-thread:make-thread
         (lambda ()
           (handler-case
               (if (and (>= (%table-rows candidate)
                            *auto-index-min-rows*)
                        (not (%equivalent-index-exists-p candidate)))
                   (%build-index candidate)
                   ;; too small or already there: stays in the in-flight set, so it is
                   ;; not checked again
                   nil)
             (error (c)
               (format t "~&[autoindex] check failed ~a: ~a~%" name c)
               (sb-thread:with-mutex (*index-lock*)
                 (remhash name *index-inflight*)))))
         :name (format nil "autoindex-~a" name))))))

(defun %index-exists-p (schema name)
  (postmodern:with-connection *db-spec*
    (postmodern:query
     "SELECT 1 FROM pg_indexes WHERE schemaname=$2 AND indexname=$1"
     name schema :single)))

(defun %equivalent-index-exists-p (candidate)
  (or (%index-exists-p (index-candidate-schema candidate)
                       (index-candidate-name candidate))
      (let ((sig (index-candidate-signature candidate)))
        (and sig
             (postmodern:with-connection *db-spec*
               (postmodern:query
                "SELECT 1 FROM pg_indexes
                 WHERE schemaname=$3 AND tablename=$1
                   AND replace(indexdef, ' ', '') LIKE '%' || $2 || '%'
                 LIMIT 1"
                (index-candidate-table candidate)
                (remove #\Space sig)
                (index-candidate-schema candidate)
                :single))))))

(defun promote-content-column (rtype)
  (let ((table (or (gethash rtype *resource-types*)
                   (error "unknown resource type ~a" rtype))))
    (let ((conn (%maintenance-connection)))
      (unwind-protect
           (cl-postgres:exec-query
            conn (format nil "SELECT fhirabend.promote_content_column('~a', '~a')"
                         *schema* table))
        (cl-postgres:close-database conn)))
    (remhash (cons *schema* table) *content-column-cache*)
    (format t "~&[content] promoted ~a to content_text~%" table)
    table))

(defun auto-index-report ()
  (sb-thread:with-mutex (*index-lock*)
    (list :enabled *auto-index*
          :threshold *auto-index-threshold*
          :min-rows *auto-index-min-rows*
          :analyze *auto-analyze*
          :analyze-rows *auto-analyze-rows*
          :created (copy-list *index-created*)
          :counters (let ((out '()))
                      (maphash (lambda (k v)
                                 (when (>= v (max 1 (floor *auto-index-threshold* 5)))
                                   (push (cons k v) out)))
                               *index-usage*)
                      out))))
