;;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:fhirabend)

(defvar *auto-index* t)
(defvar *auto-index-threshold* 25)
(defvar *auto-index-min-rows* 5000)

(defstruct (index-candidate (:constructor %make-index-candidate))
  (name nil :type string :read-only t)   ; index + counter key
  (table nil :type string :read-only t)
  (ddl nil :type string :read-only t)    ; CREATE INDEX CONCURRENTLY …
  ;; core expression as PostgreSQL renders it in pg_get_indexdef, used
  ;; to detect an equivalent index under a different name
  (signature nil :type (or null string) :read-only t))

(defvar *index-usage* (make-hash-table :test #'equal))
(defvar *index-inflight* (make-hash-table :test #'equal))
(defvar *index-created* '())
(defvar *index-lock* (sb-thread:make-mutex :name "fhirabend-autoindex"))

(defun %ident (element)
  (string-downcase (remove-if-not #'alphanumericp element)))

(defun %index-candidate (rtype ptype path)
  (let ((table (gethash rtype *r4-types*)))
    (when (and table (%single-segment-p path))
      (flet ((cand (suffix ddl-body signature)
               (let ((name (format nil "~a_~a_~a" table (%ident path)
                                   suffix)))
                 (%make-index-candidate
                  :name name :table table :signature signature
                  :ddl (format nil "CREATE INDEX CONCURRENTLY IF NOT EXISTS ~a ON r4.\"~a\" ~a"
                               name table ddl-body)))))
        (ecase ptype
          (:token
           (cand "gin"
                 (format nil "USING gin ((j->'~a') jsonb_path_ops)" path)
                 (format nil "(j->'~a'::text)" path)))
          (:date
           (cand "c"
                 (format nil "(((j->>'~a') COLLATE \"C\"))" path)
                 (format nil "(j->>'~a'::text)" path)))
          (:reference
           (cand "ref"
                 (format nil "((j->'~a'->>'reference'))" path)
                 (format nil "(j->'~a'::text)->>'reference'::text" path)))
          (:string
           ;; trgm names are consistent, so the name check suffices
           (cand "trgm"
                 (format nil "USING gin ((jsonb_path_query_array(j, '$.~a.** ? (@.type() == \"string\")')::text) gin_trgm_ops)"
                         path)
                 nil))
          (:number
           (cand "num"
                 (format nil "(((j->>'~a')::numeric))" path)
                 (format nil "(j->>'~a'::text)" path))))))))

(defun %content-candidate (rtype)
  (let ((table (gethash rtype *r4-types*)))
    (when table
      (%make-index-candidate
       :name (format nil "~a_content_trgm" table) :table table
       :ddl (format nil "CREATE INDEX CONCURRENTLY IF NOT EXISTS ~a_content_trgm ON r4.\"~a\" USING gin ((jsonb_path_query_array(j, '$.** ? (@.type() == \"string\")')::text) gin_trgm_ops)"
                    table table)))))

(defun %build-index (candidate)
  (handler-case
      (destructuring-bind (db user password host &key (port 5432)) *db-spec*
        (let ((conn (cl-postgres:open-database db user password host port)))
          (unwind-protect
               (progn
                 (cl-postgres:exec-query conn (index-candidate-ddl candidate))
                 (sb-thread:with-mutex (*index-lock*)
                   (pushnew (index-candidate-name candidate) *index-created*
                            :test #'equal))
                 (format t "~&[autoindex] created ~a~%"
                         (index-candidate-name candidate)))
            (cl-postgres:close-database conn))))
    (error (c)
      (format t "~&[autoindex] failed ~a: ~a~%"
              (index-candidate-name candidate) c)
      (sb-thread:with-mutex (*index-lock*)
        (remhash (index-candidate-name candidate) *index-inflight*)))))

(defun %table-rows (table)
  (let ((n (postmodern:with-connection *db-spec*
             (postmodern:query
              "SELECT reltuples::bigint FROM pg_class
               WHERE oid = ('r4.\"' || $1 || '\"')::regclass"
              table :single))))
    (max 0 (or n 0))))

(defun %note-index-candidate (candidate)
  (when (and *auto-index* candidate)
    (let ((name (index-candidate-name candidate))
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
               (if (and (>= (%table-rows (index-candidate-table candidate))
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

(defun %index-exists-p (name)
  (postmodern:with-connection *db-spec*
    (postmodern:query
     "SELECT 1 FROM pg_indexes WHERE schemaname='r4' AND indexname=$1"
     name :single)))

(defun %equivalent-index-exists-p (candidate)
  (or (%index-exists-p (index-candidate-name candidate))
      (let ((sig (index-candidate-signature candidate)))
        (and sig
             (postmodern:with-connection *db-spec*
               (postmodern:query
                "SELECT 1 FROM pg_indexes
                 WHERE schemaname='r4' AND tablename=$1
                   AND replace(indexdef, ' ', '') LIKE '%' || $2 || '%'
                 LIMIT 1"
                (index-candidate-table candidate)
                (remove #\Space sig)
                :single))))))

(defun auto-index-report ()
  (sb-thread:with-mutex (*index-lock*)
    (list :enabled *auto-index*
          :threshold *auto-index-threshold*
          :min-rows *auto-index-min-rows*
          :created (copy-list *index-created*)
          :counters (let ((out '()))
                      (maphash (lambda (k v)
                                 (when (>= v (max 1 (floor *auto-index-threshold* 5)))
                                   (push (cons k v) out)))
                               *index-usage*)
                      out))))
