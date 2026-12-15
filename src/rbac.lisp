;;; SPDX-FileCopyrightText: © 2023 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:fhirabend)

(defvar *rbac* nil)

(defvar *scope-miss-status* 404)

(defvar *write-denial-mode* :collect)

(defstruct (%grant (:constructor %make-grant (type ops scope read write)))
  (type "*" :type string)   ; resource type or "*"
  (ops '() :type list)      ; keywords
  (scope nil)               ; criteria query string or NIL (all rows)
  (read :all)               ; :all or list of element paths
  (write :all))

(defparameter *rbac-ops*
  '(("create" . :create) ("read" . :read) ("update" . :update)
    ("delete" . :delete) ("search" . :search) ("history" . :history)
    ("system" . :system)))

(defvar *rbac-lock* (sb-thread:make-mutex :name "fhirabend-rbac"))

(defvar *jwt-resolver* nil)

(defun %jwt-expired-p (token)
  (let ((record (and *tenant*
                     (gethash token (tenant-jwt-meta *tenant*)))))
    (and record (< (car record) (get-universal-time)))))

;;; Roles, tokens and compiled plans live in the TENANT struct: a
;;; plan compiled for one tenant must never serve another.

(defun %parse-grant (g)
  (flet ((paths (key)
           (let ((v (gethash key g)))
             (if v (coerce v 'list) :all))))
    (%make-grant (or (gethash "type" g) "*")
                 (map 'list
                      (lambda (op)
                        (or (cdr (assoc op *rbac-ops* :test #'equal))
                            (error "unknown operation ~s in grant" op)))
                      (or (gethash "ops" g) #()))
                 (gethash "scope" g)
                 (paths "read")
                 (paths "write"))))

(defun %rbac-reload-tenant (tenant)
  (postmodern:with-connection *db-spec*
    (let ((roles (postmodern:query
                  "SELECT name, grants::text FROM auth.role
                   WHERE tenant = $1" (tenant-name tenant)))
          (tokens (postmodern:query
                   "SELECT token, roles FROM auth.token
                    WHERE tenant = $1" (tenant-name tenant)))
          ;; grants carried by stored Consent resources merge in by role name
          (consent (%consent-grants))
          (role-table (tenant-rbac-roles tenant))
          (token-table (tenant-rbac-tokens tenant)))
      (sb-thread:with-mutex (*rbac-lock*)
        (clrhash role-table)
        (clrhash token-table)
        (clrhash (tenant-rbac-plans tenant))
        (loop for (name grants) in roles
              do (setf (gethash name role-table)
                       (map 'list #'%parse-grant
                            (jaysimd:parse grants))))
        (loop for role being the hash-keys of consent
                using (hash-value grants)
              do (setf (gethash role role-table)
                       (append (gethash role role-table) grants)))
        (loop for (token role-names) in tokens
              do (setf (gethash token token-table)
                       (sort (coerce role-names 'list) #'string<)))
        (values (hash-table-count role-table)
                (hash-table-count token-table))))))

(defun rbac-reload ()
  (loop for tenant being the hash-values of *tenants*
        do (with-tenant (tenant) (%rbac-reload-tenant tenant)))
  (hash-table-count *tenants*))

(defun %trie-insert (node segments)
  (destructuring-bind (seg . rest) segments
    (if (or (null rest) (equal (first rest) "*"))
        (setf (gethash seg node) t)
        (let ((child (gethash seg node)))
          (unless (eq child t)          ; whole subtree already granted
            (unless (hash-table-p child)
              (setf child (make-hash-table :test #'equal)
                    (gethash seg node) child))
            (%trie-insert child rest))))))

(defparameter *trie-implicit-keys* '("resourceType" "id" "meta"))

(defun %union-trie (grants ops key-fn)
  (let ((relevant (remove-if-not
                   (lambda (g) (intersection ops (%grant-ops g)))
                   grants)))
    (cond ((null relevant) nil)         ; op gate denies before tries matter
          ((some (lambda (g)
                   (let ((paths (funcall key-fn g)))
                     (or (eq paths :all)
                         (member "*" paths :test #'equal))))
                 relevant)
           :all)
          (t (let ((trie (make-hash-table :test #'equal)))
               (dolist (key *trie-implicit-keys*)
                 (setf (gethash key trie) t))
               (dolist (g relevant)
                 (dolist (path (funcall key-fn g))
                   (%trie-insert trie (%split-string path #\.))))
               trie)))))

(defstruct (%rbac-plan (:conc-name %plan-))
  (ops nil)         ; hash op -> :unrestricted | list of scope strings
  (read-trie nil)   ; :all | trie | NIL
  (write-trie nil))

(defun %build-plan (roles rtype)
  (let ((grants (loop for role in roles
                      append (remove-if-not
                              (lambda (g)
                                (or (equal (%grant-type g) "*")
                                    (equal (%grant-type g) rtype)))
                              (gethash role (tenant-rbac-roles
                                             *tenant*)))))
        (ops (make-hash-table)))
    (loop for (nil . op) in *rbac-ops*
          do (let ((matching (remove-if-not
                              (lambda (g) (member op (%grant-ops g)))
                              grants)))
               (when matching
                 (setf (gethash op ops)
                       (if (some (lambda (g) (null (%grant-scope g)))
                                 matching)
                           :unrestricted
                           (mapcar #'%grant-scope matching))))))
    (make-%rbac-plan
     :ops ops
     :read-trie (%union-trie grants '(:read :search :history) #'%grant-read)
     :write-trie (%union-trie grants '(:create :update) #'%grant-write))))

(defun %bearer-token (header)
  (when (and header (> (length header) 7)
             (string-equal "Bearer " header :end2 7))
    (subseq header 7)))

(defun %rbac-plan (rtype)
  (when *rbac*
    (let ((roles (and *request-token* *tenant*
                      (not (%jwt-expired-p *request-token*))
                      (or (gethash *request-token*
                                   (tenant-rbac-tokens *tenant*))
                          ;; the JWT step: validate, compile scopes, cache
                          (and *jwt-resolver*
                               (funcall *jwt-resolver*
                                        *request-token*))))))
      (unless roles
        (fhir-error 401 "authentication required"))
      (let ((key (list (format nil "~{~a~^,~}" roles) rtype))
            (plans (tenant-rbac-plans *tenant*)))
        (sb-thread:with-mutex (*rbac-lock*)
          (or (gethash key plans)
              (setf (gethash key plans)
                    (%build-plan roles rtype))))))))

(defun %rbac-require (plan op rtype)
  (when (and plan (not (gethash op (%plan-ops plan))))
    (fhir-error 403 "~(~a~) on ~a not permitted" op rtype)))

(defun %rbac-require-system ()
  (let ((plan (%rbac-plan "*")))
    (%rbac-require plan :system "system endpoints")))

(defun %plan-masked-p (plan)
  (let ((trie (and plan (%plan-read-trie plan))))
    (and trie (not (eq trie :all)) trie)))

(defun %trie-covers-path-p (trie path)
  (or (eq trie :all)
      (loop with node = trie
            for seg in (%split-string path #\.)
            do (let ((entry (gethash seg node)))
                 (cond ((eq entry t) (return t))
                       ((hash-table-p entry) (setf node entry))
                       (t (return nil))))
            finally (return nil))))

(defun %rbac-gate-search-param (plan rtype name paths)
  (let ((trie (%plan-masked-p plan)))
    (when trie
      (dolist (path paths)
        (unless (%trie-covers-path-p trie path)
          (fhir-error 403 "search parameter ~a touches ~a.~a outside ~
                           the granted read paths" name rtype path))))))

(defun %rbac-scope-clause (plan op rtype qb col)
  (let ((scopes (and plan (gethash op (%plan-ops plan)))))
    (when (and scopes (not (eq scopes :unrestricted)))
      (format nil "(~{~a~^ OR ~})"
              (mapcar (lambda (scope)
                        (%compile-scope qb col rtype scope))
                      scopes)))))

(defun %compile-scope (qb col rtype scope)
  (let ((pairs (%parse-query-string scope))
        (clauses '()))
    (unless pairs
      (fhir-error 500 "unparsable scope ~s in a grant for ~a"
                  scope rtype))
    (loop for (name . value) in pairs
          do (when (or (find #\. name)
                       (and (plusp (length name))
                            (char= (char name 0) #\_)
                            (not (equal name "_id"))))
               (fhir-error 500 "scope parameter ~a not allowed ~
                                (criteria are simple parameters only)"
                           name))
             (if (equal name "_id")
                 ;; the Patient row of a patient compartment is scoped by id
                 (push (%compile-id-clause
                        qb (%split-fhir-values value #\,))
                       clauses)
                 (let* ((colon (position #\: name))
                        (code (if colon (subseq name 0 colon) name))
                        (modifier (when colon (subseq name (1+ colon)))))
                   (push (%compile-simple-clause qb col rtype code
                                                 modifier value)
                         clauses))))
    (format nil "(~{~a~^ AND ~})" (nreverse clauses))))

(defun %rbac-check-scope (plan op rtype table id)
  (let* ((qb (make-%query-builder))
         (id-ph (%qp qb id "uuid"))
         (clause (%rbac-scope-clause plan op rtype qb "r.j")))
    (when clause
      (unless (%dynamic-query
               (format nil "SELECT 1 FROM ~a r ~
                            WHERE r.id = ~a AND ~a"
                       (%qtable table) id-ph clause)
               (nreverse (%qb-params qb)))
        (fhir-error 403 "stored ~a is outside the granted row scope"
                    rtype)))))

(defun %rbac-scope-miss (plan rtype table id)
  (declare (ignorable plan))
  (if (and (= *scope-miss-status* 403)
           (postmodern:query
            (format nil "SELECT 1 FROM ~a WHERE id = $1"
                    (%qtable table))
            id :single))
      (fhir-error 403 "~a/~a is outside the granted row scope"
                  rtype id)
      (fhir-error 404 "~a/~a not found" rtype id)))

(defun %rbac-validate-write (plan rtype root &optional stored-equal)
  (let ((trie (and plan (%plan-write-trie plan))))
    (when (and trie (not (eq trie :all)))
      (let ((violations '()))
        (labels ((violate (path node)
                   (let ((segs (reverse path)))
                     (unless (and stored-equal
                                  (funcall stored-equal segs node))
                       (let ((name (format nil "~a~{.~a~}" rtype segs)))
                         (when (eq *write-denial-mode* :fail-fast)
                           (fhir-error 403 "write to ~a not permitted"
                                       name))
                         (push name violations)))))
                 (walk (node trie-node path)
                   ;; NODE is a container whose members TRIE-NODE
                   ;; restricts
                   (ecase (jaysimd:json-type node)
                     (:object
                      (jaysimd:map-json-object
                       (lambda (key child)
                         (let ((entry (gethash key trie-node)))
                           (cond
                             ((eq entry t)) ; whole subtree granted
                             ((hash-table-p entry)
                              (case (jaysimd:json-type child)
                                ((:object :array)
                                 (walk child entry (cons key path)))
                                ;; scalar where only sub-elements are granted: itself not granted
                                (t (violate (cons key path) child))))
                             (t (violate (cons key path) child)))))
                       node))
                     (:array
                      (let ((i -1))
                        (jaysimd:map-json-array
                         (lambda (element)
                           (incf i)
                           (case (jaysimd:json-type element)
                             ((:object :array)
                              (walk element trie-node
                                    (cons (princ-to-string i) path)))
                             ;; scalar in an array where only sub-elements are granted
                             (t (violate (cons (princ-to-string i)
                                               path)
                                         element))))
                         node))))))
          (walk root trie '()))
        (when violations
          (fhir-error 403 "write to ~{~a~^, ~} not permitted"
                      (nreverse violations)))))))

(defun %rbac-stored-equal (table id)
  (lambda (segments node)
    (eq t (postmodern:query
           (format nil "SELECT (j #> $2::text[]) = binary_jsonb($3) ~
                        FROM ~a WHERE id = $1" (%qtable table))
           id
           (coerce segments 'vector)
           (jaysimd:serialize-jsonb-node node)
           :single))))
