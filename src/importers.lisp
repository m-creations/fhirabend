;;; SPDX-FileCopyrightText: © 2023 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:fhirabend)

(defun %compartment-criteria (rtype patient-id)
  (cond ((equal rtype "Patient") (format nil "_id=~a" patient-id))
        ((%search-param rtype "patient")
         (format nil "patient=Patient/~a" patient-id))
        (t nil)))

(defun %smart-ops (perms)
  (cond ((equal perms "read") '(:read :history :search))
        ((equal perms "write") '(:create :update :delete))
        ((equal perms "*") '(:create :read :update :delete
                             :search :history))
        (t (loop for ch across perms
                 append (ecase ch
                          (#\c '(:create))
                          (#\r '(:read :history))
                          (#\u '(:update))
                          (#\d '(:delete))
                          (#\s '(:search)))))))

(defun %parse-smart-scope (scope)
  (let ((slash (position #\/ scope)))
    (when slash
      (let ((context (subseq scope 0 slash))
            (rest (subseq scope (1+ slash))))
        (when (member context '("patient" "user" "system")
                      :test #'equal)
          (let ((dot (position #\. rest)))
            (unless dot
              ;; "launch" contexts are filtered above; a resource scope without
              ;; "." is malformed
              (fhir-error 400 "malformed SMART scope ~a" scope))
            (let ((query-pos (position #\? rest)))
              (values context
                      (subseq rest 0 dot)
                      (subseq rest (1+ dot) query-pos)
                      (when query-pos
                        (subseq rest (1+ query-pos)))))))))))

(defun smart-scope-grants (scopes &key patient user-patient)
  (let ((grants '()))
    (flet ((add (rtype ops query compartment)
             (push (%make-grant rtype ops
                                (cond ((and query compartment)
                                       (format nil "~a&~a"
                                               query compartment))
                                      (t (or query compartment)))
                                :all :all)
                   grants)))
      (dolist (scope (remove "" (%split-string scopes #\Space)
                             :test #'equal))
        (multiple-value-bind (context rtype perms query)
            (%parse-smart-scope scope)
          (when context
            (let ((ops (%smart-ops perms))
                  ;; the patient this scope is confined to: never for system/, for
                  ;; user/ only when the account is itself a patient
                  (compartment (cond ((equal context "patient")
                                      (or patient
                                          (fhir-error
                                           400
                                           "patient-context scope ~a ~
                                            without a launch patient"
                                           scope)))
                                     ((equal context "user") user-patient)
                                     (t nil))))
              (cond
                ((null compartment)
                 (add rtype ops query nil))
                ((equal rtype "*")
                 (loop for rt being the hash-keys of *resource-types*
                       do (let ((c (%compartment-criteria rt compartment)))
                            (when c (add rt ops query c)))))
                (t
                 (let ((c (%compartment-criteria rtype compartment)))
                   (when c (add rtype ops query c))))))))))
    (nreverse grants)))

(defun %grant-json (g)
  (with-output-to-string (s)
    (format s "{\"type\":~s,\"ops\":[~{~s~^,~}]"
            (%grant-type g)
            (mapcar (lambda (op) (string-downcase (symbol-name op)))
                    (%grant-ops g)))
    (when (%grant-scope g)
      (format s ",\"scope\":~s" (%grant-scope g)))
    (flet ((paths (key value)
             (unless (eq value :all)
               (format s ",~s:[~{~s~^,~}]" key value))))
      (paths "read" (%grant-read g))
      (paths "write" (%grant-write g)))
    (write-string "}" s)))

(defun install-smart-token (token scopes &key patient
                                              (tenant *default-tenant-name*))
  (let* ((struct (or (gethash tenant *tenants*)
                     (error "unknown tenant ~a" tenant)))
         (role (format nil "smart:~a" token))
         (grants (with-tenant (struct)
                   (smart-scope-grants scopes :patient patient))))
    (postmodern:with-connection *db-spec*
      (postmodern:query
       "INSERT INTO auth.role (tenant, name, grants)
        VALUES ($3, $1, $2::jsonb)
        ON CONFLICT (tenant, name) DO UPDATE
          SET grants = EXCLUDED.grants"
       role
       (format nil "[~{~a~^,~}]" (mapcar #'%grant-json grants))
       tenant)
      (postmodern:query
       "INSERT INTO auth.token (tenant, token, roles)
        VALUES ($3, $1, ARRAY[$2])
        ON CONFLICT (tenant, token) DO UPDATE
          SET roles = EXCLUDED.roles"
       token role tenant))
    (rbac-reload)
    role))

(defparameter *consent-role-system* "http://fhirabend.org/fhir/roles")
(defparameter *consent-paths-extension*
  "http://fhirabend.org/fhir/element-paths")

(defun %consent-provision-grants (patient-id provision)
  (flet ((str (x key) (and (hash-table-p x) (gethash key x))))
    (when (and (hash-table-p provision)
               (equal "permit" (str provision "type"))
               (null (gethash "provision" provision)))
      (let ((roles '()) (types '()) (ops '()) (paths :all))
        (loop for actor across (or (gethash "actor" provision) #())
              do (let* ((ref (str actor "reference"))
                        (ident (str ref "identifier")))
                   (when (equal (str ident "system")
                                *consent-role-system*)
                     (push (str ident "value") roles))))
        (loop for class across (or (gethash "class" provision) #())
              do (let ((code (str class "code")))
                   (when (and code (gethash code *resource-types*))
                     (push code types))))
        (loop for action across (or (gethash "action" provision) #())
              do (loop for coding across (or (gethash "coding" action)
                                             #())
                       do (let ((code (str coding "code")))
                            (cond ((equal code "access")
                                   (setf ops (union ops '(:read :search
                                                          :history))))
                                  ((equal code "correct")
                                   (setf ops (union ops '(:create
                                                          :update))))))))
        (unless ops (setf ops '(:read :search :history)))
        (loop for ext across (or (gethash "extension" provision) #())
              do (when (equal (str ext "url") *consent-paths-extension*)
                   (let ((v (str ext "valueString")))
                     (when v
                       (setf paths (%split-string v #\,))))))
        (when (and roles types)
          (loop for rtype in types
                for criteria = (%compartment-criteria rtype patient-id)
                when criteria
                  append (loop for role in roles
                               collect (cons role
                                             (%make-grant
                                              rtype ops criteria
                                              paths paths)))))))))

(defun %consent-grants ()
  (let ((by-role (make-hash-table :test #'equal)))
    (dolist (row (ignore-errors
                  (postmodern:query
                   (format nil "SELECT j::text FROM ~a ~
                                WHERE j->>'status' = 'active'"
                           (%qtable (gethash "Consent"
                                             *resource-types*))))))
      (let* ((consent (jaysimd:parse (first row)))
             (patient-ref (let ((p (gethash "patient" consent)))
                            (and (hash-table-p p)
                                 (gethash "reference" p))))
             (provision (gethash "provision" consent)))
        (when (and patient-ref
                   (eql 0 (search "Patient/" patient-ref)))
          (let ((patient-id (subseq patient-ref 8)))
            (when (%uuid-string-p patient-id)
              (dolist (entry (%consent-provision-grants patient-id
                                                        provision))
                (push (cdr entry)
                      (gethash (car entry) by-role))))))))
    by-role))
