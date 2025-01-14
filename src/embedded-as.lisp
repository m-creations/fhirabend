;;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:fhirabend)

(defparameter +signing-key-file+ "signing-key.pem")

(defstruct (embedded-as (:conc-name as-))
  (issuer nil :read-only t)
  (clients '() :read-only t)
  (store nil :read-only t)
  (public-pem nil :read-only t)
  (kid nil :read-only t))

(defun %as-key (tenant-dir)
  (let* ((path (merge-pathnames +signing-key-file+ tenant-dir))
         (existing (probe-file path)))
    (if existing
        (uiop:read-file-string existing)
        (multiple-value-bind (private public) (cl-sesame:generate-rsa-key)
          (declare (ignore public))
          (with-open-file (stream path :direction :output
                                       :if-does-not-exist :create
                                       :external-format :utf-8)
            (write-string private stream))
          ;; the key is the only secret in the tenant directory
          (ignore-errors
           (uiop:run-program (list "chmod" "600" (namestring path))))
          (format t "~&[auth] generated a signing key at ~a~%" path)
          private))))

(defun %as-clients (clients-json)
  (loop for entry across (or clients-json #())
        collect (sesame.provider:make-client
                 (gethash "id" entry)
                 :redirect-uris (coerce (or (gethash "redirectUris" entry)
                                            #())
                                        'list)
                 :scopes (coerce (or (gethash "scopes" entry) #()) 'list)
                 :confidential-p (and (gethash "confidential" entry) t)
                 :secret-hash (gethash "secretHash" entry))))

(defun %wire-embedded-as (tenant)
  (let ((clients (tenant-clients tenant)))
    (when clients
      (let* ((private (%as-key (tenant-directory tenant)))
             (public (cl-sesame:public-key private))
             ;; the key identifier is derived from the key itself
             (kid (subseq (cl-sesame:base64url-encode
                           (cl-sesame:sha256 public))
                          0 16)))
        (make-embedded-as
         :issuer (sesame.provider:make-issuer
                  :name (%as-issuer-url tenant)
                  :signing-key private
                  :kid kid)
         :clients (%as-clients clients)
         :store (sesame.provider:make-memory-store)
         :public-pem public
         :kid kid)))))

(defun %as-issuer-url (tenant)
  (or (tenant-base-url tenant)
      (format nil "~a~a" (or *public-url* "") (tenant-prefix tenant))))

(defun %tenant-as ()
  (and *tenant* (tenant-as *tenant*)))

(defstruct (auth-user (:conc-name user-))
  (username nil :read-only t)
  (password-hash nil :read-only t)
  (patient-id nil :read-only t)
  (practitioner-id nil :read-only t)
  (default-scope nil :read-only t)
  (roles '() :read-only t))

(defun %nullable (value)
  (unless (eq value :null) value))

(defun %row-user (row)
  (when row
    (destructuring-bind (username hash patient practitioner scope roles) row
      (make-auth-user :username username
                      :password-hash hash
                      :patient-id (%nullable patient)
                      :practitioner-id (%nullable practitioner)
                      :default-scope (%nullable scope)
                      :roles (coerce (or (%nullable roles) #()) 'list)))))

(defparameter +user-columns+
  "username, password_hash, patient_id::text,
   practitioner_id::text, default_scope, roles")

(defun %find-user (username)
  (when username
    (%row-user
     (postmodern:with-connection *db-spec*
       (postmodern:query
        (format nil "SELECT ~a FROM auth.user
                     WHERE tenant = $1 AND username = $2 AND active"
                +user-columns+)
        (tenant-name *tenant*) username :row)))))

(defvar *absent-user-hash* nil)

(defun %absent-user-hash ()
  (or *absent-user-hash*
      (setf *absent-user-hash*
            (cl-sesame:hash-password (cl-sesame:random-token)))))

(defun %authenticate (username password)
  (let* ((user (%find-user username))
         (hash (if user (user-password-hash user) (%absent-user-hash)))
         (ok (cl-sesame:verify-password (or password "") hash)))
    (and ok user)))

(defun %user-grants (user scope)
  (append
   ;; The scope path. The launch patient is the user's own patient
   ;; reference, so patient/ scopes compile to that compartment.
   (when scope
     (smart-scope-grants (format nil "~{~a~^ ~}" scope)
                         :patient (user-patient-id user)))
   ;; The role path, resolved exactly as a static token's roles are.
   (loop for role in (user-roles user)
         append (gethash role (tenant-rbac-roles *tenant*)))))

(defun %install-user-token (token user scope exp-universal)
  (let* ((tenant *tenant*)
         (role (format nil "as:~a"
                       (subseq (cl-sesame:base64url-encode
                                (cl-sesame:sha256 token))
                               0 16)))
         (grants (%user-grants user scope)))
    (sb-thread:with-mutex (*rbac-lock*)
      (%jwt-sweep tenant)
      (setf (gethash role (tenant-rbac-roles tenant)) grants
            (gethash token (tenant-rbac-tokens tenant)) (list role)
            (gethash token (tenant-jwt-meta tenant))
            (cons exp-universal (user-patient-id user))))
    role))
