;;; SPDX-FileCopyrightText: © 2025 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:fhirabend)

(defparameter +signing-key-file+ "signing-key.pem")

(defparameter +retired-key-pattern+ "retired-*.pem")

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

(defun %as-client-keys (entry)
  (loop for key across (or (gethash "keys" (or (gethash "jwks" entry)
                                               (make-hash-table :test #'equal)))
                           #())
        for kid = (gethash "kid" key)
        for pem = (and kid (equal "RSA" (gethash "kty" key))
                       (ignore-errors
                        (cl-sesame:jwk-public-key (gethash "n" key)
                                                  (gethash "e" key))))
        when pem collect (cons kid pem)))

(defun %as-clients (clients-json)
  (loop for entry across (or clients-json #())
        collect (sesame.provider:make-client
                 (gethash "id" entry)
                 :redirect-uris (coerce (or (gethash "redirectUris" entry)
                                            #())
                                        'list)
                 :scopes (coerce (or (gethash "scopes" entry) #()) 'list)
                 :confidential-p (and (gethash "confidential" entry) t)
                 :secret-hash (gethash "secretHash" entry)
                 :keys (%as-client-keys entry)
                 :grant-types
                 (let ((declared (gethash "grantTypes" entry)))
                   (if declared
                       (coerce declared 'list)
                       sesame.provider:+interactive-grant-types+))
                 ;; absent means required
                 :require-pkce (multiple-value-bind (value present)
                                   (gethash "requirePkce" entry)
                                 (if present (and value t) t)))))

(defun %as-kid (public-pem)
  (multiple-value-bind (modulus exponent)
      (cl-sesame:rsa-public-parameters public-pem)
    (subseq (cl-sesame:base64url-encode
             (cl-sesame:sha256 (concatenate '(vector (unsigned-byte 8))
                                            modulus exponent)))
            0 16)))

(defun %as-retired-keys (tenant-dir)
  (loop for path in (directory (merge-pathnames +retired-key-pattern+
                                                tenant-dir))
        for text = (ignore-errors (uiop:read-file-string path))
        for privatep = (and text (search "PRIVATE KEY" text))
        for public = (and text
                          (ignore-errors
                           (if privatep
                               (cl-sesame:public-key text)
                               text)))
        when public
          collect (progn
                    (when privatep
                      (format t "~&[auth] ~a still holds a private key. ~
                                 A retired key only ever needs its ~
                                 public half; replace the file with ~
                                 that. And a key that may have leaked ~
                                 must be deleted rather than retired ~
                                 -- a retired key is still trusted to ~
                                 verify.~%"
                              path))
                    (cons (%as-kid public) public))))

(defun %wire-embedded-as (tenant)
  (let ((clients (tenant-clients tenant)))
    (when clients
      (let* ((private (%as-key (tenant-directory tenant)))
             (public (cl-sesame:public-key private))
             (kid (%as-kid public))
             (base (%as-issuer-url tenant)))
        (make-embedded-as
         :issuer (sesame.provider:make-issuer
                  :name base
                  :signing-key private
                  :kid kid
                  :public-key public
                  :retired-keys (%as-retired-keys (tenant-directory tenant))
                  ;; the audience of an access token is this server's own base URL
                  :audience base
                  :token-endpoint (format nil "~a/token" base))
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

(defun %user-compartment (user)
  (unless (user-practitioner-id user)
    (user-patient-id user)))

(defun %user-scope-p (scope)
  (let ((slash (position #\/ scope)))
    (and slash (string= "user" scope :end2 slash))))

(defun %user-grants (user scope)
  (append
   ;; The scope path. The launch patient is the user's own patient
   ;; reference, so patient/ scopes compile to that compartment.
   (let ((scope (if (or (user-patient-id user) (user-practitioner-id user))
                    scope
                    ;; an account with no FHIR identity gets nothing from a user/ scope;
                    ;; roles named by the account still apply
                    (remove-if #'%user-scope-p scope))))
     (when scope
       (smart-scope-grants (format nil "~{~a~^ ~}" scope)
                           :patient (user-patient-id user)
                           :user-patient (%user-compartment user))))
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
            (cons exp-universal (user-patient-id user))
            (gethash token (tenant-jwt-subs tenant))
            (user-username user)))
    role))
