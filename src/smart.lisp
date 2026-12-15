;;; SPDX-FileCopyrightText: © 2024 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:fhirabend)

(defconstant +unix-epoch-universal+ 2208988800)

(defparameter *jwt-clock-skew* 60)

(defvar *jwks-cache* (make-hash-table :test #'equal))

(defvar *jwks-lock* (sb-thread:make-mutex :name "fhirabend-jwks"))

(defun %fetch-jwks (uri)
  (let* ((body (with-output-to-string (s)
                 (uiop:run-program
                  (list "curl" "-sf" "--max-time" "5" uri)
                  :output s)))
         (doc (jaysimd:parse body))
         (table (make-hash-table :test #'equal)))
    (loop for key across (or (gethash "keys" doc) #())
          do (when (and (equal "RSA" (gethash "kty" key))
                        (gethash "kid" key))
               (let ((pem (ignore-errors
                           (cl-sesame:jwk-public-key
                            (gethash "n" key) (gethash "e" key)))))
                 (when pem
                   (setf (gethash (gethash "kid" key) table) pem)))))
    table))

(defun %jwks-key (uri kid &key refresh)
  (flet ((lookup ()
           (let ((keys (gethash uri *jwks-cache*)))
             (and keys (gethash kid keys)))))
    (sb-thread:with-mutex (*jwks-lock*)
      (or (and (not refresh) (lookup))
          (progn (setf (gethash uri *jwks-cache*) (%fetch-jwks uri))
                 (lookup))))))

(defun %jwt-shaped-p (token)
  (= 2 (count #\. token)))

(defun %effective-auth ()
  (let ((configured (and *tenant* (tenant-auth *tenant*))))
    (if (and configured (gethash "issuer" configured))
        configured
        (%embedded-auth-config))))

(defun %jwt-key (token auth)
  (let ((published (gethash "publicKeys" auth))
        (configured (gethash "publicKey" auth)))
    (or (when published
          ;; a token naming a kid is verified against that key alone; one
          ;; naming none against the active key, never a retired one
          (let ((kid (let ((header (cl-sesame:decode-jwt token)))
                       (and header (gethash "kid" header)))))
            (if kid
                (cdr (assoc kid published :test #'equal))
                (cdr (first published)))))
        configured
        ;; DECODE-JWT answers NIL for a malformed token; that must be a
        ;; 401, not a signalled 400
        (let ((header (cl-sesame:decode-jwt token)))
          (when header
            (let ((kid (gethash "kid" header))
                  (uri (gethash "jwksUri" auth)))
              (and kid uri
                   (or (%jwks-key uri kid)
                       (%jwks-key uri kid :refresh t)))))))))

(defun %validate-jwt (token auth)
  (let ((key (%jwt-key token auth)))
    (when key
      (cl-sesame:verify-jwt token key
                            :issuer (gethash "issuer" auth)
                            :audience (or (gethash "audience" auth)
                                          (tenant-base-url *tenant*))
                            :skew *jwt-clock-skew*))))

(defun %jwt-sweep (tenant)
  (let ((now (get-universal-time))
        (meta (tenant-jwt-meta tenant)))
    (loop for token being the hash-keys of meta
            using (hash-value record)
          when (< (car record) now)
            do (let ((roles (gethash token (tenant-rbac-tokens tenant))))
                 (remhash token meta)
                 (remhash token (tenant-jwt-subs tenant))
                 (remhash token (tenant-rbac-tokens tenant))
                 (dolist (role roles)
                   (remhash role (tenant-rbac-roles tenant))
                   (loop for key being the hash-keys
                           of (tenant-rbac-plans tenant)
                         when (equal (first key) role)
                           do (remhash key (tenant-rbac-plans tenant))))))))

(defun %resolve-jwt (token)
  (let ((auth (%effective-auth)))
    (when (and auth (%jwt-shaped-p token))
      (let ((payload (%validate-jwt token auth)))
        (when payload
          (let* ((tenant *tenant*)
                 (role (format nil "jwt:~a"
                               (subseq (cl-sesame:base64url-encode
                                        (cl-sesame:sha256 token))
                                       0 16)))
                 (patient (gethash "patient" payload))
                 (grants (smart-scope-grants
                          (or (gethash "scope" payload) "")
                          :patient patient
                          :user-patient (%fhir-user-patient
                                         (gethash "fhirUser" payload))))
                 (exp-universal (+ (gethash "exp" payload)
                                   +unix-epoch-universal+)))
            (sb-thread:with-mutex (*rbac-lock*)
              (%jwt-sweep tenant)
              (setf (gethash role (tenant-rbac-roles tenant)) grants
                    (gethash token (tenant-rbac-tokens tenant))
                    (list role)
                    (gethash token (tenant-jwt-meta tenant))
                    (cons exp-universal patient))
              (let ((sub (gethash "sub" payload)))
                (when (stringp sub)
                  (setf (gethash token (tenant-jwt-subs tenant)) sub))))
            (list role)))))))

(defun %fhir-user-patient (fhir-user)
  (when (stringp fhir-user)
    (let* ((last (position #\/ fhir-user :from-end t))
           (type-start (and last (position #\/ fhir-user :from-end t
                                                         :end last))))
      (when (and last type-start
                 (string= "Patient" fhir-user
                          :start2 (1+ type-start) :end2 last))
        (subseq fhir-user (1+ last))))))

(defun %jwt-launch-patient (token)
  (let ((record (and token *tenant*
                     (gethash token (tenant-jwt-meta *tenant*)))))
    (cdr record)))

(setf *jwt-resolver* #'%resolve-jwt)

(defun %smart-configuration ()
  (let ((auth (%effective-auth)))
    (unless auth
      (fhir-error 404 "no authorisation server is configured for ~
                       this tenant"))
    (list :status 200 :reason "OK"
          :headers '(("Content-Type" . "application/json"))
          :body (format nil
                        "{\"issuer\":~s,~
                          \"authorization_endpoint\":~s,~
                          \"token_endpoint\":~s,~
                          \"jwks_uri\":~s,~
                          \"grant_types_supported\":[\"authorization_code\",~
                          \"refresh_token\",\"client_credentials\"],~
                          \"token_endpoint_auth_methods_supported\":~
                          [\"client_secret_basic\",\"client_secret_post\",~
                          \"private_key_jwt\"],~
                          \"token_endpoint_auth_signing_alg_values_supported\":~
                          [\"RS256\"],~
                          \"code_challenge_methods_supported\":[\"S256\"],~
                          \"capabilities\":[\"launch-standalone\",~
                          \"client-public\",~
                          \"client-confidential-symmetric\",~
                          \"client-confidential-asymmetric\",~
                          \"context-standalone-patient\",~
                          \"permission-offline\",~
                          \"permission-v1\",\"permission-v2\"]}"
                        (%json-escape (gethash "issuer" auth ""))
                        (%json-escape
                         (gethash "authorizationEndpoint" auth ""))
                        (%json-escape (gethash "tokenEndpoint" auth ""))
                        (%json-escape (gethash "jwksUri" auth ""))))))

(defun %cors-headers (origin &key preflight)
  (let* ((auth (and *tenant* (tenant-auth *tenant*)))
         (origins (and auth (gethash "corsOrigins" auth))))
    (when (and origin origins
               (find origin origins :test #'equal))
      (append
       (list (cons "Access-Control-Allow-Origin" origin)
             (cons "Vary" "Origin"))
       (if preflight
           (list (cons "Access-Control-Allow-Methods"
                       "GET, POST, PUT, DELETE, OPTIONS")
                 (cons "Access-Control-Allow-Headers"
                       "Authorization, Content-Type, Prefer, If-Match")
                 (cons "Access-Control-Max-Age" "86400"))
           (list (cons "Access-Control-Expose-Headers"
                       "Location, ETag")))))))
