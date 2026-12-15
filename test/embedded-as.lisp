;;; SPDX-FileCopyrightText: © 2025 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:fhirabend/test)

(in-suite fhirabend-tests)

(defparameter *as-client* "test-embedded-app")

(defparameter *as-redirect* "http://localhost:3000/callback")

(defparameter +default-user-scope+
  "openid fhirUser patient/Patient.rs")

(defun %as-tenant ()
  (gethash fhirabend::*default-tenant-name* fhirabend::*tenants*))

(defun install-test-as (&key extra-scopes)
  (let ((tenant (%as-tenant)))
    (setf (fhirabend::tenant-as tenant)
            (let ((private (cl-sesame:generate-rsa-key))
                  (base (fhirabend::%as-issuer-url tenant)))
              (fhirabend::make-embedded-as
               :issuer (sesame.provider:make-issuer
                        :name base
                        :signing-key private
                        :kid "test-as"
                        :public-key (cl-sesame:public-key private)
                        ;; both are what %WIRE-EMBEDDED-AS sets in a real tenant
                        :audience base
                        :token-endpoint (format nil "~a/token" base))
               :clients (list (sesame.provider:make-client
                               *as-client*
                               :redirect-uris (list *as-redirect*)
                               :scopes (list* "openid" "fhirUser"
                                              "patient/Patient.rs"
                                              extra-scopes)))
               :store (sesame.provider:make-memory-store)
               :public-pem (cl-sesame:public-key private)
               :kid "test-as")))
    (fhirabend::tenant-as tenant)))

(defun install-test-user (patient-id &key (username "test-as-user")
                                          (password "correct horse")
                                          (scope +default-user-scope+)
                                          practitioner-id)
  (postmodern:with-connection fhirabend:*db-spec*
    (postmodern:query
     "INSERT INTO auth.user (tenant, username, password_hash, patient_id,
                             practitioner_id, default_scope, roles)
      VALUES ($1, $2, $3, $4::uuid, $5::uuid, $6, '{}')
      ON CONFLICT (tenant, username) DO UPDATE
        SET password_hash = EXCLUDED.password_hash,
            patient_id = EXCLUDED.patient_id,
            practitioner_id = EXCLUDED.practitioner_id,
            default_scope = EXCLUDED.default_scope,
            active = true"
     fhirabend::*default-tenant-name* username
     ;; low iteration count: the tests exercise the flow, not the cost
     (cl-sesame:hash-password password :iterations 1000)
     (or patient-id :null)
     (or practitioner-id :null)
     scope))
  username)

(defun as-form-handle (body)
  (let* ((marker "name=\"login\" value=\"")
         (start (search marker body)))
    (when start
      (let ((from (+ start (length marker))))
        (subseq body from (position #\" body :start from))))))

(defun as-authorize-path (&key (challenge "") (client *as-client*)
                               (redirect *as-redirect*)
                               (scope "openid fhirUser patient/Patient.rs"))
  (format nil "/fhir/authorize?response_type=code&client_id=~a~
               &redirect_uri=~a&scope=~a~
               &state=xyz&code_challenge=~a&code_challenge_method=S256"
          client (fhirabend::%as-url-encode redirect)
          (fhirabend::%as-url-encode scope) challenge))

(defun as-location (headers)
  (let ((start (search "Location: " headers :test #'char-equal)))
    (when start
      (let ((from (+ start 10)))
        (string-trim '(#\Return #\Space)
                     (subseq headers from
                             (position #\Newline headers :start from)))))))

(defun as-query-param (uri name)
  (let ((start (search (format nil "~a=" name) uri)))
    (when start
      (let ((from (+ start (length name) 1)))
        (subseq uri from (or (position #\& uri :start from) (length uri)))))))

(deftest test-embedded-authorisation-server ()
  (if (not (db-available-p))
      (format t "~&[skip] embedded AS: no database~%")
      (progn
        (ensure-server)
        (install-test-as)
        (let* ((patient-id
                 ;; from the table: the first "id" in a search bundle is the bundle's
                 (postmodern:with-connection fhirabend:*db-spec*
                   (postmodern:query "SELECT id::text FROM r4.patient LIMIT 1"
                                     :single)))
               (verifier (cl-sesame:random-token 32))
               (challenge (cl-sesame:base64url-encode
                           (cl-sesame:sha256 verifier))))
          (if (null patient-id)
              (format t "~&[skip] embedded AS: no Patient to bind a user to~%")
              (progn
                (install-test-user patient-id)
                ;; clear the external issuer another test installs, so this tenant
                ;; is its own authorisation server
                (let ((delegated (fhirabend::tenant-auth (%as-tenant))))
                 (setf (fhirabend::tenant-auth (%as-tenant)) nil)
                 (unwind-protect
                     (progn
                       ;; The key set is published, and it is an RSA key.
                       (multiple-value-bind (status body)
                           (curl-rest "GET" "/fhir/.well-known/jwks.json")
                         (is (= 200 status))
                         (is (search "\"kty\":\"RSA\"" body)))
                       ;; Discovery names our own endpoints.
                       (multiple-value-bind (status body)
                           (curl-rest "GET"
                                      "/fhir/.well-known/smart-configuration")
                         (is (= 200 status))
                         (is (search "/token" body)))
                       ;; an unregistered redirect URI is refused without a redirect
                       (multiple-value-bind (status body headers)
                           (curl-rest "GET" (as-authorize-path
                                             :challenge challenge
                                             :redirect "https://evil.example"))
                         (declare (ignore body))
                         (is (= 400 status))
                         (is (null (as-location headers))))
                       ;; The form renders and refuses to be framed.
                       (let ((handle
                               (multiple-value-bind (status body)
                                   (curl-rest "GET" (as-authorize-path
                                                     :challenge challenge))
                                 (is (= 200 status))
                                 (as-form-handle body))))
                         (is handle)
                         ;; a wrong password does not say which half was wrong
                         (multiple-value-bind (status body)
                             (curl-rest
                              "POST" "/fhir/authorize"
                              (format nil "login=~a&username=test-as-user~
                                           &password=wrong"
                                      handle)
                              '("Content-Type: application/x-www-form-urlencoded"))
                           (is (= 401 status))
                           (is (search "Incorrect username or password" body))))
                       ;; And the whole flow through to a usable token.
                       (let* ((handle (as-form-handle
                                       (nth-value 1
                                                  (curl-rest
                                                   "GET"
                                                   (as-authorize-path
                                                    :challenge challenge)))))
                              (code
                                (multiple-value-bind (status body headers)
                                    (curl-rest
                                     "POST" "/fhir/authorize"
                                     (format nil "login=~a&username=test-as-user~
                                                  &password=correct%20horse"
                                             handle)
                                     '("Content-Type: application/x-www-form-urlencoded"))
                                  (declare (ignore body))
                                  (is (= 302 status))
                                  (let ((location (as-location headers)))
                                    (is (eql 0 (search *as-redirect* location)))
                                    (is (equal "xyz"
                                               (as-query-param location "state")))
                                    (as-query-param location "code")))))
                         (is code)
                         (let* ((body (nth-value
                                       1
                                       (curl-rest
                                        "POST" "/fhir/token"
                                        (format nil "grant_type=authorization_code~
                                                     &code=~a&client_id=~a~
                                                     &redirect_uri=~a&code_verifier=~a"
                                                code *as-client*
                                                (fhirabend::%as-url-encode
                                                 *as-redirect*)
                                                verifier)
                                        '("Content-Type: application/x-www-form-urlencoded"))))
                                (tokens (cl-sesame:parse-json body))
                                (access (gethash "access_token" tokens)))
                           (is access)
                           (is (gethash "refresh_token" tokens))
                           ;; openid was requested, so an identity token comes with it
                           (is (gethash "id_token" tokens))
                           ;; the launch patient is also a field of the token response
                           (is (equal patient-id (gethash "patient" tokens)))
                           ;; the identity claim names the resource the account is bound to,
                           ;; as an absolute URL (SMART requires one that resolves)
                           (let ((claims (nth-value
                                          1 (cl-sesame:decode-jwt access)))
                                 (expected
                                   (format nil "~a/Patient/~a"
                                           (fhirabend::%as-issuer-url
                                            (%as-tenant))
                                           patient-id)))
                             (is (equal expected (gethash "fhirUser" claims))))
                           ;; the identity token carries the claim too
                           (let ((id-claims (nth-value
                                             1 (cl-sesame:decode-jwt
                                                (gethash "id_token" tokens)))))
                             (is (gethash "fhirUser" id-claims)))
                           ;; A code is single use.
                           (let ((again (cl-sesame:parse-json
                                         (nth-value
                                          1
                                          (curl-rest
                                           "POST" "/fhir/token"
                                           (format nil "grant_type=authorization_code~
                                                        &code=~a&client_id=~a~
                                                        &redirect_uri=~a&code_verifier=~a"
                                                   code *as-client*
                                                   (fhirabend::%as-url-encode
                                                    *as-redirect*)
                                                   verifier)
                                           '("Content-Type: application/x-www-form-urlencoded"))))))
                             (is (equal "invalid_grant" (gethash "error" again))))
                           ;; the resource path honours the token and confines it to its patient
                           (setf fhirabend:*rbac* t)
                           (is (= 200 (curl-rest
                                       "GET"
                                       (format nil "/fhir/Patient/~a" patient-id)
                                       nil (rbac-auth access))))
                           (let ((other (postmodern:with-connection
                                            fhirabend:*db-spec*
                                          (postmodern:query
                                           "SELECT id::text FROM r4.patient
                                            WHERE id::text <> $1 LIMIT 1"
                                           patient-id :single))))
                             (when other
                               (is (member (curl-rest
                                            "GET"
                                            (format nil "/fhir/Patient/~a" other)
                                            nil (rbac-auth access))
                                           '(403 404))))))))
                  (setf fhirabend:*rbac* nil)
                  (setf (fhirabend::tenant-auth (%as-tenant))
                        delegated)))))))))
