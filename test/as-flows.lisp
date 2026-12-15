;;; SPDX-FileCopyrightText: © 2025 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:fhirabend/test)

(in-suite fhirabend-tests)

(defparameter *backend-client* "test-backend-loader")

(defvar *backend-key* nil)

(defun backend-key ()
  (or *backend-key*
      (setf *backend-key* (multiple-value-list (cl-sesame:generate-rsa-key)))))

(defun install-backend-client ()
  (let* ((tenant (%as-tenant))
         (as (fhirabend::tenant-as tenant)))
    (setf (fhirabend::tenant-as tenant)
          (fhirabend::make-embedded-as
           :issuer (fhirabend::as-issuer as)
           :store (fhirabend::as-store as)
           :public-pem (fhirabend::as-public-pem as)
           :kid (fhirabend::as-kid as)
           :clients (cons (sesame.provider:make-client
                           *backend-client*
                           :scopes '("system/Patient.rs")
                           :confidential-p t
                           :grant-types '("client_credentials")
                           :keys (list (cons "backend-key-1"
                                             (second (backend-key)))))
                          (fhirabend::as-clients as))))
    (fhirabend::tenant-as tenant)))

(defun backend-assertion (&key (audience nil) (jti (cl-sesame:random-token 16)))
  (let ((issued-at (cl-sesame:now))
        (endpoint (or audience
                      (format nil "~a/token"
                              (fhirabend::%as-issuer-url (%as-tenant))))))
    (cl-sesame:encode-jwt (list (cons "iss" *backend-client*)
                                (cons "sub" *backend-client*)
                                (cons "aud" endpoint)
                                (cons "jti" jti)
                                (cons "iat" issued-at)
                                (cons "exp" (+ issued-at 300)))
                          (first (backend-key))
                          :kid "backend-key-1")))

(defun post-token (body)
  (multiple-value-bind (status text)
      (curl-rest "POST" "/fhir/token" body
                 '("Content-Type: application/x-www-form-urlencoded"))
    (values status (cl-sesame:parse-json text))))

(defun backend-token-request (&key (assertion (backend-assertion))
                                   (scope "system/Patient.rs")
                                   (grant-type "client_credentials"))
  (post-token
   (format nil "grant_type=~a&client_id=~a&scope=~a~
                &client_assertion_type=~a&client_assertion=~a"
           grant-type *backend-client* (url-encode scope)
           (url-encode sesame.provider:+jwt-bearer-assertion-type+)
           (or assertion ""))))

(deftest test-backend-services ()
  (if (not (db-available-p))
      (format t "~&[skip] backend services: no database~%")
      (progn
        (ensure-server)
        (install-test-as)
        (install-backend-client)
        (let ((delegated (fhirabend::tenant-auth (%as-tenant))))
          (setf (fhirabend::tenant-auth (%as-tenant)) nil)
          (unwind-protect
               (progn
                 ;; discovery advertises the grant and its client authentication
                 (multiple-value-bind (status body)
                     (curl-rest "GET" "/fhir/.well-known/openid-configuration")
                   (is (= 200 status))
                   (is (search "client_credentials" body))
                   (is (search "private_key_jwt" body)))
                 ;; The grant itself.
                 (multiple-value-bind (status tokens) (backend-token-request)
                   (is (= 200 status))
                   (let ((access (gethash "access_token" tokens)))
                     (is access)
                     ;; no refresh token: the client holds the key and can ask again
                     (is (null (gethash "refresh_token" tokens)))
                     ;; No identity token: there is no identity.
                     (is (null (gethash "id_token" tokens)))
                     (is (equal "system/Patient.rs" (gethash "scope" tokens)))
                     ;; the token works against the resource path
                     (setf fhirabend:*rbac* t)
                     (is (= 200 (curl-rest "GET" "/fhir/Patient?_count=1"
                                           nil (rbac-auth access))))
                     ;; confined to the scopes it asked for: Observation is not readable
                     (is (member (curl-rest "GET" "/fhir/Observation?_count=1"
                                            nil (rbac-auth access))
                                 '(403 404)))
                     (setf fhirabend:*rbac* nil)))
                 ;; a replayed assertion is refused
                 (let ((assertion (backend-assertion)))
                   (is (= 200 (backend-token-request :assertion assertion)))
                   (is (= 401 (backend-token-request :assertion assertion))))
                 ;; an assertion addressed to another authorisation server is refused
                 (is (= 401 (backend-token-request
                             :assertion (backend-assertion
                                         :audience "https://other.example/token"))))
                 ;; the interactive client is not registered for this grant
                 (multiple-value-bind (status body)
                     (post-token (format nil "grant_type=client_credentials~
                                              &client_id=~a&scope=openid"
                                         *as-client*))
                   ;; 400, not 401: the grant is not allowed for this client; only
                   ;; invalid_client is a 401
                   (is (= 400 status))
                   (is (equal "unauthorized_client" (gethash "error" body)))))
            (setf fhirabend:*rbac* nil)
            (setf (fhirabend::tenant-auth (%as-tenant)) delegated))))))

(deftest test-userinfo-and-prompt-none ()
  (if (not (db-available-p))
      (format t "~&[skip] userinfo: no database~%")
      (progn
        (ensure-server)
        (install-test-as)
        (let ((patient-id (postmodern:with-connection fhirabend:*db-spec*
                            (postmodern:query
                             "SELECT id::text FROM r4.patient LIMIT 1"
                             :single)))
              (delegated (fhirabend::tenant-auth (%as-tenant))))
          (if (null patient-id)
              (format t "~&[skip] userinfo: no Patient to bind a user to~%")
              (progn
                (install-test-user patient-id)
                (setf (fhirabend::tenant-auth (%as-tenant)) nil)
                (unwind-protect
                     (let ((access (as-access-token patient-id)))
                       (is access)
                       ;; discovery advertises it
                       (is (search "userinfo_endpoint"
                                   (nth-value
                                    1 (curl-rest
                                       "GET"
                                       "/fhir/.well-known/openid-configuration"))))
                       ;; the subject is the one the identity token named
                       (multiple-value-bind (status body)
                           (curl-rest "GET" "/fhir/userinfo" nil
                                      (rbac-auth access))
                         (is (= 200 status))
                         (let ((claims (cl-sesame:parse-json body)))
                           (is (equal patient-id (gethash "sub" claims)))
                           (is (gethash "fhirUser" claims))))
                       ;; without a token, or with rubbish: 401 and the header the
                       ;; specification asks for, not a FHIR OperationOutcome
                       (multiple-value-bind (status body headers)
                           (curl-rest "GET" "/fhir/userinfo")
                         (declare (ignore body))
                         (is (= 401 status))
                         (is (search "WWW-Authenticate" headers
                                     :test #'char-equal)))
                       (is (= 401 (curl-rest "GET" "/fhir/userinfo" nil
                                             (rbac-auth "not-a-token"))))
                       ;; prompt=none: there is no session, so the answer is an error, not
                       ;; the login form
                       (multiple-value-bind (status body headers)
                           (curl-rest "GET" (format nil "~a&prompt=none"
                                                    (as-authorize-path)))
                         (declare (ignore body))
                         (is (= 302 status))
                         (let ((location (as-location headers)))
                           (is (search "error=login_required" location))
                           (is (search "state=xyz" location))))
                       ;; a signed request object is not implemented and is refused
                       (let ((location
                               (as-location
                                (nth-value 2 (curl-rest
                                              "GET"
                                              (format nil "~a&request=eyJ.x.y"
                                                      (as-authorize-path)))))))
                         (is (search "error=request_not_supported" location))))
                  (setf (fhirabend::tenant-auth (%as-tenant)) delegated))))))))

(defun as-access-token (patient-id &key (scope +default-user-scope+))
  (declare (ignore patient-id))
  (let* ((verifier (cl-sesame:random-token 32))
         (challenge (cl-sesame:base64url-encode (cl-sesame:sha256 verifier)))
         (handle (as-form-handle
                  (nth-value 1 (curl-rest
                                "GET" (as-authorize-path :challenge challenge
                                                         :scope scope)))))
         (location (as-location
                    (nth-value
                     2 (curl-rest
                        "POST" "/fhir/authorize"
                        (format nil "login=~a&username=test-as-user~
                                     &password=correct%20horse"
                                handle)
                        '("Content-Type: application/x-www-form-urlencoded")))))
         (code (as-query-param location "code")))
    (gethash "access_token"
             (nth-value 1
                        (post-token
                         (format nil "grant_type=authorization_code&code=~a~
                                      &client_id=~a&redirect_uri=~a~
                                      &code_verifier=~a"
                                 code *as-client*
                                 (fhirabend::%as-url-encode *as-redirect*)
                                 verifier))))))

(deftest test-a-patient-account-is-confined-by-its-user-scopes ()
  (let* ((user (fhirabend::make-auth-user
                :username "someone" :password-hash "x"
                :patient-id "11111111-1111-1111-1111-111111111111"))
         (grants (fhirabend::%user-grants user '("user/Observation.rs"))))
    (is grants)
    (dolist (grant grants)
      (is (search "patient=Patient/11111111-1111-1111-1111-111111111111"
                  (fhirabend::%grant-scope grant))))))

(deftest test-a-practitioner-account-is-not-confined-by-its-user-scopes ()
  (let* ((user (fhirabend::make-auth-user
                :username "dr-someone" :password-hash "x"
                :practitioner-id "22222222-2222-2222-2222-222222222222"))
         (grants (fhirabend::%user-grants user '("user/Observation.rs"))))
    (is (= 1 (length grants)))
    (is (null (fhirabend::%grant-scope (first grants))))))

(deftest test-a-fhir-user-claim-decides-the-compartment-of-a-delegated-token ()
  (is (equal "33333333-3333-3333-3333-333333333333"
             (fhirabend::%fhir-user-patient
              "https://issuer.example/fhir/Patient/33333333-3333-3333-3333-333333333333")))
  (is (null (fhirabend::%fhir-user-patient
             "https://issuer.example/fhir/Practitioner/44444444")))
  (is (null (fhirabend::%fhir-user-patient nil)))
  (is (null (fhirabend::%fhir-user-patient "nonsense"))))

(deftest test-a-rotated-key-still-verifies-what-it-signed ()
  (let* ((old-private (cl-sesame:generate-rsa-key))
         (old-public (cl-sesame:public-key old-private))
         (old-kid (fhirabend::%as-kid old-public))
         (new-private (cl-sesame:generate-rsa-key))
         (new-public (cl-sesame:public-key new-private))
         (issuer (sesame.provider:make-issuer
                  :name "https://example.test/fhir"
                  :signing-key new-private
                  :public-key new-public
                  :kid (fhirabend::%as-kid new-public)
                  :retired-keys (list (cons old-kid old-public))))
         (token (cl-sesame:encode-jwt
                 (list (cons "iss" "https://example.test/fhir")
                       (cons "sub" "someone")
                       ;; the audience is the resource server, which %VALIDATE-JWT checks
                       (cons "aud" "https://example.test/fhir")
                       (cons "exp" (+ (cl-sesame:now) 600)))
                 old-private :kid old-kid))
         (published (sesame.provider:issuer-key-set issuer)))
    ;; Both keys are published, the active one first.
    (is (= 2 (length published)))
    (is (equal (fhirabend::%as-kid new-public) (car (first published))))
    ;; the old token verifies against the retired key, selected by its kid
    (let ((auth (make-hash-table :test #'equal)))
      (setf (gethash "publicKeys" auth) published
            (gethash "issuer" auth) "https://example.test/fhir"
            (gethash "audience" auth) "https://example.test/fhir")
      (is (hash-table-p (fhirabend::%validate-jwt token auth))))))

(deftest test-a-user-scope-token-cannot-read-another-patient ()
  (if (not (db-available-p))
      (format t "~&[skip] user/ compartment: no database~%")
      (progn
        (ensure-server)
        (install-test-as :extra-scopes '("user/Patient.rs"))
        (multiple-value-bind (mine theirs)
            (values-list
             (postmodern:with-connection fhirabend:*db-spec*
               (postmodern:query "SELECT id::text FROM r4.patient LIMIT 2"
                                 :column)))
          (if (not (and mine theirs))
              (format t "~&[skip] user/ compartment: need two Patients~%")
              (let ((delegated (fhirabend::tenant-auth (%as-tenant))))
                (install-test-user
                 mine :scope "openid fhirUser user/Patient.rs")
                (setf (fhirabend::tenant-auth (%as-tenant)) nil)
                (unwind-protect
                     (let ((access (as-access-token
                                    mine
                                    :scope "openid fhirUser user/Patient.rs")))
                       (is access)
                       (is (search "user/Patient.rs"
                                   (gethash "scope"
                                            (nth-value
                                             1 (cl-sesame:decode-jwt access)))))
                       (setf fhirabend:*rbac* t)
                       ;; Their own record, through a user/ scope.
                       (is (= 200 (curl-rest
                                   "GET" (format nil "/fhir/Patient/~a" mine)
                                   nil (rbac-auth access))))
                       ;; somebody else's: outside the account's compartment
                       (is (member (curl-rest
                                    "GET" (format nil "/fhir/Patient/~a" theirs)
                                    nil (rbac-auth access))
                                   '(403 404))))
                  (setf fhirabend:*rbac* nil)
                  (install-test-user mine)   ; put the fixture back
                  (setf (fhirabend::tenant-auth (%as-tenant))
                        delegated))))))))

(deftest test-an-account-with-no-fhir-identity-gets-no-user-scope ()
  (let ((nobody (fhirabend::make-auth-user
                 :username "service" :password-hash "x")))
    (is (null (fhirabend::%user-grants nobody '("user/*.rs"))))
    (is (null (fhirabend::%user-grants nobody '("user/Observation.rs"))))
    ;; A non-resource scope is untouched: it grants nothing anyway.
    (is (null (fhirabend::%user-grants nobody '("openid"))))))

(deftest test-an-account-naming-both-identities-is-the-practitioner ()
  (let ((both (fhirabend::make-auth-user
               :username "dr-patient" :password-hash "x"
               :patient-id "55555555-5555-5555-5555-555555555555"
               :practitioner-id "66666666-6666-6666-6666-666666666666")))
    (is (null (fhirabend::%user-compartment both)))
    (let ((grants (fhirabend::%user-grants both '("user/Observation.rs"))))
      (is (= 1 (length grants)))
      (is (null (fhirabend::%grant-scope (first grants)))))
    ;; patient/ still compartments, to the patient the row names.
    (let ((grants (fhirabend::%user-grants both '("patient/Observation.rs"))))
      (is (search "patient=Patient/55555555-5555-5555-5555-555555555555"
                  (fhirabend::%grant-scope (first grants)))))))

(deftest test-userinfo-withholds-fhir-user-without-the-scope ()
  (if (not (db-available-p))
      (format t "~&[skip] userinfo scope: no database~%")
      (progn
        (ensure-server)
        (install-test-as)
        (let ((patient (postmodern:with-connection fhirabend:*db-spec*
                         (postmodern:query
                          "SELECT id::text FROM r4.patient LIMIT 1" :single)))
              (delegated (fhirabend::tenant-auth (%as-tenant))))
          (if (null patient)
              (format t "~&[skip] userinfo scope: no Patient~%")
              (progn
                (install-test-user patient :scope "openid patient/Patient.rs")
                (setf (fhirabend::tenant-auth (%as-tenant)) nil)
                (unwind-protect
                     (let ((access (as-access-token patient :scope "openid")))
                       (is access)
                       ;; It is in the token, for our own use.
                       (is (gethash "fhirUser"
                                    (nth-value 1 (cl-sesame:decode-jwt access))))
                       ;; And not in what the client is told.
                       (multiple-value-bind (status body)
                           (curl-rest "GET" "/fhir/userinfo" nil
                                      (rbac-auth access))
                         (is (= 200 status))
                         (let ((claims (cl-sesame:parse-json body)))
                           (is (equal patient (gethash "sub" claims)))
                           (is (null (gethash "fhirUser" claims))))))
                  (install-test-user patient)
                  (setf (fhirabend::tenant-auth (%as-tenant))
                        delegated))))))))
