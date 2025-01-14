;;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:fhirabend)

(defvar *pending-logins* (make-hash-table :test #'equal))

(defvar *pending-lock* (sb-thread:make-mutex :name "fhirabend-as-pending"))

(defparameter *login-window* 600)

(defun %pending-put (request)
  (let ((handle (cl-sesame:random-token 24)))
    (sb-thread:with-mutex (*pending-lock*)
      ;; sweep abandoned logins on insert
      (let ((now (get-universal-time)))
        (loop for key being the hash-keys of *pending-logins*
                using (hash-value entry)
              when (< (car entry) now)
                do (remhash key *pending-logins*)))
      (setf (gethash handle *pending-logins*)
            (cons (+ (get-universal-time) *login-window*) request)))
    handle))

(defun %pending-take (handle)
  (when handle
    (sb-thread:with-mutex (*pending-lock*)
      (let ((entry (gethash handle *pending-logins*)))
        (when entry
          (remhash handle *pending-logins*)
          (when (>= (car entry) (get-universal-time))
            (cdr entry)))))))

(defun %as-redirect (uri)
  (list :status 302 :reason "Found"
        :headers (list (cons "Location" uri)
                       (cons "Cache-Control" "no-store"))
        :body ""))

(defun %as-json (object &key (status 200) (reason "OK"))
  (list :status status :reason reason
        :headers '(("Content-Type" . "application/json")
                   ;; tokens must not be written to any cache
                   ("Cache-Control" . "no-store")
                   ("Pragma" . "no-cache"))
        :body (cl-sesame:json-string object)))

(defun %as-error (code description &key (status 400))
  (%as-json (list (cons "error" code)
                  (cons "error_description" description))
            :status status :reason "Bad Request"))

(defun %html-escape (string)
  (with-output-to-string (out)
    (loop for char across (or string "")
          do (case char
               (#\& (write-string "&amp;" out))
               (#\< (write-string "&lt;" out))
               (#\> (write-string "&gt;" out))
               (#\" (write-string "&quot;" out))
               (#\' (write-string "&#39;" out))
               (t (write-char char out))))))

(defun %login-page (handle &key error)
  (list :status (if error 401 200)
        :reason (if error "Unauthorized" "OK")
        :headers '(("Content-Type" . "text/html; charset=utf-8")
                   ("Cache-Control" . "no-store")
                   ;; the form must not be framed
                   ("X-Frame-Options" . "DENY")
                   ("Content-Security-Policy"
                    . "default-src 'none'; style-src 'unsafe-inline'; form-action 'self'")
                   ("Referrer-Policy" . "no-referrer"))
        :body
        (format nil "<!doctype html>
<html lang=\"en\">
<head>
<meta charset=\"utf-8\">
<meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">
<title>Sign in</title>
<style>
 body { font-family: system-ui, sans-serif; max-width: 22rem;
        margin: 4rem auto; padding: 0 1rem; }
 label { display: block; margin: 1rem 0 0.25rem; }
 input { width: 100%; padding: 0.5rem; box-sizing: border-box; }
 button { margin-top: 1.5rem; padding: 0.6rem 1.2rem; }
 .error { color: #b00; margin-top: 1rem; }
</style>
</head>
<body>
<h1>Sign in</h1>~@[
<p class=\"error\">~a</p>~]
<form method=\"post\" action=\"authorize\" autocomplete=\"off\">
<input type=\"hidden\" name=\"login\" value=\"~a\">
<label for=\"username\">Username</label>
<input id=\"username\" name=\"username\" autocomplete=\"username\" autofocus required>
<label for=\"password\">Password</label>
<input id=\"password\" name=\"password\" type=\"password\"
       autocomplete=\"current-password\" required>
<button type=\"submit\">Sign in</button>
</form>
</body>
</html>"
                (and error (%html-escape error))
                (%html-escape handle))))

(defun %as-validate (params)
  (flet ((p (name) (cdr (assoc name params :test #'equal))))
    (let ((as (%tenant-as)))
      (sesame.provider:validate-authorization-request
       :client-id (p "client_id")
       :redirect-uri (p "redirect_uri")
       :response-type (p "response_type")
       :scope (p "scope")
       :state (p "state")
       :nonce (p "nonce")
       :code-challenge (p "code_challenge")
       :code-challenge-method (p "code_challenge_method")
       :clients (as-clients as)))))

(defun %as-authorize (query)
  (let ((as (%tenant-as)))
    (unless as
      (fhir-error 404 "this tenant does not issue tokens"))
    (multiple-value-bind (disposition a b) (%as-validate
                                            (%parse-query-string
                                             (or query "")))
      (ecase disposition
        (:ok (%login-page (%pending-put a)))
        ;; not a redirect: the destination has not been proven
        (:reject (%as-error "invalid_request"
                            (case a
                              (:unknown-client "unknown client")
                              (:redirect-uri-mismatch
                               "redirect_uri is not registered for this client")
                              (t "invalid authorisation request"))))
        (:redirect
         (%as-redirect
          (sesame.provider:redirect-uri-for-error
           (cdr (assoc "redirect_uri"
                       (%parse-query-string (or query ""))
                       :test #'equal))
           a b)))))))

(defun %as-authorize-submit (body)
  (let ((as (%tenant-as)))
    (unless as
      (fhir-error 404 "this tenant does not issue tokens"))
    (let* ((params (%parse-query-string
                    (if body
                        (sb-ext:octets-to-string body :external-format :utf-8)
                        "")))
           (handle (cdr (assoc "login" params :test #'equal)))
           (request (%pending-take handle)))
      (cond
        ;; an expired or already-used handle: nowhere safe to redirect to
        ((null request)
         (%as-error "invalid_request"
                    "this login has expired -- start again from the application"))
        (t
         (let ((user (%authenticate
                      (cdr (assoc "username" params :test #'equal))
                      (cdr (assoc "password" params :test #'equal)))))
           (if (null user)
               ;; a fresh handle, so the form can be resubmitted; the message never
               ;; says which of the two was wrong
               (%login-page (%pending-put request)
                            :error "Incorrect username or password.")
               (%as-issue-code as request user))))))))

(defun %as-issue-code (as request user)
  (let* ((uri (sesame.provider:request-redirect-uri request))
         (narrowed (%as-narrow-request request user))
         (code (sesame.provider:issue-code
                (as-store as)
                narrowed
                :subject (%as-subject user)
                :claims (%as-claims user)
                :id-token-claims
                (%as-id-token-claims
                 user (sesame.provider:request-scope narrowed)))))
    (%as-redirect
     (format nil "~a~acode=~a~@[&state=~a~]"
             uri
             (if (find #\? uri) "&" "?")
             code
             (let ((state (sesame.provider:request-state request)))
               (when state (%as-url-encode state)))))))

(defun %as-url-encode (string)
  (with-output-to-string (out)
    (loop for octet across (sb-ext:string-to-octets
                            string :external-format :utf-8)
          for char = (code-char octet)
          do (if (or (alpha-char-p char) (digit-char-p char)
                     (find char "-._~"))
                 (write-char char out)
                 (format out "%~2,'0x" octet)))))

(defun %as-narrow-request (request user)
  (sesame.provider:make-authorization-request
   :client (sesame.provider:request-client request)
   :redirect-uri (sesame.provider:request-redirect-uri request)
   :scope (%as-effective-scope request user)
   :state (sesame.provider:request-state request)
   :challenge (sesame.provider:request-challenge request)
   :nonce (sesame.provider:request-nonce request)))

(defun %as-effective-scope (request user)
  (let ((requested (sesame.provider:request-scope request))
        (allowed (sesame.provider:split-scope (user-default-scope user))))
    (if (null allowed)
        ;; a user with no scope of their own gets no resource scope here
        (remove-if (lambda (s) (find #\/ s)) requested)
        (remove-if-not (lambda (s)
                         (or (not (find #\/ s))
                             (member s allowed :test #'string=)))
                       requested))))

(defun %as-subject (user)
  (or (user-patient-id user)
      (user-practitioner-id user)
      (user-username user)))

(defun %as-fhir-user (user)
  (let ((base (%as-issuer-url *tenant*)))
    (cond ((user-practitioner-id user)
           (format nil "~a/Practitioner/~a" base (user-practitioner-id user)))
          ((user-patient-id user)
           (format nil "~a/Patient/~a" base (user-patient-id user))))))

(defun %as-claims (user)
  (append
   (when (user-patient-id user)
     (list (cons "patient" (user-patient-id user))))
   (let ((fhir-user (%as-fhir-user user)))
     (when fhir-user (list (cons "fhirUser" fhir-user))))))

(defun %as-id-token-claims (user scope)
  (when (member "fhirUser" scope :test #'string=)
    (let ((fhir-user (%as-fhir-user user)))
      (when fhir-user (list (cons "fhirUser" fhir-user))))))

(defun %as-token (body)
  (let ((as (%tenant-as)))
    (unless as
      (fhir-error 404 "this tenant does not issue tokens"))
    (let* ((params (%parse-query-string
                    (if body
                        (sb-ext:octets-to-string body :external-format :utf-8)
                        "")))
           (grant-type (cdr (assoc "grant_type" params :test #'equal))))
      (flet ((p (name) (cdr (assoc name params :test #'equal))))
        (handler-case
            (let ((grant
                    (cond
                      ((equal grant-type "authorization_code")
                       (sesame.provider:exchange-code
                        (as-issuer as) (as-store as)
                        :code (p "code")
                        :client-id (p "client_id")
                        :client-secret (p "client_secret")
                        :redirect-uri (p "redirect_uri")
                        :code-verifier (p "code_verifier")
                        :clients (as-clients as)))
                      ((equal grant-type "refresh_token")
                       (sesame.provider:refresh-tokens
                        (as-issuer as) (as-store as)
                        :refresh-token (p "refresh_token")
                        :client-id (p "client_id")
                        :client-secret (p "client_secret")
                        :scope (p "scope")
                        :clients (as-clients as)))
                      (t
                       (return-from %as-token
                         (%as-error "unsupported_grant_type"
                                    "only authorization_code and ~
                                     refresh_token are supported"))))))
              (%as-register-grant grant)
              (%as-json (%as-grant-response grant)))
          (sesame.provider:token-error (condition)
            ;; only the error code goes to the client, not the description
            (format t "~&[auth] token request refused: ~a~%" condition)
            (%as-error (sesame.provider:token-error-code condition)
                       "the request was refused"
                       :status 400)))))))

(defun %as-token-payload (grant)
  (nth-value 1 (cl-sesame:decode-jwt
                (sesame.provider:grant-access-token grant))))

(defun %as-grant-response (grant)
  (let ((payload (%as-token-payload grant)))
    (append (sesame.provider:grant-response grant)
            ;; SMART carries the launch context beside the token as well
            (let ((patient (and payload (gethash "patient" payload))))
              (when patient (list (cons "patient" patient)))))))

(defun %as-register-grant (grant)
  (let* ((payload (%as-token-payload grant))
         (subject (and payload (gethash "sub" payload)))
         ;; look the user up by whichever identifier the subject is
         (user (%find-user-by-subject subject)))
    (when (and user payload)
      (%install-user-token (sesame.provider:grant-access-token grant)
                           user
                           (sesame.provider:grant-scope grant)
                           (+ (gethash "exp" payload)
                              +unix-epoch-universal+)))))

(defun %find-user-by-subject (subject)
  (when subject
    (%row-user
     (postmodern:with-connection *db-spec*
       (postmodern:query
        (format nil "SELECT ~a FROM auth.user
                     WHERE tenant = $1 AND active
                       AND (patient_id::text = $2
                            OR practitioner_id::text = $2
                            OR username = $2)
                     LIMIT 1"
                +user-columns+)
        (tenant-name *tenant*) subject :row)))))

(defun %embedded-auth-config ()
  (let ((as (%tenant-as)))
    (when as
      (let ((base (%as-issuer-url *tenant*))
            (table (make-hash-table :test #'equal)))
        (setf (gethash "issuer" table) base
              (gethash "authorizationEndpoint" table)
              (format nil "~a/authorize" base)
              (gethash "tokenEndpoint" table) (format nil "~a/token" base)
              (gethash "jwksUri" table)
              (format nil "~a/.well-known/jwks.json" base)
              (gethash "audience" table) base
              ;; the public key is handed over directly, not fetched over HTTP
              (gethash "publicKey" table) (as-public-pem as))
        table))))

(defun %as-discovery ()
  (let ((as (%tenant-as)))
    (unless as
      (fhir-error 404 "this tenant does not issue tokens"))
    (let ((base (%as-issuer-url *tenant*)))
      (list :status 200 :reason "OK"
            :headers '(("Content-Type" . "application/json"))
            :body (cl-sesame:json-string
                   (sesame.provider:discovery-document
                    (as-issuer as)
                    :authorization-endpoint (format nil "~a/authorize" base)
                    :token-endpoint (format nil "~a/token" base)
                    :jwks-uri (format nil "~a/.well-known/jwks.json" base)
                    :scopes '("openid" "fhirUser" "launch/patient"
                              "offline_access")))))))

(defun %as-jwks ()
  (let ((as (%tenant-as)))
    (unless as
      (fhir-error 404 "this tenant does not publish keys"))
    (list :status 200 :reason "OK"
          :headers '(("Content-Type" . "application/json"))
          :body (cl-sesame:json-string
                 (cl-sesame:jwks (list (cons (as-kid as)
                                             (as-public-pem as))))))))
