;;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:cl-user)

(defun env (name default)
  (let ((value (uiop:getenv name)))
    (if (and value (plusp (length value))) value default)))

(let* ((tenant (env "TENANT" "r4"))
       (tenant-dir (pathname (format nil "~a/" (env "TENANT_DIR" "."))))
       (client-id (env "CLIENT_ID" "inferno"))
       (username (env "INFERNO_USERNAME" "inferno-user"))
       (password (env "INFERNO_PASSWORD" "inferno-pw"))
       (scopes (env "SCOPES"
                    "launch/patient openid fhirUser offline_access
                     patient/Patient.rs patient/Observation.rs"))
       ;; Inferno's redirect URI carries the suite id
       (redirects (list (format nil "~a/custom/smart_stu2/redirect"
                                (env "INFERNO_BASE_URL" "http://localhost:4567"))
                        (format nil "~a/custom/smart_stu2/launch"
                                (env "INFERNO_BASE_URL" "http://localhost:4567"))))
       (scope-list (remove "" (uiop:split-string
                               (substitute #\Space #\Newline scopes)
                               :separator " ")
                           :test #'string=))
       (path (merge-pathnames "clients.json" tenant-dir)))

  (ensure-directories-exist tenant-dir)

  (let* ((ours (list (list (cons "id" client-id)
                           (cons "redirectUris" (coerce redirects 'vector))
                           (cons "scopes" (coerce scope-list 'vector))
                           ;; public client: SMART's browser-based launch, protected by PKCE
                           (cons "confidential" nil))))
         (existing
           (when (probe-file path)
             (loop for entry across (or (cl-sesame:parse-json
                                         (uiop:read-file-string path))
                                        #())
                   unless (equal (gethash "id" entry) client-id)
                     collect (loop for key being the hash-keys of entry
                                     using (hash-value value)
                                   collect (cons key value))))))
    (with-open-file (out path :direction :output :if-exists :supersede
                              :if-does-not-exist :create
                              :external-format :utf-8)
      (write-string (cl-sesame:json-string (append existing ours)) out)
      (terpri out))
    (format t "~&wrote ~a (~d kept, 1 added)~%" path (length existing)))

  (let ((patient (postmodern:with-connection fhirabend:*db-spec*
                   (postmodern:query
                    (format nil "SELECT id::text FROM ~a.patient LIMIT 1" tenant)
                    :single))))
    (unless patient
      (format t "~&no Patient in ~a: the suite needs one with data~%" tenant)
      (uiop:quit 1))
    ;; default_scope is the ceiling on what any token for this account
    ;; can carry; a scope beyond it is narrowed away silently
    (postmodern:with-connection fhirabend:*db-spec*
      (postmodern:query
       "INSERT INTO auth.user (tenant, username, password_hash, patient_id,
                               default_scope, roles)
        VALUES ($1, $2, $3, $4::uuid, $5, '{}')
        ON CONFLICT (tenant, username) DO UPDATE
          SET password_hash = EXCLUDED.password_hash,
              patient_id = EXCLUDED.patient_id,
              default_scope = EXCLUDED.default_scope,
              active = true"
       tenant username (cl-sesame:hash-password password) patient
       (format nil "~{~a~^ ~}" scope-list)))
    (format t "~&user ~a bound to Patient/~a~%" username patient)))
