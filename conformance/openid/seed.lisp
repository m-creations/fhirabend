;;; SPDX-FileCopyrightText: © 2025 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:cl-user)

(defun env (name default)
  (let ((value (uiop:getenv name)))
    (if (and value (plusp (length value))) value default)))

(let* ((tenant (env "TENANT" "r4"))
       (tenant-dir (pathname (format nil "~a/" (env "TENANT_DIR" "."))))
       (callback (env "CALLBACK"
                      "https://localhost.emobix.co.uk:8443/test/a/fhirabend/callback"))
       (username (env "OIDF_USERNAME" "oidf-user"))
       (password (env "OIDF_PASSWORD" "oidf-password"))
       (clients (list (list (env "CLIENT_ID" "oidf-conformance")
                            (env "CLIENT_SECRET" "oidf-conformance-secret"))
                      (list (env "CLIENT2_ID" "oidf-conformance-2")
                            (env "CLIENT2_SECRET" "oidf-conformance-2-secret"))))
       (path (merge-pathnames "clients.json" tenant-dir)))

  (ensure-directories-exist tenant-dir)

  ;; two confidential clients sharing one callback, merged into the
  ;; registered clients; only this script's entries are replaced
  (let* ((ours (mapcar (lambda (client)
                         (destructuring-bind (id secret) client
                           (list (cons "id" id)
                                 (cons "redirectUris" (vector callback))
                                 (cons "scopes" (vector "openid" "fhirUser"
                                                        "offline_access"))
                                 (cons "confidential" t)
                                 ;; these two clients need no PKCE;
                                 ;; NIL is written as false
                                 (cons "requirePkce" nil)
                                 (cons "secretHash"
                                       (cl-sesame:hash-password secret)))))
                       clients))
         (mine (mapcar #'first clients))
         (existing
           (when (probe-file path)
             (loop for entry across (or (cl-sesame:parse-json
                                         (uiop:read-file-string path))
                                        #())
                   for id = (gethash "id" entry)
                   unless (member id mine :test #'equal)
                     collect (loop for key being the hash-keys of entry
                                     using (hash-value value)
                                   collect (cons key value))))))
    (with-open-file (out path :direction :output :if-exists :supersede
                              :if-does-not-exist :create
                              :external-format :utf-8)
      (write-string (cl-sesame:json-string (append existing ours)) out)
      (terpri out))
    (format t "~&wrote ~a (~d kept, ~d added)~%"
            path (length existing) (length ours)))

  (let ((patient (postmodern:with-connection fhirabend:*db-spec*
                   (postmodern:query
                    (format nil "SELECT id::text FROM ~a.patient LIMIT 1" tenant)
                    :single))))
    ;; a patient is optional: without one the account carries no
    ;; FHIR claims
    (unless patient
      (format t "~&no Patient in ~a: the account will carry no ~
                 fhirUser claim~%" tenant))
    ;; default_scope is the ceiling on what a token for this account
    ;; can carry; other requested scopes are narrowed away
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
       tenant username (cl-sesame:hash-password password)
       (or patient :null)
       "openid fhirUser offline_access"))
    (format t "~&user ~a bound to ~@[Patient/~a~]~:[ nothing~;~]~%"
            username patient patient)))
