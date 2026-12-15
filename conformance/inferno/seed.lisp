;;; SPDX-FileCopyrightText: © 2025 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:cl-user)

(defun env (name default)
  (let ((value (uiop:getenv name)))
    (if (and value (plusp (length value))) value default)))

(defparameter *conformance-scopes*
  "launch/patient
   openid
   fhirUser
   offline_access
   patient/Patient.rs
   patient/AllergyIntolerance.rs
   patient/CarePlan.rs
   patient/CareTeam.rs
   patient/Condition.rs
   patient/Coverage.rs
   patient/Device.rs
   patient/DiagnosticReport.rs
   patient/DocumentReference.rs
   patient/Encounter.rs
   patient/Endpoint.rs
   patient/Goal.rs
   patient/Immunization.rs
   patient/Location.rs
   patient/Media.rs
   patient/Medication.rs
   patient/MedicationDispense.rs
   patient/MedicationRequest.rs
   patient/Observation.rs
   patient/Organization.rs
   patient/Practitioner.rs
   patient/PractitionerRole.rs
   patient/Procedure.rs
   patient/Provenance.rs
   patient/QuestionnaireResponse.rs
   patient/RelatedPerson.rs
   patient/ServiceRequest.rs
   patient/Specimen.rs
   patient/Condition.rs?category=http://terminology.hl7.org/CodeSystem/condition-category|encounter-diagnosis
   patient/Condition.rs?category=http://hl7.org/fhir/us/core/CodeSystem/condition-category|health-concern
   patient/Observation.rs?category=http://terminology.hl7.org/CodeSystem/observation-category|laboratory
   patient/Observation.rs?category=http://terminology.hl7.org/CodeSystem/observation-category|social-history
   patient/Condition.rs?category=http://terminology.hl7.org/CodeSystem/condition-category|problem-list-item
   patient/Observation.rs?category=http://terminology.hl7.org/CodeSystem/observation-category|vital-signs
   patient/Observation.rs?category=http://terminology.hl7.org/CodeSystem/observation-category|survey
   patient/Observation.rs?category=http://hl7.org/fhir/us/core/CodeSystem/us-core-category|sdoh")

(let* ((tenant (env "TENANT" "r4"))
       (tenant-dir (pathname (format nil "~a/" (env "TENANT_DIR" "."))))
       (here (make-pathname :name nil :type nil :defaults *load-truename*))
       (client-id (env "CLIENT_ID" "inferno"))
       (bulk-client-id (env "BULK_CLIENT_ID" "inferno-bulk"))
       (bulk-jwks (cl-sesame:parse-json
                   (uiop:read-file-string
                    (merge-pathnames "fixtures/inferno-bulk-jwks.json" here))))
       (username (env "INFERNO_USERNAME" "inferno-user"))
       (password (env "INFERNO_PASSWORD" "inferno-pw"))
       ;; A developer's token; the pipeline generates one per job.
       (system-token (env "SYSTEM_TOKEN" "conformance-system"))
       ;; seed-us-core.py prints the Patient the account binds to.
       (patient-id (env "PATIENT_ID" nil))
       (scopes (env "SCOPES" *conformance-scopes*))
       ;; Inferno's redirect URIs carry a suite id: smart_stu2 for the SMART
       ;; suite, smart for the US Core suite's launches
       (redirects (loop with base = (env "INFERNO_BASE_URL" "http://localhost:4567")
                        for path in '("custom/smart_stu2/redirect"
                                      "custom/smart_stu2/launch"
                                      "custom/smart/redirect"
                                      "custom/smart/launch")
                        collect (format nil "~a/~a" base path)))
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
                           (cons "confidential" nil))
                     (list (cons "id" bulk-client-id)
                           (cons "redirectUris" #())
                           (cons "scopes" #("system/*.read"))
                           (cons "confidential" t)
                           (cons "grantTypes" #("client_credentials"))
                           (cons "jwks" bulk-jwks))))
         (existing
           (when (probe-file path)
             (loop for entry across (or (cl-sesame:parse-json
                                         (uiop:read-file-string path))
                                        #())
                   unless (member (gethash "id" entry)
                                  (list client-id bulk-client-id)
                                  :test #'equal)
                     collect (loop for key being the hash-keys of entry
                                     using (hash-value value)
                                   collect (cons key value))))))
    (with-open-file (out path :direction :output :if-exists :supersede
                              :if-does-not-exist :create
                              :external-format :utf-8)
      (write-string (cl-sesame:json-string (append existing ours)) out)
      (terpri out))
    (format t "~&wrote ~a (~d kept, 2 added)~%" path (length existing)))

  (postmodern:with-connection fhirabend:*db-spec*
    (postmodern:query
     "INSERT INTO auth.role (tenant, name, grants)
      VALUES ($1, 'conformance-system', $2::jsonb)
      ON CONFLICT (tenant, name) DO UPDATE SET grants = EXCLUDED.grants"
     tenant
     "[{\"type\":\"*\",\"ops\":[\"system\",\"create\",\"read\",\"update\",\"delete\",\"search\",\"history\"]}]")
    (postmodern:query
     "INSERT INTO auth.token (tenant, token, roles)
      VALUES ($1, $2, '{conformance-system}')
      ON CONFLICT (tenant, token) DO UPDATE SET roles = EXCLUDED.roles"
     tenant system-token))
  (format t "~&role conformance-system and its token installed~%")

  (let ((patient (or patient-id
                     (postmodern:with-connection fhirabend:*db-spec*
                       (postmodern:query
                        (format nil "SELECT id::text FROM ~a.patient LIMIT 1" tenant)
                        :single)))))
    (unless patient
      (format t "~&no Patient in ~a: run seed-us-core.py first~%" tenant)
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
