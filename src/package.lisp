;;; SPDX-FileCopyrightText: © 2023 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(defpackage #:fhirabend
  (:use #:cl)
  ;; validation runs through schematicl
  (:local-nicknames (#:fhirpath #:schematicl-fhirpath)
                    (#:fhirprofile #:schematicl-fhirprofile)
                    ;; the CQL subset the workflow engine evaluates
                    (#:cql #:schematicl-cql)
                    ;; the UCUM unit engine
                    (#:ucum #:schematicl-ucum))
  (:export #:start
           #:main
           #:migrate
           ;; writes every tenant's validator code cache
           #:compile-tenants
           ;; the programmatic facade: in-process FHIR reads and writes for a
           ;; co-deployed application
           #:fhir-read
           #:fhir-search
           #:fhir-expand
           #:fhir-create
           #:fhir-update
           ;; appending a concept to an owned CodeSystem
           #:fhir-add-concept
           ;; completing an element path from the tenant's model
           #:fhir-complete
           ;; a transaction Bundle applied in process
           #:fhir-transaction
           ;; the reference Zulip handler, run beside the server
           #:start-zulip-handler
           #:*http-port*
           #:*public-url*
           #:*export-spool-dir*
           #:load-terminology
           #:compile-terminology
           #:prune-superseded-term-systems
           #:load-snomed
           #:load-loinc
           #:load-rxnorm
           #:auto-index-report
           #:promote-content-column
           #:*auto-index*
           #:*auto-index-threshold*
           #:*auto-index-min-rows*
           #:*auto-analyze*
           #:*auto-analyze-rows*
           #:*rbac*
           #:*scope-miss-status*
           #:*write-denial-mode*
           #:rbac-reload
           #:install-smart-token
           #:smart-scope-grants
           #:*tenants-dir*
           #:*default-tenant-name*
           #:tenant-reload
           #:install-tenant
           #:load-tenants
           #:*db-spec*))
