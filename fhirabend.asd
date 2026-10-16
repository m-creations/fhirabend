;;;; SPDX-License-Identifier: AGPL-3.0-or-later

(defsystem "fhirabend"
  :description "End-to-end FHIR ingest demo: hclo HTTP server -> jaysimd
tape -> serialize-jsonb -> binary_jsonb -> PostgreSQL jsonb column."
  :author "m-creations GmbH"
  :licence "AGPL-3.0-or-later"
  :depends-on ("jaysimd" "hclo" "postmodern" "uuid" "perfect-hash"
               "cacle" "cl-ppcre" "cl-ppcre-unicode"
               ;; FHIR XML writer over the jaysimd tape
               "exsimd"
               ;; JOSE crypto and the OAuth2/OIDC protocol
               "cl-sesame" "cl-sesame/provider"
               ;; validation, with its regex evaluator adapters
               "schematicl-fhirprofile"
               ;; the CQL subset for workflow conditions
               "schematicl-cql"
               ;; UCUM engine for http://unitsofmeasure.org
               "schematicl-ucum"
               ;; regex ladder: trex first, omrn behind it, ppcre last
               "schematicl-evaluator/trex"
               "schematicl-evaluator/omrn"
               "schematicl-evaluator/ppcre"
               "cl-migratum"
               "cl-migratum.provider.local-path"
               "cl-migratum.driver.postmodern-postgresql")
  :pathname "src"
  :serial t
  :components ((:file "package")
               ;; first: defines the per-tenant dynamic variables
               (:file "tenancy")
               ;; canonical identity and version resolution
               (:file "canonical")
               ;; metric registry and exposition, used by the dispatcher
               (:file "metrics")
               (:file "fhirabend")
               (:file "textquery")
               (:file "search")
               (:file "rbac")
               (:file "jsonbproject")
               (:file "importers")
               (:file "autoindex")
               (:file "export")
               (:file "terminology")
               (:file "ecl")
               (:file "snomed")
               ;; the LOINC release-table loader
               (:file "loinc")
               ;; the RxNorm release-table loader
               (:file "rxnorm")
               ;; SMART JWT path and SDC operations, dispatched through hooks
               (:file "smart")
               ;; the embedded authorisation server
               (:file "embedded-as")
               (:file "as-endpoints")
               (:file "sdc")
               ;; invariant validation
               (:file "validate")
               ;; workflow triggers, dispatch and reaction worker
               (:file "workflow"))
  :in-order-to ((test-op (test-op "fhirabend/test"))))

(defsystem "fhirabend/test"
  :description "Test suite for fhirabend."
  :depends-on ("fhirabend" "hu.dwim.stefil")
  :pathname "test"
  :serial t
  :components ((:file "package")
               (:file "main")
               ;; first: shared server and curl helpers
               (:file "harness")
               (:file "ingest")
               (:file "rest")
               (:file "search")
               (:file "export")
               (:file "terminology")
               (:file "loinc")
               (:file "rxnorm")
               (:file "rbac")
               (:file "smart")
               (:file "embedded-as")
               (:file "as-flows")
               (:file "sdc")
               (:file "tenancy")
               (:file "validate")
               (:file "workflow")
               (:file "metrics"))
  :perform (test-op (op c)
             (uiop:symbol-call '#:fhirabend/test '#:run-tests)))
