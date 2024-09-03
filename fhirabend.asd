;;;; SPDX-License-Identifier: AGPL-3.0-or-later

(defsystem "fhirabend"
  :description "End-to-end FHIR ingest demo: hclo HTTP server -> jaysimd
tape -> serialize-jsonb -> binary_jsonb -> PostgreSQL jsonb column."
  :author "m-creations GmbH"
  :licence "AGPL-3.0-or-later"
  :depends-on ("jaysimd" "hclo" "postmodern" "uuid" "perfect-hash"
               "cacle" "ironclad" "cl-ppcre" "cl-ppcre-unicode"
               ;; validation, with its regex evaluator adapters
               "schematicl-fhirprofile"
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
               ;; FHIRPath engine
               (:file "fhirpath")
               ;; SMART JWT path and SDC operations, dispatched through hooks
               (:file "smart")
               (:file "sdc")
               ;; invariant validation
               (:file "validate"))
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
               (:file "rbac")
               (:file "fhirpath")
               (:file "smart")
               (:file "sdc")
               (:file "tenancy")
               (:file "validate"))
  :perform (test-op (op c)
             (uiop:symbol-call '#:fhirabend/test '#:run-tests)))
