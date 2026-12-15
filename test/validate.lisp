;;; SPDX-FileCopyrightText: © 2024 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:fhirabend/test)

(in-suite fhirabend-tests)

(deftest test-end-to-end-write-validation ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED — PostgreSQL not reachable")
      (progn
        (ensure-server)
        (setf fhirabend::*validate-writes* t)
        (unwind-protect
             (flet ((post (path body)
                      (nth-value 0 (curl-rest "POST" path body))))
               ;; structural: unknown element; the 422 body is an OperationOutcome
               (multiple-value-bind (status body)
                   (curl-rest "POST" "/fhir/Patient"
                              "{\"resourceType\":\"Patient\",\"foo\":1}")
                 (is (= 422 status))
                 (is (search "\"resourceType\":\"OperationOutcome\"" body))
                 (is (search "\"code\":\"processing\"" body))
                 ;; the issue names the element it was found at, and the diagnostics
                 ;; is that finding's own sentence
                 (is (search "\"expression\":[\"Patient.foo\"]" body))
                 (is (search "has no element foo" body)))
               ;; structural: cardinality (name is 0..*)
               (is (= 422 (post "/fhir/Patient"
                                "{\"resourceType\":\"Patient\",\"name\":{\"family\":\"X\"}}")))
               ;; structural: JSON kind (birthDate is a string)
               (is (= 422 (post "/fhir/Patient"
                                "{\"resourceType\":\"Patient\",\"birthDate\":123}")))
               ;; structural: unknown element inside a datatype
               (is (= 422 (post "/fhir/Patient"
                                "{\"resourceType\":\"Patient\",\"name\":[{\"family\":\"X\",\"bogus\":true}]}")))
               ;; structural: required element (Observation.status/code)
               (is (= 422 (post "/fhir/Observation"
                                "{\"resourceType\":\"Observation\",\"code\":{\"text\":\"x\"}}")))
               ;; invariant: pat-1 (contact without details)
               (is (= 422 (post "/fhir/Patient"
                                "{\"resourceType\":\"Patient\",\"contact\":[{\"gender\":\"male\"}]}")))
               ;; the same gates hold on the transaction-bundle path
               (is (= 422 (post "/fhir"
                                "{\"resourceType\":\"Bundle\",\"type\":\"transaction\",\"entry\":[{\"resource\":{\"resourceType\":\"Patient\",\"foo\":1},\"request\":{\"method\":\"POST\",\"url\":\"Patient\"}}]}")))
               ;; conformant resources pass, choice elements included
               (is (= 201 (post "/fhir/Patient"
                                "{\"resourceType\":\"Patient\",\"name\":[{\"family\":\"X\",\"given\":[\"A\"]}],\"birthDate\":\"1970-01-01\",\"active\":true}")))
               (is (= 201 (post "/fhir/Observation"
                                "{\"resourceType\":\"Observation\",\"status\":\"final\",\"code\":{\"coding\":[{\"system\":\"http://loinc.org\",\"code\":\"718-7\"}]},\"valueQuantity\":{\"value\":13.2,\"unit\":\"g/dL\"}}")))
               ;; primitive value domains (spec regexes)
               (is (= 422 (post "/fhir/Patient"
                                "{\"resourceType\":\"Patient\",\"birthDate\":\"not-a-date\"}")))
               (is (= 422 (post "/fhir/Patient"
                                "{\"resourceType\":\"Patient\",\"birthDate\":\"1970-13-01\"}")))
               ;; null in primitive arrays needs the _element pairing
               (is (= 422 (post "/fhir/Patient"
                                "{\"resourceType\":\"Patient\",\"name\":[{\"given\":[\"A\",null]}]}")))
               (is (= 201 (post "/fhir/Patient"
                                "{\"resourceType\":\"Patient\",\"name\":[{\"given\":[\"A\",null],\"_given\":[null,{\"extension\":[{\"url\":\"http://hl7.org/fhir/StructureDefinition/display\",\"valueString\":\"x\"}]}]}]}")))
               ;; a singleton null is never valid
               (is (= 422 (post "/fhir/Patient"
                                "{\"resourceType\":\"Patient\",\"birthDate\":null}")))
               ;; collect reports every finding, fail-fast only the first
               (flet ((error-count (body)
                        (let ((out (nth-value 1 (curl-rest
                                                 "POST" "/fhir/Patient"
                                                 body))))
                          ;; one issue per finding, each naming its element: count the
                          ;; expressions
                          (loop with needle = "\"expression\":["
                                for pos = (search needle out)
                                  then (search needle out
                                               :start2 (1+ pos))
                                while pos count 1))))
                 (let ((doubly-bad "{\"resourceType\":\"Patient\",\"foo\":1,\"bar\":2}")
                       (tenant (fhirabend::%effective-tenant)))
                   (is (= 2 (error-count doubly-bad)))
                   (setf (fhirabend::tenant-validation-mode tenant)
                         :fail-fast)
                   (unwind-protect
                        (is (= 1 (error-count doubly-bad)))
                     (setf (fhirabend::tenant-validation-mode tenant)
                           :collect)))))
          (setf fhirabend::*validate-writes* nil)))))

(deftest test-end-to-end-profile-validation ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED — PostgreSQL not reachable")
      (progn
        (ensure-server)
        (flet ((issues (body)
                 (nth-value 1 (curl-rest "POST" "/fhir/Observation/$validate"
                                         body))))
          ;; missing category/subject/effective + unmatched slice
          (let ((out (issues "{\"resourceType\":\"Observation\",\"meta\":{\"profile\":[\"http://hl7.org/fhir/StructureDefinition/vitalsigns\"]},\"status\":\"final\",\"code\":{\"coding\":[{\"system\":\"http://loinc.org\",\"code\":\"8867-4\"}]}}")))
            ;; the missing required element and the unsatisfied slice are both
            ;; reported
            (is (search "required element category is missing" out))
            (is (search "slice VSCat" out)))
          ;; conformant instance: no errors (dom-6 warning only)
          (let ((out (issues "{\"resourceType\":\"Observation\",\"meta\":{\"profile\":[\"http://hl7.org/fhir/StructureDefinition/vitalsigns\"]},\"status\":\"final\",\"category\":[{\"coding\":[{\"system\":\"http://terminology.hl7.org/CodeSystem/observation-category\",\"code\":\"vital-signs\"}]}],\"code\":{\"coding\":[{\"system\":\"http://loinc.org\",\"code\":\"8867-4\"}]},\"subject\":{\"reference\":\"Patient/x\"},\"effectiveDateTime\":\"2023-05-23T10:00:00Z\",\"valueQuantity\":{\"value\":72,\"unit\":\"beats/minute\",\"system\":\"http://unitsofmeasure.org\",\"code\":\"/min\"}}")))
            (is (not (search "\"severity\":\"error\"" out))))
          ;; unresolvable declared profile
          (let ((out (issues "{\"resourceType\":\"Observation\",\"meta\":{\"profile\":[\"http://example.org/nope\"]},\"status\":\"final\",\"code\":{\"text\":\"x\"}}")))
            (is (search "not available on this endpoint" out)))))))

(defparameter +uc+ "http://hl7.org/fhir/us/core/StructureDefinition/")

(defun uc-profile (name)
  (concatenate 'string +uc+ name))

(defparameter +uc-claim-profiles+
  (list (uc-profile "us-core-patient")
        (uc-profile "us-core-specimen")
        (uc-profile "us-core-observation-lab")))

(defun smoking-status-observation (status &optional (subject "Patient/x"))
  (format nil "{\"resourceType\":\"Observation\",~
                \"meta\":{\"profile\":[\"~aus-core-smokingstatus\"]},~
                \"status\":\"~a\",~
                \"category\":[{\"coding\":[{\"system\":\"http://terminology.hl7.org/CodeSystem/observation-category\",\"code\":\"social-history\"}]}],~
                \"code\":{\"coding\":[{\"system\":\"http://loinc.org\",\"code\":\"72166-2\"}]},~
                \"subject\":{\"reference\":\"~a\"},~
                \"effectiveDateTime\":\"2023-05-05T10:00:00Z\",~
                \"valueCodeableConcept\":{\"coding\":[{\"system\":\"http://snomed.info/sct\",\"code\":\"266919005\"}]}}"
          +uc+ status subject))

(defun us-core-patient-id ()
  (multiple-value-bind (status body)
      (curl-rest "POST" "/fhir/Patient"
                 (format nil "{\"resourceType\":\"Patient\",~
                               \"meta\":{\"profile\":[\"~aus-core-patient\"]},~
                               \"identifier\":[{\"system\":\"http://example.org/mrn\",\"value\":\"smoke-1\"}],~
                               \"name\":[{\"family\":\"Smoke\"}],~
                               \"gender\":\"male\"}"
                         +uc+))
    (assert (= 201 status))
    (fetch-json-string "id" body)))

(deftest test-profile-declared-binding ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (progn
        (ensure-server)
        ;; compile the terminology index before anything resolves the
        ;; profile: a loaded profile caches the binding's verdict
        (is (= 200 (nth-value 0 (curl-rest "POST"
                                           "/fhir/$compile-terminology"))))
        (requiring-profiles (list (uc-profile "us-core-smokingstatus")
                                  (uc-profile "us-core-patient"))
          ;; "amended" is in the base value set: only the profile's binding
          ;; can reject it
          (let ((out (nth-value 1 (curl-rest "POST" "/fhir/Observation/$validate"
                                             (smoking-status-observation
                                              "amended")))))
            (is (search "us-core-observation-smoking-status-status" out))
            (is (search "\"severity\":\"error\"" out)))
          (let ((out (nth-value 1 (curl-rest "POST" "/fhir/Observation/$validate"
                                             (smoking-status-observation
                                              "final")))))
            (is (not (search "\"severity\":\"error\"" out))))
          ;; the subject has to exist and carry the us-core-patient claim
          (let ((subject (format nil "Patient/~a" (us-core-patient-id))))
            (setf fhirabend::*validate-writes* t)
            (unwind-protect
                 (progn
                   (is (= 422 (nth-value 0 (curl-rest
                                            "POST" "/fhir/Observation"
                                            (smoking-status-observation
                                             "amended" subject)))))
                   (is (= 201 (nth-value 0 (curl-rest
                                            "POST" "/fhir/Observation"
                                            (smoking-status-observation
                                             "final" subject))))))
              (setf fhirabend::*validate-writes* nil)))))))

(defun lab-observation (subject specimen)
  (format nil "{\"resourceType\":\"Observation\",~
                \"meta\":{\"profile\":[\"~aus-core-observation-lab\"]},~
                \"status\":\"final\",~
                \"category\":[{\"coding\":[{\"system\":\"http://terminology.hl7.org/CodeSystem/observation-category\",\"code\":\"laboratory\"}]}],~
                \"code\":{\"coding\":[{\"system\":\"http://loinc.org\",\"code\":\"718-7\"}]},~
                \"subject\":{\"reference\":\"~a\"},~
                \"valueQuantity\":{\"value\":13.2,\"unit\":\"g/dL\"},~
                \"specimen\":{\"reference\":\"~a\"}}"
          +uc+ subject specimen))

(defun claim-bundle (specimen-json)
  (format nil "{\"resourceType\":\"Bundle\",\"type\":\"transaction\",\"entry\":[~
    {\"fullUrl\":\"urn:uuid:11111111-1111-4111-8111-111111111111\",~
     \"resource\":{\"resourceType\":\"Patient\",\"meta\":{\"profile\":[\"~aus-core-patient\"]},~
       \"identifier\":[{\"system\":\"http://example.org/mrn\",\"value\":\"2\"}],~
       \"name\":[{\"family\":\"Poe\"}],\"gender\":\"male\"},~
     \"request\":{\"method\":\"POST\",\"url\":\"Patient\"}},~
    {\"fullUrl\":\"urn:uuid:22222222-2222-4222-8222-222222222222\",~
     \"resource\":~a,~
     \"request\":{\"method\":\"POST\",\"url\":\"Specimen\"}},~
    {\"fullUrl\":\"urn:uuid:33333333-3333-4333-8333-333333333333\",~
     \"resource\":~a,~
     \"request\":{\"method\":\"POST\",\"url\":\"Observation\"}}]}"
          +uc+ specimen-json
          (lab-observation
           "urn:uuid:11111111-1111-4111-8111-111111111111"
           "urn:uuid:22222222-2222-4222-8222-222222222222")))

(deftest test-reference-target-claims ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (requiring-profiles +uc-claim-profiles+
        (ensure-server)
        (setf fhirabend::*validate-writes* t)
        (unwind-protect
             (flet ((create (rtype body)
                      (multiple-value-bind (status out)
                          (curl-rest "POST" (format nil "/fhir/~a" rtype)
                                     body)
                        (values status (fetch-json-string "id" out) out))))
               (let (patient specimen-claiming specimen-plain medication)
                 ;; a US Core conformant Patient that claims the profile
                 (multiple-value-bind (status id)
                     (create "Patient"
                             (format nil "{\"resourceType\":\"Patient\",~
                                          \"meta\":{\"profile\":[\"~aus-core-patient\"]},~
                                          \"identifier\":[{\"system\":\"http://example.org/mrn\",\"value\":\"1\"}],~
                                          \"name\":[{\"family\":\"Roe\",\"given\":[\"A\"]}],~
                                          \"gender\":\"female\"}" +uc+))
                   (is (= 201 status))
                   (setf patient id))
                 ;; the claim must survive the write
                 (is (search "us-core-patient"
                             (nth-value 1 (curl-rest
                                           "GET"
                                           (format nil "/fhir/Patient/~a"
                                                   patient)))))
                 (multiple-value-bind (status id)
                     (create "Specimen"
                             (format nil "{\"resourceType\":\"Specimen\",~
                                          \"meta\":{\"profile\":[\"~aus-core-specimen\"]},~
                                          \"type\":{\"coding\":[{\"system\":\"http://snomed.info/sct\",\"code\":\"119297000\"}]}}"
                                     +uc+))
                   (is (= 201 status))
                   (setf specimen-claiming id))
                 ;; conformant to us-core-specimen, but claiming nothing
                 (multiple-value-bind (status id)
                     (create "Specimen"
                             "{\"resourceType\":\"Specimen\",\"type\":{\"coding\":[{\"system\":\"http://snomed.info/sct\",\"code\":\"119297000\"}]}}")
                   (is (= 201 status))
                   (setf specimen-plain id))
                 (multiple-value-bind (status id)
                     (create "Medication" "{\"resourceType\":\"Medication\"}")
                   (is (= 201 status))
                   (setf medication id))
                 ;; (a) the base definition's target types: Observation.subject may
                 ;; not name a Medication
                 (multiple-value-bind (status id out)
                     (create "Observation"
                             (format nil "{\"resourceType\":\"Observation\",~
                                           \"status\":\"final\",\"code\":{\"text\":\"x\"},~
                                           \"subject\":{\"reference\":\"Medication/~a\"}}"
                                     medication))
                   (declare (ignore id))
                   (is (= 422 status))
                   (is (search "Observation.subject" out))
                   (is (search "Patient" out)))
                 ;; (d) an external target is undecidable, and passes
                 (is (= 201 (create "Observation"
                                    "{\"resourceType\":\"Observation\",\"status\":\"final\",\"code\":{\"text\":\"x\"},\"subject\":{\"reference\":\"http://example.org/fhir/Patient/1\"}}")))
                 ;; (b) a profile-narrowed element against stored targets: the claim
                 ;; decides
                 (is (= 201 (create "Observation"
                                    (lab-observation
                                     (format nil "Patient/~a" patient)
                                     (format nil "Specimen/~a"
                                             specimen-claiming)))))
                 (multiple-value-bind (status id out)
                     (create "Observation"
                             (lab-observation
                              (format nil "Patient/~a" patient)
                              (format nil "Specimen/~a" specimen-plain)))
                   (declare (ignore id))
                   (is (= 422 status))
                   (is (search "Observation.specimen" out))
                   (is (search "us-core-specimen" out)))
                 ;; the same references in upper-case hex: the claim lookup must find
                 ;; the same row
                 (is (= 201 (create "Observation"
                                    (lab-observation
                                     (format nil "Patient/~a"
                                             (string-upcase patient))
                                     (format nil "Specimen/~a"
                                             (string-upcase
                                              specimen-claiming))))))
                 ;; (c) bundle siblings: declared, silent-but-conformant, nonconformant
                 (is (= 200 (nth-value
                             0 (curl-rest
                                "POST" "/fhir"
                                (claim-bundle
                                 (format nil "{\"resourceType\":\"Specimen\",\"meta\":{\"profile\":[\"~aus-core-specimen\"]},\"type\":{\"coding\":[{\"system\":\"http://snomed.info/sct\",\"code\":\"119297000\"}]}}" +uc+))))))
                 (is (= 200 (nth-value
                             0 (curl-rest
                                "POST" "/fhir"
                                (claim-bundle
                                 "{\"resourceType\":\"Specimen\",\"type\":{\"coding\":[{\"system\":\"http://snomed.info/sct\",\"code\":\"119297000\"}]}}")))))
                 (multiple-value-bind (status out)
                     (curl-rest "POST" "/fhir"
                                (claim-bundle
                                 "{\"resourceType\":\"Specimen\"}"))
                   (is (= 422 status))
                   (is (search "Observation.specimen" out)))))
          (setf fhirabend::*validate-writes* nil)))))

(defun contained-lab-observation (subject specimen-json)
  (format nil "{\"resourceType\":\"Observation\",~
                \"meta\":{\"profile\":[\"~aus-core-observation-lab\"]},~
                \"contained\":[~a],~
                \"status\":\"final\",~
                \"category\":[{\"coding\":[{\"system\":\"http://terminology.hl7.org/CodeSystem/observation-category\",\"code\":\"laboratory\"}]}],~
                \"code\":{\"coding\":[{\"system\":\"http://loinc.org\",\"code\":\"718-7\"}]},~
                \"subject\":{\"reference\":\"~a\"},~
                \"valueQuantity\":{\"value\":13.2,\"unit\":\"g/dL\"},~
                \"specimen\":{\"reference\":\"#s1\"}}"
          +uc+ specimen-json subject))

(deftest test-choice-and-contained-reference-targets ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (requiring-profiles +uc-claim-profiles+
        (ensure-server)
        (setf fhirabend::*validate-writes* t)
        (unwind-protect
             (flet ((create (rtype body)
                      (multiple-value-bind (status out)
                          (curl-rest "POST" (format nil "/fhir/~a" rtype)
                                     body)
                        (values status (fetch-json-string "id" out) out))))
               (let (patient medication)
                 (multiple-value-bind (status id)
                     (create "Patient"
                             (format nil "{\"resourceType\":\"Patient\",~
                                          \"meta\":{\"profile\":[\"~aus-core-patient\"]},~
                                          \"identifier\":[{\"system\":\"http://example.org/mrn\",\"value\":\"3\"}],~
                                          \"name\":[{\"family\":\"Doe\",\"given\":[\"B\"]}],~
                                          \"gender\":\"male\"}" +uc+))
                   (is (= 201 status))
                   (setf patient id))
                 (multiple-value-bind (status id)
                     (create "Medication" "{\"resourceType\":\"Medication\"}")
                   (is (= 201 status))
                   (setf medication id))
                 ;; (a) the choice slot: medication[x] may only name a Medication
                 (flet ((request (reference)
                          (format nil "{\"resourceType\":\"MedicationRequest\",~
                                       \"status\":\"active\",\"intent\":\"order\",~
                                       \"medicationReference\":{\"reference\":\"~a\"},~
                                       \"subject\":{\"reference\":\"Patient/~a\"}}"
                                  reference patient)))
                   (is (= 201 (create "MedicationRequest"
                                      (request (format nil "Medication/~a"
                                                       medication)))))
                   (multiple-value-bind (status id out)
                       (create "MedicationRequest"
                               (request (format nil "Patient/~a" patient)))
                     (declare (ignore id))
                     (is (= 422 status))
                     (is (search "MedicationRequest.medicationReference" out))
                     (is (search "Medication" out))))
                 ;; (b) a local reference: the contained resource's type
                 ;; meets the element's targets
                 (flet ((observation (contained)
                          (format nil "{\"resourceType\":\"Observation\",~
                                       \"contained\":[~a],~
                                       \"status\":\"final\",\"code\":{\"text\":\"x\"},~
                                       \"subject\":{\"reference\":\"#c1\"}}"
                                  contained)))
                   (is (= 201 (create "Observation"
                                      (observation
                                       "{\"resourceType\":\"Patient\",\"id\":\"c1\"}"))))
                   (multiple-value-bind (status id out)
                       (create "Observation"
                               (observation
                                "{\"resourceType\":\"Medication\",\"id\":\"c1\"}"))
                     (declare (ignore id))
                     (is (= 422 status))
                     (is (search "Observation.subject" out)))
                   ;; a dangling local reference is rejected by ref-1; the target check
                   ;; must not mask it
                   (is (= 422 (create "Observation"
                                      (observation
                                       "{\"resourceType\":\"Patient\",\"id\":\"other\"}")))))
                 ;; (c) a profile-narrowed element pointing at a
                 ;; contained target: conformance decides, not the claim
                 (let ((subject (format nil "Patient/~a" patient)))
                   (is (= 201 (create "Observation"
                                      (contained-lab-observation
                                       subject
                                       "{\"resourceType\":\"Specimen\",\"id\":\"s1\",\"type\":{\"coding\":[{\"system\":\"http://snomed.info/sct\",\"code\":\"119297000\"}]}}"))))
                   ;; claims us-core-specimen without conforming: a contained resource
                   ;; is gated against its base definition only
                   (multiple-value-bind (status id out)
                       (create "Observation"
                               (contained-lab-observation
                                subject
                                (format nil "{\"resourceType\":\"Specimen\",~
                                             \"id\":\"s1\",~
                                             \"meta\":{\"profile\":[\"~aus-core-specimen\"]}}"
                                        +uc+)))
                     (declare (ignore id))
                     (is (= 422 status))
                     (is (search "Observation.specimen" out))))
                 ;; (d) the transaction path walks its entries through the same code
                 (flet ((transaction (contained)
                          (format nil "{\"resourceType\":\"Bundle\",~
                                       \"type\":\"transaction\",\"entry\":[~
                            {\"fullUrl\":\"urn:uuid:44444444-4444-4444-8444-444444444444\",~
                             \"resource\":{\"resourceType\":\"Observation\",~
                               \"contained\":[~a],\"status\":\"final\",~
                               \"code\":{\"text\":\"x\"},~
                               \"subject\":{\"reference\":\"#c1\"}},~
                             \"request\":{\"method\":\"POST\",\"url\":\"Observation\"}}]}"
                                  contained)))
                   (is (= 200 (nth-value
                               0 (curl-rest
                                  "POST" "/fhir"
                                  (transaction
                                   "{\"resourceType\":\"Patient\",\"id\":\"c1\"}")))))
                   (multiple-value-bind (status out)
                       (curl-rest "POST" "/fhir"
                                  (transaction
                                   "{\"resourceType\":\"Medication\",\"id\":\"c1\"}"))
                     (is (= 422 status))
                     (is (search "Observation.subject" out))))))
          (setf fhirabend::*validate-writes* nil)))))

(deftest test-base-post-gate ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (progn
        (ensure-server)
        (setf fhirabend::*validate-writes* t)
        (unwind-protect
             (let ((cs-url (format nil "http://example.org/cs-base~d"
                                   (get-universal-time))))
               (flet ((post (body)
                        (nth-value 0 (curl-rest "POST" "/fhir" body))))
                 ;; structural finding
                 (is (= 422 (post "{\"resourceType\":\"Patient\",\"foo\":1}")))
                 ;; a profile claim is checked against the profile
                 (is (= 422 (post (format nil
                                          "{\"resourceType\":\"Patient\",~
                                            \"meta\":{\"profile\":~
                                             [\"~aus-core-patient\"]},~
                                            \"name\":[{\"family\":\"Base\"}]}"
                                          +uc+))))
                 (is (= 201 (post "{\"resourceType\":\"Patient\",\"name\":[{\"family\":\"Base\"}]}")))
                 ;; a CodeSystem posted here reaches the term tables
                 (is (= 201 (post (format nil
                                          "{\"resourceType\":\"CodeSystem\",~
                                            \"url\":\"~a\",\"status\":\"active\",~
                                            \"content\":\"complete\",~
                                            \"concept\":[{\"code\":\"a\",~
                                              \"display\":\"Alpha\"}]}"
                                          cs-url))))
                 (multiple-value-bind (status body)
                     (curl-rest "GET" (format nil "/fhir/CodeSystem/$lookup~
                                                   ?system=~a&code=a"
                                              (url-encode cs-url)))
                   (is (= 200 status))
                   (is (search "\"valueString\":\"Alpha\"" body)))
                 ;; and the write guard refuses an unresolvable compose
                 (is (= 400 (post (format nil
                                          "{\"resourceType\":\"ValueSet\",~
                                            \"url\":\"~a-vs\",\"status\":\"active\",~
                                            \"compose\":{\"include\":~
                                              [{\"system\":\"~a\",\"filter\":~
                                                [{\"property\":\"concept\",~
                                                  \"op\":\"regex\",~
                                                  \"value\":\"x\"}]}]}}"
                                          cs-url cs-url))))
                 (postmodern:with-connection fhirabend:*db-spec*
                   (fhirabend::%remove-term-system cs-url ""))
                 (is (plusp (fhirabend:compile-terminology)))))
          (setf fhirabend::*validate-writes* nil)))))

(deftest test-bundle-entry-stand-in-arity ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (let ((tenant (fhirabend::%effective-tenant)))
        (fhirabend::with-tenant (tenant)
          (let ((fhirabend::*compile-validators* :eager)
                (fhirabend::*validate-writes* t))
            ;; the compiled tier has to be in play, or the stand-in is
            ;; never called
            (is (fhirabend::%ready-validator "Bundle"))
            (is (fhirabend::%ingest-bundle
                 (jaysimd:document-root
                  (jaysimd:parse-document
                   "{\"resourceType\":\"Bundle\",\"type\":\"transaction\",\"entry\":[{\"fullUrl\":\"urn:uuid:77777777-7777-4777-8777-777777777777\",\"resource\":{\"resourceType\":\"Patient\",\"name\":[{\"family\":\"Arity\"}]},\"request\":{\"method\":\"POST\",\"url\":\"Patient\"}}]}")))))))))

(deftest test-validator-plan-and-cache-directory ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (let ((tenant (fhirabend::%effective-tenant)))
        (fhirabend::with-tenant (tenant)
          (let* ((plan (fhirabend::%tenant-validator-plan))
                 (types (remove-if #'rest plan))
                 (profiles (remove-if-not #'rest plan)))
            (is (equal plan (append types profiles)))
            (is (member '("Patient") types :test #'equal))
            (is (equal (mapcar #'first types)
                       (sort (mapcar #'first types) #'string<)))
            (is (equal (mapcar #'second profiles)
                       (sort (mapcar #'second profiles) #'string<)))
            (is (equal plan (fhirabend::%tenant-validator-plan))))
          (is (equal '(".compiled" "validators")
                     (last (pathname-directory
                            (fhirabend::%code-cache-directory))
                           2)))))))

(deftest test-bundle-scope-spans-claim-check ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (requiring-profiles +uc-claim-profiles+
        (let ((tenant (fhirabend::%effective-tenant))
              (original #'fhirabend::%validate-entry-against-profile)
              (scope :never-called))
          (fhirabend::with-tenant (tenant)
            (let ((fhirabend::*validate-writes* t))
              (unwind-protect
                   (progn
                     (setf (symbol-function
                            'fhirabend::%validate-entry-against-profile)
                           (lambda (&rest arguments)
                             (setf scope (and fhirabend::*bundle-scope*
                                              (gethash
                                               "urn:uuid:11111111-1111-4111-8111-111111111111"
                                               (fhirabend::%bundle-scope-map))
                                              t))
                             (apply original arguments)))
                     ;; the silent-but-conformant Specimen: claims
                     ;; nothing, so the claim check validates it
                     (fhirabend::%ingest-bundle
                      (jaysimd:document-root
                       (jaysimd:parse-document
                        (claim-bundle
                         "{\"resourceType\":\"Specimen\",\"type\":{\"coding\":[{\"system\":\"http://snomed.info/sct\",\"code\":\"119297000\"}]}}")))))
                (setf (symbol-function
                       'fhirabend::%validate-entry-against-profile)
                      original)))
            (is (eq t scope)))))))

(deftest test-entry-profile-alternatives ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (requiring-profiles (list (uc-profile "us-core-observation-lab"))
        (let* ((tenant (fhirabend::%effective-tenant))
               ;; conformant to vitalsigns, and not to the lab profile
               ;; (its category is vital-signs, not laboratory)
               (observation
                 (jaysimd:parse
                  "{\"resourceType\":\"Observation\",\"status\":\"final\",\"category\":[{\"coding\":[{\"system\":\"http://terminology.hl7.org/CodeSystem/observation-category\",\"code\":\"vital-signs\"}]}],\"code\":{\"coding\":[{\"system\":\"http://loinc.org\",\"code\":\"8867-4\"}]},\"subject\":{\"reference\":\"Patient/x\"},\"effectiveDateTime\":\"2023-05-23T10:00:00Z\",\"valueQuantity\":{\"value\":72,\"unit\":\"beats/minute\",\"system\":\"http://unitsofmeasure.org\",\"code\":\"/min\"}}"))
               (vitals "http://hl7.org/fhir/StructureDefinition/vitalsigns")
               (lab (format nil "~aus-core-observation-lab" +uc+)))
          (fhirabend::with-tenant (tenant)
            ;; whichever order the alternatives arrive in, the one the
            ;; resource conforms to satisfies the element
            (is (null (fhirabend::%validate-entry-against-profile
                       observation (list lab vitals) "DiagnosticReport.result"
                       "x")))
            (is (null (fhirabend::%validate-entry-against-profile
                       observation (list vitals lab) "DiagnosticReport.result"
                       "x")))
            ;; ... and with no satisfiable alternative it still rejects
            (is (eql 422
                     (handler-case
                         (progn (fhirabend::%validate-entry-against-profile
                                 observation (list lab)
                                 "DiagnosticReport.result" "x")
                                nil)
                       (fhirabend::fhir-error (e)
                         (fhirabend::fhir-error-status e))))))))))

(deftest test-validate-does-not-resolve-stored-targets ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (let ((tenant (fhirabend::%effective-tenant)))
        (ensure-server)
        (let ((id (create-patient "Resolver")))
          (fhirabend::with-tenant (tenant)
            (let ((reference (format nil "Patient/~a" id)))
              (multiple-value-bind (content state)
                  (fhirabend::%resolve-reference-target reference nil)
                (is (eq :resolved state))
                (is content))
              (let ((fhirabend::*resolve-stored-references* nil))
                (multiple-value-bind (content state)
                    (fhirabend::%resolve-reference-target reference nil)
                  (is (eq :unknown state))
                  (is (null content))))))
          ;; and $validate itself still answers
          (multiple-value-bind (status body)
              (curl-rest "POST" "/fhir/Observation/$validate"
                         (format nil "{\"resourceType\":\"Observation\",~
                                       \"status\":\"final\",~
                                       \"code\":{\"text\":\"x\"},~
                                       \"subject\":{\"reference\":\"Patient/~a\"}}"
                                 id))
            (is (= 200 status))
            (is (search "OperationOutcome" body))
            (is (not (search "Resolver" body))))))))

(deftest test-two-tier-gate ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED — PostgreSQL not reachable")
      (let ((tenant (fhirabend::%effective-tenant)))
        (fhirabend::with-tenant (tenant)
          (let ((fhirabend::*compile-validators* :eager))
            (dolist (json (list
                           ;; conformant
                           "{\"resourceType\":\"Patient\",\"name\":[{\"family\":\"X\"}],\"birthDate\":\"1970-01-01\"}"
                           ;; unknown element
                           "{\"resourceType\":\"Patient\",\"foo\":1}"
                           ;; wrong JSON kind
                           "{\"resourceType\":\"Patient\",\"birthDate\":123}"
                           ;; cardinality: name is 0..*, not an object
                           "{\"resourceType\":\"Patient\",\"name\":{\"family\":\"X\"}}"
                           ;; required element
                           "{\"resourceType\":\"Observation\",\"code\":{\"text\":\"x\"}}"
                           ;; error-severity invariant (pat-1)
                           "{\"resourceType\":\"Patient\",\"contact\":[{\"gender\":\"male\"}]}"))
              (let* ((node (jaysimd:document-root
                            (jaysimd:parse-document json)))
                     (rtype (fhirabend::%get node "resourceType")))
                (multiple-value-bind (conformant decided)
                    (fhirabend::%conformant-p node rtype)
                  (is decided)
                  (let ((errors (remove "warning"
                                        (fhirabend::%schematicl-violations
                                         rtype node)
                                        :key #'second :test #'equal)))
                    (is (eq (and conformant t) (null errors))))))))))))
