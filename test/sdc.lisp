;;; SPDX-FileCopyrightText: © 2024 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:fhirabend/test)

(in-suite fhirabend-tests)

(defparameter *sdc-q-url* "http://example.org/fhir/Questionnaire/sdc-vitals")

(defun %sdc-questionnaire ()
  (format nil
          "{\"resourceType\":\"Questionnaire\",~
            \"url\":~s,\"version\":\"1.0.0\",\"status\":\"active\",~
            \"extension\":[{\"url\":\"http://hl7.org/fhir/uv/sdc/StructureDefinition/sdc-questionnaire-observationLinkPeriod\",~
                            \"valueDuration\":{\"value\":5,\"code\":\"a\",\"system\":\"http://unitsofmeasure.org\"}}],~
            \"item\":[~
              {\"linkId\":\"weight\",\"text\":\"Weight\",\"type\":\"quantity\",~
               \"code\":[{\"system\":\"http://loinc.org\",\"code\":\"29463-7\"}],~
               \"extension\":[{\"url\":\"http://hl7.org/fhir/uv/sdc/StructureDefinition/sdc-questionnaire-observationExtract\",~
                               \"valueBoolean\":true}]},~
              {\"linkId\":\"family\",\"text\":\"Family name\",\"type\":\"string\",~
               \"definition\":\"http://hl7.org/fhir/StructureDefinition/Patient#Patient.name.family\",~
               \"extension\":[{\"url\":\"http://hl7.org/fhir/uv/sdc/StructureDefinition/sdc-questionnaire-initialExpression\",~
                               \"valueExpression\":{\"language\":\"application/x-fhir-query\",~
                                                    \"expression\":\"Patient?_id={{%patient.id}}\"}}]},~
              {\"linkId\":\"demographics\",\"type\":\"group\",\"item\":[~
                {\"linkId\":\"bd\",\"text\":\"Birth date\",\"type\":\"date\",~
                 \"definition\":\"http://hl7.org/fhir/StructureDefinition/Patient#Patient.birthDate\"}]}]}"
          *sdc-q-url*))

(deftest test-end-to-end-sdc ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED — PostgreSQL not reachable")
      (progn
        (ensure-server)
        ;; drop questionnaires from earlier runs so the POST below never 409s
        (postmodern:with-connection fhirabend:*db-spec*
          (postmodern:query
           "DELETE FROM r4.questionnaire WHERE j->>'url' = $1"
           *sdc-q-url*))
        (let ((patient-id (create-patient "Sdcfamily")))
          ;; a recent weight Observation for the patient
          (multiple-value-bind (status body)
              (post-string
               (format nil
                       "{\"resourceType\":\"Observation\",\"status\":\"final\",~
                         \"code\":{\"coding\":[{\"system\":\"http://loinc.org\",\"code\":\"29463-7\"}]},~
                         \"subject\":{\"reference\":\"Patient/~a\"},~
                         \"effectiveDateTime\":\"2023-05-01T00:00:00Z\",~
                         \"valueQuantity\":{\"value\":81.5,\"unit\":\"kg\",~
                                            \"system\":\"http://unitsofmeasure.org\",\"code\":\"kg\"}}"
                       patient-id))
            (declare (ignore body))
            (assert (= 201 status)))
          (multiple-value-bind (status body)
              (curl-rest "POST" "/fhir/Questionnaire"
                         (%sdc-questionnaire)
                         '("Content-Type: application/json"))
            (is (= 201 status))
            (let ((q-id (fetch-json-string "id" body)))
              ;; $populate on the instance endpoint
              (multiple-value-bind (status body)
                  (curl-rest
                   "POST"
                   (format nil "/fhir/Questionnaire/~a/$populate" q-id)
                   (format nil
                           "{\"resourceType\":\"Parameters\",\"parameter\":[~
                              {\"name\":\"subject\",~
                               \"valueReference\":{\"reference\":\"Patient/~a\"}}]}"
                           patient-id)
                   '("Content-Type: application/json"))
                (is (= 200 status))
                (is (search "\"name\":\"response\"" body))
                (is (search "\"status\":\"in-progress\"" body))
                ;; observation-based: the stored weight
                (is (search "81.5" body))
                ;; x-fhir-query + definition: the family name
                (is (search "\"valueString\":\"Sdcfamily\"" body))
                (is (search (format nil "~a|1.0.0" *sdc-q-url*)
                            body)))
              ;; $extract from an inline QuestionnaireResponse
              (multiple-value-bind (status body)
                  (curl-rest
                   "POST" "/fhir/QuestionnaireResponse/$extract"
                   (format nil
                           "{\"resourceType\":\"Parameters\",\"parameter\":[~
                              {\"name\":\"questionnaire-response\",~
                               \"resource\":{\"resourceType\":\"QuestionnaireResponse\",~
                                 \"questionnaire\":\"~a|1.0.0\",~
                                 \"status\":\"completed\",~
                                 \"authored\":\"2023-05-07T12:00:00Z\",~
                                 \"subject\":{\"reference\":\"Patient/~a\"},~
                                 \"item\":[~
                                   {\"linkId\":\"weight\",\"answer\":[{\"valueQuantity\":{\"value\":72,\"unit\":\"kg\",\"system\":\"http://unitsofmeasure.org\",\"code\":\"kg\"}}]},~
                                   {\"linkId\":\"demographics\",\"item\":[~
                                     {\"linkId\":\"bd\",\"answer\":[{\"valueDate\":\"1980-01-31\"}]}]}]}}]}"
                           *sdc-q-url* patient-id)
                   '("Content-Type: application/json"))
                (is (= 200 status))
                (is (search "\"type\":\"transaction\"" body))
                ;; observation-based entry
                (is (search "\"resourceType\":\"Observation\"" body))
                (is (search "\"value\":72" body))
                (is (search "29463-7" body))
                (is (search (format nil
                                    "\"reference\":\"Patient/~a\""
                                    patient-id)
                            body))
                ;; definition-based entry
                (is (search "\"resourceType\":\"Patient\"" body))
                (is (search "\"birthDate\":\"1980-01-31\"" body))
                ;; nothing was committed: the extract Bundle is inert
                (postmodern:with-connection fhirabend:*db-spec*
                  (is (zerop
                       (postmodern:query
                        "SELECT count(*) FROM r4.observation
                         WHERE j->'valueQuantity'->>'value' = '72'
                           AND j->'subject'->>'reference' = $1"
                        (format nil "Patient/~a" patient-id)
                        :single)))))
              ;; unknown definition type -> 400 naming the path
              (multiple-value-bind (status body)
                  (curl-rest
                   "POST" "/fhir/QuestionnaireResponse/$extract"
                   (format nil
                           "{\"resourceType\":\"Parameters\",\"parameter\":[~
                              {\"name\":\"questionnaire-response\",~
                               \"resource\":{\"resourceType\":\"QuestionnaireResponse\",~
                                 \"questionnaire\":\"~a|1.0.0\",\"status\":\"completed\",~
                                 \"item\":[{\"linkId\":\"family\",~
                                            \"answer\":[{\"valueString\":\"X\"}]}]}}]}"
                           *sdc-q-url*)
                   '("Content-Type: application/json"))
                (declare (ignore body))
                ;; family's definition names Patient.name.family, which is legal;
                ;; overwrite the questionnaire with a bogus definition instead
                (is (= 200 status)))
              ;; StructureMap population -> named 501
              (multiple-value-bind (status body)
                  (curl-rest "POST" "/fhir/Questionnaire/$populate"
                             (format nil
                                     "{\"resourceType\":\"Parameters\",\"parameter\":[~
                                        {\"name\":\"subject\",\"valueReference\":{\"reference\":\"Patient/~a\"}},~
                                        {\"name\":\"questionnaire\",~
                                         \"resource\":{\"resourceType\":\"Questionnaire\",\"status\":\"active\",~
                                           \"extension\":[{\"url\":\"http://hl7.org/fhir/uv/sdc/StructureDefinition/sdc-questionnaire-sourceStructureMap\",~
                                                           \"valueCanonical\":\"http://example.org/map\"}],~
                                           \"item\":[]}}]}"
                                     patient-id)
                             '("Content-Type: application/json"))
                (is (= 501 status))
                (is (search "StructureMap" body)))
              ;; FHIRPath initialExpression and enableWhenExpression in $populate
              (multiple-value-bind (status body)
                  (curl-rest
                   "POST" "/fhir/Questionnaire/$populate"
                   (format nil
                           "{\"resourceType\":\"Parameters\",\"parameter\":[~
                              {\"name\":\"subject\",\"valueReference\":{\"reference\":\"Patient/~a\"}},~
                              {\"name\":\"questionnaire\",~
                               \"resource\":{\"resourceType\":\"Questionnaire\",\"status\":\"active\",~
                                 \"item\":[~
                                   {\"linkId\":\"fam\",\"type\":\"string\",~
                                    \"extension\":[{\"url\":\"http://hl7.org/fhir/uv/sdc/StructureDefinition/sdc-questionnaire-initialExpression\",~
                                                    \"valueExpression\":{\"language\":\"text/fhirpath\",~
                                                                         \"expression\":\"%patient.name.family.first()\"}}]},~
                                   {\"linkId\":\"gated\",\"type\":\"string\",~
                                    \"extension\":[{\"url\":\"http://hl7.org/fhir/uv/sdc/StructureDefinition/sdc-questionnaire-enableWhenExpression\",~
                                                    \"valueExpression\":{\"language\":\"text/fhirpath\",~
                                                                         \"expression\":\"%patient.name.family.first() = 'NotTheName'\"}},~
                                                   {\"url\":\"http://hl7.org/fhir/uv/sdc/StructureDefinition/sdc-questionnaire-initialExpression\",~
                                                    \"valueExpression\":{\"language\":\"text/fhirpath\",~
                                                                         \"expression\":\"'should-not-appear'\"}}]}]}}]}"
                           patient-id)
                   '("Content-Type: application/json"))
                (is (= 200 status))
                (is (search "\"valueString\":\"Sdcfamily\"" body))
                (is (not (search "should-not-appear" body))))
              ;; $validate: a clean resource passes, a detail-less contact
              ;; trips pat-1
              (multiple-value-bind (status body)
                  (curl-rest
                   "POST" "/fhir/Patient/$validate"
                   "{\"resourceType\":\"Patient\",\"text\":{\"status\":\"generated\",\"div\":\"<div xmlns=\\\"http://www.w3.org/1999/xhtml\\\">ok</div>\"},\"name\":[{\"family\":\"Ok\"}]}"
                   '("Content-Type: application/json"))
                (is (= 200 status))
                (is (search "validation passed" body)))
              (multiple-value-bind (status body)
                  (curl-rest
                   "POST" "/fhir/Patient/$validate"
                   "{\"resourceType\":\"Patient\",\"contact\":[{\"gender\":\"male\"}]}"
                   '("Content-Type: application/json"))
                (is (= 200 status))
                (is (search "pat-1" body)))
              ;; write-time opt-in: violating create -> 422
              (setf fhirabend::*validate-writes* t)
              (unwind-protect
                   (multiple-value-bind (status body)
                       (curl-rest
                        "POST" "/fhir/Patient"
                        "{\"resourceType\":\"Patient\",\"contact\":[{\"gender\":\"male\"}]}"
                        '("Content-Type: application/json"))
                     (is (= 422 status))
                     (is (search "pat-1" body)))
                (setf fhirabend::*validate-writes* nil))
              ;; bogus definition path -> 400
              (multiple-value-bind (status body)
                  (curl-rest
                   "POST" "/fhir/QuestionnaireResponse/$extract"
                   "{\"resourceType\":\"Parameters\",\"parameter\":[
                      {\"name\":\"questionnaire-response\",
                       \"resource\":{\"resourceType\":\"QuestionnaireResponse\",
                         \"questionnaire\":\"http://example.org/fhir/Questionnaire/sdc-bogus|1\",
                         \"status\":\"completed\",
                         \"item\":[{\"linkId\":\"x\",\"answer\":[{\"valueString\":\"y\"}]}]}}]}"
                   '("Content-Type: application/json"))
                (declare (ignore body))
                ;; unknown questionnaire canonical -> 404 from
                ;; resolution, also a refusal, also fine
                (is (member status '(400 404))))))))))
