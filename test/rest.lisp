;;; SPDX-FileCopyrightText: © 2024 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:fhirabend/test)

(in-suite fhirabend-tests)
(deftest test-end-to-end-errors ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED — PostgreSQL not reachable")
      (progn
        (ensure-server)
        ;; malformed JSON -> 400
        (multiple-value-bind (status body) (post-string "{not json")
          (declare (ignore body))
          (is (= 400 status)))
        ;; valid JSON, not FHIR -> 400
        (multiple-value-bind (status body) (post-string "{\"a\":1}")
          (is (= 400 status))
          (is (search "no resourceType member" body)))
        ;; unknown resource type -> 400 (registry gate)
        (multiple-value-bind (status body)
            (post-string "{\"resourceType\":\"NotAThing\",\"x\":1}")
          (is (= 400 status))
          (is (search "unknown FHIR resource type" body)))
        ;; GET -> 405
        (let ((out (with-output-to-string (s)
                     (uiop:run-program
                      (list "curl" "-s" "-o" "/dev/null" "-w" "%{http_code}"
                            (format nil "http://127.0.0.1:~d/fhir"
                                    *test-port*))
                      :output s))))
          (is (equal "405" out))))))

(deftest test-programmatic-facade ()
  (if (not (db-available-p))
      (warn "fhirabend facade test SKIPPED - PostgreSQL not reachable")
      (progn
        (ensure-server)
        ;; a per-run family name: family= is a starts-with match
        (let* ((family (format nil "Facade~d" (get-universal-time)))
               (id (create-patient family)))
          (multiple-value-bind (status body etag)
              (fhirabend:fhir-read "Patient" id)
            (is (= 200 status))
            (multiple-value-bind (http-status http-body http-headers)
                (curl-rest "GET" (format nil "/fhir/Patient/~a" id))
              (is (= 200 http-status))
              (is (equal http-body body))
              ;; the third value is the wire's ETag, verbatim
              (is (search (format nil "ETag: ~a" etag) http-headers))))
          (multiple-value-bind (status body)
              (fhirabend:fhir-search "Patient"
                                     (format nil "family=~a" family))
            (is (= 200 status))
            (is (search id body))
            (is (search "\"type\":\"searchset\"" body))))
        (is (= 404 (fhirabend:fhir-read
                    "Patient" "00000000-0000-0000-0000-000000000000")))
        (is (= 404 (fhirabend:fhir-expand "http://nope"))))))

(deftest test-programmatic-facade-writes ()
  (if (not (db-available-p))
      (warn "fhirabend facade test SKIPPED - PostgreSQL not reachable")
      (let ((json "{\"resourceType\":\"Patient\",\"name\":[{\"family\":\"Facadewrite\"}]}")
            (updated "{\"resourceType\":\"Patient\",\"name\":[{\"family\":\"Facadekept\"}]}"))
        (ensure-server)
        (multiple-value-bind (status body etag)
            (fhirabend:fhir-create "Patient" json)
          (is (= 201 status))
          ;; a create's third value is the created version
          (is (equal "W/\"1\"" etag))
          (let ((id (fetch-json-string "id" body)))
            ;; the create answers the stored resource, version and all
            (is (search "\"versionId\": \"1\"" body))
            (is (search "Facadewrite" body))
            (multiple-value-bind (http-status http-body)
                (curl-rest "POST" "/fhir/Patient" json)
              (is (= 201 http-status))
              (is (equal (blank-json-string "lastUpdated" http-body)
                         (blank-json-string
                          "lastUpdated"
                          (replace (copy-seq body)
                                   (fetch-json-string "id" http-body)
                                   :start1 (search id body))))))
            ;; the row is stored, and the facade read of it is the
            ;; same text GET answers
            (multiple-value-bind (rstatus rbody)
                (fhirabend:fhir-read "Patient" id)
              (is (= 200 rstatus))
              (is (search "Facadewrite" rbody))
              (is (equal rbody
                         (nth-value 1 (curl-rest
                                       "GET"
                                       (format nil "/fhir/Patient/~a" id))))))
            ;; stale If-Match: 409, row untouched
            (multiple-value-bind (status body)
                (fhirabend:fhir-update "Patient" id updated
                                       :if-match "W/\"7\"")
              (is (= 409 status))
              (is (search "version conflict" body)))
            (is (search "Facadewrite"
                        (nth-value 1 (fhirabend:fhir-read "Patient" id))))
            ;; the current version, carried back as the ETag of the create, goes
            ;; through; the same PUT over the wire answers the same bytes
            (multiple-value-bind (status body new-etag)
                (fhirabend:fhir-update "Patient" id updated
                                       :if-match etag)
              (is (= 200 status))
              (is (equal "W/\"2\"" new-etag))
              (is (search "\"versionId\": \"2\"" body))
              (is (equal (blank-json-string
                          "versionId" (blank-json-string "lastUpdated" body))
                         (blank-json-string
                          "versionId"
                          (blank-json-string
                           "lastUpdated"
                           (nth-value 1 (curl-rest
                                         "PUT"
                                         (format nil "/fhir/Patient/~a" id)
                                         updated)))))))
            (is (search "Facadekept"
                        (nth-value 1 (fhirabend:fhir-read "Patient" id))))))
        ;; octets where text is
        (multiple-value-bind (status body)
            (fhirabend:fhir-create
             "Patient" (sb-ext:string-to-octets json :external-format :utf-8))
          (is (= 201 status))
          (is (not (null (fetch-json-string "id" body)))))
        ;; the gates answer through the facade as they do on the wire
        (is (= 400 (fhirabend:fhir-create
                    "Patient" "{\"resourceType\":\"Observation\"}"))))))

(deftest test-programmatic-facade-transaction ()
  (if (not (db-available-p))
      (warn "fhirabend facade test SKIPPED - PostgreSQL not reachable")
      (let* ((stamp (get-universal-time))
             (family (format nil "Facadetx~d" stamp)))
        (ensure-server)
        (multiple-value-bind (status body)
            (fhirabend:fhir-transaction
             (format nil
                     "{\"resourceType\":\"Bundle\",\"type\":\"transaction\",\"entry\":[
                        {\"fullUrl\":\"urn:uuid:5f1ccc3c-1111-4111-8111-111111111111\",
                         \"resource\":{\"resourceType\":\"Patient\",\"name\":[{\"family\":\"~a\"}]},
                         \"request\":{\"method\":\"POST\",\"url\":\"Patient\"}},
                        {\"resource\":{\"resourceType\":\"Observation\",\"status\":\"final\",
                                       \"code\":{\"text\":\"x\"},
                                       \"subject\":{\"reference\":\"urn:uuid:5f1ccc3c-1111-4111-8111-111111111111\"}},
                         \"request\":{\"method\":\"POST\",\"url\":\"Observation\"}}]}"
                     family))
          (is (= 200 status))
          (is (search "\"type\":\"transaction-response\"" body))
          (is (= 2 (count-substring "201 Created" body)))
          (let ((locations (response-locations body)))
            (is (= 2 (length locations)))
            ;; both entries are in their tables
            (is (= 1 (location-row-exists-p (first locations))))
            (is (= 1 (location-row-exists-p (second locations))))
            ;; and the second entry's urn:uuid now names the first
            ;; entry's minted identifier
            (let ((obs-id (subseq (second locations)
                                  (1+ (position #\/ (second locations))))))
              (postmodern:with-connection fhirabend:*db-spec*
                (is (equal (first locations)
                           (postmodern:query
                            "SELECT j->'subject'->>'reference'
                             FROM r4.observation WHERE id = $1::uuid"
                            obs-id :single))))))))))

(deftest test-programmatic-facade-transaction-refused ()
  (if (not (db-available-p))
      (warn "fhirabend facade test SKIPPED - PostgreSQL not reachable")
      (let* ((stamp (get-universal-time))
             (family (format nil "Facadetxnone~d" stamp)))
        (ensure-server)
        (let* ((id (create-patient "Facadetxtarget"))
               (bundle
                 (format nil
                         "{\"resourceType\":\"Bundle\",\"type\":\"transaction\",\"entry\":[
                            {\"resource\":{\"resourceType\":\"Patient\",\"name\":[{\"family\":\"~a\"}]},
                             \"request\":{\"method\":\"POST\",\"url\":\"Patient\"}},
                            {\"resource\":{\"resourceType\":\"Patient\",\"id\":\"~a\",\"name\":[{\"family\":\"Facadetxlost\"}]},
                             \"request\":{\"method\":\"PUT\",\"url\":\"Patient/~a\",\"ifMatch\":\"W/\\\"7\\\"\"}}]}"
                         family id id)))
          (multiple-value-bind (status body)
              (fhirabend:fhir-transaction bundle)
            (is (= 409 status))
            (is (search "\"resourceType\":\"OperationOutcome\"" body))
            (is (search "version conflict" body))
            ;; the first entry was not stored: the transaction is all
            ;; or nothing on this transport too
            (is (= 0 (patients-named family)))
            ;; and the refusal is the wire's refusal, byte for byte
            (multiple-value-bind (http-status http-body)
                (curl-rest "POST" "/fhir" bundle)
              (is (= 409 http-status))
              (is (equal http-body body))))
          ;; the update target is untouched
          (is (search "Facadetxtarget"
                      (nth-value 1 (fhirabend:fhir-read "Patient" id)))))
        ;; a body that is not a Bundle is refused rather than created
        (let ((family (format nil "Facadetxresource~d" stamp)))
          (multiple-value-bind (status body)
              (fhirabend:fhir-transaction
               (format nil
                       "{\"resourceType\":\"Patient\",\"name\":[{\"family\":\"~a\"}]}"
                       family))
            (is (= 400 status))
            (is (search "\"resourceType\":\"OperationOutcome\"" body))
            (is (search "not a transaction Bundle" body))
            (is (= 0 (patients-named family))))))))

(deftest test-programmatic-facade-refusal ()
  (if (not (db-available-p))
      (warn "fhirabend facade test SKIPPED - PostgreSQL not reachable")
      (let ((plan "{\"resourceType\":\"PlanDefinition\",\"url\":\"http://example.test/PlanDefinition/facade-refusal\",\"status\":\"active\",\"action\":[{\"trigger\":[{\"type\":\"data-added\",\"data\":[{\"type\":\"Observation\"}]}]}]}"))
        (ensure-server)
        (multiple-value-bind (status body etag)
            (fhirabend:fhir-create "PlanDefinition" plan)
          (is (= 422 status))
          (is (null etag))
          (is (search "\"resourceType\":\"OperationOutcome\"" body))
          (is (search "carrying a trigger needs an id" body))
          (multiple-value-bind (http-status http-body)
              (curl-rest "POST" "/fhir/PlanDefinition" plan)
            (is (= 422 http-status))
            (is (equal http-body body)))))))

(deftest test-programmatic-facade-validation-issues ()
  (if (not (db-available-p))
      (warn "fhirabend facade test SKIPPED - PostgreSQL not reachable")
      (let ((doubly-bad "{\"resourceType\":\"Patient\",\"foo\":1,\"bar\":2}")
            (family (format nil "Facader19~d" (get-universal-time))))
        (ensure-server)
        (let ((id (create-patient "Facader19target")))
          (setf fhirabend::*validate-writes* t)
          (unwind-protect
               (progn
                 ;; a create: two findings, two issues, each naming
                 ;; the element it was found at
                 (multiple-value-bind (status body etag)
                     (fhirabend:fhir-create "Patient" doubly-bad)
                   (is (= 422 status))
                   (is (null etag))
                   (is (search "\"resourceType\":\"OperationOutcome\"" body))
                   (is (= 2 (count-substring "\"expression\":[" body)))
                   (is (search "\"expression\":[\"Patient.foo\"]" body))
                   (is (search "\"expression\":[\"Patient.bar\"]" body))
                   (is (search "has no element foo" body))
                   (multiple-value-bind (http-status http-body)
                       (curl-rest "POST" "/fhir/Patient" doubly-bad)
                     (is (= 422 http-status))
                     (is (equal http-body body))))
                 ;; an update of a stored row: refused by the same
                 ;; gate, before the row is touched
                 (multiple-value-bind (status body)
                     (fhirabend:fhir-update "Patient" id doubly-bad)
                   (is (= 422 status))
                   (is (= 2 (count-substring "\"expression\":[" body)))
                   (is (search "\"expression\":[\"Patient.foo\"]" body))
                   (multiple-value-bind (http-status http-body)
                       (curl-rest "PUT" (format nil "/fhir/Patient/~a" id)
                                  doubly-bad)
                     (is (= 422 http-status))
                     (is (equal http-body body))))
                 (is (search "Facader19target"
                             (nth-value 1 (fhirabend:fhir-read "Patient" id))))
                 ;; a transaction whose second entry fails: the
                 ;; expressions are re-rooted on that entry
                 (let ((bundle
                         (format nil
                                 "{\"resourceType\":\"Bundle\",\"type\":\"transaction\",\"entry\":[
                                    {\"resource\":{\"resourceType\":\"Patient\",\"name\":[{\"family\":\"~a\"}]},
                                     \"request\":{\"method\":\"POST\",\"url\":\"Patient\"}},
                                    {\"resource\":~a,
                                     \"request\":{\"method\":\"POST\",\"url\":\"Patient\"}}]}"
                                 family doubly-bad)))
                   (multiple-value-bind (status body)
                       (fhirabend:fhir-transaction bundle)
                     (is (= 422 status))
                     (is (= 2 (count-substring "\"expression\":[" body)))
                     (is (search "\"expression\":[\"Bundle.entry[1].resource.foo\"]"
                                 body))
                     (is (search "\"expression\":[\"Bundle.entry[1].resource.bar\"]"
                                 body))
                     ;; the conformant first entry was not stored
                     (is (= 0 (patients-named family)))
                     (multiple-value-bind (http-status http-body)
                         (curl-rest "POST" "/fhir" bundle)
                       (is (= 422 http-status))
                       (is (equal http-body body))
                       (is (= 0 (patients-named family)))))))
            (setf fhirabend::*validate-writes* nil))))))

(deftest test-programmatic-facade-dangling-reference ()
  (if (not (db-available-p))
      (warn "fhirabend facade test SKIPPED - PostgreSQL not reachable")
      (let ((task "{\"resourceType\":\"Task\",\"status\":\"requested\",\"intent\":\"order\"}"))
        (ensure-server)
        (multiple-value-bind (status body) (fhirabend:fhir-create "Task" task)
          (is (= 201 status))
          (let* ((id (fetch-json-string "id" body))
                 (claimed (format nil "{\"resourceType\":\"Task\",\"status\":\"in-progress\",\"intent\":\"order\",\"owner\":{\"reference\":\"Practitioner/~a\"}}"
                                  (string-downcase (princ-to-string (uuid:make-v4-uuid))))))
            (multiple-value-bind (status body etag)
                (fhirabend:fhir-update "Task" id claimed)
              (is (= 400 status))
              (is (null etag))
              (is (search "\"resourceType\":\"OperationOutcome\"" body))
              (is (search "dangling reference" body))
              (multiple-value-bind (http-status http-body)
                  (curl-rest "PUT" (format nil "/fhir/Task/~a" id) claimed)
                (is (= 400 http-status))
                (is (equal http-body body))))
            ;; and the row is untouched: the refusal is pre-commit
            (let ((stored (nth-value 1 (fhirabend:fhir-read "Task" id))))
              (is (search "requested" stored))
              (is (not (search "in-progress" stored)))))))))

(deftest test-programmatic-facade-add-concept ()
  (if (not (db-available-p))
      (warn "fhirabend facade test SKIPPED - PostgreSQL not reachable")
      (let* ((stamp (get-universal-time))
             (cs-url (format nil "http://example.org/facade-cs~d" stamp))
             (other-url (format nil "http://example.org/facade-other~d"
                                stamp)))
        (ensure-server)
        (is (= 201 (curl-rest
                    "POST" "/fhir/CodeSystem"
                    (format nil "{\"resourceType\":\"CodeSystem\",\"url\":\"~a\",\"name\":\"FacadeCS\",\"status\":\"active\",\"content\":\"complete\",\"concept\":[{\"code\":\"a\",\"display\":\"Alpha\"}]}"
                            cs-url))))
        (is (plusp (fhirabend:compile-terminology)))
        (setf (fhirabend::tenant-owned-systems
               (gethash "r4" fhirabend::*tenants*))
              (list cs-url))
        (multiple-value-bind (status body)
            (fhirabend:fhir-add-concept cs-url "b" "Beta"
                                        :designations
                                        '(("de" . "Beta auf Deutsch")))
          (is (= 200 status))
          ;; the same operation over the wire, on a second code,
          ;; answers the same resource
          (multiple-value-bind (http-status http-body)
              (curl-rest "POST" "/fhir/CodeSystem/$add-concept"
                         (format nil "{\"resourceType\":\"Parameters\",\"parameter\":[{\"name\":\"url\",\"valueUri\":\"~a\"},{\"name\":\"code\",\"valueCode\":\"c\"},{\"name\":\"display\",\"valueString\":\"Gamma\"}]}"
                                 cs-url))
            (is (= 200 http-status))
            (is (equal body http-body))))
        ;; both appends landed
        (let ((expansion (nth-value 1 (fhirabend:fhir-expand
                                       (format nil "~a?fhir_vs" cs-url)))))
          (is (search "\"code\":\"b\",\"display\":\"Beta\"" expansion))
          (is (search "\"code\":\"c\",\"display\":\"Gamma\"" expansion)))
        ;; and the facade's designation with them
        (is (search "\"code\":\"b\",\"display\":\"Beta auf Deutsch\""
                    (nth-value 1 (curl-rest
                                  "GET"
                                  (format nil "/fhir/ValueSet/$expand?url=~a&displayLanguage=de"
                                          (url-encode
                                           (format nil "~a?fhir_vs" cs-url)))))))
        ;; the ownership gate answers through the facade too
        (multiple-value-bind (status body)
            (fhirabend:fhir-add-concept other-url "b" "Beta")
          (is (= 422 status))
          (is (search "not a CodeSystem this tenant owns" body))))))

(deftest test-programmatic-facade-expand-language ()
  (if (not (db-available-p))
      (warn "fhirabend facade test SKIPPED - PostgreSQL not reachable")
      (let* ((cs-url (format nil "http://example.org/facade-lang~d"
                             (get-universal-time)))
             (implicit (format nil "~a?fhir_vs" cs-url)))
        (ensure-server)
        (is (= 201 (curl-rest
                    "POST" "/fhir/CodeSystem"
                    (format nil "{\"resourceType\":\"CodeSystem\",\"url\":\"~a\",\"name\":\"FacadeLangCS\",\"status\":\"active\",\"content\":\"complete\",\"concept\":[{\"code\":\"x\",\"display\":\"Water\",\"designation\":[{\"language\":\"de\",\"value\":\"Wasser\"}]}]}"
                            cs-url))))
        (multiple-value-bind (http-status http-body)
            (curl-rest "GET"
                       (format nil "/fhir/ValueSet/$expand?url=~a&displayLanguage=de"
                               (url-encode implicit)))
          (is (= 200 http-status))
          (is (search "\"display\":\"Wasser\"" http-body))
          (multiple-value-bind (status body)
              (fhirabend:fhir-expand implicit :display-language "de")
            (is (= 200 status))
            (is (equal http-body body))))
        (multiple-value-bind (http-status http-body)
            (curl-rest "GET"
                       (format nil "/fhir/ValueSet/$expand?url=~a&includeDesignations=true"
                               (url-encode implicit)))
          (is (= 200 http-status))
          (is (search "\"designation\"" http-body))
          (multiple-value-bind (status body)
              (fhirabend:fhir-expand implicit :include-designations t)
            (is (= 200 status))
            (is (equal http-body body)))))))

(deftest test-model-complete ()
  (if (not (db-available-p))
      (warn "fhirabend facade test SKIPPED - PostgreSQL not reachable")
      (flet ((both (type path)
               ;; the facade's answer, asserted equal to the wire's
               (multiple-value-bind (status body)
                   (fhirabend:fhir-complete type path)
                 (multiple-value-bind (http-status http-body)
                     (curl-rest "GET" (format nil "/fhir/$complete?type=~a&path=~a"
                                              (url-encode type)
                                              (url-encode path)))
                   (is (= status http-status))
                   (is (equal body http-body)))
                 (values status body))))
        (ensure-server)
        ;; the root: the type's own children
        (multiple-value-bind (status body) (both "Task" "")
          (is (= 200 status))
          (is (search "\"context\":\"Task\"" body))
          (dolist (name '("for" "intent" "restriction" "status"))
            (is (search (format nil "{\"name\":\"~a\"," name) body))))
        ;; a reference leaves the resource
        (multiple-value-bind (status body) (both "Task" "for")
          (is (= 200 status))
          (is (search "\"context\":\"Reference\"" body))
          (dolist (name '("display" "identifier" "reference" "type"))
            (is (search (format nil "{\"name\":\"~a\"," name) body))))
        ;; a backbone continues in a path of the resource's own
        (multiple-value-bind (status body) (both "Task" "restriction")
          (is (= 200 status))
          (is (search "\"context\":\"Task.restriction\"" body))
          (dolist (name '("period" "recipient" "repetitions"))
            (is (search (format nil "{\"name\":\"~a\"," name) body))))
        ;; a choice element is one candidate per type: its base
        ;; name is ambiguous, so it filters rather than walks
        (multiple-value-bind (status body) (both "Observation" "value")
          (is (= 200 status))
          (is (search "\"context\":\"Observation\"" body))
          (is (search "{\"name\":\"valueQuantity\",\"type\":\"Quantity\",\"choice\":true}"
                      body))
          (is (search "{\"name\":\"valueString\",\"type\":\"string\",\"choice\":true}"
                      body))
          ;; every candidate here is one, and none is the model's name
          (is (not (search "value[x]" body))))
        ;; and a concrete choice name walks like any other element
        (multiple-value-bind (status body) (both "Observation" "valueQuantity")
          (is (= 200 status))
          (is (search "\"context\":\"Quantity\"" body)))
        ;; a half-typed last segment filters rather than walks
        (multiple-value-bind (status body) (both "Task" "code.cod")
          (is (= 200 status))
          (is (search "\"context\":\"CodeableConcept\"" body))
          (is (search "{\"name\":\"coding\"" body))
          (is (not (search "{\"name\":\"text\"" body))))
        ;; a primitive is where the walk stops
        (multiple-value-bind (status body) (both "Task" "status.")
          (is (= 200 status))
          (is (equal "{\"context\":null,\"candidates\":[]}" body)))
        ;; a type the model does not have is the one refusal
        (multiple-value-bind (status body) (both "Nosuchtype" "")
          (is (= 404 status))
          (is (search "\"resourceType\":\"OperationOutcome\"" body))
          (is (search "Nosuchtype" body))))))

(deftest test-error-operation-outcome ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED — PostgreSQL not reachable")
      (progn
        (ensure-server)
        (flet ((check (status code method path &optional body)
                 (multiple-value-bind (got out headers)
                     (curl-rest method path body)
                   (is (= status got))
                   (is (search "application/fhir+json" headers))
                   (is (search "\"resourceType\":\"OperationOutcome\"" out))
                   (is (search "\"severity\":\"error\"" out))
                   (is (search (format nil "\"code\":\"~a\"" code) out))
                   (is (search "\"diagnostics\":\"" out))
                   out)))
          ;; 400: malformed JSON (jaysimd:json-parse-error, a separate handler)
          (check 400 "invalid" "POST" "/fhir/Patient" "{not json")
          ;; 400: an unsupported search parameter
          (check 400 "invalid" "GET" "/fhir/Patient?nosuchparam=x")
          ;; 404: unknown resource type, and an unknown id
          (check 404 "not-found" "GET" "/fhir/NotAThing/1")
          (check 404 "not-found" "GET"
                 "/fhir/Patient/00000000-0000-0000-0000-000000000000")
          ;; 404: no tenant at this path at all
          (check 404 "not-found" "GET" "/nowhere/Patient")
          ;; 405: a method the path does not carry
          (check 405 "not-supported" "GET" "/fhir")
          ;; the diagnostics carries the error message verbatim
          (is (search "unknown resource type NotAThing"
                      (check 404 "not-found" "GET" "/fhir/NotAThing/1")))))))

(deftest test-end-to-end-put-update ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED — PostgreSQL not reachable")
      (progn
        (ensure-server)
        (let ((id (create-patient "Before")))
          ;; happy path with matching If-Match
          (multiple-value-bind (status body)
              (put-bundle "Patient" id
                          "{\"resourceType\":\"Patient\",\"name\":[{\"family\":\"After\"}]}"
                          1)
            (is (= 200 status))
            (is (search "\"status\":\"200 OK\"" body))
            (postmodern:with-connection fhirabend:*db-spec*
              (is (equal (list "After" 2)
                         (postmodern:query
                          "SELECT j->'name'->0->>'family', version
                           FROM r4.patient WHERE id = $1::uuid"
                          id :row)))))
          ;; stale If-Match -> whole bundle rejected, row unchanged
          (multiple-value-bind (status body)
              (put-bundle "Patient" id
                          "{\"resourceType\":\"Patient\",\"name\":[{\"family\":\"Lost\"}]}"
                          1)
            (is (= 409 status))
            (is (search "version conflict" body))
            (postmodern:with-connection fhirabend:*db-spec*
              (is (equal "After"
                         (postmodern:query
                          "SELECT j->'name'->0->>'family'
                           FROM r4.patient WHERE id = $1::uuid"
                          id :single)))))
          ;; unknown id -> update-as-create disabled
          (multiple-value-bind (status body)
              (put-bundle "Patient"
                          "00000000-0000-4000-8000-000000000000"
                          "{\"resourceType\":\"Patient\"}")
            (is (= 400 status))
            (is (search "update-as-create is disabled" body)))))))

(deftest test-end-to-end-meta-version ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED — PostgreSQL not reachable")
      (progn
        (ensure-server)
        (let ((id (create-patient "Metaversion")))
          ;; a create reads back at version 1, with an instant
          (multiple-value-bind (status body headers)
              (curl-rest "GET" (format nil "/fhir/Patient/~a" id))
            (is (= 200 status))
            (is (search "\"versionId\": \"1\"" body))
            (is (search "\"lastUpdated\": \"" body))
            (is (search "W/\"1\"" headers)))
          ;; an update whose body insists on the version it last read
          (is (= 200 (curl-rest
                      "PUT" (format nil "/fhir/Patient/~a" id)
                      "{\"resourceType\":\"Patient\",\"meta\":{\"versionId\":\"1\",\"lastUpdated\":\"2000-01-01T00:00:00.000Z\",\"source\":\"aclient\"},\"name\":[{\"family\":\"Metaversion\"}]}")))
          (multiple-value-bind (status body headers)
              (curl-rest "GET" (format nil "/fhir/Patient/~a" id))
            (is (= 200 status))
            (is (search "\"versionId\": \"2\"" body))
            (is (not (search "2000-01-01" body)))
            ;; meta members the server does not own survive
            (is (search "\"source\": \"aclient\"" body))
            (is (search "W/\"2\"" headers)))
          ;; a searchset entry has no ETag: the body's versionId is all a
          ;; client has
          (multiple-value-bind (status body)
              (curl-rest "GET" (format nil "/fhir/Patient?_id=~a" id))
            (is (= 200 status))
            (is (= 1 (fetch-total body)))
            (is (search "\"versionId\": \"2\"" body)))
          ;; and the in-image facade answers what the wire answers
          (is (search "\"versionId\": \"2\""
                      (nth-value 1 (fhirabend:fhir-read "Patient" id))))
          (is (search "\"versionId\": \"2\""
                      (nth-value 1 (fhirabend:fhir-search
                                    "Patient"
                                    (format nil "_id=~a" id))))))
        ;; a facade update from a stale body, read back through the
        ;; facade: the same answer over the other transport
        (let ((id (create-patient "Metafacade")))
          (is (= 200 (fhirabend:fhir-update
                      "Patient" id
                      "{\"resourceType\":\"Patient\",\"meta\":{\"versionId\":\"1\"},\"name\":[{\"family\":\"Metafacade\"}]}")))
          (is (search "\"versionId\": \"2\""
                      (nth-value 1 (fhirabend:fhir-read "Patient" id)))))
        ;; a transaction bundle's created entries start at 1
        (multiple-value-bind (status body)
            (post-string "{\"resourceType\":\"Bundle\",\"type\":\"transaction\",\"entry\":[{\"resource\":{\"resourceType\":\"Patient\",\"name\":[{\"family\":\"Metabundle\"}]},\"request\":{\"method\":\"POST\",\"url\":\"Patient\"}}]}")
          (is (= 200 status))
          (multiple-value-bind (rstatus rbody)
              (curl-rest "GET" (format nil "/fhir/~a"
                                       (first (response-locations body))))
            (is (= 200 rstatus))
            (is (search "\"versionId\": \"1\"" rbody)))))))

(deftest test-end-to-end-external-references ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED — PostgreSQL not reachable")
      (progn
        (ensure-server)
        (let ((id (create-patient "Target")))
          ;; reference to a stored resource: accepted, left as-is
          (multiple-value-bind (status body)
              (post-string
               (format nil
                       "{\"resourceType\":\"Bundle\",\"type\":\"transaction\",\"entry\":[
                          {\"resource\":{\"resourceType\":\"Observation\",\"status\":\"final\",
                                         \"subject\":{\"reference\":\"Patient/~a\"}},
                           \"request\":{\"method\":\"POST\",\"url\":\"Observation\"}}]}"
                       id))
            (is (= 200 status))
            (let ((obs-loc (first (response-locations body))))
              (is (= 1 (location-row-exists-p obs-loc)))))
          ;; dangling literal reference: whole bundle rejected
          (multiple-value-bind (status body)
              (post-string
               "{\"resourceType\":\"Bundle\",\"type\":\"transaction\",\"entry\":[
                  {\"resource\":{\"resourceType\":\"Observation\",\"status\":\"final\",
                                 \"subject\":{\"reference\":\"Patient/11111111-2222-4333-8444-555555555555\"}},
                   \"request\":{\"method\":\"POST\",\"url\":\"Observation\"}}]}")
            (is (= 400 status))
            (is (search "dangling" body)))))))
(deftest test-end-to-end-rest-surface ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED — PostgreSQL not reachable")
      (progn
        (ensure-server)
        ;; create via typed path
        (multiple-value-bind (status body headers)
            (curl-rest "POST" "/fhir/Patient"
                       "{\"resourceType\":\"Patient\",\"name\":[{\"family\":\"Rest\"}]}")
          (is (= 201 status))
          (is (search (format nil "Location: ~a/Patient/" fhirabend:*public-url*) headers))
          ;; no Prefer: the stored resource, stamps and all
          (is (search "\"family\": \"Rest\"" body))
          (is (search "\"versionId\": \"1\"" body))
          (let ((id (fetch-json-string "id" body)))
            ;; read: canonical jsonb text + ETag
            (multiple-value-bind (status body headers)
                (curl-rest "GET" (format nil "/fhir/Patient/~a" id))
              (is (= 200 status))
              (is (search "W/\"1\"" headers))
              (is (search "\"family\": \"Rest\"" body)) ; jsonb text form
              (is (search "application/fhir+json" headers)))
            ;; update: version bumps, DB row changes
            (multiple-value-bind (status body headers)
                (curl-rest "PUT" (format nil "/fhir/Patient/~a" id)
                           "{\"resourceType\":\"Patient\",\"name\":[{\"family\":\"Rested\"}]}")
              (is (= 200 status))
              (is (search "W/\"2\"" headers))
              (is (search "\"family\": \"Rested\"" body))
              (is (search "\"versionId\": \"2\"" body)))
            (postmodern:with-connection fhirabend:*db-spec*
              (is (equal "Rested"
                         (postmodern:query
                          "SELECT j->'name'->0->>'family'
                           FROM r4.patient WHERE id = $1::uuid"
                          id :single))))
            ;; type mismatch body vs url
            (multiple-value-bind (status body)
                (curl-rest "PUT" (format nil "/fhir/Patient/~a" id)
                           "{\"resourceType\":\"Observation\",\"status\":\"final\"}")
              (is (= 400 status))
              (is (search "does not match" body)))
            ;; delete, then read -> 404
            (is (= 204 (curl-rest "DELETE"
                                  (format nil "/fhir/Patient/~a" id))))
            (is (= 404 (curl-rest "GET"
                                  (format nil "/fhir/Patient/~a" id))))
            ;; delete again -> 404
            (is (= 404 (curl-rest "DELETE"
                                  (format nil "/fhir/Patient/~a" id))))))
        ;; type-level GET is search now
        (multiple-value-bind (status body)
            (curl-rest "GET" "/fhir/Patient?_count=1")
          (is (= 200 status))
          (is (search "\"type\":\"searchset\"" body)))
        ;; unknown type segment
        (is (= 404 (curl-rest "GET"
                              "/fhir/NotAThing/00000000-0000-4000-8000-000000000000"))))))

(deftest test-end-to-end-prefer-return ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (let ((patient "{\"resourceType\":\"Patient\",\"name\":[{\"family\":\"Preferred\"}]}")
            (tenant-location (format nil "Location: http://localhost:~d/r4/fhir/Patient/"
                                     *test-port*)))
        (ensure-server)
        ;; no Prefer at all: the stored resource, and a Location
        ;; carrying the tenant segment the request came in on
        (multiple-value-bind (status body headers)
            (curl-rest "POST" "/r4/fhir/Patient" patient)
          (is (= 201 status))
          (is (search tenant-location headers))
          (is (search "W/\"1\"" headers))
          (is (search "application/fhir+json" headers))
          (is (search "\"family\": \"Preferred\"" body))
          (is (search "\"versionId\": \"1\"" body))
          (is (search "\"lastUpdated\"" body))
          (let ((id (fetch-json-string "id" body)))
            (is (= 36 (length id)))
            ;; the create body is the read body, byte for byte
            (is (equal body
                       (nth-value 1 (curl-rest
                                     "GET"
                                     (format nil "/r4/fhir/Patient/~a" id)))))
            ;; an update asking for the representation answers the
            ;; updated resource at its new version
            (multiple-value-bind (status body headers)
                (curl-rest "PUT" (format nil "/r4/fhir/Patient/~a" id)
                           "{\"resourceType\":\"Patient\",\"name\":[{\"family\":\"Preferredagain\"}]}"
                           '("Prefer: return=representation"))
              (is (= 200 status))
              (is (search "W/\"2\"" headers))
              (is (search "\"family\": \"Preferredagain\"" body))
              (is (search "\"versionId\": \"2\"" body)))
            ;; and one asking for none answers none
            (multiple-value-bind (status body headers)
                (curl-rest "PUT" (format nil "/r4/fhir/Patient/~a" id)
                           "{\"resourceType\":\"Patient\",\"name\":[{\"family\":\"Preferredthrice\"}]}"
                           '("Prefer: return=minimal"))
              (is (= 200 status))
              (is (equal "" body))
              (is (search "W/\"3\"" headers)))))
        ;; return=minimal: no body, same status and headers
        (multiple-value-bind (status body headers)
            (curl-rest "POST" "/r4/fhir/Patient" patient
                       '("Prefer: return=minimal"))
          (is (= 201 status))
          (is (equal "" body))
          (is (search tenant-location headers))
          (is (search "W/\"1\"" headers)))
        ;; return=OperationOutcome: the outcome of the write
        (multiple-value-bind (status body headers)
            (curl-rest "POST" "/r4/fhir/Patient" patient
                       '("Prefer: return=OperationOutcome"))
          (is (= 201 status))
          (is (search tenant-location headers))
          (is (search "\"resourceType\":\"OperationOutcome\"" body))
          (is (search "\"severity\":\"information\"" body)))
        ;; a value the specification does not define is a preference,
        ;; not a refusal: the default answers it
        (multiple-value-bind (status body)
            (curl-rest "POST" "/r4/fhir/Patient" patient
                       '("Prefer: return=nonsense"))
          (is (= 201 status))
          (is (search "\"family\": \"Preferred\"" body))))))

(deftest test-end-to-end-history ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED — PostgreSQL not reachable")
      (progn
        (ensure-server)
        (let ((id (create-patient "Historic")))
          (put-bundle "Patient" id
                      "{\"resourceType\":\"Patient\",\"name\":[{\"family\":\"Historic2\"}]}")
          ;; type-level: history bundle with _count cap
          (multiple-value-bind (status body)
              (curl-rest "GET" "/fhir/Patient/_history?_count=1")
            (is (= 200 status))
            (is (search "\"type\":\"history\"" body))
            (is (<= 1 (fetch-total body))))
          ;; instance-level: updated resource shows PUT + current etag
          (multiple-value-bind (status body)
              (curl-rest "GET" (format nil "/fhir/Patient/~a/_history" id))
            (is (= 200 status))
            (is (= 1 (fetch-total body)))
            (is (search "\"method\":\"PUT\"" body))
            (is (search "W/\\\"2\\\"" body)))
          ;; unknown id -> 404; unsupported param -> 400
          (is (= 404 (curl-rest "GET" "/fhir/Patient/00000000-0000-4000-8000-000000000001/_history")))
          (is (= 400 (curl-rest "GET" "/fhir/Patient/_history?_sort=x")))))))
(defun curl-rest-h (method path headers &optional body)
  (let ((out (with-output-to-string (s)
               (uiop:run-program
                (append (list "curl" "-s" "-D" "-" "-X" method)
                        (loop for h in headers nconc (list "-H" h))
                        (when body (list "--data-binary" body))
                        (list (format nil "http://127.0.0.1:~d~a"
                                      *test-port* path)))
                :output s))))
    (let* ((sep (search (format nil "~c~c~c~c" #\Return #\Newline
                                #\Return #\Newline)
                        out))
           (hdrs (subseq out 0 sep))
           (respbody (subseq out (+ sep 4)))
           (status (parse-integer hdrs
                                  :start (1+ (position #\Space hdrs))
                                  :junk-allowed t)))
      (values status respbody hdrs))))
(deftest test-end-to-end-request-headers ()
  ;; If-Match on REST PUT and Prefer: handling=lenient on search
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED — PostgreSQL not reachable")
      (progn
        (ensure-server)
        (let ((id (create-patient "Hdrfam")))
          ;; stale If-Match -> 409, row untouched
          (multiple-value-bind (status body)
              (curl-rest-h "PUT" (format nil "/fhir/Patient/~a" id)
                           '("If-Match: W/\"7\"")
                           "{\"resourceType\":\"Patient\",\"name\":[{\"family\":\"Lost\"}]}")
            (is (= 409 status))
            (is (search "version conflict" body)))
          ;; matching If-Match -> 200, version bumps
          (multiple-value-bind (status body headers)
              (curl-rest-h "PUT" (format nil "/fhir/Patient/~a" id)
                           '("If-Match: W/\"1\"")
                           "{\"resourceType\":\"Patient\",\"name\":[{\"family\":\"Kept\"}]}")
            (declare (ignore body))
            (is (= 200 status))
            (is (search "W/\"2\"" headers)))
          ;; strict default: unknown param 400; lenient: ignored
          (is (= 400 (curl-rest "GET" "/fhir/Patient?nonsense=1&_count=1")))
          (multiple-value-bind (status body)
              (curl-rest-h "GET" "/fhir/Patient?nonsense=1&_count=1"
                           '("Prefer: handling=lenient") nil)
            (is (= 200 status))
            (is (search "\"type\":\"searchset\"" body)))))))

(defun xml-of-json (json)
  (sb-ext:octets-to-string
   (exsimd:write-xml (jaysimd:parse-document json))
   :external-format :utf-8))

(defun blank-uuids (text)
  (cl-ppcre:regex-replace-all
   "[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12}"
   text "UUID"))

(deftest test-end-to-end-xml-output ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (progn
        (ensure-server)
        (let ((id (create-patient "Xmlfam")))
          (flet ((both (path)
                   ;; the same request twice, once per format
                   (multiple-value-bind (json-status json headers)
                       (curl-rest "GET" path)
                     (is (search "application/fhir+json" headers))
                     (multiple-value-bind (xml-status xml xml-headers)
                         (curl-rest "GET" path nil
                                    '("Accept: application/fhir+xml"))
                       (is (= json-status xml-status))
                       (is (search "application/fhir+xml; charset=utf-8"
                                   xml-headers))
                       (is (eql 0 (search "<?xml version=\"1.0\" encoding=\"UTF-8\"?>" xml)))
                       (is (equal (blank-uuids (xml-of-json json))
                                  (blank-uuids xml)))
                       xml))))
            (let ((xml (both (format nil "/fhir/Patient/~a" id))))
              (is (search "<Patient xmlns=\"http://hl7.org/fhir\">" xml))
              (is (search "<family value=\"Xmlfam\"/>" xml)))
            (let ((xml (both (format nil "/fhir/Patient?_id=~a" id))))
              (is (search "<Bundle xmlns=\"http://hl7.org/fhir\">" xml))
              (is (search "<type value=\"searchset\"/>" xml))
              (is (search "<family value=\"Xmlfam\"/>" xml)))
            (let ((xml (both "/fhir/metadata")))
              (is (search "<CapabilityStatement xmlns=\"http://hl7.org/fhir\">" xml))
              (is (search "<format value=\"application/fhir+xml\"/>" xml)))
            ;; an error body is a resource too, and a client that
            ;; asked for XML cannot read a JSON OperationOutcome
            (let ((xml (both "/fhir/NotAThing/1")))
              (is (search "<OperationOutcome xmlns=\"http://hl7.org/fhir\">" xml))
              (is (search "<severity value=\"error\"/>" xml))
              (is (search "<code value=\"not-found\"/>" xml))))))))

(deftest test-end-to-end-format-negotiation ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (progn
        (ensure-server)
        (let ((id (create-patient "Negotiated")))
          (flet ((xml-p (path &optional headers)
                   (multiple-value-bind (status body response-headers)
                       (curl-rest "GET" path nil headers)
                     (is (= 200 status))
                     (let ((xml (and (search "application/fhir+xml"
                                             response-headers)
                                     t)))
                       ;; the header and the body agree, always
                       (is (eq xml (and (eql 0 (search "<?xml" body)) t)))
                       xml))))
            (let ((instance (format nil "/fhir/Patient/~a" id)))
              ;; every spelling _format takes for XML
              (is (xml-p (format nil "~a?_format=xml" instance)))
              (is (xml-p (format nil "~a?_format=text/xml" instance)))
              (is (xml-p (format nil "~a?_format=application/xml" instance)))
              (is (xml-p (format nil "~a?_format=application/fhir%2Bxml"
                                 instance)))
              ;; and the same one with the plus sent raw, which the
              ;; query string decodes as a space
              (is (xml-p (format nil "~a?_format=application/fhir+xml"
                                 instance)))
              ;; JSON stays JSON, by default and by name
              (is (not (xml-p instance)))
              (is (not (xml-p (format nil "~a?_format=json" instance))))
              (is (not (xml-p (format nil "~a?_format=application/fhir+json"
                                      instance))))
              ;; a value naming neither format is ignored
              (is (not (xml-p (format nil "~a?_format=nonsense" instance))))
              ;; the parameter wins over the header
              (is (not (xml-p (format nil "~a?_format=json" instance)
                              '("Accept: application/fhir+xml"))))
              (is (xml-p (format nil "~a?_format=xml" instance)
                         '("Accept: application/fhir+json")))
              ;; weights decide between the two, and a tie goes to JSON
              (is (xml-p instance '("Accept: application/fhir+json;q=0.5, application/fhir+xml;q=0.9")))
              (is (not (xml-p instance '("Accept: application/fhir+json;q=0.9, application/fhir+xml;q=0.5"))))
              (is (not (xml-p instance '("Accept: application/fhir+json, application/fhir+xml"))))
              (is (not (xml-p instance '("Accept: */*"))))
              (is (not (xml-p instance '("Accept: text/html"))))
              ;; a search and a history bundle take the parameter
              ;; without the query compiler refusing it
              (is (xml-p (format nil "/fhir/Patient?_id=~a&_format=xml" id)))
              (is (xml-p (format nil "/fhir/Patient/~a/_history?_format=xml"
                                 id)))))
          ;; the capability statement declares both formats in JSON too,
          ;; which is where a client looks before it asks for either
          (multiple-value-bind (status body) (curl-rest "GET" "/fhir/metadata")
            (is (= 200 status))
            (is (search "\"application/fhir+json\"" body))
            (is (search "\"application/fhir+xml\"" body)))))))

(defun canonical-resource (json)
  (blank-json-string
   "id" (blank-json-string
         "lastUpdated" (blank-json-string "reference" json))))

(defun same-tape-p (ours theirs)
  (let ((a (jaysimd:document-tape ours))
        (b (jaysimd:document-tape theirs)))
    (and (= (jaysimd:tape-word-count a) (jaysimd:tape-word-count b))
         (loop for i below (jaysimd:tape-word-count a)
               always (= (aref (jaysimd:tape-words a) i)
                         (aref (jaysimd:tape-words b) i)))
         (= (jaysimd::tape-strings-end a) (jaysimd::tape-strings-end b))
         (loop for i below (jaysimd::tape-strings-end a)
               always (= (aref (jaysimd:tape-strings a) i)
                         (aref (jaysimd:tape-strings b) i))))))

(deftest test-end-to-end-xml-input ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (progn
        (ensure-server)
        (let* ((json "{\"resourceType\":\"Patient\",\"active\":true,\"name\":[{\"family\":\"Xmlin\",\"given\":[\"Ada\",\"Lou\"]}],\"birthDate\":\"1815-12-10\"}")
               (xml (xml-of-json json)))
          (flet ((write-resource (method path type body)
                   (curl-rest-h method path
                                (list (format nil "Content-Type: ~a" type))
                                body))
                 (stored (path)
                   (multiple-value-bind (status body) (curl-rest "GET" path)
                     (is (= 200 status))
                     (canonical-resource body))))
            ;; the same create in both formats, compared as stored
            (let (ids)
              (dolist (both (list (list json "application/fhir+json")
                                  (list xml "application/fhir+xml")
                                  (list xml "application/xml")
                                  (list xml "text/xml")))
                (multiple-value-bind (status body)
                    (write-resource "POST" "/fhir/Patient"
                                    (second both) (first both))
                  (is (= 201 status))
                  (push (fetch-json-string "id" body) ids)))
              (let ((answers (mapcar (lambda (id)
                                       (stored (format nil "/fhir/Patient/~a"
                                                       id)))
                                     ids)))
                (is (= 4 (length answers)))
                ;; one stored resource, written four ways
                (is (every (lambda (a) (equal a (first answers)))
                           (rest answers))))
              ;; an update takes XML too, and the row it leaves is the
              ;; row the same update in JSON leaves
              (let ((xml-id (first ids))
                    (json-id (first (last ids)))
                    (update "{\"resourceType\":\"Patient\",\"active\":false,\"name\":[{\"family\":\"Updated\"}]}"))
                (multiple-value-bind (status body)
                    (write-resource "PUT" (format nil "/fhir/Patient/~a"
                                                  xml-id)
                                    "application/fhir+xml"
                                    (xml-of-json update))
                  (is (= 200 status))
                  (is (equal "Updated" (fetch-json-string "family" body))))
                (is (= 200 (write-resource "PUT"
                                           (format nil "/fhir/Patient/~a"
                                                   json-id)
                                           "application/fhir+json" update)))
                (is (equal (stored (format nil "/fhir/Patient/~a" json-id))
                           (stored (format nil "/fhir/Patient/~a" xml-id))))))
            ;; the two bodies above are one document
            (is (same-tape-p (exsimd:parse-xml xml)
                             (jaysimd:parse-document json)))
            ;; an operation that takes a resource body takes it in XML
            (multiple-value-bind (status body)
                (write-resource "POST" "/fhir/Patient/$validate"
                                "application/fhir+xml" xml)
              (is (= 200 status))
              (is (search "\"resourceType\":\"OperationOutcome\"" body)))
            ;; a body is never sniffed: the content type decides
            (multiple-value-bind (status body)
                (write-resource "POST" "/fhir/Patient"
                                "application/fhir+json" xml)
              (is (= 400 status))
              (is (search "\"resourceType\":\"OperationOutcome\"" body)))
            ;; XML that is not well formed, and XML naming an element
            ;; FHIR R4 does not define
            (multiple-value-bind (status body)
                (write-resource "POST" "/fhir/Patient"
                                "application/fhir+xml"
                                "<Patient xmlns=\"http://hl7.org/fhir\"><name><family value=\"Broken\"/></Patient>")
              (is (= 400 status))
              (is (search "\"resourceType\":\"OperationOutcome\"" body))
              (is (search "of the XML input" body)))
            (multiple-value-bind (status body)
                (write-resource "POST" "/fhir/Patient"
                                "application/fhir+xml"
                                "<Patient xmlns=\"http://hl7.org/fhir\"><nosuchthing value=\"1\"/></Patient>")
              (is (= 400 status))
              (is (search "Patient.nosuchthing" body)))
            ;; and a client speaking XML in both directions reads the
            ;; refusal in XML
            (multiple-value-bind (status body)
                (curl-rest-h "POST" "/fhir/Patient"
                             '("Content-Type: application/fhir+xml"
                               "Accept: application/fhir+xml")
                             "<Patient xmlns=\"http://hl7.org/fhir\"><nosuchthing value=\"1\"/></Patient>")
              (is (= 400 status))
              (is (search "<OperationOutcome xmlns=\"http://hl7.org/fhir\">"
                          body))
              (is (search "Patient.nosuchthing" body))))))))

(defun xml-transaction-bundle ()
  "{\"resourceType\":\"Bundle\",\"type\":\"transaction\",\"entry\":[
     {\"fullUrl\":\"urn:uuid:77777777-7777-4777-8777-777777777777\",
      \"resource\":{\"resourceType\":\"Patient\",\"name\":[{\"family\":\"Txnxml\"}]},
      \"request\":{\"method\":\"POST\",\"url\":\"Patient\"}},
     {\"fullUrl\":\"urn:uuid:88888888-8888-4888-8888-888888888888\",
      \"resource\":{\"resourceType\":\"Observation\",\"status\":\"final\",
                    \"code\":{\"text\":\"body weight\"},
                    \"subject\":{\"reference\":\"urn:uuid:77777777-7777-4777-8777-777777777777\"},
                    \"valueQuantity\":{\"value\":72.5,\"unit\":\"kg\"}},
      \"request\":{\"method\":\"POST\",\"url\":\"Observation\"}}]}")

(deftest test-end-to-end-xml-transaction ()
  (let ((fixture (asdf:system-relative-pathname
                  "fhirabend"
                  "conformance/isik/fixtures/basis-bundle.json")))
    (cond
      ((not (db-available-p))
       (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable"))
      (t
       (ensure-server)
       (flet ((transact (headers body)
                (multiple-value-bind (status response)
                    (curl-rest-h "POST" "/fhir" headers body)
                  (is (= 200 status))
                  (is (search "\"type\":\"transaction-response\"" response))
                  (response-locations response)))
              (read-entry (location)
                (multiple-value-bind (status body)
                    (curl-rest "GET" (format nil "/fhir/~a" location))
                  (is (= 200 status))
                  (canonical-resource body))))
         ;; the same transaction in both formats, entry by entry
         (let* ((json (xml-transaction-bundle))
                (from-json (transact '("Content-Type: application/fhir+json")
                                     json))
                (from-xml (transact '("Content-Type: application/fhir+xml")
                                    (xml-of-json json))))
           (is (= 2 (length from-xml)))
           (is (= (length from-json) (length from-xml)))
           (loop for a in from-json
                 for b in from-xml
                 do (is (= 1 (location-row-exists-p b)))
                    (is (equal (read-entry a) (read-entry b)))))
         ;; and the ISiK fixture, converted to XML here
         (if (not (probe-file fixture))
             (warn "ISiK fixture bundle not present - conversion skipped")
             (uiop:with-temporary-file
                 (:pathname p :stream s :direction :output
                  :element-type '(unsigned-byte 8))
               (write-sequence (exsimd:write-xml
                                (jaysimd:parse-document
                                 (uiop:read-file-string fixture)))
                               s)
               (close s)
               (postmodern:with-connection fhirabend:*db-spec*
                 (dolist (table '("codesystem" "valueset"))
                   (postmodern:execute
                    (format nil "DELETE FROM r4.\"~a\" ~
                                 WHERE j->>'url' LIKE 'http://example.org/%'"
                            table))))
               (let ((locations
                       (transact '("Content-Type: application/fhir+xml")
                                 (format nil "@~a" (namestring p)))))
                 (is (= 32 (length locations)))
                 (dolist (location locations)
                   (is (= 1 (location-row-exists-p location))))
                 ;; an identifier and a German name: where a byte-level mistake in
                 ;; the conversion would show
                 (let ((all (with-output-to-string (out)
                              (dolist (location locations)
                                (write-string (nth-value
                                               1 (curl-rest
                                                  "GET"
                                                  (format nil "/fhir/~a"
                                                          location)))
                                              out)))))
                   (is (search "X485231029" all))
                   (is (search "Gräfin" all)))))))))))
