;;; SPDX-FileCopyrightText: © 2024 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:fhirabend/test)

(in-suite fhirabend-tests)
(deftest test-end-to-end-small-resource ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED — PostgreSQL not reachable")
      (progn
        (ensure-server)
        (multiple-value-bind (status body)
            (post-string "{\"resourceType\":\"Patient\",\"id\":\"p1\",\"active\":true,\"score\":0.30}")
          (is (= 201 status))
          ;; the create answers the stored resource, so its text is PostgreSQL's
          (is (search "\"resourceType\": \"Patient\"" body))
          (let ((id (fetch-json-string "id" body)))
            (is (= 36 (length id)))    ; server-assigned v4 uuid
            (postmodern:with-connection fhirabend:*db-spec*
              ;; stored value = jsonb_in of the same doc with the client id replaced
              ;; by the server id; meta is the server's own and is compared apart
              (is (postmodern:query
                   "SELECT j - 'meta' = jsonb_set(
                      '{\"resourceType\":\"Patient\",\"id\":\"p1\",\"active\":true,\"score\":0.30}'::jsonb,
                      '{id}', to_jsonb($1::text))
                    FROM r4.patient WHERE id = $1::uuid"
                   id :single))
              (is (equal (list "fhirabend" "1" t)
                         (postmodern:query
                          "SELECT j->'meta'->>'source',
                                  j->'meta'->>'versionId',
                                  (j->'meta'->>'lastUpdated') IS NOT NULL
                             FROM r4.patient WHERE id = $1::uuid"
                          id :row))))
            ;; the client-supplied id never lands anywhere
            (is (zerop (postmodern:with-connection fhirabend:*db-spec*
                         (postmodern:query
                          "SELECT count(*) FROM r4.patient WHERE j->>'id' = 'p1'"
                          :single)))))))))

(deftest test-end-to-end-bundle-split ()
  ;; two-entry transaction bundle with an urn:uuid cross-reference:
  ;; two typed rows, reference rewritten to the server-assigned id
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED — PostgreSQL not reachable")
      (progn
        (ensure-server)
        (multiple-value-bind (status body)
            (post-string
             "{\"resourceType\":\"Bundle\",\"type\":\"transaction\",\"entry\":[
                {\"fullUrl\":\"urn:uuid:11111111-1111-1111-1111-111111111111\",
                 \"resource\":{\"resourceType\":\"Patient\",\"name\":[{\"family\":\"Doe\"}]},
                 \"request\":{\"method\":\"POST\",\"url\":\"Patient\"}},
                {\"fullUrl\":\"urn:uuid:22222222-2222-2222-2222-222222222222\",
                 \"resource\":{\"resourceType\":\"Observation\",\"status\":\"final\",
                               \"subject\":{\"reference\":\"urn:uuid:11111111-1111-1111-1111-111111111111\"}},
                 \"request\":{\"method\":\"POST\",\"url\":\"Observation\"}}]}")
          (is (= 200 status))
          (is (search "\"type\":\"transaction-response\"" body))
          (is (= 2 (count-substring "201 Created" body)))
          (let ((locations (response-locations body)))
            (is (= 2 (length locations)))
            (is (eql 0 (search "Patient/" (first locations))))
            (is (eql 0 (search "Observation/" (second locations))))
            (dolist (location locations)
              (is (= 1 (location-row-exists-p location))))
            ;; the subject now references the minted Patient id, not the urn:uuid
            (let ((obs-id (subseq (second locations)
                                  (1+ (position #\/ (second locations))))))
              (is (equal (first locations)
                         (postmodern:with-connection fhirabend:*db-spec*
                           (postmodern:query
                            "SELECT j->'subject'->>'reference'
                             FROM r4.observation WHERE id = $1::uuid"
                            obs-id :single))))))))))

(deftest test-end-to-end-bundle-as-unit ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED — PostgreSQL not reachable")
      (progn
        (ensure-server)
        (setf fhirabend::*validate-writes* t)
        (unwind-protect
             (flet ((post (body) (nth-value 0 (curl-rest "POST" "/fhir" body))))
               ;; bdl-5: an entry with neither resource nor request nor response
               (multiple-value-bind (status body)
                   (curl-rest "POST" "/fhir"
                              "{\"resourceType\":\"Bundle\",\"type\":\"transaction\",\"entry\":[{\"fullUrl\":\"urn:uuid:11111111-1111-1111-1111-111111111111\"}]}")
                 (is (= 422 status))
                 (is (search "bdl-5" body)))
               ;; bdl-8: a version-specific fullUrl
               (multiple-value-bind (status body)
                   (curl-rest "POST" "/fhir"
                              "{\"resourceType\":\"Bundle\",\"type\":\"transaction\",\"entry\":[{\"fullUrl\":\"http://example.test/fhir/Patient/1/_history/2\",\"resource\":{\"resourceType\":\"Patient\"},\"request\":{\"method\":\"POST\",\"url\":\"Patient\"}}]}")
                 (is (= 422 status))
                 (is (search "bdl-8" body)))
               ;; Bundle-level structure: an unknown member and a missing required one
               (is (= 422 (post "{\"resourceType\":\"Bundle\",\"type\":\"transaction\",\"bogus\":1,\"entry\":[{\"resource\":{\"resourceType\":\"Patient\"},\"request\":{\"method\":\"POST\",\"url\":\"Patient\"}}]}")))
               (is (= 422 (post "{\"resourceType\":\"Bundle\",\"entry\":[{\"resource\":{\"resourceType\":\"Patient\"},\"request\":{\"method\":\"POST\",\"url\":\"Patient\"}}]}")))
               ;; a conformant transaction still commits
               (is (= 200 (post "{\"resourceType\":\"Bundle\",\"type\":\"transaction\",\"entry\":[{\"fullUrl\":\"urn:uuid:33333333-3333-3333-3333-333333333333\",\"resource\":{\"resourceType\":\"Patient\",\"name\":[{\"family\":\"Unit\"}]},\"request\":{\"method\":\"POST\",\"url\":\"Patient\"}}]}"))))
          (setf fhirabend::*validate-writes* nil)))))

(defun document-bundle ()
  "{\"resourceType\":\"Bundle\",\"type\":\"document\",\"entry\":[
     {\"fullUrl\":\"urn:uuid:aaaaaaaa-aaaa-4aaa-8aaa-aaaaaaaaaaaa\",
      \"resource\":{\"resourceType\":\"Patient\",\"name\":[{\"family\":\"Doc\"}]}},
     {\"fullUrl\":\"urn:uuid:bbbbbbbb-bbbb-4bbb-8bbb-bbbbbbbbbbbb\",
      \"resource\":{\"resourceType\":\"Observation\",\"status\":\"final\",
                    \"code\":{\"text\":\"x\"},
                    \"subject\":{\"reference\":\"urn:uuid:aaaaaaaa-aaaa-4aaa-8aaa-aaaaaaaaaaaa\"}}}]}")

(deftest test-end-to-end-bundle-reference-scope ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED — PostgreSQL not reachable")
      (progn
        (ensure-server)
        ;; dangling urn:uuid: named, with the entry it sits in
        (multiple-value-bind (status body)
            (curl-rest "POST" "/fhir"
                       "{\"resourceType\":\"Bundle\",\"type\":\"transaction\",\"entry\":[
                          {\"fullUrl\":\"urn:uuid:44444444-4444-4444-4444-444444444444\",
                           \"resource\":{\"resourceType\":\"Patient\"},
                           \"request\":{\"method\":\"POST\",\"url\":\"Patient\"}},
                          {\"fullUrl\":\"urn:uuid:55555555-5555-5555-5555-555555555555\",
                           \"resource\":{\"resourceType\":\"Observation\",\"status\":\"final\",
                                         \"code\":{\"text\":\"x\"},
                                         \"subject\":{\"reference\":\"urn:uuid:99999999-9999-9999-9999-999999999999\"}},
                           \"request\":{\"method\":\"POST\",\"url\":\"Observation\"}}]}")
          (is (= 422 status))
          (is (search "urn:uuid:99999999-9999-9999-9999-999999999999" body))
          (is (search "Bundle.entry[1]" body))
          ;; nothing committed
          (is (zerop (postmodern:with-connection fhirabend:*db-spec*
                       (postmodern:query
                        "SELECT count(*) FROM r4.observation
                         WHERE j->'subject'->>'reference'
                               LIKE 'urn:uuid:99999999%'"
                        :single)))))
        ;; an absolute fullUrl is a resolution key like any other, and
        ;; an external http reference is left alone
        (multiple-value-bind (status body)
            (curl-rest "POST" "/fhir"
                       "{\"resourceType\":\"Bundle\",\"type\":\"transaction\",\"entry\":[
                          {\"fullUrl\":\"http://example.test/fhir/Patient/1\",
                           \"resource\":{\"resourceType\":\"Patient\",\"name\":[{\"family\":\"Scope\"}]},
                           \"request\":{\"method\":\"POST\",\"url\":\"Patient\"}},
                          {\"fullUrl\":\"urn:uuid:66666666-6666-6666-6666-666666666666\",
                           \"resource\":{\"resourceType\":\"Observation\",\"status\":\"final\",
                                         \"code\":{\"text\":\"x\"},
                                         \"subject\":{\"reference\":\"http://example.test/fhir/Patient/1\"},
                                         \"performer\":[{\"reference\":\"http://nonexistent.invalid/fhir/Practitioner/7\"}]},
                           \"request\":{\"method\":\"POST\",\"url\":\"Observation\"}}]}")
          (is (= 200 status))
          (let* ((locations (response-locations body))
                 (obs-id (subseq (second locations)
                                 (1+ (position #\/ (second locations))))))
            (is (= 2 (length locations)))
            (postmodern:with-connection fhirabend:*db-spec*
              ;; the sibling entry resolved through its absolute fullUrl
              (is (equal (first locations)
                         (postmodern:query
                          "SELECT j->'subject'->>'reference'
                           FROM r4.observation WHERE id = $1::uuid"
                          obs-id :single)))
              ;; the external reference is undecidable, so it stands
              (is (equal "http://nonexistent.invalid/fhir/Practitioner/7"
                         (postmodern:query
                          "SELECT j->'performer'->0->>'reference'
                           FROM r4.observation WHERE id = $1::uuid"
                          obs-id :single))))))
        ;; a Bundle stored as a resource keeps its internal urn: references:
        ;; here through the typed POST ...
        (multiple-value-bind (status body)
            (curl-rest "POST" "/fhir/Bundle" (document-bundle))
          (is (= 201 status))
          (let ((id (fetch-json-string "id" body)))
            (is (equal "urn:uuid:aaaaaaaa-aaaa-4aaa-8aaa-aaaaaaaaaaaa"
                       (postmodern:with-connection fhirabend:*db-spec*
                         (postmodern:query
                          "SELECT j->'entry'->1->'resource'->'subject'
                                   ->>'reference'
                           FROM r4.bundle WHERE id = $1::uuid"
                          id :single))))))
        ;; ... and here as one entry of a transaction, whose own scope
        ;; stops at the nested Bundle
        (multiple-value-bind (status body)
            (curl-rest "POST" "/fhir"
                       (format nil
                               "{\"resourceType\":\"Bundle\",~
                                 \"type\":\"transaction\",\"entry\":[~
                                 {\"resource\":~a,~
                                  \"request\":{\"method\":\"POST\",~
                                               \"url\":\"Bundle\"}}]}"
                               (document-bundle)))
          (is (= 200 status))
          (let ((location (first (response-locations body))))
            (is location)
            (is (equal "urn:uuid:aaaaaaaa-aaaa-4aaa-8aaa-aaaaaaaaaaaa"
                       (postmodern:with-connection fhirabend:*db-spec*
                         (postmodern:query
                          "SELECT j->'entry'->1->'resource'->'subject'
                                   ->>'reference'
                           FROM r4.bundle WHERE id = $1::uuid"
                          (subseq location (1+ (position #\/ location)))
                          :single)))))))))

(deftest test-end-to-end-synthea-bundle ()
  (let ((bundle (first (directory
                        (merge-pathnames "*.json"
                                         (or (uiop:getenvp "FHIRABEND_SYNTHEA_DIR")
                                             "/nonexistent/"))))))
    (cond
      ((not (db-available-p))
       (warn "fhirabend end-to-end tests SKIPPED — PostgreSQL not reachable"))
      ((null bundle)
       (warn "Synthea corpus not present — bundle test skipped"))
      (t
       (ensure-server)
       (multiple-value-bind (status body) (curl-post bundle)
         ;; FHIR transaction: 200 OK and a transaction-response bundle with
         ;; one 201 entry per input entry
         (is (= 200 status))
         (is (search "\"type\":\"transaction-response\"" body))
         (let ((entry-count
                 (postmodern:with-connection fhirabend:*db-spec*
                   (postmodern:query
                    "SELECT jsonb_array_length($1::jsonb->'entry')"
                    (uiop:read-file-string bundle) :single)))
               (locations (response-locations body)))
           (is (= (count-substring "201 Created" body) entry-count))
           (is (= (length locations) entry-count))
           ;; spot-check: first and last entry landed in their tables
           (is (= 1 (location-row-exists-p (first locations))))
           (is (= 1 (location-row-exists-p
                     (first (last locations)))))))))))
