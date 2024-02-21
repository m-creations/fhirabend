;;;; SPDX-License-Identifier: AGPL-3.0-or-later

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
          (is (search "\"resourceType\":\"Patient\"" body))
          (let ((id (fetch-json-string "id" body)))
            (is (= 36 (length id)))    ; server-assigned v4 uuid
            (postmodern:with-connection fhirabend:*db-spec*
              ;; stored value = jsonb_in of the same doc with the client id replaced
              ;; by the server id, plus the meta stamp; compared with jsonb_set
              (is (postmodern:query
                   "SELECT j = jsonb_set(jsonb_set(
                      '{\"resourceType\":\"Patient\",\"id\":\"p1\",\"active\":true,\"score\":0.30}'::jsonb,
                      '{id}', to_jsonb($1::text)),
                      '{meta}', '{\"source\":\"fhirabend\"}'::jsonb, true)
                    FROM r4.patient WHERE id = $1::uuid"
                   id :single)))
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
