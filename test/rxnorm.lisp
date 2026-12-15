;;; SPDX-FileCopyrightText: © 2025 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:fhirabend/test)

(in-suite fhirabend-tests)

(defun %rxnorm-fixture ()
  (asdf:system-relative-pathname "fhirabend"
                                 "test/fixtures/rxnorm/RXNCONSO.RRF"))

(deftest test-rxnorm-version-from-name ()
  (is (equal "2023-01-03"
             (fhirabend::%rxnorm-file-version "RxNorm_full_01032023.zip")))
  (is (equal "2023-01-03"
             (fhirabend::%rxnorm-file-version
              "/data/RxNorm_full_prescribe_01032023.zip")))
  ;; a directory name says it as well as an archive name does
  (is (equal "2023-01-03"
             (fhirabend::%rxnorm-file-version
              "/srv/2024/RxNorm_full_prescribe_01032023/rrf/RXNCONSO.RRF")))
  (is (null (fhirabend::%rxnorm-file-version "rrf/RXNCONSO.RRF")))
  ;; eight digits that are not a date are not a version
  (is (null (fhirabend::%rxnorm-file-version "RxNorm_99999999.zip"))))

(defparameter +rxnorm-fixture-version+ "1900-01-01")

(defun %rxnorm-lookup (code)
  (curl-rest "GET" (format nil "/fhir/CodeSystem/$lookup?system=~a&version=~a&code=~a"
                           (url-encode "http://www.nlm.nih.gov/research/umls/rxnorm")
                           +rxnorm-fixture-version+ (url-encode code))))

(defun %rxnorm-display (code)
  (multiple-value-bind (status body) (%rxnorm-lookup code)
    (if (= 404 status)
        (progn (is (= 404 status)) nil)
        (progn
          (is (= 200 status))
          (let ((pos (search "\"name\":\"display\"" body)))
            (is pos)
            (when pos
              (fetch-json-string "valueString" (subseq body pos))))))))

(defun %rxnorm-property-count (version property)
  (postmodern:with-connection fhirabend::*db-spec*
    (postmodern:query
     "SELECT count(*) FROM r4.term_property p JOIN r4.term_uri u
       ON u.id = p.system_id
       WHERE u.uri = 'http://www.nlm.nih.gov/research/umls/rxnorm'
         AND u.version = $1 AND p.property = $2"
     version property :single)))

(deftest test-end-to-end-rxnorm-loader ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (let* ((rxnorm "http://www.nlm.nih.gov/research/umls/rxnorm")
             (version +rxnorm-fixture-version+)
             (vs-url (format nil "http://example.org/vs-rxnorm~d"
                             (get-universal-time)))
             (vs-id nil))
        (ensure-server)
        (unwind-protect
             (progn
               (multiple-value-bind (count loaded-version)
                   (fhirabend:load-rxnorm (%rxnorm-fixture)
                                          :version version)
                 ;; 36 rows over 18 concepts, 30 of them SAB=RXNORM and LAT=ENG
                 (is (= 18 count))
                 (is (equal version loaded-version)))
               (is (plusp (fhirabend:compile-terminology)))
               ;; the display is the STR of the highest-ranking term
               ;; type: SCD over PSN ...
               (is (equal "lisinopril 10 MG Oral Tablet"
                          (%rxnorm-display "314076")))
               ;; ... SBD over SY and PSN ...
               (is (equal "lisinopril 10 MG Oral Tablet [Prinivil]"
                          (%rxnorm-display "206765")))
               ;; ... SCD over TMSY, PSN and SY ...
               (is (equal "hydrochlorothiazide 12.5 MG / lisinopril 10 MG Oral Tablet"
                          (%rxnorm-display "197885")))
               ;; ... and a term type outside the order still names
               ;; its concept
               (is (equal "fictional product group Oral Tablet"
                          (%rxnorm-display "999005")))
               ;; a row from another source vocabulary never supplies a display
               (is (equal "lisinopril" (%rxnorm-display "29046")))
               (is (equal "aspirin" (%rxnorm-display "1191")))
               ;; neither a Spanish row nor an MTHSPL-only row makes a concept
               (is (null (%rxnorm-display "999003")))
               (is (null (%rxnorm-display "999004")))
               ;; every distinct term type of a concept is a tty row,
               ;; and $lookup answers them
               (is (= 30 (%rxnorm-property-count version "tty")))
               (let ((body (nth-value
                            1 (curl-rest
                               "GET"
                               (format nil "/fhir/CodeSystem/$lookup?system=~a&version=~a&code=197885"
                                       (url-encode rxnorm) version)))))
                 (dolist (tty '("SCD" "TMSY" "PSN" "SY"))
                   (is (search (format nil "{\"name\":\"code\",\"valueCode\":\"tty\"},{\"name\":\"value\",\"valueString\":\"~a\"}"
                                       tty)
                               body))))
               ;; all rows suppressed is inactive; half suppressed is not
               (is (= 1 (%rxnorm-property-count version "inactive")))
               (is (search "\"name\":\"inactive\",\"valueBoolean\":true"
                           (nth-value
                            1 (curl-rest
                               "GET"
                               (format nil "/fhir/CodeSystem/$lookup?system=~a&version=~a&code=999001"
                                       (url-encode rxnorm) version)))))
               (is (not (search "\"name\":\"inactive\""
                                (nth-value
                                 1 (curl-rest
                                    "GET"
                                    (format nil "/fhir/CodeSystem/$lookup?system=~a&version=~a&code=999002"
                                            (url-encode rxnorm) version))))))
               ;; $validate-code over the code system: a fixture code
               ;; and a code no release has
               (is (search "\"name\":\"result\",\"valueBoolean\":true"
                           (nth-value
                            1 (curl-rest
                               "GET"
                               (format nil "/fhir/CodeSystem/$validate-code?url=~a&version=~a&code=314076"
                                       (url-encode rxnorm) version)))))
               (is (search "\"name\":\"result\",\"valueBoolean\":false"
                           (nth-value
                            1 (curl-rest
                               "GET"
                               (format nil "/fhir/CodeSystem/$validate-code?url=~a&version=~a&code=999999999"
                                       (url-encode rxnorm) version)))))
               ;; a compose filtering on term type, as US Core Medication Codes:
               ;; nine of the eighteen concepts carry an SCD or an SBD row
               (multiple-value-bind (status body)
                   (curl-rest "POST" "/fhir/ValueSet"
                              (format nil "{\"resourceType\":\"ValueSet\",\"url\":\"~a\",\"status\":\"active\",\"compose\":{\"include\":[{\"system\":\"~a\",\"version\":\"~a\",\"filter\":[{\"property\":\"tty\",\"op\":\"in\",\"value\":\"SCD,SBD\"}]}]}}"
                                      vs-url rxnorm version))
                 (is (= 201 status))
                 (setf vs-id (%body-id body)))
               (is (= 9 (%expand-total vs-url)))
               (let ((body (nth-value
                            1 (curl-rest
                               "GET"
                               (format nil "/fhir/ValueSet/$expand?url=~a"
                                       (url-encode vs-url))))))
                 (dolist (code '("314076" "206765" "104377" "197885"
                                 "211874" "212033" "153666" "999001"
                                 "999002"))
                   (is (search (format nil "\"code\":\"~a\"" code) body)))
                 ;; the ingredient, the brand name and the pack are
                 ;; outside a clinical-and-branded-drug filter
                 (dolist (code '("29046" "203644" "748798" "999005"))
                   (is (not (search (format nil "\"code\":\"~a\"" code)
                                    body)))))
               ;; the question the write gate's binding oracle asks
               (is (eq :in (fhirabend::%schematicl-membership
                            vs-url rxnorm "314076")))
               (is (eq :out (fhirabend::%schematicl-membership
                             vs-url rxnorm "999999999"))))
          (when vs-id
            (curl-rest "DELETE" (format nil "/fhir/ValueSet/~a" vs-id)))
          (postmodern:with-connection fhirabend::*db-spec*
            (fhirabend::%remove-term-system rxnorm version))
          (is (plusp (fhirabend:compile-terminology)))))))

(deftest test-rxnorm-loader-reload-and-refusal ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (let ((rxnorm "http://www.nlm.nih.gov/research/umls/rxnorm")
            (version +rxnorm-fixture-version+))
        (ensure-server)
        (unwind-protect
             (progn
               (is (= 18 (fhirabend:load-rxnorm (%rxnorm-fixture)
                                                :version version)))
               (is (= 18 (fhirabend:load-rxnorm (%rxnorm-fixture)
                                                :version version)))
               (is (= 30 (%rxnorm-property-count version "tty")))
               ;; the LOINC fixture is a CSV: it splits on pipes into
               ;; one field per line and carries no RXNORM atom
               (is (typep (nth-value
                           1 (ignore-errors
                              (fhirabend:load-rxnorm
                               (asdf:system-relative-pathname
                                "fhirabend"
                                "test/fixtures/loinc-mini_2.99.csv")
                               :version "never")))
                          'error)))
          (postmodern:with-connection fhirabend::*db-spec*
            (fhirabend::%remove-term-system rxnorm version)
            (fhirabend::%remove-term-system rxnorm "never"))
          (is (plusp (fhirabend:compile-terminology)))))))

(deftest test-end-to-end-rxnorm-version-pin-fallback ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (let* ((rxnorm "http://www.nlm.nih.gov/research/umls/rxnorm")
             (version +rxnorm-fixture-version+)
             (stamp (get-universal-time))
             (vs-url (format nil "http://example.org/vs-rxpin~d" stamp))
             (import-url (format nil "http://example.org/vs-rximp~d"
                                 stamp))
             (tenant (gethash "r4" fhirabend::*tenants*))
             (created '()))
        (ensure-server)
        (flet ((post (body)
                 (multiple-value-bind (status rbody)
                     (curl-rest "POST" "/fhir/ValueSet" body)
                   (when (= 201 status)
                     (push (%body-id rbody) created))
                   status)))
          (unwind-protect
               (progn
                 (is (= 18 (fhirabend:load-rxnorm (%rxnorm-fixture)
                                                  :version version)))
                 (is (plusp (fhirabend:compile-terminology)))
                 (let ((pins (make-hash-table :test #'equal)))
                   (setf (gethash rxnorm pins) version)
                   (setf (fhirabend::tenant-term-version-pins tenant)
                         pins))
                 (is (= 201 (post (format nil "{\"resourceType\":\"ValueSet\",\"url\":\"~a\",\"status\":\"active\",\"compose\":{\"include\":[{\"system\":\"~a\",\"version\":\"06052023\",\"filter\":[{\"property\":\"tty\",\"op\":\"in\",\"value\":\"SCD,SBD\"}]}]}}"
                                          vs-url rxnorm))))
                 (is (= 201 (post (format nil "{\"resourceType\":\"ValueSet\",\"url\":\"~a\",\"status\":\"active\",\"compose\":{\"include\":[{\"valueSet\":[\"~a\"]}]}}"
                                          import-url vs-url))))
                 ;; the same nine concepts the loaded-version filter
                 ;; selects, and both versions named
                 (let ((body (%expand-body vs-url)))
                   (is (search "\"total\":9" body))
                   (is (search (format nil "used-codesystem\",\"valueUri\":\"~a|~a\""
                                       rxnorm version)
                               body))
                   (is (search (format nil "warning-version-pin-substituted\",\"valueUri\":\"~a|06052023\""
                                       rxnorm)
                               body))
                   (is (not (search "valueset-unclosed" body)))
                   (dolist (code '("314076" "206765" "104377" "197885"
                                   "211874" "212033" "153666" "999001"
                                   "999002"))
                     (is (search (format nil "\"code\":\"~a\"" code) body))))
                 ;; $validate-code and the binding check agree: a clinical drug is
                 ;; in, an ingredient and a fabricated code are out
                 (is (eq :in (%vs-code-result vs-url rxnorm "314076")))
                 (is (eq :out (%vs-code-result vs-url rxnorm "29046")))
                 (is (eq :out (%vs-code-result vs-url rxnorm "999999999")))
                 (is (eq :in (fhirabend::%schematicl-membership
                              vs-url rxnorm "314076")))
                 (is (eq :out (fhirabend::%schematicl-membership
                               vs-url rxnorm "999999999")))
                 ;; the VSAC shape: the pin sits one import below the bound value set
                 (is (= 9 (%expand-total import-url)))
                 (is (eq :in (fhirabend::%schematicl-membership
                              import-url rxnorm "314076")))
                 (is (eq :out (fhirabend::%schematicl-membership
                               import-url rxnorm "999999999"))))
            (setf (fhirabend::tenant-term-version-pins tenant) nil)
            (dolist (id created)
              (curl-rest "DELETE" (format nil "/fhir/ValueSet/~a" id)))
            (postmodern:with-connection fhirabend::*db-spec*
              (fhirabend::%remove-term-system rxnorm version))
            (is (plusp (fhirabend:compile-terminology))))))))
