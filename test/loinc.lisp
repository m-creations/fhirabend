;;; SPDX-FileCopyrightText: © 2025 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:fhirabend/test)

(in-suite fhirabend-tests)

(defun %loinc-fixture ()
  (asdf:system-relative-pathname "fhirabend"
                                 "test/fixtures/loinc-mini_2.99.csv"))

(defun %lookup-display (system code)
  (multiple-value-bind (status body)
      (curl-rest "GET" (format nil "/fhir/CodeSystem/$lookup?system=~a&code=~a"
                               (url-encode system) (url-encode code)))
    (if (= 404 status)
        (progn (is (= 404 status)) nil)
        (progn
          (is (= 200 status))
          (let ((pos (search "\"name\":\"display\"" body)))
            (is pos)
            (when pos
              (fetch-json-string "valueString" (subseq body pos))))))))

(defun %validate-code-p (system code)
  (multiple-value-bind (status body)
      (curl-rest "GET" (format nil "/fhir/CodeSystem/$validate-code?url=~a&code=~a"
                               (url-encode system) (url-encode code)))
    (is (= 200 status))
    (and (search "\"valueBoolean\":true" body) t)))

(defun %loinc-property-count (version)
  (postmodern:with-connection fhirabend::*db-spec*
    (postmodern:query
     "SELECT count(*) FROM r4.term_property p JOIN r4.term_uri u
       ON u.id = p.system_id
       WHERE u.uri = 'http://loinc.org' AND u.version = $1"
     version :single)))

(defun %loinc-concept-count (version)
  (postmodern:with-connection fhirabend::*db-spec*
    (postmodern:query
     "SELECT count(*) FROM r4.term_concept c JOIN r4.term_uri u
       ON u.id = c.system_id
       WHERE u.uri = 'http://loinc.org' AND u.version = $1"
     version :single)))

(deftest test-end-to-end-loinc-loader ()
  ;; the release-table loader over a synthetic mini table: quoted
  ;; fields, display fallbacks, DEPRECATED dropped, reload replaces
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (let ((loinc "http://loinc.org"))
        (ensure-server)
        (multiple-value-bind (count version)
            (fhirabend:load-loinc (%loinc-fixture))
          (is (= 18 count))             ; 20 rows, 2 DEPRECATED
          (is (equal "2.99" version))   ; from the file name
          (is (plusp (fhirabend:compile-terminology)))
          ;; LONG_COMMON_NAME is the display ...
          (is (equal "Fictional analyte A [Mass/volume] in Serum or Plasma"
                     (%lookup-display loinc "99999-1")))
          ;; ... a comma inside a quoted field is part of it ...
          (is (equal "Fictional analyte B, free [Mass/volume] in Serum or Plasma"
                     (%lookup-display loinc "99999-2")))
          ;; a doubled quote is one quote; asserted on the raw body
          (multiple-value-bind (status body)
              (curl-rest "GET" (format nil "/fhir/CodeSystem/$lookup?system=~a&code=99999-5"
                                       (url-encode loinc)))
            (is (= 200 status))
            (is (search "Fictional panel E \\\"short form\\\" in Serum or Plasma"
                        body)))
          ;; ... and a quoted field may span lines
          (is (search "(second line of a wrapped name)"
                      (or (%lookup-display loinc "99999-6") "")))
          ;; display fallbacks: SHORTNAME, then COMPONENT
          (is (equal "Fict C Bld-sCnc" (%lookup-display loinc "99999-3")))
          (is (equal "Fictional analyte D" (%lookup-display loinc "99999-4")))
          ;; TRIAL and DISCOURAGED load, DEPRECATED does not
          (is (%validate-code-p loinc "99999-7"))
          (is (%validate-code-p loinc "99999-8"))
          (is (not (%validate-code-p loinc "99999-9")))
          (is (null (%lookup-display loinc "99999-9")))
          ;; unknown code
          (is (not (%validate-code-p loinc "99999-999")))
          ;; the release version is pinnable
          (multiple-value-bind (status body)
              (curl-rest "GET" (format nil "/fhir/CodeSystem/$lookup?system=~a%7C2.99&code=99999-1"
                                       (url-encode loinc)))
            (is (= 200 status))
            (is (search "\"valueString\":\"LOINC\"" body)))
          ;; reload of the same version replaces: the row count holds
          ;; and an edited display is visible
          (is (= 18 (%loinc-concept-count version)))
          (uiop:with-temporary-file (:pathname edited :type "csv")
            (let ((text (uiop:read-file-string (%loinc-fixture))))
              (with-open-file (out edited :direction :output
                                          :if-exists :supersede
                                          :external-format :utf-8)
                (write-string
                 (%replace-substring
                  text "Fictional analyte A [Mass/volume] in Serum or Plasma"
                  "Fictional analyte A, edited")
                 out)))
            (multiple-value-bind (recount reversion)
                (fhirabend:load-loinc edited :version version)
              (is (= 18 recount))
              (is (equal version reversion))))
          (is (= 18 (%loinc-concept-count version)))
          (is (plusp (fhirabend:compile-terminology)))
          (is (equal "Fictional analyte A, edited"
                     (%lookup-display loinc "99999-1")))
          ;; the property columns land in term_property and a
          ;; SCALE_TYP = DOC compose reads them, case-insensitively
          (is (= (* 18 3) (%loinc-property-count version)))
          (let ((vs-url (format nil "http://example.org/vs-loinc-doc~d"
                                (get-universal-time))))
            (is (= 201 (curl-rest "POST" "/fhir/ValueSet"
                                  (format nil "{\"resourceType\":\"ValueSet\",\"url\":\"~a\",\"status\":\"active\",\"compose\":{\"include\":[{\"system\":\"~a\",\"version\":\"~a\",\"filter\":[{\"property\":\"SCALE_TYP\",\"op\":\"=\",\"value\":\"DOC\"}]}]}}"
                                          vs-url loinc version))))
            ;; exactly the one Doc-scale code of the fixture
            (multiple-value-bind (status body)
                (curl-rest "GET" (format nil "/fhir/ValueSet/$expand?url=~a"
                                         (url-encode vs-url)))
              (is (= 200 status))
              (is (= 1 (fetch-total body)))
              (is (search "\"code\":\"99999-12\"" body)))
            (flet ((in-vs (code)
                     (multiple-value-bind (status body)
                         (curl-rest "GET" (format nil "/fhir/ValueSet/$validate-code?url=~a&system=~a&code=~a"
                                                  (url-encode vs-url)
                                                  (url-encode loinc) code))
                       (is (= 200 status))
                       (and (search "\"valueBoolean\":true" body) t))))
              (is (in-vs "99999-12"))
              (is (not (in-vs "99999-1"))))
            ;; op `in`: the same property against a comma-separated
            ;; list, surrounding whitespace trimmed
            (let ((in-url (format nil "~a-in" vs-url)))
              (is (= 201 (curl-rest
                          "POST" "/fhir/ValueSet"
                          (format nil "{\"resourceType\":\"ValueSet\",\"url\":\"~a\",\"status\":\"active\",\"compose\":{\"include\":[{\"system\":\"~a\",\"version\":\"~a\",\"filter\":[{\"property\":\"SCALE_TYP\",\"op\":\"in\",\"value\":\"Doc, Nom\"}]}]}}"
                                  in-url loinc version))))
              (multiple-value-bind (status body)
                  (curl-rest "GET" (format nil "/fhir/ValueSet/$expand?url=~a"
                                           (url-encode in-url)))
                (is (= 200 status))
                ;; one Doc plus three Nom
                (is (= 4 (fetch-total body)))))
            ;; a property the system does not store is refused by name
            (multiple-value-bind (status body)
                (curl-rest "POST" "/fhir/ValueSet"
                           (format nil "{\"resourceType\":\"ValueSet\",\"url\":\"~a-noprop\",\"status\":\"active\",\"compose\":{\"include\":[{\"system\":\"~a\",\"version\":\"~a\",\"filter\":[{\"property\":\"NO_SUCH_COLUMN\",\"op\":\"=\",\"value\":\"x\"}]}]}}"
                                   vs-url loinc version))
              (is (= 400 status))
              (is (search "NO_SUCH_COLUMN" body))))
          ;; leave the shared tenant terminology as it was
          (postmodern:with-connection fhirabend::*db-spec*
            (fhirabend::%remove-term-system loinc version))
          (is (plusp (fhirabend:compile-terminology)))
          (is (null (%lookup-display loinc "99999-1")))))))

(deftest test-loinc-loader-malformed-tables ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (let ((loinc "http://loinc.org"))
        (ensure-server)
        (unwind-protect
             (multiple-value-bind (count version)
                 (fhirabend:load-loinc
                  (asdf:system-relative-pathname
                   "fhirabend" "test/fixtures/loinc-bom_2.98.csv"))
               (is (= 2 count))
               (is (equal "2.98" version)))
          (postmodern:with-connection fhirabend::*db-spec*
            (fhirabend::%remove-term-system loinc "2.98")))
        ;; the CR-only table errors instead of loading nothing
        (multiple-value-bind (value error)
            (ignore-errors
             (fhirabend:load-loinc
              (asdf:system-relative-pathname
               "fhirabend" "test/fixtures/loinc-cr_2.97.csv")))
          (is (null value))
          (is error)
          (is (search "CR-only" (princ-to-string error))))
        (postmodern:with-connection fhirabend::*db-spec*
          (fhirabend::%remove-term-system loinc "2.97"))
        (is (plusp (fhirabend:compile-terminology))))))

(defun %replace-substring (text old new)
  (let ((pos (search old text)))
    (if pos
        (concatenate 'string (subseq text 0 pos) new
                     (subseq text (+ pos (length old))))
        text)))

(deftest test-loinc-answer-lists ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (let ((loinc "http://loinc.org")
            (answers (asdf:system-relative-pathname
                      "fhirabend" "test/fixtures/loinc-answers-mini.csv")))
        (ensure-server)
        (unwind-protect
             (multiple-value-bind (count version)
                 (fhirabend:load-loinc (%loinc-fixture)
                                       :answer-lists answers)
               ;; 18 from the main table, plus 4 distinct answers and
               ;; 2 answer lists: a code repeated across lists is
               ;; written once
               (is (= 24 count))
               (is (= 24 (%loinc-concept-count version)))
               (is (plusp (fhirabend:compile-terminology)))
               ;; the answer code, its display, and the answer list
               (is (equal "Fictional yes"
                          (%lookup-display loinc "LA99991-1")))
               (is (equal "Fictional no"
                          (%lookup-display loinc "LA99992-9")))
               ;; DisplayText empty: the external display answers
               (is (equal "Fictional external display"
                          (%lookup-display loinc "LA99993-7")))
               (is (equal "Fictional yes/no answer list"
                          (%lookup-display loinc "LL99990-1")))
               (is (%validate-code-p loinc "LA99995-2"))
               (is (not (%validate-code-p loinc "LA00000-0")))
               ;; the implicit answer-list value set, expanded out of
               ;; the term_refset rows the loader wrote
               (multiple-value-bind (status body)
                   (curl-rest "GET"
                              (format nil "/fhir/ValueSet/$expand?url=~a"
                                      (url-encode
                                       "http://loinc.org/vs/LL99990-1")))
                 (is (= 200 status))
                 (is (= 3 (fetch-total body)))
                 (is (search "\"code\":\"LA99991-1\"" body))
                 (is (search "\"code\":\"LA99992-9\"" body))
                 (is (search "\"code\":\"LA99993-7\"" body))
                 (is (not (search "\"code\":\"LA99995-2\"" body))))
               ;; the second list: the shared answer plus its own
               (multiple-value-bind (status body)
                   (curl-rest "GET"
                              (format nil "/fhir/ValueSet/$expand?url=~a"
                                      (url-encode
                                       "http://loinc.org/vs/LL99994-5")))
                 (is (= 200 status))
                 (is (= 2 (fetch-total body)))
                 (is (search "\"code\":\"LA99991-1\"" body))
                 (is (search "\"code\":\"LA99995-2\"" body)))
               ;; a list id the release does not carry
               (is (= 404 (curl-rest
                           "GET"
                           (format nil "/fhir/ValueSet/$expand?url=~a"
                                   (url-encode
                                    "http://loinc.org/vs/LL00000-0")))))
               ;; the main table is untouched by the second pass
               (is (%validate-code-p loinc "99999-1"))
               ;; and the answer codes are ordinary members of a
               ;; ValueSet over the system
               (let ((vs-url (format nil "http://example.org/vs-answers~d"
                                     (get-universal-time))))
                 (is (= 201 (curl-rest
                             "POST" "/fhir/ValueSet"
                             (format nil "{\"resourceType\":\"ValueSet\",\"url\":\"~a\",\"status\":\"active\",\"compose\":{\"include\":[{\"system\":\"~a\",\"version\":\"~a\",\"concept\":[{\"code\":\"LA99991-1\"},{\"code\":\"LA99992-9\"}]}]}}"
                                     vs-url loinc version))))
                 (multiple-value-bind (status body)
                     (curl-rest "GET" (format nil "/fhir/ValueSet/$validate-code?url=~a&system=~a&code=LA99991-1"
                                              (url-encode vs-url)
                                              (url-encode loinc)))
                   (is (= 200 status))
                   (is (search "\"valueBoolean\":true" body)))))
          (postmodern:with-connection fhirabend::*db-spec*
            (fhirabend::%remove-term-system loinc "2.99")))
        (is (plusp (fhirabend:compile-terminology)))
        (is (null (%lookup-display loinc "LA99991-1"))))))

(defun %lookup-property-p (system code property value)
  (multiple-value-bind (status body)
      (curl-rest "GET"
                 (format nil "/fhir/CodeSystem/$lookup?system=~a&code=~a"
                         (url-encode system) (url-encode code)))
    (is (= 200 status))
    (and (search (format nil "{\"name\":\"code\",\"valueCode\":\"~a\"},~
                              {\"name\":\"value\",\"valueString\":\"~a\"}"
                         property value)
                 body)
         t)))

(deftest test-loinc-answer-list-links ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (let ((loinc "http://loinc.org")
            (answers (asdf:system-relative-pathname
                      "fhirabend" "test/fixtures/loinc-answers-mini.csv"))
            (links (asdf:system-relative-pathname
                    "fhirabend"
                    "test/fixtures/loinc-answer-links-mini.csv")))
        (ensure-server)
        (unwind-protect
             (multiple-value-bind (count version)
                 (fhirabend:load-loinc (%loinc-fixture)
                                       :answer-lists answers
                                       :answer-list-links links)
               ;; links are properties, not concepts: the count is the
               ;; one the answer-list load alone reports
               (is (= 24 count))
               (is (plusp (fhirabend:compile-terminology)))
               ;; 18 rows times three columns plus four distinct links;
               ;; a pair repeated under a second context is one row
               (is (= (+ (* 18 3) 4) (%loinc-property-count version)))
               ;; the term answers its list, and the list expands
               (is (%lookup-property-p loinc "99999-1"
                                       "answer-list" "LL99990-1"))
               (multiple-value-bind (status body)
                   (curl-rest "GET"
                              (format nil "/fhir/ValueSet/$expand?url=~a"
                                      (url-encode
                                       "http://loinc.org/vs/LL99990-1")))
                 (is (= 200 status))
                 (is (= 3 (fetch-total body))))
               ;; two lists on one term are two property parts
               (is (%lookup-property-p loinc "99999-2"
                                       "answer-list" "LL99990-1"))
               (is (%lookup-property-p loinc "99999-2"
                                       "answer-list" "LL99994-5"))
               ;; an EXAMPLE link is not the term's answer list
               (is (%lookup-property-p loinc "99999-3"
                                       "answer-list-example" "LL99994-5"))
               (is (not (%lookup-property-p loinc "99999-3"
                                            "answer-list" "LL99994-5")))
               ;; a term the file does not link carries no list, and
               ;; the release table's own properties still come back
               (is (not (%lookup-property-p loinc "99999-4"
                                            "answer-list" "LL99990-1")))
               (is (%lookup-property-p loinc "99999-12" "SCALE_TYP" "Doc"))
               ;; a reload replaces the links rather than doubling them
               (fhirabend:load-loinc (%loinc-fixture)
                                     :answer-lists answers
                                     :answer-list-links links)
               (is (= (+ (* 18 3) 4) (%loinc-property-count version)))
               (is (plusp (fhirabend:compile-terminology)))
               (is (%lookup-property-p loinc "99999-1"
                                       "answer-list" "LL99990-1")))
          (postmodern:with-connection fhirabend::*db-spec*
            (fhirabend::%remove-term-system loinc "2.99")))
        (is (plusp (fhirabend:compile-terminology)))
        (is (null (%lookup-display loinc "99999-1"))))))

(deftest test-loinc-parts ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (let ((loinc "http://loinc.org")
            (parts (asdf:system-relative-pathname
                    "fhirabend" "test/fixtures/loinc-parts-mini.csv")))
        (ensure-server)
        (unwind-protect
             (multiple-value-bind (count version)
                 (fhirabend:load-loinc (%loinc-fixture) :parts parts)
               ;; 18 from the main table plus 3 active parts; the
               ;; DEPRECATED part is dropped as a DEPRECATED release
               ;; row is
               (is (= 21 count))
               (is (= 21 (%loinc-concept-count version)))
               (is (plusp (fhirabend:compile-terminology)))
               (is (equal "Fictional component, displayed"
                          (%lookup-display loinc "LP99990-1")))
               ;; no PartDisplayName: the part name answers
               (is (equal "Fictional property"
                          (%lookup-display loinc "LP99991-9")))
               (is (%validate-code-p loinc "LP99992-7"))
               (is (not (%validate-code-p loinc "LP99993-5")))
               ;; the main table is untouched by the second pass
               (is (%validate-code-p loinc "99999-1")))
          (postmodern:with-connection fhirabend::*db-spec*
            (fhirabend::%remove-term-system loinc "2.99")))
        (is (plusp (fhirabend:compile-terminology)))
        (is (null (%lookup-display loinc "LP99990-1"))))))
