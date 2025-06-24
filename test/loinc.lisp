;;;; SPDX-License-Identifier: AGPL-3.0-or-later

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
          ;; leave the shared tenant terminology as it was
          (postmodern:with-connection fhirabend::*db-spec*
            (fhirabend::%remove-term-system loinc version))
          (is (plusp (fhirabend:compile-terminology)))
          (is (null (%lookup-display loinc "99999-1")))))))

(defun %replace-substring (text old new)
  (let ((pos (search old text)))
    (if pos
        (concatenate 'string (subseq text 0 pos) new
                     (subseq text (+ pos (length old))))
        text)))
