;;; SPDX-FileCopyrightText: © 2024 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:fhirabend/test)

(in-suite fhirabend-tests)
(defun match-count (body)
  (count-substring "\"mode\":\"match\"" body))

(deftest test-end-to-end-search ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED — PostgreSQL not reachable")
      (let ((fam (format nil "Fam~d" (get-universal-time))))
        (ensure-server)
        ;; seed: two patients same family, different gender; one
        ;; observation referencing the female patient
        (multiple-value-bind (status body)
            (curl-rest "POST" "/fhir/Patient"
                       (format nil "{\"resourceType\":\"Patient\",\"gender\":\"female\",\"birthDate\":\"1980-05-12\",\"name\":[{\"family\":\"~a\"}]}" fam))
          (is (= 201 status))
          (let ((pid (fetch-json-string "id" body)))
            (is (= 201 (curl-rest "POST" "/fhir/Patient"
                                  (format nil "{\"resourceType\":\"Patient\",\"gender\":\"male\",\"birthDate\":\"1990-11-30\",\"name\":[{\"family\":\"~a\"}]}" fam))))
            (is (= 200 (curl-rest "POST" "/fhir"
                                  (format nil "{\"resourceType\":\"Bundle\",\"type\":\"transaction\",\"entry\":[{\"resource\":{\"resourceType\":\"Observation\",\"status\":\"final\",\"code\":{\"coding\":[{\"system\":\"http://loinc.org\",\"code\":\"8867-4\"}]},\"subject\":{\"reference\":\"Patient/~a\"}},\"request\":{\"method\":\"POST\",\"url\":\"Observation\"}}]}" pid))))
            ;; multi-criteria AND: family + gender
            (multiple-value-bind (status body)
                (curl-rest "GET" (format nil "/fhir/Patient?family=~a&gender=female" fam))
              (is (= 200 status))
              (is (search "\"type\":\"searchset\"" body))
              (is (= 1 (fetch-total body)))
              (is (= 1 (match-count body)))
              (is (search "\"gender\": \"female\"" body)))
            ;; case-insensitive prefix (spec): lowercase prefix matches
            (multiple-value-bind (status body)
                (curl-rest "GET" (format nil "/fhir/Patient?family=~a"
                                         (string-downcase (subseq fam 0 4))))
              (is (= 200 status))
              (is (<= 2 (fetch-total body))))
            ;; token system|code + comma OR
            (multiple-value-bind (status body)
                (curl-rest "GET" "/fhir/Observation?code=http://loinc.org|8867-4,http://loinc.org|9999-9&_count=5")
              (is (= 200 status))
              (is (<= 1 (fetch-total body))))
            ;; date range AND on repeated parameter
            (multiple-value-bind (status body)
                (curl-rest "GET" (format nil "/fhir/Patient?family=~a&birthdate=ge1979-01-01&birthdate=lt1985-01-01" fam))
              (is (= 200 status))
              (is (= 1 (fetch-total body))))
            ;; reference search
            (multiple-value-bind (status body)
                (curl-rest "GET" (format nil "/fhir/Observation?subject=Patient/~a" pid))
              (is (= 200 status))
              (is (= 1 (fetch-total body))))
            ;; chained: subject.family, then typed chain
            (multiple-value-bind (status body)
                (curl-rest "GET" (format nil "/fhir/Observation?subject.family=~a&code=8867-4" fam))
              (is (= 200 status))
              (is (= 1 (fetch-total body))))
            (multiple-value-bind (status body)
                (curl-rest "GET" (format nil "/fhir/Observation?subject:Patient.birthdate=1980-05-12&code=http://loinc.org|8867-4"))
              (is (= 200 status))
              (is (<= 1 (fetch-total body))))
            ;; _id
            (multiple-value-bind (status body)
                (curl-rest "GET" (format nil "/fhir/Patient?_id=~a" pid))
              (is (= 200 status))
              (is (= 1 (fetch-total body))))
            ;; _search POST form body
            (multiple-value-bind (status body)
                (curl-rest "POST" "/fhir/Patient/_search"
                           (format nil "family=~a&gender=male" fam))
              (is (= 200 status))
              (is (= 1 (fetch-total body))))
            ;; _count caps matches, total stays accurate
            (multiple-value-bind (status body)
                (curl-rest "GET" (format nil "/fhir/Patient?family=~a&_count=1" fam))
              (is (= 200 status))
              (is (= 2 (fetch-total body)))
              (is (= 1 (match-count body))))
            ;; unknown parameter -> 400 (strict)
            (is (= 400 (curl-rest "GET" "/fhir/Patient?not-a-param=x")))
            ;; unsupported modifier -> 400
            (is (= 400 (curl-rest "GET" "/fhir/Patient?family:below=x"))))))))

(deftest test-end-to-end-search-modifiers ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED — PostgreSQL not reachable")
      (let* ((fam (format nil "Mod~d" (get-universal-time)))
             (code (format nil "modc~d" (get-universal-time))))
        (ensure-server)
        (multiple-value-bind (status body)
            (curl-rest "POST" "/fhir/Patient"
                       (format nil "{\"resourceType\":\"Patient\",\"gender\":\"female\",\"birthDate\":\"1970-01-01\",\"name\":[{\"family\":\"~a\"}]}" fam))
          (is (= 201 status))
          (let ((pid (fetch-json-string "id" body)))
            (is (= 201 (curl-rest "POST" "/fhir/Patient"
                                  (format nil "{\"resourceType\":\"Patient\",\"gender\":\"male\",\"birthDate\":\"1960-06-15\",\"name\":[{\"family\":\"~a\"}]}" fam))))
            (is (= 200 (curl-rest "POST" "/fhir"
                                  (format nil "{\"resourceType\":\"Bundle\",\"type\":\"transaction\",\"entry\":[{\"resource\":{\"resourceType\":\"Observation\",\"status\":\"final\",\"code\":{\"coding\":[{\"code\":\"~a\"}]},\"subject\":{\"reference\":\"Patient/~a\"}},\"request\":{\"method\":\"POST\",\"url\":\"Observation\"}}]}" code pid))))
            ;; _sort ascending / descending by birthdate
            (multiple-value-bind (status body)
                (curl-rest "GET" (format nil "/fhir/Patient?family=~a&_sort=birthdate" fam))
              (is (= 200 status))
              (is (< (search "1960-06-15" body) (search "1970-01-01" body))))
            (multiple-value-bind (status body)
                (curl-rest "GET" (format nil "/fhir/Patient?family=~a&_sort=-birthdate" fam))
              (is (= 200 status))
              (is (< (search "1970-01-01" body) (search "1960-06-15" body))))
            ;; _count=0: total only, no entries
            (multiple-value-bind (status body)
                (curl-rest "GET" (format nil "/fhir/Patient?family=~a&_count=0" fam))
              (is (= 200 status))
              (is (= 2 (fetch-total body)))
              (is (zerop (match-count body))))
            ;; _total=none: no total member
            (multiple-value-bind (status body)
                (curl-rest "GET" (format nil "/fhir/Patient?family=~a&_total=none" fam))
              (is (= 200 status))
              (is (null (search "\"total\":" body))))
            ;; _elements: projection + SUBSETTED, name gone
            (multiple-value-bind (status body)
                (curl-rest "GET" (format nil "/fhir/Patient?family=~a&_elements=gender" fam))
              (is (= 200 status))
              (is (search "SUBSETTED" body))
              (is (null (search fam (subseq body (search "\"entry\"" body))))))
            ;; _maxresults: truncation + outcome entry
            (multiple-value-bind (status body)
                (curl-rest "GET" (format nil "/fhir/Patient?family=~a&_maxresults=1" fam))
              (is (= 200 status))
              (is (= 2 (fetch-total body)))
              (is (= 1 (match-count body)))
              (is (search "\"mode\":\"outcome\"" body))
              (is (search "truncated" body)))
            ;; _include: observation search pulls the patient in
            (multiple-value-bind (status body)
                (curl-rest "GET" (format nil "/fhir/Observation?code=~a&_include=Observation:subject" code))
              (is (= 200 status))
              (is (= 1 (fetch-total body)))
              (is (= 1 (count-substring "\"mode\":\"include\"" body)))
              (is (search fam body)))
            ;; _revinclude: patient search pulls the observation in
            (multiple-value-bind (status body)
                (curl-rest "GET" (format nil "/fhir/Patient?family=~a&_revinclude=Observation:subject" fam))
              (is (= 200 status))
              (is (= 2 (fetch-total body)))
              (is (= 1 (count-substring "\"mode\":\"include\"" body)))
              (is (search code body)))
            ;; errors
            (is (= 400 (curl-rest "GET" "/fhir/Patient?_sort=nope")))
            (is (= 400 (curl-rest "GET" "/fhir/Patient?_include=Observation:subject")))
            (is (= 400 (curl-rest "GET" "/fhir/Patient?_total=sometimes"))))))))

(deftest test-end-to-end-search-default-total ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (let ((fam (format nil "Tot~d" (get-universal-time)))
            (saved fhirabend::*search-default-total*))
        (ensure-server)
        (is (= 201 (curl-rest "POST" "/fhir/Patient"
                              (format nil "{\"resourceType\":\"Patient\",\"name\":[{\"family\":\"~a\"}]}" fam))))
        (unwind-protect
             (progn
               (setf fhirabend::*search-default-total* "none")
               ;; the matches, and no total
               (multiple-value-bind (status body)
                   (curl-rest "GET" (format nil "/fhir/Patient?family=~a" fam))
                 (is (= 200 status))
                 (is (= 1 (match-count body)))
                 (is (null (search "\"total\":" body))))
               ;; an explicit _total wins
               (multiple-value-bind (status body)
                   (curl-rest "GET" (format nil "/fhir/Patient?family=~a&_total=accurate" fam))
                 (is (= 200 status))
                 (is (= 1 (fetch-total body))))
               ;; _count=0 asks for the count
               (multiple-value-bind (status body)
                   (curl-rest "GET" (format nil "/fhir/Patient?family=~a&_count=0" fam))
                 (is (= 200 status))
                 (is (zerop (match-count body)))
                 (is (= 1 (fetch-total body)))))
          (setf fhirabend::*search-default-total* saved))
        ;; the shipped default counts
        (multiple-value-bind (status body)
            (curl-rest "GET" (format nil "/fhir/Patient?family=~a" fam))
          (is (= 200 status))
          (is (= 1 (fetch-total body)))))))

(deftest test-end-to-end-text-search ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED — PostgreSQL not reachable")
      (let ((fam (format nil "Txt~d" (get-universal-time))))
        (ensure-server)
        (is (= 201 (curl-rest "POST" "/fhir/Patient"
                              (format nil "{\"resourceType\":\"Patient\",\"name\":[{\"family\":\"~a\",\"given\":[\"Johnathan\"]}],\"text\":{\"status\":\"generated\",\"div\":\"<div>narrative for ~a</div>\"}}" fam fam))))
        ;; _content: whole-resource contains, case-insensitive
        (multiple-value-bind (status body)
            (curl-rest "GET" (format nil "/fhir/Patient?_content=~a"
                                     (string-downcase fam)))
          (is (= 200 status))
          (is (= 1 (fetch-total body))))
        ;; _text: narrative only
        (multiple-value-bind (status body)
            (curl-rest "GET" (format nil "/fhir/Patient?_text=narrative%20for%20~a" fam))
          (is (= 200 status))
          (is (= 1 (fetch-total body))))
        ;; name:text is full-text: a whole word matches, a fragment does not
        (multiple-value-bind (status body)
            (curl-rest "GET" (format nil "/fhir/Patient?name:text=Johnathan&family=~a" fam))
          (is (= 200 status))
          (is (= 1 (fetch-total body))))
        (multiple-value-bind (status body)
            (curl-rest "GET" (format nil "/fhir/Patient?name:text=ohnathan&family=~a" fam))
          (is (= 200 status))
          (is (= 0 (fetch-total body))))
        ;; token :text — Observation code.text contains
        (is (= 201 (curl-rest "POST" "/fhir/Observation"
                              (format nil "{\"resourceType\":\"Observation\",\"status\":\"final\",\"code\":{\"text\":\"~a special assay\"}}" fam)))
            "seed observation")
        (multiple-value-bind (status body)
            (curl-rest "GET" (format nil "/fhir/Observation?code:text=~a%20special" fam))
          (is (= 200 status))
          (is (= 1 (fetch-total body)))))))

(deftest test-text-query-grammar ()
  (flet ((q (s) (fhirabend::text-query-to-tsquery s)))
    (is (equal "'blood'" (q "blood")))
    ;; juxtaposition is AND (OData's implicit-AND rule)
    (is (equal (q "blood pressure") (q "blood AND pressure")))
    (is (equal "('blood' | 'urine')" (q "blood OR urine")))
    (is (equal "!'glucose'" (q "NOT glucose")))
    ;; parentheses beat the default left-to-right grouping
    (is (equal "(('blood' | 'urine') & 'pressure')"
               (q "(blood OR urine) AND pressure")))
    ;; quoted phrase becomes the tsquery FOLLOWED BY operator
    (is (equal "('blood' <-> 'pressure')" (q "\"blood pressure\"")))
    ;; operator characters inside a value stay literal lexemes
    (is (equal "('a' & '&')" (q "a &")))
    (is (equal "''';'" (q "';")))
    ;; malformed queries signal, so the compiler can answer 400
    (dolist (bad '("" "(blood" "blood)" "AND blood" "blood AND" "\"x"))
      (is (handler-case (progn (q bad) nil)
            (fhirabend::text-query-error () t))
          "expected a text-query error"))))

(deftest test-end-to-end-fulltext ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED — PostgreSQL not reachable")
      (let ((word (format nil "Zephyrine~d" (get-universal-time))))
        (ensure-server)
        (is (= 201 (curl-rest "POST" "/fhir/Patient"
                              (format nil "{\"resourceType\":\"Patient\",\"name\":[{\"family\":\"~a\",\"given\":[\"Quintus\"]}]}" word))))
        (flet ((total (query)
                 (multiple-value-bind (status body)
                     (curl-rest "GET" (format nil "/fhir/Patient?_content=~a"
                                              (url-encode query)))
                   (is (= 200 status))
                   (fetch-total body))))
          ;; whole word matches, a prefix of it does not
          (is (= 1 (total word)))
          (is (= 0 (total (subseq word 0 6))))
          ;; booleans
          (is (= 1 (total (format nil "~a AND Quintus" word))))
          (is (= 1 (total (format nil "~a OR Nonexistentzzz" word))))
          (is (= 0 (total (format nil "~a AND Nonexistentzzz" word))))
          (is (= 0 (total (format nil "~a NOT Quintus" word))))
          (is (= 1 (total (format nil "(~a OR Nonexistentzzz) AND Quintus" word)))))
        ;; a malformed query is a 400, not a 500
        (multiple-value-bind (status body)
            (curl-rest "GET" "/fhir/Patient?_content=%28unbalanced")
          (is (= 400 status))
          (is (search "text search query" body))))))

(deftest test-end-to-end-string-folding ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED — PostgreSQL not reachable")
      (let* ((stamp (get-universal-time))
             (fam (format nil "Wüterich~d" stamp))
             (folded (format nil "Wuterich~d" stamp)))
        (ensure-server)
        (is (= 201 (curl-rest "POST" "/fhir/Patient"
                              (format nil "{\"resourceType\":\"Patient\",\"name\":[{\"family\":\"~a\",\"given\":[\"Zoë\"]}],\"address\":[{\"line\":[\"221B Baker Street\"],\"city\":\"Köln\"}]}" fam))))
        (flet ((total (query)
                 (multiple-value-bind (status body)
                     (curl-rest "GET" (format nil "/fhir/Patient?~a" query))
                   (is (= 200 status))
                   (fetch-total body))))
          ;; the accented value, queried with and without accents
          (is (= 1 (total (format nil "family=~a" (url-encode fam)))))
          (is (= 1 (total (format nil "family=~a" (url-encode folded)))))
          ;; case-insensitive, and a prefix of the word (plusp: earlier runs
          ;; leave matching rows in the table)
          (is (plusp (total (format nil "family=~a"
                                    (url-encode (string-downcase (subseq fam 0 5)))))))
          ;; decision 5: a word inside a longer field value
          (is (plusp (total (format nil "address=~a" (url-encode "Street")))))
          ;; folded city
          (is (plusp (total (format nil "address=~a" (url-encode "Koln")))))
          ;; :exact is accent- and case-sensitive
          (is (= 1 (total (format nil "family:exact=~a" (url-encode fam)))))
          (is (= 0 (total (format nil "family:exact=~a"
                                  (url-encode (string-downcase fam))))))))))

(deftest test-end-to-end-score ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED — PostgreSQL not reachable")
      (let ((word (format nil "Scorable~d" (get-universal-time))))
        (ensure-server)
        (is (= 201 (curl-rest "POST" "/fhir/Patient"
                              (format nil "{\"resourceType\":\"Patient\",\"name\":[{\"family\":\"~a\"}]}" word))))
        ;; FTS query -> a score in [0,1]
        (multiple-value-bind (status body)
            (curl-rest "GET" (format nil "/fhir/Patient?_content=~a" word))
          (is (= 200 status))
          (let ((pos (search "\"score\":" body)))
            (is pos "FTS search must carry search.score")
            (when pos
              ;; read to the JSON delimiter by hand: READ-FROM-STRING would take
              ;; #\} as part of a symbol
              (let* ((start (+ pos 8))
                     (end (position-if-not
                           (lambda (ch) (or (digit-char-p ch) (char= ch #\.)))
                           body :start start))
                     (score (with-standard-io-syntax
                              (let ((*read-default-float-format* 'double-float))
                                (read-from-string body nil nil
                                                  :start start :end end)))))
                (is (and (numberp score) (<= 0 score 1))
                    "score must be within [0,1]")))))
        ;; non-FTS query -> no score at all
        (multiple-value-bind (status body)
            (curl-rest "GET" (format nil "/fhir/Patient?family=~a" word))
          (is (= 200 status))
          (is (not (search "\"score\":" body))
              "a non-FTS match must not carry an invented score"))
        ;; _sort=_score needs an FTS parameter
        (is (= 200 (curl-rest "GET" (format nil "/fhir/Patient?_content=~a&_sort=_score" word))))
        (is (= 400 (curl-rest "GET" (format nil "/fhir/Patient?family=~a&_sort=_score" word)))))))

(defun search-total (path)
  (multiple-value-bind (status body) (curl-rest "GET" path)
    (if (= 200 status)
        (fetch-total body)
        (intern (format nil "HTTP-~d" status) :keyword))))

(deftest test-end-to-end-date-precision ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED — PostgreSQL not reachable")
      (let ((fam (format nil "Dat~d" (get-universal-time))))
        (ensure-server)
        (dolist (birth '("1980-05-12" "1980-05" "1990" nil "1970-03-04"))
          (is (= 201 (curl-rest
                      "POST" "/fhir/Patient"
                      (format nil "{\"resourceType\":\"Patient\",~
                                   \"name\":[{\"family\":\"~a\"}]~
                                   ~@[,\"birthDate\":\"~a\"~]}"
                              fam birth)))))
        (loop for (value expected)
                in '(("1980-05-12" 1) ("eq1980-05-12" 1)
                     ("eq1980-05" 2) ("eq1980" 2)
                     ("ne1980-05-12" 3)
                     ("gt1980-05-12" 2) ("lt1980-05-12" 2)
                     ("ge1980-05-12" 3) ("le1980-05-12" 3)
                     ("sa1980-05-12" 1) ("eb1980-05-12" 1))
              do (is (eql expected
                          (search-total
                           (format nil "/fhir/Patient?family=~a&birthdate=~a"
                                   fam value)))
                     "birthdate=~a" value))
        ;; ap is the one prefix nothing compiles
        (is (= 400 (curl-rest "GET"
                              (format nil "/fhir/Patient?family=~a&~
                                           birthdate=ap1980-05-12"
                                      fam)))))))

(deftest test-end-to-end-date-period ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED — PostgreSQL not reachable")
      (let ((fam (format nil "Per~d" (get-universal-time))))
        (ensure-server)
        (multiple-value-bind (status body)
            (curl-rest "POST" "/fhir/Patient"
                       (format nil "{\"resourceType\":\"Patient\",~
                                    \"name\":[{\"family\":\"~a\"}]}" fam))
          (is (= 201 status))
          (let ((pid (fetch-json-string "id" body)))
            (dolist (period
                     '("{\"start\":\"2020-01-01\",\"end\":\"2020-01-31\"}"
                       "{\"start\":\"2021-06-15\"}"
                       "{\"end\":\"2019-03-10\"}"
                       nil
                       "{\"start\":\"2020-01-10T08:00:00Z\",\"end\":\"2020-01-10T09:00:00Z\"}"))
              (is (= 201 (curl-rest
                          "POST" "/fhir/Encounter"
                          (format nil "{\"resourceType\":\"Encounter\",~
                                       \"status\":\"finished\",~
                                       \"class\":{\"code\":\"AMB\"},~
                                       \"subject\":{\"reference\":\"Patient/~a\"}~
                                       ~@[,\"period\":~a~]}"
                                  pid period)))))
            (loop for (value expected)
                    in '(("2020-01-01" 0)
                         ("eq2020-01" 2) ("ne2020-01" 2)
                         ("gt2020-01-15" 2) ("lt2020-01-15" 3)
                         ("ge2020-01-15" 2) ("le2020-01-15" 3)
                         ("sa2020-01-15" 1) ("eb2020-01-15" 2)
                         ;; only the period without an end reaches past 2070, only the one
                         ;; without a start reaches before 1900
                         ("gt2070-01-01" 1) ("lt1900-01-01" 1))
                  do (is (eql expected
                              (search-total
                               (format nil "/fhir/Encounter?subject=Patient/~a~
                                            &date=~a"
                                       pid value)))
                         "Encounter date=~a" value)))))))

(deftest test-end-to-end-date-ge-le-containment ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED — PostgreSQL not reachable")
      (let ((fam (format nil "Gel~d" (get-universal-time))))
        (ensure-server)
        (multiple-value-bind (status body)
            (curl-rest "POST" "/fhir/Patient"
                       (format nil "{\"resourceType\":\"Patient\",~
                                    \"name\":[{\"family\":\"~a\"}]}" fam))
          (is (= 201 status))
          (let ((pid (fetch-json-string "id" body))
                (ids '()))
            (dolist (period
                     '("{\"start\":\"2020-01-10\",\"end\":\"2020-01-15T12:00:00Z\"}"
                       "{\"start\":\"2020-01-15T06:00:00Z\",\"end\":\"2020-01-20\"}"))
              (multiple-value-bind (status body)
                  (curl-rest "POST" "/fhir/Encounter"
                             (format nil "{\"resourceType\":\"Encounter\",~
                                          \"status\":\"finished\",~
                                          \"class\":{\"code\":\"AMB\"},~
                                          \"subject\":{\"reference\":\"Patient/~a\"},~
                                          \"period\":~a}"
                                     pid period))
                (is (= 201 status))
                (push (fetch-json-string "id" body) ids)))
            (destructuring-bind (after before) ids
              ;; ge finds only the period reaching above the day
              (multiple-value-bind (status body)
                  (curl-rest "GET"
                             (format nil "/fhir/Encounter?subject=Patient/~a~
                                          &date=ge2020-01-15" pid))
                (is (= 200 status))
                (is (= 1 (fetch-total body)))
                (is (search after body)
                    "ge must find the period that ends after the day"))
              ;; le finds only the period reaching below it
              (multiple-value-bind (status body)
                  (curl-rest "GET"
                             (format nil "/fhir/Encounter?subject=Patient/~a~
                                          &date=le2020-01-15" pid))
                (is (= 200 status))
                (is (= 1 (fetch-total body)))
                (is (search before body)
                    "le must find the period that starts before the day"))))))))

(deftest test-interval-fragment-ge-le-window ()
  (let ((date (fhirabend::%date-element-expr "r.j" "effective"))
        (quantity "fhirabend.fhir_quantity_range(r.j->'valueQuantity')"))
    (flet ((frag (expr prefix fn)
             (fhirabend::%interval-fragment expr prefix fn "$1::text")))
      (is (equal "(fhirabend.fhir_date_range(COALESCE(r.j->'effective', r.j->'effectiveDateTime', r.j->'effectivePeriod', r.j->'effectiveInstant')) && fhirabend.fhir_date_window($1::text, 'ge') AND ((fhirabend.fhir_date_range(COALESCE(r.j->'effective', r.j->'effectiveDateTime', r.j->'effectivePeriod', r.j->'effectiveInstant')) && fhirabend.fhir_date_window($1::text, 'gt') OR fhirabend.fhir_date_range(COALESCE(r.j->'effective', r.j->'effectiveDateTime', r.j->'effectivePeriod', r.j->'effectiveInstant')) <@ fhirabend.fhir_date_window($1::text, 'eq')) IS TRUE))"
                 (frag date "ge" "fhirabend.fhir_date_window")))
      (is (equal "(fhirabend.fhir_date_range(COALESCE(r.j->'effective', r.j->'effectiveDateTime', r.j->'effectivePeriod', r.j->'effectiveInstant')) && fhirabend.fhir_date_window($1::text, 'le') AND ((fhirabend.fhir_date_range(COALESCE(r.j->'effective', r.j->'effectiveDateTime', r.j->'effectivePeriod', r.j->'effectiveInstant')) && fhirabend.fhir_date_window($1::text, 'lt') OR fhirabend.fhir_date_range(COALESCE(r.j->'effective', r.j->'effectiveDateTime', r.j->'effectivePeriod', r.j->'effectiveInstant')) <@ fhirabend.fhir_date_window($1::text, 'eq')) IS TRUE))"
                 (frag date "le" "fhirabend.fhir_date_window")))
      (is (equal "(fhirabend.fhir_quantity_range(r.j->'valueQuantity') && fhirabend.fhir_number_window($1::text, 'ge') AND ((fhirabend.fhir_quantity_range(r.j->'valueQuantity') && fhirabend.fhir_number_window($1::text, 'gt') OR fhirabend.fhir_quantity_range(r.j->'valueQuantity') <@ fhirabend.fhir_number_window($1::text, 'eq')) IS TRUE))"
                 (frag quantity "ge" "fhirabend.fhir_number_window")))
      (is (equal "(fhirabend.fhir_quantity_range(r.j->'valueQuantity') && fhirabend.fhir_number_window($1::text, 'le') AND ((fhirabend.fhir_quantity_range(r.j->'valueQuantity') && fhirabend.fhir_number_window($1::text, 'lt') OR fhirabend.fhir_quantity_range(r.j->'valueQuantity') <@ fhirabend.fhir_number_window($1::text, 'eq')) IS TRUE))"
                 (frag quantity "le" "fhirabend.fhir_number_window")))
      ;; the seven other prefixes keep the shape they had
      (is (equal "fhirabend.fhir_quantity_range(r.j->'valueQuantity') && fhirabend.fhir_number_window($1::text, 'gt')"
                 (frag quantity "gt" "fhirabend.fhir_number_window")))
      (is (equal "fhirabend.fhir_quantity_range(r.j->'valueQuantity') <@ fhirabend.fhir_number_window($1::text, 'eq')"
                 (frag quantity "eq" "fhirabend.fhir_number_window"))))))

(deftest test-end-to-end-date-ge-le-window ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (let ((fam (format nil "Win~d" (get-universal-time))))
        (ensure-server)
        (multiple-value-bind (status body)
            (curl-rest "POST" "/fhir/Patient"
                       (format nil "{\"resourceType\":\"Patient\",~
                                    \"name\":[{\"family\":\"~a\"}]}" fam))
          (is (= 201 status))
          (let ((pid (fetch-json-string "id" body))
                (ids '()))
            (dolist (period
                     '(;; in from below, ending inside the day
                       "{\"start\":\"2021-06-10\",\"end\":\"2021-06-15T12:00:00Z\"}"
                       ;; wholly inside it
                       "{\"start\":\"2021-06-15T06:00:00Z\",\"end\":\"2021-06-15T18:00:00Z\"}"
                       ;; wholly above it
                       "{\"start\":\"2021-06-20\",\"end\":\"2021-06-25\"}"
                       ;; starting inside and reaching out above
                       "{\"start\":\"2021-06-15T12:00:00Z\",\"end\":\"2021-06-20\"}"))
              (multiple-value-bind (status body)
                  (curl-rest "POST" "/fhir/Observation"
                             (format nil "{\"resourceType\":\"Observation\",~
                                          \"status\":\"final\",~
                                          \"code\":{\"coding\":[{\"code\":\"~a\"}]},~
                                          \"subject\":{\"reference\":\"Patient/~a\"},~
                                          \"effectivePeriod\":~a}"
                                     fam pid period))
                (is (= 201 status))
                (push (fetch-json-string "id" body) ids)))
            (destructuring-bind (out above inside below) ids
              (flet ((found (value)
                       (multiple-value-bind (status body)
                           (curl-rest "GET"
                                      (format nil "/fhir/Observation?~
                                                   subject=Patient/~a&date=~a"
                                              pid value))
                         (is (= 200 status))
                         (loop for id in (list below inside above out)
                               when (search id body) collect id))))
                ;; ge: the two above the day and the one inside it; the period
                ;; reaching in from below is not an answer to ge
                (is (equal (list inside above out) (found "ge2021-06-15")))
                ;; le: the mirror, and the period reaching out above is
                ;; the row its window admits
                (is (equal (list below inside) (found "le2021-06-15")))
                (is (equal (list inside) (found "eq2021-06-15")))
                (is (equal (list above out) (found "gt2021-06-15")))
                (is (equal (list below) (found "lt2021-06-15"))))))))))

(deftest test-end-to-end-date-choice-element ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED — PostgreSQL not reachable")
      (let ((fam (format nil "Eff~d" (get-universal-time))))
        (ensure-server)
        (multiple-value-bind (status body)
            (curl-rest "POST" "/fhir/Patient"
                       (format nil "{\"resourceType\":\"Patient\",~
                                    \"name\":[{\"family\":\"~a\"}]}" fam))
          (is (= 201 status))
          (let ((pid (fetch-json-string "id" body)))
            (dolist (effective
                     '("\"effectiveDateTime\":\"2020-05-12T10:30:00Z\""
                       "\"effectiveInstant\":\"2020-05-12T10:30:00.500Z\""
                       "\"effectivePeriod\":{\"start\":\"2020-05-12T09:00:00Z\",\"end\":\"2020-05-12T11:00:00Z\"}"
                       "\"effectiveDateTime\":\"2021-03\""
                       nil
                       "\"effectiveTiming\":{\"repeat\":{\"frequency\":1,\"period\":1,\"periodUnit\":\"d\"}}"
                       "\"effectiveDateTime\":\"2019-01-01\""))
              (is (= 201 (curl-rest
                          "POST" "/fhir/Observation"
                          (format nil "{\"resourceType\":\"Observation\",~
                                       \"status\":\"final\",~
                                       \"code\":{\"coding\":[{\"code\":\"~a\"}]},~
                                       \"subject\":{\"reference\":\"Patient/~a\"}~
                                       ~@[,~a~]}"
                                  fam pid effective)))))
            (loop for (value expected)
                    in '(("2020-05-12T10:30:00" 2) ("eq2020-05-12T10:30:00" 2)
                         ("ne2020-05-12T10:30:00" 3)
                         ("gt2020-05-12T10:30:00" 2)
                         ("lt2020-05-12T10:30:00" 2)
                         ("ge2020-05-12T10:30:00" 4)
                         ("le2020-05-12T10:30:00" 4)
                         ("sa2020-05-12T10:30:00" 1)
                         ("eb2020-05-12T10:30:00" 1)
                         ;; the Timing and the absent element cannot be placed
                         ("ge1900-01-01" 5))
                  do (is (eql expected
                              (search-total
                               (format nil "/fhir/Observation?~
                                            subject=Patient/~a&date=~a"
                                       pid value)))
                         "Observation date=~a" value)))))))

(deftest test-end-to-end-quantity-value ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED — PostgreSQL not reachable")
      (let ((fam (format nil "Qty~d" (get-universal-time))))
        (ensure-server)
        (multiple-value-bind (status body)
            (curl-rest "POST" "/fhir/Patient"
                       (format nil "{\"resourceType\":\"Patient\",~
                                    \"name\":[{\"family\":\"~a\"}]}" fam))
          (is (= 201 status))
          (let ((pid (fetch-json-string "id" body)))
            (dolist (value
                     '("\"valueQuantity\":{\"value\":170,\"unit\":\"cm\",\"system\":\"http://unitsofmeasure.org\",\"code\":\"cm\"}"
                       "\"valueQuantity\":{\"value\":170.4,\"unit\":\"cm\",\"system\":\"http://unitsofmeasure.org\",\"code\":\"cm\"}"
                       "\"valueQuantity\":{\"value\":60,\"unit\":\"kg\",\"system\":\"http://unitsofmeasure.org\",\"code\":\"kg\"}"
                       "\"valueString\":\"no number here\""
                       "\"valueQuantity\":{\"value\":100,\"unit\":\"mmHg\",\"system\":\"http://unitsofmeasure.org\",\"code\":\"mm[Hg]\"}"
                       ;; a SampledData is not a comparable value: it matches nothing
                       "\"valueSampledData\":{\"origin\":{\"value\":170,\"unit\":\"cm\"},\"period\":1,\"dimensions\":1,\"data\":\"170 171\"}"))
              (is (= 201 (curl-rest
                          "POST" "/fhir/Observation"
                          (format nil "{\"resourceType\":\"Observation\",~
                                       \"status\":\"final\",~
                                       \"code\":{\"coding\":[{\"system\":\"http://loinc.org\",\"code\":\"8302-2\"}]},~
                                       \"subject\":{\"reference\":\"Patient/~a\"},~
                                       ~a}"
                                  pid value)))))
            (loop for (value expected)
                    in '(("170" 2) ("eq170" 2) ("eq170.0" 0) ("ne170" 2)
                         ("gt170" 0) ("gt100" 2) ("lt170" 2)
                         ("ge170" 2) ("le170" 4)
                         ("sa170" 0) ("sa100" 2) ("eb100" 1)
                         ;; the unit, compared and never converted
                         ("170|http://unitsofmeasure.org|cm" 2)
                         ("170|http://unitsofmeasure.org|kg" 0)
                         ("170||cm" 2) ("60||kg" 1)
                         ("100||mmHg" 1) ("100||mm[Hg]" 1)
                         ("100|http://unitsofmeasure.org|mmHg" 0)
                         ("gt100|http://unitsofmeasure.org|cm" 2))
                  do (is (eql expected
                              (search-total
                               (format nil "/fhir/Observation?~
                                            subject=Patient/~a&~
                                            value-quantity=~a"
                                       pid (url-encode value))))
                         "value-quantity=~a" value))
            ;; ap is the one prefix nothing compiles, here as for a date
            (is (= 400 (curl-rest
                        "GET"
                        (format nil "/fhir/Observation?subject=Patient/~a&~
                                     value-quantity=ap170" pid))))
            (is (= 400 (curl-rest
                        "GET"
                        (format nil "/fhir/Observation?subject=Patient/~a&~
                                     value-quantity=nonumber" pid)))))))))

(deftest test-end-to-end-quantity-component ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED — PostgreSQL not reachable")
      (let ((fam (format nil "Cmp~d" (get-universal-time))))
        (ensure-server)
        (multiple-value-bind (status body)
            (curl-rest "POST" "/fhir/Patient"
                       (format nil "{\"resourceType\":\"Patient\",~
                                    \"name\":[{\"family\":\"~a\"}]}" fam))
          (is (= 201 status))
          (let ((pid (fetch-json-string "id" body)))
            (dolist (value
                     '("\"valueQuantity\":{\"value\":120,\"unit\":\"/min\"}"
                       "\"component\":[{\"code\":{\"coding\":[{\"system\":\"http://loinc.org\",\"code\":\"8480-6\"}]},\"valueQuantity\":{\"value\":120,\"unit\":\"mm[Hg]\"}},{\"code\":{\"coding\":[{\"system\":\"http://loinc.org\",\"code\":\"8462-4\"}]},\"valueQuantity\":{\"value\":80,\"unit\":\"mm[Hg]\"}}]"
                       "\"component\":[{\"code\":{\"coding\":[{\"system\":\"http://loinc.org\",\"code\":\"8480-6\"}]},\"valueQuantity\":{\"value\":160,\"unit\":\"mm[Hg]\"}},{\"code\":{\"coding\":[{\"system\":\"http://loinc.org\",\"code\":\"8462-4\"}]},\"valueQuantity\":{\"value\":95,\"unit\":\"mm[Hg]\"}}]"))
              (is (= 201 (curl-rest
                          "POST" "/fhir/Observation"
                          (format nil "{\"resourceType\":\"Observation\",~
                                       \"status\":\"final\",~
                                       \"code\":{\"coding\":[{\"system\":\"http://loinc.org\",\"code\":\"85354-9\"}]},~
                                       \"subject\":{\"reference\":\"Patient/~a\"},~
                                       ~a}"
                                  pid value)))))
            (loop for (param value expected)
                    in '(("value-quantity" "gt100" 1)
                         ("component-value-quantity" "gt100" 2)
                         ("combo-value-quantity" "gt100" 3)
                         ("value-quantity" "gt130" 0)
                         ("component-value-quantity" "gt130" 1)
                         ("combo-value-quantity" "gt130" 1)
                         ("component-value-quantity" "lt90" 1)
                         ("combo-value-quantity" "eq120" 2)
                         ("component-value-quantity" "gt100||mm[Hg]" 2)
                         ("component-value-quantity" "gt100||/min" 0)
                         ;; 100 lies inside both rows' enclosing intervals and neither row
                         ;; carries a component of 100: the walk has to reject both
                         ("component-value-quantity" "eq100" 0)
                         ("combo-value-quantity" "eq100" 0)
                         ("component-value-quantity" "eq160" 1))
                  do (is (eql expected
                              (search-total
                               (format nil "/fhir/Observation?~
                                            subject=Patient/~a&~a=~a"
                                       pid param (url-encode value))))
                         "~a=~a" param value)))))))

(deftest test-end-to-end-quantity-buckets ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (let ((fam (format nil "Bkt~d" (get-universal-time))))
        (ensure-server)
        (multiple-value-bind (status body)
            (curl-rest "POST" "/fhir/Patient"
                       (format nil "{\"resourceType\":\"Patient\",~
                                    \"name\":[{\"family\":\"~a\"}]}" fam))
          (is (= 201 status))
          (let ((pid (fetch-json-string "id" body)))
            (dolist (value
                     ;; the floors bracket the search value without
                     ;; either component being it
                     '("\"component\":[{\"code\":{\"coding\":[{\"system\":\"http://loinc.org\",\"code\":\"8480-6\"}]},\"valueQuantity\":{\"value\":100.6,\"unit\":\"mm[Hg]\"}},{\"code\":{\"coding\":[{\"system\":\"http://loinc.org\",\"code\":\"8462-4\"}]},\"valueQuantity\":{\"value\":99.4,\"unit\":\"mm[Hg]\"}}]"
                       ;; inside [99.5, 100.5), so an answer
                       "\"component\":[{\"code\":{\"coding\":[{\"system\":\"http://loinc.org\",\"code\":\"8480-6\"}]},\"valueQuantity\":{\"value\":100.2,\"unit\":\"mm[Hg]\"}}]"))
              (is (= 201 (curl-rest
                          "POST" "/fhir/Observation"
                          (format nil "{\"resourceType\":\"Observation\",~
                                       \"status\":\"final\",~
                                       \"code\":{\"coding\":[{\"system\":\"http://loinc.org\",\"code\":\"85354-9\"}]},~
                                       \"subject\":{\"reference\":\"Patient/~a\"},~
                                       ~a}"
                                  pid value)))))
            (loop for (param value expected)
                    in '(("component-value-quantity" "eq100" 1)
                         ("combo-value-quantity" "eq100" 1)
                         ("component-value-quantity" "100" 1)
                         ;; the eq half of ge and le reads the same
                         ;; condition, and the gt and lt halves are
                         ;; where 100.6 and 99.4 answer
                         ("component-value-quantity" "ge100" 2)
                         ("component-value-quantity" "le100" 2)
                         ;; the scale of the search value is its
                         ;; precision: eq100.6 is [100.55, 100.65)
                         ("component-value-quantity" "eq100.6" 1)
                         ("component-value-quantity" "eq99.4" 1)
                         ("component-value-quantity" "eq100.2" 1)
                         ;; a window a whole unit away from both
                         ("component-value-quantity" "eq98" 0)
                         ("component-value-quantity" "eq102" 0)
                         ;; the walk still decides: gt100 is
                         ;; (100.5, infinity)
                         ("component-value-quantity" "gt100" 1)
                         ("component-value-quantity" "lt100" 1)
                         ("combo-value-quantity" "eq100.2" 1))
                  do (is (eql expected
                              (search-total
                               (format nil "/fhir/Observation?~
                                            subject=Patient/~a&~a=~a"
                                       pid param (url-encode value))))
                         "~a=~a" param value)))))))

(deftest test-end-to-end-quantity-bounds ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (let ((fam (format nil "Bnd~d" (get-universal-time))))
        (ensure-server)
        (multiple-value-bind (status body)
            (curl-rest "POST" "/fhir/Patient"
                       (format nil "{\"resourceType\":\"Patient\",~
                                    \"name\":[{\"family\":\"~a\"}]}" fam))
          (is (= 201 status))
          (let ((pid (fetch-json-string "id" body)))
            (dolist (value
                     '(;; both sides of the gt140 edge in one row
                       "\"component\":[{\"code\":{\"coding\":[{\"system\":\"http://loinc.org\",\"code\":\"8480-6\"}]},\"valueQuantity\":{\"value\":140.4,\"unit\":\"mm[Hg]\"}},{\"code\":{\"coding\":[{\"system\":\"http://loinc.org\",\"code\":\"8462-4\"}]},\"valueQuantity\":{\"value\":140.6,\"unit\":\"mm[Hg]\"}}]"
                       ;; a Range with no low bound: everything below 50.5
                       "\"component\":[{\"code\":{\"coding\":[{\"system\":\"http://loinc.org\",\"code\":\"8480-6\"}]},\"valueQuantity\":{\"high\":{\"value\":50,\"unit\":\"mm[Hg]\"}}}]"
                       ;; a Range with no high bound: 199.5 and up
                       "\"component\":[{\"code\":{\"coding\":[{\"system\":\"http://loinc.org\",\"code\":\"8480-6\"}]},\"valueQuantity\":{\"low\":{\"value\":200,\"unit\":\"mm[Hg]\"}}}]"
                       ;; the same two values one to a row, where the
                       ;; bound alone separates them at gt140
                       "\"component\":[{\"code\":{\"coding\":[{\"system\":\"http://loinc.org\",\"code\":\"8480-6\"}]},\"valueQuantity\":{\"value\":140.4,\"unit\":\"mm[Hg]\"}}]"
                       "\"component\":[{\"code\":{\"coding\":[{\"system\":\"http://loinc.org\",\"code\":\"8462-4\"}]},\"valueQuantity\":{\"value\":140.6,\"unit\":\"mm[Hg]\"}}]"))
              (is (= 201 (curl-rest
                          "POST" "/fhir/Observation"
                          (format nil "{\"resourceType\":\"Observation\",~
                                       \"status\":\"final\",~
                                       \"code\":{\"coding\":[{\"system\":\"http://loinc.org\",\"code\":\"85354-9\"}]},~
                                       \"subject\":{\"reference\":\"Patient/~a\"},~
                                       ~a}"
                                  pid value)))))
            (loop for (value expected)
                    in '(;; 100: above the open high range, below the pair
                         ("gt100" 4) ("lt100" 1) ("ge100" 4) ("le100" 1)
                         ("eq100" 0)
                         ;; 140: gt140 drops the row whose only component is 140.4; ge140
                         ;; keeps it, since [139.5, 140.5) contains it whole
                         ("gt140" 3) ("lt140" 1) ("ge140" 4) ("le140" 3)
                         ("eq140" 2)
                         ;; 40: below every stored value, inside the
                         ;; open high range
                         ("gt40" 5) ("lt40" 1) ("ge40" 5) ("le40" 1)
                         ("eq40" 0)
                         ;; 250: above every stored value, inside the
                         ;; open low range
                         ("gt250" 1) ("lt250" 5) ("ge250" 1) ("le250" 5)
                         ("eq250" 0)
                         ;; the stretch no ladder cover fits
                         ("lt99999" 5) ("le99999" 5) ("gt99999" 1))
                  do (is (eql expected
                              (search-total
                               (format nil "/fhir/Observation?~
                                            subject=Patient/~a&~
                                            component-value-quantity=~a"
                                       pid (url-encode value))))
                         "component-value-quantity=~a" value)))))))

(deftest test-end-to-end-quantity-ladder ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (let ((fam (format nil "Ldr~d" (get-universal-time)))
            (values '("99.4" "100.6" "999.5" "1000.4" "-3" "12345")))
        (ensure-server)
        (multiple-value-bind (status body)
            (curl-rest "POST" "/fhir/Patient"
                       (format nil "{\"resourceType\":\"Patient\",~
                                    \"name\":[{\"family\":\"~a\"}]}" fam))
          (is (= 201 status))
          (let ((pid (fetch-json-string "id" body)))
            (dolist (v values)
              ;; the same number twice: as the Observation's own value
              ;; and as the value of a single component
              (dolist (spec
                       (list (format nil "\"valueQuantity\":{\"value\":~a,\"unit\":\"mm[Hg]\"}" v)
                             (format nil "\"component\":[{\"code\":{\"coding\":[{\"system\":\"http://loinc.org\",\"code\":\"8480-6\"}]},~
                                          \"valueQuantity\":{\"value\":~a,\"unit\":\"mm[Hg]\"}}]" v)))
                (is (= 201 (curl-rest
                            "POST" "/fhir/Observation"
                            (format nil "{\"resourceType\":\"Observation\",~
                                         \"status\":\"final\",~
                                         \"code\":{\"coding\":[{\"system\":\"http://loinc.org\",\"code\":\"8867-4\"}]},~
                                         \"subject\":{\"reference\":\"Patient/~a\"},~
                                         ~a}"
                                    pid spec))))))
            (loop for (search expected) in '(("100"   (0 4 2 4 2))
                                             ("1000"  (1 1 4 2 5))
                                             ("0"     (0 5 1 5 1))
                                             ("10000" (0 1 5 1 5)))
                  do (loop for prefix in '("eq" "gt" "lt" "ge" "le")
                           for want in expected
                           do (loop for (param template)
                                      in '(("value-quantity" "~a~a")
                                           ("code-value-quantity" "8867-4$~a~a")
                                           ("component-value-quantity" "~a~a")
                                           ("component-code-value-quantity"
                                            "8480-6$~a~a"))
                                    do (let ((value (format nil template
                                                            prefix search)))
                                         (is (eql want
                                                  (search-total
                                                   (format nil "/fhir/Observation?~
                                                                subject=Patient/~a&~a=~a"
                                                           pid param
                                                           (url-encode value))))
                                             "~a=~a" param value))))))))))

(deftest test-end-to-end-quantity-range ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED — PostgreSQL not reachable")
      (let ((fam (format nil "Rng~d" (get-universal-time))))
        (ensure-server)
        (multiple-value-bind (status body)
            (curl-rest "POST" "/fhir/Patient"
                       (format nil "{\"resourceType\":\"Patient\",~
                                    \"name\":[{\"family\":\"~a\"}]}" fam))
          (is (= 201 status))
          (let ((pid (fetch-json-string "id" body)))
            (dolist (onset
                     '("\"onsetAge\":{\"value\":40,\"unit\":\"a\",\"system\":\"http://unitsofmeasure.org\",\"code\":\"a\"}"
                       "\"onsetRange\":{\"low\":{\"value\":30,\"unit\":\"a\"},\"high\":{\"value\":60,\"unit\":\"a\"}}"
                       "\"onsetRange\":{\"high\":{\"value\":10,\"unit\":\"a\"}}"))
              (is (= 201 (curl-rest
                          "POST" "/fhir/Condition"
                          (format nil "{\"resourceType\":\"Condition\",~
                                       \"subject\":{\"reference\":\"Patient/~a\"},~
                                       ~a}"
                                  pid onset)))))
            (loop for (value expected)
                    in '(("eq40" 1) ("eq45" 0) ("gt50" 1) ("lt20" 1)
                         ("ge30" 2) ("le10" 1) ("sa65" 0) ("eb5" 0)
                         ("40|http://unitsofmeasure.org|a" 1))
                  do (is (eql expected
                              (search-total
                               (format nil "/fhir/Condition?~
                                            subject=Patient/~a&onset-age=~a"
                                       pid (url-encode value))))
                         "onset-age=~a" value)))))))

(deftest test-end-to-end-composite ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED — PostgreSQL not reachable")
      (let ((fam (format nil "Cps~d" (get-universal-time))))
        (ensure-server)
        (multiple-value-bind (status body)
            (curl-rest "POST" "/fhir/Patient"
                       (format nil "{\"resourceType\":\"Patient\",~
                                    \"name\":[{\"family\":\"~a\"}]}" fam))
          (is (= 201 status))
          (let ((pid (fetch-json-string "id" body)))
            (dolist (spec
                     '("\"code\":{\"coding\":[{\"system\":\"http://loinc.org\",\"code\":\"8867-4\"}]},\"valueQuantity\":{\"value\":110,\"unit\":\"/min\"}"
                       "\"code\":{\"coding\":[{\"system\":\"http://loinc.org\",\"code\":\"85354-9\"}]},\"component\":[{\"code\":{\"coding\":[{\"system\":\"http://loinc.org\",\"code\":\"8480-6\"}]},\"valueQuantity\":{\"value\":120,\"unit\":\"mm[Hg]\"}},{\"code\":{\"coding\":[{\"system\":\"http://loinc.org\",\"code\":\"8462-4\"}]},\"valueQuantity\":{\"value\":80,\"unit\":\"mm[Hg]\"}}]"
                       "\"code\":{\"coding\":[{\"system\":\"http://loinc.org\",\"code\":\"85354-9\"}]},\"component\":[{\"code\":{\"coding\":[{\"system\":\"http://loinc.org\",\"code\":\"8480-6\"}]},\"valueQuantity\":{\"value\":90,\"unit\":\"mm[Hg]\"}},{\"code\":{\"coding\":[{\"system\":\"http://loinc.org\",\"code\":\"8462-4\"}]},\"valueQuantity\":{\"value\":130,\"unit\":\"mm[Hg]\"}}]"
                       ;; the code and no readable quantity beside it: the range half is
                       ;; NULL on this row, and a NULL is no match
                       "\"code\":{\"coding\":[{\"system\":\"http://loinc.org\",\"code\":\"8867-4\"}]},\"valueString\":\"not a number\""))
              (is (= 201 (curl-rest
                          "POST" "/fhir/Observation"
                          (format nil "{\"resourceType\":\"Observation\",~
                                       \"status\":\"final\",~
                                       \"subject\":{\"reference\":\"Patient/~a\"},~
                                       ~a}"
                                  pid spec)))))
            (loop for (param value expected)
                    in '(("code-value-quantity" "8867-4$gt100" 1)
                         ;; two Observations carry 8867-4 and only one
                         ;; of them carries a quantity
                         ("code-value-quantity" "8867-4$gt0" 1)
                         ("code" "8867-4" 2)
                         ("code-value-quantity" "8867-4$gt120" 0)
                         ("code-value-quantity" "8867-4$lt120" 1)
                         ;; a component code is not a top-level code
                         ("code-value-quantity" "8480-6$gt100" 0)
                         ("code-value-quantity"
                          "http://loinc.org|8867-4$gt100" 1)
                         ;; per-instance rule: 8480-6=90 beside 8462-4=130 has the code and
                         ;; a value above 100, and must not match
                         ("component-code-value-quantity" "8480-6$gt100" 1)
                         ("component-code-value-quantity" "8462-4$gt100" 1)
                         ("component-code-value-quantity" "8480-6$lt100" 1)
                         ("component-code-value-quantity" "8462-4$lt100" 1)
                         ("component-code-value-quantity" "8480-6$gt140" 0)
                         ("component-code-value-quantity"
                          "http://loinc.org|8480-6$gt100" 1)
                         ;; the combo spans both places
                         ("combo-code-value-quantity" "8867-4$gt100" 1)
                         ("combo-code-value-quantity" "8480-6$gt100" 1)
                         ("combo-code-value-quantity" "8462-4$gt100" 1)
                         ("combo-code-value-quantity" "8480-6$gt140" 0))
                  do (is (eql expected
                              (search-total
                               (format nil "/fhir/Observation?~
                                            subject=Patient/~a&~a=~a"
                                       pid param (url-encode value))))
                         "~a=~a" param value))
            ;; a malformed value names the component it could not read
            (multiple-value-bind (status body)
                (curl-rest "GET"
                           (format nil "/fhir/Observation?~
                                        subject=Patient/~a&~
                                        code-value-quantity=8867-4" pid))
              (is (= 400 status))
              (is (search "code-value-quantity" body)))
            (multiple-value-bind (status body)
                (curl-rest "GET"
                           (format nil "/fhir/Observation?~
                                        subject=Patient/~a&~
                                        component-code-value-quantity=~
                                        8480-6%24gtx" pid))
              (is (= 400 status))
              (is (search "component-value-quantity" body))))))))

(deftest test-union-of-arms-sql ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (labels ((page (pairs &key (order "") (limit 20))
                 (let* ((qb (fhirabend::make-%query-builder))
                        (clauses
                          (loop for (code value) in pairs
                                collect (fhirabend::%compile-simple-clause
                                         qb "r.j" "Observation" code nil
                                         value)))
                        (where (format nil "WHERE ~{~a~^ AND ~}" clauses)))
                   (values (fhirabend::%page-sql
                            "r4.\"observation\"" "j::text, id::text" where
                            (fhirabend::%arm-wheres qb clauses order limit)
                            order limit)
                           where))))
        (ensure-server)
        ;; the two-root parameter alone: one scan per arm, the page
        ;; size on each of them and on the union
        (is (equal "SELECT * FROM ((SELECT j::text, id::text FROM r4.\"observation\" r WHERE ((fhirabend.fhir_quantity_range(r.j->'valueQuantity') && fhirabend.fhir_number_window($1::text, 'gt')))  LIMIT 20) UNION (SELECT j::text, id::text FROM r4.\"observation\" r WHERE ((fhirabend.fhir_quantity_hi(jsonb_path_query_array(r.j, '$.component.valueQuantity')) > lower(fhirabend.fhir_number_window($3::text, 'gt')) AND EXISTS (SELECT 1 FROM jsonb_array_elements(jsonb_path_query_array(r.j, '$.component.valueQuantity')) AS e WHERE (fhirabend.fhir_quantity_range(e.value) && fhirabend.fhir_number_window($2::text, 'gt')))))  LIMIT 20)) u LIMIT 20"
                   (page '(("combo-value-quantity" "gt80")))))
        ;; beside a second clause: the subject stands in both arms
        (is (equal "SELECT * FROM ((SELECT j::text, id::text FROM r4.\"observation\" r WHERE ((fhirabend.fhir_quantity_range(r.j->'valueQuantity') && fhirabend.fhir_number_window($1::text, 'gt'))) AND ((r.j->'subject' @? $4::jsonpath))  LIMIT 20) UNION (SELECT j::text, id::text FROM r4.\"observation\" r WHERE ((fhirabend.fhir_quantity_hi(jsonb_path_query_array(r.j, '$.component.valueQuantity')) > lower(fhirabend.fhir_number_window($3::text, 'gt')) AND EXISTS (SELECT 1 FROM jsonb_array_elements(jsonb_path_query_array(r.j, '$.component.valueQuantity')) AS e WHERE (fhirabend.fhir_quantity_range(e.value) && fhirabend.fhir_number_window($2::text, 'gt'))))) AND ((r.j->'subject' @? $4::jsonpath))  LIMIT 20)) u LIMIT 20"
                   (page '(("combo-value-quantity" "gt80")
                           ("subject" "Patient/x")))))
        ;; sorted: the OR, and one scan
        (is (equal "SELECT j::text, id::text FROM r4.\"observation\" r WHERE (((fhirabend.fhir_quantity_range(r.j->'valueQuantity') && fhirabend.fhir_number_window($1::text, 'gt')) OR (fhirabend.fhir_quantity_hi(jsonb_path_query_array(r.j, '$.component.valueQuantity')) > lower(fhirabend.fhir_number_window($3::text, 'gt')) AND EXISTS (SELECT 1 FROM jsonb_array_elements(jsonb_path_query_array(r.j, '$.component.valueQuantity')) AS e WHERE (fhirabend.fhir_quantity_range(e.value) && fhirabend.fhir_number_window($2::text, 'gt')))))) ORDER BY COALESCE(jsonb_path_query_first(r.j, '$.effective'::jsonpath), jsonb_path_query_first(r.j, '$.effectiveDateTime'::jsonpath)) ASC NULLS LAST, r.id LIMIT 20"
                   (page '(("combo-value-quantity" "gt80"))
                         :order (fhirabend::%order-by "Observation"
                                                      '("date") nil))))
        ;; _total=accurate counts over the OR, page or no page
        (is (equal "WHERE (((fhirabend.fhir_quantity_range(r.j->'valueQuantity') && fhirabend.fhir_number_window($1::text, 'gt')) OR (fhirabend.fhir_quantity_hi(jsonb_path_query_array(r.j, '$.component.valueQuantity')) > lower(fhirabend.fhir_number_window($3::text, 'gt')) AND EXISTS (SELECT 1 FROM jsonb_array_elements(jsonb_path_query_array(r.j, '$.component.valueQuantity')) AS e WHERE (fhirabend.fhir_quantity_range(e.value) && fhirabend.fhir_number_window($2::text, 'gt'))))))"
                   (nth-value 1 (page '(("combo-value-quantity" "gt80"))))))
        ;; a page of no rows has no arm to stop early
        (is (null (nth-value
                   0 (let* ((qb (fhirabend::make-%query-builder))
                            (clauses
                              (list (fhirabend::%compile-simple-clause
                                     qb "r.j" "Observation"
                                     "combo-value-quantity" nil "gt80"))))
                       (fhirabend::%arm-wheres qb clauses "" 0))))))))

(deftest test-end-to-end-union-of-arms ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (let ((fam (format nil "Uni~d" (get-universal-time))))
        (ensure-server)
        (labels ((patient ()
                   (multiple-value-bind (status body)
                       (curl-rest "POST" "/fhir/Patient"
                                  (format nil "{\"resourceType\":\"Patient\",~
                                               \"name\":[{\"family\":\"~a\"}]}"
                                          fam))
                     (is (= 201 status))
                     (fetch-json-string "id" body)))
                 (obs (pid root component)
                   (multiple-value-bind (status body)
                       (curl-rest "POST" "/fhir/Observation"
                                  (format nil "{\"resourceType\":\"Observation\",~
                                               \"status\":\"final\",~
                                               \"code\":{\"coding\":[{\"code\":\"~a\"}]},~
                                               \"subject\":{\"reference\":\"Patient/~a\"}~
                                               ~@[,\"valueQuantity\":{\"value\":~d,\"unit\":\"mg\"}~]~
                                               ~@[,\"component\":[{\"code\":{\"coding\":~
                                                 [{\"code\":\"cmp\"}]},~
                                                 \"valueQuantity\":{\"value\":~d,\"unit\":\"mg\"}}]~]}"
                                          fam pid root component))
                     (is (= 201 status))
                     (fetch-json-string "id" body)))
                 (found (pid count)
                   (multiple-value-bind (status body)
                       (curl-rest "GET"
                                  (format nil "/fhir/Observation?~
                                               subject=Patient/~a&~
                                               combo-value-quantity=eq4242&~
                                               _count=~d"
                                          pid count))
                     (is (= 200 status))
                     body)))
          ;; both arms return the same row, and the page holds it once
          (let* ((pid (patient))
                 (id (obs pid 4242 4242))
                 (body (found pid 20)))
            (is (search id body))
            (is (= 1 (count-substring "fullUrl" body))
                "a row both arms return appears once"))
          ;; one arm short of the page, the other filling it
          (let* ((pid (patient))
                 (root (loop repeat 2 collect (obs pid 4242 nil)))
                 (comp (loop repeat 8 collect (obs pid nil 4242)))
                 (other (loop repeat 3 collect (obs pid 7 nil)))
                 (body (found pid 5)))
            (is (= 5 (count-substring "fullUrl" body))
                "the arm that has rows fills the page")
            (dolist (id other)
              (is (null (search id body))
                  "a row that does not match is not on the page"))
            (is (= 5 (count-if (lambda (id) (search id body))
                               (append root comp)))
                "every row on the page matches"))))))

(deftest test-registry-path-types ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (progn
        (ensure-server)
        (fhirabend::with-tenant ((fhirabend::%effective-tenant))
          (flet ((types (rtype path)
                   (gethash (cons rtype path)
                            fhirabend::*search-path-types*))
                 (model-types (path)
                   (schematicl-fhirpath:element-types-at-path
                    (fhirabend::%tenant-model) path)))
            (is (equal '("CodeableConcept") (types "Observation" "code")))
            (is (equal '("CodeableConcept") (types "Observation" "category")))
            (is (equal '("CodeableConcept")
                       (types "Observation" "component.code")))
            (is (equal '("Coding") (types "Encounter" "class")))
            (is (equal '("Identifier") (types "Patient" "identifier")))
            (is (equal '("ContactPoint") (types "Patient" "telecom")))
            (is (equal '("code") (types "Encounter" "status")))
            (is (equal '("code") (types "Patient" "gender")))
            (is (equal '("Reference") (types "Observation" "subject")))
            (is (equal '("uri") (types "ValueSet" "url")))
            ;; a choice element keeps every type its path allows
            (is (equal '("boolean" "dateTime")
                       (model-types "Patient.deceased[x]")))
            (is (member "CodeableConcept" (model-types "Observation.value[x]")
                        :test #'equal))
            (is (equal '("CodeableConcept" "Quantity" "Range" "Reference"
                         "boolean")
                       (types "Group" "characteristic.value")))
            ;; and the kinds the compiler writes shapes for follow
            (is (equal '(:concept) (fhirabend::%token-kinds
                                    '("CodeableConcept"))))
            (is (equal '(:value) (fhirabend::%token-kinds '("Identifier"))))
            (is (equal '(:boolean :primitive)
                       (fhirabend::%token-kinds '("boolean" "dateTime"))))
            ;; unresolved, and a type with no shape of its own
            (is (equal fhirabend::+token-shape-kinds+
                       (fhirabend::%token-kinds nil)))
            (is (equal fhirabend::+token-shape-kinds+
                       (fhirabend::%token-kinds
                        (types "Group" "characteristic.value")))))))))

(deftest test-token-shape-sql ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (progn
        (ensure-server)
        (fhirabend::with-tenant ((fhirabend::%effective-tenant))
          (flet ((clause (rtype code value)
                   (let* ((qb (fhirabend::make-%query-builder))
                          (sql (fhirabend::%compile-simple-clause
                                qb "r.j" rtype code nil value)))
                     (list sql (reverse (fhirabend::%qb-params qb))))))
            ;; CodeableConcept, in its four spellings
            (is (equal '("((r.j->'code' @? $1::jsonpath))"
                         ("$.coding ? (@.code == \"8867-4\")"))
                       (clause "Observation" "code" "8867-4")))
            (is (equal '("((r.j->'code' @? $1::jsonpath))"
                         ("$.coding ? (@.code == \"8867-4\" && @.system == \"http://loinc.org\")"))
                       (clause "Observation" "code" "http://loinc.org|8867-4")))
            (is (equal '("((r.j->'code' @? $1::jsonpath))"
                         ("$.coding ? (@.system == \"http://loinc.org\")"))
                       (clause "Observation" "code" "http://loinc.org|")))
            (is (equal '("((r.j->'code' @? $1::jsonpath))"
                         ("$.coding ? (@.code == \"8867-4\" && !exists(@.system))"))
                       (clause "Observation" "code" "|8867-4")))
            ;; Coding, Identifier, ContactPoint, a primitive, a boolean
            (is (equal '("((r.j->'class' @? $1::jsonpath))"
                         ("$ ? (@.code == \"AMB\")"))
                       (clause "Encounter" "class" "AMB")))
            (is (equal '("((r.j->'identifier' @? $1::jsonpath))"
                         ("$ ? (@.value == \"12345\" && @.system == \"urn:oid:1.2.3\")"))
                       (clause "Patient" "identifier" "urn:oid:1.2.3|12345")))
            (is (equal '("((r.j->'telecom' @? $1::jsonpath))"
                         ("$ ? (@.value == \"555-1234\")"))
                       (clause "Patient" "telecom" "555-1234")))
            (is (equal '("((r.j->'status' @? $1::jsonpath))"
                         ("$ ? (@ == \"finished\")"))
                       (clause "Encounter" "status" "finished")))
            (is (equal '("((r.j->'active' @? $1::jsonpath))"
                         ("$ ? (@ == true)"))
                       (clause "Patient" "active" "true")))
            ;; the token half of a composite, at the root and under
            ;; the repeating element
            (is (search "(r.j->'code' @? $1::jsonpath)"
                        (first (clause "Observation" "code-value-quantity"
                                       "8867-4$lt60"))))
            (is (equal "$.coding ? (@.code == \"8867-4\")"
                       (first (second (clause "Observation"
                                              "code-value-quantity"
                                              "8867-4$lt60")))))
            (is (equal '("$.coding ? (@.code == \"8462-4\")"
                         "$.code.coding ? (@.code == \"8462-4\")")
                       (subseq (second (clause
                                        "Observation"
                                        "component-code-value-quantity"
                                        "8462-4$lt60"))
                               0 2)))
            ;; a system on an element that cannot carry one
            (is (equal '("(FALSE)" ())
                       (clause "Encounter" "status"
                               "http://hl7.org/fhir/encounter-status|finished")))
            ;; no types: every shape, as before the phase
            (let ((qb (fhirabend::make-%query-builder)))
              (is (equal "(r.j->'code' @? $5::jsonpath OR r.j->'code' @? $4::jsonpath OR r.j->'code' @? $3::jsonpath OR r.j->'code' @? $2::jsonpath OR r.j->'code' @? $1::jsonpath)"
                         (fhirabend::%compile-token qb "r.j" '("code") nil
                                                    "true")))
              (is (equal '("$.coding ? (@.code == \"true\")"
                           "$ ? (@.code == \"true\")"
                           "$ ? (@.value == \"true\")"
                           "$ ? (@ == \"true\")"
                           "$ ? (@ == true)")
                         (reverse (fhirabend::%qb-params qb))))))))))

(deftest test-end-to-end-token-element-types ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (let* ((stamp (format nil "~d" (get-universal-time)))
             (value (format nil "mrn-~a" stamp))
             (system "http://example.org/mrn")
             (class-system
               "http://terminology.hl7.org/CodeSystem/v3-ActCode"))
        (ensure-server)
        (multiple-value-bind (status body)
            (curl-rest "POST" "/fhir/Patient"
                       (format nil "{\"resourceType\":\"Patient\",~
                                    \"identifier\":[{\"system\":\"~a\",~
                                                    \"value\":\"~a\"}]}"
                               system value))
          (is (= 201 status))
          (let ((pid (fetch-json-string "id" body)))
            (is (= 201 (curl-rest
                        "POST" "/fhir/Encounter"
                        (format nil "{\"resourceType\":\"Encounter\",~
                                     \"status\":\"finished\",~
                                     \"class\":{\"system\":\"~a\",~
                                               \"code\":\"AMB\"},~
                                     \"subject\":{\"reference\":\"Patient/~a\"}}"
                                class-system pid))))
            (flet ((total (path &rest args)
                     (multiple-value-bind (status body)
                         (curl-rest "GET" (apply #'format nil path args))
                       (is (= 200 status))
                       (fetch-total body))))
              ;; Identifier: the value alone, and with its system
              (is (= 1 (total "/fhir/Patient?identifier=~a" value)))
              (is (= 1 (total "/fhir/Patient?identifier=~a|~a"
                              system value)))
              (is (= 0 (total "/fhir/Patient?identifier=http://example.org/other|~a"
                              value)))
              ;; Coding: the code alone, and with its system
              (is (= 1 (total "/fhir/Encounter?subject=Patient/~a&class=AMB"
                              pid)))
              (is (= 1 (total "/fhir/Encounter?subject=Patient/~a&class=~a|AMB"
                              pid class-system)))
              (is (= 0 (total "/fhir/Encounter?subject=Patient/~a&~
                               class=http://example.org/other|AMB"
                              pid)))
              ;; the primitive beside them
              (is (= 1 (total "/fhir/Encounter?subject=Patient/~a&~
                               status=finished"
                              pid)))
              (is (= 0 (total "/fhir/Encounter?subject=Patient/~a&~
                               status=planned"
                              pid)))))))))

(deftest test-end-to-end-tag-search ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (let ((code (format nil "tag-~d" (get-universal-time)))
            (system "http://example.org/tags"))
        (ensure-server)
        (is (= 201 (curl-rest
                    "POST" "/fhir/Patient"
                    (format nil "{\"resourceType\":\"Patient\",~
                                 \"meta\":{\"tag\":[{\"system\":\"~a\",~
                                                    \"code\":\"~a\"}]}}"
                            system code))))
        (flet ((total (path &rest args)
                 (multiple-value-bind (status body)
                     (curl-rest "GET" (apply #'format nil path args))
                   (is (= 200 status))
                   (fetch-total body))))
          (is (= 1 (total "/fhir/Patient?_tag=~a" code)))
          (is (= 1 (total "/fhir/Patient?_tag=~a|~a" system code)))
          (is (= 0 (total "/fhir/Patient?_tag=http://example.org/other|~a"
                          code)))
          (is (= 0 (total "/fhir/Observation?_tag=~a" code))))
        ;; an underscore parameter outside the registry is still refused
        (is (= 400 (curl-rest "GET" "/fhir/Patient?_nosuch=x")))
        (multiple-value-bind (status body) (curl-rest "GET" "/fhir/metadata")
          (is (= 200 status))
          (is (search "{\"name\":\"_tag\",\"type\":\"token\"}" body))))))
(deftest test-end-to-end-uri-search ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED — PostgreSQL not reachable")
      (let* ((stamp (get-universal-time))
             (cs-url (format nil "http://example.test/fhir/CodeSystem/u~d"
                             stamp))
             (vs-url (format nil "http://example.test/fhir/ValueSet/u~d"
                             stamp)))
        (ensure-server)
        (is (= 201 (curl-rest "POST" "/fhir/CodeSystem"
                              (format nil "{\"resourceType\":\"CodeSystem\",\"url\":\"~a\",\"version\":\"1.0.0\",\"status\":\"active\",\"content\":\"complete\"}" cs-url))))
        (is (= 201 (curl-rest "POST" "/fhir/ValueSet"
                              (format nil "{\"resourceType\":\"ValueSet\",\"url\":\"~a\",\"version\":\"1.0.0\",\"status\":\"active\"}" vs-url))))
        (flet ((total (path)
                 (multiple-value-bind (status body) (curl-rest "GET" path)
                   (is (= 200 status))
                   (fetch-total body))))
          ;; hit, both types
          (is (= 1 (total (format nil "/fhir/CodeSystem?url=~a" cs-url))))
          (is (= 1 (total (format nil "/fhir/ValueSet?url=~a&_count=10"
                                  vs-url))))
          ;; miss: a url nobody carries
          (is (= 0 (total (format nil "/fhir/CodeSystem?url=~a-nope" cs-url))))
          ;; exact, not prefix: the stored url is longer than this
          (is (= 0 (total (format nil "/fhir/CodeSystem?url=~a"
                                  (subseq cs-url 0 (- (length cs-url) 2))))))
          ;; case-sensitive, unlike string search
          (is (= 0 (total (format nil "/fhir/CodeSystem?url=~a"
                                  (string-upcase cs-url)))))
          ;; url + version (version is a token parameter of its own)
          (is (= 1 (total (format nil "/fhir/CodeSystem?url=~a&version=1.0.0"
                                  cs-url))))
          (is (= 0 (total (format nil "/fhir/CodeSystem?url=~a&version=9.9.9"
                                  cs-url))))
          ;; the version is not folded into the url value:
          ;; url=<canonical>|1.0.0 matches nothing
          (is (= 0 (total (format nil "/fhir/CodeSystem?url=~a%7C1.0.0"
                                  cs-url))))
          ;; comma is still the OR separator, one hit either way
          (is (= 1 (total (format nil "/fhir/CodeSystem?url=~a,~a-nope"
                                  cs-url cs-url))))
          ;; :below / :above are not implemented; an unsupported modifier is
          ;; a 400
          (is (= 400 (curl-rest "GET" (format nil "/fhir/CodeSystem?url:below=~a"
                                              cs-url))))))))

(deftest test-end-to-end-string-search-quoting ()
  ;; a string search value with an apostrophe must match, not error
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED — PostgreSQL not reachable")
      (let ((fam (format nil "O'Q~d" (get-universal-time))))
        (ensure-server)
        (post-string (format nil "{\"resourceType\":\"Patient\",\"name\":[{\"family\":\"~a\"}]}" fam))
        (multiple-value-bind (status body)
            (curl-rest "GET" (format nil "/fhir/Patient?family=~a"
                                     (uiop:run-program
                                      (list "python3" "-c"
                                            (format nil "import urllib.parse;print(urllib.parse.quote(~s),end='')" fam))
                                      :output '(:string :stripped t))))
          (is (= 200 status))
          (is (<= 1 (fetch-total body))))
        ;; injection attempt is inert: table still there, request 200
        (multiple-value-bind (status body)
            (curl-rest "GET" "/fhir/Patient?family=x%27%3B%20DROP%20TABLE%20r4.patient%3B--")
          (declare (ignore body))
          (is (= 200 status)))
        (is (postmodern:with-connection fhirabend:*db-spec*
              (postmodern:query "SELECT to_regclass('r4.patient') IS NOT NULL"
                                :single))))))

(deftest test-end-to-end-string-trigram ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED — PostgreSQL not reachable")
      (let ((fam (format nil "Trg~d" (get-universal-time))))
        (ensure-server)
        (post-string (format nil "{\"resourceType\":\"Patient\",\"name\":[{\"family\":\"~a\",\"given\":[\"Winston\"]}]}" fam))
        ;; prefix (default): matches start of any name value
        (multiple-value-bind (status body)
            (curl-rest "GET" (format nil "/fhir/Patient?name=~a" fam))
          (is (= 200 status))
          (is (= 1 (fetch-total body))))
        ;; given is a value under name.** too — prefix hits it
        (multiple-value-bind (status body)
            (curl-rest "GET" (format nil "/fhir/Patient?name=Winsto&family=~a" fam))
          (is (= 200 status))
          (is (= 1 (fetch-total body))))
        ;; :contains substring
        (multiple-value-bind (status body)
            (curl-rest "GET" (format nil "/fhir/Patient?name:contains=insto&family=~a" fam))
          (is (= 200 status))
          (is (= 1 (fetch-total body))))
        ;; a prefix that is not at a value boundary must not match
        (multiple-value-bind (status body)
            (curl-rest "GET" (format nil "/fhir/Patient?name=insto&family=~a" fam))
          (is (= 200 status))
          (is (= 0 (fetch-total body))))
        ;; apostrophe on the single-seg path: bound param, inert
        (is (= 200 (curl-rest "GET" "/fhir/Patient?name=O%27Brien")))
        (is (= 200 (curl-rest "GET" "/fhir/Patient?name=x%27%3B%20DROP%20TABLE%20r4.patient%3B--")))
        (is (postmodern:with-connection fhirabend:*db-spec*
              (postmodern:query "SELECT to_regclass('r4.patient') IS NOT NULL" :single))))))
(deftest test-end-to-end-auto-index ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED — PostgreSQL not reachable")
      ;; the _content candidate is the tsvector GIN
      (let ((idx "observation_content_tsv")
            (saved-t fhirabend::*auto-index-threshold*)
            (saved-r fhirabend::*auto-index-min-rows*))
        (ensure-server)
        ;; setf (not let): search worker threads do not inherit a dynamic
        ;; binding
        (setf fhirabend::*auto-index-threshold* 5
              fhirabend::*auto-index-min-rows* 1000)
        (unwind-protect
             (progn
               ;; clean slate for this candidate
               (postmodern:with-connection fhirabend:*db-spec*
                 (postmodern:query
                  (format nil "DROP INDEX IF EXISTS r4.~a" idx)))
               (sb-thread:with-mutex (fhirabend::*index-lock*)
                 (remhash idx fhirabend::*index-usage*)
                 (remhash idx fhirabend::*index-inflight*))
               ;; the min-rows gate reads planner stats: seed past the bar and
               ;; ANALYZE
               (postmodern:with-connection fhirabend:*db-spec*
                 (postmodern:query
                  "INSERT INTO r4.observation (id, j)
                   SELECT gen_random_uuid(),
                          '{\"resourceType\":\"Observation\",\"status\":\"final\",\"code\":{\"text\":\"autoindex-seed\"}}'::jsonb
                   FROM generate_series(1, 1200)")
                 (postmodern:query "ANALYZE r4.observation"))
               (dotimes (i 8)
                 (curl-rest "GET" "/fhir/Observation?_content=blood&_count=1"))
               ;; the CONCURRENTLY build runs off-thread; the audit endpoint
               ;; records the index only after the build completes
               (let ((created
                       (loop repeat 60
                             for body = (nth-value 1 (curl-rest "GET" "/fhir/$auto-index-status"))
                             when (search idx body) return t
                             do (sleep 0.5))))
                 (is created "auto-index did not build the content FTS index")
                 ;; and the index really exists in PG
                 (is (postmodern:with-connection fhirabend:*db-spec*
                       (postmodern:query
                        "SELECT 1 FROM pg_indexes WHERE schemaname='r4' AND indexname=$1"
                        idx :single)))))
          (setf fhirabend::*auto-index-threshold* saved-t
                fhirabend::*auto-index-min-rows* saved-r)
          (postmodern:with-connection fhirabend:*db-spec*
            (postmodern:query
             "DELETE FROM r4.observation
              WHERE j->'code'->>'text' = 'autoindex-seed'")
            (postmodern:query "ANALYZE r4.observation"))))))

(deftest test-component-index-candidates ()
  (let ((types (make-hash-table :test #'equal)))
    (setf (gethash "Observation" types) "observation")
    (let ((fhirabend::*resource-types* types)
          (fhirabend::*schema* "r4"))
      (flet ((ddl (ptype path)
               (let ((c (fhirabend::%index-candidate "Observation" ptype
                                                     path)))
                 (and c (fhirabend::index-candidate-ddl c)))))
        ;; component-code-value-quantity and combo-code-value-quantity
        ;; ask their token half of Observation.component.code
        (is (equal "CREATE INDEX CONCURRENTLY IF NOT EXISTS observation_component_gin ON r4.\"observation\" USING gin ((j->'component') jsonb_path_ops)"
                   (ddl :token "component.code")))
        ;; component-value-quantity, and the component half of
        ;; combo-value-quantity and of both code composites
        (is (equal "CREATE INDEX CONCURRENTLY IF NOT EXISTS observation_componentvaluequantity_qkeys ON r4.\"observation\" USING gin (fhirabend.fhir_quantity_keys(jsonb_path_query_array(j, '$.component.valueQuantity')))"
                   (ddl :quantity "component.valueQuantity")))
        (is (null (search "qspan" (ddl :quantity "component.valueQuantity"))))
        (is (null (search "qbuckets"
                          (ddl :quantity "component.valueQuantity"))))
        ;; the two B-trees over the bounds of the same element list, read by
        ;; the one-sided prefixes; with the ladder, three candidates
        (flet ((bounds (path)
                 (mapcar #'fhirabend::index-candidate-ddl
                         (fhirabend::%quantity-bound-candidates
                          "Observation" path))))
          (is (equal '("CREATE INDEX CONCURRENTLY IF NOT EXISTS observation_componentvaluequantity_qlo ON r4.\"observation\" USING btree (fhirabend.fhir_quantity_lo(jsonb_path_query_array(j, '$.component.valueQuantity')))"
                       "CREATE INDEX CONCURRENTLY IF NOT EXISTS observation_componentvaluequantity_qhi ON r4.\"observation\" USING btree (fhirabend.fhir_quantity_hi(jsonb_path_query_array(j, '$.component.valueQuantity')))")
                     (bounds "component.valueQuantity")))
          ;; the resource root keeps the GiST index alone
          (is (null (bounds "valueQuantity"))))
        ;; the composite's own index, a multicolumn GIN over the token
        ;; head and the ladder keys of the quantity component
        (flet ((cddl (code token quantity)
                 (let ((c (fhirabend::%composite-index-candidate
                           "Observation" code token quantity)))
                   (and c (fhirabend::index-candidate-ddl c)))))
          (is (equal "CREATE INDEX CONCURRENTLY IF NOT EXISTS observation_codevaluequantity_qcomposite ON r4.\"observation\" USING gin ((j->'code') jsonb_path_ops, fhirabend.fhir_quantity_keys(j->'valueQuantity'))"
                     (cddl "code-value-quantity" "code" "valueQuantity")))
          (is (equal "CREATE INDEX CONCURRENTLY IF NOT EXISTS observation_componentcodevaluequantity_qcomposite ON r4.\"observation\" USING gin ((j->'component') jsonb_path_ops, fhirabend.fhir_quantity_keys(jsonb_path_query_array(j, '$.component.valueQuantity')))"
                     (cddl "component-code-value-quantity" "component.code"
                           "component.valueQuantity"))))
        ;; the resource-rooted halves are the indexes left from before
        (is (equal "CREATE INDEX CONCURRENTLY IF NOT EXISTS observation_code_gin ON r4.\"observation\" USING gin ((j->'code') jsonb_path_ops)"
                   (ddl :token "code")))
        (is (equal "CREATE INDEX CONCURRENTLY IF NOT EXISTS observation_valuequantity_qrange ON r4.\"observation\" USING gist (fhirabend.fhir_quantity_range(j->'valueQuantity'))"
                   (ddl :quantity "valueQuantity")))
        ;; a deep path of a type with no operator form still gets none
        (is (null (ddl :string "component.code")))))))

(deftest test-quantity-key-cover ()
  (flet ((cover (value)
           (sort (copy-list (fhirabend::%quantity-cover value)) #'<)))
    ;; the two unit blocks a one-unit window spans
    (is (equal '(6 792 800) (cover "eq100")))
    ;; below zero, then the tens 0..5
    (is (equal '(1 4 6 9 17 25 33 41) (cover "lt60")))
    ;; the tens 14..19, the hundreds 2..9, the thousands 1..9, and
    ;; everything from ten thousand up
    (is (equal '(5 6 11 18 19 26 27 34 35 42 43 50 51 58 59 66 67 74 75
                 113 121 129 137 145 153)
               (cover "gt140")))
    ;; the unit block of 29 for the window's own foot, then whole tens
    (is (equal '(5 6 10 11 18 19 25 26 27 33 34 35 41 42 43 49 50 51
                 57 58 59 65 66 67 73 74 75 232)
               (cover "ge30")))
    (is (equal '(0 4 6 8 16 24 32 40) (cover "le5")))
    ;; a window in the negatives: the unit blocks -5..-1 and the
    ;; thousands 0..9 above them
    (is (equal '(-40 -32 -24 -16 -8 3 5 6 11 19 27 35 43 51 59 67 75)
               (cover "gt-5")))
    ;; ne has no stretch, and a stretch wider than the cap is not asked
    (is (null (cover "ne100")))
    (is (null (cover "lt99999")))
    ;; an exponent is not a spelling the reader recognises
    (is (null (cover "gt1e2")))))

(deftest test-quantity-key-cover-necessary ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (dolist (sweep '("SELECT x FROM generate_series(0::numeric, 12000::numeric, 7::numeric) AS x"
                       "SELECT x FROM generate_series(-500::numeric, -1::numeric, 3::numeric) AS x"
                       "SELECT x FROM generate_series(0::numeric, 1200::numeric, 0.5::numeric) AS x"))
        (dolist (value '("100" "eq100" "lt60" "gt140" "ge30" "le5" "gt-5"
                         "eq99.4" "le1000" "gt10000" "lt0" "eq0" "ge12000"))
          (multiple-value-bind (prefix number) (fhirabend::%value-prefix value)
            (let* ((keys (fhirabend::%quantity-cover value))
                   (walk (fhirabend::%interval-fragment
                          "fhirabend.fhir_quantity_range(s.q)" prefix
                          "fhirabend.fhir_number_window"
                          (format nil "'~a'" number)))
                   (lost (postmodern:with-connection fhirabend:*db-spec*
                           (postmodern:query
                            (format nil
                                    "SELECT count(*) FROM (SELECT jsonb_build_object('value', x) AS q ~
                                     FROM (~a) g) s WHERE ~a AND NOT (fhirabend.fhir_quantity_keys(s.q) ~
                                     && '{~{~d~^,~}}'::bigint[])"
                                    sweep walk (sort (copy-list keys) #'<))
                            :single))))
              (is (eql 0 lost) "~a over ~a" value sweep)))))))

(deftest test-reference-index-candidates ()
  (let ((types (make-hash-table :test #'equal)))
    (setf (gethash "Observation" types) "observation")
    (setf (gethash "Encounter" types) "encounter")
    (let ((fhirabend::*resource-types* types)
          (fhirabend::*schema* "r4"))
      (flet ((ddl (rtype path)
               (let ((c (fhirabend::%index-candidate rtype :reference
                                                     path)))
                 (and c (fhirabend::index-candidate-ddl c)))))
        ;; Observation.subject, a 0..1 reference
        (is (equal "CREATE INDEX CONCURRENTLY IF NOT EXISTS observation_subject_gin ON r4.\"observation\" USING gin ((j->'subject') jsonb_path_ops)"
                   (ddl "Observation" "subject")))
        ;; Observation.performer, a 0..* reference
        (is (equal "CREATE INDEX CONCURRENTLY IF NOT EXISTS observation_performer_gin ON r4.\"observation\" USING gin ((j->'performer') jsonb_path_ops)"
                   (ddl "Observation" "performer")))
        ;; Encounter.participant.individual, a reference under a
        ;; repeating element: the head is what is indexed
        (is (equal "CREATE INDEX CONCURRENTLY IF NOT EXISTS encounter_participant_gin ON r4.\"encounter\" USING gin ((j->'participant') jsonb_path_ops)"
                   (ddl "Encounter" "participant.individual")))))))

(deftest test-end-to-end-reference-repeating ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (let ((fam (format nil "Rep~d" (get-universal-time))))
        (ensure-server)
        (multiple-value-bind (status body)
            (curl-rest "POST" "/fhir/Patient"
                       (format nil "{\"resourceType\":\"Patient\",~
                                    \"name\":[{\"family\":\"~a\"}]}" fam))
          (is (= 201 status))
          (let* ((pid (fetch-json-string "id" body))
                 ;; the three Practitioners must exist; the third is referenced by
                 ;; nothing
                 (prs (loop repeat 3
                            collect (multiple-value-bind (s b)
                                        (curl-rest
                                         "POST" "/fhir/Practitioner"
                                         "{\"resourceType\":\"Practitioner\"}")
                                      (is (= 201 s))
                                      (fetch-json-string "id" b))))
                 (pr-a (first prs))
                 (pr-b (second prs))
                 (pr-c (third prs)))
            ;; one Observation whose performer is a two-element array
            (is (= 201 (curl-rest
                        "POST" "/fhir/Observation"
                        (format nil "{\"resourceType\":\"Observation\",~
                                     \"status\":\"final\",~
                                     \"code\":{\"text\":\"rep\"},~
                                     \"subject\":{\"reference\":\"Patient/~a\"},~
                                     \"performer\":[{\"reference\":\"Practitioner/~a\"},~
                                                    {\"reference\":\"Practitioner/~a\"}]}"
                                pid pr-a pr-b))))
            ;; one Encounter whose participant is a repeating element
            ;; carrying the reference one level down
            (is (= 201 (curl-rest
                        "POST" "/fhir/Encounter"
                        (format nil "{\"resourceType\":\"Encounter\",~
                                     \"status\":\"finished\",~
                                     \"class\":{\"code\":\"AMB\"},~
                                     \"subject\":{\"reference\":\"Patient/~a\"},~
                                     \"participant\":[{\"individual\":~
                                                       {\"reference\":\"Practitioner/~a\"}}]}"
                                pid pr-a))))
            (loop for (rtype param value expected)
                    in (list
                        ;; both members of the array are found
                        (list "Observation" "performer"
                              (format nil "Practitioner/~a" pr-a) 1)
                        (list "Observation" "performer"
                              (format nil "Practitioner/~a" pr-b) 1)
                        (list "Observation" "performer"
                              (format nil "Practitioner/~a" pr-c) 0)
                        ;; a comma list is the disjunction of them
                        (list "Observation" "performer"
                              (format nil "Practitioner/~a,Practitioner/~a"
                                      pr-c pr-a) 1)
                        ;; the 0..1 reference is unchanged
                        (list "Observation" "subject"
                              (format nil "Patient/~a" pid) 1)
                        ;; a reference under a repeating element
                        (list "Encounter" "participant"
                              (format nil "Practitioner/~a" pr-a) 1)
                        (list "Encounter" "participant"
                              (format nil "Practitioner/~a" pr-c) 0)
                        (list "Encounter" "subject"
                              (format nil "Patient/~a" pid) 1))
                  do (is (eql expected
                              (search-total
                               (format nil "/fhir/~a?subject=Patient/~a&~a=~a"
                                       rtype pid param (url-encode value))))
                         "~a?~a=~a" rtype param value)))))))
