;;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:fhirabend/test)

(in-suite fhirabend-tests)

(defparameter *test-port* 18888)

(defvar *server-thread* nil)

(defun db-available-p ()
  (handler-case
      (postmodern:with-connection fhirabend:*db-spec*
        (postmodern:query "SELECT 1" :single)
        t)
    (error () nil)))

(defun ensure-server ()
  (unless *server-thread*
    (setf *server-thread* (fhirabend:start :port *test-port*))
    (sleep 0.2))
  *server-thread*)

(defun curl-post (body-file)
  (let ((out (with-output-to-string (s)
               (uiop:run-program
                (list "curl" "-s" "-w" "\\n%{http_code}"
                      "-X" "POST" "--data-binary"
                      (format nil "@~a" (namestring body-file))
                      (format nil "http://127.0.0.1:~d/fhir" *test-port*))
                :output s))))
    (let ((nl (position #\Newline out :from-end t)))
      (values (parse-integer out :start (1+ nl))
              (subseq out 0 nl)))))

(defun post-string (text)
  (uiop:with-temporary-file (:pathname p :stream s :direction :output)
    (write-string text s)
    (close s)
    (curl-post p)))

(defun count-substring (needle haystack)
  (loop with n = 0 with start = 0
        for pos = (search needle haystack :start2 start)
        while pos
        do (incf n) (setf start (1+ pos))
        finally (return n)))

(defun fetch-json-string (key response-body)
  (let* ((marker (format nil "\"~a\":\"" key))
         (start (search marker response-body)))
    (when start
      (let ((vstart (+ start (length marker))))
        (subseq response-body vstart
                (position #\" response-body :start vstart))))))

(defun response-locations (response-body)
  (loop with results = '() with start = 0
        for pos = (search "\"location\":\"" response-body :start2 start)
        while pos
        do (let* ((vstart (+ pos (length "\"location\":\"")))
                  (vend (position #\" response-body :start vstart)))
             (push (subseq response-body vstart vend) results)
             (setf start vend))
        finally (return (nreverse results))))

(defun location-row-exists-p (location)
  (let* ((slash (position #\/ location))
         (rtype (subseq location 0 slash))
         (id (subseq location (1+ slash))))
    (postmodern:with-connection fhirabend:*db-spec*
      (postmodern:query
       (format nil "SELECT count(*) FROM r4.\"~a\" WHERE id = $1"
               (string-downcase rtype))
       id :single))))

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
              ;; stored value = jsonb_in of the doc with the server id, plus the
              ;; overlay meta stamp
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
  ;; reference rewritten to the server-assigned Patient id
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
            ;; the observation's subject now references the minted Patient id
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
         ;; 200 OK + transaction-response bundle, one 201 entry per input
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
          (is (search "resourceType" body)))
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

(defun create-patient (&optional (family "Roe"))
  (multiple-value-bind (status body)
      (post-string (format nil "{\"resourceType\":\"Patient\",\"name\":[{\"family\":\"~a\"}]}"
                           family))
    (assert (= 201 status))
    (fetch-json-string "id" body)))

(defun put-bundle (rtype id resource-json &optional if-match)
  (post-string
   (format nil
           "{\"resourceType\":\"Bundle\",\"type\":\"transaction\",\"entry\":[
              {\"resource\":~a,
               \"request\":{\"method\":\"PUT\",\"url\":\"~a/~a\"~@[,\"ifMatch\":\"W/\\\"~d\\\"\"~]}}]}"
           resource-json rtype id if-match)))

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
            (is (= 400 status))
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

(defun curl-rest (method path &optional body headers)
  (let ((out (with-output-to-string (s)
               (uiop:run-program
                (append (list "curl" "-s" "-D" "-" "-X" method)
                        (loop for h in headers append (list "-H" h))
                        (when body (list "--data-binary" body))
                        (list (format nil "http://127.0.0.1:~d~a"
                                      *test-port* path)))
                :output s))))
    ;; headers block ends at the blank line
    (let* ((sep (search (format nil "~c~c~c~c" #\Return #\Newline
                                #\Return #\Newline)
                        out))
           (headers (subseq out 0 sep))
           (body (subseq out (+ sep 4)))
           (status (parse-integer headers
                                  :start (1+ (position #\Space headers))
                                  :junk-allowed t)))
      (values status body headers))))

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
              (declare (ignore body))
              (is (= 200 status))
              (is (search "W/\"2\"" headers)))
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

(defun fetch-total (body)
  (let ((pos (search "\"total\":" body)))
    (parse-integer body :start (+ pos 8) :junk-allowed t)))

(defun url-encode (string)
  (with-output-to-string (s)
    (loop for ch across string
          do (if (or (alphanumericp ch) (find ch "-_.~"))
                 (write-char ch s)
                 (format s "%~2,'0X" (char-code ch))))))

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

(deftest test-end-to-end-export ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED — PostgreSQL not reachable")
      (progn
        (ensure-server)
        (create-patient "Exportfam")
        (multiple-value-bind (status body headers)
            (curl-rest "GET" "/fhir/$export?_type=Patient")
          (declare (ignore body))
          (is (= 202 status))
          (let* ((marker "Content-Location: ")
                 (start (+ (search marker headers) (length marker)))
                 (url (subseq headers start
                              (position #\Return headers :start start)))
                 (path (subseq url (search "/fhir" url))))
            ;; poll until complete (bounded)
            (loop repeat 50
                  do (multiple-value-bind (status body) (curl-rest "GET" path)
                       (when (= 200 status)
                         (is (search "\"requiresAccessToken\":false" body))
                         (is (search "\"type\":\"Patient\"" body))
                         ;; download and check NDJSON shape
                         (let* ((furl (fetch-json-string "url" body))
                                (fpath (subseq furl (search "/fhir" furl))))
                           (multiple-value-bind (status ndjson headers)
                               (curl-rest "GET" fpath)
                             (is (= 200 status))
                             (is (search "application/fhir+ndjson" headers))
                             (is (search "\"resourceType\": \"Patient\"" ndjson))
                             ;; every line starts a JSON object
                             (is (char= #\{ (char ndjson 0)))))
                         (return))
                       (is (= 202 status))
                       (sleep 0.2))
                  finally (is nil "export did not complete in time")))
          ;; cancel flow: second job, delete, then 404
          (multiple-value-bind (status body headers)
              (curl-rest "GET" "/fhir/$export?_type=Patient")
            (declare (ignore status body))
            (let* ((marker "Content-Location: ")
                   (start (+ (search marker headers) (length marker)))
                   (url (subseq headers start
                                (position #\Return headers :start start)))
                   (path (subseq url (search "/fhir" url))))
              (is (= 202 (curl-rest "DELETE" path)))
              (is (= 404 (curl-rest "GET" path)))))
          ;; parameter validation
          (is (= 400 (curl-rest "GET" "/fhir/$export?_type=Nope")))
          (is (= 400 (curl-rest "GET" "/fhir/$export?_since=bad'quote")))))))

(defun export-and-fetch (kickoff-path file-type)
  (multiple-value-bind (status body headers)
      (curl-rest "GET" kickoff-path)
    (declare (ignore body))
    (when (= 202 status)
      (let* ((marker "Content-Location: ")
             (start (+ (search marker headers) (length marker)))
             (url (subseq headers start
                          (position #\Return headers :start start)))
             (path (subseq url (search "/fhir" url))))
        (loop repeat 50
              do (multiple-value-bind (status body) (curl-rest "GET" path)
                   (when (= 200 status)
                     (let ((pos (search (format nil "/~a.ndjson" file-type)
                                        body)))
                       (unless pos (return nil))
                       (let* ((ustart (1+ (position #\" body :end pos
                                                    :from-end t)))
                              (uend (position #\" body :start pos))
                              (furl (subseq body ustart uend)))
                         (return (nth-value
                                  1 (curl-rest
                                     "GET" (subseq furl
                                                   (search "/fhir" furl)))))))))
                 (sleep 0.2))))))

(deftest test-end-to-end-export-escaping ()
  ;; a resource whose jsonb text contains backslashes must export
  ;; byte-identical to the database's j::text
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED — PostgreSQL not reachable")
      (progn
        (ensure-server)
        (multiple-value-bind (status body)
            (post-string "{\"resourceType\":\"Patient\",\"name\":[{\"family\":\"Tri\\\"cky\\\\Back\"}]}")
          (is (= 201 status))
          (let* ((id (fetch-json-string "id" body))
                 (db-text (postmodern:with-connection fhirabend:*db-spec*
                            (postmodern:query
                             "SELECT j::text FROM r4.patient WHERE id = $1::uuid"
                             id :single)))
                 (ndjson (export-and-fetch "/fhir/$export?_type=Patient"
                                           "Patient")))
            (is (find #\\ db-text))     ; the fixture really contains escapes
            (is (stringp ndjson))
            (let* ((pos (search id ndjson))
                   (line-start (1+ (or (position #\Newline ndjson
                                                 :end pos :from-end t)
                                       -1)))
                   (line-end (position #\Newline ndjson :start pos))
                   (line (subseq ndjson line-start line-end)))
              (is (string= db-text line)
                  "exported line differs from j::text — COPY escaping leaked in")))))))

(deftest test-end-to-end-terminology ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED — PostgreSQL not reachable")
      (let* ((stamp (get-universal-time))
             (cs-url (format nil "http://example.org/cs~d" stamp))
             (vs-enum-url (format nil "http://example.org/vs-enum~d" stamp))
             (vs-isa-url (format nil "http://example.org/vs-isa~d" stamp)))
        (ensure-server)
        ;; hierarchical CodeSystem: a > (a1, a2); b
        (is (= 201 (curl-rest "POST" "/fhir/CodeSystem"
                              (format nil "{\"resourceType\":\"CodeSystem\",\"url\":\"~a\",\"name\":\"TestCS\",\"status\":\"active\",\"content\":\"complete\",\"concept\":[{\"code\":\"a\",\"display\":\"Alpha\",\"concept\":[{\"code\":\"a1\",\"display\":\"Alpha One\"},{\"code\":\"a2\",\"display\":\"Alpha Two\"}]},{\"code\":\"b\",\"display\":\"Beta\"}]}" cs-url))))
        (is (= 201 (curl-rest "POST" "/fhir/ValueSet"
                              (format nil "{\"resourceType\":\"ValueSet\",\"url\":\"~a\",\"status\":\"active\",\"compose\":{\"include\":[{\"system\":\"~a\",\"concept\":[{\"code\":\"a1\"},{\"code\":\"b\"}]}]}}" vs-enum-url cs-url))))
        (is (= 201 (curl-rest "POST" "/fhir/ValueSet"
                              (format nil "{\"resourceType\":\"ValueSet\",\"url\":\"~a\",\"status\":\"active\",\"compose\":{\"include\":[{\"system\":\"~a\",\"filter\":[{\"property\":\"concept\",\"op\":\"is-a\",\"value\":\"a\"}]}]}}" vs-isa-url cs-url))))
        (is (plusp (fhirabend:load-terminology)))
        ;; $lookup
        (multiple-value-bind (status body)
            (curl-rest "GET" (format nil "/fhir/CodeSystem/$lookup?system=~a&code=a1" cs-url))
          (is (= 200 status))
          (is (search "\"valueString\":\"Alpha One\"" body))
          (is (search "\"valueString\":\"TestCS\"" body)))
        (is (= 404 (curl-rest "GET" (format nil "/fhir/CodeSystem/$lookup?system=~a&code=nope" cs-url))))
        (is (= 400 (curl-rest "GET" "/fhir/CodeSystem/$lookup?code=a1")))
        ;; CodeSystem/$validate-code
        (multiple-value-bind (status body)
            (curl-rest "GET" (format nil "/fhir/CodeSystem/$validate-code?url=~a&code=b" cs-url))
          (is (= 200 status))
          (is (search "\"valueBoolean\":true" body)))
        (multiple-value-bind (status body)
            (curl-rest "GET" (format nil "/fhir/CodeSystem/$validate-code?url=~a&code=zz" cs-url))
          (is (= 200 status))
          (is (search "\"valueBoolean\":false" body)))
        ;; ValueSet/$validate-code against the enumerated set
        (multiple-value-bind (status body)
            (curl-rest "GET" (format nil "/fhir/ValueSet/$validate-code?url=~a&system=~a&code=a1" vs-enum-url cs-url))
          (is (= 200 status))
          (is (search "\"valueBoolean\":true" body)))
        (multiple-value-bind (status body)
            (curl-rest "GET" (format nil "/fhir/ValueSet/$validate-code?url=~a&system=~a&code=a2" vs-enum-url cs-url))
          (is (= 200 status))
          (is (search "\"valueBoolean\":false" body)))
        ;; $expand: enumerated -> exactly a1 and b
        (multiple-value-bind (status body)
            (curl-rest "GET" (format nil "/fhir/ValueSet/$expand?url=~a" vs-enum-url))
          (is (= 200 status))
          (is (search "\"total\":2" body))
          (is (search "\"code\":\"a1\"" body))
          (is (search "\"code\":\"b\"" body))
          (is (null (search "\"code\":\"a2\"" body))))
        ;; $expand: is-a filter -> a, a1, a2 (subsumption intervals)
        (multiple-value-bind (status body)
            (curl-rest "GET" (format nil "/fhir/ValueSet/$expand?url=~a" vs-isa-url))
          (is (= 200 status))
          (is (search "\"total\":3" body))
          (is (search "\"code\":\"a\"" body))
          (is (search "\"code\":\"a2\"" body))
          (is (null (search "\"code\":\"b\"" body))))
        ;; count caps contains, total stays
        (multiple-value-bind (status body)
            (curl-rest "GET" (format nil "/fhir/ValueSet/$expand?url=~a&count=1" vs-isa-url))
          (is (= 200 status))
          (is (search "\"total\":3" body))
          (is (= 1 (count-substring "\"code\":" body))))
        ;; unknown ValueSet
        (is (= 404 (curl-rest "GET" "/fhir/ValueSet/$expand?url=http://example.org/no-such-vs"))))))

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

(defun %body-id (body)
  (let ((pos (search "\"id\":\"" body)))
    (when pos
      (subseq body (+ pos 6) (position #\" body :start (+ pos 6))))))

(deftest test-end-to-end-canonical-versioning ()
  ;; (url, version) identity, version-aware resolution, $expand
  ;; version parameters, terminology write hooks
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED — PostgreSQL not reachable")
      (let* ((stamp (get-universal-time))
             (cs-url (format nil "http://example.org/vcs~d" stamp))
             (pre-url (format nil "http://example.org/vpre~d" stamp))
             (mix-url (format nil "http://example.org/vmix~d" stamp))
             (vs-url (format nil "http://example.org/vvs~d" stamp))
             (vs2-url (format nil "http://example.org/vvs2~d" stamp))
             (created '()))
        (ensure-server)
        (labels ((post (type body)
                   (multiple-value-bind (status rbody)
                       (curl-rest "POST" (format nil "/fhir/~a" type)
                                  body)
                     (when (= 201 status)
                       (push (cons type (%body-id rbody)) created))
                     status))
                 (cs (version concepts)
                   (format nil "{\"resourceType\":\"CodeSystem\",\"url\":\"~a\",\"version\":\"~a\",\"status\":\"active\",\"content\":\"complete\",\"concept\":[~a]}"
                           cs-url version concepts)))
          (unwind-protect
               (progn
                 ;; two versions of one url coexist; duplicate is 409
                 (is (= 201 (post "CodeSystem"
                                  (cs "1.0.0" "{\"code\":\"a\",\"display\":\"Alpha\"}"))))
                 (is (= 201 (post "CodeSystem"
                                  (cs "2.0.0" "{\"code\":\"a\",\"display\":\"Alpha2\"},{\"code\":\"b\",\"display\":\"Beta\"}"))))
                 (is (= 409 (post "CodeSystem"
                                  (cs "2.0.0" "{\"code\":\"a\"}"))))
                 ;; versionless resolution picks the semver-latest
                 (multiple-value-bind (status body)
                     (curl-rest "GET" (format nil "/fhir/CodeSystem/$lookup?system=~a&code=a" cs-url))
                   (is (= 200 status))
                   (is (search "\"valueString\":\"Alpha2\"" body)))
                 ;; piped pin reaches the older version
                 (is (= 404 (curl-rest "GET" (format nil "/fhir/CodeSystem/$lookup?system=~a%7C1.0.0&code=b" cs-url))))
                 (multiple-value-bind (status body)
                     (curl-rest "GET" (format nil "/fhir/CodeSystem/$lookup?system=~a%7C1.0.0&code=a" cs-url))
                   (is (= 200 status))
                   (is (search "\"valueString\":\"Alpha\"" body)))
                 ;; semver pre-release orders below its release
                 (is (= 201 (post "CodeSystem"
                                  (format nil "{\"resourceType\":\"CodeSystem\",\"url\":\"~a\",\"version\":\"0.6.6-rc1\",\"status\":\"active\",\"content\":\"complete\",\"concept\":[{\"code\":\"p\",\"display\":\"PreRC\"}]}" pre-url))))
                 (is (= 201 (post "CodeSystem"
                                  (format nil "{\"resourceType\":\"CodeSystem\",\"url\":\"~a\",\"version\":\"0.6.6\",\"status\":\"active\",\"content\":\"complete\",\"concept\":[{\"code\":\"p\",\"display\":\"PreRel\"}]}" pre-url))))
                 (multiple-value-bind (status body)
                     (curl-rest "GET" (format nil "/fhir/CodeSystem/$lookup?system=~a&code=p" pre-url))
                   (is (= 200 status))
                   (is (search "\"valueString\":\"PreRel\"" body)))
                 ;; mixed version formats refuse to guess (412)
                 (is (= 201 (post "CodeSystem"
                                  (format nil "{\"resourceType\":\"CodeSystem\",\"url\":\"~a\",\"version\":\"1.0.0\",\"status\":\"active\",\"content\":\"complete\",\"concept\":[{\"code\":\"m\"}]}" mix-url))))
                 (is (= 201 (post "CodeSystem"
                                  (format nil "{\"resourceType\":\"CodeSystem\",\"url\":\"~a\",\"version\":\"2026-01-01\",\"status\":\"active\",\"content\":\"complete\",\"concept\":[{\"code\":\"m\"}]}" mix-url))))
                 (is (= 412 (curl-rest "GET" (format nil "/fhir/CodeSystem/$lookup?system=~a&code=m" mix-url))))
                 ;; TerminologyCapabilities: versions listed,
                 ;; isDefault on the resolution winner
                 (multiple-value-bind (status body)
                     (curl-rest "GET" "/fhir/metadata?mode=terminology")
                   (is (= 200 status))
                   (is (search "TerminologyCapabilities" body))
                   (is (search (format nil "{\"code\":\"2.0.0\",\"isDefault\":true}") body)))
                 ;; $expand: versionless compose uses the latest and
                 ;; reports it; system-version pins; check errors
                 (is (= 201 (post "ValueSet"
                                  (format nil "{\"resourceType\":\"ValueSet\",\"url\":\"~a\",\"status\":\"active\",\"compose\":{\"include\":[{\"system\":\"~a\"}]}}" vs-url cs-url))))
                 (multiple-value-bind (status body)
                     (curl-rest "GET" (format nil "/fhir/ValueSet/$expand?url=~a" vs-url))
                   (is (= 200 status))
                   (is (search "\"total\":2" body))
                   (is (search (format nil "used-codesystem\",\"valueUri\":\"~a|2.0.0\"" cs-url) body)))
                 (multiple-value-bind (status body)
                     (curl-rest "GET" (format nil "/fhir/ValueSet/$expand?url=~a&system-version=~a%7C1.0.0" vs-url cs-url))
                   (is (= 200 status))
                   (is (search "\"total\":1" body))
                   (is (search (format nil "used-codesystem\",\"valueUri\":\"~a|1.0.0\"" cs-url) body)))
                 (is (= 400 (curl-rest "GET" (format nil "/fhir/ValueSet/$expand?url=~a&check-system-version=~a%7C1.0.0" vs-url cs-url))))
                 ;; force-system-version overrides an explicit compose version
                 (is (= 201 (post "ValueSet"
                                  (format nil "{\"resourceType\":\"ValueSet\",\"url\":\"~a\",\"status\":\"active\",\"compose\":{\"include\":[{\"system\":\"~a\",\"version\":\"1.0.0\"}]}}" vs2-url cs-url))))
                 (multiple-value-bind (status body)
                     (curl-rest "GET" (format nil "/fhir/ValueSet/$expand?url=~a" vs2-url))
                   (is (= 200 status))
                   (is (search "\"total\":1" body)))
                 (multiple-value-bind (status body)
                     (curl-rest "GET" (format nil "/fhir/ValueSet/$expand?url=~a&force-system-version=~a%7C2.0.0" vs2-url cs-url))
                   (is (= 200 status))
                   (is (search "\"total\":2" body)))
                 ;; write-time guard: unsupported filter rejected at POST
                 (is (= 400 (post "ValueSet"
                                  (format nil "{\"resourceType\":\"ValueSet\",\"url\":\"~a-bad\",\"status\":\"active\",\"compose\":{\"include\":[{\"system\":\"~a\",\"filter\":[{\"property\":\"concept\",\"op\":\"regex\",\"value\":\"x\"}]}]}}" vs-url cs-url))))
                 ;; PUT renaming the version drops the old term rows
                 (let ((cs2-id (cdr (nth 1 (reverse created))))) ; 2nd created = cs 2.0.0
                   (is (= 200 (curl-rest "PUT" (format nil "/fhir/CodeSystem/~a" cs2-id)
                                         (cs "3.0.0" "{\"code\":\"a\",\"display\":\"Alpha3\"},{\"code\":\"b\",\"display\":\"Beta\"}"))))
                   (is (= 404 (curl-rest "GET" (format nil "/fhir/CodeSystem/$lookup?system=~a%7C2.0.0&code=b" cs-url))))
                   (multiple-value-bind (status body)
                       (curl-rest "GET" (format nil "/fhir/CodeSystem/$lookup?system=~a&code=a" cs-url))
                     (is (= 200 status))
                     (is (search "\"valueString\":\"Alpha3\"" body))))
                 ;; DELETE drops the version from the index
                 (let ((cs1-id (cdr (nth 0 (reverse created))))) ; 1st created = cs 1.0.0
                   (is (= 204 (curl-rest "DELETE" (format nil "/fhir/CodeSystem/~a" cs1-id))))
                   (setf created (remove cs1-id created :key #'cdr :test #'equal))
                   (is (= 404 (curl-rest "GET" (format nil "/fhir/CodeSystem/$lookup?system=~a%7C1.0.0&code=a" cs-url))))))
            ;; cleanup: DELETE everything created
            (dolist (entry created)
              (curl-rest "DELETE" (format nil "/fhir/~a/~a"
                                          (car entry) (cdr entry)))))))))

(deftest test-end-to-end-tx-ecosystem ()
  ;; the HL7 tx-ecosystem version suites (test/tx-ecosystem/), run by
  ;; run.py; only failures outside known-failures.txt fail the test
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED — PostgreSQL not reachable")
      (progn
        (ensure-server)
        (multiple-value-bind (out err code)
            (uiop:run-program
             (list "python3"
                   (namestring (asdf:system-relative-pathname
                                "fhirabend" "test/tx-ecosystem/run.py"))
                   (format nil "http://127.0.0.1:~d/fhir" *test-port*))
             :output :string :error-output :string
             :ignore-error-status t)
          (declare (ignore err))
          (is (zerop code)
              "tx-ecosystem runner reported new failures: ~a" out)
          (is (search "\"pass\":" out))))))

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

(defun rbac-auth (token)
  (list (format nil "Authorization: Bearer ~a" token)))

(deftest test-end-to-end-rbac ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED — PostgreSQL not reachable")
      (progn
        (ensure-server)
        (postmodern:with-connection fhirabend:*db-spec*
          (postmodern:query
           "INSERT INTO auth.role (name, grants) VALUES
              ('test-reader',
               '[{\"type\":\"Patient\",\"ops\":[\"read\",\"search\"]}]'),
              ('test-scoped',
               '[{\"type\":\"Patient\",\"ops\":[\"read\",\"search\"],
                  \"scope\":\"family=Rbacscope\"}]'),
              ('test-scribe',
               '[{\"type\":\"Patient\",\"ops\":[\"create\"],
                  \"write\":[\"name\",\"birthDate\"]}]'),
              ('test-partial',
               '[{\"type\":\"Patient\",\"ops\":[\"read\",\"search\"],
                  \"read\":[\"name\",\"birthDate\"]}]'),
              ('test-admin', '[{\"type\":\"*\",\"ops\":[\"system\"]}]'),
              ('test-editor',
               '[{\"type\":\"Patient\",\"ops\":[\"read\",\"update\"],
                  \"write\":[\"name\"]}]'),
              ('test-linked',
               '[{\"type\":\"Observation\",\"ops\":[\"read\",\"search\"]},
                 {\"type\":\"Patient\",\"ops\":[\"read\"]}]'),
              ('test-nolink',
               '[{\"type\":\"Observation\",\"ops\":[\"read\",\"search\"]}]')
            ON CONFLICT (tenant, name) DO UPDATE SET grants = EXCLUDED.grants")
          (postmodern:query
           "INSERT INTO auth.token (token, roles) VALUES
              ('tok-reader', '{test-reader}'),
              ('tok-scoped', '{test-scoped}'),
              ('tok-scribe', '{test-scribe}'),
              ('tok-partial', '{test-partial}'),
              ('tok-admin', '{test-admin}'),
              ('tok-editor', '{test-editor}'),
              ('tok-linked', '{test-linked}'),
              ('tok-nolink', '{test-nolink}'),
              ('tok-consent', '{consent-reader}')
            ON CONFLICT (tenant, token) DO UPDATE SET roles = EXCLUDED.roles"))
        (let ((in-id (create-patient "Rbacscope"))
              (out-id (create-patient "Rbacother"))
              (rich-id (multiple-value-bind (status body)
                           (post-string "{\"resourceType\":\"Patient\",\"name\":[{\"family\":\"Rbacmask\",\"use\":\"official\"}],\"gender\":\"other\",\"birthDate\":\"1970-01-01\"}")
                         (assert (= 201 status))
                         (fetch-json-string "id" body))))
          (multiple-value-bind (status body)
              (post-string (format nil "{\"resourceType\":\"Observation\",\"status\":\"final\",\"code\":{\"text\":\"rbacobs\"},\"subject\":{\"reference\":\"Patient/~a\"}}"
                                   rich-id))
            (declare (ignore body))
            (assert (= 201 status)))
          ;; a second Observation outside rich-id's compartment, and a Consent
          ;; granting consent-reader access to rich-id's Observations
          (multiple-value-bind (status body)
              (post-string (format nil "{\"resourceType\":\"Observation\",\"status\":\"final\",\"code\":{\"text\":\"rbacother-obs\"},\"subject\":{\"reference\":\"Patient/~a\"}}"
                                   out-id))
            (declare (ignore body))
            (assert (= 201 status)))
          (multiple-value-bind (status body)
              (post-string (format nil "{\"resourceType\":\"Consent\",\"status\":\"active\",\"patient\":{\"reference\":\"Patient/~a\"},\"provision\":{\"type\":\"permit\",\"actor\":[{\"reference\":{\"identifier\":{\"system\":\"http://fhirabend.org/fhir/roles\",\"value\":\"consent-reader\"}}}],\"class\":[{\"system\":\"http://hl7.org/fhir/resource-types\",\"code\":\"Observation\"}],\"action\":[{\"coding\":[{\"code\":\"access\"}]}]}}"
                                   rich-id))
            (declare (ignore body))
            (assert (= 201 status)))
          (fhirabend:rbac-reload)
          (setf fhirabend:*rbac* t)
          (unwind-protect
               (progn
                 ;; no token -> 401; unknown token -> 401
                 (is (= 401 (curl-rest "GET" (format nil "/fhir/Patient/~a" in-id))))
                 (is (= 401 (curl-rest "GET" (format nil "/fhir/Patient/~a" in-id)
                                       nil (rbac-auth "tok-nope"))))
                 ;; reader: read ok, everything else 403
                 (is (= 200 (curl-rest "GET" (format nil "/fhir/Patient/~a" in-id)
                                       nil (rbac-auth "tok-reader"))))
                 (is (= 403 (curl-rest "POST" "/fhir/Patient"
                                       "{\"resourceType\":\"Patient\"}"
                                       (rbac-auth "tok-reader"))))
                 (is (= 403 (curl-rest "DELETE" (format nil "/fhir/Patient/~a" in-id)
                                       nil (rbac-auth "tok-reader"))))
                 ;; no grant on the type at all -> 403
                 (is (= 403 (curl-rest "GET" "/fhir/Observation?code=x"
                                       nil (rbac-auth "tok-reader"))))
                 ;; row scope: in-scope readable, out-of-scope row is a 404
                 (is (= 200 (curl-rest "GET" (format nil "/fhir/Patient/~a" in-id)
                                       nil (rbac-auth "tok-scoped"))))
                 (is (= 404 (curl-rest "GET" (format nil "/fhir/Patient/~a" out-id)
                                       nil (rbac-auth "tok-scoped"))))
                 ;; ... and a 403 when the deployment prefers frankness
                 (setf fhirabend:*scope-miss-status* 403)
                 (is (= 403 (curl-rest "GET" (format nil "/fhir/Patient/~a" out-id)
                                       nil (rbac-auth "tok-scoped"))))
                 (setf fhirabend:*scope-miss-status* 404)
                 ;; row scope narrows search results
                 (multiple-value-bind (status body)
                     (curl-rest "GET" "/fhir/Patient?_count=1000"
                                nil (rbac-auth "tok-scoped"))
                   (is (= 200 status))
                   (is (search in-id body))
                   (is (not (search out-id body))))
                 ;; write trie: granted elements pass, others reject
                 (is (= 201 (curl-rest "POST" "/fhir/Patient"
                                       "{\"resourceType\":\"Patient\",\"name\":[{\"family\":\"Rbacwrite\"}],\"birthDate\":\"1970-01-01\"}"
                                       (rbac-auth "tok-scribe"))))
                 (multiple-value-bind (status body)
                     (curl-rest "POST" "/fhir/Patient"
                                "{\"resourceType\":\"Patient\",\"name\":[{\"family\":\"Rbacwrite\"}],\"gender\":\"other\",\"active\":true}"
                                (rbac-auth "tok-scribe"))
                   (is (= 403 status))
                   ;; :collect names every offending path
                   (is (search "Patient.gender" body))
                   (is (search "Patient.active" body)))
                 ;; :fail-fast stops at the first violation
                 (setf fhirabend:*write-denial-mode* :fail-fast)
                 (multiple-value-bind (status body)
                     (curl-rest "POST" "/fhir/Patient"
                                "{\"resourceType\":\"Patient\",\"gender\":\"other\",\"active\":true}"
                                (rbac-auth "tok-scribe"))
                   (is (= 403 status))
                   (is (= 1 (count-substring "Patient." body))))
                 (setf fhirabend:*write-denial-mode* :collect)
                 ;; partial read trie: response is projected and tagged REDACTED,
                 ;; ungranted elements are gone
                 (multiple-value-bind (status body)
                     (curl-rest "GET" (format nil "/fhir/Patient/~a" rich-id)
                                nil (rbac-auth "tok-partial"))
                   (is (= 200 status))
                   (is (search "\"family\":\"Rbacmask\"" body))
                   (is (search "REDACTED" body))
                   (is (search "official" body))
                   (is (not (search "gender" body))))
                 ;; search authority follows the read trie: a param on an unreadable
                 ;; path is a 403
                 (is (= 403 (curl-rest "GET" "/fhir/Patient?gender=other"
                                       nil (rbac-auth "tok-partial"))))
                 (is (= 403 (curl-rest "GET" "/fhir/Patient?_content=x"
                                       nil (rbac-auth "tok-partial"))))
                 ;; ... a granted path searches fine, rows projected
                 (multiple-value-bind (status body)
                     (curl-rest "GET" "/fhir/Patient?name=Rbacmask"
                                nil (rbac-auth "tok-partial"))
                   (is (= 200 status))
                   (is (search "REDACTED" body))
                   (is (not (search "gender" body))))
                 ;; _elements on top of masking: not built, 501
                 (is (= 501 (curl-rest "GET" "/fhir/Patient?_elements=name"
                                       nil (rbac-auth "tok-partial"))))
                 ;; readonly round-trip: resubmitting the stored value of a
                 ;; non-writable element is tolerated, changing it is not
                 (multiple-value-bind (status body)
                     (curl-rest "PUT" (format nil "/fhir/Patient/~a" rich-id)
                                (format nil "{\"resourceType\":\"Patient\",\"id\":\"~a\",\"name\":[{\"family\":\"Rbacedited\",\"use\":\"official\"}],\"gender\":\"other\",\"birthDate\":\"1970-01-01\"}" rich-id)
                                (rbac-auth "tok-editor"))
                   (is (= 200 status) "round-trip update got ~a: ~a" status body))
                 (multiple-value-bind (status body)
                     (curl-rest "PUT" (format nil "/fhir/Patient/~a" rich-id)
                                (format nil "{\"resourceType\":\"Patient\",\"id\":\"~a\",\"name\":[{\"family\":\"Rbacedited\"}],\"gender\":\"female\",\"birthDate\":\"1970-01-01\"}" rich-id)
                                (rbac-auth "tok-editor"))
                   (is (= 403 status))
                   (is (search "Patient.gender" body)))
                 ;; _include: a readable target rides along, an unreadable one is
                 ;; silently omitted
                 (multiple-value-bind (status body)
                     (curl-rest "GET" "/fhir/Observation?_include=Observation:subject&code:text=rbacobs"
                                nil (rbac-auth "tok-linked"))
                   (is (= 200 status))
                   (is (search "rbacobs" body))
                   (is (search "\"mode\":\"include\"" body)))
                 (multiple-value-bind (status body)
                     (curl-rest "GET" "/fhir/Observation?_include=Observation:subject&code:text=rbacobs"
                                nil (rbac-auth "tok-nolink"))
                   (is (= 200 status))
                   (is (search "rbacobs" body))
                   (is (not (search "\"mode\":\"include\"" body))))
                 ;; SMART scopes compile to compartment-scoped grants
                 (fhirabend:install-smart-token
                  "tok-smart" "patient/Observation.rs" :patient rich-id)
                 (multiple-value-bind (status body)
                     (curl-rest "GET" "/fhir/Observation?_count=1000"
                                nil (rbac-auth "tok-smart"))
                   (is (= 200 status))
                   (is (search "rbacobs" body))
                   (is (not (search "rbacother-obs" body))))
                 (is (= 403 (curl-rest "POST" "/fhir/Observation"
                                       "{\"resourceType\":\"Observation\",\"status\":\"final\",\"code\":{\"text\":\"x\"}}"
                                       (rbac-auth "tok-smart"))))
                 (is (= 403 (curl-rest "GET" "/fhir/Patient?_count=5"
                                       nil (rbac-auth "tok-smart"))))
                 ;; a stored, profile-conforming Consent carries the same authority
                 (multiple-value-bind (status body)
                     (curl-rest "GET" "/fhir/Observation?_count=1000"
                                nil (rbac-auth "tok-consent"))
                   (is (= 200 status))
                   (is (search "rbacobs" body))
                   (is (not (search "rbacother-obs" body))))
                 (is (= 403 (curl-rest "POST" "/fhir/Observation"
                                       "{\"resourceType\":\"Observation\",\"status\":\"final\",\"code\":{\"text\":\"x\"}}"
                                       (rbac-auth "tok-consent"))))
                 ;; system endpoints need the system op on type "*"
                 (is (= 403 (curl-rest "GET" "/fhir/$auto-index-status"
                                       nil (rbac-auth "tok-reader"))))
                 (is (= 200 (curl-rest "GET" "/fhir/$auto-index-status"
                                       nil (rbac-auth "tok-admin")))))
            (setf fhirabend:*rbac* nil
                  fhirabend:*scope-miss-status* 404
                  fhirabend:*write-denial-mode* :collect))))))

(defparameter *tenancy-port* 18890)
(defvar *tenancy-server* nil)

(defun %fhir-cache (name)
  (probe-file (merge-pathnames
               (format nil ".fhir/packages/~a/" name)
               (user-homedir-pathname))))

(deftest test-end-to-end-tenancy ()
  (cond
    ((not (db-available-p))
     (warn "fhirabend end-to-end tests SKIPPED — PostgreSQL not reachable"))
    ((not (%fhir-cache "hl7.fhir.r5.core#5.0.0"))
     (warn "tenancy test SKIPPED — no hl7.fhir.r5.core#5.0.0 in ~~/.fhir/packages"))
    (t
     (let* ((dir (merge-pathnames "fhirabend-test-tenants/"
                                  (uiop:temporary-directory)))
            (labortest (merge-pathnames "labortest/" dir))
            (ig (merge-pathnames "mini-ig/" labortest))
            (old-tenants-dir fhirabend:*tenants-dir*))
       (ensure-directories-exist (merge-pathnames "r4/" dir))
       (ensure-directories-exist ig)
       (flet ((ln (target link)
                (uiop:run-program (list "ln" "-sfn" (namestring target)
                                        (namestring link))))
              (put (file content)
                (with-open-file (s (merge-pathnames file ig)
                                   :direction :output
                                   :if-exists :supersede)
                  (write-string content s))))
         (ln (%fhir-cache "hl7.fhir.r4.core#4.0.1")
             (merge-pathnames "r4/fhir-4.0.1" dir))
         (ln (%fhir-cache "hl7.fhir.r5.core#5.0.0")
             (merge-pathnames "fhir-5.0.0" labortest))
         (put "package.json"
              "{\"name\":\"test.mini.ig\",\"version\":\"0.1.0\",\"fhirVersions\":[\"5.0.0\"]}")
         (put "ObservationDefinition-mini.json"
              "{\"resourceType\":\"ObservationDefinition\",\"id\":\"mini\",\"url\":\"http://example.org/OD/mini\",\"status\":\"active\",\"title\":\"Miniprofil\",\"code\":{\"text\":\"Mini\"}}")
         (put "SearchParameter-od-mini.json"
              "{\"resourceType\":\"SearchParameter\",\"id\":\"od-mini\",\"url\":\"http://example.org/SearchParameter/od-mini\",\"status\":\"active\",\"code\":\"minicode\",\"base\":[\"ObservationDefinition\"],\"type\":\"string\",\"expression\":\"ObservationDefinition.title\"}"))
       ;; leftovers from an aborted earlier run must not pre-exist
       (uiop:run-program
        (list "rm" "-rf"
              (namestring (merge-pathnames "hotdir/" dir))
              (namestring (merge-pathnames "hotdir.staging/" dir))
              (namestring (merge-pathnames "hotpost/" dir))))
       (unwind-protect
            (progn
              (setf fhirabend:*tenants-dir* dir)
              (if *tenancy-server*
                  ;; same-image re-run: routes exist, re-wire structs
                  (fhirabend::%wire-tenants *tenancy-port*)
                  (progn
                    (setf *tenancy-server*
                          (fhirabend:start :port *tenancy-port*))
                    (sleep 0.2)))
              (let ((*test-port* *tenancy-port*))
                ;; per-tenant capability statements
                (multiple-value-bind (status body)
                    (curl-rest "GET" "/labortest/fhir/metadata")
                  (is (= 200 status))
                  (is (search "\"fhirVersion\":\"5.0.0\"" body))
                  (is (search "test.mini.ig#0.1.0" body)))
                (multiple-value-bind (status body)
                    (curl-rest "GET" "/fhir/metadata")
                  (is (= 200 status))
                  (is (search "\"fhirVersion\":\"4.0.1\"" body)))
                ;; the default tenant's canonical prefix works too
                (is (= 200 (curl-rest "GET" "/r4/fhir/metadata")))
                ;; unknown endpoints 404
                (is (= 404 (curl-rest "GET" "/nosuch/fhir/Patient")))
                (is (= 404 (curl-rest "GET" "/labortest/Patient")))
                ;; IG content was loaded at provisioning and the IG's
                ;; SearchParameter compiled into the tenant registry
                (multiple-value-bind (status body)
                    (curl-rest "GET" "/labortest/fhir/ObservationDefinition?minicode=Miniprofil")
                  (is (= 200 status))
                  (is (search "\"total\":1" body))
                  (is (search "Miniprofil" body)))
                ;; ... and only into that tenant's registry
                (is (= 400 (curl-rest "GET" "/fhir/ObservationDefinition?minicode=x")))
                ;; an R5-only resource type exists on the R5 endpoint
                (is (= 201 (curl-rest "POST" "/labortest/fhir/Ingredient"
                                      "{\"resourceType\":\"Ingredient\",\"status\":\"active\"}")))
                (is (= 404 (curl-rest "GET" "/fhir/Ingredient")))
                ;; row isolation: a labortest Patient is invisible on r4
                (multiple-value-bind (status body)
                    (curl-rest "POST" "/labortest/fhir/Patient"
                               "{\"resourceType\":\"Patient\",\"name\":[{\"family\":\"Tenantprobe\"}]}")
                  (is (= 201 status))
                  (let ((id (fetch-json-string "id" body)))
                    (is (= 200 (curl-rest
                                "GET" (format nil "/labortest/fhir/Patient/~a"
                                              id))))
                    (is (= 404 (curl-rest
                                "GET" (format nil "/fhir/Patient/~a"
                                              id))))))
                ;; hot add via staged directory + rename: wired by $reload-tenants
                ;; after the atomic rename
                (let ((staging (merge-pathnames "hotdir.staging/" dir))
                      (final (merge-pathnames "hotdir/" dir)))
                  (ensure-directories-exist staging)
                  (uiop:run-program
                   (list "ln" "-sfn"
                         (namestring (%fhir-cache
                                      "hl7.fhir.r4.core#4.0.1"))
                         (namestring (merge-pathnames "fhir-4.0.1"
                                                      staging))))
                  (is (= 200 (curl-rest "POST" "/fhir/$reload-tenants")))
                  (is (= 404 (curl-rest "GET" "/hotdir/fhir/metadata")))
                  (uiop:run-program (list "mv" (namestring staging)
                                          (namestring final)))
                  (is (= 200 (curl-rest "POST" "/fhir/$reload-tenants")))
                  (is (= 200 (curl-rest "GET" "/hotdir/fhir/metadata"))))
                ;; hot add via POSTed package tarball: the mini IG
                ;; plus a core reference from the local store
                (let ((tgz (merge-pathnames
                            "fhirabend-mini-ig.tgz"
                            (uiop:temporary-directory))))
                  (uiop:run-program
                   (list "tar" "czf" (namestring tgz)
                         "-C" (namestring labortest) "mini-ig"))
                  (multiple-value-bind (status body)
                      (curl-rest "POST"
                                 "/fhir/$install-tenant?name=hotpost&core=hl7.fhir.r5.core%235.0.0"
                                 (format nil "@~a" (namestring tgz)))
                    (is (= 201 status))
                    (is (search "\"tenant\":\"hotpost\"" body))
                    (is (search "\"fhirVersion\":\"5.0.0\"" body)))
                  ;; serves immediately: registry, content, IG param
                  (multiple-value-bind (status body)
                      (curl-rest "GET" "/hotpost/fhir/ObservationDefinition?minicode=Miniprofil")
                    (is (= 200 status))
                    (is (search "\"total\":1" body)))
                  ;; installing over an existing tenant is refused
                  (is (= 409 (curl-rest "POST"
                                        "/fhir/$install-tenant?name=hotpost&core=hl7.fhir.r5.core%235.0.0"
                                        (format nil "@~a"
                                                (namestring tgz))))))
                ;; tenant-scoped auth: a token registered for one
                ;; tenant is unknown on the other's endpoint
                (postmodern:with-connection fhirabend:*db-spec*
                  (postmodern:query
                   "INSERT INTO auth.role (tenant, name, grants) VALUES
                      ('r4', 'tenancy-role',
                       '[{\"type\":\"*\",\"ops\":[\"read\",\"search\"]}]'),
                      ('labortest', 'tenancy-role',
                       '[{\"type\":\"*\",\"ops\":[\"read\",\"search\"]}]')
                    ON CONFLICT (tenant, name) DO UPDATE
                      SET grants = EXCLUDED.grants")
                  (postmodern:query
                   "INSERT INTO auth.token (tenant, token, roles) VALUES
                      ('r4', 'tok-r4-only', '{tenancy-role}'),
                      ('labortest', 'tok-labortest', '{tenancy-role}')
                    ON CONFLICT (tenant, token) DO UPDATE
                      SET roles = EXCLUDED.roles"))
                (setf fhirabend:*rbac* t)
                (fhirabend:rbac-reload)
                (unwind-protect
                     (progn
                       (is (= 401 (curl-rest "GET" "/labortest/fhir/Patient" nil
                                             '("Authorization: Bearer tok-r4-only"))))
                       (is (= 200 (curl-rest "GET" "/labortest/fhir/Patient" nil
                                             '("Authorization: Bearer tok-labortest"))))
                       (is (= 200 (curl-rest "GET" "/fhir/Patient" nil
                                             '("Authorization: Bearer tok-r4-only"))))
                       (is (= 401 (curl-rest "GET" "/fhir/Patient" nil
                                             '("Authorization: Bearer tok-labortest")))))
                  (setf fhirabend:*rbac* nil))))
         ;; cleanup: restore the config dir, drop the tenants
         (setf fhirabend:*tenants-dir* old-tenants-dir)
         (postmodern:with-connection fhirabend:*db-spec*
           (postmodern:query "DROP SCHEMA IF EXISTS labortest CASCADE")
           (postmodern:query "DROP SCHEMA IF EXISTS hotdir CASCADE")
           (postmodern:query "DROP SCHEMA IF EXISTS hotpost CASCADE")
           (postmodern:query "DELETE FROM auth.role WHERE name = 'tenancy-role'")
           (postmodern:query "DELETE FROM auth.token WHERE token IN ('tok-r4-only', 'tok-labortest')"))
         (uiop:run-program
          (list "rm" "-rf"
                (namestring (merge-pathnames "hotdir/" dir))
                (namestring (merge-pathnames "hotpost/" dir))))
         (dolist (name '("labortest" "hotdir" "hotpost"))
           (remhash name fhirabend::*tenants*)))))))
