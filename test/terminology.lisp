;;; SPDX-FileCopyrightText: © 2024 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:fhirabend/test)

(in-suite fhirabend-tests)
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
          (is (search "\"valueBoolean\":false" body))
          ;; a CodeSystem rejection carries no tx-issue-type: an
          ;; unknown code is an error at any binding strength
          (is (not (search "tx-issue-type" body))))
        ;; ValueSet/$validate-code against the enumerated set
        (multiple-value-bind (status body)
            (curl-rest "GET" (format nil "/fhir/ValueSet/$validate-code?url=~a&system=~a&code=a1" vs-enum-url cs-url))
          (is (= 200 status))
          (is (search "\"valueBoolean\":true" body)))
        (multiple-value-bind (status body)
            (curl-rest "GET" (format nil "/fhir/ValueSet/$validate-code?url=~a&system=~a&code=a2" vs-enum-url cs-url))
          (is (= 200 status))
          (is (search "\"valueBoolean\":false" body))
          ;; the rejection is coded not-in-vs in an issues parameter, so a
          ;; remote validator applies its own binding-strength verdict
          (is (search "\"name\":\"issues\"" body))
          (is (search "tx-issue-type\",\"code\":\"not-in-vs\"" body)))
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
        ;; `concept =` and `concept in` filters, written through REST;
        ;; `concept not-in` is still refused by name
        (let ((eq-url (format nil "http://example.org/vs-eq~d" stamp))
              (in-url (format nil "http://example.org/vs-in~d" stamp)))
          (flet ((post-filter (url op value)
                   (curl-rest "POST" "/fhir/ValueSet"
                              (format nil "{\"resourceType\":\"ValueSet\",\"url\":\"~a\",\"status\":\"active\",\"compose\":{\"include\":[{\"system\":\"~a\",\"filter\":[{\"property\":\"concept\",\"op\":\"~a\",\"value\":\"~a\"}]}]}}"
                                      url cs-url op value))))
            (is (= 201 (post-filter eq-url "=" "a2")))
            (multiple-value-bind (status body)
                (curl-rest "GET" (format nil "/fhir/ValueSet/$expand?url=~a"
                                         eq-url))
              (is (= 200 status))
              (is (= 1 (fetch-total body)))
              (is (search "\"code\":\"a2\"" body)))
            ;; whitespace around separators is trimmed; a member no concept
            ;; carries selects nothing
            (is (= 201 (post-filter in-url "in" "a1, b, nosuch")))
            (multiple-value-bind (status body)
                (curl-rest "GET" (format nil "/fhir/ValueSet/$expand?url=~a"
                                         in-url))
              (is (= 200 status))
              (is (= 2 (fetch-total body)))
              (is (search "\"code\":\"a1\"" body))
              (is (search "\"code\":\"b\"" body)))
            (is (= 400 (post-filter (format nil "~a-notin" in-url)
                                    "not-in" "a1,b")))))
        ;; count caps contains, total stays
        (multiple-value-bind (status body)
            (curl-rest "GET" (format nil "/fhir/ValueSet/$expand?url=~a&count=1" vs-isa-url))
          (is (= 200 status))
          (is (search "\"total\":3" body))
          (is (= 1 (count-substring "\"code\":" body))))
        ;; offset pages the expansion; total stays
        (multiple-value-bind (status body)
            (curl-rest "GET" (format nil "/fhir/ValueSet/$expand?url=~a&count=1&offset=1" vs-isa-url))
          (is (= 200 status))
          (is (search "\"offset\":1" body))
          (is (= 1 (count-substring "\"code\":" body))))
        ;; POST $expand: the parameters in a Parameters body, plus an
        ;; inline valueSet that was never stored
        (let ((enum-vs (format nil "{\"resourceType\":\"ValueSet\",\"status\":\"active\",\"compose\":{\"include\":[{\"system\":\"~a\",\"concept\":[{\"code\":\"a1\"},{\"code\":\"b\"}]}]}}" cs-url))
              (isa-vs (format nil "{\"resourceType\":\"ValueSet\",\"status\":\"active\",\"compose\":{\"include\":[{\"system\":\"~a\",\"filter\":[{\"property\":\"concept\",\"op\":\"is-a\",\"value\":\"a\"}]}]}}" cs-url)))
          (flet ((expand-post (parameters)
                   (curl-rest "POST" "/fhir/ValueSet/$expand"
                              (format nil "{\"resourceType\":\"Parameters\",\"parameter\":[~a]}"
                                      parameters))))
            ;; url parameter — parity with the GET form
            (multiple-value-bind (status body)
                (expand-post (format nil "{\"name\":\"url\",\"valueUri\":\"~a\"}" vs-isa-url))
              (is (= 200 status))
              (is (= 3 (fetch-total body)))
              (is (search "\"code\":\"a2\"" body))
              (is (null (search "\"code\":\"b\"" body))))
            ;; inline valueSet — an ad-hoc compose, nothing stored
            (multiple-value-bind (status body)
                (expand-post (format nil "{\"name\":\"valueSet\",\"resource\":~a}" enum-vs))
              (is (= 200 status))
              (is (= 2 (fetch-total body)))
              (is (search "\"code\":\"a1\"" body))
              (is (search "\"code\":\"b\"" body))
              (is (null (search "\"code\":\"a2\"" body))))
            ;; count/offset page the ad-hoc expansion: three single-code pages
            (let ((codes
                    (loop for offset below 3
                          collect (multiple-value-bind (status body)
                                      (expand-post
                                       (format nil "{\"name\":\"valueSet\",\"resource\":~a},{\"name\":\"count\",\"valueInteger\":1},{\"name\":\"offset\",\"valueInteger\":~d}"
                                               isa-vs offset))
                                    (is (= 200 status))
                                    (is (= 3 (fetch-total body)))
                                    (is (= 1 (count-substring "\"code\":" body)))
                                    (fetch-json-string "code" body)))))
              (is (null (set-difference '("a" "a1" "a2") codes
                                        :test #'equal))))
            ;; neither url nor valueSet, and a body that is not Parameters
            (is (= 400 (expand-post "{\"name\":\"count\",\"valueInteger\":1}")))
            (is (= 400 (curl-rest "POST" "/fhir/ValueSet/$expand"
                                  "{\"resourceType\":\"ValueSet\"}")))))
        ;; a ValueSet edit must reach the next binding check without an
        ;; index recompile
        (let ((vs-edit-url (format nil "http://example.org/vs-edit~d"
                                   stamp)))
          (multiple-value-bind (status body)
              (curl-rest "POST" "/fhir/ValueSet"
                         (format nil "{\"resourceType\":\"ValueSet\",\"url\":\"~a\",\"status\":\"active\",\"compose\":{\"include\":[{\"system\":\"~a\",\"concept\":[{\"code\":\"a1\"}]}]}}"
                                 vs-edit-url cs-url))
            (is (= 201 status))
            (let ((id (%body-id body))
                  (tenant (fhirabend::%effective-tenant)))
              (fhirabend::with-tenant (tenant)
                (multiple-value-bind (member-p checked-p)
                    (fhirabend::%vs-membership vs-edit-url cs-url "b")
                  (is checked-p)
                  (is (not member-p))))
              (is (= 200 (curl-rest
                          "PUT" (format nil "/fhir/ValueSet/~a" id)
                          (format nil "{\"resourceType\":\"ValueSet\",\"id\":\"~a\",\"url\":\"~a\",\"status\":\"active\",\"compose\":{\"include\":[{\"system\":\"~a\",\"concept\":[{\"code\":\"a1\"},{\"code\":\"b\"}]}]}}"
                                  id vs-edit-url cs-url))))
              (fhirabend::with-tenant (tenant)
                (multiple-value-bind (member-p checked-p)
                    (fhirabend::%vs-membership vs-edit-url cs-url "b")
                  (is checked-p)
                  (is member-p))))))
        ;; unknown ValueSet
        (is (= 404 (curl-rest "GET" "/fhir/ValueSet/$expand?url=http://example.org/no-such-vs"))))))

(deftest test-expand-display-language ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (let* ((cs-url (format nil "http://example.org/cs-lang~d"
                             (get-universal-time)))
             (implicit (format nil "~a?fhir_vs" cs-url)))
        (ensure-server)
        (is (= 201 (curl-rest
                    "POST" "/fhir/CodeSystem"
                    (format nil "{\"resourceType\":\"CodeSystem\",\"url\":\"~a\",\"name\":\"LangCS\",\"status\":\"active\",\"content\":\"complete\",\"concept\":[{\"code\":\"x\",\"display\":\"Water\",\"designation\":[{\"language\":\"de\",\"value\":\"Wasser\"},{\"language\":\"fr\",\"value\":\"Eau\"}]},{\"code\":\"y\",\"display\":\"Fire\"}]}"
                            cs-url))))
        (is (plusp (fhirabend:load-terminology)))
        (flet ((expand (extra)
                 (multiple-value-bind (status body)
                     (curl-rest
                      "GET"
                      (format nil "/fhir/ValueSet/$expand?url=~a~a"
                              (url-encode implicit) extra))
                   (is (= 200 status))
                   body)))
          ;; no displayLanguage: the stored display, no designation array
          (let ((body (expand "")))
            (is (search "\"code\":\"x\",\"display\":\"Water\"" body))
            (is (not (search "designation" body))))
          ;; the German designation replaces it; a code without one keeps
          ;; its display
          (let ((body (expand "&displayLanguage=de")))
            (is (search "\"code\":\"x\",\"display\":\"Wasser\"" body))
            (is (search "\"code\":\"y\",\"display\":\"Fire\"" body)))
          ;; a regional tag reaches the primary-subtag entry
          (is (search "\"display\":\"Wasser\""
                      (expand "&displayLanguage=de-CH")))
          ;; a language nothing is stored in falls back
          (is (search "\"code\":\"x\",\"display\":\"Water\""
                      (expand "&displayLanguage=es")))
          ;; every designation, ordered by language
          (let ((body (expand "&includeDesignations=true")))
            (is (search "\"designation\":[{\"language\":\"de\",\"value\":\"Wasser\"},{\"language\":\"fr\",\"value\":\"Eau\"}]"
                        body))
            (is (search "\"display\":\"Water\"" body)))
          ;; the cached renders do not collide
          (is (search "\"code\":\"x\",\"display\":\"Water\"" (expand "")))
          (is (search "\"code\":\"x\",\"display\":\"Wasser\""
                      (expand "&displayLanguage=de")))))))
(defun %body-id (body)
  ;; a write answers the stored resource, so the id arrives in
  ;; PostgreSQL's jsonb text spelling
  (fetch-json-string "id" body))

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
        ;; force the strict default: the tenant may carry a terminology.json
        (let ((tenant (gethash "r4" fhirabend::*tenants*)))
          (setf (fhirabend::tenant-term-version-preference tenant) :strict
                (fhirabend::tenant-term-version-pins tenant) nil))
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
                                  (format nil "{\"resourceType\":\"CodeSystem\",\"url\":\"~a\",\"version\":\"2023-05-01\",\"status\":\"active\",\"content\":\"complete\",\"concept\":[{\"code\":\"m\"}]}" mix-url))))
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
                 ;; a filter with no property at all is refused and named
                 (multiple-value-bind (status body)
                     (curl-rest "POST" "/fhir/ValueSet"
                                (format nil "{\"resourceType\":\"ValueSet\",\"url\":\"~a-noprop\",\"status\":\"active\",\"compose\":{\"include\":[{\"system\":\"~a\",\"filter\":[{\"op\":\"in\",\"value\":\"a1, b\"}]}]}}" vs-url cs-url))
                   (is (= 400 status))
                   (is (search "needs a property" body)))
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

(defun %contains-codes (body)
  (let ((codes '())
        (pos (search "\"contains\":[" body)))
    (when pos
      (loop (setf pos (search "\"code\":\"" body :start2 pos))
            (unless pos (return))
            (let ((end (position #\" body :start (+ pos 8))))
              (push (subseq body (+ pos 8) end) codes)
              (setf pos end))))
    (nreverse codes)))

(deftest test-expand-compose-order ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (let* ((stamp (get-universal-time))
             (cs-url (format nil "http://example.org/ocs~d" stamp))
             (vs-url (format nil "http://example.org/ovs~d" stamp))
             (ext-url (format nil "http://example.org/oext~d" stamp))
             (all-url (format nil "http://example.org/oall~d" stamp))
             (in-url (format nil "http://example.org/oin~d" stamp))
             (order-ext "http://hl7.org/fhir/StructureDefinition/valueset-conceptOrder")
             (created '()))
        (ensure-server)
        (labels ((post (type body)
                   (multiple-value-bind (status rbody)
                       (curl-rest "POST" (format nil "/fhir/~a" type)
                                  body)
                     (when (= 201 status)
                       (push (cons type (%body-id rbody)) created))
                     status))
                 (expand (query)
                   (multiple-value-bind (status body)
                       (curl-rest
                        "GET" (format nil "/fhir/ValueSet/$expand?url=~a"
                                      query))
                     (is (= 200 status))
                     body))
                 (codes (query) (%contains-codes (expand query))))
          (unwind-protect
               (progn
                 (is (= 201 (post "CodeSystem"
                                  (format nil "{\"resourceType\":\"CodeSystem\",\"url\":\"~a\",\"status\":\"active\",\"content\":\"complete\",\"concept\":[{\"code\":\"a\",\"display\":\"Alpha\"},{\"code\":\"b\",\"display\":\"Beta\"},{\"code\":\"c\",\"display\":\"Gamma\"},{\"code\":\"d\",\"display\":\"Delta\",\"designation\":[{\"language\":\"de\",\"value\":\"Delta DE\"}]}]}"
                                          cs-url))))
                 ;; two includes, neither alphabetical: the answer is include
                 ;; order, then list order
                 (is (= 201 (post "ValueSet"
                                  (format nil "{\"resourceType\":\"ValueSet\",\"url\":\"~a\",\"version\":\"1.0.0\",\"status\":\"active\",\"compose\":{\"include\":[{\"system\":\"~a\",\"concept\":[{\"code\":\"d\"},{\"code\":\"b\"}]},{\"system\":\"~a\",\"concept\":[{\"code\":\"a\"},{\"code\":\"c\"}]}]}}"
                                          vs-url cs-url cs-url))))
                 (is (equal '("d" "b" "a" "c")
                            (codes (format nil "~a&valueSetVersion=1.0.0"
                                           (url-encode vs-url)))))
                 ;; a new version of the same url, same codes, different order
                 (is (= 201 (post "ValueSet"
                                  (format nil "{\"resourceType\":\"ValueSet\",\"url\":\"~a\",\"version\":\"2.0.0\",\"status\":\"active\",\"compose\":{\"include\":[{\"system\":\"~a\",\"concept\":[{\"code\":\"a\"},{\"code\":\"c\"},{\"code\":\"d\"},{\"code\":\"b\"}]}]}}"
                                          vs-url cs-url))))
                 (is (equal '("a" "c" "d" "b")
                            (codes (format nil "~a&valueSetVersion=2.0.0"
                                           (url-encode vs-url)))))
                 (is (equal '("d" "b" "a" "c")
                            (codes (format nil "~a&valueSetVersion=1.0.0"
                                           (url-encode vs-url)))))
                 ;; the extension wins where written; concepts without one keep
                 ;; their list order behind those that have one
                 (is (= 201 (post "ValueSet"
                                  (format nil "{\"resourceType\":\"ValueSet\",\"url\":\"~a\",\"status\":\"active\",\"compose\":{\"include\":[{\"system\":\"~a\",\"concept\":[{\"code\":\"a\",\"extension\":[{\"url\":\"~a\",\"valueInteger\":30}]},{\"code\":\"b\"},{\"code\":\"c\",\"extension\":[{\"url\":\"~a\",\"valueInteger\":10}]},{\"code\":\"d\"}]}]}}"
                                          ext-url cs-url order-ext
                                          order-ext))))
                 (is (equal '("c" "a" "b" "d")
                            (codes (url-encode ext-url))))
                 ;; paging slices the ordered sequence, not the bitset
                 (let ((body (expand (format nil "~a&valueSetVersion=1.0.0&offset=1&count=2"
                                             (url-encode vs-url)))))
                   (is (equal '("b" "a") (%contains-codes body)))
                   (is (search "\"total\":4" body))
                   (is (search "\"offset\":1" body)))
                 ;; a designation still replaces the display, and the
                 ;; order is the compose's
                 (let ((body (expand (format nil "~a&valueSetVersion=1.0.0&displayLanguage=de"
                                             (url-encode vs-url)))))
                   (is (equal '("d" "b" "a" "c") (%contains-codes body)))
                   (is (search "\"code\":\"d\",\"display\":\"Delta DE\""
                               body)))
                 ;; intensional: a whole-system include and an enumerating
                 ;; filter agree, both walk the index in storage order
                 (is (= 201 (post "ValueSet"
                                  (format nil "{\"resourceType\":\"ValueSet\",\"url\":\"~a\",\"status\":\"active\",\"compose\":{\"include\":[{\"system\":\"~a\"}]}}"
                                          all-url cs-url))))
                 (is (= 201 (post "ValueSet"
                                  (format nil "{\"resourceType\":\"ValueSet\",\"url\":\"~a\",\"status\":\"active\",\"compose\":{\"include\":[{\"system\":\"~a\",\"filter\":[{\"property\":\"concept\",\"op\":\"in\",\"value\":\"d,c,b,a\"}]}]}}"
                                          in-url cs-url))))
                 (let ((whole (codes (url-encode all-url))))
                   (is (= 4 (length whole)))
                   (is (equal whole (codes (url-encode in-url))))))
            (dolist (entry created)
              (curl-rest "DELETE" (format nil "/fhir/~a/~a"
                                          (car entry) (cdr entry)))))))))

(deftest test-end-to-end-version-leniency ()
  ;; versionless answering over incomparable version formats honours
  ;; the tenant's preference and per-system pins; default strict (412)
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (let* ((stamp (get-universal-time))
             (url (format nil "http://example.org/lenient~d" stamp))
             (lookup (format nil "/fhir/CodeSystem/$lookup?system=~a&code=m"
                             url))
             (created '()))
        (ensure-server)
        (flet ((post (body)
                 (multiple-value-bind (status rbody)
                     (curl-rest "POST" "/fhir/CodeSystem" body)
                   (when (= 201 status)
                     (push (%body-id rbody) created))
                   status)))
          (let ((tenant (gethash "r4" fhirabend::*tenants*)))
            ;; force the strict default: the tenant may carry a terminology.json
            (setf (fhirabend::tenant-term-version-preference tenant)
                  :strict
                  (fhirabend::tenant-term-version-pins tenant) nil)
            (unwind-protect
                 (progn
                   (is (= 201 (post (format nil "{\"resourceType\":\"CodeSystem\",\"url\":\"~a\",\"version\":\"1.0.0\",\"status\":\"active\",\"content\":\"complete\",\"concept\":[{\"code\":\"m\",\"display\":\"MixSemver\"}]}" url))))
                   (is (= 201 (post (format nil "{\"resourceType\":\"CodeSystem\",\"url\":\"~a\",\"version\":\"2023-05-01\",\"status\":\"active\",\"content\":\"complete\",\"concept\":[{\"code\":\"m\",\"display\":\"MixDate\"}]}" url))))
                   ;; default: strict, refuse to guess
                   (is (= 412 (curl-rest "GET" lookup)))
                   ;; prefer-latest-loaded: the second-loaded version answers
                   (setf (fhirabend::tenant-term-version-preference
                          tenant)
                         :prefer-latest-loaded)
                   (multiple-value-bind (status body)
                       (curl-rest "GET" lookup)
                     (is (= 200 status))
                     (is (search "\"valueString\":\"MixDate\"" body)))
                   ;; a per-system pin overrides the preference
                   (let ((pins (make-hash-table :test #'equal)))
                     (setf (gethash url pins) "1.0.0")
                     (setf (fhirabend::tenant-term-version-pins tenant)
                           pins))
                   (multiple-value-bind (status body)
                       (curl-rest "GET" lookup)
                     (is (= 200 status))
                     (is (search "\"valueString\":\"MixSemver\"" body)))
                   ;; a pin naming an unloaded version means unknown
                   ;; system, in strict mode too
                   (setf (fhirabend::tenant-term-version-preference
                          tenant)
                         :strict)
                   (setf (gethash url
                                  (fhirabend::tenant-term-version-pins
                                   tenant))
                         "9.9.9")
                   (is (= 404 (curl-rest "GET" lookup)))
                   ;; explicit piped version is never affected
                   (multiple-value-bind (status body)
                       (curl-rest
                        "GET"
                        (format nil "/fhir/CodeSystem/$lookup?system=~a%7C2023-05-01&code=m" url))
                     (is (= 200 status))
                     (is (search "\"valueString\":\"MixDate\"" body))))
              (setf (fhirabend::tenant-term-version-preference tenant)
                    :strict)
              (setf (fhirabend::tenant-term-version-pins tenant) nil)
              (dolist (id created)
                (curl-rest "DELETE"
                           (format nil "/fhir/CodeSystem/~a" id)))))))))

(defun %expand-body (url)
  (multiple-value-bind (status body)
      (curl-rest "GET" (format nil "/fhir/ValueSet/$expand?url=~a"
                               (url-encode url)))
    (is (= 200 status))
    body))

(defun %vs-code-result (vs-url system code)
  (let ((body (nth-value
               1 (curl-rest
                  "GET"
                  (format nil "/fhir/ValueSet/$validate-code?url=~a&system=~a&code=~a"
                          (url-encode vs-url) (url-encode system)
                          (url-encode code))))))
    ;; undecided is a true result with a message; a rejection is a
    ;; false result, also with one
    (cond ((not (search "\"name\":\"result\",\"valueBoolean\":true" body))
           :out)
          ((search "\"name\":\"message\"" body) :undecided)
          (t :in))))

(deftest test-end-to-end-version-pin-fallback ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (let* ((stamp (get-universal-time))
             (cs-url (format nil "http://example.org/pincs~d" stamp))
             (gone-url (format nil "http://example.org/pingone~d" stamp))
             (vs-pinned (format nil "http://example.org/pinvs~d" stamp))
             (vs-loaded (format nil "http://example.org/pinvsok~d" stamp))
             (vs-gone (format nil "http://example.org/pinvsgone~d" stamp))
             (vs-import (format nil "http://example.org/pinvsimp~d" stamp))
             (tenant (gethash "r4" fhirabend::*tenants*))
             (created '()))
        (ensure-server)
        ;; the strict default suffices: two semver versions are comparable,
        ;; so the fallback picks the later one
        (setf (fhirabend::tenant-term-version-preference tenant) :strict
              (fhirabend::tenant-term-version-pins tenant) nil)
        (labels ((post (type body)
                   (multiple-value-bind (status rbody)
                       (curl-rest "POST" (format nil "/fhir/~a" type) body)
                     (when (= 201 status)
                       (push (cons type (%body-id rbody)) created))
                     status))
                 (vs (url include)
                   (post "ValueSet"
                         (format nil "{\"resourceType\":\"ValueSet\",\"url\":\"~a\",\"status\":\"active\",\"compose\":{\"include\":[~a]}}"
                                 url include))))
          (unwind-protect
               (progn
                 (is (= 201 (post "CodeSystem"
                                  (format nil "{\"resourceType\":\"CodeSystem\",\"url\":\"~a\",\"version\":\"1.0.0\",\"status\":\"active\",\"content\":\"complete\",\"concept\":[{\"code\":\"a\",\"display\":\"Alpha\"}]}" cs-url))))
                 (is (= 201 (post "CodeSystem"
                                  (format nil "{\"resourceType\":\"CodeSystem\",\"url\":\"~a\",\"version\":\"2.0.0\",\"status\":\"active\",\"content\":\"complete\",\"concept\":[{\"code\":\"a\",\"display\":\"Alpha2\"},{\"code\":\"b\",\"display\":\"Beta\"}]}" cs-url))))
                 (is (= 201 (vs vs-pinned
                                (format nil "{\"system\":\"~a\",\"version\":\"3.0.0\"}" cs-url))))
                 (is (= 201 (vs vs-loaded
                                (format nil "{\"system\":\"~a\",\"version\":\"1.0.0\"}" cs-url))))
                 (is (= 201 (vs vs-gone
                                (format nil "{\"system\":\"~a\",\"version\":\"1.0.0\"}" gone-url))))
                 (is (= 201 (vs vs-import
                                (format nil "{\"valueSet\":[\"~a\"]}" vs-pinned))))
                 ;; the pin names 3.0.0, the tenant holds 1.0.0 and 2.0.0: the
                 ;; include decides over 2.0.0, the answer names both
                 (let ((body (%expand-body vs-pinned)))
                   (is (search "\"total\":2" body))
                   (is (search (format nil "used-codesystem\",\"valueUri\":\"~a|2.0.0\"" cs-url)
                               body))
                   (is (search (format nil "warning-version-pin-substituted\",\"valueUri\":\"~a|3.0.0\"" cs-url)
                               body))
                   (is (not (search "valueset-unclosed" body))))
                 ;; and the verdict is a real one, on both transports
                 (is (eq :in (%vs-code-result vs-pinned cs-url "b")))
                 (is (eq :out (%vs-code-result vs-pinned cs-url "zzz")))
                 (is (eq :in (fhirabend::%schematicl-membership
                              vs-pinned cs-url "b")))
                 (is (eq :out (fhirabend::%schematicl-membership
                               vs-pinned cs-url "zzz")))
                 ;; an import one level up asks the same question
                 (let ((body (%expand-body vs-import)))
                   (is (search "\"total\":2" body))
                   (is (search (format nil "warning-version-pin-substituted\",\"valueUri\":\"~a|3.0.0\"" cs-url)
                               body)))
                 (is (eq :in (fhirabend::%schematicl-membership
                              vs-import cs-url "b")))
                 (is (eq :out (fhirabend::%schematicl-membership
                               vs-import cs-url "zzz")))
                 ;; a loaded pin is untouched: 1.0.0's single concept, no
                 ;; substitution reported
                 (let ((body (%expand-body vs-loaded)))
                   (is (search "\"total\":1" body))
                   (is (search (format nil "used-codesystem\",\"valueUri\":\"~a|1.0.0\"" cs-url)
                               body))
                   (is (not (search "warning-version-pin-substituted" body))))
                 ;; with no loaded version at all the fallback stops: unclosed
                 ;; and undecidable
                 (let ((body (%expand-body vs-gone)))
                   (is (search "\"total\":0" body))
                   (is (search "valueset-unclosed" body))
                   (is (search (format nil "excluded-system\",\"valueUri\":\"~a\"" gone-url)
                               body))
                   (is (not (search "warning-version-pin-substituted" body))))
                 (is (eq :undecided (%vs-code-result vs-gone gone-url "a")))
                 (is (eq :unknown (fhirabend::%schematicl-membership
                                   vs-gone gone-url "a")))
                 ;; a tenant pin wins over the newest loaded version
                 (let ((pins (make-hash-table :test #'equal)))
                   (setf (gethash cs-url pins) "1.0.0")
                   (setf (fhirabend::tenant-term-version-pins tenant) pins))
                 (let ((body (%expand-body vs-pinned)))
                   (is (search "\"total\":1" body))
                   (is (search (format nil "used-codesystem\",\"valueUri\":\"~a|1.0.0\"" cs-url)
                               body))
                   (is (search (format nil "warning-version-pin-substituted\",\"valueUri\":\"~a|3.0.0\"" cs-url)
                               body))))
            (setf (fhirabend::tenant-term-version-pins tenant) nil)
            (dolist (entry created)
              (curl-rest "DELETE" (format nil "/fhir/~a/~a"
                                          (car entry) (cdr entry)))))))))

(deftest test-end-to-end-tx-ecosystem ()
  ;; the HL7 tx-ecosystem version suites, run against the GET
  ;; terminology API; only failures outside the baseline fail the run
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED — PostgreSQL not reachable")
      (progn
        (ensure-server)
        ;; sweep fixtures (and their term rows) left by a crashed run
        (postmodern:with-connection fhirabend::*db-spec*
          (dolist (row (postmodern:query
                        "SELECT j->>'url', COALESCE(j->>'version','')
                         FROM r4.codesystem
                         WHERE j->>'url' LIKE 'http://hl7.org/fhir/test/%'"))
            (fhirabend::%remove-term-system (first row) (second row)))
          (dolist (table '("codesystem" "valueset"))
            (postmodern:query
             (format nil "DELETE FROM r4.~a WHERE j->>'url' ~
                          LIKE 'http://hl7.org/fhir/test/%'" table))))
        (fhirabend:compile-terminology)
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

(defun %subsumes-outcome (url a b &optional version)
  (multiple-value-bind (status body)
      (curl-rest "GET" (format nil "/fhir/CodeSystem/$subsumes?system=~a&codeA=~a&codeB=~a~@[&version=~a~]"
                               url a b version))
    (is (= 200 status))
    (let ((pos (search "\"valueCode\":\"" body)))
      (when pos
        (subseq body (+ pos 13)
                (position #\" body :start (+ pos 13)))))))

(deftest test-end-to-end-subsumes ()
  ;; CodeSystem/$subsumes: tree systems answer from preorder
  ;; intervals, DAG systems from ancestor closures
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED — PostgreSQL not reachable")
      (let* ((stamp (get-universal-time))
             (cs-url (format nil "http://example.org/cs-sub~d" stamp))
             (dag-url (format nil "http://example.org/dag~d" stamp)))
        (ensure-server)
        ;; tree: a > (a1 > a1x, a2); b
        (is (= 201 (curl-rest "POST" "/fhir/CodeSystem"
                              (format nil "{\"resourceType\":\"CodeSystem\",\"url\":\"~a\",\"name\":\"SubCS\",\"status\":\"active\",\"content\":\"complete\",\"concept\":[{\"code\":\"a\",\"concept\":[{\"code\":\"a1\",\"concept\":[{\"code\":\"a1x\"}]},{\"code\":\"a2\"}]},{\"code\":\"b\"}]}" cs-url))))
        (is (equal "subsumes" (%subsumes-outcome cs-url "a" "a1x")))
        (is (equal "subsumed-by" (%subsumes-outcome cs-url "a1x" "a")))
        (is (equal "equivalent" (%subsumes-outcome cs-url "a" "a")))
        (is (equal "not-subsumed" (%subsumes-outcome cs-url "a1" "b")))
        (is (= 404 (curl-rest "GET" (format nil "/fhir/CodeSystem/$subsumes?system=~a&codeA=a&codeB=nope" cs-url))))
        (is (= 404 (curl-rest "GET" "/fhir/CodeSystem/$subsumes?system=http://example.org/no-such&codeA=a&codeB=b")))
        (is (= 400 (curl-rest "GET" (format nil "/fhir/CodeSystem/$subsumes?system=~a&codeA=a" cs-url))))
        ;; DAG diamond: top > (left, right) > bottom, multi-parent rows
        ;; written straight into the term tables
        (let ((sid (postmodern:with-connection fhirabend::*db-spec*
                     (postmodern:query
                      "INSERT INTO r4.term_uri (uri, version, name)
                       VALUES ($1, '1.0', 'Diamond') RETURNING id"
                      dag-url :single))))
          (postmodern:with-connection fhirabend::*db-spec*
            (dolist (c '("top" "left" "right" "bottom"))
              (postmodern:query
               "INSERT INTO r4.term_concept (system_id, code) VALUES ($1, $2)"
               sid c))
            (dolist (e '(("left" "top") ("right" "top")
                         ("bottom" "left") ("bottom" "right")))
              (postmodern:query
               "INSERT INTO r4.term_edge (system_id, child_code, parent_code)
                VALUES ($1, $2, $3)"
               sid (first e) (second e))))
          (is (plusp (fhirabend:compile-terminology)))
          (is (equal "subsumes" (%subsumes-outcome dag-url "top" "bottom")))
          (is (equal "subsumes" (%subsumes-outcome dag-url "left" "bottom")))
          (is (equal "subsumes" (%subsumes-outcome dag-url "right" "bottom")))
          (is (equal "subsumed-by" (%subsumes-outcome dag-url "bottom" "top")))
          (is (equal "not-subsumed" (%subsumes-outcome dag-url "left" "right")))
          (is (equal "equivalent" (%subsumes-outcome dag-url "top" "top" "1.0")))
          ;; the tree system still answers through intervals
          (is (equal "subsumes" (%subsumes-outcome cs-url "a" "a2")))
          (postmodern:with-connection fhirabend::*db-spec*
            (postmodern:query "DELETE FROM r4.term_edge WHERE system_id = $1" sid)
            (postmodern:query "DELETE FROM r4.term_concept WHERE system_id = $1" sid)
            (postmodern:query "DELETE FROM r4.term_uri WHERE id = $1" sid))
          (is (plusp (fhirabend:compile-terminology)))))))

(deftest test-end-to-end-snomed-loader ()
  ;; RF2 loader over the synthetic mini release: diamond subsumption,
  ;; edge filtering, preferred-term selection, edition version URI
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED — PostgreSQL not reachable")
      (progn
        (ensure-server)
        (multiple-value-bind (count version)
            (fhirabend:load-snomed
             (asdf:system-relative-pathname "fhirabend"
                                            "test/fixtures/rf2-mini/"))
          (is (= 9 count))              ; 8 active, 1 inactive
          (is (equal "http://snomed.info/sct/900000000000207008/version/20990101"
                     version))
          (is (plusp (fhirabend:compile-terminology)))
          (let ((sct "http://snomed.info/sct"))
            ;; diamond: top over bottom through both parents
            (is (equal "subsumes" (%subsumes-outcome sct "1000001" "1000004")))
            (is (equal "subsumes" (%subsumes-outcome sct "1000002" "1000004")))
            (is (equal "subsumed-by" (%subsumes-outcome sct "1000004" "1000001")))
            (is (equal "not-subsumed" (%subsumes-outcome sct "1000002" "1000003")))
            ;; inactive and stated-form is-a rows are not edges
            (is (equal "not-subsumed" (%subsumes-outcome sct "1000001" "1000006")))
            ;; pin by edition URI version
            (is (equal "subsumes" (%subsumes-outcome sct "1000001" "1000004"
                                                     (url-encode version))))
            ;; preferred US synonym is the display …
            (multiple-value-bind (status body)
                (curl-rest "GET" (format nil "/fhir/CodeSystem/$lookup?system=~a&code=1000001" sct))
              (is (= 200 status))
              (is (search "\"valueString\":\"Top\"" body)))
            ;; … GB-only preference falls back to the FSN
            (multiple-value-bind (status body)
                (curl-rest "GET" (format nil "/fhir/CodeSystem/$lookup?system=~a&code=1000006" sct))
              (is (= 200 status))
              (is (search "\"valueString\":\"Solo structure (fixture)\"" body)))
            ;; the inactive concept is loaded and reported inactive; its
            ;; display comes from the inactive FSN
            (multiple-value-bind (status body)
                (curl-rest "GET" (format nil "/fhir/CodeSystem/$lookup?system=~a&code=1000005" sct))
              (is (= 200 status))
              (is (search "\"valueString\":\"Retired structure (fixture)\""
                          body))
              (is (search "\"name\":\"inactive\"" body))
              (is (search "\"valueBoolean\":true" body)))
            (multiple-value-bind (status body)
                (curl-rest "GET" (format nil "/fhir/CodeSystem/$validate-code?url=~a&code=1000005" sct))
              (is (= 200 status))
              (is (search "\"name\":\"result\"" body))
              (is (search "\"valueBoolean\":true" body))
              (is (search "\"name\":\"inactive\"" body))
              (is (search "is inactive in" body))
              (is (search "\"severity\":\"warning\"" body)))
            ;; activeOnly=true turns that warning into a rejection, with the
            ;; reason named
            (multiple-value-bind (status body)
                (curl-rest "GET" (format nil "/fhir/CodeSystem/$validate-code?url=~a&code=1000005&activeOnly=true" sct))
              (is (= 200 status))
              (is (search "{\"name\":\"result\",\"valueBoolean\":false}" body))
              (is (search "is inactive in" body))
              (is (search "\"severity\":\"error\"" body)))
            ;; the ValueSet form answers the same: a member, and inactive
            (flet ((in-system-vs (query)
                     (multiple-value-bind (status body)
                         (curl-rest "GET" (format nil "/fhir/ValueSet/$validate-code?url=~a&system=~a&code=1000005~a"
                                                  (url-encode
                                                   (format nil "~a?fhir_vs" sct))
                                                  (url-encode sct) query))
                       (is (= 200 status))
                       (and (search "{\"name\":\"result\",\"valueBoolean\":true}"
                                    body)
                            t))))
              (is (in-system-vs ""))
              (is (not (in-system-vs "&activeOnly=true"))))
            ;; a code the release never had stays a definite no
            (multiple-value-bind (status body)
                (curl-rest "GET" (format nil "/fhir/CodeSystem/$validate-code?url=~a&code=1000099" sct))
              (is (= 200 status))
              (is (search "\"valueBoolean\":false" body)))
            ;; an inactive concept carries no is-a edges: no subsumption
            (is (equal "not-subsumed"
                       (%subsumes-outcome sct "1000001" "1000005")))
            ;; ECL E1 via implicit ValueSets
            (flet ((expand-total (vs-url)
                     (multiple-value-bind (status body)
                         (curl-rest "GET" (format nil "/fhir/ValueSet/$expand?url=~a"
                                                  (url-encode vs-url)))
                       (values status (fetch-total body) body))))
              (multiple-value-bind (status total)
                  (expand-total (format nil "~a?fhir_vs" sct))
                ;; the whole system, inactive concept included
                (is (= 200 status)) (is (= 9 total)))
              ;; the German preferred synonym from a language refset is a
              ;; designation, not the display
              (multiple-value-bind (status body)
                  (curl-rest "GET"
                             (format nil "/fhir/ValueSet/$expand?url=~a&displayLanguage=de"
                                      (url-encode
                                       (format nil "~a?fhir_vs" sct))))
                (is (= 200 status))
                (is (search "\"code\":\"1000001\",\"display\":\"Oberste Struktur\""
                            body))
                (is (search "\"code\":\"1000002\",\"display\":\"Left\"" body)))
              (multiple-value-bind (status total body)
                  (expand-total (format nil "~a?fhir_vs" sct))
                (declare (ignore total))
                (is (= 200 status))
                (is (search "\"code\":\"1000001\",\"display\":\"Top\"" body)))
              (multiple-value-bind (status total)
                  (expand-total (format nil "~a?fhir_vs=isa/1000001" sct))
                (is (= 200 status)) (is (= 4 total)))
              (multiple-value-bind (status total)
                  (expand-total (format nil "~a?fhir_vs=ecl/<<1000001" sct))
                (is (= 200 status)) (is (= 4 total)))
              (multiple-value-bind (status total)
                  (expand-total (format nil "~a?fhir_vs=ecl/<1000001" sct))
                (is (= 200 status)) (is (= 3 total)))
              (multiple-value-bind (status total)
                  (expand-total (format nil "~a?fhir_vs=ecl/>1000004" sct))
                (is (= 200 status)) (is (= 3 total)))
              (multiple-value-bind (status total)
                  (expand-total (format nil "~a?fhir_vs=ecl/1000002 OR 1000003" sct))
                (is (= 200 status)) (is (= 2 total)))
              (multiple-value-bind (status total body)
                  (expand-total (format nil "~a?fhir_vs=ecl/<<1000001 MINUS <<1000002" sct))
                (is (= 200 status)) (is (= 2 total))
                (is (search "\"code\":\"1000003\"" body))
                (is (null (search "\"code\":\"1000004\"" body))))
              ;; mixed operators without parentheses are ambiguous
              (is (= 400 (curl-rest "GET" (format nil "/fhir/ValueSet/$expand?url=~a"
                                                  (url-encode (format nil "~a?fhir_vs=ecl/1000002 OR 1000003 MINUS 1000002" sct))))))
              ;; …parenthesized they are fine
              (multiple-value-bind (status total)
                  (expand-total (format nil "~a?fhir_vs=ecl/(1000002 OR 1000003) MINUS 1000002" sct))
                (is (= 200 status)) (is (= 1 total)))
              ;; E2: refset membership (^ and ?fhir_vs=refset/)
              (multiple-value-bind (status total)
                  (expand-total (format nil "~a?fhir_vs=refset/4000001" sct))
                (is (= 200 status)) (is (= 2 total)))
              (multiple-value-bind (status total)
                  (expand-total (format nil "~a?fhir_vs=ecl/^4000001" sct))
                (is (= 200 status)) (is (= 2 total)))
              (multiple-value-bind (status total)
                  (expand-total (format nil "~a?fhir_vs=ecl/<<1000001 AND ^4000001" sct))
                (is (= 200 status)) (is (= 2 total)))
              ;; E2: attribute refinements over term_rel
              (multiple-value-bind (status total body)
                  (expand-total (format nil "~a?fhir_vs=ecl/<<1000001 : 6000001 = 1000006" sct))
                (is (= 200 status)) (is (= 1 total))
                (is (search "\"code\":\"1000004\"" body)))
              (multiple-value-bind (status total)
                  (expand-total (format nil "~a?fhir_vs=ecl/<<1000001 : 6000001 = <<1000001" sct))
                (is (= 200 status)) (is (= 2 total)))
              (multiple-value-bind (status total)
                  (expand-total (format nil "~a?fhir_vs=ecl/<<1000001 : 6000001 = *" sct))
                (is (= 200 status)) (is (= 3 total)))
              ;; ungrouped pair: any relationships may satisfy them
              (multiple-value-bind (status total)
                  (expand-total (format nil "~a?fhir_vs=ecl/<<1000001 : 6000001 = 1000001, 6000002 = 1000006" sct))
                (is (= 200 status)) (is (= 2 total)))
              ;; grouped pair: one RF2 group must satisfy both, so only left
              ;; qualifies
              (multiple-value-bind (status total body)
                  (expand-total (format nil "~a?fhir_vs=ecl/<<1000001 : { 6000001 = 1000001, 6000002 = 1000006 }" sct))
                (is (= 200 status)) (is (= 1 total))
                (is (search "\"code\":\"1000002\"" body)))
              ;; unsupported syntax answers a named 501, not a syntax error
              (is (= 501 (curl-rest "GET" (format nil "/fhir/ValueSet/$expand?url=~a"
                                                  (url-encode (format nil "~a?fhir_vs=ecl/<<1000001 : [1..2] 6000001 = *" sct))))))
              (is (= 501 (curl-rest "GET" (format nil "/fhir/ValueSet/$expand?url=~a"
                                                  (url-encode (format nil "~a?fhir_vs=ecl/1000004 . 6000001" sct)))))))
            ;; implicit ValueSet in $validate-code
            (multiple-value-bind (status body)
                (curl-rest "GET" (format nil "/fhir/ValueSet/$validate-code?url=~a&system=~a&code=1000004"
                                         (url-encode (format nil "~a?fhir_vs=ecl/<<1000001" sct)) sct))
              (is (= 200 status))
              (is (search "\"valueBoolean\":true" body)))
            ;; the cached bitset must not survive a recompile: grow the
            ;; hierarchy, recompile, expand again
            (flet ((isa-total ()
                     (multiple-value-bind (status body)
                         (curl-rest "GET" (format nil "/fhir/ValueSet/$expand?url=~a"
                                                  (url-encode (format nil "~a?fhir_vs=ecl/<<1000001" sct))))
                       (is (= 200 status))
                       (fetch-total body))))
              (is (= 4 (isa-total)))    ; warm the cache
              (postmodern:with-connection fhirabend::*db-spec*
                ;; by version, not uri alone: a real SNOMED CT release adds
                ;; further rows for the system
                (let ((sid (postmodern:query
                            "SELECT id FROM r4.term_uri
                             WHERE uri = 'http://snomed.info/sct'
                               AND version = $1"
                            version :single)))
                  (postmodern:query
                   "INSERT INTO r4.term_concept (system_id, code, display)
                    VALUES ($1, '1000007', 'Grafted')" sid)
                  (postmodern:query
                   "INSERT INTO r4.term_edge (system_id, child_code, parent_code)
                    VALUES ($1, '1000007', '1000004')" sid)))
              (is (plusp (fhirabend:compile-terminology)))
              (is (= 5 (isa-total))))
            ;; stored ValueSet with an ECL constraint filter
            (let ((vs-url (format nil "http://example.org/vs-ecl~d"
                                  (get-universal-time))))
              (is (= 201 (curl-rest "POST" "/fhir/ValueSet"
                                    (format nil "{\"resourceType\":\"ValueSet\",\"url\":\"~a\",\"status\":\"active\",\"compose\":{\"include\":[{\"system\":\"~a\",\"filter\":[{\"property\":\"constraint\",\"op\":\"=\",\"value\":\"<<1000001 MINUS 1000004\"}]}]}}"
                                            vs-url sct))))
              (multiple-value-bind (status body)
                  (curl-rest "GET" (format nil "/fhir/ValueSet/$expand?url=~a" vs-url))
                (is (= 200 status))
                ;; top, left, right and the grafted concept; 1000004 excluded
                (is (= 4 (fetch-total body))))))
          (postmodern:with-connection fhirabend::*db-spec*
            (fhirabend::%remove-term-system "http://snomed.info/sct"
                                            version))
          (is (plusp (fhirabend:compile-terminology)))))))

(defun %expand-total (url)
  (multiple-value-bind (status body)
      (curl-rest "GET" (format nil "/fhir/ValueSet/$expand?url=~a"
                               (url-encode url)))
    (is (= 200 status))
    (let ((pos (search "\"total\":" body)))
      (when pos
        (parse-integer body :start (+ pos 8) :junk-allowed t)))))

(deftest test-end-to-end-per-system-compile ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED — PostgreSQL not reachable")
      (let* ((stamp (get-universal-time))
             (cs-url (format nil "http://example.org/ps~d" stamp))
             (renamed-url (format nil "http://example.org/ps-renamed~d" stamp))
             (vs-url (format nil "http://example.org/ps-vs~d" stamp))
             (id nil))
        (ensure-server)
        ;; compile a full index from the already populated term tables
        (is (plusp (fhirabend:compile-terminology)))
        (let ((full fhirabend::*full-compiles*)
              (per fhirabend::*system-compiles*))
          (flet ((no-full-compile (label)
                   (is (= full fhirabend::*full-compiles*))
                   (is (< per fhirabend::*system-compiles*))
                   (setf per fhirabend::*system-compiles*)
                   label))
            ;; POST: a brand-new system takes a fresh range at the end
            (multiple-value-bind (status body)
                (curl-rest "POST" "/fhir/CodeSystem"
                           (format nil "{\"resourceType\":\"CodeSystem\",\"url\":\"~a\",\"name\":\"PerSystem\",\"status\":\"active\",\"content\":\"complete\",\"concept\":[{\"code\":\"a\",\"display\":\"Alpha\",\"concept\":[{\"code\":\"a1\",\"display\":\"Alpha One\"},{\"code\":\"a2\"}]},{\"code\":\"b\",\"display\":\"Beta\"}]}"
                                   cs-url))
              (is (= 201 status))
              (setf id (%body-id body)))
            (no-full-compile "POST")
            (multiple-value-bind (status body)
                (curl-rest "GET" (format nil "/fhir/CodeSystem/$lookup?system=~a&code=a1"
                                         (url-encode cs-url)))
              (is (= 200 status))
              (is (search "\"valueString\":\"Alpha One\"" body)))
            (is (equal "subsumes" (%subsumes-outcome (url-encode cs-url) "a" "a1")))
            (is (= 201 (curl-rest "POST" "/fhir/ValueSet"
                                  (format nil "{\"resourceType\":\"ValueSet\",\"url\":\"~a\",\"status\":\"active\",\"compose\":{\"include\":[{\"system\":\"~a\",\"filter\":[{\"property\":\"concept\",\"op\":\"is-a\",\"value\":\"a\"}]}]}}"
                                          vs-url cs-url))))
            (is (= 3 (%expand-total vs-url)))    ; a, a1, a2
            ;; PUT: one added code and a1 moved under b
            (is (= 200 (curl-rest "PUT" (format nil "/fhir/CodeSystem/~a" id)
                                  (format nil "{\"resourceType\":\"CodeSystem\",\"url\":\"~a\",\"name\":\"PerSystem\",\"status\":\"active\",\"content\":\"complete\",\"concept\":[{\"code\":\"a\",\"display\":\"Alpha\",\"concept\":[{\"code\":\"a2\"}]},{\"code\":\"b\",\"display\":\"Beta\",\"concept\":[{\"code\":\"a1\",\"display\":\"Alpha One\"},{\"code\":\"c\",\"display\":\"Gamma\"}]}]}"
                                          cs-url))))
            (no-full-compile "PUT")
            (multiple-value-bind (status body)
                (curl-rest "GET" (format nil "/fhir/CodeSystem/$lookup?system=~a&code=c"
                                         (url-encode cs-url)))
              (is (= 200 status))
              (is (search "\"valueString\":\"Gamma\"" body)))
            ;; the moved subtree answers under its new parent only
            (is (equal "subsumes" (%subsumes-outcome (url-encode cs-url) "b" "a1")))
            (is (equal "not-subsumed" (%subsumes-outcome (url-encode cs-url) "a" "a1")))
            (is (= 2 (%expand-total vs-url)))    ; a, a2
            ;; PUT that renames the canonical: old slice cleared, new one built
            (is (= 200 (curl-rest "PUT" (format nil "/fhir/CodeSystem/~a" id)
                                  (format nil "{\"resourceType\":\"CodeSystem\",\"url\":\"~a\",\"name\":\"PerSystem\",\"status\":\"active\",\"content\":\"complete\",\"concept\":[{\"code\":\"a\",\"display\":\"Alpha\"},{\"code\":\"z\",\"display\":\"Zeta\"}]}"
                                          renamed-url))))
            (no-full-compile "renaming PUT")
            (is (= 404 (curl-rest "GET" (format nil "/fhir/CodeSystem/$lookup?system=~a&code=a"
                                                (url-encode cs-url)))))
            (multiple-value-bind (status body)
                (curl-rest "GET" (format nil "/fhir/CodeSystem/$lookup?system=~a&code=z"
                                         (url-encode renamed-url)))
              (is (= 200 status))
              (is (search "\"valueString\":\"Zeta\"" body)))
            ;; DELETE: the range goes empty, again without a full compile
            (is (= 204 (curl-rest "DELETE" (format nil "/fhir/CodeSystem/~a" id))))
            (no-full-compile "DELETE")
            (is (= 404 (curl-rest "GET" (format nil "/fhir/CodeSystem/$lookup?system=~a&code=z"
                                                (url-encode renamed-url)))))
            ;; and the rest of the terminology is still there
            (is (= 200 (curl-rest "GET" (format nil "/fhir/ValueSet/$expand?url=~a"
                                                (url-encode vs-url))))))))))

(deftest test-end-to-end-ucum ()
  ;; http://unitsofmeasure.org answers from the schematicl UCUM engine;
  ;; the system is never loaded, so each request takes the miss path
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (let ((ucum (url-encode "http://unitsofmeasure.org")))
        (ensure-server)
        (is (plusp (fhirabend:compile-terminology)))
        ;; $validate-code: a well-formed term validates ...
        (multiple-value-bind (status body)
            (curl-rest "GET" (format nil "/fhir/CodeSystem/$validate-code?url=~a&code=~a"
                                     ucum (url-encode "mg/dL")))
          (is (= 200 status))
          (is (search "\"valueBoolean\":true" body))
          ;; the canonical form is the display a unit term has
          (is (equal "m-3.g" (fetch-json-string "valueString" body))))
        ;; ... and a malformed one does not, with the engine's message
        (multiple-value-bind (status body)
            (curl-rest "GET" (format nil "/fhir/CodeSystem/$validate-code?url=~a&code=~a"
                                     ucum (url-encode "bogus^^")))
          (is (= 200 status))
          (is (search "\"valueBoolean\":false" body))
          (is (search "\"name\":\"message\"" body))
          (is (search "bogus is not a unit" body)))
        ;; $lookup answers the canonical form as the display
        (multiple-value-bind (status body)
            (curl-rest "GET" (format nil "/fhir/CodeSystem/$lookup?system=~a&code=~a"
                                     ucum (url-encode "mm[Hg]")))
          (is (= 200 status))
          (is (search "\"valueString\":\"UCUM\"" body))
          (is (search "\"valueString\":\"m-1.s-2.g\"" body)))
        (is (= 404 (curl-rest "GET" (format nil "/fhir/CodeSystem/$lookup?system=~a&code=~a"
                                             ucum (url-encode "bogus^^")))))
        ;; an enumerated ValueSet over UCUM composes like any unloaded system
        (let ((enum "{\"resourceType\":\"ValueSet\",\"status\":\"active\",\"compose\":{\"include\":[{\"system\":\"http://unitsofmeasure.org\",\"concept\":[{\"code\":\"mg/dL\"},{\"code\":\"g/L\"}]}]}}"))
          (multiple-value-bind (status body)
              (curl-rest "POST" "/fhir/ValueSet/$expand"
                         (format nil "{\"resourceType\":\"Parameters\",\"parameter\":[{\"name\":\"valueSet\",\"resource\":~a}]}"
                                 enum))
            (is (= 200 status))
            (is (= 2 (fetch-total body)))))
        ;; a whole-system include cannot be enumerated and is refused by name
        (let ((whole "{\"resourceType\":\"ValueSet\",\"status\":\"active\",\"compose\":{\"include\":[{\"system\":\"http://unitsofmeasure.org\"}]}}"))
          (multiple-value-bind (status body)
              (curl-rest "POST" "/fhir/ValueSet/$expand"
                         (format nil "{\"resourceType\":\"Parameters\",\"parameter\":[{\"name\":\"valueSet\",\"resource\":~a}]}"
                                 whole))
            (is (= 400 status))
            (is (search "unitsofmeasure.org" body)))))))

(deftest test-ucum-without-terminology ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (let* ((tenant (fhirabend::%effective-tenant))
             (saved (fhirabend::tenant-term-index tenant))
             (ucum "http://unitsofmeasure.org"))
        (unwind-protect
             (fhirabend::with-tenant (tenant)
               (setf (fhirabend::tenant-term-index tenant) nil)
               (let ((answer (fhirabend::%term-lookup
                              (list (cons "system" ucum)
                                    (cons "code" "mg/dL")))))
                 (is (= 200 (getf answer :status)))
                 (is (search "\"valueString\":\"UCUM\"" (getf answer :body))))
               (let ((answer (fhirabend::%term-validate-code
                              "CodeSystem"
                              (list (cons "url" ucum)
                                    (cons "code" "mg/dL")))))
                 (is (search "\"valueBoolean\":true" (getf answer :body))))
               ;; a code system that does need content still says so
               (is (eql 404
                        (handler-case
                            (progn (fhirabend::%term-lookup
                                    (list (cons "system" "http://loinc.org")
                                          (cons "code" "718-7")))
                                   nil)
                          (fhirabend::fhir-error (e)
                            (fhirabend::fhir-error-status e))))))
          (setf (fhirabend::tenant-term-index tenant) saved)))))

(deftest test-prune-superseded-term-systems ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (let* ((tenant (fhirabend::%effective-tenant))
             (stamp (get-universal-time))
             (paired (format nil "http://example.org/stale~d" stamp))
             (lone (format nil "http://example.org/lone~d" stamp)))
        (fhirabend::with-tenant (tenant)
          (postmodern:with-connection fhirabend:*db-spec*
            (fhirabend::%ensure-uri paired "" "Stale" "active")
            (fhirabend::%ensure-uri paired "1.0.0" "Stale" "active")
            (fhirabend::%ensure-uri lone "" "Lone" "active"))
          (unwind-protect
               (let ((pruned (nth-value
                              1 (fhirabend:prune-superseded-term-systems))))
                 (is (member paired pruned :test #'equal))
                 (is (not (member lone pruned :test #'equal)))
                 (postmodern:with-connection fhirabend:*db-spec*
                   ;; the shadowed row is gone, the versioned one and
                   ;; the unshadowed one stay
                   (is (null (fhirabend::%term-uri-id paired "")))
                   (is (fhirabend::%term-uri-id paired "1.0.0"))
                   (is (fhirabend::%term-uri-id lone ""))))
            (postmodern:with-connection fhirabend:*db-spec*
              (fhirabend::%remove-term-system paired "1.0.0")
              (fhirabend::%remove-term-system lone "")))))))

(defun %post-parameters (path body)
  (curl-rest "POST" path body
             '("Content-Type: application/fhir+json")))

(deftest test-remote-terminology-shapes ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED — PostgreSQL not reachable")
      (let* ((stamp (get-universal-time))
             (cs-url (format nil "http://example.org/hcs~d" stamp))
             (vs-url (format nil "http://example.org/hvs~d" stamp)))
        (ensure-server)
        (is (= 201 (curl-rest "POST" "/fhir/CodeSystem"
                              (format nil "{\"resourceType\":\"CodeSystem\",\"url\":\"~a\",\"name\":\"HapiCS\",\"status\":\"active\",\"content\":\"complete\",\"concept\":[{\"code\":\"x1\",\"display\":\"Ex One\"}]}" cs-url))))
        (is (= 201 (curl-rest "POST" "/fhir/ValueSet"
                              (format nil "{\"resourceType\":\"ValueSet\",\"url\":\"~a\",\"status\":\"active\",\"compose\":{\"include\":[{\"system\":\"~a\"}]}}" vs-url cs-url))))
        (is (plusp (fhirabend:load-terminology)))
        ;; isCodeSystemSupported / fetchCodeSystem: a plain search with
        ;; _summary=false
        (multiple-value-bind (status body)
            (curl-rest "GET" (format nil "/fhir/CodeSystem?url=~a&_summary=false"
                                     (url-encode cs-url)))
          (is (= 200 status))
          (is (= 1 (fetch-total body))))
        ;; the projecting summary modes are refused by name
        (is (= 400 (curl-rest "GET" (format nil "/fhir/CodeSystem?url=~a&_summary=true"
                                             (url-encode cs-url)))))
        ;; CodeSystem/$validate-code, POST Parameters, uri-typed url
        (multiple-value-bind (status body)
            (%post-parameters
             "/fhir/CodeSystem/$validate-code"
             (format nil "{\"resourceType\":\"Parameters\",\"parameter\":[{\"name\":\"url\",\"valueUri\":\"~a\"},{\"name\":\"code\",\"valueString\":\"x1\"},{\"name\":\"display\",\"valueString\":\"Ex One\"}]}"
                     cs-url))
          (is (= 200 status))
          (is (search "\"valueBoolean\":true" body))
          (is (search "\"valueString\":\"Ex One\"" body)))
        ;; a rejection always names its reason: a remote validator passes
        ;; the message into its OperationOutcome
        (multiple-value-bind (status body)
            (%post-parameters
             "/fhir/CodeSystem/$validate-code"
             (format nil "{\"resourceType\":\"Parameters\",\"parameter\":[{\"name\":\"url\",\"valueUri\":\"~a\"},{\"name\":\"code\",\"valueString\":\"nope\"}]}"
                     cs-url))
          (is (= 200 status))
          (is (search "\"valueBoolean\":false" body))
          (is (search "\"name\":\"message\"" body))
          (is (search "nope" body)))
        ;; a right code with a wrong display: a warning in the issues
        ;; parameter, not a rejection
        (multiple-value-bind (status body)
            (%post-parameters
             "/fhir/CodeSystem/$validate-code"
             (format nil "{\"resourceType\":\"Parameters\",\"parameter\":[{\"name\":\"url\",\"valueUri\":\"~a\"},{\"name\":\"code\",\"valueString\":\"x1\"},{\"name\":\"display\",\"valueString\":\"Wrong\"}]}"
                     cs-url))
          (is (= 200 status))
          (is (search "\"valueBoolean\":true" body))
          (is (search "\"name\":\"issues\"" body))
          (is (search "\"severity\":\"warning\"" body)))
        ;; ValueSet/$validate-code: url, code and system together
        (multiple-value-bind (status body)
            (%post-parameters
             "/fhir/ValueSet/$validate-code"
             (format nil "{\"resourceType\":\"Parameters\",\"parameter\":[{\"name\":\"url\",\"valueUri\":\"~a\"},{\"name\":\"code\",\"valueString\":\"x1\"},{\"name\":\"system\",\"valueUri\":\"~a\"}]}"
                     vs-url cs-url))
          (is (= 200 status))
          (is (search "\"valueBoolean\":true" body)))
        (multiple-value-bind (status body)
            (%post-parameters
             "/fhir/ValueSet/$validate-code"
             (format nil "{\"resourceType\":\"Parameters\",\"parameter\":[{\"name\":\"url\",\"valueUri\":\"~a\"},{\"name\":\"code\",\"valueString\":\"nope\"},{\"name\":\"system\",\"valueUri\":\"~a\"}]}"
                     vs-url cs-url))
          (is (= 200 status))
          (is (search "\"valueBoolean\":false" body))
          (is (search "\"name\":\"message\"" body)))
        ;; the value set posted as a resource rather than named by url
        (multiple-value-bind (status body)
            (%post-parameters
             "/fhir/ValueSet/$validate-code"
             (format nil "{\"resourceType\":\"Parameters\",\"parameter\":[{\"name\":\"code\",\"valueString\":\"x1\"},{\"name\":\"system\",\"valueUri\":\"~a\"},{\"name\":\"valueSet\",\"resource\":{\"resourceType\":\"ValueSet\",\"status\":\"active\",\"compose\":{\"include\":[{\"system\":\"~a\"}]}}}]}"
                     cs-url cs-url))
          (is (= 200 status))
          (is (search "\"valueBoolean\":true" body)))
        ;; the HL7 validator's shape: the code as a Coding, the
        ;; CodeSystem named only by the coding's system
        (multiple-value-bind (status body)
            (%post-parameters
             "/fhir/CodeSystem/$validate-code"
             (format nil "{\"resourceType\":\"Parameters\",\"parameter\":[{\"name\":\"coding\",\"valueCoding\":{\"system\":\"~a\",\"code\":\"x1\",\"display\":\"Ex One\"}}]}"
                     cs-url))
          (is (= 200 status))
          (is (search "\"valueBoolean\":true" body))
          (is (search "\"valueString\":\"Ex One\"" body)))
        (multiple-value-bind (status body)
            (%post-parameters
             "/fhir/ValueSet/$validate-code"
             (format nil "{\"resourceType\":\"Parameters\",\"parameter\":[{\"name\":\"url\",\"valueUri\":\"~a\"},{\"name\":\"coding\",\"valueCoding\":{\"system\":\"~a\",\"code\":\"nope\"}}]}"
                     vs-url cs-url))
          (is (= 200 status))
          (is (search "\"valueBoolean\":false" body))
          (is (search "nope" body)))
        ;; a CodeableConcept is valid when any coding is, and the
        ;; value set may arrive inline beside it
        (multiple-value-bind (status body)
            (%post-parameters
             "/fhir/ValueSet/$validate-code"
             (format nil "{\"resourceType\":\"Parameters\",\"parameter\":[{\"name\":\"codeableConcept\",\"valueCodeableConcept\":{\"coding\":[{\"system\":\"~a\",\"code\":\"nope\"},{\"system\":\"~a\",\"code\":\"x1\"}]}},{\"name\":\"valueSet\",\"resource\":{\"resourceType\":\"ValueSet\",\"url\":\"~a\",\"status\":\"active\",\"compose\":{\"include\":[{\"system\":\"~a\"}]}}}]}"
                     cs-url cs-url vs-url cs-url))
          (is (= 200 status))
          (is (search "\"valueBoolean\":true" body)))
        (multiple-value-bind (status body)
            (%post-parameters
             "/fhir/ValueSet/$validate-code"
             (format nil "{\"resourceType\":\"Parameters\",\"parameter\":[{\"name\":\"url\",\"valueUri\":\"~a\"},{\"name\":\"codeableConcept\",\"valueCodeableConcept\":{\"coding\":[{\"system\":\"~a\",\"code\":\"nope\"},{\"system\":\"~a\",\"code\":\"gone\"}]}}]}"
                     vs-url cs-url cs-url))
          (is (= 200 status))
          (is (search "\"valueBoolean\":false" body))
          (is (search "nope" body)))
        ;; a system with no loaded content is unknown, which the HL7
        ;; validator reports as a warning, not as an unknown code
        (multiple-value-bind (status body)
            (%post-parameters
             "/fhir/CodeSystem/$validate-code"
             (format nil "{\"resourceType\":\"Parameters\",\"parameter\":[{\"name\":\"coding\",\"valueCoding\":{\"system\":\"http://example.org/never-loaded~d\",\"code\":\"1\"}}]}"
                     stamp))
          (is (= 200 status))
          (is (search "\"valueBoolean\":false" body))
          (is (search "\"name\":\"x-caused-by-unknown-system\"" body))
          (is (search "\"code\":\"not-found\"" body)))
        ;; CodeSystem/$lookup, POST form
        (multiple-value-bind (status body)
            (%post-parameters
             "/fhir/CodeSystem/$lookup"
             (format nil "{\"resourceType\":\"Parameters\",\"parameter\":[{\"name\":\"system\",\"valueUri\":\"~a\"},{\"name\":\"code\",\"valueString\":\"x1\"}]}"
                     cs-url))
          (is (= 200 status))
          (is (search "\"valueString\":\"Ex One\"" body)))
        ;; a coding whose system has no loaded concepts: membership is
        ;; undecided, not false, as in the write gate
        (let ((open-vs (format nil "http://example.org/hopen~d" stamp)))
          (is (= 201 (curl-rest "POST" "/fhir/ValueSet"
                                (format nil "{\"resourceType\":\"ValueSet\",\"url\":\"~a\",\"status\":\"active\",\"compose\":{\"include\":[{\"system\":\"http://example.org/never-loaded\"}]}}" open-vs))))
          (multiple-value-bind (status body)
              (%post-parameters
               "/fhir/ValueSet/$validate-code"
               (format nil "{\"resourceType\":\"Parameters\",\"parameter\":[{\"name\":\"url\",\"valueUri\":\"~a\"},{\"name\":\"code\",\"valueString\":\"whatever\"},{\"name\":\"system\",\"valueUri\":\"http://example.org/never-loaded\"}]}"
                       open-vs))
            (is (= 200 status))
            (is (search "\"valueBoolean\":true" body))
            (is (search "not decided" body))
            (is (search "\"severity\":\"warning\"" body))))
        ;; CodeSystem/$subsumes, POST form
        (multiple-value-bind (status body)
            (%post-parameters
             "/fhir/CodeSystem/$subsumes"
             (format nil "{\"resourceType\":\"Parameters\",\"parameter\":[{\"name\":\"system\",\"valueUri\":\"~a\"},{\"name\":\"codeA\",\"valueCode\":\"x1\"},{\"name\":\"codeB\",\"valueCode\":\"x1\"}]}"
                     cs-url))
          (is (= 200 status))
          (is (search "\"valueCode\":\"equivalent\"" body))))))

(defun %vc-body (url code &optional system)
  (curl-rest "GET"
             (format nil "/fhir/ValueSet/$validate-code?url=~a&code=~a~@[&system=~a~]"
                     url code system)))

(deftest test-end-to-end-valueset-imports ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED: PostgreSQL not reachable")
      (let* ((stamp (get-universal-time))
             (cs-url (format nil "http://example.org/ics~d" stamp))
             (inner (format nil "http://example.org/inner~d" stamp))
             (outer (format nil "http://example.org/outer~d" stamp))
             (narrow (format nil "http://example.org/narrow~d" stamp))
             (dangling (format nil "http://example.org/dangling~d" stamp))
             (loop-a (format nil "http://example.org/loopa~d" stamp))
             (loop-b (format nil "http://example.org/loopb~d" stamp))
             (unloaded-vs (format nil "http://example.org/unl~d" stamp))
             (absent "http://example.org/no-such-valueset")
             (other-system "http://example.org/another-unloaded"))
        (ensure-server)
        (flet ((post-vs (url compose)
                 (is (= 201 (curl-rest
                             "POST" "/fhir/ValueSet"
                             (format nil "{\"resourceType\":\"ValueSet\",\"url\":\"~a\",\"status\":\"active\",\"compose\":~a}"
                                     url compose))))))
          (is (= 201 (curl-rest
                      "POST" "/fhir/CodeSystem"
                      (format nil "{\"resourceType\":\"CodeSystem\",\"url\":\"~a\",\"name\":\"ImportCS\",\"status\":\"active\",\"content\":\"complete\",\"concept\":[{\"code\":\"a1\",\"display\":\"A One\"},{\"code\":\"a2\",\"display\":\"A Two\"},{\"code\":\"b\",\"display\":\"Bee\"}]}"
                              cs-url))))
          (post-vs inner (format nil "{\"include\":[{\"system\":\"~a\",\"concept\":[{\"code\":\"a1\"},{\"code\":\"a2\"}]}]}"
                                 cs-url))
          ;; an include that is nothing but an import
          (post-vs outer (format nil "{\"include\":[{\"valueSet\":[\"~a\"]}]}"
                                 inner))
          ;; system arm AND import in one include: they intersect
          (post-vs narrow (format nil "{\"include\":[{\"system\":\"~a\",\"concept\":[{\"code\":\"a2\"},{\"code\":\"b\"}],\"valueSet\":[\"~a\"]}]}"
                                  cs-url inner))
          ;; an import nothing resolves
          (post-vs dangling (format nil "{\"include\":[{\"valueSet\":[\"~a\"]}]}"
                                    absent))
          ;; a cycle: each imports the other
          (post-vs loop-a (format nil "{\"include\":[{\"valueSet\":[\"~a\"]}]}"
                                  loop-b))
          (post-vs loop-b (format nil "{\"include\":[{\"valueSet\":[\"~a\"]}]}"
                                  loop-a))
          ;; a whole-system include over a system with no content
          (post-vs unloaded-vs
                   "{\"include\":[{\"system\":\"http://example.org/never-loaded-either\"}]}"))
        ;; the import is expanded, not ignored
        (multiple-value-bind (status body) (%vc-body outer "a1" cs-url)
          (is (= 200 status))
          (is (search "\"valueBoolean\":true" body)))
        (multiple-value-bind (status body) (%vc-body outer "b" cs-url)
          (is (= 200 status))
          (is (search "\"valueBoolean\":false" body)))
        ;; the arms of one include intersect: a2 is in both, b only in
        ;; the system arm, a1 only in the import
        (multiple-value-bind (status body) (%vc-body narrow "a2" cs-url)
          (is (= 200 status))
          (is (search "\"valueBoolean\":true" body)))
        (dolist (code '("a1" "b"))
          (multiple-value-bind (status body) (%vc-body narrow code cs-url)
            (is (= 200 status))
            (is (search "\"valueBoolean\":false" body))))
        ;; $expand over an importing ValueSet
        (multiple-value-bind (status body)
            (curl-rest "GET" (format nil "/fhir/ValueSet/$expand?url=~a"
                                     outer))
          (is (= 200 status))
          (is (= 2 (fetch-total body)))
          (is (search "\"code\":\"a1\"" body))
          (is (null (search "\"code\":\"b\"" body))))
        (multiple-value-bind (status body)
            (curl-rest "GET" (format nil "/fhir/ValueSet/$expand?url=~a"
                                     narrow))
          (is (= 200 status))
          (is (= 1 (fetch-total body)))
          (is (search "\"code\":\"a2\"" body)))
        ;; an import that resolves nowhere is unclosed, not empty:
        ;; membership is undecidable, not false
        (multiple-value-bind (status body)
            (curl-rest "GET" (format nil "/fhir/ValueSet/$expand?url=~a"
                                     dangling))
          (is (= 200 status))
          (is (= 0 (fetch-total body)))
          (is (search "valueset-unclosed" body))
          (is (search "\"excluded-valueset\"" body))
          (is (search absent body)))
        (multiple-value-bind (status body) (%vc-body dangling "a1" cs-url)
          (is (= 200 status))
          (is (search "\"valueBoolean\":true" body))
          (is (search "not decided" body))
          (is (search "\"severity\":\"warning\"" body)))
        ;; a cycle ends at the import depth bound, also undecidable
        (multiple-value-bind (status body)
            (curl-rest "GET" (format nil "/fhir/ValueSet/$expand?url=~a"
                                     loop-a))
          (is (= 200 status))
          (is (search "valueset-unclosed" body)))
        (multiple-value-bind (status body) (%vc-body loop-a "a1" cs-url)
          (is (= 200 status))
          (is (search "\"valueBoolean\":true" body))
          (is (search "not decided" body)))
        ;; the compose names one system without content, the coding
        ;; another: membership is undecided, not false
        (multiple-value-bind (status body)
            (%vc-body unloaded-vs "whatever" other-system)
          (is (= 200 status))
          (is (search "\"valueBoolean\":true" body))
          (is (search "not decided" body)))
        ;; a coding whose own system is loaded stays decidable
        (multiple-value-bind (status body)
            (%vc-body unloaded-vs "a1" cs-url)
          (is (= 200 status))
          (is (search "\"valueBoolean\":false" body)))
        ;; the code without a system: the expansion places it
        (multiple-value-bind (status body) (%vc-body outer "a1")
          (is (= 200 status))
          (is (search "\"valueBoolean\":true" body)))
        (multiple-value-bind (status body) (%vc-body outer "b")
          (is (= 200 status))
          (is (search "\"valueBoolean\":false" body)))
        ;; $validate-code and the write gate answer the same
        (let ((tenant (fhirabend::%effective-tenant)))
          (fhirabend::with-tenant (tenant)
            (dolist (case (list (list outer cs-url "a1" :in)
                                (list outer cs-url "b" :out)
                                (list narrow cs-url "a2" :in)
                                (list narrow cs-url "b" :out)
                                ;; a code absent from a loaded system
                                ;; is a decided no, not a skip
                                (list outer cs-url "nosuch" :out)
                                (list dangling cs-url "a1" :undecidable)
                                (list unloaded-vs other-system "x"
                                      :undecidable)
                                (list unloaded-vs cs-url "a1" :out)
                                (list outer nil "a1" :in)
                                (list outer nil "b" :out)))
              (destructuring-bind (vs system code expected) case
                (multiple-value-bind (member-p checked-p)
                    (fhirabend::%vs-membership vs system code)
                  (is (eq expected
                          (cond ((not checked-p) :undecidable)
                                (member-p :in)
                                (t :out)))))))))
        ;; an import chain deeper than the bound is undecidable
        (is (<= 1 fhirabend::+valueset-import-depth+)))))

(deftest test-compile-drift-guard ()
  (let ((systems (make-array 4 :element-type '(unsigned-byte 32)
                               :initial-element 0))
        (codes (make-array 4 :initial-element nil))
        (displays (make-array 4 :initial-element nil))
        (entries (make-array 4 :element-type '(unsigned-byte 32)
                               :initial-element 0))
        (exits (make-array 4 :element-type '(unsigned-byte 32)
                             :initial-element 0))
        (ancestors (make-array 4 :initial-element nil)))
    (hu.dwim.stefil:signals fhirabend::term-compile-drift
      (fhirabend::%compile-system-slice
       0 0 2 '(("a" "A") ("b" "B") ("c" "C")) '()
       systems codes displays entries exits ancestors))
    ;; below the counted range the same rows build a slice
    (is (not (null (fhirabend::%compile-system-slice
                    0 0 4 '(("a" "A") ("b" "B") ("c" "C")) '()
                    systems codes displays entries exits ancestors))))
    (is (find "b" codes :test #'equal))))

(defun %recorded-count (sql &rest params)
  (postmodern:with-connection fhirabend::*db-spec*
    (first (first (fhirabend::%dynamic-query sql params)))))

(defun %add-concept-body (url code display &optional designations)
  (format nil "{\"resourceType\":\"Parameters\",\"parameter\":[~
               {\"name\":\"url\",\"valueUri\":\"~a\"},~
               {\"name\":\"code\",\"valueCode\":\"~a\"},~
               {\"name\":\"display\",\"valueString\":\"~a\"}~
               ~{,{\"name\":\"designation\",\"part\":[~
                    {\"name\":\"language\",\"valueCode\":\"~a\"},~
                    {\"name\":\"value\",\"valueString\":\"~a\"}]}~}]}"
          url code display
          (loop for (language . value) in designations
                append (list language value))))

(deftest test-end-to-end-add-concept ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (let* ((stamp (get-universal-time))
             (cs-url (format nil "http://example.org/owned~d" stamp))
             (other-url (format nil "http://example.org/unowned~d" stamp))
             (absent-url (format nil "http://example.org/absent~d" stamp))
             (vs-url (format nil "http://example.org/owned-vs~d" stamp))
             (reference nil))
        (ensure-server)
        (is (= 201 (curl-rest
                    "POST" "/fhir/CodeSystem"
                    (format nil "{\"resourceType\":\"CodeSystem\",\"url\":\"~a\",\"name\":\"OwnedCS\",\"status\":\"active\",\"content\":\"complete\",\"concept\":[{\"code\":\"a\",\"display\":\"Alpha\"}]}"
                            cs-url))))
        (is (= 201 (curl-rest
                    "POST" "/fhir/CodeSystem"
                    (format nil "{\"resourceType\":\"CodeSystem\",\"url\":\"~a\",\"name\":\"UnownedCS\",\"status\":\"active\",\"content\":\"complete\",\"concept\":[{\"code\":\"a\",\"display\":\"Alpha\"}]}"
                            other-url))))
        (is (= 201 (curl-rest
                    "POST" "/fhir/ValueSet"
                    (format nil "{\"resourceType\":\"ValueSet\",\"url\":\"~a\",\"status\":\"active\",\"compose\":{\"include\":[{\"system\":\"~a\"}]}}"
                            vs-url cs-url))))
        (is (plusp (fhirabend:compile-terminology)))
        ;; where the operator's terminology.json would have landed
        (let ((tenant (gethash "r4" fhirabend::*tenants*)))
          (setf (fhirabend::tenant-owned-systems tenant)
                (list cs-url absent-url)))
        ;; warm the binding cache before the write, on both answers
        (is (equal '(t t) (multiple-value-list
                           (fhirabend::%vs-membership vs-url cs-url "a"))))
        (is (equal '(nil t) (multiple-value-list
                             (fhirabend::%vs-membership vs-url cs-url "wasser"))))
        (let ((full fhirabend::*full-compiles*)
              (per fhirabend::*system-compiles*)
              (provenances (%recorded-count "SELECT count(*) FROM r4.provenance"))
              (audits (%recorded-count "SELECT count(*) FROM r4.auditevent")))
          ;; a system this tenant does not own is refused, whoever asks
          (multiple-value-bind (status body)
              (curl-rest "POST" "/fhir/CodeSystem/$add-concept"
                         (%add-concept-body other-url "wasser" "Water"))
            (is (= 422 status))
            (is (search "\"resourceType\":\"OperationOutcome\"" body))
            (is (search "not a CodeSystem this tenant owns" body)))
          ;; an owned url with nothing stored under it: a different
          ;; refusal, same status
          (multiple-value-bind (status body)
              (curl-rest "POST" "/fhir/CodeSystem/$add-concept"
                         (%add-concept-body absent-url "wasser" "Water"))
            (is (= 422 status))
            (is (search "is stored" body)))
          ;; the append itself, with a German designation
          (multiple-value-bind (status body)
              (curl-rest "POST" "/fhir/CodeSystem/$add-concept"
                         (%add-concept-body cs-url "wasser" "Water"
                                            '(("de" . "Wasser"))))
            (is (= 200 status))
            (setf reference (format nil "CodeSystem/~a" (%body-id body))))
          ;; the incremental path, not a full recompile
          (is (= full fhirabend::*full-compiles*))
          (is (< per fhirabend::*system-compiles*))
          ;; the write is recorded
          (is (= 1 (%recorded-count
                    "SELECT count(*) FROM r4.provenance
                     WHERE j->'target'->0->>'reference' = $1"
                    reference)))
          (is (= 1 (%recorded-count
                    "SELECT count(*) FROM r4.auditevent
                     WHERE j->'entity'->0->'what'->>'reference' = $1"
                    reference)))
          (is (< provenances (%recorded-count "SELECT count(*) FROM r4.provenance")))
          (is (< audits (%recorded-count "SELECT count(*) FROM r4.auditevent"))))
        ;; the stored resource carries the append; a read serves the stored
        ;; column, so the assertions use PostgreSQL's jsonb spelling
        (multiple-value-bind (status body)
            (curl-rest "GET" (format nil "/fhir/~a" reference))
          (is (= 200 status))
          (is (search "\"code\": \"wasser\"" body))
          (is (search "\"display\": \"Alpha\"" body))
          (is (search "\"value\": \"Wasser\"" body)))
        ;; $expand of a ValueSet including the system answers it
        (multiple-value-bind (status body)
            (curl-rest "GET" (format nil "/fhir/ValueSet/$expand?url=~a"
                                     (url-encode vs-url)))
          (is (= 200 status))
          (is (search "\"code\":\"wasser\",\"display\":\"Water\"" body)))
        ;; displayLanguage reaches the appended designation without a load
        (is (search "\"code\":\"wasser\",\"display\":\"Wasser\""
                    (nth-value 1 (curl-rest
                                  "GET"
                                  (format nil "/fhir/ValueSet/$expand?url=~a&displayLanguage=de"
                                          (url-encode vs-url))))))
        ;; $validate-code
        (multiple-value-bind (status body)
            (curl-rest "GET" (format nil "/fhir/ValueSet/$validate-code?url=~a&system=~a&code=wasser"
                                     (url-encode vs-url) (url-encode cs-url)))
          (is (= 200 status))
          (is (search "\"valueBoolean\":true" body)))
        ;; and the binding check, whose cache held the opposite answer
        (is (equal '(t t) (multiple-value-list
                           (fhirabend::%vs-membership vs-url cs-url "wasser"))))
        ;; the identical request again is a retry: no conflict, no append
        (is (= 200 (curl-rest "POST" "/fhir/CodeSystem/$add-concept"
                              (%add-concept-body cs-url "wasser" "Water"
                                                 '(("de" . "Wasser"))))))
        (is (= 2 (%expand-total vs-url)))
        ;; the same code with a different display is the collision
        (multiple-value-bind (status body)
            (curl-rest "POST" "/fhir/CodeSystem/$add-concept"
                       (%add-concept-body cs-url "wasser" "Aqua"))
          (is (= 422 status))
          (is (search "already defines" body)))
        ;; the operation binds its own If-Match, so a stale If-Match
        ;; header on the request cannot fail the append
        (is (= 200 (curl-rest "POST" "/fhir/CodeSystem/$add-concept"
                              (%add-concept-body cs-url "feuer" "Fire")
                              '("If-Match: W/\"1\""))))
        (is (= 3 (%expand-total vs-url)))
        ;; a body that names no code at all
        (is (= 400 (curl-rest "POST" "/fhir/CodeSystem/$add-concept"
                              (format nil "{\"resourceType\":\"Parameters\",\"parameter\":[{\"name\":\"url\",\"valueUri\":\"~a\"}]}"
                                      cs-url)))))))

(deftest test-agent-display-subject ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (progn
        (ensure-server)
        (let* ((tenant (gethash "r4" fhirabend::*tenants*))
               (token "tok-agent-display")
               (fhirabend::*tenant* tenant)
               (fhirabend::*request-token* token))
          (unwind-protect
               (progn
                 (is (equal "unidentified client"
                            (fhirabend::%request-agent-display)))
                 (setf (gethash token (fhirabend::tenant-rbac-tokens
                                       tenant))
                       '("lab-tech"))
                 (is (equal "lab-tech"
                            (fhirabend::%request-agent-display)))
                 (setf (gethash token (fhirabend::tenant-jwt-subs
                                       tenant))
                       "alice@example-lab")
                 (is (equal "alice@example-lab"
                            (fhirabend::%request-agent-display))))
            (remhash token (fhirabend::tenant-rbac-tokens tenant))
            (remhash token (fhirabend::tenant-jwt-subs tenant)))))))

(defun %cvx-codesystem-json ()
  (with-output-to-string (out)
    (uiop:run-program
     (list (namestring (asdf:system-relative-pathname
                        "fhirabend" "scripts/gen-cvx-codesystem.py"))
           (namestring (asdf:system-relative-pathname
                        "fhirabend" "test/fixtures/cvx/cvx.txt")))
     :output out)))

(deftest test-cvx-converter-shape ()
  (let ((json (%cvx-codesystem-json)))
    (is (search "\"url\": \"http://hl7.org/fhir/sid/cvx\"" json))
    (is (search "\"content\": \"complete\"" json))
    (is (search "\"count\": 10" json))
    ;; the newest last-updated date in the fixture, ISO order
    (is (search "\"version\": \"2024-12-17\"" json))
    (is (search "public domain" json))
    ;; both properties declared, with their types
    (is (search "{\"code\": \"status\", \"description\"" json))
    (is (search "\"type\": \"boolean\"" json))
    ;; the short description is the display, the full name a designation
    (is (search "\"code\": \"03\", \"display\": \"MMR\"" json))
    (is (search "\"language\": \"en\", \"value\": \"measles, mumps and rubella virus vaccine\""
                json))
    ;; the status column verbatim, the non-vaccine flag as a boolean
    (is (search "{\"code\": \"status\", \"valueString\": \"Never Active\"}"
                json))
    (is (search "{\"code\": \"nonvaccine\", \"valueBoolean\": true}" json))
    (is (search "{\"code\": \"nonvaccine\", \"valueBoolean\": false}" json))))

(deftest test-end-to-end-cvx-load ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (let* ((cvx "http://hl7.org/fhir/sid/cvx")
             (version "2024-12-17")
             (vs-url (format nil "http://example.org/vs-cvx~d"
                             (get-universal-time)))
             (cs-id nil)
             (vs-id nil))
        (ensure-server)
        (unwind-protect
             (progn
               (multiple-value-bind (status body)
                   (curl-rest "POST" "/fhir/CodeSystem"
                              (%cvx-codesystem-json))
                 (is (= 201 status))
                 (setf cs-id (%body-id body)))
               (multiple-value-bind (status body)
                   (curl-rest "POST" "/fhir/ValueSet"
                              (format nil "{\"resourceType\":\"ValueSet\",\"url\":\"~a\",\"status\":\"active\",\"compose\":{\"include\":[{\"system\":\"~a\",\"version\":\"~a\"}]}}"
                                      vs-url cvx version))
                 (is (= 201 status))
                 (setf vs-id (%body-id body)))
               (is (plusp (fhirabend:compile-terminology)))
               (is (= 10 (%expand-total vs-url)))
               ;; $lookup answers the display and both properties; the table
               ;; stores text, so the boolean comes back as a string
               (multiple-value-bind (status body)
                   (curl-rest "GET" (format nil "/fhir/CodeSystem/$lookup?system=~a&version=~a&code=27"
                                            (url-encode cvx) version))
                 (is (= 200 status))
                 (is (search "\"name\":\"display\",\"valueString\":\"botulinum antitoxin\""
                             body))
                 (is (search "{\"name\":\"code\",\"valueCode\":\"nonvaccine\"},{\"name\":\"value\",\"valueString\":\"true\"}"
                             body))
                 (is (search "{\"name\":\"code\",\"valueCode\":\"status\"},{\"name\":\"value\",\"valueString\":\"Active\"}"
                             body)))
               ;; the zero-padded code Synthea writes, with the status of a
               ;; retired code
               (multiple-value-bind (status body)
                   (curl-rest "GET" (format nil "/fhir/CodeSystem/$lookup?system=~a&version=~a&code=08"
                                            (url-encode cvx) version))
                 (is (= 200 status))
                 (is (search "\"valueString\":\"Hep B, adolescent or pediatric\""
                             body)))
               (is (search "{\"name\":\"code\",\"valueCode\":\"status\"},{\"name\":\"value\",\"valueString\":\"Inactive\"}"
                           (nth-value 1 (curl-rest
                                         "GET"
                                         (format nil "/fhir/CodeSystem/$lookup?system=~a&version=~a&code=121"
                                                 (url-encode cvx) version)))))
               ;; $validate-code over the code system itself
               (is (search "\"name\":\"result\",\"valueBoolean\":true"
                           (nth-value 1 (curl-rest
                                         "GET"
                                         (format nil "/fhir/CodeSystem/$validate-code?url=~a&version=~a&code=08"
                                                 (url-encode cvx) version)))))
               (is (search "\"name\":\"result\",\"valueBoolean\":false"
                           (nth-value 1 (curl-rest
                                         "GET"
                                         (format nil "/fhir/CodeSystem/$validate-code?url=~a&version=~a&code=999999"
                                                 (url-encode cvx) version)))))
               ;; and over the value set, as the write gate's binding check asks
               (is (search "\"name\":\"result\",\"valueBoolean\":true"
                           (nth-value 1 (curl-rest
                                         "GET"
                                         (format nil "/fhir/ValueSet/$validate-code?url=~a&system=~a&code=08"
                                                 (url-encode vs-url)
                                                 (url-encode cvx))))))
               (is (eq :in (fhirabend::%schematicl-membership vs-url cvx "08")))
               (is (eq :out (fhirabend::%schematicl-membership
                             vs-url cvx "999999"))))
          (when cs-id
            (curl-rest "DELETE" (format nil "/fhir/CodeSystem/~a" cs-id)))
          (when vs-id
            (curl-rest "DELETE" (format nil "/fhir/ValueSet/~a" vs-id)))))))
