;;; SPDX-FileCopyrightText: © 2024 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:fhirabend/test)

(in-suite fhirabend-tests)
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
          ;; a second Observation outside rich-id's compartment, and a
          ;; Consent granting consent-reader access to rich-id's Observations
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
                 ;; no grant on the type at all -> 403, and the denial
                 ;; is an OperationOutcome like every other error
                 (multiple-value-bind (status body)
                     (curl-rest "GET" "/fhir/Observation?code=x"
                                nil (rbac-auth "tok-reader"))
                   (is (= 403 status))
                   (is (search "\"resourceType\":\"OperationOutcome\"" body))
                   (is (search "\"code\":\"forbidden\"" body)))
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
                 ;; partial read trie: the response is projected and tagged
                 ;; REDACTED; name is granted whole, so name.use survives
                 (multiple-value-bind (status body)
                     (curl-rest "GET" (format nil "/fhir/Patient/~a" rich-id)
                                nil (rbac-auth "tok-partial"))
                   (is (= 200 status))
                   (is (search "\"family\":\"Rbacmask\"" body))
                   (is (search "REDACTED" body))
                   (is (search "official" body))
                   (is (not (search "gender" body))))
                 ;; search authority follows the read trie: a param
                 ;; on an unreadable path is a 403 ...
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
                 ;; _include: the target type's grants decide; an unreadable
                 ;; target is silently omitted, never a 403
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
                 ;; a stored, profile-conforming Consent carries the same
                 ;; authority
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
