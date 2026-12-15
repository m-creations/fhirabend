;;; SPDX-FileCopyrightText: © 2024 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:fhirabend/test)

(in-suite fhirabend-tests)
(defparameter *tenancy-port* 18890)
(defvar *tenancy-server* nil)

(defun %fhir-cache (name)
  (probe-file (merge-pathnames
               (format nil ".fhir/packages/~a/" name)
               (user-homedir-pathname))))

(deftest test-capability-lists-search-parameters ()
  (let* ((statement
           (jaysimd:parse
            (fhirabend::%tenant-capability
             "t" "4.0.1" '("Observation" "Patient") '()
             '(("Patient" "family" "string" ("name.family") nil nil)
               ("Patient" "birthdate" "date" ("birthDate") nil nil)
               ("Observation" "code" "token" ("code") nil nil)))))
         (resources (gethash "resource"
                             (aref (gethash "rest" statement) 0))))
    (flet ((parameters (type)
             (loop for resource across resources
                   when (equal type (gethash "type" resource))
                     return (loop for entry across
                                    (gethash "searchParam" resource)
                                  collect (cons (gethash "name" entry)
                                                (gethash "type" entry))))))
      (is (equal '(("_id" . "token") ("_count" . "number")
                   ("birthdate" . "date") ("family" . "string"))
                 (parameters "Patient")))
      (is (equal '(("_id" . "token") ("_count" . "number")
                   ("code" . "token"))
                 (parameters "Observation"))))))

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
              "{\"resourceType\":\"SearchParameter\",\"id\":\"od-mini\",\"url\":\"http://example.org/SearchParameter/od-mini\",\"status\":\"active\",\"code\":\"minicode\",\"base\":[\"ObservationDefinition\"],\"type\":\"string\",\"expression\":\"ObservationDefinition.title\"}")
         ;; the guide's own content passes the same shape check a POST
         ;; would meet: the second filter names no property
         (put "ValueSet-mini-good.json"
              "{\"resourceType\":\"ValueSet\",\"id\":\"mini-good\",\"url\":\"http://example.org/ValueSet/mini-good\",\"status\":\"active\",\"compose\":{\"include\":[{\"system\":\"http://example.org/CodeSystem/mini\",\"filter\":[{\"property\":\"concept\",\"op\":\"in\",\"value\":\"a, b\"}]}]}}")
         (put "ValueSet-mini-bad.json"
              "{\"resourceType\":\"ValueSet\",\"id\":\"mini-bad\",\"url\":\"http://example.org/ValueSet/mini-bad\",\"status\":\"active\",\"compose\":{\"include\":[{\"system\":\"http://example.org/CodeSystem/mini\",\"filter\":[{\"op\":\"in\",\"value\":\"a, b\"}]}]}}"))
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
                ;; the guide's well-formed ValueSet is stored and the property-less
                ;; one was refused
                (multiple-value-bind (status body)
                    (curl-rest "GET" "/labortest/fhir/ValueSet?url=http://example.org/ValueSet/mini-good")
                  (is (= 200 status))
                  (is (search "\"total\":1" body)))
                (multiple-value-bind (status body)
                    (curl-rest "GET" "/labortest/fhir/ValueSet?url=http://example.org/ValueSet/mini-bad")
                  (is (= 200 status))
                  (is (search "\"total\":0" body)))
                ;; an R5-only resource type exists on the R5 endpoint
                (is (= 201 (curl-rest "POST" "/labortest/fhir/Ingredient"
                                      "{\"resourceType\":\"Ingredient\",\"status\":\"active\"}")))
                (is (= 404 (curl-rest "GET" "/fhir/Ingredient")))
                ;; completion answers each tenant's own model: Task.performerType
                ;; is R4's and Task.requestedPerformer is R5's
                (multiple-value-bind (status body)
                    (curl-rest "GET" "/labortest/fhir/$complete?type=Task&path=")
                  (is (= 200 status))
                  (is (search "{\"name\":\"requestedPerformer\"," body))
                  (is (not (search "{\"name\":\"performerType\"," body))))
                (multiple-value-bind (status body)
                    (curl-rest "GET" "/fhir/$complete?type=Task&path=")
                  (is (= 200 status))
                  (is (search "{\"name\":\"performerType\"," body))
                  (is (not (search "{\"name\":\"requestedPerformer\","
                                   body))))
                ;; row isolation: a labortest Patient is invisible on r4
                (multiple-value-bind (status body)
                    (curl-rest "POST" "/labortest/fhir/Patient"
                               "{\"resourceType\":\"Patient\",\"name\":[{\"family\":\"Tenantprobe\"}]}")
                  (is (= 201 status))
                  (let ((id (fetch-json-string "id" body)))
                    ;; a schema this run provisioned carries the stamp trigger, so its
                    ;; bodies name their version
                    (multiple-value-bind (status body)
                        (curl-rest "GET"
                                   (format nil "/labortest/fhir/Patient/~a"
                                           id))
                      (is (= 200 status))
                      (is (search "\"versionId\": \"1\"" body)))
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
         ;; cleanup: restore the config dir, drop the tenants and re-wire, so
         ;; later tests see the original tenants
         (setf fhirabend:*tenants-dir* old-tenants-dir)
         (fhirabend::%wire-tenants *test-port*)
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
