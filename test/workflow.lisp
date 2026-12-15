;;; SPDX-FileCopyrightText: © 2025 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:fhirabend/test)

(in-suite fhirabend-tests)

(defparameter +wf-obs-plan+ "http://example.test/PlanDefinition/wf-observation")
(defparameter +wf-sr-plan+ "http://example.test/PlanDefinition/wf-request")

(defun wf-query (sql &rest params)
  (postmodern:with-connection fhirabend:*db-spec*
    (fhirabend::%dynamic-query sql params)))

(defun wf-single (sql &rest params)
  (first (first (apply #'wf-query sql params))))

(defun wf-event-count (plan-url)
  (wf-single "SELECT count(*) FROM r4.wf_event WHERE plan_url = $1"
             plan-url))

(defun wf-event-rows (plan-url)
  (wf-query "SELECT status, rtype, rversion, action_id, trigger_kind
             FROM r4.wf_event WHERE plan_url = $1 ORDER BY id"
            plan-url))

(defun wf-audit-count ()
  (wf-single "SELECT count(*) FROM r4.auditevent
              WHERE j->'entity'->0->'what'->'identifier'->>'system'
                    = 'http://fhirabend/PlanDefinition'"))

(defun wf-wait-done (plan-url expected &optional (seconds 15))
  (loop repeat (* 10 seconds)
        for done = (wf-single "SELECT count(*) FROM r4.wf_event
                               WHERE plan_url = $1 AND status = 'done'"
                              plan-url)
        when (>= done expected) return done
          do (sleep 0.1)
        finally (return done)))

(defun wf-plan-json (url trigger-type rtype condition action-id)
  (format nil
          "{\"resourceType\":\"PlanDefinition\",\"url\":\"~a\",
            \"version\":\"1\",\"status\":\"active\",
            \"action\":[{\"id\":\"~a\",
              \"trigger\":[{\"type\":\"~a\",
                \"data\":[{\"type\":\"~a\"}],
                \"condition\":{\"language\":\"text/fhirpath\",
                               \"expression\":\"~a\"}}]}]}"
          url action-id trigger-type rtype condition))

(defun wf-install-definitions ()
  (wf-remove-definitions)
  (list
   (nth-value 0 (curl-rest "POST" "/fhir/PlanDefinition"
                           (wf-plan-json
                            +wf-obs-plan+ "data-added" "Observation"
                            "%current.status = 'final' and %current.code.coding.where(code = 'wf-test').exists()"
                            "audit-final")))
   (nth-value 0 (curl-rest "POST" "/fhir/PlanDefinition"
                           (wf-plan-json
                            +wf-sr-plan+ "data-modified" "ServiceRequest"
                            "%previous.status != 'completed' and %current.status = 'completed'"
                            "notify-requester")))))

(defun wf-remove-definitions ()
  (wf-query "DELETE FROM r4.plandefinition
             WHERE j->>'url' LIKE 'http://example.test/%'")
  (wf-query "DELETE FROM r4.activitydefinition
             WHERE j->>'url' LIKE 'http://example.test/%'")
  (wf-query "DELETE FROM r4.wf_event
             WHERE plan_url LIKE 'http://example.test/%'")
  (wf-query "DELETE FROM r4.wf_timer
             WHERE plan_url LIKE 'http://example.test/%'")
  ;; remove the cascade-override audits of earlier runs: they are
  ;; looked up by their justification text
  (wf-query "DELETE FROM r4.auditevent
             WHERE j->>'action' = 'C'
               AND j->'entity'->0->'what'->'identifier'->>'value'
                   LIKE 'http://example.test/%'")
  (fhirabend::%build-workflow-registry
   (gethash "r4" fhirabend::*tenants*)))

(defun wf-post (path body)
  (multiple-value-list (curl-rest "POST" path body)))

(defun wf-plan-with-action (url rtype trigger-type condition action-id
                            &key canonical handler input applicability
                              override (language "text/fhirpath"))
  (format nil
          "{\"resourceType\":\"PlanDefinition\",\"url\":\"~a\",
            \"version\":\"1\",\"status\":\"active\"~
            ~@[,\"extension\":[{\"url\":\"http://fhirabend.org/StructureDefinition/allow-cascade-cycle\",
                                \"valueString\":\"~a\"}]~],
            \"action\":[{\"id\":\"~a\"~
              ~@[,\"definitionCanonical\":\"~a\"~]~
              ~@[,\"definitionUri\":\"~a\"~]~
              ~@[,\"input\":[~a]~]~
              ~@[,\"condition\":[~a]~],
              \"trigger\":[{\"type\":\"~a\",
                \"data\":[{\"type\":\"~a\"}],
                \"condition\":{\"language\":\"text/fhirpath\",
                               \"expression\":\"~a\"}}]}]}"
          url override action-id canonical handler input
          (when applicability
            (format nil
                    "{\"kind\":\"applicability\",
                      \"expression\":{\"language\":\"~a\",
                                      \"expression\":\"~a\"}}"
                    language applicability))
          trigger-type rtype condition))

(defun wf-activity-json (url kind &rest path/expression)
  (format nil
          "{\"resourceType\":\"ActivityDefinition\",\"url\":\"~a\",
            \"version\":\"1\",\"status\":\"active\",\"kind\":\"~a\",
            \"dynamicValue\":[~{~a~^,~}]}"
          url kind
          (loop for (path expression) on path/expression by #'cddr
                collect (format nil
                                "{\"path\":\"~a\",
                                  \"expression\":{\"language\":\"text/fhirpath\",
                                                  \"expression\":\"~a\"}}"
                                path expression))))

(defun wf-nav (value &rest keys)
  (dolist (key keys value)
    (setf value
          (if (integerp key)
              (when (and value (> (length value) key)) (aref value key))
              (fhirabend::%get value key)))))

(defun wf-json (sql &rest params)
  (let ((text (apply #'wf-single sql params)))
    (when text (jaysimd:parse text))))

(defun wf-wait-processed (plan-url expected &optional (seconds 20))
  (loop repeat (* 10 seconds)
        for n = (wf-single "SELECT count(*) FROM r4.wf_event
                            WHERE plan_url = $1
                              AND status IN ('done','skipped','failed')"
                           plan-url)
        when (>= n expected) return n
          do (sleep 0.1)
        finally (return n)))

(defun wf-provenance-for (target)
  (wf-json "SELECT j::text FROM r4.provenance
            WHERE j->'target'->0->>'reference' = $1"
           target))

(defun wf-registry-types ()
  (let ((registry (fhirabend::tenant-workflow
                   (gethash "r4" fhirabend::*tenants*))))
    (when registry
      (sort (loop for type being the hash-keys of registry collect type)
            #'string<))))

(deftest test-workflow-definition-upload ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (progn
        (ensure-server)
        (unwind-protect
             (progn
               (is (equal '(201 201) (wf-install-definitions)))
               (is (equal '("Observation" "ServiceRequest")
                          (wf-registry-types)))
               (is (= 201 (nth-value
                           0 (curl-rest
                              "POST" "/fhir/ActivityDefinition"
                              "{\"resourceType\":\"ActivityDefinition\",\"url\":\"http://example.test/ActivityDefinition/wf-ok\",\"status\":\"active\",\"kind\":\"Task\",\"dynamicValue\":[{\"path\":\"code.coding[0].code\",\"expression\":{\"language\":\"text/fhirpath\",\"expression\":\"'technical-validation'\"}}]}")))))
          (wf-remove-definitions)))))

(deftest test-workflow-definition-refusals ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (progn
        (ensure-server)
        (flet ((post (path body) (multiple-value-list
                                  (curl-rest "POST" path body))))
          (destructuring-bind (status body &rest rest)
              (post "/fhir/PlanDefinition"
                    (wf-plan-json "http://example.test/PlanDefinition/bad-type"
                                  "periodic" "Observation" "true" "a"))
            (declare (ignore rest))
            (is (= 422 status))
            (is (search "\"resourceType\":\"OperationOutcome\"" body))
            (is (search "outside the supported list" body)))
          (destructuring-bind (status body &rest rest)
              (post "/fhir/PlanDefinition"
                    (wf-plan-json "http://example.test/PlanDefinition/bad-expr"
                                  "data-added" "Observation"
                                  "%current.status =" "a"))
            (declare (ignore rest))
            (is (= 422 status))
            (is (search "not parsable FHIRPath" body)))
          (destructuring-bind (status body &rest rest)
              (post "/fhir/ActivityDefinition"
                    "{\"resourceType\":\"ActivityDefinition\",\"url\":\"http://example.test/ActivityDefinition/bad-path\",\"status\":\"active\",\"kind\":\"Task\",\"dynamicValue\":[{\"path\":\"code.coding.where(system='x').code\",\"expression\":{\"language\":\"text/fhirpath\",\"expression\":\"'x'\"}}]}")
            (declare (ignore rest))
            (is (= 422 status))
            (is (search "dotted-path subset" body)))
          (destructuring-bind (status body &rest rest)
              (post "/fhir/ActivityDefinition"
                    "{\"resourceType\":\"ActivityDefinition\",\"url\":\"http://example.test/ActivityDefinition/no-kind\",\"status\":\"active\",\"dynamicValue\":[{\"path\":\"status\",\"expression\":{\"language\":\"text/fhirpath\",\"expression\":\"'draft'\"}}]}")
            (declare (ignore rest))
            (is (= 422 status))
            (is (search "must name a kind" body)))
          (destructuring-bind (status body &rest rest)
              (post "/fhir/ActivityDefinition"
                    "{\"resourceType\":\"ActivityDefinition\",\"url\":\"http://example.test/ActivityDefinition/bad-kind\",\"status\":\"active\",\"kind\":\"NoSuchThing\",\"dynamicValue\":[{\"path\":\"status\",\"expression\":{\"language\":\"text/fhirpath\",\"expression\":\"'draft'\"}}]}")
            (declare (ignore rest))
            (is (= 422 status))
            (is (search "is not a resource type" body)))
          ;; a definitionUri no handlers.json registers, and inputs the
          ;; engine could not execute
          (destructuring-bind (status body &rest rest)
              (post "/fhir/PlanDefinition"
                    "{\"resourceType\":\"PlanDefinition\",\"url\":\"http://example.test/PlanDefinition/tier1\",\"status\":\"active\",\"action\":[{\"id\":\"a\",\"definitionUri\":\"https://handlers.example.test/reflex\"}]}")
            (declare (ignore rest))
            (is (= 422 status))
            (is (search "names no handler this tenant registers" body)))
          (destructuring-bind (status body &rest rest)
              (post "/fhir/PlanDefinition"
                    (wf-plan-with-action
                     "http://example.test/PlanDefinition/input-no-id"
                     "Observation" "data-added" "true" "a"
                     :input "{\"requirement\":{\"type\":\"ServiceRequest\"}}"))
            (declare (ignore rest))
            (is (= 422 status))
            (is (search "needs an id" body)))
          (destructuring-bind (status body &rest rest)
              (post "/fhir/PlanDefinition"
                    (wf-plan-with-action
                     "http://example.test/PlanDefinition/input-bad-param"
                     "Observation" "data-added" "true" "a"
                     :input "{\"id\":\"x\",\"requirement\":{\"type\":\"ServiceRequest\",\"extension\":[{\"url\":\"http://fhirabend.org/StructureDefinition/expression-filter\",\"extension\":[{\"url\":\"searchParam\",\"valueString\":\"no-such-param\"},{\"url\":\"expression\",\"valueExpression\":{\"language\":\"text/fhirpath\",\"expression\":\"'x'\"}}]}]}}"))
            (declare (ignore rest))
            (is (= 422 status))
            (is (search "not a search parameter" body)))
          ;; an action with a trigger must carry an id: the event log's
          ;; idempotency key is built from it
          (destructuring-bind (status body &rest rest)
              (post "/fhir/PlanDefinition"
                    "{\"resourceType\":\"PlanDefinition\",\"url\":\"http://example.test/PlanDefinition/no-action-id\",\"version\":\"1\",\"status\":\"active\",\"action\":[{\"trigger\":[{\"type\":\"data-added\",\"data\":[{\"type\":\"Observation\"}]}]}]}")
            (declare (ignore rest))
            (is (= 422 status))
            (is (search "carrying a trigger needs an id" body)))
          ;; the gate also stands on the transaction-bundle path
          (is (= 422 (first
                      (post "/fhir"
                            (format nil
                                    "{\"resourceType\":\"Bundle\",\"type\":\"transaction\",\"entry\":[{\"resource\":~a,\"request\":{\"method\":\"POST\",\"url\":\"PlanDefinition\"}}]}"
                                    (wf-plan-json "http://example.test/PlanDefinition/bundle-bad"
                                                  "periodic" "Observation"
                                                  "true" "a"))))))
          ;; and on the base URL, where a definition reaches the store
          ;; without passing the typed path's gate
          (destructuring-bind (status body &rest rest)
              (post "/fhir"
                    (wf-plan-json "http://example.test/PlanDefinition/base-bad"
                                  "data-added" "Observation"
                                  "%current.status =" "a"))
            (declare (ignore rest))
            (is (= 422 status))
            (is (search "not parsable FHIRPath" body)))
          (is (= 0 (wf-single "SELECT count(*) FROM r4.plandefinition
                               WHERE j->>'url' = $1"
                              "http://example.test/PlanDefinition/base-bad")))))))

(deftest test-workflow-create-trigger ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (progn
        (ensure-server)
        (unwind-protect
             (let ((plan (format nil "~a|1" +wf-obs-plan+)))
               (wf-install-definitions)
               (let ((audits-before (wf-audit-count)))
                 ;; matching: status final and the marked code
                 (is (= 201 (nth-value
                             0 (curl-rest
                                "POST" "/fhir/Observation"
                                "{\"resourceType\":\"Observation\",\"status\":\"final\",\"code\":{\"coding\":[{\"system\":\"http://example.test/cs\",\"code\":\"wf-test\"}]}}"))))
                 (is (= 1 (wf-event-count plan)))
                 (is (= 1 (wf-wait-done plan 1)))
                 (is (> (wf-audit-count) audits-before))
                 (destructuring-bind (status rtype rversion action-id kind)
                     (first (wf-event-rows plan))
                   (is (equal "done" status))
                   (is (equal "Observation" rtype))
                   (is (= 1 rversion))
                   (is (equal "audit-final" action-id))
                   (is (equal "data-added" kind)))
                 ;; same type, condition false: no event
                 (is (= 201 (nth-value
                             0 (curl-rest
                                "POST" "/fhir/Observation"
                                "{\"resourceType\":\"Observation\",\"status\":\"registered\",\"code\":{\"coding\":[{\"system\":\"http://example.test/cs\",\"code\":\"wf-test\"}]}}"))))
                 (is (= 1 (wf-event-count plan)))
                 ;; (d) a type no definition triggers on
                 (is (= 201 (nth-value
                             0 (curl-rest
                                "POST" "/fhir/Patient"
                                "{\"resourceType\":\"Patient\",\"name\":[{\"family\":\"Workflow\"}]}"))))
                 (is (= 1 (wf-event-count plan)))))
          (wf-remove-definitions)))))

(deftest test-workflow-facade-trigger ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (progn
        (ensure-server)
        (unwind-protect
             (let ((plan (format nil "~a|1" +wf-obs-plan+)))
               (wf-install-definitions)
               (let ((audits-before (wf-audit-count)))
                 (is (= 201 (nth-value
                             0 (fhirabend:fhir-create
                                "Observation"
                                "{\"resourceType\":\"Observation\",\"status\":\"final\",\"code\":{\"coding\":[{\"system\":\"http://example.test/cs\",\"code\":\"wf-test\"}]}}"))))
                 (is (= 1 (wf-event-count plan)))
                 (is (= 1 (wf-wait-done plan 1)))
                 (is (> (wf-audit-count) audits-before))
                 (destructuring-bind (status rtype rversion action-id kind)
                     (first (wf-event-rows plan))
                   (is (equal "done" status))
                   (is (equal "Observation" rtype))
                   (is (= 1 rversion))
                   (is (equal "audit-final" action-id))
                   (is (equal "data-added" kind)))
                 ;; the condition is evaluated on the facade path too
                 (is (= 201 (nth-value
                             0 (fhirabend:fhir-create
                                "Observation"
                                "{\"resourceType\":\"Observation\",\"status\":\"registered\",\"code\":{\"coding\":[{\"system\":\"http://example.test/cs\",\"code\":\"wf-test\"}]}}"))))
                 (is (= 1 (wf-event-count plan)))))
          (wf-remove-definitions)))))

(deftest test-workflow-update-transition ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (progn
        (ensure-server)
        (unwind-protect
             (let ((plan (format nil "~a|1" +wf-sr-plan+)))
               (wf-install-definitions)
               (multiple-value-bind (status body)
                   (curl-rest "POST" "/fhir/ServiceRequest"
                              "{\"resourceType\":\"ServiceRequest\",\"status\":\"active\",\"intent\":\"order\"}")
                 (is (= 201 status))
                 (let ((id (fetch-json-string "id" body)))
                   ;; the create itself is not a data-modified event
                   (is (= 0 (wf-event-count plan)))
                   (flet ((put-status (state)
                            (nth-value
                             0 (curl-rest
                                "PUT" (format nil "/fhir/ServiceRequest/~a" id)
                                (format nil
                                        "{\"resourceType\":\"ServiceRequest\",\"id\":\"~a\",\"status\":\"~a\",\"intent\":\"order\"}"
                                        id state)))))
                     ;; active -> completed: the transition fires
                     (is (= 200 (put-status "completed")))
                     (is (= 1 (wf-event-count plan)))
                     ;; completed -> completed: no transition
                     (is (= 200 (put-status "completed")))
                     (is (= 1 (wf-event-count plan))))
                   (is (= 1 (wf-wait-done plan 1)))
                   (destructuring-bind (status rtype rversion action-id kind)
                       (first (wf-event-rows plan))
                     (declare (ignore rtype))
                     (is (equal "done" status))
                     (is (= 2 rversion))
                     (is (equal "notify-requester" action-id))
                     (is (equal "data-modified" kind))))))
          (wf-remove-definitions)))))

(deftest test-workflow-idempotency-key ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (let ((key (format nil "wf-test-duplicate-~a"
                         (fhirabend::%v4-uuid)))
            (id (fhirabend::%v4-uuid)))
        (unwind-protect
             (flet ((insert ()
                      (wf-query "INSERT INTO r4.wf_event
                                   (rtype, rid, rversion, plan_url,
                                    trigger_kind, idempotency_key)
                                 VALUES ('Observation', $1, 1,
                                         'http://example.test/dup',
                                         'data-added', $2)"
                                id key)))
               (insert)
               (is (= 1 (wf-single "SELECT count(*) FROM r4.wf_event
                                    WHERE idempotency_key = $1"
                                   key)))
               (is (handler-case (progn (insert) nil)
                     (error () t)))
               (is (= 1 (wf-single "SELECT count(*) FROM r4.wf_event
                                    WHERE idempotency_key = $1"
                                   key))))
          (wf-query "DELETE FROM r4.wf_event WHERE idempotency_key = $1"
                    key)))))

(defparameter +wf-arrival-plan+
  "http://example.test/PlanDefinition/wf-result-arrived")
(defparameter +wf-task-activity+
  "http://example.test/ActivityDefinition/wf-validation-task")
(defparameter +wf-notify-plan+
  "http://example.test/PlanDefinition/wf-order-completed")
(defparameter +wf-notify-activity+
  "http://example.test/ActivityDefinition/wf-notify-requester")
(defparameter +wf-reflex-plan+
  "http://example.test/PlanDefinition/wf-reflex-differential")
(defparameter +wf-reflex-activity+
  "http://example.test/ActivityDefinition/wf-order-differential")
(defparameter +wf-cascade-b-plan+
  "http://example.test/PlanDefinition/wf-cascade-b")
(defparameter +wf-cascade-b-activity+
  "http://example.test/ActivityDefinition/wf-cascade-communication")

(defun wf-validation-task-activity ()
  (wf-activity-json
   +wf-task-activity+ "Task"
   "status" "'requested'"
   "intent" "'order'"
   "code.coding[0].system" "'http://example.test/CodeSystem/task-types'"
   "code.coding[0].code" "'technical-validation'"
   "focus.reference" "'Observation/' + %current.id"
   "for.reference" "%current.subject.reference"))

(defun wf-observation-json (patient code &optional (status "final") extra)
  (format nil
          "{\"resourceType\":\"Observation\",\"status\":\"~a\",
            \"code\":{\"coding\":[{\"system\":\"http://example.test/cs\",
                                   \"code\":\"~a\"}]},
            \"subject\":{\"reference\":\"Patient/~a\"}~@[,~a~]}"
          status code patient extra))

(deftest test-workflow-apply-activity ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (progn
        (ensure-server)
        (unwind-protect
             (let ((plan (format nil "~a|1" +wf-arrival-plan+))
                   (patient (create-patient "Arrival")))
               (wf-remove-definitions)
               (is (= 201 (first (wf-post "/fhir/ActivityDefinition"
                                          (wf-validation-task-activity)))))
               (is (= 201 (first (wf-post
                                  "/fhir/PlanDefinition"
                                  (wf-plan-with-action
                                   +wf-arrival-plan+ "Observation"
                                   "data-added"
                                   "%current.status = 'final' and %current.code.coding.where(code = 'wf-arrival').exists()"
                                   "create-validation-task"
                                   :canonical +wf-task-activity+)))))
               (let ((audits-before (wf-audit-count)))
                 (multiple-value-bind (status body)
                     (curl-rest "POST" "/fhir/Observation"
                                (wf-observation-json patient "wf-arrival"))
                   (is (= 201 status))
                   (let* ((observation (fetch-json-string "id" body))
                          (focus (format nil "Observation/~a" observation)))
                     (is (= 1 (wf-event-count plan)))
                     (is (= 1 (wf-wait-done plan 1)))
                     (let ((task (wf-json "SELECT j::text FROM r4.task
                                           WHERE j->'focus'->>'reference' = $1"
                                          focus)))
                       (is (not (null task)))
                       (is (equal "requested" (wf-nav task "status")))
                       (is (equal "order" (wf-nav task "intent")))
                       ;; the indexed path built an array, not an object
                       (is (vectorp (wf-nav task "code" "coding")))
                       (is (equal "technical-validation"
                                  (wf-nav task "code" "coding" 0 "code")))
                       (is (equal "http://example.test/CodeSystem/task-types"
                                  (wf-nav task "code" "coding" 0 "system")))
                       (is (equal focus (wf-nav task "focus" "reference")))
                       (is (equal (format nil "Patient/~a" patient)
                                  (wf-nav task "for" "reference")))
                       (let* ((target (format nil "Task/~a"
                                              (wf-nav task "id")))
                              (provenance (wf-provenance-for target)))
                         (is (not (null provenance)))
                         (is (equal focus
                                    (wf-nav provenance "entity" 0 "what"
                                            "reference")))
                         (is (equal plan
                                    (wf-nav provenance "entity" 1 "what"
                                            "identifier" "value")))
                         (is (> (wf-audit-count) audits-before))
                         ;; the AuditEvent names what the action wrote
                         (is (= 1 (wf-single
                                   "SELECT count(*) FROM r4.auditevent
                                    WHERE j->'entity'->2->'what'->>'reference' = $1"
                                   target)))))))))
          (wf-remove-definitions)))))

(deftest test-workflow-apply-transition ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (progn
        (ensure-server)
        (unwind-protect
             (let ((plan (format nil "~a|1" +wf-notify-plan+))
                   (patient (create-patient "Notify"))
                   (practitioner
                     (fetch-json-string
                      "id" (nth-value
                            1 (post-string
                               "{\"resourceType\":\"Practitioner\",\"name\":[{\"family\":\"Requester\"}]}")))))
               (wf-remove-definitions)
               (is (= 201 (first
                           (wf-post
                            "/fhir/ActivityDefinition"
                            (wf-activity-json
                             +wf-notify-activity+ "Communication"
                             "status" "'completed'"
                             "subject.reference" "%current.subject.reference"
                             "recipient[0].reference" "%current.requester.reference"
                             "about[0].reference" "'ServiceRequest/' + %current.id"
                             "payload[0].contentString"
                             "'Order ' + %current.identifier.first().value + ' completed'"
                             ;; only an action that reads %previous makes
                             ;; the enqueue store it
                             "topic.text" "'was ' + %previous.status")))))
               (is (= 201 (first
                           (wf-post
                            "/fhir/PlanDefinition"
                            (wf-plan-with-action
                             +wf-notify-plan+ "ServiceRequest" "data-modified"
                             "%previous.status != 'completed' and %current.status = 'completed'"
                             "notify-requester"
                             :canonical +wf-notify-activity+)))))
               (multiple-value-bind (status body)
                   (curl-rest "POST" "/fhir/ServiceRequest"
                              (format nil
                                      "{\"resourceType\":\"ServiceRequest\",\"status\":\"active\",
                                        \"intent\":\"order\",
                                        \"identifier\":[{\"system\":\"http://example.test/orders\",
                                                         \"value\":\"ORD-1\"}],
                                        \"subject\":{\"reference\":\"Patient/~a\"},
                                        \"requester\":{\"reference\":\"Practitioner/~a\"}}"
                                      patient practitioner))
                 (is (= 201 status))
                 (let ((id (fetch-json-string "id" body)))
                   (flet ((put-status (state)
                            (nth-value
                             0 (curl-rest
                                "PUT" (format nil "/fhir/ServiceRequest/~a" id)
                                (format nil
                                        "{\"resourceType\":\"ServiceRequest\",\"id\":\"~a\",
                                          \"status\":\"~a\",\"intent\":\"order\",
                                          \"identifier\":[{\"system\":\"http://example.test/orders\",
                                                           \"value\":\"ORD-1\"}],
                                          \"subject\":{\"reference\":\"Patient/~a\"},
                                          \"requester\":{\"reference\":\"Practitioner/~a\"}}"
                                        id state patient practitioner)))))
                     (is (= 200 (put-status "completed")))
                     (is (= 1 (wf-event-count plan)))
                     (is (= 1 (wf-wait-done plan 1)))
                     ;; completed -> completed: no transition, no second
                     ;; Communication
                     (is (= 200 (put-status "completed")))
                     (is (= 1 (wf-event-count plan))))
                   (let ((communication
                           (wf-json "SELECT j::text FROM r4.communication
                                     WHERE j->'about'->0->>'reference' = $1"
                                    (format nil "ServiceRequest/~a" id))))
                     (is (not (null communication)))
                     (is (equal "completed" (wf-nav communication "status")))
                     (is (vectorp (wf-nav communication "payload")))
                     (is (equal "Order ORD-1 completed"
                                (wf-nav communication "payload" 0
                                        "contentString")))
                     (is (equal (format nil "Practitioner/~a" practitioner)
                                (wf-nav communication "recipient" 0
                                        "reference")))
                     (is (equal (format nil "Patient/~a" patient)
                                (wf-nav communication "subject" "reference")))
                     ;; %previous reached the worker through prev_j
                     (is (equal "was active"
                                (wf-nav communication "topic" "text")))
                     (is (= 1 (wf-single
                               "SELECT count(*) FROM r4.communication
                                WHERE j->'about'->0->>'reference' = $1"
                               (format nil "ServiceRequest/~a" id))))))))
          (wf-remove-definitions)))))

(deftest test-workflow-input-applicability ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (progn
        (ensure-server)
        (unwind-protect
             (let ((plan (format nil "~a|1" +wf-reflex-plan+))
                   (patient (create-patient "Reflex")))
               (wf-remove-definitions)
               (is (= 201 (first
                           (wf-post
                            "/fhir/ActivityDefinition"
                            (wf-activity-json
                             +wf-reflex-activity+ "ServiceRequest"
                             "status" "'active'"
                             "intent" "'order'"
                             "code.coding[0].system" "'http://example.test/cs'"
                             "code.coding[0].code" "'wf-differential'"
                             "subject.reference" "%current.subject.reference"
                             "reasonReference[0].reference"
                             "'Observation/' + %current.id")))))
               (is (= 201 (first
                           (wf-post
                            "/fhir/PlanDefinition"
                            (wf-plan-with-action
                             +wf-reflex-plan+ "Observation" "data-added"
                             "%current.code.coding.where(code = 'wf-reflex').exists()"
                             "order-differential"
                             :canonical +wf-reflex-activity+
                             :input "{\"id\":\"existingReflex\",
                                      \"requirement\":{\"type\":\"ServiceRequest\",
                                        \"codeFilter\":[{\"path\":\"code\",
                                          \"code\":[{\"system\":\"http://example.test/cs\",
                                                     \"code\":\"wf-differential\"}]}],
                                        \"extension\":[{\"url\":\"http://fhirabend.org/StructureDefinition/expression-filter\",
                                          \"extension\":[{\"url\":\"searchParam\",\"valueString\":\"subject\"},
                                            {\"url\":\"expression\",\"valueExpression\":{
                                               \"language\":\"text/fhirpath\",
                                               \"expression\":\"%current.subject.reference\"}}]}]}}"
                             :applicability
                             "%existingReflex.where(status = 'active' or status = 'completed').empty()")))))
               (flet ((subject-orders ()
                        (wf-single "SELECT count(*) FROM r4.servicerequest
                                    WHERE j->'subject'->>'reference' = $1
                                      AND j->'code'->'coding'->0->>'code'
                                          = 'wf-differential'"
                                   (format nil "Patient/~a" patient))))
                 ;; no reflex order yet: the action applies
                 (is (= 201 (nth-value
                             0 (curl-rest
                                "POST" "/fhir/Observation"
                                (wf-observation-json patient "wf-reflex")))))
                 (is (= 1 (wf-wait-processed plan 1)))
                 (is (= 1 (subject-orders)))
                 ;; a second, identical result finds the order it made
                 (is (= 201 (nth-value
                             0 (curl-rest
                                "POST" "/fhir/Observation"
                                (wf-observation-json patient "wf-reflex")))))
                 (is (= 2 (wf-wait-processed plan 2)))
                 (is (= 1 (subject-orders)))
                 (is (= 1 (wf-single "SELECT count(*) FROM r4.wf_event
                                      WHERE plan_url = $1
                                        AND status = 'skipped'"
                                     plan)))))
          (wf-remove-definitions)))))

(deftest test-workflow-cascade ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (progn
        (ensure-server)
        (unwind-protect
             (let ((plan-a (format nil "~a|1" +wf-arrival-plan+))
                   (plan-b (format nil "~a|1" +wf-cascade-b-plan+))
                   (patient (create-patient "Cascade")))
               (wf-remove-definitions)
               (is (= 201 (first (wf-post "/fhir/ActivityDefinition"
                                          (wf-validation-task-activity)))))
               (is (= 201 (first
                           (wf-post
                            "/fhir/ActivityDefinition"
                            (wf-activity-json
                             +wf-cascade-b-activity+ "Communication"
                             "status" "'completed'"
                             "about[0].reference" "'Task/' + %current.id"
                             "payload[0].contentString"
                             "'Task ' + %current.status")))))
               (is (= 201 (first
                           (wf-post
                            "/fhir/PlanDefinition"
                            (wf-plan-with-action
                             +wf-arrival-plan+ "Observation" "data-added"
                             "%current.code.coding.where(code = 'wf-cascade').exists()"
                             "create-validation-task"
                             :canonical +wf-task-activity+)))))
               (is (= 201 (first
                           (wf-post
                            "/fhir/PlanDefinition"
                            (wf-plan-with-action
                             +wf-cascade-b-plan+ "Task" "data-added"
                             "%current.code.coding.where(code = 'technical-validation').exists()"
                             "notify-on-task"
                             :canonical +wf-cascade-b-activity+)))))
               (multiple-value-bind (status body)
                   (curl-rest "POST" "/fhir/Observation"
                              (wf-observation-json patient "wf-cascade"))
                 (is (= 201 status))
                 (let ((observation (fetch-json-string "id" body)))
                   (is (= 1 (wf-wait-done plan-a 1)))
                   (is (= 1 (wf-wait-done plan-b 1)))
                   (let* ((task (wf-json "SELECT j::text FROM r4.task
                                          WHERE j->'focus'->>'reference' = $1"
                                         (format nil "Observation/~a"
                                                 observation)))
                          (task-ref (format nil "Task/~a" (wf-nav task "id")))
                          (communication
                            (wf-json "SELECT j::text FROM r4.communication
                                      WHERE j->'about'->0->>'reference' = $1"
                                     task-ref)))
                     (is (not (null communication)))
                     (is (equal "Task requested"
                                (wf-nav communication "payload" 0
                                        "contentString")))
                     ;; the client write's event is depth 0, the one the
                     ;; engine's own write enqueued is depth 1
                     (is (equal '(0) (first (wf-query
                                             "SELECT depth FROM r4.wf_event
                                              WHERE plan_url = $1" plan-a))))
                     (is (equal '(1) (first (wf-query
                                             "SELECT depth FROM r4.wf_event
                                              WHERE plan_url = $1" plan-b))))
                     ;; the chain: Observation -> Task -> Communication
                     (is (equal (format nil "Observation/~a" observation)
                                (wf-nav (wf-provenance-for task-ref)
                                        "entity" 0 "what" "reference")))
                     (is (equal task-ref
                                (wf-nav (wf-provenance-for
                                         (format nil "Communication/~a"
                                                 (wf-nav communication "id")))
                                        "entity" 0 "what" "reference")))))))
          (wf-remove-definitions)))))

(deftest test-workflow-upload-order ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (progn
        (ensure-server)
        (unwind-protect
             (let ((plan (format nil "~a|1" +wf-arrival-plan+))
                   (patient (create-patient "Order")))
               (wf-remove-definitions)
               ;; the plan first, naming an ActivityDefinition nothing
               ;; has uploaded yet
               (is (= 201 (first
                           (wf-post
                            "/fhir/PlanDefinition"
                            (wf-plan-with-action
                             +wf-arrival-plan+ "Observation" "data-added"
                             "%current.code.coding.where(code = 'wf-order').exists()"
                             "create-validation-task"
                             :canonical +wf-task-activity+)))))
               (is (= 201 (nth-value
                           0 (curl-rest
                              "POST" "/fhir/Observation"
                              (wf-observation-json patient "wf-order")))))
               (is (= 1 (wf-wait-done plan 1)))
               (is (= 0 (wf-single "SELECT count(*) FROM r4.task
                                    WHERE j->'for'->>'reference' = $1"
                                   (format nil "Patient/~a" patient))))
               ;; the ActivityDefinition arrives and the registry rebuild
               ;; resolves the action
               (is (= 201 (first (wf-post "/fhir/ActivityDefinition"
                                          (wf-validation-task-activity)))))
               (is (= 201 (nth-value
                           0 (curl-rest
                              "POST" "/fhir/Observation"
                              (wf-observation-json patient "wf-order")))))
               (is (= 2 (wf-wait-done plan 2)))
               (is (= 1 (wf-single "SELECT count(*) FROM r4.task
                                    WHERE j->'for'->>'reference' = $1"
                                   (format nil "Patient/~a" patient)))))
          (wf-remove-definitions)))))

(deftest test-workflow-invalid-engine-output ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (progn
        (ensure-server)
        (let ((was fhirabend::*validate-writes*)
              (compile fhirabend::*compile-validators*)
              (backoff fhirabend::*workflow-backoff-seconds*))
          (unwind-protect
               (let ((plan (format nil "~a|1" +wf-arrival-plan+))
                     (patient (create-patient "Invalid")))
                 ;; SETF, not a binding: the worker reads the schedule from its
                 ;; own thread
                 (setf fhirabend::*workflow-backoff-seconds* 0)
                 (setf fhirabend::*validate-writes* t
                       ;; interpreted tier only, no background compile
                       fhirabend::*compile-validators* nil)
                 (wf-remove-definitions)
                 ;; Task.intent is 1..1: without it the Task fails the write gate
                 (is (= 201 (first
                             (wf-post "/fhir/ActivityDefinition"
                                      (wf-activity-json
                                       +wf-task-activity+ "Task"
                                       "status" "'requested'"
                                       "for.reference"
                                       "%current.subject.reference")))))
                 (is (= 201 (first
                             (wf-post
                              "/fhir/PlanDefinition"
                              (wf-plan-with-action
                               +wf-arrival-plan+ "Observation" "data-added"
                               "%current.code.coding.where(code = 'wf-invalid').exists()"
                               "create-validation-task"
                               :canonical +wf-task-activity+)))))
                 (is (= 201 (nth-value
                             0 (curl-rest
                                "POST" "/fhir/Observation"
                                (wf-observation-json patient "wf-invalid")))))
                 (is (= 1 (wf-wait-processed plan 1)))
                 (is (equal "failed"
                            (wf-single "SELECT status FROM r4.wf_event
                                        WHERE plan_url = $1" plan)))
                 (is (= 0 (wf-single "SELECT count(*) FROM r4.task
                                      WHERE j->'for'->>'reference' = $1"
                                     (format nil "Patient/~a" patient))))
                 ;; the client's own write stands
                 (is (= 1 (wf-single "SELECT count(*) FROM r4.observation
                                      WHERE j->'subject'->>'reference' = $1"
                                     (format nil "Patient/~a" patient)))))
            (setf fhirabend::*validate-writes* was
                  fhirabend::*compile-validators* compile
                  fhirabend::*workflow-backoff-seconds* backoff)
            (wf-remove-definitions))))))

(defparameter +wf-overdue-plan+
  "http://example.test/PlanDefinition/wf-result-overdue")
(defparameter +wf-escalate-activity+
  "http://example.test/ActivityDefinition/wf-escalate-overdue")

(defparameter +wf-hour-offset+
  "{\"value\":1,\"unit\":\"h\",\"system\":\"http://unitsofmeasure.org\",\"code\":\"h\"}")

(defun wf-overdue-plan-json (&key (url +wf-overdue-plan+) (version "1")
                               (target "escalate")
                               (relationship "before-start")
                               (offset +wf-hour-offset+))
  (format nil
          "{\"resourceType\":\"PlanDefinition\",\"url\":\"~a\",
            \"version\":\"~a\",\"status\":\"active\",
            \"action\":[
              {\"id\":\"specimen-received\",
               \"trigger\":[{\"type\":\"data-added\",
                 \"data\":[{\"type\":\"Specimen\"}],
                 \"condition\":{\"language\":\"text/fhirpath\",
                   \"expression\":\"%current.status = 'available'\"}}],
               \"relatedAction\":[{\"targetId\":\"~a\",
                 \"relationship\":\"~a\",\"offsetDuration\":~a}]},
              {\"id\":\"escalate\",
               \"input\":[{\"id\":\"results\",
                 \"requirement\":{\"type\":\"Observation\",
                   \"extension\":[{\"url\":\"http://fhirabend.org/StructureDefinition/expression-filter\",
                     \"extension\":[{\"url\":\"searchParam\",\"valueString\":\"specimen\"},
                       {\"url\":\"expression\",\"valueExpression\":{
                          \"language\":\"text/fhirpath\",
                          \"expression\":\"'Specimen/' + %current.id\"}}]}]}}],
               \"condition\":[{\"kind\":\"applicability\",
                 \"expression\":{\"language\":\"text/fhirpath\",
                   \"expression\":\"%results.where(status = 'final').empty()\"}}],
               \"definitionCanonical\":\"~a\"}]}"
          url version target relationship offset +wf-escalate-activity+))

(defun wf-escalate-activity-json ()
  (wf-activity-json
   +wf-escalate-activity+ "Communication"
   "status" "'completed'"
   "about[0].reference" "'Specimen/' + %current.id"
   "payload[0].contentString" "'no final result for ' + %current.id"))

(defun wf-sweep ()
  (let ((tenant (gethash "r4" fhirabend::*tenants*)))
    (fhirabend::with-tenant (tenant)
      (postmodern:with-connection fhirabend:*db-spec*
        (fhirabend::%workflow-sweep-timers)))))

(defun wf-due-now (plan-url)
  (wf-query "UPDATE r4.wf_timer SET fires_at = now() - interval '1 second'
             WHERE plan_url = $1" plan-url))

(defun wf-timer-rows (plan-url)
  (wf-query "SELECT status, target_action_id, rtype, rversion, depth,
                    fires_at > now() + interval '3500 seconds'
             FROM r4.wf_timer WHERE plan_url = $1 ORDER BY id"
            plan-url))

(defun wf-arm-overdue (&key (version "1") (offset +wf-hour-offset+))
  (wf-remove-definitions)
  (is (= 201 (first (wf-post "/fhir/ActivityDefinition"
                             (wf-escalate-activity-json)))))
  (is (= 201 (first (wf-post "/fhir/PlanDefinition"
                             (wf-overdue-plan-json :version version
                                                   :offset offset)))))
  (multiple-value-bind (status body)
      (curl-rest "POST" "/fhir/Specimen"
                 "{\"resourceType\":\"Specimen\",\"status\":\"available\"}")
    (is (= 201 status))
    (let ((specimen (fetch-json-string "id" body))
          (plan (format nil "~a|~a" +wf-overdue-plan+ version)))
      (is (= 1 (wf-wait-processed plan 1)))
      specimen)))

(defun wf-post-final-observation (specimen)
  (first (wf-post "/fhir/Observation"
                  (format nil
                          "{\"resourceType\":\"Observation\",\"status\":\"final\",
                            \"code\":{\"coding\":[{\"system\":\"http://example.test/cs\",
                                                   \"code\":\"wf-overdue\"}]},
                            \"specimen\":{\"reference\":\"Specimen/~a\"}}"
                          specimen))))

(defun wf-communications-about (specimen)
  (wf-single "SELECT count(*) FROM r4.communication
              WHERE j->'about'->0->>'reference' = $1"
             (format nil "Specimen/~a" specimen)))

(deftest test-workflow-timer-escalation ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (progn
        (ensure-server)
        (unwind-protect
             (let* ((plan (format nil "~a|1" +wf-overdue-plan+))
                    (specimen (wf-arm-overdue)))
               ;; armed, not yet due: the offset landed as an hour
               (destructuring-bind (status target rtype rversion depth
                                    an-hour-out)
                   (first (wf-timer-rows plan))
                 (is (equal "pending" status))
                 (is (equal "escalate" target))
                 (is (equal "Specimen" rtype))
                 (is (= 1 rversion))
                 ;; a timer hop is a cascade hop: the arming event is depth 0,
                 ;; the timer it armed depth 1
                 (is (= 1 depth))
                 (is (eq t an-hour-out)))
               (is (= 1 (wf-event-count plan)))
               (wf-due-now plan)
               (is (= 1 (wf-sweep)))
               (is (equal "done" (wf-single
                                  "SELECT status FROM r4.wf_timer
                                   WHERE plan_url = $1" plan)))
               (is (= 2 (wf-event-count plan)))
               (is (= 2 (wf-wait-processed plan 2)))
               (destructuring-bind (status rtype rversion action-id kind)
                   (second (wf-event-rows plan))
                 (declare (ignore rversion))
                 (is (equal "done" status))
                 (is (equal "Specimen" rtype))
                 (is (equal "escalate" action-id))
                 (is (equal "timer" kind)))
               (is (= 1 (wf-communications-about specimen)))
               ;; the Provenance names the Specimen the timer carried
               (let* ((communication
                        (wf-json "SELECT j::text FROM r4.communication
                                  WHERE j->'about'->0->>'reference' = $1"
                                 (format nil "Specimen/~a" specimen)))
                      (provenance
                        (wf-provenance-for
                         (format nil "Communication/~a"
                                 (wf-nav communication "id")))))
                 (is (equal (format nil "Specimen/~a" specimen)
                            (wf-nav provenance "entity" 0 "what"
                                    "reference")))))
          (wf-remove-definitions)))))

(deftest test-workflow-timer-applicability-at-fire ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (progn
        (ensure-server)
        (unwind-protect
             (let* ((plan (format nil "~a|1" +wf-overdue-plan+))
                    (specimen (wf-arm-overdue)))
               (is (= 201 (wf-post-final-observation specimen)))
               (wf-due-now plan)
               (is (= 1 (wf-sweep)))
               (is (= 2 (wf-wait-processed plan 2)))
               (is (equal "skipped"
                          (wf-single "SELECT status FROM r4.wf_event
                                      WHERE plan_url = $1
                                        AND trigger_kind = 'timer'"
                                     plan)))
               (is (= 0 (wf-communications-about specimen))))
          (wf-remove-definitions)))))

(deftest test-workflow-timer-refusals ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (progn
        (ensure-server)
        (flet ((post (&rest arguments)
                 (multiple-value-list
                  (curl-rest "POST" "/fhir/PlanDefinition"
                             (apply #'wf-overdue-plan-json arguments)))))
          (destructuring-bind (status body &rest rest)
              (post :url "http://example.test/PlanDefinition/wf-bad-target"
                    :target "no-such-action")
            (declare (ignore rest))
            (is (= 422 status))
            (is (search "\"resourceType\":\"OperationOutcome\"" body))
            (is (search "names no action" body)))
          (destructuring-bind (status body &rest rest)
              (post :url "http://example.test/PlanDefinition/wf-bad-rel"
                    :relationship "after-end")
            (declare (ignore rest))
            (is (= 422 status))
            (is (search "is not supported" body)))
          (destructuring-bind (status body &rest rest)
              (post :url "http://example.test/PlanDefinition/wf-bad-unit"
                    :offset "{\"value\":4,\"unit\":\"kg\",\"system\":\"http://unitsofmeasure.org\",\"code\":\"kg\"}")
            (declare (ignore rest))
            (is (= 422 status))
            (is (search "UCUM time code" body)))))))

(defparameter +wf-month-offset+
  "{\"value\":1,\"unit\":\"mo\",\"system\":\"http://unitsofmeasure.org\",\"code\":\"mo\"}")

(defun wf-offset-at (base value code)
  (let ((offset (fhirabend::%wf-offset
                 (jaysimd:parse
                  (format nil "{\"value\":~a,\"code\":\"~a\"}"
                          value code)))))
    (when offset
      (wf-single "SELECT to_char(($1::timestamptz
                                  + make_interval(months => $2::int,
                                                  secs => $3::float8))
                                 AT TIME ZONE 'UTC',
                                 'YYYY-MM-DD HH24:MI')"
                 base (car offset) (float (cdr offset) 1d0)))))

(deftest test-workflow-calendar-offsets ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (progn
        (ensure-server)
        ;; edge cases: a month end the next month lacks, and a leap day
        ;; a year later
        (is (equal "2023-02-28 12:00"
                   (wf-offset-at "2023-01-31T12:00:00Z" 1 "mo")))
        (is (equal "2025-02-28 12:00"
                   (wf-offset-at "2024-02-29T12:00:00Z" 1 "a")))
        ;; and the ordinary readings around them
        (is (equal "2023-03-31 12:00"
                   (wf-offset-at "2023-01-31T12:00:00Z" 2 "mo")))
        (is (equal "2024-01-31 12:00"
                   (wf-offset-at "2023-01-31T12:00:00Z" 1 "a")))
        (is (equal "2023-01-31 16:00"
                   (wf-offset-at "2023-01-31T12:00:00Z" 4 "h")))
        ;; thirty days would have been 2023-03-02
        (is (not (equal "2023-03-02 12:00"
                        (wf-offset-at "2023-01-31T12:00:00Z" 1 "mo"))))
        (is (null (wf-offset-at "2023-01-31T12:00:00Z" 1.5 "mo")))
        (unwind-protect
             (let ((plan (format nil "~a|1" +wf-overdue-plan+)))
               (wf-arm-overdue :offset +wf-month-offset+)
               (is (eq t (wf-single
                          "SELECT fires_at = armed + interval '1 month'
                           FROM r4.wf_timer WHERE plan_url = $1" plan)))
               (destructuring-bind (status body &rest rest)
                   (multiple-value-list
                    (curl-rest
                     "POST" "/fhir/PlanDefinition"
                     (wf-overdue-plan-json
                      :url "http://example.test/PlanDefinition/wf-half-month"
                      :offset "{\"value\":1.5,\"unit\":\"mo\",\"system\":\"http://unitsofmeasure.org\",\"code\":\"mo\"}")))
                 (declare (ignore rest))
                 (is (= 422 status))
                 (is (search "whole number of months" body))))
          (wf-remove-definitions)))))

(deftest test-workflow-timer-orphaned ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (progn
        (ensure-server)
        (unwind-protect
             (let* ((plan (format nil "~a|1" +wf-overdue-plan+))
                    (specimen (wf-arm-overdue)))
               ;; version 2 replaces version 1: the rebuilt registry has no
               ;; entry for the armed timer's "<url>|1|escalate"
               (wf-query "DELETE FROM r4.plandefinition
                          WHERE j->>'url' = $1 AND j->>'version' = '1'"
                         +wf-overdue-plan+)
               (is (= 201 (first (wf-post
                                  "/fhir/PlanDefinition"
                                  (wf-overdue-plan-json :version "2")))))
               (wf-due-now plan)
               (is (= 0 (wf-sweep)))
               (is (equal "orphaned"
                          (wf-single "SELECT status FROM r4.wf_timer
                                      WHERE plan_url = $1" plan)))
               (is (= 1 (wf-event-count plan)))
               (is (= 0 (wf-communications-about specimen))))
          (wf-remove-definitions)))))

(deftest test-workflow-timer-idempotency ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (progn
        (ensure-server)
        (unwind-protect
             (let ((plan (format nil "~a|1" +wf-overdue-plan+)))
               (wf-arm-overdue)
               (wf-due-now plan)
               (is (= 1 (wf-sweep)))
               ;; as if the mark had been rolled back after the insert
               (wf-query "UPDATE r4.wf_timer SET status = 'pending',
                                                 processed = NULL
                          WHERE plan_url = $1" plan)
               (wf-due-now plan)
               (is (= 1 (wf-sweep)))
               (is (= 1 (wf-single "SELECT count(*) FROM r4.wf_event
                                    WHERE plan_url = $1
                                      AND trigger_kind = 'timer'"
                                   plan))))
          (wf-remove-definitions)))))

(defparameter +wf-cycle-a-plan+
  "http://example.test/PlanDefinition/wf-cycle-a")
(defparameter +wf-cycle-b-plan+
  "http://example.test/PlanDefinition/wf-cycle-b")
(defparameter +wf-cycle-observation-activity+
  "http://example.test/ActivityDefinition/wf-cycle-observation")

(defparameter +wf-justification+
  "the loop terminates on the specimen status; reviewed 2023-05-03")

(defun wf-observation-activity-json ()
  (wf-activity-json +wf-cycle-observation-activity+ "Observation"
                    "status" "'final'"))

(defun wf-cycle-plan (url rtype canonical action-id &key override)
  (wf-plan-with-action url rtype "data-added" "true" action-id
                       :canonical canonical :override override))

(defun wf-install-cycle-halves ()
  (wf-remove-definitions)
  (is (= 201 (first (wf-post "/fhir/ActivityDefinition"
                             (wf-validation-task-activity)))))
  (is (= 201 (first (wf-post "/fhir/ActivityDefinition"
                             (wf-observation-activity-json)))))
  ;; on its own an acyclic definition set: no false positive
  (is (= 201 (first (wf-post "/fhir/PlanDefinition"
                             (wf-cycle-plan +wf-cycle-a-plan+ "Observation"
                                            +wf-task-activity+
                                            "create-task"))))))

(deftest test-workflow-cascade-cycle-refused ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (progn
        (ensure-server)
        (unwind-protect
             (progn
               (wf-install-cycle-halves)
               (destructuring-bind (status body &rest rest)
                   (wf-post "/fhir/PlanDefinition"
                            (wf-cycle-plan +wf-cycle-b-plan+ "Task"
                                           +wf-cycle-observation-activity+
                                           "create-observation"))
                 (declare (ignore rest))
                 (is (= 422 status))
                 (is (search "\"resourceType\":\"OperationOutcome\"" body))
                 (is (search "cascade cycle" body))
                 ;; both hops, both edges, and the chain closing on the
                 ;; action it started from
                 (is (search "wf-cycle-a|1/create-task" body))
                 (is (search "wf-cycle-b|1/create-observation" body))
                 (is (search "-> Task ->" body))
                 (is (search "-> Observation ->" body)))
               ;; refused means not stored: the registry is unchanged
               (is (= 0 (wf-single "SELECT count(*) FROM r4.plandefinition
                                    WHERE j->>'url' = $1"
                                   +wf-cycle-b-plan+))))
          (wf-remove-definitions)))))

(deftest test-workflow-cascade-cycle-override ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (progn
        (ensure-server)
        (unwind-protect
             (progn
               (wf-install-cycle-halves)
               (is (= 201 (first
                           (wf-post
                            "/fhir/PlanDefinition"
                            (wf-cycle-plan +wf-cycle-b-plan+ "Task"
                                           +wf-cycle-observation-activity+
                                           "create-observation"
                                           :override +wf-justification+)))))
               (let ((audit (wf-json "SELECT j::text FROM r4.auditevent
                                      WHERE j->>'outcomeDesc' = $1"
                                     +wf-justification+)))
                 (is (not (null audit)))
                 (is (equal "C" (wf-nav audit "action")))
                 (is (equal "rest" (wf-nav audit "type" "code")))
                 (is (equal (format nil "~a|1" +wf-cycle-b-plan+)
                            (wf-nav audit "entity" 0 "what" "identifier"
                                    "value")))
                 (is (search "-> Task ->"
                             (wf-nav audit "entity" 0 "what" "display")))))
          (wf-query "DELETE FROM r4.auditevent
                     WHERE j->>'outcomeDesc' = $1" +wf-justification+)
          (wf-remove-definitions)))))

(deftest test-workflow-cascade-self-cycle ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (progn
        (ensure-server)
        (unwind-protect
             (progn
               (wf-remove-definitions)
               (is (= 201 (first (wf-post "/fhir/ActivityDefinition"
                                          (wf-validation-task-activity)))))
               (destructuring-bind (status body &rest rest)
                   (wf-post "/fhir/PlanDefinition"
                            (wf-cycle-plan +wf-cycle-a-plan+ "Task"
                                           +wf-task-activity+ "task-loop"))
                 (declare (ignore rest))
                 (is (= 422 status))
                 (is (search "cascade cycle" body))
                 (is (search "wf-cycle-a|1/task-loop -> Task -> " body)))
               ;; (f) the extension present, the justification empty
               (destructuring-bind (status body &rest rest)
                   (wf-post "/fhir/PlanDefinition"
                            (wf-cycle-plan +wf-cycle-a-plan+ "Task"
                                           +wf-task-activity+ "task-loop"
                                           :override ""))
                 (declare (ignore rest))
                 (is (= 422 status))
                 (is (search "needs a non-empty valueString" body))))
          (wf-remove-definitions)))))

(deftest test-workflow-cascade-cycle-by-activity ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (progn
        (ensure-server)
        (unwind-protect
             (progn
               (wf-remove-definitions)
               (is (= 201 (first (wf-post "/fhir/ActivityDefinition"
                                          (wf-validation-task-activity)))))
               (is (= 201 (first
                           (wf-post "/fhir/PlanDefinition"
                                    (wf-cycle-plan +wf-cycle-a-plan+
                                                   "Observation"
                                                   +wf-task-activity+
                                                   "create-task")))))
               ;; the Task -> ? half: its ActivityDefinition is not stored yet,
               ;; so the action writes nothing and no cycle exists
               (is (= 201 (first
                           (wf-post "/fhir/PlanDefinition"
                                    (wf-cycle-plan
                                     +wf-cycle-b-plan+ "Task"
                                     +wf-cycle-observation-activity+
                                     "create-observation")))))
               (destructuring-bind (status body &rest rest)
                   (wf-post "/fhir/ActivityDefinition"
                            (wf-observation-activity-json))
                 (declare (ignore rest))
                 (is (= 422 status))
                 (is (search "cascade cycle" body))
                 (is (search "wf-cycle-b|1/create-observation" body)))
               (is (= 0 (wf-single "SELECT count(*) FROM r4.activitydefinition
                                    WHERE j->>'url' = $1"
                                   +wf-cycle-observation-activity+))))
          (wf-remove-definitions)))))

(deftest test-workflow-cascade-registry-degrade ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (progn
        (ensure-server)
        (unwind-protect
             (let ((patient (create-patient "Degrade")))
               (wf-install-cycle-halves)
               ;; straight into the table, the way an IG load reaches it
               (wf-query "INSERT INTO r4.plandefinition (id, j)
                          VALUES ($1, $2::jsonb)"
                         (fhirabend::%v4-uuid)
                         (wf-cycle-plan +wf-cycle-b-plan+ "Task"
                                        +wf-cycle-observation-activity+
                                        "create-observation"))
               (fhirabend::%build-workflow-registry
                (gethash "r4" fhirabend::*tenants*))
               (let ((actions (fhirabend::tenant-workflow-actions
                               (gethash "r4" fhirabend::*tenants*))))
                 (flet ((activity (plan action)
                          (let ((trigger (gethash (format nil "~a|1|~a"
                                                          plan action)
                                                  actions)))
                            (is (not (null trigger)))
                            (fhirabend::wf-trigger-activity trigger))))
                   ;; both actions are on the cycle and neither writes
                   (is (null (activity +wf-cycle-a-plan+ "create-task")))
                   (is (null (activity +wf-cycle-b-plan+
                                       "create-observation")))))
               ;; the trigger still records its event; nothing is applied
               (let ((plan (format nil "~a|1" +wf-cycle-a-plan+)))
                 (is (= 201 (nth-value
                             0 (curl-rest
                                "POST" "/fhir/Observation"
                                (wf-observation-json patient "wf-degrade")))))
                 (is (= 1 (wf-wait-done plan 1)))
                 (is (= 0 (wf-single "SELECT count(*) FROM r4.task
                                      WHERE j->'for'->>'reference' = $1"
                                     (format nil "Patient/~a" patient))))))
          (wf-remove-definitions)))))

(defparameter +wf-fanout-plan+
  "http://example.test/PlanDefinition/wf-cql-fanout")
(defparameter +wf-fanout-activity+
  "http://example.test/ActivityDefinition/wf-cql-task-per-order")
(defparameter +wf-window-plan+
  "http://example.test/PlanDefinition/wf-cql-window")
(defparameter +wf-undeclared-plan+
  "http://example.test/PlanDefinition/wf-cql-undeclared")
(defparameter +wf-undeclared-activity+
  "http://example.test/ActivityDefinition/wf-cql-undeclared")

(defparameter +wf-fanout-produce+
  "(orders) S return Tuple { status: 'requested', intent: 'order', focus: Tuple { reference: 'ServiceRequest/' + S.id } }")

(defparameter +wf-orders-input+
  "{\"id\":\"orders\",
    \"requirement\":{\"type\":\"ServiceRequest\",
      \"codeFilter\":[{\"path\":\"code\",
        \"code\":[{\"system\":\"http://example.test/cs\",
                   \"code\":\"wf-fanout\"}]}],
      \"extension\":[{\"url\":\"http://fhirabend.org/StructureDefinition/expression-filter\",
        \"extension\":[{\"url\":\"searchParam\",\"valueString\":\"subject\"},
          {\"url\":\"expression\",\"valueExpression\":{
             \"language\":\"text/fhirpath\",
             \"expression\":\"%current.subject.reference\"}}]}]}}")

(defun wf-cql-activity-json (url kind &key produce values)
  (format nil
          "{\"resourceType\":\"ActivityDefinition\",\"url\":\"~a\",
            \"version\":\"1\",\"status\":\"active\"~@[,\"kind\":\"~a\"~]~
            ~@[,\"extension\":[{\"url\":\"http://fhirabend.org/StructureDefinition/cql-produce\",
              \"valueExpression\":{\"language\":\"text/cql\",
                                   \"expression\":\"~a\"}}]~]~
            ~@[,\"dynamicValue\":[~{~a~^,~}]~]}"
          url kind produce
          (loop for (path language expression) in values
                collect (format nil
                                "{\"path\":\"~a\",
                                  \"expression\":{\"language\":\"~a\",
                                                  \"expression\":\"~a\"}}"
                                path language expression))))

(defun wf-post-order (patient)
  (fetch-json-string
   "id"
   (nth-value
    1 (curl-rest "POST" "/fhir/ServiceRequest"
                 (format nil
                         "{\"resourceType\":\"ServiceRequest\",
                           \"status\":\"active\",\"intent\":\"order\",
                           \"code\":{\"coding\":[{\"system\":\"http://example.test/cs\",
                                                  \"code\":\"wf-fanout\"}]},
                           \"subject\":{\"reference\":\"Patient/~a\"}}"
                         patient)))))

(defun wf-install-fanout ()
  (wf-remove-definitions)
  (list
   (first (wf-post "/fhir/ActivityDefinition"
                   (wf-cql-activity-json
                    +wf-fanout-activity+ "Task"
                    :produce +wf-fanout-produce+
                    :values '(("for.reference" "text/cql"
                               "current.subject.reference")))))
   (first (wf-post "/fhir/PlanDefinition"
                   (wf-plan-with-action
                    +wf-fanout-plan+ "Observation" "data-added"
                    "%current.code.coding.where(code = 'wf-fanout-trigger').exists()"
                    "task-per-order"
                    :canonical +wf-fanout-activity+
                    :input +wf-orders-input+)))))

(defun wf-tasks-for (patient)
  (wf-single "SELECT count(*) FROM r4.task
              WHERE j->'for'->>'reference' = $1"
             (format nil "Patient/~a" patient)))

(defun wf-provenance-count-for (patient)
  (wf-single "SELECT count(*) FROM r4.provenance
              WHERE j->'target'->0->>'reference' IN
                    (SELECT 'Task/' || (j->>'id') FROM r4.task
                      WHERE j->'for'->>'reference' = $1)"
             (format nil "Patient/~a" patient)))

(defun wf-audit-entities-for (patient)
  (wf-single "SELECT jsonb_array_length(j->'entity') FROM r4.auditevent
              WHERE j->'entity'->2->'what'->>'reference' IN
                    (SELECT 'Task/' || (j->>'id') FROM r4.task
                      WHERE j->'for'->>'reference' = $1)"
             (format nil "Patient/~a" patient)))

(defun wf-applied-count ()
  (svref fhirabend::*workflow-stats* 4))

(deftest test-workflow-cql-fanout ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (progn
        (ensure-server)
        (unwind-protect
             (let* ((plan (format nil "~a|1" +wf-fanout-plan+))
                    (patient (create-patient "Fanout"))
                    (orders (list (wf-post-order patient)
                                  (wf-post-order patient)
                                  (wf-post-order patient))))
               (is (equal '(201 201) (wf-install-fanout)))
               (is (= 201 (nth-value
                           0 (curl-rest
                              "POST" "/fhir/Observation"
                              (wf-observation-json patient
                                                   "wf-fanout-trigger")))))
               (is (= 1 (wf-wait-done plan 1)))
               (is (= 3 (wf-tasks-for patient)))
               ;; every produced element names one of the fetched orders
               (dolist (order orders)
                 (is (= 1 (wf-single
                           "SELECT count(*) FROM r4.task
                            WHERE j->'focus'->>'reference' = $1
                              AND j->>'status' = 'requested'
                              AND j->>'intent' = 'order'"
                           (format nil "ServiceRequest/~a" order)))))
               ;; one Provenance per written resource
               (is (= 3 (wf-provenance-count-for patient)))
               ;; the one AuditEvent of the event names all three
               (is (= 5 (wf-audit-entities-for patient))))
          (wf-remove-definitions)))))

(deftest test-workflow-cql-fanout-of-zero ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (progn
        (ensure-server)
        (unwind-protect
             (let ((plan (format nil "~a|1" +wf-fanout-plan+))
                   ;; no ServiceRequest at all for this patient
                   (patient (create-patient "Empty"))
                   (applied (wf-applied-count))
                   (audits (wf-audit-count)))
               (is (equal '(201 201) (wf-install-fanout)))
               (is (= 201 (nth-value
                           0 (curl-rest
                              "POST" "/fhir/Observation"
                              (wf-observation-json patient
                                                   "wf-fanout-trigger")))))
               (is (= 1 (wf-wait-done plan 1)))
               (is (= 0 (wf-tasks-for patient)))
               (is (= 0 (wf-single "SELECT count(*) FROM r4.wf_event
                                    WHERE plan_url = $1
                                      AND status IN ('skipped','failed')"
                                   plan)))
               (is (> (wf-applied-count) applied))
               (is (= 0 (wf-provenance-count-for patient)))
               ;; the AuditEvent stands, naming no written resource
               (is (= (1+ audits) (wf-audit-count))))
          (wf-remove-definitions)))))

(deftest test-workflow-cql-applicability ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (progn
        (ensure-server)
        (unwind-protect
             (let ((plan (format nil "~a|1" +wf-window-plan+))
                   (patient (create-patient "Window")))
               (wf-remove-definitions)
               (is (= 201 (first (wf-post "/fhir/ActivityDefinition"
                                          (wf-validation-task-activity)))))
               (is (= 201 (first
                           (wf-post
                            "/fhir/PlanDefinition"
                            (wf-plan-with-action
                             +wf-window-plan+ "Observation" "data-added"
                             "%current.code.coding.where(code = 'wf-window').exists()"
                             "in-window"
                             :canonical +wf-task-activity+
                             :language "text/cql"
                             :applicability
                             "ToDate(current.effectiveDateTime) in Interval[@2020-01-01, @2020-12-31]")))))
               (flet ((observe (date)
                        (nth-value
                         0 (curl-rest
                            "POST" "/fhir/Observation"
                            (wf-observation-json
                             patient "wf-window" "final"
                             (format nil "\"effectiveDateTime\":\"~a\""
                                     date))))))
                 (is (= 201 (observe "2020-06-01")))
                 (is (= 1 (wf-wait-processed plan 1)))
                 (is (= 1 (wf-tasks-for patient)))
                 (is (= 201 (observe "2019-06-01")))
                 (is (= 2 (wf-wait-processed plan 2)))
                 ;; outside the window: skipped, and no second Task
                 (is (= 1 (wf-tasks-for patient)))
                 (is (= 1 (wf-single "SELECT count(*) FROM r4.wf_event
                                      WHERE plan_url = $1
                                        AND status = 'skipped'"
                                     plan)))))
          (wf-remove-definitions)))))

(deftest test-workflow-cql-refusals ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (progn
        (ensure-server)
        (flet ((post (path body) (multiple-value-list
                                  (curl-rest "POST" path body))))
          (destructuring-bind (status body &rest rest)
              (post "/fhir/ActivityDefinition"
                    (wf-cql-activity-json
                     "http://example.test/ActivityDefinition/cql-bad" "Task"
                     :values '(("status" "text/cql" "1 +"))))
            (declare (ignore rest))
            (is (= 422 status))
            (is (search "\"resourceType\":\"OperationOutcome\"" body))
            (is (search "is not CQL this engine compiles" body)))
          ;; fluent functions are refused as outside the subset, in
          ;; schematicl's own wording
          (destructuring-bind (status body &rest rest)
              (post "/fhir/ActivityDefinition"
                    (wf-cql-activity-json
                     "http://example.test/ActivityDefinition/cql-fluent" "Task"
                     :produce "define fluent function Doubled(x Integer): x * 2"))
            (declare (ignore rest))
            (is (= 422 status))
            (is (search "fluent" body)))
          (destructuring-bind (status body &rest rest)
              (post "/fhir/ActivityDefinition"
                    (wf-cql-activity-json
                     "http://example.test/ActivityDefinition/cql-no-kind" nil
                     :produce "Tuple { status: 'requested' }"))
            (declare (ignore rest))
            (is (= 422 status))
            (is (search "must name a kind" body)))
          (destructuring-bind (status body &rest rest)
              (post "/fhir/PlanDefinition"
                    (wf-plan-with-action
                     "http://example.test/PlanDefinition/cql-input" "Observation"
                     "data-added" "true" "a"
                     :input "{\"id\":\"x\",\"requirement\":{\"type\":\"ServiceRequest\",\"extension\":[{\"url\":\"http://fhirabend.org/StructureDefinition/expression-filter\",\"extension\":[{\"url\":\"searchParam\",\"valueString\":\"subject\"},{\"url\":\"expression\",\"valueExpression\":{\"language\":\"text/cql\",\"expression\":\"current.subject.reference\"}}]}]}}"))
            (declare (ignore rest))
            (is (= 422 status))
            (is (search "FHIRPath only" body)))))))

(deftest test-workflow-cql-undeclared-retrieve ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (progn
        (ensure-server)
        (unwind-protect
             (let ((plan (format nil "~a|1" +wf-undeclared-plan+))
                   (patient (create-patient "Undeclared")))
               (wf-remove-definitions)
               ;; the action declares no input, so the retrieve answers empty
               ;; although a ServiceRequest exists
               (wf-post-order patient)
               (is (= 201 (first
                           (wf-post
                            "/fhir/ActivityDefinition"
                            (wf-cql-activity-json
                             +wf-undeclared-activity+ "Task"
                             :produce "[ServiceRequest] S return Tuple { status: 'requested', intent: 'order' }"
                             :values '(("for.reference" "text/cql"
                                        "current.subject.reference")))))))
               (is (= 201 (first
                           (wf-post
                            "/fhir/PlanDefinition"
                            (wf-plan-with-action
                             +wf-undeclared-plan+ "Observation" "data-added"
                             "%current.code.coding.where(code = 'wf-undeclared').exists()"
                             "task-per-order"
                             :canonical +wf-undeclared-activity+)))))
               (is (= 201 (nth-value
                           0 (curl-rest
                              "POST" "/fhir/Observation"
                              (wf-observation-json patient "wf-undeclared")))))
               (is (= 1 (wf-wait-done plan 1)))
               (is (= 0 (wf-tasks-for patient))))
          (wf-remove-definitions)))))

(defparameter +wf-loop-plan+
  "http://example.test/PlanDefinition/wf-timer-loop")
(defparameter +wf-halfway-plan+
  "http://example.test/PlanDefinition/wf-halfway")
(defparameter +wf-halfway-activity+
  "http://example.test/ActivityDefinition/wf-halfway")
(defparameter +wf-partial-plan+
  "http://example.test/PlanDefinition/wf-partial")
(defparameter +wf-bundle-justification+
  "the bundle's loop is bounded by the specimen status; reviewed 2023-05-03")
(defparameter +wf-loop-justification+
  "the timer loop is bounded by the depth cap; reviewed 2023-05-03")

(deftest test-workflow-worker-under-rbac ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (progn
        (ensure-server)
        (let ((plan (format nil "~a|1" +wf-reflex-plan+))
              (patient (create-patient "Rbacworker")))
          (wf-remove-definitions)
          (is (= 201 (first
                      (wf-post
                       "/fhir/ActivityDefinition"
                       (wf-activity-json
                        +wf-reflex-activity+ "ServiceRequest"
                        "status" "'active'"
                        "intent" "'order'"
                        "code.coding[0].system" "'http://example.test/cs'"
                        "code.coding[0].code" "'wf-differential'"
                        "subject.reference" "%current.subject.reference")))))
          (is (= 201 (first
                      (wf-post
                       "/fhir/PlanDefinition"
                       (wf-plan-with-action
                        +wf-reflex-plan+ "Observation" "data-added"
                        "%current.code.coding.where(code = 'wf-rbac').exists()"
                        "order-differential"
                        :canonical +wf-reflex-activity+
                        :input "{\"id\":\"existingReflex\",
                                 \"requirement\":{\"type\":\"ServiceRequest\",
                                   \"codeFilter\":[{\"path\":\"code\",
                                     \"code\":[{\"system\":\"http://example.test/cs\",
                                                \"code\":\"wf-differential\"}]}],
                                   \"extension\":[{\"url\":\"http://fhirabend.org/StructureDefinition/expression-filter\",
                                     \"extension\":[{\"url\":\"searchParam\",\"valueString\":\"subject\"},
                                       {\"url\":\"expression\",\"valueExpression\":{
                                          \"language\":\"text/fhirpath\",
                                          \"expression\":\"%current.subject.reference\"}}]}]}}"
                        :applicability
                        "%existingReflex.where(status = 'active' or status = 'completed').empty()")))))
          (postmodern:with-connection fhirabend:*db-spec*
            (postmodern:query
             "INSERT INTO auth.role (name, grants) VALUES
                ('test-wf-writer',
                 '[{\"type\":\"Observation\",\"ops\":[\"create\"]}]')
              ON CONFLICT (tenant, name) DO UPDATE SET grants = EXCLUDED.grants")
            (postmodern:query
             "INSERT INTO auth.token (token, roles) VALUES
                ('tok-wf-writer', '{test-wf-writer}')
              ON CONFLICT (tenant, token) DO UPDATE SET roles = EXCLUDED.roles"))
          (fhirabend:rbac-reload)
          (setf fhirabend:*rbac* t)
          (unwind-protect
               (flet ((subject-orders ()
                        (wf-single "SELECT count(*) FROM r4.servicerequest
                                    WHERE j->'subject'->>'reference' = $1
                                      AND j->'code'->'coding'->0->>'code'
                                          = 'wf-differential'"
                                   (format nil "Patient/~a" patient)))
                      (observe ()
                        (nth-value
                         0 (curl-rest "POST" "/fhir/Observation"
                                      (wf-observation-json patient "wf-rbac")
                                      (rbac-auth "tok-wf-writer")))))
                 ;; the client write is gated as usual
                 (is (= 401 (nth-value
                             0 (curl-rest "POST" "/fhir/Observation"
                                          (wf-observation-json patient
                                                               "wf-rbac")))))
                 (is (= 201 (observe)))
                 (is (= 1 (wf-wait-processed plan 1)))
                 ;; the apply landed, although no token grants that write
                 (is (= 1 (subject-orders)))
                 ;; the second event's input search found it, which turns its
                 ;; applicability false
                 (is (= 201 (observe)))
                 (is (= 2 (wf-wait-processed plan 2)))
                 (is (= 1 (subject-orders)))
                 (is (= 1 (wf-single "SELECT count(*) FROM r4.wf_event
                                      WHERE plan_url = $1
                                        AND status = 'skipped'"
                                     plan))))
            (setf fhirabend:*rbac* nil)
            (wf-remove-definitions))))))

(defun wf-timer-loop-plan-json ()
  (format nil
          "{\"resourceType\":\"PlanDefinition\",\"url\":\"~a\",
            \"version\":\"1\",\"status\":\"active\",
            \"extension\":[{\"url\":\"http://fhirabend.org/StructureDefinition/allow-cascade-cycle\",
                            \"valueString\":\"~a\"}],
            \"action\":[{\"id\":\"loop\",
              \"trigger\":[{\"type\":\"data-added\",
                \"data\":[{\"type\":\"Specimen\"}],
                \"condition\":{\"language\":\"text/fhirpath\",
                  \"expression\":\"%current.status = 'available'\"}}],
              \"relatedAction\":[{\"targetId\":\"loop\",
                \"relationship\":\"before-start\",
                \"offsetDuration\":{\"value\":1,\"unit\":\"s\",
                  \"system\":\"http://unitsofmeasure.org\",
                  \"code\":\"s\"}}]}]}"
          +wf-loop-plan+ +wf-loop-justification+))

(deftest test-workflow-timer-depth-cap ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (progn
        (ensure-server)
        (unwind-protect
             (let ((plan (format nil "~a|1" +wf-loop-plan+))
                   (capped (svref fhirabend::*workflow-stats* 6)))
               (wf-remove-definitions)
               (is (= 201 (first (wf-post "/fhir/PlanDefinition"
                                          (wf-timer-loop-plan-json)))))
               (is (= 201 (nth-value
                           0 (curl-rest
                              "POST" "/fhir/Specimen"
                              "{\"resourceType\":\"Specimen\",\"status\":\"available\"}"))))
               (is (= 1 (wf-wait-processed plan 1)))
               ;; each sweep raises the loop's next hop; the run ends when a
               ;; hop arms nothing
               (loop for round from 1 to 40
                     do (wf-due-now plan)
                     while (plusp (wf-sweep))
                     do (wf-wait-processed plan (1+ round)))
               (is (= fhirabend::+workflow-max-depth+
                      (wf-single "SELECT count(*) FROM r4.wf_timer
                                  WHERE plan_url = $1" plan)))
               (is (= fhirabend::+workflow-max-depth+
                      (wf-single "SELECT max(depth) FROM r4.wf_timer
                                  WHERE plan_url = $1" plan)))
               (is (> (svref fhirabend::*workflow-stats* 6) capped)))
          (wf-query "DELETE FROM r4.auditevent
                     WHERE j->>'outcomeDesc' = $1" +wf-loop-justification+)
          (wf-remove-definitions)))))

(defun wf-halfway-plan-json ()
  (format nil
          "{\"resourceType\":\"PlanDefinition\",\"url\":\"~a\",
            \"version\":\"1\",\"status\":\"active\",
            \"action\":[{\"id\":\"produce\",\"title\":\"produce two\",
              \"definitionCanonical\":\"~a\",
              \"relatedAction\":[{\"actionId\":\"later\",
                \"relationship\":\"before-start\",
                \"offsetDuration\":{\"value\":1,\"unit\":\"h\",
                  \"system\":\"http://unitsofmeasure.org\",
                  \"code\":\"h\"}}],
              \"trigger\":[{\"type\":\"data-added\",
                \"data\":[{\"type\":\"Observation\"}],
                \"condition\":{\"language\":\"text/fhirpath\",
                  \"expression\":\"%current.code.coding.where(code = 'wf-halfway').exists()\"}}]},
             {\"id\":\"later\",\"title\":\"the timer's target\"}]}"
          +wf-halfway-plan+ +wf-halfway-activity+))

(deftest test-workflow-failed-event-writes-nothing ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (progn
        (ensure-server)
        (let ((was fhirabend::*validate-writes*)
              (compile fhirabend::*compile-validators*)
              (backoff fhirabend::*workflow-backoff-seconds*))
          (unwind-protect
               (let ((plan (format nil "~a|1" +wf-halfway-plan+))
                     (patient (create-patient "Halfway")))
                 (setf fhirabend::*workflow-backoff-seconds* 0)
                 (setf fhirabend::*validate-writes* t
                       fhirabend::*compile-validators* nil)
                 (wf-remove-definitions)
                 (is (= 201 (first
                             (wf-post
                              "/fhir/ActivityDefinition"
                              (wf-cql-activity-json
                               +wf-halfway-activity+ "Task"
                               :produce "{ Tuple { status: 'requested', intent: 'order' }, Tuple { status: 'requested' } }"
                               :values '(("for.reference" "text/cql"
                                          "current.subject.reference")))))))
                 (is (= 201 (first (wf-post "/fhir/PlanDefinition"
                                            (wf-halfway-plan-json)))))
                 (is (= 201 (nth-value
                             0 (curl-rest
                                "POST" "/fhir/Observation"
                                (wf-observation-json patient "wf-halfway")))))
                 (is (= 1 (wf-wait-processed plan 1)))
                 (is (equal "failed"
                            (wf-single "SELECT status FROM r4.wf_event
                                        WHERE plan_url = $1" plan)))
                 (is (= 5 (wf-single "SELECT attempts FROM r4.wf_event
                                      WHERE plan_url = $1" plan)))
                 ;; the valid first element of every attempt is gone too
                 (is (= 0 (wf-tasks-for patient)))
                 (is (= 0 (wf-provenance-count-for patient)))
                 ;; and the armed timer with it: five attempts, no rows
                 (is (= 0 (wf-single "SELECT count(*) FROM r4.wf_timer
                                      WHERE plan_url = $1" plan))))
            (setf fhirabend::*validate-writes* was
                  fhirabend::*compile-validators* compile
                  fhirabend::*workflow-backoff-seconds* backoff)
            (wf-remove-definitions))))))

(defparameter +wf-backoff-plan+
  "http://example.test/PlanDefinition/wf-backoff")

(defun wf-insert-event (key &optional (delay "0 seconds"))
  (wf-single "INSERT INTO r4.wf_event
                (rtype, rid, rversion, plan_url, action_id,
                 trigger_kind, idempotency_key, next_attempt)
              VALUES ('Observation', gen_random_uuid(), 1, $1, 'a',
                      'data-added', $2, now() + $3::interval)
              RETURNING id"
             +wf-backoff-plan+ key delay))

(defun wf-fail-event (id)
  (let ((tenant (gethash "r4" fhirabend::*tenants*)))
    (fhirabend::with-tenant (tenant)
      (postmodern:with-connection fhirabend:*db-spec*
        (fhirabend::%workflow-fail id "the handler said no")))))

(defun wf-event-schedule (id)
  (first (wf-query "SELECT status, attempts,
                           ceil(extract(epoch from
                                        next_attempt - now()))::int,
                           error
                    FROM r4.wf_event WHERE id = $1" id)))

(defun wf-claimable-p (id)
  (let ((tenant (gethash "r4" fhirabend::*tenants*)))
    (fhirabend::with-tenant (tenant)
      (postmodern:with-connection fhirabend:*db-spec*
        (postmodern:with-transaction ()
          (and (member id
                       (mapcar #'first
                               (fhirabend::%dynamic-query
                                (fhirabend::%workflow-claim-sql)
                                (list 500)))
                       :test #'=)
               t))))))

(deftest test-workflow-retry-backoff ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (progn
        (ensure-server)
        (unwind-protect
             (let ((id (wf-insert-event (format nil "wf-backoff-~a"
                                                (fhirabend::%v4-uuid)))))
               ;; enqueued and never tried: due immediately
               (is (wf-claimable-p id))
               (loop for attempt from 1 below 5
                     for delay in '(5 10 20 40)
                     do (wf-fail-event id)
                        (destructuring-bind (status attempts seconds error)
                            (wf-event-schedule id)
                          (is (equal "pending" status))
                          (is (= attempt attempts))
                          (is (= delay seconds))
                          (is (search "handler said no" error)))
                        (is (not (wf-claimable-p id))))
               ;; the budget spent: parked, with the error kept
               (wf-fail-event id)
               (destructuring-bind (status attempts seconds error)
                   (wf-event-schedule id)
                 (is (equal "failed" status))
                 (is (= 5 attempts))
                 (is (eq :null seconds))
                 (is (search "handler said no" error)))
               (is (not (wf-claimable-p id)))
               (is (not (eq :null (wf-single "SELECT processed
                                              FROM r4.wf_event
                                              WHERE id = $1" id)))))
          (wf-query "DELETE FROM r4.wf_event WHERE plan_url = $1"
                    +wf-backoff-plan+)))))

(deftest test-workflow-abandoned-rows-swept ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (progn
        (ensure-server)
        (unwind-protect
             (let* ((plan (format nil "~a|1" +wf-overdue-plan+))
                    (armed (progn (wf-arm-overdue) t))
                    ;; held back an hour, so the worker cannot process this event
                    (event (wf-insert-event
                            (format nil "wf-abandoned-~a"
                                    (fhirabend::%v4-uuid))
                            "1 hour"))
                    (definition (wf-single
                                 "SELECT id::text FROM r4.plandefinition
                                  WHERE j->>'url' = $1" +wf-overdue-plan+)))
               (is armed)
               (is (equal "pending"
                          (wf-single "SELECT status FROM r4.wf_timer
                                      WHERE plan_url = $1" plan)))
               (is (equal "pending"
                          (wf-single "SELECT status FROM r4.wf_event
                                      WHERE id = $1" event)))
               (is (= 204 (nth-value
                           0 (curl-rest
                              "DELETE"
                              (format nil "/fhir/PlanDefinition/~a"
                                      definition)))))
               ;; the tenant has no definitions now, the case the worker skips
               (is (null (wf-registry-types)))
               (is (equal "orphaned"
                          (wf-single "SELECT status FROM r4.wf_timer
                                      WHERE plan_url = $1" plan)))
               (is (equal "orphaned"
                          (wf-single "SELECT status FROM r4.wf_event
                                      WHERE id = $1" event)))
               ;; and it is a terminal state, not a hidden pending one
               (is (= 0 (wf-single "SELECT count(*) FROM r4.wf_timer
                                    WHERE status = 'pending'
                                      AND plan_url = $1" plan))))
          (wf-query "DELETE FROM r4.wf_event WHERE plan_url = $1"
                    +wf-backoff-plan+)
          (wf-remove-definitions)))))

(defun wf-versioned-task-activity (version code)
  (format nil
          "{\"resourceType\":\"ActivityDefinition\",\"url\":\"~a\",
            \"version\":\"~a\",\"status\":\"active\",\"kind\":\"Task\",
            \"dynamicValue\":[
              {\"path\":\"status\",\"expression\":{\"language\":\"text/fhirpath\",
                                                   \"expression\":\"'requested'\"}},
              {\"path\":\"intent\",\"expression\":{\"language\":\"text/fhirpath\",
                                                   \"expression\":\"'order'\"}},
              {\"path\":\"code.coding[0].code\",\"expression\":{\"language\":\"text/fhirpath\",
                                                   \"expression\":\"'~a'\"}},
              {\"path\":\"for.reference\",\"expression\":{\"language\":\"text/fhirpath\",
                                                   \"expression\":\"%current.subject.reference\"}}]}"
          +wf-task-activity+ version code))

(deftest test-workflow-versionless-canonical ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (progn
        (ensure-server)
        (unwind-protect
             (let ((plan (format nil "~a|1" +wf-arrival-plan+))
                   (patient (create-patient "Versionless")))
               (wf-remove-definitions)
               (is (= 201 (first (wf-post "/fhir/ActivityDefinition"
                                          (wf-versioned-task-activity
                                           "2" "wf-v2")))))
               (is (= 201 (first (wf-post "/fhir/ActivityDefinition"
                                          (wf-versioned-task-activity
                                           "1" "wf-v1")))))
               (is (= 201 (first
                           (wf-post
                            "/fhir/PlanDefinition"
                            (wf-plan-with-action
                             +wf-arrival-plan+ "Observation" "data-added"
                             "%current.code.coding.where(code = 'wf-versionless').exists()"
                             "create-validation-task"
                             ;; versionless: %PICK-LATEST decides
                             :canonical +wf-task-activity+)))))
               (is (= 201 (nth-value
                           0 (curl-rest
                              "POST" "/fhir/Observation"
                              (wf-observation-json patient "wf-versionless")))))
               (is (= 1 (wf-wait-done plan 1)))
               (is (equal "wf-v2"
                          (wf-single "SELECT j->'code'->'coding'->0->>'code'
                                      FROM r4.task
                                      WHERE j->'for'->>'reference' = $1"
                                     (format nil "Patient/~a" patient)))))
          (wf-remove-definitions)))))

(defun wf-partial-plan-json ()
  (format nil
          "{\"resourceType\":\"PlanDefinition\",\"url\":\"~a\",
            \"version\":\"1\",\"status\":\"active\",
            \"action\":[
              {\"id\":\"good\",
               \"trigger\":[{\"type\":\"data-added\",
                 \"data\":[{\"type\":\"Specimen\"}],
                 \"condition\":{\"language\":\"text/fhirpath\",
                                \"expression\":\"true\"}}]},
              {\"id\":\"bad\",
               \"trigger\":[{\"type\":\"data-added\",
                 \"data\":[{\"type\":\"Specimen\"}],
                 \"condition\":{\"language\":\"text/fhirpath\",
                                \"expression\":\"%current.status =\"}}]}]}"
          +wf-partial-plan+))

(deftest test-workflow-plan-compiles-whole ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (progn
        (ensure-server)
        (unwind-protect
             (progn
               (wf-remove-definitions)
               ;; straight into the table: the upload gate refuses it
               (wf-query "INSERT INTO r4.plandefinition (id, j)
                          VALUES ($1, $2::jsonb)"
                         (fhirabend::%v4-uuid) (wf-partial-plan-json))
               (fhirabend::%build-workflow-registry
                (gethash "r4" fhirabend::*tenants*))
               (is (null (wf-registry-types)))
               (is (null (gethash (format nil "~a|1|good" +wf-partial-plan+)
                                  (fhirabend::tenant-workflow-actions
                                   (gethash "r4" fhirabend::*tenants*))))))
          (wf-remove-definitions)))))

(deftest test-workflow-base-url-definition ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (progn
        (ensure-server)
        (unwind-protect
             (let ((plan (format nil "~a|1" +wf-obs-plan+))
                   (patient (create-patient "Baseurl")))
               (wf-remove-definitions)
               (is (= 201 (first
                           (wf-post
                            "/fhir"
                            (wf-plan-json
                             +wf-obs-plan+ "data-added" "Observation"
                             "%current.code.coding.where(code = 'wf-base').exists()"
                             "audit-base")))))
               (is (equal '("Observation") (wf-registry-types)))
               (is (= 201 (nth-value
                           0 (curl-rest
                              "POST" "/fhir/Observation"
                              (wf-observation-json patient "wf-base")))))
               (is (= 1 (wf-event-count plan))))
          (wf-remove-definitions)))))

(defun wf-bundle (&rest entries)
  (format nil
          "{\"resourceType\":\"Bundle\",\"type\":\"transaction\",
            \"entry\":[~{~a~^,~}]}"
          entries))

(defun wf-post-entry (rtype body)
  (format nil
          "{\"resource\":~a,\"request\":{\"method\":\"POST\",\"url\":\"~a\"}}"
          body rtype))

(defparameter +wf-cycle-c-plan+
  "http://example.test/PlanDefinition/wf-cycle-c")

(defun wf-put (path body)
  (multiple-value-list (curl-rest "PUT" path body)))

(deftest test-workflow-put-judged-without-the-row-it-replaces ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (progn
        (ensure-server)
        (unwind-protect
             (let ((plan-id (fhirabend::%v4-uuid)))
               (wf-remove-definitions)
               (is (= 201 (first (wf-post "/fhir/ActivityDefinition"
                                          (wf-validation-task-activity)))))
               ;; a self-cycling plan stored without passing the upload gate
               (wf-query "INSERT INTO r4.plandefinition (id, j)
                          VALUES ($1, $2::jsonb)"
                         plan-id
                         (wf-cycle-plan +wf-cycle-a-plan+ "Task"
                                        +wf-task-activity+ "task-loop"))
               (fhirabend::%build-workflow-registry
                (gethash "r4" fhirabend::*tenants*))
               ;; the PUT moves it to another canonical and off the cycle,
               ;; replacing the old row
               (is (= 200 (first
                           (wf-put (format nil "/fhir/PlanDefinition/~a"
                                           plan-id)
                                   (wf-cycle-plan +wf-cycle-c-plan+
                                                  "Patient"
                                                  +wf-task-activity+
                                                  "task-on-patient")))))
               (is (equal '("Patient") (wf-registry-types)))
               ;; still a gate: a PUT that keeps the loop is refused
               (destructuring-bind (status body &rest rest)
                   (wf-put (format nil "/fhir/PlanDefinition/~a" plan-id)
                           (wf-cycle-plan +wf-cycle-b-plan+ "Task"
                                          +wf-task-activity+ "task-loop"))
                 (declare (ignore rest))
                 (is (= 422 status))
                 (is (search "cascade cycle" body)))
               ;; the stored activity's PUT moves its kind to the canonical the
               ;; other plan names; the plan left behind resolves to nothing
               (wf-remove-definitions)
               (multiple-value-bind (status body)
                   (curl-rest "POST" "/fhir/ActivityDefinition"
                              (wf-validation-task-activity))
                 (is (= 201 status))
                 (let ((activity-id (fetch-json-string "id" body)))
                   (is (= 201 (first
                               (wf-post "/fhir/PlanDefinition"
                                        (wf-cycle-plan +wf-cycle-a-plan+
                                                       "Observation"
                                                       +wf-task-activity+
                                                       "create-task")))))
                   (is (= 201 (first
                               (wf-post "/fhir/PlanDefinition"
                                        (wf-cycle-plan
                                         +wf-cycle-b-plan+ "Task"
                                         +wf-cycle-observation-activity+
                                         "create-observation")))))
                   (is (= 200 (first
                               (wf-put (format nil
                                               "/fhir/ActivityDefinition/~a"
                                               activity-id)
                                       (wf-observation-activity-json))))))))
          (wf-remove-definitions)))))

(deftest test-workflow-cascade-cycle-bundle-refused ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (progn
        (ensure-server)
        (unwind-protect
             (flet ((halves (&key override)
                      (wf-bundle
                       (wf-post-entry
                        "PlanDefinition"
                        (wf-cycle-plan +wf-cycle-a-plan+ "Observation"
                                       +wf-task-activity+ "create-task"))
                       (wf-post-entry
                        "PlanDefinition"
                        (wf-cycle-plan +wf-cycle-b-plan+ "Task"
                                       +wf-cycle-observation-activity+
                                       "create-observation"
                                       :override override)))))
               (wf-remove-definitions)
               (is (= 201 (first (wf-post "/fhir/ActivityDefinition"
                                          (wf-validation-task-activity)))))
               (is (= 201 (first (wf-post "/fhir/ActivityDefinition"
                                          (wf-observation-activity-json)))))
               (destructuring-bind (status body &rest rest)
                   (wf-post "/fhir" (halves))
                 (declare (ignore rest))
                 (is (= 422 status))
                 (is (search "cascade cycle" body))
                 (is (search "wf-cycle-a|1/create-task" body))
                 (is (search "wf-cycle-b|1/create-observation" body)))
               ;; refused whole: neither entry landed
               (is (= 0 (wf-single
                         "SELECT count(*) FROM r4.plandefinition
                          WHERE j->>'url' LIKE 'http://example.test/%'")))
               (is (= 200 (first (wf-post
                                  "/fhir"
                                  (halves :override
                                          +wf-bundle-justification+)))))
               (is (= 2 (wf-single
                         "SELECT count(*) FROM r4.plandefinition
                          WHERE j->>'url' LIKE 'http://example.test/%'")))
               (is (not (null (wf-json "SELECT j::text FROM r4.auditevent
                                        WHERE j->>'outcomeDesc' = $1"
                                       +wf-bundle-justification+)))))
          (wf-query "DELETE FROM r4.auditevent
                     WHERE j->>'outcomeDesc' = $1"
                    +wf-bundle-justification+)
          (wf-remove-definitions)))))

(deftest test-workflow-cascade-cycle-bundle-audit ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (progn
        (ensure-server)
        (unwind-protect
             (progn
               (wf-install-cycle-halves)
               (is (= 200 (first
                           (wf-post
                            "/fhir"
                            (format nil
                                    "{\"resourceType\":\"Bundle\",\"type\":\"transaction\",\"entry\":[{\"resource\":~a,\"request\":{\"method\":\"POST\",\"url\":\"PlanDefinition\"}}]}"
                                    (wf-cycle-plan
                                     +wf-cycle-b-plan+ "Task"
                                     +wf-cycle-observation-activity+
                                     "create-observation"
                                     :override
                                     +wf-bundle-justification+))))))
               (let ((audit (wf-json "SELECT j::text FROM r4.auditevent
                                      WHERE j->>'outcomeDesc' = $1"
                                     +wf-bundle-justification+)))
                 (is (not (null audit)))
                 (is (equal (format nil "~a|1" +wf-cycle-b-plan+)
                            (wf-nav audit "entity" 0 "what" "identifier"
                                    "value")))
                 (is (search "-> Task ->"
                             (wf-nav audit "entity" 0 "what" "display")))))
          (wf-query "DELETE FROM r4.auditevent
                     WHERE j->>'outcomeDesc' = $1"
                    +wf-bundle-justification+)
          (wf-remove-definitions)))))

(deftest test-workflow-input-query-encoding ()
  (let ((input (fhirabend::%make-wf-input
                :id "orders" :rtype "ServiceRequest"
                :dynamic (list (cons "subject"
                                     (schematicl-fhirpath:parse
                                      "'Patient/1&status=completed'"))))))
    (let ((query (fhirabend::%wf-input-query
                  input (make-hash-table :test #'equal))))
      (is (search "subject=Patient%2F1%26status%3Dcompleted" query))
      (is (not (search "&status=" query))))))

(defparameter +wf-lowered-plan+ "http://example.test/PlanDefinition/wf-lowered")
(defparameter +wf-fallback-plan+ "http://example.test/PlanDefinition/wf-fallback")

(defun wf-lowering (rtype)
  (let* ((registry (fhirabend::tenant-workflow
                    (gethash "r4" fhirabend::*tenants*)))
         (entry (and registry (gethash rtype registry))))
    (when entry
      (sort (loop for trigger across (fhirabend::wf-type-triggers entry)
                  collect (cons (fhirabend::wf-trigger-plan-url trigger)
                                (and (fhirabend::wf-trigger-lowered trigger) t)))
            #'string< :key #'car))))

(deftest test-workflow-lowered-conditions ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (progn
        (ensure-server)
        (unwind-protect
             (let ((lowered (format nil "~a|1" +wf-lowered-plan+))
                   (fallback (format nil "~a|1" +wf-fallback-plan+))
                   (transition (format nil "~a|1" +wf-sr-plan+)))
               (wf-remove-definitions)
               (is (= 201 (nth-value
                           0 (curl-rest
                              "POST" "/fhir/PlanDefinition"
                              (wf-plan-json +wf-lowered-plan+ "data-added"
                                            "Observation"
                                            "%current.status = 'final'"
                                            "on-final")))))
               (is (= 201 (nth-value
                           0 (curl-rest
                              "POST" "/fhir/PlanDefinition"
                              (wf-plan-json +wf-fallback-plan+ "data-added"
                                            "Observation"
                                            "%current.id.exists()"
                                            "on-stamped-id")))))
               (is (= 201 (nth-value
                           0 (curl-rest
                              "POST" "/fhir/PlanDefinition"
                              (wf-plan-json +wf-sr-plan+ "data-modified"
                                            "ServiceRequest"
                                            "%previous.status != 'completed' and %current.status = 'completed'"
                                            "notify-requester")))))
               ;; the registry knows which is which
               (is (equal (list (cons fallback nil) (cons lowered t))
                          (wf-lowering "Observation")))
               (is (equal (list (cons transition nil))
                          (wf-lowering "ServiceRequest")))
               ;; a final Observation matches both conditions
               (is (= 201 (nth-value
                           0 (curl-rest
                              "POST" "/fhir/Observation"
                              "{\"resourceType\":\"Observation\",\"status\":\"final\",\"code\":{\"coding\":[{\"system\":\"http://example.test/cs\",\"code\":\"wf-lowered\"}]}}"))))
               (is (= 1 (wf-event-count lowered)))
               (is (= 1 (wf-event-count fallback)))
               ;; a registered one matches only the interpreted
               ;; condition, which reads the stamped id off the overlay
               (is (= 201 (nth-value
                           0 (curl-rest
                              "POST" "/fhir/Observation"
                              "{\"resourceType\":\"Observation\",\"status\":\"registered\",\"code\":{\"coding\":[{\"system\":\"http://example.test/cs\",\"code\":\"wf-lowered\"}]}}"))))
               (is (= 1 (wf-event-count lowered)))
               (is (= 2 (wf-event-count fallback)))
               ;; the update transition is unchanged by any of it
               (multiple-value-bind (status body)
                   (curl-rest "POST" "/fhir/ServiceRequest"
                              "{\"resourceType\":\"ServiceRequest\",\"status\":\"active\",\"intent\":\"order\"}")
                 (is (= 201 status))
                 (let ((id (fetch-json-string "id" body)))
                   (is (= 0 (wf-event-count transition)))
                   (is (= 200 (nth-value
                               0 (curl-rest
                                  "PUT" (format nil "/fhir/ServiceRequest/~a" id)
                                  (format nil
                                          "{\"resourceType\":\"ServiceRequest\",\"id\":\"~a\",\"status\":\"completed\",\"intent\":\"order\"}"
                                          id)))))
                   (is (= 1 (wf-event-count transition))))))
          (wf-remove-definitions)))))

(defparameter *wf-zulip-handler-port* 18897)
(defparameter *wf-zulip-fake-port* 18896)
(defparameter +wf-zulip-uri+
  "http://example.test/handler/zulip-escalation")
(defparameter +wf-zulip-plan+
  "http://example.test/PlanDefinition/wf-zulip")

(defvar *wf-zulip-handler-thread* nil)
(defvar *wf-zulip-fake-thread* nil)
(defvar *wf-zulip-answer* nil)
(defvar *wf-zulip-posts* '())

(defun wf-ensure-zulip-fake ()
  (unless *wf-zulip-fake-thread*
    (let* ((server (hclo:make-server))
           (host (hclo:add-host server "default" *wf-zulip-fake-port*)))
      (hclo:register-handler
       host "/"
       (lambda (req)
         (push (cons (hclo:request-query req) (hclo:request-body req))
               *wf-zulip-posts*)
         (multiple-value-bind (status text)
             (funcall *wf-zulip-answer* (hclo:request-body req))
           (hclo:respond req status "OK"
                         :headers '(("content-type" . "application/json"))
                         :body (or text "")))))
      (unless (zerop (hclo:listen-on server "127.0.0.1"
                                     *wf-zulip-fake-port*))
        (error "the fake Zulip could not listen on ~d"
               *wf-zulip-fake-port*))
      (setf *wf-zulip-fake-thread*
            (sb-thread:make-thread (lambda () (hclo:run server))
                                   :name "wf-fake-zulip"))
      (sleep 0.2)))
  *wf-zulip-fake-thread*)

(defun wf-ensure-zulip-handler ()
  (unless *wf-zulip-handler-thread*
    (setf fhirabend::*zulip-post-timeout* 20000)
    (setf *wf-zulip-handler-thread*
          (fhirabend:start-zulip-handler :port *wf-zulip-handler-port*))
    (sleep 0.2))
  *wf-zulip-handler-thread*)

(defun wf-set-zulip-env (&key webhook key topic)
  (setf (uiop:getenv "ZULIP_SLACK_COMPATIBLE_WEBHOOK_URL") webhook
        (uiop:getenv "ZULIP_API_KEY") key
        (uiop:getenv "ZULIP_TOPIC") topic))

(defun wf-install-zulip-plan (&key (webhook
                                    (format nil "http://127.0.0.1:~d/api/v1/external/generic"
                                            *wf-zulip-fake-port*))
                                (key "abc123") (topic "escalations"))
  (wf-ensure-zulip-fake)
  (wf-ensure-zulip-handler)
  (wf-set-zulip-env :webhook webhook :key key :topic topic)
  (setf *wf-zulip-posts* '())
  (wf-remove-definitions)
  (wf-register-handler
   :uri +wf-zulip-uri+ :timeout 25
   :endpoint (format nil "http://127.0.0.1:~d/" *wf-zulip-handler-port*))
  (first (wf-post "/fhir/PlanDefinition"
                  (wf-plan-with-action
                   +wf-zulip-plan+ "Observation" "data-added"
                   "%current.code.coding.where(code = 'wf-zulip').exists()"
                   "escalate" :handler +wf-zulip-uri+))))

(defun wf-fire-zulip-observation (patient)
  (nth-value 0 (curl-rest "POST" "/fhir/Observation"
                          (wf-observation-json patient "wf-zulip"))))

(defun wf-zulip-event ()
  (first (wf-query "SELECT status, attempts, error
                    FROM r4.wf_event WHERE plan_url = $1
                    ORDER BY id DESC"
                   (format nil "~a|1" +wf-zulip-plan+))))

(defun wf-wait-zulip-attempts (n &optional (seconds 30))
  (loop repeat (* 10 seconds)
        for row = (wf-zulip-event)
        when (and row (integerp (second row)) (>= (second row) n))
          return row
        do (sleep 0.1)
        finally (return (wf-zulip-event))))

(defun wf-zulip-teardown ()
  (wf-set-zulip-env)
  (wf-forget-handlers)
  (wf-remove-definitions))

(deftest test-workflow-zulip-handler-posts-the-escalation ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (progn
        (ensure-server)
        (unwind-protect
             (let ((plan (format nil "~a|1" +wf-zulip-plan+))
                   (patient (create-patient "ZulipEscalation")))
               (setf *wf-zulip-answer*
                     (lambda (body)
                       (declare (ignore body))
                       (values 200 "{\"result\":\"success\"}")))
               (is (= 201 (wf-install-zulip-plan)))
               (is (= 201 (wf-fire-zulip-observation patient)))
               (is (= 1 (wf-wait-done plan 1 40)))
               (is (plusp (length *wf-zulip-posts*)))
               (destructuring-bind (query . body)
                   (first (last *wf-zulip-posts*))
                 (is (search "api_key=abc123" query))
                 (is (search "topic=escalations" query))
                 (let ((text (wf-nav (jaysimd:parse body) "text")))
                   (is (stringp text))
                   ;; readable, and about this event: the resource
                   ;; that triggered it, the action, the trigger
                   (is (search "Observation/" text))
                   (is (search "escalate" text))
                   (is (search "data-added" text))
                   (is (search +wf-zulip-plan+ text))
                   ;; no dump of the request body
                   (is (null (search "resourceType" text)))))
               (is (= 0 (wf-single "SELECT count(*) FROM r4.communication
                                    WHERE j->'subject'->>'reference' = $1"
                                   (format nil "Patient/~a" patient))))
               ;; entity 0 is the plan, 1 the triggering resource, then the
               ;; handler; counted over this event's own Observation
               (let ((observation
                       (format nil "Observation/~a"
                               (wf-single "SELECT rid FROM r4.wf_event
                                           WHERE plan_url = $1" plan))))
                 (is (= 1 (wf-single
                           "SELECT count(*) FROM r4.auditevent
                            WHERE j->'entity'->1->'what'->>'reference' = $1
                              AND j->'entity'->2->'what'->'identifier'->>'value' = $2"
                           observation +wf-zulip-uri+)))))
          (wf-zulip-teardown)))))

(deftest test-workflow-zulip-handler-answers-502-when-zulip-is-down ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (progn
        (ensure-server)
        (let ((backoff fhirabend::*workflow-backoff-seconds*))
          (unwind-protect
               (let ((plan (format nil "~a|1" +wf-zulip-plan+))
                     (patient (create-patient "ZulipDown")))
                 (setf fhirabend::*workflow-backoff-seconds* 0)
                 (setf *wf-zulip-answer*
                       (lambda (body)
                         (declare (ignore body))
                         (values 500 "the bot is not configured")))
                 (is (= 201 (wf-install-zulip-plan)))
                 (is (= 201 (wf-fire-zulip-observation patient)))
                 (is (= 1 (wf-wait-processed plan 1 40)))
                 (destructuring-bind (status attempts error)
                     (wf-zulip-event)
                   (is (equal "failed" status))
                   (is (= 5 attempts))
                   (is (search "502" error))
                   (is (search "Zulip answered 500" error)))
                 (is (>= (length *wf-zulip-posts*) 5)))
            (setf fhirabend::*workflow-backoff-seconds* backoff)
            (wf-zulip-teardown))))))

(deftest test-workflow-zulip-handler-unconfigured-is-transient ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (progn
        (ensure-server)
        (unwind-protect
             (let ((patient (create-patient "ZulipUnset")))
               (setf *wf-zulip-answer*
                     (lambda (body)
                       (declare (ignore body))
                       (values 200 "{\"result\":\"success\"}")))
               (is (= 201 (wf-install-zulip-plan :webhook nil :key nil)))
               (is (= 201 (wf-fire-zulip-observation patient)))
               (destructuring-bind (status attempts error)
                   (wf-wait-zulip-attempts 1)
                 (is (equal "pending" status))
                 (is (= 1 attempts))
                 (is (search "503" error))
                 (is (search "ZULIP_SLACK_COMPATIBLE_WEBHOOK_URL" error)))
               (is (null *wf-zulip-posts*)))
          ;; still pending: unregister before it is retried into the next test
          (wf-zulip-teardown)))))

(defparameter +wf-handler-uri+
  "http://example.test/handler/wf-stub")
(defparameter +wf-handler-digest+ "sha256:57ub57ub57ub")
(defparameter +wf-handler-plan+
  "http://example.test/PlanDefinition/wf-handler")
(defparameter *wf-handler-port* 18899)

(defvar *wf-handler-thread* nil)
(defvar *wf-handler-answer* nil)
(defvar *wf-handler-requests* '())

(defun wf-ensure-handler-server ()
  (unless *wf-handler-thread*
    (let* ((server (hclo:make-server))
           (host (hclo:add-host server "default" *wf-handler-port*)))
      (hclo:register-handler
       host "/"
       (lambda (req)
         (let ((body (hclo:request-body req)))
           (push body *wf-handler-requests*)
           (multiple-value-bind (status text)
               (funcall *wf-handler-answer* body)
             (if (eq status :hang)
                 ;; never answered: the connection stays open until the caller's
                 ;; own timeout ends the exchange
                 (hclo:defer-response req)
                 (hclo:respond req status "OK"
                               :headers '(("content-type" . "application/json"))
                               :body (or text "")))))))
      (unless (zerop (hclo:listen-on server "127.0.0.1" *wf-handler-port*))
        (error "the stub handler could not listen on ~d"
               *wf-handler-port*))
      (setf *wf-handler-thread*
            (sb-thread:make-thread (lambda () (hclo:run server))
                                   :name "wf-stub-handler"))
      (sleep 0.2)))
  *wf-handler-thread*)

(defun wf-register-handler (&key (uri +wf-handler-uri+)
                              (timeout 5)
                              (digest +wf-handler-digest+)
                              (endpoint
                               (format nil "http://127.0.0.1:~d/fire"
                                       *wf-handler-port*)))
  (let ((tenant (gethash "r4" fhirabend::*tenants*))
        (table (make-hash-table :test #'equal)))
    (setf (gethash uri table)
          (fhirabend::%obj "uri" uri "endpoint" endpoint
                           "digest" digest "timeoutSeconds" timeout))
    (setf (fhirabend::tenant-handlers tenant) table)))

(defun wf-forget-handlers ()
  (setf (fhirabend::tenant-handlers (gethash "r4" fhirabend::*tenants*))
        nil))

(defun wf-handler-plan (&key (condition "%current.code.coding.where(code = 'wf-handler').exists()")
                          (uri +wf-handler-uri+))
  (wf-plan-with-action +wf-handler-plan+ "Observation" "data-added"
                       condition "call-handler" :handler uri))

(defun wf-install-handler-plan (&rest args)
  (wf-ensure-handler-server)
  (wf-remove-definitions)
  (apply #'wf-register-handler args)
  (setf *wf-handler-requests* '())
  (first (wf-post "/fhir/PlanDefinition" (wf-handler-plan))))

(defun wf-handler-event ()
  (first (wf-query "SELECT status, attempts, error
                    FROM r4.wf_event WHERE plan_url = $1"
                   (format nil "~a|1" +wf-handler-plan+))))

(defun wf-wait-handler-attempts (n &optional (seconds 20))
  (loop repeat (* 10 seconds)
        for row = (wf-handler-event)
        when (and row (integerp (second row)) (>= (second row) n))
          return row
        do (sleep 0.1)
        finally (return (wf-handler-event))))

(defun wf-handler-request-json (&optional (index 0))
  (let ((bodies (reverse *wf-handler-requests*)))
    (when (> (length bodies) index)
      (jaysimd:parse (nth index bodies)))))

(defun wf-fire-handler-observation (patient)
  (nth-value 0 (curl-rest "POST" "/fhir/Observation"
                          (wf-observation-json patient "wf-handler"))))

(deftest test-workflow-handler-registration-file ()
  (let* ((directory (merge-pathnames
                     (format nil "wf-handlers-~a/" (fhirabend::%v4-uuid))
                     (uiop:temporary-directory)))
         (file (merge-pathnames "handlers.json" directory)))
    (ensure-directories-exist directory)
    (unwind-protect
         (progn
           (with-open-file (s file :direction :output)
             (write-string
              "{\"handlers\":[{\"uri\":\"http://example.test/handler/a\",
                               \"endpoint\":\"http://127.0.0.1:1/fire\",
                               \"digest\":\"sha256:abc\",
                               \"timeoutSeconds\":3},
                              {\"uri\":\"http://example.test/handler/no-endpoint\"}]}"
              s))
           (let ((table (fhirabend::%read-handler-registrations
                         "test" directory)))
             (is (not (null table)))
             (is (= 1 (hash-table-count table)))
             (let ((entry (gethash "http://example.test/handler/a" table)))
               (is (equal "http://127.0.0.1:1/fire"
                          (fhirabend::%get entry "endpoint")))
               (is (equal "sha256:abc" (fhirabend::%get entry "digest")))
               (is (= 3 (fhirabend::%get entry "timeoutSeconds"))))
             (is (null (gethash "http://example.test/handler/no-endpoint"
                                table))))
           ;; a tenant directory without the file registers nothing
           (delete-file file)
           (is (null (fhirabend::%read-handler-registrations
                      "test" directory))))
      (uiop:delete-directory-tree directory :validate t
                                            :if-does-not-exist :ignore))))

(deftest test-workflow-handler-unregistered-refused ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (progn
        (ensure-server)
        (unwind-protect
             (progn
               (wf-forget-handlers)
               (wf-remove-definitions)
               (destructuring-bind (status body &rest rest)
                   (wf-post "/fhir/PlanDefinition" (wf-handler-plan))
                 (declare (ignore rest))
                 (is (= 422 status))
                 (is (search "names no handler this tenant registers" body))
                 (is (search "handlers.json" body)))
               ;; a registered uri is accepted, an unregistered one
               ;; beside it still is not
               (wf-register-handler)
               (is (= 201 (first (wf-post "/fhir/PlanDefinition"
                                          (wf-handler-plan)))))
               (is (= 422 (first
                           (wf-post "/fhir/PlanDefinition"
                                    (wf-handler-plan
                                     :uri "http://example.test/handler/nope"))))))
          (progn (wf-forget-handlers) (wf-remove-definitions))))))

(deftest test-workflow-handler-applies-returned-resources ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (progn
        (ensure-server)
        (let ((was fhirabend::*validate-writes*)
              (compile fhirabend::*compile-validators*))
          (unwind-protect
               (let ((plan (format nil "~a|1" +wf-handler-plan+))
                     (patient (create-patient "Handler")))
                 (setf fhirabend::*validate-writes* t
                       fhirabend::*compile-validators* nil)
                 (setf *wf-handler-answer*
                       (lambda (body)
                         (declare (ignore body))
                         (values 200
                                 (format nil
                                         "{\"resources\":[{\"resourceType\":\"Communication\",\"id\":\"the-handler-picked-this\",\"status\":\"completed\",\"subject\":{\"reference\":\"Patient/~a\"}}]}"
                                         patient))))
                 (is (= 201 (wf-install-handler-plan)))
                 (is (= 201 (wf-fire-handler-observation patient)))
                 (is (= 1 (wf-wait-done plan 1)))
                 (let ((request (wf-handler-request-json)))
                   (is (not (null request)))
                   (is (equal "r4" (wf-nav request "tenant")))
                   (is (equal "call-handler"
                              (wf-nav request "event" "actionId")))
                   (is (equal "data-added"
                              (wf-nav request "event" "triggerKind")))
                   (is (equal plan
                              (wf-nav request "event" "planDefinition")))
                   (is (= 0 (wf-nav request "event" "depth")))
                   ;; the request carries the event log's own key
                   (is (equal (wf-single "SELECT idempotency_key
                                          FROM r4.wf_event
                                          WHERE plan_url = $1" plan)
                              (wf-nav request "event" "idempotencyKey")))
                   (is (equal "Observation"
                              (wf-nav request "current" "resourceType")))
                   ;; no update transition, so no pre-update resource
                   (is (null (wf-nav request "previous"))))
                 (let ((communication
                         (wf-json "SELECT j::text FROM r4.communication
                                   WHERE j->'subject'->>'reference' = $1"
                                  (format nil "Patient/~a" patient))))
                   (is (not (null communication)))
                   (is (equal "completed" (wf-nav communication "status")))
                   ;; server-assigned id: the handler's own is replaced
                   (is (not (equal "the-handler-picked-this"
                                   (wf-nav communication "id"))))
                   (let* ((target (format nil "Communication/~a"
                                          (wf-nav communication "id")))
                          (provenance (wf-provenance-for target)))
                     (is (not (null provenance)))
                     ;; the handler takes the ActivityDefinition's place
                     ;; in the Provenance's definition entity
                     (is (equal +wf-handler-uri+
                                (wf-nav provenance "entity" 1 "what"
                                        "display")))
                     (is (= 1 (wf-single
                               "SELECT count(*) FROM r4.auditevent
                                WHERE j->'entity'->2->'what'->>'reference' = $1"
                               target)))
                     ;; the digest names the handler build
                     (is (= 1 (wf-single
                               "SELECT count(*) FROM r4.auditevent
                                WHERE j->'entity'->2->'what'->>'reference' = $1
                                  AND j->'entity'->3->'what'->'identifier'->>'value' = $2
                                  AND j->'entity'->3->'what'->>'display' = $3"
                               target +wf-handler-uri+
                               +wf-handler-digest+))))))
            (setf fhirabend::*validate-writes* was
                  fhirabend::*compile-validators* compile)
            (progn (wf-forget-handlers) (wf-remove-definitions)))))))

(deftest test-workflow-handler-empty-success ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (progn
        (ensure-server)
        (unwind-protect
             (let ((plan (format nil "~a|1" +wf-handler-plan+))
                   (patient (create-patient "HandlerEmpty")))
               (setf *wf-handler-answer*
                     (lambda (body)
                       (declare (ignore body))
                       (values 200 "{\"resources\":[]}")))
               (is (= 201 (wf-install-handler-plan)))
               (is (= 201 (wf-fire-handler-observation patient)))
               (is (= 1 (wf-wait-done plan 1)))
               (is (= 1 (length *wf-handler-requests*)))
               (is (= 0 (wf-single "SELECT count(*) FROM r4.communication
                                    WHERE j->'subject'->>'reference' = $1"
                                   (format nil "Patient/~a" patient)))))
          (progn (wf-forget-handlers) (wf-remove-definitions))))))

(deftest test-workflow-handler-permanent-failure-parks ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (progn
        (ensure-server)
        (unwind-protect
             (let ((plan (format nil "~a|1" +wf-handler-plan+))
                   (patient (create-patient "HandlerBadRequest")))
               (setf *wf-handler-answer*
                     (lambda (body)
                       (declare (ignore body))
                       (values 400 "{\"error\":\"no specimen on the order\"}")))
               (is (= 201 (wf-install-handler-plan)))
               (is (= 201 (wf-fire-handler-observation patient)))
               (is (= 1 (wf-wait-processed plan 1)))
               (destructuring-bind (status attempts error)
                   (wf-handler-event)
                 (is (equal "failed" status))
                 (is (= 1 attempts))
                 (is (search "400" error))
                 (is (search "no specimen on the order" error)))
               ;; parked means parked: nothing tries it again
               (is (= 1 (length *wf-handler-requests*))))
          (progn (wf-forget-handlers) (wf-remove-definitions))))))

(deftest test-workflow-handler-transient-failure-spends-the-budget ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (progn
        (ensure-server)
        (let ((backoff fhirabend::*workflow-backoff-seconds*))
          (unwind-protect
               (let ((plan (format nil "~a|1" +wf-handler-plan+))
                     (patient (create-patient "HandlerUnavailable")))
                 ;; SETF, not a binding: the worker reads the schedule from its
                 ;; own thread
                 (setf fhirabend::*workflow-backoff-seconds* 0)
                 (setf *wf-handler-answer*
                       (lambda (body)
                         (declare (ignore body))
                         (values 503 "{\"error\":\"restarting\"}")))
                 (is (= 201 (wf-install-handler-plan)))
                 (is (= 201 (wf-fire-handler-observation patient)))
                 (is (= 1 (wf-wait-processed plan 1)))
                 (destructuring-bind (status attempts error)
                     (wf-handler-event)
                   (is (equal "failed" status))
                   (is (= 5 attempts))
                   (is (search "503" error)))
                 (is (= 5 (length *wf-handler-requests*)))
                 ;; every attempt carried the event's own key
                 (let ((keys (loop for i from 0 below 5
                                   collect (wf-nav (wf-handler-request-json i)
                                                   "event" "idempotencyKey"))))
                   (is (equal (list (wf-single "SELECT idempotency_key
                                                FROM r4.wf_event
                                                WHERE plan_url = $1" plan))
                              (remove-duplicates keys :test #'equal)))))
            (setf fhirabend::*workflow-backoff-seconds* backoff)
            (progn (wf-forget-handlers) (wf-remove-definitions)))))))

(deftest test-workflow-handler-timeout-is-transient ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (progn
        (ensure-server)
        (unwind-protect
             (let ((patient (create-patient "HandlerSlow")))
               (setf *wf-handler-answer*
                     (lambda (body)
                       (declare (ignore body))
                       (values :hang nil)))
               (is (= 201 (wf-install-handler-plan :timeout 1)))
               (is (= 201 (wf-fire-handler-observation patient)))
               (destructuring-bind (status attempts error)
                   (wf-wait-handler-attempts 1)
                 (is (equal "pending" status))
                 (is (= 1 attempts))
                 (is (search "timed out" error))))
          (progn
            ;; still pending: keep it from being retried into the next test
            (wf-forget-handlers)
            (wf-remove-definitions)
            (setf *wf-handler-answer*
                  (lambda (body) (declare (ignore body))
                    (values 200 "{\"resources\":[]}"))))))))

(deftest test-workflow-handler-invalid-resource-retries ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (progn
        (ensure-server)
        (let ((was fhirabend::*validate-writes*)
              (compile fhirabend::*compile-validators*)
              (backoff fhirabend::*workflow-backoff-seconds*))
          (unwind-protect
               (let ((plan (format nil "~a|1" +wf-handler-plan+))
                     (patient (create-patient "HandlerInvalid")))
                 (setf fhirabend::*workflow-backoff-seconds* 0)
                 (setf fhirabend::*validate-writes* t
                       fhirabend::*compile-validators* nil)
                 ;; Communication.status is 1..1: without it the Communication
                 ;; fails the write gate
                 (setf *wf-handler-answer*
                       (lambda (body)
                         (declare (ignore body))
                         (values 200
                                 (format nil
                                         "{\"resources\":[{\"resourceType\":\"Communication\",\"subject\":{\"reference\":\"Patient/~a\"}}]}"
                                         patient))))
                 (is (= 201 (wf-install-handler-plan)))
                 (is (= 201 (wf-fire-handler-observation patient)))
                 (is (= 1 (wf-wait-processed plan 1)))
                 (destructuring-bind (status attempts error)
                     (wf-handler-event)
                   (is (equal "failed" status))
                   (is (= 5 attempts))
                   (is (search "Communication" error)))
                 (is (= 0 (wf-single "SELECT count(*) FROM r4.communication
                                      WHERE j->'subject'->>'reference' = $1"
                                     (format nil "Patient/~a" patient)))))
            (setf fhirabend::*validate-writes* was
                  fhirabend::*compile-validators* compile
                  fhirabend::*workflow-backoff-seconds* backoff)
            (progn (wf-forget-handlers) (wf-remove-definitions)))))))

(defun curl-sse (path seconds &optional headers)
  (with-output-to-string (s)
    (uiop:run-program
     (append (list "curl" "-s" "-N" "--max-time"
                   (princ-to-string seconds))
             (loop for h in headers append (list "-H" h))
             (list (format nil "http://127.0.0.1:~d~a"
                           *test-port* path)))
     :output s :ignore-error-status t)))

(defun sse-change-events (text)
  (let ((events '()) (id nil) (kind nil) (data nil))
    (flet ((starts (prefix line)
             (and (>= (length line) (length prefix))
                  (string= prefix line :end2 (length prefix)))))
      (dolist (line (fhirabend::%split-string text #\Newline)
                    (nreverse events))
        (cond ((zerop (length line))
               (when (and id (equal kind "change") data)
                 (push (cons id data) events))
               (setf id nil kind nil data nil))
              ((starts "id: " line)
               (setf id (parse-integer line :start 4 :junk-allowed t)))
              ((starts "event: " line) (setf kind (subseq line 7)))
              ((starts "data: " line) (setf data (subseq line 6))))))))

(deftest test-workflow-change-stream ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (progn
        (ensure-server)
        (let ((heartbeat fhirabend::*change-heartbeat-seconds*))
          (unwind-protect
              (let ((plan (format nil "~a|1" +wf-arrival-plan+))
                    (patient (create-patient "ChangeStream"))
                    (capture nil))
                (wf-remove-definitions)
                (is (= 201 (first (wf-post "/fhir/ActivityDefinition"
                                           (wf-validation-task-activity)))))
                (is (= 201 (first (wf-post
                                   "/fhir/PlanDefinition"
                                   (wf-plan-with-action
                                    +wf-arrival-plan+ "Observation"
                                    "data-added"
                                    "%current.status = 'final' and %current.code.coding.where(code = 'wf-arrival').exists()"
                                    "create-validation-task"
                                    :canonical +wf-task-activity+)))))
                ;; the refusals are ordinary responses, answered before any
                ;; stream is opened
                (is (= 400 (nth-value 0 (curl-rest "GET" "/fhir/$changes"))))
                (is (= 405 (nth-value
                            0 (curl-rest "POST"
                                         "/fhir/$changes?type=Task"))))
                ;; the capture window must outlast the engine's worst case on a
                ;; loaded machine
                (let ((reader (sb-thread:make-thread
                               (lambda ()
                                 (setf capture
                                       (curl-sse "/fhir/$changes?type=Task"
                                                 20)))
                               :name "wf-change-stream")))
                  ;; the subscribe, and the reader pass that puts its cursor at
                  ;; the tip, must both be done before the write
                  (sleep 2)
                  (is (= 201 (first (wf-post "/fhir/Observation"
                                             (wf-observation-json
                                              patient "wf-arrival")))))
                  (is (= 1 (wf-wait-done plan 1)))
                  (sb-thread:join-thread reader))
                (let ((events (sse-change-events capture)))
                  (is (= 1 (length events)))
                  (is (equal "Task" (cdr (first events))))
                  ;; the reconnect leg needs an event id, so it runs only when the
                  ;; capture has one
                  (when events
                    ;; the reconnect capture also shows the keep-alive, with the
                    ;; interval turned down
                    (setf fhirabend::*change-heartbeat-seconds* 1)
                    (let* ((text
                             (curl-sse "/fhir/$changes?type=Task" 5
                                       (list (format nil "Last-Event-ID: ~d"
                                                     (1- (car (first events)))))))
                           (replayed (sse-change-events text)))
                      (is (member (car (first events)) replayed :key #'car))
                      (is (search (format nil "~%: keep-alive") text))))))
            (progn (setf fhirabend::*change-heartbeat-seconds* heartbeat)
                   (wf-remove-definitions)))))))

(deftest test-workflow-change-stream-authenticated ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED - PostgreSQL not reachable")
      (progn
        (ensure-server)
        (postmodern:with-connection fhirabend:*db-spec*
          (postmodern:query
           "INSERT INTO auth.role (name, grants) VALUES
              ('test-changes-reader',
               '[{\"type\":\"Observation\",\"ops\":[\"read\"]}]')
            ON CONFLICT (tenant, name) DO UPDATE SET grants = EXCLUDED.grants")
          (postmodern:query
           "INSERT INTO auth.token (token, roles) VALUES
              ('tok-changes-reader', '{test-changes-reader}')
            ON CONFLICT (tenant, token) DO UPDATE SET roles = EXCLUDED.roles"))
        (fhirabend:rbac-reload)
        (setf fhirabend:*rbac* t)
        (unwind-protect
             (progn
               (is (= 401 (nth-value
                           0 (curl-rest "GET"
                                        "/fhir/$changes?type=Task"))))
               (is (= 403 (nth-value
                           0 (curl-rest "GET" "/fhir/$changes?type=Task"
                                        nil
                                        (rbac-auth
                                         "tok-changes-reader")))))
               ;; a token the cache has not seen: the subscribe defers the JWKS
               ;; fetch to a worker and answers 503 with Retry-After
               (let ((tenant (gethash "r4" fhirabend::*tenants*))
                     (resolver fhirabend::*jwt-resolver*))
                 (setf fhirabend::*jwt-resolver*
                       (lambda (token)
                         (setf (gethash token
                                        (fhirabend::tenant-rbac-tokens
                                         tenant))
                               '("test-changes-reader"))
                         '("test-changes-reader")))
                 (unwind-protect
                      (multiple-value-bind (status body headers)
                          (curl-rest "GET"
                                     "/fhir/$changes?type=Observation"
                                     nil (rbac-auth "tok-changes-warm"))
                        (declare (ignore body))
                        (is (= 503 status))
                        (is (search "Retry-After" headers))
                        (is (search ": subscribed"
                                    (curl-sse
                                     "/fhir/$changes?type=Observation"
                                     2 (rbac-auth "tok-changes-warm")))))
                   (setf fhirabend::*jwt-resolver* resolver))))
          (setf fhirabend:*rbac* nil)))))
