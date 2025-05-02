;;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:fhirabend)

(defparameter +workflow-definition-types+
  '("PlanDefinition" "ActivityDefinition"))

(defparameter +workflow-trigger-types+
  '("named-event" "data-added" "data-modified" "data-changed"))

(defvar *workflow-wake*
  (sb-thread:make-semaphore :name "fhirabend-workflow"))

(defvar *workflow-stats* (vector 0 0 0 0))

(defun report-workflow-stats (stream)
  (format stream
          "~&[workflow] ~d matched, ~d enqueued, ~d processed, ~
           ~d failed~%"
          (svref *workflow-stats* 0) (svref *workflow-stats* 1)
          (svref *workflow-stats* 2) (svref *workflow-stats* 3))
  (finish-output stream))

(defun %workflow-event-ddl (schema)
  (postmodern:query
   (format nil "CREATE TABLE IF NOT EXISTS ~a.wf_event (~
                  id bigserial PRIMARY KEY, ~
                  occurred timestamptz NOT NULL DEFAULT now(), ~
                  rtype text NOT NULL, ~
                  rid uuid NOT NULL, ~
                  rversion int NOT NULL, ~
                  plan_url text NOT NULL, ~
                  action_id text, ~
                  trigger_kind text NOT NULL, ~
                  idempotency_key text NOT NULL UNIQUE, ~
                  status text NOT NULL DEFAULT 'pending', ~
                  attempts int NOT NULL DEFAULT 0, ~
                  processed timestamptz)"
           schema))
  (postmodern:query
   (format nil "CREATE INDEX IF NOT EXISTS wf_event_pending ~
                ON ~a.wf_event (id) WHERE status = 'pending'"
           schema)))

(defstruct (wf-trigger (:constructor %make-wf-trigger))
  ;; TriggerDefinition type verbatim; also the log's trigger_kind
  (kind "" :type string)
  ;; parsed FHIRPath AST, or NIL for an unconditional trigger
  condition
  ;; the firing PlanDefinition as url or url|version
  (plan-url "" :type string)
  action-id)

(defstruct (wf-type (:constructor %make-wf-type))
  (triggers #() :type simple-vector)
  ;; types whose triggers use %previous: SELECT before the UPDATE
  (previous-p nil))

(defun %wf-actions (node)
  (loop for action in (%elements (%get node "action"))
        append (cons action (%wf-actions action))))

(defun %wf-path-ok-p (path)
  (and (stringp path)
       (cl-ppcre:scan
        (load-time-value
         (cl-ppcre:create-scanner
          "^[a-zA-Z]+(\\[[0-9]+\\])?(\\.[a-zA-Z]+(\\[[0-9]+\\])?)*$")
         t)
        path)))

(defun %wf-parse-expression (expression where)
  (let ((text (%get expression "expression"))
        (language (%get expression "language")))
    (when (and (stringp text)
               (or (null language) (equal language "text/fhirpath")))
      (handler-case (fhirpath:parse text)
        (error (e)
          (fhir-error 422 "workflow definition rejected: ~a is not ~
                           parsable FHIRPath (~a)" where e))))))

(defun %wf-check-plan (root)
  (dolist (action (%wf-actions root))
    (dolist (trigger (%elements (%get action "trigger")))
      (let ((type (%get trigger "type")))
        (unless (member type +workflow-trigger-types+ :test #'equal)
          (fhir-error 422 "workflow definition rejected: trigger type ~
                           ~s is outside the supported list ~
                           (~{~a~^, ~})"
                      type +workflow-trigger-types+)))
      (%wf-parse-expression (%get trigger "condition")
                            "a trigger condition"))
    (dolist (condition (%elements (%get action "condition")))
      (%wf-parse-expression (%get condition "expression")
                            "an applicability condition"))))

(defun %wf-check-activity (root)
  (let ((values (%elements (%get root "dynamicValue"))))
    (when values
      (unless (%get root "kind")
        (fhir-error 422 "workflow definition rejected: an ~
                         ActivityDefinition carrying dynamicValue ~
                         must name a kind"))
      (dolist (value values)
        (let ((path (%get value "path")))
          (unless (%wf-path-ok-p path)
            (fhir-error 422 "workflow definition rejected: ~
                             dynamicValue path ~s is outside the ~
                             dotted-path subset" path)))
        (%wf-parse-expression (%get value "expression")
                              "a dynamicValue expression")))))

(defun %guard-workflow-parsed (rtype root)
  (cond ((equal rtype "PlanDefinition") (%wf-check-plan root))
        ((equal rtype "ActivityDefinition") (%wf-check-activity root))))

(defun %guard-workflow-write (rtype body)
  (when (member rtype +workflow-definition-types+ :test #'equal)
    (%guard-workflow-parsed
     rtype (jaysimd:document-root (jaysimd:parse-document body)))))

(defun %wf-plan-canonical (root)
  (let ((url (%get root "url"))
        (version (%get root "version")))
    (when (stringp url)
      (if (stringp version) (format nil "~a|~a" url version) url))))

(defun %wf-plan-triggers (root by-type)
  (let ((canonical (%wf-plan-canonical root)))
    (when canonical
      (dolist (action (%wf-actions root))
        (let ((action-id (%get action "id")))
          (dolist (trigger (%elements (%get action "trigger")))
            (let ((kind (%get trigger "type")))
              (when (member kind '("data-added" "data-modified"
                                   "data-changed")
                            :test #'equal)
                (let ((ast (%wf-parse-expression
                            (%get trigger "condition")
                            "a trigger condition")))
                  (dolist (requirement (%elements (%get trigger "data")))
                    (let ((rtype (%get requirement "type")))
                      (when (stringp rtype)
                        (push (%make-wf-trigger
                               :kind kind :condition ast
                               :plan-url canonical
                               :action-id action-id)
                              (gethash rtype by-type))))))))))))))

(defun %build-workflow-registry (&optional (tenant (%effective-tenant)))
  (when tenant
    (with-tenant (tenant)
      (let ((table (gethash "PlanDefinition" *resource-types*))
            (by-type (make-hash-table :test #'equal)))
        (when table
          (dolist (row (postmodern:with-connection *db-spec*
                         (%dynamic-query
                          (format nil "SELECT j::text FROM ~a"
                                  (%qtable table))
                          '())))
            (handler-case
                (%wf-plan-triggers (jaysimd:parse (first row)) by-type)
              (error (e)
                (format *error-output*
                        "~&[workflow] ~a: skipping a stored ~
                         PlanDefinition the engine cannot compile ~
                         (~a)~%"
                        (tenant-name tenant) e)))))
        (setf (tenant-workflow tenant)
              (when (plusp (hash-table-count by-type))
                (let ((registry (make-hash-table :test #'equal)))
                  (loop for rtype being the hash-keys of by-type
                          using (hash-value triggers)
                        for vector = (coerce (nreverse triggers)
                                             'simple-vector)
                        do (setf (gethash rtype registry)
                                 (%make-wf-type
                                  :triggers vector
                                  :previous-p
                                  (some (lambda (trigger)
                                          (member (wf-trigger-kind trigger)
                                                  '("data-modified"
                                                    "data-changed")
                                                  :test #'equal))
                                        vector))))
                  registry)))
        (when (tenant-workflow tenant)
          (%ensure-workflow-worker))
        (tenant-workflow tenant)))))

(defun %after-workflow-write (rtype)
  (when (member rtype +workflow-definition-types+ :test #'equal)
    (%build-workflow-registry (%effective-tenant))))

(defun %wf-materialise (node)
  (case (jaysimd:json-type node)
    (:object (let ((table (make-hash-table :test #'equal)))
               (jaysimd:map-json-object
                (lambda (key value)
                  (setf (gethash key table) (%wf-materialise value)))
                node)
               table))
    (:array (let ((values (make-array (jaysimd:json-count node)))
                  (index -1))
              (jaysimd:map-json-array
               (lambda (value)
                 (setf (aref values (incf index)) (%wf-materialise value)))
               node)
              values))
    (:null :null)
    (:boolean (and (jaysimd:json-value node) t))
    (t (jaysimd:json-value node))))

(defun %wf-fires-p (trigger op)
  (let ((kind (wf-trigger-kind trigger)))
    (if (eq op :create)
        (or (equal kind "data-added") (equal kind "data-changed"))
        (or (equal kind "data-modified") (equal kind "data-changed")))))

(defun %wf-condition-true-p (trigger current vars)
  (let ((ast (wf-trigger-condition trigger)))
    (or (null ast)
        (handler-case
            (eq t (fhirpath:boolean-value
                   (fhirpath:evaluate
                    ast (fhirpath:make-environment :resource current
                                                   :vars vars))))
          (error () nil)))))

(defun %wf-vars (current previous)
  (let ((vars (make-hash-table :test #'equal)))
    (setf (gethash "current" vars) (list current)
          (gethash "previous" vars) (when previous (list previous)))
    vars))

(defun %wf-idempotency-key (trigger rtype id version)
  (format nil "~a|~a|~a|~a|~d" (wf-trigger-plan-url trigger)
          (or (wf-trigger-action-id trigger) "") rtype id version))

(defun %wf-enqueue (trigger rtype id version)
  (postmodern:query
   (format nil "INSERT INTO ~a.wf_event ~
                  (rtype, rid, rversion, plan_url, action_id, ~
                   trigger_kind, idempotency_key) ~
                VALUES ($1, $2, $3, $4, $5, $6, $7) ~
                ON CONFLICT (idempotency_key) DO NOTHING"
           *schema*)
   rtype id version (wf-trigger-plan-url trigger)
   (or (wf-trigger-action-id trigger) :null)
   (wf-trigger-kind trigger)
   (%wf-idempotency-key trigger rtype id version))
  (incf (svref *workflow-stats* 1))
  (sb-thread:signal-semaphore *workflow-wake*))

(defun %workflow-previous-needed-p (rtype)
  (let ((registry (and *tenant* (tenant-workflow *tenant*))))
    (when registry
      (let ((entry (gethash rtype registry)))
        (and entry (wf-type-previous-p entry))))))

(defun %workflow-previous (table id)
  (let ((row (first (%dynamic-query
                     (format nil "SELECT j::text FROM ~a WHERE id = $1"
                             (%qtable table))
                     (list id)))))
    (when row (jaysimd:parse (first row)))))

(defun %workflow-dispatch (rtype id version resource previous op)
  (let ((registry (and *tenant* (tenant-workflow *tenant*))))
    (when registry
      (let ((entry (gethash rtype registry)))
        (when entry
          (let (current vars)
            (loop for trigger across (wf-type-triggers entry)
                  when (%wf-fires-p trigger op)
                    do (unless vars
                         (setf current (%wf-materialise resource)
                               vars (%wf-vars current previous)))
                       (when (%wf-condition-true-p trigger current vars)
                         (incf (svref *workflow-stats* 0))
                         (%wf-enqueue trigger rtype id version)))))))))

(defvar *workflow-worker* nil)
(defvar *workflow-worker-lock*
  (sb-thread:make-mutex :name "fhirabend-workflow-worker"))

(defparameter *workflow-poll-seconds* 5)

(defparameter *workflow-claim* 50)

(defparameter *workflow-batch* 500)

(defun %wf-table () (format nil "~a.wf_event" *schema*))

(defun %ensure-workflow-worker ()
  (sb-thread:with-mutex (*workflow-worker-lock*)
    (unless (and *workflow-worker*
                 (sb-thread:thread-alive-p *workflow-worker*))
      (setf *workflow-worker*
            (sb-thread:make-thread #'%workflow-worker-loop
                                   :name "fhirabend-workflow-worker")))))

(defun %workflow-worker-loop ()
  (loop
    (when (sb-thread:wait-on-semaphore *workflow-wake*
                                       :timeout *workflow-poll-seconds*)
      ;; let the enqueuing transaction commit; the poll catches a miss
      (sleep 0.02))
    (handler-case (%workflow-drain)
      (error (e)
        (format *error-output* "~&[workflow] worker: ~a~%" e)))))

(defun %workflow-drain ()
  (loop for tenant being the hash-values of *tenants*
        when (tenant-workflow tenant)
          do (with-tenant (tenant)
               (postmodern:with-connection *db-spec*
                 (loop with taken = 0
                       for n = (%workflow-process-batch)
                       while (plusp n)
                       do (incf taken n)
                       until (>= taken *workflow-batch*))))))

(defun %workflow-claim-sql ()
  (format nil "SELECT id, rtype, rid::text, rversion, plan_url, ~
                      action_id, trigger_kind ~
               FROM ~a WHERE status = 'pending' ORDER BY id ~
               LIMIT $1 FOR UPDATE SKIP LOCKED"
          (%wf-table)))

(defun %workflow-process-batch ()
  (handler-case
      (postmodern:with-transaction ()
        (let ((rows (%dynamic-query (%workflow-claim-sql)
                                    (list *workflow-claim*))))
          (when rows
            (%wf-write-audits rows)
            (%wf-mark-done rows)
            (dolist (row rows) (%workflow-log row))
            (incf (svref *workflow-stats* 2) (length rows)))
          (length rows)))
    (error (e)
      (format *error-output*
              "~&[workflow] ~a: batch failed (~a), retrying one event ~
               at a time~%" (tenant-name *tenant*) e)
      (loop repeat *workflow-claim*
            while (%workflow-process-one)
            count 1))))

(defun %wf-mark-done (rows)
  (%dynamic-query
   (format nil "UPDATE ~a SET status = 'done', ~
                              attempts = attempts + 1, ~
                              processed = now() ~
                WHERE id IN (~{$~d~^, ~})"
           (%wf-table) (loop for i from 1 to (length rows) collect i))
   (mapcar #'first rows)))

(defun %workflow-process-one ()
  (let ((claimed nil))
    (handler-case
        (postmodern:with-transaction ()
          (let ((row (first (%dynamic-query (%workflow-claim-sql)
                                            (list 1)))))
            (unless row
              (return-from %workflow-process-one nil))
            (setf claimed (first row))
            (%wf-write-audits (list row))
            (%workflow-log row)
            (postmodern:query
             (format nil "UPDATE ~a SET status = 'done', ~
                                        attempts = attempts + 1, ~
                                        processed = now() ~
                          WHERE id = $1" (%wf-table))
             claimed)
            (incf (svref *workflow-stats* 2))
            t))
      (error (e)
        (unless claimed (error e))
        (%workflow-fail claimed e)
        t))))

(defun %workflow-fail (id condition)
  ;; immediate retry, no backoff
  (postmodern:query
   (format nil "UPDATE ~a ~
                   SET attempts = attempts + 1, ~
                       status = CASE WHEN attempts >= 4 ~
                                     THEN 'failed' ELSE 'pending' END, ~
                       processed = CASE WHEN attempts >= 4 ~
                                        THEN now() ELSE NULL END ~
                 WHERE id = $1" (%wf-table))
   id)
  (incf (svref *workflow-stats* 3))
  (format *error-output* "~&[workflow] ~a: event ~d failed (~a)~%"
          (tenant-name *tenant*) id condition))

(defun %workflow-log (row)
  (destructuring-bind (id rtype rid rversion plan-url action-id
                       trigger-kind)
      row
    (format *error-output*
            "~&[workflow] ~a: event ~d - ~a fired~@[ action ~a~] on ~
             ~a/~a v~d (~a)~%"
            (tenant-name *tenant*) id plan-url
            (unless (eq action-id :null) action-id)
            rtype rid rversion trigger-kind)))

(defparameter +workflow-agent+ "FHIRAbend workflow engine")

(defun %wf-r5-p ()
  (let ((version (tenant-fhir-version *tenant*)))
    (and (stringp version) (plusp (length version))
         (char= #\5 (char version 0)))))

(defun %wf-audit-agent ()
  ;; %OBJ drops NIL values, and agent.requestor is a required false
  (let ((agent (make-hash-table :test #'equal)))
    (setf (gethash "who" agent) (%obj "display" +workflow-agent+)
          (gethash "requestor" agent) nil)
    agent))

(defun %wf-audit-json (rtype rid rversion plan-url action-id
                       trigger-kind)
  (let ((interaction (if (equal trigger-kind "data-added")
                         "create" "update"))
        (r5 (%wf-r5-p))
        (audit (make-hash-table :test #'equal)))
    (setf (gethash "resourceType" audit) "AuditEvent")
    (if r5
        (setf (gethash "category" audit)
              (vector (%obj "coding"
                            (vector (%obj "system" "http://terminology.hl7.org/CodeSystem/audit-event-type"
                                          "code" "rest"))))
              (gethash "code" audit)
              (%obj "coding"
                    (vector (%obj "system" "http://hl7.org/fhir/restful-interaction"
                                  "code" interaction))))
        (setf (gethash "type" audit)
              (%obj "system" "http://terminology.hl7.org/CodeSystem/audit-event-type"
                    "code" "rest")
              (gethash "subtype" audit)
              (vector (%obj "system" "http://hl7.org/fhir/restful-interaction"
                            "code" interaction))))
    (setf (gethash "action" audit) "E"
          (gethash "recorded" audit) (%iso-now))
    (unless r5
      (setf (gethash "outcome" audit) "0"))
    (setf (gethash "agent" audit) (vector (%wf-audit-agent))
          (gethash "source" audit)
          (%obj "observer" (%obj "display" +workflow-agent+))
          (gethash "entity" audit)
          (vector (%obj "what"
                        (%obj "identifier"
                              (%obj "system" "http://fhirabend/PlanDefinition"
                                    "value" plan-url)
                              "display" (if (eq action-id :null)
                                            plan-url
                                            action-id)))
                  (%obj "what"
                        (%obj "reference" (format nil "~a/~a" rtype rid)
                              "display" (format nil "version ~d, ~a"
                                                rversion trigger-kind)))))
    audit))

(defun %wf-write-audits (rows)
  (let ((table (gethash "AuditEvent" *resource-types*)))
    (when table
      (let ((params '()) (tuples '()) (n 0))
        (dolist (row rows)
          (destructuring-bind (id rtype rid rversion plan-url action-id
                               trigger-kind)
              row
            (declare (ignore id))
            (push (%v4-uuid) params)
            (push (%json-string
                   (%wf-audit-json rtype rid rversion plan-url
                                   action-id trigger-kind))
                  params)
            (push (format nil "($~d, $~d::jsonb)" (incf n) (incf n))
                  tuples)))
        (%dynamic-query
         (format nil "INSERT INTO ~a (id, j) VALUES ~{~a~^, ~}"
                 (%qtable table) (nreverse tuples))
         (nreverse params))))))
