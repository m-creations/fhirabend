;;; SPDX-FileCopyrightText: © 2025 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:fhirabend)

(defparameter +workflow-definition-types+
  '("PlanDefinition" "ActivityDefinition"))

(defparameter +workflow-trigger-types+
  '("named-event" "data-added" "data-modified" "data-changed"))

(defvar *workflow-wake*
  (sb-thread:make-semaphore :name "fhirabend-workflow"))

(defvar *workflow-stats* (vector 0 0 0 0 0 0 0 0 0 0))

(defun report-workflow-stats (stream)
  (format stream
          "~&[workflow] ~d matched, ~d enqueued, ~d processed, ~
           ~d failed, ~d applied, ~d skipped, ~d depth-capped, ~
           ~d timers armed, ~d fired, ~d orphaned~%"
          (svref *workflow-stats* 0) (svref *workflow-stats* 1)
          (svref *workflow-stats* 2) (svref *workflow-stats* 3)
          (svref *workflow-stats* 4) (svref *workflow-stats* 5)
          (svref *workflow-stats* 6) (svref *workflow-stats* 7)
          (svref *workflow-stats* 8) (svref *workflow-stats* 9))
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
  ;; the pre-update resource (stored only when an expression mentions
  ;; %previous) and the cascade depth of the enqueuing write
  (postmodern:query
   (format nil "ALTER TABLE ~a.wf_event ~
                ADD COLUMN IF NOT EXISTS prev_j jsonb" schema))
  (postmodern:query
   (format nil "ALTER TABLE ~a.wf_event ~
                ADD COLUMN IF NOT EXISTS depth int NOT NULL DEFAULT 0"
           schema))
  ;; the retry schedule: when a failed event may be claimed again
  ;; (NULL is due now), and the error of the last attempt
  (postmodern:query
   (format nil "ALTER TABLE ~a.wf_event ~
                ADD COLUMN IF NOT EXISTS next_attempt timestamptz" schema))
  (postmodern:query
   (format nil "ALTER TABLE ~a.wf_event ~
                ADD COLUMN IF NOT EXISTS error text" schema))
  (postmodern:query
   (format nil "CREATE INDEX IF NOT EXISTS wf_event_pending ~
                ON ~a.wf_event (id) WHERE status = 'pending'"
           schema))
  ;; the change rows a worklist stream reads, in their own partial
  ;; index, so a reader walks them in id order
  (postmodern:query
   (format nil "CREATE INDEX IF NOT EXISTS wf_event_change ~
                ON ~a.wf_event (id) WHERE trigger_kind = 'change'"
           schema))
  ;; the armed timers; the arming resource is re-read as %current at
  ;; fire time, the action is found by plan_url and target_action_id
  (postmodern:query
   (format nil "CREATE TABLE IF NOT EXISTS ~a.wf_timer (~
                  id bigserial PRIMARY KEY, ~
                  armed timestamptz NOT NULL DEFAULT now(), ~
                  fires_at timestamptz NOT NULL, ~
                  plan_url text NOT NULL, ~
                  target_action_id text NOT NULL, ~
                  rtype text NOT NULL, ~
                  rid uuid NOT NULL, ~
                  rversion int NOT NULL, ~
                  depth int NOT NULL DEFAULT 0, ~
                  status text NOT NULL DEFAULT 'pending', ~
                  processed timestamptz)"
           schema))
  (postmodern:query
   (format nil "CREATE INDEX IF NOT EXISTS wf_timer_due ~
                ON ~a.wf_timer (fires_at) WHERE status = 'pending'"
           schema)))

(defun %wf-note-change (rtype id version op)
  (postmodern:query
   (format nil "INSERT INTO ~a.wf_event ~
                  (rtype, rid, rversion, plan_url, trigger_kind, ~
                   idempotency_key, status) ~
                VALUES ($1, $2, $3, '', 'change', $4, 'notice') ~
                ON CONFLICT (idempotency_key) DO NOTHING"
           *schema*)
   rtype id version
   (format nil "change/~a/~a/~d/~(~a~)" rtype id version op)))

(defparameter *workflow-change-retention-days* 7)

(defparameter *workflow-change-sweep-seconds* 3600)

(defvar *workflow-change-swept* (make-hash-table :test #'equal))

(defstruct (wf-activity (:constructor %make-wf-activity))
  ;; ActivityDefinition.kind: the resource type the action creates
  (kind "" :type string)
  (canonical "" :type string)
  ;; #((path-segments . value-ast) ...) - paths split at build time
  (values #() :type simple-vector)
  ;; the compiled cql-produce expression, or NIL: with one, the action
  ;; writes one resource per element the expression evaluates to
  produce)

(defstruct (wf-input (:constructor %make-wf-input))
  ;; action.input.id, the name its result binds to as %<id>
  (id "" :type string)
  (rtype "" :type string)
  ;; "param=value" clauses from codeFilter, ready to join
  (fixed '())
  ;; (param . ast): the value comes from the event's environment
  (dynamic '()))

(defstruct (wf-trigger (:constructor %make-wf-trigger))
  ;; TriggerDefinition type verbatim; also the log's trigger_kind
  (kind "" :type string)
  ;; parsed FHIRPath AST, or NIL for an unconditional trigger
  condition
  ;; the same condition lowered to tape-native code, or NIL when it
  ;; does not lower whole. See %WF-LOWER-CONDITION.
  lowered
  ;; the firing PlanDefinition as url or url|version
  (plan-url "" :type string)
  action-id
  ;; the fired action, resolved at build time
  applicability
  (inputs '())
  ;; WF-ACTIVITY, or NIL when action.definitionCanonical names nothing
  ;; stored yet; the action then stays log-only
  activity
  ;; the handlers.json registration action.definitionUri names, or
  ;; NIL; an action whose registration is gone stays log-only
  handler
  ;; ((offset-seconds . target-action-id) ...) from relatedAction: the
  ;; timers this action arms when it fires
  (timers '())
  ;; true when one of the action's own expressions mentions %previous
  (previous-action-p nil))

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

(defun %wf-split-path (path)
  (loop for segment in (%split-string path #\.)
        collect (let ((bracket (position #\[ segment)))
                  (if bracket
                      (cons (subseq segment 0 bracket)
                            (parse-integer segment :start (1+ bracket)
                                           :end (position #\] segment)))
                      (cons segment nil)))))

(defun %wf-array (object name length)
  (let ((array (gethash name object)))
    (unless (and (vectorp array) (not (stringp array)))
      (setf array #()))
    (when (< (length array) length)
      (let ((grown (make-array length)))
        (replace grown array)
        (loop for i from (length array) below length
              do (setf (aref grown i) (make-hash-table :test #'equal)))
        (setf array grown)))
    (setf (gethash name object) array)))

(defun %wf-descend (object name index)
  (if index
      (let* ((array (%wf-array object name (1+ index)))
             (child (aref array index)))
        (if (hash-table-p child)
            child
            (setf (aref array index) (make-hash-table :test #'equal))))
      (let ((child (gethash name object)))
        (if (hash-table-p child)
            child
            (setf (gethash name object)
                  (make-hash-table :test #'equal))))))

(defun %wf-set-path (resource segments value)
  (loop with object = resource
        for (segment . rest) on segments
        do (let ((name (car segment))
                 (index (cdr segment)))
             (cond (rest (setf object (%wf-descend object name index)))
                   (index (setf (aref (%wf-array object name (1+ index))
                                      index)
                                value))
                   (t (setf (gethash name object) value))))))

(defun %wf-parse-expression (expression where)
  (let ((text (%get expression "expression"))
        (language (%get expression "language")))
    (cond
      ((not (stringp text)) nil)
      ((equal language "text/cql")
       ;; schematicl signals CQL-ERROR for syntax errors and for constructs
       ;; outside the subset alike; its text names which
       (handler-case (cql:compile-expression (cql:parse text))
         (error (e)
           (fhir-error 422 "workflow definition rejected: ~a is not CQL ~
                            this engine compiles (~a)" where e))))
      ((or (null language) (equal language "text/fhirpath"))
       (handler-case (fhirpath:parse text)
         (error (e)
           (fhir-error 422 "workflow definition rejected: ~a is not ~
                            parsable FHIRPath (~a)" where e)))))))

(defparameter +wf-overlay-elements+ '("id" "meta" "reference"))

(defvar *wf-lowering-tally* nil)

(defun %wf-lower-condition (condition rtype)
  (let ((text (%get condition "expression"))
        (language (%get condition "language")))
    (when (and (stringp text)
               (or (null language) (equal language "text/fhirpath")))
      (ignore-errors
       (fhirprofile:compile-condition text text rtype
                                      :model (%tenant-model)
                                      :refused-names +wf-overlay-elements+)))))

(defparameter +wf-expression-filter+
  "http://fhirabend.org/StructureDefinition/expression-filter")

(defparameter +wf-cql-produce+
  "http://fhirabend.org/StructureDefinition/cql-produce")

(defun %wf-produce-extension (root)
  (find-if (lambda (extension)
             (equal (%get extension "url") +wf-cql-produce+))
           (%elements (%get root "extension"))))

(defun %wf-produce-expression (root where)
  (let ((extension (%wf-produce-extension root)))
    (when extension
      (let ((expression (%get extension "valueExpression")))
        (unless (equal (%get expression "language") "text/cql")
          (fhir-error 422 "workflow definition rejected: the ~a ~
                           extension needs a valueExpression in ~
                           text/cql" +wf-cql-produce+))
        (or (%wf-parse-expression expression where)
            (fhir-error 422 "workflow definition rejected: the ~a ~
                             extension carries no expression"
                        +wf-cql-produce+))))))

(defun %wf-sub-extension (extension url key)
  (loop for sub in (%elements (%get extension "extension"))
        when (equal (%get sub "url") url) return (%get sub key)))

(defun %wf-expression-filters (requirement)
  (remove-if-not (lambda (extension)
                   (equal (%get extension "url") +wf-expression-filter+))
                 (%elements (%get requirement "extension"))))

(defun %wf-filter-param (filter)
  (or (%get filter "searchParam") (%get filter "path")))

(defun %wf-check-search-param (rtype code where)
  (unless (and (stringp code) (%search-param rtype code))
    (fhir-error 422 "workflow definition rejected: action.input ~a ~
                     filters on ~s, which is not a search parameter ~
                     of ~a" where code rtype)))

(defun %wf-check-input (input)
  (let ((id (%get input "id"))
        (requirement (%get input "requirement")))
    (unless (and (stringp id) (plusp (length id)))
      (fhir-error 422 "workflow definition rejected: an action.input ~
                       needs an id to bind its result to"))
    (let ((rtype (%get requirement "type")))
      (unless (and (stringp rtype) (gethash rtype *resource-types*))
        (fhir-error 422 "workflow definition rejected: action.input ~
                         ~a names no resource type this server stores"
                    id))
      (dolist (filter (%elements (%get requirement "codeFilter")))
        (%wf-check-search-param rtype (%wf-filter-param filter) id)
        ;; refused: a filter the engine cannot compile would widen the query
        (unless (%elements (%get filter "code"))
          (fhir-error 422 "workflow definition rejected: action.input ~
                           ~a has a codeFilter naming no code" id)))
      (dolist (extension (%wf-expression-filters requirement))
        (%wf-check-search-param
         rtype (%wf-sub-extension extension "searchParam" "valueString")
         id)
        ;; an input filter is FHIRPath: the query is built before the CQL
        ;; environment exists
        (when (functionp
               (%wf-parse-expression
                (%wf-sub-extension extension "expression" "valueExpression")
                "an input expression filter"))
          (fhir-error 422 "workflow definition rejected: action.input ~
                           ~a filters with text/cql, and an input ~
                           expression filter is FHIRPath only" id))))))

(defparameter +wf-time-units+
  '(("s" 0 . 1) ("min" 0 . 60) ("h" 0 . 3600) ("d" 0 . 86400)
    ("wk" 0 . 604800)
    ;; UCUM mo and a are armed as PostgreSQL calendar months: same day
    ;; next month, clamped at a short month's end
    ("mo" 1 . 0) ("a" 12 . 0)))

(defun %wf-offset (duration)
  (let* ((value (%get duration "value"))
         (unit (assoc (%get duration "code") +wf-time-units+
                      :test #'equal)))
    (when (and (realp value) (plusp value) unit)
      (let ((months (* value (second unit)))
            (seconds (* value (cddr unit))))
        (when (= months (truncate months))
          (cons (truncate months) seconds))))))

(defun %wf-related-target (related)
  (or (%get related "targetId") (%get related "actionId")))

(defun %wf-check-related (root ids)
  (dolist (action (%wf-actions root))
    (dolist (related (%elements (%get action "relatedAction")))
      (let ((target (%wf-related-target related))
            (relationship (%get related "relationship")))
        (unless (and (stringp target) (member target ids :test #'equal))
          (fhir-error 422 "workflow definition rejected: relatedAction ~
                           targetId ~s names no action of this ~
                           PlanDefinition" target))
        (unless (equal relationship "before-start")
          (fhir-error 422 "workflow definition rejected: relatedAction ~
                           relationship ~s is not supported ~
                           (before-start arms a timer, and nothing ~
                           else does)" relationship))
        (unless (%wf-offset (%get related "offsetDuration"))
          (fhir-error 422 "workflow definition rejected: relatedAction ~
                           ~a needs an offsetDuration with a positive ~
                           value and a UCUM time code ~
                           (~{~a~^, ~}), and a mo or a offset must come ~
                           to a whole number of months - a calendar ~
                           month has no fixed length to take a ~
                           fraction of"
                      target (mapcar #'car +wf-time-units+)))))))

(defparameter +wf-cycle-override+
  "http://fhirabend.org/StructureDefinition/allow-cascade-cycle")

(defun %wf-cycle-override (root)
  (loop for extension in (%elements (%get root "extension"))
        when (equal (%get extension "url") +wf-cycle-override+)
          return (or (%get extension "valueString") "")))

(defun %wf-justification (root)
  (let ((text (%wf-cycle-override root)))
    (when (and text
               (plusp (length (string-trim '(#\Space #\Tab #\Newline)
                                           text))))
      text)))

(defun %wf-handler (uri)
  (let ((table (and *tenant* (tenant-handlers *tenant*))))
    (when (and table (stringp uri))
      (gethash uri table))))

(defun %wf-check-plan (root)
  (let ((override (%wf-cycle-override root)))
    (when (and override (not (%wf-justification root)))
      (fhir-error 422 "workflow definition rejected: the ~a extension ~
                       needs a non-empty valueString justifying the ~
                       cascade cycle it allows"
                  +wf-cycle-override+)))
  (%wf-check-related root
                     (loop for action in (%wf-actions root)
                           for id = (%get action "id")
                           when (stringp id) collect id))
  (dolist (action (%wf-actions root))
    ;; a definition names a registration, never an address
    (let ((uri (%get action "definitionUri")))
      (when uri
        (unless (%wf-handler uri)
          (fhir-error 422 "workflow definition rejected: ~
                           action.definitionUri ~s names no handler ~
                           this tenant registers - add it to the ~
                           tenant's handlers.json" uri))))
    ;; the event log's idempotency key names the action, so id-less
    ;; trigger actions of one plan would collapse onto one key
    (let ((id (%get action "id")))
      (when (and (%elements (%get action "trigger"))
                 (not (and (stringp id) (plusp (length id)))))
        (fhir-error 422 "workflow definition rejected: an action ~
                         carrying a trigger needs an id")))
    (dolist (trigger (%elements (%get action "trigger")))
      (let ((type (%get trigger "type")))
        (unless (member type +workflow-trigger-types+ :test #'equal)
          (fhir-error 422 "workflow definition rejected: trigger type ~
                           ~s is outside the supported list ~
                           (~{~a~^, ~})"
                      type +workflow-trigger-types+)))
      (%wf-parse-expression (%get trigger "condition")
                            "a trigger condition"))
    (dolist (input (%elements (%get action "input")))
      (%wf-check-input input))
    (dolist (condition (%elements (%get action "condition")))
      (%wf-parse-expression (%get condition "expression")
                            "an applicability condition"))))

(defun %wf-check-activity (root)
  (let ((values (%elements (%get root "dynamicValue")))
        (produce (%wf-produce-extension root)))
    (%wf-produce-expression root "a cql-produce expression")
    (when (or values produce)
      (let ((kind (%get root "kind")))
        (unless kind
          (fhir-error 422 "workflow definition rejected: an ~
                           ActivityDefinition carrying dynamicValue ~
                           or a cql-produce expression ~
                           must name a kind"))
        ;; the kind is the type to create: the store needs a table for it
        (unless (gethash kind *resource-types*)
          (fhir-error 422 "workflow definition rejected: ~
                           ActivityDefinition kind ~s is not a ~
                           resource type this server stores" kind)))
      (dolist (value values)
        (let ((path (%get value "path")))
          (unless (%wf-path-ok-p path)
            (fhir-error 422 "workflow definition rejected: ~
                             dynamicValue path ~s is outside the ~
                             dotted-path subset" path)))
        (%wf-parse-expression (%get value "expression")
                              "a dynamicValue expression")))))

(defun %guard-workflow-shape (rtype root)
  (cond ((equal rtype "PlanDefinition") (%wf-check-plan root))
        ((equal rtype "ActivityDefinition") (%wf-check-activity root))))

(defun %guard-workflow-parsed (rtype root &optional target-id)
  (%guard-workflow-shape rtype root)
  (when (member rtype +workflow-definition-types+ :test #'equal)
    (%guard-workflow-cascade (list (list rtype root target-id)))))

(defun %guard-workflow-write (rtype body &optional target-id)
  (when (member rtype +workflow-definition-types+ :test #'equal)
    (%guard-workflow-parsed
     rtype (jaysimd:document-root (%request-document body))
     target-id)))

(defun %wf-plan-canonical (root)
  (let ((url (%get root "url"))
        (version (%get root "version")))
    (when (stringp url)
      (if (stringp version) (format nil "~a|~a" url version) url))))

(defun %wf-excluded-p (id excluded)
  (member id excluded :test #'string-equal))

(defun %wf-activity-index (&optional excluded)
  (let ((table (gethash "ActivityDefinition" *resource-types*))
        (index (make-hash-table :test #'equal))
        (by-url (make-hash-table :test #'equal)))
    (when table
      (dolist (row (%dynamic-query
                    (format nil "SELECT j::text, id::text FROM ~a"
                            (%qtable table))
                    '()))
        (handler-case
            (let* ((root (unless (%wf-excluded-p (second row) excluded)
                           (jaysimd:parse (first row))))
                   (url (and root (%get root "url")))
                   (version (and root (%get root "version"))))
              (when (stringp url)
                (push (make-canonical-candidate
                       :version (and (stringp version) version)
                       :status (%get root "status")
                       :algorithm (or (%get root "versionAlgorithmString")
                                      (%get root "versionAlgorithmCoding"
                                            "code"))
                       :payload root)
                      (gethash url by-url))
                (when (stringp version)
                  (setf (gethash (format nil "~a|~a" url version) index)
                        root))))
          (error () nil)))
      (loop for url being the hash-keys of by-url
              using (hash-value candidates)
            do (setf (gethash url index)
                     (canonical-candidate-payload
                      (handler-case (%pick-latest url candidates)
                        (error (e)
                          (format *error-output*
                                  "~&[workflow] ~a: versionless ~a stays ~
                                   on an arbitrary version (~a)~%"
                                  (tenant-name *tenant*) url e)
                          (first candidates)))))))
    index))

(defun %wf-compile-activity (canonical root)
  (let ((kind (%get root "kind")))
    (when (stringp kind)
      (%make-wf-activity
       :kind kind :canonical canonical
       :produce (%wf-produce-expression root "a cql-produce expression")
       :values
       (coerce
        (loop for value in (%elements (%get root "dynamicValue"))
              for path = (%get value "path")
              for ast = (%wf-parse-expression (%get value "expression")
                                              "a dynamicValue expression")
              when (and ast (%wf-path-ok-p path))
                collect (cons (%wf-split-path path) ast))
        'simple-vector)))))

(defun %wf-code-filter-clause (filter)
  (let ((param (%wf-filter-param filter))
        (codings (%elements (%get filter "code"))))
    (when (and (stringp param) codings)
      (format nil "~a=~{~a~^,~}"
              param
              (mapcar (lambda (coding)
                        (format nil "~@[~a~]|~a" (%get coding "system")
                                (%get coding "code")))
                      codings)))))

(defun %wf-compile-input (input)
  (let* ((requirement (%get input "requirement"))
         (id (%get input "id"))
         (rtype (%get requirement "type"))
         (fixed '())
         (dynamic '()))
    (when (and (stringp id) (stringp rtype))
      (dolist (filter (%elements (%get requirement "codeFilter")))
        (let ((clause (%wf-code-filter-clause filter)))
          (when clause (push clause fixed))))
      (dolist (extension (%wf-expression-filters requirement))
        (let ((param (%wf-sub-extension extension "searchParam"
                                        "valueString"))
              (ast (%wf-parse-expression
                    (%wf-sub-extension extension "expression"
                                       "valueExpression")
                    "an input expression filter")))
          (when (and (stringp param) ast (not (functionp ast)))
            (push (cons param ast) dynamic))))
      (%make-wf-input :id id :rtype rtype
                      :fixed (nreverse fixed)
                      :dynamic (nreverse dynamic)))))

(defun %wf-mentions-previous-p (action activity-root)
  (flet ((mentions (expression)
           ;; CQL binds the name without the % sigil
           (let ((text (%get expression "expression"))
                 (name (if (equal (%get expression "language") "text/cql")
                           "previous"
                           "%previous")))
             (and (stringp text) (search name text) t))))
    (or (some (lambda (condition)
                (mentions (%get condition "expression")))
              (%elements (%get action "condition")))
        (some (lambda (input)
                (some (lambda (extension)
                        (mentions (%wf-sub-extension
                                   extension "expression"
                                   "valueExpression")))
                      (%wf-expression-filters (%get input "requirement"))))
              (%elements (%get action "input")))
        (some (lambda (value) (mentions (%get value "expression")))
              (%elements (%get activity-root "dynamicValue")))
        (let ((extension (and activity-root
                              (%wf-produce-extension activity-root))))
          (and extension
               (mentions (%get extension "valueExpression")))))))

(defun %wf-action-key (plan-url action-id)
  (format nil "~a|~a" plan-url action-id))

(defun %wf-compile-timers (action)
  (loop for related in (%elements (%get action "relatedAction"))
        for offset = (%wf-offset (%get related "offsetDuration"))
        for target = (%wf-related-target related)
        when (and offset (stringp target)
                  (equal (%get related "relationship") "before-start"))
          collect (cons offset target)))

(defstruct (wf-node (:constructor %make-wf-node))
  ;; "<plan canonical>|<action id>", the shape %WF-ACTION-KEY builds
  (key "" :type string)
  ;; "<plan canonical>/<action id>", one hop of a refusal message
  (label "" :type string)
  (plan "" :type string)
  ;; the resource types this action's ActivityDefinition writes
  (creates '())
  ;; the resource types this action's triggers match
  (triggers '())
  ;; keys of the actions this one arms timers for
  (timers '())
  ;; the plan's cascade-cycle justification, or NIL
  override)

(defun %wf-plan-nodes (root activities)
  (let ((canonical (%wf-plan-canonical root))
        (justification (%wf-justification root)))
    (when canonical
      (loop for action in (%wf-actions root)
            for action-id = (%get action "id")
            ;; actions without an id share one node per plan
            for id = (if (stringp action-id) action-id "?")
            for definition = (%get action "definitionCanonical")
            for activity = (and (stringp definition)
                                (gethash definition activities))
            for kind = (and activity (%get activity "kind"))
            collect (%make-wf-node
                     :key (%wf-action-key canonical id)
                     :label (format nil "~a/~a" canonical id)
                     :plan canonical
                     :creates (when (stringp kind) (list kind))
                     :triggers
                     (loop for trigger in (%elements (%get action "trigger"))
                           when (member (%get trigger "type")
                                        '("data-added" "data-modified"
                                          "data-changed")
                                        :test #'equal)
                             append (loop for requirement
                                            in (%elements (%get trigger "data"))
                                          for type = (%get requirement "type")
                                          when (stringp type) collect type))
                     :timers (loop for timer in (%wf-compile-timers action)
                                   collect (%wf-action-key canonical
                                                           (cdr timer)))
                     :override justification)))))

(defun %wf-node-index (nodes)
  (let ((index (make-hash-table :test #'equal)))
    (dolist (node nodes index)
      (let ((existing (gethash (wf-node-key node) index)))
        (if existing
            (setf (wf-node-creates existing)
                  (union (wf-node-creates existing)
                         (wf-node-creates node) :test #'equal)
                  (wf-node-triggers existing)
                  (union (wf-node-triggers existing)
                         (wf-node-triggers node) :test #'equal)
                  (wf-node-timers existing)
                  (union (wf-node-timers existing)
                         (wf-node-timers node) :test #'equal)
                  (wf-node-override existing)
                  (or (wf-node-override existing)
                      (wf-node-override node)))
            (setf (gethash (wf-node-key node) index) node))))))

(defun %wf-open-index (index)
  (let ((open (make-hash-table :test #'equal)))
    (loop for key being the hash-keys of index using (hash-value node)
          unless (wf-node-override node)
            do (setf (gethash key open) node))
    open))

(defun %wf-cascade-edges (index)
  (let ((by-type (make-hash-table :test #'equal))
        (edges (make-hash-table :test #'equal)))
    (loop for node being the hash-values of index
          do (dolist (type (wf-node-triggers node))
               (push (wf-node-key node) (gethash type by-type))))
    (loop for node being the hash-values of index
          do (setf (gethash (wf-node-key node) edges)
                   (append
                    (loop for type in (wf-node-creates node)
                          append (loop for target in (gethash type by-type)
                                       collect (cons target type)))
                    (loop for target in (wf-node-timers node)
                          when (gethash target index)
                            collect (cons target "timer")))))
    edges))

(defun %wf-find-cycle (index)
  (let ((edges (%wf-cascade-edges index))
        (state (make-hash-table :test #'equal))
        (found nil))
    (labels ((walk (key path)
               ;; PATH is the hops walked to reach KEY, oldest first
               (cond (found)
                     ((eq :done (gethash key state)))
                     ((eq :open (gethash key state))
                      (setf found (member key path :key #'car
                                               :test #'equal)))
                     (t (setf (gethash key state) :open)
                        (dolist (edge (gethash key edges))
                          (walk (car edge)
                                (append path
                                        (list (cons key (cdr edge))))))
                        (setf (gethash key state) :done)))))
      (loop for key being the hash-keys of index
            until found
            do (walk key '())))
    found))

(defun %wf-cycle-text (cycle index)
  (flet ((label (key)
           (let ((node (gethash key index)))
             (if node (wf-node-label node) key))))
    (format nil "~{~a~^ -> ~}"
            (append (loop for (key . type) in cycle
                          collect (label key) collect type)
                    (list (label (car (first cycle))))))))

(defun %wf-prospective-nodes (definitions)
  (let ((table (gethash "PlanDefinition" *resource-types*))
        (excluded (loop for (nil nil id) in definitions
                        when (stringp id) collect id))
        (activities (make-hash-table :test #'equal))
        (rows '())
        (plans '()))
    (postmodern:with-connection *db-spec*
      (setf activities (%wf-activity-index excluded))
      (when table
        (setf rows (%dynamic-query
                    (format nil "SELECT j::text, id::text FROM ~a"
                            (%qtable table))
                    '()))))
    (dolist (row rows)
      (unless (%wf-excluded-p (second row) excluded)
        (handler-case (push (jaysimd:parse (first row)) plans)
          (error () nil))))
    (loop for (rtype root) in definitions
          do (if (equal rtype "PlanDefinition")
                 (setf plans (cons root
                                   (remove (%wf-plan-canonical root) plans
                                           :key #'%wf-plan-canonical
                                           :test #'equal)))
                 (let ((url (%get root "url"))
                       (version (%get root "version")))
                   (when (stringp url)
                     (setf (gethash url activities) root)
                     (when (stringp version)
                       (setf (gethash (format nil "~a|~a" url version)
                                      activities)
                             root))))))
    (loop for plan in plans
          append (%wf-plan-nodes plan activities))))

(defun %guard-workflow-cascade (definitions)
  (let* ((index (%wf-node-index (%wf-prospective-nodes definitions)))
         (unjustified (%wf-find-cycle (%wf-open-index index))))
    (when unjustified
      (fhir-error 422 "workflow definition rejected: this definition ~
                       set closes a cascade cycle (~a). Break the ~
                       cycle, or carry the ~a extension with a ~
                       justification on one of the plans on it"
                  (%wf-cycle-text unjustified index) +wf-cycle-override+))
    (let ((overridden (%wf-find-cycle index)))
      (when overridden
        (let ((text (%wf-cycle-text overridden index)))
          (format *error-output*
                  "~&[workflow] ~a: cascade cycle accepted under an ~
                   override (~a)~%"
                  (tenant-name *tenant*) text)
          (cons text
                (remove-duplicates
                 (loop for hop in overridden
                       for node = (gethash (car hop) index)
                       when (and node (wf-node-override node))
                         collect (cons (wf-node-plan node)
                                       (wf-node-override node)))
                 :key #'car :test #'equal)))))))

(defun %wf-trigger-node-key (trigger)
  (%wf-action-key (wf-trigger-plan-url trigger)
                  (or (wf-trigger-action-id trigger) "?")))

(defun %wf-degrade-action (key actions by-type)
  (flet ((degrade (trigger)
           (when (equal (%wf-trigger-node-key trigger) key)
             (setf (wf-trigger-activity trigger) nil
                   (wf-trigger-timers trigger) '()))))
    (loop for trigger being the hash-values of actions
          do (degrade trigger))
    (loop for triggers being the hash-values of by-type
          do (mapc #'degrade triggers))))

(defun %wf-degrade-cycles (nodes actions by-type)
  (let ((index (%wf-node-index nodes)))
    (loop repeat (hash-table-count index)
          for cycle = (%wf-find-cycle (%wf-open-index index))
          while cycle
          do (format *error-output*
                     "~&[workflow] ~a: CASCADE CYCLE in the stored ~
                      definitions (~a) - the actions on it are ~
                      degraded to log-only~%"
                     (tenant-name *tenant*) (%wf-cycle-text cycle index))
             (loop for hop in cycle
                   for key = (car hop)
                   for node = (gethash key index)
                   do (%wf-degrade-action key actions by-type)
                      ;; an action that writes and arms nothing carries no edge
                      (when node
                        (setf (wf-node-creates node) '()
                              (wf-node-timers node) '()))))))

(defun %wf-plan-triggers (root by-type activities actions)
  (let ((canonical (%wf-plan-canonical root))
        (by-type-local (make-hash-table :test #'equal))
        (actions-local (make-hash-table :test #'equal)))
    (when canonical
      (dolist (action (%wf-actions root))
        (let* ((action-id (%get action "id"))
               (definition (%get action "definitionCanonical"))
               (activity-root (and (stringp definition)
                                   (gethash definition activities)))
               (activity (when activity-root
                           (%wf-compile-activity definition
                                                 activity-root)))
               ;; a registration withdrawn from handlers.json since the upload
               ;; leaves the action log-only
               (handler (%wf-handler (%get action "definitionUri")))
               (applicability
                 (loop for condition in (%elements (%get action "condition"))
                       when (equal (%get condition "kind") "applicability")
                         return (%wf-parse-expression
                                 (%get condition "expression")
                                 "an applicability condition")))
               (inputs (loop for input in (%elements (%get action "input"))
                             for compiled = (%wf-compile-input input)
                             when compiled collect compiled))
               (previous-action-p (%wf-mentions-previous-p action
                                                           activity-root))
               ;; one compiled record per action, copied per trigger
               (compiled (%make-wf-trigger
                          :kind "timer"
                          :plan-url canonical
                          :action-id action-id
                          :applicability applicability
                          :inputs inputs
                          :activity activity
                          :handler handler
                          :timers (%wf-compile-timers action)
                          :previous-action-p previous-action-p)))
          (cond
            ((not (stringp action-id))
             (when (%elements (%get action "trigger"))
               (format *error-output*
                       "~&[workflow] ~a: ~a has a trigger action without ~
                        an id - skipped, its events would collapse onto ~
                        one idempotency key~%"
                       (tenant-name *tenant*) canonical)))
            (t
             (setf (gethash (%wf-action-key canonical action-id)
                            actions-local)
                   compiled)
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
                           (let ((copy (copy-wf-trigger compiled))
                                 ;; lowering is per resource type
                                 (lowered
                                   (when (consp ast)
                                     (%wf-lower-condition
                                      (%get trigger "condition") rtype))))
                             (when (and ast *wf-lowering-tally*)
                               (if lowered
                                   (incf (car *wf-lowering-tally*))
                                   (incf (cdr *wf-lowering-tally*))))
                             (setf (wf-trigger-kind copy) kind
                                   (wf-trigger-condition copy) ast
                                   (wf-trigger-lowered copy) lowered)
                             (push copy
                                   (gethash rtype by-type-local))))))))))))))
      ;; the plan compiled whole: merge it in, keeping push order
      (loop for key being the hash-keys of actions-local
              using (hash-value compiled)
            do (setf (gethash key actions) compiled))
      (loop for rtype being the hash-keys of by-type-local
              using (hash-value triggers)
            do (setf (gethash rtype by-type)
                     (append triggers (gethash rtype by-type)))))))

(defun %wf-orphan-abandoned (actions)
  (flet ((abandoned (sql action-column)
           (loop for row in (%dynamic-query
                             (format nil "SELECT id, plan_url, ~a ~
                                          FROM ~a WHERE status = 'pending'"
                                     action-column sql)
                             '())
                 unless (and (stringp (third row))
                             (gethash (%wf-action-key (second row)
                                                      (third row))
                                      actions))
                   collect (first row))))
    (let ((timers (abandoned (%wf-timer-table) "target_action_id"))
          (events (abandoned (%wf-table) "action_id")))
      (%wf-timer-mark timers "orphaned")
      (when events
        (%dynamic-query
         (format nil "UPDATE ~a SET status = 'orphaned', ~
                                    processed = now() ~
                      WHERE id IN (~{$~d~^, ~})"
                 (%wf-table)
                 (loop for i from 1 to (length events) collect i))
         events))
      (when (or timers events)
        (incf (svref *workflow-stats* 9) (length timers))
        (format *error-output*
                "~&[workflow] ~a: ~d abandoned timer~:p and ~d event~:p ~
                 orphaned - the definitions they name are gone~%"
                (tenant-name *tenant*) (length timers) (length events)))
      (+ (length timers) (length events)))))

(defun %build-workflow-registry (&optional (tenant (%effective-tenant)))
  (when tenant
    (with-tenant (tenant)
      (let ((table (gethash "PlanDefinition" *resource-types*))
            (by-type (make-hash-table :test #'equal))
            (actions (make-hash-table :test #'equal))
            (activities nil)
            (nodes '())
            (rows '())
            (*wf-lowering-tally* (cons 0 0)))
        (when table
          (postmodern:with-connection *db-spec*
            (setf activities (%wf-activity-index)
                  rows (%dynamic-query
                        (format nil "SELECT j::text FROM ~a"
                                (%qtable table))
                        '())))
          (dolist (row rows)
            (handler-case
                (let ((root (jaysimd:parse (first row))))
                  (%wf-plan-triggers root by-type activities actions)
                  (setf nodes (nconc nodes
                                     (%wf-plan-nodes root activities))))
              (error (e)
                (format *error-output*
                        "~&[workflow] ~a: skipping a stored ~
                         PlanDefinition the engine cannot compile ~
                         (~a)~%"
                        (tenant-name tenant) e))))
          ;; the upload check's analysis, for IG-loaded definitions
          (%wf-degrade-cycles nodes actions by-type)
          (when (plusp (+ (car *wf-lowering-tally*)
                          (cdr *wf-lowering-tally*)))
            (format *error-output*
                    "~&[workflow] ~a: ~d trigger condition~:p lowered to ~
                     tape-native code, ~d on the interpreted path~%"
                    (tenant-name tenant) (car *wf-lowering-tally*)
                    (cdr *wf-lowering-tally*))))
        (setf (tenant-workflow-actions tenant) actions)
        ;; rows left behind by a definition that is gone
        (postmodern:with-connection *db-spec*
          (%wf-orphan-abandoned actions))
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

(defun %after-workflow-write (rtype &optional override)
  (when (member rtype +workflow-definition-types+ :test #'equal)
    (when override
      (%wf-write-cascade-audit (car override) (cdr override)))
    (%build-workflow-registry (%effective-tenant))))

(setf cql:*valueset-member* #'%schematicl-membership)

(defun %wf-cql-value (value)
  (typecase value
    (hash-table (let ((names '()) (children '()))
                  (maphash (lambda (key child)
                             (push key names)
                             (push (%wf-cql-value child) children))
                           value)
                  (cql:make-tuple (nreverse names) (nreverse children))))
    (string value)
    (float (fhirpath:make-fp-decimal (rationalize value)))
    ((and vector (not string)) (map 'simple-vector #'%wf-cql-value value))
    (t (if (eq value :null) cql:+null+ value))))

(defun %wf-cql->json (value)
  (cond ((cql:nullp value) :absent)
        ((cql:tuplep value)
         (let ((object (make-hash-table :test #'equal)))
           (cql:map-tuple (lambda (key child)
                            (let ((json (%wf-cql->json child)))
                              (unless (eq json :absent)
                                (setf (gethash key object) json))))
                          value)
           object))
        ((and (vectorp value) (not (stringp value)))
         (remove :absent (map 'simple-vector #'%wf-cql->json value)))
        (t (%fp-value->json value))))

(defun %wf-cql-inputs (trigger vars)
  (loop for input in (wf-trigger-inputs trigger)
        collect (list (wf-input-id input) (wf-input-rtype input)
                      (map 'simple-vector #'%wf-cql-value
                           (gethash (wf-input-id input) vars)))))

(defun %wf-cql-retrieve (inputs)
  (lambda (type code-path terminology)
    (declare (ignore code-path terminology))
    (let ((input (find type inputs :key #'second :test #'equal)))
      (cond (input (third input))
            (t (format *error-output*
                       "~&[workflow] ~a: a CQL retrieve names ~a, which ~
                        the action does not declare as an input - ~
                        answering empty~%"
                       (tenant-name *tenant*) type)
               #())))))

(defun %wf-cql-evaluate (function trigger current vars)
  (let* ((inputs (when trigger (%wf-cql-inputs trigger vars)))
         (previous (first (gethash "previous" vars)))
         (environment
           (cql:make-environment
            :parameters
            (list* (cons "current" (%wf-cql-value current))
                   (cons "previous" (if previous
                                        (%wf-cql-value previous)
                                        cql:+null+))
                   (loop for (id nil instances) in inputs
                         collect (cons id instances)))))
         (cql:*retrieve* (%wf-cql-retrieve inputs)))
    (funcall (the function function) environment)))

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

(defun %wf-true-p (ast current vars &optional trigger)
  (or (null ast)
      (handler-case
          (if (functionp ast)
              (eq t (%wf-cql-evaluate ast trigger current vars))
              ;; *NULL-ITEMS* NIL: the lowered tier drops null array slots and
              ;; the two tiers must agree
              (let ((fhirpath:*null-items* nil))
                (eq t (fhirpath:boolean-value
                       (fhirpath:evaluate
                        ast (fhirpath:make-environment :resource current
                                                       :vars vars))))))
        (error () nil))))

(defun %wf-vars (current previous)
  (let ((vars (make-hash-table :test #'equal)))
    (setf (gethash "current" vars) (list current)
          (gethash "previous" vars) (when previous (list previous)))
    vars))

(defun %wf-idempotency-key (trigger rtype id version)
  (format nil "~a|~a|~a|~a|~d" (wf-trigger-plan-url trigger)
          (or (wf-trigger-action-id trigger) "") rtype id version))

(defvar *workflow-depth* 0)

(defparameter +workflow-max-depth+ 16)

(defun %wf-enqueue (trigger rtype id version previous)
  (when (> *workflow-depth* +workflow-max-depth+)
    (incf (svref *workflow-stats* 6))
    (format *error-output*
            "~&[workflow] ~a: cascade depth ~d past the cap on ~a/~a ~
             (~a) - not enqueued~%"
            (tenant-name *tenant*) *workflow-depth* rtype id
            (wf-trigger-plan-url trigger))
    (return-from %wf-enqueue))
  (postmodern:query
   (format nil "INSERT INTO ~a.wf_event ~
                  (rtype, rid, rversion, plan_url, action_id, ~
                   trigger_kind, idempotency_key, depth, prev_j) ~
                VALUES ($1, $2, $3, $4, $5, $6, $7, $8, $9::jsonb) ~
                ON CONFLICT (idempotency_key) DO NOTHING"
           *schema*)
   rtype id version (wf-trigger-plan-url trigger)
   (or (wf-trigger-action-id trigger) :null)
   (wf-trigger-kind trigger)
   (%wf-idempotency-key trigger rtype id version)
   *workflow-depth*
   (if (and previous (wf-trigger-previous-action-p trigger))
       previous
       :null))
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
    (when row (first row))))

(defun %workflow-dispatch (rtype id version resource previous op)
  (%wf-note-change rtype id version op)
  (let ((registry (and *tenant* (tenant-workflow *tenant*))))
    (when registry
      (let ((entry (gethash rtype registry)))
        (when entry
          (let ((node (when (jaysimd:json-node-p resource)
                        (jaysimd:json-node-index resource)))
                tape words strings current vars)
            (loop for trigger across (wf-type-triggers entry)
                  when (%wf-fires-p trigger op)
                    do (let ((lowered (and node (wf-trigger-lowered trigger))))
                         (cond
                           ((and lowered (null tape))
                            (setf tape (jaysimd:document-tape
                                        (jaysimd:json-node-document resource))
                                  words (jaysimd:tape-words tape)
                                  strings (jaysimd:tape-strings tape)))
                           ((and (not lowered) (null vars))
                            (setf current (%wf-materialise resource)
                                  vars (%wf-vars current
                                                 (when previous
                                                   (jaysimd:parse previous))))))
                         (when (if lowered
                                   (eq t (funcall (the function lowered)
                                                  node tape words strings))
                                   (%wf-true-p (wf-trigger-condition trigger)
                                               current vars trigger))
                           (incf (svref *workflow-stats* 0))
                           (%wf-enqueue trigger rtype id version
                                        previous))))))))))

(defvar *workflow-worker* nil)
(defvar *workflow-worker-lock*
  (sb-thread:make-mutex :name "fhirabend-workflow-worker"))

(defparameter *workflow-poll-seconds* 5)

(defparameter *workflow-claim* 50)

(defparameter *workflow-batch* 500)

(defparameter *workflow-max-attempts* 5)

(defparameter *workflow-backoff-seconds* 5)

(defparameter *workflow-backoff-cap-seconds* 300)

(define-condition workflow-permanent-failure (error)
  ((text :initarg :text :reader workflow-permanent-failure-text))
  (:report (lambda (condition stream)
             (write-string (workflow-permanent-failure-text condition)
                           stream))))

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
  (let ((*rbac* nil)
        ;; walk a snapshot: a rewire rebuilds *TENANTS*
        (tenants (loop for tenant being the hash-values of *tenants*
                       collect tenant)))
    (dolist (tenant tenants)
      (when (tenant-workflow tenant)
        (with-tenant (tenant)
          (postmodern:with-connection *db-spec*
            (%workflow-sweep-timers)
            (loop with taken = 0
                  for n = (%workflow-process-batch)
                  while (plusp n)
                  do (incf taken n)
                  until (>= taken *workflow-batch*))))))))

(defparameter *workflow-timer-claim* 200)

(defun %wf-timer-table () (format nil "~a.wf_timer" *schema*))

(defun %wf-timer-mark (ids status)
  (when ids
    (%dynamic-query
     (format nil "UPDATE ~a SET status = '~a', processed = now() ~
                  WHERE id IN (~{$~d~^, ~})"
             (%wf-timer-table) status
             (loop for i from 1 to (length ids) collect i))
     ids)))

(defun %workflow-sweep-timers ()
  (postmodern:with-transaction ()
    (let ((rows (%dynamic-query
                 (format nil "SELECT id, plan_url, target_action_id, ~
                                     rtype, rid::text, rversion, depth ~
                              FROM ~a ~
                              WHERE status = 'pending' ~
                                AND fires_at <= now() ~
                              ORDER BY fires_at LIMIT $1 ~
                              FOR UPDATE SKIP LOCKED"
                         (%wf-timer-table))
                 (list *workflow-timer-claim*)))
          (fired '()) (orphaned '()))
      (dolist (row rows)
        (destructuring-bind (id plan-url action-id rtype rid rversion
                             depth)
            row
          (cond
            ((%wf-find-action plan-url action-id)
             (%dynamic-query
              (format nil "INSERT INTO ~a ~
                             (rtype, rid, rversion, plan_url, ~
                              action_id, trigger_kind, ~
                              idempotency_key, depth) ~
                           VALUES ($1, $2, $3, $4, $5, 'timer', $6, $7) ~
                           ON CONFLICT (idempotency_key) DO NOTHING"
                      (%wf-table))
              (list rtype rid rversion plan-url action-id
                    (format nil "~a|~a|timer|~d" plan-url action-id id)
                    depth))
             (push id fired))
            (t
             (format *error-output*
                     "~&[workflow] ~a: timer ~d - ~a action ~a is no ~
                      longer in the registry - orphaned~%"
                     (tenant-name *tenant*) id plan-url action-id)
             (push id orphaned)))))
      (%wf-timer-mark fired "done")
      (%wf-timer-mark orphaned "orphaned")
      ;; change rows expire here, at most once per hour per tenant
      (let ((now (get-universal-time)))
        (when (>= (- now (gethash *schema* *workflow-change-swept* 0))
                  *workflow-change-sweep-seconds*)
          (setf (gethash *schema* *workflow-change-swept*) now)
          (%dynamic-query
           (format nil "DELETE FROM ~a WHERE trigger_kind = 'change' ~
                          AND occurred < now() - make_interval(days => $1)"
                   (%wf-table))
           (list *workflow-change-retention-days*))))
      (incf (svref *workflow-stats* 8) (length fired))
      (incf (svref *workflow-stats* 9) (length orphaned))
      (length fired))))

(defun %workflow-claim-sql ()
  ;; occurred and idempotency_key go into the handler request; a retry
  ;; carries the same key
  (format nil "SELECT id, rtype, rid::text, rversion, plan_url, ~
                      action_id, trigger_kind, prev_j::text, depth, ~
                      to_char(occurred AT TIME ZONE 'UTC', ~
                              'YYYY-MM-DD\"T\"HH24:MI:SS.MS\"Z\"'), ~
                      idempotency_key ~
               FROM ~a WHERE status = 'pending' ~
                 AND (next_attempt IS NULL OR next_attempt <= now()) ~
               ORDER BY id LIMIT $1 FOR UPDATE SKIP LOCKED"
          (%wf-table)))

(defun %wf-count-outcome (outcome)
  (incf (svref *workflow-stats* 2))
  (case outcome
    (:applied (incf (svref *workflow-stats* 4)))
    (:skipped (incf (svref *workflow-stats* 5)))))

(defun %workflow-process-batch ()
  (handler-case
      (postmodern:with-transaction ()
        (let ((rows (%dynamic-query (%workflow-claim-sql)
                                    (list *workflow-claim*)))
              (done '()) (skipped '()) (audits '()))
          (dolist (row rows)
            (handler-case
                (postmodern:with-savepoint wf-event
                  (multiple-value-bind (outcome written drift)
                      (%wf-react row)
                    (%workflow-log row outcome written)
                    (%wf-count-outcome outcome)
                    (if (eq outcome :skipped)
                        (push (first row) skipped)
                        (progn (push (first row) done)
                               (push (list row written drift) audits)))))
              (error (e) (%workflow-fail (first row) e))))
          (when audits (%wf-write-audits (nreverse audits)))
          (%wf-mark done "done")
          (%wf-mark skipped "skipped")
          (length rows)))
    (error (e)
      (format *error-output*
              "~&[workflow] ~a: batch failed (~a), retrying one event ~
               at a time~%" (tenant-name *tenant*) e)
      (loop repeat *workflow-claim*
            while (%workflow-process-one)
            count 1))))

(defun %wf-mark (ids status)
  (when ids
    (%dynamic-query
     (format nil "UPDATE ~a SET status = '~a', ~
                                attempts = attempts + 1, ~
                                processed = now() ~
                  WHERE id IN (~{$~d~^, ~})"
             (%wf-table) status
             (loop for i from 1 to (length ids) collect i))
     ids)))

(defun %workflow-process-one ()
  (let ((claimed nil))
    (handler-case
        (postmodern:with-transaction ()
          (let ((row (first (%dynamic-query (%workflow-claim-sql)
                                            (list 1)))))
            (unless row
              (return-from %workflow-process-one nil))
            (setf claimed (first row))
            (multiple-value-bind (outcome written drift) (%wf-react row)
              (%workflow-log row outcome written)
              (%wf-count-outcome outcome)
              (cond ((eq outcome :skipped)
                     (%wf-mark (list claimed) "skipped"))
                    (t (%wf-write-audits (list (list row written drift)))
                       (%wf-mark (list claimed) "done"))))
            t))
      (error (e)
        (unless claimed (error e))
        (%workflow-fail claimed e)
        t))))

(defun %workflow-fail (id condition)
  (let ((status
          (postmodern:query
           (format nil "UPDATE ~a ~
                           SET attempts = attempts + 1, ~
                               error = $2, ~
                               status = CASE WHEN $6 OR attempts + 1 >= $3 ~
                                             THEN 'failed' ~
                                             ELSE 'pending' END, ~
                               processed = ~
                                 CASE WHEN $6 OR attempts + 1 >= $3 ~
                                      THEN now() ELSE NULL END, ~
                               next_attempt = ~
                                 CASE WHEN $6 OR attempts + 1 >= $3 THEN NULL ~
                                      ELSE now() + make_interval(~
                                             secs => LEAST(~
                                               $4::float8, ~
                                               $5::float8 ~
                                               * power(2::float8, ~
                                                       attempts::float8))) ~
                                 END ~
                         WHERE id = $1 RETURNING status" (%wf-table))
           id (princ-to-string condition) *workflow-max-attempts*
           (float *workflow-backoff-cap-seconds* 1d0)
           (float *workflow-backoff-seconds* 1d0)
           (typep condition 'workflow-permanent-failure)
           :single)))
    (incf (svref *workflow-stats* 3))
    (format *error-output* "~&[workflow] ~a: event ~d ~a (~a)~%"
            (tenant-name *tenant*) id
            (cond ((typep condition 'workflow-permanent-failure)
                   "failed permanently - parked as failed")
                  ((equal status "failed")
                   "spent its attempt budget - parked as failed")
                  (t "failed, retry scheduled"))
            condition)))

(defun %workflow-log (row outcome written)
  (destructuring-bind (id rtype rid rversion plan-url action-id
                       trigger-kind prev-j depth occurred key)
      row
    (declare (ignore prev-j occurred key))
    (format *error-output*
            "~&[workflow] ~a: event ~d - ~a fired~@[ action ~a~] on ~
             ~a/~a v~d (~a, depth ~d) - ~(~a~)~@[ ~{~a~^, ~}~]~%"
            (tenant-name *tenant*) id plan-url
            (unless (eq action-id :null) action-id)
            rtype rid rversion trigger-kind depth outcome written)))

(defparameter *workflow-input-count* 100)

(defun %wf-find-action (plan-url action-id)
  (let ((index (and *tenant* (tenant-workflow-actions *tenant*))))
    (when (and index (stringp action-id))
      (gethash (%wf-action-key plan-url action-id) index))))

(defun %wf-find-trigger (rtype plan-url action-id trigger-kind)
  (when (equal trigger-kind "timer")
    (return-from %wf-find-trigger (%wf-find-action plan-url action-id)))
  (let* ((registry (and *tenant* (tenant-workflow *tenant*)))
         (entry (and registry (gethash rtype registry))))
    (when entry
      (find-if (lambda (trigger)
                 (and (equal (wf-trigger-plan-url trigger) plan-url)
                      (equal (wf-trigger-kind trigger) trigger-kind)
                      (equal (or (wf-trigger-action-id trigger) :null)
                             action-id)))
               (wf-type-triggers entry)))))

(defun %wf-current (rtype rid)
  (let ((table (gethash rtype *resource-types*)))
    (when table
      (let ((row (first (%dynamic-query
                         (format nil "SELECT j::text, version FROM ~a ~
                                      WHERE id = $1" (%qtable table))
                         (list rid)))))
        (when row (values (jaysimd:parse (first row)) (second row)))))))

(defun %wf-input-query (input vars)
  (let ((clauses (copy-list (wf-input-fixed input))))
    (dolist (pair (wf-input-dynamic input))
      (let ((result (handler-case
                        (fhirpath:evaluate
                         (cdr pair)
                         (fhirpath:make-environment :vars vars))
                      (error () '()))))
        (when result
          (push (format nil "~a=~a" (car pair)
                        (%as-url-encode
                         (princ-to-string
                          (%fp-value->json (first result)))))
                clauses))))
    (push (format nil "_count=~d" *workflow-input-count*) clauses)
    (format nil "~{~a~^&~}" clauses)))

(defun %wf-run-input (input vars)
  (let ((query (%wf-input-query input vars)))
    (handler-case
        (let* ((response (%rest-search (wf-input-rtype input) query))
               (bundle (jaysimd:parse (getf response :body)))
               (entries (or (%get bundle "entry") #()))
               (resources (loop for entry across entries
                                for resource = (%get entry "resource")
                                when resource collect resource)))
          (when (>= (length resources) *workflow-input-count*)
            (format *error-output*
                    "~&[workflow] ~a: input ~a hit the ~d-resource cap ~
                     (~a?~a)~%"
                    (tenant-name *tenant*) (wf-input-id input)
                    *workflow-input-count* (wf-input-rtype input) query))
          resources)
      (error (e)
        (format *error-output*
                "~&[workflow] ~a: input ~a failed (~a)~%"
                (tenant-name *tenant*) (wf-input-id input) e)
        '()))))

(defun %wf-build (activity current vars trigger &optional element)
  (let ((resource (or element (make-hash-table :test #'equal)))
        (environment (fhirpath:make-environment :resource current
                                                :vars vars)))
    (setf (gethash "resourceType" resource) (wf-activity-kind activity))
    (loop for pair across (wf-activity-values activity)
          for value = (handler-case
                          (if (functionp (cdr pair))
                              (%wf-cql->json
                               (%wf-cql-evaluate (cdr pair) trigger
                                                 current vars))
                              (let ((result (fhirpath:evaluate (cdr pair)
                                                               environment)))
                                (if result
                                    (%fp-value->json (first result))
                                    :absent)))
                        (error () :absent))
          do (unless (eq value :absent)
               (%wf-set-path resource (car pair) value)))
    resource))

(defun %wf-produce (activity trigger current vars)
  (flet ((object (element)
           (unless (cql:tuplep element)
             (error "a cql-produce expression yielded ~a, and every ~
                     element has to be a tuple or an instance"
                    (if (cql:nullp element) "null" (type-of element))))
           (%wf-cql->json element)))
    (let ((result (%wf-cql-evaluate (wf-activity-produce activity)
                                    trigger current vars)))
      (cond ((cql:nullp result) '())
            ((cql:tuplep result) (list (object result)))
            ((and (vectorp result) (not (stringp result)))
             (map 'list #'object result))
            (t (error "a cql-produce expression must evaluate to a ~
                       tuple or a list of tuples, not ~a"
                      (type-of result)))))))

(defun %wf-arm-timers (trigger rtype rid rversion depth)
  (let ((next (1+ depth)))
    (when (> next +workflow-max-depth+)
      (incf (svref *workflow-stats* 6))
      (format *error-output*
              "~&[workflow] ~a: cascade depth ~d past the cap on ~a/~a ~
               (~a) - no timer armed~%"
              (tenant-name *tenant*) next rtype rid
              (wf-trigger-plan-url trigger))
      (return-from %wf-arm-timers)))
  (dolist (timer (wf-trigger-timers trigger))
    ;; months and seconds separately: a month is a calendar month
    (%dynamic-query
     (format nil "INSERT INTO ~a.wf_timer ~
                    (fires_at, plan_url, target_action_id, ~
                     rtype, rid, rversion, depth) ~
                  VALUES (now() + make_interval(months => $1::int, ~
                                                secs => $2::float8), ~
                          $3, $4, $5, $6, $7, $8)"
             *schema*)
     (list (car (car timer)) (float (cdr (car timer)) 1d0)
           (wf-trigger-plan-url trigger)
           (cdr timer) rtype rid rversion (1+ depth)))
    (incf (svref *workflow-stats* 7))))

(defun %wf-react (row)
  (destructuring-bind (id rtype rid rversion plan-url action-id
                       trigger-kind prev-j depth occurred key)
      row
    ;; the handler request reads occurred and key straight off ROW
    (declare (ignore id occurred key))
    (let ((trigger (%wf-find-trigger rtype plan-url action-id
                                     trigger-kind)))
      ;; an action that resolves no ActivityDefinition and no handler and
      ;; arms no timer is log-only
      (unless (and trigger (or (wf-trigger-activity trigger)
                               (wf-trigger-handler trigger)
                               (wf-trigger-timers trigger)))
        (return-from %wf-react (values :logged nil nil)))
      (multiple-value-bind (current stored-version) (%wf-current rtype rid)
        (unless current
          (return-from %wf-react (values :skipped nil nil)))
        (let ((vars (%wf-vars current (when (stringp prev-j)
                                        (jaysimd:parse prev-j)))))
          (dolist (input (wf-trigger-inputs trigger))
            (setf (gethash (wf-input-id input) vars)
                  (%wf-run-input input vars)))
          (unless (%wf-true-p (wf-trigger-applicability trigger)
                              current vars trigger)
            (return-from %wf-react (values :skipped nil nil)))
          (%wf-arm-timers trigger rtype rid rversion depth)
          (let ((drift (unless (eql stored-version rversion)
                         stored-version)))
            (when (wf-trigger-handler trigger)
              (return-from %wf-react
                (values :applied
                        (%wf-run-handler (wf-trigger-handler trigger)
                                         row trigger current vars)
                        drift))))
          (unless (wf-trigger-activity trigger)
            (return-from %wf-react (values :logged nil nil)))
          (let* ((activity (wf-trigger-activity trigger))
                 (kind (wf-activity-kind activity))
                 (drift (unless (eql stored-version rversion)
                          stored-version))
                 ;; without cql-produce: one NIL element, so exactly one resource
                 (elements (if (wf-activity-produce activity)
                               (%wf-produce activity trigger current vars)
                               (list nil)))
                 (written '()))
            (dolist (element elements)
              (let* ((json (%json-string (%wf-build activity current vars
                                                    trigger element)))
                     (doc (jaysimd:parse-document json))
                     (root (jaysimd:document-root doc)))
                ;; the same validation a client POST passes
                (%maybe-validate-parsed kind root)
                (let ((new-id (let ((*workflow-depth* (1+ depth)))
                                (%ingest-resource doc root kind
                                                  :committed t))))
                  (%wf-write-provenance
                   (format nil "~a/~a" kind new-id)
                   (format nil "~a/~a" rtype rid) rversion plan-url
                   (wf-activity-canonical activity))
                  (push (format nil "~a/~a" kind new-id) written))))
            (values :applied (nreverse written) drift)))))))

(defparameter *workflow-handler-timeout* 5)

(defun %wf-handler-text (octets)
  (let ((text (handler-case (sb-ext:octets-to-string
                             (coerce octets '(vector (unsigned-byte 8)))
                             :external-format :utf-8)
                (error () ""))))
    (if (> (length text) 500) (subseq text 0 500) text)))

(defun %wf-handler-headers (handler)
  (let* ((authorization (%get handler "authorization"))
         (header (or (%get authorization "header") "Authorization"))
         (variable (%get authorization "valueFrom"))
         (value (and (stringp variable) (uiop:getenv variable))))
    (list* (cons "content-type" "application/json")
           (when authorization
             (unless (plusp (length value))
               (error "handler ~a: header ~a is configured from ~
                       environment variable ~a, which is not set"
                      (%get handler "uri") header variable))
             (list (cons header value))))))

(defun %wf-handler-request (row trigger current vars)
  (destructuring-bind (id rtype rid rversion plan-url action-id
                       trigger-kind prev-j depth occurred key)
      row
    (declare (ignore rtype rid rversion prev-j))
    (let ((inputs (make-hash-table :test #'equal)))
      (dolist (input (wf-trigger-inputs trigger))
        (setf (gethash (wf-input-id input) inputs)
              (coerce (gethash (wf-input-id input) vars) 'vector)))
      (%json-string
       (%obj "tenant" (tenant-name *tenant*)
             "event" (%obj "id" id
                           "occurred" occurred
                           "idempotencyKey" key
                           "triggerKind" trigger-kind
                           "planDefinition" plan-url
                           "actionId" (unless (eq action-id :null)
                                        action-id)
                           ;; the cascade depth of the write that raised the event
                           "depth" depth)
             "current" current
             "previous" (first (gethash "previous" vars))
             "input" (when (plusp (hash-table-count inputs)) inputs))))))

(defun %wf-call-handler (handler body)
  (let ((endpoint (%get handler "endpoint"))
        (timeout (or (%get handler "timeoutSeconds")
                     *workflow-handler-timeout*)))
    (multiple-value-bind (status response)
        (hclo:http-request endpoint
                           :method "POST"
                           :headers (%wf-handler-headers handler)
                           :body body
                           :timeout (round (* 1000 timeout)))
      (cond ((<= 200 status 299) response)
            ((and (<= 400 status 499) (/= status 429))
             (error 'workflow-permanent-failure
                    :text (format nil "handler ~a answered ~d, which ~
                                       will not change on a retry: ~a"
                                  (%get handler "uri") status
                                  (%wf-handler-text response))))
            (t (error "handler ~a answered ~d: ~a"
                      (%get handler "uri") status
                      (%wf-handler-text response)))))))

(defun %wf-run-handler (handler row trigger current vars)
  (destructuring-bind (id rtype rid rversion plan-url action-id
                       trigger-kind prev-j depth occurred key)
      row
    (declare (ignore id action-id trigger-kind prev-j occurred key))
    (let* ((response (jaysimd:parse
                      (%wf-call-handler
                       handler
                       (%wf-handler-request row trigger current vars))))
           (written '()))
      (dolist (resource (%elements (%get response "resources"))
                        (nreverse written))
        (let ((kind (%get resource "resourceType")))
          (unless (and (stringp kind) (gethash kind *resource-types*))
            (error "handler ~a returned a resource of type ~s, which ~
                    this server does not store"
                   (%get handler "uri") kind))
          (let* ((doc (jaysimd:parse-document (%json-string resource)))
                 (root (jaysimd:document-root doc))
                 (new-id (progn
                           (%maybe-validate-parsed kind root)
                           (let ((*workflow-depth* (1+ depth)))
                             (%ingest-resource doc root kind
                                               :committed t)))))
            (%wf-write-provenance (format nil "~a/~a" kind new-id)
                                  (format nil "~a/~a" rtype rid)
                                  rversion plan-url
                                  (%get handler "uri"))
            (push (format nil "~a/~a" kind new-id) written)))))))

(defun %zulip-post-url (webhook key topic)
  (unless (and (plusp (length key))
               ;; ASCII alphanumeric: ALPHANUMERICP alone would pass a letter that
               ;; still needs escaping
               (every (lambda (c) (and (standard-char-p c)
                                       (alphanumericp c)))
                      key))
    (error "ZULIP_API_KEY holds characters that are not alphanumeric"))
  (let ((url (format nil "~a~:[?~;&~]api_key=~a"
                     webhook (find #\? webhook) key)))
    (if (and (plusp (length topic)) (not (search "topic=" webhook)))
        (format nil "~a&topic=~a" url (%as-url-encode topic))
        url)))

(defun %zulip-message (request)
  (let ((event (%get request "event"))
        (current (%get request "current")))
    (format nil "**FHIRAbend workflow escalation**~@[ - tenant ~a~]~2%~
                 ~a/~a~@[ version ~a~] triggered~@[ the *~a* action of~]~
                 ~@[ plan ~a~] (trigger: ~a).~2%~
                 Event ~a~@[, raised ~a~]."
            (%get request "tenant")
            (or (%get current "resourceType") "resource")
            (or (%get current "id") "(no id)")
            (%get current "meta" "versionId")
            (%get event "actionId")
            (%get event "planDefinition")
            (or (%get event "triggerKind") "unknown")
            (%get event "id")
            (%get event "occurred"))))

(defun %zulip-fail (req status text)
  (hclo:respond req status "Error"
                :headers '(("content-type" . "application/json"))
                :body (%json-string (%obj "error" text))))

(defparameter *zulip-post-timeout* 4000)

(defun %zulip-handle (req)
  (let ((webhook (uiop:getenv "ZULIP_SLACK_COMPATIBLE_WEBHOOK_URL"))
        (key (uiop:getenv "ZULIP_API_KEY")))
    (if (not (and (plusp (length webhook)) (plusp (length key))))
        (%zulip-fail req 503
                     (format nil "ZULIP_SLACK_COMPATIBLE_WEBHOOK_URL ~
                                  and ZULIP_API_KEY are not both set ~
                                  in the handler's environment"))
        (handler-case
            (multiple-value-bind (status response)
                (hclo:http-request
                 (%zulip-post-url webhook key (uiop:getenv "ZULIP_TOPIC"))
                 :method "POST"
                 :headers '(("content-type" . "application/json"))
                 :body (%json-string
                        (%obj "text" (%zulip-message
                                      (jaysimd:parse
                                       (hclo:request-body req)))))
                 :timeout *zulip-post-timeout*)
              (if (<= 200 status 299)
                  (hclo:respond req 200 "OK"
                                :headers '(("content-type"
                                            . "application/json"))
                                :body "{\"resources\":[]}")
                  (%zulip-fail req 502
                               (format nil "Zulip answered ~d: ~a"
                                       status
                                       (%wf-handler-text response)))))
          (error (condition)
            (%zulip-fail req 502 (princ-to-string condition)))))))

(defun start-zulip-handler (&key (port 8890) (address "127.0.0.1"))
  (let* ((server (hclo:make-server))
         (host (hclo:add-host server "default" port)))
    (hclo:register-handler host "/" #'%zulip-handle)
    (unless (zerop (hclo:listen-on server address port))
      (error "the Zulip handler could not listen on ~a:~d" address port))
    (sb-thread:make-thread (lambda () (hclo:run server))
                           :name "zulip-handler")))

(defparameter +workflow-agent+ "FHIRAbend workflow engine")

(defun %wf-r5-p ()
  (let ((version (tenant-fhir-version *tenant*)))
    (and (stringp version) (plusp (length version))
         (char= #\5 (char version 0)))))

(defun %audit-agent (display)
  ;; %OBJ drops NIL values, and agent.requestor is a required false
  (let ((agent (make-hash-table :test #'equal)))
    (setf (gethash "who" agent) (%obj "display" display)
          (gethash "requestor" agent) nil)
    agent))

(defun %provenance-json (target agent entity)
  (%obj "resourceType" "Provenance"
        "target" (vector (%obj "reference" target))
        "recorded" (%iso-now)
        "agent" (vector (%obj "who" (%obj "display" agent)))
        "entity" entity))

(defun %write-recorded (rtype json)
  (let ((table (gethash rtype *resource-types*)))
    (when table
      (%dynamic-query
       (format nil "INSERT INTO ~a (id, j) VALUES ($1, $2::jsonb)"
               (%qtable table))
       (list (%v4-uuid) (%json-string json))))))

(defun %wf-provenance-json (target source version plan-url canonical)
  (%provenance-json
   target +workflow-agent+
   (vector (%obj "role" "source"
                 "what" (%obj "reference" source
                              "display" (format nil "version ~d"
                                                version)))
           (%obj "role" "source"
                 "what" (%obj "identifier"
                              (%obj "system" "http://fhirabend/PlanDefinition"
                                    "value" plan-url)
                              "display" canonical)))))

(defun %wf-write-provenance (target source version plan-url canonical)
  (%write-recorded "Provenance"
                   (%wf-provenance-json target source version
                                        plan-url canonical)))

(defun %audit-json (interaction action agent entity)
  (let ((r5 (%wf-r5-p))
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
    (setf (gethash "action" audit) action
          (gethash "recorded" audit) (%iso-now))
    (unless r5
      (setf (gethash "outcome" audit) "0"))
    (setf (gethash "agent" audit) (vector (%audit-agent agent))
          (gethash "source" audit) (%obj "observer" (%obj "display" agent))
          (gethash "entity" audit) entity)
    audit))

(defun %wf-audit-json (rtype rid rversion plan-url action-id
                       trigger-kind written drift)
  (let ((interaction (if (member trigger-kind '("data-added" "timer")
                                 :test #'equal)
                         "create" "update"))
        (handler (let ((trigger (%wf-find-trigger rtype plan-url action-id
                                                  trigger-kind)))
                   (and trigger (wf-trigger-handler trigger)))))
    (%audit-json
     interaction "E" +workflow-agent+
     ;; WRITTEN: every resource the action wrote (none for an empty
     ;; cql-produce fan-out)
     (concatenate 'vector
                  (vector (%obj "what"
                                (%obj "identifier"
                                      (%obj "system" "http://fhirabend/PlanDefinition"
                                            "value" plan-url)
                                      "display" (if (eq action-id :null)
                                                    plan-url
                                                    action-id)))
                          (%obj "what"
                                (%obj "reference" (format nil "~a/~a" rtype rid)
                                      "display"
                                      (format nil "version ~d~@[ (stored ~d)~], ~a"
                                              rversion drift trigger-kind))))
                  (map 'vector
                       (lambda (reference)
                         (%obj "what"
                               (%obj "reference" reference
                                     "display"
                                     "written by the action")))
                       written)
                  (when handler
                    (vector
                     (%obj "what"
                           (%obj "identifier"
                                 (%obj "system" "http://fhirabend/handler"
                                       "value" (%get handler "uri"))
                                 "display" (or (%get handler "digest")
                                               "no digest registered")))))))))

(defun %wf-cascade-audit-json (plan justification cycle)
  (let ((r5 (%wf-r5-p))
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
                                  "code" "create")))
              (gethash "outcome" audit)
              (%obj "code" (%obj "system" "http://terminology.hl7.org/CodeSystem/audit-event-outcome"
                                 "code" "0")
                    "detail" (vector (%obj "text" justification))))
        (setf (gethash "type" audit)
              (%obj "system" "http://terminology.hl7.org/CodeSystem/audit-event-type"
                    "code" "rest")
              (gethash "subtype" audit)
              (vector (%obj "system" "http://hl7.org/fhir/restful-interaction"
                            "code" "create"))
              (gethash "outcome" audit) "0"
              (gethash "outcomeDesc" audit) justification))
    (setf (gethash "action" audit) "C"
          (gethash "recorded" audit) (%iso-now)
          (gethash "agent" audit) (vector (%audit-agent +workflow-agent+))
          (gethash "source" audit)
          (%obj "observer" (%obj "display" +workflow-agent+))
          (gethash "entity" audit)
          (vector (%obj "what"
                        (%obj "identifier"
                              (%obj "system" "http://fhirabend/PlanDefinition"
                                    "value" plan)
                              "display" cycle))))
    audit))

(defun %wf-write-cascade-audit (cycle plans)
  (postmodern:with-connection *db-spec*
    (dolist (plan plans)
      (%write-recorded "AuditEvent"
                       (%wf-cascade-audit-json (car plan) (cdr plan)
                                               cycle)))))

(defun %wf-write-audits (entries)
  (let ((table (gethash "AuditEvent" *resource-types*)))
    (when table
      (let ((params '()) (tuples '()) (n 0))
        (dolist (entry entries)
          (destructuring-bind ((id rtype rid rversion plan-url action-id
                                trigger-kind prev-j depth occurred key)
                               written drift)
              entry
            (declare (ignore id prev-j depth occurred key))
            (push (%v4-uuid) params)
            (push (%json-string
                   (%wf-audit-json rtype rid rversion plan-url
                                   action-id trigger-kind written drift))
                  params)
            (push (format nil "($~d, $~d::jsonb)" (incf n) (incf n))
                  tuples)))
        (%dynamic-query
         (format nil "INSERT INTO ~a (id, j) VALUES ~{~a~^, ~}"
                 (%qtable table) (nreverse tuples))
         (nreverse params))))))
