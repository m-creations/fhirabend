;;; SPDX-FileCopyrightText: © 2024 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:fhirabend)

(defparameter +sdc-ext+ "http://hl7.org/fhir/uv/sdc/StructureDefinition/")

(defun %emit-json (value stream)
  (etypecase value
    (hash-table
     (write-char #\{ stream)
     (let ((first t))
       (maphash (lambda (key child)
                  (if first (setf first nil) (write-char #\, stream))
                  ;; ~a, not ~s: %JSON-ESCAPE has already escaped the text
                  (format stream "\"~a\":" (%json-escape key))
                  (%emit-json child stream))
                value))
     (write-char #\} stream))
    ((and vector (not string))
     (write-char #\[ stream)
     (loop for child across value
           for i from 0
           do (when (plusp i) (write-char #\, stream))
              (%emit-json child stream))
     (write-char #\] stream))
    (string (format stream "\"~a\"" (%json-escape value)))
    (integer (format stream "~d" value))
    (double-float (format stream "~f" value))
    ((eql t) (write-string "true" stream))
    (null (write-string "false" stream))
    ((eql :null) (write-string "null" stream))))

(defun %json-string (value)
  (with-output-to-string (s) (%emit-json value s)))

(defun %obj (&rest pairs)
  (let ((table (make-hash-table :test #'equal)))
    (loop for (key value) on pairs by #'cddr
          do (when value (setf (gethash key table) value)))
    table))

(defun %resource-response (resource &optional (status 200))
  (list :status status :reason (if (= status 201) "Created" "OK")
        :headers *fhir-content-type*
        :body (%json-string resource)))

(defun %node-p (x)
  (or (jaysimd:json-node-p x) (jaysimd:lisp-node-p x)))

(defun %node-value (node)
  (case (jaysimd:json-type node)
    ((:object :array) node)
    (:null :null)
    (:boolean (and (jaysimd:json-value node) t))
    (t (jaysimd:json-value node))))

(defun %get (object &rest keys)
  (loop for key in keys
        do (setf object
                 (cond ((hash-table-p object) (gethash key object))
                       ((and (%node-p object)
                             (eq (jaysimd:json-type object) :object))
                        (let ((node (jaysimd:json-get object key)))
                          (and node (%node-value node))))
                       (t nil))))
  object)

(defun %elements (value)
  (cond ((and (vectorp value) (not (stringp value)))
         (coerce value 'list))
        ((and (%node-p value) (eq (jaysimd:json-type value) :array))
         (let ((out '()))
           (jaysimd:map-json-array
            (lambda (node) (push (%node-value node) out))
            value)
           (nreverse out)))))

(defun %ext (element url-suffix)
  (let ((url (concatenate 'string +sdc-ext+ url-suffix)))
    (find url (or (%get element "extension") #())
          :key (lambda (e) (%get e "url")) :test #'equal)))

(defun %parse-parameters (body)
  (let ((doc (%request-value body))
        (table (make-hash-table :test #'equal)))
    (unless (equal "Parameters" (%get doc "resourceType"))
      (fhir-error 400 "expected a Parameters resource"))
    (loop for param across (or (%get doc "parameter") #())
          for name = (%get param "name")
          do (when name (setf (gethash name table) param)))
    table))

(defun %param-reference (param)
  (or (%get param "valueReference" "reference")
      (%get param "valueString")))

(defun %stored-resource (rtype id)
  (let ((response (%rest-read rtype id)))
    (jaysimd:parse (getf response :body))))

(defun %questionnaire-for-populate (id params)
  (cond
    (id (%stored-resource "Questionnaire" id))
    ((gethash "questionnaire" params)
     (let ((param (gethash "questionnaire" params)))
       (cond
         ((%get param "resource") (%get param "resource"))
         (t (multiple-value-bind (url version)
                (%parse-canonical
                 (or (%param-reference param)
                     (%get param "valueCanonical")
                     (fhir-error 400 "questionnaire parameter ~
                                      carries no canonical")))
              (postmodern:with-connection *db-spec*
                (jaysimd:parse
                 (%resolve-canonical "Questionnaire" url
                                     :version version))))))))
    (t (fhir-error 400 "no questionnaire: use the instance ~
                        endpoint or a questionnaire parameter"))))

(defun %launch-context (params)
  (let ((context (make-hash-table :test #'equal)))
    (dolist (name '("subject" "patient" "user" "encounter"))
      (let ((ref (and (gethash name params)
                      (%param-reference (gethash name params)))))
        (when ref (setf (gethash name context) ref))))
    ;; subject doubles as patient context when it is one
    (let ((subject (gethash "subject" context)))
      (when (and subject (not (gethash "patient" context))
                 (eql 0 (search "Patient/" subject)))
        (setf (gethash "patient" context) subject)))
    (unless (gethash "patient" context)
      (let ((claim (%jwt-launch-patient *request-token*)))
        (when claim
          (setf (gethash "patient" context)
                (format nil "Patient/~a" claim)))))
    context))

(defun %substitute-context (expression context)
  (let ((out (make-string-output-stream))
        (i 0) (n (length expression)))
    (loop while (< i n)
          do (let ((open (search "{{" expression :start2 i)))
               (cond
                 ((null open)
                  (write-string expression out :start i)
                  (setf i n))
                 (t
                  (write-string expression out :start i :end open)
                  (let ((close (search "}}" expression :start2 open)))
                    (unless close
                      (return-from %substitute-context nil))
                    (let* ((var (string-trim
                                 " %" (subseq expression (+ open 2)
                                              close)))
                           (dot (position #\. var))
                           (name (subseq var 0 dot))
                           (ref (gethash name context)))
                      (unless ref
                        (return-from %substitute-context nil))
                      (write-string
                       (if (and dot (equal "id" (subseq var (1+ dot))))
                           (let ((slash (position #\/ ref)))
                             (if slash (subseq ref (1+ slash)) ref))
                           ref)
                       out))
                    (setf i (+ close 2)))))))
    (get-output-stream-string out)))

(defun %first-search-hit (rtype query)
  (let* ((response (%rest-search rtype query))
         (bundle (jaysimd:parse (getf response :body)))
         (entries (or (%get bundle "entry") #())))
    (when (plusp (length entries))
      (%get (aref entries 0) "resource"))))

(defun %element-at-path (resource path)
  (let ((segments (%split-string path #\.)))
    (when (equal (first segments) (%get resource "resourceType"))
      (pop segments))
    (loop with node = resource
          for segment in segments
          do (setf node (%get node segment))
             (when (and (vectorp node) (not (stringp node)))
               (setf node (when (plusp (length node))
                            (aref node 0))))
          finally (return node))))

(defparameter *value-x-suffixes*
  '("Quantity" "CodeableConcept" "String" "Boolean" "Integer"
    "Decimal" "Range" "Ratio" "SampledData" "Time" "DateTime"
    "Period" "Coding" "Date"))

(defun %value-x (element)
  (loop for suffix in *value-x-suffixes*
        for value = (%get element (format nil "value~a" suffix))
        when value return (values value suffix)))

(defun %answer-for (item value suffix)
  (let ((type (%get item "type")))
    (cond
      ((equal suffix "CodeableConcept")
       (let ((coding (%get value "coding")))
         (when (and coding (plusp (length coding)))
           (%obj "valueCoding" (aref coding 0)))))
      ((equal suffix "Coding") (%obj "valueCoding" value))
      ((equal suffix "Quantity")
       (if (member type '("decimal" "integer") :test #'equal)
           (%obj (format nil "value~:(~a~)" type)
                 (%get value "value"))
           (%obj "valueQuantity" value)))
      ((member suffix '("String" "Boolean" "Integer" "Decimal"
                        "Date" "DateTime" "Time")
               :test #'equal)
       (%obj (format nil "value~a" suffix) value))
      (t nil))))

(defun %scalar-answer (item value)
  (let ((type (%get item "type")))
    (cond
      ((null value) nil)
      ((hash-table-p value)
       (cond ((%get value "coding")     ; CodeableConcept
              (let ((coding (%get value "coding")))
                (when (plusp (length coding))
                  (%obj "valueCoding" (aref coding 0)))))
             ((%get value "system")     ; Coding or Quantity
              (if (%get value "code")
                  (%obj (if (%get value "value")
                            "valueQuantity" "valueCoding")
                        value)
                  nil))
             ((%get value "reference") (%obj "valueReference" value))
             (t nil)))
      ((eq value t) (%obj "valueBoolean" t))
      ((integerp value)
       (%obj (if (equal type "decimal") "valueDecimal" "valueInteger")
             value))
      ((floatp value) (%obj "valueDecimal" value))
      ((stringp value)
       (%obj (cond ((equal type "date") "valueDate")
                   ((equal type "dateTime") "valueDateTime")
                   ((equal type "boolean") "valueString")
                   (t "valueString"))
             value))
      (t nil))))

(defun %observation-period-clause (questionnaire item)
  (let* ((ext (or (%ext item "sdc-questionnaire-observationLinkPeriod")
                  (%ext questionnaire
                        "sdc-questionnaire-observationLinkPeriod")))
         (duration (and ext (%get ext "valueDuration"))))
    (when duration
      (let* ((value (%get duration "value"))
             (code (%get duration "code"))
             (days (and (numberp value)
                        (* value
                           (cond ((equal code "a") 365)
                                 ((equal code "mo") 30)
                                 ((equal code "wk") 7)
                                 ((equal code "d") 1)
                                 (t 365)))))
             (cutoff (- (get-universal-time)
                        (round (* 86400 (or days 365))))))
        (multiple-value-bind (s m h day month year)
            (decode-universal-time cutoff 0)
          (declare (ignore s m h))
          (format nil "date=ge~4,'0d-~2,'0d-~2,'0d"
                  year month day))))))

(defun %fhirpath-env (context)
  (let ((env (make-hash-table :test #'equal)))
    (loop for name in '("patient" "user" "encounter")
          for ref = (gethash name context)
          do (setf (gethash name env)
                   (let ((slash (and ref (position #\/ ref))))
                     (if slash
                         (handler-case
                             (list (%stored-resource
                                    (subseq ref 0 slash)
                                    (subseq ref (1+ slash))))
                           (error () '()))
                         '()))))
    env))

(defun %internal-resolve (reference)
  (let ((slash (position #\/ reference)))
    (if (and slash (not (search "://" reference)))
        (handler-case
            (list (%stored-resource (subseq reference 0 slash)
                                    (subseq reference (1+ slash))))
          (error () '()))
        '())))

(defvar *fhirpath-ast-lock*
  (sb-thread:make-mutex :name "fhirpath-ast-cache"))

(defvar *fhirpath-ast-cache* (make-hash-table :test #'equal))

(defun %fhirpath-ast (expression)
  (sb-thread:with-mutex (*fhirpath-ast-lock*)
    (or (gethash expression *fhirpath-ast-cache*)
        (setf (gethash expression *fhirpath-ast-cache*)
              (fhirpath:parse expression)))))

(defun %fhirpath-now ()
  (multiple-value-bind (second minute hour day month year)
      (decode-universal-time (get-universal-time) 0)
    (fhirpath::parse-temporal
     (format nil "~4,'0d-~2,'0d-~2,'0dT~2,'0d:~2,'0d:~2,'0dZ"
             year month day hour minute second))))

(defun %fhirpath-collection (expression env)
  (handler-case
      (let ((fhirpath:*resolver* #'%internal-resolve))
        (fhirpath:evaluate (%fhirpath-ast expression)
                           (fhirpath:make-environment
                            :resource nil
                            :now (%fhirpath-now)
                            :vars env)))
    (error () '())))

(defun %fp-value->json (item)
  (cond ((fhirpath:fp-decimal-p item)
         (float (fhirpath:fp-decimal-value item) 1d0))
        ((fhirpath:temporal-p item) (fhirpath:temporal-text item))
        ((fhirpath:quantity-p item)
         (%obj "value" (%fp-value->json (fhirpath:quantity-value item))
               "unit" (fhirpath:quantity-unit item)))
        (t item)))

(defun %fhirpath-answer (item expression env)
  (let ((result (%fhirpath-collection expression env)))
    (when result
      (%scalar-answer item (%fp-value->json (first result))))))

(defun %populate-answer (questionnaire item context env)
  (let* ((enable (%ext item "sdc-questionnaire-enableWhenExpression"))
         (enable-expr (and enable (%get enable "valueExpression")))
         (init (or (%ext item "sdc-questionnaire-initialExpression")
                   (%ext item
                         "sdc-questionnaire-calculatedExpression")))
         (expr (and init (%get init "valueExpression"))))
    (when (and enable-expr
               (equal "text/fhirpath" (%get enable-expr "language"))
               ;; enabled unless decidably false: BOOLEAN-VALUE answers
               ;; :EMPTY for an empty (or failed) collection
               (null (handler-case
                         (fhirpath:boolean-value
                          (%fhirpath-collection
                           (%get enable-expr "expression") env))
                       (error () :empty))))
      (return-from %populate-answer nil))
    (cond
      ((and expr (equal "text/fhirpath" (%get expr "language")))
       (%fhirpath-answer item (%get expr "expression") env))
      ((and expr (equal "application/x-fhir-query"
                        (%get expr "language")))
       (let ((query (%substitute-context (%get expr "expression")
                                         context)))
         (when query
           (let* ((qmark (position #\? query))
                  (rtype (subseq query 0 qmark))
                  (hit (and (gethash rtype *resource-types*)
                            (%first-search-hit
                             rtype (if qmark
                                       (subseq query (1+ qmark))
                                       "")))))
             (when hit
               (let ((definition (%get item "definition")))
                 (if definition
                     (%scalar-answer
                      item (%element-at-path
                            hit (subseq definition
                                        (1+ (or (position #\# definition)
                                                -1)))))
                     (multiple-value-bind (value suffix)
                         (%value-x hit)
                       (when value
                         (%answer-for item value suffix))))))))))
      (expr nil)                        ; other languages: unpopulated
      ((and (%get item "code") (gethash "patient" context))
       (let* ((coding (aref (%get item "code") 0))
              (period (%observation-period-clause questionnaire item))
              (query (format nil "patient=~a&code=~a|~a~@[&~a~]~
                                  &_sort=-date&_count=1"
                             (gethash "patient" context)
                             (or (%get coding "system") "")
                             (%get coding "code")
                             period))
              (hit (%first-search-hit "Observation" query)))
         (when hit
           (multiple-value-bind (value suffix) (%value-x hit)
             (when value (%answer-for item value suffix)))))))))

(defun %populate-items (questionnaire items context env)
  (coerce
   (loop for item across items
         for children = (%get item "item")
         for answer = (unless children
                        (%populate-answer questionnaire item
                                          context env))
         collect (%obj "linkId" (%get item "linkId")
                       "text" (%get item "text")
                       "item" (when children
                                (%populate-items questionnaire
                                                 children context
                                                 env))
                       "answer" (when answer (vector answer))))
   'simple-vector))

(defun %sdc-populate (body &key id)
  (%rbac-require (%rbac-plan "Questionnaire") :read "Questionnaire")
  (let* ((params (%parse-parameters body))
         (questionnaire (%questionnaire-for-populate id params))
         (context (%launch-context params))
         (subject (or (gethash "subject" context)
                      (gethash "patient" context)
                      (fhir-error 400 "no subject: pass a subject ~
                                       parameter or launch with a ~
                                       patient context"))))
    (when (%ext questionnaire "sdc-questionnaire-sourceStructureMap")
      (fhir-error 501 "StructureMap-based population is not ~
                       implemented"))
    (let* ((env (%fhirpath-env context))
           (response
            (%obj "resourceType" "QuestionnaireResponse"
                  "questionnaire"
                  (let ((url (%get questionnaire "url")))
                    (when url
                      (format nil "~a~@[|~a~]" url
                              (%get questionnaire "version"))))
                  "status" "in-progress"
                  "subject" (%obj "reference" subject)
                  "authored" (%iso-now)
                  "item" (%populate-items
                          questionnaire
                          (or (%get questionnaire "item") #())
                          context env))))
      (%resource-response
       (%obj "resourceType" "Parameters"
             "parameter" (vector (%obj "name" "response"
                                       "resource" response)))))))

(defun %questionnaire-items-by-link-id (questionnaire)
  (let ((table (make-hash-table :test #'equal)))
    (labels ((walk (items)
               (loop for item across (or items #())
                     do (setf (gethash (%get item "linkId") table)
                              item)
                        (walk (%get item "item")))))
      (walk (%get questionnaire "item")))
    table))

(defun %answer-value (answer)
  (loop for suffix in '("Coding" "Quantity" "String" "Boolean"
                        "Integer" "Decimal" "Date" "DateTime"
                        "Time" "Reference")
        for value = (%get answer (format nil "value~a" suffix))
        when value return (values value suffix)))

(defun %observation-value-pair (answer)
  (multiple-value-bind (value suffix) (%answer-value answer)
    (when value
      (cond
        ((equal suffix "Coding")
         (cons "valueCodeableConcept" (%obj "coding" (vector value))))
        ((equal suffix "Reference") nil) ; no Observation.valueReference
        (t (cons (format nil "value~a" suffix) value))))))

(defun %observation-extract-p (questionnaire q-item)
  (let ((ext (or (%ext q-item "sdc-questionnaire-observationExtract")
                 (%ext questionnaire
                       "sdc-questionnaire-observationExtract"))))
    (and ext (eq t (%get ext "valueBoolean")))))

(defun %extract-observation (response q-item answer)
  (let ((pair (%observation-value-pair answer)))
    (when pair
      (%obj "resourceType" "Observation"
            "status" "final"
            "code" (%obj "coding" (%get q-item "code"))
            "subject" (%get response "subject")
            "effectiveDateTime" (or (%get response "authored")
                                    (%iso-now))
            (car pair) (cdr pair)
            "derivedFrom"
            (let ((rid (%get response "id")))
              (when rid
                (vector (%obj "reference"
                              (format nil "QuestionnaireResponse/~a"
                                      rid)))))))))

(defun %definition-target (definition)
  (let* ((hash (position #\# definition))
         (path (if hash (subseq definition (1+ hash)) definition))
         (dot (position #\. path))
         (rtype (if dot (subseq path 0 dot) path)))
    (unless (and dot (gethash rtype *resource-types*))
      (fhir-error 400 "item definition path ~a does not resolve ~
                       against a known resource type" path))
    (values rtype (subseq path (1+ dot)))))

(defun %definition-value (answer)
  (multiple-value-bind (value suffix) (%answer-value answer)
    (cond ((null value) nil)
          ((equal suffix "Coding") (%obj "coding" (vector value)))
          (t value))))

(defun %set-path (resource dotted-path value)
  (let ((segments (%split-string dotted-path #\.)))
    (loop with node = resource
          for (segment . rest) on segments
          do (if rest
                 (setf node
                       (or (gethash segment node)
                           (setf (gethash segment node)
                                 (make-hash-table :test #'equal))))
                 (setf (gethash segment node) value)))))

(defun %sdc-extract (body &key id)
  (%rbac-require (%rbac-plan "QuestionnaireResponse") :read
                 "QuestionnaireResponse")
  (let* ((response
           (if id
               (%stored-resource "QuestionnaireResponse" id)
               (let ((param (gethash "questionnaire-response"
                                     (%parse-parameters body))))
                 (or (and param (%get param "resource"))
                     (fhir-error 400 "no questionnaire-response ~
                                      parameter")))))
         (canonical (or (%get response "questionnaire")
                        (fhir-error 400 "the QuestionnaireResponse ~
                                         names no questionnaire")))
         (questionnaire
           (multiple-value-bind (url version)
               (%parse-canonical canonical)
             (postmodern:with-connection *db-spec*
               (jaysimd:parse
                (%resolve-canonical "Questionnaire" url
                                    :version version)))))
         (q-items (%questionnaire-items-by-link-id questionnaire))
         (entries '())
         (definition-resources (make-hash-table :test #'equal)))
    (when (%ext questionnaire "sdc-questionnaire-targetStructureMap")
      (fhir-error 501 "StructureMap-based extraction is not ~
                       implemented"))
    (labels ((walk (items group-key)
               (loop for r-item across (or items #())
                     for q-item = (gethash (%get r-item "linkId")
                                           q-items)
                     do (let ((answers (or (%get r-item "answer") #()))
                              (children (%get r-item "item")))
                          (cond
                            (children
                             (walk children
                                   (or (%get r-item "linkId")
                                       group-key)))
                            ((zerop (length answers)))
                            ((null q-item))
                            ((and (%observation-extract-p questionnaire
                                                          q-item)
                                  (%get q-item "code"))
                             (loop for answer across answers
                                   for obs = (%extract-observation
                                              response q-item answer)
                                   when obs
                                     do (push obs entries)))
                            ((%get q-item "definition")
                             (multiple-value-bind (rtype path)
                                 (%definition-target
                                  (%get q-item "definition"))
                               (let* ((key (cons group-key rtype))
                                      (resource
                                        (or (gethash key
                                                     definition-resources)
                                            (setf (gethash key
                                                           definition-resources)
                                                  (%obj "resourceType"
                                                        rtype))))
                                      (value (%definition-value
                                              (aref answers 0))))
                                 (when value
                                   (%set-path resource path
                                              value))))))))))
      (walk (%get response "item") nil))
    (loop for resource being the hash-values of definition-resources
          do (push resource entries))
    (%resource-response
     (%obj "resourceType" "Bundle"
           "type" "transaction"
           "entry" (coerce
                    (loop for resource in (nreverse entries)
                          collect (%obj
                                   "resource" resource
                                   "request"
                                   (%obj "method" "POST"
                                         "url" (%get resource
                                                     "resourceType"))))
                    'simple-vector)))))
