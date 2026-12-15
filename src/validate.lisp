;;; SPDX-FileCopyrightText: © 2024 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:fhirabend)

(defvar *validate-writes* nil)

(defun %operation-outcome (violations &key (code "invariant"))
  (%obj "resourceType" "OperationOutcome"
        "issue"
        (if violations
            (coerce
             (loop for (key severity human path) in violations
                   collect (%obj "severity" (if (equal severity
                                                       "warning")
                                                "warning" "error")
                                 "code" code
                                 "diagnostics"
                                 (if key
                                     (format nil "~a: ~a" key human)
                                     human)
                                 "expression" (and path (vector path))))
             'simple-vector)
            (vector (%obj "severity" "information"
                          "code" "informational"
                          "diagnostics" "validation passed")))))

(defvar *resolve-stored-references* t)

(defun %rest-validate (rtype id body)
  (%rbac-require (%rbac-plan rtype) :read rtype)
  (unless (gethash rtype *resource-types*)
    (fhir-error 404 "unknown resource type ~a" rtype))
  (let* ((resource (if id
                       (%stored-resource rtype id)
                       (%request-value body)))
         (declared (%get resource "resourceType")))
    (unless (equal declared rtype)
      (fhir-error 400 "resource is a ~a, endpoint expects ~a"
                  declared rtype))
    (let ((*resolve-stored-references* nil))
      (%resource-response
       (%operation-outcome (%resource-violations rtype resource))))))

(defvar *check-search-fidelity* nil)

(defun search-fidelity-report ()
  (let ((checked 0) (unparsable 0) (missing 0))
    (dolist (dir (%tenant-package-dirs (tenant-directory *tenant*)))
      (let ((content (%package-content-dir dir)))
        (when content
          (dolist (file (directory
                         (merge-pathnames "SearchParameter-*.json"
                                          content)))
            (let* ((sp (ignore-errors (%read-json-file file)))
                   (expression (and sp (%get sp "expression")))
                   (code (and sp (%get sp "code"))))
              (when (and expression code)
                (incf checked)
                (handler-case (fhirpath:parse expression)
                  (fhirpath:fp-error (c)
                    (incf unparsable)
                    (format t "~&[fidelity] ~a: unparsable ~
                               expression: ~a~%"
                            (%get sp "id") c)))
                (loop for base across (or (%get sp "base") #())
                      unless (gethash (cons base code)
                                      *search-param-registry*)
                        do (incf missing)
                           (format t "~&[fidelity] ~a: (~a, ~a) not ~
                                      in the compiled registry~%"
                                   (%get sp "id") base code))))))))
    (format t "~&[fidelity] ~d expressions checked, ~d unparsable, ~
               ~d registry gaps~%"
            checked unparsable missing)
    (values checked unparsable missing)))

(defun %resource-violations (rtype resource)
  (%schematicl-violations rtype resource))

(defun %fail-fast-p ()
  (let ((tenant (%effective-tenant)))
    (and tenant (eq :fail-fast (tenant-validation-mode tenant)))))

(defun %entry-expression (entry-index path)
  (if entry-index
      (let ((prefix (format nil "Bundle.entry[~d].resource" entry-index))
            (dot (position #\. path)))
        (if dot
            (concatenate 'string prefix (subseq path dot))
            prefix))
      path))

(defun %reject (errors &optional entry-index)
  (let ((issues (loop for (key severity human path) in errors
                      collect (list key severity human
                                    (%entry-expression entry-index
                                                       path)))))
    (error 'fhir-error
           :status 422
           :issues issues
           :format-control "~d validation error~:p: ~{~a~^, ~}"
           :format-arguments
           (list (length issues)
                 (loop for (key nil nil path) in issues
                       collect (format nil "~a (~a)" key path))))))

(defvar *gate-stats* (vector 0 0 0 0 0 0 0 0))

(defun %gate-schematicl (rtype resource &optional entry-index)
  ;; tier and outcome are decided here; the metric is recorded on
  ;; each of the four ways out
  (let ((gate-start (get-internal-real-time))
        (tenant (let ((tenant (%effective-tenant)))
                  (if tenant (tenant-name tenant) "-"))))
    (multiple-value-bind (conformant decided) (%conformant-p resource rtype)
      (cond ((not decided) (incf (svref *gate-stats* 2)))
            (conformant (incf (svref *gate-stats* 0)))
            (t (incf (svref *gate-stats* 1))))
      (let ((tier (if decided "compiled" "interpreted")))
        (when (and decided conformant)
          (%validation-observed tenant tier "accepted" gate-start)
          (return-from %gate-schematicl))
        (let* ((start (get-internal-real-time))
               (errors (remove "warning"
                               (%schematicl-violations rtype resource)
                               :key #'second :test #'equal)))
          (incf (svref *gate-stats* 3) (- (get-internal-real-time) start))
          (cond
            (errors
             ;; fail-fast changes only how much of the result is disclosed
             (%validation-observed tenant tier "rejected" gate-start)
             (%reject (if (%fail-fast-p) (list (first errors)) errors)
                      entry-index))
            ((and decided (not conformant))
             (%validation-observed tenant tier "rejected" gate-start)
             (format *error-output*
                     "~&[validate] ~a: compiled validator rejected a ~a the ~
                      interpreted validator finds clean — tier disagreement, ~
                      rejecting~%"
                     (tenant-name *tenant*) rtype)
             (fhir-error 422 "~a failed conformance validation" rtype))
            (t (%validation-observed tenant tier "accepted" gate-start))))))))

(defun %maybe-validate-parsed (rtype resource &optional entry-index)
  (when *validate-writes*
    (%gate-schematicl rtype resource entry-index)))

(defun %maybe-validate-write (rtype body)
  (when *validate-writes*
    (%maybe-validate-parsed rtype
                            (jaysimd:document-root
                             (%request-document body)))))

(defvar *canonical-cache* (make-hash-table :test #'equal))
(defvar *canonical-lock* (sb-thread:make-mutex :name "fhirabend-canonicals"))

(defun %canonical-index ()
  (let ((dir (tenant-directory *tenant*)))
    (sb-thread:with-mutex (*canonical-lock*)
      (or (gethash dir *canonical-cache*)
          (setf (gethash dir *canonical-cache*)
                (let ((index (make-hash-table :test #'equal)))
                  (dolist (pkg (%tenant-package-dirs dir))
                    (let ((content (%package-content-dir pkg)))
                      (when content
                        (dolist (file (directory
                                       (merge-pathnames
                                        "StructureDefinition-*.json"
                                        content)))
                          (handler-case
                              (let ((url (%get (%read-json-file file)
                                               "url")))
                                (when (and url
                                           (not (gethash url index)))
                                  (setf (gethash url index) file)))
                            (error () nil))))))
                  index))))))

(defvar *binding-caches* (make-hash-table :test #'eq :synchronized t
                                          :weakness :key))
(defvar *binding-lock* (sb-thread:make-mutex :name "fhirabend-bindings"))

(defun %invalidate-binding-cache (url)
  (declare (ignore url))
  (let ((index (ignore-errors (%current-term-index))))
    (when index
      (sb-thread:with-mutex (*binding-lock*)
        (remhash index *binding-caches*)))))

(defstruct (%vs-entry (:constructor %make-vs-entry))
  bits
  literals
  unresolved ; what the expansion could not close over, see %VS-VERDICT
  systems)   ; the uris this resolution drew on

(defun %vs-resolution (index vs-url)
  (let ((per-index
          (sb-thread:with-mutex (*binding-lock*)
            (or (gethash index *binding-caches*)
                (setf (gethash index *binding-caches*)
                      (make-hash-table :test #'equal))))))
    (or (sb-thread:with-mutex (*binding-lock*)
          (gethash vs-url per-index))
        (let ((entry
                (handler-case
                    ;; the collector is carried only for its USED list: the systems
                    ;; this resolution depends on
                    (let ((ev (make-expand-versions)))
                      (multiple-value-bind (bits literals unresolved)
                          (%valueset-bitset index vs-url :ev ev)
                        (%make-vs-entry
                         :bits bits
                         :literals (coerce literals 'list)
                         :unresolved unresolved
                         :systems (%expansion-systems ev literals
                                                      unresolved))))
                  (error () :unresolvable))))
          (sb-thread:with-mutex (*binding-lock*)
            (or (gethash vs-url per-index)
                (setf (gethash vs-url per-index) entry)))))))

(defun %carry-vs-entry (entry capacity)
  (let ((bits (%vs-entry-bits entry)))
    (if (>= (length bits) capacity)
        entry
        (%make-vs-entry
         :bits (replace (make-array capacity :element-type 'bit
                                             :initial-element 0)
                        bits)
         :literals (%vs-entry-literals entry)
         :unresolved (%vs-entry-unresolved entry)
         :systems (%vs-entry-systems entry)))))

(defun %swap-term-index/carry (old-index new-index uris)
  (let ((kept 0) (dropped 0)
        (capacity (term-index-capacity new-index)))
    (sb-thread:with-mutex (*binding-lock*)
      (let ((old (gethash old-index *binding-caches*)))
        (when old
          (let ((new (or (gethash new-index *binding-caches*)
                         (setf (gethash new-index *binding-caches*)
                               (make-hash-table :test #'equal)))))
            (maphash
             (lambda (url entry)
               (if (and (%vs-entry-p entry)
                        (notany (lambda (uri)
                                  (member uri (%vs-entry-systems entry)
                                          :test #'equal))
                                uris))
                   (progn
                     (setf (gethash url new)
                           (%carry-vs-entry entry capacity))
                     (incf kept))
                   (incf dropped)))
             old))))
      (%swap-term-index new-index))
    (values kept dropped)))

(defun %vs-membership (vs-url system code)
  (let ((index (ignore-errors (%current-term-index))))
    (unless index
      (return-from %vs-membership (values nil nil)))
    (let ((entry (%vs-resolution index vs-url)))
      (when (eq entry :unresolvable)
        (return-from %vs-membership (values nil nil)))
      (ecase (%vs-verdict index
                          (%vs-entry-bits entry)
                          (%vs-entry-literals entry)
                          (%vs-entry-unresolved entry)
                          system code
                          :candidate-systems (%vs-entry-systems entry))
        (:in (values t t))
        (:out (values nil t))
        (:undecidable (values nil nil))))))

(defparameter +base-sd-prefix+ "http://hl7.org/fhir/StructureDefinition/")

(defvar *reference-constraints* (make-hash-table :test #'eq :synchronized t))

(defun %constraint-table (rtype profile-urls)
  (let ((per-tenant (or (gethash *tenant* *reference-constraints*)
                        (setf (gethash *tenant* *reference-constraints*)
                              (make-hash-table :test #'equal
                                               :synchronized t))))
        (key (%validator-key rtype profile-urls)))
    (or (gethash key per-tenant)
        (setf (gethash key per-tenant)
              (make-hash-table :test #'equal :synchronized t)))))

(defun %target-alternative (url)
  (let ((tail (and (> (length url) (length +base-sd-prefix+))
                   (string= +base-sd-prefix+ url
                            :end2 (length +base-sd-prefix+))
                   (subseq url (length +base-sd-prefix+)))))
    (if (and tail (or (gethash tail *resource-types*)
                      (member tail '("Resource" "DomainResource")
                              :test #'equal)))
        (cons tail nil)
        (let ((profile (%schematicl-profile url)))
          (when profile (cons (fhirprofile:profile-base profile) url))))))

(defun %build-element-constraint (path profile-urls)
  (let ((sets '()))
    (flet ((add (urls)
             (let ((alternatives
                     (loop for url in urls
                           for alternative = (%target-alternative url)
                           unless alternative do (return nil)
                             collect alternative)))
               (when alternatives (push alternatives sets)))))
      (add (ignore-errors
            (fhirpath:element-target-profiles (%tenant-model) path)))
      (dolist (url profile-urls)
        (let ((profile (%schematicl-profile url)))
          (when profile
            (multiple-value-bind (urls source)
                (fhirprofile:element-target-profiles
                 path :profile profile :model (%tenant-model))
              ;; :MODEL restates the base set, which ADD already has
              (when (eq source :profile) (add urls)))))))
    (or sets :none)))

(defun %element-constraint (table path profile-urls)
  (multiple-value-bind (cached presentp) (gethash path table)
    (cond (presentp (unless (eq cached :none) cached))
          (t (let ((built (%build-element-constraint path profile-urls)))
               (setf (gethash path table) built)
               (unless (eq built :none) built))))))

(defun %reference-constraint-table (node)
  (when *validate-writes*
    (let ((rtype (%resource-type node)))
      (when rtype
        (let ((urls (%declared-profiles node)))
          (values (%constraint-table rtype urls) urls))))))

(defun %target-type-matches-p (expected actual)
  (or (equal expected actual)
      ;; Reference(Any) is spelled as a target of Resource
      (equal expected "Resource")
      (equal expected "DomainResource")))

(defun %check-reference-target (constraint path reference target-type)
  (let ((pending '()))
    (incf (svref *gate-stats* 6))
    (dolist (set constraint)
      (let ((matching (remove-if-not
                       (lambda (alternative)
                         (%target-type-matches-p (car alternative)
                                                 target-type))
                       set)))
        (cond ((null matching)
               (incf (svref *gate-stats* 7))
               (fhir-error 422 "~a: reference to ~a, but the element ~
                                may only point at ~{~a~^, ~}"
                           path reference
                           (remove-duplicates (mapcar #'car set)
                                              :test #'equal)))
              ((notany (lambda (alternative) (null (cdr alternative)))
                       matching)
               (push (mapcar #'cdr matching) pending)))))
    pending))

(defun %claim-satisfied-p (required declared)
  (some (lambda (url) (member url declared :test #'equal)) required))

(defun %check-stored-claims (rtype rows claims)
  (let ((profiles (make-hash-table :test #'equal)))
    (loop for (id json) in rows
          do (setf (gethash id profiles)
                   (unless (or (null json) (eq :null json))
                     (loop for url in (%elements
                                       (ignore-errors (jaysimd:parse json)))
                           when (stringp url) collect url))))
    (dolist (claim claims)
      (destructuring-bind (kind reference path required) claim
        (when (eq kind :stored)
          (multiple-value-bind (ctype id) (%local-reference-parts reference)
            (when (equal ctype rtype)
              ;; PostgreSQL answers id::text in lower case, so an uppercase-hex
              ;; reference would miss its own row here
              (unless (%claim-satisfied-p
                       required (gethash (string-downcase id) profiles))
                (incf (svref *gate-stats* 7))
                (fhir-error 422 "~a: ~a does not claim ~{~a~^ or ~}, ~
                                 which the element requires"
                            path reference required)))))))))

(defun %check-bundle-claims (claims planned)
  (when claims
   (let ((by-location (make-hash-table :test #'equal))
         ;; several references usually name the same entry, and reading
         ;; meta.profile off a planned entry goes through the overlay
         (declared (make-hash-table :test #'equal)))
    (dolist (plan planned)
      (setf (gethash (fifth plan) by-location) plan))
    (dolist (claim claims)
      (destructuring-bind (kind location path required) claim
        (when (eq kind :bundle)
          (let* ((plan (gethash location by-location))
                 (resource (fourth plan)))
            (when (and resource
                       (not (%claim-satisfied-p
                             required
                             (multiple-value-bind (cached presentp)
                                 (gethash location declared)
                               (if presentp
                                   cached
                                   (setf (gethash location declared)
                                         (%declared-profiles resource)))))))
              (%validate-entry-against-profile resource required
                                               path location)))))))))

(defun %validate-entry-against-profile (resource required path location
                                        &optional root)
  (let ((resolvable (remove-if-not #'%schematicl-profile required))
        (first-url nil)
        (first-errors nil))
    (unless resolvable
      (incf (svref *gate-stats* 7))
      (fhir-error 422 "~a: ~a claims none of ~{~a~^, ~}, and none of ~
                       those profiles is available on this endpoint"
                  path location required))
    (dolist (url resolvable)
      (let ((errors (remove-if-not
                     (lambda (issue)
                       (eq :error (fhirprofile:issue-severity issue)))
                     (fhirprofile:validate-resource
                      (if (jaysimd:json-node-p resource)
                          (jaysimd:json-value resource)
                          resource)
                      :model (%tenant-model)
                      :root (when root (lambda () (jaysimd:json-value root)))
                      :profile (%schematicl-profile url)))))
        (unless errors
          (return-from %validate-entry-against-profile))
        (unless first-errors
          (setf first-url url first-errors errors))))
    (incf (svref *gate-stats* 7))
    (fhir-error 422 "~a: ~a does not conform to ~a, which the ~
                     element requires (~a)"
                path location first-url
                (fhirprofile:issue-message (first first-errors)))))

(defun %contained-entry (node id)
  (let ((contained (and node (eq :object (jaysimd:json-type node))
                        (jaysimd:json-get node "contained"))))
    (when (and contained (eq :array (jaysimd:json-type contained)))
      (block found
        (jaysimd:map-json-array
         (lambda (entry)
           (when (equal id (%string-member entry "id"))
             (return-from found entry)))
         contained)
        nil))))

(defun %check-contained-target (node reference path constraint)
  (let* ((target (%contained-entry node (subseq reference 1)))
         (ctype (and target (%resource-type target))))
    (when ctype
      (dolist (required (%check-reference-target constraint path
                                                 reference ctype))
        (%validate-entry-against-profile target required path reference
                                         node)))))

(defun %bundle-scope-map ()
  (or (cdr *bundle-scope*)
      (setf (cdr *bundle-scope*)
            (let ((map (make-hash-table :test #'equal)))
              (jaysimd:map-json-array
               (lambda (entry)
                 (let ((url (%string-member entry "fullUrl"))
                       (resource (and (eq :object (jaysimd:json-type entry))
                                      (jaysimd:json-get entry "resource"))))
                   (when (and url resource)
                     (setf (gethash url map) resource)
                     ;; a RESTful fullUrl also answers to its relative Type/id form
                     (let* ((slash (position #\/ url :from-end t))
                            (previous (and slash
                                           (position #\/ url :from-end t
                                                             :end slash))))
                       (when previous
                         (setf (gethash (subseq url (1+ previous)) map)
                               resource))))))
               (car *bundle-scope*))
              map))))

(defun %resolve-reference-target (reference context)
  (declare (ignore context))
  (let ((sibling (and *bundle-scope* (gethash reference (%bundle-scope-map)))))
    (cond
      (sibling (values (jaysimd:json-value sibling) :resolved))
      (t
       (multiple-value-bind (rtype id) (%local-reference-parts reference)
         (cond
           ((and rtype (%uuid-string-p id))
            (unless *resolve-stored-references*
              (return-from %resolve-reference-target (values nil :unknown)))
            (let ((*rbac* nil))
              (handler-case (values (%stored-resource rtype id) :resolved)
                (fhir-error () (values nil :missing))
                (error () (values nil :unknown)))))
           ((and (>= (length reference) 4)
                 (string-equal "urn:" reference :end2 4))
            (values nil :missing))
           (t (values nil :unknown))))))))

(setf fhirprofile:*reference-resolver* #'%resolve-reference-target)

(defvar *validate-profiles* t)

(defun preseed-validation-caches ()
  (let ((start (get-internal-real-time)))
    (%tenant-model)
    (format t "~&[validate] ~a: model built in ~,1fs~%"
            (tenant-name *tenant*)
            (/ (- (get-internal-real-time) start)
               internal-time-units-per-second))
    (%queue-cached-validators)))

(defvar *tenant-models* (make-hash-table :test #'equal))
(defvar *tenant-model-lock*
  (sb-thread:make-mutex :name "fhirabend-tenant-model"))

(defun %tenant-model ()
  (let ((dir (tenant-directory *tenant*)))
    (sb-thread:with-mutex (*tenant-model-lock*)
      (or (gethash dir *tenant-models*)
          (setf (gethash dir *tenant-models*)
                (fhirpath:build-model
                 (loop for file being the hash-values of (%canonical-index)
                       for sd = (ignore-errors (%read-json-file file))
                       when sd collect sd)))))))

(defun %schematicl-membership (vs-url system code)
  (multiple-value-bind (member-p checked-p)
      (ignore-errors (%vs-membership vs-url system code))
    (cond ((not checked-p) :unknown)
          (member-p :in)
          (t :out))))

(setf fhirprofile:*membership-oracle* #'%schematicl-membership)

(setf fhirpath:*memberof* #'%schematicl-membership)

(setf fhirprofile:*contained-validator*
      (lambda (rtype)
        (and *tenant* (%ready-validator rtype))))

(defvar *schematicl-profiles* (make-hash-table :test #'eq :synchronized t))

(defvar *schematicl-validators* (make-hash-table :test #'eq :synchronized t))

(defun %validator-table (tenant)
  (or (gethash tenant *schematicl-validators*)
      (setf (gethash tenant *schematicl-validators*)
            (make-hash-table :test #'equal :synchronized t))))

(defun %validator-key (rtype profile-urls)
  (cond ((null profile-urls) rtype)
        ((null (rest profile-urls))
         (concatenate 'string rtype "|" (first profile-urls)))
        (t (format nil "~a|~{~a~^|~}" rtype profile-urls))))
(defvar *schematicl-lock*
  (sb-thread:make-mutex :name "fhirabend-schematicl"))

(defun %profile-table (tenant)
  (or (gethash tenant *schematicl-profiles*)
      (setf (gethash tenant *schematicl-profiles*)
            (make-hash-table :test #'equal :synchronized t))))

(defun %schematicl-profile (url)
  (let* ((table (%profile-table *tenant*))
         (cached (gethash url table)))
    (when cached
      (return-from %schematicl-profile (unless (eq cached :none) cached)))
    (let* ((file (gethash (first (%split-string url #\|))
                          (%canonical-index)))
           (profile (and file
                         (ignore-errors
                          (fhirprofile:load-profile (%read-json-file file)
                                                    (%tenant-model))))))
      (setf (gethash url table) (or profile :none))
      profile)))

(defvar *validator-compiles* (cons 0 0))

(defvar *compile-validators* :background)

(defun report-gate-stats (stream)
  (format stream
          "~&[gate] ~d compiled-accept, ~d compiled-reject, ~d ~
           interpreted (~d validator-not-built, ~d not-a-node), ~
           ~d reference-target check~:p (~d rejected), ~
           ~,1fs interpreting, ~d validator~:p built in ~,1fs~%"
          (svref *gate-stats* 0) (svref *gate-stats* 1)
          (svref *gate-stats* 2) (svref *gate-stats* 5)
          (svref *gate-stats* 4)
          (svref *gate-stats* 6) (svref *gate-stats* 7)
          (/ (svref *gate-stats* 3) internal-time-units-per-second)
          (car *validator-compiles*)
          (/ (cdr *validator-compiles*) internal-time-units-per-second))
  (finish-output stream))

(defvar *validator-invariants* t)

(defvar *validator-queue* '())
(defvar *validator-worker* nil)

(defun %compile-queued-validators ()
  (loop
    (let ((key (sb-thread:with-mutex (*schematicl-lock*)
                 (pop *validator-queue*))))
      (cond (key
             (destructuring-bind (tenant rtype profile-urls) key
               (with-tenant (tenant)
                 (ignore-errors
                  (%conformance-validator rtype profile-urls)))))
            ;; the worker leaves only after a round that wrote nothing
            ((zerop (%save-code-caches)) (return))))))

(defun %queue-validator (tenant rtype profile-urls
                         &optional (key (%validator-key rtype profile-urls))
                                   queuedp)
  (declare (ignorable rtype profile-urls))
  ;; the hot case, a pair already queued with the worker alive, must
  ;; not lock; the liveness check stays outside the mutex
  (when (and queuedp *validator-worker*
             (sb-thread:thread-alive-p *validator-worker*))
    (return-from %queue-validator))
  (sb-thread:with-mutex (*schematicl-lock*)
    (let ((table (%validator-table tenant)))
      (unless (gethash key table)
        (setf (gethash key table) :queued)
        (setf *validator-queue*
              (append *validator-queue*
                      (list (list tenant rtype profile-urls))))))
    ;; unconditionally: a worker that drained the queue and exited in
    ;; between would otherwise strand the entry
    (unless (and *validator-worker*
                 (sb-thread:thread-alive-p *validator-worker*))
      (setf *validator-worker*
            (sb-thread:make-thread #'%compile-queued-validators
                                   :name "fhirabend-validator-compiler")))))

(defun %ready-validator (rtype &optional profile-urls)
  (let* ((key (%validator-key rtype profile-urls))
         (cached (gethash key (%validator-table *tenant*))))
    (cond ((and cached (not (eq cached :queued)))
           (unless (eq cached :none) cached))
          ((eq *compile-validators* :eager)
           (%conformance-validator rtype profile-urls))
          ((eq *compile-validators* :background)
           (%queue-validator *tenant* rtype profile-urls key
                             (eq cached :queued))
           nil)
          (t nil))))

(defun %conformance-validator (rtype &optional profile-urls)
  (let ((key (%validator-key rtype profile-urls))
        (table (%validator-table *tenant*)))
    (let ((cached (gethash key table)))
      ;; :QUEUED is the pair's place in the compile queue, not a verdict
      (when (and cached (not (eq cached :queued)))
        (return-from %conformance-validator
          (unless (eq cached :none) cached))))
    (let* ((profiles (loop for url in profile-urls
                           collect (%schematicl-profile url)))
           (start (get-internal-real-time))
           (validator
             (when (every #'identity profiles)
               (handler-bind ((sb-ext:compiler-note #'muffle-warning)
                              (warning #'muffle-warning))
                 (ignore-errors
                  (fhirprofile:compile-conformance-validator
                   rtype :profiles profiles :model (%tenant-model)
                         :invariants *validator-invariants*
                         :cache (%tenant-code-cache)))))))
      (when validator
        (incf (car *validator-compiles*))
        (incf (cdr *validator-compiles*) (- (get-internal-real-time) start)))
      (setf (gethash key table) (or validator :none))
      validator)))

(defvar *code-caches* (make-hash-table :test #'equal :synchronized t))

(defun %code-cache-directory ()
  (merge-pathnames ".compiled/validators/" (tenant-directory *tenant*)))

(defun %tenant-code-cache ()
  (let ((dir (tenant-directory *tenant*)))
    (multiple-value-bind (cache foundp) (gethash dir *code-caches*)
      (if foundp
          cache
          (setf (gethash dir *code-caches*)
                (ignore-errors
                 (fhirprofile:open-code-cache (%code-cache-directory))))))))

(defun %tenant-validator-plan ()
  (append
   (mapcar #'list
           (sort (loop for type being the hash-keys of (tenant-types *tenant*)
                       collect type)
                 #'string<))
   (sort (loop for url being the hash-keys of (%canonical-index)
                 using (hash-value file)
               for sd = (ignore-errors (%read-json-file file))
               for type = (and sd (%get sd "type"))
               when (and (stringp type)
                         (equal (%get sd "kind") "resource")
                         (equal (%get sd "derivation") "constraint"))
                 collect (list type url))
         #'string< :key #'second)))

(defun compile-tenants ()
  (loop for (tenant) in (load-tenants)
        do (with-tenant (tenant)
             (let ((cache (or (%tenant-code-cache)
                              (error "tenant ~a: no code cache in ~a"
                                     (tenant-name tenant)
                                     (%code-cache-directory))))
                   (start (get-internal-real-time))
                   (built 0))
               (loop for (rtype . profile-urls) in (%tenant-validator-plan)
                     do (when (%conformance-validator rtype profile-urls)
                          (incf built)))
               (format t "~&[validate] ~a: ~d validators, ~d bodies ~
                          written, ~,1fs~%"
                       (tenant-name tenant) built
                       (fhirprofile:save-code-cache cache)
                       (/ (- (get-internal-real-time) start)
                          internal-time-units-per-second))))))

(defvar *compile-tenants* nil)

(defun %queue-cached-validators ()
  (when (and *compile-validators*
             (or *compile-tenants*
                 (and (%tenant-code-cache)
                      (directory (merge-pathnames
                                  "*.fasl" (%code-cache-directory))))))
    (loop for (rtype . profile-urls) in (%tenant-validator-plan)
          do (%queue-validator *tenant* rtype profile-urls))))

(defun %save-code-caches ()
  (if *compile-tenants*
      (loop for cache being the hash-values of *code-caches*
            when cache
              sum (or (ignore-errors (fhirprofile:save-code-cache cache)) 0))
      0))

(defun %declared-profiles (resource)
  (let ((urls (loop for url in (%elements (%get resource "meta" "profile"))
                    when (stringp url) collect url)))
    (if (rest urls)
        (sort (delete-duplicates urls :test #'string=) #'string<)
        urls)))

(defun %conformant-p (resource rtype)
  (let ((node (and (jaysimd:json-node-p resource) resource)))
    (unless node
      (incf (svref *gate-stats* 4))
      (return-from %conformant-p (values nil nil)))
    (let* ((document (jaysimd:json-node-document node))
           (root (jaysimd:json-node-index node))
           ;; one validator for the base definition and every declared
           ;; profile, so the tape is walked once
           (validator (%ready-validator rtype (%declared-profiles resource))))
      ;; NIL: the profile does not resolve or its validator is not
      ;; built yet; the interpreted path decides
      (unless validator
        (incf (svref *gate-stats* 5))
        (return-from %conformant-p (values nil nil)))
      (values (and (funcall validator document root) t) t))))

(defun %schematicl-severity (severity)
  (case severity
    (:error "error")
    (:warning "warning")
    (t "information")))

(defun %schematicl-violations (rtype resource)
  (let* ((value (if (jaysimd:json-node-p resource)
                    (jaysimd:json-value resource)
                    resource))
         (issues '()))
    (flet ((collect (list)
             (setf issues
                   (append issues
                           (loop for issue in list
                                 collect (list (or (fhirprofile:issue-key issue)
                                                   "structure")
                                               (%schematicl-severity
                                                (fhirprofile:issue-severity
                                                 issue))
                                               (fhirprofile:issue-message issue)
                                               (let ((path (fhirprofile:issue-path
                                                            issue)))
                                                 (if (equal path "")
                                                     rtype
                                                     path))))))))
      (collect (fhirprofile:validate-resource value :model (%tenant-model)))
      (when *validate-profiles*
        (dolist (url (%declared-profiles value))
          (let ((profile (%schematicl-profile url)))
            (cond
              ((null profile)
               (setf issues
                     (append issues
                             (list (list "profile" "error"
                                         (format nil "declared profile ~a is ~
                                                      not available on this ~
                                                      endpoint" url)
                                         rtype)))))
              (t
               (collect (fhirprofile:validate-resource value
                                                      :model (%tenant-model)
                                                      :profile profile)))))))
      ;; error and warning are reported, information is not
      (remove "information" issues :key #'second :test #'equal))))

(defun %complete-step (model context segment)
  (let* ((bracket (position #\[ segment))
         (name (if bracket (subseq segment 0 bracket) segment)))
    (unless (zerop (length name))
      (let ((types (fhirpath:element-types model context name)))
        (unless types
          (multiple-value-bind (choice type)
              (fhirpath:choice-element-name model context name)
            (when choice
              (setf name choice types (list type)))))
        (let ((next (and types (fhirpath:child-context model context
                                                       name types))))
          (unless (or (null next)
                      (fhirpath:model-primitive-p model next))
            next))))))

(defun %complete-context (model type path)
  (if (find #\( path)
      ;; a function call: its result type is unknown to the model
      (values nil "")
      (loop with context = type
            for (segment . more) on (%split-string path #\.)
            for next = (%complete-step model context segment)
            do (cond (next (setf context next))
                     (more (return (values nil "")))
                     (t (return (values context segment))))
            finally (return (values context "")))))

(defun %complete-candidates (model context prefix)
  (let ((candidates '()))
    (dolist (name (fhirpath:context-child-names model context))
      (let ((choice (and (> (length name) 3)
                         (string= "[x]" name
                                  :start2 (- (length name) 3))
                         (subseq name 0 (- (length name) 3)))))
        (if choice
            (dolist (type (fhirpath:element-types model context choice))
              (push (list (concatenate 'string choice
                                       (string-upcase type :end 1))
                          type t)
                    candidates))
            (push (list name
                        (first (fhirpath:element-types model context name))
                        nil)
                  candidates))))
    (sort (remove-if-not (lambda (candidate)
                           (eql 0 (search prefix (first candidate))))
                         candidates)
          #'string< :key #'first)))

(defun %complete-body (context candidates)
  (with-output-to-string (s)
    (if context
        (format s "{\"context\":\"~a\",\"candidates\":["
                (%json-escape context))
        (write-string "{\"context\":null,\"candidates\":[" s))
    (loop for (name type choicep) in candidates
          for separator = "" then ","
          do (format s "~a{\"name\":\"~a\",\"type\":\"~a\"~@[~a~]}"
                     separator (%json-escape name)
                     (%json-escape (or type ""))
                     (when choicep ",\"choice\":true")))
    (write-string "]}" s)))

(defun %model-complete (type path)
  (let ((model (%tenant-model)))
    (unless (fhirpath:known-context-p model type)
      (fhir-error 404 "no type ~a in this tenant's model" type))
    (let ((plan (%rbac-plan type)))
      (when (gethash type *resource-types*)
        (%rbac-require plan :read type)))
    (multiple-value-bind (context prefix)
        (%complete-context model type (or path ""))
      (list :status 200 :reason "OK"
            :headers '(("Content-Type" . "application/json"))
            :body (%complete-body
                   context
                   (when context
                     (%complete-candidates model context prefix)))))))
