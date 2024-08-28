;;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:fhirabend)

(defvar *validate-writes* nil)

(defvar *fail-fast* nil)

(defvar *invariant-cache* (make-hash-table :test #'equal))

(defvar *invariant-lock*
  (sb-thread:make-mutex :name "fhirabend-invariants"))

(defstruct (%invariant (:constructor %make-invariant
                           (key severity human path compiled)))
  key severity human path compiled)

(defparameter *skipped-invariant-keys* '("ele-1" "txt-1" "txt-2"))

(defun %structure-definition-file (rtype)
  (loop for dir in (%tenant-package-dirs (tenant-directory *tenant*))
        for content = (%package-content-dir dir)
        for file = (and content
                        (probe-file
                         (merge-pathnames
                          (format nil "StructureDefinition-~a.json"
                                  rtype)
                          content)))
        when file return file))

(defun %compile-invariants (rtype)
  (let ((file (%structure-definition-file rtype)))
    (if (null file)
        '()
        (let* ((sd (%read-json-file file))
               (elements (or (%get sd "snapshot" "element") #()))
               (invariants '()))
          (loop
            for element across elements
            for path = (%get element "path")
            do (loop
                 for constraint across (or (%get element "constraint")
                                           #())
                 for key = (%get constraint "key")
                 for expression = (%get constraint "expression")
                 do (when (and expression
                               (not (member key
                                            *skipped-invariant-keys*
                                            :test #'equal)))
                      (handler-case
                          (push (%make-invariant
                                 key
                                 (or (%get constraint "severity")
                                     "error")
                                 (%get constraint "human")
                                 path
                                 (fhirpath-compile expression))
                                invariants)
                        (fhirpath-error (c)
                          (format t "~&[validate] ~a ~a skipped: ~a~%"
                                  rtype key c))))))
          (nreverse invariants)))))

(defun %invariants (rtype)
  (let ((key (cons (tenant-fhir-version *tenant*) rtype)))
    (sb-thread:with-mutex (*invariant-lock*)
      (multiple-value-bind (cached found)
          (gethash key *invariant-cache*)
        (if found
            cached
            (setf (gethash key *invariant-cache*)
                  (%compile-invariants rtype)))))))

(defun %elements-at-path (resource path)
  (let ((segments (rest (%split-string path #\.))))
    (loop with collection = (list resource)
          for segment in segments
          ;; choice paths in constraints appear as value[x]
          do (let ((clean (if (search "[x]" segment)
                              (subseq segment 0 (- (length segment) 3))
                              segment)))
               (setf collection (%fp-navigate collection clean)))
          finally (return collection))))

(defun %validate-resource (rtype resource)
  (let ((*fhirpath-resolver* #'%internal-resolve)
        ;; one member decode per object node for the whole validation
        (*node-members* (make-hash-table :test #'eql))
        (*node-members-last* nil)
        (environment (make-hash-table :test #'equal)))
    (setf (gethash "resource" environment) (list resource)
          (gethash "context" environment) (list resource)
          (gethash "rootResource" environment) (list resource))
    (catch '%fail-fast
      (append
       (%validate-structure rtype resource)
       (loop for invariant in (%invariants rtype)
             append (loop for element in (%elements-at-path
                                          resource
                                          (%invariant-path invariant))
                          when (eq :false
                                   (%fp-singleton-boolean
                                    (handler-case
                                        (funcall
                                         (%invariant-compiled invariant)
                                         (list element)
                                         environment)
                                      (fhirpath-error () '()))))
                            append
                            (let ((v (list (%invariant-key invariant)
                                           (%invariant-severity
                                            invariant)
                                           (%invariant-human invariant)
                                           (%invariant-path
                                            invariant))))
                              (when (and *fail-fast*
                                         (not (equal (second v)
                                                     "warning")))
                                (throw '%fail-fast (list v)))
                              (list v))))))))

(defun %operation-outcome (violations)
  (%obj "resourceType" "OperationOutcome"
        "issue"
        (if violations
            (coerce
             (loop for (key severity human path) in violations
                   collect (%obj "severity" (if (equal severity
                                                       "warning")
                                                "warning" "error")
                                 "code" "invariant"
                                 "diagnostics"
                                 (format nil "~a: ~a" key human)
                                 "expression" (vector path)))
             'simple-vector)
            (vector (%obj "severity" "information"
                          "code" "informational"
                          "diagnostics" "validation passed")))))

(defun %rest-validate (rtype id body)
  (%rbac-require (%rbac-plan rtype) :read rtype)
  (unless (gethash rtype *resource-types*)
    (fhir-error 404 "unknown resource type ~a" rtype))
  (let* ((resource (if id
                       (%stored-resource rtype id)
                       (jaysimd:parse body)))
         (declared (%get resource "resourceType")))
    (unless (equal declared rtype)
      (fhir-error 400 "resource is a ~a, endpoint expects ~a"
                  declared rtype))
    (%resource-response
     (%operation-outcome (%validate-resource rtype resource)))))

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
                (handler-case (fhirpath-compile expression)
                  (fhirpath-error (c)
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

(defun %maybe-validate-parsed (rtype resource)
  (when *validate-writes*
    ;; both representations validate directly: eager values and lazy
    ;; document nodes
    (let* ((*fail-fast* (let ((tenant (%effective-tenant)))
                          (and tenant
                               (eq :fail-fast
                                   (tenant-validation-mode tenant)))))
           (errors (remove "warning"
                           (%validate-resource rtype resource)
                           :key #'second :test #'equal)))
      (when errors
        (fhir-error 422 "invariant~p violated: ~{~a~^, ~}"
                    (length errors)
                    (mapcar (lambda (v)
                              (format nil "~a (~a)" (first v)
                                      (fourth v)))
                            errors))))))

(defun %maybe-validate-write (rtype body)
  (when *validate-writes*
    (%maybe-validate-parsed rtype
                            (jaysimd:document-root
                             (jaysimd:parse-document body)))))

(defparameter *primitive-regexes*
  '(("date" . "([0-9]([0-9]([0-9][1-9]|[1-9]0)|[1-9]00)|[1-9]000)(-(0[1-9]|1[0-2])(-(0[1-9]|[1-2][0-9]|3[0-1]))?)?")
    ("dateTime" . "([0-9]([0-9]([0-9][1-9]|[1-9]0)|[1-9]00)|[1-9]000)(-(0[1-9]|1[0-2])(-(0[1-9]|[1-2][0-9]|3[0-1])(T([01][0-9]|2[0-3]):[0-5][0-9]:([0-5][0-9]|60)(\\.[0-9]+)?(Z|(\\+|-)((0[0-9]|1[0-3]):[0-5][0-9]|14:00)))?)?)?")
    ("instant" . "([0-9]([0-9]([0-9][1-9]|[1-9]0)|[1-9]00)|[1-9]000)-(0[1-9]|1[0-2])-(0[1-9]|[1-2][0-9]|3[0-1])T([01][0-9]|2[0-3]):[0-5][0-9]:([0-5][0-9]|60)(\\.[0-9]+)?(Z|(\\+|-)((0[0-9]|1[0-3]):[0-5][0-9]|14:00))")
    ("time" . "([01][0-9]|2[0-3]):[0-5][0-9]:([0-5][0-9]|60)(\\.[0-9]+)?")
    ("id" . "[A-Za-z0-9\\-\\.]{1,64}")
    ("code" . "[^\\s]+(\\s[^\\s]+)*")
    ("oid" . "urn:oid:[0-2](\\.(0|[1-9][0-9]*))+")
    ("uuid" . "urn:uuid:[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12}")
    ("base64Binary" . "(\\s*([0-9a-zA-Z\\+/=]){4}\\s*)+")
    ("string" . "[ \\r\\n\\t\\S]+")
    ("markdown" . "[ \\r\\n\\t\\S]+")))

(defparameter *primitive-scanners*
  ;; all compiled up front: the per-value lookup is lock-free
  (loop for (code . rx) in *primitive-regexes*
        collect (cons code
                      (cl-ppcre:create-scanner
                       (concatenate 'string "^(?:" rx ")$")))))

(defun %primitive-scanner (code)
  (cdr (assoc code *primitive-scanners* :test #'equal)))

(defun %primitive-type-p (code)
  (or (lower-case-p (char code 0))
      (equal code "http://hl7.org/fhirpath/System.String")))

(defun %valid-temporal-p (s instant-p)
  (macrolet ((d (i) `(let ((c (char s ,i)))
                       (and (char<= #\0 c #\9) (- (char-code c) 48)))))
    (let ((n (length s)))
      (block check
        (flet ((fail () (return-from check nil)))
          (unless (>= n 4) (fail))
          (let ((y3 (d 0)) (y2 (d 1)) (y1 (d 2)) (y0 (d 3)))
            (unless (and y3 y2 y1 y0
                         (plusp (+ y3 y2 y1 y0)))
              (fail)))
          (when (= n 4) (return-from check (not instant-p)))
          (unless (and (>= n 7) (char= (char s 4) #\-)) (fail))
          (let ((m1 (d 5)) (m0 (d 6)))
            (unless (and m1 m0 (<= 1 (+ (* 10 m1) m0) 12)) (fail)))
          (when (= n 7) (return-from check (not instant-p)))
          (unless (and (>= n 10) (char= (char s 7) #\-)) (fail))
          (let ((d1 (d 8)) (d0 (d 9)))
            (unless (and d1 d0 (<= 1 (+ (* 10 d1) d0) 31)) (fail)))
          (when (= n 10) (return-from check (not instant-p)))
          (unless (and (> n 10) (char= (char s 10) #\T)) (fail))
          (unless (>= n 19) (fail))
          (let ((h1 (d 11)) (h0 (d 12)))
            (unless (and h1 h0 (<= (+ (* 10 h1) h0) 23)) (fail)))
          (unless (char= (char s 13) #\:) (fail))
          (let ((m1 (d 14)) (m0 (d 15)))
            (unless (and m1 m0 (<= (+ (* 10 m1) m0) 59)) (fail)))
          (unless (char= (char s 16) #\:) (fail))
          (let ((s1 (d 17)) (s0 (d 18)))
            (unless (and s1 s0 (<= (+ (* 10 s1) s0) 60)) (fail)))
          (let ((i 19))
            (when (and (< i n) (char= (char s i) #\.))
              (incf i)
              (let ((digits 0))
                (loop while (and (< i n) (d i)) do (incf i) (incf digits))
                (when (zerop digits) (fail))))
            (unless (< i n) (fail))
            (let ((tz (char s i)))
              (cond
                ((char= tz #\Z) (return-from check (= (1+ i) n)))
                ((or (char= tz #\+) (char= tz #\-))
                 (unless (= (+ i 6) n) (fail))
                 (let ((h1 (d (+ i 1))) (h0 (d (+ i 2)))
                       (m1 (d (+ i 4))) (m0 (d (+ i 5))))
                   (unless (and h1 h0 m1 m0
                                (char= (char s (+ i 3)) #\:)
                                (let ((hh (+ (* 10 h1) h0))
                                      (mm (+ (* 10 m1) m0)))
                                  (or (and (<= hh 13) (<= mm 59))
                                      (and (= hh 14) (= mm 0)))))
                     (fail))
                   t))
                (t (fail))))))))))

(defun %primitive-ok-p (code value)
  (cond
    ((equal code "boolean")
     (values (member value '(t nil)) "must be a JSON boolean"))
    ((member code '("integer" "positiveInt" "unsignedInt")
             :test #'equal)
     (values (and (integerp value)
                  (ecase (char code 0)
                    (#\i t)
                    (#\p (>= value 1))
                    (#\u (>= value 0))))
             "must be a JSON integer in the type's range"))
    ((equal code "decimal")
     (values (realp value) "must be a JSON number"))
    ((not (stringp value))
     (values nil "must be a JSON string"))
    ;; hand-rolled checks for the hottest string kinds
    ((member code '("string" "markdown") :test #'equal)
     (values (and (plusp (length value))
                  (loop for c across value
                        never (or (char= c #\Page)
                                  (char= c (code-char 11)))))
             "does not match the string pattern"))
    ((equal code "code")
     ;; [^\s]+(\s[^\s]+)* — single internal separators only
     (values
      (and (plusp (length value))
           (flet ((ws-p (c) (member c '(#\Space #\Tab #\Newline
                                        #\Return #\Page)
                                    :test #'char=)))
             (and (not (ws-p (char value 0)))
                  (not (ws-p (char value (1- (length value)))))
                  (loop for i from 1 below (length value)
                        never (and (ws-p (char value i))
                                   (ws-p (char value (1- i))))))))
      "does not match the code pattern"))
    ((equal code "id")
     (values (and (<= 1 (length value) 64)
                  (loop for c across value
                        always (or (alphanumericp c)
                                   (char= c #\-) (char= c #\.))))
             "does not match the id pattern"))
    ((member code '("dateTime" "date" "instant") :test #'equal)
     (values (%valid-temporal-p value (equal code "instant"))
             (format nil "does not match the ~a pattern" code)))
    (t (let ((scanner (%primitive-scanner code)))
         (values (or (null scanner)
                     (and (cl-ppcre:scan scanner value) t))
                 (format nil "does not match the ~a pattern" code))))))

(defun %json-equal (a b)
  ;; A is a compiled (eager) definition value; B may be a document node
  (cond
    ((hash-table-p a)
     (and (%fp-objectp b)
          (let ((bt (%fp-member-table b)))
            (and (= (hash-table-count a) (hash-table-count bt))
                 (block walk
                   (maphash
                    (lambda (k v)
                      (multiple-value-bind (bv found) (gethash k bt)
                        (unless (and found (%json-equal v bv))
                          (return-from walk nil))))
                    a)
                   t)))))
    ((and (vectorp a) (not (stringp a)))
     (and (%fp-arrayp b)
          (let ((be (%fp-element-seq b)))
            (and (= (length a) (length be))
                 (every #'%json-equal a be)))))
    ((and (realp a) (realp b)) (= a b))
    (t (equal a b))))

(defun %json-pattern-p (pattern value)
  (cond
    ((hash-table-p pattern)
     (and (%fp-objectp value)
          (let ((vt (%fp-member-table value)))
            (block walk
              (maphash
               (lambda (k pv)
                 (multiple-value-bind (vv found) (gethash k vt)
                   (unless (and found (%json-pattern-p pv vv))
                     (return-from walk nil))))
               pattern)
              t))))
    ((and (vectorp pattern) (not (stringp pattern)))
     (and (%fp-arrayp value)
          (let ((ve (%fp-element-seq value)))
            (every (lambda (p)
                     (some (lambda (v) (%json-pattern-p p v)) ve))
                   pattern))))
    (t (%json-equal pattern value))))

(defstruct (%eldef (:constructor %make-eldef))
  id          ; snapshot element id (slices carry :sliceName segments)
  name        ; instance key base, [x] stripped for choice elements
  choice-p
  slice-name  ; non-NIL for slice entries
  min
  many-p      ; max is neither "0" nor "1" (JSON array expected)
  forbidden-p ; max = "0"
  max         ; numeric max, NIL for *
  types       ; list of type-code strings
  type-profiles ; alist type-code -> list of profile canonicals
  cref        ; contentReference target (leading #)
  uname       ; "_name": precomputed for the required-element check
  tycache     ; alist type-code -> %sdtype, lazily filled (benign races)
  fixed pattern
  binding     ; (strength . valueset-url) when bound
  slicing)    ; (discriminators rules ordered-p); discriminators =
              ; list of (type . path)

(defstruct (%sdtype (:constructor %make-sdtype))
  root url
  children   ; element id -> ordered list of %eldef
  lookups)   ; element id -> hash exact-name -> %eldef (non-slice,
             ; non-choice); choice/slice defs stay in CHILDREN

(defvar *structure-cache* (make-hash-table :test #'equal))
(defvar *structure-lock* (sb-thread:make-mutex :name "fhirabend-structure"))

(defun %element-fixed-or-pattern (element prefix)
  (block found
    (maphash (lambda (k v)
               (when (and (> (length k) (length prefix))
                          (string= prefix k :end2 (length prefix)))
                 (return-from found v)))
             element)
    nil))

(defun %compile-structure-from-sd (sd)
  (let ((elements (%get sd "snapshot" "element"))
        (children (make-hash-table :test #'equal)))
    (if (null elements)
        (progn (format t "~&[validate] ~a has no snapshot — skipped~%"
                       (%get sd "url"))
               nil)
        (progn
          (loop
            for element across elements
            for id = (or (%get element "id") (%get element "path"))
            for dot = (position #\. id :from-end t)
            when dot
              do (let* ((parent (subseq id 0 dot))
                        (seg (subseq id (1+ dot)))
                        (colon (position #\: seg))
                        (raw (if colon (subseq seg 0 colon) seg))
                        (slice-name (and colon (subseq seg (1+ colon))))
                        (choice-p (and (> (length raw) 3)
                                       (string= "[x]" raw
                                                :start2 (- (length raw) 3))))
                        (max (or (%get element "max") "1"))
                        (binding (%get element "binding"))
                        (slicing (%get element "slicing")))
                   (push
                    (%make-eldef
                     :id id
                     :name (if choice-p
                               (subseq raw 0 (- (length raw) 3))
                               raw)
                     :choice-p choice-p
                     :slice-name slice-name
                     :min (or (%get element "min") 0)
                     :many-p (not (member max '("0" "1") :test #'equal))
                     :forbidden-p (equal max "0")
                     :max (unless (equal max "*")
                            (parse-integer max :junk-allowed t))
                     :types (loop for ty across (or (%get element "type")
                                                    #())
                                  collect (%get ty "code"))
                     :type-profiles
                     (loop for ty across (or (%get element "type") #())
                           for profiles = (%get ty "profile")
                           when profiles
                             collect (cons (%get ty "code")
                                           (coerce profiles 'list)))
                     :cref (%get element "contentReference")
                     :uname (concatenate 'string "_"
                                         (if choice-p
                                             (subseq raw 0 (- (length raw) 3))
                                             raw))
                     :fixed (%element-fixed-or-pattern element "fixed")
                     :pattern (%element-fixed-or-pattern element "pattern")
                     :binding (and binding
                                   (cons (%get binding "strength")
                                         (let ((vs (%get binding
                                                         "valueSet")))
                                           (and vs (first (%split-string
                                                           vs #\|))))))
                     :slicing
                     (and slicing
                          (list
                           (loop for d across (or (%get slicing
                                                        "discriminator")
                                                  #())
                                 collect (list (%get d "type")
                                               (%get d "path")
                                               (%parse-discriminator-path
                                                (%get d "path"))))
                           (or (%get slicing "rules") "open")
                           (eq t (%get slicing "ordered")))))
                    (gethash parent children))))
          (let ((lookups (make-hash-table :test #'equal)))
            (maphash (lambda (k v)
                       (let ((ordered (nreverse v))
                             (table (make-hash-table :test #'equal)))
                         (setf (gethash k children) ordered)
                         (dolist (def ordered)
                           (when (and (null (%eldef-slice-name def))
                                      (not (%eldef-choice-p def)))
                             (setf (gethash (%eldef-name def) table)
                                   def)))
                         (setf (gethash k lookups) table)))
                     children)
            (%make-sdtype :root (%get sd "type")
                          :url (%get sd "url")
                          :children children
                          :lookups lookups))))))

(defun %compile-structure (type-name)
  (let ((file (%structure-definition-file type-name)))
    (and file (%compile-structure-from-sd (%read-json-file file)))))

(defun %structure (type-name)
  (let ((key (cons (tenant-fhir-version *tenant*) type-name)))
    (sb-thread:with-mutex (*structure-lock*)
      (multiple-value-bind (cached found) (gethash key *structure-cache*)
        (if found
            cached
            (setf (gethash key *structure-cache*)
                  (%compile-structure type-name)))))))

(declaim (inline %eldef-type-structure))
(defun %eldef-type-structure (def type-name)
  (let ((hit (assoc type-name (%eldef-tycache def) :test #'equal)))
    (if hit
        (cdr hit)
        (let ((sdt (%structure type-name)))
          (push (cons type-name sdt) (%eldef-tycache def))
          sdt))))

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

(defun %structure-by-url (url)
  (let ((key (cons (tenant-fhir-version *tenant*) url)))
    (sb-thread:with-mutex (*structure-lock*)
      (multiple-value-bind (cached found) (gethash key *structure-cache*)
        (when found (return-from %structure-by-url cached))))
    (let* ((file (gethash (first (%split-string url #\|))
                          (%canonical-index)))
           (compiled (and file (%compile-structure-from-sd
                                (%read-json-file file)))))
      (sb-thread:with-mutex (*structure-lock*)
        (setf (gethash key *structure-cache*) compiled)))))

(defvar *binding-caches* (make-hash-table :test #'eq :synchronized t))
(defvar *binding-lock* (sb-thread:make-mutex :name "fhirabend-bindings"))

(defparameter *binding-code-set-limit* 20000)

(defstruct (%vs-entry (:constructor %make-vs-entry))
  bits literals codes) ; codes: hash, :skip, or NIL (not yet built)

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
                    (multiple-value-bind (bits literals)
                        (%valueset-bitset index vs-url)
                      (%make-vs-entry :bits bits
                                      :literals (coerce literals 'list)))
                  (error () :unresolvable))))
          (sb-thread:with-mutex (*binding-lock*)
            (or (gethash vs-url per-index)
                (setf (gethash vs-url per-index) entry)))))))

(defun %vs-entry-code-set (index entry)
  (or (%vs-entry-codes entry)
      (setf (%vs-entry-codes entry)
            (let* ((bits (%vs-entry-bits entry))
                   (literals (%vs-entry-literals entry))
                   (n (+ (count 1 bits) (length literals))))
              (if (or (zerop n) (> n *binding-code-set-limit*))
                  :skip
                  (let ((h (make-hash-table :test #'equal)))
                    (loop with slot = (position 1 bits)
                          while slot
                          do (setf (gethash (aref (term-index-codes
                                                   index)
                                                  slot)
                                            h)
                                   t)
                             (setf slot (position 1 bits
                                                  :start (1+ slot))))
                    (dolist (l literals)
                      (setf (gethash (second l) h) t))
                    h))))))

(defun %vs-membership (vs-url system code)
  (let ((index (ignore-errors (%current-term-index))))
    (unless index
      (return-from %vs-membership (values nil nil)))
    (let ((entry (%vs-resolution index vs-url)))
      (when (eq entry :unresolvable)
        (return-from %vs-membership (values nil nil)))
      (let ((bits (%vs-entry-bits entry))
            (literals (%vs-entry-literals entry)))
        (if system
            (let ((slot (%term-slot index system code)))
              (cond
                ((and (null slot)
                      (not (find system literals
                                 :key #'first :test #'equal)))
                 (values nil nil))
                (t
                 (values (or (and slot (plusp (sbit bits slot)))
                             (and (find (list system code) literals
                                        :test #'equal)
                                  t))
                         t))))
            (let ((set (%vs-entry-code-set index entry)))
              (if (eq set :skip)
                  (values nil nil)
                  (values (and (gethash code set) t) t))))))))

(defun %binding-violations (eldef value ipath)
  (let ((binding (%eldef-binding eldef)))
    (when (and binding (equal (car binding) "required") (cdr binding))
      (let ((vs (cdr binding))
            (ty (first (%eldef-types eldef))))
        (labels ((check (system code where)
                   (multiple-value-bind (ok checked)
                       (%vs-membership vs system code)
                     (when (and checked (not ok))
                       (list (list "binding" "error"
                                   (format nil "~a is not in the required ValueSet ~a"
                                           (if system
                                               (format nil "~a|~a" system code)
                                               code)
                                           vs)
                                   where))))))
          (cond
            ((and (equal ty "code") (stringp value))
             (check nil value ipath))
            ((and (equal ty "Coding") (%fp-objectp value))
             (let ((code (%get value "code")))
               (when (stringp code)
                 (check (%get value "system") code ipath))))
            ((and (equal ty "CodeableConcept") (%fp-objectp value))
             (let ((codings (%get value "coding")))
               (when (%fp-arrayp codings)
                 ;; any coding in the ValueSet satisfies the binding; report only
                 ;; when every checkable coding misses
                 (let ((checked nil) (hit nil))
                   (block scan
                     (map nil
                          (lambda (coding)
                            (when (%fp-objectp coding)
                              (let ((code (%get coding "code")))
                                (when (stringp code)
                                  (multiple-value-bind (ok c)
                                      (%vs-membership
                                       vs (%get coding "system") code)
                                    (when c
                                      (setf checked t)
                                      (when ok
                                        (setf hit t)
                                        (return-from scan))))))))
                          (%fp-element-seq codings)))
                   (when (and checked (not hit))
                     (list (list "binding" "error"
                                 (format nil "no coding is in the required ValueSet ~a"
                                         vs)
                                 ipath)))))))
            ((and (equal ty "Quantity") (%fp-objectp value))
             (let ((code (%get value "code")))
               (when (stringp code)
                 (check (%get value "system") code ipath))))
            (t nil)))))))

(defun %parse-discriminator-path (path)
  (if (equal path "$this")
      (list :this)
      (loop for seg in (%split-string path #\.)
            collect
            (cond
              ((equal seg "$this") :this)
              ((and (> (length seg) 12)
                    (string= "extension('" seg :end2 11)
                    (string= "')" seg :start2 (- (length seg) 2)))
               (list :extension (subseq seg 11 (- (length seg) 2))))
              ((or (search "(" seg) (search ")" seg))
               (return-from %parse-discriminator-path nil))
              (t seg)))))

(defun %nav-instance (item segments)
  (let ((current (list item)))
    (dolist (seg segments current)
      (setf current
            (loop for v in current
                  append
                  (cond
                    ((eq seg :this) (list v))
                    ((not (%fp-objectp v)) '())
                    ((and (consp seg) (eq (first seg) :extension))
                     (loop for e in (%fp-elements
                                     (nth-value
                                      0 (%fp-member v "extension")))
                           when (and (%fp-objectp e)
                                     (equal (%get e "url")
                                            (second seg)))
                             collect e))
                    ((stringp seg)
                     (multiple-value-bind (direct found)
                         (%fp-member v seg)
                       (cond
                         (found (if (%fp-arrayp direct)
                                    (%fp-elements direct)
                                    (list direct)))
                         (t ;; choice: valueQuantity for path "value"
                          (let ((hits '()))
                            (%fp-map-members
                             (lambda (k kv)
                               (when (and (> (length k) (length seg))
                                          (string= seg k
                                                   :end2 (length seg))
                                          (upper-case-p
                                           (char k (length seg))))
                                 (setf hits
                                       (append hits
                                               (if (%fp-arrayp kv)
                                                   (%fp-elements kv)
                                                   (list kv))))))
                             v)
                            hits)))))
                    (t '())))))))

(defun %slice-subtree-def (sdt slice-def segments)
  (let ((def slice-def))
    (dolist (seg segments def)
      (when (null def) (return nil))
      (let ((defs (gethash (%eldef-id def) (%sdtype-children sdt))))
        (setf def
              (cond
                ((eq seg :this) def)
                ((and (consp seg) (eq (first seg) :extension))
                 ;; the extension slice whose url is fixed to the discriminated url
                 (loop for d in defs
                       when (and (equal (%eldef-name d) "extension")
                                 (%eldef-slice-name d)
                                 (let* ((kids (gethash (%eldef-id d)
                                                       (%sdtype-children
                                                        sdt)))
                                        (url (find "url" kids
                                                   :key #'%eldef-name
                                                   :test #'equal)))
                                   (and url
                                        (equal (%eldef-fixed url)
                                               (second seg)))))
                         return d))
                ((stringp seg)
                 (find-if (lambda (d)
                            (and (null (%eldef-slice-name d))
                                 (or (equal seg (%eldef-name d))
                                     (and (%eldef-choice-p d)
                                          (equal seg (%eldef-name d))))))
                          defs))
                (t nil)))))))

(defun %slice-matches-p (sdt head-def slice-def item ty)
  (destructuring-bind (discriminators rules ordered-p)
      (%eldef-slicing head-def)
    (declare (ignore rules ordered-p))
    (loop for (dtype dpath segments) in discriminators
          always
          (progn dpath
            (and segments
                 (let ((expect (%slice-subtree-def sdt slice-def
                                                   segments))
                       (values (%nav-instance item segments)))
                   (cond
                     ((null expect) nil)
                     ((equal dtype "exists")
                      (if (%eldef-forbidden-p expect)
                          (null values)
                          (and values t)))
                     ((equal dtype "type")
                      (let ((ity (cond
                                   (ty ty)
                                   ((and (= 1 (length values))
                                         (%fp-objectp (first values)))
                                    (%get (first values) "resourceType"))
                                   (t nil))))
                        (and ity
                             (member ity (%eldef-types expect)
                                     :test #'equal))))
                     ((member dtype '("value" "pattern") :test #'equal)
                      (let ((fixed (%eldef-fixed expect))
                            (pattern (%eldef-pattern expect)))
                        (cond
                          (fixed (some (lambda (v) (%json-equal fixed v))
                                       values))
                          (pattern (some (lambda (v)
                                           (%json-pattern-p pattern v))
                                         values))
                          ;; a required binding can discriminate too; without any
                          ;; constraint the slice cannot match
                          (t nil))))
                     ((equal dtype "profile")
                      (let ((profiles
                              (cdr (assoc (first (%eldef-types expect))
                                          (%eldef-type-profiles expect)
                                          :test #'equal))))
                        (some (lambda (url)
                                (let ((psdt (%structure-by-url url)))
                                  (and psdt
                                       (%profile-probe-clean-p item
                                                               psdt))))
                              profiles)))
                     (t nil))))))))

(defun %rp-string (rp)
  (if (null rp)
      ""
      (let ((segments '()))
        (loop for cell = rp then (cdr cell)
              while cell
              do (push (car cell) segments))
        (with-output-to-string (s)
          (loop for seg in segments
                for firstp = t then nil
                do (if (integerp seg)
                       (format s "[~d]" seg)
                       (progn (unless firstp (write-char #\. s))
                              (write-string seg s))))))))

(defun %find-choice-def (defs key)
  (dolist (def defs (values nil nil))
    (when (and (%eldef-choice-p def)
               (null (%eldef-slice-name def))
               (< (length (%eldef-name def)) (length key))
               (string= (%eldef-name def) key
                        :end2 (length (%eldef-name def))))
      (let* ((suffix (subseq key (length (%eldef-name def))))
             (ty (find suffix (%eldef-types def)
                       :test (lambda (s c)
                               (and (= (length s) (length c))
                                    (char-equal (char s 0) (char c 0))
                                    (string= s c :start1 1
                                                 :start2 1))))))
        (when ty (return (values def ty)))))))

(defun %find-def (defs key)
  (dolist (def defs (%find-choice-def defs key))
    (when (and (not (%eldef-choice-p def))
               (null (%eldef-slice-name def))
               (equal key (%eldef-name def)))
      (return (values def nil)))))

(declaim (inline %find-def-fast))
(defun %find-def-fast (sdt id defs key)
  (let* ((table (gethash id (%sdtype-lookups sdt)))
         (hit (and table (gethash key table))))
    (if hit
        (values hit nil)
        (%find-choice-def defs key))))

(defun %slice-defs (defs name)
  (remove-if-not (lambda (d)
                   (and (%eldef-slice-name d)
                        (equal name (%eldef-name d))))
                 defs))

(defun %json-array-p (v) (%fp-arrayp v))

(defun %walk-base (resource sdt id rp)
  (let ((violations '())
        (element-sdt (%structure "Element")))
    (labels
        ((bad (human path)
           (let ((v (list "structure" "error" human path)))
             (push v violations)
             (when *fail-fast* (throw '%fail-fast (list v)))))
         (companion-ok (members key index)
           (let ((companion (gethash (concatenate 'string "_" key)
                                     members)))
             (and (%json-array-p companion)
                  (%fp-objectp (nth index
                                    (%fp-elements companion))))))
         (validate-companion (value rp)
           (let ((element-sdt element-sdt))
             (when element-sdt
               (flet ((one (v rp)
                        (cond
                          ((eq v :null))
                          ((%fp-objectp v)
                           (setf violations
                                 (revappend
                                  (%walk-base v element-sdt "Element" rp)
                                  violations)))
                          (t (bad (format nil "~a must be an object"
                                          (%rp-string rp))
                                  "Element")))))
                 (if (%json-array-p value)
                     (let ((i -1))
                       (map nil (lambda (v)
                                  (one v (cons (incf i) rp)))
                            (%fp-element-seq value)))
                     (one value rp))))))
         (check-value (value def ty child-id rp)
           (let ((types (if ty (list ty) (%eldef-types def))))
             (let ((fixed (%eldef-fixed def)))
               (when (and fixed (not (%json-equal fixed value)))
                 (bad (format nil "~a does not match the fixed value"
                              (%rp-string rp))
                      (%eldef-id def))
                 (return-from check-value)))
             (let ((pattern (%eldef-pattern def)))
               (when (and pattern (not (%json-pattern-p pattern value)))
                 (bad (format nil "~a does not match the required pattern"
                              (%rp-string rp))
                      (%eldef-id def))
                 (return-from check-value)))
             (when (%eldef-binding def)
               (let ((bv (%binding-violations def value
                                              (%rp-string rp))))
                 (when bv
                   (setf violations (revappend bv violations))
                   (when *fail-fast*
                     (throw '%fail-fast (list (first bv)))))))
             (cond
               ((%eldef-cref def)
                (if (%fp-objectp value)
                    (setf violations
                          (revappend
                           (%walk-base value sdt
                                       (subseq (%eldef-cref def) 1) rp)
                           violations))
                    (bad (format nil "~a must be an object"
                                 (%rp-string rp))
                         (%eldef-id def))))
               ((null types))
               ((member (first types) '("BackboneElement" "Element")
                        :test #'equal)
                (if (%fp-objectp value)
                    (setf violations
                          (revappend (%walk-base value sdt child-id rp)
                                     violations))
                    (bad (format nil "~a must be an object"
                                 (%rp-string rp))
                         (%eldef-id def))))
               ((member (first types) '("Resource" "DomainResource")
                        :test #'equal)
                (let ((inner-type (and (%fp-objectp value)
                                       (%get value "resourceType"))))
                  (if inner-type
                      (setf violations
                            (revappend (%structure-violations
                                        inner-type value
                                        (%rp-string rp))
                                       violations))
                      (bad (format nil "~a must be a resource with resourceType"
                                   (%rp-string rp))
                           (%eldef-id def)))))
               ((%primitive-type-p (first types))
                (multiple-value-bind (ok problem)
                    (%primitive-ok-p (first types) value)
                  (unless ok
                    (bad (format nil "~a ~a" (%rp-string rp) problem)
                         (%eldef-id def)))))
               (t
                (if (%fp-objectp value)
                    (let ((inner (%eldef-type-structure def
                                                        (first types))))
                      (when inner
                        (setf violations
                              (revappend
                               (%walk-base value inner (first types) rp)
                               violations))))
                    (bad (format nil "~a must be an object (~a)"
                                 (%rp-string rp) (first types))
                         (%eldef-id def)))))))
         (check-member (members key value defs rp)
           (multiple-value-bind (def ty) (%find-def-fast sdt id defs key)
             (cond
               ((null def)
                (bad (format nil "unknown element ~a in ~a" key
                             (%rp-string rp))
                     id))
               ((%eldef-forbidden-p def)
                (bad (format nil "element ~a is prohibited (max = 0) in ~a"
                             key (%rp-string rp))
                     (%eldef-id def)))
               (t
                (let ((child-id (%eldef-id def))
                      (child-rp (cons key rp)))
                  (if (%eldef-many-p def)
                      (if (%json-array-p value)
                          (let ((n 0) (i -1))
                            (map nil
                                 (lambda (item)
                                   (incf i)
                                   (if (eq item :null)
                                       (unless (companion-ok members
                                                             key i)
                                         (bad (format nil "~a[~d] is null without a matching _~a extension entry"
                                                      (%rp-string
                                                       child-rp)
                                                      i key)
                                              child-id))
                                       (progn
                                         (incf n)
                                         (check-value
                                          item def ty child-id
                                          (cons i child-rp)))))
                                 (%fp-element-seq value))
                            (when (and (%eldef-max def)
                                       (> n (%eldef-max def)))
                              (bad (format nil "element ~a allows at most ~d item~:p in ~a (found ~d)"
                                           key (%eldef-max def)
                                           (%rp-string rp) n)
                                   child-id)))
                          (bad (format nil "element ~a must be an array in ~a"
                                       key (%rp-string rp))
                               child-id))
                      (cond
                        ((eq value :null)
                         (bad (format nil "null is not a valid value for ~a (use _~a for extension-only elements)"
                                      (%rp-string child-rp) key)
                              child-id))
                        ((%json-array-p value)
                         (bad (format nil "element ~a must not be an array in ~a"
                                      key (%rp-string rp))
                              child-id))
                        (t (check-value value def ty child-id
                                        child-rp))))))))))
      (let ((defs (gethash id (%sdtype-children sdt))))
        (when (%fp-objectp resource)
          (let ((members (%fp-member-table resource)))
            (maphash
             (lambda (key value)
               (cond
                 ((equal key "resourceType")
                  (unless (equal id (%sdtype-root sdt))
                    (bad (format nil "unexpected resourceType member in ~a"
                                 (%rp-string rp))
                         id)))
                 ((and (plusp (length key))
                       (char= #\_ (char key 0)))
                  (if (%find-def-fast sdt id defs (subseq key 1))
                      (validate-companion value (cons key rp))
                      (bad (format nil "unknown element ~a in ~a"
                                   key (%rp-string rp))
                           id)))
                 (t (check-member members key value defs rp))))
             members)
            (dolist (def defs)
              (unless (%eldef-slice-name def)
                (when (and (>= (%eldef-min def) 1)
                           (not (%eldef-forbidden-p def)))
                  (let ((present
                          (if (%eldef-choice-p def)
                              (block probe
                                (maphash
                                 (lambda (k v)
                                   (declare (ignore v))
                                   (when (nth-value
                                          1 (%find-choice-def
                                             (list def) k))
                                     (return-from probe t)))
                                 members)
                                nil)
                              (or (nth-value
                                   1 (gethash (%eldef-name def)
                                              members))
                                  (nth-value
                                   1 (gethash (%eldef-uname def)
                                              members))))))
                    (unless present
                      (bad (format nil "required element ~a missing in ~a"
                                   (%eldef-name def) (%rp-string rp))
                           (%eldef-id def)))))))))))
    (nreverse violations)))

(defun %walk-profile (resource sdt id rp)
  (let ((violations '()))
    (labels
        ((bad (kind human path)
           (let ((v (list kind "error" human path)))
             (push v violations)
             (when *fail-fast* (throw '%fail-fast (list v)))))
         (check-value (value def ty rp)
           (declare (ignorable ty))
           (let ((fixed (%eldef-fixed def)))
             (when (and fixed (not (%json-equal fixed value)))
               (bad "structure"
                    (format nil "~a does not match the fixed value"
                            (%rp-string rp))
                    (%eldef-id def))
               (return-from check-value)))
           (let ((pattern (%eldef-pattern def)))
             (when (and pattern (not (%json-pattern-p pattern value)))
               (bad "structure"
                    (format nil "~a does not match the required pattern"
                            (%rp-string rp))
                    (%eldef-id def))
               (return-from check-value)))
           (when (%eldef-binding def)
             (let ((bv (%binding-violations def value
                                            (%rp-string rp))))
               (when bv
                 (setf violations (revappend bv violations))
                 (when *fail-fast*
                   (throw '%fail-fast (list (first bv)))))))
           (let ((target (if (%eldef-cref def)
                             (subseq (%eldef-cref def) 1)
                             (%eldef-id def))))
             (when (and (%fp-objectp value)
                        (gethash target (%sdtype-children sdt))
                        (not (member (first (%eldef-types def))
                                     '("Resource" "DomainResource")
                                     :test #'equal)))
               (setf violations
                     (revappend (%walk-profile value sdt target rp)
                                violations)))))
         (check-member (key value defs slice-counts rp)
           (multiple-value-bind (def ty) (%find-def-fast sdt id defs key)
             (when def
               (if (%eldef-forbidden-p def)
                   (bad "structure"
                        (format nil "element ~a is prohibited (max = 0) in ~a"
                                key (%rp-string rp))
                        (%eldef-id def))
                   (let* ((slices (%slice-defs defs (%eldef-name def)))
                          (head (and slices (%eldef-slicing def) def))
                          (child-rp (cons key rp)))
                     (flet ((route-and-check (item rp)
                              (let ((slice
                                      (and head
                                           (find-if
                                            (lambda (s)
                                              (%slice-matches-p
                                               sdt head s item ty))
                                            slices))))
                                (cond
                                  (slice
                                   (incf (gethash
                                          (cons (%eldef-name slice)
                                                (%eldef-slice-name
                                                 slice))
                                          slice-counts 0))
                                   (check-value item slice ty rp))
                                  (t
                                   (when (and head
                                              (equal (second
                                                      (%eldef-slicing
                                                       head))
                                                     "closed"))
                                     (bad "structure"
                                          (format nil "~a matches no slice of the closed slicing"
                                                  (%rp-string rp))
                                          (%eldef-id head)))
                                   (check-value item def ty rp))))))
                       (if (%json-array-p value)
                           (let ((n 0) (i -1))
                             (map nil
                                  (lambda (item)
                                    (incf i)
                                    (unless (eq item :null)
                                      (incf n)
                                      (route-and-check
                                       item (cons i child-rp))))
                                  (%fp-element-seq value))
                             (when (and (%eldef-max def)
                                        (> n (%eldef-max def)))
                               (bad "structure"
                                    (format nil "element ~a allows at most ~d item~:p in ~a (found ~d)"
                                            key (%eldef-max def)
                                            (%rp-string rp) n)
                                    (%eldef-id def)))
                             (when (> (%eldef-min def) n)
                               (bad "structure"
                                    (format nil "element ~a needs at least ~d item~:p in ~a (found ~d)"
                                            key (%eldef-min def)
                                            (%rp-string rp) n)
                                    (%eldef-id def))))
                           (unless (eq value :null)
                             (route-and-check value child-rp))))))))))
      (let ((defs (gethash id (%sdtype-children sdt)))
            (slice-counts (make-hash-table :test #'equal)))
        (when (and defs (%fp-objectp resource))
          (let ((members (%fp-member-table resource)))
            (maphash
             (lambda (key value)
               (unless (or (equal key "resourceType")
                           (and (plusp (length key))
                                (char= #\_ (char key 0))))
                 (check-member key value defs slice-counts rp)))
             members)
            (dolist (def defs)
              (unless (%eldef-slice-name def)
                (when (and (>= (%eldef-min def) 1)
                           (not (%eldef-forbidden-p def)))
                  (let ((present
                          (if (%eldef-choice-p def)
                              (block probe
                                (maphash
                                 (lambda (k v)
                                   (declare (ignore v))
                                   (when (nth-value
                                          1 (%find-choice-def
                                             (list def) k))
                                     (return-from probe t)))
                                 members)
                                nil)
                              (or (nth-value
                                   1 (gethash (%eldef-name def)
                                              members))
                                  (nth-value
                                   1 (gethash (%eldef-uname def)
                                              members))))))
                    (unless present
                      (bad "structure"
                           (format nil "required element ~a missing in ~a"
                                   (%eldef-name def) (%rp-string rp))
                           (%eldef-id def))))))))
          (dolist (def defs)
            (when (%eldef-slice-name def)
              (let ((n (gethash (cons (%eldef-name def)
                                      (%eldef-slice-name def))
                                slice-counts
                                0)))
                (when (< n (%eldef-min def))
                  (bad "structure"
                       (format nil "slice ~a:~a needs at least ~d matching item~:p in ~a (found ~d)"
                               (%eldef-name def) (%eldef-slice-name def)
                               (%eldef-min def) (%rp-string rp) n)
                       (%eldef-id def)))
                (when (and (%eldef-max def) (> n (%eldef-max def)))
                  (bad "structure"
                       (format nil "slice ~a:~a allows at most ~d matching item~:p in ~a (found ~d)"
                               (%eldef-name def) (%eldef-slice-name def)
                               (%eldef-max def) (%rp-string rp) n)
                       (%eldef-id def)))))))))
    (nreverse violations)))

(defun %profile-probe-clean-p (item psdt)
  ;; a probe only needs clean or not: abort on the first finding
  (let ((*fail-fast* t))
    (and (null (catch '%fail-fast
                 (%walk-profile item psdt (%sdtype-root psdt) nil)))
         t)))

(defvar *validate-profiles* t)

(defun %structure-violations (rtype resource &optional prefix)
  (let ((base (%structure rtype))
        (rp (if prefix (list rtype prefix) (list rtype))))
    (if (null base)
        '()
        (append
         (%walk-base resource base rtype rp)
         (loop for url in (and *validate-profiles*
                               (%fp-elements
                                (%get resource "meta" "profile")))
               when (stringp url)
                 append
                 (let ((profile (%structure-by-url url)))
                   (cond
                     ((null profile)
                      (list (list "profile" "error"
                                  (format nil "declared profile ~a is not available on this endpoint"
                                          url)
                                  (%rp-string rp))))
                     ((not (equal (%sdtype-root profile) rtype))
                      (list (list "profile" "error"
                                  (format nil "declared profile ~a constrains ~a, not ~a"
                                          url (%sdtype-root profile)
                                          rtype)
                                  (%rp-string rp))))
                     (t (%walk-profile resource profile rtype rp)))))))))

(defun %validate-structure (rtype resource)
  (%structure-violations rtype resource))

(defun preseed-validation-caches ()
  (let ((types 0) (invariants 0) (canonicals 0) (start (get-internal-real-time)))
    (maphash (lambda (type table)
               (declare (ignore table))
               (when (%structure type) (incf types))
               (incf invariants (length (%invariants type))))
             (tenant-types *tenant*))
    (maphash (lambda (url file)
               (declare (ignore file))
               (when (%structure-by-url url) (incf canonicals)))
             (%canonical-index))
    (format t "~&[validate] ~a: pre-seeded ~d type~:p, ~d canonical~:p, ~
               ~d invariant~:p in ~,1fs~%"
            (tenant-name *tenant*) types canonicals invariants
            (/ (- (get-internal-real-time) start)
               internal-time-units-per-second))))
