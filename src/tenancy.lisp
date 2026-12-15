;;; SPDX-FileCopyrightText: © 2024 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:fhirabend)

(defvar *tenants-dir*
  (asdf:system-relative-pathname "fhirabend" "config/tenants/"))

(defvar *tenants* (make-hash-table :test #'equal))

(defvar *default-tenant-name* "r4")

(defvar *tenant* nil)

(defvar *schema* "r4")

(defvar *resource-types* nil)

(defvar *search-param-registry* nil)

(defvar *search-path-types* nil)

(defvar *patient-compartment* nil)

(defvar *public-url* nil)

(defstruct tenant
  (name nil :type string)
  (schema nil :type string)
  (prefix nil :type string)             ; URL prefix, e.g. "/examplelab"
  base-url
  fhir-version
  (packages '())                        ; ((name . version) ...), core first
  directory
  types                                 ; hash type -> table
  search-params                         ; hash (base . code) -> entry
  ;; hash (base . path) -> element types of each token, uri and
  ;; reference path; NIL (unresolved) compiles to every shape
  search-path-types
  compartment                           ; hash type -> params
  term-index
  (rbac-roles (make-hash-table :test #'equal))
  (rbac-tokens (make-hash-table :test #'equal))
  (rbac-plans (make-hash-table :test #'equal))
  ;; parsed auth.json (issuer config + CORS allowlist) or NIL
  auth
  ;; embedded authorisation server, NIL without a clients.json:
  ;; clients is the parsed file, as the compiled cl-sesame issuer
  clients
  as
  ;; write-gate reporting mode, :collect or :fail-fast
  (validation-mode :collect)
  ;; versionless terminology answering over incomparable versions:
  ;; :strict (412) or :prefer-latest-loaded; pins: url -> version
  (term-version-preference :strict)
  term-version-pins
  ;; canonical urls of the CodeSystems this tenant owns and may
  ;; append concepts to
  owned-systems
  ;; JWT bearer -> (universal-exp . launch-patient), the
  ;; eviction/context record beside the rbac-tokens entry
  (jwt-meta (make-hash-table :test #'equal))
  ;; JWT bearer -> the token's subject (JWT sub claim or embedded
  ;; AS username), for audit records; swept with jwt-meta
  (jwt-subs (make-hash-table :test #'equal))
  ;; uri -> the handlers.json registration of one workflow
  ;; handler, NIL when the tenant registers none
  handlers
  ;; resource type -> WF-TYPE, compiled from the tenant's
  ;; PlanDefinitions; NIL means no data triggers
  workflow
  ;; "plan-url|action-id" -> the compiled action a firing timer
  ;; targets
  workflow-actions
  capability)

(defun %effective-tenant ()
  (or *tenant* (gethash *default-tenant-name* *tenants*)))

(defun %require-effective-tenant ()
  (or (%effective-tenant)
      (error "no tenant is wired - call START or TENANT-RELOAD ~
              first (LOAD-TENANTS alone does not fill *TENANTS*)")))

(defmacro with-tenant ((tenant) &body body)
  `(let* ((*tenant* ,tenant)
          (*schema* (tenant-schema *tenant*))
          (*resource-types* (tenant-types *tenant*))
          (*search-param-registry* (tenant-search-params *tenant*))
          (*search-path-types* (tenant-search-path-types *tenant*))
          (*patient-compartment* (tenant-compartment *tenant*))
          (*public-url* (tenant-base-url *tenant*)))
     ,@body))

(defun %qtable (table)
  (format nil "~a.\"~a\"" *schema* table))

(defun %resource-table (resource-type)
  (or (gethash resource-type *resource-types*)
      (error "unknown FHIR resource type: ~a" resource-type)))

(defun %read-json-file (path)
  (jaysimd:parse (uiop:read-file-string path)))

(defun %package-meta-file (entry)
  (or (probe-file (merge-pathnames "package.json" entry))
      (probe-file (merge-pathnames "package/package.json" entry))))

(defun %package-content-dir (entry)
  (when (%package-meta-file entry)
    (let ((nested (probe-file (merge-pathnames "package/" entry))))
      (or nested entry))))

(defun %package-meta (entry)
  (let ((meta (%read-json-file (%package-meta-file entry))))
    (values (gethash "name" meta)
            (gethash "version" meta)
            (let ((versions (or (gethash "fhirVersions" meta)
                                (gethash "fhir-version-list" meta))))
              (if (and (vectorp versions) (plusp (length versions)))
                  (aref versions 0)
                  (gethash "fhirVersion" meta))))))

(defun %core-package-p (name)
  (and name
       (cl-ppcre:scan "^hl7\\.fhir\\.r[0-9]+b?\\.core$" name)
       t))

(defun %package-files (content-dir resource-type)
  (let ((index (probe-file (merge-pathnames ".index.json" content-dir))))
    (if index
        (loop for entry across (gethash "files" (%read-json-file index))
              when (equal resource-type (gethash "resourceType" entry))
                collect (merge-pathnames (gethash "filename" entry)
                                         content-dir))
        (directory (merge-pathnames
                    (format nil "~a-*.json" resource-type)
                    content-dir)))))

(defun %sp-strip-where-resolve (part)
  (loop with marker = ".where(resolve() is "
        for pos = (search marker part)
        while pos
        do (let ((close (position #\) part :start (+ pos (length marker)))))
             (unless close (return part))
             (setf part (concatenate 'string
                                     (subseq part 0 pos)
                                     (subseq part (1+ close)))))
        finally (return part)))

(defun %capitalize-first (string)
  (if (zerop (length string))
      string
      (concatenate 'string (string (char-upcase (char string 0)))
                   (subseq string 1))))

(defun %sp-usable-path (part base)
  (let ((part (string-trim " " part)))
    (setf part (%sp-strip-where-resolve part))
    ;; R4 choice cast "(X as Y)" -> XY
    (let ((as-pos (search " as " part)))
      (when (and as-pos
                 (plusp (length part))
                 (char= (char part 0) #\()
                 (char= (char part (1- (length part))) #\)))
        (let ((inner (string-trim " " (subseq part 1 as-pos)))
              (cast (string-trim " " (subseq part (+ as-pos 4)
                                             (1- (length part))))))
          (setf part (concatenate 'string inner
                                  (%capitalize-first cast))))))
    ;; R5 choice cast "X.ofType(Y)" (sometimes parenthesized)
    (when (and (>= (length part) 2)
               (char= (char part 0) #\()
               (char= (char part (1- (length part))) #\))
               (not (find #\( part :start 1 :end (1- (length part)))))
      (setf part (subseq part 1 (1- (length part)))))
    ;; R5 "X.ofType(Y)" and the ".as(Y)" spelling a composite's
    ;; component expression uses, which are the same cast
    (dolist (marker '(".ofType(" ".as("))
      (let ((of-pos (search marker part)))
        (when (and of-pos
                   (plusp (length part))
                   (char= (char part (1- (length part))) #\)))
          (let ((cast (subseq part (+ of-pos (length marker))
                              (1- (length part)))))
            (when (every #'alphanumericp cast)
              (setf part (concatenate 'string (subseq part 0 of-pos)
                                      (%capitalize-first cast))))))))
    (when (and (plusp (length part))
               (every (lambda (ch) (or (alphanumericp ch) (char= ch #\.)))
                      part)
               (> (length part) (1+ (length base)))
               (string= base part :end2 (length base))
               (char= #\. (char part (length base))))
      (subseq part (1+ (length base))))))

(defparameter +resource-search-parameters+ '("_tag"))

(defparameter *supported-search-types*
  '("string" "token" "date" "number" "reference" "uri"
    "quantity" "composite"))

(defun %suffixp (suffix string)
  (let ((n (- (length string) (length suffix))))
    (and (plusp n) (string= suffix string :start2 n))))

(defun %sp-join (root path)
  (if (zerop (length root))
      path
      (concatenate 'string root "." path)))

(defun %sp-payload-entries (sp)
  (let ((ptype (gethash "type" sp))
        (expression (gethash "expression" sp)))
    (when (and (not (eq t (gethash "experimental" sp)))
               (member ptype *supported-search-types* :test #'equal)
               (not (equal ptype "composite"))
               expression)
      (loop for base across (or (gethash "base" sp) #())
            for paths = (let ((acc '()))
                          (dolist (part (%split-string expression #\|)
                                        (nreverse acc))
                            (let ((path (%sp-usable-path part base)))
                              (when (and path
                                         (not (member path acc
                                                      :test #'equal))
                                         (not (and (equal ptype "quantity")
                                                   (%suffixp "SampledData"
                                                             path))))
                                (push path acc)
                                (when (and (equal ptype "date")
                                           (not (search "DateTime" path
                                                        :from-end t)))
                                  (push (concatenate 'string path
                                                     "DateTime")
                                        acc))))))
            when paths
              collect (list base (gethash "code" sp) ptype paths
                            (coerce (or (gethash "target" sp) #())
                                    'list)
                            nil)))))

(defun %sp-relative-paths (expression)
  (let ((acc '()))
    (dolist (part (%split-string expression #\|) (nreverse acc))
      (let ((path (%sp-usable-path (concatenate 'string "X." part) "X")))
        (when (and path (not (member path acc :test #'equal)))
          (push path acc))))))

(defun %sp-composite-entries (sp types-by-url)
  (let ((expression (gethash "expression" sp))
        (components (gethash "component" sp)))
    (when (and (not (eq t (gethash "experimental" sp)))
               expression components)
      (loop for base across (or (gethash "base" sp) #())
            for roots = (let ((acc '()))
                          (dolist (part (%split-string expression #\|)
                                        (nreverse acc))
                            (let* ((part (string-trim " " part))
                                   (path (if (equal part base)
                                             ""
                                             (%sp-usable-path part base))))
                              (when (and path
                                         (not (member path acc
                                                      :test #'equal)))
                                (push path acc)))))
            for comps = (loop for c across components
                              for spec = (gethash (gethash "definition" c)
                                                  types-by-url)
                              for paths = (%sp-relative-paths
                                           (or (gethash "expression" c) ""))
                              do (unless (and spec paths
                                              (member (car spec)
                                                      *supported-search-types*
                                                      :test #'equal)
                                              (not (equal (car spec)
                                                          "composite")))
                                   (return nil))
                              collect (list (car spec) (cdr spec) paths))
            when (and roots comps)
              collect (list base (gethash "code" sp) "composite"
                            (remove-duplicates
                             (loop for root in roots
                                   append (loop for (nil nil paths) in comps
                                                append (mapcar
                                                        (lambda (p)
                                                          (%sp-join root p))
                                                        paths)))
                             :test #'equal :from-end t)
                            '()
                            (list roots comps))))))

(defun %package-model (package-dirs)
  (fhirpath:build-model
   (let ((seen (make-hash-table :test #'equal)) (sds '()))
     (dolist (dir package-dirs (nreverse sds))
       (let ((content (%package-content-dir dir)))
         (when content
           (dolist (file (%package-files content "StructureDefinition"))
             (let* ((sd (ignore-errors (%read-json-file file)))
                    (url (and (hash-table-p sd) (gethash "url" sd))))
               (when (and url (not (gethash url seen)))
                 (setf (gethash url seen) t)
                 (push sd sds))))))))))

(defun %path-type-entries (model params)
  (let ((seen (make-hash-table :test #'equal)) (acc '()))
    (flet ((note (rtype path)
             (let ((key (cons rtype path)))
               (unless (gethash key seen)
                 (setf (gethash key seen) t)
                 (push (list* rtype path
                              (fhirpath:element-types-at-path
                               model (concatenate 'string rtype "." path)))
                       acc)))))
      (dolist (entry params)
        (destructuring-bind (rtype code ptype paths targets
                             &optional components) entry
          (declare (ignore code targets))
          (cond ((member ptype '("token" "uri" "reference")
                         :test #'equal)
                 (dolist (path paths) (note rtype path)))
                ((and (equal ptype "composite") components)
                 (destructuring-bind (roots comps) components
                   (dolist (root roots)
                     (dolist (comp comps)
                       (when (member (first comp)
                                     '("token" "uri" "reference")
                                     :test #'equal)
                         (dolist (path (third comp))
                           (note rtype (%sp-join root path))))))))))))
    (nreverse acc)))

(defun %compile-registry-payload (tenant-name package-dirs)
  (let ((core nil) (igs '()) (packages '()))
    (dolist (dir package-dirs)
      (let ((content (%package-content-dir dir)))
        (unless content
          (error "tenant ~a: ~a is not a FHIR package (no package.json)"
                 tenant-name dir))
        (multiple-value-bind (name version fhir-version)
            (%package-meta dir)
          (if (%core-package-p name)
              (progn
                (when core
                  (error "tenant ~a has more than one core package"
                         tenant-name))
                (setf core (list content name version fhir-version))
                (push (cons name version) packages))
              (progn
                (push (list content name version fhir-version) igs)
                (push (cons name version) packages))))))
    (unless core
      (error "tenant ~a has no hl7.fhir.*.core package" tenant-name))
    (destructuring-bind (core-dir core-name core-version core-fhir) core
      (declare (ignore core-name core-version))
      (let ((types '())
            (params (make-hash-table :test #'equal))
            (types-by-url (make-hash-table :test #'equal))
            (composites '())
            (compartment '()))
        ;; resource types: kind=resource, non-abstract base definitions
        (dolist (path (%package-files core-dir "StructureDefinition"))
          (let ((sd (%read-json-file path)))
            (when (and (equal "resource" (gethash "kind" sd))
                       (not (eq t (gethash "abstract" sd)))
                       (equal "specialization" (gethash "derivation" sd)))
              (push (gethash "name" sd) types))))
        ;; search parameters, core first, IGs on top; composites wait
        ;; for a second pass: a component names its parameter by url
        (flet ((add-entry (entry source)
                 (let* ((key (cons (first entry) (second entry)))
                        (old (gethash key params)))
                   (cond ((null old) (setf (gethash key params) entry))
                         ((equal old entry))
                         ;; IGs republish core parameters narrowed;
                         ;; the first definition stays canonical
                         (t (format t "~&[tenancy] tenant ~a: ~a ~
                                       redefinition of search ~
                                       parameter ~a.~a ignored~%"
                                    tenant-name source (car key)
                                    (cdr key)))))))
          (flet ((add-params (content-dir source)
                   (dolist (path (%package-files content-dir
                                                 "SearchParameter"))
                     (let ((sp (%read-json-file path)))
                       (let ((url (gethash "url" sp)))
                         (when url
                           (setf (gethash url types-by-url)
                                 (cons (gethash "type" sp)
                                       (gethash "code" sp)))))
                       (if (equal "composite" (gethash "type" sp))
                           (push (cons sp source) composites)
                           (dolist (entry (%sp-payload-entries sp))
                             (add-entry entry source)))))))
            (add-params core-dir "core")
            (dolist (ig igs)
              (destructuring-bind (content name version fhir-version) ig
                (declare (ignore version))
                (unless (equal fhir-version core-fhir)
                  (format t "~&[tenancy] warning: tenant ~a IG ~a targets ~
                             FHIR ~a, core is ~a~%"
                          tenant-name name fhir-version core-fhir))
                (add-params content name))))
          (dolist (pair (nreverse composites))
            (dolist (entry (%sp-composite-entries (car pair) types-by-url))
              (add-entry entry (cdr pair)))))
        ;; a parameter the core package defines on Resource belongs
        ;; to every type; the registry is keyed by concrete type
        (dolist (code +resource-search-parameters+)
          (let ((entry (gethash (cons "Resource" code) params)))
            (when entry
              (dolist (type types)
                (unless (gethash (cons type code) params)
                  (setf (gethash (cons type code) params)
                        (cons type (rest entry))))))))
        ;; patient compartment
        (dolist (path (%package-files core-dir "CompartmentDefinition"))
          (let ((cd (%read-json-file path)))
            (when (equal "Patient" (gethash "code" cd))
              (loop for res across (or (gethash "resource" cd) #())
                    do (let ((param (gethash "param" res)))
                         (when (and param (plusp (length param)))
                           (push (cons (gethash "code" res)
                                       (coerce param 'list))
                                 compartment)))))))
        (let ((entries (sort (loop for v being the hash-values
                                     of params
                                   collect v)
                             (lambda (a b)
                               (or (string< (first a) (first b))
                                   (and (string= (first a) (first b))
                                        (string< (second a)
                                                 (second b))))))))
          (list :fhir-version core-fhir
                :packages (nreverse packages)
                :types (sort types #'string<)
                :search-params entries
                :path-types (%path-type-entries
                             (%package-model package-dirs) entries)
                :compartment (sort compartment #'string<
                                   :key #'car)))))))

(defvar *registry-payload* nil)

(defun %tenant-package-dirs (tenant-dir)
  (sort (remove-if-not
         (lambda (entry)
           (let ((name (car (last (pathname-directory entry)))))
             (and (not (char= #\. (char name 0)))
                  (%package-content-dir entry))))
         (uiop:subdirectories tenant-dir))
        #'string< :key #'namestring))

(defparameter +registry-format-version+ 8)

(defun %tenant-fingerprint (package-dirs)
  ;; name#version misses edits inside a package: the json file
  ;; count and newest write date make content changes recompile
  (format nil "format-v~d~%~a ~a~%~{~a~%~}"
          +registry-format-version+
          (lisp-implementation-type) (lisp-implementation-version)
          (sort (mapcar
                 (lambda (dir)
                   (multiple-value-bind (name version) (%package-meta dir)
                     (let ((files (directory
                                   (merge-pathnames
                                    "*.json"
                                    (%package-content-dir dir)))))
                       (format nil "~a#~a|~a|~d|~d" name version
                               (namestring (truename dir))
                               (length files)
                               (reduce #'max files
                                       :key #'file-write-date
                                       :initial-value 0)))))
                 package-dirs)
                #'string<)))

(defun %tenant-registries (tenant-name tenant-dir)
  (let* ((package-dirs (%tenant-package-dirs tenant-dir))
         (compiled-dir (merge-pathnames ".compiled/" tenant-dir))
         (stamp-file (merge-pathnames "stamp" compiled-dir))
         (fasl (merge-pathnames "registries.fasl" compiled-dir))
         (fingerprint (%tenant-fingerprint package-dirs)))
    (unless package-dirs
      (error "tenant ~a: no packages in ~a" tenant-name tenant-dir))
    (if (and (probe-file fasl)
             (probe-file stamp-file)
             (equal fingerprint (uiop:read-file-string stamp-file)))
        (let ((*registry-payload* nil))
          (load fasl)
          (values *registry-payload* nil))
        (let ((payload (%compile-registry-payload tenant-name
                                                  package-dirs)))
          (ensure-directories-exist compiled-dir)
          (let ((source (merge-pathnames "registries.lisp" compiled-dir)))
            (with-open-file (s source :direction :output
                                      :if-exists :supersede)
              (let ((*print-pretty* nil) (*print-readably* t))
                (format s "(in-package :fhirabend)~%")
                (format s "(setf *registry-payload* '~s)~%" payload)))
            (compile-file source :output-file fasl
                                 :verbose nil :print nil))
          (with-open-file (s stamp-file :direction :output
                                        :if-exists :supersede)
            (write-string fingerprint s))
          (format t "~&[tenancy] compiled registries for ~a (~d types, ~
                     ~d search parameters)~%"
                  tenant-name (length (getf payload :types))
                  (length (getf payload :search-params)))
          (values payload t)))))

(defun %valid-tenant-name-p (name)
  (and (plusp (length name))
       (every (lambda (ch)
                (or (char<= #\a ch #\z)
                    (char<= #\0 ch #\9)
                    (char= ch #\_)))
              name)
       (not (member name '("auth" "fhirabend" "public" "fhir")
                    :test #'equal))
       (not (eql 0 (search "pg_" name)))
       (string/= name "information_schema")))

(defun %tenant-schema-name (name)
  (unless (%valid-tenant-name-p name)
    (error "invalid tenant name ~s (lowercase [a-z0-9_], not a ~
            reserved schema)" name))
  name)

(defun %capability-search-params (search-params)
  (let ((by-type (make-hash-table :test #'equal)))
    (dolist (entry search-params)
      (destructuring-bind (base code ptype &rest rest) entry
        (declare (ignore rest))
        (push (cons code ptype) (gethash base by-type))))
    by-type))

(defun %tenant-capability (name fhir-version types packages
                           &optional search-params)
  (with-output-to-string (s)
    (format s "{\"resourceType\":\"CapabilityStatement\",~
               \"status\":\"active\",\"date\":\"2023-05-02\",~
               \"kind\":\"instance\",~
               \"software\":{\"name\":\"FHIRAbend\"},~
               \"implementation\":{\"description\":\"tenant ~a\"},~
               \"fhirVersion\":\"~a\",~
               \"format\":[\"application/fhir+json\",~
                          \"application/fhir+xml\"],~
               \"implementationGuide\":[~{~s~^,~}],~
               \"rest\":[{\"mode\":\"server\",~
               \"interaction\":[{\"code\":\"transaction\"}],\"resource\":["
            (%json-escape name) (%json-escape fhir-version)
            (mapcar (lambda (p) (format nil "~a#~a" (car p) (cdr p)))
                    packages))
    (loop with params = (%capability-search-params search-params)
          for rtype in types
          for i from 0
          ;; declare the terminology operations so clients can discover
          ;; them; GET and POST forms are both served
          for operations = (cond ((equal rtype "CodeSystem")
                                  '("lookup" "validate-code" "subsumes"))
                                 ((equal rtype "ValueSet")
                                  '("expand" "validate-code")))
          do (when (plusp i) (write-char #\, s))
             (format s "{\"type\":\"~a\",\"interaction\":[~
                        {\"code\":\"read\"},{\"code\":\"create\"},~
                        {\"code\":\"update\"},{\"code\":\"delete\"},~
                        {\"code\":\"search-type\"}],~
                        \"searchParam\":[~
                        {\"name\":\"_id\",\"type\":\"token\"},~
                        {\"name\":\"_count\",\"type\":\"number\"}~
                        ~:{,{\"name\":~s,\"type\":~s}~}]~
                        ~@[,\"operation\":[~{~a~^,~}]~]}"
                     rtype
                     (loop for (code . ptype)
                             in (sort (copy-list (gethash rtype params))
                                      #'string< :key #'car)
                           collect (list code ptype))
                     (loop for op in operations
                           collect (format nil "{\"name\":\"~a\",\"definition\":\"http://hl7.org/fhir/OperationDefinition/~a-~a\"}"
                                           op rtype op))))
    (write-string "]}]}" s)))

(defun %read-handler-registrations (name tenant-dir)
  (let ((file (probe-file (merge-pathnames "handlers.json" tenant-dir))))
    (when file
      (let ((table (make-hash-table :test #'equal))
            (handlers (%get (%read-json-file file) "handlers")))
        (loop for entry across (if (and (vectorp handlers)
                                        (not (stringp handlers)))
                                   handlers
                                   #())
              for uri = (%get entry "uri")
              for endpoint = (%get entry "endpoint")
              do (if (and (stringp uri) (stringp endpoint))
                     (setf (gethash uri table) entry)
                     (format t "~&[tenancy] ~a: handlers.json entry ~
                                without a uri and an endpoint - ~
                                skipped~%" name)))
        (when (plusp (hash-table-count table)) table)))))

(defun %build-tenant (name tenant-dir payload base-url)
  (let ((types (make-hash-table :test #'equal))
        (params (make-hash-table :test #'equal))
        (path-types (make-hash-table :test #'equal))
        (compartment (make-hash-table :test #'equal)))
    (dolist (type (getf payload :types))
      (setf (gethash type types) (string-downcase type)))
    (dolist (entry (getf payload :search-params))
      (destructuring-bind (base code ptype paths targets
                           &optional components) entry
        (setf (gethash (cons base code) params)
              (list (intern (string-upcase ptype) :keyword)
                    paths targets components))))
    (dolist (entry (getf payload :path-types))
      (setf (gethash (cons (first entry) (second entry)) path-types)
            (cddr entry)))
    (let ((paths (getf payload :path-types)))
      (format t "~&[tenancy] tenant ~a: ~d of ~d token, uri and ~
                 reference paths typed, ~d unresolved~%"
              name (count-if #'cddr paths) (length paths)
              (count-if-not #'cddr paths)))
    (dolist (entry (getf payload :compartment))
      (setf (gethash (car entry) compartment) (cdr entry)))
    (make-tenant
     :name name
     :schema (%tenant-schema-name name)
     :prefix (format nil "/~a/fhir" name)
     :base-url base-url
     :fhir-version (getf payload :fhir-version)
     :packages (getf payload :packages)
     :directory tenant-dir
     :types types
     :search-params params
     :search-path-types path-types
     :compartment compartment
     ;; optional auth.json beside the packages: absent means the
     ;; JWT path and CORS stay off
     :auth (let ((file (probe-file (merge-pathnames "auth.json"
                                                    tenant-dir))))
             (when file (%read-json-file file)))
     ;; optional clients.json: the OAuth clients of the embedded
     ;; authorisation server; absent means no tokens are issued
     :clients (let ((file (probe-file (merge-pathnames "clients.json"
                                                       tenant-dir))))
                (when file (%read-json-file file)))
     ;; optional validation.json beside the packages:
     ;; {"mode": "collect" | "fail-fast"} for the write gate
     :validation-mode
     (let* ((file (probe-file (merge-pathnames "validation.json"
                                               tenant-dir)))
            (mode (and file (%get (%read-json-file file) "mode"))))
       (cond ((or (null mode) (equal mode "collect")) :collect)
             ((equal mode "fail-fast") :fail-fast)
             (t (format t "~&[tenancy] ~a: unknown validation mode ~
                           ~s, using collect~%" name mode)
                :collect)))
     ;; optional terminology.json: {"versionPreference": "strict" |
     ;; "prefer-latest-loaded", "versionPins": {"<url>": "<version>"}}
     :term-version-preference
     (let* ((file (probe-file (merge-pathnames "terminology.json"
                                               tenant-dir)))
            (pref (and file (%get (%read-json-file file)
                                  "versionPreference"))))
       (cond ((or (null pref) (equal pref "strict")) :strict)
             ((equal pref "prefer-latest-loaded") :prefer-latest-loaded)
             (t (format t "~&[tenancy] ~a: unknown terminology version ~
                           preference ~s, using strict~%" name pref)
                :strict)))
     :term-version-pins
     (let* ((file (probe-file (merge-pathnames "terminology.json"
                                               tenant-dir)))
            (pins (and file (%get (%read-json-file file)
                                  "versionPins"))))
       (when (and (hash-table-p pins) (plusp (hash-table-count pins)))
         pins))
     ;; the same file's "owned-systems" array, the canonical
     ;; urls $add-concept will append to
     :owned-systems
     (let* ((file (probe-file (merge-pathnames "terminology.json"
                                               tenant-dir)))
            (owned (and file (%get (%read-json-file file)
                                   "owned-systems"))))
       (remove-if-not #'stringp (%elements owned)))
     ;; optional handlers.json beside the packages: the only
     ;; addresses the workflow engine will call
     :handlers (%read-handler-registrations name tenant-dir)
     :capability (%tenant-capability name (getf payload :fhir-version)
                                     (getf payload :types)
                                     (getf payload :packages)
                                     (getf payload :search-params)))))

(defun %schema-exists-p (schema)
  (postmodern:with-connection *db-spec*
    (postmodern:query
     "SELECT 1 FROM information_schema.schemata WHERE schema_name = $1"
     schema :single)))

(defun %provision-tenant-schema (tenant)
  (let ((schema (tenant-schema tenant)))
    (if (%schema-exists-p schema)
        nil
        (postmodern:with-connection *db-spec*
          (postmodern:with-transaction ()
            (postmodern:query (format nil "CREATE SCHEMA ~a" schema))
            (loop for table being the hash-values
                    of (tenant-types tenant)
                  do (postmodern:query
                      (format nil "CREATE TABLE ~a.\"~a\" (~
                                     id uuid PRIMARY KEY, ~
                                     version int NOT NULL DEFAULT 1, ~
                                     received timestamptz NOT NULL DEFAULT now(), ~
                                     j jsonb NOT NULL)"
                              schema table))
                     ;; MAIN keeps the document in the heap page,
                     ;; so a predicate recheck reads no TOAST index
                     (postmodern:query
                      (format nil "ALTER TABLE ~a.\"~a\" ALTER COLUMN j ~
                                   SET STORAGE MAIN, ALTER COLUMN j ~
                                   SET COMPRESSION lz4" schema table))
                     ;; meta.versionId and meta.lastUpdated are
                     ;; the row's, not the client's
                     (postmodern:query
                      (format nil "CREATE TRIGGER stamp_meta ~
                                   BEFORE INSERT OR UPDATE ON ~a.\"~a\" ~
                                   FOR EACH ROW EXECUTE FUNCTION ~
                                   fhirabend.stamp_meta()"
                              schema table)))
            (postmodern:query
             (format nil "CREATE TABLE ~a.term_uri (~
                            id serial PRIMARY KEY, ~
                            uri text NOT NULL, ~
                            version text NOT NULL DEFAULT '', ~
                            name text, status text, ~
                            UNIQUE (uri, version))"
                     schema))
            (postmodern:query
             (format nil "CREATE TABLE ~a.term_concept (~
                            system_id integer NOT NULL ~
                              REFERENCES ~a.term_uri(id), ~
                            code text NOT NULL, display text, ~
                            PRIMARY KEY (system_id, code))"
                     schema schema))
            (postmodern:query
             (format nil "CREATE TABLE ~a.term_edge (~
                            system_id integer NOT NULL ~
                              REFERENCES ~a.term_uri(id), ~
                            child_code text NOT NULL, ~
                            parent_code text NOT NULL, ~
                            PRIMARY KEY (system_id, child_code, ~
                                         parent_code))"
                     schema schema))
            (postmodern:query
             (format nil "CREATE TABLE ~a.term_rel (~
                            system_id integer NOT NULL ~
                              REFERENCES ~a.term_uri(id), ~
                            source_code text NOT NULL, ~
                            type_code text NOT NULL, ~
                            target_code text NOT NULL, ~
                            rel_group integer NOT NULL DEFAULT 0, ~
                            PRIMARY KEY (system_id, source_code, ~
                                         type_code, target_code, ~
                                         rel_group))"
                     schema schema))
            (postmodern:query
             (format nil "CREATE TABLE ~a.term_refset (~
                            system_id integer NOT NULL ~
                              REFERENCES ~a.term_uri(id), ~
                            refset_code text NOT NULL, ~
                            member_code text NOT NULL, ~
                            PRIMARY KEY (system_id, refset_code, ~
                                         member_code))"
                     schema schema))
            (%term-property-ddl schema)
            (%term-designation-ddl schema)
            ;; the workflow event log
            (%workflow-event-ddl schema))
          (format t "~&[tenancy] provisioned schema ~a~%" schema)
          t))))

(defun %ensure-canonical-ddl (tenant)
  (let ((schema (tenant-schema tenant)))
    (postmodern:with-connection *db-spec*
      (postmodern:query
       (format nil "ALTER TABLE ~a.term_uri ~
                    ADD COLUMN IF NOT EXISTS version text NOT NULL DEFAULT '', ~
                    ADD COLUMN IF NOT EXISTS status text" schema))
      (unless (postmodern:query
               "SELECT 1 FROM pg_constraint
                WHERE conname = 'term_uri_uri_version_key'
                  AND connamespace = $1::regnamespace"
               schema :single)
        ;; the inline UNIQUE has a schema-dependent name; only older
        ;; schemas lack the pair constraint
        (postmodern:query
         (format nil "ALTER TABLE ~a.term_uri ~
                      DROP CONSTRAINT IF EXISTS uri_uri_key, ~
                      DROP CONSTRAINT IF EXISTS term_uri_uri_key" schema))
        (postmodern:query
         (format nil "UPDATE ~a.term_uri u ~
                        SET version = COALESCE(cs.j->>'version', ''), ~
                            status  = cs.j->>'status' ~
                       FROM ~a.\"~a\" cs ~
                      WHERE cs.j->>'url' = u.uri"
                 schema schema
                 (or (gethash "CodeSystem" (tenant-types tenant))
                     "codesystem")))
        (postmodern:query
         (format nil "ALTER TABLE ~a.term_uri ~
                      ADD CONSTRAINT term_uri_uri_version_key ~
                      UNIQUE (uri, version)" schema)))
      (loop for (nil . table) in (with-tenant (tenant)
                                   (%canonical-tables))
            do (postmodern:query
                (format nil "CREATE UNIQUE INDEX IF NOT EXISTS ~
                               \"~a_canonical_uniq\" ~
                             ON ~a.\"~a\" ((j->>'url'), ~
                               (COALESCE(j->>'version',''))) ~
                             WHERE j->>'url' IS NOT NULL"
                        table schema table)))
      ;; is-a edges live in term_edge; older schemas migrate their
      ;; parent_code column into it
      (postmodern:query
       (format nil "CREATE TABLE IF NOT EXISTS ~a.term_edge (~
                      system_id integer NOT NULL ~
                        REFERENCES ~a.term_uri(id), ~
                      child_code text NOT NULL, ~
                      parent_code text NOT NULL, ~
                      PRIMARY KEY (system_id, child_code, ~
                                   parent_code))"
               schema schema))
      (when (postmodern:query
             "SELECT 1 FROM information_schema.columns
              WHERE table_schema = $1 AND table_name = 'term_concept'
                AND column_name = 'parent_code'"
             schema :single)
        (postmodern:query
         (format nil "INSERT INTO ~a.term_edge ~
                        (system_id, child_code, parent_code) ~
                      SELECT system_id, code, parent_code ~
                        FROM ~a.term_concept ~
                       WHERE parent_code IS NOT NULL ~
                      ON CONFLICT DO NOTHING" schema schema))
        (postmodern:query
         (format nil "ALTER TABLE ~a.term_concept ~
                      DROP COLUMN parent_code" schema)))
      ;; attribute relationships and refset members
      (postmodern:query
       (format nil "CREATE TABLE IF NOT EXISTS ~a.term_rel (~
                      system_id integer NOT NULL ~
                        REFERENCES ~a.term_uri(id), ~
                      source_code text NOT NULL, ~
                      type_code text NOT NULL, ~
                      target_code text NOT NULL, ~
                      rel_group integer NOT NULL DEFAULT 0, ~
                      PRIMARY KEY (system_id, source_code, type_code, ~
                                   target_code, rel_group))"
               schema schema))
      (postmodern:query
       (format nil "CREATE TABLE IF NOT EXISTS ~a.term_refset (~
                      system_id integer NOT NULL ~
                        REFERENCES ~a.term_uri(id), ~
                      refset_code text NOT NULL, ~
                      member_code text NOT NULL, ~
                      PRIMARY KEY (system_id, refset_code, ~
                                   member_code))"
               schema schema))
      (%term-property-ddl schema)
      (%term-designation-ddl schema)
      ;; the workflow event log
      (%workflow-event-ddl schema))))

(defun %load-ig-content (tenant)
  (let ((loaded 0) (refused 0))
    (postmodern:with-connection *db-spec*
      (dolist (dir (%tenant-package-dirs (tenant-directory tenant)))
        (let ((content (%package-content-dir dir)))
          (multiple-value-bind (name version) (%package-meta dir)
            (declare (ignore version))
            (unless (%core-package-p name)
              (postmodern:with-transaction ()
                (dolist (path (directory (merge-pathnames "*.json"
                                                          content)))
                  (unless (member (pathname-name path)
                                  '("package" ".index") :test #'equal)
                    (let* ((doc (jaysimd:parse-document
                                 (uiop:read-file-string path)))
                           (root (jaysimd:document-root doc))
                           (rtype (%resource-type root))
                           (table (and rtype
                                       (gethash rtype
                                                *resource-types*))))
                      (when table
                        (let ((url (%string-member root "url"))
                              (id (%v4-uuid))
                              (fault (when (equal rtype "ValueSet")
                                       (%compose-filter-fault root))))
                         (when fault
                           (incf refused)
                           (format *error-output*
                                   "~&[tenancy] ~a: refused ~a ~a - ~a~%"
                                   (tenant-name tenant) rtype
                                   (or url (pathname-name path)) fault))
                         (unless fault
                          (when url
                            (postmodern:query
                             (format nil "DELETE FROM ~a ~
                                          WHERE j->>'url' = $1"
                                     (%qtable table))
                             url))
                          (jaysimd:json-set root "id" id)
                          (postmodern:query
                           (format nil "INSERT INTO ~a (id, j) ~
                                        VALUES ($1, binary_jsonb($2))"
                                   (%qtable table))
                           id (jaysimd:serialize-jsonb doc))
                          (incf loaded)))))))))))))
    (when (plusp loaded)
      (format t "~&[tenancy] ~a: loaded ~d IG resources~@[, refused ~d~]~%"
              (tenant-name tenant) loaded (and (plusp refused) refused)))
    loaded))

(defun %bootstrap-tenants-dir ()
  (unless (probe-file *tenants-dir*)
    (let ((cache (probe-file
                  (merge-pathnames ".fhir/packages/hl7.fhir.r4.core#4.0.1/"
                                   (user-homedir-pathname))))
          (target (merge-pathnames "r4/" *tenants-dir*)))
      (unless cache
        (error "~a does not exist and there is no
~~/.fhir/packages/hl7.fhir.r4.core#4.0.1 to bootstrap from.
Create <tenants-dir>/<name>/ with the tenant's FHIR packages
(directories or symlinks)." *tenants-dir*))
      (ensure-directories-exist target)
      (uiop:run-program
       (list "ln" "-s" (namestring cache)
             (namestring (merge-pathnames "fhir-4.0.1" target))))
      (format t "~&[tenancy] bootstrapped ~a -> ~a~%" target cache))))

(defvar *wired-port* nil)

(defun %public-origin (port)
  (or (uiop:getenv "FHIRABEND_PUBLIC_ORIGIN")
      (format nil "http://localhost:~d" port)))

(defun %tenant-base-url (name port)
  ;; the default tenant's base is /fhir, every other tenant's
  ;; /<name>/fhir
  (format nil "~a~a" (%public-origin port)
          (if (equal name *default-tenant-name*)
              "/fhir"
              (format nil "/~a/fhir" name))))

(defun %request-base-url (prefix)
  (format nil "~a~a" (%public-origin (or *wired-port* *http-port*))
          prefix))

(defun load-tenants (&key (port *http-port*))
  (loop for dir in (uiop:subdirectories *tenants-dir*)
        for name = (car (last (pathname-directory dir)))
        for skip = (cond ((not (%valid-tenant-name-p name))
                          "not a tenant name (staging?)")
                         ((null (%tenant-package-dirs dir))
                          "no packages yet"))
        if skip
          do (unless (char= #\. (char name 0))
               (format t "~&[tenancy] skipping ~a: ~a~%" name skip))
        else
          collect (multiple-value-bind (payload fresh)
                      (%tenant-registries name dir)
                    (cons (%build-tenant name dir payload
                                         (%tenant-base-url name port))
                          fresh))))

(defun %wire-tenant (tenant fresh)
  ;; opt-in SearchParameter fidelity sweep
  (when *check-search-fidelity*
    (with-tenant (tenant) (search-fidelity-report)))
  ;; compile the embedded authorisation server here, so a missing
  ;; or unreadable signing key fails at startup
  (setf (tenant-as tenant) (%wire-embedded-as tenant))
  (let ((new-schema (%provision-tenant-schema tenant)))
    (%ensure-canonical-ddl tenant)
    (when (or fresh new-schema)
      (with-tenant (tenant)
        (%load-ig-content tenant))))
  ;; warm the validation caches so no request pays a first compile
  (when *validate-writes*
    (with-tenant (tenant) (preseed-validation-caches)))
  ;; compile the stored PlanDefinitions into the trigger registry
  (%build-workflow-registry tenant)
  (setf (gethash (tenant-name tenant) *tenants*) tenant)
  tenant)

(defun %wire-tenants (port)
  (setf *wired-port* port)
  (let ((pairs (load-tenants :port port)))
    (unless pairs
      (error "no tenants in ~a" *tenants-dir*))
    (unless (find *default-tenant-name* pairs
                  :key (lambda (pair) (tenant-name (car pair)))
                  :test #'equal)
      (setf *default-tenant-name* (tenant-name (car (first pairs)))))
    ;; drop tenants whose directory disappeared; the schema stays
    (loop for name being the hash-keys of *tenants*
          unless (find name pairs
                       :key (lambda (pair) (tenant-name (car pair)))
                       :test #'equal)
            do (remhash name *tenants*)
               (format t "~&[tenancy] unwired ~a (directory gone; ~
                          schema kept)~%" name))
    (dolist (pair pairs)
      (%wire-tenant (car pair) (cdr pair)))
    (let ((default (gethash *default-tenant-name* *tenants*)))
      (setf *resource-types* (tenant-types default)
            *search-param-registry* (tenant-search-params default)
            *search-path-types* (tenant-search-path-types default)
            *patient-compartment* (tenant-compartment default)
            *schema* (tenant-schema default))
      (unless *public-url*
        (setf *public-url* (tenant-base-url default))))
    *tenants*))

(defun tenant-reload ()
  (%wire-tenants (or *wired-port* *http-port*))
  (loop for tenant being the hash-values of *tenants*
        do (with-tenant (tenant) (compile-terminology)))
  (when *rbac* (rbac-reload))
  (hash-table-count *tenants*))

(defun install-tenant (name tgz-octets &key core)
  (%tenant-schema-name name)
  (when (gethash name *tenants*)
    (fhir-error 409 "tenant ~a already exists" name))
  (when (and core
             (or (find #\/ core) (search ".." core)))
    (fhir-error 400 "invalid core package reference ~a" core))
  (let* ((staging (merge-pathnames (format nil "~a.staging/" name)
                                   *tenants-dir*))
         (final (merge-pathnames (format nil "~a/" name) *tenants-dir*))
         (tgz (merge-pathnames (format nil "~a.staging.tgz" name)
                               *tenants-dir*)))
    (when (probe-file final)
      (fhir-error 409 "tenant directory ~a already exists" name))
    (when (probe-file staging)
      (uiop:delete-directory-tree staging :validate t))
    (ensure-directories-exist staging)
    (with-open-file (s tgz :direction :output
                           :element-type '(unsigned-byte 8)
                           :if-exists :supersede)
      (write-sequence tgz-octets s))
    (unwind-protect
         (uiop:run-program (list "tar" "xzf" (namestring tgz)
                                 "-C" (namestring staging)))
      (delete-file tgz))
    (unless (find-if (lambda (dir)
                       (multiple-value-bind (pkg-name) (%package-meta dir)
                         (%core-package-p pkg-name)))
                     (%tenant-package-dirs staging))
      (let ((store (and core
                        (probe-file
                         (merge-pathnames
                          (format nil ".fhir/packages/~a/" core)
                          (user-homedir-pathname))))))
        (unless store
          (uiop:delete-directory-tree staging :validate t)
          (fhir-error 400 "tarball has no core package and core=~a ~
                           is not in the local package store" core))
        (uiop:run-program
         (list "ln" "-s" (namestring store)
               (namestring (merge-pathnames "core" staging))))))
    (uiop:run-program (list "mv" (namestring staging)
                            (namestring final)))
    (multiple-value-bind (payload fresh) (%tenant-registries name final)
      (let ((tenant (%build-tenant
                     name final payload
                     (%tenant-base-url name (or *wired-port*
                                                *http-port*)))))
        (%wire-tenant tenant fresh)
        (with-tenant (tenant)
          (compile-terminology)
          (when *rbac* (%rbac-reload-tenant tenant)))
        tenant))))
