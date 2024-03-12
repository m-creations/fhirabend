;;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:fhirabend)

(defvar *validate-writes* nil)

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
        (environment (make-hash-table :test #'equal)))
    (setf (gethash "resource" environment) (list resource)
          (gethash "context" environment) (list resource)
          (gethash "rootResource" environment) (list resource))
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
                         collect (list (%invariant-key invariant)
                                       (%invariant-severity invariant)
                                       (%invariant-human invariant)
                                       (%invariant-path invariant))))))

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

(defun %maybe-validate-write (rtype body)
  (when *validate-writes*
    (let* ((resource (jaysimd:parse body))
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
