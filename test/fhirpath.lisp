;;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:fhirabend/test)

(in-suite fhirabend-tests)

(defparameter *fp-patient-source*
  "{\"resourceType\":\"Patient\",
    \"name\":[{\"family\":\"Chalmers\",\"given\":[\"Peter\",\"James\"]},
             {\"family\":\"Windsor\",\"given\":[\"Pete\"]}],
    \"birthDate\":\"1974-12-25\",
    \"active\":true,
    \"deceasedBoolean\":false,
    \"contact\":[{\"name\":{\"family\":\"du Marche\"}}],
    \"extension\":[{\"url\":\"http://x.org/flavour\",\"valueString\":\"plain\"}]}")

(defparameter *fp-patient* (jaysimd:parse *fp-patient-source*))

(defparameter *fp-patient-document*
  (jaysimd:document-root
   (jaysimd:parse-document *fp-patient-source*)))

(defun fp (expression)
  (let ((eager (mapcar #'fhirabend::fp->json
                       (fhirabend::fhirpath-eval expression
                                                 *fp-patient*)))
        (tape (mapcar #'fhirabend::fp->json
                      (fhirabend::fhirpath-eval
                       expression *fp-patient-document*))))
    (is (and (= (length eager) (length tape))
             (every #'fhirabend::%fp-deep-equal eager tape))
        "representation divergence for ~s: eager ~s, tape ~s"
        expression eager tape)
    eager))

(deftest test-fhirpath-engine ()
  ;; navigation
  (is (equal '("Chalmers" "Windsor") (fp "name.family")))
  (is (equal '("Peter" "James" "Pete") (fp "name.given")))
  (is (equal '("Chalmers") (fp "name[0].family")))
  (is (equal '("Pete") (fp "name.where(family = 'Windsor').given")))
  (is (equal '("1974-12-25") (fp "Patient.birthDate")))
  ;; choice elements: exact key absent, prefixed key found; false
  ;; survives as an item
  (is (equal '(nil) (fp "deceased")))
  (is (equal '(t) (fp "deceased.exists()")))
  ;; booleans, three-valued logic, empty propagation
  (is (equal '(t) (fp "active and deceasedBoolean.not()")))
  (is (equal '() (fp "{} and true")))
  (is (equal '(nil) (fp "{} and false")))
  (is (equal '(t) (fp "{} or true")))
  (is (equal '() (fp "{} or false")))
  (is (equal '() (fp "{} = {}")))
  (is (equal '() (fp "1 = {}")))
  ;; left true -> the right operand's boolean: empty stays empty
  (is (equal '() (fp "true implies {}")))
  (is (equal '(t) (fp "false implies false")))
  (is (equal '(nil) (fp "true implies false")))
  (is (equal '() (fp "{}.not()")))
  ;; arithmetic and precedence
  (is (equal '(7) (fp "1 + 2 * 3")))
  (is (equal '(9) (fp "(1 + 2) * 3")))
  (is (equal '(3) (fp "10 div 3")))
  (is (equal '(1) (fp "10 mod 3")))
  (is (equal (list 2.5d0) (fp "10 / 4")))
  (is (equal '() (fp "1 / 0")))
  (is (equal '(-4) (fp "-4")))
  ;; strings
  (is (equal '("ab") (fp "'a' + 'b'")))
  (is (equal '("a") (fp "'a' & {}")))
  (is (equal '("bc") (fp "'abc'.substring(1,2)")))
  (is (equal '("ABC") (fp "'abc'.upper()")))
  (is (equal '(t) (fp "'hello'.matches('^h.*o$')")))
  (is (equal '("h-llo") (fp "'hello'.replace('e','-')")))
  (is (equal '(t) (fp "'a,b'.contains(',')")))
  (is (equal '(5) (fp "'hello'.length()")))
  (is (equal '(t) (fp "'hello'.startsWith('he')")))
  ;; collections
  (is (equal '("Peter") (fp "name.given.first()")))
  (is (equal '("James" "Pete") (fp "name.given.tail()")))
  (is (equal '("James") (fp "name.given.skip(1).take(1)")))
  (is (equal '(3) (fp "name.given.count()")))
  (is (equal '(t) (fp "name.given.isDistinct()")))
  (is (equal '("Chalmers" "Windsor")
             (fp "{} | name.family | name.family")))
  (is (equal '(t) (fp "'Pete' in name.given")))
  (is (equal '(t) (fp "name.given contains 'James'")))
  (is (equal '("Peter" "James")
             (fp "name.given.where($this.length() > 4)")))
  (is (equal '("Peter" "Pete") (fp "name.select(given.first())")))
  (is (equal '(t) (fp "name.all(family.exists())")))
  ;; types
  (is (equal '(t) (fp "birthDate is string")))
  (is (equal '(t) (fp "1 is Integer")))
  (is (equal '(1) (fp "(1 | 'x').ofType(Integer)")))
  ;; conversion and conditionals
  (is (equal '("yes") (fp "iif(active, 'yes', 'no')")))
  (is (equal '(42) (fp "'42'.toInteger()")))
  (is (equal '("42") (fp "42.toString()")))
  ;; environment, extensions, temporals, quantities
  (is (equal '("Patient") (fp "%resource.resourceType")))
  (is (equal '("plain")
             (fp "extension('http://x.org/flavour').valueString")))
  (is (equal '(t) (fp "@1974-12-25 = birthDate.toString()")))
  (is (equal '() (fp "@1974-12 = @1974-12-25")))
  (is (equal '(t) (fp "birthDate < today().toString()")))
  (is (equal '(t) (fp "5 'mg' = 5 'mg'")))
  ;; mg and kg are commensurable: definite inequality, not unknown
  (is (equal '(nil) (fp "5 'mg' = 5 'kg'")))
  (is (equal '() (fp "5 'mg' = 5 'mol'")))
  (is (equal '(t) (fp "descendants().count() > 8")))
  ;; errors: unknown function is a named condition, cached compile
  ;; still works after
  (is (null (ignore-errors (fp "name.frobnicate()"))))
  (is (equal '(t) (fp "name.exists()"))))

(defparameter *fhirpath-cases-dir*
  (asdf:system-relative-pathname "fhirabend"
                                 "test/fixtures/fhirpath-cases/"))

(defvar *fhirpath-spec-skips* (make-hash-table :test #'equal))

(defun %spec-skip (reason &rest keys)
  (dolist (key keys)
    (setf (gethash key *fhirpath-spec-skips*) reason)))

(%spec-skip "extensions on valued primitives need wrapper items"
            "6.3_types :: ** Extension.valueString is string"
            "6.3_types :: ** Extension.url is System.String")
(%spec-skip "DSTU2 model typing (untyped engine, R4-only server)"
            "6.3_types :: ** Check if the nested nodes in the DSTU2 model are of the correct type")
(%spec-skip "UCUM annum/calendar-year exact conversion factors (future UCUM ADR)"
            "6.6_math :: ** Changing the places of the terms may change the sum because of the year/month conversion factor")

(defun %spec-case-key (file-name test)
  (format nil "~a :: ~a" file-name (gethash "desc" test)))

(defun %spec-item-equal (g e)
  (cond
    ((and (numberp g) (numberp e))
     (or (= g e)
         (and (or (floatp g) (floatp e))
              (< (abs (- g e))
                 (* 1d-12 (max 1 (abs e)))))))
    ((and (stringp e) (integerp g))
     (equal e (format nil "~d" g)))
    ((and (stringp e) (hash-table-p g)
          (gethash "unit" g) (gethash "value" g))
     (let* ((v (gethash "value" g)) (u (gethash "unit" g))
            (vs (if (floatp v) (format nil "~f" v)
                    (format nil "~a" v))))
       (or (equal e (format nil "~a ~a" vs u))
           (equal e (format nil "~a '~a'" vs u)))))
    (t (fhirabend::%fp-deep-equal g e))))

(defun %spec-expected-equal (got expected)
  (and (= (length got) (length expected))
       (every #'%spec-item-equal got expected)))

(defun run-fhirpath-spec-cases (&key report (representation :eager))
  (let ((resources (make-hash-table :test #'equal))
        (passed 0) (failed 0) (skipped 0) (skip-passes 0)
        (failing '()) (unexpected-skip-passes '()))
    (flet ((input-for (test subject document)
             (let ((file (gethash "inputfile" test)))
               (cond
                 (file
                  (or (gethash file resources)
                      (setf (gethash file resources)
                            (let ((text (uiop:read-file-string
                                         (merge-pathnames
                                          (format nil "resources/~a"
                                                  file)
                                          *fhirpath-cases-dir*))))
                              (if (eq representation :document)
                                  (jaysimd:document-root
                                   (jaysimd:parse-document text))
                                  (jaysimd:parse text))))))
                 ((eq representation :document)
                  (let ((node (jaysimd:json-get document "subject")))
                    (and node (fhirabend::%fp-normal node))))
                 (t subject)))))
      (dolist (case-file (directory (merge-pathnames
                                     "*.json" *fhirpath-cases-dir*)))
        (let* ((doc (jaysimd:parse (uiop:read-file-string case-file)))
               (document (and (eq representation :document)
                              (jaysimd:document-root
                               (jaysimd:parse-document
                                (uiop:read-file-string case-file)))))
               (name (pathname-name case-file))
               (subject (gethash "subject" doc)))
          (loop
            for test across (or (gethash "tests" doc) #())
            for expression = (gethash "expression" test)
            do (when (and expression
                          ;; expression may be a list of variants; take strings only
                          (stringp expression)
                          (not (eq t (gethash "disable" test))))
                 (let* ((key (%spec-case-key name test))
                        (skip (gethash key *fhirpath-spec-skips*))
                        (expect-error (gethash "error" test))
                        (expected (gethash "result" test))
                        (outcome
                          (handler-case
                              ;; null-valued primitives serialise as nothing, as in fhirpath.js
                              (loop for item
                                      in (fhirabend::fhirpath-eval
                                          expression
                                          (input-for test subject
                                                     document))
                                    unless (or (eq item :null)
                                               (fhirabend::%fp-primitive-shell-p
                                                item))
                                      collect (fhirabend::fp->json
                                               item))
                            (error () :error)))
                        (ok (if (eq t expect-error)
                                (eq outcome :error)
                                (and (not (eq outcome :error))
                                     (%spec-expected-equal
                                      outcome
                                      (coerce (or expected #())
                                              'list))))))
                   (cond
                     ((and skip ok)
                      (incf skip-passes)
                      (push key unexpected-skip-passes))
                     (skip (incf skipped))
                     (ok (incf passed))
                     (t (incf failed)
                        (push key failing)
                        (when report
                          (format t "~&FAILCASE ~a~%  expr: ~s~%  ~
                                     want: ~s~@[ (error)~*~] ~
                                     got: ~s~%"
                                  key expression
                                  (and expected
                                       (coerce expected 'list))
                                  (eq t expect-error)
                                  outcome)))))))))
      (when report
        (dolist (key unexpected-skip-passes)
          (format t "~&SKIPPASS ~a~%" key))
        (format t "~&SPEC ~d passed, ~d failed, ~d skipped, ~
                   ~d skip-passes~%"
                passed failed skipped skip-passes))
      (values passed failed skipped skip-passes
              (nreverse failing)))))

(deftest test-fhirpath-spec-cases ()
  ;; the gold standard runs once per representation: eager values
  ;; and document nodes
  (dolist (representation '(:eager :document))
    (multiple-value-bind (passed failed skipped skip-passes)
        (run-fhirpath-spec-cases :representation representation)
      (is (plusp passed))
      (is (zerop failed)
          "spec failures under the ~s representation" representation)
      (is (zerop skip-passes))
      (format t "~&[fhirpath-spec ~a] ~d passed, ~d skipped~%"
              representation passed skipped))))
