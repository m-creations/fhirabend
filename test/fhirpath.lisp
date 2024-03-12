;;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:fhirabend/test)

(in-suite fhirabend-tests)

(defparameter *fp-patient*
  (jaysimd:parse "{\"resourceType\":\"Patient\",
    \"name\":[{\"family\":\"Chalmers\",\"given\":[\"Peter\",\"James\"]},
             {\"family\":\"Windsor\",\"given\":[\"Pete\"]}],
    \"birthDate\":\"1974-12-25\",
    \"active\":true,
    \"deceasedBoolean\":false,
    \"contact\":[{\"name\":{\"family\":\"du Marche\"}}],
    \"extension\":[{\"url\":\"http://x.org/flavour\",\"valueString\":\"plain\"}]}"))

(defun fp (expression)
  (mapcar #'fhirabend::fp->json
          (fhirabend::fhirpath-eval expression *fp-patient*)))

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
  (is (equal '() (fp "5 'mg' = 5 'kg'")))
  (is (equal '(t) (fp "descendants().count() > 8")))
  ;; errors: unknown function is a named condition, cached compile
  ;; still works after
  (is (null (ignore-errors (fp "name.frobnicate()"))))
  (is (equal '(t) (fp "name.exists()"))))
