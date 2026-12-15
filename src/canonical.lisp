;;; SPDX-FileCopyrightText: © 2024 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:fhirabend)

(defparameter +canonical-types+
  '("ActivityDefinition" "ActorDefinition" "CapabilityStatement"
    "ChargeItemDefinition" "Citation" "CodeSystem"
    "CompartmentDefinition" "ConceptMap" "ConditionDefinition"
    "EventDefinition" "Evidence" "EvidenceReport" "EvidenceVariable"
    "ExampleScenario" "GraphDefinition" "ImplementationGuide"
    "Library" "Measure" "MessageDefinition" "NamingSystem"
    "ObservationDefinition" "OperationDefinition" "PlanDefinition"
    "Questionnaire" "Requirements" "SearchParameter"
    "SpecimenDefinition" "StructureDefinition" "StructureMap"
    "SubscriptionTopic" "TerminologyCapabilities" "TestPlan"
    "TestScript" "ValueSet"))

(defun %canonical-tables ()
  (loop for rtype in +canonical-types+
        for table = (gethash rtype *resource-types*)
        when table collect (cons rtype table)))

(defun %parse-canonical (reference)
  (let ((pipe (position #\| reference :from-end t)))
    (if pipe
        (values (subseq reference 0 pipe)
                (let ((v (subseq reference (1+ pipe))))
                  (if (zerop (length v)) nil v)))
        (values reference nil))))

(defun %split-on (char string)
  (loop for start = 0 then (1+ pos)
        for pos = (position char string :start start)
        collect (subseq string start pos)
        while pos))

(defun %all-digits-p (string)
  (and (plusp (length string))
       (every (lambda (ch) (digit-char-p ch)) string)))

(defun %iso-date-p (v)
  (and (= 10 (length v))
       (char= #\- (char v 4)) (char= #\- (char v 7))
       (%all-digits-p (subseq v 0 4))
       (%all-digits-p (subseq v 5 7))
       (%all-digits-p (subseq v 8))))

(defun %parse-dotted (v)
  (let* ((dash (position #\- v))
         (core (subseq v 0 dash))
         (pre (and dash (subseq v (1+ dash))))
         (parts (%split-on #\. core)))
    (when (and parts (every #'%all-digits-p parts)
               (or (null pre) (plusp (length pre))))
      (values (mapcar #'parse-integer parts) pre))))

(defun %sct-version-p (v)
  (let ((prefix "http://snomed.info/sct/"))
    (when (and (> (length v) (length prefix))
               (string= prefix v :end2 (length prefix)))
      (let* ((tail (subseq v (length prefix)))
             (slash (position #\/ tail)))
        (when slash
          (let ((module (subseq tail 0 slash))
                (rest (subseq tail slash)))
            (when (and (> (length rest) 9)
                       (string= "/version/" rest :end2 9))
              (let ((date (subseq rest 9)))
                (when (and (= 8 (length date))
                           (%all-digits-p date)
                           (%all-digits-p module))
                  (values module date))))))))))

(defun %version-scheme (v)
  (cond ((%iso-date-p v) :iso-date)
        ((%sct-version-p v) (list :sct-uri (%sct-version-p v)))
        ((%parse-dotted v) :dotted)
        (t nil)))

(defun %version-pattern-p (v)
  (or (equal v "*")
      (member "x" (%split-on #\. v) :test #'string-equal)
      nil))

(defun %version-matches-p (version pattern)
  (cond ((equal pattern "*") t)
        ((null version) nil)
        ((not (%version-pattern-p pattern)) (equal version pattern))
        (t (let ((vp (%split-on #\. version))
                 (pp (%split-on #\. pattern)))
             (and (= (length vp) (length pp))
                  (every (lambda (v p)
                           (or (string-equal p "x") (equal v p)))
                         vp pp))))))

(defun %prerelease< (a b)
  (cond ((and (null a) (null b)) nil)
        ((null a) nil)                  ; release > pre-release
        ((null b) t)
        (t (loop for sa in (%split-on #\. a)
                 for sb in (%split-on #\. b)
                 do (let ((na (and (%all-digits-p sa) (parse-integer sa)))
                          (nb (and (%all-digits-p sb) (parse-integer sb))))
                      (cond ((and na nb)
                             (when (/= na nb) (return (< na nb))))
                            (na (return t))
                            (nb (return nil))
                            ((string/= sa sb)
                             (return (string< sa sb)))))
                 finally (return (< (length (%split-on #\. a))
                                    (length (%split-on #\. b))))))))

(defun %dotted< (a b)
  (multiple-value-bind (na pa) (%parse-dotted a)
    (multiple-value-bind (nb pb) (%parse-dotted b)
      (loop for xa = (pop na) for xb = (pop nb)
            while (or xa xb)
            do (let ((xa (or xa 0)) (xb (or xb 0)))
                 (when (/= xa xb) (return (< xa xb))))
            finally (return (%prerelease< pa pb))))))

(defun %version< (a b scheme)
  (ecase (if (consp scheme) (first scheme) scheme)
    (:dotted (%dotted< a b))
    (:iso-date (string< a b))
    (:alpha (string< a b))
    (:sct-uri (string< (nth-value 1 (%sct-version-p a))
                       (nth-value 1 (%sct-version-p b))))))

(defun %algorithm-scheme (algorithm)
  (cond ((null algorithm) nil)
        ((member algorithm '("semver" "integer") :test #'equal) :dotted)
        ((equal algorithm "date") :iso-date-or-dotted)
        ((equal algorithm "alpha") :alpha)))

(defstruct canonical-candidate
  version status algorithm payload)

(defun %pick-latest (url candidates)
  (let* ((active (or (remove "retired" candidates
                             :key #'canonical-candidate-status
                             :test #'equal)
                     candidates)))
    (when (= 1 (length active))
      (return-from %pick-latest (first active)))
    (let* ((versions (mapcar #'canonical-candidate-version active))
           (declared (some #'canonical-candidate-algorithm active))
           (scheme
             (let ((s (%algorithm-scheme declared)))
               (cond
                 ((eq s :iso-date-or-dotted)
                  (if (every #'%iso-date-p versions) :iso-date :dotted))
                 (s s)
                 (t ;; auto-detect: one uniform scheme or refuse —
                    ;; EQUAL so (:sct-uri module) separates editions
                  (let ((schemes (mapcar (lambda (v)
                                           (and v (%version-scheme v)))
                                         versions)))
                    (unless (and (first schemes)
                                 (every (lambda (x) (equal x (first schemes)))
                                        schemes))
                      (fhir-error 412 "cannot determine the latest ~
                        version of ~a: candidate versions ~{~s~^, ~} ~
                        do not share a comparable format — reference ~
                        it as url|version" url
                        (mapcar (lambda (v) (or v "<none>")) versions)))
                    (first schemes)))))))
      (reduce (lambda (a b)
                (if (%version< (canonical-candidate-version a)
                               (canonical-candidate-version b)
                               scheme)
                    b a))
              active))))

(defun %resolve-canonical (rtype url &key version)
  (let ((table (or (gethash rtype *resource-types*)
                   (fhir-error 404 "unknown resource type ~a" rtype))))
    (if version
        (let ((row (first (%dynamic-query
                           (format nil "SELECT j::text FROM ~a r ~
                                        WHERE r.j->>'url' = $1 ~
                                          AND r.j->>'version' = $2 ~
                                        LIMIT 1"
                                   (%qtable table))
                           (list url version)))))
          (unless row
            (fhir-error 404 "unknown ~a ~a|~a" rtype url version))
          (values (first row) version))
        (let* ((rows (%dynamic-query
                      (format nil "SELECT r.j->>'version', ~
                                          r.j->>'status', ~
                                          COALESCE(r.j->>'versionAlgorithmString', ~
                                                   r.j#>>'{versionAlgorithmCoding,code}'), ~
                                          j::text ~
                                   FROM ~a r WHERE r.j->>'url' = $1"
                              (%qtable table))
                      (list url)))
               (candidates
                 (loop for (v status algorithm json) in rows
                       collect (make-canonical-candidate
                                :version (if (eq v :null) nil v)
                                :status (if (eq status :null) nil status)
                                :algorithm (if (eq algorithm :null)
                                               nil algorithm)
                                :payload json))))
          (unless candidates
            (fhir-error 404 "unknown ~a ~a" rtype url))
          (let ((winner (%pick-latest url candidates)))
            (values (canonical-candidate-payload winner)
                    (canonical-candidate-version winner)))))))
