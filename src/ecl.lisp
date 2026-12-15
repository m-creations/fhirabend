;;; SPDX-FileCopyrightText: © 2024 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:fhirabend)

(defun %ecl-tokenize (string)
  (let ((tokens '())
        (i 0)
        (n (length string)))
    (flet ((peek (&optional (ahead 0))
             (when (< (+ i ahead) n) (char string (+ i ahead)))))
      (loop while (< i n)
            do (let ((ch (peek)))
                 (cond
                   ((member ch '(#\Space #\Tab #\Newline #\Return))
                    (incf i))
                   ((char= ch #\<)
                    (if (eql (peek 1) #\<)
                        (progn (push :desc-self tokens) (incf i 2))
                        (progn (push :desc tokens) (incf i))))
                   ((char= ch #\>)
                    (if (eql (peek 1) #\>)
                        (progn (push :anc-self tokens) (incf i 2))
                        (progn (push :anc tokens) (incf i))))
                   ((char= ch #\*) (push :any tokens) (incf i))
                   ((char= ch #\() (push :open tokens) (incf i))
                   ((char= ch #\)) (push :close tokens) (incf i))
                   ((char= ch #\|)
                    ;; concept term annotation |...| — skipped
                    (let ((close (position #\| string :start (1+ i))))
                      (unless close
                        (fhir-error 400 "ECL: unterminated term at ~d"
                                    i))
                      (setf i (1+ close))))
                   ((char= ch #\^) (push :member tokens) (incf i))
                   ((char= ch #\:) (push :refine tokens) (incf i))
                   ((char= ch #\,) (push :comma tokens) (incf i))
                   ((char= ch #\=)
                    (if (eql (peek 1) #\=)
                        (fhir-error 501 "ECL: == is not yet supported")
                        (progn (push :eq tokens) (incf i))))
                   ((char= ch #\{) (push :open-group tokens) (incf i))
                   ((char= ch #\}) (push :close-group tokens) (incf i))
                   ((member ch '(#\. #\[ #\!))
                    (fhir-error 501 "ECL: ~a is not yet supported ~
                                     (dotted attributes, cardinality ~
                                     and exclusion-valued refinements ~
                                     are beyond phase E2)" ch))
                   ((digit-char-p ch)
                    (let ((end (or (position-if-not #'digit-char-p
                                                    string :start i)
                                   n)))
                      (push (list :concept (subseq string i end))
                            tokens)
                      (setf i end)))
                   ((alpha-char-p ch)
                    (let* ((end (or (position-if-not #'alpha-char-p
                                                     string :start i)
                                    n))
                           (word (string-upcase (subseq string i end))))
                      (cond ((equal word "AND") (push :and tokens))
                            ((equal word "OR") (push :or tokens))
                            ((equal word "MINUS") (push :minus tokens))
                            ((equal word "R")
                             (fhir-error 501 "ECL: reversed ~
                                              attributes are not yet ~
                                              supported"))
                            (t (fhir-error 400 "ECL: unexpected ~a"
                                           word)))
                      (setf i end)))
                   (t (fhir-error 400 "ECL: unexpected character ~a"
                                  ch))))))
    (nreverse tokens)))

(defun %parse-ecl (string)
  (let ((tokens (%ecl-tokenize string)))
    (labels ((peek () (first tokens))
             (next () (pop tokens))
             (subexpression ()
               (let ((token (peek)))
                 (case (if (consp token) :concept token)
                   ((:desc :desc-self :anc :anc-self)
                    (next)
                    (list token (subexpression)))
                   (:member
                    (next)
                    (list :member (subexpression)))
                   (:open
                    (next)
                    (let ((inner (expression)))
                      (unless (eq :close (next))
                        (fhir-error 400 "ECL: missing )"))
                      inner))
                   (:any (next) '(:any))
                   (:concept (list :concept (second (next))))
                   (t (fhir-error 400 "ECL: unexpected ~a"
                                  (or token "end of expression"))))))
             (attribute ()
               ;; attribute name and value are subexpressions themselves
               (let ((name (subexpression)))
                 (unless (eq :eq (next))
                   (fhir-error 400 "ECL: expected = in refinement"))
                 (list :attr name (subexpression))))
             (criterion ()
               (if (eq :open-group (peek))
                   (progn
                     (next)
                     (let ((attrs (list (attribute))))
                       (loop while (eq :comma (peek))
                             do (next) (push (attribute) attrs))
                       (unless (eq :close-group (next))
                         (fhir-error 400 "ECL: missing }"))
                       (list :group (nreverse attrs))))
                   (attribute)))
             (refinement (focus)
               (let ((criteria (list (criterion))))
                 (loop while (eq :comma (peek))
                       do (next) (push (criterion) criteria))
                 (list :refine focus (nreverse criteria))))
             (refined-subexpression ()
               (let ((sub (subexpression)))
                 (if (eq :refine (peek))
                     (progn (next) (refinement sub))
                     sub)))
             (expression ()
               (let ((left (refined-subexpression))
                     (op nil))
                 (loop while (member (peek) '(:and :or :minus))
                       do (let ((this (next)))
                            (when (and op (not (eq op this)))
                              (fhir-error 400 "ECL: mixing ~a and ~a ~
                                               needs parentheses"
                                          op this))
                            (setf op this
                                  left (list this left
                                             (refined-subexpression)))))
                 left)))
      (prog1 (expression)
        (when tokens
          (fhir-error 400 "ECL: trailing ~a" (peek)))))))

(defun %ecl-concept-slot (index system-id code)
  (or (%slot-of index system-id code)
      (fhir-error 404 "ECL: code ~a not in the loaded system" code)))

(defun %eval-ecl (index system-id ast)
  (let ((n (term-index-capacity index))
        (systems (term-index-systems index)))
    (flet ((system-scan (test)
             (let ((bits (make-array n :element-type 'bit
                                       :initial-element 0)))
               (dotimes (slot n bits)
                 (when (and (= system-id (aref systems slot))
                            (funcall test slot))
                   (setf (sbit bits slot) 1))))))
      (ecase (first ast)
        (:any (system-scan (constantly t)))
        (:concept
         (let ((slot (%ecl-concept-slot index system-id (second ast)))
               (bits (make-array n :element-type 'bit
                                   :initial-element 0)))
           (setf (sbit bits slot) 1)
           bits))
        ((:desc :desc-self :anc :anc-self)
         ;; hierarchy operators: evaluate the focus operand and expand every
         ;; member; focus slots are collected once
         (let* ((focus (%eval-ecl index system-id (second ast)))
                (focus-slots (loop for f below (term-index-capacity index)
                                   when (plusp (sbit focus f))
                                     collect f))
                (include-self (member (first ast)
                                      '(:desc-self :anc-self)))
                (down (member (first ast) '(:desc :desc-self))))
           (system-scan
            (lambda (slot)
              (loop for f in focus-slots
                      thereis (and (or include-self (/= slot f))
                                   (if down
                                       (%term-subsumes-p index f slot)
                                       (%term-subsumes-p index slot f))))))))
        (:member
         ;; members of every refset in the operand set (E2)
         (let ((refset-bits (%eval-ecl index system-id (second ast)))
               (bits (make-array n :element-type 'bit
                                   :initial-element 0)))
           (loop with rslot = (position 1 refset-bits)
                 while rslot
                 do (loop for m across (or (gethash rslot
                                                    (term-index-refsets index))
                                           #())
                          do (setf (sbit bits m) 1))
                    (setf rslot (position 1 refset-bits
                                          :start (1+ rslot))))
           bits))
        (:refine
         ;; ungrouped criteria may be satisfied by any relationship; a {...}
         ;; group needs one RF2 relationship group satisfying all its criteria
         (let* ((focus (%eval-ecl index system-id (second ast)))
                (criteria
                  (loop for c in (third ast)
                        collect
                        (ecase (first c)
                          (:attr
                           (list :attr
                                 (%eval-ecl index system-id (second c))
                                 (%eval-ecl index system-id (third c))))
                          (:group
                           (list :group
                                 (loop for a in (second c)
                                       collect
                                       (list (%eval-ecl index system-id
                                                        (second a))
                                             (%eval-ecl index system-id
                                                        (third a)))))))))
                (offsets (term-index-rel-offsets index))
                (types (term-index-rel-types index))
                (targets (term-index-rel-targets index))
                (groups (term-index-rel-groups index))
                (bits (make-array n :element-type 'bit
                                    :initial-element 0)))
           (flet ((attr-holds-p (slot type-bits value-bits
                                 &optional group)
                    (loop for i from (aref offsets slot)
                            below (aref offsets (1+ slot))
                            thereis (and (plusp (sbit type-bits
                                                      (aref types i)))
                                         (plusp (sbit value-bits
                                                      (aref targets i)))
                                         (or (null group)
                                             (= group (aref groups i)))))))
             (loop with slot = (position 1 focus)
                   while slot
                   do (when (loop for c in criteria
                                  always
                                  (ecase (first c)
                                    (:attr
                                     (attr-holds-p slot (second c)
                                                   (third c)))
                                    (:group
                                     ;; candidate groups: those of the relationships matching the first
                                     ;; criterion; the rest are tested against each
                                     (loop for i from (aref offsets slot)
                                             below (aref offsets (1+ slot))
                                           thereis
                                           (let ((g (aref groups i))
                                                 (first-a (first (second c))))
                                             (and (plusp g)
                                                  (plusp (sbit (first first-a)
                                                               (aref types i)))
                                                  (plusp (sbit (second first-a)
                                                               (aref targets i)))
                                                  (loop for (tb vb) in (rest (second c))
                                                        always (attr-holds-p
                                                                slot tb vb g))))))))
                        (setf (sbit bits slot) 1))
                      (setf slot (position 1 focus :start (1+ slot)))))
           bits))
        (:and (bit-and (%eval-ecl index system-id (second ast))
                       (%eval-ecl index system-id (third ast))))
        (:or (bit-ior (%eval-ecl index system-id (second ast))
                      (%eval-ecl index system-id (third ast))))
        (:minus (bit-andc2 (%eval-ecl index system-id (second ast))
                           (%eval-ecl index system-id (third ast))))))))

(defun %parse-implicit-valueset (url)
  (let ((query (search "?fhir_vs" url)))
    (cond
      (query
       (let ((base (subseq url 0 query))
             (rest (subseq url (+ query (length "?fhir_vs")))))
         (cond ((zerop (length rest)) (values base :all nil))
               ((char= #\= (char rest 0))
                (let* ((spec (subseq rest 1))
                       (slash (position #\/ spec))
                       (kind (if slash (subseq spec 0 slash) spec))
                       (argument (and slash (subseq spec (1+ slash)))))
                  (cond ((equal kind "isa") (values base :isa argument))
                        ((equal kind "ecl") (values base :ecl argument))
                        ((equal kind "refset")
                         (values base :refset argument))
                        (t (fhir-error 400 "unknown implicit ValueSet ~
                                            form fhir_vs=~a" kind)))))
               (t nil))))
      (t
       (multiple-value-bind (base list-id)
           (%loinc-answer-list-valueset url)
         (when list-id (values base :refset list-id)))))))

(defun %implicit-valueset-bitset (index url &key version ev)
  (multiple-value-bind (base kind argument)
      (%parse-implicit-valueset url)
    (let ((system-id (%resolved-system-id index base version ev)))
      (unless system-id
        (fhir-error 404 "implicit ValueSet over ~a: system not ~
                         loaded" base))
      (values
       (%vs-fetch
        index (list system-id kind argument)
        (lambda ()
          (ecase kind
            (:all (%eval-ecl index system-id '(:any)))
            (:isa
             (unless argument
               (fhir-error 400 "fhir_vs=isa/ needs a concept id"))
             (%eval-ecl index system-id
                        (list :desc-self (list :concept argument))))
            (:ecl
             (unless argument
               (fhir-error 400 "fhir_vs=ecl/ needs an expression"))
             (%eval-ecl index system-id (%parse-ecl argument)))
            (:refset
             (unless argument
               (fhir-error 400 "fhir_vs=refset/ needs a refset id"))
             (%eval-ecl index system-id
                        (list :member (list :concept argument)))))))
       (make-array 0 :adjustable t :fill-pointer t)
       (make-array 0 :adjustable t :fill-pointer t)
       (list system-id kind argument)))))
