;;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:fhirabend)

(defstruct (fp-temporal (:constructor %make-temporal (kind text)))
  kind                                  ; :date :datetime :time
  (text "" :type string))

(defstruct (fp-quantity (:constructor %make-quantity (value unit)))
  value
  (unit "" :type string))

;; \p{Lu}-style regex properties come from cl-ppcre-unicode, which
;; installs its property resolver at load time

(defvar *fhirpath-resolver* nil)

(defvar *fhirpath-memberof* nil)

(define-condition fhirpath-error (simple-error) ())

(defun %fp-error (format &rest args)
  (error 'fhirpath-error :format-control format
                         :format-arguments args))

(defstruct (%fp-token (:constructor %tok (kind value)))
  kind value)

(defun %fp-validate-temporal (kind text)
  (flet ((int-at (start end)
           (and (<= end (length text))
                (ignore-errors (parse-integer text :start start
                                                   :end end)))))
    (let ((date (if (eq kind :time) nil text)))
      (when date
        (let ((year (int-at 0 4))
              (month (when (> (length date) 5) (int-at 5 7)))
              (day (when (> (length date) 8) (int-at 8 10))))
          (unless year (%fp-error "bad temporal ~a" text))
          (when month
            (unless (<= 1 month 12)
              (%fp-error "bad month in ~a" text)))
          (when day
            (let ((limit (case month
                           ((1 3 5 7 8 10 12) 31)
                           ((4 6 9 11) 30)
                           (2 (if (and (zerop (mod year 4))
                                       (or (plusp (mod year 100))
                                           (zerop (mod year 400))))
                                  29 28))
                           (t 0))))
              (unless (<= 1 day limit)
                (%fp-error "bad day in ~a" text)))))))
    (let ((clock (let ((tpos (position #\T text)))
                   (when tpos (subseq text (1+ tpos))))))
      (when (and clock (plusp (length clock)))
        (let* ((hour (ignore-errors (parse-integer clock :start 0
                                                         :end 2)))
               (minute (and (> (length clock) 4)
                            (ignore-errors
                             (parse-integer clock :start 3 :end 5))))
               (second (and (> (length clock) 7)
                            (ignore-errors
                             (parse-integer clock :start 6
                                                  :end 8)))))
          ;; second 60 is a leap second and legal
          (unless (and hour (< hour 24)
                       (or (null minute) (< minute 60))
                       (or (null second) (<= second 60)))
            (%fp-error "bad time in ~a" text))
          ;; offsets run -12:00 .. +14:00
          (let ((zpos (position-if (lambda (ch) (find ch "Z+-"))
                                   clock)))
            (when (and zpos (char/= (char clock zpos) #\Z))
              (let ((oh (ignore-errors
                         (parse-integer clock :start (1+ zpos)
                                              :end (+ zpos 3))))
                    (om (if (> (length clock) (+ zpos 5))
                            (ignore-errors
                             (parse-integer clock
                                            :start (+ zpos 4)
                                            :end (+ zpos 6)))
                            0)))
                (unless (and oh om (< om 60)
                             (<= (+ (* oh 60) om)
                                 (if (char= (char clock zpos) #\-)
                                     720 840)))
                  (%fp-error "bad offset in ~a" text))))))))))

(defun %fp-lex (string)
  (let ((tokens '()) (i 0) (n (length string)))
    (flet ((peek (&optional (o 0))
             (when (< (+ i o) n) (char string (+ i o))))
           (ident-char-p (ch)
             (or (alphanumericp ch) (char= ch #\_))))
      (loop while (< i n)
            do (let ((ch (char string i)))
                 (cond
                   ((member ch '(#\Space #\Tab #\Newline #\Return))
                    (incf i))
                   ;; comments
                   ((and (char= ch #\/) (eql (peek 1) #\/))
                    (loop while (and (< i n)
                                     (char/= (char string i) #\Newline))
                          do (incf i)))
                   ((and (char= ch #\/) (eql (peek 1) #\*))
                    (let ((end (search "*/" string :start2 (+ i 2))))
                      (setf i (if end (+ end 2) n))))
                   ;; string literal
                   ((char= ch #\')
                    (let ((out (make-string-output-stream))
                          (pending-high nil)) ; surrogate pairing
                      (incf i)
                      (flet ((emit (char)
                               (let ((code (char-code char)))
                                 (cond
                                   ((and pending-high
                                         (<= #xDC00 code #xDFFF))
                                    (write-char
                                     (code-char
                                      (+ #x10000
                                         (ash (- pending-high #xD800)
                                              10)
                                         (- code #xDC00)))
                                     out)
                                    (setf pending-high nil))
                                   (t
                                    (when pending-high
                                      (write-char
                                       (code-char pending-high) out)
                                      (setf pending-high nil))
                                    (if (<= #xD800 code #xDBFF)
                                        (setf pending-high code)
                                        (write-char char out)))))))
                        (loop while (< i n)
                              for c = (char string i)
                              do (cond
                                   ((char= c #\') (incf i) (return))
                                   ((char= c #\\)
                                    (incf i)
                                    (let ((e (char string i)))
                                      (if (char= e #\u)
                                          ;; strict 4-hex escape; anything
                                          ;; else loses the backslash
                                          (let ((code
                                                  (and (<= (+ i 5) n)
                                                       (ignore-errors
                                                        (parse-integer
                                                         string
                                                         :start (1+ i)
                                                         :end (+ i 5)
                                                         :radix 16)))))
                                            (if code
                                                (progn
                                                  (emit (code-char
                                                         code))
                                                  (incf i 4))
                                                (emit #\u)))
                                          (emit
                                           (case e
                                             (#\n #\Newline)
                                             (#\t #\Tab)
                                             (#\r #\Return)
                                             (#\f #\Page)
                                             (t e)))))
                                    (incf i))
                                   (t (emit c) (incf i))))
                        (when pending-high
                          (write-char (code-char pending-high) out)))
                      (push (%tok :string
                                  (get-output-stream-string out))
                            tokens)))
                   ;; backtick-quoted identifier (same escapes as
                   ;; string literals)
                   ((char= ch #\`)
                    (let ((out (make-string-output-stream)))
                      (incf i)
                      (loop while (< i n)
                            for c = (char string i)
                            do (cond
                                 ((char= c #\`) (incf i) (return))
                                 ((char= c #\\)
                                  (incf i)
                                  (let ((e (char string i)))
                                    (if (char= e #\u)
                                        (let ((code
                                                (and (<= (+ i 5) n)
                                                     (ignore-errors
                                                      (parse-integer
                                                       string
                                                       :start (1+ i)
                                                       :end (+ i 5)
                                                       :radix 16)))))
                                          (if code
                                              (progn
                                                (write-char
                                                 (code-char code)
                                                 out)
                                                (incf i 4))
                                              (write-char #\u out)))
                                        (write-char
                                         (case e
                                           (#\n #\Newline)
                                           (#\t #\Tab)
                                           (#\r #\Return)
                                           (#\f #\Page)
                                           (t e))
                                         out)))
                                  (incf i))
                                 (t (write-char c out) (incf i))))
                      (push (%tok :ident
                                  (get-output-stream-string out))
                            tokens)))
                   ;; temporal literal
                   ((char= ch #\@)
                    (let ((start (1+ i)))
                      (incf i)
                      (loop while (and (< i n)
                                       (or (digit-char-p (char string i))
                                           (find (char string i)
                                                 "-T:.+Z")))
                            do (incf i))
                      ;; a trailing +/- belongs to the timezone only
                      ;; when digits follow; else give it back
                      (loop while (and (find (char string (1- i)) "+-")
                                       (or (= i n)
                                           (not (digit-char-p
                                                 (char string i)))))
                            do (decf i))
                      (let* ((text (subseq string start i))
                             (kind (cond ((eql 0 (search "T" text))
                                          :time)
                                         ((find #\T text) :datetime)
                                         (t :date))))
                        (%fp-validate-temporal kind text)
                        (push (%tok :temporal
                                    (%make-temporal
                                     kind
                                     (if (eq kind :time)
                                         (subseq text 1)
                                         text)))
                              tokens))))
                   ;; number
                   ((digit-char-p ch)
                    (let ((start i) (decimal nil))
                      (loop while (and (< i n)
                                       (or (digit-char-p (char string i))
                                           (and (char= (char string i)
                                                       #\.)
                                                (not decimal)
                                                (< (1+ i) n)
                                                (digit-char-p
                                                 (char string (1+ i)))
                                                (setf decimal t))))
                            do (incf i))
                      (let ((text (subseq string start i)))
                        ;; decimals are exact rationals (0.1 is 1/10);
                        ;; Long literals (2L) are ordinary integers
                        (when (and (< i n) (char= (char string i) #\L)
                                   (not decimal))
                          (incf i))
                        (push (%tok :number
                                    (if decimal
                                        (let ((dot (position #\. text)))
                                          (/ (parse-integer
                                              (remove #\. text))
                                             (expt 10 (- (length text)
                                                         dot 1))))
                                        (parse-integer text)))
                              tokens))))
                   ;; environment variable
                   ((char= ch #\%)
                    (incf i)
                    (let ((start i))
                      (if (eql (peek) #\`)
                          (let ((end (position #\` string
                                               :start (1+ i))))
                            (push (%tok :env (subseq string (1+ i) end))
                                  tokens)
                            (setf i (1+ end)))
                          (progn
                            (loop while (and (< i n)
                                             (or (ident-char-p
                                                  (char string i))
                                                 (char= (char string i)
                                                        #\-)))
                                  do (incf i))
                            (push (%tok :env (subseq string start i))
                                  tokens)))))
                   ;; $this / $index / $total
                   ((char= ch #\$)
                    (let ((start i))
                      (incf i)
                      (loop while (and (< i n)
                                       (ident-char-p (char string i)))
                            do (incf i))
                      (push (%tok :special (subseq string start i))
                            tokens)))
                   ;; identifiers and word operators
                   ((or (alpha-char-p ch) (char= ch #\_))
                    (let ((start i))
                      (loop while (and (< i n)
                                       (ident-char-p (char string i)))
                            do (incf i))
                      (push (%tok :ident (subseq string start i))
                            tokens)))
                   ;; multi-char operators
                   ((and (char= ch #\!) (eql (peek 1) #\=))
                    (push (%tok :op "!=") tokens) (incf i 2))
                   ((and (char= ch #\!) (eql (peek 1) #\~))
                    (push (%tok :op "!~") tokens) (incf i 2))
                   ((and (char= ch #\<) (eql (peek 1) #\=))
                    (push (%tok :op "<=") tokens) (incf i 2))
                   ((and (char= ch #\>) (eql (peek 1) #\=))
                    (push (%tok :op ">=") tokens) (incf i 2))
                   ((find ch "()[]{}.,=~<>+-*/|&")
                    (push (%tok :op (string ch)) tokens)
                    (incf i))
                   (t (%fp-error "unexpected character ~c in ~s"
                                 ch string)))))
      (nreverse tokens))))

(defvar *fp-tokens*)

(defun %fp-peek () (first *fp-tokens*))

(defun %fp-next () (pop *fp-tokens*))

(defun %fp-op-p (token &rest ops)
  (and token (eq (%fp-token-kind token) :op)
       (member (%fp-token-value token) ops :test #'equal)))

(defun %fp-ident-p (token &rest names)
  (and token (eq (%fp-token-kind token) :ident)
       (member (%fp-token-value token) names :test #'equal)))

(defun %fp-expect-op (op)
  (let ((tok (%fp-next)))
    (unless (%fp-op-p tok op)
      (%fp-error "expected ~a, got ~a" op
                 (and tok (%fp-token-value tok))))))

(defun %fp-bool (value)
  (list (if value t :false)))

(defun %fp-singleton-boolean (collection)
  (cond ((null collection) :empty)
        ((cdr collection)
         (%fp-error "boolean context requires a singleton, got ~d items"
                    (length collection)))
        ((eq (first collection) t) t)
        ((eq (first collection) :false) :false)
        (t t)))

(defun %fp-criterion-true-p (collection)
  (cond ((null collection) nil)
        ((cdr collection) t)
        ((eq (first collection) :false) nil)
        (t t)))

(defun %fp-single (collection what)
  (cond ((null collection) nil)
        ((cdr collection)
         (%fp-error "~a requires a singleton collection" what))
        (t (first collection))))

(declaim (inline %fp-node-p %fp-objectp %fp-arrayp %fp-member
                 %fp-element-seq %fp-normal))

(defun %fp-node-p (x)
  (or (jaysimd:json-node-p x) (jaysimd:lisp-node-p x)))

(defun %fp-objectp (item)
  (if (%fp-node-p item)
      (eq (jaysimd:json-type item) :object)
      (hash-table-p item)))

(defun %fp-arrayp (item)
  (if (%fp-node-p item)
      (eq (jaysimd:json-type item) :array)
      (and (vectorp item) (not (stringp item)))))

(defun %fp-normal (node)
  (case (jaysimd:json-type node)
    ((:object :array) node)
    (:null :null)
    (:boolean (and (jaysimd:json-value node) t))
    (t (jaysimd:json-value node))))

(defvar *node-members* nil)

(defvar *node-members-last* nil)

(defun %fp-member-table (item)
  (if (%fp-node-p item)
      (flet ((build ()
               (let ((table (make-hash-table :test #'equal)))
                 (jaysimd:map-json-object
                  (lambda (key node)
                    (setf (gethash key table) (%fp-normal node)))
                  item)
                 table)))
        (if (and *node-members* (jaysimd:json-node-p item))
            (let ((key (jaysimd:json-node-index item))
                  (last *node-members-last*))
              (if (and last (eql (car last) key))
                  (cdr last)
                  (let ((table (or (gethash key *node-members*)
                                   (setf (gethash key *node-members*)
                                         (build)))))
                    (setf *node-members-last* (cons key table))
                    table)))
            (build)))
      item))

(defun %fp-member (item name)
  (if (%fp-node-p item)
      (if *node-members*
          (gethash name (%fp-member-table item))
          (let ((node (jaysimd:json-get item name)))
            (if node
                (values (%fp-normal node) t)
                (values nil nil))))
      (gethash name item)))

(defun %fp-map-members (function item)
  (maphash function (%fp-member-table item)))

(defun %fp-elements (value)
  (cond ((%fp-node-p value)
         (when (eq (jaysimd:json-type value) :array)
           (flet ((build ()
                    (let ((out '()))
                      (jaysimd:map-json-array
                       (lambda (node) (push (%fp-normal node) out))
                       value)
                      (nreverse out))))
             (if (and *node-members* (jaysimd:json-node-p value))
                 (let ((key (jaysimd:json-node-index value)))
                   (multiple-value-bind (hit found)
                       (gethash key *node-members*)
                     (if found
                         hit
                         (setf (gethash key *node-members*)
                               (build)))))
                 (build)))))
        ((and (vectorp value) (not (stringp value)))
         (coerce value 'list))))

(defun %fp-resource-type (item)
  (and (%fp-objectp item)
       (let ((v (%fp-member item "resourceType")))
         (and (stringp v) v))))

(defun %fp-materialize (x)
  (if (%fp-node-p x) (jaysimd:json-value x) x))

(defun %fp-element-seq (value)
  (if (%fp-node-p value) (%fp-elements value) value))

(defun %fp-item->collection (value)
  (cond ((null value) '())
        ((eq value :null) '())
        ((%fp-arrayp value)
         (let ((out '()))
           (map nil
                (lambda (v)
                  (setf out
                        (revappend
                         (cond ((eq v :null) (list :null))
                               ((null v) (list :false))
                               (t (%fp-item->collection v)))
                         out)))
                (%fp-element-seq value))
           (nreverse out)))
        ((eq value t) (list t))
        (t (list value))))

(defun %fp-false->item (value)
  (if value value :false))

(defun %fp-shelled-collection (value shadow)
  (if (and (%fp-arrayp value) (%fp-arrayp shadow))
      (let* ((values (coerce (%fp-element-seq value) 'list))
             (shells (coerce (%fp-element-seq shadow) 'list)))
        (loop for vs = values then (cdr vs)
              for ss = shells then (cdr ss)
              while (or vs ss)
              for v = (if vs (car vs) :null)
              for shell = (car ss)
              append (cond ((and (eq v :null) (%fp-objectp shell))
                            (list shell))
                           ((eq v :null) (list :null))
                           ((null v) (list :false))
                           (t (%fp-item->collection v)))))
      (%fp-item->collection value)))

(defun %fp-navigate-item (item name)
  (when (fp-quantity-p item)
    (return-from %fp-navigate-item
      (cond ((equal name "value")
             (list (fp-quantity-value item)))
            ((equal name "unit") (list (fp-quantity-unit item)))
            (t '()))))
  ;; the length property of strings (fhirpath.js extension)
  (when (and (stringp item) (equal name "length"))
    (return-from %fp-navigate-item (list (length item))))
  (when (%fp-objectp item)
    (multiple-value-bind (value found) (%fp-member item name)
      (if found
          (if (null value)
              (list :false)
              (%fp-shelled-collection
               value
               (%fp-member item (format nil "_~a" name))))
          (let ((prefix-len (length name))
                (choice '()))
            (%fp-map-members
             (lambda (key v)
               (when (and (> (length key) prefix-len)
                          (string= name key :end2 prefix-len)
                          (upper-case-p (char key prefix-len)))
                 ;; a present key holding NIL is JSON false,
                 ;; not absence
                 (setf choice
                       (append choice
                               (if (null v)
                                   (list :false)
                                   (%fp-item->collection v))))))
             item)
            (or choice
                ;; a _name shadow without a value twin: null-valued
                ;; primitive(s), navigable as shells
                (%fp-item->collection
                 (%fp-member item (format nil "_~a" name)))))))))

(defun %fp-navigate (collection name)
  (loop for item in collection
        append (if (equal name (%fp-resource-type item))
                   (list item)
                   (%fp-navigate-item item name))))

(defun %fp-number-p (x) (or (rationalp x) (floatp x)))

(defun %fp-exact (x)
  (if (floatp x) (rationalize x) x))

(defun %fp-item-equal (a b)
  (cond
    ((and (%fp-number-p a) (%fp-number-p b))
     (if (= (%fp-exact a) (%fp-exact b)) t :false))
    ((and (stringp a) (stringp b))
     (if (string= a b) t :false))
    ((and (member a '(t :false)) (member b '(t :false)))
     (if (eq a b) t :false))
    ((and (fp-temporal-p a) (fp-temporal-p b))
     (%fp-temporal-equal a b))
    ((and (fp-temporal-p a) (stringp b))
     (%fp-temporal-equal a (%make-temporal (fp-temporal-kind a) b)))
    ((and (stringp a) (fp-temporal-p b))
     (%fp-temporal-equal (%make-temporal (fp-temporal-kind b) a) b))
    ((and (fp-quantity-p a) (fp-quantity-p b))
     (let ((c (%fp-quantity-compare a b)))
       (cond ((eq c :empty) :empty)     ; no UCUM conversion (UCUM ADR, future)
             ((zerop c) t)
             (t :false))))
    ((and (fp-quantity-p a) (%fp-number-p b)
          (member (fp-quantity-unit a) '("1" "") :test #'equal))
     (if (= (%fp-exact (fp-quantity-value a)) (%fp-exact b))
         t :false))
    ((and (%fp-number-p a) (fp-quantity-p b)
          (member (fp-quantity-unit b) '("1" "") :test #'equal))
     (if (= (%fp-exact a) (%fp-exact (fp-quantity-value b)))
         t :false))
    ;; null-valued primitives are all the same null, whatever their
    ;; shells carry
    ((and (or (eq a :null) (%fp-primitive-shell-p a))
          (or (eq b :null) (%fp-primitive-shell-p b)))
     t)
    ((and (%fp-objectp a) (%fp-objectp b))
     (if (%fp-deep-equal a b) t :false))
    (t :false)))

(defun %fp-set-item-equal (a b)
  (and (not (or (eq a :null) (%fp-primitive-shell-p a)
                (eq b :null) (%fp-primitive-shell-p b)))
       (eq t (%fp-item-equal a b))))

(defun %fp-deep-equal (a b)
  ;; container nodes materialise here
  (let ((a (%fp-materialize a)) (b (%fp-materialize b)))
    (%fp-deep-equal-eager a b)))

(defun %fp-deep-equal-eager (a b)
  (cond ((and (hash-table-p a) (hash-table-p b))
         (and (= (hash-table-count a) (hash-table-count b))
              (loop for key being the hash-keys of a
                      using (hash-value av)
                    always (multiple-value-bind (bv found)
                               (gethash key b)
                             (and found
                                  (%fp-deep-equal-eager av bv))))))
        ((and (vectorp a) (vectorp b) (not (stringp a))
              (not (stringp b)))
         (and (= (length a) (length b))
              (every #'%fp-deep-equal-eager a b)))
        ((and (%fp-number-p a) (%fp-number-p b)) (= a b))
        (t (equal a b))))

(defun %fp-temporal-utc-seconds (text)
  (let* ((tpos (position #\T text))
         (zpos (and tpos (position-if (lambda (ch)
                                        (find ch "Z+-"))
                                      text :start (1+ tpos)))))
    (when zpos
      (flet ((int (start end)
               ;; clock components never read past the offset marker
               (let ((end (min end zpos)))
                 (if (and (<= end (length text)) (< start end))
                     (parse-integer text :start start :end end)
                     0))))
        (let* ((year (int 0 4)) (month (int 5 7)) (day (int 8 10))
               (hour (int (+ tpos 1) (+ tpos 3)))
               (minute (int (+ tpos 4) (+ tpos 6)))
               (second (int (+ tpos 7) (+ tpos 9)))
               (offset
                 (flet ((raw (start end)
                          ;; offset digits live past zpos — no clamp
                          (if (and (<= end (length text))
                                   (< start end))
                              (parse-integer text :start start
                                                  :end end)
                              0)))
                   (if (char= (char text zpos) #\Z)
                       0
                       (* (if (char= (char text zpos) #\-) -1 1)
                          (+ (* 60 (raw (1+ zpos) (+ zpos 3)))
                             (raw (+ zpos 4) (+ zpos 6)))))))
               ;; days from civil (Howard Hinnant's algorithm)
               (y (if (<= month 2) (1- year) year))
               (era (floor y 400))
               (yoe (- y (* era 400)))
               (doy (+ (floor (+ (* 153 (+ month (if (> month 2)
                                                     -3 9))) 2) 5)
                       (1- day)))
               (doe (+ (* yoe 365) (floor yoe 4) (- (floor yoe 100))
                       doy))
               (days (+ (* era 146097) doe -730425)))
          (- (+ (* days 86400) (* hour 3600) (* minute 60) second)
             (* offset 60)))))))

(defun %fp-temporal-equal (a b)
  (let ((ta (fp-temporal-text a)) (tb (fp-temporal-text b)))
    (let ((ua (%fp-temporal-utc-seconds ta))
          (ub (%fp-temporal-utc-seconds tb)))
      (cond ((and ua ub) (if (= ua ub) t :false))
            ((= (length ta) (length tb))
             (if (string= ta tb) t :false))
            (t :empty)))))

(defun %fp-equal-collections (as bs)
  (cond ((or (null as) (null bs)) '())
        ((/= (length as) (length bs)) (%fp-bool nil))
        (t (loop for a in as
                 for b in bs
                 for verdict = (%fp-item-equal a b)
                 do (case verdict
                      (:empty (return '()))
                      (:false (return (%fp-bool nil))))
                 finally (return (%fp-bool t))))))

(defparameter *calendar-months*
  '(("year" . 12) ("years" . 12) ("a" . 12)
    ("month" . 1) ("months" . 1) ("mo" . 1)))

(defparameter *calendar-seconds*
  '(("week" . 604800) ("weeks" . 604800) ("wk" . 604800)
    ("day" . 86400) ("days" . 86400) ("d" . 86400)
    ("hour" . 3600) ("hours" . 3600) ("h" . 3600)
    ("minute" . 60) ("minutes" . 60) ("min" . 60)
    ("second" . 1) ("seconds" . 1) ("s" . 1)
    ("millisecond" . 1/1000) ("milliseconds" . 1/1000)
    ("ms" . 1/1000)))

(defparameter *non-ratio-units* '("B" "dB" "Cel" "[degF]" "Np"))

(defun %fp-calendar-unit-p (unit)
  (or (assoc unit *calendar-months* :test #'equal)
      (assoc unit *calendar-seconds* :test #'equal)))

(defun %fp-normalise-unit (unit)
  (let* ((dot (position #\. unit))
         (len (length unit)))
    (cond
      ;; A.A-1 (a unit times its own inverse) is dimensionless
      ((and dot
            (string= (format nil "~a-1" (subseq unit 0 dot))
                     (subseq unit (1+ dot))))
       "1")
      ((and (> len 2) (string= "-1" unit :start2 (- len 2)))
       (format nil "1/~a" (subseq unit 0 (- len 2))))
      (t unit))))

(defparameter *metric-bases* '("m" "g" "L" "mol"))

(defparameter *metric-prefixes*
  '(("k" . 1000) ("h" . 100) ("da" . 10) ("d" . 1/10) ("c" . 1/100)
    ("m" . 1/1000) ("u" . 1/1000000) ("n" . 1/1000000000)))

(defun %fp-metric-factor (unit)
  (cond
    ((member unit *metric-bases* :test #'equal)
     (values 1 (intern (string-upcase unit) :keyword)))
    (t
     (loop for (prefix . factor) in *metric-prefixes*
           for plen = (length prefix)
           when (and (> (length unit) plen)
                     (string= prefix unit :end2 plen)
                     (member (subseq unit plen) *metric-bases*
                             :test #'equal))
             return (values factor
                            (intern (string-upcase
                                     (subseq unit plen))
                                    :keyword))))))

(defun %fp-unit-factor (unit)
  (or (cdr (assoc unit *calendar-months* :test #'equal))
      (cdr (assoc unit *calendar-seconds* :test #'equal))
      (%fp-metric-factor unit)
      1))

(defun %fp-quantity-canonical (quantity)
  (let* ((unit (fp-quantity-unit quantity))
         (value (%fp-exact (fp-quantity-value quantity)))
         (months (cdr (assoc unit *calendar-months* :test #'equal)))
         (seconds (cdr (assoc unit *calendar-seconds*
                              :test #'equal))))
    (cond (months (values (* value months) :months))
          (seconds (values (* value seconds) :seconds))
          (t (multiple-value-bind (factor base)
                 (%fp-metric-factor unit)
               (if factor
                   (values (* value factor) base)
                   (values value (%fp-normalise-unit unit))))))))

(defun %fp-quantity-compare (a b)
  (multiple-value-bind (ma fa) (%fp-quantity-canonical a)
    (multiple-value-bind (mb fb) (%fp-quantity-canonical b)
      (if (equal fa fb)
          (cond ((< ma mb) -1) ((> ma mb) 1) (t 0))
          :empty))))

(defun %fp-compare (a b)
  (cond
    ((and (%fp-number-p a) (%fp-number-p b))
     (let ((ea (%fp-exact a)) (eb (%fp-exact b)))
       (cond ((< ea eb) -1) ((> ea eb) 1) (t 0))))
    ((and (stringp a) (stringp b))
     (cond ((string< a b) -1) ((string> a b) 1) (t 0)))
    ((and (fp-temporal-p a) (fp-temporal-p b))
     (let* ((ta (fp-temporal-text a)) (tb (fp-temporal-text b))
            (ua (%fp-temporal-utc-seconds ta))
            (ub (%fp-temporal-utc-seconds tb)))
       (cond ((and ua ub)
              (cond ((< ua ub) -1) ((> ua ub) 1) (t 0)))
             ((= (length ta) (length tb))
              (cond ((string< ta tb) -1) ((string> ta tb) 1) (t 0)))
             (t :empty))))
    ((and (fp-temporal-p a) (stringp b))
     (%fp-compare a (%make-temporal (fp-temporal-kind a) b)))
    ((and (stringp a) (fp-temporal-p b))
     (%fp-compare (%make-temporal (fp-temporal-kind b) a) b))
    ((and (fp-quantity-p a) (fp-quantity-p b))
     (%fp-quantity-compare a b))
    ;; a dimensionless quantity compares with a bare number
    ((and (fp-quantity-p a) (%fp-number-p b)
          (member (fp-quantity-unit a) '("1" "") :test #'equal))
     (%fp-compare (fp-quantity-value a) b))
    ((and (%fp-number-p a) (fp-quantity-p b)
          (member (fp-quantity-unit b) '("1" "") :test #'equal))
     (%fp-compare a (fp-quantity-value b)))
    (t :incomparable)))

(defparameter +fhir-complex-types+
  '("HumanName" "Address" "ContactPoint" "Identifier"
    "CodeableConcept" "Coding" "Period" "Range" "Ratio" "Attachment"
    "Annotation" "SampledData" "Signature" "Timing" "Reference"
    "Meta" "Narrative" "Extension" "Dosage" "ContactDetail" "Money"
    "Duration" "Age" "Count" "Distance" "UsageContext"
    "DataRequirement" "Expression" "ElementDefinition"
    "ParameterDefinition" "RelatedArtifact" "TriggerDefinition"))

(defun %fp-primitive-shell-p (item)
  (and (%fp-objectp item)
       (let ((count 0) (shell t))
         (%fp-map-members
          (lambda (key v)
            (declare (ignore v))
            (incf count)
            (unless (member key '("id" "extension") :test #'equal)
              (setf shell nil)))
          item)
         (and shell (plusp count)))))

(defun %fp-resource-p (item)
  (and (%fp-resource-type item) t))

(defun %fp-type-test (item type-name)
  (let* ((dot (position #\. type-name))
         (namespace (and dot (subseq type-name 0 dot)))
         (name (if dot (subseq type-name (1+ dot)) type-name))
         (system-p (or (null namespace) (equal namespace "System")))
         (fhir-p (not (equal namespace "System"))))
    (flet ((leafy (predicate)
             ;; a FHIR primitive: a matching leaf or a null-primitive
             ;; shell (dropped again at the output boundary)
             (and fhir-p (or (funcall predicate item)
                             (%fp-primitive-shell-p item)))))
      (cond
        ((equal name "String")
         (and system-p (stringp item)))
        ((equal name "Integer")
         (and system-p (integerp item)))
        ((equal name "Decimal")
         ;; a System.Decimal is a non-integer number; whole numbers
         ;; are System.Integer
         (and system-p (%fp-number-p item) (not (integerp item))))
        ((equal name "Boolean")
         (and system-p (member item '(t :false)) t))
        ((member name '("Long" "integer64") :test #'equal)
         ;; R5 integer64 rides the wire as a digit string
         (or (integerp item)
             (and (stringp item) (plusp (length item))
                  (every #'digit-char-p item))))
        ((member name '("Date" "DateTime" "Time") :test #'equal)
         (and system-p (fp-temporal-p item)
              (eq (fp-temporal-kind item)
                  (cond ((equal name "Date") :date)
                        ((equal name "DateTime") :datetime)
                        (t :time)))))
        ((equal name "Quantity")
         (if (equal namespace "FHIR")
             (and (%fp-objectp item) (%fp-member item "value")
                  (or (%fp-member item "unit")
                      (%fp-member item "code"))
                  t)
             (fp-quantity-p item)))
        ((member name '("string" "uri" "url" "canonical" "code" "id"
                        "oid" "uuid" "markdown" "base64Binary"
                        "xhtml" "instant" "date" "dateTime" "time")
                 :test #'equal)
         (leafy (lambda (x) (or (stringp x) (fp-temporal-p x)))))
        ((equal name "boolean")
         (leafy (lambda (x) (member x '(t :false)))))
        ((member name '("integer" "positiveInt" "unsignedInt")
                 :test #'equal)
         (leafy #'integerp))
        ((equal name "decimal")
         (leafy #'%fp-number-p))
        ((equal name "Resource") (%fp-resource-p item))
        ((equal name "DomainResource")
         (and (%fp-resource-p item)
              (not (member (%fp-resource-type item)
                           '("Bundle" "Binary" "Parameters")
                           :test #'equal))))
        ((equal name "Element")
         ;; everything below a resource is an Element
         (not (%fp-resource-p item)))
        ((equal name "BackboneElement")
         (and (%fp-objectp item) (not (%fp-resource-p item))))
        ((member name +fhir-complex-types+ :test #'equal)
         (and (%fp-objectp item) (not (%fp-resource-p item))))
        ((member name '("Object" "object" "Any") :test #'equal)
         ;; not a FHIR or System type: an error, not a silent false
         (%fp-error "unknown type ~a" type-name))
        ((%fp-resource-p item)
         (equal name (%fp-resource-type item)))
        (t nil)))))

(defun %fp-parse-expression ()
  (%fp-parse-implies))

(defmacro %fp-binary-level (name next tokens combiner)
  `(defun ,name ()
     (let ((left (,next)))
       (loop for tok = (%fp-peek)
             while (apply #'%fp-ident-p tok ',tokens)
             do (let ((op (%fp-token-value (%fp-next)))
                      (right (,next)))
                  (setf left (funcall ,combiner op left right))))
       left)))

(defun %fp-logic-combiner (op left right)
  (progn
    (lambda (focus env)
      (let ((l (%fp-singleton-boolean (funcall left focus env))))
        (cond
          ((equal op "and")
           (if (eq l :false)
               (%fp-bool nil)
               (let ((r (%fp-singleton-boolean
                         (funcall right focus env))))
                 (cond ((eq r :false) (%fp-bool nil))
                       ((or (eq l :empty) (eq r :empty)) '())
                       (t (%fp-bool t))))))
          ((equal op "or")
           (if (eq l t)
               (%fp-bool t)
               (let ((r (%fp-singleton-boolean
                         (funcall right focus env))))
                 (cond ((eq r t) (%fp-bool t))
                       ((or (eq l :empty) (eq r :empty)) '())
                       (t (%fp-bool nil))))))
          ((equal op "xor")
           (let ((r (%fp-singleton-boolean (funcall right focus env))))
             (if (or (eq l :empty) (eq r :empty))
                 '()
                 (%fp-bool (not (eq l r))))))
          ((equal op "implies")
           (let ((r (%fp-singleton-boolean (funcall right focus env))))
             (cond ((eq l :false) (%fp-bool t))
                   ((eq r t) (%fp-bool t))
                   ((or (eq l :empty) (eq r :empty)) '())
                   (t (%fp-bool nil))))))))))

(defun %fp-parse-implies ()
  (let ((left (%fp-parse-or)))
    (loop while (%fp-ident-p (%fp-peek) "implies")
          do (%fp-next)
             (setf left (%fp-logic-combiner "implies" left
                                            (%fp-parse-or))))
    left))

(%fp-binary-level %fp-parse-or %fp-parse-and ("or" "xor")
                  #'%fp-logic-combiner)

(%fp-binary-level %fp-parse-and %fp-parse-membership ("and")
                  #'%fp-logic-combiner)

(defun %fp-parse-membership ()
  (let ((left (%fp-parse-equality)))
    (loop for tok = (%fp-peek)
          while (%fp-ident-p tok "in" "contains")
          do (let ((op (%fp-token-value (%fp-next)))
                   (right (%fp-parse-equality)))
               (let ((l left) (r right))
                 (setf left
                       (lambda (focus env)
                         (let* ((needle-fn (if (equal op "in") l r))
                                (hay-fn (if (equal op "in") r l))
                                (needles (funcall needle-fn focus env))
                                (hay (funcall hay-fn focus env)))
                           (cond ((null needles) '())
                                 ((cdr needles)
                                  (%fp-error "~a needs a singleton ~
                                              operand" op))
                                 (t (%fp-bool
                                     (find-if
                                      (lambda (h)
                                        (eq t (%fp-item-equal
                                               (first needles) h)))
                                      hay))))))))))
    left))

(defun %fp-parse-equality ()
  (let ((left (%fp-parse-comparison)))
    (loop for tok = (%fp-peek)
          while (%fp-op-p tok "=" "!=" "~" "!~")
          do (let ((op (%fp-token-value (%fp-next)))
                   (right (%fp-parse-comparison))
                   (l left))
               (setf left
                     (lambda (focus env)
                       (let ((verdict (%fp-equal-collections
                                       (funcall l focus env)
                                       (funcall right focus env))))
                         (cond
                           ((member op '("=" "~") :test #'equal)
                            verdict)
                           ((null verdict) '())
                           (t (%fp-bool
                               (eq :false (first verdict))))))))))
    left))

(defun %fp-parse-comparison ()
  (let ((left (%fp-parse-union)))
    (loop for tok = (%fp-peek)
          while (%fp-op-p tok "<" ">" "<=" ">=")
          do (let ((op (%fp-token-value (%fp-next)))
                   (right (%fp-parse-union))
                   (l left))
               (setf left
                     (lambda (focus env)
                       (let ((a (%fp-single (funcall l focus env) op))
                             (b (%fp-single (funcall right focus env)
                                            op)))
                         (if (or (null a) (null b))
                             '()
                             (let ((c (%fp-compare a b)))
                               (cond
                                 ((eq c :incomparable)
                                  (%fp-error "cannot compare ~a ~
                                              with ~a" a b))
                                 ((eq c :empty) '())
                                 (t
                                  (%fp-bool
                                   (cond
                                     ((equal op "<") (minusp c))
                                     ((equal op ">") (plusp c))
                                     ((equal op "<=") (<= c 0))
                                     (t (>= c 0)))))))))))))
    left))

(defun %fp-parse-union ()
  (let ((left (%fp-parse-type-ops)))
    (loop while (%fp-op-p (%fp-peek) "|")
          do (%fp-next)
             (let ((right (%fp-parse-type-ops)) (l left))
               (setf left
                     (lambda (focus env)
                       (let ((all (append (funcall l focus env)
                                          (funcall right focus env))))
                         (remove-duplicates
                          all :from-end t
                          :test #'%fp-set-item-equal))))))
    left))

(defun %fp-parse-type-ops ()
  (let ((left (%fp-parse-additive)))
    (loop for tok = (%fp-peek)
          while (%fp-ident-p tok "is" "as")
          do (let* ((op (%fp-token-value (%fp-next)))
                    (type (%fp-parse-type-name))
                    (l left))
               (setf left
                     (if (equal op "is")
                         (lambda (focus env)
                           (let ((items (funcall l focus env)))
                             (if items
                                 (%fp-bool
                                  (every (lambda (item)
                                           (%fp-type-test item type))
                                         items))
                                 '())))
                         (lambda (focus env)
                           (let ((items (funcall l focus env)))
                             (when (cdr items)
                               (%fp-error "as needs a singleton"))
                             (remove-if-not
                              (lambda (item)
                                (%fp-type-test item type))
                              items)))))))
    left))

(defun %fp-parse-type-name ()
  (let ((tok (%fp-next)))
    (unless (eq (%fp-token-kind tok) :ident)
      (%fp-error "expected type name"))
    (let ((name (%fp-token-value tok)))
      (loop while (%fp-op-p (%fp-peek) ".")
            do (%fp-next)
               (setf name (format nil "~a.~a" name
                                  (%fp-token-value (%fp-next)))))
      name)))

(defun %fp-parse-additive ()
  (let ((left (%fp-parse-multiplicative)))
    (loop for tok = (%fp-peek)
          while (or (%fp-op-p tok "+" "-" "&"))
          do (let ((op (%fp-token-value (%fp-next)))
                   (right (%fp-parse-multiplicative))
                   (l left))
               (setf left
                     (lambda (focus env)
                       (let ((a (%fp-single (funcall l focus env) op))
                             (b (%fp-single (funcall right focus env)
                                            op)))
                         (cond
                           ((equal op "&")
                            (flet ((text (x)
                                     (if (or (null x)
                                             (%fp-objectp x)
                                             (eq x :null))
                                         ""
                                         (%fp-to-string-item x))))
                              (list (concatenate 'string (text a)
                                                 (text b)))))
                           ((or (null a) (null b)) '())
                           ;; null primitives (shells) are empty in
                           ;; arithmetic
                           ((or (eq a :null) (eq b :null)
                                (%fp-primitive-shell-p a)
                                (%fp-primitive-shell-p b))
                            '())
                           ((and (%fp-number-p a) (%fp-number-p b))
                            (list (let ((ea (%fp-exact a))
                                        (eb (%fp-exact b)))
                                    (if (equal op "+")
                                        (+ ea eb)
                                        (- ea eb)))))
                           ((and (fp-quantity-p a) (fp-quantity-p b))
                            (%fp-quantity-add a b (equal op "-")))
                           ;; bare numbers are dimensionless
                           ;; quantities for +/-
                           ((and (fp-quantity-p a) (%fp-number-p b))
                            (%fp-quantity-add
                             a (%make-quantity b "1")
                             (equal op "-")))
                           ((and (%fp-number-p a) (fp-quantity-p b))
                            (%fp-quantity-add
                             (%make-quantity a "1") b
                             (equal op "-")))
                           ((and (stringp a) (stringp b)
                                 (equal op "+"))
                            (list (concatenate 'string a b)))
                           ;; R5 integer64 strings join integer
                           ;; arithmetic
                           ((and (stringp a) (plusp (length a))
                                 (every #'digit-char-p a)
                                 (%fp-number-p b))
                            (list (if (equal op "+")
                                      (+ (parse-integer a)
                                         (%fp-exact b))
                                      (- (parse-integer a)
                                         (%fp-exact b)))))
                           ((and (stringp b) (plusp (length b))
                                 (every #'digit-char-p b)
                                 (%fp-number-p a))
                            (list (if (equal op "+")
                                      (+ (%fp-exact a)
                                         (parse-integer b))
                                      (- (%fp-exact a)
                                         (parse-integer b)))))
                           (t (%fp-error "cannot ~a ~a and ~a"
                                         op a b))))))))
    left))

(defun %fp-quantity-add (a b subtract)
  (if (or (member (fp-quantity-unit a) *non-ratio-units*
                  :test #'equal)
          (member (fp-quantity-unit b) *non-ratio-units*
                  :test #'equal))
      '()
      (multiple-value-bind (ma fa) (%fp-quantity-canonical a)
        (multiple-value-bind (mb fb) (%fp-quantity-canonical b)
          (if (equal fa fb)
              (let* ((sum (if subtract (- ma mb) (+ ma mb)))
                     (unit (fp-quantity-unit a))
                     (factor (%fp-unit-factor unit)))
                (list (%make-quantity (/ sum factor) unit)))
              '())))))

(defun %fp-parse-multiplicative ()
  (let ((left (%fp-parse-unary)))
    (loop for tok = (%fp-peek)
          while (or (%fp-op-p tok "*" "/")
                    (%fp-ident-p tok "div" "mod"))
          do (let ((op (%fp-token-value (%fp-next)))
                   (right (%fp-parse-unary))
                   (l left))
               (setf left
                     (lambda (focus env)
                       (let ((a (%fp-coerce-operand
                                 (%fp-single (funcall l focus env)
                                             op)))
                             (b (%fp-coerce-operand
                                 (%fp-single (funcall right focus
                                                      env)
                                             op))))
                         (cond
                           ((or (null a) (null b)) '())
                           ((and (%fp-number-p a) (%fp-number-p b))
                            (let ((ea (%fp-exact a))
                                  (eb (%fp-exact b)))
                              (cond
                                ((equal op "*") (list (* ea eb)))
                                ((equal op "/")
                                 (if (zerop eb)
                                     '()
                                     (list (/ ea eb))))
                                ((equal op "div")
                                 (if (zerop eb)
                                     '()
                                     (list (truncate ea eb))))
                                (t (if (zerop eb)
                                       '()
                                       (list (rem ea eb)))))))
                           ((or (fp-quantity-p a) (fp-quantity-p b))
                            (%fp-quantity-muldiv op a b))
                           (t (%fp-error "cannot ~a ~a and ~a"
                                         op a b))))))))
    left))

(defun %fp-coerce-operand (x)
  (if (and (%fp-objectp x) (%fp-member x "value")
           (or (%fp-member x "code") (%fp-member x "unit")))
      (%make-quantity (%fp-member x "value")
                      (or (%fp-member x "code")
                          (%fp-member x "unit")))
      x))

(defun %fp-quantity-muldiv (op a b)
  (flet ((unit (x) (and (fp-quantity-p x)
                        (%fp-normalise-unit (fp-quantity-unit x))))
         (magnitude (x) (%fp-exact (if (fp-quantity-p x)
                                       (fp-quantity-value x)
                                       x)))
         (dimensionless-p (u) (member u '("1" "" nil)
                                      :test #'equal)))
    (let ((ua (unit a)) (ub (unit b)))
      (cond
        ;; non-ratio-scale units take part in no arithmetic
        ((or (member ua *non-ratio-units* :test #'equal)
             (member ub *non-ratio-units* :test #'equal))
         '())
        ;; calendar units mix with nothing but scalars
        ((and (or (and ua (%fp-calendar-unit-p ua))
                  (and ub (%fp-calendar-unit-p ub)))
              (not (and (null ua) (%fp-number-p a)))
              (not (and (null ub) (%fp-number-p b)))
              (not (equal ua ub)))
         '())
        ((and (member op '("/" "div" "mod") :test #'equal)
              (zerop (magnitude b)))
         '())
        ;; div/mod: integer arithmetic over dimensionless operands
        ((member op '("div" "mod") :test #'equal)
         (if (and (dimensionless-p (or ua "1"))
                  (dimensionless-p (or ub "1")))
             (list (if (equal op "div")
                       (truncate (magnitude a) (magnitude b))
                       (rem (magnitude a) (magnitude b))))
             '()))
        (t
         (let* ((value (if (equal op "*")
                           (* (magnitude a) (magnitude b))
                           (/ (magnitude a) (magnitude b))))
                (u
                  (cond
                    ((equal op "*")
                     (cond ((dimensionless-p ua) ub)
                           ((dimensionless-p ub) ua)
                           (t (format nil "~a.~a" ua ub))))
                    ;; division
                    ((equal ua ub) "1")
                    ((dimensionless-p ub) ua)
                    ((dimensionless-p ua)
                     (format nil "1/~a" ub))
                    (t (format nil "~a/~a" ua ub)))))
           (list (if (and (equal u "1") (not (fp-quantity-p a))
                          (not (fp-quantity-p b)))
                    value
                    (%make-quantity value (or u "1"))))))))))

(defun %fp-parse-unary ()
  (let ((tok (%fp-peek)))
    (if (%fp-op-p tok "-" "+")
        (let ((op (%fp-token-value (%fp-next)))
              (operand (%fp-parse-unary)))
          (lambda (focus env)
            (let ((v (%fp-single (funcall operand focus env) op)))
              (cond ((null v) '())
                    ((%fp-number-p v)
                     (list (if (equal op "-") (- (%fp-exact v)) v)))
                    ((fp-quantity-p v)
                     (list (if (equal op "-")
                               (%make-quantity
                                (- (%fp-exact (fp-quantity-value v)))
                                (fp-quantity-unit v))
                               v)))
                    (t (%fp-error "unary ~a on ~a" op v))))))
        (%fp-parse-path))))

(defun %fp-parse-path ()
  (let ((left (%fp-parse-primary)))
    (loop
      (let ((tok (%fp-peek)))
        (cond
          ((%fp-op-p tok ".")
           (%fp-next)
           (setf left (%fp-parse-invocation left)))
          ((%fp-op-p tok "[")
           (%fp-next)
           (let ((index (%fp-parse-expression)) (l left))
             (%fp-expect-op "]")
             (setf left
                   (lambda (focus env)
                     (let* ((items (funcall l focus env))
                            (i (%fp-single (funcall index focus env)
                                           "index")))
                       (if (and (integerp i) (< -1 i (length items)))
                           (list (nth i items))
                           '()))))))
          (t (return left)))))))

(defun %fp-parse-primary ()
  (let ((tok (%fp-next)))
    (cond
      ((null tok) (%fp-error "unexpected end of expression"))
      ((eq (%fp-token-kind tok) :string)
       (let ((v (%fp-token-value tok)))
         ;; a string literal directly followed by a unit-less check
         ;; is just a string; quantity literals are number 'unit'
         (lambda (focus env)
           (declare (ignore focus env))
           (list v))))
      ((eq (%fp-token-kind tok) :number)
       (let ((v (%fp-token-value tok)))
         ;; number followed by a string literal = quantity
         (if (eq (%fp-token-kind (or (%fp-peek) (%tok :op "")))
                 :string)
             (let ((unit (%fp-token-value (%fp-next))))
               (lambda (focus env)
                 (declare (ignore focus env))
                 (list (%make-quantity v unit))))
             (if (%fp-ident-p (%fp-peek) "year" "years" "month"
                              "months" "week" "weeks" "day" "days"
                              "hour" "hours" "minute" "minutes"
                              "second" "seconds" "millisecond"
                              "milliseconds")
                 (let ((unit (%fp-token-value (%fp-next))))
                   (lambda (focus env)
                     (declare (ignore focus env))
                     (list (%make-quantity v unit))))
                 (lambda (focus env)
                   (declare (ignore focus env))
                   (list v))))))
      ((eq (%fp-token-kind tok) :temporal)
       (let ((v (%fp-token-value tok)))
         (lambda (focus env)
           (declare (ignore focus env))
           (list v))))
      ((eq (%fp-token-kind tok) :env)
       (let ((name (%fp-token-value tok)))
         (lambda (focus env)
           (declare (ignore focus))
           (let ((entry (and env (gethash name env :missing))))
             (cond ((eq entry :missing)
                    (%fp-error "undefined environment variable %~a"
                               name))
                   ((listp entry) entry)
                   (t (list entry)))))))
      ((eq (%fp-token-kind tok) :special)
       (let ((name (%fp-token-value tok)))
         (cond
           ((equal name "$this")
            (lambda (focus env)
              (let ((this (and env (gethash "$this" env :missing))))
                (if (or (null env) (eq this :missing))
                    focus
                    this))))
           ((equal name "$index")
            (lambda (focus env)
              (declare (ignore focus))
              (let ((i (and env (gethash "$index" env))))
                (if i (list i) '()))))
           (t (%fp-error "~a is not supported" name)))))
      ((%fp-op-p tok "(")
       (let ((inner (%fp-parse-expression)))
         (%fp-expect-op ")")
         inner))
      ((%fp-op-p tok "{")
       (%fp-expect-op "}")
       (lambda (focus env)
         (declare (ignore focus env))
         '()))
      ((eq (%fp-token-kind tok) :ident)
       (let ((name (%fp-token-value tok)))
         (cond
           ((equal name "true")
            (lambda (focus env) (declare (ignore focus env))
              (list t)))
           ((equal name "false")
            (lambda (focus env) (declare (ignore focus env))
              (list :false)))
           ;; function call or bare member in head position
           ((%fp-op-p (%fp-peek) "(")
            (%fp-compile-function
             name (lambda (focus env) (declare (ignore env)) focus)))
           (t
            (lambda (focus env)
              (declare (ignore env))
              (%fp-navigate focus name))))))
      (t (%fp-error "unexpected token ~a" (%fp-token-value tok))))))

(defun %fp-parse-invocation (left)
  (let ((tok (%fp-next)))
    (unless (member (%fp-token-kind tok) '(:ident :special))
      (%fp-error "expected member or function after ."))
    (let ((name (%fp-token-value tok)))
      (if (%fp-op-p (%fp-peek) "(")
          (%fp-compile-function name left)
          (lambda (focus env)
            (%fp-navigate (funcall left focus env) name))))))

(defun %fp-parse-arguments ()
  (%fp-expect-op "(")
  (if (%fp-op-p (%fp-peek) ")")
      (progn (%fp-next) '())
      (let ((args (list (%fp-parse-expression))))
        (loop while (%fp-op-p (%fp-peek) ",")
              do (%fp-next)
                 (push (%fp-parse-expression) args))
        (%fp-expect-op ")")
        (nreverse args))))

(defun %fp-child-env (env item index)
  (let ((child (make-hash-table :test #'equal)))
    (when env
      (maphash (lambda (k v) (setf (gethash k child) v)) env))
    (setf (gethash "$this" child) (list item)
          (gethash "$index" child) index)
    child))

(defun %fp-decimal-string (rational)
  (let* ((num (numerator rational))
         (den (denominator rational)))
    (loop for k from 0 to 40
          for scale = (expt 10 k)
          when (zerop (mod scale den))
            do (let* ((scaled (* num (/ scale den)))
                      (text (format nil "~d" (abs scaled))))
                 (return
                   (if (zerop k)
                       text
                       (let ((padded (format nil "~v,'0d" (1+ k)
                                             (abs scaled))))
                         (format nil "~:[~;-~]~a.~a"
                                 (minusp scaled)
                                 (subseq padded 0 (- (length padded)
                                                     k))
                                 (subseq padded (- (length padded)
                                                   k)))))))
          finally (return (format nil "~f" (float rational 1d0))))))

(defun %fp-to-string-item (item)
  (cond ((stringp item) item)
        ((integerp item) (format nil "~d" item))
        ((rationalp item) (%fp-decimal-string item))
        ((floatp item) (format nil "~f" item))
        ((eq item t) "true")
        ((eq item :false) "false")
        ((fp-temporal-p item) (fp-temporal-text item))
        ((fp-quantity-p item)
         (format nil "~a '~a'" (fp-quantity-value item)
                 (fp-quantity-unit item)))
        (t (%fp-error "cannot convert ~a to string" item))))

(defparameter +base64-chars+
  "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/")

(defun %fp-transcode (direction scheme item)
  (labels ((b64-encode (octets chars pad)
             (let ((out (make-string-output-stream)))
               (loop for i from 0 below (length octets) by 3
                     do (let* ((b0 (aref octets i))
                               (b1 (when (< (1+ i) (length octets))
                                     (aref octets (1+ i))))
                               (b2 (when (< (+ i 2) (length octets))
                                     (aref octets (+ i 2)))))
                          (write-char (char chars (ash b0 -2)) out)
                          (write-char
                           (char chars
                                 (logior (ash (logand b0 3) 4)
                                         (if b1 (ash b1 -4) 0)))
                           out)
                          (if b1
                              (write-char
                               (char chars
                                     (logior (ash (logand b1 15) 2)
                                             (if b2 (ash b2 -6) 0)))
                               out)
                              (when pad (write-char #\= out)))
                          (if b2
                              (write-char
                               (char chars (logand b2 63)) out)
                              (when pad (write-char #\= out)))))
               (get-output-stream-string out)))
           (b64-decode (text chars)
             (let ((out (make-array (length text)
                                    :element-type '(unsigned-byte 8)
                                    :fill-pointer 0))
                   (acc 0) (bits 0))
               (loop for ch across text
                     unless (char= ch #\=)
                       do (let ((v (position ch chars)))
                            (unless v
                              (%fp-error "bad base64 input"))
                            (setf acc (logior (ash acc 6) v))
                            (incf bits 6)
                            (when (>= bits 8)
                              (decf bits 8)
                              (vector-push (ldb (byte 8 bits) acc)
                                           out))))
               (sb-ext:octets-to-string
                (coerce out '(simple-array (unsigned-byte 8) (*)))
                :external-format :utf-8)))
           (url-chars ()
             (substitute #\_ #\/ (substitute #\- #\+
                                            +base64-chars+))))
    (let ((encode (equal direction "encode")))
      (cond
        ((equal scheme "base64")
         (list (if encode
                   (b64-encode (sb-ext:string-to-octets item)
                               +base64-chars+ t)
                   (b64-decode item +base64-chars+))))
        ((equal scheme "urlbase64")
         (list (if encode
                   (b64-encode (sb-ext:string-to-octets item)
                               (url-chars) t)
                   (b64-decode item (url-chars)))))
        ((equal scheme "hex")
         (list (if encode
                   (format nil "~(~{~2,'0x~}~)"
                           (coerce (sb-ext:string-to-octets item)
                                   'list))
                   (sb-ext:octets-to-string
                    (coerce
                     (loop for i from 0 below (length item) by 2
                           collect (parse-integer item :start i
                                                       :end (+ i 2)
                                                       :radix 16))
                     '(simple-array (unsigned-byte 8) (*)))
                    :external-format :utf-8))))
        (t (%fp-error "unknown coding ~a" scheme))))))

(defun %fp-children (item)
  (if (%fp-objectp item)
      (let ((table (%fp-member-table item))
            (out '()))
        (maphash
         (lambda (key v)
           (let ((shadow-p (and (plusp (length key))
                                (char= #\_ (char key 0)))))
             (unless (or (equal key "resourceType")
                         ;; shadow with a value twin: handled there
                         (and shadow-p
                              (nth-value 1 (gethash (subseq key 1)
                                                    table))))
               (setf out
                     (append out
                             (if shadow-p
                                 ;; shadow without a twin: the child is
                                 ;; only a null-primitive shell
                                 (%fp-item->collection v)
                                 (%fp-shelled-collection
                                  v (gethash (format nil "_~a" key)
                                             table))))))))
         table)
        out)
      '()))

(defun %fp-compile-function (name left)
  ;; ofType/is/as in function form take a bare type name, not an
  ;; expression: intercept before argument compilation
  (when (member name '("ofType" "is" "as") :test #'equal)
    (%fp-expect-op "(")
    (let ((type (%fp-parse-type-name)))
      (%fp-expect-op ")")
      (return-from %fp-compile-function
        (cond
          ((equal name "is")
           (lambda (focus env)
             (let ((items (funcall left focus env)))
               (if items
                   (%fp-bool (every (lambda (item)
                                      (%fp-type-test item type))
                                    items))
                   '()))))
          ((equal name "as")
           (lambda (focus env)
             (let ((items (funcall left focus env)))
               (when (cdr items)
                 (%fp-error "as() needs a singleton"))
               (remove-if-not (lambda (item)
                                (%fp-type-test item type))
                              items))))
          (t                            ; ofType filters
           (lambda (focus env)
             (loop for item in (funcall left focus env)
                   when (%fp-type-test item type)
                     collect item)))))))
  (let ((args (%fp-parse-arguments)))
    (macrolet
        ((deffn ((&rest arg-names) &body body)
           `(let ,(loop for a in arg-names
                        for i from 0
                        collect `(,a (nth ,i args)))
              (declare (ignorable ,@arg-names))
              (lambda (focus env)
                (let ((input (funcall left focus env)))
                  (declare (ignorable input))
                  ,@body)))))
      (flet ((arg-single (fn focus env what)
               (and fn (%fp-single (funcall fn focus env) what))))
        (cond
          ;; existence
          ((equal name "empty")
           (deffn () (%fp-bool (null input))))
          ((equal name "exists")
           (let ((crit (first args)))
             (lambda (focus env)
               (let ((input (funcall left focus env)))
                 (%fp-bool
                  (if crit
                      (loop for item in input
                            for i from 0
                            thereis (%fp-criterion-true-p (progn
                                           (funcall crit (list item)
                                                    (%fp-child-env
                                                     env item i)))))
                      input))))))
          ((equal name "all")
           (let ((crit (first args)))
             (lambda (focus env)
               (let ((input (funcall left focus env)))
                 (%fp-bool
                  (loop for item in input
                        for i from 0
                        always (%fp-criterion-true-p (progn
                                      (funcall crit (list item)
                                               (%fp-child-env
                                                env item i))))))))))
          ((member name '("allTrue" "anyTrue" "allFalse" "anyFalse")
                   :test #'equal)
           (deffn ()
             (let ((outsider (find-if-not
                              (lambda (item)
                                (member item '(t :false)))
                              input)))
               (when outsider
                 (%fp-error "~a on a non-boolean item ~a"
                            name outsider)))
             (let ((trues (count t input))
                   (falses (count :false input)))
               (%fp-bool
                (cond ((equal name "allTrue") (zerop falses))
                      ((equal name "anyTrue") (plusp trues))
                      ((equal name "allFalse") (zerop trues))
                      (t (plusp falses)))))))
          ((equal name "single")
           (deffn ()
             (cond ((null input) '())
                   ((cdr input)
                    (%fp-error "single() on ~d items"
                               (length input)))
                   ;; a null-valued primitive has no single value
                   ((or (eq (first input) :null)
                        (%fp-primitive-shell-p (first input)))
                    '())
                   (t input))))
          ((equal name "type")
           (deffn ()
             (loop for item in input
                   collect
                   (multiple-value-bind (namespace type)
                       (cond ((stringp item)
                              ;; document leaves: the only strings
                              ;; type() sees in practice
                              (values "FHIR" "string"))
                             ((integerp item)
                              (values "System" "Integer"))
                             ((%fp-number-p item)
                              (values "System" "Decimal"))
                             ((member item '(t :false))
                              (values "System" "Boolean"))
                             ((fp-quantity-p item)
                              (values "System" "Quantity"))
                             ((fp-temporal-p item)
                              (values "System"
                                      (case (fp-temporal-kind item)
                                        (:date "Date")
                                        (:datetime "DateTime")
                                        (t "Time"))))
                             ((%fp-resource-p item)
                              (values "FHIR"
                                      (%fp-resource-type item)))
                             ((%fp-primitive-shell-p item)
                              (values "FHIR" "string"))
                             (t (values "FHIR" "Element")))
                     (%obj "namespace" namespace "name" type)))))
          ((equal name "count")
           (deffn () (list (length input))))
          ((equal name "distinct")
           (deffn ()
             (remove-duplicates input :from-end t
                                :test #'%fp-set-item-equal)))
          ((equal name "isDistinct")
           (deffn ()
             (%fp-bool (= (length input)
                          (length (remove-duplicates
                                   input
                                   :test #'%fp-set-item-equal))))))
          ;; filtering and projection
          ((equal name "where")
           (let ((crit (first args)))
             (lambda (focus env)
               (loop for item in (funcall left focus env)
                     for i from 0
                     when (%fp-criterion-true-p (progn
                                 (funcall crit (list item)
                                          (%fp-child-env env item i))))
                       collect item))))
          ((equal name "select")
           (let ((projection (first args)))
             (lambda (focus env)
               (loop for item in (funcall left focus env)
                     for i from 0
                     append (funcall projection (list item)
                                     (%fp-child-env env item i))))))
          ((equal name "repeat")
           (let ((projection (first args)))
             (lambda (focus env)
               (let ((seen '()) (frontier (funcall left focus env)))
                 (flet ((known (item)
                          (find-if (lambda (s)
                                     (eq t (%fp-item-equal item s)))
                                   seen)))
                   (loop while frontier
                         do (let ((next '()))
                              (dolist (item frontier)
                                (dolist (out (funcall
                                              projection (list item)
                                              (%fp-child-env env item
                                                             0)))
                                  (unless (known out)
                                    (push out seen)
                                    (push out next))))
                              (setf frontier (nreverse next)))))
                 (nreverse seen)))))
          ;; subsetting
          ((equal name "first") (deffn () (subseq input 0 (min 1 (length input)))))
          ((equal name "last")
           (deffn () (last input)))
          ((equal name "tail")
           (deffn () (rest input)))
          ((equal name "skip")
           (deffn (n)
             (let ((count (arg-single n focus env "skip")))
               (if (integerp count)
                   (nthcdr (max 0 count) input)
                   input))))
          ((equal name "take")
           (deffn (n)
             (let ((count (arg-single n focus env "take")))
               (if (and (integerp count) (plusp count))
                   (subseq input 0 (min count (length input)))
                   '()))))
          ((member name '("subsetOf" "supersetOf") :test #'equal)
           ;; multiset inclusion: each element of the smaller side
           ;; consumes one match
           (deffn (other)
             (let* ((them (funcall other focus env))
                    (small (if (equal name "subsetOf") input them))
                    (big (copy-list
                          (if (equal name "subsetOf") them input))))
               (%fp-bool
                (loop for item in small
                      for match = (find-if
                                   (lambda (h)
                                     (eq t (%fp-item-equal item h)))
                                   big)
                      always match
                      do (setf big (remove match big :count 1
                                           :test #'eq)))))))
          ((equal name "intersect")
           (deffn (other)
             (let ((them (funcall other focus env)))
               (remove-duplicates
                (remove-if-not
                 (lambda (item)
                   (find-if (lambda (o)
                              (%fp-set-item-equal item o))
                            them))
                 input)
                :from-end t
                :test #'%fp-set-item-equal))))
          ((equal name "exclude")
           (deffn (other)
             (let ((them (funcall other focus env)))
               (remove-if
                (lambda (item)
                  (find-if (lambda (o)
                             (%fp-set-item-equal item o))
                           them))
                input))))
          ((member name '("union" "combine") :test #'equal)
           (deffn (other)
             (let ((all (append input (funcall other focus env))))
               (if (equal name "combine")
                   all
                   (remove-duplicates
                    all :from-end t
                    :test #'%fp-set-item-equal)))))
          ;; conversion
          ((equal name "iif")
           (let ((criterion (first args))
                 (then (second args))
                 (else (third args)))
             (lambda (focus env)
               (let ((verdict (%fp-singleton-boolean
                               (funcall criterion focus env))))
                 (cond ((eq verdict t) (funcall then focus env))
                       (else (funcall else focus env))
                       (t '()))))))
          ((equal name "toString")
           (deffn ()
             (let ((item (and (not (cdr input)) (first input))))
               (if (and item (not (eq item :null)))
                   (list (%fp-to-string-item item))
                   '()))))
          ((member name '("toInteger" "toLong") :test #'equal)
           (deffn ()
             (let ((item (and (not (cdr input)) (first input))))
               (cond ((integerp item) (list item))
                     ((and (stringp item) (plusp (length item))
                           (every #'digit-char-p
                                  (if (find (char item 0) "+-")
                                      (subseq item 1)
                                      item)))
                      (list (parse-integer item)))
                     ((eq item t) (list 1))
                     ((eq item :false) (list 0))
                     (t '())))))
          ((equal name "toDecimal")
           (deffn ()
             (let ((item (and (not (cdr input)) (first input))))
               (cond ((floatp item) (list item))
                     ((rationalp item) (list (float item 1d0)))
                     ((eq item t) (list 1.0d0))
                     ((eq item :false) (list 0.0d0))
                     ((stringp item)
                      (let ((v (ignore-errors
                                (let ((*read-default-float-format*
                                        'double-float))
                                  (read-from-string item)))))
                        (if (%fp-number-p v)
                            (list (float v 1d0))
                            '())))
                     (t '())))))
          ((equal name "toBoolean")
           (deffn ()
             (let ((item (and (not (cdr input)) (first input))))
               (cond ((member item '(t :false)) (list item))
                     ((member item '(1) :test #'eql) (list t))
                     ((member item '(0) :test #'eql) (list :false))
                     ((and (stringp item)
                           (member (string-downcase item)
                                   '("true" "t" "yes" "1")
                                   :test #'equal))
                      (list t))
                     ((and (stringp item)
                           (member (string-downcase item)
                                   '("false" "f" "no" "0")
                                   :test #'equal))
                      (list :false))
                     (t '())))))
          ((equal name "toQuantity")
           (deffn (unit)
             (let ((item (and (not (cdr input)) (first input)))
                   (target (and unit (arg-single unit focus env
                                                 "toQuantity"))))
               (let ((quantity
                       (cond ((fp-quantity-p item) item)
                             ((%fp-number-p item)
                              (%make-quantity item "1"))
                             ((and (%fp-objectp item)
                                   (%fp-member item "value"))
                              (%make-quantity
                               (%fp-member item "value")
                               (or (%fp-member item "code")
                                   (%fp-member item "unit") "1")))
                             (t nil))))
                 (cond ((null quantity) '())
                       ((or (null target)
                            (equal target
                                   (fp-quantity-unit quantity)))
                        (list quantity))
                       (t
                        ;; commensurable targets convert (calendar
                        ;; and metric families; a month is 30 days)
                        (multiple-value-bind (magnitude family)
                            (%fp-quantity-canonical quantity)
                          (multiple-value-bind (tmag tfamily)
                              (%fp-quantity-canonical
                               (%make-quantity 1 target))
                            (let ((bridged
                                    (cond ((equal family tfamily)
                                           magnitude)
                                          ((and (eq family :months)
                                                (eq tfamily
                                                    :seconds))
                                           (* magnitude 2592000))
                                          (t nil))))
                              (if bridged
                                  (list (%make-quantity
                                         (/ bridged tmag) target))
                                  '()))))))))))
          ((member name '("convertsToInteger" "convertsToDecimal"
                          "convertsToBoolean" "convertsToString"
                          "convertsToQuantity" "convertsToLong")
                   :test #'equal)
           ;; delegate to the to* twin: convertible = non-empty
           (let* ((twin (let ((*fp-tokens*
                                (%fp-lex (format nil "$this.to~a()"
                                                 (subseq name 10)))))
                          (%fp-parse-expression))))
             (lambda (focus env)
               (let ((input (funcall left focus env)))
                 (if (null input)
                     '()
                     (%fp-bool
                      (funcall twin input
                               (%fp-child-env env (first input)
                                              0))))))))
          ;; strings
          ((equal name "length")
           (deffn ()
             (let ((item (%fp-single input "length")))
               (if (stringp item) (list (length item)) '()))))
          ((member name '("indexOf" "lastIndexOf") :test #'equal)
           (deffn (sub)
             (let ((item (%fp-single input name))
                   (needle (arg-single sub focus env name)))
               (if (and (stringp item) (stringp needle))
                   (list (or (search needle item
                                     :from-end
                                     (equal name "lastIndexOf"))
                             -1))
                   '()))))
          ((equal name "trim")
           (deffn ()
             (let ((item (%fp-single input "trim")))
               (if (stringp item)
                   (list (string-trim '(#\Space #\Tab #\Newline
                                        #\Return)
                                      item))
                   '()))))
          ((equal name "split")
           (deffn (separator)
             (let ((item (%fp-single input "split"))
                   (sep (arg-single separator focus env "split")))
               (cond ((not (and (stringp item) (stringp sep))) '())
                     ((zerop (length sep)) (list item))
                     (t (loop with start = 0
                              for pos = (search sep item
                                                :start2 start)
                              collect (subseq item start pos)
                              while pos
                              do (setf start (+ pos
                                                (length sep)))))))))
          ((equal name "join")
           (deffn (separator)
             (if (null input)
                 '()
                 (let ((sep (or (and separator
                                     (arg-single separator focus env
                                                 "join"))
                                ""))
                       ;; scalar-convertible items only: primitive
                       ;; shells and complexes are not joinable text
                       (parts (loop for item in input
                                    unless (or (%fp-objectp item)
                                               (eq item :null))
                                      collect (%fp-to-string-item
                                               item))))
                   (list (format nil (format nil "~~{~~a~~^~a~~}"
                                             sep)
                                 parts))))))
          ((equal name "toChars")
           (deffn ()
             (let ((item (%fp-single input "toChars")))
               (if (stringp item)
                   (map 'list #'string item)
                   '()))))
          ((equal name "substring")
           (deffn (start len)
             (let ((item (%fp-single input "substring"))
                   (from (arg-single start focus env "substring"))
                   (count (and len (arg-single len focus env
                                               "substring"))))
               (if (and (stringp item) (integerp from)
                        (< -1 from (length item)))
                   (list (subseq item from
                                 (if (integerp count)
                                     (min (length item) (+ from count))
                                     (length item))))
                   '()))))
          ((member name '("startsWith" "endsWith" "contains")
                   :test #'equal)
           (deffn (sub)
             (let ((item (%fp-single input name))
                   (needle (arg-single sub focus env name)))
               (if (and (stringp item) (stringp needle))
                   (%fp-bool
                    (cond
                      ((equal name "startsWith")
                       (eql 0 (search needle item)))
                      ((equal name "endsWith")
                       (let ((miss (- (length item) (length needle))))
                         (and (>= miss 0)
                              (string= needle item :start2 miss))))
                      (t (search needle item))))
                   '()))))
          ((member name '("upper" "lower") :test #'equal)
           (deffn ()
             (let ((item (%fp-single input name)))
               (if (stringp item)
                   (list (if (equal name "upper")
                             (string-upcase item)
                             (string-downcase item)))
                   '()))))
          ((equal name "replace")
           (deffn (pattern substitution)
             (let ((item (%fp-single input "replace"))
                   (from (arg-single pattern focus env "replace"))
                   (to (arg-single substitution focus env "replace")))
               (if (and (stringp item) (stringp from) (stringp to))
                   (list
                    (if (zerop (length from))
                        ;; empty pattern surrounds every character
                        (format nil "~a~{~c~a~}" to
                                (loop for ch across item
                                      append (list ch to)))
                        (with-output-to-string (s)
                          (loop with start = 0
                                for pos = (search from item
                                                  :start2 start)
                                while pos
                                do (write-string item s :start start
                                                        :end pos)
                                   (write-string to s)
                                   (setf start (+ pos (length from)))
                                finally (write-string item s
                                                      :start start)))))
                   '()))))
          ((member name '("matches" "matchesFull") :test #'equal)
           ;; dotall is always on; flags accept exactly i and m;
           ;; matchesFull anchors both ends
           (deffn (pattern flags)
             (let ((item (%fp-single input name))
                   (regex (arg-single pattern focus env name))
                   (mode (and flags (arg-single flags focus env
                                                name))))
               (when (and (stringp mode)
                          (notevery (lambda (ch) (find ch "im"))
                                    mode))
                 (%fp-error "invalid regex flags ~s" mode))
               (if (and (stringp item) (stringp regex))
                   (let* ((multiline (and (stringp mode)
                                          (find #\m mode)))
                          (prefix (format nil "(?s~@[~a~])"
                                          (and (stringp mode) mode)))
                          (body (cond
                                  ((not (equal name "matchesFull"))
                                   regex)
                                  (multiline
                                   (format nil "^(?:~a)$" regex))
                                  (t (format nil "\\A(?:~a)\\z"
                                             regex)))))
                     (%fp-bool
                      (cl-ppcre:scan
                       (concatenate 'string prefix body)
                       item)))
                   '()))))
          ((equal name "replaceMatches")
           (deffn (pattern substitution)
             (let ((item (%fp-single input "replaceMatches"))
                   (regex (arg-single pattern focus env
                                      "replaceMatches"))
                   (to (arg-single substitution focus env
                                   "replaceMatches")))
               (if (and (stringp item) (stringp regex) (stringp to))
                   (list (cl-ppcre:regex-replace-all
                          (concatenate 'string "(?s)" regex) item
                          ;; $N group references -> ppcre \N
                          (cl-ppcre:regex-replace-all
                           "\\$(\\d)" to "\\\\\\1")))
                   '()))))
          ((member name '("escape" "unescape") :test #'equal)
           (deffn (target)
             (let ((item (%fp-single input name))
                   (kind (arg-single target focus env name)))
               (cond
                 ((not (and (stringp item) (stringp kind))) '())
                 ((equal kind "html")
                  (list
                   (if (equal name "escape")
                       (with-output-to-string (s)
                         (loop for ch across item
                               do (case ch
                                    (#\< (write-string "&lt;" s))
                                    (#\> (write-string "&gt;" s))
                                    (#\& (write-string "&amp;" s))
                                    (#\" (write-string "&quot;" s))
                                    (#\' (write-string "&#39;" s))
                                    (t (write-char ch s)))))
                       (let ((out item))
                         (dolist (pair '(("&lt;" . "<")
                                         ("&gt;" . ">")
                                         ("&quot;" . "\"")
                                         ("&#39;" . "'")
                                         ("&amp;" . "&"))
                                  out)
                           (setf out (cl-ppcre:regex-replace-all
                                      (cl-ppcre:quote-meta-chars
                                       (car pair))
                                      out (cdr pair))))))))
                 ((equal kind "json")
                  (list
                   (if (equal name "escape")
                       (with-output-to-string (s)
                         (loop for ch across item
                               do (case ch
                                    (#\" (write-string "\\\"" s))
                                    (#\\ (write-string "\\\\" s))
                                    (#\Newline
                                     (write-string "\\n" s))
                                    (#\Return
                                     (write-string "\\r" s))
                                    (#\Tab (write-string "\\t" s))
                                    (t (write-char ch s)))))
                       (with-output-to-string (s)
                         (loop with i = 0
                               while (< i (length item))
                               do (let ((ch (char item i)))
                                    (if (and (char= ch #\\)
                                             (< (1+ i)
                                                (length item)))
                                        (progn
                                          (incf i)
                                          (case (char item i)
                                            (#\n (write-char
                                                  #\Newline s))
                                            (#\r (write-char
                                                  #\Return s))
                                            (#\t (write-char
                                                  #\Tab s))
                                            ((#\" #\\ #\/)
                                             (write-char
                                              (char item i) s))
                                            ;; unknown escapes stay
                                            ;; untouched
                                            (t (write-char #\\ s)
                                               (write-char
                                                (char item i) s))))
                                        (write-char ch s))
                                    (incf i)))))))
                 (t (%fp-error "unknown escape target ~a" kind))))))
          ((member name '("encode" "decode") :test #'equal)
           (deffn (coding)
             (let ((item (%fp-single input name))
                   (scheme (arg-single coding focus env name)))
               (if (and (stringp item) (stringp scheme))
                   (%fp-transcode name scheme item)
                   '()))))
          ;; math
          ((member name '("abs" "ceiling" "floor" "truncate"
                          "sqrt" "exp" "ln" "log10")
                   :test #'equal)
           (when args
             (%fp-error "~a takes no arguments" name))
           (deffn ()
             (let* ((raw (%fp-single input name))
                    (quantity (and (fp-quantity-p raw) raw))
                    (item (if quantity
                              (fp-quantity-value quantity)
                              raw)))
               (if (%fp-number-p item)
                   (flet ((wrap (v)
                            (list
                             (if quantity
                                 (%make-quantity
                                  v (fp-quantity-unit quantity))
                                 v))))
                     (let ((exact (%fp-exact item)))
                       (case (intern (string-upcase name) :keyword)
                         (:abs (wrap (abs exact)))
                         (:ceiling (wrap (ceiling exact)))
                         (:floor (wrap (floor exact)))
                         (:truncate (wrap (truncate exact)))
                         (:sqrt (if (minusp exact)
                                    '()
                                    (wrap (sqrt (float exact 1d0)))))
                         (:exp (wrap (exp (float exact 1d0))))
                         (:ln (if (plusp exact)
                                  (wrap (log (float exact 1d0)))
                                  '()))
                         (:log10 (if (plusp exact)
                                     (wrap (log (float exact 1d0)
                                                10d0))
                                     '())))))
                   '()))))
          ((equal name "round")
           ;; half away from zero (CL ROUND is banker's), optional
           ;; decimal-place precision; quantities keep their unit
           (deffn (precision)
             (let* ((raw (%fp-single input "round"))
                    (quantity (and (fp-quantity-p raw) raw))
                    (item (if quantity
                              (fp-quantity-value quantity)
                              raw))
                    (places (and precision
                                 (arg-single precision focus env
                                             "round"))))
               (if (%fp-number-p item)
                   (let* ((exact (%fp-exact item))
                          (scale (expt 10 (if (integerp places)
                                              places 0)))
                          (scaled (* exact scale))
                          (rounded (if (minusp scaled)
                                       (- (floor (+ (- scaled) 1/2)))
                                       (floor (+ scaled 1/2))))
                          (value (/ rounded scale)))
                     (list (if quantity
                               (%make-quantity
                                value (fp-quantity-unit quantity))
                               value)))
                   '()))))
          ((equal name "log")
           (deffn (base)
             (let ((item (%fp-single input "log"))
                   (b (and base (arg-single base focus env "log"))))
               (if (and (%fp-number-p item) (%fp-number-p b)
                        (plusp (%fp-exact item))
                        (plusp (%fp-exact b)))
                   (list (log (float (%fp-exact item) 1d0)
                              (float (%fp-exact b) 1d0)))
                   '()))))
          ((equal name "power")
           (deffn (exponent)
             (let ((base (%fp-single input "power"))
                   (e (arg-single exponent focus env "power")))
               (if (and (%fp-number-p base) (%fp-number-p e))
                   (let ((result
                           (if (and (integerp base) (integerp e)
                                    (not (minusp e)))
                               (expt base e)
                               (expt (float (%fp-exact base) 1d0)
                                     (float (%fp-exact e) 1d0)))))
                     ;; a complex result is unrepresentable -> empty
                     (if (complexp result) '() (list result)))
                   '()))))
          ;; misc
          ((equal name "not")
           (deffn ()
             (case (%fp-singleton-boolean input)
               ((t) (%fp-bool nil))
               (:false (%fp-bool t))
               (t '()))))
          ((equal name "trace")
           (deffn (label)
             (format *trace-output* "~&[fhirpath trace ~a] ~a~%"
                     (arg-single label focus env "trace") input)
             input))
          ((equal name "now")
           (deffn ()
             (list (%make-temporal :datetime (%iso-now)))))
          ((equal name "today")
           (deffn ()
             (list (%make-temporal :date
                                   (subseq (%iso-now) 0 10)))))
          ((equal name "children")
           (deffn ()
             (loop for item in input append (%fp-children item))))
          ((equal name "descendants")
           (deffn ()
             (let ((out '()) (frontier input))
               (loop while frontier
                     do (let ((level (loop for item in frontier
                                           append (%fp-children
                                                   item))))
                          (setf out (append out level)
                                frontier level)))
               out)))
          ((equal name "hasValue")
           (deffn ()
             (%fp-bool (and input (not (cdr input))
                            (not (%fp-objectp (first input)))))))
          ((equal name "extension")
           (deffn (url)
             (let ((wanted (arg-single url focus env "extension")))
               (loop for item in input
                     append (loop for ext in (%fp-navigate-item
                                              item "extension")
                                  when (equal wanted
                                              (and (%fp-objectp ext)
                                                   (%fp-member
                                                    ext "url")))
                                    collect ext)))))
          ((equal name "htmlChecks")
           (deffn () (%fp-bool t)))     ; narrative checks: vacuous
          ((equal name "resolve")
           (deffn ()
             (if *fhirpath-resolver*
                 (loop for item in input
                       for ref = (cond ((stringp item) item)
                                       ((%fp-objectp item)
                                        (%fp-member item
                                                    "reference")))
                       when ref
                         append (funcall *fhirpath-resolver* ref))
                 '())))
          ((equal name "memberOf")
           (deffn (vs)
             (let ((url (arg-single vs focus env "memberOf")))
               (if (and *fhirpath-memberof* url)
                   (let ((item (%fp-single input "memberOf")))
                     (if item
                         (%fp-bool (funcall *fhirpath-memberof*
                                            item url))
                         '()))
                   '()))))
          ((equal name "conformsTo")
           ;; profile conformance inside an expression: out of scope
           (deffn () '()))
          (t (%fp-error "FHIRPath function ~a is not implemented"
                        name)))))))

(defun %fp-compile (expression)
  (let ((*fp-tokens* (%fp-lex expression)))
    (let ((compiled (%fp-parse-expression)))
      (when *fp-tokens*
        (%fp-error "trailing tokens after expression: ~a"
                   (%fp-token-value (first *fp-tokens*))))
      compiled)))

(defvar *fhirpath-cache* (make-hash-table :test #'equal))
(defvar *fhirpath-cache-lock*
  (sb-thread:make-mutex :name "fhirabend-fhirpath"))

(defun fhirpath-compile (expression)
  (sb-thread:with-mutex (*fhirpath-cache-lock*)
    (or (gethash expression *fhirpath-cache*)
        (setf (gethash expression *fhirpath-cache*)
              (%fp-compile expression)))))

(defun fhirpath-eval (expression resource &key env)
  (let ((environment (make-hash-table :test #'equal))
        ;; node input gets a member memo for the evaluation unless
        ;; the caller already scoped one
        (*node-members* (or *node-members*
                            (and (%fp-node-p resource)
                                 (make-hash-table :test #'eql))))
        ;; the front cache carries over only with an inherited memo
        (*node-members-last* (and *node-members* *node-members-last*)))
    (when env
      (maphash (lambda (k v) (setf (gethash k environment) v)) env))
    (unless (gethash "resource" environment)
      (setf (gethash "resource" environment) (list resource)))
    (unless (gethash "context" environment)
      (setf (gethash "context" environment) (list resource)))
    (funcall (fhirpath-compile expression)
             (if resource (list resource) '())
             environment)))

(defun fp->json (item)
  (cond ((eq item :false) nil)
        ((and (rationalp item) (not (integerp item)))
         (float item 1d0))
        ((fp-temporal-p item) (fp-temporal-text item))
        ((fp-quantity-p item)
         (%obj "value" (fp->json (fp-quantity-value item))
               "unit" (fp-quantity-unit item)))
        ;; document handles leave the engine as eager values
        ((%fp-node-p item) (jaysimd:json-value item))
        (t item)))

(defun fhirpath-true-p (result)
  (equal result (list t)))
