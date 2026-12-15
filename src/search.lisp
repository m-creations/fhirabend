;;; SPDX-FileCopyrightText: © 2023 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:fhirabend)

(defun %split-string (string separator)
  (loop with result = '() with start = 0
        for pos = (position separator string :start start)
        do (push (subseq string start pos) result)
           (if pos (setf start (1+ pos))
               (return (nreverse result)))))

(defun %search-param (rtype code)
  (gethash (cons rtype code) *search-param-registry*))

(defun %url-decode (string)
  (let ((octets (make-array (length string) :element-type '(unsigned-byte 8)
                                            :adjustable t :fill-pointer 0)))
    (flet ((put (code) (vector-push-extend code octets)))
      (loop with i = 0
            while (< i (length string))
            do (let ((ch (char string i)))
                 (case ch
                   (#\+ (put (char-code #\Space)) (incf i))
                   (#\% (let ((code (and (< (+ i 2) (length string))
                                         (parse-integer string
                                                        :start (1+ i)
                                                        :end (+ i 3)
                                                        :radix 16
                                                        :junk-allowed t))))
                          (cond (code (put code) (incf i 3))
                                (t (put (char-code ch)) (incf i)))))
                   (t
                    ;; characters the client sent raw go back to octets
                    (loop for byte across (sb-ext:string-to-octets
                                           (string ch) :external-format :utf-8)
                          do (put byte))
                    (incf i))))))
    (handler-case
        (sb-ext:octets-to-string (coerce octets '(vector (unsigned-byte 8)))
                                 :external-format :utf-8)
      (error ()
        ;; invalid UTF-8 from the client: fall back to latin-1
        (sb-ext:octets-to-string (coerce octets '(vector (unsigned-byte 8)))
                                 :external-format :latin-1)))))

(defun %parse-query-string (query)
  (when (and query (plusp (length query)))
    (loop for pair in (%split-string query #\&)
          for eq = (position #\= pair)
          when (and eq (plusp eq))
            collect (cons (%url-decode (subseq pair 0 eq))
                          (%url-decode (subseq pair (1+ eq)))))))

(defun %split-fhir-values (value separator)
  (let ((parts '()) (current (make-string-output-stream)))
    (loop with i = 0
          while (< i (length value))
          do (let ((ch (char value i)))
               (cond
                 ((and (char= ch #\\) (< (1+ i) (length value)))
                  (write-char (char value (1+ i)) current)
                  (incf i 2))
                 ((char= ch separator)
                  (push (get-output-stream-string current) parts)
                  (incf i))
                 (t (write-char ch current) (incf i)))))
    (push (get-output-stream-string current) parts)
    (nreverse parts)))

(defstruct (%query-builder (:conc-name %qb-))
  (params '())                          ; reversed
  (count 0)
  ;; ts_rank expressions of the full-text predicates, for
  ;; Bundle.entry.search.score; empty means no score
  (ranks '())
  ;; (or-string . arms) per disjunction a scan may be split along
  (arms '())
  ;; the parameter type of each clause %COMPILE-SIMPLE-CLAUSE
  ;; wrote; decides whether the statement may be named
  (kinds '()))

(defun %note-arms (qb frags)
  (let ((clause (format nil "(~{~a~^ OR ~})" frags)))
    (when (rest frags)
      (push (cons clause frags) (%qb-arms qb)))
    clause))

(defvar *statement-names*
  (make-hash-table :test 'eq :weakness :key :synchronized t))

(defstruct (%statements (:conc-name %st-))
  (names (make-hash-table :test 'equal))  ; SQL text -> statement name
  (order '())                             ; the same texts, newest first
  (next 0))

(defparameter *max-prepared-statements* 200)

(defun %open-statements (conn)
  (declare (ignore conn))
  (make-%statements))

(defun %statement-name (conn sql)
  (let* ((cache (or (gethash conn *statement-names*)
                    (setf (gethash conn *statement-names*)
                          (%open-statements conn))))
         (names (%st-names cache)))
    (or (gethash sql names)
        (let ((name (format nil "fa~d" (incf (%st-next cache)))))
          (cl-postgres:prepare-query conn name sql)
          (setf (gethash sql names) name)
          (push sql (%st-order cache))
          (when (> (hash-table-count names) *max-prepared-statements*)
            (let* ((oldest (car (last (%st-order cache))))
                   (evicted (gethash oldest names)))
              (setf (%st-order cache) (nbutlast (%st-order cache)))
              (remhash oldest names)
              (cl-postgres:exec-query
               conn (format nil "DEALLOCATE ~a" evicted))))
          name))))

(defun %dynamic-query (sql params &optional (named t))
  (let ((conn postmodern:*database*))
    (flet ((run ()
             (unless named
               (cl-postgres:prepare-query conn "" sql))
             (cl-postgres:exec-prepared
              conn (if named (%statement-name conn sql) "") params
              'cl-postgres:list-row-reader)))
      (handler-case (run)
        (cl-postgres-error:invalid-sql-statement-name ()
          (remhash conn *statement-names*)
          (run))))))

(defparameter *unnamed-clause-kinds* '(:token :uri :reference))

(defun %unnamed-statement-p (qb clauses)
  (let ((kinds (%qb-kinds qb)))
    (and clauses
         ;; chain, _id, full-text and scope clauses note no kind,
         ;; so the counts disagree
         (= (length kinds) (length clauses))
         (every (lambda (kind) (member kind *unnamed-clause-kinds*))
                kinds))))

(defun %dynamic-query-rows (sql params fn)
  (let ((conn postmodern:*database*))
    (cl-postgres:prepare-query conn "" sql)
    (cl-postgres:exec-prepared
     conn "" params
     (cl-postgres:row-reader (fields)
       (loop while (cl-postgres:next-row)
             do (apply fn (loop for field across fields
                                collect (cl-postgres:next-field field))))))))

(defun %qp (qb value &optional (cast "jsonb"))
  (push value (%qb-params qb))
  (format nil "$~d::~a" (incf (%qb-count qb)) cast))

(defun %vars-json (&rest pairs)
  (with-output-to-string (s)
    (write-char #\{ s)
    (loop for (name value) on pairs by #'cddr
          for i from 0
          do (when (plusp i) (write-char #\, s))
             (if (and (consp value) (eq (car value) :num))
                 (format s "\"~a\":~a" name (cdr value))
                 (format s "\"~a\":\"~a\"" name (%json-escape value))))
    (write-char #\} s)))

(defun %jp-exists (col path vars-placeholder)
  (if vars-placeholder
      (format nil "jsonb_path_exists(~a, '~a'::jsonpath, ~a)"
              col path vars-placeholder)
      (format nil "jsonb_path_exists(~a, '~a'::jsonpath)" col path)))

(defun %single-segment-p (path)
  (not (find #\. path)))

(defun %path-split (path)
  (let ((dot (position #\. path)))
    (if dot
        (values (subseq path 0 dot) (subseq path dot))
        (values path ""))))

(defun %like-pattern (value)
  (with-output-to-string (s)
    (loop for ch across value
          do (when (member ch '(#\% #\_ #\\)) (write-char #\\ s))
             (write-char ch s))
    (write-char #\% s)))

(defun %regex-quote (value)
  (with-output-to-string (s)
    (loop for ch across value
          do (cond
               ((alphanumericp ch) (write-char ch s))
               ((char= ch #\') (write-string "\\\\''" s))
               (t (write-string "\\\\" s)
                  (if (char= ch #\")
                      (write-string "\\\"" s)
                      (write-char ch s)))))))

;;; Per-type value compilers: each returns one SQL disjunct.

(defparameter +token-shape-kinds+
  '(:concept :coding :value :primitive :boolean))

(defun %primitive-type-p (type)
  (and (plusp (length type))
       (or (lower-case-p (char type 0))
           (eql 0 (search "System." type)))))

(defun %token-shape-kind (type)
  (cond ((equal type "CodeableConcept") :concept)
        ((equal type "Coding") :coding)
        ((member type '("Identifier" "ContactPoint") :test #'equal) :value)
        ((equal type "boolean") :boolean)
        ((%primitive-type-p type) :primitive)
        (t :any)))

(defun %token-kinds (types)
  ;; a choice element keeps every shape its types take; a type
  ;; not in the list above takes every shape
  (let ((kinds (remove-duplicates (mapcar #'%token-shape-kind types))))
    (if (or (null kinds) (member :any kinds))
        +token-shape-kinds+
        kinds)))

(defun %compile-token (qb col paths types value)
  (let* ((parts (%split-fhir-values value #\|))
         (system (when (>= (length parts) 2) (first parts)))
         (code (if (>= (length parts) 2)
                   (or (second parts) "")
                   (first parts)))
         (frags '()))
    (flet ((shapes (root c-lit s-lit kinds)
             ;; ROOT is the jsonpath prefix; literals are escaped by
             ;; %JSON-ESCAPE; KINDS selects shapes, each written once
             (let* ((c (format nil "\"~a\"" c-lit))
                    (s (format nil "\"~a\"" s-lit))
                    (by-kind
                      (cond
                        ((and system (plusp (length system))
                              (plusp (length code)))
                         (list (cons :concept (format nil "~a.coding ? (@.code == ~a && @.system == ~a)" root c s))
                               (cons :coding (format nil "~a ? (@.code == ~a && @.system == ~a)" root c s))
                               (cons :value (format nil "~a ? (@.value == ~a && @.system == ~a)" root c s))))
                        ((and system (plusp (length system)))
                         (list (cons :concept (format nil "~a.coding ? (@.system == ~a)" root s))
                               (cons :coding (format nil "~a ? (@.system == ~a)" root s))
                               (cons :value (format nil "~a ? (@.system == ~a)" root s))))
                        ((and system (zerop (length system)))
                         (list (cons :concept (format nil "~a.coding ? (@.code == ~a && !exists(@.system))" root c))
                               (cons :coding (format nil "~a ? (@.code == ~a && !exists(@.system))" root c))
                               (cons :primitive (format nil "~a ? (@ == ~a)" root c))))
                        (t
                         (append
                          (list (cons :concept (format nil "~a.coding ? (@.code == ~a)" root c))
                                (cons :coding (format nil "~a ? (@.code == ~a)" root c))
                                (cons :value (format nil "~a ? (@.value == ~a)" root c))
                                (cons :primitive (format nil "~a ? (@ == ~a)" root c)))
                          (when (member code '("true" "false") :test #'equal)
                            (list (cons :boolean (format nil "~a ? (@ == ~a)" root code)))))))))
               (remove-duplicates
                (loop for (kind . jp) in by-kind
                      when (member kind kinds) collect jp)
                :test #'equal :from-end t))))
      (loop for path in paths
            for path-types in (or types (make-list (length paths)))
            do
               ;; indexable: GIN jsonb_path_ops on (j->'head')
               ;; serves @?; the rest of the path is a parameter
               (multiple-value-bind (head tail) (%path-split path)
                 (dolist (jp (shapes (format nil "$~a" tail)
                                     (%json-escape code)
                                     (and system (%json-escape system))
                                     (%token-kinds path-types)))
                   (push (format nil "~a->'~a' @? ~a" col head
                                 (%qp qb jp "jsonpath"))
                         frags)))))
    (if frags
        (format nil "(~{~a~^ OR ~})" frags)
        "FALSE")))

(defun %text-contains (col root value)
  (%jp-exists col
              (format nil "~a.** ? (@.type() == \"string\" && @ like_regex \"~a\" flag \"i\")"
                      root (%regex-quote value))
              nil))

(defun %posix-quote (value)
  (with-output-to-string (s)
    (loop for ch across value
          do (when (find ch ".^$*+?()[]{}|\\")
               (write-char #\\ s))
             (write-char ch s))))

(defun %folded (expr)
  (format nil "fhirabend.f_unaccent(~a)" expr))

(defun %folded-param (qb value)
  (%folded (%qp qb value "text")))

(defun %extracted-string-text (col path)
  (format nil "jsonb_path_query_array(~a, '$.~a.** ? (@.type() == \"string\")')::text"
          col path))

(defvar *text-search-config* "fhirabend.fhir")

(defun %fts-clause (qb expr value)
  (let* ((tsquery (handler-case (text-query-to-tsquery value)
                    (text-query-error (c)
                      (fhir-error 400 "invalid text search query: ~a" c))))
         (param (%qp qb tsquery "text"))
         (vector (format nil "to_tsvector('~a', ~a)" *text-search-config* expr))
         (query (format nil "to_tsquery('~a', ~a)" *text-search-config* param)))
    ;; flag 32 is rank/(rank+1): the [0,1) range FHIR requires of
    ;; Bundle.entry.search.score
    (push (format nil "ts_rank(~a, ~a, 32)" vector query) (%qb-ranks qb))
    (format nil "~a @@ ~a" vector query)))

(defun %narrative-expression ()
  (format nil "jsonb_path_query_array(r.j, '$.text.** ? (@.type() == \"string\")')::text"))

(defvar *content-column-cache* (make-hash-table :test #'equal))

(defun %content-expression (rtype)
  (let* ((table (gethash rtype *resource-types*))
         (key (cons *schema* table))
         (has-column
           (when table
             (multiple-value-bind (hit foundp)
                 (gethash key *content-column-cache*)
               (if foundp
                   hit
                   ;; own connection, since compilation runs before the
                   ;; query's WITH-CONNECTION; once per table and process
                   (setf (gethash key *content-column-cache*)
                         (and (postmodern:with-connection *db-spec*
                                (postmodern:query
                                 "SELECT 1 FROM information_schema.columns
                                  WHERE table_schema=$2 AND table_name=$1
                                    AND column_name='content_text'"
                                 table *schema* :single))
                              t)))))))
    (if has-column
        "r.content_text"
        "jsonb_path_query_array(r.j, '$.** ? (@.type() == \"string\")')::text")))

(defun %compile-string (qb col rtype paths modifier value)
  (let ((frags '()))
    (dolist (path paths)
      (cond
        ((equal modifier "exact")
         ;; exact: bound var equality, not trigram-served
         (let ((v (%qp qb (%vars-json "v" value))))
           (push (%jp-exists col (format nil "$.~a.** ? (@.type() == \"string\" && @ == $v)" path) v) frags)))
        (t
         ;; the extracted leaf text, both sides through f_unaccent;
         ;; a single-segment path has a trigram index on this expression
         (let ((expr (%folded (%extracted-string-text col path))))
           (cond
             ((equal modifier "text")
              ;; :text is full-text search with the _content grammar,
              ;; on its own tsvector index
              (%note-index-candidate (%fts-path-candidate rtype path))
              (push (%fts-clause qb (%extracted-string-text col path) value)
                    frags))
             ((equal modifier "contains")
              (push (format nil "~a ILIKE ~a"
                            expr
                            (%folded-param
                             qb (concatenate 'string "%"
                                             (%like-pattern value))))
                    frags))
             ((null modifier)
              ;; FHIR default (value starts with): word-boundary regex
              ;; over the extracted text
              (push (format nil "~a ~~* ~a"
                            expr
                            (%folded-param
                             qb (concatenate 'string "(^|[^[:alnum:]])"
                                             (%posix-quote value))))
                    frags))
             (t (fhir-error 400 "unsupported string modifier :~a" modifier)))))))
    (format nil "(~{~a~^ OR ~})" frags)))

(defun %value-prefix (value)
  (if (and (>= (length value) 2)
           (member (subseq value 0 2)
                   '("eq" "ne" "gt" "lt" "ge" "le" "sa" "eb" "ap")
                   :test #'equal))
      (values (subseq value 0 2) (subseq value 2))
      (values nil value)))

(defparameter *date-choice-spellings* '("DateTime" "Period" "Instant"))

(defun %date-base (path)
  (let ((base path) (again t))
    (loop while again
          do (setf again nil)
             (dolist (spelling *date-choice-spellings*)
               (let ((n (- (length base) (length spelling))))
                 (when (and (plusp n) (string= spelling base :start2 n))
                   (setf base (subseq base 0 n)
                         again t)
                   (return)))))
    base))

(defun %date-element-expr (col base)
  (format nil "fhirabend.fhir_date_range(COALESCE(~{~a~^, ~}))"
          (mapcar (lambda (spelling)
                    (format nil "~a->'~a~a'" col base spelling))
                  (cons "" *date-choice-spellings*))))

(defun %interval-fragment (expr prefix window-fn param)
  (flet ((window (mode)
           (format nil "~a(~a, '~a')" window-fn param mode)))
    (cond
      ((member prefix '(nil "eq") :test #'equal)
       (format nil "~a <@ ~a" expr (window "eq")))
      ((equal prefix "ne")
       (format nil "(~a IS NOT NULL AND NOT (~a <@ ~a))"
               expr expr (window "eq")))
      ((equal prefix "sa") (format nil "~a >> ~a" expr (window "eq")))
      ((equal prefix "eb") (format nil "~a << ~a" expr (window "eq")))
      ((member prefix '("ge" "le") :test #'equal)
       ;; the convex window holding both halves first, as an operator
       ;; form an index serves, then the pair itself as a filter
       (format nil "(~a && ~a AND ~a)"
               expr (window prefix)
               (%composite-filter
                (format nil "(~a && ~a OR ~a <@ ~a)"
                        expr (window (if (equal prefix "ge") "gt" "lt"))
                        expr (window "eq")))))
      (t (format nil "~a && ~a" expr (window prefix))))))

(defun %compile-date (qb col paths value)
  (multiple-value-bind (prefix rest) (%value-prefix value)
    (when (equal prefix "ap")
      (fhir-error 400 "date prefix ap is not supported"))
    (let ((bases '()) (deep '()) (frags '()))
      (dolist (path paths)
        (if (%single-segment-p path)
            (pushnew (%date-base path) bases :test #'equal)
            (pushnew path deep :test #'equal)))
      (dolist (base (nreverse bases))
        (push (%interval-fragment (%date-element-expr col base) prefix
                                  "fhirabend.fhir_date_window"
                                  (%qp qb rest "text"))
              frags))
      (dolist (path (nreverse deep))
        (push (format nil
                      "EXISTS (SELECT 1 FROM jsonb_array_elements(~
                       jsonb_path_query_array(~a, '$.~a')) AS e ~
                       WHERE ~a)"
                      col path
                      (%interval-fragment
                       "fhirabend.fhir_date_range(e.value)" prefix
                       "fhirabend.fhir_date_window" (%qp qb rest "text")))
              frags))
      (format nil "(~{~a~^ OR ~})" (nreverse frags)))))

(defun %numeric-token-p (string)
  (and (plusp (length string))
       (loop for ch across string
             always (or (digit-char-p ch)
                        (member ch '(#\. #\- #\+ #\e #\E))))))

(defun %compile-number (qb col paths value)
  (multiple-value-bind (prefix rest) (%value-prefix value)
    (unless (%numeric-token-p rest)
      (fhir-error 400 "~a is not a number" rest))
    (when (member prefix '("sa" "eb" "ap") :test #'equal)
      (fhir-error 400 "number prefix ~a is not supported" prefix))
    (let ((op (cond ((member prefix '(nil "eq") :test #'equal) "==")
                    ((equal prefix "ne") "!=")
                    ((equal prefix "gt") ">") ((equal prefix "ge") ">=")
                    ((equal prefix "lt") "<") ((equal prefix "le") "<=")))
          (frags '()))
      (dolist (path paths)
        (let ((v (%qp qb (%vars-json "v" (cons :num rest)))))
          (push (%jp-exists col (format nil "$.~a ? (@ ~a $v)" path op) v)
                frags)))
      (format nil "(~{~a~^ OR ~})" frags))))

(defun %quantity-member (expr member)
  ;; a Quantity carries the unit parts itself, a Range on its bounds
  (format nil "COALESCE(~a->>'~a', ~a->'low'->>'~a', ~a->'high'->>'~a')"
          expr member expr member expr member))

(defun %quantity-fragment (qb expr prefix number system code)
  (let ((tests (list (%interval-fragment
                      (format nil "fhirabend.fhir_quantity_range(~a)" expr)
                      prefix "fhirabend.fhir_number_window"
                      (%qp qb number "text")))))
    (when (and system (plusp (length system)))
      (push (format nil "~a = ~a" (%quantity-member expr "system")
                    (%qp qb system "text"))
            tests))
    (when (and code (plusp (length code)))
      (let ((p (%qp qb code "text")))
        (push (if (and system (plusp (length system)))
                  (format nil "~a = ~a" (%quantity-member expr "code") p)
                  (format nil "(~a = ~a OR ~a = ~a)"
                          (%quantity-member expr "code") p
                          (%quantity-member expr "unit") p))
              tests)))
    (format nil "(~{~a~^ AND ~})" (nreverse tests))))

(defun %quantity-keys-expr (col path)
  (if (%single-segment-p path)
      (format nil "fhirabend.fhir_quantity_keys(~a->'~a')" col path)
      (format nil "fhirabend.fhir_quantity_keys(jsonb_path_query_array(~a, '$.~a'))"
              col path)))

(defun %quantity-stretch (prefix value scale)
  ;; the half-open stretch [lo, hi) a prefix asks about, NIL standing
  ;; for unbounded on that side; the window is fhir_number_bounds's
  (let* ((half (/ 1 (* 2 (expt 10 scale))))
         (lo (- value half))
         (hi (+ value half)))
    (cond
      ((member prefix '(nil "eq") :test #'equal) (values lo hi))
      ((member prefix '("gt" "sa") :test #'equal) (values hi nil))
      ((member prefix '("lt" "eb") :test #'equal) (values nil lo))
      ((equal prefix "ge") (values lo nil))
      ((equal prefix "le") (values nil hi)))))

(defparameter *quantity-key-classes* '(:negative 4 :large 5 :sentinel 6))

(defparameter *quantity-key-cover-cap* 64)

(defparameter *quantity-key-top* 10000)

(defun %quantity-key-cover (lo hi)
  ;; the keys covering [lo, hi), NIL meaning unbounded on that side;
  ;; NIL where the cover is too wide
  (let ((keys (list (getf *quantity-key-classes* :sentinel)))
        (low lo) (high hi))
    (unless low
      (push (getf *quantity-key-classes* :negative) keys)
      (setf low 0))
    (unless high
      (push (getf *quantity-key-classes* :large) keys)
      (setf high *quantity-key-top*))
    (when (< low high)
      (let ((p (floor low))
            (q (1- (ceiling high)))
            (level 0))
        (flet ((key (block) (+ (* block 8) level)))
          (block ascend
            (loop while (and (< level 3) (<= p q))
                  do (loop while (and (<= p q) (plusp (mod p 10)))
                           do (push (key p) keys) (incf p))
                     (loop while (and (<= p q) (plusp (mod (1+ q) 10)))
                           do (push (key q) keys) (decf q))
                     (when (> p q) (return-from ascend))
                     (setf p (floor p 10)
                           q (1- (floor (1+ q) 10))
                           level (1+ level))))
          (loop while (<= p q) do (push (key p) keys) (incf p)))))
    (when (<= (length keys) *quantity-key-cover-cap*)
      keys)))

(defun %plain-decimal (string)
  ;; the string as an exact rational and its scale, or NIL where it is
  ;; not a plain decimal the way fhir_number_bounds reads one
  (let* ((len (length string))
         (start (if (and (plusp len)
                         (member (char string 0) '(#\+ #\-)))
                    1 0))
         (dot (position #\. string :start start)))
    (when (and (> len start)
               (loop for i from start below len
                     always (or (digit-char-p (char string i))
                                (eql i dot))))
      (let ((digits (remove #\. (subseq string start)))
            (scale (if dot (- len dot 1) 0)))
        (when (plusp (length digits))
          (let ((magnitude (/ (parse-integer digits) (expt 10 scale))))
            (values (if (eql (char string 0) #\-) (- magnitude) magnitude)
                    scale)))))))

(defun %quantity-cover (value)
  ;; the ladder keys covering what the search value asks about, or NIL
  ;; where no condition is to be emitted
  (multiple-value-bind (prefix number)
      (%value-prefix (first (%split-fhir-values value #\|)))
    (multiple-value-bind (v scale) (%plain-decimal number)
      (when v
        (multiple-value-bind (lo hi) (%quantity-stretch prefix v scale)
          (when (or lo hi)
            (%quantity-key-cover lo hi)))))))

(defparameter *quantity-bound-shapes*
  '(("gt" "hi" ">" "lower" "gt")
    ("sa" "hi" ">" "lower" "gt")
    ("ge" "hi" ">" "lower" "ge")
    ("lt" "lo" "<" "upper" "lt")
    ("eb" "lo" "<" "upper" "lt")
    ("le" "lo" "<" "upper" "le")))

(defun %quantity-bound-expr (bound col path)
  (format nil "fhirabend.fhir_quantity_~a(jsonb_path_query_array(~a, '$.~a'))"
          bound col path))

(defun %quantity-bound-condition (qb col path value)
  ;; the B-tree condition, or NIL where the prefix is not one-sided
  ;; or the number is not one fhir_number_bounds reads
  (multiple-value-bind (prefix number)
      (%value-prefix (first (%split-fhir-values value #\|)))
    (let ((shape (assoc prefix *quantity-bound-shapes* :test #'equal)))
      (when (and shape (%plain-decimal number))
        (destructuring-bind (bound op edge mode) (rest shape)
          (format nil "~a ~a ~a(fhirabend.fhir_number_window(~a, '~a'))"
                  (%quantity-bound-expr bound col path) op edge
                  (%qp qb number "text") mode))))))

(defun %quantity-prefilter (qb col path value &optional bounds)
  (or (and bounds (%quantity-bound-condition qb col path value))
      (let ((keys (%quantity-cover value)))
        (when keys
          (format nil "~a && ~a"
                  (%quantity-keys-expr col path)
                  (%qp qb (format nil "{~{~d~^,~}}" (sort keys #'<))
                       "bigint[]"))))))

(defun %compile-quantity (qb col paths value)
  (let* ((parts (%split-fhir-values value #\|))
         (system (when (>= (length parts) 2) (second parts)))
         (code (when (>= (length parts) 3) (third parts))))
    (multiple-value-bind (prefix number) (%value-prefix (first parts))
      (when (equal prefix "ap")
        (fhir-error 400 "quantity prefix ap is not supported"))
      (unless (%numeric-token-p number)
        (fhir-error 400 "~a is not a number" number))
      (let ((frags '()))
        (dolist (path paths)
          (push (if (%single-segment-p path)
                    ;; indexable: a GiST index over the same
                    ;; range expression serves every prefix
                    (%quantity-fragment qb (format nil "~a->'~a'" col path)
                                        prefix number system code)
                    (let ((walk
                            (format nil
                                    "EXISTS (SELECT 1 FROM jsonb_array_elements(~
                                     jsonb_path_query_array(~a, '$.~a')) AS e ~
                                     WHERE ~a)"
                                    col path
                                    (%quantity-fragment qb "e.value" prefix
                                                        number system code)))
                          (pre (%quantity-prefilter qb col path value t)))
                      (if pre
                          (format nil "(~a AND ~a)" pre walk)
                          walk)))
                frags))
        (%note-arms qb (nreverse frags))))))

(defun %compile-uri (qb col paths value)
  (let ((frags '()))
    (dolist (path paths)
      (if (%single-segment-p path)
          ;; indexable: GIN jsonb_path_ops on (j->'path'), path as a
          ;; parameter; lax jsonpath unwraps a 0..* uri element's array
          (push (format nil "~a->'~a' @? ~a" col path
                        (%qp qb (format nil "$ ? (@ == \"~a\")"
                                        (%json-escape value))
                             "jsonpath"))
                frags)
          (let ((v (%qp qb (%vars-json "v" value))))
            (push (%jp-exists col (format nil "$.~a ? (@ == $v)" path) v)
                  frags))))
    (format nil "(~{~a~^ OR ~})" frags)))

(defun %compile-reference (qb col paths targets value)
  (let ((frags '())
        (literals (if (or (find #\/ value) (find #\: value))
                      (list value)
                      (or (mapcar (lambda (target)
                                    (concatenate 'string target "/" value))
                                  targets)
                          (list value)))))
    (dolist (path paths)
      (dolist (literal literals)
        ;; indexable: GIN jsonb_path_ops on (j->'head') serves @? at
        ;; any cardinality and path depth; the path is a parameter
        (multiple-value-bind (head tail) (%path-split path)
          (push (format nil "~a->'~a' @? ~a" col head
                        (%qp qb (format nil "$~a.reference ? (@ == \"~a\")"
                                        tail (%json-escape literal))
                             "jsonpath"))
                frags))))
    (format nil "(~{~a~^ OR ~})" frags)))

(defun %path-types (rtype paths)
  (when *search-path-types*
    (mapcar (lambda (path)
              (gethash (cons rtype path) *search-path-types*))
            paths)))

(defun %compile-typed-value (qb col rtype ptype paths types targets
                             modifier value)
  (ecase ptype
    (:token (%compile-token qb col paths types value))
    (:string (%compile-string qb col rtype paths modifier value))
    (:date (%compile-date qb col paths value))
    (:number (%compile-number qb col paths value))
    (:quantity (%compile-quantity qb col paths value))
    (:uri (%compile-uri qb col paths value))
    (:reference (%compile-reference qb col paths targets value))))

(defun %component-prefilter (qb col rtype ptype paths value)
  (case ptype
    ((:token :uri) (%compile-typed-value qb col rtype ptype paths
                                         (%path-types rtype paths)
                                         nil nil value))
    (:quantity
     (let ((frags (remove nil (mapcar (lambda (path)
                                        (%quantity-prefilter qb col path
                                                             value))
                                      paths))))
       (when frags (format nil "(~{~a~^ OR ~})" frags))))))

(defun %composite-filter (fragment)
  (format nil "(~a IS TRUE)" fragment))

(defun %compile-composite (qb col rtype code components value)
  (destructuring-bind (roots comps) components
    (let ((parts (%split-fhir-values value #\$)))
      (unless (= (length parts) (length comps))
        (fhir-error 400 "composite ~a takes ~d values separated by $ ~
                         (~{~a~^$~}), got ~d"
                    code (length comps)
                    (mapcar #'second comps) (length parts)))
      (flet ((comp-of (&rest types)
               (find-if (lambda (c)
                          (member (intern (string-upcase (first c)) :keyword)
                                  types))
                        comps)))
        (let* ((token (comp-of :token :uri))
               (quantity (comp-of :quantity))
               ;; a token beside a quantity under one root is the shape
               ;; the multicolumn GIN answers whole
               (paired (and token quantity))
               (one-root (null (rest roots))))
          (%note-arms
           qb
           (mapcar
            (lambda (root)
              (let* ((deep (plusp (length root)))
                     (pre '())
                     (tests
                       (mapcar
                        (lambda (comp part)
                          (destructuring-bind (ctype ccode cpaths) comp
                            (let* ((ptype (intern (string-upcase ctype)
                                                  :keyword))
                                   (joined (mapcar
                                            (lambda (p)
                                              (%sp-join root p))
                                            cpaths)))
                              (dolist (p joined)
                                (%note-index-candidate
                                 (%index-candidate rtype ptype p)))
                              (cons ptype
                                    (prog1
                                        (handler-case
                                            (%compile-typed-value
                                             qb (if deep "e.value" col)
                                             rtype ptype cpaths
                                             (%path-types rtype joined)
                                             nil nil part)
                                          (fhir-error (c)
                                            (fhir-error 400 "composite ~a, ~
                                                             component ~a: ~a"
                                                        code ccode c)))
                                      (when (or deep
                                                (and paired
                                                     (eq ptype :quantity)))
                                        (let ((f (%component-prefilter
                                                  qb col rtype ptype joined
                                                  part)))
                                          (when f (push f pre)))))))))
                        comps parts))
                     (driven (and (not deep)
                                  (find-if (lambda (te)
                                             (member (car te)
                                                     '(:token :uri)))
                                           tests))))
                (when (and paired one-root)
                  (%note-index-candidate
                   (%composite-index-candidate
                    rtype code
                    (%sp-join root (first (third token)))
                    (%sp-join root (first (third quantity))))))
                (format nil "(~{~a~^ AND ~})"
                        (append
                         (nreverse pre)
                         (if deep
                             (list (format nil
                                           "EXISTS (SELECT 1 FROM jsonb_array_elements(~
                                            jsonb_path_query_array(~a, '$.~a[*]')) AS e ~
                                            WHERE ~{~a~^ AND ~})"
                                           col root
                                           (mapcar #'cdr tests)))
                             (mapcar (lambda (te)
                                       (if (and driven
                                                (not (member (car te)
                                                             '(:token :uri))))
                                           (%composite-filter (cdr te))
                                           (cdr te)))
                                     tests))))))
            roots)))))))

(defun %compile-simple-clause (qb col rtype code modifier value)
  (let ((entry (%search-param rtype code)))
    (unless entry
      (fhir-error 400 "unknown search parameter ~a for ~a" code rtype))
    (destructuring-bind (ptype paths targets &optional components) entry
      (when (and modifier
                 (not (or (and (eq ptype :string)
                               (member modifier '("exact" "contains" "text")
                                       :test #'equal))
                          (and (eq ptype :token)
                               (equal modifier "text")))))
        (fhir-error 400 "unsupported modifier :~a on ~a" modifier code))
      ;; note the queried path for adaptive indexing; a composite notes
      ;; its components itself, a repeating quantity its two B-trees
      (unless (or (equal modifier "exact") (eq ptype :composite))
        (dolist (path paths)
          (%note-index-candidate (%index-candidate rtype ptype path))
          (when (eq ptype :quantity)
            (dolist (c (%quantity-bound-candidates rtype path))
              (%note-index-candidate c)))))
      (let ((disjuncts
              (mapcar (lambda (one)
                        (cond
                          ;; :text on a token: full-text search over
                          ;; every string under the element
                          ((and (eq ptype :token) (equal modifier "text"))
                           (format nil "(~{~a~^ OR ~})"
                                   (mapcar (lambda (path)
                                             (%note-index-candidate
                                              (%fts-path-candidate rtype path))
                                             (%fts-clause
                                              qb
                                              (%extracted-string-text col path)
                                              one))
                                           paths)))
                          ((eq ptype :composite)
                           (%compile-composite qb col rtype code
                                               components one))
                          (t
                           (%compile-typed-value qb col rtype ptype paths
                                                 (%path-types rtype paths)
                                                 targets modifier one))))
                      (%split-fhir-values value #\,))))
        ;; the clause kind for the naming rule; :text on a token
        ;; counts as full-text
        (push (if (equal modifier "text") :text ptype) (%qb-kinds qb))
        (format nil "(~{~a~^ OR ~})" disjuncts)))))

(defun %compile-chained-clause (qb col rtype name value)
  (let* ((dot (position #\. name))
         (ref-part (subseq name 0 dot))
         (chained-code (subseq name (1+ dot)))
         (colon (position #\: ref-part))
         (ref-code (if colon (subseq ref-part 0 colon) ref-part))
         (type-qualifier (when colon (subseq ref-part (1+ colon))))
         (entry (%search-param rtype ref-code)))
    (when (find #\. chained-code)
      (fhir-error 400 "only one chaining level is supported: ~a" name))
    (unless (and entry (eq (first entry) :reference))
      (fhir-error 400 "~a is not a reference search parameter of ~a"
                  ref-code rtype))
    (destructuring-bind (ptype ref-paths targets &optional components) entry
      (declare (ignore ptype components))
      (let* ((candidates
               (remove-if-not
                (lambda (target)
                  (and (gethash target *resource-types*)
                       (%search-param target chained-code)))
                (if type-qualifier (list type-qualifier) targets)))
             (frags '()))
        (unless candidates
          (fhir-error 400 "cannot chain ~a through ~a.~a"
                      chained-code rtype ref-code))
        (dolist (target candidates)
          (let ((inner (%compile-simple-clause qb "t.j" target
                                               chained-code nil value))
                (ref-match
                  (format nil "(~{~a~^ OR ~})"
                          (mapcar
                           (lambda (path)
                             (if (%single-segment-p path)
                                 ;; indexable join side
                                 (format nil "~a->'~a'->>'reference' = ('~a/' || t.id::text)"
                                         col path target)
                                 (format nil "jsonb_path_query_array(~a, '$.~a.reference') ? ('~a/' || t.id::text)"
                                         col path target)))
                           ref-paths))))
            (push (format nil "EXISTS (SELECT 1 FROM ~a t WHERE ~a AND ~a)"
                          (%qtable (gethash target *resource-types*))
                          ref-match inner)
                  frags)))
        (format nil "(~{~a~^ OR ~})" frags)))))

(defun %compile-id-clause (qb values)
  (format nil "(~{~a~^ OR ~})"
          (mapcar (lambda (id)
                    (if (%uuid-string-p id)
                        (format nil "r.id = ~a" (%qp qb id "uuid"))
                        "FALSE"))
                  values)))

(defparameter *default-page-size* 50)
(defparameter *max-page-size* 1000)
(defparameter *include-cap* 1000)

(defparameter *search-default-total* "accurate")

(defparameter *subsetted-tag*
  "[{\"system\":\"http://terminology.hl7.org/CodeSystem/v3-ObservationValue\",\"code\":\"SUBSETTED\"}]")

(defun %reference-params (rtype)
  (loop for k being the hash-keys of *search-param-registry*
          using (hash-value v)
        when (and (equal (car k) rtype) (eq (first v) :reference))
          collect (list (cdr k) (second v) (third v))))

(defun %revinclude-sources (rtype)
  (loop for k being the hash-keys of *search-param-registry*
          using (hash-value v)
        when (and (eq (first v) :reference)
                  (member rtype (third v) :test #'equal)
                  (gethash (car k) *resource-types*))
          collect (list (car k) (cdr k) (second v))))

(defun %select-expr (elements)
  (if (null elements)
      (values "j::text" '())
      (values
       (format nil
               "(jsonb_set(~
                  COALESCE((SELECT jsonb_object_agg(key, value) ~
                            FROM jsonb_each(r.j) ~
                            WHERE key = ANY($~~d::text[])), '{}'::jsonb), ~
                  '{meta}', ~
                  COALESCE(r.j->'meta','{}'::jsonb) || ~
                  jsonb_build_object('tag', ~
                    COALESCE(r.j->'meta'->'tag','[]'::jsonb) || ~
                    '~a'::jsonb), ~
                  true))::text" *subsetted-tag*)
       (list (coerce (remove-duplicates
                      (append '("resourceType" "id" "meta") elements)
                      :test #'equal)
                     'vector)))))

(defun %order-by (rtype sort-keys &optional score-expr)
  (format nil "ORDER BY ~{~a, ~}r.id"
          (mapcar
           (lambda (key)
             (let* ((desc (and (plusp (length key))
                               (char= (char key 0) #\-)))
                    (code (if desc (subseq key 1) key))
                    (direction (if desc "DESC" "ASC")))
               (cond
                 ((equal code "_score")
                  (unless score-expr
                    (fhir-error 400 "_sort=_score requires a full-text ~
                                     search parameter (_content, _text ~
                                     or :text)"))
                  ;; _score sorts descending by default,
                  ;; unlike every other sort key
                  (format nil "~a ~a" score-expr
                          (if desc "ASC" "DESC")))
                 ((equal code "_id")
                  (format nil "r.id ~a" direction))
                 (t
                  (let ((entry (%search-param rtype code)))
                    (unless entry
                      (fhir-error 400 "cannot sort ~a by unknown ~
                                       parameter ~a" rtype code))
                    (format nil "COALESCE(~{jsonb_path_query_first(r.j, '$.~a'::jsonpath)~^, ~}) ~a NULLS LAST"
                            (second entry) direction))))))
           sort-keys)))

(defun %parse-directive (value)
  (if (equal value "*")
      :wildcard
      (let ((parts (%split-string value #\:)))
        (unless (member (length parts) '(2 3))
          (fhir-error 400 "malformed include directive ~a" value))
        (values (first parts) (second parts) (third parts)))))

(defun %collect-references (table ids paths)
  (when ids
    (let ((refs '()))
      (dolist (path paths (remove-duplicates refs :test #'equal))
        (dolist (row (%dynamic-query
                      (format nil "SELECT DISTINCT v #>> '{}' ~
                                   FROM ~a r, LATERAL ~
                                   jsonb_path_query(r.j, '$.~a.reference'::jsonpath) v ~
                                   WHERE r.id = ANY($1::uuid[])"
                              (%qtable table) path)
                      (list (coerce ids 'vector))))
          (push (first row) refs))))))

(defun %fetch-by-ids (rtype ids select-sql select-params)
  (when ids
    (let ((plan (%rbac-plan rtype)))
      (when (and plan (not (gethash :read (%plan-ops plan))))
        (return-from %fetch-by-ids '()))
      (let* ((mask (%plan-masked-p plan))
             (qb (make-%query-builder))
             (ids-ph (%qp qb (coerce ids 'vector) "uuid[]"))
             (scope (%rbac-scope-clause plan :read rtype qb "r.j"))
             (select (if mask
                         "binary_jsonb_out(r.j)"
                         ;; elements placeholder numbers after the
                         ;; scope params
                         (format nil select-sql (1+ (%qb-count qb)))))
             (rows (%dynamic-query
                    (format nil "SELECT ~a, id::text FROM ~a r ~
                                 WHERE r.id = ANY(~a)~@[ AND ~a~] ~
                                 LIMIT ~d"
                            select
                            (%qtable (gethash rtype *resource-types*))
                            ids-ph scope *include-cap*)
                    (append (nreverse (%qb-params qb))
                            (unless mask select-params)))))
        (mapcar (lambda (row)
                  (list rtype (second row)
                        (if mask
                            (project-jsonb (first row) mask)
                            (first row))))
                rows)))))

(defun %resolve-includes (rtype match-ids directives select-sql select-params)
  (let ((wanted '()))                ; (target-type . id)
    (dolist (directive directives)
      (multiple-value-bind (source param target) (%parse-directive directive)
        (let ((specs (if (eq source :wildcard)
                         (%reference-params rtype)
                         (progn
                           (unless (equal source rtype)
                             (fhir-error 400 "_include source ~a does not ~
                                              match ~a" source rtype))
                           (let ((entry (%search-param rtype param)))
                             (unless (and entry (eq (first entry) :reference))
                               (fhir-error 400 "~a is not a reference ~
                                                parameter of ~a" param rtype))
                             (list (list param (second entry)
                                         (third entry))))))))
          ;; a reference path masked from the caller is not followed
          (let ((trie (%plan-masked-p (%rbac-plan rtype))))
            (when trie
              (setf specs
                    (remove-if-not
                     (lambda (spec)
                       (every (lambda (path)
                                (%trie-covers-path-p trie path))
                              (second spec)))
                     specs))))
          (dolist (spec specs)
            (dolist (ref (%collect-references (gethash rtype *resource-types*)
                                              match-ids (second spec)))
              (let ((slash (position #\/ ref)))
                (when (and slash
                           (= slash (position #\/ ref :from-end t)))
                  (let ((rt (subseq ref 0 slash))
                        (id (subseq ref (1+ slash))))
                    (when (and (gethash rt *resource-types*)
                               (%uuid-string-p id)
                               (or (null target) (equal target rt)))
                      (pushnew (cons rt id) wanted :test #'equal))))))))))
    (let ((by-type (make-hash-table :test #'equal)))
      (loop for (rt . id) in wanted
            do (push id (gethash rt by-type)))
      (loop for rt being the hash-keys of by-type using (hash-value ids)
            nconc (%fetch-by-ids rt ids select-sql select-params)))))

(defun %resolve-revincludes (rtype match-ids directives select-sql select-params)
  (let ((match-refs (mapcar (lambda (id)
                              (concatenate 'string rtype "/" id))
                            match-ids))
        (rows '()))
    (when match-refs
      (dolist (directive directives)
        (multiple-value-bind (source param target) (%parse-directive directive)
          (let ((specs
                  (if (eq source :wildcard)
                      (%revinclude-sources rtype)
                      (progn
                        (when (and target (not (equal target rtype)))
                          (fhir-error 400 "_revinclude target ~a does ~
                                           not match ~a" target rtype))
                        (let ((entry (%search-param source param)))
                          (unless (and entry (eq (first entry) :reference)
                                       (gethash source *resource-types*))
                            (fhir-error 400 "~a is not a reference ~
                                             parameter of ~a" param source))
                          (list (list source param (second entry))))))))
            (dolist (spec specs)
              (destructuring-bind (src code paths) spec
                (declare (ignore code))
                ;; the source type's grants apply to revincluded rows:
                ;; unreadable type or masked path contributes nothing
                (let* ((src-plan (%rbac-plan src))
                       (src-trie (%plan-masked-p src-plan)))
                  (unless (or (and src-plan
                                   (not (gethash :read
                                                 (%plan-ops src-plan))))
                              (and src-trie
                                   (notevery
                                    (lambda (path)
                                      (%trie-covers-path-p src-trie
                                                           path))
                                    paths)))
                    (let* ((qb (make-%query-builder))
                           (refs-ph (%qp qb (coerce match-refs 'vector)
                                         "text[]"))
                           (scope (%rbac-scope-clause src-plan :read
                                                      src qb "r.j"))
                           (match-frag
                             (format nil "(~{~a~^ OR ~})"
                                     (mapcar
                                      (lambda (path)
                                        (format nil "jsonb_path_query_array(r.j, '$.~a.reference'::jsonpath) ?| ~a"
                                                path refs-ph))
                                      paths)))
                           (select (if src-trie
                                       "binary_jsonb_out(r.j)"
                                       (format nil select-sql
                                               (1+ (%qb-count qb))))))
                      (dolist (row (%dynamic-query
                                    (format nil "SELECT ~a, id::text FROM ~a r ~
                                                 WHERE ~a~@[ AND ~a~] LIMIT ~d"
                                            select
                                            (%qtable
                                             (gethash src
                                                      *resource-types*))
                                            match-frag scope
                                            *include-cap*)
                                    (append (nreverse (%qb-params qb))
                                            (unless src-trie
                                              select-params))))
                        (push (list src (second row)
                                    (if src-trie
                                        (project-jsonb (first row)
                                                       src-trie)
                                        (first row)))
                              rows)))))))))))
    rows))

(defun %replace-once (string old new)
  (let ((at (search old string)))
    (if at
        (concatenate 'string (subseq string 0 at) new
                     (subseq string (+ at (length old))))
        string)))

(defun %arm-wheres (qb clauses order limit)
  (let ((noted (%qb-arms qb)))
    (when (and (equal order "") (plusp limit)
               noted (null (rest noted)))
      (destructuring-bind (clause . arms) (first noted)
        (when (= 1 (count-if (lambda (c) (search clause c)) clauses))
          (mapcar (lambda (arm)
                    (format nil "WHERE ~{~a~^ AND ~}"
                            (mapcar (lambda (c)
                                      (%replace-once c clause arm))
                                    clauses)))
                  arms))))))

(defun %page-sql (table cols where arm-wheres order limit)
  (flet ((scan (w)
           (format nil "SELECT ~a FROM ~a r ~a ~a LIMIT ~d"
                   cols table w order limit)))
    (if arm-wheres
        (format nil "SELECT * FROM (~{(~a)~^ UNION ~}) u LIMIT ~d"
                (mapcar #'scan arm-wheres) limit)
        (scan where))))

(defun %rest-search (rtype query-string)
  (let ((table (gethash rtype *resource-types*))
        (plan (%rbac-plan rtype)))
    (unless table
      (fhir-error 404 "unknown resource type ~a" rtype))
    (%rbac-require plan :search rtype)
    (let ((qb (make-%query-builder))
          (mask (%plan-masked-p plan))
          (clauses '())
          (page-size *default-page-size*)
          (max-results nil)
          (total-mode *search-default-total*)
          (total-asked nil)
          (sort-keys '())
          (elements '())
          (includes '())
          (revincludes '()))
      (dolist (pair (%parse-query-string query-string))
        (destructuring-bind (name . value) pair
          (cond
            ((equal name "_count")
             (let ((n (parse-integer value :junk-allowed t)))
               (unless (and n (>= n 0))
                 (fhir-error 400 "invalid _count ~a" value))
               (setf page-size (min n *max-page-size*))))
            ((equal name "_maxresults")
             (let ((n (parse-integer value :junk-allowed t)))
               (unless (and n (plusp n))
                 (fhir-error 400 "invalid _maxresults ~a" value))
               (setf max-results n)))
            ((equal name "_total")
             (unless (member value '("none" "estimate" "accurate")
                             :test #'equal)
               (fhir-error 400 "invalid _total ~a" value))
             (setf total-mode value
                   total-asked t))
            ((equal name "_sort")
             (setf sort-keys (append sort-keys
                                     (%split-string value #\,))))
            ((equal name "_elements")
             ;; plain names and Type.element (other types' entries
             ;; ignored); deeper nesting unsupported
             (dolist (el (%split-string value #\,))
               (let ((dot (position #\. el)))
                 (cond
                   ((null dot) (push el elements))
                   ((equal (subseq el 0 dot) rtype)
                    (let ((rest (subseq el (1+ dot))))
                      (when (find #\. rest)
                        (fhir-error 400 "nested _elements path ~a is ~
                                         not supported" el))
                      (push rest elements)))))))
            ;; _summary=false is what a search returns anyway; count is
            ;; served; the projecting modes are refused by name
            ((equal name "_summary")
             (cond ((equal value "false"))
                   ((equal value "count")
                    (setf page-size 0 total-mode "accurate"))
                   (t (fhir-error 400 "unsupported _summary ~a"
                                  value))))
            ((equal name "_include") (push value includes))
            ((equal name "_revinclude") (push value revincludes))
            ;; whole-word full-text with the AND/OR/NOT/parens grammar,
            ;; on the <table>_content_tsv GIN index; comma values OR
            ((equal name "_content")
             ;; whole-document search under a partial read trie would
             ;; probe unreadable elements
             (when mask
               (fhir-error 403 "_content is not permitted with a ~
                                partial read grant on ~a" rtype))
             (%note-index-candidate (%content-candidate rtype))
             (let ((expr (%content-expression rtype)))
               (push (format nil "(~{~a~^ OR ~})"
                             (mapcar (lambda (one) (%fts-clause qb expr one))
                                     (%split-fhir-values value #\,)))
                     clauses)))
            ((equal name "_text")
             (when mask
               (%rbac-gate-search-param plan rtype "_text" '("text")))
             (%note-index-candidate (%fts-path-candidate rtype "text"))
             (push (format nil "(~{~a~^ OR ~})"
                           (mapcar (lambda (one)
                                     (%fts-clause qb (%narrative-expression) one))
                                   (%split-fhir-values value #\,)))
                   clauses))
            ((equal name "_id")
             (push (%compile-id-clause qb (%split-fhir-values value #\,))
                   clauses))
            ;; _format is handled by the response path, not the compiler
            ((equal name "_format"))
            ;; an underscore parameter the registry holds (_tag)
            ;; is compiled below like any other
            ((and (plusp (length name)) (char= (char name 0) #\_)
                  (not (%search-param
                        rtype (subseq name 0 (position #\: name)))))
             (unless (%lenient-p)
               (fhir-error 400 "unsupported search parameter ~a" name)))
            ((find #\. name)
             ;; a chain reads content of the target type; rejected
             ;; under a partial read trie
             (when mask
               (fhir-error 403 "chained parameter ~a is not permitted ~
                                with a partial read grant" name))
             (handler-case
                 (push (%compile-chained-clause qb "r.j" rtype name value)
                       clauses)
               (fhir-error (c)
                 ;; Prefer: handling=lenient ignores unknown parameters
                 (unless (and (%lenient-p)
                              (= 400 (fhir-error-status c)))
                   (error c)))))
            (t
             (let* ((colon (position #\: name))
                    (code (if colon (subseq name 0 colon) name))
                    (modifier (when colon (subseq name (1+ colon)))))
               (when mask
                 (let ((param (%search-param rtype code)))
                   (when param
                     (%rbac-gate-search-param plan rtype name
                                              (second param)))))
               (handler-case
                   (push (%compile-simple-clause qb "r.j" rtype code
                                                 modifier value)
                         clauses)
                 (fhir-error (c)
                   (unless (and (%lenient-p)
                                (= 400 (fhir-error-status c)))
                     (error c)))))))))
      ;; a metadata-only request asks for the count; an explicit
      ;; _total still wins
      (when (and (zerop page-size) (not total-asked))
        (setf total-mode "accurate"))
      ;; _elements under a masked role is rejected, not served unmasked
      (when (and mask elements)
        (fhir-error 501 "_elements is not implemented for roles with ~
                         a partial read grant"))
      ;; _sort authority follows the read trie like any parameter
      (when mask
        (dolist (key sort-keys)
          (let* ((code (string-left-trim "-" key))
                 (param (unless (equal code "_score")
                          (%search-param rtype code))))
            (when param
              (%rbac-gate-search-param plan rtype code
                                       (second param))))))
      (let ((scope (%rbac-scope-clause plan :search rtype qb "r.j")))
        (when scope (push scope clauses)))
      (let* ((clauses (nreverse clauses))
             (where (if clauses
                        (format nil "WHERE ~{~a~^ AND ~}" clauses)
                        ""))
             (where-params (nreverse (%qb-params qb)))
             ;; a score only where full-text is involved; of several
             ;; full-text predicates, the best
             (score-expr (when (%qb-ranks qb)
                           (if (rest (%qb-ranks qb))
                               (format nil "GREATEST(~{~a~^, ~})"
                                       (%qb-ranks qb))
                               (first (%qb-ranks qb)))))
             (order (if sort-keys
                        (%order-by rtype (nreverse sort-keys) score-expr)
                        ""))
             (limit (min page-size (or max-results page-size)))
             ;; an unsorted page of a disjunction may be assembled
             ;; from a scan per arm
             (arm-wheres (%arm-wheres qb clauses order limit))
             ;; a page of plain token predicates runs unnamed: its
             ;; generic plan is wrong
             (named (not (%unnamed-statement-p qb clauses))))
        (multiple-value-bind (select-sql select-params)
            (if mask
                (values "binary_jsonb_out(r.j)~*" '())
                (%select-expr (nreverse elements)))
          ;; select-sql has one ~~d hole for the elements placeholder
          (postmodern:with-connection *db-spec*
            (let* ((matches
                     (unless (zerop limit)
                       (%dynamic-query
                        (%page-sql (%qtable table)
                                   (format nil "~a, id::text~@[, ~a~]"
                                           (format nil select-sql
                                                   (1+ (length where-params)))
                                           score-expr)
                                   where arm-wheres order limit)
                        (append where-params select-params)
                        named)))
                   (total (unless (equal total-mode "none")
                            (caar (%dynamic-query
                                   (format nil "SELECT count(*) FROM ~a r ~a"
                                           (%qtable table) where)
                                   where-params named))))
                   (match-ids (mapcar #'second matches))
                   (match-rows (mapcar (lambda (row)
                                         ;; (type id json [score])
                                         (list rtype (second row)
                                               (if mask
                                                   (project-jsonb
                                                    (first row) mask)
                                                   (first row))
                                               (when score-expr (third row))))
                                       matches))
                   (include-rows
                     (when (and match-ids (or includes revincludes))
                       (let ((seen (make-hash-table :test #'equal)))
                         (dolist (m match-rows)
                           (setf (gethash (cons (first m) (second m))
                                          seen)
                                 t))
                         (remove-if
                          (lambda (row)
                            (let ((key (cons (first row) (second row))))
                              (prog1 (gethash key seen)
                                (setf (gethash key seen) t))))
                          (nconc (%resolve-includes
                                  rtype match-ids (nreverse includes)
                                  select-sql select-params)
                                 (%resolve-revincludes
                                  rtype match-ids (nreverse revincludes)
                                  select-sql select-params))))))
                   (truncated (and max-results total
                                   (> total max-results))))
              (list :status 200 :reason "OK"
                    :headers *fhir-content-type*
                    :body (%searchset-bundle
                           rtype query-string total match-rows
                           include-rows truncated)))))))))

(defun %score-json (score)
  (format nil "~,6F" (max 0 (min 1 score))))

(defun %searchset-bundle (rtype query-string total matches includes
                          truncated)
  (with-output-to-string (s)
    (format s "{\"resourceType\":\"Bundle\",\"id\":\"~a\",~
               \"type\":\"searchset\",~@[\"total\":~d,~]~
               \"link\":[{\"relation\":\"self\",\"url\":\"~a/~a~@[?~a~]\"}],~
               \"entry\":["
            (%v4-uuid) total *public-url* rtype
            (when (and query-string (plusp (length query-string)))
              (%json-escape query-string)))
    (let ((first t))
      (flet ((emit (rows mode)
               (loop for (type id json score) in rows
                     do (if first (setf first nil) (write-char #\, s))
                        (format s "{\"fullUrl\":\"~a/~a/~a\",~
                                   \"search\":{\"mode\":\"~a\"~@[,\"score\":~a~]},~
                                   \"resource\":~a}"
                                *public-url* type id mode
                                (when score (%score-json score))
                                json))))
        (emit matches "match")
        (emit includes "include"))
      (when truncated
        (unless first (write-char #\, s))
        (format s "{\"search\":{\"mode\":\"outcome\"},\"resource\":~
                   {\"resourceType\":\"OperationOutcome\",\"issue\":~
                   [{\"severity\":\"warning\",\"code\":\"incomplete\",~
                   \"diagnostics\":\"result set truncated by _maxresults\"}]}}")))
    (write-string "]}" s)))

;;; _history: storage keeps one version, so history is the current
;;; state, one entry per resource, newest received first.

(defun %rest-history (rtype id query-string)
  (let ((table (gethash rtype *resource-types*))
        (plan (%rbac-plan rtype)))
    (unless table
      (fhir-error 404 "unknown resource type ~a" rtype))
    (%rbac-require plan :history rtype)
    (when (and id (not (%uuid-string-p id)))
      (fhir-error 404 "~a/~a not found" rtype id))
    (let ((page-size *default-page-size*))
      (dolist (pair (%parse-query-string query-string))
        (destructuring-bind (name . value) pair
          (cond
            ((equal name "_count")
             (let ((n (parse-integer value :junk-allowed t)))
               (unless (and n (>= n 0))
                 (fhir-error 400 "invalid _count ~a" value))
               (setf page-size (min n *max-page-size*))))
            ((equal name "_format"))
            (t (fhir-error 400 "unsupported _history parameter ~a"
                           name)))))
      (let* ((qb (make-%query-builder))
             (id-ph (when id (%qp qb id "uuid")))
             (scope (%rbac-scope-clause plan :history rtype qb "r.j"))
             (where (cond ((and id-ph scope)
                           (format nil "WHERE r.id = ~a AND ~a"
                                   id-ph scope))
                          (id-ph (format nil "WHERE r.id = ~a" id-ph))
                          (scope (format nil "WHERE ~a" scope))
                          (t "")))
             (params (nreverse (%qb-params qb))))
        (postmodern:with-connection *db-spec*
          (let ((rows (%dynamic-query
                       (format nil "SELECT ~a, id::text, version ~
                                    FROM ~a r ~a ~
                                    ORDER BY received DESC, id LIMIT ~d"
                               (if (%plan-masked-p plan)
                                   "binary_jsonb_out(r.j)"
                                   "j::text")
                               (%qtable table) where page-size)
                       params))
                (total (caar (%dynamic-query
                              (format nil "SELECT count(*) FROM ~a r ~a"
                                      (%qtable table) where)
                              params))))
            (when (and id (zerop total))
              (fhir-error 404 "~a/~a not found" rtype id))
            (list
             :status 200 :reason "OK"
             :headers *fhir-content-type*
             :body
             (with-output-to-string (s)
               (format s "{\"resourceType\":\"Bundle\",\"id\":\"~a\",~
                          \"type\":\"history\",\"total\":~d,~
                          \"link\":[{\"relation\":\"self\",~
                          \"url\":\"~a/~a~@[/~a~]/_history\"}],~
                          \"entry\":["
                       (%v4-uuid) total *public-url* rtype id)
               (loop for (json row-id version) in rows
                     for i from 0
                     do (let ((mask (%plan-masked-p plan)))
                          (when mask
                            (setf json (project-jsonb json mask))))
                        (when (plusp i) (write-char #\, s))
                        (if (= version 1)
                            (format s "{\"fullUrl\":\"~a/~a/~a\",~
                                       \"resource\":~a,~
                                       \"request\":{\"method\":\"POST\",\"url\":\"~a\"},~
                                       \"response\":{\"status\":\"201 Created\",\"etag\":\"W/\\\"1\\\"\"}}"
                                    *public-url* rtype row-id json rtype)
                            (format s "{\"fullUrl\":\"~a/~a/~a\",~
                                       \"resource\":~a,~
                                       \"request\":{\"method\":\"PUT\",\"url\":\"~a/~a\"},~
                                       \"response\":{\"status\":\"200 OK\",\"etag\":\"W/\\\"~d\\\"\"}}"
                                    *public-url* rtype row-id json rtype row-id version)))
               (write-string "]}" s)))))))))
