;;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:fhirabend)

(defun %split-string (string separator)
  (loop with result = '() with start = 0
        for pos = (position separator string :start start)
        do (push (subseq string start pos) result)
           (if pos (setf start (1+ pos))
               (return (nreverse result)))))

(defparameter *search-param-registry*
  (let ((table (make-hash-table :test #'equal)))
    (with-open-file (s (asdf:system-relative-pathname
                        "fhirabend" "db/r4-search-params.txt"))
      (loop for line = (read-line s nil)
            while line
            do (destructuring-bind (base code ptype paths targets)
                   (%split-string (string-right-trim '(#\Return) line)
                                  #\|)
                 (setf (gethash (cons base code) table)
                       (list (intern (string-upcase ptype) :keyword)
                             (%split-string paths #\;)
                             (if (zerop (length targets))
                                 '()
                                 (%split-string targets #\,)))))))
    table))

(defun %search-param (rtype code)
  (gethash (cons rtype code) *search-param-registry*))

(defun %url-decode (string)
  (with-output-to-string (out)
    (loop with i = 0
          while (< i (length string))
          do (let ((ch (char string i)))
               (case ch
                 (#\+ (write-char #\Space out) (incf i))
                 (#\% (if (< (+ i 2) (length string))
                          (let ((code (parse-integer string
                                                     :start (1+ i)
                                                     :end (+ i 3)
                                                     :radix 16
                                                     :junk-allowed t)))
                            (if code
                                (progn (write-char (code-char code) out)
                                       (incf i 3))
                                (progn (write-char ch out) (incf i))))
                          (progn (write-char ch out) (incf i))))
                 (t (write-char ch out) (incf i)))))))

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
  (count 0))

(defun %dynamic-query (sql params)
  (let ((conn postmodern:*database*))
    (cl-postgres:prepare-query conn "" sql)
    (cl-postgres:exec-prepared conn "" params
                               'cl-postgres:list-row-reader)))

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

(defun %regex-quote (value)
  (with-output-to-string (s)
    (loop for ch across value
          do (cond
               ((alphanumericp ch) (write-char ch s))
               ;; regex escape, then jsonpath escape of the backslash
               (t (write-string "\\\\" s)
                  (if (char= ch #\")
                      (write-string "\\\"" s)
                      (write-char ch s)))))))

(defun %compile-token (qb col paths value)
  (let* ((parts (%split-fhir-values value #\|))
         (system (when (>= (length parts) 2) (first parts)))
         (code (if (>= (length parts) 2)
                   (or (second parts) "")
                   (first parts)))
         (frags '()))
    (dolist (path paths)
      (cond
        ((and system (plusp (length system)) (plusp (length code)))
         (let ((v (%qp qb (%vars-json "s" system "c" code))))
           (push (%jp-exists col (format nil "$.~a.coding ? (@.code == $c && @.system == $s)" path) v) frags)
           (push (%jp-exists col (format nil "$.~a ? (@.code == $c && @.system == $s)" path) v) frags)
           (push (%jp-exists col (format nil "$.~a ? (@.value == $c && @.system == $s)" path) v) frags)))
        ((and system (plusp (length system)))   ; system| — any code
         (let ((v (%qp qb (%vars-json "s" system))))
           (push (%jp-exists col (format nil "$.~a.coding ? (@.system == $s)" path) v) frags)
           (push (%jp-exists col (format nil "$.~a ? (@.system == $s)" path) v) frags)))
        ((and system (zerop (length system)))   ; |code — no system
         (let ((v (%qp qb (%vars-json "c" code))))
           (push (%jp-exists col (format nil "$.~a.coding ? (@.code == $c && !exists(@.system))" path) v) frags)
           (push (%jp-exists col (format nil "$.~a ? (@.code == $c && !exists(@.system))" path) v) frags)
           (push (%jp-exists col (format nil "$.~a ? (@ == $c)" path) v) frags)))
        (t                                      ; bare code — any system
         (let ((v (%qp qb (%vars-json "c" code))))
           (push (%jp-exists col (format nil "$.~a.coding ? (@.code == $c)" path) v) frags)
           (push (%jp-exists col (format nil "$.~a ? (@.code == $c)" path) v) frags)
           (push (%jp-exists col (format nil "$.~a ? (@.value == $c)" path) v) frags)
           (push (%jp-exists col (format nil "$.~a ? (@ == $c)" path) v) frags)
           (when (member code '("true" "false") :test #'equal)
             (push (%jp-exists col (format nil "$.~a ? (@ == ~a)" path code) nil) frags))))))
    (format nil "(~{~a~^ OR ~})" frags)))

(defun %compile-string (qb col paths modifier value)
  (let ((frags '()))
    (dolist (path paths)
      (cond
        ((equal modifier "exact")
         (let ((v (%qp qb (%vars-json "v" value))))
           (push (%jp-exists col (format nil "$.~a.** ? (@.type() == \"string\" && @ == $v)" path) v) frags)))
        ((member modifier '(nil "contains") :test #'equal)
         (let ((anchor (if modifier "" "^")))
           (push (%jp-exists
                  col
                  (format nil "$.~a.** ? (@.type() == \"string\" && @ like_regex \"~a~a\" flag \"i\")"
                          path anchor (%regex-quote value))
                  nil)
                 frags)))
        (t (fhir-error 400 "unsupported string modifier :~a" modifier))))
    (format nil "(~{~a~^ OR ~})" frags)))

(defun %value-prefix (value)
  (if (and (>= (length value) 2)
           (member (subseq value 0 2)
                   '("eq" "ne" "gt" "lt" "ge" "le" "sa" "eb" "ap")
                   :test #'equal))
      (values (subseq value 0 2) (subseq value 2))
      (values nil value)))

(defun %compile-date (qb col paths value)
  (multiple-value-bind (prefix rest) (%value-prefix value)
    (when (member prefix '("sa" "eb" "ap") :test #'equal)
      (fhir-error 400 "date prefix ~a is not supported" prefix))
    (let ((frags '()))
      (dolist (path paths)
        (let ((v (%qp qb (%vars-json "v" rest))))
          (push
           (cond
             ((member prefix '(nil "eq") :test #'equal)
              (%jp-exists col (format nil "$.~a ? (@ starts with $v)" path) v))
             ((equal prefix "ne")
              (format nil "NOT ~a"
                      (%jp-exists col (format nil "$.~a ? (@ starts with $v)" path) v)))
             (t
              (%jp-exists col (format nil "$.~a ? (@ ~a $v)" path
                                      (cond ((equal prefix "gt") ">")
                                            ((equal prefix "ge") ">=")
                                            ((equal prefix "lt") "<")
                                            ((equal prefix "le") "<=")))
                          v)))
           frags)))
      (format nil "(~{~a~^ OR ~})" frags))))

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
        (let ((v (%qp qb (%vars-json "v" literal))))
          (push (%jp-exists col (format nil "$.~a.reference ? (@ == $v)" path) v)
                frags))))
    (format nil "(~{~a~^ OR ~})" frags)))

(defun %compile-simple-clause (qb col rtype code modifier value)
  (let ((entry (%search-param rtype code)))
    (unless entry
      (fhir-error 400 "unknown search parameter ~a for ~a" code rtype))
    (destructuring-bind (ptype paths targets) entry
      (when (and modifier
                 (not (and (eq ptype :string)
                           (member modifier '("exact" "contains")
                                   :test #'equal))))
        (fhir-error 400 "unsupported modifier :~a on ~a" modifier code))
      (let ((disjuncts
              (mapcar (lambda (one)
                        (ecase ptype
                          (:token (%compile-token qb col paths one))
                          (:string (%compile-string qb col paths modifier one))
                          (:date (%compile-date qb col paths one))
                          (:number (%compile-number qb col paths one))
                          (:reference (%compile-reference qb col paths targets one))))
                      (%split-fhir-values value #\,))))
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
    (destructuring-bind (ptype ref-paths targets) entry
      (declare (ignore ptype))
      (let* ((candidates
               (remove-if-not
                (lambda (target)
                  (and (gethash target *r4-types*)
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
                             (format nil "jsonb_path_query_array(~a, '$.~a.reference') ? ('~a/' || t.id::text)"
                                     col path target))
                           ref-paths))))
            (push (format nil "EXISTS (SELECT 1 FROM r4.\"~a\" t WHERE ~a AND ~a)"
                          (gethash target *r4-types*) ref-match inner)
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

(defun %rest-search (rtype query-string)
  (let ((table (gethash rtype *r4-types*)))
    (unless table
      (fhir-error 404 "unknown resource type ~a" rtype))
    (let ((qb (make-%query-builder))
          (clauses '())
          (page-size *default-page-size*))
      (dolist (pair (%parse-query-string query-string))
        (destructuring-bind (name . value) pair
          (cond
            ((equal name "_count")
             (let ((n (parse-integer value :junk-allowed t)))
               (unless (and n (plusp n))
                 (fhir-error 400 "invalid _count ~a" value))
               (setf page-size (min n *max-page-size*))))
            ((equal name "_total"))     ; total is always computed
            ((equal name "_id")
             (push (%compile-id-clause qb (%split-fhir-values value #\,))
                   clauses))
            ((and (plusp (length name)) (char= (char name 0) #\_))
             (fhir-error 400 "unsupported search parameter ~a" name))
            ((find #\. name)
             (push (%compile-chained-clause qb "r.j" rtype name value)
                   clauses))
            (t
             (let* ((colon (position #\: name))
                    (code (if colon (subseq name 0 colon) name))
                    (modifier (when colon (subseq name (1+ colon)))))
               (push (%compile-simple-clause qb "r.j" rtype code
                                             modifier value)
                     clauses))))))
      (let ((where (if clauses
                       (format nil "WHERE ~{~a~^ AND ~}"
                               (nreverse clauses))
                       ""))
            (params (nreverse (%qb-params qb))))
        (multiple-value-bind (matches total)
            (postmodern:with-connection *db-spec*
              (values
               (%dynamic-query
                (format nil "SELECT j::text, id::text FROM r4.\"~a\" r ~a LIMIT ~d"
                        table where page-size)
                params)
               (caar (%dynamic-query
                      (format nil "SELECT count(*) FROM r4.\"~a\" r ~a"
                              table where)
                      params))))
          (list :status 200 :reason "OK"
                :headers *fhir-content-type*
                :body (%searchset-bundle rtype query-string
                                         total matches)))))))

(defun %searchset-bundle (rtype query-string total matches)
  (with-output-to-string (s)
    (format s "{\"resourceType\":\"Bundle\",\"id\":\"~a\",~
               \"type\":\"searchset\",\"total\":~d,~
               \"link\":[{\"relation\":\"self\",\"url\":\"/fhir/~a~@[?~a~]\"}],~
               \"entry\":["
            (%v4-uuid) total rtype
            (when (and query-string (plusp (length query-string)))
              (%json-escape query-string)))
    (loop for (json id) in matches
          for i from 0
          do (when (plusp i) (write-char #\, s))
             (format s "{\"fullUrl\":\"/fhir/~a/~a\",~
                        \"search\":{\"mode\":\"match\"},~
                        \"resource\":~a}"
                     rtype id json))
    (write-string "]}" s)))
