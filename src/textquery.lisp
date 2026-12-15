;;; SPDX-FileCopyrightText: © 2023 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:fhirabend)

(define-condition text-query-error (error)
  ((message :initarg :message :reader text-query-error-message))
  (:report (lambda (c s) (write-string (text-query-error-message c) s))))

(defun %tq-error (fmt &rest args)
  (error 'text-query-error :message (apply #'format nil fmt args)))

(defun %tq-word-char-p (ch)
  (not (member ch '(#\( #\) #\" #\Space #\Tab #\Newline))))

(defun %tq-tokenize (string)
  (let ((tokens '()) (i 0) (n (length string)))
    (flet ((word-at (start)
             (let ((end start))
               (loop while (and (< end n) (%tq-word-char-p (char string end)))
                     do (incf end))
               (values (subseq string start end) end))))
      (loop while (< i n)
            do (let ((ch (char string i)))
                 (cond
                   ((member ch '(#\Space #\Tab #\Newline)) (incf i))
                   ((char= ch #\() (push :open tokens) (incf i))
                   ((char= ch #\)) (push :close tokens) (incf i))
                   ((char= ch #\")
                    ;; phrase: everything to the closing quote, split on whitespace
                    (let ((end (position #\" string :start (1+ i))))
                      (unless end
                        (%tq-error "unterminated quoted phrase"))
                      (let ((words (remove "" (%tq-split-ws
                                               (subseq string (1+ i) end))
                                           :test #'equal)))
                        (when (null words)
                          (%tq-error "empty quoted phrase"))
                        (push (cons :phrase words) tokens))
                      (setf i (1+ end))))
                   (t
                    (multiple-value-bind (word end) (word-at i)
                      (setf i end)
                      (cond
                        ((string= word "AND") (push :and tokens))
                        ((string= word "OR") (push :or tokens))
                        ((string= word "NOT") (push :not tokens))
                        (t (push (cons :word word) tokens)))))))))
    (nreverse tokens)))

(defun %tq-split-ws (string)
  (let ((parts '()) (start 0))
    (loop for i from 0 below (length string)
          when (member (char string i) '(#\Space #\Tab #\Newline))
            do (push (subseq string start i) parts)
               (setf start (1+ i)))
    (push (subseq string start) parts)
    (nreverse parts)))

(defun %tq-parse (string)
  (let ((tokens (%tq-tokenize string)))
    (when (null tokens)
      (%tq-error "empty text query"))
    (multiple-value-bind (ast rest) (%tq-or tokens)
      (when rest
        (%tq-error "unexpected ~a in text query"
                   (if (eq (car rest) :close) "')'" (car rest))))
      ast)))

(defun %tq-or (tokens)
  (multiple-value-bind (left rest) (%tq-and tokens)
    (loop while (eq (car rest) :or)
          do (multiple-value-bind (right rest2) (%tq-and (cdr rest))
               (setf left (list :or left right)
                     rest rest2)))
    (values left rest)))

(defun %tq-and (tokens)
  (multiple-value-bind (left rest) (%tq-unary tokens)
    (loop
      ;; explicit AND or juxtaposition: both mean AND
      (cond
        ((eq (car rest) :and)
         (multiple-value-bind (right rest2) (%tq-unary (cdr rest))
           (setf left (list :and left right) rest rest2)))
        ((%tq-starts-unary-p (car rest))
         (multiple-value-bind (right rest2) (%tq-unary rest)
           (setf left (list :and left right) rest rest2)))
        (t (return))))
    (values left rest)))

(defun %tq-starts-unary-p (token)
  (or (eq token :not) (eq token :open)
      (and (consp token) (member (car token) '(:word :phrase)))))

(defun %tq-unary (tokens)
  (let ((token (car tokens)))
    (cond
      ((null token) (%tq-error "text query ends after an operator"))
      ((eq token :not)
       (multiple-value-bind (operand rest) (%tq-unary (cdr tokens))
         (values (list :not operand) rest)))
      ((eq token :open)
       (multiple-value-bind (inner rest) (%tq-or (cdr tokens))
         (unless (eq (car rest) :close)
           (%tq-error "missing ')' in text query"))
         (values inner (cdr rest))))
      ((eq token :close) (%tq-error "unexpected ')' in text query"))
      ((member token '(:and :or)) (%tq-error "text query starts with ~a" token))
      ((eq (car token) :word) (values (list :word (cdr token)) (cdr tokens)))
      ((eq (car token) :phrase) (values (list :phrase (cdr token)) (cdr tokens)))
      (t (%tq-error "unrecognized token in text query")))))

(defun %tq-lexeme (word)
  (format nil "'~a'"
          (with-output-to-string (s)
            (loop for ch across word
                  do (write-char ch s)
                     (when (char= ch #\') (write-char #\' s))))))

(defun %tq-render (ast)
  (ecase (first ast)
    (:word (%tq-lexeme (second ast)))
    ;; <-> is tsquery's phrase (FOLLOWED BY) operator: adjacent lexemes
    (:phrase (format nil "(~{~a~^ <-> ~})"
                     (mapcar #'%tq-lexeme (second ast))))
    (:not (format nil "!~a" (%tq-render (second ast))))
    (:and (format nil "(~a & ~a)" (%tq-render (second ast))
                  (%tq-render (third ast))))
    (:or (format nil "(~a | ~a)" (%tq-render (second ast))
                 (%tq-render (third ast))))))

(defun text-query-to-tsquery (string)
  (%tq-render (%tq-parse string)))
