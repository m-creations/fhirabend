;;; SPDX-FileCopyrightText: © 2023 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:fhirabend)

(defparameter *redacted-coding*
  "{\"system\":\"http://terminology.hl7.org/CodeSystem/v3-ObservationValue\",\"code\":\"REDACTED\"}")

(declaim (inline %jb-u32 %jb-u16))
(defun %jb-u32 (octets pos)
  (declare (type (simple-array (unsigned-byte 8) (*)) octets)
           (type fixnum pos))
  (logior (aref octets pos)
          (ash (aref octets (+ pos 1)) 8)
          (ash (aref octets (+ pos 2)) 16)
          (ash (aref octets (+ pos 3)) 24)))

(defun %jb-u16 (octets pos)
  (declare (type (simple-array (unsigned-byte 8) (*)) octets)
           (type fixnum pos))
  (logior (aref octets pos) (ash (aref octets (+ pos 1)) 8)))

(defun %jb-align (pos)
  (* 4 (ceiling pos 4)))

(defun %jb-children (octets pos nentries)
  (let ((base (+ pos 4 (* 4 nentries)))
        (curoff 0)
        (children '()))
    (dotimes (i nentries)
      (let* ((je (%jb-u32 octets (+ pos 4 (* 4 i))))
             (jtype (logand je jaysimd::+jentry-typemask+))
             (val (logand je jaysimd::+jentry-offlenmask+))
             (len (if (zerop (logand je jaysimd::+jentry-has-off+))
                      val
                      (- val curoff))))
        (push (list jtype (+ base curoff) len) children)
        (incf curoff len)))
    (nreverse children)))

(defun %jb-numeric-string (octets start)
  (let* ((b0 (aref octets start))
         (short-varlena (= 1 (logand b0 1)))
         (total (if short-varlena
                    (logand (ash b0 -1) #x7F)
                    (ash (%jb-u32 octets start) -2)))
         (p (+ start (if short-varlena 1 4)))
         (end (+ start total))
         (h (%jb-u16 octets p)))
    (multiple-value-bind (negative dscale weight digits-start)
        (if (logtest h #x8000)          ; short numeric header
            (values (logtest h #x2000)
                    (ldb (byte 6 7) h)
                    (- (logand h #x3F) (if (logtest h #x0040) 64 0))
                    (+ p 2))
            (values (logtest h #x4000)
                    (logand h #x3FFF)
                    (let ((w (%jb-u16 octets (+ p 2))))
                      (if (logtest w #x8000) (- w #x10000) w))
                    (+ p 4)))
      (let* ((ndigits (floor (- end digits-start) 2))
             (digit (lambda (i)          ; i-th base-10000 digit or 0
                      (if (< -1 i ndigits)
                          (%jb-u16 octets (+ digits-start (* 2 i)))
                          0))))
        (with-output-to-string (s)
          (when negative (write-char #\- s))
          (if (minusp weight)
              (write-char #\0 s)
              (loop for i from 0 to weight
                    do (format s (if (zerop i) "~d" "~4,'0d")
                               (funcall digit i))))
          (when (plusp dscale)
            (write-char #\. s)
            (let ((frac (with-output-to-string (f)
                          (loop for i from (1+ weight)
                                while (< (* 4 (- i weight 1)) dscale)
                                do (format f "~4,'0d" (funcall digit i))))))
              (write-string frac s :end dscale))))))))

(defun %jb-emit-string (s octets start len)
  (write-char #\" s)
  (write-string (%json-escape
                 (sb-ext:octets-to-string octets :external-format :utf-8
                                                 :start start
                                                 :end (+ start len)))
                s)
  (write-char #\" s))

(defun %jb-emit-value (s octets jtype start len trie)
  (cond
    ((= jtype jaysimd::+jentry-isstring+)
     (%jb-emit-string s octets start len))
    ((= jtype jaysimd::+jentry-isnumeric+)
     (write-string (%jb-numeric-string octets (%jb-align start)) s))
    ((= jtype jaysimd::+jentry-isbool-true+) (write-string "true" s))
    ((= jtype jaysimd::+jentry-isbool-false+) (write-string "false" s))
    ((= jtype jaysimd::+jentry-isnull+) (write-string "null" s))
    ((= jtype jaysimd::+jentry-iscontainer+)
     (%jb-emit-container s octets (%jb-align start) trie nil))
    (t (error "corrupt jsonb: unknown JEntry type ~x" jtype))))

(defun %jb-emit-container (s octets pos trie augment-meta)
  (let* ((header (%jb-u32 octets pos))
         (count (logand header #x0FFFFFFF))
         (trie (if (eq trie t) :all trie)))
    (cond
      ((logtest header jaysimd::+jb-fobject+)
       (%jb-emit-object s octets pos count trie augment-meta))
      ((logtest header jaysimd::+jb-fscalar+)
       ;; root raw-scalar pseudo-array: one bare child
       (destructuring-bind ((jtype start len))
           (%jb-children octets pos count)
         (%jb-emit-value s octets jtype start len :all)))
      (t                                ; array: trie passes through
       (write-char #\[ s)
       (loop for (jtype start len) in (%jb-children octets pos count)
             for i from 0
             do (when (plusp i) (write-char #\, s))
                ;; scalar under a partial trie: nothing below to grant, but the array
                ;; slot must hold something
                (%jb-emit-value s octets jtype start len trie))
       (write-char #\] s)))))

(defun %jb-emit-object (s octets pos count trie augment-meta)
  (let* ((children (%jb-children octets pos (* 2 count)))
         (keys (subseq children 0 count))
         (values (subseq children count))
         (emitted 0)
         (meta-emitted nil))
    (write-char #\{ s)
    (loop for (nil kstart klen) in keys
          for (vtype vstart vlen) in values
          do (let* ((key (sb-ext:octets-to-string
                          octets :external-format :utf-8
                          :start kstart :end (+ kstart klen)))
                    (entry (if (eq trie :all) t (gethash key trie))))
               (cond
                 ((null entry))          ; not granted: omit
                 ((and (hash-table-p entry)
                       (/= vtype jaysimd::+jentry-iscontainer+))
                  ;; scalar where only sub-elements are granted: not readable, omitted
                  )
                 (t
                  (when (plusp emitted) (write-char #\, s))
                  (incf emitted)
                  (%jb-emit-string s octets kstart klen)
                  (write-char #\: s)
                  (if (and augment-meta (equal key "meta"))
                      (progn
                        (setf meta-emitted t)
                        (%jb-emit-meta s octets
                                       (%jb-align vstart)))
                      (%jb-emit-value s octets vtype vstart vlen
                                      entry))))))
    (when (and augment-meta (not meta-emitted))
      (when (plusp emitted) (write-char #\, s))
      (format s "\"meta\":{\"security\":[~a]}" *redacted-coding*))
    (write-char #\} s)))

(defun %jb-emit-meta (s octets pos)
  (let* ((header (%jb-u32 octets pos))
         (count (logand header #x0FFFFFFF))
         (children (%jb-children octets pos (* 2 count)))
         (keys (subseq children 0 count))
         (values (subseq children count))
         (emitted 0)
         (security-emitted nil))
    (write-char #\{ s)
    (loop for (nil kstart klen) in keys
          for (vtype vstart vlen) in values
          do (let ((key (sb-ext:octets-to-string
                         octets :external-format :utf-8
                         :start kstart :end (+ kstart klen))))
               (when (plusp emitted) (write-char #\, s))
               (incf emitted)
               (%jb-emit-string s octets kstart klen)
               (write-char #\: s)
               (if (and (equal key "security")
                        (= vtype jaysimd::+jentry-iscontainer+))
                   (let* ((apos (%jb-align vstart))
                          (aheader (%jb-u32 octets apos))
                          (acount (logand aheader #x0FFFFFFF)))
                     (setf security-emitted t)
                     (write-char #\[ s)
                     (loop for (jtype start len)
                             in (%jb-children octets apos acount)
                           do (%jb-emit-value s octets jtype start len
                                              :all)
                              (write-char #\, s))
                     (write-string *redacted-coding* s)
                     (write-char #\] s))
                   (%jb-emit-value s octets vtype vstart vlen :all))))
    (unless security-emitted
      (when (plusp emitted) (write-char #\, s))
      (format s "\"security\":[~a]" *redacted-coding*))
    (write-char #\} s)))

(defun project-jsonb (octets trie)
  (let ((octets (coerce octets '(simple-array (unsigned-byte 8) (*)))))
    (with-output-to-string (s)
      (%jb-emit-container s octets 0 trie (not (eq trie :all))))))
