;;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:fhirabend)

(defstruct (metric (:conc-name metric-))
  name type help labels
  ;; sb-ext:word: ATOMIC-INCF needs a word-typed slot; counters
  ;; wrap at 2^64, which Prometheus handles as a reset
  (value 0 :type sb-ext:word)
  (sum 0 :type sb-ext:word)
  buckets)

(defparameter *bucket-bounds*
  #(1000 2500 5000 10000 25000 50000 100000 250000
    500000 1000000 2500000 5000000 10000000))

(defparameter *bucket-labels*
  #("0.001" "0.0025" "0.005" "0.01" "0.025" "0.05" "0.1" "0.25"
    "0.5" "1" "2.5" "5" "10"))

(defvar *metrics* (make-hash-table :test #'equal :synchronized t))

(defvar *metrics-lock* (sb-thread:make-mutex :name "fhirabend-metrics"))

(defun %metric-key (name labels)
  (with-output-to-string (key)
    (write-string name key)
    (loop for (nil . value) in labels
          do (write-char #\Nul key)
             (write-string value key))))

(defun %metric (name type help labels)
  (let ((key (%metric-key name labels)))
    (or (gethash key *metrics*)
        (sb-thread:with-mutex (*metrics-lock*)
          (or (gethash key *metrics*)
              (setf (gethash key *metrics*)
                    (make-metric
                     :name name :type type :help help :labels labels
                     :buckets (when (eq type :histogram)
                                (make-array (length *bucket-bounds*)
                                            :element-type 'sb-ext:word
                                            :initial-element 0)))))))))

(defun %count (name help labels &optional (by 1))
  (when (plusp by)
    (sb-ext:atomic-incf (metric-value (%metric name :counter help labels))
                        by)))

(defun %gauge (name help labels by)
  (let ((metric (%metric name :gauge help labels)))
    (if (minusp by)
        (sb-ext:atomic-decf (metric-value metric) (- by))
        (sb-ext:atomic-incf (metric-value metric) by))))

(defun %observe (name help labels microseconds)
  (let ((metric (%metric name :histogram help labels)))
    (loop for i below (length *bucket-bounds*)
          when (<= microseconds (aref *bucket-bounds* i))
            do (sb-ext:atomic-incf (aref (metric-buckets metric) i))
               (return))
    (sb-ext:atomic-incf (metric-sum metric) microseconds)
    (sb-ext:atomic-incf (metric-value metric))))

(defun %escape-label (value)
  (if (find-if (lambda (ch) (member ch '(#\\ #\" #\Newline))) value)
      (with-output-to-string (out)
        (loop for ch across value
              do (case ch
                   (#\\ (write-string "\\\\" out))
                   (#\" (write-string "\\\"" out))
                   (#\Newline (write-string "\\n" out))
                   (t (write-char ch out)))))
      value))

(defun %label-string (labels)
  (if (null labels)
      ""
      (with-output-to-string (out)
        (write-char #\{ out)
        (loop for ((name . value) . more) on labels
              do (format out "~a=\"~a\"" name (%escape-label value))
                 (when more (write-char #\, out)))
        (write-char #\} out))))

(defun %render-metric (out metric)
  (let ((labels (metric-labels metric))
        (name (metric-name metric)))
    (if (eq :histogram (metric-type metric))
        (let ((cumulative 0))
          (loop for i below (length *bucket-bounds*)
                do (incf cumulative (aref (metric-buckets metric) i))
                   (format out "~a_bucket~a ~d~%" name
                           (%label-string
                            (append labels
                                    (list (cons "le" (aref *bucket-labels* i)))))
                           cumulative))
          (let ((count (max cumulative (metric-value metric))))
            (format out "~a_bucket~a ~d~%" name
                    (%label-string (append labels (list (cons "le" "+Inf"))))
                    count)
            (format out "~a_sum~a ~,6f~%" name (%label-string labels)
                    (/ (metric-sum metric) 1000000.0d0))
            (format out "~a_count~a ~d~%" name (%label-string labels) count)))
        (format out "~a~a ~d~%" name (%label-string labels)
                (metric-value metric)))))

(defun %type-name (type)
  (ecase type (:counter "counter") (:gauge "gauge")
         (:histogram "histogram")))

(defun render-metrics ()
  (with-output-to-string (out)
    (let ((series '()))
      (sb-ext:with-locked-hash-table (*metrics*)
        (maphash (lambda (key metric)
                   (declare (ignore key))
                   (push metric series))
                 *metrics*))
      (loop with previous = nil
            for metric in (sort series #'string< :key #'metric-name)
            do (unless (equal previous (metric-name metric))
                 (setf previous (metric-name metric))
                 (format out "# HELP ~a ~a~%# TYPE ~a ~a~%"
                         previous (metric-help metric)
                         previous (%type-name (metric-type metric))))
               (%render-metric out metric)))
    (%render-process out)
    (%render-runtime out)))

(defun %emit (out name type help value &optional labels)
  (format out "# HELP ~a ~a~%# TYPE ~a ~a~%~a~a ~a~%"
          name help name type name (%label-string labels) value))

(defun %proc-stat-fields ()
  (let ((line (ignore-errors
               (with-open-file (in "/proc/self/stat" :if-does-not-exist nil)
                 (and in (read-line in nil))))))
    (when line
      (let ((close (position #\) line :from-end t)))
        (when close
          (%split-string (string-trim " " (subseq line (1+ close))) #\Space))))))

(defparameter *clock-ticks* 100)

(defparameter *page-bytes* 4096)

(defun %boot-time ()
  (ignore-errors
   (with-open-file (in "/proc/stat" :if-does-not-exist nil)
     (when in
       (loop for line = (read-line in nil)
             while line
             when (and (> (length line) 6) (string= "btime " line :end2 6))
               do (return (parse-integer line :start 6 :junk-allowed t)))))))

(defun %open-fds ()
  (ignore-errors
   (length (directory "/proc/self/fd/*" :resolve-symlinks nil))))

(defun %render-process (out)
  (let ((fields (%proc-stat-fields)))
    (when (and fields (> (length fields) 21))
      (flet ((number-at (index) (or (parse-integer (nth index fields)
                                                   :junk-allowed t)
                                    0)))
        ;; utime (14) and stime (15), counted from `state' (3)
        (%emit out "process_cpu_seconds_total" "counter"
               "Total user and system CPU time spent in seconds."
               (format nil "~,3f" (/ (+ (number-at 11) (number-at 12))
                                     (float *clock-ticks* 1.0d0))))
        (%emit out "process_resident_memory_bytes" "gauge"
               "Resident memory size in bytes."
               (* (number-at 21) *page-bytes*))
        (%emit out "process_virtual_memory_bytes" "gauge"
               "Virtual memory size in bytes."
               (number-at 20))
        (let ((boot (%boot-time)))
          (when boot
            (%emit out "process_start_time_seconds" "gauge"
                   "Start time of the process since unix epoch in seconds."
                   (format nil "~,3f" (+ boot (/ (number-at 19)
                                                 (float *clock-ticks* 1.0d0))))))))))
  (let ((fds (%open-fds)))
    (when fds
      (%emit out "process_open_fds" "gauge"
             "Number of open file descriptors." fds))))

(defvar *gc-runs* 0)

(defun %note-gc ()
  (incf *gc-runs*))

;; PUSHNEW: a reload must not install the hook twice
(pushnew '%note-gc sb-ext:*after-gc-hooks*)

(defun %render-runtime (out)
  (format out "# HELP sbcl_dynamic_space_bytes The dynamic space, used and total.~%~
               # TYPE sbcl_dynamic_space_bytes gauge~%~
               sbcl_dynamic_space_bytes{state=\"used\"} ~d~%~
               sbcl_dynamic_space_bytes{state=\"total\"} ~d~%"
          (sb-kernel:dynamic-usage) (sb-ext:dynamic-space-size))
  (%emit out "sbcl_gc_runs_total" "counter"
         "Garbage collections since start." *gc-runs*)
  (%emit out "sbcl_gc_seconds_total" "counter"
         "Seconds spent collecting since start."
         (format nil "~,6f" (/ sb-ext:*gc-run-time*
                               (float internal-time-units-per-second 1.0d0))))
  (%emit out "sbcl_threads" "gauge" "Live threads."
         (length (sb-thread:list-all-threads))))

(defun %interaction-route (method rtype id sub)
  (flet ((operationp (segment)
           (and segment (plusp (length segment)) (char= #\$ (char segment 0))))
         (typed (class) (concatenate 'string rtype "/" class)))
    (cond
      ((null rtype) (if (equal method "POST") "transaction" "other"))
      ((equal rtype "metadata") "metadata")
      ;; server-level paths ($export, .well-known, token, ...) name no
      ;; resource type and get no type prefix
      ((not (and *resource-types* (gethash rtype *resource-types*)))
       (if (operationp rtype) "operation" "other"))
      ((or (operationp id) (operationp sub)) (typed "operation"))
      ((equal id "_search") (typed "search"))
      ((or (equal id "_history") (equal sub "_history")) (typed "history"))
      ((equal method "POST") (typed "create"))
      ((equal method "PUT") (typed "update"))
      ((equal method "DELETE") (typed "delete"))
      ((and (equal method "GET") id (null sub)) (typed "read"))
      ((and (equal method "GET") (null id)) (typed "search"))
      (t (typed "other")))))

(defvar *metrics-route* "other")

(defun %http-in-flight (tenant delta)
  (%gauge "fhirabend_http_requests_in_flight"
          "Requests dispatched and not yet answered."
          (list (cons "tenant" tenant)) delta))

(defun %elapsed-microseconds (start)
  (round (* 1000000 (- (get-internal-real-time) start))
         internal-time-units-per-second))

(defun %http-observed (tenant method route status microseconds
                       request-bytes response-bytes)
  (%count "fhirabend_http_requests_total" "HTTP requests by interaction."
          (list (cons "tenant" tenant) (cons "method" method)
                (cons "route" route)
                (cons "status" (princ-to-string status))))
  (%observe "fhirabend_http_request_duration_seconds"
            "Wall time from dispatch to response, in seconds."
            (list (cons "tenant" tenant) (cons "method" method)
                  (cons "route" route))
            microseconds)
  (let ((size-labels (list (cons "tenant" tenant) (cons "route" route))))
    (%count "fhirabend_http_request_size_bytes_total"
            "Request body octets." size-labels request-bytes)
    (%count "fhirabend_http_response_size_bytes_total"
            "Response body octets." size-labels response-bytes)))

(defvar *metrics-token* nil)

(defun %metrics-authorised-p (authorization)
  (or (null *metrics-token*)
      (and authorization
           (> (length authorization) 7)
           (string-equal "Bearer " authorization :end2 7)
           (string= *metrics-token*
                    (string-trim " " (subseq authorization 7))))))

(defun %metrics-response (authorization)
  (if (%metrics-authorised-p authorization)
      (list :status 200 :reason "OK"
            :headers '(("Content-Type"
                        . "text/plain; version=0.0.4; charset=utf-8"))
            :body (render-metrics))
      (list :status 401 :reason "Unauthorized"
            :headers '(("Content-Type" . "text/plain; charset=utf-8")
                       ("WWW-Authenticate" . "Bearer"))
            :body (format nil "metrics require a bearer token~%"))))
