;;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:fhirabend/test)

(in-suite fhirabend-tests)

(defun parse-exposition (text)
  (loop for line in (fhirabend::%split-string text #\Newline)
        unless (or (zerop (length line)) (char= #\# (char line 0)))
          collect (let* ((brace (position #\{ line))
                         (space (position #\Space line :from-end t))
                         (name (subseq line 0 (or brace space)))
                         (value (let ((*read-default-float-format* 'double-float))
                                  (read-from-string line nil 0 :start (1+ space))))
                         (labels '()))
                    (when brace
                      (let ((close (position #\} line :from-end t)))
                        (loop for pair in (fhirabend::%split-string
                                           (subseq line (1+ brace) close) #\,)
                              for equals = (position #\= pair)
                              do (push (cons (subseq pair 0 equals)
                                             (string-trim "\"" (subseq pair (1+ equals))))
                                       labels))))
                    (list* name (nreverse labels) value))))

(defun metric-sample (samples name &optional labels)
  (loop for (sample-name sample-labels . value) in samples
        when (and (equal name sample-name)
                  (every (lambda (wanted)
                           (equal (cdr wanted)
                                  (cdr (assoc (car wanted) sample-labels
                                              :test #'equal))))
                         labels))
          sum value))

(defun scrape (&optional token)
  (multiple-value-bind (status body)
      (curl-rest "GET" "/metrics" nil
                 (when token (list (format nil "Authorization: Bearer ~a" token))))
    (values (parse-exposition body) status body)))

(deftest test-metrics-http-families ()
  (if (not (db-available-p))
      (warn "fhirabend metrics test SKIPPED - PostgreSQL not reachable")
      (progn
        (ensure-server)
        (let* ((tenant fhirabend:*default-tenant-name*)
               (before (scrape))
               ;; a POST at the base and a create at the type
               (at-base (create-patient "Metricbase"))
               (id (fetch-json-string
                    "id" (nth-value 1 (curl-rest
                                       "POST" "/fhir/Patient"
                                       "{\"resourceType\":\"Patient\",\"name\":[{\"family\":\"Metricfam\"}]}")))))
          (declare (ignore at-base))
          (curl-rest "GET" (format nil "/fhir/Patient/~a" id))
          (curl-rest "GET" "/fhir/Patient?family=Metricfam&_count=1")
          (curl-rest "GET" "/fhir/Patient/00000000-0000-4000-8000-0000000000ff")
          (curl-rest "GET" "/no-such-endpoint")
          (curl-rest "POST" "/fhir/Patient/$validate"
                     "{\"resourceType\":\"Patient\"}")
          (let ((after (scrape)))
            (flet ((moved (name &optional labels)
                     (- (metric-sample after name labels)
                        (metric-sample before name labels))))
              ;; every route shape, with the status the interaction answered
              (is (= 1 (moved "fhirabend_http_requests_total"
                              '(("route" . "Patient/create") ("status" . "201")))))
              (is (= 1 (moved "fhirabend_http_requests_total"
                              '(("route" . "Patient/read") ("status" . "200")))))
              (is (= 1 (moved "fhirabend_http_requests_total"
                              '(("route" . "Patient/search") ("status" . "200")))))
              (is (= 1 (moved "fhirabend_http_requests_total"
                              '(("route" . "Patient/read") ("status" . "404")))))
              (is (= 1 (moved "fhirabend_http_requests_total"
                              '(("route" . "Patient/operation")
                                ("method" . "POST") ("status" . "200")))))
              ;; a POST at the base is the transaction route
              (is (= 1 (moved "fhirabend_http_requests_total"
                              '(("route" . "transaction")
                                ("status" . "201")))))
              ;; a request under no tenant carries the tenant label "-"
              (is (= 1 (moved "fhirabend_http_requests_total"
                              '(("tenant" . "-") ("route" . "other")
                                ("status" . "404")))))
              ;; the histogram counted the same create; its top bucket is
              ;; cumulative, so it holds every observation
              (is (= 1 (moved "fhirabend_http_request_duration_seconds_count"
                              '(("route" . "Patient/create")))))
              (is (= 1 (moved "fhirabend_http_request_duration_seconds_bucket"
                              '(("route" . "Patient/create") ("le" . "10")))))
              (is (= (metric-sample
                      after "fhirabend_http_request_duration_seconds_bucket"
                      '(("route" . "Patient/create") ("le" . "+Inf")))
                     (metric-sample
                      after "fhirabend_http_request_duration_seconds_count"
                      '(("route" . "Patient/create")))))
              ;; the bodies were counted
              (is (plusp (moved "fhirabend_http_request_size_bytes_total"
                                '(("route" . "Patient/create")))))
              (is (plusp (moved "fhirabend_http_response_size_bytes_total"
                                '(("route" . "Patient/read"))))))
            ;; the scrape itself is not counted, so nothing is in flight
            (is (= 0 (metric-sample after "fhirabend_http_requests_in_flight"
                                    (list (cons "tenant" tenant)))))
            ;; the process and runtime families answer out of /proc
            (is (plusp (metric-sample after "process_cpu_seconds_total")))
            (is (plusp (metric-sample after "process_resident_memory_bytes")))
            (is (plusp (metric-sample after "process_virtual_memory_bytes")))
            (is (plusp (metric-sample after "process_open_fds")))
            (is (plusp (metric-sample after "process_start_time_seconds")))
            (is (plusp (metric-sample after "sbcl_dynamic_space_bytes"
                                      '(("state" . "used")))))
            (is (plusp (metric-sample after "sbcl_threads"))))))))

(deftest test-metrics-token ()
  (if (not (db-available-p))
      (warn "fhirabend metrics test SKIPPED - PostgreSQL not reachable")
      (progn
        (ensure-server)
        (unwind-protect
             (progn
               (setf fhirabend::*metrics-token* "sekrit")
               (is (= 401 (nth-value 1 (scrape))))
               (is (= 401 (nth-value 1 (scrape "wrong"))))
               (multiple-value-bind (samples status) (scrape "sekrit")
                 (is (= 200 status))
                 (is (plusp (metric-sample samples "sbcl_threads")))))
          (setf fhirabend::*metrics-token* nil))
        ;; and open again once the token is gone
        (is (= 200 (nth-value 1 (scrape)))))))

(deftest test-metrics-exposition-format ()
  (if (not (db-available-p))
      (warn "fhirabend metrics test SKIPPED - PostgreSQL not reachable")
      (progn
        (ensure-server)
        (multiple-value-bind (samples status text) (scrape)
          (declare (ignore samples))
          (is (= 200 status))
          (uiop:with-temporary-file (:pathname path :stream out
                                     :direction :output)
            (write-string text out)
            (close out)
            (let ((promtool (ignore-errors
                             (uiop:run-program '("which" "promtool")
                                               :output '(:string
                                                         :stripped t)))))
              (multiple-value-bind (output error code)
                  (if (and promtool (plusp (length promtool)))
                      (uiop:run-program (list promtool "check" "metrics")
                                        :input path :output :string
                                        :error-output :string
                                        :ignore-error-status t)
                      (uiop:run-program
                       (list "python3"
                             (namestring (asdf:system-relative-pathname
                                          "fhirabend"
                                          "dev/check-exposition.py"))
                             (namestring path))
                       :output :string :error-output :string
                       :ignore-error-status t))
                (is (zerop code))
                (unless (zerop code)
                  (warn "exposition rejected: ~a~a" output error)))))))))
