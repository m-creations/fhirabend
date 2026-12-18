;;; SPDX-FileCopyrightText: © 2026 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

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

(defun metric-series (samples name)
  (loop for sample in samples
        when (equal name (first sample)) collect sample))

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
                                          "test/check-exposition.py"))
                             (namestring path))
                       :output :string :error-output :string
                       :ignore-error-status t))
                (is (zerop code))
                (unless (zerop code)
                  (warn "exposition rejected: ~a~a" output error)))))))))

(deftest test-metrics-domain-families ()
  (if (not (db-available-p))
      (warn "fhirabend metrics test SKIPPED - PostgreSQL not reachable")
      (progn
        (ensure-server)
        (let* ((tenant fhirabend:*default-tenant-name*)
               (tenant-label (list (cons "tenant" tenant)))
               (cs-url (format nil "http://example.org/metrics-cs~d"
                               (get-universal-time)))
               (before (scrape))
               (gates-before (+ (svref fhirabend::*gate-stats* 0)
                                (svref fhirabend::*gate-stats* 1)
                                (svref fhirabend::*gate-stats* 2))))
          (is (= 201 (curl-rest
                      "POST" "/fhir/CodeSystem"
                      (format nil "{\"resourceType\":\"CodeSystem\",\"url\":\"~a\",\"name\":\"MetricsCS\",\"status\":\"active\",\"content\":\"complete\",\"concept\":[{\"code\":\"m1\",\"display\":\"One\"},{\"code\":\"m2\",\"display\":\"Two\"}]}"
                              cs-url))))
          (is (plusp (fhirabend:load-terminology)))
          ;; one resource through the write gate
          (setf fhirabend::*validate-writes* t)
          (unwind-protect
               (is (= 201 (curl-rest
                           "POST" "/fhir/Patient"
                           "{\"resourceType\":\"Patient\",\"name\":[{\"family\":\"Metricgate\"}]}")))
            (setf fhirabend::*validate-writes* nil))
          (let* ((after (scrape))
                 (gates-after (+ (svref fhirabend::*gate-stats* 0)
                                 (svref fhirabend::*gate-stats* 1)
                                 (svref fhirabend::*gate-stats* 2))))
            (flet ((moved (name &optional labels)
                     (- (metric-sample after name labels)
                        (metric-sample before name labels))))
              ;; the gate counter moved, tenant-labelled, by exactly what the
              ;; gate's own vector did
              (is (plusp (moved "fhirabend_validation_total" tenant-label)))
              (is (= (- gates-after gates-before)
                     (moved "fhirabend_validation_total")))
              ;; the histogram counted the same trips
              (is (= (moved "fhirabend_validation_total" tenant-label)
                     (moved "fhirabend_validation_duration_seconds_count"
                            tenant-label)))
              (is (plusp (moved "fhirabend_validation_duration_seconds_bucket"
                                (append tenant-label
                                        (list (cons "le" "+Inf")))))))
            ;; terminology: the compile filled both gauges for this tenant
            (is (plusp (metric-sample after "fhirabend_terminology_concepts"
                                      tenant-label)))
            (is (plusp (metric-sample after
                                      "fhirabend_terminology_compile_seconds"
                                      tenant-label)))
            ;; the pool: both states present, and within the ceiling where one
            ;; is set (unbounded here, so the gauge is 0)
            (is (= 2 (length (metric-series
                              after "fhirabend_db_pool_connections"))))
            (let ((busy (metric-sample after "fhirabend_db_pool_connections"
                                       '(("state" . "busy"))))
                  (idle (metric-sample after "fhirabend_db_pool_connections"
                                       '(("state" . "idle"))))
                  (ceiling (metric-sample after
                                          "fhirabend_db_pool_max_connections")))
              (is (plusp idle))
              (is (or (zerop ceiling) (<= (+ busy idle) ceiling))))
            ;; the workers: what ENSURE-SERVER let START default to
            (is (= 4 (metric-sample after "fhirabend_workers")))
            ;; the auto-indexer: a gauge per tenant, zero or more
            (is (metric-series after "fhirabend_autoindex_indexes"))
            ;; the engine's counters against its own vector; the scrape is
            ;; older than the read, so it cannot be ahead
            (is (= 10 (length fhirabend::*workflow-metric-names*)))
            (loop for name across fhirabend::*workflow-metric-names*
                  for index from 0
                  do (is (<= (metric-sample
                              after (format nil "fhirabend_workflow_~a_total"
                                            name))
                             (svref fhirabend::*workflow-stats* index))))
            ;; the workflow suite ran before this file, so the engine has
            ;; processed events
            (is (plusp (metric-sample
                        after "fhirabend_workflow_events_processed_total"))))))))

(deftest test-metrics-scrape-is-not-queued ()
  (if (not (db-available-p))
      (warn "fhirabend metrics test SKIPPED - PostgreSQL not reachable")
      (progn
        (ensure-server)
        (let ((gate (sb-thread:make-semaphore))
              (blocked (round (metric-sample (scrape) "fhirabend_workers")))
              (original (fdefinition 'fhirabend::%interaction-route))
              (threads '()))
          (unwind-protect
               (progn
                 (setf (fdefinition 'fhirabend::%interaction-route)
                       (lambda (&rest arguments)
                         (sb-thread:wait-on-semaphore gate :timeout 30)
                         (apply original arguments)))
                 (dotimes (i blocked)
                   (push (sb-thread:make-thread
                          (lambda () (curl-rest "GET" "/fhir/metadata")))
                         threads))
                 ;; long enough for all of them to be on a worker, inside the block
                 (sleep 2)
                 (let ((start (get-internal-real-time)))
                   (multiple-value-bind (samples status) (scrape)
                     (is (= 200 status))
                     ;; the exposition shows every worker holding an unanswered
                     ;; request
                     (is (= blocked
                            (round (metric-sample
                                    samples
                                    "fhirabend_http_requests_in_flight"))))
                     (is (< (/ (- (get-internal-real-time) start)
                               internal-time-units-per-second)
                            5)))))
            (setf (fdefinition 'fhirabend::%interaction-route) original)
            (sb-thread:signal-semaphore gate (length threads))
            (mapc #'sb-thread:join-thread threads))))))
