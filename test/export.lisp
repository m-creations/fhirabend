;;; SPDX-FileCopyrightText: © 2024 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:fhirabend/test)

(in-suite fhirabend-tests)
(deftest test-end-to-end-export ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED — PostgreSQL not reachable")
      (progn
        (ensure-server)
        (create-patient "Exportfam")
        (multiple-value-bind (status body headers)
            (curl-rest "GET" "/fhir/$export?_type=Patient")
          (declare (ignore body))
          (is (= 202 status))
          (let* ((marker "Content-Location: ")
                 (start (+ (search marker headers) (length marker)))
                 (url (subseq headers start
                              (position #\Return headers :start start)))
                 (path (subseq url (search "/fhir" url))))
            ;; poll until complete (bounded)
            (loop repeat 50
                  do (multiple-value-bind (status body) (curl-rest "GET" path)
                       (when (= 200 status)
                         (is (search "\"requiresAccessToken\":false" body))
                         (is (search "\"type\":\"Patient\"" body))
                         ;; download and check NDJSON shape
                         (let* ((furl (fetch-json-string "url" body))
                                (fpath (subseq furl (search "/fhir" furl))))
                           (multiple-value-bind (status ndjson headers)
                               (curl-rest "GET" fpath)
                             (is (= 200 status))
                             (is (search "application/fhir+ndjson" headers))
                             (is (search "\"resourceType\": \"Patient\"" ndjson))
                             ;; every line starts a JSON object
                             (is (char= #\{ (char ndjson 0)))))
                         (return))
                       (is (= 202 status))
                       (sleep 0.2))
                  finally (is nil "export did not complete in time")))
          ;; cancel flow: second job, delete, then 404
          (multiple-value-bind (status body headers)
              (curl-rest "GET" "/fhir/$export?_type=Patient")
            (declare (ignore status body))
            (let* ((marker "Content-Location: ")
                   (start (+ (search marker headers) (length marker)))
                   (url (subseq headers start
                                (position #\Return headers :start start)))
                   (path (subseq url (search "/fhir" url))))
              (is (= 202 (curl-rest "DELETE" path)))
              (is (= 404 (curl-rest "GET" path)))))
          ;; parameter validation
          (is (= 400 (curl-rest "GET" "/fhir/$export?_type=Nope")))
          (is (= 400 (curl-rest "GET" "/fhir/$export?_since=bad'quote")))))))

(defun export-and-fetch (kickoff-path file-type)
  (multiple-value-bind (status body headers)
      (curl-rest "GET" kickoff-path)
    (declare (ignore body))
    (when (= 202 status)
      (let* ((marker "Content-Location: ")
             (start (+ (search marker headers) (length marker)))
             (url (subseq headers start
                          (position #\Return headers :start start)))
             (path (subseq url (search "/fhir" url))))
        (loop repeat 50
              do (multiple-value-bind (status body) (curl-rest "GET" path)
                   (when (= 200 status)
                     (let ((pos (search (format nil "/~a.ndjson" file-type)
                                        body)))
                       (unless pos (return nil))
                       (let* ((ustart (1+ (position #\" body :end pos
                                                    :from-end t)))
                              (uend (position #\" body :start pos))
                              (furl (subseq body ustart uend)))
                         (return (nth-value
                                  1 (curl-rest
                                     "GET" (subseq furl
                                                   (search "/fhir" furl)))))))))
                 (sleep 0.2))))))

(deftest test-end-to-end-export-escaping ()
  ;; a resource whose jsonb text contains backslashes must export
  ;; byte-identical to the database's j::text
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED — PostgreSQL not reachable")
      (progn
        (ensure-server)
        (multiple-value-bind (status body)
            (post-string "{\"resourceType\":\"Patient\",\"name\":[{\"family\":\"Tri\\\"cky\\\\Back\"}]}")
          (is (= 201 status))
          (let* ((id (fetch-json-string "id" body))
                 (db-text (postmodern:with-connection fhirabend:*db-spec*
                            (postmodern:query
                             "SELECT j::text FROM r4.patient WHERE id = $1::uuid"
                             id :single)))
                 (ndjson (export-and-fetch "/fhir/$export?_type=Patient"
                                           "Patient")))
            (is (find #\\ db-text))     ; the fixture really contains escapes
            (is (stringp ndjson))
            (let* ((pos (search id ndjson))
                   (line-start (1+ (or (position #\Newline ndjson
                                                 :end pos :from-end t)
                                       -1)))
                   (line-end (position #\Newline ndjson :start pos))
                   (line (subseq ndjson line-start line-end)))
              (is (string= db-text line)
                  "exported line differs from j::text — COPY escaping leaked in")))))))
