;;; SPDX-FileCopyrightText: © 2024 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:fhirabend/test)

(in-suite fhirabend-tests)

(defvar *test-keys* nil)

(defun %test-keys ()
  (or *test-keys*
      (setf *test-keys*
            (multiple-value-bind (private public) (cl-sesame:generate-rsa-key)
              (cons private public)))))

(defun %write-test-jwks ()
  (let ((path (merge-pathnames "fhirabend-test-jwks.json"
                               (uiop:temporary-directory))))
    (with-open-file (s path :direction :output :if-exists :supersede)
      (write-string (cl-sesame:json-string
                     (cl-sesame:jwks (list (cons "test-k1" (cdr (%test-keys))))))
                    s))
    (format nil "file://~a" (namestring path))))

(defun %mint-jwt (&key scope patient (exp-offset 3600)
                       (issuer "https://as.test.example")
                       (audience "fhirabend-test") (kid "test-k1"))
  (let ((now (cl-sesame:now)))
    (cl-sesame:encode-jwt
     (append (list (cons "iss" issuer)
                   (cons "aud" audience)
                   (cons "exp" (+ now exp-offset)))
             (when scope (list (cons "scope" scope)))
             (when patient (list (cons "patient" patient))))
     (car (%test-keys))
     :kid kid)))

(defun %forge-unsigned (patient)
  (format nil "~a.~a."
          (cl-sesame:base64url-encode
           (cl-sesame:json-octets '(("alg" . "none") ("typ" . "JWT"))))
          (cl-sesame:base64url-encode
           (cl-sesame:json-octets
            (list (cons "iss" "https://as.test.example")
                  (cons "aud" "fhirabend-test")
                  (cons "exp" (+ (cl-sesame:now) 3600))
                  (cons "scope" "patient/Patient.rs")
                  (cons "patient" patient))))))

(defun %tamper (token)
  (let* ((dot (position #\. token))
         (second (position #\. token :start (1+ dot))))
    (format nil "~a.~a~a" (subseq token 0 dot)
            (concatenate 'string (subseq token (1+ dot) second) "x")
            (subseq token second))))

(defun %install-test-auth ()
  (let ((auth (make-hash-table :test #'equal))
        (tenant (gethash fhirabend::*default-tenant-name*
                         fhirabend::*tenants*)))
    (setf (gethash "issuer" auth) "https://as.test.example"
          (gethash "jwksUri" auth) (%write-test-jwks)
          (gethash "audience" auth) "fhirabend-test"
          (gethash "authorizationEndpoint" auth)
          "https://as.test.example/authorize"
          (gethash "tokenEndpoint" auth)
          "https://as.test.example/token"
          (gethash "corsOrigins" auth)
          (vector "https://app.test.example")
          (fhirabend::tenant-auth tenant) auth)
    auth))

(deftest test-end-to-end-smart-jwt ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED — PostgreSQL not reachable")
      (progn
        (ensure-server)
        (%install-test-auth)
        (let ((in-id (create-patient "Smartalpha"))
              (out-id (create-patient "Smartbeta")))
          (setf fhirabend:*rbac* t)
          (unwind-protect
               (progn
                 ;; patient-scoped JWT: own compartment readable,
                 ;; the other patient scope-missed (404)
                 (let ((token (%mint-jwt
                               :scope "patient/Patient.rs"
                               :patient in-id)))
                   (is (= 200 (curl-rest
                               "GET" (format nil "/fhir/Patient/~a"
                                             in-id)
                               nil (rbac-auth token))))
                   ;; second request rides the cached plan
                   (is (= 200 (curl-rest
                               "GET" (format nil "/fhir/Patient/~a"
                                             in-id)
                               nil (rbac-auth token))))
                   (is (= 404 (curl-rest
                               "GET" (format nil "/fhir/Patient/~a"
                                             out-id)
                               nil (rbac-auth token))))
                   ;; scope does not grant writes
                   (is (= 403 (curl-rest
                               "POST" "/fhir/Patient"
                               "{\"resourceType\":\"Patient\"}"
                               (rbac-auth token)))))
                 ;; expired -> 401 (skew-proof: an hour past)
                 (is (= 401 (curl-rest
                             "GET" (format nil "/fhir/Patient/~a"
                                           in-id)
                             nil (rbac-auth
                                  (%mint-jwt
                                   :scope "patient/Patient.rs"
                                   :patient in-id
                                   :exp-offset -3600)))))
                 ;; wrong issuer, wrong audience, tampered payload,
                 ;; unknown kid, non-RS256 -> all 401
                 (dolist (bad (list (%mint-jwt
                                     :scope "patient/Patient.rs"
                                     :patient in-id
                                     :issuer "https://evil.example")
                                    (%mint-jwt
                                     :scope "patient/Patient.rs"
                                     :patient in-id
                                     :audience "someone-else")
                                    (%mint-jwt
                                     :scope "patient/Patient.rs"
                                     :patient in-id
                                     :kid "no-such-kid")
                                    (%forge-unsigned in-id)))
                   (is (= 401 (curl-rest
                               "GET" (format nil "/fhir/Patient/~a"
                                             in-id)
                               nil (rbac-auth bad)))))
                 (let ((tampered (%tamper
                                  (%mint-jwt :scope "patient/Patient.rs"
                                             :patient in-id))))
                   (is (= 401 (curl-rest
                               "GET" (format nil "/fhir/Patient/~a"
                                             in-id)
                               nil (rbac-auth tampered))))))
            (setf fhirabend:*rbac* nil))))))

(deftest test-end-to-end-smart-discovery-cors ()
  (if (not (db-available-p))
      (warn "fhirabend end-to-end tests SKIPPED — PostgreSQL not reachable")
      (progn
        (ensure-server)
        (%install-test-auth)
        ;; discovery document from the injected config
        (multiple-value-bind (status body)
            (curl-rest "GET" "/fhir/.well-known/smart-configuration")
          (is (= 200 status))
          (is (search "\"authorization_endpoint\":\"https://as.test.example/authorize\"" body))
          (is (search "launch-standalone" body))
          (is (search "\"S256\"" body)))
        ;; preflight from an allowlisted origin
        (multiple-value-bind (status body headers)
            (curl-rest "OPTIONS" "/fhir/Patient" nil
                       '("Origin: https://app.test.example"))
          (declare (ignore body))
          (is (= 204 status))
          (is (search "Access-Control-Allow-Origin: https://app.test.example"
                      headers))
          (is (search "Access-Control-Allow-Headers: Authorization"
                      headers))
          ;; exactly once: browsers reject a duplicated Allow-Origin header
          (is (= 1 (let ((count 0) (start 0))
                     (loop for pos = (search "Access-Control-Allow-Origin"
                                             headers :start2 start)
                           while pos
                           do (incf count) (setf start (1+ pos)))
                     count))))
        ;; simple request: headers echoed; errors carry them too
        (multiple-value-bind (status body headers)
            (curl-rest "GET" "/fhir/Patient/not-a-uuid" nil
                       '("Origin: https://app.test.example"))
          (declare (ignore body))
          (is (/= 200 status))
          (is (search "Access-Control-Allow-Origin: https://app.test.example"
                      headers)))
        ;; unlisted origin: no CORS headers at all
        (multiple-value-bind (status body headers)
            (curl-rest "GET" "/fhir/Patient?_count=1" nil
                       '("Origin: https://elsewhere.example"))
          (declare (ignore body))
          (is (= 200 status))
          (is (not (search "Access-Control-Allow-Origin" headers)))))))
