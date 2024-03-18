;;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:fhirabend/test)

(in-suite fhirabend-tests)

(defun %b64url (octets)
  (let ((chars "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_")
        (out (make-string-output-stream))
        (acc 0) (bits 0))
    (loop for o across octets
          do (setf acc (logior (ash acc 8) o))
             (incf bits 8)
             (loop while (>= bits 6)
                   do (decf bits 6)
                      (write-char (char chars (ldb (byte 6 bits) acc))
                                  out)))
    (when (plusp bits)
      (write-char (char chars (ldb (byte 6 0) (ash acc (- 6 bits))))
                  out))
    (get-output-stream-string out)))

(defvar *jwt-keys* nil)

(defun %jwt-keys ()
  (or *jwt-keys*
      (setf *jwt-keys*
            (multiple-value-bind (priv pub)
                (ironclad:generate-key-pair :rsa :num-bits 2048)
              (destructuring-bind (&key n e &allow-other-keys)
                  (ironclad:destructure-public-key pub)
                (destructuring-bind (&key d &allow-other-keys)
                    (ironclad:destructure-private-key priv)
                  (list n e d)))))))

(defun %write-test-jwks ()
  (destructuring-bind (n e d) (%jwt-keys)
    (declare (ignore d))
    (let ((path (merge-pathnames "fhirabend-test-jwks.json"
                                 (uiop:temporary-directory))))
      (with-open-file (s path :direction :output
                              :if-exists :supersede)
        (format s "{\"keys\":[{\"kty\":\"RSA\",\"kid\":\"test-k1\",~
                    \"n\":~s,\"e\":~s}]}"
                (%b64url (ironclad:integer-to-octets n))
                (%b64url (ironclad:integer-to-octets e))))
      (format nil "file://~a" (namestring path)))))

(defun %mint-jwt (&key scope patient (exp-offset 3600)
                       (issuer "https://as.test.example")
                       (audience "fhirabend-test") (kid "test-k1")
                       (alg "RS256"))
  (destructuring-bind (n e d) (%jwt-keys)
    (declare (ignore e))
    (let* ((now (- (get-universal-time)
                   fhirabend::+unix-epoch-universal+))
           (header (format nil "{\"alg\":~s,\"kid\":~s}" alg kid))
           (payload
             (format nil "{\"iss\":~s,\"aud\":~s,\"exp\":~d~
                          ~@[,\"scope\":~s~]~@[,\"patient\":~s~]}"
                     issuer audience (+ now exp-offset)
                     scope patient))
           (hb (%b64url (sb-ext:string-to-octets header)))
           (pb (%b64url (sb-ext:string-to-octets payload)))
           (input (sb-ext:string-to-octets
                   (format nil "~a.~a" hb pb)
                   :external-format :ascii))
           (hash (ironclad:digest-sequence :sha256 input))
           (k (ceiling (integer-length n) 8))
           (em 1))
      (loop repeat (- k 3 (length fhirabend::+sha256-digest-info+)
                      (length hash))
            do (setf em (logior (ash em 8) #xff)))
      (setf em (ash em 8))
      (loop for o across fhirabend::+sha256-digest-info+
            do (setf em (logior (ash em 8) o)))
      (loop for o across hash
            do (setf em (logior (ash em 8) o)))
      (let* ((sig-int (fhirabend::%expt-mod em d n))
             (sig (make-array k :element-type '(unsigned-byte 8))))
        (loop for i from 0 below k
              do (setf (aref sig i)
                       (ldb (byte 8 (* 8 (- k 1 i))) sig-int)))
        (format nil "~a.~a.~a" hb pb (%b64url sig))))))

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
                                    (%mint-jwt
                                     :scope "patient/Patient.rs"
                                     :patient in-id :alg "none")))
                   (is (= 401 (curl-rest
                               "GET" (format nil "/fhir/Patient/~a"
                                             in-id)
                               nil (rbac-auth bad)))))
                 (let* ((token (%mint-jwt :scope "patient/Patient.rs"
                                          :patient in-id))
                        (dot (position #\. token))
                        (tampered
                          (format nil "~aA~a"
                                  (subseq token 0 (1+ dot))
                                  (subseq token (1+ dot)))))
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
