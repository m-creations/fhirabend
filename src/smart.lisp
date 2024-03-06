;;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:fhirabend)

(defconstant +unix-epoch-universal+ 2208988800)

(defparameter *jwt-clock-skew* 60)

(defun %base64url-decode (string)
  (let* ((len (length string))
         (out (make-array (floor (* len 3) 4)
                          :element-type '(unsigned-byte 8)
                          :fill-pointer 0))
         (acc 0) (bits 0))
    (flet ((value (ch)
             (cond ((char<= #\A ch #\Z) (- (char-code ch) 65))
                   ((char<= #\a ch #\z) (+ 26 (- (char-code ch) 97)))
                   ((char<= #\0 ch #\9) (+ 52 (- (char-code ch) 48)))
                   ((char= ch #\-) 62)
                   ((char= ch #\_) 63)
                   (t nil))))
      (loop for ch across string
            for v = (value ch)
            do (unless v (return-from %base64url-decode nil))
               (setf acc (logior (ash acc 6) v))
               (incf bits 6)
               (when (>= bits 8)
                 (decf bits 8)
                 (vector-push (ldb (byte 8 bits) acc) out))))
    (coerce out '(simple-array (unsigned-byte 8) (*)))))

(defun %base64url-integer (string)
  (let ((octets (%base64url-decode string)))
    (when octets
      (reduce (lambda (acc octet) (+ (ash acc 8) octet))
              octets :initial-value 0))))

(defvar *jwks-cache* (make-hash-table :test #'equal))

(defvar *jwks-lock* (sb-thread:make-mutex :name "fhirabend-jwks"))

(defun %fetch-jwks (uri)
  (let* ((body (with-output-to-string (s)
                 (uiop:run-program
                  (list "curl" "-sf" "--max-time" "5" uri)
                  :output s)))
         (doc (jaysimd:parse body))
         (table (make-hash-table :test #'equal)))
    (loop for key across (or (gethash "keys" doc) #())
          do (when (and (equal "RSA" (gethash "kty" key))
                        (gethash "kid" key))
               (let ((n (%base64url-integer (gethash "n" key)))
                     (e (%base64url-integer (gethash "e" key))))
                 (when (and n e)
                   (setf (gethash (gethash "kid" key) table)
                         (cons n e))))))
    table))

(defun %jwks-key (uri kid &key refresh)
  (flet ((lookup ()
           (let ((keys (gethash uri *jwks-cache*)))
             (and keys (gethash kid keys)))))
    (sb-thread:with-mutex (*jwks-lock*)
      (or (and (not refresh) (lookup))
          (progn (setf (gethash uri *jwks-cache*) (%fetch-jwks uri))
                 (lookup))))))

(defparameter +sha256-digest-info+
  #(#x30 #x31 #x30 #x0d #x06 #x09 #x60 #x86 #x48 #x01 #x65
    #x03 #x04 #x02 #x01 #x05 #x00 #x04 #x20))

(defun %expt-mod (base exponent modulus)
  (loop with result = 1
        with b = (mod base modulus)
        for e = exponent then (ash e -1)
        while (plusp e)
        do (when (oddp e) (setf result (mod (* result b) modulus)))
           (setf b (mod (* b b) modulus))
        finally (return result)))

(defun %rs256-verify (n e signature signed-octets)
  (let* ((k (ceiling (integer-length n) 8))
         (sig-int (reduce (lambda (acc octet) (+ (ash acc 8) octet))
                          signature :initial-value 0))
         (em (%expt-mod sig-int e n))
         (hash (ironclad:digest-sequence :sha256 signed-octets))
         (padding (- k 3 (length +sha256-digest-info+) (length hash)))
         ;; expected EM = 0x00 0x01 FF..FF 0x00 || DigestInfo || hash
         ;; (the leading 0x00 vanishes in integer form)
         (expected 1))
    (loop repeat padding
          do (setf expected (logior (ash expected 8) #xff)))
    (setf expected (ash expected 8))    ; the 0x00 separator
    (loop for octet across +sha256-digest-info+
          do (setf expected (logior (ash expected 8) octet)))
    (loop for octet across hash
          do (setf expected (logior (ash expected 8) octet)))
    (and (= (length signature) k)
         (plusp padding)
         (= em expected))))

(defun %jwt-decode-part (part)
  (let ((octets (%base64url-decode part)))
    (when octets
      (ignore-errors
       (jaysimd:parse (sb-ext:octets-to-string
                       octets :external-format :utf-8))))))

(defun %jwt-shaped-p (token)
  (= 2 (count #\. token)))

(defun %validate-jwt (token auth)
  (destructuring-bind (&optional header-b64 payload-b64 sig-b64)
      (%split-string token #\.)
    (when (and header-b64 payload-b64 sig-b64)
      (let ((header (%jwt-decode-part header-b64))
            (payload (%jwt-decode-part payload-b64))
            (signature (%base64url-decode sig-b64)))
        (when (and header payload signature
                   (equal "RS256" (gethash "alg" header)))
          (let* ((kid (gethash "kid" header))
                 (uri (gethash "jwksUri" auth))
                 (key (and kid uri
                           (or (%jwks-key uri kid)
                               ;; key rotation: one refetch
                               (%jwks-key uri kid :refresh t)))))
            (when (and key
                       (%rs256-verify
                        (car key) (cdr key) signature
                        (sb-ext:string-to-octets
                         (format nil "~a.~a" header-b64 payload-b64)
                         :external-format :ascii))
                       (equal (gethash "iss" payload)
                              (gethash "issuer" auth))
                       (%aud-matches-p (gethash "aud" payload)
                                       (or (gethash "audience" auth)
                                           *public-url*))
                       (%time-window-p payload))
              payload)))))))

(defun %aud-matches-p (aud expected)
  (cond ((stringp aud) (equal aud expected))
        ((vectorp aud) (find expected aud :test #'equal))
        (t nil)))

(defun %time-window-p (payload)
  (let ((now (- (get-universal-time) +unix-epoch-universal+))
        (exp (gethash "exp" payload))
        (nbf (gethash "nbf" payload)))
    (and (integerp exp)
         (< now (+ exp *jwt-clock-skew*))
         (or (null nbf)
             (and (integerp nbf) (>= (+ now *jwt-clock-skew*) nbf))))))

(defun %jwt-sweep (tenant)
  (let ((now (get-universal-time))
        (meta (tenant-jwt-meta tenant)))
    (loop for token being the hash-keys of meta
            using (hash-value record)
          when (< (car record) now)
            do (let ((roles (gethash token (tenant-rbac-tokens tenant))))
                 (remhash token meta)
                 (remhash token (tenant-rbac-tokens tenant))
                 (dolist (role roles)
                   (remhash role (tenant-rbac-roles tenant))
                   (loop for key being the hash-keys
                           of (tenant-rbac-plans tenant)
                         when (equal (first key) role)
                           do (remhash key (tenant-rbac-plans tenant))))))))

(defun %resolve-jwt (token)
  (let ((auth (and *tenant* (tenant-auth *tenant*))))
    (when (and auth (%jwt-shaped-p token))
      (let ((payload (%validate-jwt token auth)))
        (when payload
          (let* ((tenant *tenant*)
                 (hash (ironclad:byte-array-to-hex-string
                        (ironclad:digest-sequence
                         :sha256 (sb-ext:string-to-octets token))))
                 (role (format nil "jwt:~a" (subseq hash 0 16)))
                 (patient (gethash "patient" payload))
                 (grants (smart-scope-grants
                          (or (gethash "scope" payload) "")
                          :patient patient))
                 (exp-universal (+ (gethash "exp" payload)
                                   +unix-epoch-universal+)))
            (sb-thread:with-mutex (*rbac-lock*)
              (%jwt-sweep tenant)
              (setf (gethash role (tenant-rbac-roles tenant)) grants
                    (gethash token (tenant-rbac-tokens tenant))
                    (list role)
                    (gethash token (tenant-jwt-meta tenant))
                    (cons exp-universal patient)))
            (list role)))))))

(defun %jwt-launch-patient (token)
  (let ((record (and token *tenant*
                     (gethash token (tenant-jwt-meta *tenant*)))))
    (cdr record)))

(setf *jwt-resolver* #'%resolve-jwt)

(defun %smart-configuration ()
  (let ((auth (tenant-auth *tenant*)))
    (unless auth
      (fhir-error 404 "no authorisation server is configured for ~
                       this tenant"))
    (list :status 200 :reason "OK"
          :headers '(("Content-Type" . "application/json"))
          :body (format nil
                        "{\"issuer\":~s,~
                          \"authorization_endpoint\":~s,~
                          \"token_endpoint\":~s,~
                          \"jwks_uri\":~s,~
                          \"grant_types_supported\":[\"authorization_code\"],~
                          \"code_challenge_methods_supported\":[\"S256\"],~
                          \"capabilities\":[\"launch-standalone\",~
                          \"client-public\",~
                          \"client-confidential-symmetric\",~
                          \"context-standalone-patient\",~
                          \"permission-v1\",\"permission-v2\"]}"
                        (%json-escape (gethash "issuer" auth ""))
                        (%json-escape
                         (gethash "authorizationEndpoint" auth ""))
                        (%json-escape (gethash "tokenEndpoint" auth ""))
                        (%json-escape (gethash "jwksUri" auth ""))))))

(defun %cors-headers (origin &key preflight)
  (let* ((auth (and *tenant* (tenant-auth *tenant*)))
         (origins (and auth (gethash "corsOrigins" auth))))
    (when (and origin origins
               (find origin origins :test #'equal))
      (append
       (list (cons "Access-Control-Allow-Origin" origin)
             (cons "Vary" "Origin"))
       (if preflight
           (list (cons "Access-Control-Allow-Methods"
                       "GET, POST, PUT, DELETE, OPTIONS")
                 (cons "Access-Control-Allow-Headers"
                       "Authorization, Content-Type, Prefer, If-Match")
                 (cons "Access-Control-Max-Age" "86400"))
           (list (cons "Access-Control-Expose-Headers"
                       "Location, ETag")))))))
