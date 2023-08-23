;;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:fhirabend/test)

(defsuite* (fhirabend-tests))

(defun run-tests ()
  (let ((result (without-debugging (fhirabend-tests))))
    (format t "~&~a~%" result)
    (unless (zerop (length (hu.dwim.stefil::failure-descriptions-of result)))
      (error "fhirabend test suite failed: ~a" result))
    result))
