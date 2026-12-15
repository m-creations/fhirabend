;;; SPDX-FileCopyrightText: © 2023 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:fhirabend/test)

(defsuite* (fhirabend-tests))

(defun run-tests ()
  (let* ((result (without-debugging (fhirabend-tests)))
         (failures (coerce (hu.dwim.stefil::failure-descriptions-of result)
                           'list)))
    (format t "~&~a~%" result)
    ;; the summary counts failures without naming them
    (dolist (failure failures)
      (format t "~&~%--- failure ---~%")
      (describe failure *standard-output*))
    (when failures
      (error "fhirabend test suite failed: ~a" result))
    result))
