;;; SPDX-FileCopyrightText: © 2023 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(defpackage #:schematicl-jsonschema/test
  (:use #:cl #:hu.dwim.stefil)
  (:local-nicknames (#:tape #:schematicl-tape)
                    (#:jsonschema #:schematicl-jsonschema))
  (:export #:run-tests))

(in-package #:schematicl-jsonschema/test)

(defsuite* schematicl-tests)

(defun run-tests ()
  "Run every test and signal an error when one fails."
  (let ((result (without-debugging (schematicl-tests))))
    (format t "~&~a~%" result)
    (map nil (lambda (failure) (format t "~&~a~%" failure))
         (hu.dwim.stefil::failure-descriptions-of result))
    (unless (zerop (length (hu.dwim.stefil::failure-descriptions-of result)))
      (error "test suite failed: ~a" result))
    result))

(defun compile-checked (lambda-expression)
  "Compile LAMBDA-EXPRESSION with full run-time checks."
  (tape:compile-validator lambda-expression :variant :checked))
