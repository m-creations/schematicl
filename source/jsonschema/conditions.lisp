;;; SPDX-FileCopyrightText: © 2023 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:schematicl-jsonschema)

(define-condition schema-error (error)
  ((message :initarg :message :reader schema-error-message
            :documentation "What is wrong, as a string.")
   (location :initarg :location :initform nil :reader schema-error-location
             :documentation "The URI of the offending subschema with its
JSON Pointer as fragment, or NIL when no place is known."))
  (:report (lambda (condition stream)
             (format stream "~a~@[ (at ~a)~]"
                     (schema-error-message condition)
                     (schema-error-location condition))))
  (:documentation "Signalled when a schema cannot be compiled: an unknown
dialect, an unresolvable reference, a malformed keyword value."))

(setf (documentation 'schema-error-message 'function)
      "What is wrong with the schema, as a string."
      (documentation 'schema-error-location 'function)
      "The URI of the offending subschema with its JSON Pointer as
fragment, or NIL when no place is known.")

(defun schema-error (location control &rest arguments)
  (error 'schema-error :message (apply #'format nil control arguments)
                       :location location))

(define-condition validation-error (error)
  ()
  (:documentation "Signalled when a validation cannot reach a verdict."))

(define-condition recursion-limit-exceeded (validation-error)
  ()
  (:report "The schema recurses without consuming the instance.")
  (:documentation "Signalled when a validation applies more than a fixed
number of nested subschemas to one value without descending into it,
as a schema does whose references form a cycle that consumes nothing."))

(defconstant +recursion-limit+ 1000
  "How many subschemas may be nested on one value.")
