;;;; SPDX-License-Identifier: AGPL-3.0-or-later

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

(defun schema-error (location control &rest arguments)
  (error 'schema-error :message (apply #'format nil control arguments)
                       :location location))

(define-condition validation-error (error)
  ()
  (:documentation "Signalled when a validation cannot reach a verdict."))

(define-condition recursion-limit-exceeded (validation-error)
  ()
  (:report "The references of the schema recurse without consuming the
instance.")
  (:documentation "Signalled when the references of a schema recurse
more than a fixed number of times without descending into the
instance."))

(defconstant +recursion-limit+ 1000
  "How many references may be followed without descending into the
instance.")
