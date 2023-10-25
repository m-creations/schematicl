;;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:schematicl-tape)

(deftype words ()
  "The word vector of a tape."
  '(simple-array (unsigned-byte 64) (*)))

(deftype octets ()
  "The byte buffer of a tape."
  'jaysimd:octet-vector)

(deftype word ()
  "One tape word."
  '(unsigned-byte 64))

(deftype index ()
  "A position in the word vector."
  '(unsigned-byte 32))

(deftype offset ()
  "A position in the byte buffer."
  '(unsigned-byte 48))

(defun validator-declarations (words strings index)
  "The DECLARE form for a validator function whose parameters WORDS,
STRINGS and INDEX (symbols) are the word vector, the byte buffer and the
position of the value."
  `(declare (type words ,words)
            (type octets ,strings)
            (type index ,index)
            (ignorable ,words ,strings ,index)
            (optimize (speed 3) (safety 0) (debug 0))))

(defmacro validator-lambda ((words strings index) &body body)
  "A function with the calling convention of compiled validators: it
receives the word vector, the byte buffer and the position of a value
and returns true when the value is valid."
  `(lambda (,words ,strings ,index)
     ,(validator-declarations words strings index)
     ,@body))

(defun compile-validator (lambda-expression
                         &key (variant :fast) (constraint-propagation t))
  "Compile LAMBDA-EXPRESSION and return the function. VARIANT :FAST
compiles as written; :CHECKED compiles with full run-time checks, also
inside the accessors of this package. Without CONSTRAINT-PROPAGATION
the compiler skips that pass, which makes large forms compile several
times faster and in a fraction of the memory."
  (let ((sb-c::*policy-min*
          (ecase variant
            (:fast sb-c::*policy-min*)
            (:checked (sb-c::process-optimize-decl '(optimize (safety 3))
                                                   sb-c::*policy-min*))))
        (sb-c::*constraint-propagate* constraint-propagation))
    (multiple-value-bind (function warnings-p failure-p)
        (handler-bind ((sb-ext:compiler-note #'muffle-warning))
          (compile nil lambda-expression))
      (declare (ignore warnings-p))
      (when failure-p
        (error "The validator form failed to compile."))
      function)))
