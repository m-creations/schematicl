;;; SPDX-FileCopyrightText: © 2023 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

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

(defvar *file-form*)

(defmacro file-form ()
  *file-form*)

(defun compile-validator-file (form output &key (variant :fast)
                                                (constraint-propagation t))
  "Compile FORM as the one top-level form of the compiled file OUTPUT, a
pathname, and return OUTPUT; loading the file evaluates FORM. VARIANT
and CONSTRAINT-PROPAGATION as for COMPILE-VALIDATOR. A file beside
OUTPUT with the type lisp is written and deleted."
  (let ((source (make-pathname :type "lisp" :defaults output))
        (sb-c::*policy-min*
          (ecase variant
            (:fast sb-c::*policy-min*)
            (:checked (sb-c::process-optimize-decl '(optimize (safety 3))
                                                   sb-c::*policy-min*))))
        (sb-c::*constraint-propagate* constraint-propagation)
        (*file-form* form))
    (with-open-file (stream source :direction :output :if-exists :supersede)
      (write-string "(schematicl-tape::file-form)" stream))
    (unwind-protect
         (multiple-value-bind (file warnings-p failure-p)
             (handler-bind ((sb-ext:compiler-note #'muffle-warning))
               (let ((*compile-verbose* nil) (*compile-print* nil))
                 (compile-file source :output-file output)))
           (declare (ignore warnings-p))
           (when (or failure-p (null file))
             (error "The validator form failed to compile."))
           output)
      (delete-file source))))
