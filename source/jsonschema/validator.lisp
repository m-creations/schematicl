;;; SPDX-FileCopyrightText: © 2023 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:schematicl-jsonschema)

(defstruct (validator (:constructor %make-validator (function &optional units))
                      (:copier nil))
  "A compiled schema, made by COMPILE-SCHEMA. It may be used by several
threads at once."
  (function (error "missing") :type function)
  (units nil))

(setf (documentation 'validator-p 'function)
      "True when the argument is a compiled validator.")

(declaim (ftype (function (validator t) boolean) validate))

(defun validate (validator instance)
  "True when INSTANCE conforms to the schema that VALIDATOR was compiled
from. INSTANCE is a jaysimd document or a jaysimd tape. Changes recorded
through the write accessors of a document are not seen."
  (declare (optimize (speed 3)))
  (let ((tape (etypecase instance
                (jaysimd:tape instance)
                (jaysimd:document (jaysimd:document-tape instance)))))
    (and (funcall (validator-function validator)
                  (jaysimd:tape-words tape)
                  (jaysimd:tape-strings tape)
                  1)
         t)))
