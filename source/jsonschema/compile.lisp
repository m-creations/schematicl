;;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:schematicl-jsonschema)

(defvar *schema-resolver*
  (lambda (uri)
    (declare (ignore uri))
    nil)
  "A function of one argument, an absolute URI without fragment as a
string, that returns the schema document at that URI or NIL when it is
unknown. The document may be JSON text as a string or a vector of bytes,
a pathname, a jaysimd document or a jaysimd tape. The function is called
for references that leave the schema being compiled; the library itself
opens no network connection. The metaschemas of the supported dialects
are known without it.")

(defun interpreter-validator (raw default-dialect resolver)
  "A validator that interprets the schema RAW, a value tree."
  (let ((root (load-schema raw default-dialect resolver)))
    (%make-validator
     (lambda (words strings index)
       (interpret root (read-value words strings index))))))

(defun compile-schema (schema &key (default-dialect :draft2020-12)
                                   (resolver *schema-resolver*))
  "Compile SCHEMA and return a validator for it. SCHEMA is JSON text as
a string or a vector of bytes, a pathname, a jaysimd document or a
jaysimd tape. DEFAULT-DIALECT applies where the schema does not name
its dialect with $schema; it is one of :DRAFT4, :DRAFT6, :DRAFT7,
:DRAFT2019-09 and :DRAFT2020-12. RESOLVER is called as described for
*SCHEMA-RESOLVER*. Signals SCHEMA-ERROR when the schema cannot be
compiled."
  (interpreter-validator (parse-json schema nil) default-dialect resolver))
