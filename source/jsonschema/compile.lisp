;;; SPDX-FileCopyrightText: © 2023 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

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

(defun schema-term (root context)
  "The term of the normal form for the schema node ROOT, or NIL when
the schema is not compiled."
  (multiple-value-bind (recursive dynamic) (analyse-graph root context)
    (let ((term (catch 'not-compilable (normalize root recursive dynamic))))
      (and (term-p term) term))))

(defparameter *versions*
  (list "schematicl-jsonschema"
        #.(asdf:component-version (asdf:find-system "schematicl-jsonschema"))
        "schematicl-tape"
        #.(asdf:component-version (asdf:find-system "schematicl-tape"))
        "tyrannosaurus-regex"
        #.(asdf:component-version (asdf:find-system "tyrannosaurus-regex")))
  "The systems whose versions a cache depends on, each followed by its
version.")

(defun stamp-text (default-dialect variant lines)
  "The stamp of a cache for the documents in *INPUT-HASHES*."
  (with-standard-io-syntax
    (format nil "schematicl cache~%~:{~:[schema~;document ~:*~a~] ~a~%~}~
                 dialect ~(~a~)~%~{~a ~a~%~}sbcl ~a~%variant ~(~a~)~%~
                 unit-limit ~d~%eager-limit ~d~%native-pattern-limit ~d~%~
                 recursion-limit ~d~%~{~a~%~}"
            (loop for (location . hash) in (reverse *input-hashes*)
                  collect (list location hash))
            default-dialect *versions* (lisp-implementation-version) variant
            *unit-limit* *eager-limit* tape:*native-pattern-limit*
            +recursion-limit+ lines)))

(defun compiled-validator (raw default-dialect resolver
                           &key (variant :fast) cache (missing-units :compile)
                                report-missing stamp-lines)
  "A compiled validator for the schema RAW, a value tree."
  (let ((*input-hashes* (cond ((null cache) :none)
                              ((listp *input-hashes*) *input-hashes*)
                              (t '()))))
    (when (and cache (not (assoc nil *input-hashes*)))
      (note-input nil raw))
    (multiple-value-bind (root context)
        (load-schema raw default-dialect resolver)
      (let ((term (schema-term root context)))
        (if term
            (multiple-value-bind (function units)
                (build-validator
                 term :variant variant :cache (and cache (pathname cache))
                      :stamp (and cache (stamp-text default-dialect variant
                                                    stamp-lines))
                      :interpret (ecase missing-units
                                   (:compile nil)
                                   (:interpret t))
                      :report report-missing :root root)
              (let ((validator (%make-validator function units)))
                (when units
                  (setf (units-validator units) validator))
                validator))
            (%make-validator
             (lambda (words strings index)
               (fallback root words strings index))))))))

(defun compile-schema (schema &key (default-dialect :draft2020-12)
                                   (resolver *schema-resolver*)
                                   cache (missing-units :compile)
                                   report-missing stamp-lines)
  "Compile SCHEMA and return a validator for it. SCHEMA is JSON text as
a string or a vector of bytes, a pathname, a jaysimd document or a
jaysimd tape. DEFAULT-DIALECT applies where the schema does not name
its dialect with $schema; it is one of :DRAFT4, :DRAFT6, :DRAFT7,
:DRAFT2019-09 and :DRAFT2020-12. RESOLVER is called as described for
*SCHEMA-RESOLVER*. Signals SCHEMA-ERROR when the schema cannot be
compiled.

CACHE is NIL or the pathname of a file that keeps the compiled code
between two runs of a process. A file there that was written for the
same schema, the same versions and the same settings is loaded in place
of compiling; any other file is replaced. The file is loaded as code:
name a place that only the application writes. A text file of the same
name with the type stamp tells what the cache was written for;
STAMP-LINES, a list of strings, are added to it, and a cache written
with other lines is not used.

The code of a large schema is compiled in units. MISSING-UNITS tells
what happens to the units that no cache supplied. With :COMPILE, the
default, all of them are compiled before COMPILE-SCHEMA returns when
there is a CACHE, and each in the validation that first reaches it
when there is none. With :INTERPRET no validation compiles: one that
reaches a missing unit is answered by an interpreter, with the same
verdict and more slowly, after REPORT-MISSING, if given, was called with
the validator and the number of the unit, once per unit, on the thread
of the validation. The application then calls COMPILE-UNITS on a thread
of its choice."
  (let ((*input-hashes* (if cache '() :none)))
    (compiled-validator (parse-json schema nil) default-dialect resolver
                        :cache cache :missing-units missing-units
                        :report-missing report-missing
                        :stamp-lines stamp-lines)))

(defun missing-units (validator)
  "The numbers of the units of VALIDATOR that are not compiled, as a
list, and the number of its units as second value."
  (let ((units (validator-units validator)))
    (if units
        (values (units-missing units) (length (units-forms units)))
        (values '() 0))))

(defun compile-units (validator &optional (units (missing-units validator)))
  "Compile the units of VALIDATOR whose numbers are in the list UNITS,
by default every unit that is not compiled, and return when they are
compiled. May be called from any thread while others validate. When the
last unit of a validator with a cache is compiled, the cache is
written."
  (let ((all (validator-units validator)))
    (dolist (number units validator)
      (compile-unit all number))))

(defun write-units (validator path)
  "Compile the units of VALIDATOR that are not compiled and write its
cache to PATH as well. VALIDATOR was made by COMPILE-SCHEMA with a
cache."
  (let ((units (validator-units validator)))
    (unless (and units (units-path units))
      (error "The validator was compiled without a cache."))
    (compile-units validator)
    (sb-thread:with-mutex ((units-lock units))
      (write-cache units (pathname path)))
    validator))
