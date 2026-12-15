;;; SPDX-FileCopyrightText: © 2023 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:schematicl-jsonschema/test)

(defun write-json (value stream)
  "Write VALUE as JSON: a string, a keyword for a literal, (:number
token), a vector for an array, or (:object (name . value) ...)."
  (cond ((stringp value) (format stream "\"~a\"" value))
        ((keywordp value) (write-string (string-downcase value) stream))
        ((vectorp value)
         (write-char #\[ stream)
         (loop for element across value
               for first = t then nil
               do (unless first (write-char #\, stream))
                  (write-json element stream))
         (write-char #\] stream))
        ((eq (first value) :number) (write-string (second value) stream))
        (t
         (write-char #\{ stream)
         (loop for (name . member) in (rest value)
               for first = t then nil
               do (unless first (write-char #\, stream))
                  (format stream "\"~a\":" name)
                  (write-json member stream))
         (write-char #\} stream))))

(defun json-text (value)
  (with-output-to-string (stream) (write-json value stream)))

(defun pick (sequence)
  (elt sequence (random (length sequence))))

(defparameter *names* '("a" "b" "c" "ab"))
(defparameter *words* '("" "a" "b" "ab" "abc" "aab" "á"))
(defparameter *number-tokens*
  '("0" "1" "2" "3" "-1" "1.0" "1e0" "1.5" "2.5" "10" "0.5" "-0.0" "1e-5000"
    "9007199254740993" "18446744073709551616" "2.0000000000000000000001"))
(defparameter *bound-tokens* '("0" "1" "2" "1.5" "2.5" "-1" "9007199254740993"))
(defparameter *divisor-tokens* '("1" "2" "0.5" "1.5" "3"))
(defparameter *patterns* '("^a+$" "a" "^[ab]*$" "b$" "^a" "a.b" "^(a|b)c?$"))
(defparameter *types*
  '("null" "boolean" "object" "array" "number" "string" "integer"))

(defvar *constant* nil
  "True while a constant of a schema is generated: a schema must not
hold a number below the cap of the exact reader.")

(defun number-value (tokens)
  (list :number (pick (if *constant* (remove "1e-5000" tokens :test #'string=)
                          tokens))))

(defun random-instance (depth)
  (let ((choice (random (if (plusp depth) 9 7))))
    (case choice
      (0 :null)
      (1 :true)
      (2 :false)
      ((3 4) (number-value *number-tokens*))
      ((5 6) (pick *words*))
      (7 (coerce (loop repeat (random 4) collect (random-instance (1- depth)))
                 'vector))
      (t (cons :object
               (loop repeat (random 4)
                     collect (cons (pick *names*)
                                   (random-instance (1- depth)))))))))

(defvar *references-allowed* t)
(defvar *latest* t)
(defvar *numeric-exclusive* t
  "False for Draft 4, where the exclusive bounds are booleans.")

(defun random-constant ()
  (let ((*constant* t))
    (random-instance 1)))

(defun subschemas (depth &optional (minimum 1))
  (coerce (loop repeat (+ minimum (random 2))
                collect (random-schema (1- depth)))
          'vector))

(defun random-fragment (depth)
  "A list of (keyword . value) members for one concern."
  (flet ((sub () (random-schema (1- depth))))
    (case (random (if (plusp depth) 24 8))
      (0 `(("type" . ,(pick *types*))))
      (1 `(("type" . ,(vector (pick *types*) (pick *types*)))))
      (2 `(("enum" . ,(coerce (loop repeat (1+ (random 3))
                                    collect (random-constant))
                              'vector))))
      (3 `(("const" . ,(random-constant))))
      (4 (if *numeric-exclusive*
             `((,(pick '("minimum" "maximum" "exclusiveMinimum"
                         "exclusiveMaximum"))
                . ,(number-value *bound-tokens*)))
             `((,(pick '("minimum" "maximum")) . ,(number-value *bound-tokens*))
               ,@(when (zerop (random 2))
                   `((,(pick '("exclusiveMinimum" "exclusiveMaximum"))
                      . :true))))))
      (5 `(("multipleOf" . ,(number-value *divisor-tokens*))))
      (6 `((,(pick '("minLength" "maxLength")) . (:number ,(pick '("0" "1" "2"))))))
      (7 `(("pattern" . ,(pick *patterns*))))
      (8 `((,(pick '("minItems" "maxItems" "minProperties" "maxProperties"))
            . (:number ,(pick '("0" "1" "2"))))))
      (9 `(("items" . ,(sub))))
      (10 (if *latest*
              `(("prefixItems" . ,(subschemas depth)) ("items" . ,(sub)))
              `(("items" . ,(subschemas depth))
                ("additionalItems" . ,(sub)))))
      (11 `(("uniqueItems" . :true)))
      (12 `(("contains" . ,(sub))
            ,@(when (and *latest* (zerop (random 2)))
                `((,(pick '("minContains" "maxContains"))
                   . (:number ,(pick '("0" "1" "2"))))))))
      (13 `(("properties"
             . (:object ,@(loop for name in (remove-duplicates
                                             (list (pick *names*) (pick *names*))
                                             :test #'string=)
                                collect (cons name (sub)))))))
      (14 `(("required" . ,(remove-duplicates
                            (vector (pick *names*) (pick *names*))
                            :test #'string=))))
      (15 `(("additionalProperties" . ,(sub))
            ,@(when (zerop (random 2))
                `(("properties" . (:object (,(pick *names*) . ,(sub))))))))
      (16 `(("patternProperties"
             . (:object (,(pick '("^a" "b$" "^c?$")) . ,(sub))))))
      (17 `(("propertyNames" . ,(sub))))
      (18 (if *latest*
              (if (zerop (random 2))
                  `(("dependentRequired"
                     . (:object (,(pick *names*) . ,(vector (pick *names*))))))
                  `(("dependentSchemas"
                     . (:object (,(pick *names*) . ,(sub))))))
              `(("dependencies"
                 . (:object (,(pick *names*)
                             . ,(if (zerop (random 2))
                                    (vector (pick *names*))
                                    (sub))))))))
      (19 `((,(pick '("allOf" "anyOf" "oneOf")) . ,(subschemas depth))))
      (20 `(("not" . ,(sub))))
      (21 `(("if" . ,(sub))
            ,@(when (zerop (random 2)) `(("then" . ,(sub))))
            ,@(when (zerop (random 2)) `(("else" . ,(sub))))))
      (22 (if *references-allowed*
              `(("$ref" . ,(if (zerop (random 5))
                               "#"
                               (format nil "#/~a/~a"
                                       (if *latest* "$defs" "definitions")
                                       (pick '("d0" "d1"))))))
              `(("type" . ,(pick *types*)))))
      (t (if (and *latest* *references-allowed*)
             `((,(pick '("unevaluatedProperties" "unevaluatedItems")) . ,(sub)))
             `(("type" . ,(pick *types*))))))))

(defun random-schema (depth)
  (case (random 12)
    (0 :true)
    (1 :false)
    (t (cons :object
             (remove-duplicates
              (loop repeat (1+ (random 3))
                    append (random-fragment depth))
              :key #'car :test #'string= :from-end t)))))

(defun random-root-schema (depth)
  "A schema with two definitions for its references to point at."
  (let ((schema (random-schema depth)))
    (if (and *references-allowed* (consp schema))
        `(:object ,@(rest schema)
                  (,(if *latest* "$defs" "definitions")
                   . (:object ("d0" . ,(random-schema (1- depth)))
                              ("d1" . ,(random-schema (1- depth))))))
        schema)))

(defun verdict (validator json)
  "T or NIL, or :NONE when the validation signals that it recurses
without progress."
  (handler-case (valid-p validator json)
    (jsonschema:recursion-limit-exceeded () :none)))

(defun raw-of (json)
  (let ((tape (jaysimd:build-tape json)))
    (jsonschema::read-value (jaysimd:tape-words tape)
                            (jaysimd:tape-strings tape) 1)))

(defun engine-validators (schema-json dialect)
  (loop for (label . make) in *engines*
        collect (cons label (funcall make (raw-of schema-json) dialect
                                     (lambda (uri) (declare (ignore uri)) nil)))))

(defun partial-validator (schema-json dialect)
  "A validator with every function in a unit of its own and none of
them compiled, which answers through the interpreter meanwhile."
  (let ((jsonschema::*unit-limit* 0)
        (jsonschema::*eager-limit* 0))
    (jsonschema::compiled-validator
     (raw-of schema-json) dialect (lambda (uri) (declare (ignore uri)) nil)
     :missing-units :interpret)))

(defun compare-engines (seed dialect schemas instances)
  "Generate SCHEMAS schemas of DIALECT with INSTANCES instances each;
returns the numbers of compared valid and invalid verdicts."
  (let ((*random-state* (sb-ext:seed-random-state seed))
        (*latest* (eq dialect :draft2020-12))
        (*numeric-exclusive* (not (eq dialect :draft4)))
        (*references-allowed* t)
        (valid 0) (invalid 0))
    (dotimes (i schemas)
      (let* ((schema (json-text (random-root-schema 3)))
             (partial (partial-validator schema dialect))
             (validators (acons "partial" partial
                                (engine-validators schema dialect))))
        (dotimes (j instances)
          ;; the first third with no unit compiled, the second with some,
          ;; the last with all
          (cond ((= j (floor instances 3))
                 (jsonschema:compile-units
                  partial (remove-if (lambda (unit)
                                       (declare (ignore unit))
                                       (zerop (random 2)))
                                     (jsonschema:missing-units partial))))
                ((= j (floor (* 2 instances) 3))
                 (jsonschema:compile-units partial)))
          (let* ((instance (json-text (random-instance 3)))
                 (verdicts (loop for (nil . validator) in validators
                                 collect (verdict validator instance)))
                 (decided (remove :none verdicts)))
            (when decided
              (if (first decided) (incf valid) (incf invalid))
              (is (every (lambda (verdict) (eq verdict (first decided)))
                         decided)
                  "~a on ~a: ~{~a ~a~^, ~}" schema instance
                  (loop for (label) in validators
                        for verdict in verdicts
                        append (list label verdict))))))))
    (values valid invalid)))

(deftest test-generated-agreement ()
  (loop for (seed dialect) in '((1 :draft2020-12) (2 :draft2020-12)
                                (3 :draft7) (4 :draft4))
        do (multiple-value-bind (valid invalid)
               (compare-engines seed dialect 250 30)
             (format t "~&generated ~a: ~d valid, ~d invalid~%"
                     dialect valid invalid)
             ;; both verdicts must be well represented
             (is (> valid 1000))
             (is (> invalid 1000)))))

(defun fast-validator (schema-json)
  (jsonschema:compile-schema schema-json))

(deftest test-generated-relations ()
  (let ((*random-state* (sb-ext:seed-random-state 7))
        (*references-allowed* nil)
        (*latest* t)
        (compared 0) (valid 0))
    (dotimes (i 150)
      (let* ((s (random-schema 3))
             (other (random-schema 3))
             (plain (fast-validator (json-text s)))
             (second (fast-validator (json-text other)))
             (wrapped
               (mapcar (lambda (wrapper) (fast-validator (json-text wrapper)))
                       (list `(:object ("allOf" . ,(vector s)))
                             `(:object ("not" . (:object ("not" . ,s))))
                             `(:object ("$ref" . "#/$defs/x")
                                       ("$defs" . (:object ("x" . ,s)))))))
             (both (fast-validator
                    (json-text `(:object ("allOf" . ,(vector s other)))))))
        (dotimes (j 30)
          (let* ((instance (json-text (random-instance 3)))
                 (expected (valid-p plain instance)))
            (incf compared)
            (when expected (incf valid))
            (dolist (validator wrapped)
              (is (eq expected (valid-p validator instance))
                  "wrapper of ~a on ~a" (json-text s) instance))
            (is (eq (and expected (valid-p second instance))
                    (valid-p both instance))
                "allOf of ~a and ~a on ~a" (json-text s) (json-text other)
                instance)))))
    (is (= compared 4500))
    (is (> valid 500))
    (is (> (- compared valid) 500))))

(defparameter *length-schemas*
  '("{\"minLength\":2}" "{\"maxLength\":2}" "{\"minLength\":1,\"maxLength\":3}"
    "{\"minLength\":5}" "{\"maxLength\":0}" "{\"maxLength\":7}"
    "{\"pattern\":\"^[a-z]+$\",\"minLength\":2,\"maxLength\":3}"
    "{\"pattern\":\"^[a-z]*$\",\"not\":{\"minLength\":2}}"
    "{\"pattern\":\"^[a-z]*$\",\"anyOf\":[{\"maxLength\":1},{\"minLength\":3}]}"
    "{\"pattern\":\"^[a-z]*$\",\"if\":{\"minLength\":2},\"then\":{\"maxLength\":2}}"
    "{\"anyOf\":[{\"pattern\":\"^[a-z]*$\"},{\"minLength\":2}],\"maxLength\":3}"
    "{\"not\":{\"pattern\":\"^[a-z]*$\"},\"minLength\":2,\"maxLength\":3}"
    "{\"pattern\":\"^[a-z]\",\"minLength\":2,\"maxLength\":3}"
    "{\"pattern\":\"[a-z]$\",\"minLength\":2}"
    "{\"pattern\":\"^é*$\",\"minLength\":2,\"maxLength\":3}"
    "{\"pattern\":\"^.*$\",\"minLength\":2,\"maxLength\":3}"
    "{\"pattern\":\"^[a-z]*$\",\"$ref\":\"#/definitions/d\",\"definitions\":{\"d\":{\"minLength\":2}}}"
    "{\"allOf\":[{\"pattern\":\"^[a-z]*$\"},{\"$ref\":\"#/definitions/d\"}],\"definitions\":{\"d\":{\"maxLength\":2}}}"))

(deftest test-lengths-beside-patterns ()
  (let ((instances
          (loop for alphabet in '("a" "é" "日" "😀" "aé" "a😀" "é日")
                append (loop for length from 0 to 9
                             collect (let ((string (make-string length)))
                                       (dotimes (i length string)
                                         (setf (char string i)
                                               (char alphabet
                                                     (mod i (length alphabet)))))))))
        (compared 0))
    (dolist (schema *length-schemas*)
      (let ((validators (engine-validators schema :draft7)))
        (dolist (instance instances)
          (let ((verdicts (loop for (nil . validator) in validators
                                collect (verdict validator
                                                 (format nil "~s" instance)))))
            (incf compared)
            (is (every (lambda (verdict) (eq verdict (first verdicts)))
                       verdicts)
                "~a on ~s: ~a" schema instance verdicts)))))
    (is (> compared 1000))))

(defparameter *bound-cases*
  ;; a bound and tokens around it
  '(("0" "0" "-0" "0.0" "-0.0" "0e9" "1e-400" "-1e-400" "1e-5000" "-1e-5000"
     "0.000000000000000000000000000001" "-0.000000000000000000000000000001"
     "5e-324" "-5e-324" "1" "-1" "0.00000000000000000000")
    ("0.1" "0.1" "0.10" "1e-1" "0.1000000000000" "0.10000000000000000"
     "0.1000000000000000055511151231257827" "0.10000000000000001"
     "0.09999999999999999" "0.1000000000000000000000001"
     "0.0999999999999999999999999" "0.2" "0" "100000000000000e-15")
    ("1.5" "1.5" "1.50" "15e-1" "1.5000000000000000000001"
     "1.4999999999999999999999" "1.500000000000000" "2" "1")
    ("123456789012345.6" "123456789012345.6" "123456789012345.60"
     "123456789012345.59" "123456789012345.61" "123456789012345.6000000001")
    ("0.1000000000000000055511151231257827" "0.1" "0.10000000000000001"
     "0.1000000000000000055511151231257827"
     "0.1000000000000000055511151231257828")
    ("2.2250738585072014e-308" "2.2250738585072014e-308" "2.225073858507201e-308"
     "2.2250738585072015e-308")
    ("5e-324" "5e-324" "4e-324" "3e-324" "2e-324" "0" "1e-323")
    ("9007199254740993" "9007199254740993" "9007199254740992.0"
     "9007199254740993.0" "9007199254740994.0" "9.007199254740993e15")
    ("1.7976931348623157e308" "1.7976931348623157e308" "1e308"
     "1.7976931348623158e308" "0")
    ("-2.5" "-2.5" "-2.50" "-2.4999999999999999999" "-2.5000000000000000001"
     "-25e-1" "-3" "-2")))

(deftest test-numbers-at-a-bound ()
  (let ((compared 0) (valid 0))
    (loop for (bound . tokens) in *bound-cases*
          do (dolist (schema
                      (append
                       (loop for keyword in '("minimum" "maximum"
                                              "exclusiveMinimum"
                                              "exclusiveMaximum")
                             collect (format nil "{~s:~a}" keyword bound))
                       (list (format nil "{\"enum\":[~a,7,\"x\"]}" bound)
                             (format nil "{\"const\":~a}" bound))))
               (let ((validators (engine-validators schema :draft7)))
                 (dolist (token tokens)
                   (let ((verdicts (loop for (nil . validator) in validators
                                         collect (verdict validator token))))
                     (incf compared)
                     (when (first verdicts) (incf valid))
                     (is (every (lambda (verdict) (eq verdict (first verdicts)))
                                verdicts)
                         "~a on ~a: ~a" schema token verdicts))))))
    (is (> compared 400))
    (is (< 100 valid (- compared 100)))))
