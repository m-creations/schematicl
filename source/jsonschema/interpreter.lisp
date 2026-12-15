;;; SPDX-FileCopyrightText: © 2023 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:schematicl-jsonschema)

(defvar *scope* '()
  "The schema resources the evaluation has entered, innermost first.")

(defvar *nesting* 0
  "Subschemas entered since the last descent into the instance.")

(defun interpret (root value)
  "True when VALUE, a value tree, is valid against the schema node ROOT."
  (let ((*scope* '())
        (*nesting* 0))
    (values (evaluate root value))))

(defun evaluate (node value)
  "The verdict of NODE on VALUE and, as second value, the evaluated
keys of VALUE."
  (case (node-raw node)
    (:true (values t '()))
    (:false (values nil '()))
    (t (let ((*scope* (if (eq (first *scope*) (node-resource node))
                          *scope*
                          (cons (node-resource node) *scope*)))
             (*nesting* (1+ *nesting*)))
         (when (> *nesting* +recursion-limit+)
           (error 'recursion-limit-exceeded))
         (evaluate-keywords node value)))))

(defun type-matches-p (type value)
  (cond ((string= type "null") (eq value :null))
        ((string= type "boolean") (member value '(:true :false)))
        ((string= type "object") (json-object-p value))
        ((string= type "array") (simple-vector-p value))
        ((string= type "string") (stringp value))
        ((string= type "number") (json-number-p value))
        ((string= type "integer") (integerp value))))

(defun matches-p (pattern string)
  (tape:pattern-matches-p pattern string))

(defun reference-destination (reference)
  "The node that REFERENCE leads to in the current dynamic scope."
  (let ((target (reference-target reference))
        (keyword (reference-keyword reference)))
    (cond ((string= keyword "$dynamicRef")
           (let ((anchor (nth-value 1 (split-fragment
                                       (reference-uri reference)))))
             (or (and anchor
                      (equal anchor (node-dynamic-anchor target))
                      (loop for resource in (reverse *scope*)
                            for declared = (assoc anchor
                                                  (node-dynamic-anchors resource)
                                                  :test #'string=)
                            when declared return (cdr declared)))
                 target)))
          ((string= keyword "$recursiveRef")
           (or (and (node-recursive-anchor target)
                    (find-if #'node-recursive-anchor (reverse *scope*)))
               target))
          (t target))))

(defun evaluate-keywords (node value)
  (let ((evaluated '())
        (latest (dialect-at-least-p (node-dialect node) :draft2020-12)))
    (macrolet ((fail ()
                 '(return-from evaluate-keywords (values nil '())))
               (require-that (form)
                 `(unless ,form (fail))))
      (labels ((kw (name)
                 (node-keyword node name))
               (mark (key)
                 (pushnew key evaluated :test #'equal))
               (in-place (subschema)
                 (multiple-value-bind (valid keys) (evaluate subschema value)
                   (when valid
                     (dolist (key keys) (mark key)))
                   valid))
               (child (subschema child-value)
                 (let ((*nesting* 0))
                   (values (evaluate subschema child-value)))))

        ;; references
        (dolist (name '("$ref" "$recursiveRef" "$dynamicRef"))
          (let ((reference (kw name)))
            (when reference
              (require-that (in-place (reference-destination reference))))))

        ;; any type
        (let ((types (kw "type")))
          (when types
            (require-that (some (lambda (type) (type-matches-p type value))
                                types))))
        (let ((values (kw "enum")))
          (when values
            (require-that (some (lambda (allowed) (json-equal allowed value))
                                values))))
        (let ((constant (kw "const")))
          (when constant
            (require-that (json-equal constant value))))

        ;; numbers
        (when (json-number-p value)
          (let ((divisor (kw "multipleOf")))
            (when divisor
              (require-that (and (rationalp value)
                                 (integerp (/ value divisor))))))
          (flet ((bound (name exclusive-name accept)
                   ;; ACCEPT receives the comparison of the value with the
                   ;; bound and whether the bound is exclusive
                   (let ((limit (kw name))
                         (exclusive (kw exclusive-name)))
                     (when limit
                       (require-that
                        (funcall accept (tape:exact-compare value limit)
                                 (eq exclusive :true))))
                     (when (rationalp exclusive)
                       (require-that
                        (funcall accept (tape:exact-compare value exclusive)
                                 t))))))
            (bound "maximum" "exclusiveMaximum"
                   (lambda (comparison exclusive)
                     (if exclusive (minusp comparison) (<= comparison 0))))
            (bound "minimum" "exclusiveMinimum"
                   (lambda (comparison exclusive)
                     (if exclusive (plusp comparison) (>= comparison 0))))))

        ;; strings
        (when (stringp value)
          (let ((maximum (kw "maxLength")) (minimum (kw "minLength"))
                (pattern (kw "pattern")))
            (when maximum (require-that (<= (length value) maximum)))
            (when minimum (require-that (>= (length value) minimum)))
            (when pattern (require-that (matches-p pattern value)))))

        ;; arrays
        (when (simple-vector-p value)
          (let ((count (length value))
                (maximum (kw "maxItems")) (minimum (kw "minItems"))
                (items (kw "items")) (prefix (kw "prefixItems"))
                (additional (kw "additionalItems"))
                (contains (kw "contains")))
            (when maximum (require-that (<= count maximum)))
            (when minimum (require-that (>= count minimum)))
            (when (eq (kw "uniqueItems") :true)
              (require-that
               (loop for i from 0 below count
                     always (loop for j from (1+ i) below count
                                  never (json-equal (aref value i)
                                                    (aref value j))))))
            (flet ((positional (schemas rest)
                     ;; the first elements against SCHEMAS one by one, the
                     ;; others against REST when there is one
                     (dotimes (i count)
                       (let ((schema (or (nth i schemas) rest)))
                         (when schema
                           (require-that (child schema (aref value i)))
                           (mark i))))))
              (cond (latest (positional prefix items))
                    ((and (consp items) (eq (first items) :list))
                     (positional (rest items) additional))
                    (items (positional '() items))))
            (when contains
              (let ((matches (loop for i from 0 below count
                                   when (child contains (aref value i))
                                     collect i))
                    (minimum (or (kw "minContains") 1))
                    (maximum (kw "maxContains")))
                (require-that (>= (length matches) minimum))
                (when maximum
                  (require-that (<= (length matches) maximum)))
                (when latest
                  (dolist (i matches) (mark i)))))))

        ;; objects
        (when (json-object-p value)
          (let* ((members (json-object-members value))
                 (maximum (kw "maxProperties")) (minimum (kw "minProperties"))
                 (properties (kw "properties"))
                 (patterns (kw "patternProperties"))
                 (additional (kw "additionalProperties"))
                 (names (kw "propertyNames")))
            (flet ((present-p (name)
                     (assoc name members :test #'string=)))
              (when maximum (require-that (<= (length members) maximum)))
              (when minimum (require-that (>= (length members) minimum)))
              (dolist (name (kw "required"))
                (require-that (present-p name)))
              (loop for (name . member) in members
                    do (let ((known nil))
                         (let ((property (assoc name properties
                                                :test #'string=)))
                           (when property
                             (setf known t)
                             (require-that (child (cdr property) member))))
                         (loop for (pattern . schema) in patterns
                               do (when (matches-p pattern name)
                                    (setf known t)
                                    (require-that (child schema member))))
                         (when (and additional (not known))
                           (setf known t)
                           (require-that (child additional member)))
                         (when known (mark name))
                         (when names
                           (require-that (child names name)))))
              (loop for (name . dependency) in (kw "dependencies")
                    do (when (present-p name)
                         (if (and (consp dependency)
                                  (eq (first dependency) :required))
                             (dolist (other (rest dependency))
                               (require-that (present-p other)))
                             (require-that (in-place dependency)))))
              (loop for (name . others) in (kw "dependentRequired")
                    do (when (present-p name)
                         (dolist (other others)
                           (require-that (present-p other)))))
              (loop for (name . schema) in (kw "dependentSchemas")
                    do (when (present-p name)
                         (require-that (in-place schema)))))))

        ;; applicators on the same instance
        (dolist (schema (kw "allOf"))
          (require-that (in-place schema)))
        (let ((branches (kw "anyOf")))
          (when branches
            (require-that (plusp (count-if #'in-place branches)))))
        (let ((branches (kw "oneOf")))
          (when branches
            (require-that (= 1 (count-if #'in-place branches)))))
        (let ((negated (kw "not")))
          (when negated
            (require-that (not (evaluate negated value)))))
        (let ((condition (kw "if")))
          (when condition
            (let ((branch (if (in-place condition) (kw "then") (kw "else"))))
              (when branch
                (require-that (in-place branch))))))

        ;; what nothing else has evaluated
        (let ((schema (kw "unevaluatedItems")))
          (when (and schema (simple-vector-p value))
            (dotimes (i (length value))
              (unless (member i evaluated)
                (require-that (child schema (aref value i)))
                (mark i)))))
        (let ((schema (kw "unevaluatedProperties"))
              ;; the keys before this keyword adds its own: a second
              ;; member of the same name is as unevaluated as the first
              (before evaluated))
          (when (and schema (json-object-p value))
            (loop for (name . member) in (json-object-members value)
                  do (unless (member name before :test #'equal)
                       (require-that (child schema member))
                       (mark name)))))

        (values t evaluated)))))

(defun interpreter-validator (raw default-dialect resolver)
  "A validator that interprets the schema RAW, a value tree."
  (let ((root (load-schema raw default-dialect resolver)))
    (%make-validator
     (lambda (words strings index)
       (interpret root (read-value words strings index))))))
