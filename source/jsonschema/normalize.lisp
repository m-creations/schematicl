;;; SPDX-FileCopyrightText: © 2023 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:schematicl-jsonschema)

(defconstant +case-null+ 0)
(defconstant +case-false+ 1)
(defconstant +case-true+ 2)
(defconstant +case-number+ 3)
(defconstant +case-string+ 4)
(defconstant +case-array+ 5)
(defconstant +case-object+ 6)

(defstruct (term (:copier nil))
  (id 0 :type fixnum)
  (cases nil)   ; a vector of seven formulas; NIL while a function term waits
  (node nil)    ; the schema node of a function term
  (bindings nil)) ; and the dynamic bindings it is normalised under

(defmethod print-object ((term term) stream)
  (print-unreadable-object (term stream :type t)
    (format stream "~d" (term-id term))))

(defun all-cases (formula)
  (make-array 7 :initial-element formula))

(defun check (&rest check)
  "The formula that consists of the one CHECK."
  (list :and check))

(defun merge-members (a b)
  "The :members check that demands what the :members checks A and B
demand."
  (destructuring-bind (origins-a required-a dependent-a dependents-a names-a)
      (rest a)
    (destructuring-bind (origins-b required-b dependent-b dependents-b names-b)
        (rest b)
      (list :members
            (append origins-a origins-b)
            (union required-a required-b :test #'string=)
            (append dependent-a dependent-b)
            (append dependents-a dependents-b)
            (f-and names-a names-b)))))

(defun combine-checks (checks)
  "CHECKS without duplicates and with its :members checks merged into
one."
  (let ((members (remove :members checks :key #'first :test-not #'eq)))
    (remove-duplicates
     (if (rest members)
         (append (remove :members checks :key #'first)
                 (list (reduce #'merge-members members)))
         checks)
     :test #'equal :from-end t)))

(defun f-and (a b)
  (cond ((or (eq a :fail) (eq b :fail)) :fail)
        ((eq a :pass) b)
        ((eq b :pass) a)
        (t (cons :and (combine-checks (append (rest a) (rest b)))))))

(defun f-or (formulas)
  (let ((open (remove :fail formulas)))
    (cond ((member :pass open) :pass)
          ((null open) :fail)
          ((null (rest open)) (first open))
          (t (check* :or (remove-duplicates open :test #'equal))))))

(defun f-one-of (formulas)
  ;; a branch that cannot succeed cannot be the one
  (let ((open (remove :fail formulas)))
    (cond ((null open) :fail)
          ((null (rest open)) (first open))
          (t (check* :one-of open)))))

(defun f-not (formula)
  (cond ((eq formula :pass) :fail)
        ((eq formula :fail) :pass)
        ((and (null (cddr formula)) (eq (first (second formula)) :not))
         (second (second formula)))
        (t (check :not formula))))

(defun f-if (condition then else)
  (cond ((eq condition :pass) then)
        ((eq condition :fail) else)
        ((and (eq then :pass) (eq else :pass)) :pass)
        (t (check :if condition then else))))

(defun check* (keyword arguments)
  (list :and (cons keyword arguments)))

(defun cases-and (a b)
  (map 'vector #'f-and a b))

(defun combine-cases (combine operands)
  "The cases whose formula for each type is COMBINE applied to the list
of the formulas of OPERANDS for that type."
  (let ((cases (make-array 7)))
    (dotimes (type 7 cases)
      (setf (aref cases type)
            (funcall combine (mapcar (lambda (operand) (aref operand type))
                                     operands))))))

(defun node-successors (node)
  "The nodes directly below NODE and the targets of its references."
  (let ((successors '()))
    (labels ((visit (value)
               (cond ((node-p value) (push value successors))
                     ((reference-p value)
                      (push (reference-target value) successors))
                     ((consp value)
                      (visit (car value))
                      (visit (cdr value))))))
      (loop for (nil . value) in (node-keywords node)
            do (visit value)))
    successors))

(defun node-references (node)
  (let ((references '()))
    (labels ((visit (value)
               (cond ((reference-p value) (push value references))
                     ((consp value)
                      (visit (car value))
                      (visit (cdr value))))))
      (loop for (nil . value) in (node-keywords node)
            do (visit value)))
    references))

(defun dynamic-candidates (context reference)
  "The nodes that the dynamic reference REFERENCE can lead to besides
its static target: every declaration of its anchor in a resource that
CONTEXT knows."
  (let ((keyword (reference-keyword reference))
        (candidates '()))
    (cond ((string= keyword "$dynamicRef")
           (let ((anchor (nth-value 1 (split-fragment
                                       (reference-uri reference)))))
             (maphash (lambda (uri resource)
                        (declare (ignore uri))
                        (loop for (name . node) in (node-dynamic-anchors resource)
                              do (when (equal name anchor)
                                   (pushnew node candidates))))
                      (context-resources context))))
          ((string= keyword "$recursiveRef")
           (maphash (lambda (uri resource)
                      (declare (ignore uri))
                      (when (node-recursive-anchor resource)
                        (pushnew resource candidates)))
                    (context-resources context))))
    candidates))

(defun analyse-graph (root context)
  "A table of the reference targets reachable from ROOT that lie on a
cycle, and true when a dynamic reference is reachable, as two values.
A dynamic reference counts as an edge to every node it can lead to."
  (let ((index (make-hash-table :test 'eq))
        (low (make-hash-table :test 'eq))
        (on-stack (make-hash-table :test 'eq))
        (cyclic (make-hash-table :test 'eq))
        (recursive (make-hash-table :test 'eq))
        (stack '())
        (nodes '())
        (counter 0))
    (labels ((visit (node)
               (setf (gethash node index) counter
                     (gethash node low) counter
                     (gethash node on-stack) t)
               (incf counter)
               (push node stack)
               (push node nodes)
               (dolist (next (append (node-successors node)
                                     (loop for reference in (node-references node)
                                           append (dynamic-candidates
                                                   context reference))))
                 (cond ((eq next node) (setf (gethash node cyclic) t))
                       ((not (gethash next index))
                        (visit next)
                        (setf (gethash node low)
                              (min (gethash node low) (gethash next low))))
                       ((gethash next on-stack)
                        (setf (gethash node low)
                              (min (gethash node low) (gethash next index))))))
               (when (= (gethash node low) (gethash node index))
                 (let ((component (loop for member = (pop stack)
                                        do (setf (gethash member on-stack) nil)
                                        collect member
                                        until (eq member node))))
                   (when (rest component)
                     (dolist (member component)
                       (setf (gethash member cyclic) t)))))))
      (visit root))
    (let ((dynamic nil))
      (dolist (node nodes)
        (dolist (reference (node-references node))
          (unless (string= (reference-keyword reference) "$ref")
            (setf dynamic t))
          (dolist (target (cons (reference-target reference)
                                (dynamic-candidates context reference)))
            (when (gethash target cyclic)
              (setf (gethash target recursive) t)))))
      (values recursive dynamic))))

(defparameter *embed-limit* 40
  "A reference target whose formulas are larger than this becomes a
function term instead of being expanded at each reference.")

(defstruct (normalizer (:copier nil))
  recursive                                     ; node -> true
  dynamic                                       ; true: bindings are tracked
  (bindings (make-hash-table :test 'equal))     ; bindings -> the one copy
  (cases (make-hash-table :test 'eq))           ; bindings -> node -> cases
  (function-terms (make-hash-table :test 'eq))  ; bindings -> node -> term
  (interned (make-hash-table :test 'equal))     ; key -> term
  (pending '())
  (count 0))

(defvar *normalizer*)

(defvar *bindings* '()
  "The dynamic bindings under which a node is being normalised.")

(defparameter *bindings-limit* 64
  "A schema with more distinct sets of dynamic bindings than this is
not compiled.")

(defun enter-resource (node)
  "The bindings in force inside NODE: *BINDINGS* extended by what the
resource of NODE declares and nothing has bound before."
  (if (not (normalizer-dynamic *normalizer*))
      '()
      (let ((resource (node-resource node))
            (bindings *bindings*))
        (flet ((bind (name target)
                 (unless (assoc name bindings :test #'equal)
                   (setf bindings
                         (sort (cons (cons name target) (copy-list bindings))
                               #'string< :key (lambda (binding)
                                                (princ-to-string
                                                 (car binding))))))))
          (when (node-recursive-anchor resource)
            (bind :recursive resource))
          (loop for (name . target) in (node-dynamic-anchors resource)
                do (bind name target)))
        (let ((table (normalizer-bindings *normalizer*)))
          (or (gethash bindings table)
              (progn
                (when (>= (hash-table-count table) *bindings-limit*)
                  (throw 'not-compilable :bindings))
                (setf (gethash bindings table) bindings)))))))

(defun memo-table (tables bindings)
  (or (gethash bindings tables)
      (setf (gethash bindings tables) (make-hash-table :test 'eq))))

(defun next-term-id ()
  (incf (normalizer-count *normalizer*)))

(defun function-term (node)
  "The function term of NODE under the bindings in force. Its formulas
are filled in later, when the node may refer to itself."
  (let* ((bindings (enter-resource node))
         (table (memo-table (normalizer-function-terms *normalizer*)
                            bindings)))
    (or (gethash node table)
        (let ((term (make-term :id (next-term-id) :node node
                               :bindings *bindings*)))
          (setf (gethash node table) term)
          (push term (normalizer-pending *normalizer*))
          term))))

(defun formula-key (formula)
  (cond ((term-p formula) (list :term (term-id formula)))
        ((tape:pattern-p formula)
         (list :pattern (tape:pattern-source formula)))
        ((consp formula)
         (cons (formula-key (car formula)) (formula-key (cdr formula))))
        (t formula)))

(defun intern-cases (cases)
  "The term with the formulas CASES."
  (let ((first (aref cases 0)))
    (if (and (consp first)
             (null (cddr first))
             (eq (first (second first)) :call)
             (every (lambda (formula) (equal formula first)) cases))
        (second (second first))
        (let ((key (map 'list #'formula-key cases))
              (table (normalizer-interned *normalizer*)))
          (or (gethash key table)
              (setf (gethash key table)
                    (make-term :id (next-term-id) :cases cases)))))))

(defun term-pass-p (term)
  (let ((cases (term-cases term)))
    (and cases (every (lambda (formula) (eq formula :pass)) cases))))

(defun node-term (node)
  "The term for NODE as the schema of a child value."
  (if (gethash node (normalizer-recursive *normalizer*))
      (function-term node)
      (intern-cases (node-cases node))))

(defun node-cases (node)
  "The seven formulas of NODE under the bindings in force."
  (let* ((*bindings* (enter-resource node))
         (table (memo-table (normalizer-cases *normalizer*) *bindings*)))
    (or (gethash node table)
        (setf (gethash node table)
              (case (node-raw node)
                (:true (all-cases :pass))
                (:false (all-cases :fail))
                (t (keyword-cases node)))))))

(defun formula-size (formula)
  (cond ((consp formula)
         (+ (formula-size (car formula)) (formula-size (cdr formula))))
        ((null formula) 0)
        (t 1)))

(defun reference-cases (target)
  "The formulas that a reference to the node TARGET contributes."
  (if (gethash target (normalizer-recursive *normalizer*))
      (all-cases (check :call (function-term target)))
      (let ((cases (node-cases target)))
        (if (> (reduce #'+ cases :key #'formula-size) *embed-limit*)
            (let ((term (function-term target)))
              (map 'vector
                   (lambda (formula)
                     (if (member formula '(:pass :fail))
                         formula
                         (check :call term)))
                   cases))
            cases))))

(defun type-cases (types)
  (let ((cases (all-cases :fail)))
    (dolist (type types cases)
      (cond ((string= type "null") (setf (aref cases +case-null+) :pass))
            ((string= type "boolean")
             (setf (aref cases +case-false+) :pass
                   (aref cases +case-true+) :pass))
            ((string= type "object") (setf (aref cases +case-object+) :pass))
            ((string= type "array") (setf (aref cases +case-array+) :pass))
            ((string= type "string") (setf (aref cases +case-string+) :pass))
            ((string= type "number") (setf (aref cases +case-number+) :pass))
            ((string= type "integer")
             (when (eq (aref cases +case-number+) :fail)
               (setf (aref cases +case-number+) (check :integer))))))))

(defun values-cases (values)
  "The formulas of an enumeration of the constants VALUES."
  (let ((cases (all-cases :fail))
        (numbers '()) (strings '()) (arrays '()) (objects '()))
    (dolist (value values)
      (cond ((eq value :null) (setf (aref cases +case-null+) :pass))
            ((eq value :false) (setf (aref cases +case-false+) :pass))
            ((eq value :true) (setf (aref cases +case-true+) :pass))
            ((rationalp value) (pushnew value numbers :test #'=))
            ((stringp value) (pushnew value strings :test #'string=))
            ((simple-vector-p value) (push value arrays))
            (t (push value objects))))
    (when numbers
      (setf (aref cases +case-number+)
            (check* :number-enum (sort numbers #'<))))
    (when strings
      (setf (aref cases +case-string+)
            (check* :string-enum (sort strings #'string<))))
    (when arrays
      (setf (aref cases +case-array+) (check* :value-enum (reverse arrays))))
    (when objects
      (setf (aref cases +case-object+) (check* :value-enum (reverse objects))))
    cases))

(defun static-destination (reference)
  "The node that REFERENCE leads to under the bindings in force."
  (let ((target (reference-target reference))
        (keyword (reference-keyword reference)))
    (cond ((string= keyword "$dynamicRef")
           (let ((anchor (nth-value 1 (split-fragment
                                       (reference-uri reference)))))
             (or (and anchor
                      (equal anchor (node-dynamic-anchor target))
                      (cdr (assoc anchor *bindings* :test #'equal)))
                 target)))
          ((string= keyword "$recursiveRef")
           (or (and (node-recursive-anchor target)
                    (cdr (assoc :recursive *bindings*)))
               target))
          (t target))))

(defvar *evaluation-path* '()
  "The nodes whose evaluation expression is being assembled.")

(defun e-any (expressions)
  (let ((open (remove :none expressions)))
    (cond ((member :all open) :all)
          ((null open) :none)
          (t (cons :any (loop for expression in open
                              append (if (eq (first expression) :any)
                                         (rest expression)
                                         (list expression))))))))

(defun e-when (formula expression)
  (cond ((or (eq formula :fail) (eq expression :none)) :none)
        ((eq formula :pass) expression)
        (t (list :when formula expression))))

(defun e-if (formula then else)
  (cond ((eq formula :pass) then)
        ((eq formula :fail) else)
        ((and (eq then :none) (eq else :none)) :none)
        (t (list :if formula then else))))

(defun evaluation (node type own)
  "What the schema NODE, when valid, has evaluated of a value of the
case TYPE, an object or an array. With OWN the UNEVALUATED keyword of
NODE itself is left out: the expression is for that keyword."
  (cond ((not (json-object-p (node-raw node))) :none)
        ((member node *evaluation-path*) (throw 'not-compilable :cycle))
        (t
         (let ((*evaluation-path* (cons node *evaluation-path*))
               (*bindings* (enter-resource node))
               (latest (dialect-at-least-p (node-dialect node) :draft2020-12))
               (parts '()))
           (flet ((kw (name) (node-keyword node name))
                  (sub (schema) (evaluation schema type nil))
                  (formula (schema) (aref (node-cases schema) type)))
             (if (= type +case-object+)
                 (progn
                   (when (or (kw "additionalProperties")
                             (and (not own) (kw "unevaluatedProperties")))
                     (push :all parts))
                   (when (kw "properties")
                     (push (cons :names (mapcar #'car (kw "properties")))
                           parts))
                   (when (kw "patternProperties")
                     (push (cons :patterns
                                 (mapcar #'car (kw "patternProperties")))
                           parts))
                   (loop for (name . dependency) in (kw "dependencies")
                         do (when (node-p dependency)
                              (let ((expression (sub dependency)))
                                (unless (eq expression :none)
                                  (push (list :present name expression)
                                        parts)))))
                   (loop for (name . schema) in (kw "dependentSchemas")
                         do (let ((expression (sub schema)))
                              (unless (eq expression :none)
                                (push (list :present name expression)
                                      parts)))))
                 (let ((items (kw "items")))
                   (when (and (not own) (kw "unevaluatedItems"))
                     (push :all parts))
                   (cond (latest
                          (when items (push :all parts))
                          (when (kw "prefixItems")
                            (push (list :prefix (length (kw "prefixItems")))
                                  parts))
                          (when (kw "contains")
                            (push (list :contains (node-term (kw "contains")))
                                  parts)))
                         ((and (consp items) (eq (first items) :list))
                          (when (kw "additionalItems") (push :all parts))
                          (push (list :prefix (length (rest items))) parts))
                         (items (push :all parts)))))
             (dolist (name '("$ref" "$recursiveRef" "$dynamicRef"))
               (let ((reference (kw name)))
                 (when reference
                   (push (sub (static-destination reference)) parts))))
             (dolist (schema (kw "allOf"))
               (push (sub schema) parts))
             (dolist (name '("anyOf" "oneOf"))
               (dolist (schema (kw name))
                 (push (e-when (formula schema) (sub schema)) parts)))
             (let ((condition (kw "if")))
               (when condition
                 (flet ((branch (name)
                          (let ((schema (kw name)))
                            (if schema (sub schema) :none))))
                   (push (e-if (formula condition)
                               (e-any (list (sub condition) (branch "then")))
                               (branch "else"))
                         parts)))))
           (e-any (reverse parts))))))

(defun object-evaluation (node &key own)
  (evaluation node +case-object+ own))

(defun array-evaluation (node &key own)
  (evaluation node +case-array+ own))

(defun keyword-cases (node)
  (let ((cases (all-cases :pass))
        (latest (dialect-at-least-p (node-dialect node) :draft2020-12)))
    (labels ((kw (name)
               (node-keyword node name))
             (conjoin (other)
               (setf cases (cases-and cases other)))
             (add (type &rest check)
               (setf (aref cases type)
                     (f-and (aref cases type) (list :and check)))))

      ;; references
      (dolist (name '("$ref" "$recursiveRef" "$dynamicRef"))
        (let ((reference (kw name)))
          (when reference
            (conjoin (reference-cases (static-destination reference))))))

      ;; any type
      (let ((types (kw "type")))
        (when types (conjoin (type-cases types))))
      (let ((values (kw "enum")))
        (when values (conjoin (values-cases (coerce values 'list)))))
      (let ((constant (kw "const")))
        (when constant (conjoin (values-cases (list constant)))))

      ;; numbers
      (let ((divisor (kw "multipleOf")))
        (when divisor (add +case-number+ :multiple divisor)))
      (flet ((bound (name exclusive-name kind)
               (let ((limit (kw name))
                     (exclusive (kw exclusive-name)))
                 (when limit
                   (add +case-number+ kind limit (eq exclusive :true)))
                 (when (rationalp exclusive)
                   (add +case-number+ kind exclusive t)))))
        (bound "maximum" "exclusiveMaximum" :max)
        (bound "minimum" "exclusiveMinimum" :min))

      ;; strings
      (let ((maximum (kw "maxLength")) (minimum (kw "minLength"))
            (pattern (kw "pattern")))
        (when maximum (add +case-string+ :max-length maximum))
        (when (and minimum (plusp minimum))
          (add +case-string+ :min-length minimum))
        (when pattern (add +case-string+ :pattern pattern)))

      ;; arrays
      (let ((maximum (kw "maxItems")) (minimum (kw "minItems"))
            (items (kw "items")) (prefix (kw "prefixItems"))
            (additional (kw "additionalItems"))
            (contains (kw "contains")))
        (when maximum (add +case-array+ :max-items maximum))
        (when (and minimum (plusp minimum))
          (add +case-array+ :min-items minimum))
        (when (eq (kw "uniqueItems") :true)
          (add +case-array+ :unique))
        (multiple-value-bind (positional rest)
            (cond (latest (values prefix items))
                  ((and (consp items) (eq (first items) :list))
                   (values (rest items) additional))
                  (t (values '() items)))
          (let ((terms (mapcar #'node-term positional))
                (rest-term (and rest (node-term rest))))
            (when (and rest-term (term-pass-p rest-term))
              (setf rest-term nil))
            (when (or rest-term (notevery #'term-pass-p terms))
              (add +case-array+ :items terms rest-term))))
        (when contains
          (let ((minimum (or (kw "minContains") 1))
                (maximum (kw "maxContains")))
            (unless (and (zerop minimum) (null maximum))
              (add +case-array+ :contains (node-term contains)
                   minimum maximum)))))

      ;; objects
      (let ((maximum (kw "maxProperties")) (minimum (kw "minProperties")))
        (when maximum (add +case-object+ :max-properties maximum))
        (when (and minimum (plusp minimum))
          (add +case-object+ :min-properties minimum)))
      (let* ((additional (let ((schema (kw "additionalProperties")))
                           (and schema
                                (let ((term (node-term schema)))
                                  (and (not (term-pass-p term)) term)))))
             (properties
               (loop for (name . schema) in (kw "properties")
                     for term = (node-term schema)
                     ;; a property that accepts everything matters only
                     ;; as a name that is not additional
                     unless (and (null additional) (term-pass-p term))
                       collect (cons name term)))
             (patterns
               (loop for (pattern . schema) in (kw "patternProperties")
                     for term = (node-term schema)
                     unless (and (null additional) (term-pass-p term))
                       collect (cons pattern term)))
             (required (kw "required"))
             (dependent-required '())
             (dependents '())
             (names (let ((schema (kw "propertyNames")))
                      (if schema
                          (aref (node-cases schema) +case-string+)
                          :pass))))
        (loop for (name . dependency) in (kw "dependencies")
              do (if (and (consp dependency) (eq (first dependency) :required))
                     (push (cons name (rest dependency)) dependent-required)
                     (push (cons name (aref (node-cases dependency)
                                            +case-object+))
                           dependents)))
        (loop for (name . others) in (kw "dependentRequired")
              do (push (cons name others) dependent-required))
        (loop for (name . schema) in (kw "dependentSchemas")
              do (push (cons name (aref (node-cases schema) +case-object+))
                       dependents))
        (setf dependents (remove :pass dependents :key #'cdr)
              dependent-required (remove nil dependent-required :key #'cdr))
        (when (or properties patterns additional required dependent-required
                  dependents (not (eq names :pass)))
          (add +case-object+ :members
               (and (or properties patterns additional)
                    (list (list properties patterns additional)))
               required dependent-required dependents names)))

      ;; applicators on the same value
      (dolist (schema (kw "allOf"))
        (conjoin (node-cases schema)))
      (let ((branches (kw "anyOf")))
        (when branches
          (conjoin (combine-cases #'f-or (mapcar #'node-cases branches)))))
      (let ((branches (kw "oneOf")))
        (when branches
          (conjoin (combine-cases #'f-one-of (mapcar #'node-cases branches)))))
      (let ((negated (kw "not")))
        (when negated
          (conjoin (map 'vector #'f-not (node-cases negated)))))
      (let ((condition (kw "if")))
        (when condition
          (flet ((branch (name)
                   (let ((schema (kw name)))
                     (if schema (node-cases schema) (all-cases :pass)))))
            (conjoin (map 'vector #'f-if (node-cases condition)
                          (branch "then") (branch "else"))))))

      ;; what nothing else has evaluated
      (let ((schema (kw "unevaluatedItems")))
        (when schema
          (let ((evaluated (array-evaluation node :own t))
                (term (node-term schema)))
            (unless (or (eq evaluated :all) (term-pass-p term))
              (add +case-array+ :unevaluated-items evaluated term)))))
      (let ((schema (kw "unevaluatedProperties")))
        (when schema
          (let ((evaluated (object-evaluation node :own t))
                (term (node-term schema)))
            (unless (or (eq evaluated :all) (term-pass-p term))
              (add +case-object+ :unevaluated-properties evaluated term)))))
      cases)))

(defun normalize (root recursive dynamic)
  "The term of the schema node ROOT. RECURSIVE is the table of the
recursive reference targets of its graph, DYNAMIC is true when the
graph has a dynamic reference. Throws to NOT-COMPILABLE when the schema
is outside what the normal form expresses."
  (let* ((*normalizer* (make-normalizer :recursive recursive
                                        :dynamic dynamic))
         (*bindings* '())
         (term (function-term root)))
    (loop while (normalizer-pending *normalizer*)
          do (let* ((pending (pop (normalizer-pending *normalizer*)))
                    (*bindings* (term-bindings pending)))
               (setf (term-cases pending) (node-cases (term-node pending)))))
    term))
