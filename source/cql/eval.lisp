;;; SPDX-FileCopyrightText: © 2024 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:schematicl-cql)

(defvar *retrieve* nil
  "NIL, or the function of the host that answers a retrieve.")

(defvar *valueset-member* nil
  "NIL, or a function of value set, system and code that returns :IN, :OUT or :UNKNOWN.")

(defvar *now* nil
  "NIL, or the value that Now() returns.")

(defvar *call-environment* nil)

(defmacro null-propagating (values &body body)
  `(if (or ,@(mapcar (lambda (value) `(nullp ,value)) values))
       +null+
       (progn ,@body)))

(defstruct (environment (:constructor %make-environment))
  ;; name -> expression AST, from a library's `define` statements
  (defines (make-hash-table :test 'equal) :read-only t)
  ;; name -> (parameters body), from `define function`
  (functions (make-hash-table :test 'equal) :read-only t)
  ;; memoised value of each define, per evaluation call
  (cache (make-hash-table :test 'equal) :read-only t)
  (parameters (make-hash-table :test 'equal) :read-only t)
  ;; name -> TERMINOLOGY, from `valueset` and `codesystem` declarations
  (terminologies (make-hash-table :test 'equal) :read-only t)
  ;; lexical bindings: operands, query aliases, let items
  (bindings '())
  ;; One clock reading per evaluation, so Now() = Now() holds. BIND
  ;; copies the environment per alias and per row, so the reading lives
  ;; in a cell every copy shares rather than in the slot itself.
  (clock (list nil) :read-only t))

(defun make-environment (&key parameters)
  (let ((environment (%make-environment)))
    (loop for (name . value) in parameters
          do (setf (gethash name (environment-parameters environment)) value))
    environment))

(defun bind (environment name value)
  (let ((child (copy-environment environment)))
    (setf (environment-bindings child)
          (acons name value (environment-bindings child)))
    child))

(defun bind-all (environment pairs)
  (if (null pairs)
      environment
      (let ((child (copy-environment environment)))
        (setf (environment-bindings child)
              (append pairs (environment-bindings child)))
        child)))

(defun evaluate (ast &optional (environment (make-environment)))
  "The value of the parsed expression AST."
  (ev ast environment))

(defun evaluate-library (library &key (environment (make-environment))
                                      expression)
  "The values of the definitions of LIBRARY, or of the one named EXPRESSION."
  (start-evaluation library environment)
  (if expression
      (define-value expression environment)
      (loop for name in (library-define-names library)
            collect (cons name (define-value name environment)))))

(defun start-evaluation (library environment)
  (clrhash (environment-cache environment))
  (prepare-environment library environment))

(defun library-define-names (library)
  (let ((names '()))
    (dolist (statement (fifth library) (nreverse names))
      (when (eq (first statement) :define)
        (pushnew (second statement) names :test #'string=)))))

(defun prepare-environment (library environment)
  (destructuring-bind (head name version definitions statements) library
    (declare (ignore head name version))
    (loop for definition in definitions
          do (case (first definition)
               ((:using :include))
               ((:valueset :codesystem)
                (destructuring-bind (kind name id) definition
                  (setf (gethash name (environment-terminologies environment))
                        (make-terminology kind name id))))
               (:parameter
                (destructuring-bind (kind name type default) definition
                  (declare (ignore kind type))
                  (when (and default
                             (nth-value 1 (gethash
                                           name
                                           (environment-parameters
                                            environment))))
                    nil)
                  (unless (nth-value 1 (gethash
                                        name
                                        (environment-parameters environment)))
                    (setf (gethash name (environment-parameters environment))
                          (if default (ev default environment) +null+)))))))
    (loop for statement in statements
          do (case (first statement)
               (:define (setf (gethash (second statement)
                                       (environment-defines environment))
                              (third statement)))
               (:function (setf (gethash (second statement)
                                         (environment-functions environment))
                                (list (third statement) (fifth statement))))
               ;; `context Patient` (and `context Unfiltered`) is
               ;; accepted and inert here: a context narrows what a
               ;; retrieve sees, and this system has no data model to
               ;; narrow. The host that binds *RETRIEVE* is where the
               ;; context acquires meaning, so nothing is refused and
               ;; nothing is filtered.
               (:context nil)))
    environment))

(defun define-value (name environment)
  (multiple-value-bind (value presentp)
      (gethash name (environment-cache environment))
    (if presentp
        value
        (let ((ast (gethash name (environment-defines environment))))
          (unless ast (cql-fail "no definition named ~A" name))
          (setf (gethash name (environment-cache environment))
                (ev ast environment))))))

(defun ev (ast environment)
  (ecase (first ast)
    (:lit (second ast))
    (:list (coerce (mapcar (lambda (item) (ev item environment)) (second ast))
                   'simple-vector))
    (:interval (ev-interval ast environment))
    (:tuple (ev-tuple (second ast) environment))
    (:instance (ev-instance (second ast) (third ast) environment))
    (:ident (ev-ident (second ast) environment))
    (:path (ev-path (ev (second ast) environment) (third ast)))
    (:index (ev-index (ev (second ast) environment)
                      (ev (third ast) environment)))
    (:call (ev-call (second ast) (third ast) environment))
    (:method (ev-call (third ast) (cons (second ast) (fourth ast))
                      environment))
    (:binary (ev-binary ast environment))
    (:unary (ev-unary (second ast) (third ast) environment))
    (:if (let ((test (ev (second ast) environment)))
           (if (eq test t)
               (ev (third ast) environment)
               (ev (fourth ast) environment))))
    (:case (ev-case ast environment))
    (:is (type-test (ev (second ast) environment) (third ast)))
    (:as (type-cast (ev (second ast) environment) (third ast)))
    (:is-boolean (ev-is-boolean ast environment))
    (:between (ev-between ast environment))
    (:duration-between (duration-between (second ast)
                                         (ev (third ast) environment)
                                         (ev (fourth ast) environment)))
    (:difference-between (difference-between (second ast)
                                             (ev (third ast) environment)
                                             (ev (fourth ast) environment)))
    (:duration-of (interval-duration (second ast)
                                     (ev (third ast) environment)
                                     #'duration-between))
    (:difference-of (interval-duration (second ast)
                                       (ev (third ast) environment)
                                       #'difference-between))
    (:timing (ev-timing (second ast) (ev (third ast) environment)
                        (ev (fourth ast) environment)))
    (:convert (ev-convert (ev (second ast) environment) (third ast)))
    (:extent (let ((key (named-type-key (third ast))))
               (unless key (cql-fail "no extent for type ~A" (third ast)))
               (type-extent key (second ast))))
    (:component (ev-component (second ast) (ev (third ast) environment)))
    (:boundary (ev-boundary (second ast) (ev (third ast) environment)))
    (:width (ev-width (ev (second ast) environment)))
    (:successor (ev-step (ev (second ast) environment) 1))
    (:predecessor (ev-step (ev (second ast) environment) -1))
    (:singleton (singleton-from (ev (second ast) environment)))
    (:point (point-from (ev (second ast) environment)))
    (:aggregate-op (ev-aggregate-op ast environment))
    (:env (ev-parameter (second ast) environment))
    (:special (cql-fail "$~A has no value here" (second ast)))
    (:ratio (make-cql-ratio (second ast) (ev (third ast) environment)))
    (:code (ev-code ast environment))
    (:concept (ev-concept ast environment))
    (:query (ev-query ast environment))
    (:retrieve (ev-retrieve ast environment))))

(defun ev-interval (ast environment)
  (destructuring-bind (head low high low-closed high-closed) ast
    (declare (ignore head))
    (build-interval (ev low environment) (ev high environment)
                    low-closed high-closed)))

(defun build-interval (low-value high-value low-closed high-closed)
  (let ((interval (make-interval low-value high-value
                                 low-closed high-closed)))
    ;; an interval whose low bound is above its high bound (or an
    ;; open interval with nothing between the bounds) is a
    ;; construction error, not an empty interval
    (when (and (not (nullp low-value)) (not (nullp high-value))
               (eq t (handler-case
                         (relation :gt (interval-start interval)
                                   (interval-end interval) nil)
                       (cql-error () nil))))
      (cql-fail "the interval ~A is empty" (cql-to-string interval)))
    interval))

(defun ev-tuple (elements environment)
  ;; the element names come interned off the AST, so this builds the
  ;; struct directly rather than going through MAKE-TUPLE. Written out
  ;; rather than mapped: MAP to a SIMPLE-VECTOR over a list is the
  ;; generic sequence path, and this runs once per row of a query.
  (let* ((width (length elements))
         (names (make-array width))
         (values (make-array width)))
    (loop for (name . expression) in elements
          for index from 0
          do (setf (svref names index) name
                   (svref values index) (ev expression environment)))
    (%make-cql-tuple names values)))

(defun ev-instance (type-name elements environment)
  (instance-value type-name (ev-tuple elements environment)))

(defun instance-value (type-name tuple)
  (if (string-equal "Quantity" (let ((dot (position #\. type-name
                                                    :from-end t)))
                                 (if dot (subseq type-name (1+ dot))
                                     type-name)))
      (let ((value (tuple-member tuple "value"))
            (unit (tuple-member tuple "unit")))
        (if (numericp value)
            (quantity-result (rational-of value)
                             (if (stringp unit) unit "1"))
            tuple))
      tuple))

(defun ev-code (ast environment)
  (destructuring-bind (head code system display) ast
    (declare (ignore head))
    (let* ((reference (gethash system
                               (environment-terminologies environment)))
           (resolved (if reference (terminology-id reference) system)))
      (if display
          (make-tuple '("code" "system" "display")
                      (list code resolved display))
          (make-tuple '("code" "system") (list code resolved))))))

(defun ev-concept (ast environment)
  (destructuring-bind (head codes display) ast
    (declare (ignore head))
    (let ((values (coerce (mapcar (lambda (code) (ev code environment)) codes)
                          'simple-vector)))
      (if display
          (make-tuple '("codes" "display") (list values display))
          (make-tuple '("codes") (list values))))))

(defun ev-ident (name environment)
  (let ((binding (assoc name (environment-bindings environment)
                        :test #'string=)))
    (cond (binding (cdr binding))
          ((gethash name (environment-defines environment))
           (define-value name environment))
          ((nth-value 1 (gethash name (environment-parameters environment)))
           (gethash name (environment-parameters environment)))
          ((gethash name (environment-terminologies environment)))
          (t (cql-fail "no definition named ~A" name)))))

(defun ev-parameter (name environment)
  (multiple-value-bind (value presentp)
      (gethash name (environment-parameters environment))
    (if presentp value +null+)))

(defun ev-path (base name)
  (cond ((nullp base) +null+)
        ((tuplep base) (values (tuple-member base name)))
        (t (cql-fail "~A has no member ~A" (type-name base) name))))

(defun ev-index (base index)
  (null-propagating (base index)
    (unless (integerp index) (cql-fail "an index must be an Integer"))
    (cond ((stringp base)
           (if (< -1 index (length base)) (string (char base index)) +null+))
          ((vectorp base)
           (if (< -1 index (length base)) (aref base index) +null+))
          (t (cql-fail "~A cannot be indexed" (type-name base))))))

(defun ev-binary (ast environment)
  (destructuring-bind (head op left right &optional precision) ast
    (declare (ignore head))
    (case op
      ;; short-circuiting keeps a null-producing right operand from
      ;; being evaluated when the left already decides the answer
      (:and (let ((l (boolean-of (ev left environment))))
              (if (eq l nil) nil (three-valued-and l (boolean-of
                                                      (ev right environment))))))
      (:or (let ((l (boolean-of (ev left environment))))
             (if (eq l t) t (three-valued-or l (boolean-of
                                                (ev right environment))))))
      (:implies (let ((l (boolean-of (ev left environment))))
                  (if (eq l nil)
                      t
                      (three-valued-or (three-valued-not l)
                                       (boolean-of (ev right environment))))))
      (t
       (binary-values op (ev left environment) (ev right environment)
                      precision)))))

(defun binary-values (op l r precision)
  (case op
    (:xor (xor-values l r))
    (:eq (equality-test l r))
    (:neq (three-valued-not (equality-test l r)))
    (:equiv (cql-equivalent l r))
    (:nequiv (not (cql-equivalent l r)))
    ((:lt :lte :gt :gte) (ordering-test op l r))
    (:in (membership l r precision))
    (:contains (membership r l precision))
    (:union (set-operation :union l r))
    (:intersect (set-operation :intersect l r))
    (:except (set-operation :except l r))
    (:concat (concat-strings l r))
    (t (arithmetic op l r))))

(defun xor-values (l r)
  (null-propagating (l r) (not (eq (boolean-of l) (boolean-of r)))))

(defun ordering-test (op left right)
  (if (and (or (interval-p left) (interval-p right))
           (not (and (interval-p left) (interval-p right))))
      ;; an uncertainty (a duration between imprecise dates) is carried
      ;; as an Interval; comparing it to a point answers only when the
      ;; whole range falls on one side
      (range-ordering op left right)
      (let ((order (cql-compare left right)))
        (if (nullp order)
            +null+
            (ecase op
              (:lt (< order 0)) (:lte (<= order 0))
              (:gt (> order 0)) (:gte (>= order 0)))))))

(defun range-ordering (op left right)
  (multiple-value-bind (left-low left-high) (as-range left)
    (multiple-value-bind (right-low right-high) (as-range right)
      (let ((decided (ecase op
                       (:lt (relation :lt left-high right-low nil))
                       (:lte (relation :lte left-high right-low nil))
                       (:gt (relation :gt left-low right-high nil))
                       (:gte (relation :gte left-low right-high nil))))
            (refuted (ecase op
                       (:lt (relation :gte left-low right-high nil))
                       (:lte (relation :gt left-low right-high nil))
                       (:gt (relation :lte left-high right-low nil))
                       (:gte (relation :lt left-high right-low nil)))))
        (cond ((eq decided t) t)
              ((eq refuted t) nil)
              (t +null+))))))

(defun equality-test (left right)
  (if (and (or (interval-p left) (interval-p right))
           (not (and (interval-p left) (interval-p right))))
      (let ((interval (if (interval-p left) left right))
            (point (if (interval-p left) right left)))
        (cond ((eq t (relation :eq (interval-start interval)
                               (interval-end interval) nil))
               (cql-equal (interval-start interval) point))
              ((eq t (three-valued-or
                      (relation :lt point (interval-start interval) nil)
                      (relation :gt point (interval-end interval) nil)))
               nil)
              (t +null+)))
      (cql-equal left right)))

(defun ev-unary (op operand environment)
  (let ((value (ev operand environment)))
    (ecase op
      (:negate (null-propagating (value) (negate-value value)))
      (:plus value)
      (:not (three-valued-not (boolean-of value)))
      (:exists (exists-p value)))))

(defun negate-value (value)
  (cond ((integerp value) (- value))
        ((fhirpath:fp-decimal-p value)
         (decimal-result (- (fhirpath:fp-decimal-value value))))
        ((fhirpath:quantity-p value)
         (quantity-result (- (fhirpath:quantity-value value))
                          (fhirpath:quantity-unit value)))
        (t (cql-fail "cannot negate ~A" (type-name value)))))

(defun exists-p (value)
  (cond ((nullp value) nil)
        ((and (vectorp value) (not (stringp value)))
         (and (some (lambda (item) (not (nullp item))) value) t))
        (t t)))

(defun concat-strings (left right)
  (let ((l (if (nullp left) "" left))
        (r (if (nullp right) "" right)))
    (unless (and (stringp l) (stringp r))
      (cql-fail "& expects Strings"))
    (concatenate 'string l r)))

(defun ev-case (ast environment)
  (destructuring-bind (head comparand items otherwise) ast
    (declare (ignore head))
    (let ((value (when comparand (ev comparand environment))))
      (loop for (test . result) in items
            do (let ((hit (if comparand
                              (cql-equal value (ev test environment))
                              (ev test environment))))
                 (when (eq hit t) (return (ev result environment))))
            finally (return (ev otherwise environment))))))

(defun ev-is-boolean (ast environment)
  (destructuring-bind (head expression which notp) ast
    (declare (ignore head))
    (let* ((value (ev expression environment))
           (result (ecase which
                     (:null (nullp value))
                     (:true (eq value t))
                     (:false (eq value nil)))))
      (if notp (not result) result))))

(defun ev-between (ast environment)
  (destructuring-bind (head expression low high properly) ast
    (declare (ignore head))
    (let ((value (ev expression environment))
          (l (ev low environment))
          (h (ev high environment)))
      (three-valued-and
       (ordering-test (if properly :gt :gte) value l)
       (ordering-test (if properly :lt :lte) value h)))))

(defun decimal-result (rational) (make-decimal rational nil))

(defun quantity-result (value unit) (fhirpath:make-quantity value unit nil))

(defun arithmetic (op left right)
  (null-propagating (left right)
    (cond ((and (stringp left) (stringp right) (eq op :add))
           (concatenate 'string left right))
          ((and (fhirpath:temporal-p left) (fhirpath:quantity-p right)
                (member op '(:add :subtract)))
           (temporal-plus left right (if (eq op :add) 1 -1)))
          ((or (interval-p left) (interval-p right))
           ;; an uncertainty carried as an Interval stays one through
           ;; arithmetic: the result spans the extremes of the corners
           (interval-arithmetic op left right))
          ((or (fhirpath:quantity-p left) (fhirpath:quantity-p right))
           (quantity-arithmetic op left right))
          ((and (numericp left) (numericp right))
           (number-arithmetic op (rational-of left) (rational-of right)
                              (and (integerp left) (integerp right))))
          (t (cql-fail "cannot apply ~(~A~) to ~A and ~A"
                       op (type-name left) (type-name right))))))

(defun interval-arithmetic (op left right)
  (multiple-value-bind (left-low left-high) (as-range left)
    (multiple-value-bind (right-low right-high) (as-range right)
      (let ((corners (list (arithmetic op left-low right-low)
                           (arithmetic op left-low right-high)
                           (arithmetic op left-high right-low)
                           (arithmetic op left-high right-high))))
        (if (some #'nullp corners)
            +null+
            (make-interval (reduce #'min-value corners)
                           (reduce #'max-value corners)))))))

(defun number-arithmetic (op left right integers)
  (flet ((wrap (rational) (if integers rational (decimal-result rational))))
    (ecase op
      (:add (wrap (+ left right)))
      (:subtract (wrap (- left right)))
      (:multiply (wrap (* left right)))
      (:divide (if (zerop right) +null+ (decimal-result (/ left right))))
      (:truncated-divide (if (zerop right) +null+ (wrap (truncate left right))))
      (:modulo (if (zerop right) +null+ (wrap (rem left right))))
      (:power (power-of left right integers)))))

(defun power-of (base exponent integers)
  (cond ((and (integerp exponent) (or (not (zerop base)) (>= exponent 0)))
         ;; exact: 2^-2 is 1/4, never a float artefact
         (let ((result (expt base exponent)))
           (if (and integers (integerp result)) result (decimal-result result))))
        ((zerop base) (if (plusp exponent) (decimal-result 0) +null+))
        ((minusp base) +null+)
        (t (decimal-result
            (round-to-scale (handler-case
                                (expt (coerce base 'double-float)
                                      (coerce exponent 'double-float))
                              (arithmetic-error ()
                                (cql-fail "numeric overflow"))))))))

(defun quantity-arithmetic (op left right)
  (let ((left-quantity (fhirpath:quantity-p left))
        (right-quantity (fhirpath:quantity-p right)))
    (cond
      ((and left-quantity right-quantity)
       (case op
         ((:add :subtract :modulo) (quantity-sum op left right))
         ((:multiply :divide) (quantity-product op left right))
         (:truncated-divide
          ;; `div` is the one place the unit algebra is overridden:
          ;; the quotient of two lengths is dimensionless, while the
          ;; suite asks for the left operand's unit back
          ;; (TruncatedDivide10d1ByNeg3D1Quantity wants `10.1 'cm' div
          ;; -3.1 'cm'` to be -3.0 'cm', TruncatedDivide414By206DQuantity
          ;; the same for metres). The spec text says nothing about the
          ;; unit of a truncated quotient, so the suite decides: the
          ;; left unit stays, and only commensurable operands answer at
          ;; all. The quotient is the same in whichever unit the two
          ;; are read, so taking the granular pair costs nothing and
          ;; refuses the special units the way the neighbours do.
          (multiple-value-bind (l r unit) (granular-values left right)
            (cond ((or (null unit) (zerop r)) +null+)
                  (t (quantity-result (truncate l r)
                                      (fhirpath:quantity-unit left))))))
         (t (cql-fail "cannot apply ~(~A~) to two quantities" op))))
      (left-quantity
       (let ((value (fhirpath:quantity-value left))
             (unit (fhirpath:quantity-unit left))
             (number (rational-of right)))
         (case op
           ((:multiply :divide :truncated-divide :modulo)
            (cond ((not (operable-unit-p unit)) +null+)
                  ((and (not (eq op :multiply)) (zerop number)) +null+)
                  (t (quantity-result
                      (ecase op
                        (:multiply (* value number))
                        (:divide (/ value number))
                        (:truncated-divide (truncate value number))
                        (:modulo (rem value number)))
                      unit))))
           (t (cql-fail "cannot apply ~(~A~) to a Quantity and a number" op)))))
      (t
       (let ((number (rational-of left))
             (value (fhirpath:quantity-value right))
             (unit (fhirpath:quantity-unit right)))
         (case op
           (:multiply (if (operable-unit-p unit)
                          (quantity-result (* number value) unit)
                          +null+))
           (t (cql-fail "cannot apply ~(~A~) to a number and a Quantity"
                        op))))))))

(defun operable-unit-p (unit)
  (or (null unit)                       ; no unit is the unity unit
      (and (not (fhirpath::special-unit-quantity-p unit))
           (or (fhirpath::calendar-months unit)
               (and (fhirpath::unit-base unit) t)))))

(defun granular-values (left right)
  (let ((one (fhirpath::quantity-convert
              (fhirpath:make-quantity 1 (fhirpath:quantity-unit right))
              (fhirpath:quantity-unit left)))
        (l (fhirpath:quantity-value left))
        (r (fhirpath:quantity-value right)))
    (cond ((null one) nil)
          ((>= one 1) (values l (* r one) (fhirpath:quantity-unit left)))
          (t (values (/ l one) r (fhirpath:quantity-unit right))))))

(defun quantity-sum (op left right)
  (multiple-value-bind (l r unit) (granular-values left right)
    (if (null unit)
        +null+
        (ecase op
          (:add (quantity-result (+ l r) unit))
          (:subtract (quantity-result (- l r) unit))
          (:modulo (if (zerop r) +null+ (quantity-result (rem l r) unit)))))))

(defun quantity-product (op left right)
  (let ((result (fhirpath::quantity-multiply (if (eq op :multiply) '* '/)
                                             left right)))
    (if (eq result :empty) +null+ result)))

(defun round-to-scale (double &optional (scale +decimal-scale+))
  (let ((factor (expt 10 scale)))
    (/ (round (* (rational double) factor)) factor)))

(defun membership (element container precision)
  (cond ((interval-p container) (interval-contains container element precision))
        ((terminology-p container) (valueset-membership element container))
        ((nullp container) nil)
        ((and (vectorp container) (not (stringp container)))
         (if (nullp element)
             (and (some #'nullp container) t)
             (and (some (lambda (item) (eq t (cql-equal element item)))
                        container)
                  t)))
        (t (cql-fail "in expects a List or an Interval"))))

(defun valueset-membership (element valueset)
  (if (null *valueset-member*)
      +null+
      (let ((verdicts (loop for (system . code) in (codes-of element)
                            collect (funcall *valueset-member*
                                             (terminology-id valueset)
                                             system code))))
        (cond ((member :in verdicts) t)
              ((member :unknown verdicts) +null+)
              (verdicts nil)
              (t +null+)))))

(defun codes-of (value)
  (cond ((stringp value) (list (cons nil value)))
        ((tuplep value)
         (multiple-value-bind (codes presentp) (tuple-member value "codes")
           (cond ((and presentp codes)
                  (loop for code across (if (and (vectorp codes)
                                                 (not (stringp codes)))
                                            codes
                                            (vector codes))
                        append (codes-of code)))
                 (t (let ((code (tuple-member value "code")))
                      (when (stringp code)
                        (let ((system (tuple-member value "system")))
                          (list (cons (and (stringp system) system)
                                      code)))))))))
        (t '())))

(defun list-includes (outer inner properly)
  (let ((items (if (nullp outer) (vector) (list-of outer)))
        (elements (if (and (vectorp inner) (not (stringp inner)))
                      inner
                      (vector inner))))
    (and (every (lambda (element) (eq t (membership element items nil)))
                elements)
         (or (not properly) (> (length items) (length elements))))))

(defun list-of (value)
  (cond ((and (vectorp value) (not (stringp value))) value)
        (t (cql-fail "expected a List, got ~A" (type-name value)))))

(defun set-operation (op left right)
  (cond ((and (interval-p left) (interval-p right))
         (interval-set-operation op left right))
        ((or (nullp left) (nullp right))
         ;; a null list operand is treated as the empty list by union,
         ;; but the specification leaves the whole result null for the
         ;; interval forms, which the branch above has already handled
         (if (nullp left)
             (if (nullp right) +null+ right)
             left))
        (t
         (let ((l (list-of left)) (r (list-of right)))
           (ecase op
             (:union (distinct-vector (concatenate 'simple-vector l r)))
             (:intersect
              (distinct-vector
               (coerce (loop for item across l
                             when (eq t (membership item r nil)) collect item)
                       'simple-vector)))
             (:except
              (distinct-vector
               (coerce (loop for item across l
                             unless (eq t (membership item r nil))
                               collect item)
                       'simple-vector))))))))

(defun distinct-vector (vector)
  (let ((filter (make-distinct-filter)))
    (coerce (loop for item across vector
                  when (distinct-new-p filter item) collect item)
            'simple-vector)))

(defun type-test (value specifier)
  (ecase (first specifier)
    (:named (let ((key (named-type-key (second specifier))))
              (cond ((null key) nil)
                    ((eq key :any) (not (nullp value)))
                    ((nullp value) nil)
                    ((eq key :long) (integerp value))
                    (t (eq key (type-key value))))))
    (:list-type (and (vectorp value) (not (stringp value)) t))
    (:interval-type (interval-p value))
    (:tuple-type (tuplep value))
    (:choice-type (and (some (lambda (option) (type-test value option))
                             (second specifier))
                       t))))

(defun type-cast (value specifier)
  (cond ((nullp value) +null+)
        ((type-test value specifier) value)
        ;; Integer widens to Decimal and both widen to Quantity
        ((and (equal specifier '(:named "Decimal")) (integerp value))
         (decimal-result value))
        ((and (equal specifier '(:named "Quantity")) (numericp value))
         (quantity-result (rational-of value) "1"))
        (t +null+)))

(defun ev-convert (value target)
  (ecase (first target)
    (:unit (convert-quantity value (second target)))
    (:type (let ((key (named-type-key (second (second target)))))
             (if key (convert-to key value) (type-cast value (second target)))))))

(defun convert-quantity (value unit)
  (null-propagating (value)
    (unless (fhirpath:quantity-p value)
      (cql-fail "convert to a unit expects a Quantity"))
    (let ((amount (or (fhirpath::quantity-convert value unit)
                      (special-convert value unit))))
      (if amount (quantity-result amount unit) +null+))))

(defun special-convert (quantity unit)
  (let ((from (fhirpath::ucum-unit (fhirpath:quantity-unit quantity)))
        (to (fhirpath::ucum-unit unit)))
    (when (and from to)
      (handler-case
          (let ((amount (ucum:convert (fhirpath:quantity-value quantity)
                                      from to)))
            (if (floatp amount) (round-to-scale amount) amount))
        (ucum:ucum-error () nil)))))

(defun as-range (value)
  (if (interval-p value)
      (values (interval-start value) (interval-end value))
      (values value value)))

(defun compare-at (left right precision)
  (if (or (nullp left) (nullp right))
      +null+
      (cql-compare left right precision)))

(defun relation (op left right precision)
  (let ((order (compare-at left right precision)))
    (if (nullp order)
        +null+
        (ecase op
          (:lt (< order 0)) (:lte (<= order 0)) (:eq (= order 0))
          (:gte (>= order 0)) (:gt (> order 0))))))

(defun interval-contains (interval point &optional precision)
  (cond ((nullp interval) +null+)
        ((interval-p point)
         (interval-includes interval point nil precision))
        ((nullp point) +null+)
        (t (three-valued-and
            (relation :gte point (interval-start interval) precision)
            (relation :lte point (interval-end interval) precision)))))

(defun interval-includes (outer inner properly precision)
  (multiple-value-bind (inner-start inner-end) (as-range inner)
    (let ((covers (three-valued-and
                   (relation :lte (interval-start outer) inner-start precision)
                   (relation :gte (interval-end outer) inner-end precision))))
      (cond ((not properly) covers)
            ;; a point is properly included only strictly inside: an
            ;; interval does not properly include its own boundary
            ((not (interval-p inner))
             (three-valued-and
              (relation :lt (interval-start outer) inner-start precision)
              (relation :gt (interval-end outer) inner-end precision)))
            (t (three-valued-and
                covers
                (three-valued-or
                 (relation :lt (interval-start outer) inner-start precision)
                 (relation :gt (interval-end outer) inner-end precision))))))))

(defun interval-set-operation (op left right)
  (let ((ls (interval-start left)) (le (interval-end left))
        (rs (interval-start right)) (re (interval-end right)))
    (if (some #'nullp (list ls le rs re))
        +null+
        (ecase op
          (:union
           (if (eq t (three-valued-or (intervals-overlap-p left right)
                                      (intervals-meet-p left right)))
               (make-interval (min-value ls rs) (max-value le re))
               +null+))
          (:intersect
           (if (eq t (intervals-overlap-p left right))
               (make-interval (max-value ls rs) (min-value le re))
               +null+))
          (:except
           (cond ((not (eq t (intervals-overlap-p left right))) left)
                 ((and (eq t (relation :lt ls rs nil))
                       (eq t (relation :lte le re nil)))
                  (make-interval ls (step-value rs -1)))
                 ((and (eq t (relation :gte ls rs nil))
                       (eq t (relation :gt le re nil)))
                  (make-interval (step-value re 1) le))
                 (t +null+)))))))

(defun min-value (left right)
  (if (eq t (relation :lte left right nil)) left right))

(defun max-value (left right)
  (if (eq t (relation :gte left right nil)) left right))

(defun intervals-overlap-p (left right &optional precision)
  (multiple-value-bind (ls le) (as-range left)
    (multiple-value-bind (rs re) (as-range right)
      (three-valued-and (relation :lte ls re precision)
                        (relation :gte le rs precision)))))

(defun intervals-meet-p (left right &optional precision)
  (three-valued-or (intervals-meet-before-p left right precision)
                   (intervals-meet-before-p right left precision)))

(defun intervals-meet-before-p (left right precision)
  (multiple-value-bind (ls le) (as-range left)
    (declare (ignore ls))
    (multiple-value-bind (rs re) (as-range right)
      (declare (ignore re))
      (if (or (nullp le) (nullp rs))
          +null+
          (handler-case (relation :eq (step-value le 1) rs precision)
            (cql-error () nil))))))

(defun ev-boundary (which value)
  (null-propagating (value)
    (multiple-value-bind (start end) (as-range value)
      (if (eq which :start) start end))))

(defun ev-step (value direction)
  (null-propagating (value) (step-value value direction)))

(defun ev-width (value)
  (null-propagating (value)
    (unless (interval-p value) (cql-fail "width expects an Interval"))
    (let ((start (interval-start value)) (end (interval-end value)))
      (null-propagating (start end) (arithmetic :subtract end start)))))

(defun singleton-from (value)
  (cond ((nullp value) +null+)
        ((and (vectorp value) (not (stringp value)))
         (case (length value)
           (0 +null+)
           (1 (aref value 0))
           (t (cql-fail "singleton from a list of ~D elements"
                        (length value)))))
        (t value)))

(defun point-from (value)
  (null-propagating (value)
    (unless (interval-p value) (cql-fail "point from expects an Interval"))
    (let ((start (interval-start value)) (end (interval-end value)))
      (cond ((or (nullp start) (nullp end)) +null+)
            ((eq t (relation :eq start end nil)) start)
            (t (cql-fail "point from a non-unit interval"))))))

(defun ev-timing (phrase left right)
  (when (and (or (nullp left) (nullp right))
             (not (member (timing-kind phrase) '(:includes :included-in))))
    (return-from ev-timing +null+))
  (let ((precision (timing-precision phrase))
        (left-value (apply-selector left (timing-left-selector phrase)))
        (right-value (apply-selector right (timing-right-selector phrase))))
    (multiple-value-bind (ls le) (as-range left-value)
      (multiple-value-bind (rs re) (as-range right-value)
        (ecase (timing-kind phrase)
          (:concurrent-with
           (ecase (timing-relation phrase)
             (:as (three-valued-and (relation :eq ls rs precision)
                                    (relation :eq le re precision)))
             (:or-before (relation :lte le rs precision))
             (:or-after (relation :gte ls re precision))))
          (:includes (includes-range left-value right-value
                                     (timing-properly phrase) precision))
          (:included-in (includes-range right-value left-value
                                        (timing-properly phrase) precision))
          (:before-after (ev-before-after phrase ls le rs re precision))
          (:meets
           (ecase (timing-relation phrase)
             ((nil) (intervals-meet-p left-value right-value precision))
             (:before (intervals-meet-before-p left-value right-value
                                               precision))
             (:after (intervals-meet-before-p right-value left-value
                                              precision))))
          (:overlaps
           (let ((overlaps (intervals-overlap-p left-value right-value
                                                precision)))
             (ecase (timing-relation phrase)
               ((nil) overlaps)
               (:before (three-valued-and overlaps
                                          (relation :lt ls rs precision)))
               (:after (three-valued-and overlaps
                                         (relation :gt le re precision))))))
          (:starts (three-valued-and (relation :eq ls rs precision)
                                     (relation :lte le re precision)))
          (:ends (three-valued-and (relation :eq le re precision)
                                   (relation :gte ls rs precision)))
          (:within (ev-within phrase ls le rs re)))))))

(defun apply-selector (value selector)
  (if selector
      (multiple-value-bind (start end) (as-range value)
        (if (eq selector :start) start end))
      value))

(defun includes-range (outer inner properly precision)
  (cond ((interval-p outer)
         (interval-includes outer inner properly precision))
        ((nullp outer)
         ;; a null list against a list operand leaves the answer
         ;; undecided; against a single element it behaves as empty
         (if (and (vectorp inner) (not (stringp inner)))
             +null+
             (list-includes outer inner properly)))
        ((and (vectorp outer) (not (stringp outer)))
         (list-includes outer inner properly))
        (t
         ;; a point includes only itself, and never properly
         (multiple-value-bind (inner-start inner-end) (as-range inner)
           (if properly
               nil
               (three-valued-and (relation :eq outer inner-start precision)
                                 (relation :eq outer inner-end precision)))))))

(defun ev-before-after (phrase ls le rs re precision)
  (let* ((after (eq (timing-relation phrase) :after))
         (near (if after ls le))
         (far (if after re rs))
         (or-equal (timing-or-equal phrase))
         (offset (timing-offset phrase)))
    (if (null offset)
        (relation (if after (if or-equal :gte :gt) (if or-equal :lte :lt))
                  near far precision)
        (let* ((quantity offset)
               (unit (fhirpath::normalize-unit (fhirpath:quantity-unit quantity)))
               (amount (fhirpath:quantity-value quantity))
               (distance (duration-between (unit-precision unit)
                                           (if after far near)
                                           (if after near far))))
          (if (nullp distance)
              +null+
              (let ((measured (rational-of distance)))
                (ecase (or (timing-offset-qualifier phrase) :exact)
                  (:exact (= measured amount))
                  (:or-more (>= measured amount))
                  (:or-less (<= measured amount))
                  (:more-than (> measured amount))
                  (:less-than (< measured amount)))))))))

(defun ev-within (phrase ls le rs re)
  (declare (ignore le))
  (let* ((quantity (timing-offset phrase))
         (unit (fhirpath::normalize-unit (fhirpath:quantity-unit quantity)))
         (amount (fhirpath:quantity-value quantity))
         (low (duration-between (unit-precision unit) rs ls))
         (high (duration-between (unit-precision unit) ls re)))
    (if (or (nullp low) (nullp high))
        +null+
        (and (<= (abs (rational-of low)) amount)
             (<= (abs (rational-of high)) amount)))))

(defun unit-precision (unit)
  (let ((key (intern (string-upcase unit) :keyword)))
    (if (assoc key +precision-index+) key (cql-fail "~A is not a duration" unit))))

(defparameter +unit-milliseconds+
  '((:millisecond . 1) (:second . 1000) (:minute . 60000)
    (:hour . 3600000) (:day . 86400000) (:week . 604800000)))

(defun day-number (year month day)
  (let* ((a (floor (- 14 month) 12))
         (y (+ year 4800 (- a)))
         (m (+ month (* 12 a) -3)))
    (+ day (floor (+ (* 153 m) 2) 5) (* 365 y) (floor y 4)
       (- (floor y 100)) (floor y 400) -32045)))

(defun instant-milliseconds (fields)
  (+ (* (day-number (or (aref fields 0) 1) (or (aref fields 1) 1)
                    (or (aref fields 2) 1))
        86400000)
     (* (or (aref fields 3) 0) 3600000)
     (* (or (aref fields 4) 0) 60000)
     (* (or (aref fields 5) 0) 1000)
     (or (aref fields 6) 0)))

(defun compare-fields-from (left right start)
  (loop for index from start to 6
        for l = (aref left index) for r = (aref right index)
        do (cond ((or (null l) (null r)) (return 0))
                 ((< l r) (return -1))
                 ((> l r) (return 1)))
        finally (return 0)))

(defun duration-fields (precision a b)
  (case precision
    (:year (let ((years (- (aref b 0) (aref a 0)))
                 (order (compare-fields-from a b 1)))
             ;; a positive span shrinks by one when the tail of the
             ;; later date falls before the tail of the earlier one
             (cond ((and (plusp years) (plusp order)) (1- years))
                   ((and (minusp years) (minusp order)) (1+ years))
                   (t years))))
    (:month (let ((months (- (+ (* 12 (aref b 0)) (aref b 1))
                             (+ (* 12 (aref a 0)) (aref a 1))))
                  (order (compare-fields-from a b 2)))
              (cond ((and (plusp months) (plusp order)) (1- months))
                    ((and (minusp months) (minusp order)) (1+ months))
                    (t months))))
    (t (truncate (- (instant-milliseconds b) (instant-milliseconds a))
                 (cdr (assoc precision +unit-milliseconds+))))))

(defun uncertainty-range (temporal)
  (let* ((kind (fhirpath:temporal-kind temporal))
         (fields (temporal-fields temporal))
         (start (if (eq kind :time) 3 0))
         ;; The finest component of the type, which for a DateTime or a
         ;; Time is the second: CQL's millisecond is the fraction of
         ;; the second component rather than a component of its own, so
         ;; @T07:00:00 names one instant while @T07:00 names a minute
         ;; of them.
         (limit (if (eq kind :date) 2 5)))
    (if (>= (fields-precision fields) limit)
        (values fields fields)
        (values (fill-fields fields limit :low start)
                (fill-fields fields limit :high start)))))

(defun measure-between (precision left right measure)
  (null-propagating (left right)
    (unless (and (fhirpath:temporal-p left) (fhirpath:temporal-p right))
      (cql-fail "a duration is measured between two date/time values"))
    (multiple-value-bind (left-low left-high) (uncertainty-range left)
      (multiple-value-bind (right-low right-high) (uncertainty-range right)
        (let ((low (funcall measure precision left-high right-low))
              (high (funcall measure precision left-low right-high)))
          (if (= low high) low (make-interval (min low high) (max low high))))))))

(defun duration-between (precision left right)
  (measure-between precision left right #'duration-fields))

(defun difference-fields (precision a b)
  (- (boundary-index b precision) (boundary-index a precision)))

(defun difference-between (precision left right)
  (measure-between precision left right #'difference-fields))

(defun boundary-index (fields precision)
  (ecase precision
    (:year (aref fields 0))
    (:month (+ (* 12 (aref fields 0)) (aref fields 1)))
    ;; CQL weeks begin on Sunday; the day-number epoch is a Monday
    (:week (floor (+ (day-number (aref fields 0) (aref fields 1)
                                 (aref fields 2))
                     1)
                  7))
    ((:day :hour :minute :second :millisecond)
     (floor (instant-milliseconds fields)
            (cdr (assoc precision +unit-milliseconds+))))))

(defun interval-duration (precision value measure)
  (null-propagating (value)
    (unless (interval-p value)
      (cql-fail "duration/difference of expects an Interval"))
    (funcall measure precision (interval-start value) (interval-end value))))

(defun ev-component (component value)
  (null-propagating (value)
    (unless (fhirpath:temporal-p value)
      (cql-fail "cannot extract ~(~A~) from ~A" component (type-name value)))
    (let ((fields (temporal-fields value :adjust nil)))
      (case component
        (:date (let ((copy (make-array 7 :initial-element nil)))
                 (dotimes (index 3) (setf (aref copy index) (aref fields index)))
                 (if (aref copy 0) (make-temporal-from-fields :date copy) +null+)))
        (:time (let ((copy (make-array 7 :initial-element nil)))
                 (loop for index from 3 to 6
                       do (setf (aref copy index) (aref fields index)))
                 (if (aref copy 3) (make-temporal-from-fields :time copy) +null+)))
        ((:timezone :timezoneoffset)
         (let ((offset (fhirpath::temporal-offset value)))
           (if offset (decimal-result (/ offset 60)) +null+)))
        (t (or (aref fields (precision-index component)) +null+))))))

(defun environment-now (environment)
  (let ((cell (environment-clock environment)))
    (or (first cell)
        (setf (first cell)
              (or *now*
                  (multiple-value-bind (second minute hour day month year)
                      (decode-universal-time (get-universal-time) 0)
                    (fhirpath::normalize-temporal
                     :datetime (list year month day hour minute second) 0
                     nil)))))))

(defparameter +coarser-unit+
  '((:millisecond :second 1000) (:second :minute 60) (:minute :hour 60)
    (:hour :day 24) (:day :month 30) (:month :year 12)))

(defun truncate-into (amount from to)
  (cond ((eq from to) amount)
        ;; a year is 365 days, not twelve thirty-day months
        ((and (eq from :day) (eq to :year)) (truncate amount 365))
        (t (let ((entry (assoc from +coarser-unit+)))
             (unless entry (cql-fail "cannot convert ~(~A~) to ~(~A~)" from to))
             (truncate-into (truncate amount (third entry))
                            (second entry) to)))))

(defun temporal-plus (temporal quantity sign)
  (let* ((raw-unit (fhirpath:quantity-unit quantity))
         (unit (fhirpath::normalize-unit raw-unit)))
    (when (member raw-unit '("a" "mo") :test #'string=)
      (cql-fail "cannot add the mean UCUM duration '~A' to a date" raw-unit))
    (let* ((key (or (calendar-key unit)
                    (cql-fail "~A is not a duration" raw-unit)))
           (amount (truncate (* sign (fhirpath:quantity-value quantity))))
           (fields (temporal-fields temporal :adjust nil))
           (own (fields-precision fields))
           (target (aref #(:year :month :day :hour :minute :second :millisecond)
                         (max 0 own))))
      (when (eq key :week) (setf key :day amount (* amount 7)))
      (when (> (precision-index key) (precision-index target))
        (setf amount (truncate-into amount key target) key target))
      (add-at-precision temporal fields key amount))))

(defun add-at-precision (temporal fields precision amount)
  (let ((kind (fhirpath:temporal-kind temporal))
        (result (copy-seq fields)))
    (case precision
      ((:year :month)
       (let* ((months (+ (* 12 (or (aref result 0) 0)) (1- (or (aref result 1) 1))
                         (if (eq precision :year) (* 12 amount) amount))))
         (multiple-value-bind (year month) (floor months 12)
           (setf (aref result 0) year)
           (when (aref result 1) (setf (aref result 1) (1+ month)))
           ;; clamp into the target month rather than spilling over
           (when (aref result 2)
             (setf (aref result 2)
                   (min (aref result 2)
                        (fhirpath::month-days year (1+ month))))))))
      (t
       (let* ((milliseconds (+ (instant-milliseconds result)
                               (* amount (cdr (assoc precision
                                                     +unit-milliseconds+)))))
              (present (fields-precision result)))
         (multiple-value-bind (days rest) (floor milliseconds 86400000)
           (multiple-value-bind (year month day) (date-from-day-number days)
             (when (aref result 0) (setf (aref result 0) year))
             (when (aref result 1) (setf (aref result 1) month))
             (when (aref result 2) (setf (aref result 2) day)))
           (multiple-value-bind (hours rest) (floor rest 3600000)
             (multiple-value-bind (minutes rest) (floor rest 60000)
               (multiple-value-bind (seconds rest) (floor rest 1000)
                 (when (>= present 3) (setf (aref result 3) hours))
                 (when (>= present 4) (setf (aref result 4) minutes))
                 (when (>= present 5) (setf (aref result 5) seconds))
                 (when (>= present 6) (setf (aref result 6) rest)))))))))
    (unless (or (eq kind :time)
                (<= 1 (aref result 0) 9999))
      (cql-fail "the result is outside the range of ~A" (type-name temporal)))
    (make-temporal-from-fields kind result)))

(defun date-from-day-number (days)
  (let* ((a (+ days 32044))
         (b (floor (+ (* 4 a) 3) 146097))
         (c (- a (floor (* 146097 b) 4)))
         (d (floor (+ (* 4 c) 3) 1461))
         (e (- c (floor (* 1461 d) 4)))
         (m (floor (+ (* 5 e) 2) 153)))
    (values (+ (* 100 b) d -4800 (floor (+ m 2) 12))
            (1+ (mod (+ m 2) 12))
            (1+ (- e (floor (+ (* 153 m) 2) 5))))))

(defun aggregate-values (value)
  (cond ((nullp value) '())
        ((and (vectorp value) (not (stringp value)))
         (loop for item across value unless (nullp item) collect item))
        (t (list value))))

(defun numeric-aggregate (values function)
  (if (null values)
      +null+
      (let ((quantity (find-if #'fhirpath:quantity-p values)))
        (if quantity
            (quantity-result (funcall function (mapcar #'rational-of values))
                             (fhirpath:quantity-unit quantity))
            (let ((result (funcall function (mapcar #'rational-of values))))
              (if (every #'integerp values)
                  (if (integerp result) result (decimal-result result))
                  (decimal-result result)))))))

(defun extreme-value (values which)
  (if (null values)
      +null+
      (reduce (lambda (best item)
                (let ((order (cql-compare item best)))
                  (cond ((nullp order) best)
                        ((if (eq which :min) (minusp order) (plusp order))
                         item)
                        (t best))))
              values)))

(defun median-of (numbers)
  (let* ((sorted (sort (copy-list numbers) #'<))
         (count (length sorted))
         (middle (floor count 2)))
    (if (oddp count)
        (nth middle sorted)
        (/ (+ (nth (1- middle) sorted) (nth middle sorted)) 2))))

(defun variance-of (numbers population)
  (let* ((count (length numbers))
         (mean (/ (reduce #'+ numbers) count))
         (sum (reduce #'+ (mapcar (lambda (n) (expt (- n mean) 2)) numbers))))
    (if (and (not population) (= count 1))
        nil
        (/ sum (if population count (1- count))))))

(defun mode-of (values)
  (let ((counts '()))
    (loop for item in values
          for entry = (find item counts
                            :test (lambda (a b) (cql-equivalent a (car b))))
          do (if entry (incf (cdr entry)) (push (cons item 1) counts)))
    (let ((best (reduce (lambda (a b) (if (>= (cdr a) (cdr b)) a b))
                        (reverse counts))))
      (car best))))

(defun convert-to (key value)
  (null-propagating (value)
    (ecase key
      (:string (cql-to-string value))
      ((:integer :long) (to-integer value))
      (:decimal (to-decimal value))
      (:quantity (to-quantity value))
      (:boolean (to-boolean value))
      (:date (to-temporal value :date))
      (:datetime (to-temporal value :datetime))
      (:time (to-temporal value :time))
      (:any value))))

(defun to-integer (value)
  (cond ((integerp value) value)
        ((eq value t) 1)
        ((eq value nil) 0)
        ((fhirpath:fp-decimal-p value) (truncate (fhirpath:fp-decimal-value value)))
        ((stringp value)
         (handler-case (parse-integer (string-trim " " value))
           (error () +null+)))
        (t +null+)))

(defun to-decimal (value)
  (cond ((fhirpath:fp-decimal-p value) value)
        ((integerp value) (decimal-result value))
        ((eq value t) (decimal-result 1))
        ((eq value nil) (decimal-result 0))
        ((stringp value)
         (handler-case (multiple-value-bind (rational precision)
                           (fhirpath::parse-decimal-rational
                            (string-trim " " value))
                         (make-decimal rational precision))
           (error () +null+)))
        (t +null+)))

(defun to-quantity (value)
  (cond ((fhirpath:quantity-p value) value)
        ((numericp value) (quantity-result (rational-of value) "1"))
        ((stringp value)
         (let* ((trimmed (string-trim " " value))
                (quote-position (position #\' trimmed)))
           (handler-case
               (let ((number (fhirpath::parse-decimal-rational
                              (string-trim " " (subseq trimmed 0
                                                       quote-position))))
                     (unit (if quote-position
                               (string-trim "'" (subseq trimmed quote-position))
                               "1")))
                 (quantity-result number unit))
             (error () +null+))))
        (t +null+)))

(defun to-boolean (value)
  (cond ((member value '(t nil)) value)
        ((numericp value) (let ((number (rational-of value)))
                            (cond ((= number 1) t) ((= number 0) nil)
                                  (t +null+))))
        ((stringp value)
         (let ((text (string-downcase (string-trim " " value))))
           (cond ((member text '("true" "t" "yes" "y" "1") :test #'string=) t)
                 ((member text '("false" "f" "no" "n" "0") :test #'string=) nil)
                 (t +null+))))
        (t +null+)))

(defun to-temporal (value kind)
  (cond ((and (fhirpath:temporal-p value)
              (eq (fhirpath:temporal-kind value) kind))
         value)
        ((and (fhirpath:temporal-p value) (eq kind :datetime)
              (eq (fhirpath:temporal-kind value) :date))
         (fhirpath::parse-temporal
          (concatenate 'string (fhirpath:temporal-text value) "T")))
        ((stringp value)
         (handler-case
             (let* ((text (string-trim " " value))
                    (text (if (eq kind :time)
                              ;; a Time carries no zone in the grammar,
                              ;; so a converted string drops one
                              (strip-offset (if (char= (char text 0) #\T)
                                                text
                                                (concatenate 'string "T" text)))
                              text))
                    (parsed (fhirpath::parse-temporal text))
                    (parsed (if (and (eq kind :datetime)
                                     (eq (fhirpath:temporal-kind parsed) :date))
                                (fhirpath::parse-temporal
                                 (concatenate 'string text "T"))
                                parsed)))
               (if (eq (fhirpath:temporal-kind parsed) kind) parsed +null+))
           (error () +null+)))
        (t +null+)))

(defun strip-offset (text)
  (let ((length (length text)))
    (cond ((and (plusp length) (char= (char text (1- length)) #\Z))
           (subseq text 0 (1- length)))
          ((and (> length 6) (member (char text (- length 6)) '(#\+ #\-))
                (char= (char text (- length 3)) #\:))
           (subseq text 0 (- length 6)))
          (t text))))

(defun ev-aggregate-op (ast environment)
  (destructuring-bind (head op source per) ast
    (declare (ignore head))
    (let ((value (ev source environment)))
      (aggregate-op-value op value (when per (ev per environment))))))

(defun aggregate-op-value (op value per)
  (ecase op
    (:distinct (null-propagating (value) (distinct-vector (list-of value))))
    (:flatten (null-propagating (value) (flatten-list (list-of value))))
    (:collapse (collapse-intervals value per))
    (:expand (expand-intervals value per))))

(defun expand-intervals (value per)
  (null-propagating (value)
    (if (interval-p value)
        (coerce (mapcar #'interval-start (expand-one value per))
                'simple-vector)
        (let ((result '()))
          (loop for item across (list-of value)
                unless (nullp item)
                  do (setf result (append result (expand-one item per))))
          (coerce result 'simple-vector)))))

(defun expand-one (interval per)
  (let ((start (interval-start interval))
        (end (interval-end interval)))
    (when (or (nullp start) (nullp end)) (return-from expand-one '()))
    (if (fhirpath:temporal-p start)
        (expand-temporal start end per)
        (expand-numeric start end per))))

(defun expand-numeric (start end per)
  (let* ((step (if (or (null per) (nullp per)) 1 (rational-of per)))
         (integer-bounds (and (integerp start) (integerp end)))
         ;; an integer bound stands for its whole unit, so a step
         ;; finer than 1 keeps running past the last integer point
         (span (if integer-bounds (1- step) 0))
         (whole (and integer-bounds (integerp step)))
         (result '()))
    (when (plusp step)
      (loop for point = (rational-of start) then (+ point step)
            while (<= (+ point span) (rational-of end))
            do (push (if whole
                         (make-interval point (+ point span))
                         (make-interval (make-decimal point)
                                        (make-decimal point)))
                     result)))
    (nreverse result)))

(defun expand-temporal (start end per)
  (let* ((precision (cond ((or (null per) (nullp per)) nil)
                          ((keywordp per) per)
                          ((fhirpath:quantity-p per)
                           (calendar-key (fhirpath::normalize-unit
                                          (fhirpath:quantity-unit per))))
                          (t (cql-fail "expand per expects a duration"))))
         (step (if (and per (fhirpath:quantity-p per))
                   (truncate (fhirpath:quantity-value per))
                   1))
         (kind (fhirpath:temporal-kind start))
         (precision (or precision
                        (aref #(:year :month :day :hour :minute :second
                                :millisecond)
                              (fields-precision
                               (temporal-fields start :adjust nil)))))
         (limit (precision-index precision)))
    ;; a step finer than either bound's precision expands to nothing
    (when (or (< (fields-precision (temporal-fields start :adjust nil)) limit)
              (< (fields-precision (temporal-fields end :adjust nil)) limit))
      (return-from expand-temporal '()))
    (let ((point (truncate-temporal start kind limit))
          (last (truncate-temporal end kind limit))
          (result '()))
      (let ((unit (string-downcase (symbol-name precision))))
        (loop while (eq t (relation :lte point last nil))
              do (push (make-interval
                        point
                        (if (> step 1)
                            (temporal-plus
                             point (fhirpath:make-quantity (1- step) unit) 1)
                            point))
                       result)
                 (setf point (temporal-plus
                              point (fhirpath:make-quantity step unit) 1))))
      (nreverse result))))

(defun truncate-temporal (temporal kind limit)
  (let ((fields (copy-seq (temporal-fields temporal :adjust nil))))
    (loop for index from (1+ limit) to 6 do (setf (aref fields index) nil))
    (make-temporal-from-fields kind fields)))

(defun flatten-list (vector)
  (coerce (loop for item across vector
                append (if (and (vectorp item) (not (stringp item)))
                           (coerce item 'list)
                           (list item)))
          'simple-vector))

(defun collapse-intervals (value per)
  (declare (ignore per))
  (null-propagating (value)
    (let ((intervals (remove-if (lambda (interval)
                                  (or (nullp interval)
                                      (nullp (interval-start interval))
                                      (nullp (interval-end interval))))
                                (coerce (list-of value) 'list))))
      (let ((sorted (sort (copy-list intervals)
                          (lambda (a b)
                            (eq t (relation :lt (interval-start a)
                                            (interval-start b) nil)))))
            (result '()))
        (dolist (interval sorted)
          (let ((last (first result)))
            (if (and last
                     (eq t (three-valued-or
                            (intervals-overlap-p last interval)
                            (intervals-meet-p last interval))))
                (setf (first result)
                      (make-interval (interval-start last)
                                     (max-value (interval-end last)
                                                (interval-end interval))))
                (push (make-interval (interval-start interval)
                                     (interval-end interval))
                      result))))
        (coerce (nreverse result) 'simple-vector)))))

(defun ev-query (ast environment)
  (destructuring-bind (head inclusions sources lets where return-clause
                       aggregate sort)
      ast
    (declare (ignore head))
    (multiple-value-bind (rows listp) (query-rows sources environment)
      (let ((scopes '()))
        (dolist (row rows)
          (let ((child (bind-all environment row)))
            (loop for (name . expression) in lets
                  do (setf child (bind child name (ev expression child))))
            (when (and (every (lambda (inclusion)
                                (inclusion-satisfied-p inclusion child))
                              inclusions)
                       (or (null where) (eq t (ev where child))))
              (push (cons row child) scopes))))
        (setf scopes (nreverse scopes))
        (if aggregate
            (ev-aggregate-clause aggregate scopes sources environment)
            (let ((values (mapcar (lambda (scope)
                                    (query-element scope sources
                                                   return-clause))
                                  scopes)))
              (when (and return-clause (not (eq (first return-clause) :all)))
                (setf values (coerce (distinct-vector
                                      (coerce values 'simple-vector))
                                     'list)))
              (setf values (sort-query values sort environment))
              (cond (listp (coerce values 'simple-vector))
                    (values (first values))
                    (t +null+))))))))

(defun query-source-values (source environment)
  (source-elements (ev source environment)))

(defun source-elements (value)
  (if (and (vectorp value) (not (stringp value)))
      (values (coerce value 'list) t)
      (values (list value) nil)))

(defun query-rows (sources environment)
  (let ((rows (list '()))
        (listp nil))
    (loop for (alias source) in sources
          do (multiple-value-bind (elements source-list-p)
                 (query-source-values source environment)
               (when source-list-p (setf listp t))
               (setf rows
                     (loop for row in rows
                           append (loop for element in elements
                                        collect (append
                                                 row
                                                 (list (cons alias
                                                             element))))))))
    (values rows listp)))

(defun inclusion-satisfied-p (inclusion environment)
  (destructuring-bind (kind (alias source) condition) inclusion
    (let ((found (loop for element in (query-source-values source environment)
                       thereis (eq t (ev condition
                                         (bind environment alias element))))))
      (if (eq kind :with) found (not found)))))

(defun row-element (row sources)
  (if (null (rest sources))
      (cdr (first row))
      ;; the aliases come interned off the AST, like tuple element names
      (let* ((width (length row))
             (names (make-array width))
             (values (make-array width)))
        (loop for (alias . value) in row
              for index from 0
              do (setf (svref names index) alias
                       (svref values index) value))
        (%make-cql-tuple names values))))

(defun query-element (scope sources return-clause)
  (if return-clause
      (ev (second return-clause) (cdr scope))
      (row-element (car scope) sources)))

(defun ev-aggregate-clause (aggregate scopes sources environment)
  (destructuring-bind (modifier name starting expression) aggregate
    (let ((rows (if (eq modifier :distinct)
                    (distinct-scopes scopes sources)
                    scopes))
          (accumulator (if starting (ev starting environment) +null+)))
      (dolist (scope rows accumulator)
        (setf accumulator
              (ev expression (bind (cdr scope) name accumulator)))))))

(defun distinct-scopes (scopes sources)
  (let ((filter (make-distinct-filter)))
    (loop for scope in scopes
          when (distinct-new-p filter (row-element (car scope) sources))
            collect scope)))

(defun sort-query (values sort environment)
  (if (null sort)
      values
      (ecase (first sort)
        (:direction (sort-by-key values #'identity (second sort)))
        ;; a multi-column sort runs least significant column first, so
        ;; that the stable sort leaves the earlier columns deciding
        (:by (let ((result values))
               (loop for (expression direction) in (reverse (second sort))
                     do (setf result
                              (sort-by-key
                               result
                               (lambda (element)
                                 (ev expression
                                     (sort-scope environment element)))
                               direction)))
               result)))))

(defun sort-by-key (values key direction)
  (stable-sort (copy-list values)
               (lambda (left right)
                 (let ((order (sort-order (funcall key left)
                                          (funcall key right))))
                   (if (eq direction :desc) (plusp order) (minusp order))))))

(defun sort-order (left right)
  (cond ((and (nullp left) (nullp right)) 0)
        ((nullp left) -1)
        ((nullp right) 1)
        (t (let ((order (handler-case (cql-compare left right)
                          (cql-error () 0))))
             (cond ((not (nullp order)) order)
                   ;; two temporals equal as far as their shared
                   ;; precision reaches: the less precise one sorts
                   ;; first, the missing components ordering low the
                   ;; same way a null value does
                   ((and (fhirpath:temporal-p left)
                         (fhirpath:temporal-p right))
                    (let ((l (fields-precision
                              (temporal-fields left :adjust nil)))
                          (r (fields-precision
                              (temporal-fields right :adjust nil))))
                      (cond ((< l r) -1) ((> l r) 1) (t 0))))
                   (t 0))))))

(defun sort-scope (environment element)
  (if (tuplep element)
      (bind-all environment (tuple-pairs element))
      environment))

(defun ev-retrieve (ast environment)
  (destructuring-bind (head context type code-path comparator terminology) ast
    (declare (ignore head comparator))
    (retrieve-value context type code-path
                    (when terminology (ev terminology environment)))))

(defun retrieve-value (context type code-path terminology)
  (when context
    (unsupported "related-context retrieves"))
  (if (null *retrieve*)
      (vector)
      (coerce (funcall *retrieve* type code-path terminology)
              'simple-vector)))

(defvar *builtins* (make-hash-table :test 'equal))

(defmacro defbuiltin (names lambda-list &body body)
  `(let ((function (lambda ,lambda-list ,@body)))
     (dolist (name ',(if (listp names) names (list names)))
       (setf (gethash name *builtins*) function))))

(defun ev-call (name argument-asts environment)
  (let ((definition (gethash name (environment-functions environment))))
    (if definition
        (destructuring-bind (parameters body) definition
          (unless (= (length parameters) (length argument-asts))
            (cql-fail "~A takes ~D argument~:P" name (length parameters)))
          (let ((child environment))
            (loop for (parameter-name nil) in parameters
                  for argument in argument-asts
                  do (setf child (bind child parameter-name
                                       (ev argument environment))))
            (ev body child)))
        (let ((function (gethash name *builtins*))
              (arguments (mapcar (lambda (ast) (ev ast environment))
                                 argument-asts)))
          (unless function (cql-fail "no function named ~A" name))
          (let ((*call-environment* environment))
            (apply function arguments))))))

(defbuiltin "Coalesce" (&rest arguments)
  (let ((values (if (and (= (length arguments) 1)
                         (vectorp (first arguments))
                         (not (stringp (first arguments))))
                    (coerce (first arguments) 'list)
                    arguments)))
    (or (find-if-not #'nullp values) +null+)))

(defbuiltin "IsNull" (value) (nullp value))
(defbuiltin "IsTrue" (value) (eq value t))
(defbuiltin "IsFalse" (value) (eq value nil))
(defbuiltin "Not" (value) (three-valued-not (boolean-of value)))

(defbuiltin "Message" (source &optional condition code severity message)
  (declare (ignore code))
  (when (and (eq condition t) (stringp severity)
             (string-equal severity "Error"))
    (cql-fail "~A" (if (stringp message) message "message")))
  source)

(defbuiltin "Abs" (value)
  (null-propagating (value)
    (cond ((integerp value) (abs value))
          ((fhirpath:fp-decimal-p value)
           (decimal-result (abs (fhirpath:fp-decimal-value value))))
          ((fhirpath:quantity-p value)
           (quantity-result (abs (fhirpath:quantity-value value))
                            (fhirpath:quantity-unit value)))
          (t (cql-fail "Abs expects a number")))))

(defun integer-result (value)
  (if (<= +integer-minimum+ value +integer-maximum+) value +null+))

(defbuiltin "Truncate" (value)
  (null-propagating (value) (integer-result (truncate (rational-of value)))))

(defbuiltin "Floor" (value)
  (null-propagating (value) (integer-result (floor (rational-of value)))))

(defbuiltin "Ceiling" (value)
  (null-propagating (value) (integer-result (ceiling (rational-of value)))))

(defun round-half-away (rational digits)
  (let* ((scale (expt 10 digits))
         (scaled (* rational scale))
         (rounded (if (minusp scaled)
                      (- (floor (+ (- scaled) 1/2)))
                      (floor (+ scaled 1/2)))))
    (/ rounded scale)))

(defbuiltin "Round" (value &optional (digits 0))
  (null-propagating (value digits)
    (decimal-result (round-half-away (rational-of value) digits))))

(defbuiltin "Ln" (value)
  (null-propagating (value)
    (let ((number (rational-of value)))
      (cond ((minusp number) +null+)
            ((zerop number) (cql-fail "Ln(0) is undefined"))
            (t (decimal-result
                (round-to-scale (log (coerce number 'double-float)))))))))

(defbuiltin "Log" (value base)
  (null-propagating (value base)
    (let ((number (rational-of value)) (radix (rational-of base)))
      (cond ((or (minusp number) (minusp radix)) +null+)
            ((or (zerop number) (zerop radix))
             (cql-fail "Log with a zero argument is undefined"))
            ((= radix 1) +null+)
            (t (decimal-result
                (round-to-scale (/ (log (coerce number 'double-float))
                                   (log (coerce radix 'double-float))))))))))

(defbuiltin "Exp" (value)
  (null-propagating (value)
    (decimal-result
     (round-to-scale (handler-case (exp (coerce (rational-of value)
                                                'double-float))
                       (arithmetic-error () (cql-fail "numeric overflow")))))))

(defbuiltin "Power" (base exponent)
  (null-propagating (base exponent)
    (arithmetic :power base exponent)))

(defbuiltin "Sqrt" (value)
  (null-propagating (value)
    (let ((number (rational-of value)))
      (if (minusp number)
          +null+
          (let ((exact (isqrt (numerator number))))
            (if (and (integerp number) (= (* exact exact) number))
                (decimal-result exact)
                (decimal-result
                 (round-to-scale (sqrt (coerce number 'double-float))))))))))

(defbuiltin "Precision" (value)
  (null-propagating (value)
    (cond ((integerp value) 0)
          ((fhirpath:fp-decimal-p value) (or (decimal-precision value) 0))
          ((fhirpath:quantity-p value)
           (or (fhirpath::quantity-precision value) 0))
          ((fhirpath:temporal-p value)
           (temporal-precision-digits value))
          (t (cql-fail "Precision expects a number or a date/time")))))

(defun temporal-precision-digits (value)
  (let ((index (fields-precision (temporal-fields value :adjust nil))))
    (if (eq (fhirpath:temporal-kind value) :time)
        (ecase index (3 2) (4 4) (5 6) (6 9))
        (ecase index (0 4) (1 6) (2 8) (3 10) (4 12) (5 14) (6 17)))))

(defbuiltin "LowBoundary" (value &optional precision)
  (null-propagating (value)
    (boundary-of value precision :low)))

(defbuiltin "HighBoundary" (value &optional precision)
  (null-propagating (value)
    (boundary-of value precision :high)))

(defun boundary-of (value precision which)
  (let ((target (if (or (null precision) (nullp precision))
                    nil
                    precision)))
    (cond ((fhirpath:fp-decimal-p value)
           (decimal-pad (fhirpath:fp-decimal-value value)
                        (or (decimal-precision value) 0)
                        (or target +decimal-scale+) which))
          ((integerp value) value)
          ((fhirpath:quantity-p value)
           (let ((padded (decimal-pad (fhirpath:quantity-value value)
                                      (or (fhirpath::quantity-precision value)
                                          0)
                                      (or target +decimal-scale+) which)))
             (if (nullp padded)
                 +null+
                 (quantity-result (fhirpath:fp-decimal-value padded)
                                  (fhirpath:quantity-unit value)))))
          ((fhirpath:temporal-p value)
           (let* ((fields (temporal-fields value :adjust nil))
                  (kind (fhirpath:temporal-kind value))
                  (limit (if target
                             (temporal-digits-index kind target)
                             (if (eq kind :date) 2 6))))
             (if (null limit)
                 +null+
                 (make-temporal-from-fields kind
                                            (fill-fields fields limit which)))))
          (t +null+))))

(defun decimal-pad (value written target which)
  (if (not (<= 0 target 28))
      +null+
      (let ((scale (expt 10 target)))
        (make-decimal (/ (if (and (eq which :high) (> target written))
                             (+ (truncate (* value scale))
                                (1- (expt 10 (- target written))))
                             (truncate (* value scale)))
                         scale)
                      target))))

(defun temporal-digits-index (kind digits)
  (cdr (assoc digits (if (eq kind :time)
                         '((2 . 3) (4 . 4) (6 . 5) (9 . 6))
                         '((4 . 0) (6 . 1) (8 . 2) (10 . 3) (12 . 4)
                           (14 . 5) (17 . 6))))))

(defbuiltin "Successor" (value) (ev-step value 1))

(defbuiltin "Predecessor" (value) (ev-step value -1))

(defbuiltin "Length" (value)
  (null-propagating (value)
    (if (stringp value) (length value) (length (list-of value)))))

(defbuiltin "Upper" (value)
  (null-propagating (value) (string-upcase value)))

(defbuiltin "Lower" (value)
  (null-propagating (value) (string-downcase value)))

(defbuiltin "Indexer" (value index) (ev-index value index))

(defbuiltin "PositionOf" (pattern argument)
  (null-propagating (pattern argument)
    (or (search pattern argument) -1)))

(defbuiltin "LastPositionOf" (pattern argument)
  (null-propagating (pattern argument)
    (or (search pattern argument :from-end t) -1)))

(defbuiltin "Substring" (argument start &optional length)
  (null-propagating (argument start)
    (if (or (minusp start)
            (and (plusp (cl:length argument)) (>= start (cl:length argument)))
            (> start (cl:length argument)))
        +null+
        (let ((end (if (or (null length) (nullp length))
                       (cl:length argument)
                       (min (cl:length argument) (+ start length)))))
          (subseq argument start (max start end))))))

(defbuiltin "StartsWith" (argument prefix)
  (null-propagating (argument prefix)
    (and (<= (length prefix) (length argument))
         (string= prefix argument :end2 (length prefix)))))

(defbuiltin "EndsWith" (argument suffix)
  (null-propagating (argument suffix)
    (and (<= (length suffix) (length argument))
         (string= suffix argument :start2 (- (length argument)
                                             (length suffix))))))

(defbuiltin "Matches" (argument pattern)
  (null-propagating (argument pattern)
    (tape:pattern-matches-p (fhirpath::regex pattern :full t) argument)))

(defbuiltin "ReplaceMatches" (argument pattern substitution)
  (null-propagating (argument pattern substitution)
    (fhirpath::replace-matches argument pattern
                               (unescape-substitution substitution))))

(defun unescape-substitution (substitution)
  (with-output-to-string (out)
    (loop with skip = nil
          for index from 0 below (length substitution)
          for character = (char substitution index)
          do (cond (skip (write-char character out) (setf skip nil))
                   ((and (char= character #\\)
                         (< (1+ index) (length substitution))
                         (char= (char substitution (1+ index)) #\$))
                    (setf skip t))
                   (t (write-char character out))))))

(defbuiltin "Split" (argument separator)
  (null-propagating (argument)
    ;; a null separator splits nothing: the whole string comes back as
    ;; a one-element list
    (if (nullp separator)
        (vector argument)
        (coerce (split-on-string argument separator) 'simple-vector))))

(defun split-on-string (string separator)
  (if (zerop (length separator))
      (list string)
      (loop for start = 0 then (+ position (length separator))
            for position = (search separator string :start2 start)
            collect (subseq string start position)
            while position)))

(defbuiltin "SplitOnMatches" (argument pattern)
  (null-propagating (argument pattern)
    (coerce (split-on-matches argument pattern) 'simple-vector)))

(defun split-on-matches (string pattern)
  (let* ((engine (handler-case
                     (trex:pattern (fhirpath::dot-matches-all pattern)
                                   :syntax :ecma-262)
                   (error (condition) (cql-fail "SplitOnMatches: ~A" condition))))
         (pieces
           (loop with position = 0
                 for match = (and (< position (length string))
                                  (handler-case
                                      (trex:first-match engine string
                                                        :start position)
                                    (error (condition)
                                      (cql-fail "SplitOnMatches: ~A" condition))))
                 ;; an empty match splits nothing
                 while (and match (< (svref match 0) (svref match 1)))
                 collect (subseq string position (svref match 0)) into pieces
                 do (setf position (svref match 1))
                 finally (return (append pieces
                                         (list (subseq string position)))))))
    ;; trailing empty pieces are dropped, as the gold standard does
    (loop while (and (rest pieces) (string= "" (car (last pieces))))
          do (setf pieces (butlast pieces)))
    pieces))

(defbuiltin "Combine" (source &optional separator)
  (null-propagating (source)
    (let ((separator (if (or (null separator) (nullp separator))
                         ""
                         separator))
          (items (aggregate-values source)))
      (if (null items)
          +null+
          ;; the separator is data, never a format control, and an
          ;; element renders the way ToString renders it
          (with-output-to-string (out)
            (loop for item in items
                  for firstp = t then nil
                  do (unless firstp (write-string separator out))
                     (write-string (cql-to-string item) out)))))))

(defbuiltin "Concatenate" (&rest arguments)
  (if (some #'nullp arguments)
      +null+
      (apply #'concatenate 'string arguments)))

(defbuiltin "ToChars" (value)
  (null-propagating (value) (map 'simple-vector #'string value)))

(defbuiltin "First" (value)
  (null-propagating (value)
    (let ((items (list-of value)))
      (if (zerop (length items)) +null+ (aref items 0)))))

(defbuiltin "Last" (value)
  (null-propagating (value)
    (let ((items (list-of value)))
      (if (zerop (length items)) +null+ (aref items (1- (length items)))))))

(defbuiltin "Tail" (value)
  (null-propagating (value)
    (let ((items (list-of value)))
      (if (zerop (length items)) items (subseq items 1)))))

(defbuiltin "Take" (value count)
  (null-propagating (value)
    (let ((items (list-of value)))
      (if (nullp count)
          (vector)
          (subseq items 0 (max 0 (min (length items) count)))))))

(defbuiltin "Skip" (value count)
  (null-propagating (value count)
    (let ((items (list-of value)))
      (subseq items (max 0 (min (length items) count))))))

(defbuiltin "Slice" (value &optional start end)
  (null-propagating (value)
    (let* ((items (list-of value))
           (count (length items))
           (from (if (or (null start) (nullp start)) 0 start))
           (to (if (or (null end) (nullp end)) count end)))
      ;; negative indices count back from the end, as CQL specifies
      (when (minusp from) (setf from (max 0 (+ count from))))
      (when (minusp to) (setf to (max 0 (+ count to))))
      (setf from (min from count) to (min to count))
      (if (> from to) (vector) (subseq items from to)))))

(defbuiltin "IndexOf" (value element)
  (null-propagating (value element)
    (let ((items (list-of value)))
      (or (position-if (lambda (item) (eq t (cql-equal element item))) items)
          -1))))

(defbuiltin "Distinct" (value)
  (null-propagating (value) (distinct-vector (list-of value))))

(defbuiltin "Flatten" (value)
  (null-propagating (value) (flatten-list (list-of value))))

(defbuiltin "Exists" (value) (exists-p value))

(defbuiltin "SingletonFrom" (value) (singleton-from value))

(defbuiltin "Contains" (container element)
  (membership element container nil))

(defbuiltin "Includes" (outer inner) (includes-range outer inner nil nil))
(defbuiltin "IncludedIn" (inner outer) (includes-range outer inner nil nil))
(defbuiltin "ProperlyIncludes" (outer inner) (includes-range outer inner t nil))
(defbuiltin "ProperlyIncludedIn" (inner outer)
  (includes-range outer inner t nil))

(defbuiltin "ToList" (value)
  (if (nullp value) (vector) (vector value)))

(defbuiltin "Count" (value) (length (aggregate-values value)))

(defbuiltin "Sum" (value)
  (numeric-aggregate (aggregate-values value)
                     (lambda (numbers) (reduce #'+ numbers))))

(defbuiltin "Product" (value)
  (numeric-aggregate (aggregate-values value)
                     (lambda (numbers) (reduce #'* numbers))))

(defbuiltin "Avg" (value)
  (let ((values (aggregate-values value)))
    (if (null values)
        +null+
        (let ((quantity (find-if #'fhirpath:quantity-p values))
              (mean (/ (reduce #'+ (mapcar #'rational-of values))
                       (length values))))
          (if quantity
              (quantity-result mean (fhirpath:quantity-unit quantity))
              (decimal-result mean))))))

(defbuiltin "Median" (value)
  (numeric-aggregate (aggregate-values value) #'median-of))

(defbuiltin "Mode" (value)
  (let ((values (aggregate-values value)))
    (if (null values) +null+ (mode-of values))))

(defun spread (value population squarep)
  (let ((values (aggregate-values value)))
    (if (null values)
        +null+
        (let ((result (variance-of (mapcar #'rational-of values) population)))
          (cond ((null result) +null+)
                (squarep (decimal-result result))
                (t (decimal-result
                    (round-to-scale (sqrt (coerce result 'double-float))))))))))

(defbuiltin "Variance" (value) (spread value nil t))
(defbuiltin "PopulationVariance" (value) (spread value t t))
(defbuiltin "StdDev" (value) (spread value nil nil))
(defbuiltin "PopulationStdDev" (value) (spread value t nil))

(defbuiltin "GeometricMean" (value)
  (let ((values (aggregate-values value)))
    (if (null values)
        +null+
        (decimal-result
         (round-to-scale
          (expt (coerce (reduce #'* (mapcar #'rational-of values))
                        'double-float)
                (/ 1.0d0 (length values))))))))

(defbuiltin "Min" (value) (extreme-value (aggregate-values value) :min))
(defbuiltin "Max" (value) (extreme-value (aggregate-values value) :max))

(defbuiltin "AllTrue" (value)
  (let ((values (aggregate-values value)))
    (every (lambda (item) (eq item t)) values)))

(defbuiltin "AnyTrue" (value)
  (let ((values (aggregate-values value)))
    (and (some (lambda (item) (eq item t)) values) t)))

(defbuiltin "Start" (value)
  (null-propagating (value) (interval-start value)))

(defbuiltin "End" (value)
  (null-propagating (value) (interval-end value)))

(defbuiltin "Width" (value) (ev-width value))

(defbuiltin "PointFrom" (value) (point-from value))

(defbuiltin "Overlaps" (left right)
  (null-propagating (left right) (intervals-overlap-p left right)))

(defbuiltin "ToString" (value)
  (null-propagating (value) (cql-to-string value)))

(defbuiltin ("ToInteger" "ToLong") (value) (convert-to :integer value))
(defbuiltin "ToDecimal" (value) (convert-to :decimal value))
(defbuiltin "ToQuantity" (value) (convert-to :quantity value))
(defbuiltin "ToBoolean" (value) (convert-to :boolean value))
(defbuiltin "ToDate" (value) (convert-to :date value))
(defbuiltin "ToDateTime" (value) (convert-to :datetime value))
(defbuiltin "ToTime" (value) (convert-to :time value))

(defbuiltin "ToConcept" (value)
  ;; a Concept is a tuple whose codes element holds what it was built
  ;; from, so a Code converts by being wrapped and nothing else
  (null-propagating (value) (make-tuple '("codes") (list value))))

(defbuiltin "ToRatio" (value)
  (declare (ignore value))
  (unsupported "the String-to-Ratio conversion"))

(defun temporal-arguments (arguments)
  (let ((given (loop for argument in arguments
                     until (nullp argument)
                     collect (if (integerp argument)
                                 argument
                                 (truncate (rational-of argument))))))
    (and given given)))

(defbuiltin "Date" (&rest arguments)
  (let ((components (temporal-arguments arguments)))
    (if (null components)
        +null+
        (progn (check-temporal-fields :date components)
               (fhirpath::normalize-temporal :date components nil nil)))))

(defbuiltin "DateTime" (&rest arguments)
  (let ((components (temporal-arguments arguments)))
    (if (null components)
        +null+
        (build-datetime components))))

(defun build-datetime (components)
  (check-temporal-fields :datetime (subseq components 0
                                           (min 7 (length components))))
  (let ((offset (when (> (length components) 7)
                  (round (* 60 (nth 7 components)))))
        (fields (subseq components 0 (min 7 (length components)))))
    (multiple-value-bind (body second-precision)
        (if (= (length fields) 7)
            (values (append (subseq fields 0 5)
                            (list (+ (nth 5 fields) (/ (nth 6 fields) 1000))))
                    3)
            (values fields nil))
      (fhirpath::normalize-temporal :datetime body offset second-precision))))

(defbuiltin "Time" (&rest arguments)
  (let ((components (temporal-arguments arguments)))
    (if (null components)
        +null+
        (progn
          (check-temporal-fields :time components)
          (multiple-value-bind (body second-precision)
              (if (= (length components) 4)
                  (values (append (subseq components 0 2)
                                  (list (+ (nth 2 components)
                                           (/ (nth 3 components) 1000))))
                          3)
                  (values components nil))
            (fhirpath::normalize-temporal :time body nil second-precision))))))

(defbuiltin ("Now" "now") ()
  (environment-now *call-environment*))

(defbuiltin ("Today" "today") ()
  (ev-component :date (environment-now *call-environment*)))

(defbuiltin "TimeOfDay" ()
  (ev-component :time (environment-now *call-environment*)))
