;;; SPDX-FileCopyrightText: © 2024 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:schematicl-fhirpath)

(defstruct environment
  "What an evaluation needs besides the expression: variables and model."
  (resource nil)
  ;; %rootResource: "the container resource for the resource that
  ;; contains the original node that is in %context". The same node as
  ;; %resource unless RESOURCE is a contained resource, where it is
  ;; the DomainResource holding it. NIL says the two coincide; a
  ;; function is a thunk returning the container, forced at most once,
  ;; so a caller holding a tape materialises it only when asked.
  (root-resource nil)
  (now (parse-temporal "2026-01-01T00:00:00Z"))
  (vars (make-hash-table :test 'equal))
  ;; the ModelProvider; NIL evaluates model-less
  (model nil))

(defvar *environment*)
(defvar *this* nil)
(defvar *index-var* nil)
(defvar *total* nil)
(defvar *model* nil)
(defvar *types* nil)                    ; value object -> type context (eq)
(defvar *shadows* nil)                  ; primitive value -> _name object (eq)
(defvar *unordered* nil)                ; collection -> T (eq), see MARK-UNORDERED
(defvar *nulls* nil)                    ; _name shadow object -> NULL-ITEM (eq)
(defvar *defined* '())                  ; defineVariable(): name -> collection

;;; The focus of the second argument of defineVariable() is a whole
;;; collection, where *THIS* otherwise holds one item.
(defstruct (whole (:constructor make-whole (items))) items)

(defvar *null-items* t
  "True when a primitive without a value is an item of a collection.")

(defvar *resolver* nil
  "NIL, or a function of a reference string that returns a list of resources.")

(defvar *memberof* nil
  "NIL, or a function of value set URL, system and code that returns :IN, :OUT or :UNKNOWN.")

(defun evaluate (ast environment &key (focus nil focusp) focus-type)
  "The collection that the parsed expression AST yields, as a list."
  (let ((*environment* environment)
        (*model* (environment-model environment))
        (*types* (when (environment-model environment)
                   (make-hash-table :test 'eq)))
        (*shadows* (make-hash-table :test 'eq))
        (*nulls* (make-hash-table :test 'eq))
        (*unordered* (make-hash-table :test 'eq))
        (*defined* '()))
    ;; $this outside any iteration is the evaluation context
    (let ((*this* (if focusp focus (environment-resource environment))))
      (when (and focusp focus-type)
        (annotate focus focus-type))
      ;; null-valued primitives are nodes inside the evaluation, never
      ;; results: a caller gets values, and there is no value here
      (drop-nulls (feval ast)))))

(defun annotatable-p (value)
  (or (hash-table-p value) (stringp value) (fp-decimal-p value)
      (null-item-p value)))

(defun drop-nulls (collection)
  (if (some #'null-item-p collection)
      (remove-if #'null-item-p collection)
      collection))

(defun annotate (value context)
  (when (and *types* context (annotatable-p value))
    (setf (gethash value *types*) context))
  value)

(defun node-type (item)
  (or (and (hash-table-p item)
           (let ((type (gethash "resourceType" item)))
             (and (stringp type) type)))
      (and *types* (annotatable-p item) (gethash item *types*))))

(defun to-fp (raw)
  (cond ((floatp raw) (make-fp-decimal (rationalize raw)))
        (t raw)))

(defun nav (item name)
  ;; a null-valued primitive's whole content is its shadow object, so
  ;; navigation continues there (given[3].id, .extension); the shadow
  ;; carries no declared type, hence no strict model check
  (when (null-item-p item)
    (setf item (null-item-shadow item)))
  (cond
    ((hash-table-p item)
     (let* ((parent (and *model* (node-type item)))
            (types (when parent
                     (element-types *model* parent name))))
       ;; strict model navigation: an element the model does not
       ;; declare on a known type is an error, present in the data or
       ;; not
       (when (and parent (null types)
                  (not (string= name "resourceType"))
                  (known-context-p *model* parent))
         (fp-fail "~A has no element ~A" parent name))
       (multiple-value-bind (value presentp) (gethash name item)
         (if presentp
             (let* ((shadow-value (gethash (concatenate 'string "_" name)
                                           item))
                    (results (flatten-value value shadow-value))
                    (context (and parent
                                  (child-context *model* parent name types))))
               ;; primitive extensions ride in the _name sibling
               (when (and *shadows* shadow-value)
                 (let ((shadows (if (and (vectorp shadow-value)
                                         (not (stringp shadow-value)))
                                    (coerce shadow-value 'list)
                                    (list shadow-value))))
                   (loop for result in results
                         for shadow in shadows
                         ;; a null-valued primitive carries its own
                         ;; shadow; the table is for the others
                         when (and (annotatable-p result)
                                   (not (null-item-p result))
                                   (hash-table-p shadow))
                           do (setf (gethash result *shadows*) shadow))))
               (dolist (result results results)
                 (annotate result context)))
             (let ((results '()))
               (maphash
                (lambda (key value)
                  (when (and (> (length key) (length name))
                             (string= name key :end2 (length name))
                             (upper-case-p (char key (length name))))
                    (let ((suffix (subseq key (length name)))
                          (children (flatten-value value)))
                      ;; declared choice types match the suffix
                      ;; modulo initial case (String vs string)
                      (let ((context
                              (or (find suffix types
                                        :test #'string-equal)
                                  suffix)))
                        (dolist (child children)
                          (annotate child context)))
                      (setf results (append results children)))))
                item)
               results)))))
    (t '())))

(defun null-item-for (shadow)
  (if (and *nulls* (hash-table-p shadow))
      (or (gethash shadow *nulls*)
          (setf (gethash shadow *nulls*) (make-null-item shadow)))
      (make-null-item)))

(defun flatten-value (value &optional shadow)
  (let ((arrayp (and (vectorp value) (not (stringp value)))))
    (cond
      ((not *null-items*)
       (cond ((eq value :null) '())
             (arrayp (loop for element across value
                           unless (eq element :null)
                             collect (to-fp element)))
             (t (list (to-fp value)))))
      ((or arrayp (eq value :null))
       (let* ((values (if arrayp value (vector value)))
              (shadows (cond ((and (vectorp shadow) (not (stringp shadow)))
                              shadow)
                             (shadow (vector shadow))
                             (t #())))
              ;; trailing shadow objects describe primitives the value
              ;; array does not reach; trailing nulls in it describe
              ;; nothing
              (shadowed (1+ (or (position-if #'hash-table-p shadows
                                             :from-end t)
                                -1)))
              (count (if arrayp
                         (max (length values) shadowed)
                         (length values))))
         (loop for index below count
               for element = (if (< index (length values))
                                 (aref values index)
                                 :null)
               collect (if (eq element :null)
                           (null-item-for (when (< index (length shadows))
                                            (aref shadows index)))
                           (to-fp element)))))
      (t (list (to-fp value))))))

(defun node-children (items)
  (loop for raw in items
        ;; a null-valued primitive's children are its shadow's
        for item = (if (null-item-p raw) (null-item-shadow raw) raw)
        when (hash-table-p item)
          append (let ((values '()))
                   (maphash (lambda (key value)
                              (unless (string= key "resourceType")
                                (setf values (append values
                                                     (flatten-value value)))))
                            item)
                   values)))

(defun mark-unordered (collection)
  (when (and *unordered* collection)
    (setf (gethash collection *unordered*) t))
  collection)

(defun ordered (collection what)
  (when (and *unordered* collection (gethash collection *unordered*))
    (fp-fail "~A is not allowed on an unordered collection" what))
  collection)

(defun singleton (collection what &key nulls)
  (unless nulls (setf collection (drop-nulls collection)))
  (cond ((null collection) (values nil nil))
        ((null (rest collection)) (values (first collection) t))
        (t (fp-fail "~A expects a singleton, got ~D items"
                    what (length collection)))))

(defun boolean-value (collection)
  "COLLECTION as a truth value: T, NIL or :EMPTY."
  (cond ((null collection) :empty)
        ;; plurality is decided on the nodes — a null-valued primitive
        ;; beside a boolean still makes the collection plural — but a
        ;; lone one carries no truth value at all
        ((rest collection) (fp-fail "boolean context requires a singleton"))
        ((null-item-p (first collection)) :empty)
        ((eq (first collection) t) t)
        ((eq (first collection) nil) nil)
        (t t)))

(defun from-tribool (value)
  (case value (:empty '()) ((t) '(t)) ((nil) '(nil))))

(defun strict-boolean (collection what)
  (cond ((null collection) :empty)
        ((rest collection) (fp-fail "~A requires a singleton boolean" what))
        ((null-item-p (first collection)) :empty)
        ((member (first collection) '(t nil)) (first collection))
        (t (fp-fail "~A requires a boolean" what))))

(defun coerce-pair (left right)
  (flet ((maybe-temporal (x other)
           (if (and (stringp x) (temporal-p other)
                    (or (find #\- x) (find #\: x)))
               (or (ignore-errors (parse-temporal x)) x)
               x))
         (both-temporal (x y)
           ;; Two resource strings with no literal to key on: an
           ;; invariant like per-1 (start <= end) compares two dateTime
           ;; elements, and lexicographic order is not their order —
           ;; 2019-10-27T02:33+02:00 precedes 2019-10-27T02:20+01:00,
           ;; the hour the clocks went back. Only strings carrying a
           ;; time are coerced: for dates alone the two orders agree,
           ;; and coercing them would only turn precision mismatches
           ;; into empty results.
           (and (stringp x) (stringp y)
                (or (find #\T x) (find #\T y))
                (let ((left (ignore-errors (parse-temporal x)))
                      (right (ignore-errors (parse-temporal y))))
                  (and left right (values left right)))))
         (maybe-quantity (x other)
           (if (and (hash-table-p x) (quantity-p other)
                    (nth-value 1 (gethash "value" x)))
               (make-quantity
                (let ((value (to-fp (gethash "value" x))))
                  (if (fp-decimal-p value) (fp-decimal-value value) value))
                (or (gethash "code" x) (gethash "unit" x) ""))
               x)))
    (multiple-value-bind (both-left both-right) (both-temporal left right)
      (when both-left
        (setf left both-left right both-right)))
    (setf left (maybe-temporal left right)
          right (maybe-temporal right left))
    (setf left (maybe-quantity left right)
          right (maybe-quantity right left))
    (values left right)))

(defun numeric-value (x)
  (cond ((fp-decimal-p x) (fp-decimal-value x))
        ((numberp x) x)
        (t nil)))

(defun fp-equal (left right)
  (multiple-value-setq (left right) (coerce-pair left right))
  (let ((ln (numeric-value left)) (rn (numeric-value right)))
    (cond ;; a null-valued primitive equals only itself, and a raw JSON
          ;; null inside an object equals another null — without this,
          ;; object equality is defeated by any null property
          ((or (eq left :null) (eq right :null)
               (null-item-p left) (null-item-p right))
           (eq left right))
          ((and ln rn) (= ln rn))
          ((and (stringp left) (stringp right)) (string= left right))
          ((and (member left '(t nil)) (member right '(t nil)))
           (eq left right))
          ((and (temporal-p left) (temporal-p right))
           (let ((order (temporal-compare left right)))
             (if (eq order :empty) :empty (zerop order))))
          ((and (quantity-p left) (quantity-p right))
           (multiple-value-bind (lv rv) (quantity-compare-values left right)
             (if lv (= lv rv) :empty)))
          ((and (hash-table-p left) (hash-table-p right))
           (fp-object-equal left right))
          ((and (vectorp left) (vectorp right)
                (not (stringp left)) (not (stringp right)))
           (and (= (length left) (length right))
                (loop for l across left for r across right
                      always (eq t (fp-equal (to-fp l) (to-fp r))))))
          (t nil))))

(defun fp-object-equal (left right)
  (and (= (hash-table-count left) (hash-table-count right))
       (block compare
         (maphash (lambda (key value)
                    (multiple-value-bind (other presentp) (gethash key right)
                      (unless (and presentp
                                   (eq t (fp-equal (to-fp value)
                                                   (to-fp other))))
                        (return-from compare nil))))
                  left)
         t)))

(defun collection-equal (left right)
  (cond ((or (null left) (null right)) :empty)
        ((/= (length left) (length right)) nil)
        (t (let ((undecided nil))
             (loop for l in left for r in right
                   do (case (fp-equal l r)
                        ((nil) (return-from collection-equal nil))
                        (:empty (setf undecided t))
                        (t)))
             (if undecided :empty t)))))

(defun apparent-precision (value rational)
  (or (and (fp-decimal-p value) (fp-decimal-precision value))
      (if (integerp rational)
          0
          (loop for digits from 1 to 8
                for scaled = (* rational (expt 10 digits))
                when (integerp scaled) return digits
                finally (return 8)))))

(defun fp-equivalent (left right)
  (multiple-value-setq (left right) (coerce-pair left right))
  (let ((ln (numeric-value left)) (rn (numeric-value right)))
    (cond ((and ln rn)
           ;; round both to the precision of the least precise operand
           (let* ((precision (min (apparent-precision left ln)
                                  (apparent-precision right rn)))
                  (scale (expt 10 precision)))
             (= (round (* ln scale)) (round (* rn scale)))))
          ((and (stringp left) (stringp right))
           (string-equal (normalize-space left) (normalize-space right)))
          ((and (temporal-p left) (temporal-p right))
           (eql 0 (temporal-compare left right)))
          ((and (quantity-p left) (quantity-p right))
           (multiple-value-bind (lv rv) (quantity-equivalence-values left right)
             (and lv
                  (let* ((precision (min (apparent-precision nil lv)
                                         (apparent-precision nil rv)))
                         (scale (expt 10 precision)))
                    (= (round (* lv scale)) (round (* rv scale)))))))
          (t (eq t (fp-equal left right))))))

(defun normalize-space (string)
  (with-output-to-string (out)
    (let ((in-space nil))
      (loop for char across string
            do (if (member char '(#\Space #\Tab #\Newline #\Return))
                   (setf in-space t)
                   (progn (when (and in-space (plusp (length string)))
                            (write-char #\Space out))
                          (setf in-space nil)
                          (write-char char out)))))))

(defun collection-equivalent (left right)
  (cond ((and (null left) (null right)) t)
        ((/= (length left) (length right)) nil)
        (t (and (subsetp left right :test #'fp-equivalent)
                (subsetp right left :test #'fp-equivalent)))))

(defun fp-compare (op left right)
  (multiple-value-setq (left right) (coerce-pair left right))
  (let ((ln (numeric-value left)) (rn (numeric-value right)))
    (cond ((and ln rn) (funcall (ecase op (< #'<) (> #'>) (<= #'<=) (>= #'>=))
                                ln rn))
          ((and (stringp left) (stringp right))
           (let ((order (if (string< left right) -1
                            (if (string= left right) 0 1))))
             (compare-order op order)))
          ((and (temporal-p left) (temporal-p right))
           (let ((order (temporal-compare left right)))
             (if (eq order :empty) :empty (compare-order op order))))
          ((and (quantity-p left) (quantity-p right))
           (multiple-value-bind (lv rv) (quantity-order-values left right)
             (if lv
                 (funcall (ecase op (< #'<) (> #'>) (<= #'<=) (>= #'>=))
                          lv rv)
                 :empty)))
          (t (fp-fail "cannot compare ~S and ~S" left right)))))

(defun compare-order (op order)
  (ecase op
    (< (minusp order)) (> (plusp order))
    (<= (not (plusp order))) (>= (not (minusp order)))))

(defun decimal-result (rational other-a other-b)
  (if (and (integerp rational)
           (integerp (numeric-value other-a))
           (integerp (numeric-value other-b)))
      rational
      (make-fp-decimal (rational rational))))

(defun fp-arith (op left right)
  (multiple-value-setq (left right) (coerce-pair left right))
  (let ((ln (numeric-value left)) (rn (numeric-value right)))
    (cond
      ((and ln rn)
       (ecase op
         (+ (decimal-result (+ ln rn) left right))
         (- (decimal-result (- ln rn) left right))
         (* (decimal-result (* ln rn) left right))
         (/ (if (zerop rn) :empty (make-fp-decimal (/ ln rn))))
         (div (if (zerop rn) :empty (truncate ln rn)))
         (mod (if (zerop rn)
                  :empty
                  (let ((remainder (rem ln rn)))
                    (if (and (integerp ln) (integerp rn))
                        remainder
                        (make-fp-decimal remainder)))))))
      ((and (stringp left) (stringp right) (eq op '+))
       (concatenate 'string left right))
      ((and (temporal-p left) (quantity-p right) (member op '(+ -)))
       (temporal-add left right (if (eq op '+) 1 -1)))
      ((and (quantity-p left) (quantity-p right) (member op '(* /)))
       (quantity-multiply op left right))
      ((and (quantity-p left) rn (member op '(* /)))
       (cond ((special-unit-quantity-p (quantity-unit left)) :empty)
             ((and (eq op '/) (zerop rn)) :empty)
             (t (make-quantity (funcall (if (eq op '*) #'* #'/)
                                        (quantity-value left) rn)
                               (quantity-unit left)))))
      ((and ln (quantity-p right) (eq op '*))
       (if (special-unit-quantity-p (quantity-unit right))
           :empty
           (make-quantity (* ln (quantity-value right))
                          (quantity-unit right))))
      ;; a number divided by a quantity inverts the unit: `20 / 5 'kg'`
      ;; is `4 '1/kg'`
      ((and ln (quantity-p right) (eq op '/))
       (quantity-multiply op (make-quantity ln "1") right))
      ;; a bare number beside a quantity is a dimensionless quantity for
      ;; addition and subtraction: `3 '1' + 2` is `5 '1'`, and
      ;; `3 - 2 'kg.kg-1'` is `1 '1'` because the unit reduces to unity
      ((and (quantity-p left) rn (member op '(+ -)))
       (quantity-add op left (make-quantity rn "1")))
      ((and ln (quantity-p right) (member op '(+ -)))
       (quantity-add op (make-quantity ln "1") right))
      ((and (quantity-p left) (quantity-p right) (member op '(+ -)))
       (quantity-add op left right))
      (t (fp-fail "cannot apply ~A to ~S and ~S" op left right)))))

(defun navigated-ast-p (ast)
  (and (consp ast)
       (case (first ast)
         ((:root :path) t)
         (:index (navigated-ast-p (second ast)))
         (:call (and (member (third ast)
                             '("first" "last" "single" "tail" "skip" "take"
                               "where")
                             :test #'string=)
                     (navigated-ast-p (second ast))))
         (t nil))))

(defun unannotated-primitive-p (value)
  (or (member value '(t nil)) (integerp value)))

(defun type-match-p (value name &key exact-primitives navigated)
  (let* ((dot (position #\. name))
         (namespace (when dot (subseq name 0 dot)))
         (local (if dot (subseq name (1+ dot)) name)))
    (cond
      ((and navigated *model* (unannotated-primitive-p value)
            (or (equal namespace "System")
                (and (null namespace) (upper-case-p (char local 0)))))
       nil)
      ((or (null namespace) (string= namespace "System"))
       (or (cond ((string= local "Boolean") (member value '(t nil)))
                 ((string= local "Integer") (integerp value))
                 ((string= local "Decimal") (fp-decimal-p value))
                 ((string= local "String") (stringp value))
                 ((string= local "Date") (and (temporal-p value)
                                              (eq (temporal-kind value)
                                                  :date)))
                 ((string= local "DateTime") (and (temporal-p value)
                                                  (eq (temporal-kind value)
                                                      :datetime)))
                 ((string= local "Time") (and (temporal-p value)
                                              (eq (temporal-kind value)
                                                  :time)))
                 ((string= local "Quantity") (quantity-p value)))
           ;; unqualified names fall through to the FHIR model: a FHIR
           ;; Quantity object is(Quantity) even though it is not the
           ;; System type
           (and (null namespace)
                (if (upper-case-p (char local 0))
                    (fhir-type-match value local)
                    (fhir-primitive-match value local exact-primitives)))))
      ((string= namespace "FHIR")
       (if (upper-case-p (char local 0))
           (fhir-type-match value local)
           (fhir-primitive-match value local exact-primitives)))
      (t nil))))

(defun fhir-type-match (value local)
  (let ((annotated (node-type value)))
    (cond ((and annotated *model*)
           (subsumes-p *model* annotated local))
          (annotated (equal annotated local))
          (t (and (hash-table-p value)
                  (equal (gethash "resourceType" value) local))))))

(defun fhir-primitive-match (value local &optional exact)
  (let ((annotated (node-type value)))
    (when (and annotated *model* (model-primitive-p *model* annotated))
      (return-from fhir-primitive-match
        (if exact
            (string= annotated local)
            (and (subsumes-p *model* annotated local) t)))))
  (cond ((string= local "boolean") (member value '(t nil)))
        ((string= local "integer") (integerp value))
        ((string= local "decimal") (or (fp-decimal-p value) (integerp value)))
        ((member local '("string" "uri" "url" "code" "id" "oid" "canonical"
                         "markdown" "base64Binary" "uuid")
                 :test #'string=)
         (stringp value))
        ((member local '("date" "dateTime" "time" "instant") :test #'string=)
         (stringp value))               ; model-less: dates arrive as strings
        (t nil)))

(defun type-name-from-ast (ast)
  (case (first ast)
    (:root (second ast))
    (:path (concatenate 'string (type-name-from-ast (second ast))
                        "." (third ast)))
    (t (fp-fail "expected a type name"))))

(defparameter +system-type-names+
  '("Boolean" "Integer" "Decimal" "String" "Date" "DateTime" "Time"
    "Quantity"))

(defun check-type-name (name)
  (let* ((dot (position #\. name))
         (namespace (when dot (subseq name 0 dot)))
         (local (if dot (subseq name (1+ dot)) name)))
    (when (and *model*
               (cond ((null namespace)
                      (not (or (member local +system-type-names+
                                       :test #'string=)
                               (known-context-p *model* local))))
                     ((string= namespace "FHIR")
                      (not (known-context-p *model* local)))
                     (t nil)))          ; System.Unknown just never matches
      (fp-fail "unknown type ~A" name)))
  name)

(defun cast-type-name (ast)
  (case (first ast)
    (:as (third ast))
    (:call (when (and (string= (third ast) "as") (fourth ast))
             (type-name-from-ast (fourth ast))))
    (t nil)))

(defun check-cast-element (source name)
  (let ((type (cast-type-name source)))
    (when (and type *model*)
      (let* ((dot (position #\. type))
             (namespace (when dot (subseq type 0 dot)))
             (local (if dot (subseq type (1+ dot)) type)))
        (when (and (not (equal namespace "System"))
                   (known-context-p *model* local)
                   (null (element-types *model* local name)))
          (fp-fail "~A has no element ~A" local name))))))

(defun feval (ast)
  (ecase (first ast)
    (:lit (list (second ast)))
    (:empty '())
    (:this (cond ((whole-p *this*) (whole-items *this*))
                 (*this* (list *this*))
                 (t '())))
    (:index-var (if *index-var* (list *index-var*) '()))
    (:total (or *total* '()))
    (:env (env-value (second ast)))
    (:root
     (let ((name (second ast))
           (context (context-collection)))
       (loop for item in context
             append (if (and (hash-table-p item)
                             (equal (gethash "resourceType" item) name))
                        (list item)
                        (nav item name)))))
    (:path
     (let ((base (feval (second ast))))
       ;; an empty collection has no item to navigate from, so a bad
       ;; element name would go unnoticed — except behind a cast, whose
       ;; target type is static
       (when (null base) (check-cast-element (second ast) (third ast)))
       (loop for item in base
             append (nav item (third ast)))))
    (:index
     (let ((base (ordered (feval (second ast)) "the indexer")))
       (multiple-value-bind (index presentp)
           (singleton (feval (third ast)) "indexer")
         (if (and presentp (integerp index) (< -1 index (length base)))
             (list (nth index base))
             '()))))
    (:call (apply #'call-function (third ast) (second ast) (cdddr ast)))
    (:neg (unary-minus (feval (second ast))))
    (:pos (feval (second ast)))
    (:is
     (check-type-name (third ast))
     (multiple-value-bind (value presentp)
         (singleton (feval (second ast)) "is" :nulls t)
       (if presentp
           (list (and (type-match-p value (third ast)
                                    :navigated (navigated-ast-p (second ast)))
                      t))
           '())))
    (:as
     (check-type-name (third ast))
     (multiple-value-bind (value presentp)
         (singleton (feval (second ast)) "as" :nulls t)
       (if (and presentp
                (type-match-p value (third ast) :exact-primitives t))
           (list value)
           '())))
    (:op (binary-op (second ast) (third ast) (fourth ast)))))

(defun context-collection ()
  (cond ((whole-p *this*) (whole-items *this*))
        (*this* (list *this*))
        (t (let ((resource (environment-resource *environment*)))
             (if resource (list resource) '())))))

(defun environment-root (environment)
  (let ((root (environment-root-resource environment)))
    (cond ((functionp root)
           (setf (environment-root-resource environment) (funcall root)))
          (root root)
          (t (environment-resource environment)))))

(defun resolve-fragment (id)
  (let ((root (environment-root *environment*)))
    (cond ((not (hash-table-p root)) '())
          ((string= id "") (list root))
          (t (let ((contained (gethash "contained" root)))
               (and (vectorp contained)
                    (loop for resource across contained
                          when (and (hash-table-p resource)
                                    (equal (gethash "id" resource) id))
                            collect resource)))))))

(defun env-value (name)
  (let ((resource (environment-resource *environment*)))
    (cond ((member name '("context" "resource") :test #'string=)
           (if resource (list resource) '()))
          ((string= name "rootResource")
           (let ((root (environment-root *environment*)))
             (if root (list root) '())))
          ((string= name "ucum") (list "http://unitsofmeasure.org"))
          ((string= name "sct") (list "http://snomed.info/sct"))
          ((string= name "loinc") (list "http://loinc.org"))
          ((and (> (length name) 3) (string= "vs-" name :end2 3))
           (list (concatenate 'string "http://hl7.org/fhir/ValueSet/"
                              (subseq name 3))))
          ((and (> (length name) 4) (string= "ext-" name :end2 4))
           (list (concatenate 'string "http://hl7.org/fhir/StructureDefinition/"
                              (subseq name 4))))
          ((assoc name *defined* :test #'string=)
           (cdr (assoc name *defined* :test #'string=)))
          (t (multiple-value-bind (value presentp)
                 (gethash name (environment-vars *environment*))
               (if presentp value (fp-fail "unknown variable %~A" name)))))))

(defun feval-scoped (ast)
  (let ((*defined* *defined*))
    (feval ast)))

(defun unary-minus (collection)
  (multiple-value-bind (value presentp) (singleton collection "unary -")
    (cond ((not presentp) '())
          ((integerp value) (list (- value)))
          ((fp-decimal-p value)
           (list (make-fp-decimal (- (fp-decimal-value value))
                                  (fp-decimal-precision value))))
          ((quantity-p value)
           (list (make-quantity (- (quantity-value value))
                                (quantity-unit value))))
          (t (fp-fail "cannot negate ~S" value)))))

(defun binary-op (op left-ast right-ast)
  (case op
    (and (let ((left (boolean-value (feval-scoped left-ast)))
               (right (boolean-value (feval-scoped right-ast))))
           (from-tribool
            (cond ((or (eq left nil) (eq right nil)) nil)
                  ((or (eq left :empty) (eq right :empty)) :empty)
                  (t t)))))
    (or (let ((left (boolean-value (feval-scoped left-ast)))
              (right (boolean-value (feval-scoped right-ast))))
          (from-tribool
           (cond ((or (eq left t) (eq right t)) t)
                 ((or (eq left :empty) (eq right :empty)) :empty)
                 (t nil)))))
    (xor (let ((left (boolean-value (feval-scoped left-ast)))
               (right (boolean-value (feval-scoped right-ast))))
           (from-tribool
            (if (or (eq left :empty) (eq right :empty))
                :empty
                (not (eq left right))))))
    (implies (let ((left (boolean-value (feval-scoped left-ast)))
                   (right (boolean-value (feval-scoped right-ast))))
               (from-tribool
                (cond ((eq left nil) t)
                      ((eq right t) t)
                      ((eq left :empty) (if (eq right t) t :empty))
                      ((eq right :empty) :empty)
                      (t right)))))
    (\| (let ((merged '()))
          (dolist (item (append (feval-scoped left-ast) (feval-scoped right-ast)))
            (unless (member item merged
                            :test (lambda (a b) (eq t (fp-equal a b))))
              (push item merged)))
          (nreverse merged)))
    ((= != ~ !~)
     (let ((left (feval-scoped left-ast))
           (right (feval-scoped right-ast)))
       (case op
         (= (from-tribool (collection-equal left right)))
         (!= (from-tribool
              (let ((result (collection-equal left right)))
                (if (eq result :empty) :empty (not result)))))
         (~ (list (collection-equivalent left right)))
         (!~ (list (not (collection-equivalent left right)))))))
    ((in contains-op)
     (let ((needle (feval-scoped (if (eq op 'in) left-ast right-ast)))
           (haystack (feval-scoped (if (eq op 'in) right-ast left-ast))))
       (multiple-value-bind (item presentp) (singleton needle "in" :nulls t)
         (cond ((not presentp) '())
               ((member item haystack
                        :test (lambda (a b) (eq t (fp-equal a b))))
                '(t))
               (t '(nil))))))
    ((< > <= >=)
     (multiple-value-bind (left presentp-l)
         (singleton (feval-scoped left-ast) "comparison")
       (multiple-value-bind (right presentp-r)
           (singleton (feval-scoped right-ast) "comparison")
         (if (and presentp-l presentp-r)
             (from-tribool (fp-compare op left right))
             '()))))
    ((+ - * / div mod)
     (multiple-value-bind (left presentp-l)
         (singleton (feval-scoped left-ast) "arithmetic")
       (multiple-value-bind (right presentp-r)
           (singleton (feval-scoped right-ast) "arithmetic")
         (if (and presentp-l presentp-r)
             (let ((result (fp-arith op left right)))
               (if (eq result :empty) '() (list result)))
             '()))))
    (& (let ((left (singleton (feval-scoped left-ast) "&"))
             (right (singleton (feval-scoped right-ast) "&")))
         (list (concatenate 'string
                            (if (stringp left) left "")
                            (if (stringp right) right "")))))
    (t (fp-fail "unknown operator ~A" op))))

(defun distinct-items (items)
  (let ((result '()) (decidable t))
    (dolist (item items (values (nreverse result) decidable))
      (unless (member item result
                      :test (lambda (a b)
                              (let ((equal (fp-equal a b)))
                                (when (and (eq equal :empty)
                                           (temporal-p a) (temporal-p b))
                                  (setf decidable nil))
                                (eq t equal))))
        (push item result)))))

(defun feval-with (item index thunk-ast)
  (let ((*this* item) (*index-var* index) (*defined* *defined*))
    (feval thunk-ast)))

(defun call-function (name base-ast &rest args)
  (let ((base (if (eq base-ast :context) (context-collection)
                  (feval base-ast))))
    (macrolet ((earg (n) `(feval-scoped (nth ,n args))))
      (flet ((required (collection what)
               ;; empty argument/focus propagates
               (multiple-value-bind (value presentp)
                   (singleton collection what)
                 (unless presentp (return-from call-function '()))
                 value))
             (iterate-boolean (ast &key (on-empty :empty))
               (loop for item in base for index from 0
                     collect (let ((value (boolean-value
                                           (feval-with item index ast))))
                               (if (eq value :empty) on-empty value))))
             (string-focus (what)
               (multiple-value-bind (value presentp) (singleton base what)
                 (cond ((not presentp) (return-from call-function '()))
                       ((stringp value) value)
                       (t (fp-fail "~A requires a string" what))))))
        ;; Dispatch on the keyword rather than on NAME itself: this
        ;; was 97 STRING= tests in a COND, so a call to a function
        ;; near the end compared its name against most of the others
        ;; first, and it dominated the interpreted evaluator under
        ;; load.
        ;;
        ;; FIND-SYMBOL rather than a table of our own, because the
        ;; clause keys below already intern every name this function
        ;; knows and a second list would be one more thing to keep in
        ;; step. A name that is not one of them gives NIL, or at worst
        ;; a keyword no clause names, and lands in the default -- what
        ;; an unknown function should do. Nothing is interned at run
        ;; time, so an unknown name allocates nothing.
        (case (find-symbol name "KEYWORD")
          (:|empty| (list (null base)))
          (:|exists|
           (if args
               (list (loop for item in base for index from 0
                             thereis (eq t (boolean-value
                                            (feval-with item index
                                                        (first args))))))
               (list (and base t))))
          (:|all|
           (list (loop for item in base for index from 0
                       always (eq t (boolean-value
                                     (feval-with item index (first args)))))))
          (:|allTrue| (boolean-aggregate base (lambda (items) (every (lambda (x) (eq x t)) items))))
          (:|anyTrue| (boolean-aggregate base (lambda (items) (and (member t items) t))))
          (:|allFalse| (boolean-aggregate base (lambda (items) (every #'null items))))
          (:|anyFalse| (boolean-aggregate base (lambda (items) (and (member nil items) t))))
          (:|subsetOf|
           (let ((other (earg 0)))
             (list (loop for item in base
                         always (member item other
                                        :test (lambda (a b)
                                                (eq t (fp-equal a b))))))))
          (:|supersetOf|
           (let ((other (earg 0)))
             (list (loop for item in other
                         always (member item base
                                        :test (lambda (a b)
                                                (eq t (fp-equal a b))))))))
          (:|count| (list (length base)))
          (:|distinct|
           (multiple-value-bind (items decidable) (distinct-items base)
             (and decidable items)))
          (:|isDistinct|
           (multiple-value-bind (items decidable) (distinct-items base)
             (and decidable (list (= (length base) (length items))))))
          (:|where|
           (loop for item in base for index from 0
                 when (eq t (boolean-value (feval-with item index
                                                       (first args))))
                   collect item))
          (:|select|
           (loop for item in base for index from 0
                 append (feval-with item index (first args))))
          (:|repeat|
           (let ((seen (copy-list base)) (frontier base))
             (loop while frontier
                   do (let ((next '()))
                        (loop for item in frontier for index from 0
                              do (dolist (new (feval-with item index
                                                          (first args)))
                                   (unless (member new seen
                                                   :test (lambda (a b)
                                                           (eq t (fp-equal a b))))
                                     (push new seen)
                                     (push new next))))
                        (setf frontier (nreverse next))))
             (set-difference seen base
                             :test (lambda (a b) (eq t (fp-equal a b))))))
          (:|ofType|
           (let ((type (check-type-name (type-name-from-ast (first args)))))
             (remove-if-not (lambda (item)
                              (type-match-p item type :exact-primitives t))
                            base)))
          (:|is|           ; function form
           (let ((type (check-type-name (type-name-from-ast (first args)))))
             (multiple-value-bind (value presentp) (singleton base "is" :nulls t)
               (if presentp
                   (list (and (type-match-p
                               value type
                               :navigated (navigated-ast-p base-ast))
                              t))
                   '()))))
          (:|as|
           (let ((type (check-type-name (type-name-from-ast (first args)))))
             (multiple-value-bind (value presentp) (singleton base "as" :nulls t)
               (if (and presentp
                        (type-match-p value type :exact-primitives t))
                   (list value)
                   '()))))
          (:|single|
           (multiple-value-bind (value presentp) (singleton base "single()" :nulls t)
             (if presentp (list value) '())))
          (:|first|
           (let ((base (ordered base "first()")))
             (and base (list (first base)))))
          (:|last|
           (let ((base (ordered base "last()")))
             (and base (last base))))
          (:|tail| (rest (ordered base "tail()")))
          (:|skip|
           (let ((count (required (earg 0) "skip")))
             (nthcdr (max 0 count) (ordered base "skip()"))))
          (:|take|
           (let ((base (ordered base "take()"))
                 (count (required (earg 0) "take")))
             (subseq base 0 (min (max 0 count) (length base)))))
          (:|intersect|
           (let ((other (earg 0)) (result '()))
             (dolist (item base (nreverse result))
               (when (and (member item other
                                  :test (lambda (a b) (eq t (fp-equal a b))))
                          (not (member item result
                                       :test (lambda (a b)
                                               (eq t (fp-equal a b))))))
                 (push item result)))))
          (:|exclude|
           (let ((other (earg 0)))
             (remove-if (lambda (item)
                          (member item other
                                  :test (lambda (a b) (eq t (fp-equal a b)))))
                        base)))
          (:|union|
           (binary-op '\| base-ast (first args)))
          (:|combine| (append base (earg 0)))
          (:|iif|
           (when (rest base)
             (fp-fail "iif focus must be a singleton"))
           (let ((*this* (or (first base) *this*)))
             (let ((condition (strict-boolean (feval-scoped (first args))
                                              "iif")))
               (cond ((eq condition t) (feval-scoped (second args)))
                     ((cddr args) (feval-scoped (third args)))
                     (t '())))))
          (:|not|
           (let ((value (boolean-value base)))
             (from-tribool (case value
                             (:empty :empty) ((t) nil) ((nil) t)))))
          (:|toBoolean| (convert-boolean base))
          (:|convertsToBoolean|
           (conversion-flag (convert-boolean base) base))
          (:|toInteger| (convert-integer base))
          (:|convertsToInteger|
           (conversion-flag (convert-integer base) base))
          ;; FHIRPath Long is 64-bit; CL integers are bignums, so there
          ;; is nothing to range-check. R5's integer64 travels as a
          ;; digit string, which CONVERT-INTEGER already accepts.
          (:|toLong| (convert-integer base))
          (:|convertsToLong|
           (conversion-flag (convert-integer base) base))
          (:|toDecimal| (convert-decimal base))
          (:|convertsToDecimal|
           (conversion-flag (convert-decimal base) base))
          (:|toString| (convert-string base))
          (:|convertsToString|
           (conversion-flag (convert-string base) base))
          (:|toQuantity| (convert-quantity base))
          (:|convertsToQuantity|
           (conversion-flag (convert-quantity base) base))
          (:|toDate| (convert-temporal base :date))
          (:|convertsToDate|
           (conversion-flag (convert-temporal base :date) base))
          (:|toDateTime| (convert-temporal base :datetime))
          (:|convertsToDateTime|
           (conversion-flag (convert-temporal base :datetime) base))
          (:|toTime| (convert-temporal base :time))
          (:|convertsToTime|
           (conversion-flag (convert-temporal base :time) base))
          (:|indexOf|
           (let ((haystack (string-focus "indexOf"))
                 (needle (required (earg 0) "indexOf")))
             (list (or (search needle haystack) -1))))
          (:|substring|
           (let* ((string (string-focus "substring"))
                  (start (required (earg 0) "substring")))
             (if (< -1 start (length string))
                 (if (rest args)
                     ;; an empty length is no length: the rest of the
                     ;; string; a negative one takes nothing
                     (multiple-value-bind (count presentp)
                         (singleton (earg 1) "substring")
                       (list (if presentp
                                 (subseq string start
                                         (min (length string)
                                              (+ start (max 0 count))))
                                 (subseq string start))))
                     (list (subseq string start)))
                 '())))
          (:|startsWith|
           (let ((string (string-focus "startsWith"))
                 (prefix (required (earg 0) "startsWith")))
             (list (and (<= (length prefix) (length string))
                        (string= prefix string :end2 (length prefix))))))
          (:|endsWith|
           (let ((string (string-focus "endsWith"))
                 (suffix (required (earg 0) "endsWith")))
             (list (and (<= (length suffix) (length string))
                        (string= suffix string
                                 :start2 (- (length string)
                                            (length suffix)))))))
          (:|contains|
           (let ((string (string-focus "contains"))
                 (needle (required (earg 0) "contains")))
             (list (and (or (zerop (length needle))
                            (search needle string))
                        t))))
          (:|upper| (list (string-upcase (string-focus "upper"))))
          (:|lower|
           (list (string-downcase (string-focus "lower"))))
          (:|replace|
           (let ((string (string-focus "replace"))
                 (pattern (required (earg 0) "replace"))
                 (substitution (required (earg 1) "replace")))
             (list (replace-all string pattern substitution))))
          (:|matches|
           (let ((string (string-focus "matches"))
                 (pattern (required (earg 0) "matches")))
             (list (tape:pattern-matches-p (regex pattern) string))))
          (:|replaceMatches|
           (let ((string (string-focus "replaceMatches"))
                 (pattern (required (earg 0) "replaceMatches"))
                 (substitution (required (earg 1) "replaceMatches")))
             (when (zerop (length pattern))
               (return-from call-function (list string)))
             (list (replace-matches string pattern substitution))))
          (:|length| (list (length (string-focus "length"))))
          (:|toChars|
           (map 'list #'string (string-focus "toChars")))
          (:|abs|
           (multiple-value-bind (value presentp) (singleton base "abs")
             (cond ((not presentp) '())
                   ((quantity-p value)
                    (list (make-quantity (abs (quantity-value value))
                                         (quantity-unit value)
                                         (quantity-precision value))))
                   (t (math-unary base #'abs)))))
          (:|ceiling|
           (math-unary base (lambda (x) (ceiling x)) :integerize t))
          (:|floor|
           (math-unary base (lambda (x) (floor x)) :integerize t))
          (:|truncate|
           (math-unary base (lambda (x) (truncate x)) :integerize t))
          (:|round|
           (multiple-value-bind (value presentp) (singleton base "round")
             (if presentp
                 ;; an absent — or empty — accuracy rounds to integer
                 (let ((precision (or (and args (singleton (earg 0) "round")) 0))
                       (rational (numeric-value value)))
                   (let ((scale (expt 10 precision)))
                     (list (let ((rounded (/ (round (* rational scale))
                                             scale)))
                             (if (zerop precision)
                                 (round rational)
                                 (make-fp-decimal rounded))))))
                 '())))
          (:|sqrt|
           (math-double base (lambda (x) (sqrt x)) :domain #'(lambda (x) (>= x 0))))
          (:|ln|
           (math-double base (lambda (x) (log x)) :domain #'plusp))
          (:|log|
           (multiple-value-bind (value presentp) (singleton base "log")
             (multiple-value-bind (logbase basep) (singleton (earg 0) "log")
               ;; an empty base propagates, like any empty argument
               (if (and presentp basep (plusp (numeric-value value)))
                   (list (make-fp-decimal
                          (rationalize
                           (log (coerce (numeric-value value) 'double-float)
                                (coerce (numeric-value logbase)
                                        'double-float)))))
                   '()))))
          (:|exp|
           (math-double base (lambda (x) (exp x))))
          (:|power|
           (multiple-value-bind (value presentp) (singleton base "power")
             (multiple-value-bind (raw-exponent exponentp)
                 (singleton (earg 0) "power")
               ;; an empty exponent propagates, like any empty argument
               (if (and presentp exponentp)
                   (let* ((exponent (numeric-value raw-exponent))
                          (base-number (numeric-value value)))
                     (if (and (minusp base-number)
                              (not (integerp exponent)))
                         '()
                         (list (let ((result (expt base-number exponent)))
                                 (if (and (integerp value) (integerp result))
                                     result
                                     (make-fp-decimal
                                      (rationalize
                                       (coerce result 'double-float))))))))
                   '()))))
          (:|children| (mark-unordered (node-children base)))
          (:|descendants|
           ;; repeat(children()), the input itself excluded — recursive
           ;; backbones (CodeSystem.concept.concept) come along
           (mark-unordered
            (loop with frontier = (node-children base)
                  while frontier
                  append frontier into all
                  do (setf frontier (node-children frontier))
                  finally (return all))))
          (:|extension|
           (let ((url (required (earg 0) "extension")))
             (loop for item in base
                   append (remove-if-not
                           (lambda (extension)
                             (and (hash-table-p extension)
                                  (equal (gethash "url" extension) url)))
                           (append
                            (nav item "extension")
                            ;; primitive extensions from the _name shadow
                            (let ((shadow (and *shadows*
                                               (annotatable-p item)
                                               (gethash item *shadows*))))
                              (when shadow (nav shadow "extension"))))))))
          (:|hasValue|
           (list (and (= (length base) 1)
                      (not (hash-table-p (first base)))
                      (not (null-item-p (first base)))
                      (not (and (vectorp (first base))
                                (not (stringp (first base))))))))
          (:|trace| base)
          (:|defineVariable|
           (let ((name (required (earg 0) "defineVariable")))
             (when (or (not (stringp name))
                       (assoc name *defined* :test #'string=)
                       (ignore-errors (env-value name) t))
               (fp-fail "defineVariable: %~A is already defined" name))
             (let ((value (if (rest args)
                              (let ((*this* (if (and base (null (rest base)))
                                                (first base)
                                                (make-whole base))))
                                (feval-scoped (second args)))
                              base)))
               (push (cons name value) *defined*))
             base))
          (:|conformsTo|
           (let ((url (required (earg 0) "conformsTo")))
             (multiple-value-bind (value presentp)
                 (singleton base "conformsTo")
               (let ((tail (let ((slash (position #\/ url :from-end t)))
                             (if slash (subseq url (1+ slash)) url))))
                 (when (and *model* (not (known-context-p *model* tail)))
                   (fp-fail "conformsTo: unknown profile ~A" url))
                 (if (and presentp (hash-table-p value))
                     (list (equal (gethash "resourceType" value) tail))
                     '())))))
          ((:|lowBoundary| :|highBoundary|)
           (let ((which (if (string= name "lowBoundary") :low :high))
                 (target (and args (singleton (earg 0) name))))
             (multiple-value-bind (value presentp) (singleton base name)
               (flet ((emit (result) (if result (list result) '())))
                 (cond ((not presentp) '())
                       ((integerp value)
                        (emit (decimal-boundary value 0 target which)))
                       ((fp-decimal-p value)
                        (emit (decimal-boundary (fp-decimal-value value)
                                                (fp-decimal-precision value)
                                                target which)))
                       ((quantity-p value)
                        (let ((bound (decimal-boundary
                                      (quantity-value value)
                                      (quantity-precision value)
                                      target which)))
                          (emit (and bound
                                     (make-quantity
                                      (fp-decimal-value bound)
                                      (quantity-unit value)
                                      (fp-decimal-precision bound))))))
                       ((temporal-p value)
                        (emit (temporal-boundary value which target)))
                       ;; a date or time of the resource is a string
                       ;; until something asks for its value
                       ((and (stringp value)
                             (ignore-errors (parse-temporal value)))
                        (emit (temporal-boundary
                               ;; a dateTime that holds a date only is
                               ;; still a point in time
                               (parse-temporal
                                (if (and (member (node-type value)
                                                 '("dateTime" "instant")
                                                 :test #'equal)
                                         (not (find #\T value)))
                                    (concatenate 'string value "T")
                                    value))
                               which target)))
                       (t (fp-fail "~A: unsupported operand" name)))))))
          (:|type|
           (loop for item in base
                 collect (let ((info (make-hash-table :test 'equal)))
                           (multiple-value-bind (namespace local)
                               (value-type-info
                                item (navigated-ast-p base-ast))
                             (setf (gethash "namespace" info) namespace
                                   (gethash "name" info) local))
                           info)))
          (:|sort|
           (if args
               (let* ((criteria (mapcar (lambda (arg)
                                          (if (eq (first arg) :neg)
                                              (cons (second arg) t)
                                              (cons arg nil)))
                                        args))
                      (keyed (loop for item in base for index from 0
                                   collect
                                   ;; each key stays a collection: an
                                   ;; absent key must not be mistaken
                                   ;; for a false one
                                   (cons (mapcar
                                          (lambda (criterion)
                                            (let ((key (feval-with
                                                        item index
                                                        (car criterion))))
                                              (singleton key "sort")
                                              key))
                                          criteria)
                                         item))))
                 (mapcar #'cdr
                         (stable-sort keyed
                                      (lambda (a b)
                                        (sorted-before-p a b criteria))
                                      :key #'car)))
               (stable-sort (copy-list base) #'natural-less)))
          (:|aggregate|
           (let ((*total* (if (rest args) (feval-scoped (second args)) '())))
             (loop for item in base for index from 0
                   do (setf *total* (feval-with item index (first args))))
             *total*))
          (:|trim|
           (list (string-trim '(#\Space #\Tab #\Newline #\Return)
                              (string-focus "trim"))))
          (:|split|
           (let ((string (string-focus "split"))
                 (separator (required (earg 0) "split")))
             (if (zerop (length separator))
                 (map 'list #'string string)
                 (split-on-string string separator))))
          (:|join|
           (let ((separator (if args (singleton (earg 0) "join") "")))
             ;; nothing to join is nothing, where one empty string
             ;; joins to itself
             (unless base (return-from call-function '()))
             (list (with-output-to-string (out)
                     ;; a value context: null-valued primitives
                     ;; contribute nothing, not even a separator
                     (loop for (item . more) on (drop-nulls base)
                           do (princ item out)
                              (when more (princ separator out)))))))
          (:|matchesFull|
           (let ((string (string-focus "matchesFull"))
                 (pattern (required (earg 0) "matchesFull")))
             (list (tape:pattern-matches-p (regex pattern :full t) string))))
          (:|encode|
           (list (encode-string (string-focus "encode")
                                (singleton (earg 0) "encode"))))
          (:|decode|
           (list (decode-string (string-focus "decode")
                                (singleton (earg 0) "decode"))))
          (:|escape|
           (list (escape-string (string-focus "escape")
                                (singleton (earg 0) "escape"))))
          (:|unescape|
           (list (unescape-string (string-focus "unescape")
                                  (singleton (earg 0) "unescape"))))
          (:|precision|
           (multiple-value-bind (value presentp) (singleton base "precision")
             (cond ((not presentp) '())
                   ((fp-decimal-p value)
                    (list (or (fp-decimal-precision value) 0)))
                   ((integerp value) (list 0))
                   ((temporal-p value)
                    (list (count-if #'digit-char-p (temporal-text value))))
                   (t (fp-fail "precision: unsupported operand")))))
          (:|comparable|
           (multiple-value-bind (value presentp) (singleton base "comparable")
             (let ((other (singleton (earg 0) "comparable")))
               (if (and presentp (quantity-p value) (quantity-p other))
                   (list (and (quantity-compare-values value other) t))
                   '()))))
          (:|resolve|
           (loop for item in base
                 for reference = (cond ((stringp item) item)
                                       ((hash-table-p item)
                                        (let ((value (gethash "reference"
                                                              item)))
                                          (and (stringp value) value))))
                 when reference
                   append (cond ((and (plusp (length reference))
                                      (char= (char reference 0) #\#))
                                 (resolve-fragment (subseq reference 1)))
                                (*resolver* (funcall *resolver* reference)))))
          (:|memberOf|
           (let ((url (required (earg 0) "memberOf")))
             (loop for item in base
                   append (from-tribool
                           (case (membership-verdict item url)
                             (:in t)
                             (:out nil)
                             (t :empty))))))
          ;; narrative checks: vacuous truth, as the FHIR reference
          ;; implementations answer it — the XHTML is not parsed here
          (:|htmlChecks|
           (multiple-value-bind (value presentp) (singleton base "htmlChecks")
             (declare (ignore value))
             (if presentp (list t) '())))
          (:|now| (list (environment-now *environment*)))
          (:|today|
           (let ((now (environment-now *environment*)))
             (list (parse-temporal (subseq (temporal-text now) 0 10)))))
          (:|timeOfDay|
           (list (parse-temporal "T00:00:00")))
          ((:|section| :|entry| :|entryIn| :|resources| :|resourcesIn|
            :|sameSubject| :|hasCoding|)
           (document-function name base (mapcar #'feval args)))
          (t (fp-fail "unknown function ~A" name)))))))

(defun membership-verdict (item url)
  (flet ((ask (system code)
           (if (stringp code)
               (funcall *memberof* url system code)
               :unknown)))
    (cond
      ((null *memberof*) :unknown)
      ((stringp item) (ask nil item))
      ((not (hash-table-p item)) :unknown)
      ((gethash "coding" item)
       (let ((verdicts
               (loop for coding in (flatten-value (gethash "coding" item))
                     when (hash-table-p coding)
                       collect (ask (gethash "system" coding)
                                    (gethash "code" coding)))))
         (cond ((member :in verdicts) :in)
               ((member :unknown verdicts) :unknown)
               (verdicts :out)
               (t :unknown))))       ; text-only concepts stay undecided
      (t (ask (gethash "system" item) (gethash "code" item))))))

(defun document-parameter (collection)
  (cond ((null collection) :ignore)
        ((rest collection) (throw 'document-empty '()))
        (t (first collection))))

(defun coding-matches-p (coding system code &optional (version :ignore))
  (flet ((matches (wanted key)
           (or (eq wanted :ignore)
               (and (stringp wanted) (equal wanted (gethash key coding))))))
    (and (hash-table-p coding)
         (matches system "system") (matches code "code")
         (matches version "version"))))

(defun concept-codings (concept)
  (when (hash-table-p concept)
    (remove-if-not #'hash-table-p (flatten-value (gethash "coding" concept)))))

(defun resource-concepts (resource)
  (loop for key in '("code" "vaccineCode" "medicationCodeableConcept"
                     "medication")
        for value = (gethash key resource)
        when (hash-table-p value)
          collect (if (hash-table-p (gethash "concept" value))
                      (gethash "concept" value)
                      value)))

(defun resource-coded-p (resource system code)
  (loop for concept in (resource-concepts resource)
          thereis (some (lambda (coding) (coding-matches-p coding system code))
                        (concept-codings concept))))

(defun bundle-entries (bundle)
  (remove-if-not #'hash-table-p (flatten-value (gethash "entry" bundle))))

(defun bundle-resources (bundle)
  (loop for entry in (bundle-entries bundle)
        for resource = (gethash "resource" entry)
        when (hash-table-p resource) collect resource))

(defun resource-of-type-p (item type)
  (and (hash-table-p item) (equal (gethash "resourceType" item) type)))

(defun evaluation-document ()
  (let ((resource (environment-resource *environment*)))
    (and (resource-of-type-p resource "Bundle")
         (equal (gethash "type" resource) "document")
         resource)))

(defun composition-entry (bundle)
  (find-if (lambda (entry)
             (resource-of-type-p (gethash "resource" entry) "Composition"))
           (bundle-entries bundle)))

(defun resolve-in-document (reference document)
  (let ((composition (composition-entry document)))
    (flet ((one (matches) (and matches (null (rest matches)) (first matches)))
           (by-full-url (url)
             (loop for entry in (bundle-entries document)
                   when (and (equal (gethash "fullUrl" entry) url)
                             (hash-table-p (gethash "resource" entry)))
                     collect (gethash "resource" entry))))
      (cond
        ((not (stringp reference)) nil)
        ((and (plusp (length reference)) (char= (char reference 0) #\#))
         (and composition
              (one (loop for contained
                           in (flatten-value
                               (gethash "contained"
                                        (gethash "resource" composition)))
                         when (and (hash-table-p contained)
                                   (equal (gethash "id" contained)
                                          (subseq reference 1)))
                           collect contained))))
        (t
         (let ((reference (subseq reference 0 (position #\# reference))))
           (if (or (search "://" reference) (eql 0 (search "urn:" reference)))
               (one (by-full-url reference))
               ;; relative: only against a RESTful fullUrl of the
               ;; Composition, .../Composition/<id>
               (let* ((own (and composition (gethash "fullUrl" composition)))
                      (mark (and (stringp own)
                                 (search "/Composition/" own :from-end t))))
                 (and mark (search "://" own)
                      (one (by-full-url
                            (concatenate 'string (subseq own 0 (1+ mark))
                                         reference))))))))))))

(defun count-bounds (name arguments default-min default-max)
  (let ((min (if arguments (document-parameter (first arguments)) :ignore))
        (max (if arguments (document-parameter (second arguments)) :ignore)))
    (when (eq min :ignore) (setf min default-min))
    (when (eq max :ignore) (setf max default-max))
    (when (equal max "*") (setf max nil))
    (unless (and (integerp min) (>= min 0)
                 (or (null max) (and (integerp max) (>= max min))))
      (fp-fail "~A: bad bounds" name))
    (values min max)))

(defun within-bounds (items min max)
  (and (>= (length items) min)
       (or (null max) (<= (length items) max))
       items))

(defun composition-sections (composition)
  (loop for section in (flatten-value (gethash "section" composition))
        when (hash-table-p section)
          append (cons section (composition-sections section))))

(defun membership-or-fail (name concept url)
  (ecase (membership-verdict concept url)
    (:in t)
    (:out nil)
    (:unknown (fp-fail "~A: membership in ~A cannot be determined" name url))))

(defun resource-in-value-set-p (name resource url)
  (loop for concept in (resource-concepts resource)
          thereis (and (concept-codings concept)
                       (membership-or-fail name concept url))))

(defun subject-reference (resource)
  (let ((subjects (loop for key in '("subject" "patient")
                        for value = (gethash key resource)
                        append (remove-if-not #'hash-table-p
                                              (flatten-value value)))))
    (and subjects (null (rest subjects)) (first subjects))))

(defun same-subject-p (left right)
  (let ((left-reference (gethash "reference" left))
        (right-reference (gethash "reference" right))
        (left-identifier (gethash "identifier" left))
        (right-identifier (gethash "identifier" right)))
    (cond ((and (stringp left-reference) (stringp right-reference))
           (string= left-reference right-reference))
          ((and (hash-table-p left-identifier) (hash-table-p right-identifier))
           (and (equal (gethash "system" left-identifier)
                       (gethash "system" right-identifier))
                (equal (gethash "value" left-identifier)
                       (gethash "value" right-identifier))))
          (t nil))))

(defun item-codings (item)
  ;; values: the codings of a Coding or CodeableConcept, and whether
  ;; ITEM is one of the two at all
  (if (not (hash-table-p item))
      (values '() nil)
      (let ((type (and *types* (gethash item *types*))))
        (cond ((equal type "CodeableConcept") (values (concept-codings item) t))
              ((equal type "Coding") (values (list item) t))
              (type (values '() nil))
              ((gethash "resourceType" item) (values '() nil))
              ((nth-value 1 (gethash "coding" item))
               (values (concept-codings item) t))
              ((or (gethash "code" item) (gethash "system" item))
               (values (list item) t))
              (t (values '() nil))))))

(defun document-function (name base arguments)
  (flet ((arity (&rest allowed)
           (unless (member (length arguments) allowed)
             (fp-fail "~A: wrong number of arguments" name)))
         (parameter (n)
           (if (nth n arguments) (document-parameter (nth n arguments)) :ignore))
         (type-parameter (n)
           (let ((type (if (nthcdr n arguments)
                           (document-parameter (nth n arguments))
                           :ignore)))
             (unless (or (eq type :ignore)
                         (and (stringp type) (plusp (length type))
                              (upper-case-p (char type 0))
                              (or (null *model*)
                                  (known-context-p *model* type))))
               (fp-fail "~A: ~S is not a resource type" name type))
             type))
         (of-type (resources type)
           (if (eq type :ignore)
               resources
               (remove-if-not (lambda (resource)
                                (resource-of-type-p resource type))
                              resources))))
    (catch 'document-empty
      (cond
        ((string= name "section")
         (arity 2 4)
         (let ((system (parameter 0)) (code (parameter 1)))
           (multiple-value-bind (min max) (count-bounds name (cddr arguments) 1 1)
             (loop for item in base
                   for composition
                     = (cond ((resource-of-type-p item "Composition") item)
                             ((resource-of-type-p item "Bundle")
                              (let ((entry (composition-entry item)))
                                (and entry (gethash "resource" entry)))))
                   when composition
                     append (within-bounds
                             (loop for section in (composition-sections composition)
                                   when (some (lambda (coding)
                                                (coding-matches-p coding system code))
                                              (concept-codings
                                               (gethash "code" section)))
                                     collect (annotate section "Composition.section"))
                             min max)))))
        ((member name '("entry" "entryIn") :test #'string=)
         (let ((in (string= name "entryIn")))
           (if in (arity 1 3) (arity 2 4))
           (let ((system (parameter 0))
                 (code (if in :ignore (parameter 1)))
                 (document (evaluation-document)))
             (multiple-value-bind (min max)
                 (count-bounds name (nthcdr (if in 1 2) arguments) 0 nil)
               (when (and in (eq system :ignore)) (throw 'document-empty '()))
               (loop for section in base
                     when (hash-table-p section)
                       append (within-bounds
                               (loop for entry in (flatten-value
                                                   (gethash "entry" section))
                                     for resource
                                       = (and document (hash-table-p entry)
                                              (resolve-in-document
                                               (gethash "reference" entry)
                                               document))
                                     when (and resource
                                               (if in
                                                   (resource-in-value-set-p
                                                    name resource system)
                                                   (resource-coded-p
                                                    resource system code)))
                                       collect resource)
                               min max))))))
        ((member name '("resources" "resourcesIn") :test #'string=)
         (let ((in (string= name "resourcesIn")))
           (if in (arity 1 2) (arity 2 3))
           (let* ((system (parameter 0))
                  (code (if in :ignore (parameter 1)))
                  (type (type-parameter (if in 1 2)))
                  (document (or (evaluation-document)
                                (find-if (lambda (item)
                                           (resource-of-type-p item "Bundle"))
                                         base))))
             (when (and in (eq system :ignore)) (throw 'document-empty '()))
             (when (and base document)
               (of-type (remove-if-not
                         (lambda (resource)
                           (if in
                               (resource-in-value-set-p name resource system)
                               (resource-coded-p resource system code)))
                         (bundle-resources document))
                        type)))))
        ((string= name "sameSubject")
         (arity 0 1)
         (let* ((focus (and base (null (rest base)) (first base)))
                (other (if arguments
                           (let ((given (first arguments)))
                             (and given (null (rest given)) (first given)))
                           (let* ((document (evaluation-document))
                                  (entry (and document
                                              (composition-entry document))))
                             (and entry (gethash "resource" entry)))))
                (left (and (hash-table-p focus) (subject-reference focus)))
                (right (and (hash-table-p other) (subject-reference other))))
           (if (and left right)
               (list (same-subject-p left right))
               '())))
        (t                              ; hasCoding
         (arity 2 3)
         (let ((system (parameter 0)) (code (parameter 1)) (version (parameter 2))
               (applicable nil) (found nil))
           (dolist (item base)
             (multiple-value-bind (codings codedp) (item-codings item)
               (when codedp (setf applicable t))
               (when (some (lambda (coding)
                             (coding-matches-p coding system code version))
                           codings)
                 (setf found t))))
           (cond ((null base) '())
                 ((not applicable)
                  (fp-fail "hasCoding: the input holds no Coding or CodeableConcept"))
                 (t (list found)))))))))

(defun conversion-flag (converted base)
  (cond ((null base) '())
        ((rest base) (fp-fail "convertsTo* requires a singleton"))
        (t (list (and converted t)))))

(defun convert-boolean (base)
  (multiple-value-bind (value presentp) (singleton base "toBoolean")
    (cond ((not presentp) '())
          ((member value '(t nil)) (list value))
          ((integerp value) (case value (1 '(t)) (0 '(nil)) (t '())))
          ((fp-decimal-p value)
           (case (fp-decimal-value value) (1 '(t)) (0 '(nil)) (t '())))
          ((stringp value)
           (cond ((member value '("true" "t" "yes" "y" "1" "1.0")
                          :test #'string-equal)
                  '(t))
                 ((member value '("false" "f" "no" "n" "0" "0.0")
                          :test #'string-equal)
                  '(nil))
                 (t '())))
          (t '()))))

(defun convert-integer (base)
  (multiple-value-bind (value presentp) (singleton base "toInteger")
    (cond ((not presentp) '())
          ((integerp value) (list value))
          ((eq value t) '(1))
          ((eq value nil) '(0))
          ((stringp value)
           (let ((parsed (ignore-errors (parse-integer value))))
             (if parsed (list parsed) '())))
          (t '()))))

(defun convert-decimal (base)
  (multiple-value-bind (value presentp) (singleton base "toDecimal")
    (cond ((not presentp) '())
          ((fp-decimal-p value) (list value))
          ((integerp value) (list (make-fp-decimal value)))
          ((eq value t) (list (make-fp-decimal 1)))
          ((eq value nil) (list (make-fp-decimal 0)))
          ((stringp value)
           (let ((parsed (ignore-errors (parse-decimal-rational value))))
             (if parsed (list (make-fp-decimal parsed)) '())))
          (t '()))))

(defun convert-string (base)
  (multiple-value-bind (value presentp) (singleton base "toString")
    (cond ((not presentp) '())
          ((stringp value) (list value))
          ((integerp value) (list (princ-to-string value)))
          ((fp-decimal-p value)
           (list (decimal-string (fp-decimal-value value)
                                 (fp-decimal-precision value)
                                 (fp-decimal-minus-zero value))))
          ((eq value t) '("true"))
          ((eq value nil) '("false"))
          ((temporal-p value) (list (temporal-text value)))
          ((quantity-p value)
           (let ((unit (quantity-unit value))
                 (rendered (let ((v (quantity-value value)))
                             (if (and (integerp v)
                                      (not (quantity-precision value)))
                                 (princ-to-string v)
                                 (decimal-string v
                                                 (quantity-precision value))))))
             (list (if (member unit +duration-units+ :test #'string=)
                       (format nil "~A ~A" rendered unit)
                       (format nil "~A '~A'" rendered unit)))))
          (t '()))))

(defun convert-quantity (base)
  (multiple-value-bind (value presentp) (singleton base "toQuantity")
    (cond ((not presentp) '())
          ((quantity-p value) (list value))
          ((integerp value) (list (make-quantity value "1")))
          ((fp-decimal-p value)
           (list (make-quantity (fp-decimal-value value) "1")))
          ((eq value t) (list (make-quantity 1 "1")))
          ((eq value nil) (list (make-quantity 0 "1")))
          ((stringp value) (parse-quantity-string value))
          (t '()))))

(defun parse-quantity-string (string)
  (let* ((space (position #\Space string))
         (number-text (if space (subseq string 0 space) string))
         (unit-raw (when space (subseq string (1+ space))))
         (quotedp (and unit-raw (> (length unit-raw) 1)
                       (char= (char unit-raw 0) #\')
                       (char= (char unit-raw (1- (length unit-raw))) #\')))
         (unit-text (cond (quotedp (string-trim "'" unit-raw))
                          (unit-raw unit-raw)))
         (number (ignore-errors (parse-decimal-rational number-text))))
    (cond ((null number) '())
          ((null unit-text) (list (make-quantity number "1")))
          ((if quotedp
               (not (ucum:validate-unit unit-text))
               (not (member unit-text +duration-units+ :test #'string=)))
           '())
          (t (list (make-quantity number unit-text))))))

(defun convert-temporal (base kind)
  (multiple-value-bind (value presentp) (singleton base "temporal conversion")
    (cond ((not presentp) '())
          ((and (temporal-p value) (eq (temporal-kind value) kind))
           (list value))
          ((and (temporal-p value) (eq kind :date)
                (eq (temporal-kind value) :datetime))
           (list (parse-temporal (subseq (temporal-text value)
                                         0 (min 10 (length
                                                    (temporal-text value)))))))
          ((and (temporal-p value) (eq kind :datetime)
                (eq (temporal-kind value) :date))
           (list value))                ; date promotes to partial datetime
          ((stringp value)
           (let ((parsed (ignore-errors
                          (parse-temporal
                           (if (and (eq kind :time)
                                    (or (zerop (length value))
                                        (char/= (char value 0) #\T)))
                               (concatenate 'string "T" value)
                               value)))))
             (cond ((null parsed) '())
                   ((eq (temporal-kind parsed) kind) (list parsed))
                   ((and (eq kind :datetime)
                         (eq (temporal-kind parsed) :date))
                    (list parsed))
                   (t '()))))
          (t '()))))

(defun math-unary (base function &key integerize)
  (multiple-value-bind (value presentp) (singleton base "math")
    (if presentp
        (let* ((rational (or (numeric-value value)
                             (fp-fail "math function requires a number")))
               (result (funcall function rational)))
          (list (cond (integerize result)
                      ((integerp value) result)
                      (t (make-fp-decimal (rational result))))))
        '())))

(defun math-double (base function &key domain)
  (multiple-value-bind (value presentp) (singleton base "math")
    (if presentp
        (let ((rational (or (numeric-value value)
                            (fp-fail "math function requires a number"))))
          (if (and domain (not (funcall domain rational)))
              '()
              (list (make-fp-decimal
                     (rationalize
                      (funcall function
                               (coerce rational 'double-float)))))))
        '())))

(defun dot-matches-all (source)
  (with-output-to-string (out)
    (loop with in-class = nil
          with index = 0
          while (< index (length source))
          do (let ((char (char source index)))
               (cond ((and (char= char #\\) (< (1+ index) (length source)))
                      (write-char char out)
                      (write-char (char source (incf index)) out))
                     ((and (char= char #\.) (not in-class))
                      (write-string "[\\s\\S]" out))
                     (t (case char
                          (#\[ (setf in-class t))
                          (#\] (setf in-class nil)))
                        (write-char char out)))
               (incf index)))))

(defun whole-string (source)
  (let* ((start (if (and (plusp (length source)) (char= (char source 0) #\^))
                    1
                    0))
         (end (length source))
         (end (if (and (> end start)
                       (char= (char source (1- end)) #\$)
                       (evenp (loop for index downfrom (- end 2) to start
                                    while (char= (char source index) #\\)
                                    count t)))
                  (1- end)
                  end)))
    (concatenate 'string "^(?:" (subseq source start end) ")$")))

(defvar *patterns* (make-hash-table :test 'equal :synchronized t))

(defparameter +pattern-cache-limit+ 10000)

(defun regex (source &key full)
  (let ((key (if full (cons source t) source)))
    (or (gethash key *patterns*)
        (let ((pattern (handler-case
                           (tape:compile-pattern
                            (dot-matches-all
                             (if full (whole-string source) source)))
                         (tape:pattern-refused (condition)
                           (fp-fail "~A" condition)))))
          (when (>= (hash-table-count *patterns*) +pattern-cache-limit+)
            (clrhash *patterns*))
          (setf (gethash key *patterns*) pattern)))))

(defun write-substitution (substitution string match out)
  (loop with position = 0
        for open = (search "${" substitution :start2 position)
        for close = (and open (position #\} substitution :start open))
        for group = (and close
                         (parse-integer substitution :start (+ open 2)
                                                     :end close
                                                     :junk-allowed t))
        while close
        do (write-string substitution out :start position :end open)
           (cond ((null group)
                  (write-string substitution out :start open :end (1+ close)))
                 ((< (1+ (* 2 group)) (length match))
                  (let ((from (svref match (* 2 group)))
                        (to (svref match (1+ (* 2 group)))))
                    (when from
                      (write-string string out :start from :end to)))))
           (setf position (1+ close))
        finally (write-string substitution out :start position)))

(defun replace-matches (string pattern substitution)
  (handler-case
      (let ((engine (trex:pattern (dot-matches-all pattern)
                                  :syntax :ecma-262)))
        (with-output-to-string (out)
          (loop with position = 0
                for match = (and (<= position (length string))
                                 (trex:first-match engine string
                                                   :start position))
                while match
                do (let ((from (svref match 0))
                         (to (svref match 1)))
                     (write-string string out :start position :end from)
                     (write-substitution substitution string match out)
                     (cond ((< from to) (setf position to))
                           ((< to (length string))
                            (write-char (char string to) out)
                            (setf position (1+ to)))
                           (t (setf position (1+ to)))))
                finally (when (< position (length string))
                          (write-string string out :start position)))))
    (fp-error (condition) (error condition))
    (error (condition)
      (fp-fail "replaceMatches: ~A" condition))))

(defun replace-all (string pattern substitution)
  (if (zerop (length pattern))
      ;; the spec surrounds every character
      (with-output-to-string (out)
        (write-string substitution out)
        (loop for char across string
              do (write-char char out)
                 (write-string substitution out)))
      (with-output-to-string (out)
        (loop with start = 0
              for hit = (search pattern string :start2 start)
              while hit
              do (write-string string out :start start :end hit)
                 (write-string substitution out)
                 (setf start (+ hit (length pattern)))
              finally (write-string string out :start start)))))

(defun value-type-info (item &optional navigated)
  ;; a navigated value knows its declared FHIR type — the same
  ;; annotation is/as read; literals carry none and stay System
  (let ((annotated (and *types* (annotatable-p item) (gethash item *types*))))
    (when annotated
      (return-from value-type-info (values "FHIR" annotated))))
  (cond ((and navigated *model* (member item '(t nil)))
         (values "FHIR" "boolean"))
        ((and navigated *model* (integerp item)) (values "FHIR" "integer"))
        ((member item '(t nil)) (values "System" "Boolean"))
        ((integerp item) (values "System" "Integer"))
        ((fp-decimal-p item) (values "System" "Decimal"))
        ((stringp item) (values "System" "String"))
        ((quantity-p item) (values "System" "Quantity"))
        ((temporal-p item)
         (values "System" (ecase (temporal-kind item)
                            (:date "Date") (:datetime "DateTime")
                            (:time "Time"))))
        ((and (hash-table-p item) (gethash "resourceType" item))
         (values "FHIR" (gethash "resourceType" item)))
        (t (values "FHIR" "Element"))))

(defun natural-less (left right)
  (let ((ln (numeric-value left)) (rn (numeric-value right)))
    (cond ((and (null left) right) t)   ; empty sorts first
          ((null right) nil)
          ((and ln rn) (< ln rn))
          ((and (stringp left) (stringp right)) (and (string< left right) t))
          ((and (temporal-p left) (temporal-p right))
           (eql -1 (temporal-compare left right)))
          (t nil))))

(defun sorted-before-p (left right criteria)
  (loop for ka in left for kb in right
        for (nil . descending) in criteria
        do (cond ((and (null ka) (null kb)))
                 ((null ka) (return descending))
                 ((null kb) (return (not descending)))
                 (t (let ((less (natural-less (first ka) (first kb)))
                          (more (natural-less (first kb) (first ka))))
                      (cond ((and less more) nil)
                            (less (return (not descending)))
                            (more (return descending))))))
        finally (return nil)))

(defun split-on-string (string separator)
  (loop with step = (length separator)
        for start = 0 then (+ hit step)
        for hit = (search separator string :start2 start)
        collect (subseq string start (or hit (length string)))
        while hit))

(defun encode-string (string format)
  (cond ((string= format "hex")
         (string-downcase
          (with-output-to-string (out)
            (loop for octet across (sb-ext:string-to-octets
                                    string :external-format :utf-8)
                  do (format out "~2,'0X" octet)))))
        ((member format '("base64" "urlbase64") :test #'string=)
         (base64-encode (sb-ext:string-to-octets string
                                                 :external-format :utf-8)
                        (string= format "urlbase64")))
        (t (fp-fail "unknown encoding ~A" format))))

(defun decode-string (string format)
  (cond ((string= format "hex")
         (let ((octets (make-array (floor (length string) 2)
                                   :element-type '(unsigned-byte 8))))
           (loop for index below (length octets)
                 do (setf (aref octets index)
                          (parse-integer string :start (* 2 index)
                                                :end (+ 2 (* 2 index))
                                                :radix 16)))
           (sb-ext:octets-to-string octets :external-format :utf-8)))
        ((member format '("base64" "urlbase64") :test #'string=)
         (sb-ext:octets-to-string (base64-decode string)
                                  :external-format :utf-8))
        (t (fp-fail "unknown encoding ~A" format))))

(defparameter +base64-chars+
  "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/")

(defun base64-encode (octets urlp)
  (let ((chars (if urlp
                   (substitute #\_ #\/ (substitute #\- #\+ +base64-chars+))
                   +base64-chars+)))
    (with-output-to-string (out)
      (loop for index from 0 below (length octets) by 3
            do (let* ((b0 (aref octets index))
                      (b1 (when (< (1+ index) (length octets))
                            (aref octets (1+ index))))
                      (b2 (when (< (+ 2 index) (length octets))
                            (aref octets (+ 2 index)))))
                 (write-char (char chars (ash b0 -2)) out)
                 (write-char (char chars (logior (ash (logand b0 3) 4)
                                                 (if b1 (ash b1 -4) 0)))
                             out)
                 (if b1
                     (write-char (char chars (logior (ash (logand b1 15) 2)
                                                     (if b2 (ash b2 -6) 0)))
                                 out)
                     (write-char #\= out))
                 (if b2
                     (write-char (char chars (logand b2 63)) out)
                     (write-char #\= out)))))))

(defun base64-decode (string)
  (let* ((clean (remove #\= string))
         (octets (make-array (floor (* 3 (length clean)) 4)
                             :element-type '(unsigned-byte 8)
                             :fill-pointer 0))
         (buffer 0) (bits 0))
    (loop for char across clean
          for value = (or (position char +base64-chars+)
                          (case char (#\- 62) (#\_ 63)
                            (t (fp-fail "bad base64"))))
          do (setf buffer (logior (ash buffer 6) value))
             (incf bits 6)
             (when (>= bits 8)
               (decf bits 8)
               (vector-push (ldb (byte 8 bits) buffer) octets)))
    (coerce octets '(simple-array (unsigned-byte 8) (*)))))

(defun escape-string (string format)
  (cond ((string= format "html")
         (with-output-to-string (out)
           (loop for char across string
                 do (case char
                      (#\< (write-string "&lt;" out))
                      (#\> (write-string "&gt;" out))
                      (#\& (write-string "&amp;" out))
                      (#\" (write-string "&quot;" out))
                      (#\' (write-string "&#39;" out))
                      (t (write-char char out))))))
        ((string= format "json")
         (with-output-to-string (out)
           (loop for char across string
                 do (case char
                      (#\" (write-string "\\\"" out))
                      (#\\ (write-string "\\\\" out))
                      (#\Newline (write-string "\\n" out))
                      (#\Return (write-string "\\r" out))
                      (#\Tab (write-string "\\t" out))
                      (t (write-char char out))))))
        (t (fp-fail "unknown escape format ~A" format))))

(defun unescape-string (string format)
  (cond ((string= format "html")
         (let ((result string))
           (loop for (entity . replacement)
                   in '(("&lt;" . "<") ("&gt;" . ">") ("&quot;" . "\"")
                        ("&#39;" . "'") ("&amp;" . "&"))
                 do (setf result (replace-all result entity replacement)))
           result))
        ((string= format "json")
         (with-output-to-string (out)
           (let ((index 0))
             (loop while (< index (length string))
                   do (let ((char (char string index)))
                        (if (and (char= char #\\)
                                 (< (1+ index) (length string)))
                            (progn
                              (incf index)
                              (let ((escape (char string index))
                                    (code (and (<= (+ index 5) (length string))
                                               (every (lambda (char)
                                                        (digit-char-p char 16))
                                                      (subseq string (1+ index)
                                                              (+ index 5)))
                                               (parse-integer
                                                string :start (1+ index)
                                                :end (+ index 5) :radix 16))))
                                (cond ((and (char= escape #\u) code)
                                       (write-char (code-char code) out)
                                       (incf index 5))
                                      (t
                                       (write-char
                                        (case escape
                                          (#\n #\Newline) (#\r #\Return)
                                          (#\t #\Tab)
                                          (t escape))
                                        out)
                                       (incf index)))))
                            (progn (write-char char out)
                                   (incf index))))))))
        (t (fp-fail "unknown escape format ~A" format))))

(defun boolean-aggregate (base function)
  (dolist (item base)
    (unless (member item '(t nil))
      (fp-fail "boolean aggregate over non-boolean ~S" item)))
  (list (funcall function base)))

(defun quantity-add (op left right)
  (let ((add (if (eq op '+) #'+ #'-)))
    (cond ((or (special-unit-quantity-p (quantity-unit left))
               (special-unit-quantity-p (quantity-unit right)))
           :empty)
          ((unit-equivalent-p (quantity-unit left) (quantity-unit right))
           (make-quantity (funcall add (quantity-value left)
                                   (quantity-value right))
                          (quantity-unit left)))
          (t (let ((amount (quantity-convert right (quantity-unit left))))
               (if amount
                   (make-quantity (funcall add (quantity-value left) amount)
                                  (quantity-unit left))
                   (fp-fail "quantity units differ")))))))

(defun quantity-multiply (op left right)
  (let ((left-unit (ucum-unit (quantity-unit left)))
        (right-unit (ucum-unit (quantity-unit right))))
    (cond ((or (null left-unit) (null right-unit)
               (calendar-keyword-p (quantity-unit left))
               (calendar-keyword-p (quantity-unit right))
               (special-unit-quantity-p (quantity-unit left))
               (special-unit-quantity-p (quantity-unit right)))
           :empty)
          ((and (eq op '/) (zerop (quantity-value right))) :empty)
          (t (handler-case
                 (let ((unit (funcall (if (eq op '*)
                                          #'ucum:unit-multiply
                                          #'ucum:unit-divide)
                                      left-unit right-unit))
                       (value (funcall (if (eq op '*) #'* #'/)
                                       (quantity-value left)
                                       (quantity-value right))))
                   (multiple-value-bind (canonical factor)
                       (ucum:canonical-form unit)
                     (if (string= canonical "1")
                         (make-quantity (* value factor) "1")
                         (make-quantity value (ucum:unit-term-source unit)))))
               (ucum:ucum-error () :empty))))))
