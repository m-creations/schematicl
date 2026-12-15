;;; SPDX-FileCopyrightText: © 2024 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:schematicl-fhirprofile)

(defvar *cmodel*)
(defvar *cinvariants*)

(defun utf8 (string)
  (sb-ext:string-to-octets string :external-format :utf-8))

(declaim (notinline key-octets=))
(defun key-octets= (strings start end octets)
  (octets= strings start end octets))

(defvar *fast-constraint-asts* (make-hash-table :test 'equal))

(defun fast-constraint-ast (key expression)
  ;; Keyed by key *and* expression: one key can carry different
  ;; expressions in different models, so a host serving two
  ;; implementation-guide versions must not share one AST for both.
  (let ((cache-key (cons key expression)))
    (multiple-value-bind (ast presentp) (gethash cache-key *fast-constraint-asts*)
      (if presentp
          ast
          (setf (gethash cache-key *fast-constraint-asts*)
                (handler-case (fhirpath:parse expression)
                  (error () :unparsable)))))))

(defun invariant-passes-p (ast value type)
  (or (eq ast :unparsable)
      (handler-case
          ;; *NULL-ITEMS* NIL for the same reason the interpreted
          ;; walker binds it — this is that path's fallback target
          (let ((fhirpath:*null-items* nil))
            (not (eq (fhirpath:boolean-value
                      (fhirpath:evaluate ast (fhirpath:make-environment
                                           :resource value :model *model*)
                                   :focus value :focus-type type))
                     nil)))
        (error () t))))

(defun fast-invariants-ok-p (constraints tape pos type)
  (let ((value (jaysimd:tape-value tape pos)))
    (loop for entry across constraints
          always (destructuring-bind (key expression) entry
                   (invariant-passes-p (fast-constraint-ast key expression)
                                       value type)))))

(defun fast-invariant-1-p (key expression tape pos type)
  (invariant-passes-p (fast-constraint-ast key expression)
                      (jaysimd:tape-value tape pos) type))

(defun tape-fp-item (tape pos)
  (fhirpath::to-fp (jaysimd:tape-value tape pos)))

(defun lowered-compare (op l r)
  (handler-case (fhirpath::fp-compare op l r)
    (error () (throw '%fp-invariant t))))

(defun lowered-equal (l r)
  (handler-case (fhirpath::fp-equal l r)
    (error () (throw '%fp-invariant t))))

(defun lowered-in (needle haystack)
  (handler-case (and (loop for h in haystack
                             thereis (eq t (fhirpath::fp-equal needle h)))
                     t)
    (error () (throw '%fp-invariant t))))

(defun octets-search (needle haystack start end)
  (declare (type jaysimd:octet-vector needle haystack)
           (type fixnum start end)
           (optimize speed))
  (let ((length (length needle)))
    (loop for from of-type fixnum from start to (- end length)
            thereis (loop for index of-type fixnum from 0 below length
                          always (= (aref haystack (+ from index))
                                    (aref needle index))))))

(defstruct (lstream (:constructor make-lstream (gen &key ctype max1)))
  (gen nil :read-only t)
  (ctype nil :read-only t)
  (max1 nil :read-only t))

(defun lbail ()
  (throw '%lower-bail nil))

(defvar *condition-root* nil)

(defvar *condition-refused-names* '())

(defvar *root-focus* nil)

(defun focus-stream (env)
  (make-lstream (lambda (emit) (funcall emit (getf env :focus-var)))
                :ctype (getf env :focus-type) :max1 t))

(defun item-env (item stream)
  (list :focus-var item :focus-type (lstream-ctype stream)))

(defun prefix-matching-keys (ctype name)
  (let ((keys '()))
    (dolist (sibling (fhirpath:context-child-names *cmodel* ctype))
      (dolist (key (if (choice-name-p sibling)
                       (let ((base (subseq sibling 0 (- (length sibling) 3))))
                         (mapcar (lambda (type)
                                   (concrete-choice-key base type))
                                 (fhirpath:element-types *cmodel* ctype base)))
                       (list sibling)))
        (when (and (> (length key) (length name))
                   (string= name key :end2 (length name))
                   (upper-case-p (char key (length name))))
          (push key keys))))
    keys))

(defun concrete-choice-element (ctype name)
  (dolist (sibling (fhirpath:context-child-names *cmodel* ctype))
    (when (choice-name-p sibling)
      (let ((base (subseq sibling 0 (- (length sibling) 3))))
        (when (and (> (length name) (length base))
                   (string= base name :end2 (length base)))
          (dolist (type (fhirpath:element-types *cmodel* ctype base))
            (when (string= name (concrete-choice-key base type))
              (destructuring-bind (types minimum maximum)
                  (fhirpath:element-definition *cmodel* ctype base)
                (declare (ignore types))
                (return-from concrete-choice-element
                  (list (list type) minimum maximum))))))))))

(defun emit-member-values (pos-var emit)
  (let ((element (gensym "E")) (index (gensym "I")))
    `(case (tape-jtype words ,pos-var)
       (:null nil)
       (:array (do-tape-elements ((,element ,index) words ,pos-var)
                 (unless (eq (tape-jtype words ,element) :null)
                   ,(funcall emit element))))
       (t ,(funcall emit pos-var)))))

(defun lower-nav (base name)
  (let ((ctype (lstream-ctype base)))
    (unless ctype (lbail))
    (when (string= name "resourceType") (lbail))
    (when (member name *condition-refused-names* :test #'string=) (lbail))
    (multiple-value-bind (definition choicep)
        (fhirpath:element-definition *cmodel* ctype name)
      (when (and (null definition) *condition-root*)
        ;; a model-free host navigates valueQuantity as the plain
        ;; member it is, so lower it as an element of that one type
        (let ((concrete (concrete-choice-element ctype name)))
          (when concrete (setf definition concrete choicep nil))))
      (unless definition
        ;; a condition host evaluates model-free (LOWER-CONDITION's
        ;; docstring says why), so an undeclared element there is a
        ;; plain key lookup, not an error: refuse instead of lowering
        ;; the throw an invariant would want
        (when *condition-root* (lbail))
        ;; what a contained resource or a Bundle's entry declares is
        ;; known only when its resourceType is read, which the
        ;; interpreter does; nothing can be said here
        (when (member ctype '("Resource" "DomainResource") :test #'string=)
          (lbail))
        ;; strict model navigation: an undeclared element on a known
        ;; context errors per OBJECT item — which passes the
        ;; invariant. Non-object items navigate to empty silently.
        (unless (fhirpath:known-context-p *cmodel* ctype) (lbail))
        (return-from lower-nav
          (make-lstream
           (lambda (emit)
             (declare (ignore emit))
             (funcall (lstream-gen base)
                      (lambda (item)
                        `(when (tape-jtype-p words ,item :object)
                           (throw '%fp-invariant t)))))
           :ctype nil :max1 t)))
      (destructuring-bind (types minimum maximum) definition
        (declare (ignore minimum))
        (let* ((matchers (prefix-matching-keys ctype name))
               (child (unless choicep
                        (fhirpath:child-context *cmodel* ctype name types)))
               (name-octets (utf8 name))
               (nlen (length name-octets)))
          (make-lstream
           (lambda (emit)
             (funcall
              (lstream-gen base)
              (lambda (item)
                (let ((m (gensym "M")))
                  `(when (tape-jtype-p words ,item :object)
                     (let ((,m (scan-member words strings ,item
                                               ,name-octets)))
                       (if ,m
                           ,(emit-member-values m emit)
                           ,(if matchers
                                (let ((kpos (gensym "KP")) (vpos (gensym "VP"))
                                      (kstart (gensym "KS")) (kend (gensym "KE")))
                                  `(do-tape-members ((,kpos ,vpos)
                                                        words ,item)
                                     (with-string-octets (,kstart ,kend)
                                         (strings (aref words ,kpos))
                                       (when (and (> (- ,kend ,kstart) ,nlen)
                                                  (<= 65 (aref strings
                                                               (+ ,kstart ,nlen))
                                                      90)
                                                  (key-octets= strings ,kstart
                                                               (+ ,kstart ,nlen)
                                                               ,name-octets))
                                         ,(emit-member-values vpos emit)))))
                                'nil))))))))
           :ctype (and (null matchers) child)
           :max1 (and (lstream-max1 base)
                      (equal maximum "1")
                      (null matchers))))))))

(defun lower-stream (ast env)
  (case (first ast)
    (:this (focus-stream env))
    (:empty (make-lstream (lambda (emit) (declare (ignore emit)) 'nil)
                          :ctype nil :max1 t))
    (:root
     (let ((name (second ast)))
       ;; a bare identifier naming the resource context is the
       ;; context itself (the interpreter checks resourceType);
       ;; anything else navigates from the focus
       (if (and (equal name (getf env :focus-type))
                (fhirpath:subsumes-p *cmodel* name "Resource"))
           (focus-stream env)
           (lower-nav (focus-stream env) name))))
    (:path (lower-nav (lower-stream (second ast) env) (third ast)))
    (:call (lower-call-stream ast env))
    (:env (condition-root-stream (second ast)))
    (t (lbail))))

(defun condition-root-stream (name)
  (let ((root (find-if (lambda (candidate)
                         (and candidate (string= name (first candidate))))
                       (list *condition-root* *root-focus*))))
    (unless root (lbail))
    (make-lstream (lambda (emit) (funcall emit (second root)))
                  :ctype (third root) :max1 t)))

(defun lower-base-stream (base env)
  (if (eq base :context)
      (focus-stream env)
      (lower-stream base env)))

(defun lower-call-stream (ast env)
  (destructuring-bind (base name &rest args) (rest ast)
    (cond
      ((string= name "where")
       (unless (= (length args) 1) (lbail))
       (let ((stream (lower-base-stream base env)))
         (make-lstream
          (lambda (emit)
            (funcall (lstream-gen stream)
                     (lambda (item)
                       `(when (eq ,(lower-tribool (first args)
                                                  (item-env item stream))
                                  t)
                          ,(funcall emit item)))))
          :ctype (lstream-ctype stream) :max1 (lstream-max1 stream))))
      ((string= name "first")
       (unless (null args) (lbail))
       (let ((stream (lower-base-stream base env)))
         (make-lstream
          (lambda (emit)
            (let ((block-name (gensym "FIRST")))
              `(block ,block-name
                 ,(funcall (lstream-gen stream)
                           (lambda (item)
                             `(progn ,(funcall emit item)
                                     (return-from ,block-name nil)))))))
          :ctype (lstream-ctype stream) :max1 t)))
      ;; trace passes its input through without evaluating arguments
      ((string= name "trace") (lower-base-stream base env))
      (t (lbail)))))

(defun lower-tribool (ast env)
  (case (first ast)
    (:op (lower-op-tribool (second ast) (third ast) (fourth ast) env))
    (:call (lower-call-tribool ast env))
    (:lit (let ((v (second ast)))
            ;; a non-boolean singleton in boolean context is true
            (cond ((eq v t) t) ((eq v nil) nil) (t t))))
    (:empty :empty)
    (t (generic-boolean-form ast env))))

(defun generic-boolean-form (ast env)
  (let ((stream (lower-stream ast env))
        (n (gensym "N")) (p (gensym "P")))
    `(let ((,n 0) (,p -1))
       ,(funcall (lstream-gen stream)
                 (lambda (item) `(progn (incf ,n) (setf ,p ,item))))
       (cond ((= ,n 0) :empty)
             ((> ,n 1) (throw '%fp-invariant t))
             ((tape-jtype-p words ,p :boolean)
              (eq (jaysimd:tape-value tape ,p) t))
             (t t)))))

;; The parser interns its operator symbols in SCHEMATICL-FHIRPATH; only the ones
;; that exist in CL (and, or, =, <, …) are package-shared. Match the
;; rest explicitly as fhirpath:: symbols or the CASE clauses silently miss.
(defun lower-op-tribool (op left right env)
  (case op
    ((and or fhirpath::xor fhirpath::implies)
     ;; both operands evaluate eagerly, as in BINARY-OP — an escape on
     ;; either side must fire even when the other side decides
     (let ((a (gensym "A")) (b (gensym "B"))
           (lf (lower-tribool left env))
           (rf (lower-tribool right env)))
       `(let ((,a ,lf) (,b ,rf))
          (declare (ignorable ,a ,b))
          ,(ecase op
             (and `(cond ((or (eq ,a nil) (eq ,b nil)) nil)
                         ((or (eq ,a :empty) (eq ,b :empty)) :empty)
                         (t t)))
             (or `(cond ((or (eq ,a t) (eq ,b t)) t)
                        ((or (eq ,a :empty) (eq ,b :empty)) :empty)
                        (t nil)))
             (fhirpath::xor `(if (or (eq ,a :empty) (eq ,b :empty))
                           :empty
                           (not (eq ,a ,b))))
             (fhirpath::implies `(cond ((eq ,a nil) t)
                                 ((eq ,b t) t)
                                 ((eq ,a :empty) (if (eq ,b t) t :empty))
                                 ((eq ,b :empty) :empty)
                                 (t ,b)))))))
    ((= fhirpath::!=) (lower-equality op left right env))
    ((< > <= >=) (lower-comparison op left right env))
    (fhirpath::in (lower-in left right env))
    (t (lbail))))

(defun lower-comparison (op left right env)
  (let ((lf (lower-value-form left env))
        (rf (lower-value-form right env))
        (lv (gensym "L")) (rv (gensym "R")))
    `(let ((,lv ,lf) (,rv ,rf))
       (if (or (eq ,lv :none) (eq ,rv :none))
           :empty
           (lowered-compare ',op ,lv ,rv)))))

(defun lower-equality (op left right env)
  ;; = does not error on plurals (COLLECTION-EQUAL compares lengths),
  ;; so both sides must be statically singleton
  (let ((lf (lower-singleton-strict left env))
        (rf (lower-singleton-strict right env))
        (lv (gensym "L")) (rv (gensym "R")) (r (gensym "EQ")))
    `(let ((,lv ,lf) (,rv ,rf))
       (if (or (eq ,lv :none) (eq ,rv :none))
           :empty
           (let ((,r (lowered-equal ,lv ,rv)))
             ,(if (eq op '=)
                  r
                  `(case ,r (:empty :empty) ((t) nil) ((nil) t))))))))

(defun lower-in (left right env)
  (let ((haystack (static-collection right))
        (nf (lower-value-form left env))
        (nv (gensym "NV")))
    `(let ((,nv ,nf))
       (if (eq ,nv :none)
           :empty
           (lowered-in ,nv ',haystack)))))

(defun static-collection (ast)
  (case (first ast)
    (:lit (list (second ast)))
    (:env (let ((v (fold-env (second ast))))
            (if v (list v) (lbail))))
    (:op (if (eq (second ast) 'fhirpath::\|)
             (append (static-collection (third ast))
                     (static-collection (fourth ast)))
             (lbail)))
    (t (lbail))))

(defun fold-env (name)
  (cond ((string= name "ucum") "http://unitsofmeasure.org")
        ((string= name "sct") "http://snomed.info/sct")
        ((string= name "loinc") "http://loinc.org")
        ((and (> (length name) 3) (string= "vs-" name :end2 3))
         (concatenate 'string "http://hl7.org/fhir/ValueSet/"
                      (subseq name 3)))
        ((and (> (length name) 4) (string= "ext-" name :end2 4))
         (concatenate 'string "http://hl7.org/fhir/StructureDefinition/"
                      (subseq name 4)))))

(defun boolean-shaped-p (ast)
  (case (first ast)
    (:op (and (member (second ast)
                      '(and or fhirpath::xor fhirpath::implies = fhirpath::!=
                        < > <= >= fhirpath::in))
              t))
    (:call (and (member (third ast)
                        '("exists" "empty" "all" "not" "hasValue"
                          "startsWith" "matches")
                        :test #'string=)
                t))
    (t nil)))

(defun tribool-value-form (ast env)
  (let ((x (gensym "TB")))
    `(let ((,x ,(lower-tribool ast env)))
       (if (eq ,x :empty) :none ,x))))

(defun lower-value-form (ast env)
  (case (first ast)
    (:lit `',(second ast))
    (:env (let ((v (fold-env (second ast))))
            (if v `',v (lbail))))
    (:neg (let ((inner (second ast)))
            (unless (eq (first inner) :lit) (lbail))
            (let ((v (second inner)))
              (cond ((integerp v) `',(- v))
                    ((fhirpath::fp-decimal-p v)
                     `',(fhirpath::make-fp-decimal (- (fhirpath::fp-decimal-value v))
                                             (fhirpath::fp-decimal-precision v)))
                    (t (lbail))))))
    (t (cond ((count-call-p ast)
              (count-form (lower-base-stream (second ast) env)))
             ((boolean-shaped-p ast) (tribool-value-form ast env))
             (t (extract-singleton-form (lower-stream ast env)))))))

(defun lower-singleton-strict (ast env)
  (case (first ast)
    ((:lit :env :neg) (lower-value-form ast env))
    (t (cond ((count-call-p ast)
              (count-form (lower-base-stream (second ast) env)))
             ((boolean-shaped-p ast) (tribool-value-form ast env))
             (t (let ((stream (lower-stream ast env)))
                  (unless (lstream-max1 stream) (lbail))
                  (extract-singleton-form stream)))))))

(defun count-call-p (ast)
  (and (eq (first ast) :call)
       (string= (third ast) "count")
       (null (cdddr ast))))

(defun extract-singleton-form (stream)
  (let ((v (gensym "V")))
    `(let ((,v :none))
       ,(funcall (lstream-gen stream)
                 (lambda (item)
                   `(if (eq ,v :none)
                        (setf ,v (tape-fp-item tape ,item))
                        (throw '%fp-invariant t))))
       ,v)))

(defun extract-singleton-position-form (stream)
  (let ((p (gensym "P")))
    `(let ((,p -1))
       ,(funcall (lstream-gen stream)
                 (lambda (item)
                   `(if (minusp ,p)
                        (setf ,p ,item)
                        (throw '%fp-invariant t))))
       ,p)))

(defun count-form (stream)
  (let ((n (gensym "N")))
    `(let ((,n 0))
       ,(funcall (lstream-gen stream)
                 (lambda (item) (declare (ignore item)) `(incf ,n)))
       ,n)))

(defun lower-call-tribool (ast env)
  (destructuring-bind (base name &rest args) (rest ast)
    (cond
      ((string= name "exists")
       (case (length args)
         (0 (exists-form (lower-base-stream base env)))
         (1 (exists-criteria-form (lower-base-stream base env)
                                  (first args)))
         (t (lbail))))
      ((string= name "empty")
       (unless (null args) (lbail))
       `(if ,(exists-form (lower-base-stream base env)) nil t))
      ((string= name "all")
       (unless (= (length args) 1) (lbail))
       (all-form (lower-base-stream base env) (first args)))
      ((string= name "not")
       (unless (null args) (lbail))
       (let ((b (gensym "B")))
         `(let ((,b ,(lower-tribool (if (eq base :context) '(:this) base)
                                    env)))
            (case ,b (:empty :empty) ((t) nil) ((nil) t)))))
      ((string= name "hasValue")
       (unless (null args) (lbail))
       (has-value-form (lower-base-stream base env)))
      ((string= name "startsWith")
       (unless (= (length args) 1) (lbail))
       (let ((arg (first args)))
         (unless (and (eq (first arg) :lit) (stringp (second arg)))
           (lbail))
         (let ((prefix (second arg)) (s (gensym "S")))
           `(let ((,s ,(extract-singleton-form
                        (lower-base-stream base env))))
              (cond ((eq ,s :none) :empty)
                    ((not (stringp ,s)) (throw '%fp-invariant t))
                    (t (and (<= ,(length prefix) (length ,s))
                            (string= ,prefix ,s
                                     :end2 ,(length prefix)))))))))
      ((string= name "contains")
       (unless (= (length args) 1) (lbail))
       (let ((arg (first args)))
         (unless (and (eq (first arg) :lit) (stringp (second arg)))
           (lbail))
         ;; over the tape's octets rather than a materialised focus:
         ;; bdl-8 asks this of every bundle entry's fullUrl, and
         ;; materialising that focus materialised the entry's resource
         ;; with it
         (let ((needle (utf8 (second arg)))
               (p (gensym "P")) (s (gensym "S")) (e (gensym "E")))
           `(let ((,p ,(extract-singleton-position-form
                        (lower-base-stream base env))))
              (cond ((minusp ,p) :empty)
                    ((not (tape-jtype-p words ,p :string))
                     (throw '%fp-invariant t))
                    (t (with-string-octets (,s ,e)
                           (strings (aref words ,p))
                         (and (octets-search ,needle strings ,s ,e) t))))))))
      ((string= name "matches")
       (unless (= (length args) 1) (lbail))
       (let ((arg (first args)))
         (unless (and (eq (first arg) :lit) (stringp (second arg)))
           (lbail))
         ;; the interpreter's own PATTERN object: same ladder tier,
         ;; same anchoring, same semantics — read off the tape's UTF-8
         ;; octets instead of a materialized string
         (let ((pattern
                 (handler-case
                     (tape:compile-pattern
                      (fhirpath::dot-matches-all (second arg)))
                   (tape:pattern-refused (condition)
                     (error "The pattern of matches() in an invariant ~
                             cannot be matched: ~A"
                            condition))))
               (p (gensym "P")) (s (gensym "S")) (e (gensym "E")))
           `(let ((,p ,(extract-singleton-position-form
                        (lower-base-stream base env))))
              (cond ((minusp ,p) :empty)
                    ((not (tape-jtype-p words ,p :string))
                     (throw '%fp-invariant t))
                    (t (with-string-octets (,s ,e)
                           (strings (aref words ,p))
                         (and ,(tape:pattern-form pattern 'strings s e)
                              t))))))))
      ((string= name "htmlChecks")
       ;; vacuous truth in both tiers: the interpreter's htmlChecks
       ;; answers true for its singleton narrative focus, so the
       ;; constant agrees with the gold standard instead of escaping
       (unless (eq base :context) (lbail))
       t)
      (t (generic-boolean-form ast env)))))

(defun exists-form (stream)
  (let ((block-name (gensym "EX")))
    `(block ,block-name
       ,(funcall (lstream-gen stream)
                 (lambda (item)
                   (declare (ignore item))
                   `(return-from ,block-name t)))
       nil)))

(defun exists-criteria-form (stream criteria)
  ;; THEREIS short-circuits in the interpreter too — later items'
  ;; criteria (and their errors) are never reached after a hit
  (let ((block-name (gensym "EX")))
    `(block ,block-name
       ,(funcall (lstream-gen stream)
                 (lambda (item)
                   `(when (eq ,(lower-tribool criteria
                                              (item-env item stream))
                              t)
                      (return-from ,block-name t))))
       nil)))

(defun all-form (stream criteria)
  (let ((block-name (gensym "ALL")))
    `(block ,block-name
       ,(funcall (lstream-gen stream)
                 (lambda (item)
                   `(unless (eq ,(lower-tribool criteria
                                                (item-env item stream))
                                t)
                      (return-from ,block-name nil))))
       t)))

(defun has-value-form (stream)
  ;; exactly one item, and not a complex one — plurals are NIL here,
  ;; not errors
  (let ((n (gensym "N")) (p (gensym "P")))
    `(let ((,n 0) (,p -1))
       ,(funcall (lstream-gen stream)
                 (lambda (item) `(progn (incf ,n) (setf ,p ,item))))
       (and (= ,n 1)
            (not (member (tape-jtype words ,p) '(:object :array)))))))

(defun empty-chain-root (ast)
  (case (first ast)
    (:root (second ast))
    (:path (empty-chain-root (second ast)))
    (:call (let ((name (third ast)))
             (and (member name '("where" "select" "trace" "first" "last"
                                 "tail" "distinct" "children"
                                 "descendants")
                          :test #'string=)
                  (not (eq (second ast) :context))
                  (empty-chain-root (second ast)))))
    (t nil)))

(defun guard-names (ast)
  (case (first ast)
    (:call
     (let ((base (second ast)) (name (third ast)))
       (cond ((and (string= name "empty") (null (cdddr ast)))
              (let ((root (and (not (eq base :context))
                               (empty-chain-root base))))
                (and root (list root))))
             ((and (string= name "not") (null (cdddr ast))
                   (consp base) (eq (first base) :call)
                   (string= (third base) "exists"))
              (let ((root (and (not (eq (second base) :context))
                               (empty-chain-root (second base)))))
                (and root (list root)))))))
    (:op (when (eq (second ast) 'and)
           (let ((a (guard-names (third ast)))
                 (b (guard-names (fourth ast))))
             (when (and a b) (union a b :test #'string=)))))))

(defun implies-guard-part (ast env)
  (when (and (eq (first ast) :op) (eq (second ast) 'fhirpath::implies))
    (list :guard `(eq ,(lower-tribool (third ast) env) nil))))

(defun guard-form (names env)
  `(and ,@(mapcar (lambda (name)
                    (unless (fhirpath:element-definition
                             *cmodel* (getf env :focus-type) name)
                      (lbail))
                    `(not ,(exists-form
                            (lower-nav (focus-stream env) name))))
                  names)))

(defun flatten-or (ast)
  (if (and (eq (first ast) :op) (eq (second ast) 'or))
      (append (flatten-or (third ast)) (flatten-or (fourth ast)))
      (list ast)))

(defun lower-constraint (key expression type item-var)
  ;; a FALSE boolean focus degenerates in the interpreter: *this* =
  ;; NIL reads as "no focus" in CONTEXT-COLLECTION (the boolean
  ;; identity limit of the side-table typing), so every navigation
  ;; sees an empty context. A tape node has no such ambiguity — to
  ;; stay bug-compatible, boolean foci are never lowered.
  (when (equal type "boolean")
    (return-from lower-constraint (values nil nil)))
  (let ((ast (handler-case (fhirpath:parse expression) (error () nil))))
    (unless ast (return-from lower-constraint (values nil nil)))
    (let* ((env (list :focus-var item-var :focus-type type))
           (parts
             (mapcar
              (lambda (disjunct)
                (or (catch '%lower-bail
                      (list :verdict (lower-tribool disjunct env)))
                    (catch '%lower-bail
                      (let ((names (guard-names disjunct)))
                        (when names
                          (list :guard (guard-form names env)))))
                    (catch '%lower-bail (implies-guard-part disjunct env))))
              (flatten-or ast))))
      ;; skipping later disjuncts once one is non-NIL matches the
      ;; eager interpreter's verdict: any non-NIL disjunct makes the
      ;; OR non-false no matter what the others do (including error)
      (cond
        ((every (lambda (part) (and part (eq (first part) :verdict)))
                parts)
         (values `(catch '%fp-invariant
                    (or ,@(mapcar #'verdict-form parts)))
                 :full))
        ((some #'identity parts)
         ;; a :GUARD that fails decides nothing — the fallback (which
         ;; re-evaluates the whole constraint) stays mandatory
         (values `(catch '%fp-invariant
                    (or ,@(mapcar #'verdict-form (remove nil parts))
                        (fast-invariant-1-p ,key ,expression tape
                                            ,item-var ,type)))
                 :partial))
        (t (values nil nil))))))

(defun verdict-form (part)
  (destructuring-bind (kind form) part
    (ecase kind
      (:verdict `(not (eq ,form nil)))
      (:guard form))))

(defun lower-condition (key expression type
                        &key (model (error "MODEL is required"))
                             (root-variable "current") refused-names)
  "The form and kind for the FHIRPath condition EXPRESSION, or NIL."
  (let ((ast (fast-constraint-ast key expression)))
    (when (eq ast :unparsable)
      (return-from lower-condition (values nil nil)))
    (let* ((*cmodel* model)
           (*condition-root* (list root-variable 'node type))
           (*condition-refused-names* refused-names)
           (env (list :focus-var 'node :focus-type type))
           ;; the list distinguishes a bail from a tribool form that is
           ;; itself NIL
           (lowered (catch '%lower-bail (list (lower-tribool ast env)))))
      (if lowered
          (let ((block-name (gensym "COND")))
            ;; leaving through the block on the normal path is what
            ;; keeps the escape distinguishable: the throw's own value
            ;; is T, which would otherwise read as a match
            (values `(block ,block-name
                       (catch '%fp-invariant
                         (return-from ,block-name ,(first lowered)))
                       :empty)
                    :full))
          (values nil nil)))))

(defun invariant-check-forms (keys type item-var)
  (let ((forms '()) (residual '()))
    (loop for key across keys
          do (destructuring-bind (&optional severity expression human)
                 (fhirpath:constraint-definition *cmodel* key)
               (declare (ignore human))
               (unless (or (null expression) (equal severity "warning"))
                 (cond
                   ;; tape-native special cases (compiler.lisp): the
                   ;; two contained-reference invariants whose general
                   ;; lowering bails (substring / %rootResource /
                   ;; descendants), measured as the bulk of all
                   ;; interpreter fallbacks under ingest load
                   ((and (string= key "ref-1") (string= type "Reference"))
                    (push `(tape-ref-1-p tape words strings ,item-var)
                          forms))
                   ((and (string= key "bdl-7") (string= type "Bundle"))
                    ;; select() over a computed string and isDistinct()
                    ;; have no stream lowering, and the fallback behind
                    ;; the partial one materialised every bundle
                    (push `(tape-bdl-7-p words strings ,item-var) forms))
                   ((string= key "dom-2")
                    ;; contained.contained.empty(): the general
                    ;; lowering cannot step below a resource of
                    ;; unknown type, and the fallback would
                    ;; materialise every resource for one member scan
                    (push `(tape-dom-2-p words strings ,item-var) forms))
                   ((string= key "dom-3")
                    ;; statically a pass, in both tiers: the
                    ;; interpreter errors on every evaluation with
                    ;; contained present (strict model navigation
                    ;; rejects .reference on resource-typed
                    ;; descendants, and as() rejects plurals) and
                    ;; degrades to pass; without contained the
                    ;; where() never runs. The fallback only
                    ;; materialised the resource to watch that error
                    ;; happen. Revisit when the evaluator supports
                    ;; descendants().reference and plural as().
                    nil)
                   (t
                    (multiple-value-bind (form kind)
                        (lower-constraint key expression type item-var)
                      (if kind
                          (push form forms)
                          ;; the expression travels with the key: it
                          ;; comes from *CMODEL*, which for a host
                          ;; with implementation guides is not the
                          ;; base R4 table
                          (push (list key expression) residual))))))))
    (append (nreverse forms)
            (when residual
              `((fast-invariants-ok-p
                 ,(coerce (nreverse residual) 'simple-vector)
                 tape ,item-var ,type))))))
