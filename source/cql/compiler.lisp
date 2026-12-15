;;; SPDX-FileCopyrightText: © 2024 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:schematicl-cql)

(defvar *cscope* '())

(defvar *ccells* nil)

(defvar *unfilled* (make-symbol "UNFILLED"))

(defvar *cdefines* (make-hash-table :test 'equal))

(defvar *cfunctions* (make-hash-table :test 'equal))

(defstruct (compiled-library (:constructor %make-compiled-library))
  (library nil :read-only t)
  ;; define names in declaration order, for LIBRARY-VALUES
  (names '() :read-only t)
  (indices (make-hash-table :test 'equal) :read-only t)
  (functions (make-hash-table :test 'equal) :read-only t)
  (sfns #() :read-only t))

(defun compile-library (library)
  "The parsed LIBRARY compiled to native code."
  (let ((statements (fifth library))
        (indices (make-hash-table :test 'equal))
        (functions (make-hash-table :test 'equal))
        (names '())
        (count 0))
    ;; allocate every slot first: a body may call anything the library
    ;; declares, including itself and definitions written after it
    (setf names (library-define-names library))
    (dolist (statement statements)
      (case (first statement)
        (:define (setf (gethash (second statement) indices) count)
                 (incf count))
        (:function (setf (gethash (second statement) functions)
                         (cons count (length (third statement))))
                   (incf count))))
    (let ((*cdefines* indices)
          (*cfunctions* functions)
          (makers '()))
      (dolist (statement statements)
        (case (first statement)
          (:define
           (push (cons (gethash (second statement) indices)
                       (compile-maker '() (third statement)))
                 makers))
          (:function
           (push (cons (car (gethash (second statement) functions))
                       (compile-maker (mapcar #'first (third statement))
                                      (fifth statement)))
                 makers))))
      (let ((sfns (make-array count :initial-element nil)))
        ;; in statement order, so a redefined name ends up with the
        ;; body the interpreter's DEFINES table would also keep
        (loop for (index . maker) in (nreverse makers)
              do (setf (svref sfns index) (funcall (the function maker) sfns)))
        (%make-compiled-library :library library :names names
                                :indices indices :functions functions
                                :sfns sfns)))))

(defun compile-expression (ast)
  "A function of an environment for the parsed expression AST."
  (let* ((*cdefines* (make-hash-table :test 'equal))
         (*cfunctions* (make-hash-table :test 'equal))
         (*cscope* '())
         (sfns #())
         (function (funcall (the function (compile-maker '() ast)) sfns)))
    (lambda (&optional (environment (make-environment)))
      (funcall (the function function) environment))))

(defun library-values (compiled &key (environment (make-environment)))
  "The values of all definitions of a compiled library."
  (start-evaluation (compiled-library-library compiled) environment)
  (loop for name in (compiled-library-names compiled)
        collect (cons name (%library-value compiled name environment))))

(defun library-value (compiled name &key (environment (make-environment)))
  "The value of the definition NAME of a compiled library."
  (start-evaluation (compiled-library-library compiled) environment)
  (%library-value compiled name environment))

(defun %library-value (compiled name environment)
  (let ((index (gethash name (compiled-library-indices compiled))))
    (unless index (cql-fail "no definition named ~A" name))
    (define-ref environment (compiled-library-sfns compiled) index name)))

(defun define-ref (environment sfns index name)
  (multiple-value-bind (value presentp)
      (gethash name (environment-cache environment))
    (if presentp
        value
        (setf (gethash name (environment-cache environment))
              (funcall (the function (svref sfns index)) environment)))))

(defun compile-maker (parameter-names body)
  (let* ((symbols (mapcar (lambda (name) (gensym (string-upcase name)))
                          parameter-names))
         ;; operands bind left to right, so the last one shadows an
         ;; earlier one of the same name, as BIND does
         (*cscope* (nreverse (mapcar #'cons parameter-names symbols)))
         (*ccells* (list '()))
         ;; before the backquote, so the cells it collects exist by the
         ;; time WITH-CELLS asks for them
         (body-form (cmp body))
         (form `(lambda (%sfns)
                  (declare (ignorable %sfns)
                           ;; constant-folded tests ("if true then") leave
                           ;; dead branches behind by construction; the
                           ;; notes about them are not the host's news
                           (sb-ext:muffle-conditions sb-ext:compiler-note))
                  (lambda (%env ,@symbols)
                    (declare (ignorable %env ,@symbols)
                             (optimize (speed 1) (safety 1) (debug 0)
                                       (compilation-speed 3)))
                    ;; the clock builtins read the running evaluation's
                    ;; environment; bound once per call rather than
                    ;; around every builtin, which no other builtin
                    ;; can tell apart
                    (let ((*call-environment* %env))
                      (declare (ignorable *call-environment*))
                      ,(with-cells body-form))))))
    (handler-bind ((warning #'muffle-warning))
      (compile nil form))))

(defun hoisted (form)
  (if (null *ccells*)
      form
      (let ((entry (assoc form (car *ccells*) :test #'equal)))
        (unless entry
          (setf entry (cons form (gensym "CELL")))
          (push entry (car *ccells*)))
        (let ((cell (cdr entry)))
          `(if (eq ,cell ',*unfilled*) (setf ,cell ,form) ,cell)))))

(defun with-cells (body)
  (let ((cells (car *ccells*)))
    (if (null cells)
        body
        `(let ,(loop for (nil . symbol) in cells
                     collect `(,symbol ',*unfilled*))
           ,body))))

(defun scope-environment ()
  (if (null *cscope*)
      '%env
      `(bind-all %env (list ,@(loop for (name . symbol) in *cscope*
                                    collect `(cons ,name ,symbol))))))

(defun interp (ast)
  `(ev ',ast ,(scope-environment)))

(defun cmp (ast)
  (case (first ast)
    (:lit `',(second ast))
    (:list `(vector ,@(mapcar #'cmp (second ast))))
    (:interval (destructuring-bind (head low high low-closed high-closed) ast
                 (declare (ignore head))
                 `(build-interval ,(cmp low) ,(cmp high)
                                  ,low-closed ,high-closed)))
    (:tuple (cmp-tuple (second ast)))
    (:instance `(instance-value ,(second ast) ,(cmp-tuple (third ast))))
    (:ident (cmp-ident (second ast)))
    (:path `(ev-path ,(cmp (second ast)) ,(third ast)))
    (:index `(ev-index ,(cmp (second ast)) ,(cmp (third ast))))
    (:call (cmp-call (second ast) (third ast) ast))
    (:method (cmp-call (third ast) (cons (second ast) (fourth ast)) ast))
    (:binary (cmp-binary ast))
    (:unary (cmp-unary (second ast) (third ast)))
    (:if `(if (eq ,(cmp (second ast)) t)
              ,(cmp (third ast))
              ,(cmp (fourth ast))))
    (:case (cmp-case ast))
    (:is `(type-test ,(cmp (second ast)) ',(third ast)))
    (:as `(type-cast ,(cmp (second ast)) ',(third ast)))
    (:is-boolean (cmp-is-boolean ast))
    (:between (cmp-between ast))
    (:duration-between `(duration-between ,(second ast) ,(cmp (third ast))
                                          ,(cmp (fourth ast))))
    (:difference-between `(difference-between ,(second ast) ,(cmp (third ast))
                                              ,(cmp (fourth ast))))
    (:duration-of `(interval-duration ,(second ast) ,(cmp (third ast))
                                      #'duration-between))
    (:difference-of `(interval-duration ,(second ast) ,(cmp (third ast))
                                        #'difference-between))
    (:timing `(ev-timing ',(second ast) ,(cmp (third ast))
                         ,(cmp (fourth ast))))
    (:convert `(ev-convert ,(cmp (second ast)) ',(third ast)))
    (:extent (let ((key (named-type-key (third ast))))
               (if key
                   `(type-extent ,key ,(second ast))
                   `(cql-fail "no extent for type ~A" ,(third ast)))))
    (:component `(ev-component ,(second ast) ,(cmp (third ast))))
    (:boundary `(ev-boundary ,(second ast) ,(cmp (third ast))))
    (:width `(ev-width ,(cmp (second ast))))
    (:successor `(ev-step ,(cmp (second ast)) 1))
    (:predecessor `(ev-step ,(cmp (second ast)) -1))
    (:singleton `(singleton-from ,(cmp (second ast))))
    (:point `(point-from ,(cmp (second ast))))
    (:aggregate-op `(aggregate-op-value ,(second ast) ,(cmp (third ast))
                                        ,(when (fourth ast)
                                           (cmp (fourth ast)))))
    (:env (hoisted `(ev-parameter ,(second ast) %env)))
    (:special `(cql-fail "$~A has no value here" ,(second ast)))
    (:ratio `(make-cql-ratio ',(second ast) ,(cmp (third ast))))
    (:retrieve (destructuring-bind (head context type code-path comparator
                                    terminology)
                   ast
                 (declare (ignore head comparator))
                 `(retrieve-value ,context ,type ,code-path
                                  ,(when terminology (cmp terminology)))))
    (:query (cmp-query ast))
    ;; a Code or Concept selector reads the library's terminology
    ;; declarations and allocates a tuple either way, so the
    ;; interpreter's own path costs it nothing
    (t (interp ast))))

(defun cmp-tuple (elements)
  (cmp-tuple-forms (loop for (name . expression) in elements
                         collect (cons name (cmp expression)))))

(defun cmp-tuple-forms (pairs)
  `(%make-cql-tuple ',(map 'simple-vector #'car pairs)
                    (vector ,@(mapcar #'cdr pairs))))

(defun cmp-ident (name)
  (let ((lexical (assoc name *cscope* :test #'string=))
        (index (gethash name *cdefines*)))
    (cond (lexical (cdr lexical))
          ;; both remaining arms answer out of %ENV alone, so both are
          ;; loop-invariant and read through a cell (see above)
          (index (hoisted `(define-ref %env %sfns ,index ,name)))
          ;; a parameter, a terminology declaration, or a name only the
          ;; running environment knows
          (t (hoisted `(ev-ident ,name %env))))))

(defun cmp-call (name argument-asts ast)
  (let ((definition (gethash name *cfunctions*))
        (builtin (gethash name *builtins*)))
    (cond
      (definition
       (destructuring-bind (index . arity) definition
         (let ((arguments (mapcar #'cmp argument-asts)))
           (if (= arity (length arguments))
               `(funcall (the function (svref %sfns ,index)) %env ,@arguments)
               ;; the interpreter counts the operands before it
               ;; evaluates any of them, so neither tier reaches an
               ;; argument of a call that cannot be made
               `(cql-fail "~A takes ~D argument~:P" ,name ,arity)))))
      ;; a builtin name the running environment redefines is that
      ;; environment's function, not the builtin: the check costs a
      ;; slot read where no `define function` exists at all
      (builtin `(if (and (plusp (hash-table-count
                                 (environment-functions %env)))
                         (gethash ,name (environment-functions %env)))
                    ,(interp ast)
                    (funcall (the function ',builtin)
                             ,@(mapcar #'cmp argument-asts))))
      ;; not a builtin and not declared here: the environment may still
      ;; carry a function of that name
      (t (interp ast)))))

(defun cmp-binary (ast)
  (destructuring-bind (head op left right &optional precision) ast
    (declare (ignore head))
    (let ((l (gensym "L")))
      (case op
        ;; short-circuiting keeps a null-producing right operand from
        ;; being evaluated when the left already decides the answer
        (:and `(let ((,l (boolean-of ,(cmp left))))
                 (if (eq ,l nil)
                     nil
                     (three-valued-and ,l (boolean-of ,(cmp right))))))
        (:or `(let ((,l (boolean-of ,(cmp left))))
                (if (eq ,l t)
                    t
                    (three-valued-or ,l (boolean-of ,(cmp right))))))
        (:implies `(let ((,l (boolean-of ,(cmp left))))
                     (if (eq ,l nil)
                         t
                         (three-valued-or (three-valued-not ,l)
                                          (boolean-of ,(cmp right))))))
        (t (let ((r (gensym "R")))
             `(let ((,l ,(cmp left)) (,r ,(cmp right)))
                (declare (ignorable ,l ,r))
                ,(binary-form op l r precision))))))))

(defun binary-form (op l r precision)
  (case op
    (:xor `(xor-values ,l ,r))
    (:eq `(equality-test ,l ,r))
    (:neq `(three-valued-not (equality-test ,l ,r)))
    (:equiv `(cql-equivalent ,l ,r))
    (:nequiv `(not (cql-equivalent ,l ,r)))
    ((:lt :lte :gt :gte) `(ordering-test ,op ,l ,r))
    (:in `(membership ,l ,r ,precision))
    (:contains `(membership ,r ,l ,precision))
    ((:union :intersect :except) `(set-operation ,op ,l ,r))
    (:concat `(concat-strings ,l ,r))
    (t `(arithmetic ,op ,l ,r))))

(defun cmp-unary (op operand)
  (let ((form (cmp operand))
        (value (gensym "VALUE")))
    (ecase op
      (:negate `(let ((,value ,form))
                  (null-propagating (,value) (negate-value ,value))))
      (:plus form)
      (:not `(three-valued-not (boolean-of ,form)))
      (:exists `(exists-p ,form)))))

(defun cmp-case (ast)
  (destructuring-bind (head comparand items otherwise) ast
    (declare (ignore head))
    (if comparand
        (let ((value (gensym "CASE")))
          `(let ((,value ,(cmp comparand)))
             (cond ,@(loop for (test . result) in items
                           collect `((eq t (cql-equal ,value ,(cmp test)))
                                     ,(cmp result)))
                   (t ,(cmp otherwise)))))
        `(cond ,@(loop for (test . result) in items
                       collect `((eq t ,(cmp test)) ,(cmp result)))
               (t ,(cmp otherwise))))))

(defun cmp-is-boolean (ast)
  (destructuring-bind (head expression which notp) ast
    (declare (ignore head))
    (let* ((value (gensym "VALUE"))
           (test (ecase which
                   (:null `(nullp ,value))
                   (:true `(eq ,value t))
                   (:false `(eq ,value nil)))))
      `(let ((,value ,(cmp expression)))
         ,(if notp `(not ,test) test)))))

(defun cmp-between (ast)
  (destructuring-bind (head expression low high properly) ast
    (declare (ignore head))
    (let ((value (gensym "VALUE")) (l (gensym "LOW")) (h (gensym "HIGH")))
      `(let* ((,value ,(cmp expression)) (,l ,(cmp low)) (,h ,(cmp high)))
         (three-valued-and
          (ordering-test ,(if properly :gt :gte) ,value ,l)
          (ordering-test ,(if properly :lt :lte) ,value ,h))))))

(defun cmp-query (ast)
  (destructuring-bind (head inclusions sources lets where return-clause
                       aggregate sort)
      ast
    (declare (ignore head))
    (let* ((listp (gensym "LISTP"))
           (result (gensym "RESULT"))
           (seen (gensym "SEEN"))
           (aliases (mapcar #'first sources))
           (alias-symbols (mapcar (lambda (alias)
                                    (gensym (string-upcase alias)))
                                  aliases))
           (element-lists (mapcar (lambda (alias)
                                    (declare (ignore alias))
                                    (gensym "ELEMENTS"))
                                  aliases))
           (list-flags (mapcar (lambda (alias)
                                 (declare (ignore alias))
                                 (gensym "SOURCE-LIST-P"))
                               aliases))
           (form (let ((*cscope* (append (mapcar #'cons aliases alias-symbols)
                                         *cscope*)))
                   (cmp-query-row inclusions sources lets where return-clause
                                  aggregate alias-symbols result seen))))
      ;; the loops, innermost first
      (loop for symbol in (reverse alias-symbols)
            for elements in (reverse element-lists)
            do (setf form `(dolist (,symbol ,elements) ,form)))
      ;; and the source values in front of them: one evaluation each,
      ;; in source order, before any row exists
      (loop for source in (reverse (mapcar #'second sources))
            for elements in (reverse element-lists)
            for flag in (reverse list-flags)
            do (setf form `(multiple-value-bind (,elements ,flag)
                               (source-elements ,(cmp source))
                             (when ,flag (setf ,listp t))
                             ,form)))
      (if aggregate
          `(let ((,listp nil)
                 (,seen ,(when (eq (first aggregate) :distinct)
                           '(make-distinct-filter)))
                 (,result ,(if (third aggregate) (cmp (third aggregate)) '+null+)))
             (declare (ignorable ,listp ,seen))
             ,form
             ,result)
          `(let ((,listp nil) (,result '()))
             ,form
             ,(cmp-query-finish result listp return-clause sort))))))

(defun cmp-query-row (inclusions sources lets where return-clause aggregate
                      alias-symbols result seen)
  (labels ((row-element ()
             ;; what the query yields without a return clause, and what
             ;; `aggregate distinct` compares rows by
             (if (null (rest sources))
                 (first alias-symbols)
                 (cmp-tuple-forms (loop for alias in (mapcar #'first sources)
                                        for symbol in alias-symbols
                                        collect (cons alias symbol)))))
           (collect ()
             (if aggregate
                 (cmp-aggregate-step aggregate (row-element) result seen)
                 `(push ,(if return-clause
                             (cmp (second return-clause))
                             (row-element))
                        ,result)))
           (guarded ()
             (let ((tests (append (mapcar #'cmp-inclusion inclusions)
                                  (when where (list `(eq t ,(cmp where)))))))
               (if tests `(when (and ,@tests) ,(collect)) (collect))))
           (with-lets (remaining)
             (if (null remaining)
                 (guarded)
                 (destructuring-bind (name . expression) (first remaining)
                   (let ((symbol (gensym (string-upcase name))))
                     `(let ((,symbol ,(cmp expression)))
                        (declare (ignorable ,symbol))
                        ,(let ((*cscope* (acons name symbol *cscope*)))
                           (with-lets (rest remaining)))))))))
    (with-lets lets)))

(defun cmp-aggregate-step (aggregate row-element result seen)
  (destructuring-bind (modifier name starting expression) aggregate
    (declare (ignore starting))
    (let ((step `(setf ,result ,(let ((*cscope* (acons name result *cscope*)))
                                  (cmp expression))))
          (element (gensym "ELEMENT")))
      (if (eq modifier :distinct)
          ;; the same filter DISTINCT-SCOPES runs, folded into the walk
          `(let ((,element ,row-element))
             (when (distinct-new-p ,seen ,element)
               ,step))
          step))))

(defun cmp-inclusion (inclusion)
  (destructuring-bind (kind (alias source) condition) inclusion
    (let* ((symbol (gensym (string-upcase alias)))
           (found `(loop for ,symbol in (source-elements ,(cmp source))
                         thereis (eq t ,(let ((*cscope* (acons alias symbol
                                                               *cscope*)))
                                          (cmp condition))))))
      (if (eq kind :with) found `(not ,found)))))

(defun cmp-query-finish (result listp return-clause sort)
  (let ((steps (list `(setf ,result (nreverse ,result)))))
    ;; `return` is distinct unless it says `all`
    (when (and return-clause (not (eq (first return-clause) :all)))
      (push `(setf ,result
                   (coerce (distinct-vector (coerce ,result 'simple-vector))
                           'list))
            steps))
    (case (first sort)
      (:direction (push `(setf ,result
                               (sort-by-key ,result #'identity ,(second sort)))
                        steps))
      ;; a sort key names columns of the *result*, whose element names
      ;; are known only once a row exists, so it stays interpreted
      (:by (loop for (expression direction) in (reverse (second sort))
                 do (push `(setf ,result
                                 (sort-by-key
                                  ,result
                                  (lambda (element)
                                    (ev ',expression (sort-scope %env element)))
                                  ,direction))
                          steps))))
    `(progn ,@(nreverse steps)
            (cond (,listp (coerce ,result 'simple-vector))
                  (,result (first ,result))
                  (t +null+)))))
