;;; SPDX-FileCopyrightText: © 2023 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:schematicl-jsonschema)

(defparameter *inline-limit* 40
  "A term used more than once and larger than this is compiled as a
function instead of being expanded at each use.")

(defvar *root*)          ; the root term
(defvar *uses*)          ; term -> number of uses
(defvar *sizes*)         ; term -> size
(defvar *functions*)     ; term -> name of its function
(defvar *queue*)         ; function terms whose definition is still to emit
(defvar *depth-terms*)   ; term -> true when its function takes a depth
(defvar *depth* nil)     ; the depth variable in scope, or NIL
(defvar *cells* nil)     ; true while the code of several units is emitted
(defvar *cell-index*)    ; several units: term -> its index in the vector
(defvar *unit-of*)       ; several units: term -> the number of its unit
(defvar *unit* nil)      ; several units: the number of the unit emitted

(defun map-terms (function tree)
  "Call FUNCTION on every term in the formula TREE."
  (cond ((term-p tree) (funcall function tree))
        ((consp tree)
         (map-terms function (car tree))
         (map-terms function (cdr tree)))))

(defun count-uses (root)
  (let ((uses (make-hash-table :test 'eq))
        (seen (make-hash-table :test 'eq)))
    (labels ((visit (term)
               (unless (gethash term seen)
                 (setf (gethash term seen) t)
                 (map-terms (lambda (child)
                              (incf (gethash child uses 0))
                              (visit child))
                            (coerce (term-cases term) 'list)))))
      (visit root))
    uses))

(defun function-term-p (term)
  (or (term-node term)
      (eq term *root*)
      (and (> (gethash term *uses* 0) 1)
           (> (term-size term) *inline-limit*))))

(defun term-size (term)
  (or (gethash term *sizes*)
      (setf (gethash term *sizes*)
            (labels ((size (tree)
                       (cond ((term-p tree)
                              (if (function-term-p tree) 1 (term-size tree)))
                             ((consp tree)
                              (+ (size (car tree)) (size (cdr tree))))
                             ((null tree) 0)
                             (t 1))))
              (size (coerce (term-cases term) 'list))))))

(defun term-name (term)
  "The name of the function of TERM; the first request queues its
definition."
  (or (gethash term *functions*)
      (progn (push term *queue*)
             (setf (gethash term *functions*)
                   (make-symbol (format nil "TERM-~d" (term-id term)))))))

(defun same-value-calls (formula)
  "The terms that FORMULA calls on the value it is applied to."
  (let ((calls '()))
    (labels ((visit (formula)
               (when (consp formula)
                 (dolist (check (rest formula))
                   (case (first check)
                     (:call (pushnew (second check) calls))
                     ((:or :one-of :not :if) (mapc #'visit (rest check)))
                     (:members
                      (loop for (nil . dependent) in (fifth check)
                            do (visit dependent)))
                     ((:unevaluated-properties :unevaluated-items)
                      (visit-expression (second check)))))))
             (visit-expression (expression)
               (when (consp expression)
                 (case (first expression)
                   (:any (mapc #'visit-expression (rest expression)))
                   (:when (visit (second expression))
                    (visit-expression (third expression)))
                   (:if (visit (second expression))
                    (visit-expression (third expression))
                    (visit-expression (fourth expression)))
                   (:present (visit-expression (third expression)))))))
      (visit formula))
    calls))

(defun find-depth-terms (root)
  "A table of the function terms that can reach themselves through calls
on the same value."
  (let ((edges (make-hash-table :test 'eq))
        (result (make-hash-table :test 'eq)))
    (labels ((collect (term)
               (unless (nth-value 1 (gethash term edges))
                 (setf (gethash term edges)
                       (remove-duplicates
                        (loop for formula across (term-cases term)
                              append (same-value-calls formula))))
                 (map-terms #'collect (coerce (term-cases term) 'list))))
             (reaches-p (from target seen)
               (dolist (next (gethash from edges))
                 (when (or (eq next target)
                           (and (not (gethash next seen))
                                (progn (setf (gethash next seen) t)
                                       (reaches-p next target seen))))
                   (return t)))))
      (collect root)
      (maphash (lambda (term callees)
                 (when (and callees
                            (reaches-p term term (make-hash-table :test 'eq)))
                   (setf (gethash term result) t)))
               edges))
    result))

(defun emit-call (term at)
  (let ((depth (when (gethash term *depth-terms*)
                 (list (if *depth* `(1+ ,*depth*) 0)))))
    (cond ((null *cells*)
           ;; one unit: the functions close over the tape
           `(,(term-name term) ,at ,@depth))
          ((eql (gethash term *unit-of*) *unit*)
           `(,(term-name term) words strings ,at ,@depth))
          (t
           `(funcall (the function (svref cells ,(gethash term *cell-index*)))
                     words strings ,at ,@depth)))))

(defstruct (env (:copier nil))
  at      ; variable: the index of the value
  word    ; variable: its tape word
  start   ; strings: variables for the range of the bytes
  end
  mode    ; numbers: :SIGNED, :UNSIGNED or :DOUBLE
  value   ; numbers: variable with the value in that representation
  single-byte) ; strings: a pattern in force proves bytes are characters

(defun and-forms (forms)
  "A form that is true when all FORMS are, folded where they are
constant."
  (let ((open (remove t forms)))
    (cond ((member nil open) nil)
          ((null open) t)
          ((null (rest open)) (first open))
          (t `(and ,@open)))))

(defun emit-string-case (formula at word)
  (let* ((start (gensym "START")) (end (gensym "END"))
         (form (emit-formula formula +case-string+
                             (make-env :at at :word word :start start
                                       :end end))))
    (if (member form '(t nil))
        form
        `(multiple-value-bind (,start ,end) (tape:string-range strings ,word)
           (declare (type tape:offset ,start ,end) (ignorable ,start ,end))
           ,form))))

(defun emit-number-case (formula at word mode)
  (let* ((value (gensym "VALUE"))
         (form (emit-formula formula +case-number+
                             (make-env :at at :word word :mode mode
                                       :value value))))
    (if (member form '(t nil))
        form
        (multiple-value-bind (reader type)
            (ecase mode
              (:signed (values 'tape:signed-value '(signed-byte 64)))
              (:unsigned (values 'tape:unsigned-value '(unsigned-byte 64)))
              (:double (values 'tape:double-value 'double-float)))
          `(let ((,value (,reader words ,at)))
             (declare (type ,type ,value) (ignorable ,value))
             ,form)))))

(defun emit-dispatch (cases at)
  "A form that is true when the value at the index in the variable AT
satisfies CASES."
  (cond ((every (lambda (formula) (eq formula :pass)) cases) t)
        ((every (lambda (formula) (eq formula :fail)) cases) nil)
        (t
         (let* ((word (gensym "WORD")) (tag (gensym "TAG"))
                (env (make-env :at at :word word))
                (number (aref cases +case-number+))
                (string (emit-string-case (aref cases +case-string+) at word))
                (clauses
                  (list
                   (list `(= ,tag tape:+object+)
                         (emit-formula (aref cases +case-object+)
                                       +case-object+ env))
                   (list `(= ,tag tape:+array+)
                         (emit-formula (aref cases +case-array+)
                                       +case-array+ env))
                   (list `(or (= ,tag tape:+short-string+)
                              (= ,tag tape:+long-string+))
                         string)
                   (list `(= ,tag tape:+signed+)
                         (emit-number-case number at word :signed))
                   (list `(= ,tag tape:+double+)
                         (emit-number-case number at word :double))
                   (list `(= ,tag tape:+unsigned+)
                         (emit-number-case number at word :unsigned))
                   (list `(= ,tag tape:+true+)
                         (emit-formula (aref cases +case-true+)
                                       +case-true+ env))
                   (list `(= ,tag tape:+false+)
                         (emit-formula (aref cases +case-false+)
                                       +case-false+ env))
                   (list `(= ,tag tape:+null+)
                         (emit-formula (aref cases +case-null+)
                                       +case-null+ env)))))
           `(let* ((,word (tape:word words ,at))
                   (,tag (tape:tag ,word)))
              (declare (type tape:word ,word) (ignorable ,word ,tag))
              (cond ,@(remove nil clauses :key #'second)
                    (t nil)))))))

(defun apply-term (term index)
  "A form that is true when the child value at the index INDEX, a form,
satisfies TERM."
  (let ((*depth* nil))
    (cond ((term-pass-p term) t)
          ((function-term-p term) (emit-call term index))
          (t (let ((at (gensym "AT")))
               `(let ((,at ,index))
                  (declare (type tape:index ,at) (ignorable ,at))
                  ,(emit-dispatch (term-cases term) at)))))))

(defun check-cost (check)
  (case (first check)
    ((:integer :min :max :multiple :number-enum :min-length :max-length
      :min-items :max-items :min-properties :max-properties)
     0)
    (:string-enum 1)
    ((:items :contains :members) 2)
    ((:pattern :unique :value-enum) 3)
    ((:or :one-of :not :if) 4)
    (:call 5)
    (:fallback 6)
    ;; the unevaluated keywords presuppose that all else has passed
    (t 7)))

(defun emit-formula (formula type env)
  "A form that is true when the value described by ENV, of the case
TYPE, satisfies FORMULA."
  (case formula
    (:pass t)
    (:fail nil)
    (t (let ((outer (env-single-byte env)))
         ;; a pattern of this conjunction that only strings of ASCII
         ;; characters match lets every length check beside or below
         ;; it compare bytes: where the pattern fails, the conjunction
         ;; is false whatever those checks answer
         (setf (env-single-byte env)
               (or outer
                   (some (lambda (check)
                           (and (eq (first check) :pattern)
                                (tape:pattern-single-byte-p (second check))))
                         (rest formula))))
         (unwind-protect
              (and-forms (mapcar (lambda (check) (emit-check check type env))
                                 (stable-sort (copy-list (rest formula)) #'<
                                              :key #'check-cost)))
           (setf (env-single-byte env) outer))))))

(defun emit-check (check type env)
  (flet ((sub (formula) (emit-formula formula type env)))
    (case (first check)
      (:or (or (and (= type +case-object+) (emit-discriminated check env))
               (let ((forms (mapcar #'sub (rest check))))
                 (if (member t forms)
                     t
                     `(or ,@(remove nil forms))))))
      (:one-of
       (or (and (= type +case-object+) (emit-discriminated check env))
           (let ((count (gensym "COUNT")))
             `(let ((,count 0))
                (declare (type fixnum ,count))
                ,@(loop for formula in (rest check)
                        collect `(when ,(sub formula) (incf ,count)))
                (= ,count 1)))))
      (:not `(not ,(sub (second check))))
      (:if `(if ,(sub (second check))
                ,(sub (third check))
                ,(sub (fourth check))))
      (:call (emit-call (second check) (env-at env)))
      (:fallback `(fallback ,(second check) words strings ,(env-at env)))
      (:value-enum
       `(equal-any-p words strings ,(env-at env) ',(rest check)))
      (t (ecase type
           (#.+case-number+ (emit-number-check check env))
           (#.+case-string+ (emit-string-check check env))
           (#.+case-array+ (emit-array-check check env))
           (#.+case-object+ (emit-object-check check env)))))))

(defun term-constant-string (term)
  "The string that TERM demands its value to equal, or NIL."
  (let ((cases (term-cases term)))
    (and cases
         (loop for formula across cases
               for type from 0
               always (or (= type +case-string+) (eq formula :fail)))
         (let ((formula (aref cases +case-string+)))
           (and (consp formula)
                (null (cddr formula))
                (eq (first (second formula)) :string-enum)
                (null (cddr (second formula)))
                (second (second formula)))))))

(defun formula-discriminators (formula)
  "An association list from member name to string for the members that
the object formula FORMULA requires to have one constant string value."
  ;; a definition may refer to another, or to itself: follow a few
  (loop repeat 4
        while (and (consp formula)
                   (null (cddr formula))
                   (eq (first (second formula)) :call)
                   (term-cases (second (second formula))))
        do (setf formula (aref (term-cases (second (second formula)))
                               +case-object+)))
  (let ((members (and (consp formula)
                      (find :members (rest formula) :key #'first))))
    (when members
      (destructuring-bind (origins required &rest others) (rest members)
        (declare (ignore others))
        (loop for name in required
              for constant = (loop for (properties) in origins
                                   for property = (assoc name properties
                                                         :test #'string=)
                                   for value = (and property
                                                    (term-constant-string
                                                     (cdr property)))
                                   when value return value)
              when constant collect (cons name constant))))))

(defun emit-discriminated (check env)
  "The form for the :OR or :ONE-OF check CHECK of the object case as a
dispatch on one member, or NIL when its branches are not told apart by
one."
  (let* ((branches (rest check))
         (tables (mapcar #'formula-discriminators branches))
         (name (and (rest branches)
                    (loop for (candidate) in (first tables)
                          when (let ((constants
                                       (loop for table in tables
                                             collect (cdr (assoc candidate table
                                                                 :test #'string=)))))
                                 (and (notany #'null constants)
                                      (= (length constants)
                                         (length (remove-duplicates
                                                  constants :test #'string=)))))
                            return candidate))))
    (when name
      (let ((at (env-at env))
            (member (gensym "MEMBER")) (value (gensym "VALUE"))
            (found (gensym "FOUND")) (word (gensym "WORD"))
            (search (gensym "SEARCH")))
        `(let ((,found (block ,search
                         (tape:do-members (,member ,value words ,at)
                           (when ,(tape:name=-form 'strings member name)
                             (return-from ,search ,value)))
                         0)))
           (declare (type tape:index ,found))
           ;; index 0 holds the root word and is never a member's value
           (and (/= ,found 0)
                (let ((,word (tape:word words ,found)))
                  (declare (type tape:word ,word))
                  ,(tape:name-case-form
                    'strings word
                    (loop for branch in branches
                          for table in tables
                          collect (list (list (cdr (assoc name table
                                                          :test #'string=)))
                                        (emit-formula branch +case-object+
                                                      env)))
                    '(nil)))))))))

(defun mode-range (mode)
  (ecase mode
    (:signed (values (- (expt 2 63)) (1- (expt 2 63))))
    (:unsigned (values (expt 2 63) (1- (expt 2 64))))))

(defun emit-at-bound (kind constant exclusive nearest exact env)
  "A form that decides the bound for a number whose double is NEAREST,
the double of CONSTANT; EXACT is the form of the exact comparison."
  (let ((at (env-at env)))
    (cond ((zerop constant)
           `(,(if (eq kind :min)
                  (if exclusive '> '>=)
                  (if exclusive '< '<=))
             (tape:number-sign words strings ,at) 0))
          ((and (>= (abs nearest) least-positive-normalized-double-float)
                (<= (or (tape:decimal-digits constant) 16) 15))
           ;; a short token with this double is the constant itself
           (let ((short (let ((start (gensym "START")) (end (gensym "END")))
                          `(multiple-value-bind (,start ,end)
                               (tape:number-range strings
                                                  (tape:word words ,at))
                             (declare (type tape:offset ,start ,end))
                             (<= (- ,end ,start) 15)))))
             (if exclusive
                 `(and (not ,short) ,exact)
                 `(or ,short ,exact))))
          (t exact))))

(defun emit-bound (kind constant exclusive env)
  (let ((value (env-value env))
        (exact `(,(if (eq kind :min) 'tape:exact-at-least-p 'tape:exact-at-most-p)
                 words strings ,(env-at env) ,constant ,exclusive)))
    (if (eq (env-mode env) :double)
        (let ((nearest (tape:nearest-double constant)))
          (if (null nearest)
              exact
              `(or (,(if (eq kind :min) '> '<) ,value ,nearest)
                   (and (= ,value ,nearest)
                        ,(emit-at-bound kind constant exclusive nearest
                                        exact env)))))
        (multiple-value-bind (lowest highest) (mode-range (env-mode env))
          (if (eq kind :min)
              (let ((threshold (if exclusive
                                   (1+ (floor constant))
                                   (ceiling constant))))
                (cond ((<= threshold lowest) t)
                      ((> threshold highest) nil)
                      (t `(>= ,value ,threshold))))
              (let ((threshold (if exclusive
                                   (1- (ceiling constant))
                                   (floor constant))))
                (cond ((>= threshold highest) t)
                      ((< threshold lowest) nil)
                      (t `(<= ,value ,threshold)))))))))

(defun emit-number-check (check env)
  (let ((mode (env-mode env))
        (value (env-value env))
        (at (env-at env)))
    (ecase (first check)
      (:integer
       (if (eq mode :double)
           `(tape:integral-number-p words strings ,at)
           t))
      ((:min :max)
       (emit-bound (first check) (second check) (third check) env))
      (:multiple
       (let ((numerator (numerator (second check))))
         (cond ((eq mode :double)
                `(tape:exact-multiple-p words strings ,at ,(second check)))
               ((<= numerator (nth-value 1 (mode-range :signed)))
                `(zerop (rem ,value ,numerator)))
               ((eq mode :signed)
                `(tape:exact-multiple-p words strings ,at ,(second check)))
               ((<= numerator (nth-value 1 (mode-range :unsigned)))
                `(zerop (rem ,value ,numerator)))
               (t nil))))
      (:number-enum
       (if (eq mode :double)
           (let ((doubles (mapcar #'tape:nearest-double (rest check)))
                 (exact `(tape:exact-member-p
                          words strings ,at
                          ,(coerce (rest check) 'simple-vector))))
             ;; a literal equal to a constant has the constant's double
             (if (member nil doubles)
                 exact
                 `(and (or ,@(loop for double in (remove-duplicates doubles)
                                   collect `(= ,value ,double)))
                       ,exact)))
           (multiple-value-bind (lowest highest) (mode-range mode)
             (let ((candidates (remove-if-not
                                (lambda (constant)
                                  (and (integerp constant)
                                       (<= lowest constant highest)))
                                (rest check))))
               (and candidates
                    `(or ,@(loop for constant in candidates
                                 collect `(= ,value ,constant)))))))))))

(defun count-reaches-form (start end count)
  "A form that is true when the bytes between START and END hold at
least COUNT code points, for a COUNT of at least 1."
  (let ((offset (gensym "OFFSET")) (seen (gensym "SEEN")))
    `(let ((,seen 0))
       (declare (type tape:offset ,seen))
       (loop for ,offset of-type tape:offset from ,start below ,end
             do (unless (= (logand (tape:load-8 strings ,offset) #xC0) #x80)
                  (when (= (incf ,seen) ,count) (return t)))
             finally (return nil)))))

(defun emit-string-check (check env)
  (let ((start (env-start env)) (end (env-end env)))
    (ecase (first check)
      (:min-length
       (let ((minimum (second check)))
         (cond ((zerop minimum) t)
               ((env-single-byte env) `(>= (- ,end ,start) ,minimum))
               (t `(and (>= (- ,end ,start) ,minimum)
                        (or (>= (- ,end ,start) ,(* 4 minimum))
                            ,(count-reaches-form start end minimum)))))))
      (:max-length
       (let ((maximum (second check)))
         (if (env-single-byte env)
             `(<= (- ,end ,start) ,maximum)
             `(or (<= (- ,end ,start) ,maximum)
                  (and (<= (- ,end ,start) ,(* 4 maximum))
                       (not ,(count-reaches-form start end
                                                 (1+ maximum))))))))
      (:pattern
       (tape:pattern-form (second check) 'strings start end))
      (:string-enum
       (tape:name-case-form 'strings (env-word env)
                            (list (cons (rest check) '(t)))
                            '(nil))))))

(defun emit-array-check (check env)
  (let ((at (env-at env)))
    (ecase (first check)
      (:min-items `(>= (tape:child-count words ,at) ,(second check)))
      (:max-items `(<= (tape:child-count words ,at) ,(second check)))
      (:unique `(unique-items-p words strings ,at))
      (:unevaluated-items (emit-unevaluated check env))
      (:items
       (destructuring-bind (positional rest) (rest check)
         (let ((block (gensym "ITEMS")) (element (gensym "ELEMENT"))
               (position (gensym "POSITION")))
           (flet ((must (form)
                    (if (eq form t)
                        nil
                        `((unless ,form (return-from ,block nil))))))
             (if positional
                 `(block ,block
                    (let ((,position 0))
                      (declare (type tape:index ,position))
                      (tape:do-elements (,element words ,at)
                        (case ,position
                          ,@(loop for term in positional
                                  for i from 0
                                  collect `(,i ,@(must (apply-term term
                                                                   element))))
                          (t ,@(and rest (must (apply-term rest element)))))
                        (incf ,position)))
                    t)
                 `(block ,block
                    (tape:do-elements (,element words ,at)
                      ,@(must (apply-term rest element)))
                    t))))))
      (:contains
       (destructuring-bind (term minimum maximum) (rest check)
         (let ((block (gensym "CONTAINS")) (element (gensym "ELEMENT"))
               (count (gensym "COUNT")))
           `(block ,block
              (let ((,count 0))
                (declare (type tape:index ,count))
                (tape:do-elements (,element words ,at)
                  (when ,(apply-term term element)
                    (incf ,count)
                    ,(if maximum
                         `(when (> ,count ,maximum)
                            (return-from ,block nil))
                         `(when (>= ,count ,minimum)
                            (return-from ,block t)))))
                (>= ,count ,minimum)))))))))

(defun name-pattern-form (pattern start end)
  "A form that is true when the bytes of a member name between START and
END match PATTERN."
  (tape:pattern-form pattern 'strings start end))

(defun member-terms (name origins)
  "The terms that apply to the value of the member NAME."
  (loop for (properties patterns additional) in origins
        append (let ((property (assoc name properties :test #'string=))
                     (matching (loop for (pattern . term) in patterns
                                     when (matches-p pattern name)
                                       collect term)))
                 (append (and property (list (cdr property)))
                         matching
                         (and additional (null property) (null matching)
                              (list additional))))))

(defun emit-members (check env)
  (destructuring-bind (origins required dependent-required dependents names)
      (rest check)
    (let* ((at (env-at env))
           (observed (remove-duplicates
                      (append required
                              (loop for (name . others) in dependent-required
                                    append (cons name others))
                              (mapcar #'car dependents))
                      :test #'string= :from-end t))
           (known (remove-duplicates
                   (append (loop for (properties) in origins
                                 append (mapcar #'car properties))
                           observed)
                   :test #'string= :from-end t))
           (seen (loop repeat (ceiling (length observed) 62)
                       collect (gensym "SEEN")))
           (block (gensym "MEMBERS"))
           (name (gensym "NAME"))
           (value (gensym "VALUE"))
           (name-start (gensym "START"))
           (name-end (gensym "END"))
           ;; (pattern term match-variable origin)
           (matchers (loop for origin in origins
                           append (loop for (pattern . term) in (second origin)
                                        collect (list pattern term
                                                      (gensym "MATCH")
                                                      origin)))))
      (labels ((must (form)
                 (if (eq form t)
                     nil
                     `((unless ,form (return-from ,block nil)))))
               (place (observed-name)
                 (floor (position observed-name observed :test #'string=) 62))
               (mark (known-name)
                 (when (member known-name observed :test #'string=)
                   (multiple-value-bind (word bit) (place known-name)
                     `((setf ,(nth word seen)
                             (logior ,(nth word seen) ,(ash 1 bit)))))))
               (present (observed-name)
                 (multiple-value-bind (word bit) (place observed-name)
                   `(logbitp ,bit ,(nth word seen)))))
        (let* ((clauses
                 (loop for known-name in known
                       collect
                       `((,known-name)
                         ,@(must (and-forms
                                  (loop for term in (member-terms known-name
                                                                  origins)
                                        collect (apply-term term value))))
                         ,@(mark known-name)
                         nil)))
               (unknown
                 (when (or matchers (some #'third origins))
                   `((multiple-value-bind (,name-start ,name-end)
                         (tape:string-range strings ,name)
                       (declare (ignorable ,name-start ,name-end))
                       (let (,@(loop for (pattern nil match) in matchers
                                     collect
                                     `(,match
                                       ,(name-pattern-form pattern name-start
                                                           name-end))))
                         ,@(loop for (nil term match) in matchers
                                 append (must `(or (not ,match)
                                                   ,(apply-term term value))))
                         ,@(loop for origin in origins
                                 when (third origin)
                                   append
                                   (must
                                    `(or ,@(loop for (nil nil match owner)
                                                   in matchers
                                                 when (eq owner origin)
                                                   collect match)
                                         ,(apply-term (third origin)
                                                      value)))))))))
               (name-check
                 (unless (eq names :pass)
                   (let ((name-at (gensym "AT")))
                     (must `(let ((,name-at (1- ,value)))
                              (declare (type tape:index ,name-at)
                                       (ignorable ,name-at))
                              ,(let ((*depth* nil))
                                 (emit-string-case names name-at name)))))))
               (epilogue
                 (and-forms
                  (append
                   (mapcar #'present required)
                   (loop for (dependent-name . others) in dependent-required
                         collect `(or (not ,(present dependent-name))
                                      ,(and-forms (mapcar #'present others))))
                   (loop for (dependent-name . formula) in dependents
                         collect `(or (not ,(present dependent-name))
                                      ,(emit-formula formula +case-object+
                                                     env)))))))
          (if (or clauses unknown name-check)
              `(block ,block
                 (let (,@(loop for variable in seen collect `(,variable 0)))
                   ,@(when seen
                       `((declare (type (unsigned-byte 62) ,@seen))))
                   (tape:do-members (,name ,value words ,at)
                     ,@name-check
                     ,(tape:name-case-form 'strings name clauses unknown))
                   ,epilogue))
              epilogue))))))

(defun emit-object-check (check env)
  (let ((at (env-at env)))
    (ecase (first check)
      (:min-properties `(>= (tape:child-count words ,at) ,(second check)))
      (:max-properties `(<= (tape:child-count words ,at) ,(second check)))
      (:unevaluated-properties (emit-unevaluated check env))
      (:members (emit-members check env)))))

(defvar *flags*)   ; the flag variables of the check being emitted

(defun flag-form (formula type env)
  "A form that is true when FORMULA holds for the value of ENV, and
that evaluates the formula at most once."
  (let ((flag (gensym "FLAG")))
    (push flag *flags*)
    `(= 1 (if (zerop ,flag)
              (setf ,flag (if ,(emit-formula formula type env) 1 2))
              ,flag))))

(defun emit-evaluated (expression type env name position element)
  "A form that is true when EXPRESSION covers the member whose name
word is in the variable NAME, or the element at the index ELEMENT with
the ordinal POSITION."
  (flet ((sub (expression)
           (emit-evaluated expression type env name position element)))
    (case expression
      (:all t)
      (:none nil)
      (t (ecase (first expression)
           (:any `(or ,@(mapcar #'sub (rest expression))))
           (:names (tape:name-case-form 'strings name
                                        (list (cons (rest expression) '(t)))
                                        '(nil)))
           (:patterns
            (let ((start (gensym "START")) (end (gensym "END")))
              `(multiple-value-bind (,start ,end)
                   (tape:string-range strings ,name)
                 (or ,@(loop for pattern in (rest expression)
                             collect (name-pattern-form pattern start
                                                        end))))))
           (:prefix `(< ,position ,(second expression)))
           (:contains (apply-term (second expression) element))
           (:when `(and ,(flag-form (second expression) type env)
                        ,(sub (third expression))))
           (:if `(if ,(flag-form (second expression) type env)
                     ,(sub (third expression))
                     ,(sub (fourth expression))))
           (:present
            `(and (member-present-p words strings ,(env-at env)
                                    ,(tape:utf-8-octets (second expression)))
                  ,(sub (third expression)))))))))

(defun emit-unevaluated (check env)
  (destructuring-bind (keyword expression term) check
    (let* ((*flags* '())
           (block (gensym "UNEVALUATED"))
           (name (gensym "NAME"))
           (value (gensym "VALUE"))
           (position (gensym "POSITION"))
           (object (eq keyword :unevaluated-properties))
           (covered (emit-evaluated expression
                                    (if object +case-object+ +case-array+)
                                    env name position value))
           (body `(unless (or ,covered ,(apply-term term value))
                    (return-from ,block nil))))
      `(block ,block
         (let (,@(loop for flag in *flags* collect `(,flag 0))
               (,position 0))
           (declare (type (integer 0 2) ,@*flags*)
                    (type tape:index ,position)
                    (ignorable ,position))
           ,(if object
                `(tape:do-members (,name ,value words ,(env-at env))
                   ,body)
                `(tape:do-elements (,value words ,(env-at env))
                   ,body
                   (incf ,position)))
           t)))))

(defparameter *unit-limit* 8000
  "The number of atoms up to which the code of a schema is compiled as
one form, and the size of one unit beyond that.")

(defparameter *eager-limit* 60000
  "A schema whose code has more atoms than this compiles its units on
first use.")

(defun emit-function (term)
  (let* ((depth (and (gethash term *depth-terms*) (gensym "DEPTH")))
         (*depth* depth))
    `(,(term-name term) (,@(and *cells* '(words strings)) at
                         ,@(and depth (list depth)))
      (declare ,@(if *cells*
                     (rest (tape:validator-declarations 'words 'strings 'at))
                     '((type tape:index at) (ignorable at)))
               ,@(and depth `((type fixnum ,depth))))
      ,@(and depth
             `((when (> ,depth ,+recursion-limit+)
                 (recursion-limit-exceeded))))
      ,(emit-dispatch (term-cases term) 'at))))

(defun single-form (root)
  "The lambda expression of a validator for ROOT as one unit."
  (let* ((*queue* '())
         (*cells* nil)
         (entry (emit-call root 'at))
         (definitions '()))
    (loop while *queue*
          do (push (emit-function (pop *queue*)) definitions))
    `(lambda (words strings at)
       ,(tape:validator-declarations 'words 'strings 'at)
       (labels (,@(nreverse definitions))
         ,entry))))

(defun function-callees (term)
  "The function terms that the code of the function term TERM calls."
  (let ((callees '()))
    (labels ((visit (tree)
               (map-terms (lambda (child)
                            (if (function-term-p child)
                                (pushnew child callees)
                                (visit (coerce (term-cases child) 'list))))
                          tree)))
      (visit (coerce (term-cases term) 'list)))
    callees))

(defun ordered-functions (root)
  "The function terms reachable from ROOT, callees before callers and
the members of a cycle together."
  (let ((index (make-hash-table :test 'eq))
        (low (make-hash-table :test 'eq))
        (on-stack (make-hash-table :test 'eq))
        (stack '())
        (ordered '())
        (counter 0))
    (labels ((visit (term)
               (setf (gethash term index) counter
                     (gethash term low) counter
                     (gethash term on-stack) t)
               (incf counter)
               (push term stack)
               (dolist (next (function-callees term))
                 (cond ((not (gethash next index))
                        (visit next)
                        (setf (gethash term low)
                              (min (gethash term low) (gethash next low))))
                       ((gethash next on-stack)
                        (setf (gethash term low)
                              (min (gethash term low) (gethash next index))))))
               (when (= (gethash term low) (gethash term index))
                 (loop for member = (pop stack)
                       do (setf (gethash member on-stack) nil)
                          (push member ordered)
                       until (eq member term)))))
      (visit root))
    (nreverse ordered)))

(defun form-size (form)
  "The number of atoms of FORM."
  (cond ((consp form) (+ (form-size (car form)) (form-size (cdr form))))
        ((null form) 0)
        (t 1)))

(defun pack-units (functions sizes)
  "FUNCTIONS in their order as a list of units, each a list of terms
whose SIZES add up to at most *UNIT-LIMIT* where one function alone
does not exceed it."
  (let ((units '()) (unit '()) (total 0))
    (loop for term in functions
          for size in sizes
          do (when (and unit (> (+ total size) *unit-limit*))
               (push (nreverse unit) units)
               (setf unit '() total 0))
             (push term unit)
             (incf total size))
    (when unit (push (nreverse unit) units))
    (nreverse units)))

(defun unit-form (terms)
  "The form of the unit with the functions TERMS: a function of the
vector of cells that returns their function objects in order."
  `(lambda (cells)
     (declare (type simple-vector cells) (ignorable cells)
              (optimize (speed 3) (safety 0) (debug 0)))
     (labels (,@(mapcar #'emit-function terms))
       (list ,@(loop for term in terms
                     collect `(function ,(term-name term)))))))

(defstruct (units (:copier nil))
  cells            ; the functions of all units
  forms            ; per unit its form, NIL once the unit is compiled
  indices          ; per unit the cells of its functions
  depths           ; per unit, for each function: does it take a depth?
  entry            ; the cell of the root
  entry-depth      ; does the root take a depth?
  (lock (sb-thread:make-mutex :name "schema units"))
  variant
  propagate        ; compile with constraint propagation?
  path             ; the cache, or NIL
  stamp            ; its stamp, a string
  files            ; per unit the bytes of its compiled file, when PATH
  root             ; interpreted answer: the schema node of the root
  report           ; interpreted answer: NIL or the caller's function
  reported         ; per unit: was it reported?
  validator)

(declaim (type fixnum **compiled-units**))
(sb-ext:defglobal **compiled-units** 0
  "The number of units compiled in this process.")

(defun units-missing (units)
  "The numbers of the units that are not compiled."
  (loop for form across (units-forms units)
        for number from 0
        when form collect number))

(defun install-unit (units number functions)
  "Publish the FUNCTIONS of unit NUMBER."
  (loop for index in (svref (units-indices units) number)
        for function in functions
        do (setf (svref (units-cells units) index) function))
  (setf (svref (units-forms units) number) nil))

(defun entry-function (units)
  "The function of a validator whose units are all compiled, or compile
on first use."
  (let ((cells (units-cells units))
        (index (units-entry units)))
    (if (units-entry-depth units)
        (lambda (words strings at)
          (funcall (the function (svref cells index)) words strings at 0))
        (lambda (words strings at)
          (funcall (the function (svref cells index)) words strings at)))))

(defvar *loading* nil
  "The units for which a compiled file is being loaded.")

(defun check-stamp (stamp)
  (unless (equal stamp (units-stamp *loading*))
    (throw 'stale-cache nil)))

(defun loaded-unit (number functions)
  (install-unit *loading* number functions))

(defun loading-cells ()
  (units-cells *loading*))

(defun file-octets (pathname)
  (with-open-file (stream pathname :element-type '(unsigned-byte 8))
    (let ((octets (make-array (file-length stream)
                              :element-type '(unsigned-byte 8))))
      (read-sequence octets stream)
      octets)))

(defun temporary-name (path)
  "A name beside PATH that no other writer uses."
  (make-pathname
   :name (format nil "~a-~36r" (or (pathname-name path) "cache")
                 (random (expt 36 12) (make-random-state t)))
   :type "tmp" :defaults path))

(defun write-atomically (path write)
  "Call WRITE with a binary stream; what it writes becomes the file PATH
in one step."
  (let ((temporary (temporary-name path)))
    (unwind-protect
         (progn
           (with-open-file (stream temporary :direction :output
                                             :element-type '(unsigned-byte 8))
             (funcall write stream))
           (rename-file temporary path))
      (when (probe-file temporary)
        (delete-file temporary)))))

(defun compiled-file-octets (units form)
  "Compile FORM into a file beside the cache of UNITS, load it and return
its bytes."
  (let ((output (make-pathname :type "fasl"
                               :defaults (temporary-name (units-path units)))))
    (unwind-protect
         (progn
           (tape:compile-validator-file
            form output :variant (units-variant units)
                        :constraint-propagation (units-propagate units))
           (let ((*loading* units))
             (load output))
           (file-octets output))
      (when (probe-file output)
        (delete-file output)))))

(defun stamp-path (path)
  "The text file of the stamp beside the cache PATH."
  (make-pathname :type "stamp" :defaults path))

(defun write-cache (units path)
  "Write the compiled units of UNITS, all of them compiled through
files, and their stamp to PATH."
  (let ((stamp (let ((*loading* units))
                 (compiled-file-octets
                  units `(check-stamp ,(units-stamp units))))))
    (write-atomically path
                      (lambda (stream)
                        (write-sequence stamp stream)
                        (loop for octets across (units-files units)
                              do (write-sequence octets stream))))
    (write-atomically (stamp-path path)
                      (lambda (stream)
                        (write-sequence
                         (sb-ext:string-to-octets (units-stamp units)
                                                  :external-format :utf-8)
                         stream)))))

(defun compiled-file-p (path)
  "True when the file PATH begins as a compiled file of SBCL does: with
its mark, after a first line for the shell on some installations."
  (with-open-file (stream path :element-type '(unsigned-byte 8))
    (let* ((start (make-array 256 :element-type '(unsigned-byte 8)))
           (end (read-sequence start stream)))
      (and (search (sb-ext:string-to-octets "# FASL") start :end2 end)
           t))))

(defun load-cache (units)
  "Load the units from the cache; true when all of them came from it."
  (let ((path (units-path units))
        (forms (copy-seq (units-forms units))))
    (or (and (probe-file path)
             (compiled-file-p path)
             (catch 'stale-cache
               (handler-case
                   (let ((*loading* units))
                     (handler-bind ((warning #'muffle-warning))
                       (load path))
                     t)
                 (error () nil)))
             (null (units-missing units)))
        (progn (replace (units-forms units) forms)
               nil))))

(defun compile-unit (units number)
  "Compile unit NUMBER unless it is compiled. The last unit of a
validator with a cache writes the cache."
  (sb-thread:with-mutex ((units-lock units))
    (let ((form (svref (units-forms units) number)))
      (when form
        (sb-ext:atomic-incf **compiled-units**)
        (if (units-path units)
            (setf (svref (units-files units) number)
                  (compiled-file-octets
                   units `(loaded-unit ,number
                                       (funcall ,form (loading-cells)))))
            (install-unit units number
                          (funcall (tape:compile-validator
                                    form :variant (units-variant units)
                                         :constraint-propagation
                                         (units-propagate units))
                                   (units-cells units))))
        (unless (units-missing units)
          (when (units-path units)
            (write-cache units (units-path units)))
          (when (units-validator units)
            (setf (validator-function (units-validator units))
                  (entry-function units))))))))

(defun install-stubs (units interpret)
  (loop for number in (units-missing units)
        do (loop for index in (svref (units-indices units) number)
                 for depth-p in (svref (units-depths units) number)
                 do (setf (svref (units-cells units) index)
                          (let ((number number) (index index)
                                (depth-p depth-p)
                                (cells (units-cells units)))
                            (if interpret
                                (lambda (words strings at &optional depth)
                                  (declare (ignore words strings at depth))
                                  (throw 'missing-unit number))
                                (lambda (words strings at &optional (depth 0))
                                  (compile-unit units number)
                                  (if depth-p
                                      (funcall (svref cells index)
                                               words strings at depth)
                                      (funcall (svref cells index)
                                               words strings at)))))))))

(defun interpreting-function (units)
  "The function of a validator that answers through the interpreter
while a unit it reaches is missing."
  (let ((entry (entry-function units))
        (reported (units-reported units)))
    (declare (type function entry) (type simple-vector reported))
    (lambda (words strings at)
      (block run
        (let ((number (catch 'missing-unit
                        (return-from run (funcall entry words strings at)))))
          (when (and (units-report units)
                     (null (sb-ext:compare-and-swap (svref reported number)
                                                    nil t)))
            (funcall (units-report units) (units-validator units) number))
          (interpret (units-root units)
                     (read-value words strings at)))))))

(defun build-units (root functions options)
  "The function of a validator for ROOT whose FUNCTIONS are compiled as
several units, and the units."
  (let* ((*cells* (make-array (length functions)))
         (*cell-index* (make-hash-table :test 'eq))
         (*unit-of* (make-hash-table :test 'eq))
         (*queue* '())
         packed eager units)
    (loop for term in functions
          for i from 0
          do (setf (gethash term *cell-index*) i)
             (term-name term))
    ;; a first emission, with every call through a cell, gives the sizes
    (let ((sizes (loop for term in functions
                       collect (form-size (emit-function term)))))
      (setf packed (pack-units functions sizes)
            eager (<= (reduce #'+ sizes) *eager-limit*)))
    (loop for unit in packed
          for number from 0
          do (dolist (term unit)
               (setf (gethash term *unit-of*) number)))
    (flet ((per-unit (function)
             (coerce (loop for unit in packed
                           for number from 0
                           collect (funcall function unit number))
                     'simple-vector)))
      (setf units
            (make-units
             :cells *cells*
             :forms (per-unit (lambda (unit number)
                                (let ((*unit* number)) (unit-form unit))))
             :indices (per-unit
                       (lambda (unit number)
                         (declare (ignore number))
                         (loop for term in unit
                               collect (gethash term *cell-index*))))
             :depths (per-unit
                      (lambda (unit number)
                        (declare (ignore number))
                        (loop for term in unit
                              collect (and (gethash term *depth-terms*) t))))
             :entry (gethash root *cell-index*)
             :entry-depth (and (gethash root *depth-terms*) t)
             :propagate nil)))
    (finish-units units options eager)))

(defun single-unit (form options)
  "The function of a validator whose code is the one FORM, kept in a
cache, and its units."
  (finish-units
   (make-units :cells (make-array 1)
               :forms (vector `(lambda (cells)
                                 (declare (ignore cells))
                                 (list ,form)))
               :indices (vector '(0))
               :depths (vector '(nil))
               :entry 0 :entry-depth nil :propagate t)
   options t))

(defun finish-units (units options eager)
  "Load, compile or stub the units as OPTIONS, a property list, ask;
EAGER when units without a cache are compiled at once. Returns the
function of the validator and the units."
  (destructuring-bind (&key (variant :fast) cache stamp interpret report root)
      options
    (let ((count (length (units-forms units))))
      (setf (units-variant units) variant
            (units-path units) cache
            (units-stamp units) stamp
            (units-files units) (make-array count :initial-element nil)
            (units-root units) root
            (units-report units) report
            (units-reported units) (make-array count :initial-element nil)))
    (cond ((and cache (load-cache units)))
          ((and interpret (> (length (units-forms units)) 1))
           (install-stubs units t))
          ((or cache eager)
           (dolist (number (units-missing units))
             (compile-unit units number)))
          (t (install-stubs units nil)))
    (values (if (units-missing units)
                (if interpret
                    (interpreting-function units)
                    (entry-function units))
                (if (= 1 (length (units-cells units)))
                    (svref (units-cells units) 0)
                    (entry-function units)))
            units)))

(defun build-validator (root &rest options &key cache &allow-other-keys)
  "The function of a compiled validator for the term ROOT and, when its
code is compiled as units, the units. OPTIONS as for FINISH-UNITS."
  (let* ((*root* root)
         (*uses* (count-uses root))
         (*sizes* (make-hash-table :test 'eq))
         (*functions* (make-hash-table :test 'eq))
         (*depth-terms* (find-depth-terms root))
         (*depth* nil)
         (functions (ordered-functions root)))
    (let ((form (single-form root)))
      (cond ((> (form-size form) *unit-limit*)
             (build-units root functions options))
            (cache (single-unit form options))
            (t (tape:compile-validator
                form :variant (getf options :variant :fast)))))))
