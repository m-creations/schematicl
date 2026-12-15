;;; SPDX-FileCopyrightText: © 2024 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(defpackage #:schematicl-cql/test
  (:use #:cl)
  (:local-nicknames (#:cql #:schematicl-cql))
  (:export #:run-suite))

(in-package #:schematicl-cql/test)

(defstruct (element (:constructor make-element (name attributes)))
  name
  (attributes '())
  (children '())
  (text (make-string-output-stream)))

(defun element-attribute (element name)
  (cdr (assoc name (element-attributes element) :test #'string=)))

(defun child-elements (element name)
  (remove-if-not (lambda (child) (string= name (element-name child)))
                 (element-children element)))

(defun element-text-value (element)
  (get-output-stream-string (element-text element)))

(defparameter +entities+
  '(("amp" . #\&) ("lt" . #\<) ("gt" . #\>) ("quot" . #\")
    ("apos" . #\')))

(defun decode-entity (source start)
  (let ((end (position #\; source :start start)))
    (unless end (error "unterminated entity reference"))
    (let ((body (subseq source (1+ start) end)))
      (values (cond ((and (plusp (length body)) (char= (char body 0) #\#))
                     (code-char (if (char-equal (char body 1) #\x)
                                    (parse-integer body :start 2 :radix 16)
                                    (parse-integer body :start 1))))
                    (t (or (cdr (assoc body +entities+ :test #'string=))
                           (error "unknown entity &~A;" body))))
              (1+ end)))))

(defun read-xml (path)
  (let ((source (with-open-file (in path :external-format :utf-8)
                  (let ((text (make-string (file-length in))))
                    (subseq text 0 (read-sequence text in)))))
        (stack '())
        (root nil)
        (i 0))
    (labels ((peek (&optional (ahead 0))
               (when (< (+ i ahead) (length source)) (char source (+ i ahead))))
             (looking-at (prefix)
               (and (<= (+ i (length prefix)) (length source))
                    (string= prefix source :start2 i
                                           :end2 (+ i (length prefix)))))
             (skip-past (marker)
               (let ((end (search marker source :start2 i)))
                 (setf i (if end (+ end (length marker)) (length source)))))
             (skip-space ()
               (loop while (and (peek) (member (peek) '(#\Space #\Tab #\Newline
                                                        #\Return)))
                     do (incf i)))
             (read-name ()
               (let ((start i))
                 (loop while (and (peek)
                                  (not (member (peek)
                                               '(#\Space #\Tab #\Newline
                                                 #\Return #\= #\> #\/))))
                       do (incf i))
                 (subseq source start i)))
             (read-attribute-value ()
               (let ((quote-character (peek)))
                 (incf i)
                 (with-output-to-string (out)
                   (loop for c = (peek)
                         do (cond ((null c) (return))
                                  ((char= c quote-character) (incf i) (return))
                                  ((char= c #\&)
                                   (multiple-value-bind (character next)
                                       (decode-entity source i)
                                     (write-char character out)
                                     (setf i next)))
                                  (t (incf i) (write-char c out))))))))
      (loop while (< i (length source))
            do (cond
                 ((looking-at "<?") (skip-past "?>"))
                 ((looking-at "<!--") (skip-past "-->"))
                 ((looking-at "<![CDATA[")
                  (let ((end (search "]]>" source :start2 (+ i 9))))
                    (when (first stack)
                      (write-string (subseq source (+ i 9) end)
                                    (element-text (first stack))))
                    (setf i (+ end 3))))
                 ((looking-at "<!") (skip-past ">"))
                 ((looking-at "</")
                  (skip-past ">")
                  (let ((finished (pop stack)))
                    (if stack
                        (push finished (element-children (first stack)))
                        (setf root finished))))
                 ((looking-at "<")
                  (incf i)
                  (let ((element (make-element (read-name) '())))
                    (loop
                      (skip-space)
                      (cond ((looking-at "/>")
                             (incf i 2)
                             (if stack
                                 (push element (element-children (first stack)))
                                 (setf root element))
                             (return))
                            ((looking-at ">")
                             (incf i)
                             (push element stack)
                             (return))
                            ((null (peek)) (return))
                            (t (let ((name (read-name)))
                                 (skip-space)
                                 (when (looking-at "=")
                                   (incf i)
                                   (skip-space)
                                   (push (cons name (read-attribute-value))
                                         (element-attributes element)))))))))
                 ((char= (peek) #\&)
                  (multiple-value-bind (character next) (decode-entity source i)
                    (when (first stack)
                      (write-char character (element-text (first stack))))
                    (setf i next)))
                 (t (when (first stack)
                      (write-char (peek) (element-text (first stack))))
                    (incf i))))
      (labels ((finish (element)
                 (setf (element-children element)
                       (nreverse (element-children element))
                       (element-text element)
                       (element-text-value element))
                 (mapc #'finish (element-children element))
                 element))
        (finish root)))))

(defun %system-relative (subpath)
  (merge-pathnames subpath (asdf:system-source-directory "schematicl-cql")))

(defvar *tier* :interpreted)

(defvar *compiles* 0)

(defvar *compile-time* 0)

(defun compile-timed (thunk)
  (let ((start (get-internal-real-time)))
    (multiple-value-prog1 (funcall thunk)
      (incf *compile-time* (- (get-internal-real-time) start))
      (incf *compiles*))))

(defun evaluate-cql (source &optional (environment (cql:make-environment)))
  (let ((ast (cql:parse source)))
    (if (eq *tier* :compiled)
        (funcall (compile-timed (lambda () (cql:compile-expression ast)))
                 environment)
        (cql:evaluate ast environment))))

(defun evaluate-cql-library (library &key (environment (cql:make-environment)))
  (if (eq *tier* :compiled)
      (cql:library-values (compile-timed (lambda () (cql:compile-library library)))
                          :environment environment)
      (cql:evaluate-library library :environment environment)))

(defun tier-outcome (thunk)
  (handler-case (values :value (funcall thunk))
    (cql:cql-unsupported (condition) (values :unsupported condition))
    (error (condition) (values :error condition))))

(defun outcome-description (kind payload)
  (if (eq kind :value)
      (handler-case (cql::cql-to-string payload)
        (error () (princ-to-string payload)))
      (format nil "~(~A~) (~A)" kind payload)))

(defun outcomes-agree-p (interpreted-kind interpreted compiled-kind compiled)
  (and (eq interpreted-kind compiled-kind)
       (if (eq interpreted-kind :value)
           (handler-case (cql:cql-equivalent interpreted compiled)
             (error () nil))
           ;; two tiers that both fail agree only when they fail the
           ;; same way: a different condition class, or the same class
           ;; complaining about something else, is a divergence the
           ;; count of errors alone would hide
           (and (eq (type-of interpreted) (type-of compiled))
                (string= (princ-to-string interpreted)
                         (princ-to-string compiled))))))

(defun run-test (test)
  (let* ((expression-element (first (child-elements test "expression")))
         (library-element (first (child-elements test "library")))
         (source (element-text (or expression-element library-element)))
         (invalid (let ((value (element-attribute (or expression-element
                                                      library-element)
                                                  "invalid")))
                    (and value (not (string= value "false")))))
         (outputs (mapcar #'element-text (child-elements test "output"))))
    (flet ((run (tier)
             (let ((*tier* tier))
               (tier-outcome
                (lambda ()
                  (if library-element
                      (evaluate-cql-library (cql::parse-library source))
                      (evaluate-cql source)))))))
      (multiple-value-bind (interpreted-kind interpreted) (run :interpreted)
        (multiple-value-bind (compiled-kind compiled) (run :compiled)
          (cond
            ((not (outcomes-agree-p interpreted-kind interpreted
                                    compiled-kind compiled))
             (values :mismatch
                     (format nil "interpreted ~A, compiled ~A"
                             (outcome-description interpreted-kind interpreted)
                             (outcome-description compiled-kind compiled))))
            (t (test-verdict interpreted-kind interpreted invalid outputs))))))))

(defun test-verdict (kind value invalid outputs)
  (case kind
    (:unsupported (values :skip (princ-to-string value)))
    ;; a case marked invalid passes on a CQL error and only on one: a
    ;; raw CL condition escaping the engine is a bug that happens to
    ;; land on a test expecting to fail
    (:error (cond ((not invalid) (values :error (princ-to-string value)))
                  ((typep value 'cql:cql-error) (values :pass nil))
                  (t (values :fail (format nil "expected a CQL error, got ~
~A: ~A" (type-of value) value)))))
    (t (cond
         (invalid (values :fail "expected an error, got a result"))
         ((null outputs) (values :fail "the test declares no expected output"))
         (t (handler-case
                ;; the expected output is a CQL expression too, and it
                ;; is always the interpreter that reads it
                (let* ((*tier* :interpreted)
                       (expected (evaluate-cql (first outputs))))
                  (if (cql:cql-equivalent value expected)
                      (values :pass nil)
                      (values :fail (format nil "expected ~A, got ~A"
                                            (cql::cql-to-string expected)
                                            (cql::cql-to-string value)))))
              (cql:cql-unsupported (condition)
                (values :skip (princ-to-string condition)))
              (error (condition)
                (values :error (format nil "expected output ~S did not ~
evaluate: ~A" (first outputs) condition)))))))))

(defun run-file (path &key verbose (stream *standard-output*))
  (let ((root (read-xml path))
        (pass 0) (fail 0) (errors 0) (skip 0) (mismatch 0)
        (failures '()))
    (dolist (group (child-elements root "group"))
      (dolist (test (child-elements group "test"))
        (multiple-value-bind (status detail) (run-test test)
          (case status
            (:pass (incf pass)) (:fail (incf fail))
            (:error (incf errors)) (:skip (incf skip))
            (:mismatch (incf mismatch)))
          (unless (eq status :pass)
            (push (list status (element-attribute group "name")
                        (element-attribute test "name")
                        (let ((expression (first (child-elements
                                                  test "expression"))))
                          (and expression (element-text expression)))
                        detail)
                  failures)))))
    (when stream
      ;; a tier disagreement is always reported, verbose or not: it is
      ;; the one failure the gate cannot tolerate
      (loop for (status group name expression detail) in (reverse failures)
            when (or verbose (eq status :mismatch))
              do (format stream "  ~A ~A/~A: ~A~@[ - ~A~]~%"
                         status group name expression detail)))
    (list pass fail errors skip mismatch)))

(defun tuple (&rest pairs)
  (let ((table (make-hash-table :test 'equal)))
    (loop for (name value) on pairs by #'cddr
          do (setf (gethash name table) value))
    table))

(defparameter +encounters+
  (vector (tuple "id" "e1" "status" "finished" "day" 3)
          (tuple "id" "e2" "status" "planned" "day" 1)
          (tuple "id" "e3" "status" "finished" "day" 2)))

(defparameter +conditions+
  (vector (tuple "id" "c1" "encounter" "e1")))

(defun example-retrieve (type code-path terminology)
  (declare (ignore code-path terminology))
  (cond ((string= type "Encounter") +encounters+)
        ((string= type "Condition") +conditions+)
        (t (vector))))

(defparameter +finished-valueset+ "http://example.org/vs/finished")

(defun example-valueset-member (valueset system code)
  (declare (ignore system))
  (cond ((not (string= valueset +finished-valueset+)) :unknown)
        ((string= code "finished") :in)
        (t :out)))

(defparameter +terminology-library+
  "library Terms version '1.0'
   valueset \"Finished\": 'http://example.org/vs/finished'
   define InSet: 'finished' in \"Finished\"
   define OutOfSet: 'planned' in \"Finished\"")

(defun run-hook-checks (&key (stream *standard-output*))
  (let ((checks 0))
    (dolist (tier '(:interpreted :compiled) checks)
      (let ((*tier* tier))
        (incf checks (run-tier-hook-checks :stream stream))))))

(defun run-tier-hook-checks (&key (stream *standard-output*))
  (let ((checks 0) (failures '()))
    (flet ((expect (label actual expected)
             (incf checks)
             (unless (cql:cql-equivalent actual expected)
               (push (format nil "~A: expected ~A, got ~A" label
                             (cql::cql-to-string expected)
                             (cql::cql-to-string actual))
                     failures)))
           (expect-equal (label actual expected)
             (incf checks)
             (unless (equal actual expected)
               (push (format nil "~A: expected ~S, got ~S" label expected
                             actual)
                     failures)))
           (expect-refusal (label source)
             (incf checks)
             (handler-case (progn (evaluate-cql source)
                                  (push (format nil "~A: expected a refusal"
                                                label)
                                        failures))
               (cql:cql-unsupported () nil)
               (error (condition)
                 (push (format nil "~A: expected CQL-UNSUPPORTED, got ~A"
                               label condition)
                       failures))))
           (expect-error (label source)
             (incf checks)
             (handler-case (progn (evaluate-cql source)
                                  (push (format nil "~A: expected an error"
                                                label)
                                        failures))
               (cql:cql-error () nil)))
           (expect-message (label thunk text)
             ;; which error, not just that one was signalled
             (incf checks)
             (handler-case (progn (funcall thunk)
                                  (push (format nil "~A: expected an error"
                                                label)
                                        failures))
               (cql:cql-error (condition)
                 (unless (search text (princ-to-string condition))
                   (push (format nil "~A: expected ~S in ~A" label text
                                 condition)
                         failures))))))
      (let ((library (cql::parse-library "library Check version '1.0'
        using FHIR version '4.0.1'
        parameter Threshold Integer default 3
        context Patient
        define Base: 2 + 3
        define Doubled: Base * 2
        define OverThreshold: Base > Threshold
        define function Triple(value Integer): value * 3
        define Tripled: Triple(Base)")))
        (let ((values (evaluate-cql-library library)))
          (expect "library/define" (cdr (assoc "Base" values :test #'string=))
                  5)
          (expect "library/cross-reference"
                  (cdr (assoc "Doubled" values :test #'string=)) 10)
          (expect "library/parameter-default"
                  (cdr (assoc "OverThreshold" values :test #'string=)) t)
          (expect "library/function"
                  (cdr (assoc "Tripled" values :test #'string=)) 15))
        ;; a supplied parameter overrides the declared default
        (let ((values (evaluate-cql-library
                       library
                       :environment (cql:make-environment
                                     :parameters '(("Threshold" . 99))))))
          (expect "library/parameter-override"
                  (cdr (assoc "OverThreshold" values :test #'string=)) nil)))
      ;; null is a value, not the empty list: both of these are true
      ;; only in CQL semantics
      (expect "null/in-list" (evaluate-cql "{1, null, 3}[1]")
              (evaluate-cql "null"))
      (expect "null/list-not-null" (evaluate-cql "{} is null") nil)
      (expect "null/three-valued" (evaluate-cql "null and false") nil)
      (expect "null/exists-skips-null" (evaluate-cql "exists {null}") nil)
      ;; features outside the subset must refuse by name rather than
      ;; answer
      (expect-refusal "refusal/related-context" "[Patient -> Encounter]")
      (expect-refusal "refusal/to-ratio" "ToRatio('1:2')")

      ;; A timing phrase carries values, and the words it is built from
      ;; are also ordinary operators: the quantity offset is a Quantity
      ;; rather than the expression that produced it, and `start` opens
      ;; the right operand as often as it names one of its bounds.
      (expect "timing/offset-before" (evaluate-cql "@2012-01-01 3 days before
                                                    @2012-01-04") t)
      (expect "timing/offset-less-than"
              (evaluate-cql "@2012-01-03 less than 3 days after @2012-01-01") t)
      (expect "timing/offset-less-than-false"
              (evaluate-cql "@2012-01-05 less than 3 days after @2012-01-01")
              nil)
      (expect "timing/within" (evaluate-cql "@2012-01-02 within 3 days of
                                             @2012-01-01") t)
      (expect "timing/within-false" (evaluate-cql "@2012-01-10 within 3 days of
                                                   @2012-01-01") nil)
      (expect "timing/precision-of-boundary"
              (evaluate-cql "@2012-01-04 on or after day of start of
                             Interval[@2012-01-04, @2012-01-08]") t)
      (expect "timing/offset-before-boundary"
              (evaluate-cql "@2012-01-01 3 days before start of
                             Interval[@2012-01-04, @2012-01-08]") t)
      (expect "timing/right-selector"
              (evaluate-cql "@2012-01-08 same as end
                             Interval[@2012-01-04, @2012-01-08]") t)

      ;; Quantities through the UCUM engine. The
      ;; fixtures never write two different units in one expression, so
      ;; everything the engine bought CQL is pinned here. Results are
      ;; compared as text where the *unit* is the point: CQL-EQUIVALENT
      ;; converts, and would accept an answer in any commensurable unit.
      (flet ((rendered (label source text)
               (expect-equal label (cql::cql-to-string (evaluate-cql source))
                             text)))
        ;; "The unit of the result will be the most granular unit of
        ;; either input" - either way round, and exactly
        (rendered "quantity/add-cross-unit" "1 'm' + 1 'cm'" "101.0 'cm'")
        (rendered "quantity/add-cross-unit-reversed" "1 'cm' + 1 'm'"
                  "101.0 'cm'")
        (rendered "quantity/subtract-cross-unit" "1 'm' - 1 'cm'" "99.0 'cm'")
        (rendered "quantity/modulo-cross-unit" "1 'm' mod 30 'cm'" "10.0 'cm'")
        ;; `div` keeps the left unit because the suite says so
        ;; (TruncatedDivide/Divide10.1By3.1CM), where the UCUM algebra
        ;; would make the quotient of two lengths dimensionless
        (rendered "quantity/truncated-divide-left-unit" "5 'm' div 2 'cm'"
                  "250.0 'm'")
        (rendered "quantity/convert-ratio" "convert 5 'mg' to 'g'" "0.005 'g'")
        ;; ConvertQuantity is the one operation that admits a special
        ;; unit: an affine scale converts through its function
        (rendered "quantity/convert-special" "convert 100 'Cel' to 'K'"
                  "373.15 'K'")
        (rendered "quantity/convert-logarithmic" "convert 20 'dB' to '1'"
                  "100.0 '1'")
        (rendered "quantity/convert-calendar" "convert 1 'year' to 'month'"
                  "12.0 'month'"))
      ;; real unit algebra, the recorded refusals
      (expect "quantity/multiply-algebra" (evaluate-cql "10 'mg/dL' * 2 'dL'")
              (evaluate-cql "20 'mg'"))
      (expect "quantity/multiply-square" (evaluate-cql "1.0 'cm' * 2.0 'cm'")
              (evaluate-cql "2.0 'cm2'"))
      (expect "quantity/divide-algebra" (evaluate-cql "1 'kg' / 2 's'")
              (evaluate-cql "0.5 'kg/s'"))
      ;; "when performing division of quantities with the same units,
      ;; the result will have the default UCUM unit ('1')" - which the
      ;; engine reaches by canonicalising, so commensurable is enough
      (expect "quantity/divide-to-unity" (evaluate-cql "6 'm' / 2 'cm'")
              (evaluate-cql "300 '1'"))
      (expect "quantity/compare-cross-unit" (evaluate-cql "1 'm' > 99 'cm'") t)
      (expect "quantity/equal-cross-unit" (evaluate-cql "1 'g' = 1000 'mg'") t)
      ;; "Attempting to operate on quantities with invalid or special
      ;; units will result in a null": incommensurable dimensions and
      ;; the special scales alike, and not a run-time error
      (expect "quantity/incompatible-null" (evaluate-cql "1 'kg' + 1 's'")
              (evaluate-cql "null"))
      (expect "quantity/special-add-null" (evaluate-cql "1 'Cel' + 1 'Cel'")
              (evaluate-cql "null"))
      (expect "quantity/special-multiply-null" (evaluate-cql "2 'Cel' * 2 'Cel'")
              (evaluate-cql "null"))
      (expect "quantity/incommensurable-convert-null"
              (evaluate-cql "convert 5 'mg' to 's'") (evaluate-cql "null"))
      ;; the same rule where only one operand carries the unit, and
      ;; where `div` keeps the left one: a special scale has no factor
      ;; to divide or multiply by whatever the other operand is, and a
      ;; unit the UCUM engine refuses is the invalid half of the rule
      (expect "quantity/special-truncated-divide-null"
              (evaluate-cql "10 'Cel' div 3 'Cel'") (evaluate-cql "null"))
      (expect "quantity/special-times-number-null"
              (evaluate-cql "10 'Cel' * 3") (evaluate-cql "null"))
      (expect "quantity/invalid-times-number-null"
              (evaluate-cql "10 'bogusunit' * 3") (evaluate-cql "null"))
      (expect "quantity/number-times-invalid-null"
              (evaluate-cql "3 * 10 'bogusunit'") (evaluate-cql "null"))
      ;; a calendar duration is neither invalid nor special: it carries
      ;; a scale of its own, so it multiplies by a number
      (expect "quantity/calendar-times-number"
              (evaluate-cql "1 year * 2") (evaluate-cql "2 years"))
      ;; a type with no overload is still an error, not a null
      (expect-message "quantity/power-refused"
                      (lambda () (evaluate-cql "1 'cm' ^ 2")) "cannot apply")

      ;; A delimited identifier is a name whatever it spells, so a
      ;; define may be called after a keyword and still be reachable.
      (let ((values (evaluate-cql-library
                     (cql::parse-library "define \"from\": 1
                        define \"true\": 2
                        define \"exists\": 3
                        define Sum: \"from\" + \"true\" + \"exists\""))))
        (expect "qident/define" (cdr (assoc "true" values :test #'string=)) 2)
        (expect "qident/reference" (cdr (assoc "Sum" values :test #'string=))
                6))
      (expect "qident/tuple-element"
              (evaluate-cql "(Tuple { \"where\": 4 }).\"where\"") 4)
      (expect "qident/alias"
              (evaluate-cql "({1, 2}) \"where\" return \"where\" * 2")
              (evaluate-cql "{2, 4}"))

      ;; equality of a list or a tuple is decided by its first
      ;; unequal element, whichever way it is unequal
      (expect "equal/list-differs-before-null"
              (evaluate-cql "{1, 2} = {3, null}") nil)
      (expect "equal/tuple-differs-before-null"
              (evaluate-cql "Tuple { Id: 1, Name: 'John' }
                             = Tuple { Id: 2, Name: null }")
              nil)
      (expect "equal/tuple-null-before-differs"
              (evaluate-cql "Tuple { Id: null, Name: 'John' }
                             = Tuple { Id: 1, Name: 'James' }")
              (evaluate-cql "null"))

      ;; a temporal is uncertain below its own precision however coarse
      ;; the question, and certain once it reaches the second
      (expect "uncertainty/day-precision-datetime"
              (evaluate-cql "days between DateTime(2015, 2, 10)
                             and DateTime(2015, 3)")
              (evaluate-cql "Interval[18, 49]"))
      (expect "uncertainty/year-precision-datetime"
              (evaluate-cql "years between DateTime(2005) and DateTime(2010)")
              (evaluate-cql "Interval[4, 5]"))
      (expect "uncertainty/second-is-exact"
              (evaluate-cql "hours between @2017-03-12T01:00:00-07:00
                             and @2017-03-12T03:00:00-06:00") 1)

      ;; the separator of Combine is data, not a format control
      (expect "combine/tilde-separator" (evaluate-cql "Combine({'a', 'b'}, '~')")
              "a~b")
      (expect "combine/non-strings" (evaluate-cql "Combine({1, 2.50}, '-')")
              "1-2.50")

      ;; an instance selector may name its type in full
      (expect "instance/qualified-type"
              (evaluate-cql "FHIR.Quantity { value: 5, unit: 'mg' }")
              (evaluate-cql "5 'mg'"))

      ;; stepping past the end of a type is an error in every type that
      ;; has one, not a silently widened value
      (expect-error "step/decimal-maximum" "successor of maximum Decimal")
      (expect-error "step/decimal-minimum" "predecessor of minimum Decimal")
      (expect-error "step/quantity-maximum" "successor of maximum Quantity")
      (expect-error "step/no-extent" "maximum Boolean")

      ;; Now() reads the clock once per evaluation, and a query row is
      ;; a fresh binding scope rather than a fresh evaluation
      (let ((environment (cql:make-environment)))
        (expect "clock/one-reading-per-call"
                (evaluate-cql "({1, 2, 3}) X return all Now()" environment)
                (evaluate-cql "{Now(), Now(), Now()}" environment))
        (expect-equal "clock/shared-across-bindings"
                      (cql:cql-equivalent (cql::environment-now environment)
                                          (evaluate-cql "Now()" environment))
                      t))

      ;; a `define function` in the environment is the function of that
      ;; name, builtin or not, in both tiers
      (let ((environment (cql:make-environment)))
        (cql::prepare-environment
         (cql::parse-library "define function Count(items List<Integer>): 99")
         environment)
        (expect "function/shadows-builtin"
                (evaluate-cql "Count({1, 2, 3})" environment) 99))
      ;; an arity error is reported before an argument is evaluated
      (let ((library (cql::parse-library
                      "define function F(a Integer): a
                       define Bad: F(1, maximum Integer + 1)")))
        (expect-message "function/arity"
                        (lambda () (evaluate-cql-library library))
                        "F takes 1 argument"))

      ;; a reused environment answers this call, not the last one: the
      ;; memoised defines are dropped on entry
      (let ((environment (cql:make-environment))
            (library (cql::parse-library "define C: Count([Encounter])")))
        (let ((cql:*retrieve* #'example-retrieve))
          (expect "cache/first-context"
                  (cdr (assoc "C" (evaluate-cql-library
                                   library :environment environment)
                              :test #'string=))
                  3))
        (expect "cache/second-context"
                (cdr (assoc "C" (evaluate-cql-library
                                 library :environment environment)
                            :test #'string=))
                0))
      ;; a name defined twice is one define in both tiers
      (expect-equal "library/duplicate-define"
                    (evaluate-cql-library
                     (cql::parse-library "define A: 1 define B: 2 define A: 3"))
                    '(("A" . 3) ("B" . 2)))

      ;; queries over literal lists
      (expect "query/return-distinct"
              (evaluate-cql "({1, 2, 2, 3}) X return X")
              (evaluate-cql "{1, 2, 3}"))
      (expect "query/return-all"
              (evaluate-cql "({1, 2, 2, 3}) X return all X")
              (evaluate-cql "{1, 2, 2, 3}"))
      (expect "query/let"
              (evaluate-cql "({1, 2, 3}) X let doubled: X * 2
                             where doubled > 2 return doubled")
              (evaluate-cql "{4, 6}"))
      (expect "query/aggregate"
              (evaluate-cql "({1, 2, 3, 4, 5}) N aggregate R starting 1: R * N")
              120)
      (expect "query/aggregate-distinct"
              (evaluate-cql "({1, 1, 2}) N aggregate distinct R starting 0: R + N")
              3)
      ;; Deduplication answers CQL equivalence, not equality, and the
      ;; key that partitions it (WRITE-EQUIVALENCE-KEY) has to
      ;; reproduce every class of it exactly. One check per class,
      ;; both for what collapses and for what must not.
      (expect "distinct/decimal-scale" (evaluate-cql "distinct {1.0, 1.00, 1}")
              (evaluate-cql "{1.0}"))
      (expect "distinct/decimal-differs" (evaluate-cql "distinct {1.0, 1.5}")
              (evaluate-cql "{1.0, 1.5}"))
      (expect "distinct/null" (evaluate-cql "distinct {null, null, 1}")
              (evaluate-cql "{null, 1}"))
      ;; a comparison beyond the shared precision is uncertain, so
      ;; these four are four values, while an offset is folded in
      (expect "distinct/temporal-precision"
              (evaluate-cql "distinct {@2012, @2012-01, @2012-01-01,
                                       @2012-01-01T00:00:00}")
              (evaluate-cql "{@2012, @2012-01, @2012-01-01,
                              @2012-01-01T00:00:00}"))
      (expect "distinct/temporal-offset"
              (evaluate-cql "distinct {@2012-01-01T10:30:00+01:00,
                                       @2012-01-01T09:30:00Z}")
              (evaluate-cql "{@2012-01-01T10:30:00+01:00}"))
      (expect "distinct/quantity-precision"
              (evaluate-cql "distinct {1 'cm', 1.00 'cm', 10 'mm'}")
              (evaluate-cql "{1 'cm'}"))
      (expect "distinct/quantity-unit"
              (evaluate-cql "distinct {1 'cm', 1 'mm'}")
              (evaluate-cql "{1 'cm', 1 'mm'}"))
      ;; past +DISTINCT-SCAN-LIMIT+ the filter keys instead of
      ;; scanning, so the equivalence key has to agree with
      ;; CQL-EQUIVALENT on cross-unit quantities: both of these reduce
      ;; to one gramme in the UCUM base units and must land on one key
      (expect "distinct/quantity-cross-unit-keyed"
              (evaluate-cql "distinct {1, 2, 3, 4, 5, 6, 7, 8, 9,
                                       1 'g', 1000 'mg', 2 'g'}")
              (evaluate-cql "{1, 2, 3, 4, 5, 6, 7, 8, 9, 1 'g', 2 'g'}"))
      ;; and where a keyed quantity meets an unkeyable one: a
      ;; kilosecond is an ordinary UCUM term and keys, a second is a
      ;; calendar duration and does not, yet the two are equivalent -
      ;; the filter must reach the same answer whichever comes first
      (expect-equal "distinct/quantity-keyed-meets-calendar"
                    (evaluate-cql "Count(distinct {1, 2, 3, 4, 5, 6, 7, 8, 9,
                                                   1 'ks', 1000 's'})")
                    10)
      (expect-equal "distinct/calendar-meets-keyed-quantity"
                    (evaluate-cql "Count(distinct {1, 2, 3, 4, 5, 6, 7, 8, 9,
                                                   1000 's', 1 'ks'})")
                    10)
      ;; calendar durations are equivalent by convention, and not
      ;; transitively so - twelve months is 360 days, not 365 - which
      ;; is why they carry no key and stay on the linear scan
      (expect "distinct/calendar-duration"
              (evaluate-cql "distinct {1 'year', 12 'months', 365 'days'}")
              (evaluate-cql "{1 'year'}"))
      ;; string equivalence collapses whitespace runs and ignores case
      (expect "distinct/string-case-and-space"
              (evaluate-cql "distinct {'a  b', 'A B', 'ab'}")
              (evaluate-cql "{'a b', 'ab'}"))
      (expect-equal "distinct/first-occurrence-wins"
                    (evaluate-cql "First(distinct {'a  b', 'A B'})") "a  b")
      (expect "distinct/tuple-null"
              (evaluate-cql "distinct { Tuple { a: null, b: 1 },
                                        Tuple { a: null, b: 1 },
                                        Tuple { a: null, b: 2 } }")
              (evaluate-cql "{ Tuple { a: null, b: 1 },
                               Tuple { a: null, b: 2 } }"))
      (expect "distinct/nested-list"
              (evaluate-cql "distinct { {1, 2}, {1, 2.0}, {1, 3} }")
              (evaluate-cql "{ {1, 2}, {1, 3} }"))
      (expect "distinct/interval"
              (evaluate-cql "distinct { Interval[1, 10], Interval[1, 10],
                                        Interval[2, 10] }")
              (evaluate-cql "{ Interval[1, 10], Interval[2, 10] }"))
      ;; tuples of different widths are not comparable at all, which
      ;; CQL reports rather than answering false
      (expect-error "distinct/tuple-width"
                    "distinct { Tuple { a: 1 }, Tuple { a: 1, b: 2 } }")
      (expect "query/return-distinct-tuples"
              (evaluate-cql "({1, 1, 2}) X return Tuple { v: X }")
              (evaluate-cql "{ Tuple { v: 1 }, Tuple { v: 2 } }"))
      (expect "query/aggregate-distinct-rows"
              (evaluate-cql "from ({1, 1, 2}) A, ({3, 3}) B
                             aggregate distinct R starting 0: R + A + B")
              9)
      (expect "query/multi-source-tuples"
              (evaluate-cql "from ({2, 3}) A, ({5, 6}) B")
              (evaluate-cql "{ {A: 2, B: 5}, {A: 2, B: 6},
                               {A: 3, B: 5}, {A: 3, B: 6} }"))
      (expect "query/multi-source-count"
              (evaluate-cql "Count(from ({1, 2, 3}) A, ({4, 5}) B)") 6)
      ;; null sorts below every value, so it leads an ascending sort
      ;; and trails a descending one
      (expect "sort/null-first" (evaluate-cql "({3, null, 1}) X sort asc")
              (evaluate-cql "{null, 1, 3}"))
      (expect "sort/null-last" (evaluate-cql "({3, null, 1}) X sort desc")
              (evaluate-cql "{3, 1, null}"))

      ;; The compiled tier resolves a loop-invariant name - a define, a
      ;; parameter, a terminology - once per call through a lazy cell
      ;; rather than once per row (see "Loop-invariant references" in
      ;; source/cql/compiler.lisp). Both tiers must still answer the
      ;; same values, ask the host as often, and reach a failing
      ;; reference at the same point.
      (let ((library (cql::parse-library
                      "library Hoist version '1.0'
                       parameter Limit Integer default 2
                       define Ten: 10
                       define Kept: ({1, 2, 3, 4}) X
                                      where X > Limit and X < Ten
                                      return all X * Ten
                       define Nested: ({1, 2}) X return all
                         Count((({10, 20}) Y where Y > X * Ten return all Y))
                       define Sorted: ({3, 1}) X
                                        return all Tuple { v: X * Ten }
                                        sort by v")))
        (let ((values (evaluate-cql-library library)))
          ;; a define and a parameter read from a `where`, over rows
          (expect "hoist/where-references"
                  (cdr (assoc "Kept" values :test #'string=))
                  (evaluate-cql "{30, 40}"))
          ;; the inner loop reads the outer query's alias, which is
          ;; row-varying and stays a lexical, and a define, which is
          ;; not and is hoisted past both loops
          (expect "hoist/nested-query"
                  (cdr (assoc "Nested" values :test #'string=))
                  (evaluate-cql "{1, 0}"))
          (expect "hoist/sort-by-column"
                  (cdr (assoc "Sorted" values :test #'string=))
                  (evaluate-cql "{ Tuple { v: 10 }, Tuple { v: 30 } }"))))
      ;; `sort by` names the columns of the result, so the query's own
      ;; aliases are out of scope there in both tiers
      (expect-message "hoist/sort-by-alias-out-of-scope"
                      (lambda ()
                        (evaluate-cql "({3, 1}) X return all Tuple { v: X }
                                       sort by X"))
                      "no definition named X")
      ;; one host call for a define however many rows read it: the
      ;; memoised value is what both tiers resolve to
      (let ((calls 0))
        (let ((cql:*retrieve* (lambda (type code-path terminology)
                                (declare (ignore code-path terminology))
                                (incf calls)
                                (if (string= type "Encounter")
                                    +encounters+
                                    (vector)))))
          (evaluate-cql-library
           (cql::parse-library "define Enc: [Encounter]
                                define Rows: ({1, 2, 3, 4}) X
                                               where X > Count(Enc)
                                               return all X")))
        (expect-equal "hoist/define-evaluated-once" calls 1))
      ;; a reference no row reaches is never resolved: a query over an
      ;; empty source must not make a failing define fail, and one over
      ;; rows must still fail where the interpreter fails
      (let ((library (cql::parse-library
                      "define Boom: Message(1, true, 'c', 'Error', 'boom')
                       define Empty: ({}) X where X > Boom return all X
                       define Rows: ({1, 2}) X where X > Boom return all X")))
        (flet ((value (name)
                 (if (eq *tier* :compiled)
                     (cql:library-value
                      (compile-timed (lambda () (cql:compile-library library)))
                      name)
                     (cql:evaluate-library library :expression name))))
          (expect "hoist/zero-rows-resolves-nothing" (value "Empty")
                  (evaluate-cql "{}"))
          (expect-message "hoist/first-row-resolves"
                          (lambda () (value "Rows")) "boom")))

      ;; retrieves, with and without a host hook
      (expect "retrieve/no-hook" (evaluate-cql "Count([Encounter])") 0)
      (let ((cql:*retrieve* #'example-retrieve))
        (expect "retrieve/count" (evaluate-cql "Count([Encounter])") 3)
        (expect "retrieve/where-return"
                (evaluate-cql "[Encounter] E where E.status = 'finished'
                               return E.id")
                (evaluate-cql "{'e1', 'e3'}"))
        (expect "retrieve/sort-desc"
                (evaluate-cql "[Encounter] E return E.day sort desc")
                (evaluate-cql "{3, 2, 1}"))
        (expect "retrieve/sort-by-column"
                (evaluate-cql "[Encounter] E
                               return Tuple { id: E.id, day: E.day }
                               sort by day")
                (evaluate-cql "{ Tuple { id: 'e2', day: 1 },
                                 Tuple { id: 'e3', day: 2 },
                                 Tuple { id: 'e1', day: 3 } }"))
        (expect "retrieve/with-such-that"
                (evaluate-cql "[Encounter] E
                               with [Condition] C such that C.encounter = E.id
                               return E.id")
                (evaluate-cql "{'e1'}"))
        (expect "retrieve/without-such-that"
                (evaluate-cql "[Encounter] E
                               without [Condition] C
                                 such that C.encounter = E.id
                               return E.id")
                (evaluate-cql "{'e2', 'e3'}"))
        (expect "retrieve/multi-source"
                (evaluate-cql "Count(from [Encounter] E, [Condition] C)") 3))
      ;; what a terminology-filtered retrieve hands the host: the type,
      ;; the code path and the evaluated terminology reference
      (let ((seen nil))
        (let ((cql:*retrieve*
                (lambda (type code-path terminology)
                  (setf seen (list type code-path
                                   (and terminology
                                        (cql:terminology-id terminology))))
                  (vector))))
          (evaluate-cql-library
           (cql::parse-library
            (concatenate 'string +terminology-library+
                         "
   define Filtered: [Encounter: status in \"Finished\"]"))))
        (expect-equal "retrieve/terminology-argument" seen
                      (list "Encounter" "status" +finished-valueset+)))

      ;; value set membership, driven by the second hook
      (let ((library (cql::parse-library +terminology-library+)))
        (let ((values (evaluate-cql-library library)))
          (expect "valueset/no-hook"
                  (cdr (assoc "InSet" values :test #'string=))
                  (evaluate-cql "null")))
        (let* ((cql:*valueset-member* #'example-valueset-member)
               (values (evaluate-cql-library library)))
          (expect "valueset/in" (cdr (assoc "InSet" values :test #'string=)) t)
          (expect "valueset/out"
                  (cdr (assoc "OutOfSet" values :test #'string=)) nil))))
    (when stream
      (format stream "~&CQL hand-written checks (~(~A~)): ~D of ~D passed~%"
              *tier* (- checks (length failures)) checks))
    (when failures
      (error "CQL hand-written checks failed (~(~A~) tier):~{~%  ~A~}"
             *tier* (reverse failures)))
    checks))

(defun run-suite (&key (stream *standard-output*) verbose (min-pass 1806)
                       (max-fail 14) (max-error 3) (min-checks 220))
  (let ((*compiles* 0) (*compile-time* 0))
    ;; the hand-written checks fail loudly on a wrong answer, but a
    ;; deleted check is silent: they carry a floor of their own, both
    ;; tiers counted
    (let ((checks (run-hook-checks :stream stream)))
      (when (and min-checks (< checks min-checks))
        (error "CQL hand-written checks regressed: ~D checks, floor is ~D"
               checks min-checks)))
    (let ((files (sort (directory (%system-relative "vendor/cql-tests/tests/cql/*.xml"))
                       #'string< :key #'pathname-name))
          (total-pass 0) (total-fail 0) (total-errors 0) (total-skip 0)
          (total-mismatch 0))
      (dolist (path files)
        (destructuring-bind (pass fail errors skip mismatch)
            (run-file path :verbose verbose :stream stream)
          (incf total-pass pass) (incf total-fail fail)
          (incf total-errors errors) (incf total-skip skip)
          (incf total-mismatch mismatch)
          (when stream
            (format stream "~&  ~30A ~4D pass ~4D fail ~4D error ~4D skip ~
~4D mismatch~%"
                    (pathname-name path) pass fail errors skip mismatch))))
      (let ((total (+ total-pass total-fail total-errors total-skip
                      total-mismatch)))
        (when stream
          (format stream "~&CQL suite (both tiers): ~D pass, ~D fail, ~D ~
error, ~D skipped, ~D tier mismatches of ~D (~,1F%)~%"
                  total-pass total-fail total-errors total-skip total-mismatch
                  total (* 100.0 (/ total-pass (max 1 total))))
          (format stream "~&CQL compile: ~D expressions/libraries, ~,1F ms ~
each~%"
                  *compiles*
                  (/ (* 1000.0 *compile-time*)
                     (max 1 *compiles*) internal-time-units-per-second)))
        ;; a disagreement between the tiers is never a floor question
        (when (plusp total-mismatch)
          (error "CQL tiers disagree on ~D case~:P" total-mismatch))
        (when (and min-pass (< total-pass min-pass))
          (error "CQL suite regressed: ~D passes, floor is ~D"
                 total-pass min-pass))
        ;; the pass floor alone lets a fail turn into an error (or the
        ;; reverse) unnoticed, and an error is the worse of the two:
        ;; both counts are therefore ceilings as well
        (when (and max-fail (> total-fail max-fail))
          (error "CQL suite regressed: ~D failures, ceiling is ~D"
                 total-fail max-fail))
        (when (and max-error (> total-errors max-error))
          (error "CQL suite regressed: ~D errors, ceiling is ~D"
                 total-errors max-error))
        (list :pass total-pass :fail total-fail :errors total-errors
              :skip total-skip :mismatch total-mismatch :total total)))))
