;;;; SPDX-License-Identifier: AGPL-3.0-or-later

(defpackage #:schematicl-fhirpath/fhirpathjs
  (:use #:cl)
  (:local-nicknames (#:fhirpath #:schematicl-fhirpath))
  (:export #:run-suite))

(in-package #:schematicl-fhirpath/fhirpathjs)

(defun %cases-dir ()
  (merge-pathnames "vendor/fhirpathjs/"
                   (asdf:system-source-directory "schematicl-fhirpath")))

(defvar *skips* (make-hash-table :test #'equal))

(defun %skip (reason &rest keys)
  (dolist (key keys)
    (setf (gethash key *skips*) reason)))

;;; Carried over from the battery's first skip list. Its two
;;; Extension-typing skips are gone: schematicl's type layer answers
;;; both of them correctly.
(%skip "DSTU2 model typing (this engine ships the R4 model only)"
       "6.3_types :: ** Check if the nested nodes in the DSTU2 model are of the correct type")
(%skip "fhirpath.js compares null-valued primitives by their (absent) value in subsetOf/supersetOf, but by node in distinct() — its own fixtures disagree, and this engine keeps the node reading everywhere (these two passed before item 4 only because the nulls were invisible)"
       "5.1_existence :: ** subsetOf for collections with null values (2)"
       "5.1_existence :: ** supersetOf for collections with null values (1)")

(%skip "Integer64: the R5 nnnL literal and the Long/integer64 types are outside this engine's grammar"
       "4.1_literals :: -7L"
       "5.5_conversion :: ** Long to int"
       "5.5_conversion :: ** int to Long"
       "5.5_conversion :: ** str to Long"
       "5.5_conversion :: ** Bool to Long"
       "5.5_conversion :: ** Long to decimal"
       "5.5_conversion :: ** 1L to boolean"
       "5.5_conversion :: ** 0L to boolean"
       "5.5_conversion :: ** 2L to boolean"
       "5.7_math :: ** Can take the absolute value of a negative long number"
       "5.7_math :: ** Can take the absolute value of a positive long number"
       "6.2_comparision :: less than, with long numbers"
       "6.2_comparision :: less than, with long number and integer"
       "6.2_comparision :: less than, with long number and decimal"
       "6.2_comparision :: greater than, with long numbers"
       "6.2_comparision :: greater than, with long number and integer"
       "6.2_comparision :: greater than, with long number and decimal"
       "6.2_comparision :: greater or equal than, with long numbers"
       "6.2_comparision :: greater or equal than, with long number and integer"
       "6.2_comparision :: greater or equal than, with long number and decimal"
       "6.2_comparision :: less than or equal, with long numbers"
       "6.2_comparision :: less than or equal, with long number and integer"
       "6.2_comparision :: less than or equal, with long number and decimal"
       "6.3_types :: ** is long integer"
       "6.6_math :: ** The precision of multiplying a long integer by a decimal number"
       "6.6_math :: ** Can multiply two long number literals"
       "6.6_math :: ** Can multiply a long number literal by a number literal"
       "6.6_math :: ** Can multiply a number literal by a long number literal"
       "6.6_math :: ** Can multiply a long number literal by a decimal literal"
       "6.6_math :: ** Can multiply a decimal literal by a long number literal"
       "6.6_math :: ** Can multiplying a long number by a quantity (1)"
       "6.6_math :: ** Can multiplying a long number by a quantity (2)"
       "6.6_math :: ** The precision of dividing a decimal number by a long integer"
       "6.6_math :: ** Can divide two long number literals"
       "6.6_math :: ** Can divide a long number literal by a number literal"
       "6.6_math :: ** Can divide a long number literal by a decimal literal"
       "6.6_math :: ** Can divide a decimal literal by a long number literal"
       "6.6_math :: ** Can dividing a long number by a quantity (1)"
       "6.6_math :: ** Can dividing a long number by a quantity (2)"
       "6.6_math :: ** Error dividing a Quantity literal by a long number literal"
       "6.6_math :: ** Empty result when dividing by zero (1)"
       "6.6_math :: ** Empty result when dividing by zero (2)"
       "6.6_math :: ** Empty result when dividing by zero (3)"
       "6.6_math :: ** The precision of adding a long integer and a decimal number"
       "6.6_math :: ** Can add two long number literals"
       "6.6_math :: ** Can add a number literal to a long number literal"
       "6.6_math :: ** Can add a long number literal to a number literal"
       "6.6_math :: ** Can add a long number literal to a number literal #2"
       "6.6_math :: ** Can add a decimal literal to a long number literal"
       "6.6_math :: ** Adding a long number literal to a Quantity literal"
       "6.6_math :: ** Adding a Quantity literal to a long number literal"
       "6.6_math :: ** The precision of subtracting a decimal number from a long integer"
       "6.6_math :: ** Can subtract two long number literals"
       "6.6_math :: ** Can subtract a number literal from a long number literal"
       "6.6_math :: ** Can subtract a long number literal to a number literal"
       "6.6_math :: ** Can subtract a long number literal to a number literal #2"
       "6.6_math :: ** Can subtract a decimal literal from a long number literal"
       "6.6_math :: ** Subtracting a long number literal from a Quantity literal"
       "6.6_math :: ** Subtracting a Quantity literal from a long number literal"
       "6.6_math :: ** The precision of subtracting a long number from a quantity"
       "6.6_math :: ** The precision of subtracting a quantity from a long number"
       "6.6_math :: ** Can div two long number literals"
       "6.6_math :: ** Can div a long number literal by a number literal"
       "6.6_math :: ** Can div a long number literal by a decimal literal"
       "6.6_math :: ** Can div a decimal number by a long number"
       "6.6_math :: ** Dividing a Quantity literal by a long number literal"
       "6.6_math :: ** Can mod two long number literals"
       "6.6_math :: ** Can mod a long number literal by a number literal"
       "6.6_math :: ** Can mod a long number literal by a decimal literal"
       "6.6_math :: ** The precision of modding a decimal number by a long integer"
       "6.6_math :: ** Can mod a long number literal by a decimal literal #2"
       "6.6_math :: ** Dividing a Quantity literal by a long number literal #2"
       "bigint :: ** check if value[x] is of type integer64"
       "bigint :: ** check if the value in value[x] is actually stored as a BigInt")

(%skip "repeat() eliminates duplicates by identity, so a collection of quantities collapses to nothing (unrelated to units: `(3 'm').combine(3 'm').repeat($this)` is empty too)"
       "5.2_filtering_and_projection :: ** should use year-to-month conversion factor (https://hl7.org/fhirpath/#equals)"
       "5.2_filtering_and_projection :: ** should compare quantities for equality (https://hl7.org/fhirpath/#equals)")

;;; The annum case below needs toQuantity('seconds') to convert a
;;; calendar year to the definite scale at all, which is the
;;; target-unit argument this engine does not take; its year/month
;;; factor question never arises here.
(%skip "quantity values expose no .value/.unit members, and toQuantity() takes no target-unit argument"
       "6.6_math :: ** Changing the places of the terms may change the sum because of the year/month conversion factor"
       "4.1_literals :: (2 years).value"
       "6.6_math :: ** The precision of multiplying two quantities"
       "6.6_math :: ** The precision of multiplying a quantity by a number"
       "6.6_math :: ** The precision of multiplying a number by a quantity"
       "6.6_math :: ** The precision of dividing two quantities"
       "6.6_math :: ** The precision of dividing a quantity by a number"
       "6.6_math :: ** The precision of adding two quantities"
       "6.6_math :: ** The precision of adding a number and a quantity"
       "6.6_math :: ** The precision of adding a quantity and a number"
       "6.6_math :: ** Changing the places of the terms does not change the sum"
       "6.6_math :: ** The precision of subtracting two quantities"
       "6.6_math :: ** The precision of subtracting a decimal number from a quantity")

(%skip "the math functions do not accept a Quantity focus"
       "5.7_math :: ** Can round a quantity upward to its nearest integer value while keeping the same unit"
       "5.7_math :: ** Can round a quantity downward to its nearest integer value while keeping the same unit"
       "5.7_math :: ** Can round a quantity with a given accuracy while keeping the same unit"
       "5.7_math :: ** Can return the integer part of a negative quantity while keeping the same unit")

(%skip "phase-4 material: @-literal component ranges (month 13, 31 February, hour 25) are not validated"
       "4.1_literals :: @2019-00"
       "4.1_literals :: @2019-13"
       "4.1_literals :: @2019-01-00"
       "4.1_literals :: @2019-01-32"
       "4.1_literals :: @2019-02-29"
       "4.1_literals :: @2019-04-31"
       "4.1_literals :: @2019-02-29T12:00"
       "4.1_literals :: @2024-01-31T23:60:00Z"
       "4.1_literals :: @2024-01-31T23:59:61Z"
       "4.1_literals :: @2024-01-31T23:59:59+14:01"
       "4.1_literals :: @T25:00"
       "4.1_literals :: @T12:60"
       "4.1_literals :: @T12:30:61")

(%skip "regular-expression divergence: the two-argument matches(pattern, flags) form, and $n backreferences in replaceMatches"
       "5.6_string_manipulation :: ** matches with flags - case insensitive"
       "5.6_string_manipulation :: ** matches with flags - multiline"
       "5.6_string_manipulation :: ** matches with flags - invalid flag throws error"
       "5.6_string_manipulation :: ** matches with flags - invalid x flag throws error"
       "5.6_string_manipulation :: ** matches with flags - combined im"
       "5.6_string_manipulation :: ** matchesFull with flags - case insensitive"
       "5.6_string_manipulation :: ** matchesFull with flags - multiline anchors"
       "5.6_string_manipulation :: ** matchesFull with flags - invalid flag throws error"
       "5.6_string_manipulation :: ** matchesFull with flags - invalid x flag throws error"
       "5.6_string_manipulation :: ** replaceMatches 3"
       "5.6_string_manipulation :: ** replaceMatches replaces each match"
       "5.6_string_manipulation :: ** replaceMatches with a unicode character class escape")

(%skip "string-literal escapes: surrogate pairs are not combined, and a malformed \\u escape errors instead of degrading to text"
       "4.1_literals :: '\\uD83E\\uDDB6\\uD83D\\uDCA9'"
       "4.1_literals :: '\\u12'"
       "4.1_literals :: '\\u123'"
       "4.1_literals :: '\\u12G4'"
       "4.1_literals :: '\\uZZZZ'"
       "4.1_literals :: `bad\\u12`"
       "4.1_literals :: `bad\\u123`"
       "4.1_literals :: `bad\\u12G4`"
       "4.1_literals :: `bad\\uZZZZ`"
       "5.6_string_manipulation :: ** testEscapeUnescape 2u-slash")

(%skip "extra arguments to the unary math functions are ignored where fhirpath.js errors"
       "5.7_math :: ** Error taking the absolute value due to too many input parameters"
       "5.7_math :: ** Error rounding a number due to too many input parameters"
       "5.7_math :: ** Error exponentiation due to too many input parameters"
       "5.7_math :: ** Error rounding a number due to too many input parameters #2"
       "5.7_math :: ** Error taking logarithm due to too many input parameters"
       "5.7_math :: ** Error taking square root due to too many input parameters"
       "5.7_math :: ** Error taking integer part due to too many input parameters")

(%skip "the R4 model's subsumption does not carry the abstract Element/BackboneElement supertypes"
       "6.3_types :: ** valueQuantity.value is Element"
       "6.3_types :: ** Patient.contact is BackboneElement"
       "6.3_types :: ** Patient.contact is Element"
       "6.3_types :: ** StructureDefinition.snapshot.element.type is Element"
       "6.3_types :: ** as Coding"
       "6.3_types :: ** as Element")

(%skip "the spec's singleton-evaluation error where fhirpath.js answers empty or truthy"
       "5.5_conversion :: ** collection to int"
       "5.5_conversion :: ** collection to Long"
       "5.5_conversion :: ** collection to decimal"
       "5.5_conversion :: ** collection to boolean"
       "simple :: Patient.name.exists(given)")

(%skip "children() over model-typed backbones, and its element order"
       "5.8_tree_navigation :: ** children() processes a child node that has only a property starting with _"
       "5.8_tree_navigation :: ** children() on a resource should not treat the resourceType property as a child")

(%skip "strict model navigation errors where fhirpath.js answers empty - load-bearing for the compiled tier's dom-3 static pass"
       "6.3_types :: ** descendants() returns resource nodes with the correct data types (1)")

(%skip "join() renders non-string items instead of erroring, and joins an empty collection to the empty string"
       "5.6_string_manipulation :: ** join string with date throws error"
       "5.6_string_manipulation :: ** join on empty input collection")

(%skip "lastIndexOf() is not implemented"
       "5.6_string_manipulation :: ** lastIndexOf on a literal string abcabc")

(%skip "an empty substring length propagates empty per the spec; fhirpath.js takes the rest of the string"
       "5.6_string_manipulation :: ** substring with empty length")

(%skip "decode('hex') truncates an odd-length input instead of erroring"
       "5.6_string_manipulation :: ** uneven number of chars, so throws an error")

(%skip "power() with a fractional exponent carries double-float rounding"
       "5.7_math :: ** The precision of the power() operation with a fractional exponent")

(%skip "ofType() with a type name outside the model answers empty where fhirpath.js errors"
       "5.2_filtering_and_projection :: ** object (not fhir)")

(%skip "{} = {} is empty per the spec; fhirpath.js reports true"
       "simple :: Patient.name.given.select($this.length) = Patient.name.given.select(length)")

(defun %rational (value)
  (cond ((integerp value) value)
        ((fhirpath:fp-decimal-p value) (fhirpath:fp-decimal-value value))
        ((floatp value) (rationalize value))
        ((rationalp value) value)))

(defun %numbers-equal (actual expected)
  (or (= actual expected)
      ;; fhirpath.js results carry that engine's binary rounding
      (< (abs (- actual expected))
         (* 1/1000000000000 (max 1 (abs expected))))))

(defun %rendered (item)
  (first (ignore-errors (fhirpath::convert-string (list item)))))

(defun %deep-equal (actual expected)
  (cond ((and (hash-table-p actual) (hash-table-p expected))
         (and (= (hash-table-count actual) (hash-table-count expected))
              (loop for key being the hash-keys of actual
                      using (hash-value value)
                    always (multiple-value-bind (other presentp)
                               (gethash key expected)
                             (and presentp (%deep-equal value other))))))
        ((and (vectorp actual) (vectorp expected)
              (not (stringp actual)) (not (stringp expected)))
         (and (= (length actual) (length expected))
              (every #'%deep-equal actual expected)))
        ((and (%rational actual) (%rational expected))
         (%numbers-equal (%rational actual) (%rational expected)))
        (t (equal actual expected))))

(defun %item-equal (actual expected)
  (cond
    ;; booleans compare by identity — NIL is false, never a number
    ((or (eq expected t) (null expected) (eq actual t) (null actual))
     (eq actual expected))
    ((and (%rational actual) (%rational expected))
     (%numbers-equal (%rational actual) (%rational expected)))
    ((and (stringp expected) (not (stringp actual)))
     (let ((rendered (%rendered actual)))
       (or (and rendered (string= rendered expected))
           ;; a Time renders with its grammatical @T prefix here and
           ;; without it in fhirpath.js
           (and rendered (fhirpath:temporal-p actual)
                (eq (fhirpath:temporal-kind actual) :time)
                (string= rendered (concatenate 'string "T" expected)))
           ;; the battery renders quantities both quoted and bare
           (and (fhirpath:quantity-p actual)
                (string= expected
                         (format nil "~A ~A"
                                 (or (%rendered
                                      (let ((v (fhirpath:quantity-value actual)))
                                        (if (integerp v)
                                            v
                                            (fhirpath::make-fp-decimal v))))
                                     "")
                                 (fhirpath:quantity-unit actual)))))))
    ((and (fhirpath:quantity-p actual) (hash-table-p expected))
     (let ((value (gethash "value" expected))
           (unit (or (gethash "unit" expected) (gethash "code" expected))))
       (and value
            (%numbers-equal (%rational (fhirpath:quantity-value actual))
                            (%rational value))
            (or (null unit)
                (string= unit (fhirpath:quantity-unit actual))))))
    (t (%deep-equal actual expected))))

(defun %results-equal (actual expected)
  (and (= (length actual) (length expected))
       (every #'%item-equal actual expected)))

(defun %case-key (file-name test seen)
  (let* ((base (format nil "~A :: ~A" file-name
                       (or (gethash "desc" test) (gethash "expression" test))))
         (count (incf (gethash base seen 0))))
    (if (= count 1) base (format nil "~A #~D" base count))))

(defun %input (test subject resources)
  (let ((file (gethash "inputfile" test)))
    (if file
        (or (gethash file resources)
            (setf (gethash file resources)
                  (jaysimd:parse
                   (uiop:read-file-string
                    (merge-pathnames (format nil "resources/~A" file)
                                     (%cases-dir))))))
        subject)))

(defun %vars (test)
  (let ((table (make-hash-table :test #'equal))
        (variables (gethash "variables" test)))
    (when (hash-table-p variables)
      (loop for key being the hash-keys of variables using (hash-value value)
            do (setf (gethash key table)
                     (if (and (vectorp value) (not (stringp value)))
                         (coerce value 'list)
                         (list value)))))
    table))

(defun %evaluate (test input)
  (handler-case
      (fhirpath:evaluate
       (fhirpath:parse (gethash "expression" test))
       (fhirpath:make-environment
        :resource input
        :vars (%vars test)
        ;; only the R4 model ships with this engine; model-less cases
        ;; evaluate model-less, as fhirpath.js does without a model
        :model (when (equal (gethash "model" test) "r4")
                 (fhirpath:r4-model))))
    (error (condition) (values :error (princ-to-string condition)))))

(defun run-suite (&key (stream *standard-output*) report)
  (let ((resources (make-hash-table :test #'equal))
        (visited (make-hash-table :test #'equal))
        (passed 0) (failed 0) (skipped 0) (skip-passes 0)
        (failing '()) (skip-passing '()))
    (dolist (case-file (sort (directory (merge-pathnames "*.json" (%cases-dir)))
                             #'string< :key #'pathname-name))
      (let* ((document (jaysimd:parse (uiop:read-file-string case-file)))
             (name (pathname-name case-file))
             (seen (make-hash-table :test #'equal))
             (subject (gethash "subject" document)))
        (loop for test across (or (gethash "tests" document) #())
              for expression = (gethash "expression" test)
              ;; the battery nests grouped cases under "group: ..."
              ;; keys, which carry no expression of their own
              when (and (stringp expression)
                        (not (eq t (gethash "disable" test))))
                do (multiple-value-bind (outcome detail)
                       (%evaluate test (%input test subject resources))
                     (let* ((key (%case-key name test seen))
                            (skip (gethash key *skips*))
                            (expected (gethash "result" test))
                            (ok (if (eq t (gethash "error" test))
                                    (eq outcome :error)
                                    (and (not (eq outcome :error))
                                         (%results-equal
                                          outcome
                                          (coerce (or expected #()) 'list))))))
                       (setf (gethash key visited) t)
                       (cond ((and skip ok)
                              (incf skip-passes)
                              (push key skip-passing))
                             (skip (incf skipped))
                             (ok (incf passed))
                             (t (incf failed)
                                (push key failing)
                                (when report
                                  (format stream
                                          "~&FAIL ~A~%  expr: ~S~%  want: ~S~
                                           ~@[ (error)~*~]~%  got:  ~S~@[ ~A~]~%"
                                          key expression
                                          (and expected (coerce expected 'list))
                                          (eq t (gethash "error" test))
                                          outcome detail)))))))))
    (setf failing (nreverse failing) skip-passing (nreverse skip-passing))
    (when stream
      (format stream "~&fhirpath.js battery: ~D pass, ~D fail, ~D skipped, ~
~D unexpected passes among the skips, of ~D~%"
              passed failed skipped skip-passes
              (+ passed failed skipped skip-passes))
      (dolist (key skip-passing)
        (format stream "~&SKIP-PASS ~A~%" key)))
    (when (plusp failed)
      (error "fhirpath.js battery: ~D unexpected failure~:P:~{~%  ~A~}"
             failed failing))
    (when (plusp skip-passes)
      (error "fhirpath.js battery: ~D skipped case~:P now passes:~{~%  ~A~}"
             skip-passes skip-passing))
    ;; a skip key no case answers to is dead weight the two-sided
    ;; discipline cannot see — a renamed or removed fixture case
    (let ((stale (loop for key being the hash-keys of *skips*
                       unless (gethash key visited) collect key)))
      (when stale
        (error "fhirpath.js battery: ~D stale skip key~:P, no case ~
answers to:~{~%  ~A~}"
               (length stale) stale)))
    (values passed failed skipped skip-passes failing)))
