;;; SPDX-FileCopyrightText: © 2024 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(defpackage #:schematicl-fhirpath/test
  (:use #:cl)
  (:local-nicknames (#:fhirpath #:schematicl-fhirpath))
  (:export #:run-suite))

(in-package #:schematicl-fhirpath/test)

(defun %system-relative (subpath)
  (merge-pathnames subpath (asdf:system-source-directory "schematicl-fhirpath")))

(defun read-octets (path)
  (with-open-file (in path :element-type '(unsigned-byte 8))
    (let ((octets (make-array (file-length in)
                              :element-type '(unsigned-byte 8))))
      (read-sequence octets in)
      octets)))

(defvar *input-directory* "vendor/fhirpath/input/")

(defvar *model* nil)

(defun suite-model ()
  (or *model* (fhirpath:r4-model)))

(defun load-input (name cache)
  (when name
    (let* ((base (if (and (> (length name) 4)
                          (string= ".xml" name :start2 (- (length name) 4)))
                     (concatenate 'string (subseq name 0 (- (length name) 4))
                                  ".json")
                     name))
           (path (%system-relative
                  (concatenate 'string *input-directory* base))))
      (multiple-value-bind (cached presentp) (gethash base cache)
        (cond (presentp cached)
              ((probe-file path)
               (setf (gethash base cache)
                     (jaysimd:parse (read-octets path))))
              (t (setf (gethash base cache) :missing)))))))

(defun expected-match-p (actual type text)
  (cond ((equal type "boolean")
         (eq actual (string= text "true")))
        ((equal type "integer")
         (eql (fhirpath::numeric-value actual) (parse-integer text)))
        ((equal type "decimal")
         (eql (fhirpath::numeric-value actual)
              (fhirpath::parse-decimal-rational text)))
        ((member type '("string" "code" "id" "uri") :test #'equal)
         (and (stringp actual) (string= actual text)))
        ((member type '("date" "dateTime" "time") :test #'equal)
         (let ((actual-text (cond ((fhirpath:temporal-p actual)
                                   (fhirpath:temporal-text actual))
                                  ((stringp actual) actual)
                                  (t nil)))
               (expected (if (and (plusp (length text))
                                  (char= (char text 0) #\@))
                             (subseq text 1)
                             text)))
           (and actual-text (string= actual-text expected))))
        (t
         ;; Untyped or exotic: compare via toString. An untyped temporal
         ;; expectation is written as a FHIRPath literal (@2014-01,
         ;; @T10:30:00.000), whose @-prefix is grammar, not part of the
         ;; value's text — drop it for temporals only.
         (let ((rendered (first (fhirpath::convert-string (list actual))))
               (expected (if (and (fhirpath:temporal-p actual)
                                  (plusp (length text))
                                  (char= (char text 0) #\@))
                             (subseq text 1)
                             text)))
           (and rendered (string= rendered expected))))))

(defun suite-membership (url system code)
  (declare (ignore code))
  (if (equal (subseq url 0 (position #\| url))
             "http://hl7.org/fhir/ValueSet/data-absent-reason")
      (if (equal system "http://terminology.hl7.org/CodeSystem/data-absent-reason")
          :in
          :out)
      :unknown))

(defun run-test (test resource)
  (let ((expression (let ((context (gethash "context" test))
                          (expression (gethash "expression" test)))
                      ;; one evaluation, so that the focus keeps the
                      ;; type its navigation gave it
                      (if (stringp context)
                          (format nil "(~A).select(~A)" context expression)
                          expression)))
        (invalid (let ((value (gethash "invalid" test)))
                   (and (stringp value) value)))
        (outputs (gethash "outputs" test))
        (predicate (gethash "predicate" test)))
    (handler-case
        (let* ((environment (fhirpath:make-environment :resource resource
                                                       :model (suite-model)))
               (result (let ((fhirpath:*memberof* #'suite-membership))
                         (fhirpath:evaluate (fhirpath:parse expression)
                                            environment))))
          (when predicate
            ;; predicate="true": boolean CONVERSION of the result
            ;; (empty -> false), not exists()
            (setf result (list (eq t (fhirpath::boolean-value result)))))
          (cond
            (invalid (values :fail "expected an error, got a result"))
            ((/= (length result) (length outputs))
             (values :fail (format nil "expected ~D result~:P, got ~S"
                                   (length outputs) result)))
            ((loop for item in result
                   for output across outputs
                   always (expected-match-p item
                                            (let ((type (gethash "type" output)))
                                              (and (stringp type) type))
                                            (gethash "value" output)))
             (values :pass nil))
            ;; unordered fallback: every expected matched by some item
            ((and (loop for output across outputs
                        always (loop for item in result
                                       thereis (expected-match-p
                                                item
                                                (let ((type (gethash "type" output)))
                                                  (and (stringp type) type))
                                                (gethash "value" output)))))
             (values :pass nil))
            (t (values :fail (format nil "got ~S" result)))))
      (fhirpath:fp-error (condition)
        (if invalid
            (values :pass nil)
            (values :error (princ-to-string condition))))
      (error (condition)
        (if invalid
            (values :pass nil)
            (values :error (princ-to-string condition)))))))

(defun %json (&rest pairs)
  (loop with object = (make-hash-table :test 'equal)
        for (key value) on pairs by #'cddr
        do (setf (gethash key object) value)
        finally (return object)))

(defun %eval (expression &key resource focus)
  (let ((environment (fhirpath:make-environment :resource resource
                                               :model (fhirpath:r4-model)))
        (ast (fhirpath:parse expression)))
    (if focus
        (fhirpath:evaluate ast environment :focus focus)
        (fhirpath:evaluate ast environment))))

(defun run-hook-checks (&key (stream *standard-output*))
  (let* ((patient (%json "resourceType" "Patient" "id" "1"))
         (observation (%json "resourceType" "Observation"
                             "subject" (%json "reference" "Patient/1")))
         (coding (%json "system" "http://loinc.org" "code" "1234-5"))
         ;; one undecidable coding and one member: :IN still wins
         (concept (%json "coding"
                         (vector (%json "code" "other-code") coding)))
         (checks 0)
         (failures '()))
    (flet ((expect (label actual expected)
             (incf checks)
             (unless (equal actual expected)
               (push (format nil "~A: expected ~S, got ~S"
                             label expected actual)
                     failures))))
      ;; resolve(): unbound the hook answers empty; bound it answers
      ;; the host's resources, for Reference and string focus alike
      (expect "resolve/unbound"
              (%eval "Observation.subject.resolve()" :resource observation)
              '())
      (let ((fhirpath:*resolver*
              (lambda (reference)
                (when (string= reference "Patient/1") (list patient)))))
        (expect "resolve/reference"
                (%eval "Observation.subject.resolve().id"
                       :resource observation)
                '("1"))
        (expect "resolve/string" (%eval "'Patient/1'.resolve().id") '("1"))
        (expect "resolve/unresolvable" (%eval "'Patient/2'.resolve()") '()))
      ;; memberOf(): :IN true, :OUT false, :UNKNOWN (and no hook) empty
      (expect "memberOf/unbound" (%eval "'1234-5'.memberOf('vs')") '())
      (let ((fhirpath:*memberof*
              (lambda (url system code)
                (declare (ignore url system))
                (cond ((string= code "1234-5") :in)
                      ((string= code "out-code") :out)
                      (t :unknown)))))
        (expect "memberOf/code-in" (%eval "'1234-5'.memberOf('vs')") '(t))
        (expect "memberOf/code-out" (%eval "'out-code'.memberOf('vs')") '(nil))
        (expect "memberOf/code-unknown" (%eval "'other'.memberOf('vs')") '())
        (expect "memberOf/coding" (%eval "memberOf('vs')" :focus coding) '(t))
        (expect "memberOf/concept-in"
                (%eval "memberOf('vs')" :focus concept) '(t))
        (expect "memberOf/concept-out"
                (%eval "memberOf('vs')"
                       :focus (%json "coding"
                                     (vector (%json "code" "out-code"))))
                '(nil))
        (expect "memberOf/concept-unknown"
                (%eval "memberOf('vs')"
                       :focus (%json "coding"
                                     (vector (%json "code" "other-code"))))
                '()))
      ;; htmlChecks(): vacuous truth, empty focus propagates
      (expect "htmlChecks/singleton" (%eval "'<div/>'.htmlChecks()") '(t))
      (expect "htmlChecks/empty" (%eval "{}.htmlChecks()") '())
      ;; toLong(): the R5 digit-string wire form, no range check
      (expect "toLong/digits" (%eval "'123'.toLong()") '(123))
      (expect "toLong/signed" (%eval "'-7'.toLong()") '(-7))
      (expect "toLong/junk" (%eval "'x'.toLong()") '())
      (expect "toLong/integer" (%eval "(12).toLong()") '(12))
      (expect "convertsToLong/digits" (%eval "'123'.convertsToLong()") '(t))
      (expect "convertsToLong/junk" (%eval "'x'.convertsToLong()") '(nil))
      ;; Quantities through the UCUM engine. The
      ;; official fixtures reach mass and length; these pin the
      ;; decisions the fhirpath.js battery documents case by case.
      (expect "quantity/cross-unit-compare" (%eval "1 'g' > 999 'mg'") '(t))
      (expect "quantity/cross-unit-equal" (%eval "1 'g' = 1000 'mg'") '(t))
      (expect "quantity/add-converts"
              (%eval "(3 'm' + 3 'cm') = 303 'cm'") '(t))
      (expect "quantity/subtract-converts"
              (%eval "(3 'm' - 3 'cm') = 297 'cm'") '(t))
      ;; exact rationals: 1 [lb_av] is 45359237/100000 g, and the
      ;; equality holds without a rounding budget
      (expect "quantity/exact-rational"
              (%eval "1 '[lb_av]' = 453.59237 'g'") '(t))
      (expect "quantity/comparable-true"
              (%eval "1 'mg'.comparable(1 'g')") '(t))
      (expect "quantity/comparable-false"
              (%eval "1 'mg'.comparable(1 'm')") '(nil))
      ;; incommensurable units answer empty, on ordering as on equality
      (expect "quantity/incommensurable-compare" (%eval "1 'kg' < 1 'm'") '())
      (expect "quantity/incommensurable-equal" (%eval "1 'kg' = 1 'm'") '())
      ;; a special unit is a reading on a function, not a factor: every
      ;; arithmetic operation touching one is empty
      (expect "quantity/special-add" (%eval "1 'B' + 1 'B'") '())
      (expect "quantity/special-scale" (%eval "20 'dB' * 2") '())
      (expect "quantity/special-comparable"
              (%eval "1 'Cel'.comparable(1 'K')") '(nil))
      ;; arbitrary units carry their own dimension, so they are not
      ;; commensurable with the dimensionless '1'
      (expect "quantity/arbitrary-not-dimensionless"
              (%eval "1 '[iU]'.comparable(1 '1')") '(nil))
      (expect "quantity/arbitrary-same-unit" (%eval "2 '[iU]' > 1 '[iU]'") '(t))
      ;; toQuantity(): a quoted unit must be a UCUM term, and a string
      ;; that is not convertible answers empty
      (expect "toQuantity/valid-unit"
              (%eval "'4 \\'mg\\''.toQuantity() = 0.004 'g'") '(t))
      (expect "toQuantity/invalid-unit"
              (%eval "'4 \\'kgg\\''.toQuantity()") '())
      ;; unit algebra: a quotient reducing to unity carries the
      ;; reduction into the value
      (expect "quantity/divide-reduces" (%eval "3 'm' / 3 'cm' = 100 '1'") '(t))
      (expect "quantity/number-over-quantity"
              (%eval "20 / 5 'kg' = 4 '1/kg'") '(t))
      ;; calendar durations: year and month convert to each other and
      ;; to nothing else, and they stay out of unit products
      (expect "quantity/calendar-year-month" (%eval "1 year = 12 months") '(t))
      (expect "quantity/calendar-year-vs-annum" (%eval "1 year = 1 'a'") '())
      (expect "quantity/calendar-in-product" (%eval "1 'kg' / 3 months") '()))
    (when stream
      (format stream "~&FHIRPath hook checks: ~D of ~D passed~%"
              (- checks (length failures)) checks))
    (when failures
      (error "FHIRPath hook checks failed:~{~%  ~A~}" (reverse failures)))
    checks))

(defun static-check-p (test)
  (and (equal (gethash "mode" test) "semantic")
       (equal (gethash "invalid" test) "semantic")))

(defun run-release (label tests-file min-pass stream verbose
                    &optional listed)
  (let ((tests (jaysimd:parse (read-octets (%system-relative tests-file))))
        (cache (make-hash-table :test 'equal))
        (pass 0) (fail 0) (errors 0) (skip 0) (static 0) (known 0)
        (failures '()))
    (loop for test across tests
          for input = (load-input (let ((file (gethash "inputfile" test)))
                                    (and (stringp file) file))
                                  cache)
          do (cond
               ((eq input :missing) (incf skip))
               ((static-check-p test) (incf static))
               (t
                 (multiple-value-bind (status detail)
                     (run-test test (if (eq input :missing) nil input))
                   (when (assoc (gethash "name" test) listed :test #'equal)
                     (when (eq status :pass)
                       (error "FHIRPath ~A suite: the listed case ~A passes"
                              label (gethash "name" test)))
                     (setf status :listed))
                   (case status
                     (:pass (incf pass))
                     (:fail (incf fail))
                     (:error (incf errors))
                     (:listed (incf known)))
                   (unless (member status '(:pass :listed))
                     (push (list status
                                 (gethash "group" test)
                                 (gethash "name" test)
                                 (gethash "expression" test)
                                 detail)
                           failures))))))
    (when stream
      (format stream "~&FHIRPath ~A suite: ~D pass, ~D fail, ~D error, ~D ~
skipped (missing inputs), ~D skipped (static type checks)~
~[~:;, ~:*~D listed~] of ~D (~,1F% of runnable)~%"
              label pass fail errors skip static known (length tests)
              (* 100.0 (/ pass (max 1 (- (length tests) skip static)))))
      (when verbose
        (loop for (status group name expression detail)
                in (reverse failures)
              do (format stream "~A ~A/~A: ~A~@[ — ~A~]~%"
                         status group name expression detail))))
    (when (and min-pass (< pass min-pass))
      (error "FHIRPath ~A suite regressed: ~D passes, floor is ~D"
             label pass min-pass))
    (list :pass pass :fail fail :errors errors :skip skip :static static
          :failures (reverse failures))))

(defparameter +r5-core-package+
  "vendor/fhir/packages/hl7.fhir.r5.core#5.0.0/")

(defparameter +r5-listed+
  '(("testPlusDate19"
     . "adds a tenth of a second to a time written to the millisecond and expects the sum; the suite of release 4 expects the time unchanged for the same expression, and the engine follows that")
    ("testPolymorphicsC"
     . "expects Observation.valueQuantity to answer; testPolymorphicsB of the same file expects the same expression to be refused, which the engine does")
    ("testPolymorphicsD"
     . "as testPolymorphicsC, for valueString")
    ("txTest01" . "the terminology service %terminologies is not built")
    ("txTest02" . "the terminology service %terminologies is not built")
    ("txTest03" . "the terminology service %terminologies is not built")))

(defun r5-model ()
  (fhirpath:build-model
   (loop for file in (directory
                      (merge-pathnames "StructureDefinition-*.json"
                                       (%system-relative +r5-core-package+)))
         collect (jaysimd:parse (read-octets file)))))

(defun run-suite (&key (stream *standard-output*) verbose
                    (min-pass 1156) (min-pass-r5 1299))
  (run-hook-checks :stream stream)
  (prog1 (run-release "R4" "vendor/fhirpath/tests-fhir-r4.json"
                      min-pass stream verbose)
    (if (and (probe-file (%system-relative +r5-core-package+))
             (probe-file (%system-relative
                          "vendor/fhirpath/r5/tests-fhir-r5.json")))
        (let ((*model* (r5-model))
              (*input-directory* "vendor/fhirpath/r5/input/"))
          (run-release "R5" "vendor/fhirpath/r5/tests-fhir-r5.json"
                       min-pass-r5 stream verbose +r5-listed+))
        (format stream "~&FHIRPath R5 suite: SKIPPED, no suite or no ~A~%"
                +r5-core-package+))))
