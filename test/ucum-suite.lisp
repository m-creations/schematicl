;;; SPDX-FileCopyrightText: © 2023 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(defpackage #:schematicl-ucum/test
  (:use #:cl)
  (:local-nicknames (#:ucum #:schematicl-ucum))
  (:export #:run-suite))

(in-package #:schematicl-ucum/test)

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
                       (get-output-stream-string (element-text element)))
                 (mapc #'finish (element-children element))
                 element))
        (finish root)))))

(defun decimal-to-rational (text)
  (let* ((exponent-at (position-if (lambda (c) (member c '(#\e #\E))) text))
         (mantissa (subseq text 0 exponent-at))
         (exponent (if exponent-at (parse-integer text :start (1+ exponent-at))
                       0))
         (point (position #\. mantissa))
         (digits (remove #\. mantissa))
         (scale (if point (- (length mantissa) point 1) 0)))
    (* (parse-integer digits) (expt 10 (- exponent scale)))))

(defun significant-digits (text)
  (let* ((exponent-at (position-if (lambda (c) (member c '(#\e #\E))) text))
         (mantissa (remove #\. (remove #\- (remove #\+ (subseq text 0
                                                              exponent-at)))))
         (start (or (position #\0 mantissa :test #'char/=) (length mantissa))))
    (max 1 (- (length mantissa) start))))

(defun decimal-exponent (value)
  (let ((magnitude (abs value)) (exponent 0))
    (loop while (>= magnitude 10) do (setf magnitude (/ magnitude 10))
                                     (incf exponent))
    (loop while (< magnitude 1) do (setf magnitude (* magnitude 10))
                                   (decf exponent))
    (1+ exponent)))

(defun round-to-significant (value digits)
  (if (zerop value)
      0
      (let ((scale (expt 10 (- digits (decimal-exponent value)))))
        (/ (round (* value scale)) scale))))

(defun outcome-matches-p (actual expected-text)
  (and (rationalp actual)
       (let ((digits (significant-digits expected-text)))
         (= (round-to-significant actual digits)
            (round-to-significant (decimal-to-rational expected-text)
                                  digits)))))

(defun run-validation-case (case-element)
  (let ((unit (element-attribute case-element "unit"))
        (expected (string= "true" (element-attribute case-element "valid"))))
    (multiple-value-bind (valid message) (ucum:validate-unit unit)
      (cond ((eq (not valid) (not expected)) (values :pass nil))
            (expected (values :fail (format nil "expected valid, got ~A"
                                            message)))
            (t (values :fail (format nil "expected invalid (~A), got valid"
                                     (element-attribute case-element
                                                        "reason"))))))))

(defun run-display-case (case-element)
  (let ((unit (element-attribute case-element "unit"))
        (expected (element-attribute case-element "display")))
    (let ((actual (ucum:display-name unit)))
      (if (string= actual expected)
          (values :pass nil)
          (values :fail (format nil "expected ~S, got ~S" expected actual))))))

(defun run-conversion-case (case-element)
  (let ((value (decimal-to-rational (element-attribute case-element "value")))
        (source (element-attribute case-element "srcUnit"))
        (destination (element-attribute case-element "dstUnit"))
        (outcome (element-attribute case-element "outcome")))
    (let ((actual (ucum:convert value source destination)))
      (if (outcome-matches-p actual outcome)
          (values :pass nil)
          (values :fail (format nil "expected ~A, got ~A (~,20G)" outcome actual
                                (coerce actual 'double-float)))))))

(defun run-algebra-case (case-element operation)
  (let* ((v1 (decimal-to-rational (element-attribute case-element "v1")))
         (v2 (decimal-to-rational (element-attribute case-element "v2")))
         (u1 (element-attribute case-element "u1"))
         (u2 (element-attribute case-element "u2"))
         (expected (element-attribute case-element "vRes"))
         (result-unit (element-attribute case-element "uRes"))
         (term (funcall (if (eq operation :multiply) #'ucum:unit-multiply
                            #'ucum:unit-divide)
                        u1 u2))
         (value (if (eq operation :multiply) (* v1 v2) (/ v1 v2)))
         ;; the suite says the result unit need not be the one it
         ;; states, only convert to it
         (actual (ucum:convert value term result-unit)))
    (if (outcome-matches-p actual expected)
        (values :pass nil)
        (values :fail (format nil "expected ~A ~S, got ~A ~S" expected
                              result-unit actual
                              (ucum:unit-term-source term))))))

(defun run-case (case-element kind)
  (handler-case (ecase kind
                  (:validation (run-validation-case case-element))
                  (:display (run-display-case case-element))
                  (:conversion (run-conversion-case case-element))
                  (:multiplication (run-algebra-case case-element :multiply))
                  (:division (run-algebra-case case-element :divide)))
    (error (condition) (values :error (princ-to-string condition)))))

(defparameter +kinds+
  '((:validation . "validation")
    (:display . "displayNameGeneration")
    (:conversion . "conversion")
    (:multiplication . "multiplication")
    (:division . "division")))

(defun run-kind (root kind element-name &key verbose (stream *standard-output*))
  (let ((pass 0) (fail 0) (errors 0) (failures '()))
    (dolist (section (child-elements root element-name))
      (dolist (case-element (child-elements section "case"))
        (multiple-value-bind (status detail) (run-case case-element kind)
          (case status
            (:pass (incf pass)) (:fail (incf fail)) (:error (incf errors)))
          (unless (eq status :pass)
            (push (list status (element-attribute case-element "id") detail)
                  failures)))))
    (when (and stream verbose)
      (loop for (status id detail) in (reverse failures)
            do (format stream "  ~A ~A/~A: ~A~%" status element-name id detail)))
    (list pass fail errors)))

(defun run-checks (&key (stream *standard-output*))
  (let ((checks 0) (failures '()))
    (labels ((expect (label actual expected)
               (incf checks)
               (unless (equal actual expected)
                 (push (format nil "~A: expected ~S, got ~S" label expected
                               actual)
                       failures)))
             (expect-close (label actual expected)
               (incf checks)
               (unless (< (abs (- (coerce actual 'double-float) expected))
                          1d-9)
                 (push (format nil "~A: expected ~S, got ~S" label expected
                               actual)
                       failures)))
             (expect-error (label thunk)
               (incf checks)
               (handler-case (progn (funcall thunk)
                                    (push (format nil "~A: expected a refusal"
                                                  label)
                                          failures))
                 (ucum:ucum-error () nil))))
      ;; every atom in the essence reduces to base units
      (let ((walked 0))
        (maphash (lambda (code atom)
                   (declare (ignore atom))
                   (handler-case (progn (ucum:canonical-form code) (incf walked))
                     (error (condition)
                       (push (format nil "registry/~A: ~A" code condition)
                             failures))))
                 schematicl-ucum::*atoms*)
        (expect "registry/every-atom-canonicalises" walked
                (hash-table-count schematicl-ucum::*atoms*)))

      ;; exactness: a conversion is a rational, never a float
      (expect "exact/mm-to-m" (ucum:convert 1 "mm" "m") 1/1000)
      (expect "exact/inch-to-m" (ucum:convert 1 "[in_i]" "m") 127/5000)

      ;; special units: temperatures are affine and stay exact
      (expect "special/celsius-to-kelvin" (ucum:convert 0 "Cel" "K") 5463/20)
      (expect "special/kelvin-to-celsius" (ucum:convert 5463/20 "K" "Cel") 0)
      (expect "special/fahrenheit-to-celsius" (ucum:convert 32 "[degF]" "Cel") 0)
      (expect "special/celsius-to-fahrenheit" (ucum:convert 100 "Cel" "[degF]")
              212)
      (expect "special/reaumur-to-celsius" (ucum:convert 80 "[degRe]" "Cel") 100)
      ;; a prefix on a special unit scales the value on the special
      ;; scale, before the function: 20 dB is 2 B is a ratio of 100
      (expect "special/decibel" (ucum:convert 20 "dB" "1") 100)
      (expect "special/bel" (ucum:convert 3 "B" "1") 1000)
      (expect "special/ph" (ucum:convert 7 "[pH]" "mol/l") 1/10000000)
      (expect-close "special/neper" (ucum:convert 1 "Np" "1") (exp 1d0))
      ;; commensurable with the scale they are defined on, and refused
      ;; as one factor among several
      (expect "special/celsius-commensurable" (ucum:commensurable-p "Cel" "K") t)
      (expect-error "special/compound-refused"
                    (lambda () (ucum:convert 1 "Cel/m" "K/m")))

      ;; arbitrary units are commensurable with themselves and nothing
      ;; else, including the unity their essence definition names
      (expect "arbitrary/self" (ucum:commensurable-p "[iU]" "[iU]") t)
      (expect "arbitrary/alias" (ucum:commensurable-p "[IU]" "[iU]") t)
      (expect "arbitrary/prefixed" (ucum:commensurable-p "m[iU]" "[iU]") t)
      (expect "arbitrary/not-unity" (ucum:commensurable-p "[iU]" "1") nil)
      (expect "arbitrary/not-each-other"
              (ucum:commensurable-p "[iU]" "[arb'U]") nil)
      (expect-error "arbitrary/conversion-refused"
                    (lambda () (ucum:convert 1 "[iU]" "1")))

      ;; the algebra CQL's product-unit refuses today
      (expect "algebra/multiply-source"
              (ucum:unit-term-source (ucum:unit-multiply "cm" "m")) "cm.m")
      (expect "algebra/multiply-canonical"
              (multiple-value-list (ucum:canonical-form
                                    (ucum:unit-multiply "cm" "m")))
              (list "m2" 1/100 '(("m" . 2))))
      (expect "algebra/divide-source"
              (ucum:unit-term-source (ucum:unit-divide "m" "s")) "m/s")
      ;; dividing by a quotient distributes, because parenthesised
      ;; groups were inlined at parse time
      (expect "algebra/divide-by-quotient"
              (ucum:unit-term-source (ucum:unit-divide "m" "kg/s")) "m/kg.s")
      (expect "algebra/self-cancels"
              (nth-value 2 (ucum:canonical-form (ucum:unit-divide "m" "m")))
              '())

      ;; the parse cache answers with the same object, errors included
      (expect "cache/same-object"
              (eq (ucum:parse-unit "mg/dL") (ucum:parse-unit "mg/dL")) t)
      (expect "cache/error-repeats" (nth-value 1 (ucum:validate-unit "nope!!"))
              (nth-value 1 (ucum:validate-unit "nope!!")))

      ;; the essence release this engine was generated from
      (expect "essence/version" (ucum:essence-version) "2.2"))
    (when stream
      (format stream "~&UCUM hand-written checks: ~D of ~D passed~%"
              (- checks (length failures)) checks))
    (when failures
      (error "UCUM hand-written checks failed:~{~%  ~A~}" (reverse failures)))
    checks))

(defun %system-relative (subpath)
  (merge-pathnames subpath (asdf:system-source-directory "schematicl-ucum")))

(defun run-suite (&key (stream *standard-output*) verbose (min-pass 573)
                       (max-fail 0) (max-error 0))
  "Run the UCUM checks and the functional test suite in vendor/ucum/."
  (run-checks :stream stream)
  (let ((root (read-xml (%system-relative
                         "vendor/ucum/UcumFunctionalTests.xml")))
        (total-pass 0) (total-fail 0) (total-errors 0))
    (loop for (kind . element-name) in +kinds+
          do (destructuring-bind (pass fail errors)
                 (run-kind root kind element-name :verbose verbose
                                                  :stream stream)
               (incf total-pass pass) (incf total-fail fail)
               (incf total-errors errors)
               (when stream
                 (format stream "~&  ~24A ~4D pass ~4D fail ~4D error~%"
                         element-name pass fail errors))))
    (let ((total (+ total-pass total-fail total-errors)))
      (when stream
        (format stream "~&UCUM functional suite (essence ~A): ~D pass, ~D ~
fail, ~D error of ~D (~,1F%)~%"
                (ucum:essence-version) total-pass total-fail total-errors total
                (* 100.0 (/ total-pass (max 1 total)))))
      (when (and min-pass (< total-pass min-pass))
        (error "UCUM suite regressed: ~D passes, floor is ~D"
               total-pass min-pass))
      ;; the pass floor alone lets a fail turn into an error unnoticed,
      ;; and an error is the worse of the two
      (when (and max-fail (> total-fail max-fail))
        (error "UCUM suite regressed: ~D failures, ceiling is ~D"
               total-fail max-fail))
      (when (and max-error (> total-errors max-error))
        (error "UCUM suite regressed: ~D errors, ceiling is ~D"
               total-errors max-error))
      (list :pass total-pass :fail total-fail :errors total-errors
            :total total))))
