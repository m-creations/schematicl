;;; SPDX-FileCopyrightText: © 2024 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:schematicl-cql)

(define-condition cql-error (error)
  ((message :initarg :message :reader cql-error-message
            :documentation "What is wrong, as a string."))
  (:documentation "An expression cannot be parsed or evaluated.")
  (:report (lambda (condition stream)
             (format stream "CQL: ~A" (cql-error-message condition)))))

(define-condition cql-unsupported (cql-error) ()
  (:documentation "The expression uses a part of CQL outside the supported subset."))

(defun cql-fail (control &rest arguments)
  (error 'cql-error :message (apply #'format nil control arguments)))

(defun unsupported (control &rest arguments)
  (error 'cql-unsupported
         :message (format nil "~A is not implemented yet"
                          (apply #'format nil control arguments))))

(defstruct (cql-null (:constructor %make-cql-null)
                     (:print-object
                      (lambda (object stream)
                        (declare (ignore object))
                        (write-string "#<cql null>" stream))))
  "The type of the CQL null.")

(defvar +null+ (%make-cql-null)
  "The CQL null.")

(declaim (inline nullp))
(defun nullp (value)
  "True when VALUE is the CQL null."
  (cql-null-p value))

(defun any-null-p (&rest values) (some #'nullp values))

(defstruct (interval (:constructor make-interval
                      (low high &optional (low-closed t) (high-closed t)
                                          point-type)))
  "A CQL interval."
  (low +null+ :read-only t)
  (high +null+ :read-only t)
  (low-closed t :read-only t)
  (high-closed t :read-only t)
  ;; the point type, when a cast made it explicit; otherwise inferred
  ;; from whichever bound is not null
  (point-type nil :read-only t))

(defstruct (cql-ratio (:constructor make-cql-ratio (numerator denominator)))
  "A CQL ratio of two quantities."
  (numerator +null+ :read-only t)
  (denominator +null+ :read-only t))

(defstruct (terminology (:constructor make-terminology (kind name id)))
  "A reference to a value set, code system, code or concept."
  (kind :valueset :read-only t)
  (name nil :read-only t)
  (id nil :read-only t))

(defstruct (cql-tuple (:constructor %make-cql-tuple (names values))
                      (:copier nil))
  "A CQL tuple."
  (names #() :type simple-vector :read-only t)
  (values #() :type simple-vector :read-only t))

(defvar *member-names*
  (make-hash-table :test 'equal #+sb-thread :synchronized #+sb-thread t))

(defun intern-member-name (name)
  "The canonical string for the tuple member NAME."
  (or (gethash name *member-names*)
      (setf (gethash name *member-names*) name)))

(defun make-tuple (names values)
  "A tuple of NAMES and VALUES."
  (%make-cql-tuple (map 'simple-vector #'intern-member-name names)
                   (coerce values 'simple-vector)))

(declaim (inline tuplep))
(defun tuplep (value)
  "True when VALUE is a tuple."
  (or (cql-tuple-p value) (hash-table-p value)))

(defun tuple-width (tuple)
  "The number of members of TUPLE."
  (if (cql-tuple-p tuple)
      (length (cql-tuple-names tuple))
      (hash-table-count tuple)))

(defun %member-index (names name)
  (declare (simple-vector names))
  (loop for index of-type fixnum from 0 below (length names)
        when (eq (svref names index) name) do (return index)
        finally
           (return (loop for index of-type fixnum from 0 below (length names)
                         when (string= (the string (svref names index))
                                       (the string name))
                           do (return index)))))

(defun tuple-member (tuple name)
  "The member NAME of TUPLE; second value true when present."
  (if (cql-tuple-p tuple)
      (let ((index (%member-index (cql-tuple-names tuple) name)))
        (if index
            (values (svref (cql-tuple-values tuple) index) t)
            (values +null+ nil)))
      (multiple-value-bind (value presentp) (gethash name tuple)
        (if presentp (values value t) (values +null+ nil)))))

(defun map-tuple (function tuple)
  "Call FUNCTION with the name and value of each member of TUPLE."
  (if (cql-tuple-p tuple)
      (let ((names (cql-tuple-names tuple))
            (values (cql-tuple-values tuple)))
        (dotimes (index (length names))
          (funcall function (svref names index) (svref values index))))
      (maphash function tuple)))

(defun tuple-pairs (tuple)
  "The members of TUPLE as an association list."
  (let ((pairs '()))
    (map-tuple (lambda (name value) (push (cons name value) pairs)) tuple)
    (nreverse pairs)))

(defun type-key (value)
  (cond ((nullp value) nil)
        ((eq value t) :boolean)
        ((null value) :boolean)
        ((integerp value) :integer)
        ((fhirpath:fp-decimal-p value) :decimal)
        ((stringp value) :string)
        ((fhirpath:quantity-p value) :quantity)
        ((fhirpath:temporal-p value) (fhirpath:temporal-kind value))
        ((interval-p value) :interval)
        ((cql-ratio-p value) :ratio)
        ((terminology-p value) (terminology-kind value))
        ((tuplep value) :tuple)
        ((vectorp value) :list)
        (t :unknown)))

(defparameter +type-names+
  '((:boolean . "Boolean") (:integer . "Integer") (:decimal . "Decimal")
    (:string . "String") (:quantity . "Quantity") (:date . "Date")
    (:datetime . "DateTime") (:time . "Time") (:interval . "Interval")
    (:list . "List") (:tuple . "Tuple") (:ratio . "Ratio")
    (:valueset . "ValueSet") (:codesystem . "CodeSystem")))

(defun type-name (value)
  (or (cdr (assoc (type-key value) +type-names+)) "Any"))

(defun named-type-key (name)
  (let* ((dot (position #\. name :from-end t))
         (simple (if dot (subseq name (1+ dot)) name)))
    (cond ((string-equal simple "Boolean") :boolean)
          ((string-equal simple "Integer") :integer)
          ((string-equal simple "Long") :long)
          ((string-equal simple "Decimal") :decimal)
          ((string-equal simple "String") :string)
          ((string-equal simple "Quantity") :quantity)
          ((string-equal simple "Date") :date)
          ((string-equal simple "DateTime") :datetime)
          ((string-equal simple "Time") :time)
          ((string-equal simple "Any") :any)
          (t nil))))

;; Two type tests, called four times per numeric comparison: the call
;; costs more than the body.
(declaim (inline numericp))
(defun numericp (value)
  (or (integerp value) (fhirpath:fp-decimal-p value)))

(defun rational-of (value)
  (cond ((integerp value) value)
        ((fhirpath:fp-decimal-p value) (fhirpath:fp-decimal-value value))
        ((fhirpath:quantity-p value) (fhirpath:quantity-value value))
        (t (cql-fail "~A is not a number" (cql-to-string value)))))

(defconstant +decimal-scale+ 8)

(defun make-decimal (rational &optional precision)
  (fhirpath:make-fp-decimal rational precision))

(defun decimal-precision (value)
  (fhirpath::fp-decimal-precision value))

(deftype fields () '(simple-vector 7))

(declaim (ftype (function (t &key (:adjust t)) fields) temporal-fields)
         (ftype (function (fields) (integer -1 6)) fields-precision)
         (ftype (function (fields t t &optional t) fields) fill-fields))

(defparameter +precision-index+
  '((:year . 0) (:month . 1) (:day . 2) (:hour . 3) (:minute . 4)
    (:second . 5) (:millisecond . 6) (:week . 2)))

(defun precision-index (precision)
  (or (cdr (assoc precision +precision-index+))
      (cql-fail "unknown date/time precision ~A" precision)))

(defun temporal-fields (temporal &key (adjust t))
  (let* ((kind (fhirpath:temporal-kind temporal))
         (components (if adjust
                         (fhirpath::%offset-adjusted temporal)
                         (fhirpath::temporal-components temporal)))
         (second-precision (fhirpath::temporal-second-precision temporal))
         (fields (make-array 7 :initial-element nil)))
    (loop for value in components
          for index from (if (eq kind :time) 3 0)
          do (if (= index 5)
                 (multiple-value-bind (whole fraction) (truncate value)
                   (setf (aref fields 5) whole)
                   (when second-precision
                     (setf (aref fields 6) (round (* fraction 1000)))))
                 (setf (aref fields index) value)))
    fields))

(defun fields-precision (fields)
  (loop for index from 6 downto 0
        when (aref fields index) do (return index)
          finally (return -1)))

(defun make-temporal-from-fields (kind fields)
  (let ((components '())
        (second-precision nil)
        (start (if (eq kind :time) 3 0)))
    (loop for index from start to 6
          for value = (aref fields index)
          while value
          do (cond ((= index 5) (push value components))
                   ((= index 6)
                    (setf second-precision 3)
                    (setf (first components)
                          (+ (first components) (/ value 1000))))
                   (t (push value components))))
    (fhirpath::normalize-temporal kind (nreverse components) nil
                                  second-precision)))

(defparameter +field-minima+ #(nil 1 1 0 0 0 0))

(defun fill-fields (fields limit which &optional (start 0))
  (let ((copy (copy-seq fields)))
    (loop for index from start to limit
          unless (aref copy index)
            do (setf (aref copy index)
                     (if (eq which :low)
                         (aref +field-minima+ index)
                         (case index
                           (1 12)
                           (2 (fhirpath::month-days (or (aref copy 0) 2000)
                                                    (or (aref copy 1) 1)))
                           (3 23) (4 59) (5 59) (6 999)
                           (t 0)))))
    copy))

(defun check-temporal-fields (kind components)
  (let ((limits (if (eq kind :time)
                    '((0 . 23) (0 . 59) (0 . 59) (0 . 999))
                    '((1 . 9999) (1 . 12) (1 . 31) (0 . 23) (0 . 59)
                      (0 . 59) (0 . 999)))))
    (loop for component in components
          for limit in limits
          unless (<= (car limit) component (cdr limit))
            do (cql-fail "~D is out of range for a ~A component"
                         component (if (eq kind :time) "Time" "Date")))))

(defun parse-temporal-literal (text)
  (check-temporal (handler-case (fhirpath::parse-temporal text)
                    (fhirpath:fp-error (condition)
                      (cql-fail "~A is not a date/time literal (~A)"
                                text (fhirpath::fp-error-message condition))))))

(defun check-temporal (temporal)
  (check-temporal-fields
   (fhirpath:temporal-kind temporal)
   (let ((fields (temporal-fields temporal :adjust nil)))
     (loop for index from (if (eq (fhirpath:temporal-kind temporal) :time) 3 0)
             to 6
           while (aref fields index)
           collect (aref fields index))))
  temporal)

(defconstant +integer-minimum+ -2147483648)
(defconstant +integer-maximum+ 2147483647)
(defconstant +long-minimum+ -9223372036854775808)
(defconstant +long-maximum+ 9223372036854775807)

(defun decimal-extent (which)
  (make-decimal (* (if (eq which :low) -1 1)
                   (/ (1- (expt 10 28)) (expt 10 +decimal-scale+)))
                +decimal-scale+))

(defun type-extent (key which)
  (flet ((temporal (text) (fhirpath::parse-temporal text)))
    (case key
      (:integer (if (eq which :low) +integer-minimum+ +integer-maximum+))
      (:long (if (eq which :low) +long-minimum+ +long-maximum+))
      (:decimal (decimal-extent which))
      (:quantity (fhirpath:make-quantity
                  (fhirpath:fp-decimal-value (decimal-extent which)) "1"
                  +decimal-scale+))
      (:date (temporal (if (eq which :low) "0001-01-01" "9999-12-31")))
      (:datetime (temporal (if (eq which :low)
                               "0001-01-01T00:00:00.000"
                               "9999-12-31T23:59:59.999")))
      (:time (temporal (if (eq which :low) "T00:00:00.000"
                           "T23:59:59.999")))
      (t (cql-fail "~A has no ~A" key (if (eq which :low)
                                          "minimum" "maximum"))))))

(defun temporal-step-unit (temporal)
  (let ((index (fields-precision (temporal-fields temporal :adjust nil))))
    (ecase index
      (0 "year") (1 "month") (2 "day") (3 "hour") (4 "minute")
      (5 "second") (6 "millisecond"))))

(defun check-step-range (result)
  (unless (<= (fhirpath:fp-decimal-value (decimal-extent :low))
              result
              (fhirpath:fp-decimal-value (decimal-extent :high)))
    (cql-fail "successor/predecessor out of range"))
  result)

(defun step-value (value direction)
  (let ((key (type-key value)))
    (ecase key
      ;; an Integer is stepped against the Long extents, since the two
      ;; are not told apart once a literal has been read
      ((:integer :long)
       (let ((result (+ value direction)))
         (unless (<= +long-minimum+ result +long-maximum+)
           (cql-fail "successor/predecessor out of range"))
         result))
      (:decimal
       (make-decimal (check-step-range
                      (+ (fhirpath:fp-decimal-value value)
                         (/ direction (expt 10 +decimal-scale+))))
                     +decimal-scale+))
      (:quantity
       (fhirpath:make-quantity
        (check-step-range
         (+ (fhirpath:quantity-value value)
            (/ direction (expt 10 +decimal-scale+))))
        (fhirpath:quantity-unit value) +decimal-scale+))
      ((:date :datetime :time)
       (let* ((unit (temporal-step-unit value))
              (result (fhirpath::temporal-add
                       value (fhirpath:make-quantity 1 unit) direction)))
         (when (and (member (fhirpath:temporal-kind result) '(:date :datetime))
                    (not (<= 1 (first (fhirpath::temporal-components result))
                             9999)))
           (cql-fail "successor/predecessor out of range"))
         ;; Time wraps around midnight in NORMALIZE-TEMPORAL; CQL calls
         ;; stepping past either end of the day an error instead.
         (when (and (eq (fhirpath:temporal-kind result) :time)
                    (let ((before (temporal-fields value :adjust nil))
                          (after (temporal-fields result :adjust nil)))
                      (if (plusp direction)
                          (and (eql (aref before 3) 23) (eql (aref after 3) 0))
                          (and (eql (aref before 3) 0) (eql (aref after 3) 23)))))
           (cql-fail "successor/predecessor out of range"))
         result)))))

(defun quantity-values (left right)
  (fhirpath::quantity-compare-values left right))

(declaim (inline field-at))
(defun field-at (index components start second-precision)
  (cond ((< index start) nil)
        ((= index 6)
         (let ((seconds (nth (- 5 start) components)))
           (when (and seconds second-precision)
             (round (* 1000 (nth-value 1 (truncate seconds)))))))
        (t (let ((value (nth (- index start) components)))
             (if (and value (= index 5)) (truncate value) value)))))

(defun compare-temporal (left right &optional precision)
  (let* ((left-start (if (eq (fhirpath:temporal-kind left) :time) 3 0))
         (right-start (if (eq (fhirpath:temporal-kind right) :time) 3 0))
         (left-components (fhirpath::%offset-adjusted left))
         (right-components (fhirpath::%offset-adjusted right))
         (left-fraction (fhirpath::temporal-second-precision left))
         (right-fraction (fhirpath::temporal-second-precision right))
         (start (if (and (= left-start 3) (= right-start 3)) 3 0))
         (limit (if precision (precision-index precision) 6)))
    (loop for index from start to limit
          for l = (field-at index left-components left-start left-fraction)
          for r = (field-at index right-components right-start right-fraction)
          do (cond ((and (null l) (null r))
                    (return (if precision :uncertain 0)))
                   ((or (null l) (null r)) (return :uncertain))
                   ((< l r) (return -1))
                   ((> l r) (return 1)))
          finally (return 0))))

(defun cql-compare (left right &optional precision)
  "-1, 0 or 1 for LEFT against RIGHT, or the null when undecided."
  (cond ((or (nullp left) (nullp right)) +null+)
        ((and (numericp left) (numericp right))
         (let ((l (rational-of left)) (r (rational-of right)))
           (cond ((< l r) -1) ((> l r) 1) (t 0))))
        ((and (fhirpath:quantity-p left) (fhirpath:quantity-p right))
         (multiple-value-bind (l r) (quantity-values left right)
           (cond ((null l) +null+)
                 ((< l r) -1) ((> l r) 1) (t 0))))
        ((and (stringp left) (stringp right))
         (cond ((string< left right) -1) ((string> left right) 1) (t 0)))
        ((and (fhirpath:temporal-p left) (fhirpath:temporal-p right))
         (let ((result (compare-temporal left right precision)))
           (if (eq result :uncertain) +null+ result)))
        ((and (member left '(t nil)) (member right '(t nil)))
         (cond ((eq left right) 0) ((null left) -1) (t 1)))
        (t (cql-fail "cannot compare ~A with ~A"
                     (type-name left) (type-name right)))))

(defun cql-equal (left right)
  "CQL equality: T, NIL or the null."
  (cond ((or (nullp left) (nullp right)) +null+)
        ((and (numericp left) (numericp right))
         (= (rational-of left) (rational-of right)))
        ((and (fhirpath:quantity-p left) (fhirpath:quantity-p right))
         (multiple-value-bind (l r) (quantity-values left right)
           ;; incommensurable units (a calendar month against the UCUM
           ;; mean month) leave equality undecided, not false
           (if l (= l r) +null+)))
        ((and (stringp left) (stringp right)) (string= left right))
        ((and (member left '(t nil)) (member right '(t nil)))
         (eq left right))
        ((and (fhirpath:temporal-p left) (fhirpath:temporal-p right))
         (let ((result (compare-temporal left right)))
           (cond ((eq result :uncertain) +null+)
                 (t (eql result 0)))))
        ((and (interval-p left) (interval-p right))
         (three-valued-and
          (cql-equal (interval-start left) (interval-start right))
          (cql-equal (interval-end left) (interval-end right))))
        ((and (cql-ratio-p left) (cql-ratio-p right))
         (three-valued-and
          (cql-equal (cql-ratio-numerator left) (cql-ratio-numerator right))
          (cql-equal (cql-ratio-denominator left)
                     (cql-ratio-denominator right))))
        ((and (vectorp left) (not (stringp left)) (vectorp right)
              (not (stringp right)))
         (if (/= (length left) (length right))
             nil
             (combine-element-equality
              (loop for l across left for r across right
                    collect (element-equal l r)))))
        ((and (tuplep left) (tuplep right))
         (if (/= (tuple-width left) (tuple-width right))
             nil
             ;; element order is what decides the answer, and a tuple
             ;; keeps its elements in the order they were written
             (let ((results '()))
               (map-tuple (lambda (name value)
                            (multiple-value-bind (other presentp)
                                (tuple-member right name)
                              (push (if presentp
                                        (element-equal value other)
                                        nil)
                                    results)))
                          left)
               (combine-element-equality (nreverse results)))))
        (t nil)))

(defun element-equal (left right)
  (cond ((and (nullp left) (nullp right)) t)
        ((or (nullp left) (nullp right)) +null+)
        (t (cql-equal left right))))

(defun combine-element-equality (results)
  (loop for result in results
        do (cond ((nullp result) (return +null+))
                 ((not (eq result t)) (return nil)))
        finally (return t)))

(declaim (inline cql-whitespace-p))
(defun cql-whitespace-p (character)
  (or (char= character #\Space) (char= character #\Tab)
      (char= character #\Newline) (char= character #\Return)
      (char= character #\Page)))

(defun normalize-whitespace (string)
  (if (loop for character across string never (cql-whitespace-p character))
      string
      (let ((out (make-string-output-stream))
            (pending nil) (started nil))
        (loop for character across string
              do (if (cql-whitespace-p character)
                     (when started (setf pending t))
                     (progn (when pending (write-char #\Space out))
                            (setf pending nil started t)
                            (write-char character out))))
        (get-output-stream-string out))))

(defun cql-equivalent (left right)
  "CQL equivalence: T or NIL."
  (cond ((and (nullp left) (nullp right)) t)
        ((or (nullp left) (nullp right)) nil)
        ((and (stringp left) (stringp right))
         (string-equal (normalize-whitespace left)
                       (normalize-whitespace right)))
        ((and (fhirpath:temporal-p left) (fhirpath:temporal-p right))
         (eql (compare-temporal left right) 0))
        ((and (interval-p left) (interval-p right))
         (and (cql-equivalent (interval-start left) (interval-start right))
              (cql-equivalent (interval-end left) (interval-end right))))
        ((and (cql-ratio-p left) (cql-ratio-p right))
         (and (cql-equivalent (cql-ratio-numerator left)
                              (cql-ratio-numerator right))
              (cql-equivalent (cql-ratio-denominator left)
                              (cql-ratio-denominator right))))
        ((and (vectorp left) (not (stringp left))
              (vectorp right) (not (stringp right)))
         (and (= (length left) (length right))
              (every #'cql-equivalent left right)))
        ((and (tuplep left) (tuplep right))
         ;; two tuples of different shape are not comparable at all,
         ;; which CQL reports rather than answering false
         (unless (= (tuple-width left) (tuple-width right))
           (cql-fail "the tuples have different elements"))
         (block compare
           (map-tuple (lambda (name value)
                        (multiple-value-bind (other presentp)
                            (tuple-member right name)
                          (unless (and presentp (cql-equivalent value other))
                            (return-from compare nil))))
                      left)
           t))
        ((and (fhirpath:quantity-p left) (fhirpath:quantity-p right))
         (multiple-value-bind (equivalent decidedp)
             (calendar-equivalent left right)
           (if decidedp
               equivalent
               (multiple-value-bind (l r) (quantity-values left right)
                 (and l (= l r) t)))))
        (t (let ((result (cql-equal left right)))
             (and (not (nullp result)) result)))))

(defparameter +calendar-keys+
  '(("year" . :year) ("years" . :year) ("a" . :year)
    ("month" . :month) ("months" . :month) ("mo" . :month)
    ("week" . :week) ("weeks" . :week) ("wk" . :week)
    ("day" . :day) ("days" . :day) ("d" . :day)
    ("hour" . :hour) ("hours" . :hour) ("h" . :hour)
    ("minute" . :minute) ("minutes" . :minute) ("min" . :minute)
    ("second" . :second) ("seconds" . :second) ("s" . :second)
    ("millisecond" . :millisecond) ("milliseconds" . :millisecond)
    ("ms" . :millisecond)))

(defparameter +calendar-pairs+
  '((:year :month 12) (:year :week 52) (:year :day 365)
    (:month :week 4) (:month :day 30)
    (:week :day 7) (:day :hour 24) (:hour :minute 60)
    (:minute :second 60) (:second :millisecond 1000)))

(defun calendar-key (unit)
  (cdr (assoc unit +calendar-keys+ :test #'string=)))

(defun calendar-pair-factor (from to)
  (if (eq from to)
      1
      (third (find-if (lambda (entry)
                        (and (eq (first entry) from) (eq (second entry) to)))
                      +calendar-pairs+))))

(defun calendar-equivalent (left right)
  (let ((left-key (calendar-key (fhirpath:quantity-unit left)))
        (right-key (calendar-key (fhirpath:quantity-unit right)))
        (left-value (fhirpath:quantity-value left))
        (right-value (fhirpath:quantity-value right)))
    (if (not (and left-key right-key))
        (values nil nil)
        (let ((down (calendar-pair-factor left-key right-key))
              (up (calendar-pair-factor right-key left-key)))
          (cond (down (values (= (* left-value down) right-value) t))
                (up (values (= left-value (* right-value up)) t))
                (t (values nil nil)))))))

(defvar *tuple-width* nil)

(defun write-equivalence-key (value out)
  (cond ((nullp value) (write-char #\z out) t)
        ((eq value t) (write-char #\T out) t)
        ((eq value nil) (write-char #\F out) t)
        ((numericp value)
         (write-char #\n out) (princ (rational-of value) out)
         (write-char #\; out) t)
        ((stringp value)
         (write-char #\s out)
         ;; the normaliser CQL-EQUIVALENT itself uses, then the case
         ;; fold STRING-EQUAL applies on top of it
         (loop for character across (normalize-whitespace value)
               do (write-char (char-downcase (char-upcase character)) out))
         (write-char #\; out) t)
        ((fhirpath:temporal-p value) (write-temporal-key value out))
        ((fhirpath:quantity-p value) (write-quantity-key value out))
        ((tuplep value) (write-tuple-key value out))
        ((vectorp value) (write-list-key value out))
        (t nil)))

(defun write-temporal-key (temporal out)
  (let* ((timep (eq (fhirpath:temporal-kind temporal) :time))
         (fields (temporal-fields temporal)))
    (write-char (if timep #\t #\d) out)
    ;; a Time is compared to another Time from the hour on, and to
    ;; anything else from the year, where it has no field at all
    (loop for index from (if timep 3 0) to 6
          for field = (aref fields index)
          while field
          do (princ field out) (write-char #\. out))
    (write-char #\; out)
    t))

(defun write-quantity-key (quantity out)
  (unless (calendar-key (fhirpath:quantity-unit quantity))
    (multiple-value-bind (value unit) (fhirpath::quantity-in-base quantity)
      (write-char #\q out)
      (princ (or value (fhirpath:quantity-value quantity)) out)
      (write-char #\Space out)
      (write-string (or unit
                        (fhirpath::normalize-unit
                         (fhirpath:quantity-unit quantity)))
                    out)
      (write-char #\; out)
      t)))

(defun write-tuple-key (tuple out)
  (let ((width (tuple-width tuple)))
    (cond ((null *tuple-width*) (setf *tuple-width* width))
          ((eql *tuple-width* width))
          (t (setf *tuple-width* :mixed)
             (return-from write-tuple-key nil)))
    (write-char #\u out)
    (princ width out)
    (write-char #\{ out)
    ;; by member name, since two tuples written in different element
    ;; orders are the same tuple
    (dolist (pair (sort (tuple-pairs tuple) #'string< :key #'car))
      (write-string (car pair) out)
      (write-char #\: out)
      (unless (write-equivalence-key (cdr pair) out)
        (return-from write-tuple-key nil)))
    (write-char #\} out)
    t))

(defun write-list-key (vector out)
  (write-char #\l out)
  (princ (length vector) out)
  (write-char #\[ out)
  (loop for item across vector
        do (unless (write-equivalence-key item out)
             (return-from write-list-key nil)))
  (write-char #\] out)
  t)

(defconstant +distinct-scan-limit+ 8)

(defstruct (distinct-filter (:constructor make-distinct-filter ()))
  (table nil)
  (stream nil)
  (kept '())                            ; all of them, most recent first
  (unkeyed '())                         ; those without a key, likewise
  (count 0)                             ; how many are kept
  (width nil))                          ; *TUPLE-WIDTH* between calls

(defun distinct-key (filter value)
  (let* ((*tuple-width* (distinct-filter-width filter))
         (out (distinct-filter-stream filter))
         (key (and (write-equivalence-key value out)
                   (get-output-stream-string out))))
    (setf (distinct-filter-width filter) *tuple-width*)
    ;; a refused key leaves a partial one on the stream
    (unless key (get-output-stream-string out))
    key))

(defun distinct-start-keying (filter)
  (setf (distinct-filter-table filter) (make-hash-table :test #'equal)
        (distinct-filter-stream filter) (make-string-output-stream))
  (dolist (value (reverse (distinct-filter-kept filter)))
    (let ((key (distinct-key filter value)))
      (if key
          (push value (gethash key (distinct-filter-table filter)))
          (push value (distinct-filter-unkeyed filter))))))

(defun distinct-new-p (filter value)
  ;; a macrolet rather than a local function: the scan is the hot path
  ;; for short distincts and SOME would cons a closure per element
  (macrolet ((equivalent-p (values)
               `(loop for kept in ,values
                        thereis (cql-equivalent kept value))))
    (if (null (distinct-filter-table filter))
        (unless (equivalent-p (distinct-filter-kept filter))
          (push value (distinct-filter-kept filter))
          (when (> (incf (distinct-filter-count filter))
                   +distinct-scan-limit+)
            (distinct-start-keying filter))
          t)
        (let ((key (distinct-key filter value)))
          (cond ((null key)
                 (unless (equivalent-p (distinct-filter-kept filter))
                   (push value (distinct-filter-unkeyed filter))
                   (push value (distinct-filter-kept filter))
                   t))
                ;; the key is a coarsening, so a hit needs confirming
                ((equivalent-p (gethash key (distinct-filter-table filter)))
                 nil)
                ;; a keyed value can be equivalent to an unkeyable one
                ;; (a kilosecond to a thousand seconds), so the
                ;; unkeyable ones are scanned as well - one NIL test
                ;; while that list is empty, which is the usual case
                ((equivalent-p (distinct-filter-unkeyed filter)) nil)
                (t (push value (gethash key (distinct-filter-table filter)))
                   (push value (distinct-filter-kept filter))
                   t))))))

(defun three-valued-and (left right)
  (cond ((or (eq left nil) (eq right nil)) nil)
        ((or (nullp left) (nullp right)) +null+)
        (t t)))

(defun three-valued-or (left right)
  (cond ((eq left t) t)
        ((eq right t) t)
        ((or (nullp left) (nullp right)) +null+)
        (t nil)))

(defun three-valued-not (value)
  (cond ((nullp value) +null+)
        (value nil)
        (t t)))

(defun boolean-of (value)
  (cond ((nullp value) +null+)
        ((member value '(t nil)) value)
        (t (cql-fail "expected a Boolean, got ~A" (type-name value)))))

(defun interval-type-key (interval)
  (or (interval-point-type interval)
      (type-key (interval-low interval))
      (type-key (interval-high interval))))

(defun interval-start (interval)
  (let ((low (interval-low interval)))
    (cond ((not (nullp low))
           (if (interval-low-closed interval) low (step-value low 1)))
          ((interval-type-key interval)
           (type-extent (interval-type-key interval) :low))
          (t +null+))))

(defun interval-end (interval)
  (let ((high (interval-high interval)))
    (cond ((not (nullp high))
           (if (interval-high-closed interval) high (step-value high -1)))
          ((interval-type-key interval)
           (type-extent (interval-type-key interval) :high))
          (t +null+))))

(defun cql-to-string (value)
  "VALUE as CQL writes it."
  (cond ((nullp value) "null")
        ((eq value t) "true")
        ((eq value nil) "false")
        ((integerp value) (princ-to-string value))
        ((fhirpath:fp-decimal-p value)
         (fhirpath::decimal-string (fhirpath:fp-decimal-value value)
                                   (decimal-precision value)))
        ((stringp value) value)
        ((fhirpath:quantity-p value)
         (format nil "~A '~A'"
                 (fhirpath::decimal-string
                  (fhirpath:quantity-value value)
                  (fhirpath::quantity-precision value))
                 (fhirpath:quantity-unit value)))
        ((fhirpath:temporal-p value)
         ;; the @-literal's leading T is grammar, not part of the value
         (let ((text (fhirpath:temporal-text value)))
           (if (eq (fhirpath:temporal-kind value) :time) (subseq text 1) text)))
        ((interval-p value)
         (format nil "Interval~A~A, ~A~A"
                 (if (interval-low-closed value) "[" "(")
                 (cql-to-string (interval-low value))
                 (cql-to-string (interval-high value))
                 (if (interval-high-closed value) "]" ")")))
        ((cql-ratio-p value)
         (format nil "~A : ~A"
                 (cql-to-string (cql-ratio-numerator value))
                 (cql-to-string (cql-ratio-denominator value))))
        ((terminology-p value)
         (format nil "~A '~A'"
                 (if (eq (terminology-kind value) :valueset)
                     "ValueSet" "CodeSystem")
                 (terminology-id value)))
        ((tuplep value)
         (let ((pairs '()))
           (map-tuple (lambda (name item)
                        (push (format nil "~A: ~A" name (cql-to-string item))
                              pairs))
                      value)
           (format nil "Tuple { ~{~A~^, ~} }" (sort pairs #'string<))))
        ((vectorp value)
         (format nil "{~{~A~^, ~}}"
                 (map 'list #'cql-to-string value)))
        (t (princ-to-string value))))
