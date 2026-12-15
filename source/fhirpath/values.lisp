;;; SPDX-FileCopyrightText: © 2024 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:schematicl-fhirpath)

(define-condition fp-error (error)
  ((message :initarg :message :reader fp-error-message))
  (:documentation "An expression cannot be parsed or evaluated.")
  (:report (lambda (condition stream)
             (format stream "FHIRPath: ~A" (fp-error-message condition)))))

(defun fp-fail (control &rest arguments)
  (error 'fp-error :message (apply #'format nil control arguments)))

(defstruct (null-item (:constructor make-null-item (&optional shadow))
                      (:print-object
                       (lambda (object stream)
                         (declare (ignore object))
                         (format stream "#<null primitive>"))))
  ;; the _name shadow object this primitive's content lives in, or NIL
  (shadow nil :read-only t))

(defstruct (fp-decimal (:constructor make-fp-decimal
                        (value &optional precision minus-zero)))
  "A FHIRPath decimal: an exact rational and its written precision."
  (value 0 :type rational :read-only t)
  (precision nil :read-only t)
  ;; a zero that renders as "-0.0": rationals carry no signed zero, but
  ;; a boundary of a negative value keeps its sign (see DECIMAL-BOUNDARY)
  (minus-zero nil :read-only t))

(defmethod print-object ((object fp-decimal) stream)
  (format stream "#<decimal ~A>"
          (decimal-string (fp-decimal-value object)
                          (fp-decimal-precision object)
                          (fp-decimal-minus-zero object))))

(defun decimal-string (rational &optional precision minus-zero)
  (let ((sign (if (or (minusp rational)
                      (and minus-zero (zerop rational)))
                  "-"
                  "")))
    (if (eql precision 0)
        (format nil "~A~D" sign (abs (truncate rational)))
        (multiple-value-bind (quotient remainder) (truncate (abs rational))
          (let ((digits '()))
            (loop repeat (or precision 28)
                  while (or (/= remainder 0)
                            (and precision (< (length digits) precision)))
                  do (setf remainder (* remainder 10))
                     (multiple-value-bind (digit rest) (truncate remainder)
                       (push digit digits)
                       (setf remainder rest)))
            (when (null digits) (push 0 digits))
            (format nil "~A~D.~{~D~}" sign quotient (nreverse digits)))))))

(defstruct (temporal (:constructor %make-temporal
                      (kind text components offset
                       &optional second-precision)))
  "A FHIRPath date, dateTime or time with the precision it was written in."
  (kind nil :type keyword :read-only t)   ; :date :datetime :time
  (text "" :type string :read-only t)
  (components '() :type list :read-only t)
  (offset nil :read-only t)
  (second-precision nil :read-only t))

(defun parse-temporal (text)
  (let ((timep (and (plusp (length text)) (char= (char text 0) #\T))))
    (multiple-value-bind (body offset)
        (%split-offset (if timep (subseq text 1) text))
      (when (and timep offset)
        (fp-fail "a Time literal cannot have a timezone offset"))
      (let* ((t-position (position #\T body))
             (date-part (if timep nil (subseq body 0 (or t-position
                                                         (length body)))))
             (time-part (cond (timep body)
                              ((and t-position
                                    (< (1+ t-position) (length body)))
                               (subseq body (1+ t-position)))
                              (t nil)))
             (datetimep (or timep t-position))
             (components '())
             (second-precision nil))
        (flet ((push-int (string)
                 (push (parse-integer string) components)))
          (when date-part
            (mapc #'push-int (split-on #\- date-part)))
          (when time-part
            (loop for field in (split-on #\: time-part)
                  for position from 0
                  do (if (= position 2)
                         (multiple-value-bind (value precision)
                             (parse-decimal-rational field)
                           (push value components)
                           (setf second-precision
                                 (and (plusp precision) precision)))
                         (push-int field)))))
        (%make-temporal (cond (timep :time)
                              (datetimep :datetime)
                              (t :date))
                        text (nreverse components) offset
                        second-precision)))))

(defun %split-offset (text)
  (let ((length (length text)))
    (cond ((and (plusp length) (char= (char text (1- length)) #\Z))
           (values (subseq text 0 (1- length)) 0))
          ((and (> length 6)
                (member (char text (- length 6)) '(#\+ #\-))
                (char= (char text (- length 3)) #\:))
           (let ((sign (if (char= (char text (- length 6)) #\-) -1 1))
                 (hours (parse-integer text :start (- length 5)
                                            :end (- length 3)))
                 (minutes (parse-integer text :start (- length 2))))
             (values (subseq text 0 (- length 6))
                     (* sign (+ (* 60 hours) minutes)))))
          (t (values text nil)))))

(defun split-on (character string)
  (loop for start = 0 then (1+ end)
        for end = (position character string :start start)
        collect (subseq string start (or end (length string)))
        while end))

(defun parse-decimal-rational (string)
  (if (and (plusp (length string)) (char= (char string 0) #\-))
      (multiple-value-bind (value digits)
          (parse-decimal-rational (subseq string 1))
        (values (- value) digits))
      (let ((dot (position #\. string)))
        (if dot
            (let* ((integer-part (if (zerop dot)
                                     0
                                     (parse-integer string :end dot)))
                   (fraction (subseq string (1+ dot)))
                   (scale (expt 10 (length fraction))))
              (values (+ integer-part (/ (parse-integer fraction) scale))
                      (length fraction)))
            (values (parse-integer string) 0)))))

(defun temporal-compare (left right)
  (when (and (member (temporal-kind left) '(:datetime :time))
             (member (temporal-kind right) '(:datetime :time))
             (or (and (temporal-offset left) (not (temporal-offset right)))
                 (and (temporal-offset right) (not (temporal-offset left)))))
    (return-from temporal-compare :empty))
  (let ((left-components (%offset-adjusted left))
        (right-components (%offset-adjusted right)))
    (loop for l = (pop left-components) for r = (pop right-components)
          do (cond ((and (null l) (null r)) (return 0))
                   ((or (null l) (null r)) (return :empty))
                   ((< l r) (return -1))
                   ((> l r) (return 1))))))

(defun %offset-adjusted (temporal)
  (let ((components (temporal-components temporal))
        (offset (temporal-offset temporal))
        (minute-index (ecase (temporal-kind temporal)
                        (:time 1)
                        (:datetime 4)
                        (:date nil))))
    (if (and offset minute-index (> (length components) minute-index))
        (let ((components (copy-list components)))
          (decf (nth minute-index components) offset)
          (let ((hour-index (1- minute-index)))
            (multiple-value-bind (carry minutes)
                (floor (nth minute-index components) 60)
              (setf (nth minute-index components) minutes)
              (incf (nth hour-index components) carry))
            (when (eq (temporal-kind temporal) :datetime)
              (multiple-value-bind (carry hours)
                  (floor (nth hour-index components) 24)
                (setf (nth hour-index components) hours)
                (incf (nth 2 components) carry))))
          components)
        components)))

(defstruct (quantity (:constructor make-quantity
                      (value unit &optional precision)))
  "A FHIRPath quantity: a value and a unit."
  (value 0 :read-only t)               ; integer or rational
  (unit "" :type string :read-only t)
  (precision nil :read-only t))

(defparameter +calendar-units+
  '(("year" . "year") ("years" . "year") ("month" . "month")
    ("months" . "month") ("week" . "week") ("weeks" . "week")
    ("day" . "day") ("days" . "day") ("hour" . "hour") ("hours" . "hour")
    ("minute" . "minute") ("minutes" . "minute") ("second" . "second")
    ("seconds" . "second") ("millisecond" . "millisecond")
    ("milliseconds" . "millisecond")
    ;; UCUM codes for DEFINITE durations; 'a' (mean Julian year) and
    ;; 'mo' (mean month) are deliberately NOT equivalent to the
    ;; calendar keywords
    ("wk" . "week") ("d" . "day")
    ("h" . "hour") ("min" . "minute") ("s" . "second")
    ("ms" . "millisecond")))

(defun normalize-unit (unit)
  (or (cdr (assoc unit +calendar-units+ :test #'string=)) unit))

(defun unit-equivalent-p (left right)
  (string= (normalize-unit left) (normalize-unit right)))

(defparameter +calendar-codes+
  '(("week" . "wk") ("day" . "d") ("hour" . "h") ("minute" . "min")
    ("second" . "s") ("millisecond" . "ms")))

(defparameter +calendar-months+ '(("year" . 12) ("month" . 1)))

(defun calendar-keyword-p (unit)
  (and (assoc unit +calendar-units+ :test #'string=)
       (not (rassoc unit +calendar-codes+ :test #'string=))
       t))

(defun calendar-months (unit)
  (cdr (assoc (normalize-unit unit) +calendar-months+ :test #'string=)))

(defun ucum-unit (unit)
  (let ((normalized (normalize-unit unit)))
    (cond ((calendar-months normalized) nil)
          ((cdr (assoc normalized +calendar-codes+ :test #'string=)))
          (t unit))))

(defun special-unit-quantity-p (unit)
  (let ((code (ucum-unit unit)))
    (and code (ignore-errors (ucum:special-unit-p code)) t)))

(defvar *unit-base-cache* (make-hash-table :test 'equal #+sbcl :synchronized
                                                       #+sbcl t))

(defparameter +unit-base-cache-limit+ 10000)

(defun unit-base (unit)
  (let ((entry (or (gethash unit *unit-base-cache*)
                   (progn
                     (when (>= (hash-table-count *unit-base-cache*)
                               +unit-base-cache-limit+)
                       (clrhash *unit-base-cache*))
                     (setf (gethash unit *unit-base-cache*)
                           (let ((code (ucum-unit unit)))
                             (or (and code
                                      (handler-case
                                          (unless (ucum:special-unit-p code)
                                            (multiple-value-bind
                                                  (canonical factor)
                                                (ucum:canonical-form code)
                                              (cons canonical factor)))
                                        (ucum:ucum-error () nil)))
                                 :none)))))))
    (unless (eq entry :none)
      (values (car entry) (cdr entry)))))

(defun quantity-in-base (quantity)
  (multiple-value-bind (base factor) (unit-base (quantity-unit quantity))
    (when base (values (* (quantity-value quantity) factor) base))))

(defun quantity-convert (quantity unit)
  (let ((from (calendar-months (quantity-unit quantity)))
        (to (calendar-months unit)))
    (if (or from to)
        (when (and from to) (/ (* (quantity-value quantity) from) to))
        (multiple-value-bind (from-base from-factor)
            (unit-base (quantity-unit quantity))
          (multiple-value-bind (to-base to-factor) (unit-base unit)
            (when (and from-base to-base (string= from-base to-base))
              (/ (* (quantity-value quantity) from-factor) to-factor)))))))

(defun quantity-scale (quantity)
  (let ((months (calendar-months (quantity-unit quantity))))
    (if months
        (values (* (quantity-value quantity) months) :calendar-month)
        (quantity-in-base quantity))))

(defun quantity-compare-values (left right)
  (if (unit-equivalent-p (quantity-unit left) (quantity-unit right))
      (values (quantity-value left) (quantity-value right))
      (multiple-value-bind (left-value left-scale) (quantity-scale left)
        (multiple-value-bind (right-value right-scale) (quantity-scale right)
          (when (and left-scale right-scale (equal left-scale right-scale))
            (values left-value right-value))))))

(defun quantity-order-values (left right)
  (let ((left-months (calendar-months (quantity-unit left)))
        (right-months (calendar-months (quantity-unit right))))
    (unless (and left-months right-months (/= left-months right-months))
      (quantity-compare-values left right))))

(defun quantity-equivalence-values (left right)
  (flet ((definite (quantity)
           (let ((months (calendar-months (quantity-unit quantity))))
             (if months
                 (make-quantity (quantity-value quantity)
                                (if (= months 12) "a" "mo")
                                (quantity-precision quantity))
                 quantity))))
    (if (eq (and (calendar-months (quantity-unit left)) t)
            (and (calendar-months (quantity-unit right)) t))
        (quantity-compare-values left right)
        (quantity-compare-values (definite left) (definite right)))))

(defparameter +unit-component-index+
  '(("year" . 0) ("month" . 1) ("week" . 2) ("day" . 2)
    ("hour" . 3) ("minute" . 4) ("second" . 5) ("millisecond" . 5)))

(defun temporal-add (temporal quantity sign)
  (let* ((raw-unit (quantity-unit quantity))
         (unit (normalize-unit raw-unit)))
    (when (member raw-unit '("a" "mo") :test #'string=)
      (fp-fail "cannot add the mean UCUM duration '~A' to a date" raw-unit))
    (let ((amount (truncate (* sign (quantity-value quantity))))
          (kind (temporal-kind temporal))
          (components (copy-list (temporal-components temporal)))
          (index (cdr (assoc unit +unit-component-index+ :test #'string=))))
      (unless index (fp-fail "cannot add unit ~A to a temporal" unit))
      (when (eq kind :time) (decf index 3))
      (when (string= unit "week") (setf amount (* amount 7)))
      (when (string= unit "millisecond") (setf amount (/ amount 1000)))
      (when (minusp index) (fp-fail "cannot add ~A to a time" unit))
      ;; finer than the temporal's precision: truncate into the
      ;; coarser unit where a defined conversion exists
      (when (and (>= index (length components)) (= index 1))
        (setf amount (truncate amount 12)
              index 0))
      (if (>= index (length components))
          temporal
          (progn
            (incf (nth index components) amount)
            (normalize-temporal kind components (temporal-offset temporal)
                                (temporal-second-precision temporal)))))))

(defun leap-year-p (year)
  (and (zerop (mod year 4))
       (or (plusp (mod year 100)) (zerop (mod year 400)))))

(defun month-days (year month)
  "The number of days of MONTH in YEAR."
  (case month
    (2 (if (leap-year-p year) 29 28))
    ((4 6 9 11) 30)
    (t 31)))

(defun normalize-temporal (kind components offset second-precision)
  (let ((c (copy-list components)))
    (flet ((carry (index limit next)
             (when (and (> (length c) index) (nth index c))
               (multiple-value-bind (quotient remainder)
                   (floor (nth index c) limit)
                 (setf (nth index c) remainder)
                 (incf (nth next c) quotient))))
           (normalize-months ()
             (when (and (> (length c) 1) (nth 1 c))
               (multiple-value-bind (quotient remainder)
                   (floor (1- (nth 1 c)) 12)
                 (setf (nth 1 c) (1+ remainder))
                 (incf (nth 0 c) quotient))))
           (normalize-days ()
             (when (and (> (length c) 2) (nth 2 c))
               (loop while (> (nth 2 c) (month-days (nth 0 c) (nth 1 c)))
                     do (decf (nth 2 c) (month-days (nth 0 c) (nth 1 c)))
                        (incf (nth 1 c))
                        (when (> (nth 1 c) 12)
                          (setf (nth 1 c) 1)
                          (incf (nth 0 c))))
               (loop while (< (nth 2 c) 1)
                     do (decf (nth 1 c))
                        (when (< (nth 1 c) 1)
                          (setf (nth 1 c) 12)
                          (decf (nth 0 c)))
                        (incf (nth 2 c)
                              (month-days (nth 0 c) (nth 1 c)))))))
      (ecase kind
        (:datetime
         (carry 5 60 4) (carry 4 60 3) (carry 3 24 2)
         (normalize-months) (normalize-days))
        (:date
         (normalize-months) (normalize-days))
        (:time
         (carry 2 60 1) (carry 1 60 0)
         (when (nth 0 c) (setf (nth 0 c) (mod (nth 0 c) 24))))))
    (%make-temporal kind (render-temporal kind c offset second-precision)
                    c offset second-precision)))

(defun render-temporal (kind components offset second-precision)
  (with-output-to-string (out)
    (when (eq kind :time) (write-char #\T out))
    (loop for component in components
          for position from 0
          do (let ((effective (if (eq kind :time) (+ position 3) position)))
               (case effective
                 (0 (format out "~4,'0D" component))
                 ((1 2) (format out "-~2,'0D" component))
                 (3 (format out "~:[T~;~]~2,'0D" (eq kind :time) component))
                 (4 (format out ":~2,'0D" component))
                 (5 (format out ":~2,'0D~@[~A~]"
                            (truncate component)
                            (when second-precision
                              (let ((fraction (- component
                                                 (truncate component))))
                                (subseq (decimal-string fraction
                                                        second-precision)
                                        1))))))))
    (when offset
      (if (zerop offset)
          (write-char #\Z out)
          (multiple-value-bind (hours minutes) (truncate (abs offset) 60)
            (format out "~C~2,'0D:~2,'0D"
                    (if (minusp offset) #\- #\+) hours minutes))))))

(defun decimal-boundary (value precision target which)
  (let* ((precision (or precision 0))
         (target (or target 8)))
    (when (<= 0 target 28)
      (let* ((half (/ 1 (* 2 (expt 10 precision))))
             (boundary (ecase which
                         (:low (- value half))
                         (:high (+ value half))))
             (scale (expt 10 target)))
        (if (< (abs boundary) (/ 1 scale))
            ;; under one unit at the target precision the boundary
            ;; renders as zero instead of widening to a whole unit,
            ;; keeping its sign: (-0.0034).lowBoundary(1) is -0.0
            (make-fp-decimal 0 target (minusp boundary))
            (make-fp-decimal (/ (ecase which
                                  (:low (floor (* boundary scale)))
                                  (:high (ceiling (* boundary scale))))
                                scale)
                             target))))))

(defparameter +date-digit-steps+ '((4 . 1) (6 . 2) (8 . 3)))
(defparameter +datetime-digit-steps+
  '((4 . 1) (6 . 2) (8 . 3) (10 . 4) (12 . 5) (14 . 6) (17 . 6)))
(defparameter +time-digit-steps+ '((2 . 1) (4 . 2) (6 . 3) (9 . 3)))

(defun temporal-boundary (temporal which target)
  (let* ((kind (temporal-kind temporal))
         (steps (ecase kind
                  (:date +date-digit-steps+)
                  (:datetime +datetime-digit-steps+)
                  (:time +time-digit-steps+)))
         (target (or target (car (first (last steps)))))
         (entry (assoc target steps)))
    (when entry
      (let* ((component-count (cdr entry))
             (millisecondsp (member target '(9 17)))
             (lowp (eq which :low))
             (source (temporal-components temporal))
             ;; a dateTime without a timezone stands for every zone at
             ;; once: its low boundary sits in +14:00, its high in
             ;; -12:00 (R5). Date-only targets render no offset.
             (offset (or (temporal-offset temporal)
                         (when (and (eq kind :datetime) (> component-count 3))
                           (if lowp 840 -720))))
             (filled '()))
        (dotimes (index component-count)
          (let* ((effective (if (eq kind :time) (+ index 3) index))
                 (value
                   (if (< index (length source))
                       (let ((component (nth index source)))
                         (if (= effective 5)
                             (truncate component)
                             component))
                       (case effective
                         (1 (if lowp 1 12))
                         (2 (if lowp
                                1
                                (month-days (first filled)
                                            (second filled))))
                         (3 (if lowp 0 23))
                         ;; an absent minute fills with 00 on both
                         ;; boundaries — @2014-01-01T08.highBoundary(17)
                         ;; is 08:00:59.999, not 08:59:59.999
                         (4 0)
                         (5 (if lowp 0 59))
                         (t 0)))))
            (setf filled (append filled (list value)))))
        (let ((second-precision (and millisecondsp 3)))
          (when (and millisecondsp (not lowp))
            (let ((last-index (1- (length filled))))
              (setf (nth last-index filled)
                    (+ (nth last-index filled) 999/1000))))
          (%make-temporal kind
                          (render-temporal kind filled offset
                                           second-precision)
                          filled offset second-precision))))))
