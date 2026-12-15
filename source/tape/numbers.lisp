;;; SPDX-FileCopyrightText: © 2023 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:schematicl-tape)

(define-accessor signed-value (words index) (words index)
    "The value of the number at INDEX, whose tag is +SIGNED+."
  (sb-c::mask-signed-field 64 (aref words (1+ index))))

(define-accessor unsigned-value (words index) (words index)
    "The value of the number at INDEX, whose tag is +UNSIGNED+."
  (aref words (1+ index)))

(define-accessor double-value (words index) (words index)
    "The value of the number at INDEX, whose tag is +DOUBLE+: the double
nearest to the literal."
  (sb-kernel:%make-double-float
   (sb-c::mask-signed-field 64 (aref words (1+ index)))))

(define-accessor number-range (strings word) (octets word)
    "The start and end offsets of the raw token of the number whose
first word is WORD, as two values."
  (jaysimd:tape-number-bounds strings word))

(defconstant +tiny-exponent+ -1024
  "A non-zero number below ten to this power in magnitude is read as a
TINY.")

(defconstant +exponent-clamp+ 1000000000)

(defstruct (tiny (:constructor make-tiny (negative-p digits exponent))
                 (:copier nil))
  "A non-zero number too close to zero to be represented as a ratio:
DIGITS times ten to the power EXPONENT, negated when NEGATIVE-P. DIGITS
has no trailing zero."
  (negative-p nil :type boolean :read-only t)
  (digits 1 :type (integer 1) :read-only t)
  (exponent 0 :type integer :read-only t))

;; a tiny may be a constant of generated code that is kept in a file
(defmethod make-load-form ((tiny tiny) &optional environment)
  (make-load-form-saving-slots tiny :environment environment))

(setf (documentation 'tiny-p 'function)
      "True when the argument is a TINY."
      (documentation 'tiny-negative-p 'function)
      "True when the TINY is below zero."
      (documentation 'tiny-digits 'function)
      "The digits of the TINY as a positive integer without trailing zero."
      (documentation 'tiny-exponent 'function)
      "The power of ten by which the digits of the TINY are multiplied.")

(defun read-exact-number (octets start end)
  "The exact value of the JSON number token in OCTETS between START and
END: an integer, a ratio, or a TINY for a non-zero value below ten to
the power +TINY-EXPONENT+ in magnitude."
  (declare (type octets octets) (type fixnum start end))
  (let ((position start)
        (negative nil)
        (digits 0)
        (significant 0)
        (scale 0)
        (chunk 0)
        (chunk-length 0))
    (declare (type fixnum position significant chunk-length)
             (type (unsigned-byte 62) chunk))
    (labels ((peek ()
               (if (< position end) (aref octets position) 0))
             (digit-p (byte)
               (<= 48 byte 57))
             (flush ()
               (setf digits (+ (* digits (expt 10 chunk-length)) chunk)
                     chunk 0
                     chunk-length 0))
             (read-digits ()
               ;; returns the number of digits read
               (loop for byte = (peek)
                     while (digit-p byte)
                     count t
                     do (setf chunk (+ (* chunk 10) (- byte 48)))
                        (incf chunk-length)
                        (when (or (plusp significant) (/= byte 48))
                          (incf significant))
                        (when (= chunk-length 18) (flush))
                        (incf position))))
      (when (= (peek) 45)
        (setf negative t)
        (incf position))
      (when (zerop (read-digits))
        (error "Not a number token."))
      (when (= (peek) 46)
        (incf position)
        (decf scale (read-digits)))
      (flush)
      (when (member (peek) '(101 69))
        (incf position)
        (let ((sign 1) (exponent 0))
          (case (peek)
            (45 (setf sign -1) (incf position))
            (43 (incf position)))
          (loop for byte = (peek)
                while (digit-p byte)
                do (setf exponent (min +exponent-clamp+
                                       (+ (* exponent 10) (- byte 48))))
                   (incf position))
          (incf scale (* sign exponent))))
      (unless (= position end)
        (error "Not a number token.")))
    (cond ((zerop digits) 0)
          ((<= (+ significant scale) +tiny-exponent+)
           (loop
             (multiple-value-bind (quotient remainder) (floor digits 10)
               (unless (zerop remainder) (return))
               (setf digits quotient)
               (incf scale)))
           (make-tiny negative digits scale))
          ((> (+ significant scale) (- +tiny-exponent+))
           (error "Number token beyond the supported magnitude."))
          (t (let ((value (if (minusp scale)
                              (/ digits (expt 10 (- scale)))
                              (* digits (expt 10 scale)))))
               (if negative (- value) value))))))

(defun exact-value (words strings index)
  "The exact value of the number at INDEX, read from its raw token; see
READ-EXACT-NUMBER."
  (declare (type words words) (type octets strings) (type index index))
  (multiple-value-bind (start end) (number-range strings (word words index))
    (read-exact-number strings start end)))

(defun exact-compare (value constant)
  "-1, 0 or 1 as VALUE, a result of READ-EXACT-NUMBER, is below, equal
to or above the rational CONSTANT. CONSTANT is zero or at least ten to
the power +TINY-EXPONENT+ in magnitude."
  (cond ((tiny-p value)
         (cond ((plusp constant) -1)
               ((minusp constant) 1)
               ((tiny-negative-p value) -1)
               (t 1)))
        ((< value constant) -1)
        ((> value constant) 1)
        (t 0)))

(defun integral-double-p (words strings index)
  (declare (type words words) (type octets strings) (type index index))
  (let ((double (double-value words index)))
    (and (= double (ftruncate double))
         (integerp (exact-value words strings index)))))

(define-accessor integral-number-p (words strings index) (words octets index)
    "True when the value at INDEX is a number whose exact value is an
integer."
  (let ((tag (tag (aref words index))))
    (cond ((or (= tag +signed+) (= tag +unsigned+)) t)
          ((= tag +double+) (integral-double-p words strings index))
          (t nil))))

(define-accessor value-type (words strings index) (words octets index)
    "The JSON type of the value at INDEX as one value to dispatch on:
:OBJECT, :ARRAY, :STRING, :INTEGER, :NUMBER, :BOOLEAN or :NULL. A
number is an :INTEGER when its value is integral, however it is
written; TAG tells the notations apart."
  (let ((tag (tag (aref words index))))
    (cond ((= tag +object+) :object)
          ((= tag +array+) :array)
          ((or (= tag +short-string+) (= tag +long-string+)) :string)
          ((or (= tag +true+) (= tag +false+)) :boolean)
          ((= tag +null+) :null)
          ((integral-number-p words strings index) :integer)
          (t :number))))

(defun exact-at-least-p (words strings index constant exclusive)
  "True when the number at INDEX is at least the rational CONSTANT, or
greater than it when EXCLUSIVE."
  (let ((comparison (exact-compare (exact-value words strings index) constant)))
    (if exclusive (plusp comparison) (>= comparison 0))))

(defun exact-at-most-p (words strings index constant exclusive)
  "True when the number at INDEX is at most the rational CONSTANT, or
less than it when EXCLUSIVE."
  (let ((comparison (exact-compare (exact-value words strings index) constant)))
    (if exclusive (minusp comparison) (<= comparison 0))))

(defun exact-multiple-p (words strings index constant)
  "True when the number at INDEX is an integral multiple of the positive
rational CONSTANT."
  (let ((value (exact-value words strings index)))
    (and (rationalp value) (integerp (/ value constant)))))

(defun exact-member-p (words strings index constants)
  "True when the number at INDEX equals one of the rationals in the
vector CONSTANTS."
  (let ((value (exact-value words strings index)))
    (and (rationalp value) (find value constants :test #'=) t)))

(defun double-neighbour (double direction)
  "The next double above DOUBLE when DIRECTION is 1, below when -1."
  (let ((bits (logior (ash (ldb (byte 32 0) (sb-kernel:double-float-high-bits double))
                           32)
                      (sb-kernel:double-float-low-bits double))))
    (flet ((from-bits (bits)
             (sb-kernel:make-double-float
              (let ((high (ldb (byte 32 32) bits)))
                (if (logbitp 31 high) (- high (ash 1 32)) high))
              (ldb (byte 32 0) bits))))
      (cond ((zerop double)
             (from-bits (if (plusp direction) 1 (logior (ash 1 63) 1))))
            ((eq (plusp double) (plusp direction)) (from-bits (1+ bits)))
            (t (from-bits (1- bits)))))))

(defun double-bracket (constant)
  "The largest double not above the rational CONSTANT and the smallest
double not below it, as two values; NIL when CONSTANT lies beyond the
range of doubles."
  (when (<= (abs constant) (rational most-positive-double-float))
    (let ((low (handler-case (coerce constant 'double-float)
                 (arithmetic-error () 0d0))))
      (loop while (> (rational low) constant)
            do (setf low (double-neighbour low -1)))
      (loop for next = (double-neighbour low 1)
            while (and (<= next most-positive-double-float)
                       (<= (rational next) constant))
            do (setf low next))
      (when (zerop low) (setf low 0d0))
      (let ((high (if (= (rational low) constant)
                      low
                      (double-neighbour low 1))))
        (values low (if (zerop high) 0d0 high))))))

(defun nearest-double (constant)
  "The double nearest to the rational CONSTANT, a tie going to the
double with the even mantissa; NIL when CONSTANT lies beyond the range
of doubles."
  (multiple-value-bind (low high) (double-bracket constant)
    (cond ((null low) nil)
          ((= low high) low)
          (t (let ((below (- constant (rational low)))
                   (above (- (rational high) constant)))
               (cond ((< below above) low)
                     ((> below above) high)
                     ((evenp (sb-kernel:double-float-low-bits low)) low)
                     (t high)))))))

(defun decimal-digits (constant)
  "The number of significant decimal digits of the rational CONSTANT,
or NIL when it has no finite decimal expansion."
  (let ((denominator (denominator constant))
        (digits (abs (numerator constant))))
    (loop while (evenp denominator)
          do (setf denominator (/ denominator 2) digits (* digits 5)))
    (loop while (zerop (rem denominator 5))
          do (setf denominator (/ denominator 5) digits (* digits 2)))
    (when (= denominator 1)
      (loop while (and (plusp digits) (zerop (rem digits 10)))
            do (setf digits (/ digits 10)))
      (length (princ-to-string digits)))))

(defun number-sign (words strings index)
  "-1, 0 or 1 as the number at INDEX is negative, zero or positive,
read from its token: exact also for a literal that is too small for a
double. It allocates nothing."
  (declare (type words words) (type octets strings) (type index index)
           (optimize (speed 3) (safety 0)))
  (multiple-value-bind (start end) (number-range strings (aref words index))
    (declare (type offset start end))
    (let ((negative (= (aref strings start) (char-code #\-))))
      (loop for i of-type offset from (if negative (1+ start) start) below end
            do (let ((byte (aref strings i)))
                 (cond ((<= (char-code #\1) byte (char-code #\9))
                        (return (if negative -1 1)))
                       ((or (= byte (char-code #\e)) (= byte (char-code #\E)))
                        (return 0))))
            finally (return 0)))))
