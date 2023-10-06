;;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:schematicl-jsonschema/test)

(defun exact (token)
  (let ((octets (tape:utf-8-octets token)))
    (tape:read-exact-number octets 0 (length octets))))

(deftest test-exact-reader-cases ()
  (loop for (token expected)
          in '(("0" 0) ("-0" 0) ("0.0" 0) ("0e5" 0) ("0e-999999" 0)
               ("0.000e99999999999999999999" 0)
               ("1" 1) ("-1" -1) ("1.0" 1) ("1e0" 1) ("1E0" 1) ("1e+2" 100)
               ("1.5" 3/2) ("-1.5" -3/2) ("0.1" 1/10) ("0.0075" 3/400)
               ("12.50e-1" 5/4) ("1e-2" 1/100) ("100e-2" 1)
               ("9223372036854775807" 9223372036854775807)
               ("18446744073709551616" 18446744073709551616)
               ("1.0000000000000000000000001"
                10000000000000000000000001/10000000000000000000000000)
               ("123456789012345678901234567890"
                123456789012345678901234567890)
               ("1e308" #.(expt 10 308))
               ("1e-1023" #.(/ (expt 10 1023))))
        do (is (eql expected (exact token)))))

(defun digits-string (integer)
  (format nil "~d" integer))

(defun notations (digits scale)
  "Tokens for DIGITS times ten to the power SCALE."
  (let ((text (digits-string digits)))
    (remove nil
            (list (format nil "~ae~d" text scale)
                  (when (>= scale 0) (format nil "~aE+~d" text scale))
                  (format nil "~a000e~d" text (- scale 3))
                  (format nil "0.~ae~d" text (+ scale (length text)))
                  (when (> (length text) 1)
                    (format nil "~a.~ae~d" (subseq text 0 1) (subseq text 1)
                            (+ scale (length text) -1)))
                  (when (<= 0 scale 30)
                    (format nil "~a~a" text
                            (make-string scale :initial-element #\0)))
                  (when (< -30 scale 0)
                    (let ((padded (format nil "~v,'0d" (+ 1 (- scale)) digits)))
                      (format nil "~a.~a"
                              (subseq padded 0 (+ (length padded) scale))
                              (subseq padded (+ (length padded) scale)))))))))

(deftest test-exact-reader-generated ()
  (let ((*random-state* (sb-ext:seed-random-state 5))
        (compared 0))
    (dotimes (i 2000)
      (let* ((digits (1+ (random (expt 10 (1+ (random 40))))))
             (scale (- (random 80) 40))
             (expected (* digits (expt 10 scale))))
        (dolist (token (notations digits scale))
          (incf compared)
          (is (eql expected (exact token)))
          (is (eql (- expected) (exact (concatenate 'string "-" token)))))))
    (is (> compared 10000))))

(deftest test-exact-reader-tiny ()
  (flet ((parts (token)
           (let ((value (exact token)))
             (and (tape:tiny-p value)
                  (list (tape:tiny-negative-p value) (tape:tiny-digits value)
                        (tape:tiny-exponent value))))))
    (is (equal '(nil 1 -999999) (parts "1e-999999")))
    (is (equal '(t 15 -2001) (parts "-1.5e-2000")))
    (is (equal '(nil 15 -2001) (parts "150.00e-2002")))
    (is (equal '(nil 1 -1025) (parts "1e-1025")))
    (is (not (parts "1e-1024")))
    (is (equal '(nil 9 -1025) (parts "0.9e-1024")))
    (is (not (parts "1e-1023")))
    (is (equal '(nil 1 -1000000000) (parts "1e-99999999999999999999")))
    ;; the comparison of a tiny with the constants a schema can hold
    (is (= 1 (tape:exact-compare (exact "1e-5000") 0)))
    (is (= -1 (tape:exact-compare (exact "-1e-5000") 0)))
    (is (= -1 (tape:exact-compare (exact "1e-5000") 1/1000)))
    (is (= 1 (tape:exact-compare (exact "1e-5000") -1)))
    (is (= 1 (tape:exact-compare (exact "-1e-5000") -1)))
    (is (= -1 (tape:exact-compare (exact "-1e-5000") 1)))))

(deftest test-exact-reader-refusals ()
  (dolist (token '("" "-" "abc" "1x" "1e400000" "1.5e99999999999999"))
    (signals error (exact token))))

(deftest test-exact-compare ()
  (is (= -1 (tape:exact-compare 1/10 1/5)))
  (is (= 0 (tape:exact-compare 1 1)))
  (is (= 1 (tape:exact-compare 3 5/2))))

(deftest test-binary-values ()
  (let ((json "[0,1,-1,9223372036854775807,-9223372036854775808,9223372036854775808,18446744073709551615,1.5,-2.25,1e300,0.1,1e-999999]")
        (expected (list 0 1 -1 9223372036854775807 -9223372036854775808
                        9223372036854775808 18446744073709551615
                        1.5d0 -2.25d0 1d300 0.1d0 0d0)))
    (with-tapes (words strings json)
      (let ((values '()) (exact '()))
        (tape:do-elements (element words 1)
          (let ((tag (tape:tag (tape:word words element))))
            (push (cond ((= tag tape:+signed+) (tape:signed-value words element))
                        ((= tag tape:+unsigned+)
                         (tape:unsigned-value words element))
                        (t (tape:double-value words element)))
                  values)
            (push (tape:exact-value words strings element) exact)))
        (is (equal expected (reverse values)))
        (is (equal (list 0 1 -1 9223372036854775807 -9223372036854775808
                         9223372036854775808 18446744073709551615
                         3/2 -9/4 (expt 10 300) 1/10)
                   (butlast (reverse exact))))
        (is (tape:tiny-p (first exact)))))))

(deftest test-integral-number-p ()
  (with-tapes (words strings
               "[1,-7,18446744073709551615,1.0,1e0,25e-1,1.5,1.0000000000000000000000001,10000000000000000000000,1e22,123.0e-1,\"1\",null,1e-999999]")
    (let ((verdicts '()))
      (tape:do-elements (element words 1)
        (push (tape:integral-number-p words strings element) verdicts))
      (is (equal '(t t t t t nil nil nil t t nil nil nil nil)
                 (reverse verdicts))))))
