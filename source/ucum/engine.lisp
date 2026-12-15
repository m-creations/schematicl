;;; SPDX-FileCopyrightText: © 2023 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:schematicl-ucum)

(defparameter +base-order+ '("m" "s" "g" "rad" "K" "C" "cd"))

(defun dimension-key (code)
  (let ((position (position code +base-order+ :test #'string=)))
    (or position (length +base-order+))))

(defun dimension< (a b)
  (let ((ka (dimension-key (car a))) (kb (dimension-key (car b))))
    (if (= ka kb) (string< (car a) (car b)) (< ka kb))))

(defun scale-dimension (dimension exponent)
  (loop for (code . power) in dimension collect (cons code (* power exponent))))

(defun combine-dimensions (into dimension)
  (dolist (entry dimension into)
    (let ((existing (assoc (car entry) into :test #'string=)))
      (if existing
          (incf (cdr existing) (cdr entry))
          (push (cons (car entry) (cdr entry)) into)))))

(defun normalise-dimension (dimension)
  (sort (remove 0 dimension :key #'cdr) #'dimension<))

(defvar *arbitrary-dimensions* (make-hash-table :test 'equal))

(defun canonical-atom (atom)
  (or (unit-atom-canonical atom)
      (setf (unit-atom-canonical atom)
            (cond
              ((unit-atom-base-p atom)
               (cons 1 (list (cons (unit-atom-code atom) 1))))
              ((unit-atom-arbitrary-p atom)
               (let ((inherited (inherited-arbitrary-dimension atom)))
                 (or inherited
                     (let ((code (unit-atom-code atom)))
                       (setf (gethash code *arbitrary-dimensions*) t)
                       (cons 1 (list (cons code 1)))))))
              ((unit-atom-special-p atom)
               (multiple-value-bind (string factor dimension)
                   (canonical-form (parse-unit (unit-atom-function-unit atom)))
                 (declare (ignore string))
                 (cons (* (unit-atom-function-value atom) factor) dimension)))
              (t
               (multiple-value-bind (string factor dimension)
                   (canonical-form (parse-unit (unit-atom-definition-unit atom)))
                 (declare (ignore string))
                 (cons (* (unit-atom-definition-value atom) factor)
                       dimension)))))))

(defun inherited-arbitrary-dimension (atom)
  (multiple-value-bind (string factor dimension)
      (canonical-form (parse-unit (unit-atom-definition-unit atom)))
    (declare (ignore string))
    (when (and (= 1 (length dimension))
               (gethash (car (first dimension)) *arbitrary-dimensions*))
      (cons (* (unit-atom-definition-value atom) factor) dimension))))

(defun dimension-string (dimension)
  (if (null dimension)
      "1"
      (with-output-to-string (out)
        (loop for (code . power) in dimension
              for first = t then nil
              do (unless first (write-char #\. out))
                 (write-string code out)
                 (unless (= power 1) (format out "~D" power))))))

(defun canonical-form (unit)
  "UNIT in base units: the term as a string, the factor, the dimension."
  (let ((term (coerce-term unit))
        (factor 1)
        (dimension '()))
    (dolist (component (unit-term-components term))
      (let* ((exponent (unit-component-exponent component))
             (power (if (eq (unit-component-operator component) :divide)
                        (- exponent)
                        exponent)))
        (ecase (unit-component-kind component)
          (:annotation)
          (:factor (setf factor (* factor (expt (unit-component-value component)
                                                power))))
          (:atom
           (let* ((atom (unit-component-value component))
                  (prefix (unit-component-prefix component))
                  (canonical (canonical-atom atom)))
             (setf factor (* factor
                             (expt (* (if prefix (unit-prefix-factor prefix) 1)
                                      (car canonical))
                                   power))
                   dimension (combine-dimensions
                              dimension
                              (scale-dimension (cdr canonical) power))))))))
    (let ((dimension (normalise-dimension dimension)))
      (values (dimension-string dimension) factor dimension))))

(defun coerce-term (unit)
  (if (unit-term-p unit) unit (parse-unit unit)))

(defun commensurable-p (a b)
  "True when the units A and B have the same dimension."
  (equal (nth-value 2 (canonical-form a)) (nth-value 2 (canonical-form b))))

(defun rational-log (magnitude base)
  (log (coerce magnitude 'double-float) (coerce base 'double-float)))

(defparameter +special-functions+
  (let ((table (make-hash-table :test 'equal)))
    (flet ((offset (degrees)
             ;; an affine scale: exact in both directions
             (cons (lambda (value) (+ value degrees))
                   (lambda (magnitude) (- magnitude degrees))))
           (logarithm (base scale)
             ;; SCALE is the multiple of the logarithm the unit names:
             ;; a bel is lg, a "2lg" unit twice it. EXPT keeps the
             ;; result exact whenever the exponent is an integer, so
             ;; 20 dB is a ratio of exactly 100
             (cons (lambda (value) (expt base (/ value scale)))
                   (lambda (magnitude) (* scale (rational-log magnitude base)))))
           (negative-logarithm (base)
             (cons (lambda (value) (expt base (- value)))
                   (lambda (magnitude) (- (rational-log magnitude base))))))
      (loop for (name pair) in
            (list (list "Cel" (offset 5463/20))
                  (list "degF" (offset 45967/100))
                  (list "degRe" (offset 5463/25))
                  (list "lg" (logarithm 10 1))
                  (list "lgTimes2" (logarithm 10 2))
                  (list "ld" (logarithm 2 1))
                  (list "ln" (cons (lambda (value)
                                     (exp (coerce value 'double-float)))
                                   (lambda (magnitude)
                                     (log (coerce magnitude 'double-float)))))
                  (list "pH" (negative-logarithm 10))
                  (list "hpX" (negative-logarithm 10))
                  (list "hpC" (negative-logarithm 100))
                  (list "hpM" (negative-logarithm 1000))
                  (list "hpQ" (negative-logarithm 50000))
                  ;; the prism dioptre and the percent slope: a tangent
                  ;; has no rational inverse
                  (list "tanTimes100"
                        (cons (lambda (value)
                                (atan (/ (coerce value 'double-float) 100)))
                              (lambda (magnitude)
                                (* 100 (tan (coerce magnitude 'double-float))))))
                  (list "100tan"
                        (cons (lambda (value)
                                (atan (/ (coerce value 'double-float) 100)))
                              (lambda (magnitude)
                                (* 100 (tan (coerce magnitude 'double-float))))))
                  (list "sqrt"
                        (cons (lambda (value) (* value value))
                              (lambda (magnitude)
                                (sqrt (coerce magnitude 'double-float))))))
            do (setf (gethash name table) pair)))
    table))

(defun special-function (atom)
  (or (gethash (unit-atom-function-name atom) +special-functions+)
      (ucum-error (unit-atom-code atom) "no conversion function named ~A"
                  (unit-atom-function-name atom))))

(defun atom-components (term)
  (remove :annotation (unit-term-components term)
          :key #'unit-component-kind))

(defun special-component (term)
  (let ((components (atom-components term)))
    (when (= 1 (length components))
      (let ((component (first components)))
        (when (and (eq :atom (unit-component-kind component))
                   (eq :multiply (unit-component-operator component))
                   (= 1 (unit-component-exponent component))
                   (unit-atom-special-p (unit-component-value component)))
          component)))))

(defun compound-special-atom (term)
  (unless (special-component term)
    (let ((component (find-if (lambda (component)
                                (and (eq :atom (unit-component-kind component))
                                     (unit-atom-special-p
                                      (unit-component-value component))))
                              (unit-term-components term))))
      (and component (unit-component-value component)))))

(defun special-unit-p (unit)
  "True when UNIT contains a unit defined by a function, such as Cel."
  (let ((term (coerce-term unit)))
    (and (or (special-component term) (compound-special-atom term)) t)))

(defun term-basis (term)
  (let ((special (special-component term)))
    (if special
        (let ((atom (unit-component-value special))
              (prefix (unit-component-prefix special)))
          (multiple-value-bind (string factor dimension)
              (canonical-form (parse-unit (unit-atom-function-unit atom)))
            (declare (ignore string))
            (values dimension (* (unit-atom-function-value atom) factor)
                    atom (if prefix (unit-prefix-factor prefix) 1))))
        (multiple-value-bind (string factor dimension) (canonical-form term)
          (declare (ignore string))
          (values dimension factor nil 1)))))

(defun convert (value from to)
  "VALUE in the unit FROM, expressed in the unit TO."
  (let ((from-term (coerce-term from))
        (to-term (coerce-term to)))
    (dolist (term (list from-term to-term))
      (let ((compound (compound-special-atom term)))
        (when compound
          (ucum-error (unit-term-source term)
                      "~A is a special unit and converts only on its own"
                      (unit-atom-code compound)))))
    (multiple-value-bind (from-dimension from-factor from-special from-prefix)
        (term-basis from-term)
      (multiple-value-bind (to-dimension to-factor to-special to-prefix)
          (term-basis to-term)
        (unless (equal from-dimension to-dimension)
          (ucum-error (unit-term-source from-term)
                      "~A and ~A are not commensurable"
                      (unit-term-source from-term)
                      (unit-term-source to-term)))
        (let ((magnitude
                (if from-special
                    (* from-factor
                       (funcall (car (special-function from-special))
                                (* value from-prefix)))
                    (* value from-factor))))
          (if to-special
              (/ (funcall (cdr (special-function to-special))
                          (/ magnitude to-factor))
                 to-prefix)
              (/ magnitude to-factor)))))))

(defun flip-components (components)
  (loop for component in components
        collect (let ((copy (copy-unit-component component)))
                  (setf (unit-component-operator copy)
                        (flip (unit-component-operator component)))
                  copy)))

(defun term-from-components (components)
  (%make-unit-term components (write-term components)))

(defun unit-multiply (a b)
  "The UNIT-TERM for the product of the units A and B."
  (term-from-components (append (unit-term-components (coerce-term a))
                                (unit-term-components (coerce-term b)))))

(defun unit-divide (a b)
  "The UNIT-TERM for the quotient of the units A and B."
  (term-from-components
   (append (unit-term-components (coerce-term a))
           (flip-components (unit-term-components (coerce-term b))))))

(defun write-component (component out)
  (ecase (unit-component-kind component)
    (:annotation)
    (:factor (format out "~D" (unit-component-value component)))
    (:atom
     (let ((prefix (unit-component-prefix component))
           (exponent (unit-component-exponent component)))
       (when prefix (write-string (unit-prefix-code prefix) out))
       (write-string (unit-atom-code (unit-component-value component)) out)
       (unless (= exponent 1) (format out "~D" exponent)))))
  (let ((annotation (unit-component-annotation component)))
    (when annotation (format out "{~A}" annotation))))

(defun write-term (components)
  (if (null components)
      "1"
      (with-output-to-string (out)
        (loop for component in components
              for first = t then nil
              for divided = (eq (unit-component-operator component) :divide)
              do (cond ((and first divided) (write-char #\/ out))
                       (first)
                       (t (write-char (if divided #\/ #\.) out)))
                 (write-component component out)))))

(defun display-component (component out)
  (ecase (unit-component-kind component)
    (:annotation)
    (:factor (format out "~D" (unit-component-value component)))
    (:atom
     (let ((prefix (unit-component-prefix component))
           (exponent (unit-component-exponent component)))
       (write-char #\( out)
       (when prefix (write-string (unit-prefix-name prefix) out))
       (write-string (unit-atom-name (unit-component-value component)) out)
       (unless (= exponent 1) (format out " ^ ~D" exponent))
       (write-char #\) out))))
  (let ((annotation (unit-component-annotation component)))
    (when annotation (format out "{~A}" annotation))))

(defun display-name (unit)
  "A readable name for UNIT."
  (let ((components (unit-term-components (coerce-term unit))))
    (if (null components)
        "(unity)"
        (with-output-to-string (out)
          (loop for component in components
                for first = t then nil
                for divided = (eq (unit-component-operator component) :divide)
                do (cond ((and first divided) (write-string "/ " out))
                         (first)
                         (t (write-string (if divided " / " " * ") out)))
                   (display-component component out))))))
