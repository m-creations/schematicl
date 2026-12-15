;;; SPDX-FileCopyrightText: © 2023 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(defpackage #:generate-ucum-data (:use #:cl))
(in-package #:generate-ucum-data)

;;; A minimal XML reader for this one fixed format.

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

(defun child-text (element name)
  (let ((child (first (child-elements element name))))
    (and child (element-text child))))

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
         (exponent (if exponent-at (parse-integer text :start (1+ exponent-at)) 0))
         (point (position #\. mantissa))
         (digits (remove #\. mantissa))
         (scale (if point (- (length mantissa) point 1) 0)))
    (* (parse-integer digits) (expt 10 (- exponent scale)))))

;;; The conversion

(defun unit-value (unit)
  (first (child-elements unit "value")))

(defun yes-p (element name)
  (equal "yes" (element-attribute element name)))

(defun prefix-row (prefix)
  (list (element-attribute prefix "Code")
        (element-attribute prefix "CODE")
        (child-text prefix "name")
        (decimal-to-rational (element-attribute (unit-value prefix) "value"))))

(defun base-unit-row (base)
  (list (element-attribute base "Code")
        (element-attribute base "CODE")
        (child-text base "name")
        (element-attribute base "dim")
        (child-text base "property")))

(defun atom-row (unit)
  (let* ((value (unit-value unit))
         (function (first (child-elements value "function"))))
    (list (element-attribute unit "Code")
          (element-attribute unit "CODE")
          (child-text unit "name")
          (yes-p unit "isMetric")
          (yes-p unit "isSpecial")
          (yes-p unit "isArbitrary")
          ;; a special unit has no scalar value of its own: its
          ;; magnitude comes out of the function
          (let ((scalar (element-attribute value "value")))
            (and scalar (decimal-to-rational scalar)))
          (element-attribute value "Unit")
          (and function (element-attribute function "name"))
          (and function (decimal-to-rational (element-attribute function
                                                                "value")))
          (and function (element-attribute function "Unit")))))

(defun write-table (out name comment rows)
  (format out "~%(defparameter ~A~%  ;; ~A~%  '(" name comment)
  (loop for row in rows
        for first = t then nil
        do (format out "~:[~%    ~;~]~S" first row))
  (format out "))~%"))

(defun main ()
  (let* ((root (read-xml (merge-pathnames "source/ucum/data/ucum-essence.xml"
                                          *default-pathname-defaults*)))
         (version (element-attribute root "version"))
         (revision-date (element-attribute root "revision-date"))
         (out-path (merge-pathnames "source/ucum/data.lisp"
                                    *default-pathname-defaults*)))
    (with-open-file (out out-path :direction :output :external-format :utf-8
                                  :if-exists :supersede)
      (let ((*print-readably* nil) (*print-pretty* nil) (*print-case* :downcase))
        (format out ";;;; UCUM essence data - GENERATED, do not edit.~%~
;;;;~%~
;;;; Source: source/ucum/data/ucum-essence.xml, version ~A (revision~%~
;;;; date ~A); the Regenstrief copyright notice, licence reference and~%~
;;;; warranty disclaimer are in LICENCES/ucum-NOTICE, the licence in~%~
;;;; LICENCES/ucum-LICENSE.md.~%~
;;;; Generated: ~A by script/generate-ucum-data.lisp.~%~
;;;;~%~
;;;; Every value is an exact rational. Regenerate rather than edit.~%~%~
\(in-package #:schematicl-ucum)~%~%~
\(defparameter +essence-version+ ~S)~%~
\(defparameter +essence-revision-date+ ~S)~%"
                version revision-date
                (multiple-value-bind (second minute hour day month year)
                    (decode-universal-time (get-universal-time) 0)
                  (declare (ignore second minute hour))
                  (format nil "~4,'0D-~2,'0D-~2,'0D" year month day))
                version revision-date)
        (write-table out "+prefixes+" "(code case-insensitive-code name factor)"
                     (mapcar #'prefix-row (child-elements root "prefix")))
        (write-table out "+base-units+"
                     "(code case-insensitive-code name dimension property)"
                     (mapcar #'base-unit-row (child-elements root "base-unit")))
        (write-table out "+atoms+"
                     (format nil "(code case-insensitive-code name metric-p ~
special-p arbitrary-p~%  ;;  definition-value definition-unit function-name ~
function-value function-unit)")
                     (mapcar #'atom-row (child-elements root "unit")))))
    (format t "~&wrote ~A: essence ~A (~A)~%" out-path version revision-date)))

(main)
