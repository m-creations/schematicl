;;; SPDX-FileCopyrightText: © 2023 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:schematicl-jsonschema)

(defstruct (json-object (:constructor make-json-object (members))
                        (:copier nil))
  ;; an association list from name to value, in source order
  (members '() :type list :read-only t))

;; an object may be a constant of generated code that is kept in a file
(defmethod make-load-form ((object json-object) &optional environment)
  (make-load-form-saving-slots object :environment environment))

(defun member-value (object name)
  "The value of the first member of OBJECT called NAME, or NIL."
  (cdr (assoc name (json-object-members object) :test #'string=)))

(defun read-string (strings word)
  (multiple-value-bind (start end) (tape:string-range strings word)
    (sb-ext:octets-to-string strings :start start :end end
                                     :external-format :utf-8)))

(defun read-value (words strings index)
  "The JSON value at INDEX of a tape as a tree of Lisp values."
  (declare (type tape:words words) (type tape:octets strings)
           (type tape:index index))
  (let* ((word (tape:word words index))
         (tag (tape:tag word)))
    (cond ((= tag tape:+object+)
           (let ((members '()))
             (tape:do-members (name value words index)
               (push (cons (read-string strings name)
                           (read-value words strings value))
                     members))
             (make-json-object (nreverse members))))
          ((= tag tape:+array+)
           (let ((elements '()))
             (tape:do-elements (element words index)
               (push (read-value words strings element) elements))
             (coerce (nreverse elements) 'simple-vector)))
          ((tape:string-p word) (read-string strings word))
          ((tape:number-p word) (tape:exact-value words strings index))
          ((= tag tape:+true+) :true)
          ((= tag tape:+false+) :false)
          ((= tag tape:+null+) :null)
          (t (error "Unknown tape word ~x." word)))))

(defun json-number-p (value)
  (or (rationalp value) (tape:tiny-p value)))

(defun first-occurrences (object)
  (remove-duplicates (json-object-members object)
                     :key #'car :test #'string= :from-end t))

(defun json-equal (a b)
  "True when the value trees A and B are equal as JSON values: numbers
by value, objects regardless of the order of their members."
  (cond ((and (rationalp a) (rationalp b)) (= a b))
        ((and (tape:tiny-p a) (tape:tiny-p b)) (equalp a b))
        ((and (stringp a) (stringp b)) (string= a b))
        ((and (simple-vector-p a) (simple-vector-p b))
         (and (= (length a) (length b)) (every #'json-equal a b)))
        ((and (json-object-p a) (json-object-p b))
         (let ((members-a (first-occurrences a))
               (members-b (first-occurrences b)))
           (and (= (length members-a) (length members-b))
                (loop for (name . value) in members-a
                      always (let ((other (assoc name members-b
                                                 :test #'string=)))
                               (and other (json-equal value (cdr other))))))))
        (t (eq a b))))
