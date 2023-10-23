;;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:schematicl-jsonschema)

(declaim (type fixnum **fallback-count**))
(sb-ext:defglobal **fallback-count** 0
  "The number of times a compiled validator has called the interpreter.")

(defun fallback (node words strings index)
  "Interpret the schema node NODE on the value at INDEX."
  (sb-ext:atomic-incf **fallback-count**)
  (interpret node (read-value words strings index)))

(defun pattern-matches-p (scanner strings start end)
  "True when SCANNER finds a match in the UTF-8 bytes of STRINGS between
START and END."
  (and (cl-ppcre:scan scanner
                      (sb-ext:octets-to-string strings :start start :end end
                                                       :external-format :utf-8))
       t))

(defun unique-items-p (words strings index)
  "True when no two elements of the array at INDEX are equal."
  (let ((elements (read-value words strings index)))
    (loop for i from 0 below (length elements)
          always (loop for j from (1+ i) below (length elements)
                       never (json-equal (aref elements i)
                                         (aref elements j))))))

(defun equal-any-p (words strings index constants)
  "True when the value at INDEX equals one of the value trees in the
list CONSTANTS."
  (let ((value (read-value words strings index)))
    (and (member value constants :test #'json-equal) t)))

(defun member-present-p (words strings index name)
  "True when the object at INDEX has a member whose name is the bytes
NAME."
  (tape:do-members (member value words index)
    (when (tape:string-word= strings member name)
      (return t))))

(defun recursion-limit-exceeded ()
  (error 'recursion-limit-exceeded))
