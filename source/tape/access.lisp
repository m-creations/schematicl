;;; SPDX-FileCopyrightText: © 2023 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:schematicl-tape)

(defconstant +object+ (char-code #\{) "Tag of the word that opens an object.")
(defconstant +array+ (char-code #\[) "Tag of the word that opens an array.")
(defconstant +short-string+ (char-code #\s)
  "Tag of a string of up to 255 bytes.")
(defconstant +long-string+ (char-code #\")
  "Tag of a string of more than 255 bytes.")
(defconstant +signed+ (char-code #\l) "Tag of a signed 64-bit integer.")
(defconstant +unsigned+ (char-code #\u)
  "Tag of an unsigned 64-bit integer above the signed range.")
(defconstant +double+ (char-code #\d) "Tag of a double.")
(defconstant +true+ (char-code #\t) "Tag of true.")
(defconstant +false+ (char-code #\f) "Tag of false.")
(defconstant +null+ (char-code #\n) "Tag of null.")

(defmacro define-accessor (name lambda-list (&rest types) docstring &body body)
  "Define NAME as an inline function with declared parameter TYPES that
is compiled without run-time checks."
  `(progn
     (declaim (inline ,name))
     (defun ,name ,lambda-list
       ,docstring
       (declare ,@(mapcar (lambda (parameter type) `(type ,type ,parameter))
                          lambda-list types)
                (optimize (speed 3) (safety 0) (debug 0)))
       ,@body)))

(define-accessor word (words index) (words index)
    "The tape word at INDEX."
  (aref words index))

(define-accessor tag (word) (word)
    "The type tag of WORD, a character code."
  (ash word -56))

(define-accessor object-p (word) (word)
    "True when WORD opens an object."
  (= (tag word) +object+))

(define-accessor array-p (word) (word)
    "True when WORD opens an array."
  (= (tag word) +array+))

(define-accessor short-string-p (word) (word)
    "True when WORD is a string of up to 255 bytes."
  (= (tag word) +short-string+))

(define-accessor string-p (word) (word)
    "True when WORD is a string."
  (let ((tag (tag word)))
    (or (= tag +short-string+) (= tag +long-string+))))

(define-accessor number-p (word) (word)
    "True when WORD is the first word of a number."
  (let ((tag (tag word)))
    (or (= tag +signed+) (= tag +double+) (= tag +unsigned+))))

(define-accessor true-p (word) (word)
    "True when WORD is true."
  (= (tag word) +true+))

(define-accessor false-p (word) (word)
    "True when WORD is false."
  (= (tag word) +false+))

(define-accessor boolean-p (word) (word)
    "True when WORD is true or false."
  (let ((tag (tag word)))
    (or (= tag +true+) (= tag +false+))))

(define-accessor null-p (word) (word)
    "True when WORD is null."
  (= (tag word) +null+))

(defconstant +saturated-count+ #xFFFFFF
  "The child count a container word holds when the true count does not
fit.")

(define-accessor container-end (word) (word)
    "The index one past the closing word of the container that WORD
opens."
  (ldb (byte 32 0) word))

(define-accessor container-count (word) (word)
    "The number of elements or members of the container that WORD opens;
+SATURATED-COUNT+ stands for that many or more."
  (ldb (byte 24 32) word))

(define-accessor after (words index) (words index)
    "The index of the value that follows the value at INDEX."
  (let* ((word (aref words index))
         (tag (tag word)))
    (the index
         (cond ((or (= tag +object+) (= tag +array+)) (container-end word))
               ((or (= tag +signed+) (= tag +double+) (= tag +unsigned+))
                (+ index 2))
               (t (+ index 1))))))

(defmacro do-elements ((element words index) &body body)
  "Evaluate BODY for each element of the array at INDEX, with ELEMENT
bound to the element's index. Returns NIL; RETURN leaves the loop."
  (let ((vector (gensym "WORDS")) (start (gensym "START")) (end (gensym "END")))
    `(let* ((,vector ,words)
            (,start ,index)
            (,end (1- (container-end (word ,vector ,start))))
            (,element (1+ ,start)))
       (declare (type words ,vector) (type index ,start ,end ,element))
       (loop
         (when (>= ,element ,end) (return nil))
         ,@body
         (setf ,element (after ,vector ,element))))))

(defmacro do-members ((name value words index) &body body)
  "Evaluate BODY for each member of the object at INDEX, with NAME bound
to the word of the member's name and VALUE to the index of its value.
Returns NIL; RETURN leaves the loop."
  (let ((vector (gensym "WORDS")) (start (gensym "START")) (end (gensym "END"))
        (member (gensym "MEMBER")))
    `(let* ((,vector ,words)
            (,start ,index)
            (,end (1- (container-end (word ,vector ,start))))
            (,member (1+ ,start)))
       (declare (type words ,vector) (type index ,start ,end ,member))
       (loop
         (when (>= ,member ,end) (return nil))
         (let ((,name (word ,vector ,member))
               (,value (1+ ,member)))
           (declare (type word ,name) (type index ,value) (ignorable ,name))
           ,@body
           (setf ,member (after ,vector ,value)))))))

(defun count-children (words index)
  (declare (type words words) (type index index))
  (let ((count 0)
        (object (object-p (word words index))))
    (declare (type index count))
    (do-elements (child words index)
      (incf count)
      ;; a member is a name followed by a value
      (when object (setf child (1+ child))))
    count))

(define-accessor child-count (words index) (words index)
    "The number of elements of the array, or of members of the object,
at INDEX."
  (let ((count (container-count (aref words index))))
    (if (< count +saturated-count+)
        count
        (count-children words index))))

(define-accessor short-length (word) (word)
    "The length in bytes of the short string WORD."
  (ldb (byte 8 48) word))

(define-accessor string-offset (word) (word)
    "The offset of the first byte of the short string WORD in the byte
buffer."
  (ldb (byte 48 0) word))

(define-accessor string-range (strings word) (octets word)
    "The start and end offsets of the bytes of the string WORD, short
or long, as two values."
  (jaysimd:tape-string-bounds strings word))

(define-accessor load-8 (strings offset) (octets offset)
    "The byte at OFFSET."
  (aref strings offset))

(defmacro define-load (name bytes reader)
  `(define-accessor ,name (strings offset) (octets offset)
       ,(format nil "The ~d bytes from OFFSET on as a little-endian ~
integer. All of them must lie inside STRINGS." bytes)
     (aref strings (+ offset ,(1- bytes)))
     (sb-sys:with-pinned-objects (strings)
       (,reader (sb-sys:vector-sap strings) offset))))

(defun count-code-points (strings start end)
  "The number of Unicode code points in the UTF-8 bytes of STRINGS
between START and END."
  (declare (type octets strings) (type offset start end)
           (optimize (speed 3) (safety 0)))
  (let ((count 0))
    (declare (type offset count))
    (loop for i of-type offset from start below end
          do (unless (= (logand (aref strings i) #xC0) #x80)
               (incf count)))
    count))

(define-load load-16 2 sb-sys:sap-ref-16)
(define-load load-32 4 sb-sys:sap-ref-32)
(define-load load-64 8 sb-sys:sap-ref-64)

(defun string-value (strings word)
  "The string WORD, short or long, as a Lisp string."
  (declare (type octets strings) (type word word))
  (multiple-value-bind (start end) (string-range strings word)
    (sb-ext:octets-to-string strings :start start :end end
                                     :external-format :utf-8)))
