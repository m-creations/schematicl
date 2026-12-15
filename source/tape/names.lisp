;;; SPDX-FileCopyrightText: © 2023 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:schematicl-tape)

(defparameter *inline-name-limit* 64
  "Names of up to this many bytes are compared by inline loads, longer
ones by a call.")

(defun utf-8-octets (name)
  "NAME, a string or a vector of bytes, as the bytes the tape holds for
it."
  (etypecase name
    (string (sb-ext:string-to-octets name :external-format :utf-8))
    (octets name)))

(defun little-endian (octets start count)
  (loop for i from 0 below count
        sum (ash (aref octets (+ start i)) (* 8 i))))

(defun range= (strings start octets)
  (declare (type octets strings octets) (type offset start)
           (optimize (speed 3)))
  (and (<= (+ start (length octets)) (length strings))
       (loop for i of-type fixnum from 0 below (length octets)
             always (= (aref strings (+ start i)) (aref octets i)))))

;; inline: a tape word is no fixnum, and a call would box it
(declaim (inline string-word=))
(defun string-word= (strings word octets)
  "True when WORD is a string, short or long, whose bytes equal OCTETS."
  (declare (type octets strings octets) (type word word))
  (and (string-p word)
       (multiple-value-bind (start end) (string-range strings word)
         (and (= (- end start) (length octets))
              (range= strings start octets)))))

(defun octets=-form (strings offset octets)
  "A form that is true when the bytes of the buffer STRINGS from OFFSET
on equal OCTETS. STRINGS and OFFSET are forms without side effects. The
caller guarantees that as many bytes as OCTETS has lie in the buffer."
  (let ((n (length octets)))
    (labels ((piece (loader at width)
               `(= (,loader ,strings (+ ,offset ,at))
                   ,(little-endian octets at width)))
             (pair (loader width)
               `(and ,(piece loader 0 width)
                     ,@(when (> n width)
                         (list (piece loader (- n width) width))))))
      (cond ((= n 0) t)
            ((= n 1) (piece 'load-8 0 1))
            ((< n 4) (pair 'load-16 2))
            ((< n 8) (pair 'load-32 4))
            ((<= n *inline-name-limit*)
             `(and ,@(loop for at from 0 to (- n 8) by 8
                           collect (piece 'load-64 at 8))
                   ,@(unless (zerop (mod n 8))
                       (list (piece 'load-64 (- n 8) 8)))))
            (t `(range= ,strings ,offset ,octets))))))

(defun short-key (length)
  (logior (ash +short-string+ 8) length))

(defun name=-form (strings word name)
  "A form that is true when the tape word WORD is a string equal to
NAME, a string or a vector of bytes. STRINGS and WORD are variables."
  (let* ((octets (utf-8-octets name))
         (n (length octets))
         (offset (gensym "OFFSET")))
    (if (> n 255)
        `(string-word= ,strings ,word ,octets)
        `(and (= (ash ,word -48) ,(short-key n))
              (let ((,offset (string-offset ,word)))
                (declare (type offset ,offset) (ignorable ,offset))
                ,(octets=-form strings offset octets))))))

(defmacro name= (strings word name)
  "True when the tape word WORD is a string equal to the literal NAME."
  (let ((buffer (gensym "STRINGS")) (value (gensym "WORD")))
    `(let ((,buffer ,strings) (,value ,word))
       (declare (type octets ,buffer) (type word ,value)
                (ignorable ,buffer))
       ,(name=-form buffer value name))))

(defun find-member (words strings index name)
  "The index of the value of the first member of the object at INDEX
whose name has the UTF-8 bytes NAME, or NIL when there is none."
  (declare (type words words) (type octets strings name) (type index index))
  (do-members (word value words index)
    (when (string-word= strings word name) (return value))))

(defmacro find-constant-member (words strings index name)
  "The index of the value of the first member of the object at INDEX
that is named by the literal string NAME, or NIL when there is none."
  (let ((buffer (gensym "STRINGS")) (word (gensym "WORD"))
        (value (gensym "VALUE")))
    `(let ((,buffer ,strings))
       (declare (type octets ,buffer) (ignorable ,buffer))
       (do-members (,word ,value ,words ,index)
         (when (name= ,buffer ,word ,name) (return ,value))))))

(defun name-case-form (strings word clauses otherwise)
  "A form that dispatches on the string at the tape word WORD. CLAUSES
is a list of (NAMES . FORMS): the forms of the clause that lists the
string are evaluated and their value returned. For any other value the
forms OTHERWISE are evaluated. STRINGS and WORD are variables."
  (let ((done (gensym "DONE"))
        (offset (gensym "OFFSET"))
        (by-length (make-hash-table))
        (long '())
        (seen (make-hash-table :test 'equalp)))
    (loop for (names . forms) in clauses
          do (dolist (name names)
               (let ((octets (utf-8-octets name)))
                 (when (gethash octets seen)
                   (error "The name ~s occurs twice." name))
                 (setf (gethash octets seen) t)
                 (if (> (length octets) 255)
                     (push (cons octets forms) long)
                     (push (cons octets forms)
                           (gethash (length octets) by-length))))))
    `(block ,done
       (case (ash ,word -48)
         ,@(loop for length in (sort (loop for k being the hash-keys of by-length
                                           collect k)
                                     #'<)
                 collect
                 `(,(short-key length)
                   (let ((,offset (string-offset ,word)))
                     (declare (type offset ,offset) (ignorable ,offset))
                     (cond
                       ,@(loop for (octets . forms)
                                 in (reverse (gethash length by-length))
                               collect
                               `(,(octets=-form strings offset octets)
                                 (return-from ,done (progn ,@forms))))))))
         ,@(when long
             `((,(ash +long-string+ 8)
                (cond
                  ,@(loop for (octets . forms) in (reverse long)
                          collect
                          `((string-word= ,strings ,word ,octets)
                            (return-from ,done (progn ,@forms)))))))))
       ,@otherwise)))

(defmacro name-case ((strings word) &body clauses)
  "Dispatch on the string at the tape word WORD. A clause is
(NAME FORM*) or ((NAME*) FORM*) with literal names, or
(OTHERWISE FORM*) as the last clause for every other value."
  (let* ((buffer (gensym "STRINGS"))
         (value (gensym "WORD"))
         (last (first (last clauses)))
         (otherwise (when (member (first last) '(otherwise t))
                      (rest last)))
         (named (if (member (first last) '(otherwise t))
                    (butlast clauses)
                    clauses)))
    `(let ((,buffer ,strings) (,value ,word))
       (declare (type octets ,buffer) (type word ,value)
                (ignorable ,buffer))
       ,(name-case-form buffer value
                        (loop for (names . forms) in named
                              collect (cons (if (listp names) names (list names))
                                            forms))
                        otherwise))))
