;;; SPDX-FileCopyrightText: © 2023 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:schematicl-jsonschema)

(defun split-string (string separator)
  (loop with start = 0
        for end = (position separator string :start start)
        collect (subseq string start end)
        while end
        do (setf start (1+ end))))

(defun split-uri (uri)
  "The scheme, authority, path, query and fragment of URI. An absent
component is NIL; the path is always a string."
  (let ((length (length uri)) (position 0)
        scheme authority path query fragment)
    (flet ((next (characters start)
             (or (position-if (lambda (c) (find c characters)) uri :start start)
                 length)))
      (let ((colon (next ":/?#" 0)))
        (when (and (< 0 colon length)
                   (char= (char uri colon) #\:)
                   (alpha-char-p (char uri 0))
                   (every (lambda (c) (or (alphanumericp c) (find c "+-.")))
                          (subseq uri 0 colon)))
          (setf scheme (subseq uri 0 colon)
                position (1+ colon))))
      (when (and (<= (+ position 2) length)
                 (string= "//" uri :start2 position :end2 (+ position 2)))
        (let ((end (next "/?#" (+ position 2))))
          (setf authority (subseq uri (+ position 2) end)
                position end)))
      (let ((end (next "?#" position)))
        (setf path (subseq uri position end)
              position end))
      (when (and (< position length) (char= (char uri position) #\?))
        (let ((end (next "#" position)))
          (setf query (subseq uri (1+ position) end)
                position end)))
      (when (< position length)
        (setf fragment (subseq uri (1+ position)))))
    (values scheme authority path query fragment)))

(defun remove-dot-segments (path)
  (let* ((absolute (and (plusp (length path)) (char= (char path 0) #\/)))
         (segments (split-string (if absolute (subseq path 1) path) #\/))
         (output '())
         (trailing nil))
    (loop for (segment . more) on segments
          do (cond ((string= segment ".") (setf trailing (null more)))
                   ((string= segment "..")
                    (pop output)
                    (setf trailing (null more)))
                   (t (push segment output)
                      (setf trailing nil))))
    (format nil "~:[~;/~]~{~a~^/~}~:[~;/~]"
            absolute (reverse output) (and trailing output))))

(defun join-uri (scheme authority path query fragment)
  (with-output-to-string (out)
    (when scheme (format out "~a:" scheme))
    (when authority (format out "//~a" authority))
    (write-string path out)
    (when query (format out "?~a" query))
    (when fragment (format out "#~a" fragment))))

(defun resolve-uri (reference base)
  "The URI reference REFERENCE resolved against the URI BASE."
  (multiple-value-bind (scheme authority path query fragment)
      (split-uri reference)
    (multiple-value-bind (base-scheme base-authority base-path base-query)
        (split-uri base)
      (cond (scheme
             (join-uri scheme authority (remove-dot-segments path)
                       query fragment))
            (authority
             (join-uri base-scheme authority (remove-dot-segments path)
                       query fragment))
            ((string= path "")
             (join-uri base-scheme base-authority base-path
                       (or query base-query) fragment))
            ((char= (char path 0) #\/)
             (join-uri base-scheme base-authority (remove-dot-segments path)
                       query fragment))
            (t
             (let ((merged
                     (if (and base-authority (string= base-path ""))
                         (concatenate 'string "/" path)
                         (concatenate 'string
                                      (subseq base-path 0
                                              (1+ (or (position #\/ base-path
                                                                :from-end t)
                                                      -1)))
                                      path))))
               (join-uri base-scheme base-authority
                         (remove-dot-segments merged) query fragment)))))))

(defun split-fragment (uri)
  "URI without its fragment, and the fragment or NIL, as two values."
  (let ((hash (position #\# uri)))
    (if hash
        (values (subseq uri 0 hash) (subseq uri (1+ hash)))
        (values uri nil))))

(defun percent-decode (string)
  (if (find #\% string)
      (let ((octets (make-array (* 4 (length string))
                                :element-type '(unsigned-byte 8)
                                :fill-pointer 0)))
        (loop with i = 0
              while (< i (length string))
              do (let ((c (char string i)))
                   (cond ((and (char= c #\%) (<= (+ i 3) (length string))
                               (digit-char-p (char string (+ i 1)) 16)
                               (digit-char-p (char string (+ i 2)) 16))
                          (vector-push (parse-integer string :start (+ i 1)
                                                             :end (+ i 3)
                                                             :radix 16)
                                       octets)
                          (incf i 3))
                         (t (loop for octet across (sb-ext:string-to-octets
                                                    (string c)
                                                    :external-format :utf-8)
                                  do (vector-push octet octets))
                            (incf i)))))
        (sb-ext:octets-to-string
         (coerce octets '(simple-array (unsigned-byte 8) (*)))
         :external-format :utf-8))
      string))

(defun pointer-tokens (pointer)
  "The reference tokens of the JSON Pointer POINTER, a string that is
empty or starts with a slash."
  (flet ((unescape (token)
           (with-output-to-string (out)
             (loop with i = 0
                   while (< i (length token))
                   do (let ((c (char token i)))
                        (cond ((and (char= c #\~) (< (1+ i) (length token))
                                    (find (char token (1+ i)) "01"))
                               (write-char (if (char= (char token (1+ i)) #\0)
                                               #\~
                                               #\/)
                                           out)
                               (incf i 2))
                              (t (write-char c out)
                                 (incf i))))))))
    (if (string= pointer "")
        '()
        (mapcar #'unescape (rest (split-string pointer #\/))))))

(defun pointer-string (tokens)
  "The JSON Pointer with the reference tokens TOKENS."
  (with-output-to-string (out)
    (dolist (token tokens)
      (write-char #\/ out)
      (loop for c across token
            do (case c
                 (#\~ (write-string "~0" out))
                 (#\/ (write-string "~1" out))
                 (t (write-char c out)))))))
