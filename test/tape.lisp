;;; SPDX-FileCopyrightText: © 2023 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:schematicl-jsonschema/test)

(defun tapes (json)
  "The tape of JSON with spare capacity and cut to size."
  (list (jaysimd:build-tape json)
        (jaysimd:document-tape
         (jaysimd:parse-document json :parser (jaysimd:make-parser)))))

(defmacro with-tapes ((words strings json) &body body)
  `(dolist (tape (tapes ,json))
     (let ((,words (jaysimd:tape-words tape))
           (,strings (jaysimd:tape-strings tape)))
       (declare (ignorable ,words ,strings))
       ,@body)))

(deftest test-type-tests ()
  (with-tapes (words strings
               "[null,true,false,1,-1,18446744073709551615,1.5,\"s\",[],{}]")
    (let ((seen '()))
      (tape:do-elements (element words 1)
        (let ((word (tape:word words element)))
          (push (list (tape:null-p word) (tape:true-p word) (tape:false-p word)
                      (tape:boolean-p word) (tape:number-p word)
                      (tape:string-p word) (tape:short-string-p word)
                      (tape:array-p word) (tape:object-p word))
                seen)))
      (is (equal '((t nil nil nil nil nil nil nil nil)
                   (nil t nil t nil nil nil nil nil)
                   (nil nil t t nil nil nil nil nil)
                   (nil nil nil nil t nil nil nil nil)
                   (nil nil nil nil t nil nil nil nil)
                   (nil nil nil nil t nil nil nil nil)
                   (nil nil nil nil t nil nil nil nil)
                   (nil nil nil nil nil t t nil nil)
                   (nil nil nil nil nil nil nil t nil)
                   (nil nil nil nil nil nil nil nil t))
                 (reverse seen))))))

(deftest test-walk ()
  (with-tapes (words strings
               "{\"a\":[1,[2,{\"x\":null}],\"s\"],\"b\":{},\"c\":2.5,\"d\":\"e\"}")
    (let ((members '()))
      (tape:do-members (name value words 1)
        (multiple-value-bind (start end) (tape:string-range strings name)
          (push (list (map 'string #'code-char (subseq strings start end))
                      (code-char (tape:tag (tape:word words value))))
                members)))
      (is (equal '(("a" #\[) ("b" #\{) ("c" #\d) ("d" #\s))
                 (reverse members))))
    (is (= 4 (tape:container-count (tape:word words 1))))
    (is (= 3 (tape:container-count (tape:word words 3))))
    (let ((count 0))
      (tape:do-elements (element words 3) (incf count))
      (is (= 3 count)))
    ;; an early exit
    (is (eq :found (tape:do-members (name value words 1)
                     (when (tape:name= strings name "b") (return :found)))))))

(defun long-string-tag-p (length)
  (let ((tape (jaysimd:build-tape
               (format nil "\"~a\"" (make-string length :initial-element #\a)))))
    (= tape:+long-string+ (tape:tag (aref (jaysimd:tape-words tape) 1)))))

(deftest test-string-layouts ()
  (is (not (long-string-tag-p 255)))
  (is (long-string-tag-p 256))
  (dolist (length '(0 1 255 256 1000))
    (with-tapes (words strings
                 (format nil "[\"~a\"]" (make-string length :initial-element #\b)))
      (multiple-value-bind (start end)
          (tape:string-range strings (tape:word words 2))
        (is (= length (- end start)))
        (is (every (lambda (byte) (= byte (char-code #\b)))
                   (subseq strings start end)))))))

(defun random-name (length)
  (let ((name (make-string length)))
    (dotimes (i length name)
      (setf (char name i) (code-char (+ 97 (random 26)))))))

(defun near-misses (name)
  "NAME itself, NAME with each single character changed, one shorter,
one longer."
  (let ((candidates (list name (concatenate 'string name "a"))))
    (when (plusp (length name))
      (push (subseq name 1) candidates)
      (push (subseq name 0 (1- (length name))) candidates))
    (dotimes (i (length name) candidates)
      (let ((copy (copy-seq name)))
        (setf (char copy i) (if (char= (char name i) #\z) #\y #\z))
        (push copy candidates)))))

(deftest test-name= ()
  (let ((*random-state* (sb-ext:seed-random-state 11))
        (compared 0))
    (dolist (length (append (loop for n from 0 to 70 collect n)
                            '(254 255 256 300)))
      (let* ((name (random-name length))
             (octets (tape:utf-8-octets name))
             (form `(lambda (strings word)
                      (declare (type tape:octets strings) (type tape:word word))
                      (tape:name= strings word ,name)))
             (fast (tape:compile-validator form))
             (checked (compile-checked form)))
        (dolist (candidate (near-misses name))
          ;; the candidate as the last string of the buffer and followed
          ;; by another one
          (dolist (json (list (format nil "[\"~a\"]" candidate)
                              (format nil "[\"~a\",\"next\"]" candidate)))
            (with-tapes (words strings json)
              (let* ((word (tape:word words 2))
                     (expected (tape:string-word= strings word octets)))
                (incf compared)
                (is (eq expected (string= name candidate)))
                (is (eq expected (funcall fast strings word)))
                (is (eq expected (funcall checked strings word)))))))
        ;; a value that is no string
        (with-tapes (words strings "[17]")
          (is (not (funcall checked strings (tape:word words 2)))))))
    (is (> compared 5000))))

(deftest test-name=-utf-8 ()
  (with-tapes (words strings "[\"gr\\u00fc\\u00dfe\",\"grüße\",\"grusse\"]")
    (let ((matches '()))
      (tape:do-elements (element words 1)
        (push (tape:name= strings (tape:word words element) "grüße") matches))
      (is (equal '(t t nil) (reverse matches))))))

(deftest test-name-case ()
  (let* ((names (append '("" "a" "b" "id" "kids" "name" "nama" "values"
                          "active" "activf" "abcdefgh" "abcdefgi"
                          "abcdefghijklmnopq")
                        (list (make-string 300 :initial-element #\x)
                              (make-string 300 :initial-element #\y))))
         (form `(lambda (strings word)
                  (declare (type tape:octets strings) (type tape:word word))
                  ,(tape:name-case-form
                    'strings 'word
                    (loop for name in names
                          for i from 0
                          collect `((,name) ,i))
                    '(-1))))
         (fast (tape:compile-validator form))
         (checked (compile-checked form)))
    (loop for name in names
          for i from 0
          do (with-tapes (words strings (format nil "[\"~a\"]" name))
               (is (= i (funcall fast strings (tape:word words 2))))
               (is (= i (funcall checked strings (tape:word words 2))))))
    (dolist (other (list "c" "ie" "namf" "value" "valuesx" "abcdefgj"
                         (make-string 300 :initial-element #\z)
                         (make-string 301 :initial-element #\x)))
      (with-tapes (words strings (format nil "[\"~a\"]" other))
        (is (= -1 (funcall fast strings (tape:word words 2))))
        (is (= -1 (funcall checked strings (tape:word words 2))))))
    (with-tapes (words strings "[null]")
      (is (= -1 (funcall checked strings (tape:word words 2)))))))

(deftest test-name-case-macro ()
  (with-tapes (words strings "[\"one\",\"two\",\"three\",\"four\"]")
    (let ((seen '()))
      (tape:do-elements (element words 1)
        (push (tape:name-case (strings (tape:word words element))
                ("one" 1)
                (("two" "three") 23)
                (otherwise 0))
              seen))
      (is (equal '(1 23 23 0) (reverse seen))))))

(deftest test-checked-load ()
  ;; the checked variant must refuse a load that leaves the buffer
  (let ((load (compile-checked
               '(lambda (strings offset)
                 (declare (type tape:octets strings) (type tape:offset offset))
                 (tape:load-64 strings offset))))
        (buffer (make-array 12 :element-type '(unsigned-byte 8)
                               :initial-element 1)))
    (is (= #x0101010101010101 (funcall load buffer 4)))
    (signals error (funcall load buffer 5))))

(deftest test-find-member ()
  (let ((long (make-string 300 :initial-element #\k)))
    (with-tapes (words strings
                 (format nil "{\"a\":1,\"bé\":[2,3],\"a\":4,\"~a\":\"x\",\"\":null}"
                         long))
      (flet ((signed (index) (and index (tape:signed-value words index))))
        (is (eql 1 (signed (tape:find-constant-member words strings 1 "a"))))
        (is (eql 1 (signed (tape:find-member words strings 1
                                             (tape:utf-8-octets "a")))))
        (is (null (tape:find-constant-member words strings 1 "b")))
        (is (null (tape:find-member words strings 1 (tape:utf-8-octets "b"))))
        (let ((index (tape:find-constant-member words strings 1 "bé")))
          (is (tape:array-p (tape:word words index)))
          (is (eql index (tape:find-member words strings 1
                                           (tape:utf-8-octets "bé")))))
        (let ((index (tape:find-member words strings 1
                                       (tape:utf-8-octets long))))
          (is (string= "x" (tape:string-value strings
                                              (tape:word words index)))))
        (is (tape:null-p
             (tape:word words
                        (tape:find-constant-member words strings 1 ""))))))
    (with-tapes (words strings "{}")
      (is (null (tape:find-constant-member words strings 1 "a"))))))

(deftest test-find-member-allocates-nothing ()
  (let ((long (make-string 300 :initial-element #\k)))
    (with-tapes (words strings
                 (format nil "{\"a\":1,\"b\":2,\"~a\":3,\"d\":4}" long))
      (dolist (name (list "d" long "missing"))
        (let ((octets (tape:utf-8-octets name))
              (before (sb-ext:get-bytes-consed)))
          (dotimes (i 10000)
            (tape:find-member words strings 1 octets))
          ;; 16 bytes per compared name would be 480000 and more
          (is (< (- (sb-ext:get-bytes-consed) before) 10000)
              "find-member allocates for ~a" (subseq name 0 1)))))))

(deftest test-string-value ()
  (dolist (string (list "" "a" "é日😀" (make-string 400 :initial-element #\é)))
    (with-tapes (words strings (format nil "[\"~a\"]" string))
      (is (string= string (tape:string-value strings (tape:word words 2))))))
  (with-tapes (words strings "[\"a\\n\\u00e9\"]")
    (is (string= (format nil "a~%é")
                 (tape:string-value strings (tape:word words 2))))))
