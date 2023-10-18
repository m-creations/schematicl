;;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:schematicl-jsonschema/test)

(defparameter *simple-patterns*
  '("X_" "x" "foo" "type" "^v" "^á" "á" "aá$" "^foo" "^bar$" "^[a-m]" "^a*$"
    "^a+$" "a*" "a+" "aaa*" "[0-9]{2,}" "^[A-Za-z_][-A-Za-z0-9._]*$"
    "^[A-Za-z][-A-Za-z0-9.:_]*$" "^[a-z]+$" "^[a-z]{2,4}$" "^\\d+$" "\\d\\d"
    "^\\w*x$" "^a?b$" "^ab?$" "b$" "^[ab]{3}" "[ab]{3}$" "^a[b-c]*a$" "^$" ""
    "^a{2}b{1,2}$" "a\\.b" "^[.\\-a]+$" "^[a\\]]+$" "^a{0}$" "^x[ab]?$"
    "^[0-9a-fA-F]{2}$" "^é[a-z]*$" "^[abcxyz159_-]+$"))

(defparameter *refused-patterns*
  '("f.o" "^.*bar$" "(a)" "a|b" "^[^#]*#?$" "^\\p{Letter}+$" "a*?" "a++"
    "\\bfoo" "^a*a$x" "a$b" "^a*b*$" "[á]" "á+" "a{2,1}" "\\s" "a{" "^a*b+c$"
    "[a" "\\"))

(defun pattern-subjects ()
  (let ((subjects (list "" "a" "aa" "aaa" "b" "ab" "ba" "abb" "aab" "bar"
                        "foo" "food" "xfoo" "v" "vv" "X_" "aX_b" "type" "x"
                        "á" "áb" "aá" "bá" "é" "éab" "éÉ" "07" "a7" "123"
                        "abc" "abca" "acba" "a.b" "axb" "a]a" ".-a" "A_b-c.d"
                        "9a" "_a" "ff" "fg" "0F" "ab_" "xa" "xb" "xab" "a-1_z"
                        (format nil "a~%") (format nil "~%a") (string #\Return)
                        "日本" "a日" "😀")))
    (let ((*random-state* (sb-ext:seed-random-state 17)))
      (dotimes (i 300)
        (push (let ((string (make-string (random 7))))
                (dotimes (j (length string) string)
                  (setf (char string j) (char "aabbcxz_.-0159Aá" (random 16)))))
              subjects)))
    subjects))

(deftest test-simple-patterns ()
  (let ((compared 0))
    (dolist (source *simple-patterns*)
      (let ((pattern (tape:parse-simple-pattern source)))
        (is pattern)
        (when pattern
          (let* ((form (tape:simple-pattern-form pattern 'strings 'start 'end))
                 (scanner (jsonschema::ecmascript-scanner source)))
            (is form)
            (dolist (variant '(:fast :checked))
              (let ((test (tape:compile-validator
                           `(lambda (strings start end)
                              (declare (type tape:octets strings)
                                       (type tape:offset start end)
                                       (ignorable strings start end))
                              ,form)
                           :variant variant)))
                (dolist (subject (pattern-subjects))
                  (let* ((octets (tape:utf-8-octets subject))
                         ;; the subject inside a larger buffer, and alone
                         (padded (concatenate 'tape:octets
                                              (tape:utf-8-octets "za")
                                              octets
                                              (tape:utf-8-octets "az")))
                         (expected (and (cl-ppcre:scan scanner subject) t)))
                    (incf compared)
                    (is (eq expected
                            (and (funcall test octets 0 (length octets)) t)))
                    (is (eq expected
                            (and (funcall test padded 2
                                          (+ 2 (length octets)))
                                 t)))))))))))
    (is (> compared 20000))))

(deftest test-refused-patterns ()
  (dolist (source *refused-patterns*)
    (let ((pattern (tape:parse-simple-pattern source)))
      (is (or (null pattern)
              (null (tape:simple-pattern-form pattern 'strings 'start 'end)))))))
