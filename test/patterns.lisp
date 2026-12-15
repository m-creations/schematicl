;;; SPDX-FileCopyrightText: © 2023 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:schematicl-jsonschema/test)

(defparameter *simple-patterns*
  '("X_" "x" "foo" "type" "^v" "^á" "á" "aá$" "^foo" "^bar$" "^[a-m]" "^a*$"
    "^a+$" "a*" "a+" "aaa*" "[0-9]{2,}" "^[A-Za-z_][-A-Za-z0-9._]*$"
    "^[A-Za-z][-A-Za-z0-9.:_]*$" "^[a-z]+$" "^[a-z]{2,4}$" "^\\d+$" "\\d\\d"
    "^\\w*x$" "^a?b$" "^ab?$" "b$" "^[ab]{3}" "[ab]{3}$" "^a[b-c]*a$" "^$" ""
    "^a{2}b{1,2}$" "a\\.b" "^[.\\-a]+$" "^[a\\]]+$" "^a{0}$" "^x[ab]?$"
    "^[0-9a-fA-F]{2}$" "^é[a-z]*$" "^[abcxyz159_-]+$"
    ;; runs with one separator between them, and a group that only wraps
    "^[a-z]+( [a-z]+)*$" "^[a-z]+(?:[ _][a-z]+)*$" "^(?:[a-z]+)$"
    "^(?:a{2}b?)$" "^(?:(?:\\d+))$"))

(defparameter *refused-patterns*
  '("f.o" "^.*bar$" "(a)" "a|b" "^[^#]*#?$" "^\\p{Letter}+$" "a*?" "a++"
    "\\bfoo" "^a*a$x" "a$b" "^a*b*$" "[á]" "á+" "a{2,1}" "\\s" "a{" "^a*b+c$"
    "[a" "\\" "^(?:a|b)$" "^(?:a)(?:b)$" "^[a-z]+( [a-z]+)*" "^[a-z]+([a-z][a-z]+)*$"
    "^[a-z]+( [a-z]*)*$" "^[a-z]+( [a-z]+)+$" "^\\S{1,3}$" "\\S+" "^x\\S*$"))

(defun pattern-subjects ()
  (let ((subjects (list "" "a" "aa" "aaa" "b" "ab" "ba" "abb" "aab" "bar"
                        "foo" "food" "xfoo" "v" "vv" "X_" "aX_b" "type" "x"
                        "á" "áb" "aá" "bá" "é" "éab" "éÉ" "07" "a7" "123"
                        "abc" "abca" "acba" "a.b" "axb" "a]a" ".-a" "A_b-c.d"
                        "9a" "_a" "ff" "fg" "0F" "ab_" "xa" "xb" "xab" "a-1_z"
                        "a b" "a  b" " a" "a " "ab cd ef" "ab_cd e" "a b "
                        " " "a á" "aab" "aa"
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
                 (scanner (ecmascript-scanner source)))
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

(defparameter *engine-patterns*
  '("^[ \\r\\n\\t\\S]+$"
    "^([0-9]([0-9]([0-9][1-9]|[1-9]0)|[1-9]00)|[1-9]000)(-(0[1-9]|1[0-2])(-(0[1-9]|[1-2][0-9]|3[0-1])(T([01][0-9]|2[0-3]):[0-5][0-9]:([0-5][0-9]|60)(\\.[0-9]+)?(Z|(\\+|-)((0[0-9]|1[0-3]):[0-5][0-9]|14:00)))?)?)?$"
    "^\\S*$"
    "^([0-9]([0-9]([0-9][1-9]|[1-9]0)|[1-9]00)|[1-9]000)(-(0[1-9]|1[0-2])(-(0[1-9]|[1-2][0-9]|3[0-1]))?)?$"
    "^([01][0-9]|2[0-3]):[0-5][0-9]:([0-5][0-9]|60)(\\.[0-9]+)?$"
    "^[^\\s]+(\\s[^\\s]+)*$"
    "^(\\s*([0-9a-zA-Z\\+/=]){4}\\s*)+$"
    "^urn:oid:[0-2](\\.(0|[1-9][0-9]*))+$"
    "^urn:uuid:[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12}$"
    "^-?(0|[1-9][0-9]*)(\\.[0-9]+)?([eE][+-]?[0-9]+)?$"
    "^true|false$" "^[0]|([1-9][0-9]*)$"
    "f.o" "f.*o" "^.*bar$" "^[^#]*#?$" "^(a|b)c?$" "a.b" "(a|b)c" "^a*b+c$"
    "^\\s+x" "[\\s,]+" "a\\sb" "a$" "(a|b)b$" "^\\p{Letter}+$" "\\p{Lu}"
    "[^\\S]" "[a-z\\S]" "^\\W$" "^[\\d-]+$"
    "^(?:\\S*)$" "^(?:[^\\s]+(\\s[^\\s]+)*)$" "^[^\\s]+(?:\\s[^\\s]+)*$"
    "^\\D+$" "^\\W*$" "^[^a-c]*$" "^[^a-c\\s]{2,}$" "^\\s*$" "^\\S{1,3}$"
    "^[\\w.]+(\\s[\\w.]+)*$" "^(?:a|b)$" "^(?:a)(?:b)$"
    ;; decided by plain code where the automaton is too large
    "^a{0,9999}$"))

(defparameter *engine-refused*
  '("a*?" "a++" "\\bfoo" "(?=a)b" "(?!a)b" "(a)\\1" "(^a)" "^\\p{Script=Greek}+$"
    "\\p{Nonsense}" "(" "[" "a{2,1}" "(a|b){0,9999}c{0,9999}$"))

(defun engine-subjects ()
  (append (pattern-subjects)
          (list "2015-02-07T13:28:17-05:00" "2015-02-07" "2015" "2015-13-01"
                "1974-12-25T14:35:45Z" "13:28:17" "13:28:17.239" "25:00:00"
                "a b" "a  b" " a" "a " "official" "http://hl7.org/fhir"
                "urn:oid:1.2.36.146.595.217.0.1" "urn:oid:3.1"
                "urn:uuid:c757873d-ec9a-4326-a141-556f43239520"
                "urn:uuid:C757873D-ec9a-4326-a141-556f43239520"
                "QUJD" "QUJD REVG" "QUJ" "-12.5e3" "007" "0.5" "f.o" "foo" "fo"
                "fxxo" "bar" "xbar" "a#" "a#b" "ac" "bc" "cc" "aabbc" "abc"
                "true" "false" "truex" "xfalse" "xtruex" "0" "10" "x10" "A" "É"
                (format nil "a~cb" (code-char #xA0))
                (format nil "a~cb" (code-char #x2028))
                (format nil "a~cb" #\Tab) (format nil "a~cb" (code-char 11))
                (format nil "  x") (format nil "~c~cx" (code-char #xA0) #\Tab)
                (format nil "f~co" #\Return) (format nil "f~co" #\Newline)
                "a b c" "a b  c" "a b " "é è" "é  è" " é" "é " "日本" "ab"
                (string (code-char #xA0)) (string (code-char #x3000))
                (format nil "a~cb c" (code-char #xA0))
                (format nil "a b~c" (code-char #x2029))
                (format nil "é~c~cè" (code-char #xA0) (code-char #xA0))
                "a,b" "日本 語")))

(deftest test-engine-patterns ()
  (let ((compared 0) (matched 0))
    (dolist (source *engine-patterns*)
      (let* ((pattern (tape:compile-pattern source))
             (scanner (ecmascript-scanner source))
             (test (tape:compile-validator
                    `(lambda (strings start end)
                       (declare (type tape:octets strings)
                                (type tape:offset start end))
                       ,(tape:pattern-form pattern 'strings 'start 'end)))))
        (dolist (subject (engine-subjects))
          (let* ((octets (tape:utf-8-octets subject))
                 (padded (concatenate 'tape:octets (tape:utf-8-octets "za")
                                      octets (tape:utf-8-octets "az")))
                 (expected (and (cl-ppcre:scan scanner subject) t)))
            (incf compared)
            (when expected (incf matched))
            (is (eq expected (and (funcall test octets 0 (length octets)) t))
                "~a on ~s" source subject)
            (is (eq expected
                    (and (funcall test padded 2 (+ 2 (length octets))) t))
                "~a on ~s inside a buffer" source subject)
            (is (eq expected
                    (tape:pattern-matches-p pattern padded
                                            :start 2
                                            :end (+ 2 (length octets))))
                "~a on the bytes of ~s" source subject)
            (is (eq expected (tape:pattern-matches-p pattern subject))
                "~a on the string ~s" source subject)))))
    (is (> compared 10000))
    (is (> matched 800))))

(deftest test-patterns-with-classes-beyond-ascii ()
  ;; plain code for ASCII strings, the engine for the rest
  (dolist (source '("^[ \\r\\n\\t\\S]+$" "^\\S*$" "^[^\\s]+(\\s[^\\s]+)*$"
                    "^(?:\\S*)$" "^\\D+$" "^[^a-c]*$"))
    (let ((simple (tape:parse-simple-pattern source)))
      (is simple "~a" source)
      (when simple
        (is (null (tape:simple-pattern-form simple 'strings 'start 'end)))
        (is (tape:simple-pattern-form simple 'strings 'start 'end
                                      '(other)))
        (is (not (tape:pattern-single-byte-p
                  (tape:compile-pattern source))))))))

(deftest test-engine-refusals ()
  (dolist (source *engine-refused*)
    (signals tape:pattern-refused (tape:compile-pattern source)))
  ;; a second engine takes what the built-in matchers refuse
  (let* ((tape:*second-pattern-engine*
           (lambda (source)
             (when (string= source "(a)\\1")
               (lambda (octets start end)
                 (search (tape:utf-8-octets "aa") octets
                         :start2 start :end2 end)))))
         (pattern (tape:compile-pattern "(a)\\1")))
    (is (tape:pattern-matches-p pattern "baab"))
    (is (not (tape:pattern-matches-p pattern "abab")))
    (is (funcall (tape:compile-validator
                  `(lambda (strings start end)
                     (declare (type tape:octets strings)
                              (type tape:offset start end))
                     ,(tape:pattern-form pattern 'strings 'start 'end)))
                 (tape:utf-8-octets "baab") 0 4))
    (signals tape:pattern-refused (tape:compile-pattern "(b)\\1"))))
