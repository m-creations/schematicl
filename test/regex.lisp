;;; SPDX-FileCopyrightText: © 2023 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:schematicl-jsonschema/test)

(defparameter *general-categories*
  '(("Letter" . "L") ("Cased_Letter" . "LC") ("Uppercase_Letter" . "Lu")
    ("Lowercase_Letter" . "Ll") ("Titlecase_Letter" . "Lt")
    ("Modifier_Letter" . "Lm") ("Other_Letter" . "Lo") ("Mark" . "M")
    ("Combining_Mark" . "M") ("Nonspacing_Mark" . "Mn")
    ("Spacing_Mark" . "Mc") ("Enclosing_Mark" . "Me") ("Number" . "N")
    ("Decimal_Number" . "Nd") ("digit" . "Nd") ("Letter_Number" . "Nl")
    ("Other_Number" . "No") ("Punctuation" . "P") ("punct" . "P")
    ("Connector_Punctuation" . "Pc") ("Dash_Punctuation" . "Pd")
    ("Open_Punctuation" . "Ps") ("Close_Punctuation" . "Pe")
    ("Initial_Punctuation" . "Pi") ("Final_Punctuation" . "Pf")
    ("Other_Punctuation" . "Po") ("Symbol" . "S") ("Math_Symbol" . "Sm")
    ("Currency_Symbol" . "Sc") ("Modifier_Symbol" . "Sk")
    ("Other_Symbol" . "So") ("Separator" . "Z") ("Space_Separator" . "Zs")
    ("Line_Separator" . "Zl") ("Paragraph_Separator" . "Zp") ("Other" . "C")
    ("Control" . "Cc") ("cntrl" . "Cc") ("Format" . "Cf") ("Surrogate" . "Cs")
    ("Private_Use" . "Co") ("Unassigned" . "Cn")))

(defparameter *short-categories*
  '("L" "LC" "Lu" "Ll" "Lt" "Lm" "Lo" "M" "Mn" "Mc" "Me" "N" "Nd" "Nl" "No"
    "P" "Pc" "Pd" "Ps" "Pe" "Pi" "Pf" "Po" "S" "Sm" "Sc" "Sk" "So"
    "Z" "Zs" "Zl" "Zp" "C" "Cc" "Cf" "Cs" "Co" "Cn"))

(defun unicode-property (name)
  "A predicate on characters for the Unicode property NAME as written
between the braces of \\p{...}."
  (let* ((equals (position #\= name))
         (key (and equals (subseq name 0 equals)))
         (value (if equals (subseq name (1+ equals)) name)))
    (cond ((member key '("Script" "sc") :test #'string=)
           (lambda (character)
             (string-equal (remove #\_ value)
                           (remove #\- (symbol-name
                                        (sb-unicode:script character))))))
          ((or (null key) (member key '("General_Category" "gc")
                                  :test #'string=))
           (let ((category (or (cdr (assoc value *general-categories*
                                           :test #'string=))
                               (find value *short-categories* :test #'string=)
                               (error "Unknown Unicode property ~a." name))))
             (lambda (character)
               (let ((actual (symbol-name
                              (sb-unicode:general-category character))))
                 (cond ((string= category "LC")
                        (member actual '("LU" "LL" "LT") :test #'string=))
                       ((= 1 (length category))
                        (char-equal (char category 0) (char actual 0)))
                       (t (string-equal category actual)))))))
          (t (error "Unknown Unicode property ~a." name)))))

(defparameter *digit-items* '((:range #\0 #\9)))

(defparameter *word-items*
  '((:range #\a #\z) (:range #\A #\Z) (:range #\0 #\9) #\_))

(defparameter *space-items*
  (append (mapcar #'code-char
                  '(9 10 11 12 13 32 #xA0 #x1680 #x2028 #x2029 #x202F #x205F
                    #x3000 #xFEFF))
          (list (list :range (code-char #x2000) (code-char #x200A)))))

(defun translate-regex-tree (tree)
  "The cl-ppcre parse tree TREE with the constructs replaced whose
meaning in cl-ppcre differs from ECMA-262."
  (flet ((class-items (item)
           (case item
             (:digit-class *digit-items*)
             (:word-char-class *word-items*)
             (:whitespace-char-class *space-items*)
             (t (list item)))))
    (cond ((eq tree :end-anchor) :modeless-end-anchor-no-newline)
          ((eq tree :everything)
           (list :inverted-char-class #\Newline #\Return
                 (code-char #x2028) (code-char #x2029)))
          ((eq tree :digit-class) (cons :char-class *digit-items*))
          ((eq tree :non-digit-class) (cons :inverted-char-class *digit-items*))
          ((eq tree :word-char-class) (cons :char-class *word-items*))
          ((eq tree :non-word-char-class)
           (cons :inverted-char-class *word-items*))
          ((eq tree :whitespace-char-class) (cons :char-class *space-items*))
          ((eq tree :non-whitespace-char-class)
           (cons :inverted-char-class *space-items*))
          ((and (consp tree)
                (member (first tree) '(:char-class :inverted-char-class)))
           (let* ((negated-sets
                    (loop for item in (rest tree)
                          for set = (case item
                                      (:non-digit-class *digit-items*)
                                      (:non-word-char-class *word-items*)
                                      (:non-whitespace-char-class *space-items*))
                          when set collect set))
                  (members (mapcan (lambda (item)
                                     (copy-list (class-items item)))
                                   (remove-if (lambda (item)
                                                (member item
                                                        '(:non-digit-class
                                                          :non-word-char-class
                                                          :non-whitespace-char-class)))
                                              (rest tree)))))
             (if (null negated-sets)
                 (cons (first tree) members)
                 (let ((positive
                         `(:alternation
                           ,@(and members (list (cons :char-class members)))
                           ,@(loop for set in negated-sets
                                   collect (cons :inverted-char-class set)))))
                   (if (eq (first tree) :char-class)
                       positive
                       `(:sequence
                         (:negative-lookahead ,positive)
                         (:char-class (:range ,(code-char 0)
                                              ,(code-char #x10FFFF)))))))))
          ((consp tree) (mapcar #'translate-regex-tree tree))
          (t tree))))

(defun ecmascript-scanner (source)
  "A cl-ppcre scanner that searches for the ECMA-262 regular expression
SOURCE. Signals an error when the pattern is malformed."
  (let ((cl-ppcre:*property-resolver* #'unicode-property))
    ;; a tree that is a bare string would be parsed again as a pattern
    (cl-ppcre:create-scanner
     (list :sequence (translate-regex-tree (cl-ppcre:parse-string source))))))
