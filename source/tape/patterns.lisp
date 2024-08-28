;;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:schematicl-tape)

(defstruct (simple-pattern (:copier nil))
  "A regular expression of the simple kind: a sequence of ELEMENTS,
each a list (SET MINIMUM MAXIMUM) of a bit vector of 256 bytes and the
bounds of its repetition, MAXIMUM being NIL when there is none."
  (start-anchored nil)
  (end-anchored nil)
  (elements '()))

(defun byte-set (&rest members)
  "A set of the bytes MEMBERS; a member is a byte, a character or a cons
of the first and last character of a range."
  (let ((set (make-array 256 :element-type 'bit :initial-element 0)))
    (dolist (member members set)
      (etypecase member
        (integer (setf (sbit set member) 1))
        (character (setf (sbit set (char-code member)) 1))
        (cons (loop for code from (char-code (car member))
                      to (char-code (cdr member))
                    do (setf (sbit set code) 1)))))))

(defun parse-simple-pattern (source)
  "The SIMPLE-PATTERN for the ECMA-262 regular expression SOURCE, or NIL
when the expression is not of the simple kind."
  (let ((position 0)
        (length (length source))
        (pattern (make-simple-pattern))
        (elements '()))
    (labels ((give-up ()
               (return-from parse-simple-pattern nil))
             (peek ()
               (and (< position length) (char source position)))
             (next ()
               (if (< position length)
                   (prog1 (char source position) (incf position))
                   (give-up)))
             (ascii (character)
               (if (< (char-code character) 128) character (give-up)))
             (escape ()
               ;; after a backslash: a set, or a literal character
               (let ((character (next)))
                 (case character
                   (#\d (byte-set '(#\0 . #\9)))
                   (#\w (byte-set '(#\a . #\z) '(#\A . #\Z) '(#\0 . #\9) #\_))
                   (#\t #\Tab)
                   (#\n #\Newline)
                   (#\r #\Return)
                   (t (if (find character "\\.^$|?*+()[]{}/-")
                          character
                          (give-up))))))
             (class ()
               ;; after the opening bracket
               (let ((set (byte-set)) (first t))
                 (when (eql (peek) #\^) (give-up))
                 (loop
                   (let ((character (next)))
                     (cond ((and (char= character #\]) (not first))
                            (return set))
                           ((char= character #\[) (give-up))
                           (t
                            (let ((low (if (char= character #\\)
                                           (escape)
                                           character)))
                              (cond ((bit-vector-p low)
                                     (setf set (bit-ior set low)))
                                    ((and (eql (peek) #\-)
                                          (< (1+ position) length)
                                          (char/= (char source (1+ position))
                                                  #\]))
                                     (next)
                                     (let ((high (let ((c (next)))
                                                   (if (char= c #\\)
                                                       (escape)
                                                       c))))
                                       (unless (and (characterp high)
                                                    (char<= (ascii low)
                                                            (ascii high)))
                                         (give-up))
                                       (setf set (bit-ior set
                                                          (byte-set
                                                           (cons low high))))))
                                    (t (setf (sbit set (char-code (ascii low)))
                                             1))))))
                     (setf first nil)))))
             (number ()
               (let ((start position))
                 (loop while (and (peek) (digit-char-p (peek)))
                       do (incf position))
                 (if (or (= start position) (> (- position start) 4))
                     (give-up)
                     (parse-integer source :start start :end position))))
             (quantifier ()
               ;; the bounds that follow an atom, as two values
               (multiple-value-prog1
                   (case (peek)
                     (#\* (next) (values 0 nil))
                     (#\+ (next) (values 1 nil))
                     (#\? (next) (values 0 1))
                     (#\{ (next)
                      (let ((minimum (number)))
                        (case (next)
                          (#\} (values minimum minimum))
                          (#\, (if (eql (peek) #\})
                                   (progn (next) (values minimum nil))
                                   (let ((maximum (number)))
                                     (unless (and (char= (next) #\})
                                                  (<= minimum maximum))
                                       (give-up))
                                     (values minimum maximum))))
                          (t (give-up)))))
                     (t (values 1 1)))
                 ;; a lazy or possessive suffix
                 (when (find (peek) "?+") (give-up)))))
      (when (eql (peek) #\^)
        (next)
        (setf (simple-pattern-start-anchored pattern) t))
      (loop while (< position length)
            do (let ((character (next)))
                 (case character
                   (#\$ (if (= position length)
                            (setf (simple-pattern-end-anchored pattern) t)
                            (give-up)))
                   ((#\. #\( #\) #\| #\* #\+ #\? #\{ #\} #\^ #\]) (give-up))
                   (t
                    (let ((atom (case character
                                  (#\[ (class))
                                  (#\\ (escape))
                                  (t character))))
                      (multiple-value-bind (minimum maximum) (quantifier)
                        (cond ((bit-vector-p atom)
                               (push (list atom minimum maximum) elements))
                              ((< (char-code atom) 128)
                               (push (list (byte-set atom) minimum maximum)
                                     elements))
                              ((and (= minimum 1) (eql maximum 1))
                               (loop for octet across
                                              (sb-ext:string-to-octets
                                               (string atom)
                                               :external-format :utf-8)
                                     do (push (list (byte-set octet) 1 1)
                                              elements)))
                              (t (give-up)))))))))
      (setf (simple-pattern-elements pattern) (nreverse elements))
      pattern)))

(defparameter *fixed-pattern-limit* 64
  "The longest fixed sequence of sets that is expanded into plain code.")

(defun set-runs (set)
  "The runs of consecutive members of SET as a list of (LOW . HIGH)."
  (let ((runs '()) (start nil))
    (dotimes (byte 257 (nreverse runs))
      (let ((member (and (< byte 256) (= 1 (sbit set byte)))))
        (cond ((and member (null start)) (setf start byte))
              ((and (not member) start)
               (push (cons start (1- byte)) runs)
               (setf start nil)))))))

(defun byte-test-form (set byte)
  "A form that is true when the value of the variable BYTE is in SET."
  (let ((runs (set-runs set)))
    (flet ((run-test (run)
             (if (= (car run) (cdr run))
                 `(= ,byte ,(car run))
                 `(<= ,(car run) ,byte ,(cdr run)))))
      (cond ((null runs) nil)
            ((<= (length runs) 3) `(or ,@(mapcar #'run-test runs)))
            (t `(= 1 (sbit ,set ,byte)))))))

(defun fixed-sets (elements)
  "The sets of ELEMENTS, each repeated by its count, when every count is
fixed and the total is within the limit; otherwise :VARIABLE."
  (let ((sets '()))
    (loop for (set minimum maximum) in elements
          do (if (and (eql minimum maximum)
                      (<= (+ (length sets) minimum) *fixed-pattern-limit*))
                 (dotimes (i minimum) (push set sets))
                 (return-from fixed-sets :variable)))
    (nreverse sets)))

(defun sets-test-forms (sets strings base)
  "Forms that test the bytes of STRINGS from the offset form BASE on
against SETS, one byte each."
  (loop for set in sets
        for i from 0
        collect (let ((byte (gensym "BYTE")))
                  `(let ((,byte (load-8 ,strings (+ ,base ,i))))
                     ,(byte-test-form set byte)))))

(defun simple-pattern-form (pattern strings start end)
  "A form that is true when the UTF-8 bytes of the buffer STRINGS
between START and END contain a match of the SIMPLE-PATTERN PATTERN;
NIL when the pattern is not of a shape that plain code decides.
STRINGS, START and END are variables."
  (let ((start-anchored (simple-pattern-start-anchored pattern))
        (end-anchored (simple-pattern-end-anchored pattern))
        (elements (copy-list (simple-pattern-elements pattern))))
    (flet ((reduce-open-end (element)
             ;; a repetition next to an end without anchor needs only
             ;; its minimum
             (list (first element) (second element) (second element))))
      (when (and elements (not end-anchored))
        (setf (first (last elements))
              (reduce-open-end (first (last elements)))))
      (when (and elements (not start-anchored))
        (setf (first elements) (reduce-open-end (first elements)))))
    (let ((sets (fixed-sets elements))
          (offset (gensym "OFFSET")))
      (cond
        ((listp sets)
         (let ((count (length sets)))
           (cond ((and start-anchored end-anchored)
                  `(and (= (- ,end ,start) ,count)
                        ,@(sets-test-forms sets strings start)))
                 (start-anchored
                  `(and (>= (- ,end ,start) ,count)
                        ,@(sets-test-forms sets strings start)))
                 (end-anchored
                  `(and (>= (- ,end ,start) ,count)
                        ,@(sets-test-forms sets strings `(- ,end ,count))))
                 ((zerop count) t)
                 (t `(and (>= (- ,end ,start) ,count)
                          (loop for ,offset of-type offset
                                  from ,start to (- ,end ,count)
                                thereis (and ,@(sets-test-forms sets strings
                                                                offset))))))))
        ((and start-anchored end-anchored)
         (let* ((run (position-if-not (lambda (element)
                                        (eql (second element) (third element)))
                                      elements))
                (before (fixed-sets (subseq elements 0 run)))
                (after (fixed-sets (subseq elements (1+ run)))))
           (when (and (listp before) (listp after))
             (destructuring-bind (set minimum maximum) (nth run elements)
               (let ((fixed (+ (length before) (length after)))
                     (byte (gensym "BYTE")))
                 `(and (>= (- ,end ,start) ,(+ fixed minimum))
                       ,@(when maximum
                           `((<= (- ,end ,start) ,(+ fixed maximum))))
                       ,@(sets-test-forms before strings start)
                       ,@(sets-test-forms after strings
                                          `(- ,end ,(length after)))
                       (loop for ,offset of-type offset
                               from (+ ,start ,(length before))
                               below (- ,end ,(length after))
                             always (let ((,byte (load-8 ,strings ,offset)))
                                      ,(byte-test-form set byte)))))))))
        (t nil)))))

(define-condition pattern-refused (error)
  ((source :initarg :source :reader pattern-refused-source)
   (reason :initarg :reason :reader pattern-refused-reason))
  (:report (lambda (condition stream)
             (format stream "The pattern ~s cannot be matched: ~a"
                     (pattern-refused-source condition)
                     (pattern-refused-reason condition))))
  (:documentation "Signalled by COMPILE-PATTERN for a regular expression
that is malformed or that no matcher decides in linear time."))

(setf (documentation 'pattern-refused-source 'function)
      "The source of the refused pattern."
      (documentation 'pattern-refused-reason 'function)
      "Why the pattern was refused, as a string.")

(defvar *second-pattern-engine* nil
  "NIL, or a function that is called with the source of a pattern which
the built-in matchers refuse. It returns a function of a vector of
bytes and the start and end of a range in it that is true when the
range contains a match, or NIL to refuse the pattern as well.")

(defstruct (pattern (:constructor %make-pattern (source engine function simple))
                    (:copier nil))
  "A compiled regular expression; see COMPILE-PATTERN."
  source
  engine     ; the pattern of the byte engine, or NIL
  function   ; when ENGINE is NIL: bytes, start, end -> true for a match
  simple)    ; the SIMPLE-PATTERN with a plain form, or NIL

(setf (documentation 'pattern-source 'function)
      "The source of the compiled pattern, a string."
      (documentation 'pattern-p 'function)
      "True for a pattern made by COMPILE-PATTERN.")

(defun compile-pattern (source)
  "The compiled pattern for SOURCE, a regular expression in the dialect
of ECMA-262 with its Unicode flag. A pattern is found anywhere in its
subject unless it carries anchors. Signals PATTERN-REFUSED when SOURCE
is malformed or cannot be matched in time linear in the subject and
*SECOND-PATTERN-ENGINE* does not take it either."
  (let ((simple (let ((simple (parse-simple-pattern source)))
                  (and simple
                       (simple-pattern-form simple 'strings 'start 'end)
                       simple))))
    (handler-case
        (%make-pattern source (trex:pattern source :syntax :ecma-262) nil
                       simple)
      (error (condition)
        (let ((function
                (or (and simple
                         (not (typep condition 'trex:regex-syntax-error))
                         (compile-validator
                          `(lambda (strings start end)
                             (declare (type octets strings)
                                      (type offset start end)
                                      (ignorable strings start end)
                                      (optimize (speed 3) (safety 0)))
                             ,(simple-pattern-form simple 'strings 'start
                                                   'end))))
                    (and *second-pattern-engine*
                         (funcall *second-pattern-engine* source)))))
          (if function
              (%make-pattern source nil function nil)
              (error 'pattern-refused :source source
                                      :reason (princ-to-string condition))))))))

(defun pattern-matches-p (pattern subject &key (start 0) end)
  "True when PATTERN, made by COMPILE-PATTERN, matches in SUBJECT
between START and END. SUBJECT is a vector of UTF-8 bytes, which is
matched in place without allocation, or a string."
  (let ((engine (pattern-engine pattern)))
    (if engine
        (trex:matches-p engine subject :start start :end end)
        (multiple-value-bind (octets start end)
            (etypecase subject
              (octets (values subject start (or end (length subject))))
              (string (let ((octets (utf-8-octets (subseq subject start end))))
                        (values octets 0 (length octets)))))
          (and (funcall (the function (pattern-function pattern))
                        octets start end)
               t)))))

(defun pattern-single-byte-p (pattern)
  "True when PATTERN matches only strings of ASCII characters, so that
a string it matches has as many characters as bytes. NIL also where
that is not known."
  (let ((simple (pattern-simple pattern)))
    (and simple
         (simple-pattern-start-anchored simple)
         (simple-pattern-end-anchored simple)
         (loop for (set) in (simple-pattern-elements simple)
               never (find 1 set :start 128)))))

(defparameter *native-pattern-limit* 2000
  "The largest transition table for which the native tier of the byte
engine is requested.")

(defun pattern-form (pattern strings start end)
  "A form that is true when the UTF-8 bytes of the buffer STRINGS
between START and END contain a match of PATTERN, made by
COMPILE-PATTERN. STRINGS, START and END are variables. The form holds
no object that a compiled file cannot hold: where it needs a matcher,
it builds it from the source of the pattern when the form is loaded."
  (let ((simple (pattern-simple pattern))
        (engine (pattern-engine pattern))
        (source (pattern-source pattern)))
    (cond (simple (simple-pattern-form simple strings start end))
          (engine
           (let ((arguments
                   `(,source :syntax :ecma-262
                             ,@(when (<= (trex:pattern-size engine)
                                         *native-pattern-limit*)
                                 '(:native t)))))
             ;; now, and not only inside the compilation of the form,
             ;; whose settings the engine's own compilation would inherit
             (apply #'trex:pattern arguments)
             `(trex:matches-p (load-time-value (trex:pattern ,@arguments) t)
                              ,strings :start ,start :end ,end)))
          (t `(and (funcall (the function
                                 (load-time-value
                                  (pattern-function (compile-pattern ,source))
                                  t))
                            ,strings ,start ,end)
                   t)))))
