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

(defparameter *ecma-white-space*
  (append (mapcar #'code-char
                  '(9 10 11 12 13 32 #xA0 #x1680 #x2028 #x2029 #x202F #x205F
                    #x3000 #xFEFF))
          (loop for code from #x2000 to #x200A collect (code-char code)))
  "The characters that \\s matches in ECMA-262.")

(defun class-text (characters &key negated)
  "The text of a character class with the members CHARACTERS."
  (with-output-to-string (out)
    (write-char #\[ out)
    (when negated (write-char #\^ out))
    (dolist (character characters)
      (case character
        (#\Newline (write-string "\\n" out))
        (#\Return (write-string "\\r" out))
        (#\Tab (write-string "\\t" out))
        ((#\] #\\ #\^ #\-) (write-char #\\ out) (write-char character out))
        (t (write-char character out))))
    (write-char #\] out)))

(defun rewrite-class (body)
  "The text of a class equivalent to the class with the text BODY
between its brackets, with \\s and \\S expanded; NIL when it cannot be
expressed."
  (let* ((negated (and (plusp (length body)) (char= (char body 0) #\^)))
         (items (if negated (subseq body 1) body))
         (white (search "\\s" items))
         (non-white (search "\\S" items)))
    (cond ((and (null white) (null non-white))
           (format nil "[~a]" body))
          (non-white
           ;; a positive class of single characters and \S: all but the
           ;; white space it does not name
           (let ((named '()) (position 0))
             (when (or negated white) (return-from rewrite-class nil))
             (loop while (< position (length items))
                   do (let ((character (char items position)))
                        (cond ((char/= character #\\)
                               (when (char= character #\-)
                                 (return-from rewrite-class nil))
                               (push character named)
                               (incf position))
                              (t
                               (let ((escaped (char items (1+ position))))
                                 (case escaped
                                   (#\S)
                                   (#\n (push #\Newline named))
                                   (#\r (push #\Return named))
                                   (#\t (push #\Tab named))
                                   (#\f (push (code-char 12) named))
                                   (#\v (push (code-char 11) named))
                                   (t (return-from rewrite-class nil))))
                               (incf position 2)))))
             (let ((excluded (set-difference *ecma-white-space* named)))
               (and excluded (class-text excluded :negated t)))))
          (t
           (let ((expansion (class-text *ecma-white-space*)))
             (with-output-to-string (out)
               (write-char #\[ out)
               (when negated (write-char #\^ out))
               (loop with position = 0
                     while (< position (length items))
                     do (cond ((and (char= (char items position) #\\)
                                    (< (1+ position) (length items))
                                    (char= (char items (1+ position)) #\s))
                               (write-string expansion out
                                             :start 1
                                             :end (1- (length expansion)))
                               (incf position 2))
                              ((char= (char items position) #\\)
                               (write-string items out :start position
                                                       :end (+ position 2))
                               (incf position 2))
                              (t (write-char (char items position) out)
                                 (incf position))))
               (write-char #\] out)))))))

(defun rewrite-for-byte-engine (source)
  "SOURCE, an ECMA-262 regular expression, in the syntax and with the
meaning of the byte engine, and whether it was anchored at the start
and at the end, as three values; NIL when it cannot be rewritten."
  (let* ((length (length source))
         (start-anchored (and (plusp length) (char= (char source 0) #\^)))
         (end-anchored
           (and (plusp length)
                (char= (char source (1- length)) #\$)
                ;; an even number of backslashes before it
                (evenp (loop for i downfrom (- length 2) to 0
                             while (char= (char source i) #\\)
                             count t))))
         (position (if start-anchored 1 0))
         (end (if end-anchored (1- length) length))
         (depth 0))
    (values
     (with-output-to-string (out)
       (loop while (< position end)
             do (let ((character (char source position)))
                  (case character
                    (#\\
                     (when (>= (1+ position) end)
                       (return-from rewrite-for-byte-engine nil))
                     (let ((escaped (char source (1+ position))))
                       (case escaped
                         (#\s (write-string (class-text *ecma-white-space*) out))
                         (#\S (write-string (class-text *ecma-white-space*
                                                        :negated t)
                                            out))
                         (t (write-char character out)
                            (write-char escaped out))))
                     (incf position 2))
                    (#\[
                     (let ((close (loop for i from (+ position 2) below end
                                        do (cond ((char= (char source i) #\\)
                                                  (incf i))
                                                 ((char= (char source i) #\])
                                                  (return i))))))
                       (unless close
                         (return-from rewrite-for-byte-engine nil))
                       (let ((class (rewrite-class
                                     (subseq source (1+ position) close))))
                         (unless class
                           (return-from rewrite-for-byte-engine nil))
                         (write-string class out))
                       (setf position (1+ close))))
                    (#\.
                     (write-string (class-text (list #\Newline #\Return
                                                     (code-char #x2028)
                                                     (code-char #x2029))
                                               :negated t)
                                   out)
                     (incf position))
                    (t
                     (case character
                       (#\( (incf depth))
                       (#\) (decf depth))
                       (#\| (when (and (zerop depth)
                                       (or start-anchored end-anchored))
                              (return-from rewrite-for-byte-engine nil))))
                     (write-char character out)
                     (incf position))))))
     start-anchored
     end-anchored)))

(defun byte-engine-form (source strings start end)
  "A form that is true when the UTF-8 bytes of the buffer STRINGS
between START and END contain a match of the ECMA-262 regular
expression SOURCE, decided by the byte engine; NIL when the engine does
not take the pattern."
  (multiple-value-bind (rewritten start-anchored end-anchored)
      (rewrite-for-byte-engine source)
    (when (and rewritten (or start-anchored (not end-anchored)))
      (let ((pattern (handler-case (trex:pattern rewritten :native t)
                       (error () nil))))
        (when pattern
          `(and (,(cond (end-anchored 'trex:fullmatch-p)
                        (start-anchored 'trex:match-length)
                        (t 'trex:match-start))
                 ,pattern ,strings :start ,start :end ,end)
                t))))))

(defun pattern-form (source strings start end)
  "A form that is true when the UTF-8 bytes of the buffer STRINGS
between START and END contain a match of the ECMA-262 regular
expression SOURCE, as plain code or through the byte engine; NIL when
neither takes the pattern. STRINGS, START and END are variables."
  (or (let ((simple (parse-simple-pattern source)))
        (and simple (simple-pattern-form simple strings start end)))
      (byte-engine-form source strings start end)))
