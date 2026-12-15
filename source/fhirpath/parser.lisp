;;; SPDX-FileCopyrightText: © 2024 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:schematicl-fhirpath)

(defstruct (token (:constructor make-token (kind value)))
  kind value)                           ; kinds: :ident :delim-ident :string
                                        ; :number :datetime :special :env
                                        ; :punct :eof

(defun tokenize (source)
  (let ((tokens '()) (i 0) (n (length source)))
    (labels ((peek (&optional (ahead 0))
               (when (< (+ i ahead) n) (char source (+ i ahead))))
             (ident-start-p (c) (or (alpha-char-p c) (char= c #\_)))
             (ident-char-p (c) (or (alphanumericp c) (char= c #\_)))
             (read-ident ()
               (let ((start i))
                 (loop while (and (peek) (ident-char-p (peek))) do (incf i))
                 (subseq source start i)))
             (read-delimited (close)
               (incf i)                 ; opening delimiter
               (with-output-to-string (out)
                 (loop for c = (peek)
                       do (cond ((null c) (fp-fail "unterminated ~C" close))
                                ((char= c close) (incf i) (return))
                                ((char= c #\\) (incf i)
                                 (let ((escape (peek)))
                                   (incf i)
                                   (write-char
                                    (case escape
                                      (#\n #\Newline) (#\r #\Return)
                                      (#\t #\Tab) (#\f #\Page)
                                      (#\` #\`) (#\' #\') (#\" #\")
                                      (#\\ #\\) (#\/ #\/)
                                      (#\u (let ((code
                                                   ;; four hexadecimal
                                                   ;; digits; PARSE-INTEGER
                                                   ;; alone takes a sign
                                                   (and (<= (+ i 4) (length source))
                                                        (every (lambda (char)
                                                                 (digit-char-p char 16))
                                                               (subseq source i (+ i 4)))
                                                        (parse-integer
                                                         source :start i
                                                         :end (+ i 4)
                                                         :radix 16))))
                                             (unless code
                                               (fp-fail "bad escape \\u"))
                                             (incf i 4)
                                             (code-char code)))
                                      (t (fp-fail "bad escape \\~A" escape)))
                                    out)))
                                (t (incf i) (write-char c out)))))))
      (loop
        (let ((c (peek)))
          (cond
            ((null c) (push (make-token :eof nil) tokens) (return))
            ((member c '(#\Space #\Tab #\Newline #\Return)) (incf i))
            ((and (char= c #\/) (eql (peek 1) #\/))
             (loop until (or (null (peek)) (char= (peek) #\Newline))
                   do (incf i)))
            ((and (char= c #\/) (eql (peek 1) #\*))
             (incf i 2)
             (loop until (and (eql (peek) #\*) (eql (peek 1) #\/))
                   do (if (peek) (incf i) (fp-fail "unterminated comment")))
             (incf i 2))
            ((digit-char-p c)
             (let ((start i))
               (loop while (and (peek) (digit-char-p (peek))) do (incf i))
               (if (and (eql (peek) #\.) (peek 1) (digit-char-p (peek 1)))
                   (progn
                     (incf i)
                     (loop while (and (peek) (digit-char-p (peek)))
                           do (incf i))
                     (push (make-token :number
                                       (multiple-value-bind (value precision)
                                           (parse-decimal-rational
                                            (subseq source start i))
                                         (make-fp-decimal value precision)))
                           tokens))
                   (push (make-token :number
                                     (parse-integer source :start start
                                                           :end i))
                         tokens))))
            ((char= c #\@)
             (incf i)
             (let ((start i))
               (loop while (and (peek)
                                (or (digit-char-p (peek))
                                    (member (peek) '(#\- #\: #\T #\+ #\Z))
                                    ;; a dot only continues the literal
                                    ;; when digits follow (milliseconds),
                                    ;; not when an invocation follows
                                    (and (char= (peek) #\.)
                                         (peek 1)
                                         (digit-char-p (peek 1)))))
                     do (incf i))
               (push (make-token :datetime
                                 (parse-temporal (subseq source start i)))
                     tokens)))
            ((char= c #\')
             (push (make-token :string (read-delimited #\')) tokens))
            ((char= c #\`)
             (push (make-token :ident (read-delimited #\`)) tokens))
            ((char= c #\$)
             (incf i)
             (push (make-token :special (read-ident)) tokens))
            ((char= c #\%)
             (incf i)
             (push (make-token
                    :env (cond ((eql (peek) #\') (read-delimited #\'))
                               ((eql (peek) #\`) (read-delimited #\`))
                               (t (read-ident))))
                   tokens))
            ((ident-start-p c)
             (push (make-token :ident (read-ident)) tokens))
            ((member c '(#\( #\) #\[ #\] #\{ #\} #\. #\, #\* #\/ #\+ #\-
                         #\| #\&))
             (incf i)
             (push (make-token :punct (string c)) tokens))
            ((char= c #\<)
             (incf i)
             (push (make-token :punct (if (eql (peek) #\=)
                                          (progn (incf i) "<=")
                                          "<"))
                   tokens))
            ((char= c #\>)
             (incf i)
             (push (make-token :punct (if (eql (peek) #\=)
                                          (progn (incf i) ">=")
                                          ">"))
                   tokens))
            ((char= c #\=)
             (incf i) (push (make-token :punct "=") tokens))
            ((char= c #\~)
             (incf i) (push (make-token :punct "~") tokens))
            ((char= c #\!)
             (incf i)
             (cond ((eql (peek) #\=) (incf i)
                    (push (make-token :punct "!=") tokens))
                   ((eql (peek) #\~) (incf i)
                    (push (make-token :punct "!~") tokens))
                   (t (fp-fail "unexpected !"))))
            (t (fp-fail "unexpected character ~C" c))))))
    (nreverse tokens)))

(defvar *tokens*)

(defun current () (first *tokens*))
(defun advance () (pop *tokens*))
(defun punctp (text &optional (token (current)))
  (and (eq (token-kind token) :punct) (string= (token-value token) text)))
(defun identp (text &optional (token (current)))
  (and (eq (token-kind token) :ident) (string= (token-value token) text)))
(defun expect-punct (text)
  (unless (punctp text) (fp-fail "expected ~A" text))
  (advance))

(defparameter +duration-units+
  '("year" "years" "month" "months" "week" "weeks" "day" "days"
    "hour" "hours" "minute" "minutes" "second" "seconds"
    "millisecond" "milliseconds"))

(defun infix-binding-power (token)
  (cond ((eq (token-kind token) :punct)
         (let ((text (token-value token)))
           (cond ((string= text "*") (values 90 '*))
                 ((string= text "/") (values 90 '/))
                 ((string= text "+") (values 80 '+))
                 ((string= text "-") (values 80 '-))
                 ((string= text "&") (values 80 '&))
                 ((string= text "|") (values 60 '\|))
                 ((string= text "<") (values 50 '<))
                 ((string= text ">") (values 50 '>))
                 ((string= text "<=") (values 50 '<=))
                 ((string= text ">=") (values 50 '>=))
                 ((string= text "=") (values 40 '=))
                 ((string= text "~") (values 40 '~))
                 ((string= text "!=") (values 40 '!=))
                 ((string= text "!~") (values 40 '!~)))))
        ((eq (token-kind token) :ident)
         (let ((text (token-value token)))
           (cond ((string= text "div") (values 90 'div))
                 ((string= text "mod") (values 90 'mod))
                 ((string= text "is") (values 70 'is))
                 ((string= text "as") (values 70 'as))
                 ((string= text "in") (values 35 'in))
                 ((string= text "contains") (values 35 'contains-op))
                 ((string= text "and") (values 30 'and))
                 ((string= text "xor") (values 20 'xor))
                 ((string= text "or") (values 20 'or))
                 ((string= text "implies") (values 10 'implies)))))))

(defun parse (source)
  "The syntax tree of the FHIRPath expression SOURCE."
  (let ((*tokens* (tokenize source)))
    (let ((ast (parse-expression 0)))
      (unless (eq (token-kind (current)) :eof)
        (fp-fail "trailing input at ~S" (token-value (current))))
      ast)))

(defun parse-expression (min-bp)
  (let ((left (parse-postfix (parse-primary))))
    (loop
      (multiple-value-bind (bp op) (infix-binding-power (current))
        (unless (and bp (>= bp min-bp)) (return left))
        (advance)
        (case op
          ((is as)
           (setf left (list (if (eq op 'is) :is :as) left
                            (parse-type-name))))
          (t
           (let ((right (parse-postfix (parse-primary))))
             (setf left
                   (parse-postfix-loop
                    (list :op op left
                          (parse-rest-of-binary right (1+ bp))))))))))))

(defun parse-rest-of-binary (left min-bp)
  ;; continue binding tighter operators onto the right operand
  (loop
    (multiple-value-bind (bp op) (infix-binding-power (current))
      (unless (and bp (>= bp min-bp)) (return left))
      (advance)
      (case op
        ((is as)
         (setf left (list (if (eq op 'is) :is :as) left (parse-type-name))))
        (t
         (let ((right (parse-postfix (parse-primary))))
           (setf left (list :op op left
                            (parse-rest-of-binary right (1+ bp))))))))))

(defun parse-postfix-loop (ast) (parse-postfix ast))

(defun parse-type-name ()
  (let ((token (current)))
    (unless (eq (token-kind token) :ident)
      (fp-fail "expected type name"))
    (advance)
    (let ((name (token-value token)))
      (loop while (and (punctp ".")
                       (eq (token-kind (second *tokens*)) :ident))
            do (advance)
               (setf name (concatenate 'string name "."
                                       (token-value (advance)))))
      name)))

(defun parse-primary ()
  (let ((token (current)))
    (case (token-kind token)
      (:number
       (advance)
       ;; quantity literal: number followed by a duration keyword or a
       ;; UCUM string
       (cond ((and (eq (token-kind (current)) :ident)
                   (member (token-value (current)) +duration-units+
                           :test #'string=)
                   ;; not an operator position: 'in'/'div' etc. never
                   ;; collide with duration units
                   t)
              (let ((unit (token-value (advance)))
                    (number (token-value token)))
                (list :lit (make-quantity
                            (if (fp-decimal-p number)
                                (fp-decimal-value number)
                                number)
                            unit
                            (if (fp-decimal-p number)
                                (fp-decimal-precision number)
                                0)))))
             ((eq (token-kind (current)) :string)
              (let ((unit (token-value (advance)))
                    (number (token-value token)))
                (list :lit (make-quantity
                            (if (fp-decimal-p number)
                                (fp-decimal-value number)
                                number)
                            unit
                            (if (fp-decimal-p number)
                                (fp-decimal-precision number)
                                0)))))
             (t (list :lit (token-value token)))))
      (:string (advance) (list :lit (token-value token)))
      (:datetime (advance) (list :lit (token-value token)))
      (:special
       (advance)
       (let ((name (token-value token)))
         (cond ((string= name "this") (list :this))
               ((string= name "index") (list :index-var))
               ((string= name "total") (list :total))
               (t (fp-fail "unknown special $~A" name)))))
      (:env (advance) (list :env (token-value token)))
      (:punct
       (let ((text (token-value token)))
         (cond ((string= text "(")
                (advance)
                (prog1 (parse-expression 0) (expect-punct ")")))
               ((string= text "{")
                (advance)
                (expect-punct "}")
                (list :empty))
               ((string= text "-")
                (advance)
                (list :neg (parse-postfix (parse-primary))))
               ((string= text "+")
                (advance)
                (list :pos (parse-postfix (parse-primary))))
               (t (fp-fail "unexpected ~A" text)))))
      (:ident
       (advance)
       (let ((name (token-value token)))
         (cond ((string= name "true") (list :lit t))
               ((string= name "false") (list :lit nil))
               ((punctp "(")
                (list* :call :context name (parse-arguments)))
               (t (list :root name)))))
      (t (fp-fail "unexpected token ~S" (token-value token))))))

(defun parse-arguments ()
  (expect-punct "(")
  (if (punctp ")")
      (progn (advance) '())
      (loop collect (parse-expression 0)
            while (punctp ",")
            do (advance)
            finally (expect-punct ")"))))

(defun parse-postfix (ast)
  (loop
    (cond ((punctp ".")
           (advance)
           (let ((token (current)))
             (unless (eq (token-kind token) :ident)
               (fp-fail "expected member name after ."))
             (advance)
             (let ((name (token-value token)))
               (setf ast (if (punctp "(")
                             (list* :call ast name (parse-arguments))
                             (list :path ast name))))))
          ((punctp "[")
           (advance)
           (let ((index (parse-expression 0)))
             (expect-punct "]")
             (setf ast (list :index ast index))))
          (t (return ast)))))
