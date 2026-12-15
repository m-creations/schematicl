;;; SPDX-FileCopyrightText: © 2023 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:schematicl-ucum)

(define-condition ucum-error (error)
  ((message :initarg :message :reader ucum-error-message
            :documentation "What is wrong, as a string.")
   (source :initarg :source :initform nil :reader ucum-error-source
           :documentation "The unit string, or NIL."))
  (:documentation "A string is no UCUM term, or its units do not permit the operation.")
  (:report (lambda (condition stream)
             (format stream "~A~@[ (in ~S)~]"
                     (ucum-error-message condition)
                     (ucum-error-source condition)))))

(defun ucum-error (source format-control &rest arguments)
  (error 'ucum-error :source source
                     :message (apply #'format nil format-control arguments)))

(defstruct (unit-atom (:constructor %make-unit-atom))
  code ci-code name
  metric-p special-p arbitrary-p base-p
  dimension property                    ; base units only: "L", "length"
  definition-value definition-unit
  function-name function-value function-unit
  ;; (factor . dimension-alist), memoised by engine.lisp
  (canonical nil))

(defstruct (unit-prefix (:constructor %make-unit-prefix (code ci-code name
                                                         factor)))
  code ci-code name factor)

(defvar *atoms* (make-hash-table :test 'equal))

(defvar *prefixes* '())

(defun %build-registry ()
  (clrhash *atoms*)
  (loop for (code ci-code name dimension property) in +base-units+
        do (setf (gethash code *atoms*)
                 (%make-unit-atom :code code :ci-code ci-code :name name
                                  :metric-p t :base-p t :dimension dimension
                                  :property property)))
  (loop for (code ci-code name metric-p special-p arbitrary-p
             definition-value definition-unit
             function-name function-value function-unit) in +atoms+
        do (setf (gethash code *atoms*)
                 (%make-unit-atom :code code :ci-code ci-code :name name
                                  :metric-p metric-p :special-p special-p
                                  :arbitrary-p arbitrary-p
                                  :definition-value definition-value
                                  :definition-unit definition-unit
                                  :function-name function-name
                                  :function-value function-value
                                  :function-unit function-unit)))
  (setf *prefixes*
        (sort (loop for (code ci-code name factor) in +prefixes+
                    collect (%make-unit-prefix code ci-code name factor))
              #'> :key (lambda (prefix) (length (unit-prefix-code prefix))))))

(%build-registry)

(defun essence-version ()
  "The version and the revision date of the UCUM essence table."
  (values +essence-version+ +essence-revision-date+))

(defun resolve-symbol (code)
  (let ((atom (gethash code *atoms*)))
    (if atom
        (values atom nil)
        (loop with length = (length code)
              for prefix in *prefixes*
              for prefix-length = (length (unit-prefix-code prefix))
              when (and (> length prefix-length)
                        (string= (unit-prefix-code prefix) code
                                 :end2 prefix-length))
                do (let ((atom (gethash (subseq code prefix-length) *atoms*)))
                     (when (and atom (unit-atom-metric-p atom))
                       (return (values atom prefix))))))))

(defstruct (unit-term (:constructor %make-unit-term (components source)))
  "A parsed UCUM term."
  components                            ; UNIT-COMPONENT, in source order
  source)

(defstruct (unit-component (:constructor make-unit-component
                               (operator kind value &key (exponent 1)
                                                         prefix annotation)))
  operator                              ; :multiply or :divide
  kind                                  ; :atom :factor :annotation
  value                                 ; UNIT-ATOM, or an integer factor
  prefix                                ; UNIT-PREFIX or NIL
  (exponent 1)
  annotation)

(defun flip (operator)
  (if (eq operator :multiply) :divide :multiply))

(defun ascii-letter-p (character)
  (or (char<= #\a character #\z) (char<= #\A character #\Z)))

(defun atom-character-p (character)
  (or (ascii-letter-p character) (find character "%'_!#")))

(defun read-term (source start end)
  (let ((i start) (components '()))
    (labels ((peek (&optional (ahead 0))
               (when (< (+ i ahead) end) (char source (+ i ahead))))
             (digitp (character)
               (and character (char<= #\0 character #\9)))
             (read-digits ()
               (let ((from i))
                 (loop while (digitp (peek)) do (incf i))
                 (parse-integer source :start from :end i)))
             (read-annotation ()
               (when (eql (peek) #\{)
                 (incf i)
                 (let ((from i))
                   (loop for character = (peek)
                         do (cond ((null character)
                                   (ucum-error source "unterminated annotation"))
                                  ((char= character #\})
                                   (incf i)
                                   (return (subseq source from (1- i))))
                                  ((or (char< character (code-char 33))
                                       (char> character (code-char 126))
                                       (char= character #\{))
                                   (ucum-error
                                    source
                                    "~:[a brace~;the character ~:*~C~] is not ~
allowed inside an annotation" character))
                                  (t (incf i)))))))
             (read-exponent ()
               (let ((sign (case (peek) (#\+ (incf i) 1) (#\- (incf i) -1))))
                 (cond ((digitp (peek)) (* (or sign 1) (read-digits)))
                       (sign (ucum-error source "an exponent sign with no ~
digits after it"))
                       (t 1))))
             (read-symbol ()
               (let ((from i))
                 (loop for character = (peek)
                       do (cond ((null character) (return))
                                ((char= character #\[)
                                 (let ((close (position #\] source :start i
                                                                   :end end)))
                                   (unless close
                                     (ucum-error source "unterminated ["))
                                   (setf i (1+ close))))
                                ((atom-character-p character) (incf i))
                                (t (return))))
                 (subseq source from i)))
             (read-component (operator)
               (cond
                 ((eql (peek) #\()
                  (incf i)
                  (multiple-value-bind (inner next)
                      (read-term source i end)
                    (unless (eql (when (< next end) (char source next)) #\))
                      (ucum-error source "unclosed ("))
                    (setf i (1+ next))
                    ;; a parenthesised group is inlined: dividing by it
                    ;; divides by each of its components
                    (dolist (component inner)
                      (push (if (eq operator :divide)
                                (let ((copy (copy-unit-component component)))
                                  (setf (unit-component-operator copy)
                                        (flip (unit-component-operator
                                               component)))
                                  copy)
                                component)
                            components))))
                 ((eql (peek) #\{)
                  (let ((text (read-annotation)))
                    (push (make-unit-component operator :annotation nil
                                               :annotation text)
                          components)))
                 ((digitp (peek))
                  (let ((digits (read-digits)))
                    (if (member (peek) '(#\* #\^))
                        ;; `10*` and `10^` are atoms whose codes begin
                        ;; with digits; nothing else does
                        (let* ((code (format nil "~D~C" digits (peek)))
                               (atom (progn (incf i) (gethash code *atoms*))))
                          (unless atom
                            (ucum-error source "~A is not a unit" code))
                          (push (make-unit-component
                                 operator :atom atom
                                 :exponent (read-exponent)
                                 :annotation (read-annotation))
                                components))
                        (push (make-unit-component operator :factor digits
                                                   :annotation
                                                   (read-annotation))
                              components))))
                 (t
                  (let ((code (read-symbol)))
                    (when (zerop (length code))
                      (ucum-error source "~:[the term ends where a unit was ~
expected~;~:*~C cannot start a unit~]" (peek)))
                    (multiple-value-bind (atom prefix) (resolve-symbol code)
                      (unless atom
                        (ucum-error source "~A is not a unit" code))
                      (push (make-unit-component operator :atom atom
                                                 :prefix prefix
                                                 :exponent (read-exponent)
                                                 :annotation (read-annotation))
                            components)))))))
      (when (< i end)
        (read-component (if (eql (peek) #\/) (progn (incf i) :divide) :multiply))
        (loop while (and (< i end) (member (peek) '(#\. #\/)))
              do (let ((operator (if (char= (peek) #\/) :divide :multiply)))
                   (incf i)
                   (when (>= i end)
                     (ucum-error source "~C is not followed by a unit"
                                 (if (eq operator :divide) #\/ #\.)))
                   (read-component operator))))
      (values (nreverse components) i))))

(defun %parse-unit (source)
  (multiple-value-bind (components next) (read-term source 0 (length source))
    (when (< next (length source))
      (ucum-error source "~C where an operator was expected"
                  (char source next)))
    (%make-unit-term components source)))

(defvar *parse-cache* (make-hash-table :test 'equal #+sbcl :synchronized #+sbcl t))

(defparameter +parse-cache-limit+ 10000)

(defun parse-unit (source)
  "The UNIT-TERM for the string SOURCE, or a UCUM-ERROR."
  (let ((cached (gethash source *parse-cache*)))
    (cond ((unit-term-p cached) cached)
          (cached (error cached))
          (t (let ((parsed (handler-case (%parse-unit source)
                             (ucum-error (condition) condition))))
               (when (>= (hash-table-count *parse-cache*) +parse-cache-limit+)
                 (clrhash *parse-cache*))
               (setf (gethash source *parse-cache*) parsed)
               (if (unit-term-p parsed) parsed (error parsed)))))))

(defun validate-unit (source)
  "True when SOURCE is a UCUM term; otherwise NIL and the reason."
  (handler-case (progn (parse-unit source) (values t nil))
    (ucum-error (condition) (values nil (ucum-error-message condition)))))
