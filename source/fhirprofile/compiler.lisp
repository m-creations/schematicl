;;; SPDX-FileCopyrightText: © 2024 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:schematicl-fhirprofile)

(defvar *cprofiles* '())

(defun tighter-maximum (left right)
  (cond ((null left) right)
        ((null right) left)
        ((equal left "*") right)
        ((equal right "*") left)
        (t (if (<= (parse-integer left) (parse-integer right)) left right))))

(defun path-overlays (ppaths)
  (loop for ppath in ppaths
        append (loop for profile in *cprofiles*
                     for overlay = (gethash ppath (profile-overlays profile))
                     when overlay collect overlay)))

(defun path-slicings (ppaths)
  (loop for ppath in ppaths
        append (loop for profile in *cprofiles*
                     for slicing = (gethash ppath (profile-slicings profile))
                     when slicing collect slicing)))
;; The shared-context registry (one per model and invariants flag,
;; living in MODEL-SHARED-CONTEXTS): a walker no loaded profile
;; constrains below is profile-independent, so its expensive COMPILE
;; runs once per model. What is cached is the MAKER (lambda (sfns
;; pfns) walker): every validator builds its own snapshot vectors and
;; funcalls the makers into them, so each validator's closures see a
;; complete, consistent universe even as later validators grow the
;; registry. Measured before this cache: ~10 s and ~40 COMPILEs per
;; validator, 90% of them the same datatype walkers every time.
;;
;; PFNS holds this validator's profile-specialised walkers, one per
;; (context, profile paths in force) pair. Shared bodies never
;; reference it. See SPECIALIZED-INDEX.
(defstruct (shared-contexts (:constructor %make-shared-contexts))
  (lock (sb-thread:make-mutex :name "schematicl-shared-contexts"))
  (indices (make-hash-table :test 'equal))  ; context -> stable index
  (makers (make-hash-table :test 'equal))   ; context -> (lambda (sfns) walker)
  (count 0))

(defun shared-registry (model invariants)
  ;; a lost race here builds a second registry for the flag; each
  ;; validator is internally consistent either way, the duplicate
  ;; only wastes compiles
  (let ((table (fhirpath:model-shared-contexts model)))
    (or (gethash invariants table)
        (setf (gethash invariants table) (%make-shared-contexts)))))

(defvar *cshared*)                      ; the registry of this compile
(defvar *code-cache* nil)               ; the code cache of this compile, or NIL
(defvar *csworklist*)                   ; contexts allocated, body pending
(defvar *ctouched*)                     ; ppath -> T when a profile key extends it
(defvar *cspecial*)                     ; (context . ppaths) -> index, this validator
(defvar *cspworklist*)                  ; (index context ppaths), body pending
(defvar *conformance-trace* nil)

(defvar *validation-root* 1)

(defun trace-fail (context detail)
  (when *conformance-trace*
    (format *trace-output* "~&conformance fail: ~A ~A~%" context detail))
  nil)

(defun compile-conformance-validator (type &key profile profiles
                                             (model (error "MODEL is required"))
                                             (invariants t) cache)
  "A compiled validator of the tape for TYPE and its profiles; CACHE is from OPEN-CODE-CACHE."
  (unless (fhirpath:known-context-p model type)
    (error "unknown resource type ~A" type))
  (let* ((*cmodel* model)
         (*code-cache* cache)
         (*cprofiles* (append (when profile (list profile)) profiles))
         (*cinvariants* invariants)
         (*cshared* (shared-registry model invariants))
         (*csworklist* '())
         (*ctouched* (touched-paths))
         (*cspecial* (make-hash-table :test 'equal))
         (*cspworklist* '())
         (special-makers (make-hash-table)))
    (sb-thread:with-recursive-lock ((shared-contexts-lock *cshared*))
      (let* ((root-ppaths (when (profile-touches-p type) (list type)))
             ;; generating the bodies (specialised first, since those
             ;; discover both kinds) fills both worklists
             (root-index (if root-ppaths
                             (specialized-index type root-ppaths)
                             (shared-context-index type))))
        (loop while (or *cspworklist* *csworklist*)
              do (loop while *cspworklist*
                       do (destructuring-bind (index context ppaths)
                              (pop *cspworklist*)
                            (setf (gethash index special-makers)
                                  (%compile-context-maker
                                   (compile-context-body context ppaths)))))
                 (loop while *csworklist*
                       do (let ((context (pop *csworklist*)))
                            (setf (gethash context
                                           (shared-contexts-makers *cshared*))
                                  (%compile-context-maker
                                   (compile-context-body context nil))))))
        (let ((sfns (make-array (shared-contexts-count *cshared*)))
              (pfns (make-array (hash-table-count *cspecial*)))
              (makers (shared-contexts-makers *cshared*)))
          (maphash (lambda (context index)
                     (setf (svref sfns index)
                           (funcall (the function (gethash context makers))
                                    sfns pfns)))
                   (shared-contexts-indices *cshared*))
          (maphash (lambda (index maker)
                     (setf (svref pfns index)
                           (funcall (the function maker) sfns pfns)))
                   special-makers)
          (let ((root-fn (if root-ppaths
                             (svref pfns root-index)
                             (svref sfns root-index))))
        ;; Resource-root invariants (dom-*, bdl-*, org-1, obs-6, …) are
        ;; part of the context body, see ROOT-INVARIANT-FORMS: the
        ;; interpreted walker evaluates the same keys at the same focus
        ;; (VALIDATE-ROOT-CONSTRAINTS), so the two tiers decide a bare
        ;; Organization violating org-1 alike.
        (let ((root-check (root-check-form type))
              ;; a profile constraining another resource type cannot
              ;; be satisfied at all — decided once, at compile time
              (base-mismatch (notevery (lambda (profile)
                                         (equal (profile-base profile) type))
                                       *cprofiles*)))
          (lambda (document &optional (root 1) (root-resource root))
            (let* ((tape (if (jaysimd:tape-p document)
                             document
                             (jaysimd:document-tape document)))
                   (words (jaysimd:tape-words tape))
                   (strings (jaysimd:tape-strings tape))
                   ;; %rootResource for the tape-native invariant
                   ;; special cases (tape-ref-1-p)
                   (*validation-root* root-resource)
                   ;; the model this validator was compiled against,
                   ;; for the interpreted fallbacks it re-enters
                   (*model* model)
                   ;; a local reference names a sibling under the
                   ;; %rootResource; the thunk defers materialising it
                   ;; to the first resolve() that asks, and most walks
                   ;; never ask
                   (*resolution-scope*
                     (lambda () (jaysimd:tape-value tape root-resource)))
                   (fhirpath:*resolver* #'reference-resolver-shim))
              (and (not base-mismatch)
                   (funcall root-check words strings root)
                   (funcall (the function root-fn)
                            root tape words strings)))))))))))

(defvar *walker-constraint-propagation* nil)

(defun maker-form (body)
  `(lambda (sfns pfns objects)
     (declare (ignorable sfns pfns objects)
              (type simple-vector objects))
     (lambda (node tape words strings)
       (declare (ignorable node tape words strings)
                ;; without these the tape words are boxed
                ;; integers: a tag byte >= 64 in the top
                ;; byte makes every word a bignum and every
                ;; (ash word -56) a bignum shift
                (type (simple-array (unsigned-byte 64) (*)) words)
                (type jaysimd:octet-vector strings)
                ;; compilation-speed >= speed gates off
                ;; SBCL's constraint propagation, which
                ;; explodes on these flag-heavy member loops
                (optimize (speed 1) (safety 1) (debug 0)
                          (compilation-speed 3)))
       ,body)))

(defun %compile-context-maker (body)
  (multiple-value-bind (body objects) (lift-objects body)
    (let* ((form (maker-form body))
           (key (and *code-cache* (form-key form)))
           (maker
             (or (and key (cached-maker key))
                 (let ((maker
                         (let (;; (compilation-speed 3) does not switch
                               ;; SBCL's constraint propagation off
                               ;; (SBCL 2.6.0: it is 45% of the
                               ;; validator compile, measured); this
                               ;; does.
                               (sb-c::*constraint-propagate*
                                 *walker-constraint-propagation*))
                           (compile nil form))))
                   (when key (remember-maker key form maker))
                   maker))))
      (lambda (sfns pfns)
        (funcall (the function maker) sfns pfns objects)))))

(defun form-literal-p (x)
  (typecase x
    (cons (and (form-literal-p (car x)) (form-literal-p (cdr x))))
    ((or symbol number character string
         (simple-array (unsigned-byte 8) (*)) simple-bit-vector)
     t)
    (simple-vector (every #'form-literal-p x))))

(defun lift-objects (body)
  (let ((objects '()) (count 0))
    (labels ((lift (x)
               (push x objects)
               (prog1 `(svref objects ,count) (incf count)))
             (walk (x)
               (cond ((and (consp x) (eq (car x) 'quote)
                           (consp (cdr x)) (null (cddr x)))
                      (if (form-literal-p (second x)) x (lift (second x))))
                     ((consp x)
                      (let ((head (walk (car x))) (tail (walk (cdr x))))
                        (if (and (eq head (car x)) (eq tail (cdr x)))
                            x
                            (cons head tail))))
                     ((form-literal-p x) x)
                     (t (lift x)))))
      (let ((body (walk body)))
        (values body (coerce (nreverse objects) 'simple-vector))))))

(defstruct (code-cache (:constructor %make-code-cache (directory)))
  "Compiled context bodies of one directory."
  directory
  (makers (make-hash-table :test 'eql :synchronized t)) ; key -> maker
  (pending '())                         ; (key . form), not yet written
  (lock (sb-thread:make-mutex :name "schematicl-code-cache")))

(defun form-key (form)
  (let ((a 2166136261) (b 1099511628211)
        (gensyms (make-hash-table :test 'eq)))
    (declare (type (unsigned-byte 62) a b))
    (labels ((mix (x)
               (declare (type (unsigned-byte 62) x))
               (setf a (ldb (byte 62 0) (* (logxor a x) 1099511628211))
                     b (ldb (byte 62 0) (+ (* b 6364136223846793005) x 1))))
             (text (string)
               (mix (length string))
               (loop for char across string do (mix (char-code char))))
             (walk (x)
               (typecase x
                 (cons (mix 1) (walk (car x)) (walk (cdr x)))
                 (null (mix 2))
                 (symbol
                  (cond ((symbol-package x)
                         (mix 3)
                         (text (package-name (symbol-package x)))
                         (text (symbol-name x)))
                        (t (mix 4)
                           (mix (or (gethash x gensyms)
                                    (setf (gethash x gensyms)
                                          (hash-table-count gensyms)))))))
                 ((or number character string)
                  (mix 5)
                  (text (with-standard-io-syntax (prin1-to-string x))))
                 ((or (simple-array (unsigned-byte 8) (*)) simple-bit-vector)
                  (mix 6) (mix (length x))
                  (loop for element across x do (mix element)))
                 (simple-vector
                  (mix 7) (mix (length x))
                  (loop for element across x do (walk element)))
                 (t (return-from form-key nil)))))
      (walk form)
      (logior (ash a 62) b))))

(defun cached-maker (key)
  (gethash key (code-cache-makers *code-cache*)))

(defun remember-maker (key form maker)
  (let ((cache *code-cache*))
    (setf (gethash key (code-cache-makers cache)) maker)
    (sb-thread:with-mutex ((code-cache-lock cache))
      (push (cons key form) (code-cache-pending cache)))))

(defvar *loading-cache* nil)

(defun store-maker (key maker)
  (setf (gethash key (code-cache-makers *loading-cache*)) maker))

(defun cache-stamp (lines)
  (format nil "~{~A~%~}"
          (list* (format nil "schematicl-fhirprofile ~A"
                         (asdf:component-version
                          (asdf:find-system "schematicl-fhirprofile")))
                 (format nil "schematicl-tape ~A"
                         (asdf:component-version
                          (asdf:find-system "schematicl-tape")))
                 (format nil "tyrannosaurus-regex ~A"
                         (asdf:component-version
                          (asdf:find-system "tyrannosaurus-regex")))
                 (format nil "~A ~A" (lisp-implementation-type)
                         (lisp-implementation-version))
                 (format nil "constraint-propagation ~A"
                         *walker-constraint-propagation*)
                 (format nil "native-pattern-limit ~A"
                         tape:*native-pattern-limit*)
                 lines)))

(defun open-code-cache (directory &key stamp-lines)
  "The cache of compiled validator code in DIRECTORY, loaded when its stamp matches."
  (let* ((directory (uiop:ensure-directory-pathname directory))
         (cache (%make-code-cache directory))
         (stamp-file (merge-pathnames "stamp" directory))
         (stamp (cache-stamp stamp-lines)))
    (ensure-directories-exist directory)
    (cond ((and (probe-file stamp-file)
                (string= stamp (uiop:read-file-string stamp-file)))
           (let ((*loading-cache* cache))
             (dolist (file (directory (merge-pathnames "*.fasl" directory)))
               (handler-case (load file)
                 (error () (delete-file file))))))
          (t
           (dolist (type '("fasl" "tmp" "lisp"))
             (mapc #'delete-file
                   (directory (make-pathname :name :wild :type type
                                             :defaults directory))))
           (with-open-file (out stamp-file :direction :output
                                           :if-exists :supersede)
             (write-string stamp out))))
    cache))

(defparameter *cache-file-bodies* 100)

(defun save-code-cache (cache)
  "Write the code compiled since the last call into CACHE's directory; the number of bodies written."
  (let ((pending (sb-thread:with-mutex ((code-cache-lock cache))
                   (shiftf (code-cache-pending cache) '())))
        (written 0))
    (loop while pending
          do (let* ((batch (loop repeat *cache-file-bodies*
                                 while pending collect (pop pending)))
                    (name (format nil "~36R" (car (first batch))))
                    (directory (code-cache-directory cache))
                    (temporary (make-pathname
                                :name (format nil "~A-~D" name
                                              (sb-unix:unix-getpid))
                                :type "tmp" :defaults directory)))
               (handler-case
                   (progn
                     (tape:compile-validator-file
                      `(progn ,@(loop for (key . form) in batch
                                      collect `(store-maker ,key ,form)))
                      temporary
                      :constraint-propagation *walker-constraint-propagation*)
                     (rename-file temporary
                                  (make-pathname :name name :type "fasl"
                                                 :defaults directory))
                     (incf written (length batch)))
                 (error ()
                   (when (probe-file temporary) (delete-file temporary))))))
    written))

(defun compile-condition (key expression type &rest arguments
                          &key model root-variable refused-names)
  "A compiled function for the FHIRPath condition EXPRESSION on TYPE, or NIL."
  (declare (ignore model root-variable refused-names))
  (multiple-value-bind (form kind)
      (apply #'lower-condition key expression type arguments)
    (if kind
        (values (let ((sb-c::*constraint-propagate*
                        *walker-constraint-propagation*))
                  (compile nil
                           `(lambda (node tape words strings)
                              (declare (ignorable node tape words strings)
                                       (type (simple-array (unsigned-byte 64) (*))
                                             words)
                                       (type jaysimd:octet-vector strings)
                                       (optimize (speed 1) (safety 1) (debug 0)
                                                 (compilation-speed 3)))
                              ,form)))
                kind)
        (values nil nil))))

(defun root-check-form (type)
  (let ((octets (sb-ext:string-to-octets type :external-format :utf-8)))
    (lambda (words strings root)
      (and (tape-jtype-p words root :object)
           (let ((position (scan-member
                            words strings root
                            (sb-ext:string-to-octets "resourceType"
                                                     :external-format :utf-8))))
             (and position
                  (tape-jtype-p words position :string)
                  (with-string-octets (start end)
                      (strings (aref words position))
                    (octets= strings start end octets))))))))

(defun overlay-constrains-p (overlay)
  (or (overlay-min overlay) (overlay-max overlay) (overlay-types overlay)
      (overlay-fixedp overlay) (overlay-patternp overlay)
      (overlay-min-value overlay) (overlay-max-value overlay)
      (overlay-binding overlay) (overlay-constraints overlay)))

(defun touched-paths ()
  (let ((table (make-hash-table :test 'equal)))
    (dolist (profile *cprofiles* table)
      (flet ((note (key)
               (loop for dot = (position #\. key :from-end t)
                       then (position #\. key :end dot :from-end t)
                     while dot
                     do (setf (gethash (subseq key 0 dot) table) t))))
        (maphash (lambda (key overlay)
                   (when (overlay-constrains-p overlay) (note key)))
                 (profile-overlays profile))
        (maphash (lambda (key slicing) (declare (ignore slicing)) (note key))
                 (profile-slicings profile))))))

(defun profile-touches-p (ppath)
  (and ppath (gethash ppath *ctouched*)))

(defun specialized-index (context ppaths)
  (let* ((ppaths (sort (copy-list ppaths) #'string<))
         (key (cons context ppaths)))
    (or (gethash key *cspecial*)
        (let ((index (hash-table-count *cspecial*)))
          (setf (gethash key *cspecial*) index)
          (push (list index context ppaths) *cspworklist*)
          index))))

(defun context-walker-form (context ppaths item)
  (let ((touching (remove-if-not #'profile-touches-p ppaths)))
    `(funcall (the function
                   ,(if touching
                        `(svref pfns ,(specialized-index context touching))
                        `(svref sfns ,(shared-context-index context))))
              ,item tape words strings)))

(defun shared-context-index (context)
  (let ((indices (shared-contexts-indices *cshared*)))
    (or (gethash context indices)
        (let ((index (shared-contexts-count *cshared*)))
          (setf (gethash context indices) index)
          (incf (shared-contexts-count *cshared*))
          (push context *csworklist*)
          index))))

(defun compile-context-body (context ppaths)
  ;; copy before sorting: CONTEXT-CHILD-NAMES returns its cached list
  (let* ((names (sort (copy-list (fhirpath:context-child-names
                                  *cmodel* context))
                      #'string<))
         ;; (key name type base-max effective-max flag choice-var):
         ;; base-max decides the JSON shape, effective-max the entry
         ;; count a profile allows
         (candidates '())
         (flags '())
         (choice-counters (make-hash-table :test 'equal))
         (required '())                 ; (name flag min)
         (required-choices '()))        ; (name counter min)
    ;; expand declared elements into concrete key candidates
    (dolist (name names)
      (multiple-value-bind (definition)
          (gethash (concatenate 'string context "." name)
                   (fhirpath::model-elements *cmodel*))
        (destructuring-bind (types minimum maximum) definition
          (let* ((child-ppaths (child-ppaths ppaths name name))
                 (overlays (path-overlays child-ppaths))
                 ;; every profile constrains independently, so the
                 ;; effective cardinality is the tightest of them and
                 ;; the effective type list their intersection
                 (minimum (reduce #'max overlays
                                  :key (lambda (overlay)
                                         (or (overlay-min overlay) 0))
                                  :initial-value minimum))
                 ;; MAXIMUM stays the base definition's — it decides the
                 ;; JSON shape (array or not). A profile narrowing bounds
                 ;; the entry COUNT of that shape, nothing more.
                 (effective-maximum (reduce #'tighter-maximum overlays
                                            :key #'overlay-max
                                            :initial-value maximum))
                 (allowed (reduce (lambda (accumulated overlay)
                                    (let ((types (overlay-types overlay)))
                                      (cond ((null types) accumulated)
                                            ((null accumulated) types)
                                            (t (intersection accumulated types
                                                             :test #'string=)))))
                                  overlays :initial-value nil))
                 (choicep (and (> (length name) 3)
                               (string= "[x]" name
                                        :start2 (- (length name) 3)))))
            (if choicep
                (let* ((base (subseq name 0 (- (length name) 3)))
                       (counter (gensym (string-upcase base))))
                  (setf (gethash name choice-counters) counter)
                  (when (plusp minimum)
                    (push (list name counter minimum) required-choices))
                  (dolist (type types)
                    (when (or (null allowed)
                              (member type allowed :test #'string=))
                      (push (list (concrete-choice-key base type)
                                  name type maximum effective-maximum
                                  nil counter)
                            candidates))))
                (let ((flag (gensym (string-upcase name)))
                      (concrete (or (fhirpath:child-context *cmodel* context
                                                      name types)
                                    (first types))))
                  (push flag flags)
                  (when (plusp minimum)
                    (push (list name flag minimum) required))
                  (push (list name name concrete maximum effective-maximum
                              flag nil)
                        candidates)))))))
    (let ((primitive-names
            (map 'simple-vector #'utf8
                 (loop for (key name type) in candidates
                       when (and (stringp type)
                                 (not (find #\. type))
                                 (or (fhirpath:model-primitive-p *cmodel* type)
                                     (string= type "System.String")))
                         collect key))))
      `(let (,@(mapcar (lambda (flag) `(,flag nil)) flags)
             ,@(loop for counter being the hash-values of choice-counters
                     collect `(,counter 0)))
         (declare (ignorable ,@flags
                             ,@(loop for c being the hash-values
                                       of choice-counters collect c)))
         (block context
           (do-tape-members ((kpos vpos) words node)
             (with-string-octets (kstart kend) (strings (aref words kpos))
               (let ((klen (- kend kstart)))
                 (declare (ignorable klen))
                 (cond
                   ,@(loop for (key name type maximum effective-maximum
                                flag counter)
                             in (sort (copy-list candidates) #'string<
                                      :key #'first)
                           collect
                           `((and (= klen ,(length (utf8 key)))
                                  ,@(key-compare-forms (utf8 key)))
                             ,@(when flag `((setf ,flag t)))
                             ,@(when counter `((incf ,counter)))
                             (unless ,(element-value-form
                                       context name key type maximum
                                       effective-maximum ppaths 'vpos)
                               (trace-fail ,context ,(format nil "value ~A" key))
                               (return-from context nil))))
                   ;; resourceType is always tolerated (root asserted
                   ;; separately)
                   ((and (= klen 12)
                         (= (aref strings kstart) #.(char-code #\r))
                         (key-octets= strings kstart kend
                                      ,(utf8 "resourceType")))
                    t)
                   ;; _name shadows of primitive elements
                   ((and (plusp klen)
                         (= (aref strings kstart) ,(char-code #\_))
                         (shadow-key-p strings (1+ kstart) kend
                                       ,primitive-names))
                    t)
                   (t (trace-fail ,context "unknown key")
                      (return-from context nil))))))
           ;; cardinality epilogue
           ,@(loop for (name flag minimum) in required
                   collect `(unless ,flag
                              (trace-fail ,context ,(format nil "missing ~A"
                                                            name))
                              (return-from context nil)))
           ,@(loop for (name counter minimum) in required-choices
                   collect `(when (zerop ,counter)
                              (trace-fail ,context ,(format nil "missing ~A"
                                                            name))
                              (return-from context nil)))
           ,@(loop for counter being the hash-values of choice-counters
                   collect `(when (> ,counter 1)
                              (trace-fail ,context "choice multiplicity")
                              (return-from context nil)))
           ,@(absent-slicing-forms ppaths candidates)
           ,@(loop for form in (root-invariant-forms context)
                   collect `(unless ,form
                              (trace-fail ,context "root invariant")
                              (return-from context nil)))
           t)))))

(defun root-invariant-forms (context)
  (when (and *cinvariants* (fhirpath:subsumes-p *cmodel* context "Resource"))
    ;; at the root the focus is the resource, so %resource names NODE
    (let ((*root-focus* (list "resource" 'node context)))
      (invariant-check-forms (coerce (root-constraint-keys *cmodel* context)
                                     'simple-vector)
                             context 'node))))

(defparameter *inline-key-compare-limit* 16)

(declaim (inline %key-word=))
(defun %key-word= (strings start length expected)
  (declare (type jaysimd:octet-vector strings)
           (type fixnum start)
           (type (integer 1 8) length)
           (type (unsigned-byte 64) expected)
           (optimize (speed 3) (safety 0)))
  (if (<= (+ start 8) (length strings))
      (= (ldb (byte (* 8 length) 0)
              (sb-sys:with-pinned-objects (strings)
                (sb-sys:sap-ref-64 (sb-sys:vector-sap strings) start)))
         expected)
      (loop for i of-type fixnum from 0 below length
            always (= (aref strings (+ start i))
                      (ldb (byte 8 (* 8 i)) expected)))))

(defun key-word (octets start end)
  (loop for i from start below end
        for shift from 0 by 8
        sum (ash (aref octets i) shift)))

(defun key-compare-forms (octets)
  (let ((length (length octets)))
    (cond ((> length *inline-key-compare-limit*)
           `((= (aref strings kstart) ,(aref octets 0))
             (key-octets= strings kstart kend ,octets)))
          ((<= length 8)
           `((%key-word= strings kstart ,length ,(key-word octets 0 length))))
          (t
           `((%key-word= strings kstart 8 ,(key-word octets 0 8))
             (%key-word= strings (+ kstart 8) ,(- length 8)
                         ,(key-word octets 8 length)))))))

(defun shadow-key-p (strings start end names)
  (declare (type jaysimd:octet-vector strings)
           (type fixnum start end)
           (type simple-vector names))
  (let ((length (- end start)))
    (loop for octets across names
          thereis (and (= length (length (the jaysimd:octet-vector octets)))
                       (= (aref strings start)
                          (aref (the jaysimd:octet-vector octets) 0))
                       (key-octets= strings start end octets)))))

(defun absent-slicing-forms (ppaths candidates)
  (let ((forms '()))
    (dolist (ppath ppaths forms)
      (dolist (profile *cprofiles*)
        (maphash
         (lambda (sliced-path slicing)
           (let ((prefix (concatenate 'string ppath ".")))
             (when (and (> (length sliced-path) (length prefix))
                        (string= prefix sliced-path :end2 (length prefix))
                        (not (find #\. sliced-path :start (length prefix))))
               (let* ((name (subseq sliced-path (length prefix)))
                      (candidate (find name candidates
                                       :key #'first :test #'string=))
                      (flag (sixth candidate)))
                 (when (and flag
                            ;; a minimum on a slice nothing can be
                            ;; assigned to is suspended here as it is
                            ;; in CHECK-SLICING, absent element or not
                            (some (lambda (slice)
                                    (and (plusp (pslice-min slice))
                                         (not (undiscriminable-p
                                               slice
                                               (slicing-discriminators
                                                slicing)))))
                                  (slicing-slices slicing)))
                   (pushnew `(unless ,flag (return-from context nil)) forms
                            :test #'equal))))))
         (profile-slicings profile))))))

(defun element-value-form (context name key type maximum effective-maximum
                           ppaths vpos)
  (let* ((definition-path (concatenate 'string context "." name))
         (ppaths (child-ppaths ppaths name key))
         (single (item-check-form type definition-path ppaths 'item))
         ;; a path may be sliced by more than one profile; each
         ;; slicing is checked in its own right
         (slicings (path-slicings ppaths)))
    (if (equal maximum "1")
        `(and (not (tape-jtype-p words ,vpos :array))
              (let ((item ,vpos)) ,single)
              ,@(slicing-forms slicings vpos type))
        (let ((element (gensym "ELEMENT")) (index (gensym "INDEX"))
              (block-name (gensym "ITEMS")))
          `(and (tape-jtype-p words ,vpos :array)
                (plusp (container-count words ,vpos))
                ,@(when (and (stringp effective-maximum)
                             (not (equal effective-maximum "*")))
                    `((<= (container-count words ,vpos)
                          ,(parse-integer effective-maximum))))
                (block ,block-name
                  (do-tape-elements ((,element ,index) words ,vpos)
                    ;; a null slot stands for a value whose content is
                    ;; in the _name shadow — and only then
                    (if (eq (tape-jtype words ,element) :null)
                        (unless (null-shadow-ok-p words strings node
                                                  ,(utf8 key) ,index)
                          (return-from ,block-name nil))
                        (let ((item ,element))
                          (unless ,single
                            (return-from ,block-name nil)))))
                  t)
                ,@(slicing-forms slicings vpos type))))))

(defun slicing-may-reject-p (slicing)
  (let ((discriminators (slicing-discriminators slicing))
        (slices (slicing-slices slicing)))
    (flet ((undiscriminable (slice) (undiscriminable-p slice discriminators)))
      (or (and (equal (slicing-rules slicing) "closed")
               (notany #'undiscriminable slices))
          (notevery #'undiscriminable slices)))))

(defun slicing-forms (slicings vpos type)
  (loop for slicing in slicings
        when (slicing-may-reject-p slicing)
          collect `(slicing-conforms-p ,slicing tape words ,vpos ,type)))

(defun profile-binding-at (profile ppaths)
  (loop for ppath in ppaths
        for overlay = (gethash ppath (profile-overlays profile))
          thereis (and overlay (overlay-binding overlay))))

(defun element-bindings (definition-path ppaths)
  (let ((base (fhirpath:element-binding *cmodel* definition-path))
        (bindings '()))
    (if *cprofiles*
        (dolist (profile *cprofiles*)
          (pushnew (or (profile-binding-at profile ppaths) base)
                   bindings :test #'equal))
        (when base (push base bindings)))
    (remove nil bindings)))

(defun item-check-form (type definition-path ppaths item)
  `(and ,(type-check-form type item definition-path ppaths)
        ;; an extensible binding is a warning in the interpreted walker
        ;; and no rejection at all here, so only required ones emit a
        ;; check; a shape BINDING-VERDICT reads as :UNKNOWN emits none
        ,@(let ((shape (binding-shape type)))
            (when shape
              (loop for binding in (element-bindings definition-path ppaths)
                    when (equal (first binding) "required")
                      collect `(fast-binding-ok-p
                                ,(second binding)
                                ;; this site's expansion cache
                                (load-time-value (list nil nil nil nil))
                                ,shape words strings ,item))))
        ,@(when *cinvariants*
            (invariant-check-forms
             (element-invariant-keys type definition-path) type item))
        ,@(overlay-check-forms ppaths type item)))

(defun element-invariant-keys (type definition-path)
  (coerce
   (remove-duplicates
    (remove "ele-1"
            (append (fhirpath:path-constraint-keys *cmodel* definition-path)
                    (when (and (stringp type)
                               (fhirpath:known-context-p *cmodel* type))
                      (fhirpath:path-constraint-keys *cmodel* type)))
            :test #'string=)
    :test #'string=)
   'simple-vector))

(defun type-check-form (type item definition-path ppaths)
  (cond
    ((null type) t)
    ((or (string= type "System.String") (string= type "xhtml"))
     `(tape-jtype-p words ,item :string))
    ((find #\. type)                    ; backbone / contentReference path
     `(and (tape-jtype-p words ,item :object)
           ,(context-walker-form type ppaths item)
           (tape-ele-1-p words strings ,item)))
    ((string= type "boolean")
     `(tape-jtype-p words ,item :boolean))
    ((member type '("integer" "positiveInt" "unsignedInt") :test #'string=)
     `(and (tape-jtype-p words ,item :integer)
           ,@(cond ((string= type "positiveInt")
                    `((>= (tape-number words ,item) 1)))
                   ((string= type "unsignedInt")
                    `((>= (tape-number words ,item) 0))))))
    ((string= type "decimal")
     `(tape-jtype-p words ,item :number))
    ((fhirpath:model-primitive-p *cmodel* type)
     (let ((regex (fhirpath:primitive-value-regex *cmodel* type)))
       `(and (tape-jtype-p words ,item :string)
             ,@(when regex
                 (let ((pattern (value-pattern type regex)))
                   (progn
                     (let ((match (tape:pattern-form pattern 'strings
                                                     'vstart 'vend)))
                       `((with-string-octets (vstart vend)
                             (strings (aref words ,item))
                           ,(if (member type +temporal-primitives+
                                        :test #'string=)
                                `(and ,match
                                      (temporal-day-ok-p strings
                                                         vstart vend))
                                match))))))))))
    ((member type '("Resource" "DomainResource") :test #'string=)
     ;; nested resources: the host's compiled validator when it
     ;; has one, else materialize and reuse the interpreted
     ;; validator. The tape is a tree, so this terminates either way
     `(tape-contained-ok-p tape words strings ,item
                           ,(contained-element-p definition-path)))
    ((member type '("BackboneElement" "Element") :test #'string=)
     ;; bare Element with no schema of its own
     `(tape-jtype-p words ,item :object))
    ((fhirpath:known-context-p *cmodel* type)
     `(and (tape-jtype-p words ,item :object)
           ,(context-walker-form type ppaths item)
           (tape-ele-1-p words strings ,item)
           ;; the declared type decides here, at compile time: an
           ;; element that is not a Quantity emits no unit check at all
           ,@(when (ucum-quantity-p *cmodel* type)
               `((tape-ucum-ok-p words strings ,item
                                 ;; this site's last-unit memo
                                 (load-time-value (list nil)))))))
    (t t)))

(defun overlay-check-forms (ppaths type item)
  (loop for overlay in (path-overlays ppaths)
        append (overlay-forms overlay type item)))

(defun overlay-forms (overlay type item)
  (append
   (when (overlay-fixedp overlay)
     `((fixed-conforms-p tape ,item ,(overlay-fixed overlay))))
   (when (overlay-patternp overlay)
     `((pattern-conforms-p tape ,item ,(overlay-pattern overlay))))
   ;; the facet's own spelling says which type it constrains, so a
   ;; choice arm it does not speak about emits nothing
   (loop for (bound kind) in (list (list (overlay-min-value overlay) :min)
                                   (list (overlay-max-value overlay) :max))
         when (and bound (bound-applies-p *cmodel* bound type))
           collect `(value-bound-conforms-p (jaysimd:tape-value tape ,item)
                                            ',bound ,kind))
   (when (and (overlay-types overlay) (stringp type))
     (unless (member type (overlay-types overlay) :test #'string=)
       (list nil)))                     ; statically ruled out
   (when (and *cinvariants* (overlay-constraints overlay))
     `((profile-invariants-ok-p
        ,(coerce (overlay-constraints overlay) 'simple-vector)
        tape ,item ,type)))))

(defun null-shadow-ok-p (words strings node key index)
  (do-tape-members ((kpos vpos) words node)
    (with-string-octets (kstart kend) (strings (aref words kpos))
      (when (and (> (- kend kstart) 1)
                 (= (aref strings kstart) #.(char-code #\_))
                 (key-octets= strings (1+ kstart) kend key))
        (return-from null-shadow-ok-p
          (and (tape-jtype-p words vpos :array)
               (let ((found nil))
                 (do-tape-elements ((element position) words vpos)
                   (when (= position index) (setf found element)))
                 (and found
                      (tape-jtype-p words found :object))))))))
  nil)

(declaim (inline %region=))
(defun %region= (buffer astart aend bstart bend)
  (declare (type jaysimd:octet-vector buffer)
           (type fixnum astart aend bstart bend)
           (optimize speed))
  (and (= (- aend astart) (- bend bstart))
       (loop for i of-type fixnum from astart below aend
             for j of-type fixnum from bstart
             always (= (aref buffer i) (aref buffer j)))))

(defun tape-ref-1-p (tape words strings pos)
  (declare (ignore tape))
  (let ((refpos (scan-member words strings pos
                                      (load-time-value
                                       (sb-ext:string-to-octets "reference")))))
    (or (null refpos)
        (not (tape-jtype-p words refpos :string))
        (with-string-octets (s e) (strings (aref words refpos))
          (or (= s e)                              ; "" — startsWith false
              (/= (aref strings s) #.(char-code #\#))
              (= (1+ s) e)                         ; "#" — substring empty
              (let ((cpos (scan-member
                           words strings *validation-root*
                           (load-time-value
                            (sb-ext:string-to-octets "contained")))))
                (and cpos
                     (tape-jtype-p words cpos :array)
                     (block found
                       (do-tape-elements ((entry index) words cpos)
                         (declare (ignorable index))
                         (when (tape-jtype-p words entry :object)
                           (let ((idpos (scan-member
                                         words strings entry
                                         (load-time-value
                                          (sb-ext:string-to-octets "id")))))
                             (when (and idpos
                                        (tape-jtype-p
                                         words idpos :string))
                               (with-string-octets (is ie)
                                   (strings (aref words idpos))
                                 (when (%region= strings (1+ s) e is ie)
                                   (return-from found t)))))))
                       nil))))))))

(defvar *type-key* (sb-ext:string-to-octets "type" :external-format :utf-8))
(defvar *entry-key* (sb-ext:string-to-octets "entry" :external-format :utf-8))
(defvar *full-url-key* (sb-ext:string-to-octets "fullUrl"
                                                :external-format :utf-8))
(defvar *history-octets* (sb-ext:string-to-octets "history"
                                                  :external-format :utf-8))
(defvar *version-id-chain*
  (mapcar (lambda (name)
            (sb-ext:string-to-octets name :external-format :utf-8))
          '("resource" "meta" "versionId")))

(defun tape-member-chain (words strings pos keys)
  (dolist (key keys pos)
    (unless (tape-jtype-p words pos :object) (return nil))
    (let ((next (scan-member words strings pos key)))
      (cond ((null next) (return nil))
            ((tape-jtype-p words next :array) (return :error))
            (t (setf pos next))))))

(defun concat-operand (words strings pos)
  (if (and pos (tape-jtype-p words pos :string))
      (tape-string-at words strings pos)
      ""))

(defun tape-bdl-7-p (words strings pos)
  (let ((type (scan-member words strings pos *type-key*)))
    (when (and type
               (tape-jtype-p words type :string)
               (with-string-octets (start end)
                   (strings (aref words type))
                 (octets= strings start end *history-octets*)))
      (return-from tape-bdl-7-p t)))
  (let ((entries (scan-member words strings pos *entry-key*)))
    (or (null entries)
        ;; a lone entry object is trivially distinct
        (not (tape-jtype-p words entries :array))
        ;; one small key string per entry carrying a fullUrl, ~600 of
        ;; them for the bundles this was measured on, against a
        ;; whole-bundle materialisation. Key off the octet ranges
        ;; instead only if that ever shows up in a profile.
        (let ((seen (make-hash-table :test 'equal)))
          (block scan
            (do-tape-elements ((entry index) words entries)
              (declare (ignorable index))
              (when (tape-jtype-p words entry :object)
                (let ((full (scan-member words strings entry
                                                  *full-url-key*)))
                  ;; absent or null: where(fullUrl.exists()) drops the
                  ;; entry before select() ever sees it
                  (when (and full
                             (not (eq (tape-jtype words full) :null)))
                    (when (tape-jtype-p words full :array)
                      (return-from tape-bdl-7-p t))
                    (let ((version (tape-member-chain words strings entry
                                                      *version-id-chain*)))
                      (when (eq version :error)
                        (return-from tape-bdl-7-p t))
                      (let* ((url (concat-operand words strings full))
                             (suffix (concat-operand words strings version))
                             (key (if (zerop (length suffix))
                                      url
                                      (concatenate 'string url suffix))))
                        (when (gethash key seen) (return-from scan nil))
                        (setf (gethash key seen) t)))))))
            t)))))

(defvar *contained-key*
  (sb-ext:string-to-octets "contained" :external-format :utf-8))

(defun tape-dom-2-p (words strings pos)
  (flet ((holds-none-p (resource)
           (or (not (tape-jtype-p words resource :object))
               (let ((inner (scan-member words strings resource
                                         *contained-key*)))
                 (or (null inner)
                     (eq (tape-jtype words inner) :null)
                     (and (tape-jtype-p words inner :array)
                          (block empty
                            (do-tape-elements ((element index) words inner)
                              (declare (ignorable index))
                              (unless (eq (tape-jtype words element) :null)
                                (return-from empty nil)))
                            t)))))))
    (let ((contained (scan-member words strings pos *contained-key*)))
      (cond ((null contained) t)
            ((tape-jtype-p words contained :array)
             (block scan
               (do-tape-elements ((element index) words contained)
                 (declare (ignorable index))
                 (unless (holds-none-p element) (return-from scan nil)))
               t))
            (t (holds-none-p contained))))))

(defun tape-ele-1-p (words strings pos)
  (let ((count (container-count words pos)))
    (or (> count 1)
        (and (= count 1)
             (do-tape-members ((kpos vpos) words pos)
               (declare (ignorable vpos))
               (return-from tape-ele-1-p
                 (not (with-string-octets (start end)
                          (strings (aref words kpos))
                        (octets= strings start end
                                    (load-time-value
                                     (coerce #(105 100)
                                             '(simple-array (unsigned-byte 8)
                                               (*)))))))))))))

(defun profile-invariants-ok-p (constraints tape pos type)
  (let ((value (jaysimd:tape-value tape pos)))
    (loop for (key severity expression) across constraints
          always (or (null expression)
                     (equal severity "warning")
                     (invariant-passes-p
                      (fast-constraint-ast (concatenate 'string "profile:" key)
                                           expression)
                      value type)))))

(defvar *code-key* (sb-ext:string-to-octets "code" :external-format :utf-8))
(defvar *system-key* (sb-ext:string-to-octets "system" :external-format :utf-8))
(defvar *coding-key* (sb-ext:string-to-octets "coding" :external-format :utf-8))

(defun tape-coding-verdict (url cache words strings pos)
  (let ((code (scan-member words strings pos *code-key*)))
    (if (and code (tape-jtype-p words code :string))
        (let ((system (scan-member words strings pos *system-key*)))
          (with-string-octets (cstart cend) (strings (aref words code))
            (cond ((null system)
                   (code-membership-octets url strings cstart cend nil nil cache))
                  ((tape-jtype-p words system :string)
                   (with-string-octets (sstart send)
                       (strings (aref words system))
                     (code-membership-octets url strings cstart cend
                                             sstart send cache)))
                  (t
                   ;; a malformed system never matches the table
                   (code-membership-octets url strings cstart cend
                                           :malformed nil cache)))))
        :unknown)))

(defvar *ucum-system-octets*
  (sb-ext:string-to-octets +ucum-system+ :external-format :utf-8))

(defun tape-ucum-ok-p (words strings pos cache)
  (let ((system (scan-member words strings pos *system-key*)))
    (or (null system)
        (not (tape-jtype-p words system :string))
        (not (with-string-octets (start end)
                 (strings (aref words system))
               (octets= strings start end *ucum-system-octets*)))
        (let ((code (scan-member words strings pos *code-key*)))
          (or (null code)
              (not (tape-jtype-p words code :string))
              (with-string-octets (start end)
                  (strings (aref words code))
                (let ((last (car cache)))
                  (cond ((and last (octets= strings start end last)) t)
                        ((ucum:validate-unit
                          (sb-ext:octets-to-string strings
                                                   :external-format :utf-8
                                                   :start start :end end))
                         (setf (car cache) (subseq strings start end))
                         t)))))))))

(defun binding-shape (type)
  (cond ((member type '("code" "string" "uri") :test #'string=) :string)
        ((string= type "Coding") :coding)
        ((string= type "CodeableConcept") :codeable-concept)))

(defun tape-binding-verdict (url cache shape words strings pos)
  (declare (type (simple-array (unsigned-byte 64) (*)) words)
           (type jaysimd:octet-vector strings))
  (ecase shape
    (:string
     (if (tape-jtype-p words pos :string)
         (with-string-octets (cstart cend) (strings (aref words pos))
           (code-membership-octets url strings cstart cend nil nil cache))
         :unknown))
    (:coding
     (if (tape-jtype-p words pos :object)
         (tape-coding-verdict url cache words strings pos)
         :unknown))
    (:codeable-concept
     (let ((codings (and (tape-jtype-p words pos :object)
                         (scan-member words strings pos *coding-key*))))
       (if (and codings (tape-jtype-p words codings :array))
           (let ((in nil) (unknown nil) (any nil))
             (do-tape-elements ((coding index) words codings)
               (declare (ignorable index))
               (when (tape-jtype-p words coding :object)
                 (setf any t)
                 (case (tape-coding-verdict url cache words strings coding)
                   (:in (setf in t))
                   (:unknown (setf unknown t)))))
             (cond (in :in)
                   (unknown :unknown)
                   (any :out)
                   (t :unknown)))
           :unknown)))))                ; text-only concepts pass

(defun fast-binding-ok-p (url cache shape words strings pos)
  (not (eq (tape-binding-verdict url cache shape words strings pos) :out)))

(defun contained-conforms-p (tape pos root)
  (let ((value (jaysimd:tape-value tape pos)))
    (clean-p (validate-resource value :model *model*
                                :root (if (eql root pos)
                                          value
                                          (lambda ()
                                            (jaysimd:tape-value tape root)))))))

(defvar *contained-validator* nil
  "NIL, or a function of a resource type that returns a compiled validator or NIL.")

(defun tape-contained-ok-p (tape words strings pos containedp)
  (let ((root (if containedp *validation-root* pos))
        (validator
          (and *contained-validator*
               (let ((rtpos (scan-member
                             words strings pos
                             (load-time-value
                              (sb-ext:string-to-octets "resourceType")))))
                 (and rtpos
                      (tape-jtype-p words rtpos :string)
                      (funcall *contained-validator*
                               (with-string-octets (start end)
                                   (strings (aref words rtpos))
                                 (sb-ext:octets-to-string
                                  strings :start start :end end
                                  :external-format :utf-8))))))))
    (if validator
        (and (funcall (the function validator) tape pos root) t)
        (contained-conforms-p tape pos root))))

(defun fixed-conforms-p (tape pos expected)
  (eq t (json-equal (jaysimd:tape-value tape pos) expected)))

(defun pattern-conforms-p (tape pos expected)
  (pattern-match-p expected (jaysimd:tape-value tape pos)))

(defun tape-slice-items (tape words pos)
  (if (tape-jtype-p words pos :array)
      (let ((items '()))
        (do-tape-elements ((element index) words pos)
          (declare (ignorable index))
          (unless (eq (tape-jtype words element) :null)
            (push (jaysimd:tape-value tape element) items)))
        (nreverse items))
      (unless (eq (tape-jtype words pos) :null)
        (list (jaysimd:tape-value tape pos)))))

(defun slicing-conforms-p (slicing tape words pos type)
  (let ((counts (make-hash-table :test 'equal))
        (discriminators (slicing-discriminators slicing))
        (unmatched 0)
        (undecided 0))
    (dolist (item (tape-slice-items tape words pos))
      (let ((slice (slice-of-item slicing item)))
        (cond ((eq slice :unknown) (incf undecided))
              (slice
               (incf (gethash (pslice-name slice) counts 0))
               ;; only a required binding is a rejection, the rule
               ;; every other binding follows here: an extensible one
               ;; is a warning, which is neither accept nor reject
               (when (or (equal (nth-value 0 (slice-binding-verdict slice item
                                                                    type))
                                "required")
                         (slice-constraint-violations slice item))
                 (return-from slicing-conforms-p nil)))
              (t (incf unmatched)))))
    ;; undiscriminable slices and undecided items are skipped here
    ;; exactly as in CHECK-SLICING: the compiled verdict and the
    ;; interpreted issues must agree on what is undecidable
    (flet ((undiscriminable (slice) (undiscriminable-p slice discriminators)))
      (and (loop for slice in (slicing-slices slicing)
                 for count = (gethash (pslice-name slice) counts 0)
                 always (or (undiscriminable slice)
                            (and (or (plusp undecided)
                                     (>= count (pslice-min slice)))
                                 (let ((max (pslice-max slice)))
                                   (or (not (stringp max))
                                       (equal max "*")
                                       (<= count (parse-integer max)))))))
           (or (zerop unmatched)
               (plusp undecided)
               (not (equal (slicing-rules slicing) "closed"))
               (some #'undiscriminable (slicing-slices slicing)))))))
