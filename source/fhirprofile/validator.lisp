;;; SPDX-FileCopyrightText: © 2024 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:schematicl-fhirprofile)

(defstruct (issue (:constructor make-issue (severity path key message)))
  "One finding of the validator."
  (severity nil :type keyword :read-only t) ; :error :warning :information
  (path "" :type string :read-only t)       ; FHIRPath-ish location
  (key nil :read-only t)                    ; constraint key, when any
  (message "" :type string :read-only t))

(defmethod print-object ((object issue) stream)
  (format stream "#<~A ~A~@[ [~A]~]: ~A>"
          (issue-severity object) (issue-path object)
          (issue-key object) (issue-message object)))

(defun issues-of-severity (issues severity)
  "The issues of ISSUES that have SEVERITY."
  (remove severity issues :key #'issue-severity :test-not #'eq))

(defun clean-p (issues)
  "True when ISSUES holds no error."
  (null (issues-of-severity issues :error)))

(defvar *model* nil)                    ; model-less until bound
(defvar *issues*)
(defvar *environment*)
(defvar *constraint-cache*)             ; key -> parsed AST or :unparsable
(defvar *profile* nil)

(defun report (severity path key control &rest arguments)
  (push (make-issue severity path key (apply #'format nil control arguments))
        *issues*))

(defun validate-resource (resource &key (model (error "MODEL is required"))
                                        profile root)
  "The issues of the parsed RESOURCE against MODEL and PROFILE."
  (let ((*model* model)
        (*issues* '())
        (*constraint-cache* (make-hash-table :test 'equal))
        (*profile* profile)
        ;; reference resolution is a validation-time facility: the
        ;; engine's own RESOLVE() answers empty everywhere else, and
        ;; binding the shim here (rather than globally) keeps plain
        ;; FHIRPath evaluation on the host's *RESOLVER*, or on none
        (*resolution-scope* (or root resource))
        (fhirpath:*resolver* #'reference-resolver-shim)
        (*environment* (fhirpath:make-environment
                        :resource resource :model model
                        ;; forcing goes through the one thunk, so a
                        ;; tape-held container materialises once
                        :root-resource (when root #'resolution-root))))
    (when (and profile (hash-table-p resource))
      (let ((type (gethash "resourceType" resource)))
        (unless (equal type (profile-base profile))
          (report :error "" nil
                  "profile ~A constrains ~A, not ~A"
                  (profile-name profile) (profile-base profile) type))))
    (validate-resource-node resource "")
    (stable-sort (nreverse *issues*)
                 (lambda (a b)
                   (< (position a '(:error :warning :information))
                      (position b '(:error :warning :information))))
                 :key #'issue-severity)))

(defun validate-resource-node (resource path)
  (cond
    ((not (hash-table-p resource))
     (report :error path nil "a resource must be a JSON object"))
    (t
     (let ((type (gethash "resourceType" resource)))
       (cond
         ((not (stringp type))
          (report :error path nil "missing resourceType"))
         ((not (fhirpath:known-context-p *model* type))
          (report :error path nil "unknown resource type ~A" type))
         (t
          (let* ((node-path (if (string= path "") type path))
                 (nestedp (string/= path ""))
                 ;; a contained resource keeps the resource it sits in
                 ;; as its %rootResource; a bundled one is its own
                 (root (if (and nestedp (contained-element-p path))
                           (fhirpath::environment-resource *environment*)
                           resource)))
            (let ((*environment*
                    (if nestedp
                        (fhirpath:make-environment :resource resource
                                                   :root-resource root
                                                   :model *model*)
                        *environment*))
                  ;; a local `#id` names a sibling of the resource
                  ;; carrying it, which is that same container
                  (*resolution-scope* (if nestedp root *resolution-scope*)))
              (validate-node resource type node-path)
              (validate-root-constraints resource type node-path)))))))))

(defun contained-element-p (path)
  (let ((suffix ".contained"))
    (and (>= (length path) (length suffix))
         (string= suffix path :start2 (- (length path) (length suffix))))))

(defparameter +undecidable-root-constraints+ '("dom-3"))

(defun root-constraint-keys (model type)
  (remove-if (lambda (key)
               (member key +undecidable-root-constraints+ :test #'string=))
             (fhirpath:path-constraint-keys model type)))

(defun validate-root-constraints (resource type path)
  (dolist (key (root-constraint-keys *model* type))
    (run-constraint key resource type path)))

(defun validate-node (value context path &optional (ppaths (list path)))
  (unless (hash-table-p value)
    (report :error path nil "expected a ~A object" context)
    (return-from validate-node))
  (validate-known-keys value context path)
  (validate-cardinality value context path ppaths)
  (when *profile* (check-absent-slicings value ppaths))
  (maphash
   (lambda (key raw)
     (unless (or (string= key "resourceType")
                 (and (plusp (length key)) (char= (char key 0) #\_)))
       (multiple-value-bind (definition choicep)
           (fhirpath:element-definition *model* context key)
         (declare (ignore choicep))
         (multiple-value-bind (name type)
             (if definition
                 (values key (resolve-single-type context key
                                                  (first definition)))
                 (resolve-choice context key))
           (when type                   ; unknown keys already reported
             (let* ((child (child-ppaths ppaths name key))
                    (element-path (first child))
                    (definition-path (element-definition-path context
                                                              name))
                    (items (remove :null
                                   (if (json-array-p raw)
                                       (coerce raw 'list)
                                       (list raw)))))
               (when *profile*
                 (let ((slicing (loop for ppath in child
                                      thereis (gethash ppath
                                                       (profile-slicings
                                                        *profile*)))))
                   (when slicing
                     (check-slicing slicing items element-path type))))
               (dolist (item items)
                 (validate-typed item type element-path child)
                 (validate-constraints item type definition-path
                                       element-path)
                 (validate-binding item type definition-path element-path
                                   child)
                 (when *profile*
                   (apply-profile-overlays item type child)))))))))
   value))

(defun check-absent-slicings (value ppaths)
  (maphash
   (lambda (sliced-path slicing)
     (dolist (path ppaths)
       (let ((prefix (concatenate 'string path ".")))
         (when (and (> (length sliced-path) (length prefix))
                    (string= prefix sliced-path :end2 (length prefix))
                    (not (find #\. sliced-path :start (length prefix))))
           (let ((name (subseq sliced-path (length prefix))))
             (unless (nth-value 1 (gethash name value))
               (check-slicing slicing '() sliced-path)
               (return)))))))
   (profile-slicings *profile*)))

(defun json-array-p (value)
  (and (vectorp value) (not (stringp value))))

(defun element-definition-path (context name)
  (concatenate 'string context "." name))

(defun resolve-single-type (context key types)
  (let ((type (first types)))
    (cond ((null types) nil)
          ((rest types)
           ;; multiple types without [x] spelling should not happen in
           ;; base definitions; take the first
           type)
          (t (or (fhirpath:child-context *model* context key types) type)))))

(defun resolve-choice (context key)
  (fhirpath:choice-element-name *model* context key))

(defun validate-known-keys (value context path)
  (maphash
   (lambda (key raw)
     (declare (ignore raw))
     (cond
       ((string= key "resourceType"))   ; checked at the resource level
       ((and (plusp (length key)) (char= (char key 0) #\_))
        ;; primitive-extension shadow: must shadow a declared primitive
        (let ((shadowed (subseq key 1)))
          (unless (or (fhirpath:element-definition *model* context shadowed)
                      (resolve-choice context shadowed))
            (report :error (format nil "~A.~A" path key) nil
                    "~A has no element ~A to extend" context shadowed))))
       ((fhirpath:element-definition *model* context key))
       ((resolve-choice context key))
       (t (report :error (format nil "~A.~A" path key) nil
                  "~A has no element ~A" context key))))
   value))

(defun shadow-covers-nulls-p (object name items)
  (let ((shadow (gethash (concatenate 'string "_" name) object)))
    (and (json-array-p shadow)
         (loop for item across items
               for index from 0
               always (or (not (eq item :null))
                          (and (< index (length shadow))
                               (hash-table-p (aref shadow index))))))))

(defun validate-cardinality (value context path ppaths)
  (dolist (name (fhirpath:context-child-names *model* context))
    (let* ((definition (first (multiple-value-list
                               (gethash (concatenate 'string context "." name)
                                        (fhirpath::model-elements *model*)))))
           (overlays (and *profile* (node-overlays
                                     (child-ppaths ppaths name name))))
           (minimum (or (loop for overlay in overlays
                              thereis (overlay-min overlay))
                        (second definition)))
           ;; the JSON shape follows the BASE definition — an element
           ;; the base declares 0..* is serialized as an array even
           ;; where a profile narrows it to 0..1, which then bounds the
           ;; number of entries, not the arrayness
           (base-maximum (third definition))
           (maximum (or (loop for overlay in overlays
                              thereis (overlay-max overlay))
                        base-maximum))
           (choicep (and (> (length name) 3)
                         (string= "[x]" name :start2 (- (length name) 3)))))
      (if choicep
          (let* ((base (subseq name 0 (- (length name) 3)))
                 (matches (loop for key being the hash-keys of value
                                when (multiple-value-bind (n type)
                                         (resolve-choice context key)
                                       (and type
                                            (string= n name)
                                            (string= (subseq key 0
                                                             (length base))
                                                     base)))
                                  collect key)))
            (cond ((> (length matches) 1)
                   (report :error (format nil "~A.~A" path base) nil
                           "only one choice of ~A may be present: ~{~A~^, ~}"
                           name matches))
                  ((and (plusp minimum) (null matches))
                   (report :error (format nil "~A.~A" path base) nil
                           "required element ~A is missing" name))))
          (multiple-value-bind (raw presentp) (gethash name value)
            (cond
              ((and (plusp minimum) (not presentp))
               (report :error (format nil "~A.~A" path name) nil
                       "required element ~A is missing (min = ~D)"
                       name minimum))
              ((not presentp))
              ;; JSON shape follows the base definition, and a null is
              ;; never a value: it is a placeholder inside an array for
              ;; an entry whose content lives in the _name shadow
              ((eq raw :null)
               (report :error (format nil "~A.~A" path name) nil
                       "element ~A must not be null" name))
              ((and (not (equal base-maximum "1")) (not (json-array-p raw)))
               (report :error (format nil "~A.~A" path name) nil
                       "element ~A has cardinality max ~A and must be an ~
                        array" name base-maximum))
              ((and (json-array-p raw) (find :null raw)
                    (not (shadow-covers-nulls-p value name raw)))
               (report :error (format nil "~A.~A" path name) nil
                       "element ~A has a null entry without a matching _~A ~
                        extension" name name))
              ((and (equal base-maximum "1") (json-array-p raw))
               (report :error (format nil "~A.~A" path name) nil
                       "element ~A has cardinality max 1 but is an array"
                       name))
              ((and (json-array-p raw) (zerop (length raw)))
               (report :error (format nil "~A.~A" path name) nil
                       "element ~A must not be an empty array" name))
              ((and (json-array-p raw) (integerp minimum) (> minimum 1)
                    (< (length raw) minimum))
               (report :error (format nil "~A.~A" path name) nil
                       "element ~A requires at least ~D entries"
                       name minimum))
              ((and (stringp maximum)
                    (not (equal maximum "*"))
                    (json-array-p raw)
                    (> (length raw) (parse-integer maximum)))
               (report :error (format nil "~A.~A" path name) nil
                       "element ~A allows at most ~D entr~:@P"
                       name (parse-integer maximum)))))))))

(defparameter +integer-primitives+ '("integer" "positiveInt" "unsignedInt"))
(defparameter +temporal-primitives+ '("date" "dateTime" "instant"))
(defparameter +string-kind-exceptions+ '("boolean" "integer" "positiveInt"
                                         "unsignedInt" "decimal" "xhtml"))

(defun validate-typed (value type path &optional (ppaths (list path)))
  (cond
    ((null type))
    ;; contentReference target: a backbone path
    ((and (plusp (length type)) (char= (char type 0) #\#))
     (validate-node value (subseq type 1) path ppaths))
    ((member type '("BackboneElement" "Element") :test #'string=)
     ;; resolve-single-type already turned these into backbone paths;
     ;; reaching here means a bare Element — validate leniently
     nil)
    ((string= type "System.String")
     (unless (stringp value)
       (report :error path nil "expected a string")))
    ((string= type "xhtml")
     (unless (stringp value)
       (report :error path nil "expected an xhtml string")))
    ((member type '("Resource" "DomainResource") :test #'string=)
     (validate-resource-node value path))
    ((fhirpath:model-primitive-p *model* type)
     (validate-primitive value type path))
    ((fhirpath:known-context-p *model* type)
     (validate-node value type path ppaths)
     (when (ucum-quantity-p *model* type)
       (let ((message (quantity-unit-message value)))
         (when message (report :error path nil "~A" message)))))
    (t (report :warning path nil "unhandled type ~A" type))))

(defun temporal-day-ok-p (octets start end)
  (declare (type jaysimd:octet-vector octets)
           (type fixnum start end)
           (optimize speed))
  (or (< (- end start) 10)
      (flet ((digits (offset count)
               (declare (type fixnum offset count))
               (let ((n 0))
                 (declare (type fixnum n))
                 (dotimes (k count n)
                   (setf n (+ (* n 10)
                              (- (aref octets (+ start offset k))
                                 #.(char-code #\0))))))))
        (<= (digits 8 2) (fhirpath:month-days (digits 0 4) (digits 5 2))))))

(defun anchored (regex)
  (if (loop with depth = 0
            with in-class = nil
            with index = 0
            while (< index (length regex))
            do (let ((char (char regex index)))
                 (cond ((char= char #\\) (incf index))
                       (in-class (when (char= char #\]) (setf in-class nil)))
                       ((char= char #\[) (setf in-class t))
                       ((char= char #\() (incf depth))
                       ((char= char #\)) (decf depth))
                       ((and (char= char #\|) (zerop depth)) (return t))))
               (incf index))
      (concatenate 'string "^(?:" regex ")$")
      (concatenate 'string "^" regex "$")))

(defvar *value-patterns* (make-hash-table :test 'equal :synchronized t))

(defun value-pattern (type regex)
  (or (gethash regex *value-patterns*)
      (setf (gethash regex *value-patterns*)
            (handler-case
                (tape:compile-pattern (anchored regex))
              (tape:pattern-refused (condition)
                (error "The value pattern of the FHIR type ~A cannot be ~
                        matched: ~A"
                       type condition))))))

(defun validate-primitive (value type path)
  (cond
    ((string= type "boolean")
     (unless (member value '(t nil))
       (report :error path nil "expected a boolean")))
    ((member type +integer-primitives+ :test #'string=)
     (cond ((not (integerp value))
            (report :error path nil "expected an integer"))
           ((and (string= type "positiveInt") (< value 1))
            (report :error path nil "positiveInt must be >= 1"))
           ((and (string= type "unsignedInt") (< value 0))
            (report :error path nil "unsignedInt must be >= 0"))))
    ((string= type "decimal")
     (unless (or (integerp value) (floatp value))
       (report :error path nil "expected a decimal")))
    ((not (stringp value))
     (report :error path nil "expected a ~A string" type))
    (t
     (let ((regex (fhirpath:primitive-value-regex *model* type)))
       (when regex
         (progn
             (cond ((not (tape:pattern-matches-p (value-pattern type regex)
                                                 value))
                    (report :error path nil "~S is not a valid ~A" value type))
                   ((and (member type +temporal-primitives+ :test #'string=)
                         (let ((octets (sb-ext:string-to-octets
                                        value :external-format :utf-8)))
                           (not (temporal-day-ok-p octets 0 (length octets)))))
                    (report :error path nil
                            "~S is not a valid ~A: day ~A does not exist in ~A"
                            value type (subseq value 8 10) (subseq value 0 7))))))))))

(defun node-overlays (ppaths)
  (loop for ppath in ppaths
        for overlay = (gethash ppath (profile-overlays *profile*))
        when overlay collect overlay))

(defun overlay-binding-at (ppaths)
  (when *profile*
    (loop for overlay in (node-overlays ppaths)
          thereis (overlay-binding overlay))))

(defun validate-binding (item type definition-path path ppaths)
  (let ((binding (or (overlay-binding-at ppaths)
                     (fhirpath:element-binding *model* definition-path))))
    (when binding
      (destructuring-bind (strength url) binding
        (let ((verdict (binding-verdict item type url)))
          (when (eq verdict :out)
            (report (if (equal strength "required") :error :warning)
                    path nil
                    "code is not in the ~:[extensible~;required~] value set ~A"
                    (equal strength "required") url)))))))

(defvar *membership-oracle* nil
  "NIL, or a function of value set URL, system and code that returns :IN, :OUT or :UNKNOWN.")

(defun code-membership (url system code &optional cache)
  (if *membership-oracle*
      (funcall *membership-oracle* url system code)
      (code-in-valueset (r4-terminology) url system code cache)))

(defun code-membership-octets (url strings cstart cend system-start system-end
                               &optional cache)
  (if *membership-oracle*
      (flet ((string-at (start end)
               (sb-ext:octets-to-string strings :external-format :utf-8
                                                :start start :end end)))
        (funcall *membership-oracle* url
                 (cond ((null system-start) nil)
                       ((eq system-start :malformed) :malformed)
                       (t (string-at system-start system-end)))
                 (string-at cstart cend)))
      (code-in-valueset-octets (r4-terminology) url strings cstart cend
                               system-start system-end cache)))

(defun binding-verdict (item type url)
  (cond
    ((and (stringp item)
          (member type '("code" "string" "uri") :test #'string=))
     (code-membership url nil item))
    ((and (hash-table-p item) (equal type "Coding"))
     (let ((code (gethash "code" item)))
       (if (stringp code)
           (code-membership url (gethash "system" item) code)
           :unknown)))
    ((and (hash-table-p item) (equal type "CodeableConcept"))
     (let ((codings (gethash "coding" item)))
       (if (and codings (json-array-p codings) (plusp (length codings)))
           (let ((verdicts
                   (loop for coding across codings
                         when (hash-table-p coding)
                           collect (let ((code (gethash "code" coding)))
                                     (if (stringp code)
                                         (code-membership
                                          url (gethash "system" coding) code)
                                         :unknown)))))
             (cond ((member :in verdicts) :in)
                   ((member :unknown verdicts) :unknown)
                   (verdicts :out)
                   (t :unknown)))
           :unknown)))                  ; text-only concepts pass
    (t :unknown)))

;;; Profile overlays

(defun check-value-bound (item bound kind type path)
  (when (and bound (bound-applies-p *model* bound type))
    (multiple-value-bind (order message) (value-bound-order item bound)
      (cond ((eq order :incompatible)
             (report :error path nil "~A: ~A" (bound-name bound kind) message))
            ((null order)
             (report :information path nil
                     "~A not checked: ~A" (bound-name bound kind) message))
            ((ecase kind (:min (minusp order)) (:max (plusp order)))
             (report :error path nil
                     "value is ~:[above the maximum~;below the minimum~] ~A"
                     (eq kind :min) (bound-text bound)))))))

(defun apply-profile-overlays (item type ppaths)
  (flet ((apply-overlay (overlay path)
           (when overlay
             (when (overlay-fixedp overlay)
               (unless (eq t (json-equal item (overlay-fixed overlay)))
                 (report :error path nil
                         "value does not match the profile's fixed value")))
             (when (overlay-patternp overlay)
               (unless (pattern-match-p (overlay-pattern overlay) item)
                 (report :error path nil
                         "value does not match the profile's pattern")))
             (check-value-bound item (overlay-min-value overlay) :min type path)
             (check-value-bound item (overlay-max-value overlay) :max type path)
             (let ((types (overlay-types overlay)))
               (when (and types (stringp type)
                          (not (char= (char type 0) #\#))
                          (not (member type types :test #'string=)))
                 (report :error path nil
                         "type ~A is not allowed here (profile allows ~{~A~^, ~})"
                         type types)))
             (loop for (key severity expression human)
                     in (overlay-constraints overlay)
                   do (run-constraint-definition key severity expression
                                                 human item type path)))))
    (dolist (ppath ppaths)
      (apply-overlay (gethash ppath (profile-overlays *profile*)) ppath))))

;;; Invariants

(defun validate-constraints (value type definition-path path)
  (dolist (key (fhirpath:path-constraint-keys *model* definition-path))
    (run-constraint key value type path))
  ;; type-level invariants (Reference's ref-1, the dom-* rules, ...)
  (when (and (stringp type) (fhirpath:known-context-p *model* type))
    (dolist (key (fhirpath:path-constraint-keys *model* type))
      (run-constraint key value type path))))

(defun run-constraint (key value type path)
  (destructuring-bind (&optional severity expression human)
      (fhirpath:constraint-definition *model* key)
    (when expression
      (run-constraint-definition key severity expression human
                                 value type path))))

(defvar *constraint-probe* nil)

(defun run-constraint-definition (key severity expression human
                                  value type path)
  (when *constraint-probe*
    (funcall *constraint-probe* key expression value type))
  (let ((ast (or (gethash key *constraint-cache*)
                 (setf (gethash key *constraint-cache*)
                       (handler-case (fhirpath:parse expression)
                         (error () :unparsable))))))
    (if (eq ast :unparsable)
        (report :information path key "constraint not parsable")
        (handler-case
            ;; The verdict boundary for null-valued primitives (a
            ;; decision of its own). The engine now makes an extension-only
            ;; primitive a node, so `given` with a null slot has one
            ;; more item than before — which would move exists(),
            ;; count() and hasValue() inside invariants, and the
            ;; lowered tier was compiled against the older
            ;; answer. Invariant semantics are a separate decision
            ;; from the engine's representation, so the walker keeps
            ;; the old view: it already drops the null slots itself
            ;; (see the REMOVE :NULL in VALIDATE-NODE), and the
            ;; constraints it evaluates see the same collection.
            (let ((result (let ((fhirpath:*null-items* nil))
                            (fhirpath:evaluate ast *environment*
                                               :focus value
                                               :focus-type type))))
              ;; a constraint fails only when it evaluates to false
              (when (eq (fhirpath:boolean-value result) nil)
                (report (if (equal severity "warning")
                            :warning
                            :error)
                        path key "~A" (if (plusp (length human))
                                          human
                                          expression))))
          (error (condition)
            (report :information path key
                    "constraint not evaluable: ~A" condition))))))
