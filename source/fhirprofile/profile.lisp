;;; SPDX-FileCopyrightText: © 2024 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:schematicl-fhirprofile)

(defvar *load-model*
  "The model a profile loads against — its base-type list per path
tells snapshot restatements apart from genuine restrictions.")

(defstruct (overlay (:constructor make-overlay ()))
  (min nil) (max nil)
  (types nil)                           ; restricted type-code list
  (target-profiles nil)                 ; narrowed type[].targetProfile
  (type-profiles nil)                   ; type[].profile canonicals
  (fixed nil)                           ; jaysimd-shaped value
  (fixedp nil)
  (pattern nil)
  (patternp nil)
  ;; minValue[x] / maxValue[x] as (type-suffix . jaysimd-shaped value),
  ;; NIL where the element states no bound
  (min-value nil)
  (max-value nil)
  ;; the element's terminology binding as (strength valueset-url), the
  ;; model's BINDINGS shape, NIL where the element declares none
  (binding nil)
  (constraints '()))                    ; ((key severity expression human)...)

(defstruct (pslice (:constructor make-pslice (name)))
  (name "" :read-only t)
  (min 0) (max "*")
  ;; the binding the slice declares, in OVERLAY-BINDING's shape. It
  ;; applies to the items that land in this slice and to no other item
  ;; of the sliced element, so it lives here rather than in the
  ;; path-keyed overlay table the siblings share.
  (binding nil)
  ;; the type codes the slice root names, which for a type slicing say
  ;; which items belong to it
  (types '())
  ;; ((discriminator-path kind expected) ...), kind :fixed | :pattern
  (matchers '())
  ;; what the slice demands of the items that land in it, as a table
  ;; keyed by the path relative to the sliced element (`value[x].code`),
  ;; NIL where the slice demands nothing. It is keyed by path like the
  ;; profile's own overlay table, but it is private to the slice, so a
  ;; sibling item is never asked about it.
  (constraints nil)
  ;; the same entries in declaration order, ready to walk: the steps
  ;; down to the constrained element's parent, the element's own name,
  ;; and the overlay. Splitting the path is done once here rather than
  ;; once per item validated.
  (checks '()))

(defstruct (slicing (:constructor make-slicing ()))
  (discriminators '())                  ; ((type . path) ...)
  (rules "open")
  (slices '()))

(defstruct (profile (:constructor %make-profile (name base)))
  "A profile, as what it adds to the base definitions."
  (name "" :read-only t)
  (base "" :read-only t)                ; constrained resource type
  (overlays (make-hash-table :test 'equal) :read-only t)
  (slicings (make-hash-table :test 'equal) :read-only t))

(defun child-ppaths (ppaths name key)
  (loop for ppath in ppaths
        collect (concatenate 'string ppath "." name)
        when (string/= key name)
          collect (concatenate 'string ppath "." key)))

(defun choice-name-p (name)
  (and (> (length name) 3)
       (string= "[x]" name :start2 (- (length name) 3))))

(defun concrete-choice-key (base type)
  (concatenate 'string base
               (string (char-upcase (char type 0)))
               (subseq type 1)))

(defun choice-arm-path (path type)
  (concrete-choice-key (subseq path 0 (- (length path) 3)) type))

(defun load-profile (sd model)
  "The profile for the parsed StructureDefinition SD."
  (let* ((*load-model* model)
         (base (or (gethash "type" sd)
                   (error "StructureDefinition without type")))
         (profile (%make-profile (or (gethash "name" sd) "anonymous") base))
         (elements (or (and (gethash "snapshot" sd)
                            (gethash "element" (gethash "snapshot" sd)))
                       (and (gethash "differential" sd)
                            (gethash "element" (gethash "differential" sd)))
                       (error "StructureDefinition without elements"))))
    (loop for element across elements
          do (load-profile-element profile element))
    profile))

(defun load-profile-element (profile element)
  (let* ((path (gethash "path" element))
         (slice-name (gethash "sliceName" element))
         (id (gethash "id" element)))
    (cond
      ;; the sliced element itself: <path> with a slicing block and no
      ;; sliceName. An element carrying both is a re-slicing, and it
      ;; goes to the slice-root branch below: it is first of all a
      ;; slice of the outer slicing, and its own discriminators must
      ;; not overwrite the outer ones (the slicings table is keyed by
      ;; path, which a re-slicing shares with its parent). What that
      ;; loses is the sub-slices, which no corpus asks for yet;
      ;; holding them would key the table by (path . sliceName).
      ((and (gethash "slicing" element) (null slice-name))
       (let ((slicing (ensure-slicing profile path))
             (block* (gethash "slicing" element)))
         (let ((discriminators (gethash "discriminator" block*)))
           (when discriminators
             (setf (slicing-discriminators slicing)
                   (map 'list (lambda (d) (cons (gethash "type" d)
                                                (gethash "path" d)))
                        discriminators))))
         (let ((rules (gethash "rules" block*)))
           (when rules (setf (slicing-rules slicing) rules)))
         ;; min/max on the sliced element apply to the whole collection
         (apply-scalar-overlay profile path element)))
      ;; a slice root: same path, with sliceName. Cardinality, the
      ;; discriminator matchers and the binding are read here. The
      ;; overlay table is keyed by path, which a slice shares with its
      ;; siblings, so a facet recorded into it from a slice would apply
      ;; to every item of the element; the binding is therefore kept on
      ;; the slice itself and checked where the slicing machinery has
      ;; already decided which items landed in it (CHECK-SLICING,
      ;; SLICING-CONFORMS-P). The other scalar facets of a slice root
      ;; stay out: fixed[x] and pattern[x] there are the matcher of a
      ;; `$this` discriminator (below), and a value bound or an added
      ;; invariant on a slice has no corpus asking for it yet.
      (slice-name
       (let* ((slicing (ensure-slicing profile path))
              (slice (make-pslice slice-name)))
         (let ((min (gethash "min" element)))
           (when min (setf (pslice-min slice) min)))
         (let ((max (gethash "max" element)))
           (when max (setf (pslice-max slice) max)))
         (let ((binding (element-binding-facet element)))
           (when binding (setf (pslice-binding slice) binding)))
         (let ((types (gethash "type" element)))
           (when types
             (setf (pslice-types slice)
                   (map 'list (lambda (entry)
                                (fhirpath:normalize-type-code
                                 (gethash "code" entry)))
                        types))))
         ;; the slice root's own fixed[x]/pattern[x] is the matcher of
         ;; a `$this` discriminator: that path names the item itself,
         ;; not a child of it, so no child element carries the value
         (multiple-value-bind (kind value) (fixed-or-pattern element)
           (when kind
             (push (list "$this" kind value) (pslice-matchers slice))))
         (setf (slicing-slices slicing)
               (append (slicing-slices slicing) (list slice)))))
      ;; a child element within a slice: id "…:sliceName.rest"
      ((and id (find #\: id))
       (let* ((colon (position #\: id))
              (rest-dot (position #\. id :start colon))
              (slice-name (subseq id (1+ colon) rest-dot))
              (sliced-path (subseq id 0 colon))
              (slicing (gethash sliced-path (profile-slicings profile)))
              (slice (and slicing
                          (find slice-name (slicing-slices slicing)
                                :key #'pslice-name :test #'string=))))
         (when (and slice rest-dot)
           (let ((relative (subseq path (1+ (length sliced-path))))
                 ;; a deeper colon means a slice within this slice, and
                 ;; the entry then belongs to that one
                 (arm (and (= 1 (count #\: id))
                           (type-slice-arm slicing sliced-path slice))))
             ;; a discriminator-value carrier: fixed/pattern at the
             ;; discriminator's relative path
             (multiple-value-bind (kind value) (fixed-or-pattern element)
               (when kind
                 (push (list relative kind value)
                       (pslice-matchers slice))))
             ;; and, where the slice is one arm of a type-sliced
             ;; choice, an ordinary constraint on that arm; otherwise a
             ;; constraint on the items this slice claims, which only
             ;; the slice can hold
             (if arm
                 (apply-scalar-overlay
                  profile (concatenate 'string arm "." relative) element)
                 (load-slice-constraint profile slice slicing relative
                                        sliced-path element))))))
      (t
       (apply-scalar-overlay profile path element)))))

(defun slice-instance-path (table sliced-path steps)
  (let ((path sliced-path)
        (prefix nil))
    (dolist (step steps path)
      (setf prefix (if prefix (concatenate 'string prefix "." step) step))
      (let ((types (and (choice-name-p step) (step-types table prefix))))
        (setf path (concatenate 'string path "."
                                (if (and types (null (rest types)))
                                    (choice-arm-path step (first types))
                                    step)))))))

(defun slice-constraint-facet-p (overlay)
  (or (overlay-min overlay) (overlay-max overlay)
      (overlay-fixedp overlay) (overlay-patternp overlay)))

(defun load-slice-constraint (profile slice slicing relative sliced-path
                              element)
  (let* ((table (or (pslice-constraints slice)
                    (setf (pslice-constraints slice)
                          (make-hash-table :test 'equal))))
         (steps (fhirpath::split-on #\. relative))
         (leaf (first (last steps)))
         (overlay (apply-scalar-overlay
                   profile (slice-instance-path table sliced-path steps)
                   element table relative)))
    ;; at a discriminator path the fixed or pattern value is the
    ;; matcher above, and every member of the slice already carries it
    (when (find relative (slicing-discriminators slicing)
                :key #'cdr :test #'equal)
      (setf (overlay-fixedp overlay) nil
            (overlay-patternp overlay) nil))
    (cond ((slice-constraint-facet-p overlay)
           (setf (pslice-checks slice)
                 (append (pslice-checks slice)
                         (list (list (butlast steps) leaf relative overlay)))))
          ;; kept for the walk alone: a type list narrowing a choice
          ;; says which arm the constraints below it are about
          ((and (overlay-types overlay) (choice-name-p leaf)))
          (t (remhash relative table)))))

(defun ensure-slicing (profile path)
  (or (gethash path (profile-slicings profile))
      (setf (gethash path (profile-slicings profile)) (make-slicing))))

(defun type-discriminator-p (discriminator)
  (destructuring-bind (type . path) discriminator
    (and (equal type "type")
         (or (null path) (string= path "$this") (string= path "")))))

(defun type-slice-arm (slicing sliced-path slice)
  (let ((types (pslice-types slice))
        (discriminators (slicing-discriminators slicing)))
    (when (and types (null (rest types))
               (choice-name-p sliced-path)
               discriminators
               (every #'type-discriminator-p discriminators))
      (choice-arm-path sliced-path (first types)))))

(defun fixed-or-pattern (element)
  (let ((fixed nil) (pattern nil))
    (maphash (lambda (key value)
               (cond ((and (> (length key) 5)
                           (string= "fixed" key :end2 5))
                      (when (or (null fixed) (string< key (car fixed)))
                        (setf fixed (cons key value))))
                     ((and (> (length key) 7)
                           (string= "pattern" key :end2 7))
                      (when (or (null pattern) (string< key (car pattern)))
                        (setf pattern (cons key value))))))
             element)
    (cond (fixed (values :fixed (cdr fixed)))
          (pattern (values :pattern (cdr pattern)))
          (t (values nil nil)))))

(defun value-bound (element prefix)
  (let ((length (length prefix))
        (best nil))
    (maphash (lambda (key value)
               (when (and (> (length key) length)
                          (string= prefix key :end2 length)
                          (upper-case-p (char key length))
                          (or (null best) (string< key (car best))))
                 (setf best (cons key value))))
             element)
    (when best (cons (subseq (car best) length) (cdr best)))))

(defun element-binding-facet (element)
  (let ((binding (gethash "binding" element)))
    (when (hash-table-p binding)
      (let ((strength (gethash "strength" binding))
            (url (gethash "valueSet" binding)))
        (when (and (stringp url)
                   (member strength '("required" "extensible") :test #'equal))
          (list strength
                (subseq url 0 (or (position #\| url) (length url)))))))))

(defun apply-scalar-overlay (profile path element
                             &optional (table (profile-overlays profile))
                                       (key path))
  (let ((overlay (or (gethash key table)
                     (setf (gethash key table) (make-overlay))))
        ;; the key the model's per-element tables use for this
        ;; instance path, which is what the base facets are read under
        (defining (and *load-model*
                       (fhirpath:element-definition-path *load-model* path))))
    (multiple-value-bind (base-min base-max)
        (let ((definition (and defining
                               (gethash defining (fhirpath::model-elements
                                                  *load-model*)))))
          (values (second definition) (third definition)))
      ;; same echo discipline as the type codes: a snapshot restates the
      ;; inherited cardinality on every element, and a restatement
      ;; narrows nothing. Recording it would be inert but not free, since
      ;; an overlay at a path is what pulls a profile-specialised walker
      ;; into being for the context above it.
      (let ((min (gethash "min" element)))
        (when (and min (not (eql min base-min)))
          (setf (overlay-min overlay) min)))
      (let ((max (gethash "max" element)))
        (when (and max (not (equal max base-max)))
          (setf (overlay-max overlay) max))))
    (let ((types (gethash "type" element)))
      (when types
        (let ((codes (map 'list (lambda (entry)
                                  ;; the same normalization the model
                                  ;; applies, or a restated
                                  ;; http://hl7.org/fhirpath/System.String
                                  ;; reads as a narrowing away from
                                  ;; System.String and rejects every id
                                  (fhirpath:normalize-type-code
                                   (gethash "code" entry)))
                          types)))
          ;; a snapshot restates the base type list on every element; only
          ;; a genuine narrowing is a restriction (a full restatement of a
          ;; backbone/complex/choice element would otherwise reject valid
          ;; values, whose runtime type is a backbone path or a base code)
          (unless (type-codes-echo-base-p path codes)
            (setf (overlay-types overlay) codes)))
        ;; What a Reference may point at, and what the element's own
        ;; value must conform to. Same echo discipline as the type
        ;; codes: a snapshot restates the base targets on every
        ;; reference element, and a restatement narrows nothing.
        (let ((targets (canonical-list types "targetProfile")))
          (when (and targets (not (target-profiles-echo-base-p path targets)))
            (setf (overlay-target-profiles overlay) targets)))
        (let ((profiles (canonical-list types "profile")))
          ;; the base model records none of these, so anything here is
          ;; the profile's own statement
          (when profiles (setf (overlay-type-profiles overlay) profiles)))))
    (multiple-value-bind (kind value) (fixed-or-pattern element)
      (case kind
        (:fixed (setf (overlay-fixed overlay) value
                      (overlay-fixedp overlay) t))
        (:pattern (setf (overlay-pattern overlay) value
                        (overlay-patternp overlay) t))))
    (let ((binding (element-binding-facet element)))
      (when (and binding
                 ;; a snapshot restates the inherited binding too; the
                 ;; base one is applied from the model either way
                 (not (and defining
                           (equal binding (fhirpath:element-binding
                                           *load-model* defining)))))
        (setf (overlay-binding overlay) binding)))
    (let ((minimum (value-bound element "minValue")))
      (when minimum (setf (overlay-min-value overlay) minimum)))
    (let ((maximum (value-bound element "maxValue")))
      (when maximum (setf (overlay-max-value overlay) maximum)))
    (let ((constraints (gethash "constraint" element)))
      (when constraints
        ;; drop constraints already carried by the base model at this
        ;; element: a snapshot restates inherited invariants (ele-1,
        ;; ext-1) on every one of them, and the walker runs those
        ;; through the base definition already. The base keys live
        ;; under the DEFINING path, so a deep element is asked about as
        ;; HumanName.family rather than Patient.name.family, which is
        ;; what the walkers themselves ask.
        (let ((base-keys (and *load-model*
                              (fhirpath:path-constraint-keys *load-model*
                                                             (or defining path)))))
          (setf (overlay-constraints overlay)
                (loop for constraint across constraints
                      for key = (gethash "key" constraint)
                      unless (member key base-keys :test #'equal)
                        collect (list key
                                      (or (gethash "severity" constraint)
                                          "error")
                                      (gethash "expression" constraint)
                                      (or (gethash "human" constraint) "")))))))
    overlay))

(defun canonical-list (types key)
  (let ((urls '()))
    (loop for entry across types
          for values = (gethash key entry)
          when (and values (vectorp values) (not (stringp values)))
            do (loop for url across values
                     when (stringp url) do (pushnew url urls :test #'equal)))
    (sort urls #'string<)))

(defun target-profiles-echo-base-p (path targets)
  (let ((base (and *load-model*
                   (fhirpath:element-target-profiles *load-model* path))))
    (and base (null (set-exclusive-or targets base :test #'string=)))))

(defun type-codes-echo-base-p (path codes)
  (let ((base-codes (and *load-model*
                         ;; resolved step by step, not by flat lookup:
                         ;; an element inside a datatype is keyed under
                         ;; that datatype, and a snapshot restating it
                         ;; would otherwise look like a narrowing
                         (fhirpath:element-types-at-path *load-model* path))))
    (and base-codes
         (null (set-exclusive-or codes base-codes :test #'string=)))))

(defun element-target-profiles (path &key profile model)
  "The target profiles of the reference element at PATH."
  (let* ((defining (and model (fhirpath:element-definition-path model path)))
         (overlay (and profile
                       (or (gethash path (profile-overlays profile))
                           (and defining (string/= defining path)
                                (gethash defining
                                         (profile-overlays profile)))))))
    (cond ((and overlay (overlay-target-profiles overlay))
           (values (overlay-target-profiles overlay) :profile))
          (model
           (let ((base (fhirpath:element-target-profiles model path)))
             (if base (values base :model) (values nil nil))))
          (t (values nil nil)))))

(defun element-type-profiles (path &key profile)
  "The profiles that PROFILE names for the type of the element at PATH."
  (let ((overlay (and profile (gethash path (profile-overlays profile)))))
    (and overlay (overlay-type-profiles overlay))))

(defvar *reference-resolver* nil
  "NIL, or the function of the host that answers whether a reference resolves.")

(defvar *resolution-scope* nil)

(defun resolution-root ()
  (if (functionp *resolution-scope*)
      (setf *resolution-scope* (funcall *resolution-scope*))
      *resolution-scope*))

(defun contained-entry (root id)
  (let ((contained (and (hash-table-p root) (gethash "contained" root))))
    (when (json-array-p contained)
      (find-if (lambda (entry)
                 (and (hash-table-p entry)
                      (equal (gethash "id" entry) id)))
               contained))))

(defun resolve-reference (reference)
  (cond
    ((not (stringp reference)) (values nil :unknown))
    ((and (plusp (length reference)) (char= (char reference 0) #\#))
     ;; the document decides: an absent #id is decidably missing
     (let ((root (resolution-root)))
       (cond ((null root) (values nil :unknown))
             ((= (length reference) 1) (values root :resolved)) ; "#" is the container
             (t (let ((entry (contained-entry root (subseq reference 1))))
                  (if entry
                      (values entry :resolved)
                      (values nil :missing)))))))
    (*reference-resolver*
     (multiple-value-bind (resource verdict)
         (funcall *reference-resolver* reference (resolution-root))
       (values resource (or verdict (if resource :resolved :unknown)))))
    (t (values nil :unknown))))

(defun reference-resolver-shim (reference)
  (multiple-value-bind (resource verdict) (resolve-reference reference)
    (if (eq verdict :resolved) (list resource) '())))

(defparameter +ucum-system+ "http://unitsofmeasure.org")

(defun ucum-quantity-p (model type)
  (and (stringp type) (fhirpath:subsumes-p model type "Quantity")))

(defun quantity-unit-message (quantity)
  (when (and (hash-table-p quantity)
             (equal (gethash "system" quantity) +ucum-system+))
    (let ((code (gethash "code" quantity)))
      (when (stringp code)
        (multiple-value-bind (validp message) (ucum:validate-unit code)
          (unless validp
            (format nil "~S is not a valid UCUM unit: ~A" code message)))))))

(defun exact-number (value)
  (cond ((integerp value) value)
        ((floatp value) (rationalize value))))

(defun rational-order (left right)
  (cond ((< left right) -1) ((> left right) 1) (t 0)))

(defun quantity-code (quantity)
  (let ((code (gethash "code" quantity)))
    (values (and (stringp code) code)
            (let ((system (gethash "system" quantity)))
              (or (null system) (equal system +ucum-system+))))))

(defun quantity-bound-order (item bound)
  (let ((value (and (hash-table-p item) (exact-number (gethash "value" item))))
        (limit (and (hash-table-p bound) (exact-number (gethash "value" bound)))))
    (if (or (null value) (null limit))
        (values nil "a Quantity without a numeric value does not compare")
        (multiple-value-bind (code ucump) (quantity-code item)
          (multiple-value-bind (bound-code bound-ucump) (quantity-code bound)
            (cond
              ;; both sides name a UCUM unit: convert, and let an
              ;; incommensurable pair say so
              ((and code bound-code ucump bound-ucump)
               (handler-case
                   (values (rational-order (ucum:convert value code bound-code)
                                           limit)
                           nil)
                 (ucum:ucum-error (condition)
                   (values :incompatible
                           (format nil "~S cannot be compared with the bound ~
                                        in ~S: ~A"
                                   code bound-code
                                   (ucum:ucum-error-message condition))))))
              ;; the same unit under any system, or no unit on either
              ;; side: nothing to convert
              ((equal code bound-code) (values (rational-order value limit) nil))
              (t
               (values :incompatible
                       (format nil "a value in ~:[no unit~;~:*~S~] cannot be ~
                                    compared with the bound in ~
                                    ~:[no unit~;~:*~S~]"
                               code bound-code)))))))))

(defparameter +value-bound-types+
  '(("Integer" "integer" :number)
    ("Decimal" "decimal" :number)
    ("PositiveInt" "positiveInt" :number)
    ("UnsignedInt" "unsignedInt" :number)
    ("Date" "date" :temporal)
    ("DateTime" "dateTime" :temporal)
    ("Instant" "instant" :temporal)
    ("Time" "time" :time)
    ("Quantity" nil :quantity)))

(defun temporal-bound-order (item limit timep)
  (flet ((temporal (text)
           (fhirpath::parse-temporal (if (and timep (string/= text "")
                                              (char/= (char text 0) #\T))
                                         (concatenate 'string "T" text)
                                         text))))
    (if (and (stringp item) (stringp limit))
        (let ((order (handler-case
                         (fhirpath::temporal-compare (temporal item)
                                                     (temporal limit))
                       (error () :empty))))
          (if (eq order :empty)
              (values nil
                      "the value and the bound share no precision to compare at")
              (values order nil)))
        (values nil "a non-temporal value does not meet a temporal bound"))))

(defun value-bound-order (item bound)
  (destructuring-bind (suffix . limit) bound
    (case (third (assoc suffix +value-bound-types+ :test #'string=))
      (:quantity (quantity-bound-order item limit))
      (:number
       (let ((value (exact-number item))
             (limit (exact-number limit)))
         (if (and value limit)
             (values (rational-order value limit) nil)
             (values nil "a non-numeric value does not meet a numeric bound"))))
      ((:temporal :time)
       (temporal-bound-order item limit (string= suffix "Time")))
      (t (values nil (format nil "~A is not a FHIR value-bound type" suffix))))))

(defun value-bound-conforms-p (item bound kind)
  (multiple-value-bind (order) (value-bound-order item bound)
    (cond ((eq order :incompatible) nil)
          ((null order) t)
          (t (ecase kind (:min (>= order 0)) (:max (<= order 0)))))))

(defun bound-applies-p (model bound type)
  (destructuring-bind (&optional suffix code kind)
      (assoc (car bound) +value-bound-types+ :test #'string=)
    (declare (ignore suffix))
    (if (eq kind :quantity)
        (ucum-quantity-p model type)
        (and code (stringp type) (string= type code)))))

(defun bound-number-text (value)
  (let ((exact (exact-number value)))
    (cond ((integerp exact) (format nil "~D" exact))
          (exact (fhirpath::decimal-string exact))
          (t (format nil "~A" value)))))

(defun bound-text (bound)
  (let ((value (cdr bound)))
    (cond ((hash-table-p value)
           (format nil "~A~@[ ~A~]" (bound-number-text (gethash "value" value))
                   (gethash "code" value)))
          ((stringp value) value)
          (t (bound-number-text value)))))

(defun bound-name (bound kind)
  (format nil "~(~A~)Value~A" kind (car bound)))

(defun pattern-match-p (pattern value)
  (cond ((hash-table-p pattern)
         (and (hash-table-p value)
              (block match
                (maphash
                 (lambda (key expected)
                   (multiple-value-bind (actual presentp) (gethash key value)
                     (unless (and presentp (pattern-match-p expected actual))
                       (return-from match nil))))
                 pattern)
                t)))
        ((json-array-p pattern)
         (and (json-array-p value)
              (every (lambda (expected)
                       (some (lambda (actual)
                               (pattern-match-p expected actual))
                             (coerce value 'list)))
                     (coerce pattern 'list))))
        (t (eq t (json-equal pattern value)))))

(defun resolving-path-p (path)
  (and (search "resolve()" path) t))

(defun node-reference (node)
  (cond ((stringp node) node)
        ((hash-table-p node)
         (let ((value (gethash "reference" node)))
           (and (stringp value) value)))))

(defun json-values (value)
  (cond ((null value) '())
        ((json-array-p value) (coerce value 'list))
        (t (list value))))

(defun element-step-entries (node step &optional types)
  (if (choice-name-p step)
      (let ((base (subseq step 0 (- (length step) 3)))
            (entries '()))
        (maphash (lambda (key value)
                   (when (and (> (length key) (length base))
                              (string= base key :end2 (length base))
                              (upper-case-p (char key (length base)))
                              (or (null types)
                                  (member (subseq key (length base)) types
                                          :test #'string-equal)))
                     (push (cons key value) entries)))
                 node)
        (sort entries #'string< :key #'car))
      (multiple-value-bind (value presentp) (gethash step node)
        (when presentp (list (cons step value))))))

(defun discriminator-values (item path)
  (let ((current (list item))
        (undecidable nil))
    (dolist (step (fhirpath::split-on #\. path))
      (cond
        ((or (string= step "$this") (string= step "")))
        ((string= step "resolve()")
         (setf current
               (loop for node in current
                     append (multiple-value-bind (target verdict)
                                (resolve-reference (node-reference node))
                              (case verdict
                                (:resolved (list target))
                                (:missing '())
                                (t (setf undecidable t) '()))))))
        (t
         (setf current
               (loop for node in current
                     append (when (hash-table-p node)
                              (loop for entry in (element-step-entries node step)
                                    append (json-values (cdr entry)))))))))
    (values current undecidable)))

(defun slice-matches-p (slice item discriminators)
  (let ((unknown nil))
    (dolist (discriminator discriminators (if unknown :unknown t))
      (destructuring-bind (type . path) discriminator
        (let ((matcher (find path (pslice-matchers slice)
                             :key #'first :test #'string=)))
          (multiple-value-bind (values undecidable)
              (discriminator-values item path)
            (cond
              (undecidable (setf unknown t))
              ((string= type "exists")
               ;; without a matcher, exists means non-empty
               (unless (if matcher
                           (destructuring-bind (relative kind expected) matcher
                             (declare (ignore relative kind))
                             (eq (and values t) (eq expected t)))
                           (and values t))
                 (return nil)))
              ((null matcher)
               (if (resolving-path-p path)
                   (setf unknown t)
                   (return nil)))
              (t
               (destructuring-bind (relative kind expected) matcher
                 (declare (ignore relative))
                 (unless (some (lambda (value)
                                 (ecase kind
                                   (:fixed (eq t (json-equal
                                                  value expected)))
                                   (:pattern (pattern-match-p expected value))))
                               values)
                   (return nil)))))))))))

(defun slice-of-item (slicing item)
  (let ((unknown nil))
    (dolist (slice (slicing-slices slicing) (and unknown :unknown))
      (case (slice-matches-p slice item (slicing-discriminators slicing))
        ((t) (return slice))
        (:unknown (setf unknown t))))))

(defun discriminator-decidable-p (slice discriminator)
  (destructuring-bind (type . path) discriminator
    (or (string= type "exists")
        (and (find path (pslice-matchers slice) :key #'first :test #'string=)
             t))))

(defun undiscriminable-p (slice discriminators)
  (or (null discriminators)
      (notevery (lambda (discriminator)
                  (discriminator-decidable-p slice discriminator))
                discriminators)))

(defun slice-binding-verdict (slice item type)
  (let ((binding (pslice-binding slice)))
    (when binding
      (destructuring-bind (strength url) binding
        (when (eq (binding-verdict item type url) :out)
          (values strength url))))))

(defun value-facet-violation (overlay value)
  (cond ((and (overlay-fixedp overlay)
              (not (eq t (json-equal value (overlay-fixed overlay)))))
         "value does not match the profile's fixed value")
        ((and (overlay-patternp overlay)
              (not (pattern-match-p (overlay-pattern overlay) value)))
         "value does not match the profile's pattern")))

(defun join-step (prefix key)
  (if prefix (concatenate 'string prefix "." key) key))

(defun step-types (table prefix)
  (let ((overlay (gethash prefix table)))
    (and overlay (overlay-types overlay))))

(defun slice-path-nodes (item steps table)
  (let ((nodes (list (cons item nil))))
    (loop for step in steps
          for prefix = step then (concatenate 'string prefix "." step)
          do (setf nodes
                   (loop for (node . spelling) in nodes
                         when (hash-table-p node)
                           append (loop for (key . raw)
                                          in (element-step-entries
                                              node step (step-types table prefix))
                                        append (loop for value in (json-values raw)
                                                     collect (cons value
                                                                   (join-step spelling
                                                                              key)))))))
    nodes))

(defun slice-constraint-violations (slice item)
  (let ((table (pslice-constraints slice))
        (violations '()))
    (loop for (steps leaf relative overlay) in (pslice-checks slice)
          for min = (overlay-min overlay)
          for max = (overlay-max overlay)
          do (dolist (parent (slice-path-nodes item steps table))
               (when (hash-table-p (car parent))
                 (let* ((entries (element-step-entries (car parent) leaf
                                                       (step-types table relative)))
                        (count (loop for (nil . raw) in entries
                                     sum (length (json-values raw)))))
                   (when (and min (< count min))
                     (push (cons (join-step (cdr parent) leaf)
                                 (format nil "required element ~A is missing ~
                                              (min = ~D)" leaf min))
                           violations))
                   (when (and (stringp max) (not (equal max "*"))
                              (> count (parse-integer max)))
                     (push (cons (join-step (cdr parent) leaf)
                                 (format nil "element ~A allows at most ~A ~
                                              value~:P, found ~D"
                                         leaf max count))
                           violations))
                   (loop for (key . raw) in entries
                         do (dolist (value (json-values raw))
                              (let ((message (value-facet-violation overlay
                                                                    value)))
                                (when message
                                  (push (cons (join-step (cdr parent) key)
                                              message)
                                        violations)))))))))
    violations))

(defun check-slicing (slicing items path &optional type)
  (let ((counts (make-hash-table :test 'equal))
        (discriminators (slicing-discriminators slicing))
        (unmatched 0)
        (undecided 0))
    (dolist (item items)
      (let ((slice (slice-of-item slicing item)))
        (cond ((eq slice :unknown) (incf undecided))
              (slice
               (incf (gethash (pslice-name slice) counts 0))
               (multiple-value-bind (strength url)
                   (slice-binding-verdict slice item type)
                 (when strength
                   (report (if (equal strength "required") :error :warning)
                           path nil
                           "code is not in the ~:[extensible~;required~] value ~
                            set ~A bound by slice ~A"
                           (equal strength "required") url
                           (pslice-name slice))))
               (loop for (relative . message) in (slice-constraint-violations
                                                  slice item)
                     do (report :error (join-step path relative) nil
                                "~A in slice ~A" message (pslice-name slice))))
              (t (incf unmatched)))))
    (let ((undiscriminable (count-if (lambda (slice)
                                       (undiscriminable-p slice discriminators))
                                     (slicing-slices slicing))))
      (when (or (plusp undecided) (plusp undiscriminable))
        (report :information path nil
                "~D item~:P and ~D slice~:P here are undecidable: what cannot ~
                 be decided is skipped rather than failed, so a minimum, a ~
                 maximum or the closed rule may be suppressed"
                undecided undiscriminable)))
    (dolist (slice (remove-if (lambda (slice)
                                (undiscriminable-p slice discriminators))
                              (slicing-slices slicing)))
      (let ((count (gethash (pslice-name slice) counts 0))
            (max (pslice-max slice)))
        (when (and (zerop undecided) (< count (pslice-min slice)))
          (report :error path nil
                  "slice ~A requires at least ~D item~:P, found ~D"
                  (pslice-name slice) (pslice-min slice) count))
        (when (and (stringp max) (not (equal max "*"))
                   (> count (parse-integer max)))
          (report :error path nil
                  "slice ~A allows at most ~A item~:P, found ~D"
                  (pslice-name slice) max count))))
    (when (and (plusp unmatched)
               (zerop undecided)
               (equal (slicing-rules slicing) "closed")
               ;; an undiscriminable slice could be the home of any of
               ;; the unmatched items, so the closed rule cannot be
               ;; decided either
               (notany (lambda (slice)
                         (undiscriminable-p slice discriminators))
                       (slicing-slices slicing)))
      (report :error path nil
              "~D item~:P match~:[es~;~] no slice of a closed slicing"
              unmatched (> unmatched 1)))))
