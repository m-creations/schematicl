;;; SPDX-FileCopyrightText: © 2024 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:schematicl-fhirpath)

(defstruct model
  "The element, type and constraint tables of one FHIR release."
  (elements nil :read-only t)      ; path -> (types min max)
  (target-profiles nil :read-only t) ; path -> targetProfile canonicals
  (bases nil :read-only t)         ; type -> base type
  (primitives nil :read-only t)    ; set of primitive type names
  (known nil :read-only t)         ; every type name / backbone path
  (constraints nil :read-only t)   ; key -> (severity expression human)
  (path-constraints nil :read-only t)  ; path -> list of keys
  (primitive-regex nil :read-only t)   ; primitive type -> regex source
  (bindings nil :read-only t)          ; path -> (strength valueset-url)
  ;; context -> child names, filled lazily by CONTEXT-CHILD-NAMES:
  ;; the computation scans every element path in the model, and the
  ;; interpreted validator asks per object node. Synchronized because
  ;; validation runs on many threads; a lost race only recomputes.
  (child-names-cache (make-hash-table :test 'equal :synchronized t)
                     :read-only t)
  ;; invariants-flag -> the conformance compiler's shared-context
  ;; registry (schematicl-fhirprofile owns the value's shape): plain
  ;; type/backbone walkers are profile-independent, so their compiled
  ;; makers are cached here once per model instead of being recompiled
  ;; for every validator.
  (shared-contexts (make-hash-table :test 'eql :synchronized t)
                   :read-only t))

(defvar *r4-model* nil)

(defun r4-model ()
  "The model of FHIR release 4."
  (or *r4-model*
      (setf *r4-model*
            (let* ((path (merge-pathnames
                          "source/fhirpath/model/r4.json"
                          (asdf:system-source-directory "schematicl-fhirpath")))
                   (raw (jaysimd:parse
                         (with-open-file (in path :element-type
                                                  '(unsigned-byte 8))
                           (let ((octets (make-array (file-length in)
                                                     :element-type
                                                     '(unsigned-byte 8))))
                             (read-sequence octets in)
                             octets))))
                   (elements (make-hash-table :test 'equal))
                   (target-profiles (make-hash-table :test 'equal))
                   (primitives (make-hash-table :test 'equal)))
              (maphash (lambda (key value)
                         ;; [types, min, max]
                         (setf (gethash key elements)
                               (list (coerce (svref value 0) 'list)
                                     (svref value 1)
                                     (svref value 2))))
                       (gethash "elements" raw))
              (let ((raw-targets (gethash "target-profiles" raw)))
                (when raw-targets
                  (maphash (lambda (key value)
                             (setf (gethash key target-profiles)
                                   (coerce value 'list)))
                           raw-targets)))
              (loop for name across (gethash "primitives" raw)
                    do (setf (gethash name primitives) t))
              (let ((known (make-hash-table :test 'equal)))
                (dolist (kind '("primitives" "complex" "resources"))
                  (loop for name across (gethash kind raw)
                        do (setf (gethash name known) t)))
                ;; backbone paths: every element parent is a context
                (maphash (lambda (path value)
                           (declare (ignore value))
                           (let ((dot (position #\. path :from-end t)))
                             (when dot
                               (setf (gethash (subseq path 0 dot) known) t))))
                         (gethash "elements" raw))
                (let ((constraints (make-hash-table :test 'equal))
                      (path-constraints (make-hash-table :test 'equal)))
                  (maphash (lambda (key value)
                             (setf (gethash key constraints)
                                   (coerce value 'list)))
                           (gethash "constraints" raw))
                  (maphash (lambda (path keys)
                             (setf (gethash path path-constraints)
                                   (coerce keys 'list)))
                           (gethash "path-constraints" raw))
                  (let ((bindings (make-hash-table :test 'equal)))
                    (let ((raw-bindings (gethash "bindings" raw)))
                      (when raw-bindings
                        (maphash (lambda (path value)
                                   (setf (gethash path bindings)
                                         (coerce value 'list)))
                                 raw-bindings)))
                    (make-model :elements elements
                                :target-profiles target-profiles
                                :bases (gethash "bases" raw)
                                :primitives primitives
                                :known known
                                :constraints constraints
                                :path-constraints path-constraints
                                :primitive-regex
                                (gethash "primitive-regex" raw)
                                :bindings bindings))))))))

(defun element-definition (model context name)
  "The definition of the element NAME in CONTEXT; second value true for a choice."
  (let ((elements (model-elements model))
        (path (concatenate 'string context "." name)))
    (multiple-value-bind (definition presentp) (gethash path elements)
      (if presentp
          (values definition nil)
          (multiple-value-bind (choice choice-presentp)
              (gethash (concatenate 'string path "[x]") elements)
            (when choice-presentp
              (values choice t)))))))

(defun element-types (model context name)
  "The type codes of the element NAME in CONTEXT."
  (multiple-value-bind (definition choicep)
      (element-definition model context name)
    (values (first definition) choicep)))

(defun choice-element-name (model context key)
  "The choice element and the type that the member name KEY spells."
  (loop for split from (1- (length key)) downto 1
        when (upper-case-p (char key split))
          do (let ((name (subseq key 0 split))
                   (suffix (subseq key split)))
               (multiple-value-bind (definition choicep)
                   (element-definition model context name)
                 (when (and definition choicep)
                   (let ((type (find suffix (first definition)
                                     :test #'string-equal)))
                     (when type
                       (return (values (concatenate 'string name "[x]")
                                       type)))))))))

(defun context-child-names (model context)
  "The names of the elements of CONTEXT."
  (let ((cache (model-child-names-cache model)))
    (multiple-value-bind (names presentp) (gethash context cache)
      (if presentp
          names
          (setf (gethash context cache)
                (let ((prefix (concatenate 'string context "."))
                      (names '()))
                  (maphash (lambda (path definition)
                             (declare (ignore definition))
                             (when (and (> (length path) (length prefix))
                                        (string= prefix path
                                                 :end2 (length prefix))
                                        (not (find #\. path
                                                   :start (length prefix))))
                               (push (subseq path (length prefix)) names)))
                           (model-elements model))
                  names))))))

(defun path-constraint-keys (model path)
  "The keys of the constraints declared at PATH."
  (gethash path (model-path-constraints model)))

(defun constraint-definition (model key)
  "Severity, expression and text of the constraint KEY."
  (gethash key (model-constraints model)))

(defun primitive-value-regex (model type)
  "The regular expression for values of the primitive TYPE."
  (gethash type (model-primitive-regex model)))

(defun child-context (model context name types)
  "The context for the children of the element NAME, or NIL for a choice."
  (declare (ignore model))
  (when (and types (null (rest types)))
    (let ((type (first types)))
      (cond ((and (plusp (length type)) (char= (char type 0) #\#))
             (subseq type 1))           ; contentReference target path
            ((member type '("BackboneElement" "Element") :test #'string=)
             (concatenate 'string context "." name))
            (t type)))))

(defun subsumes-p (model type target)
  "True when TYPE is TARGET or derives from it."
  (loop for current = type then (gethash current (model-bases model))
        while current
        thereis (string= current target)))

(defun model-primitive-p (model name)
  "True when NAME is a primitive type."
  (gethash name (model-primitives model)))

(defun known-context-p (model name)
  "True when NAME is a type or a path with elements."
  (gethash name (model-known model)))

(defun element-types-at-path (model path)
  "The type codes of the element at the dotted PATH."
  (nth-value 1 (%element-at-path model path)))

(defun %path-step (model context name)
  (let ((types (first (element-definition model context name))))
    (if types
        (values (let ((direct (concatenate 'string context "." name)))
                  (if (gethash direct (model-elements model))
                      direct
                      (concatenate 'string direct "[x]")))
                types)
        (multiple-value-bind (choice type)
            (choice-element-name model context name)
          (when choice
            (values (concatenate 'string context "." choice) (list type)))))))

(defun %element-at-path (model path)
  (let ((segments (%split-path path)))
    (when (rest segments)
      (let ((context (first segments)))
        (loop for (name . more) on (rest segments)
              do (multiple-value-bind (defining types)
                     (%path-step model context name)
                   (cond ((null defining) (return nil))
                         ((null more) (return (values defining types)))
                         (t (let ((next (child-context model context name
                                                       types)))
                              (unless next (return nil))
                              (setf context next))))))))))

(defun element-definition-path (model path)
  "The path that defines the element at PATH, behind types and references."
  (values (%element-at-path model path)))

(defun element-target-profiles (model path)
  "The target profiles of the reference element at PATH."
  (multiple-value-bind (defining) (%element-at-path model path)
    (when defining
      (gethash defining (model-target-profiles model)))))

(defun %split-path (path)
  (loop with start = 0
        for dot = (position #\. path :start start)
        collect (subseq path start dot)
        while dot
        do (setf start (1+ dot))))

(defun element-binding (model path)
  "Strength and value set of the binding at PATH."
  (gethash path (model-bindings model)))

(defparameter +regex-extension+
  "http://hl7.org/fhir/StructureDefinition/regex")

(defparameter +structure-definition-prefix+
  "http://hl7.org/fhir/StructureDefinition/")

(defparameter +model-kinds+ '("primitive-type" "complex-type" "resource"))

(defun %present (value)
  (unless (eq value :null) value))

(defun %prefixp (prefix string)
  (and (stringp string)
       (>= (length string) (length prefix))
       (string= prefix string :end2 (length prefix))))

(defun %suffixp (suffix string)
  (let ((extra (- (length string) (length suffix))))
    (and (>= extra 0) (string= suffix string :start2 extra))))

(defun %last-segment (url separator)
  (let ((position (position separator url :from-end t)))
    (if position (subseq url (1+ position)) url)))

(defun normalize-type-code (code)
  "CODE with a FHIRPath system type URL shortened to System.X."
  (if (%prefixp "http://hl7.org/fhirpath/System." code)
      (concatenate 'string "System." (%last-segment code #\.))
      code))

(defun %element-types (element kind path name primitive-regex)
  (let ((reference (%present (gethash "contentReference" element))))
    (if reference
        (list (concatenate 'string "#" (string-left-trim "#" reference)))
        (loop for type across (or (%present (gethash "type" element)) #())
              for code = (or (%present (gethash "code" type)) "")
              do (when (and (equal kind "primitive-type")
                            (%suffixp ".value" path))
                   (loop for extension across (or (%present
                                                   (gethash "extension" type))
                                                  #())
                         when (equal (%present (gethash "url" extension))
                                     +regex-extension+)
                           do (let ((regex (%present
                                            (gethash "valueString" extension))))
                                (when regex
                                  (setf (gethash name primitive-regex)
                                        regex)))))
              collect (normalize-type-code code)))))

(defun %element-target-profiles (element)
  (let ((targets '()))
    (loop for type across (or (%present (gethash "type" element)) #())
          do (loop for target across (or (%present (gethash "targetProfile"
                                                            type))
                                         #())
                   do (pushnew target targets :test #'equal)))
    (sort targets #'string<)))

(defun %build-element (element kind path name model)
  (destructuring-bind (&key elements target-profiles known constraints
                            path-constraints primitive-regex bindings)
      model
    (when (find #\. path)
      (let ((types (%element-types element kind path name primitive-regex)))
        (when types
          (setf (gethash path elements)
                (list (sort (remove-duplicates types :test #'equal) #'string<)
                      (or (%present (gethash "min" element)) 0)
                      (or (%present (gethash "max" element)) "*")))
          (let ((targets (%element-target-profiles element)))
            (when targets
              (setf (gethash path target-profiles) targets)))
          ;; a recorded element makes its parent a context of its own
          (setf (gethash (subseq path 0 (position #\. path :from-end t))
                         known)
                t))))
    (let ((keys '()))
      (loop for constraint across (or (%present (gethash "constraint" element))
                                      #())
            for key = (%present (gethash "key" constraint))
            for expression = (%present (gethash "expression" constraint))
            when (and key expression)
              do (unless (gethash key constraints)
                   (setf (gethash key constraints)
                         (list (or (%present (gethash "severity" constraint))
                                   "error")
                               expression
                               (or (%present (gethash "human" constraint)) ""))))
                 (pushnew key keys :test #'equal))
      (when keys
        (setf (gethash path path-constraints) (sort keys #'string<))))
    (let ((binding (%present (gethash "binding" element))))
      (when binding
        (let ((strength (%present (gethash "strength" binding)))
              (url (%present (gethash "valueSet" binding))))
          (when (and url (member strength '("required" "extensible")
                                 :test #'equal))
            ;; the model keys bindings by unversioned canonical
            (setf (gethash path bindings)
                  (list strength
                        (subseq url 0 (or (position #\| url)
                                          (length url)))))))))))

(defun build-model (structure-definitions)
  "A model from a list of parsed StructureDefinition resources."
  (let* ((elements (make-hash-table :test 'equal))
         (target-profiles (make-hash-table :test 'equal))
         (bases (make-hash-table :test 'equal))
         (primitives (make-hash-table :test 'equal))
         (known (make-hash-table :test 'equal))
         (constraints (make-hash-table :test 'equal))
         (path-constraints (make-hash-table :test 'equal))
         (primitive-regex (make-hash-table :test 'equal))
         (bindings (make-hash-table :test 'equal))
         (tables (list :elements elements :target-profiles target-profiles
                       :known known
                       :constraints constraints
                       :path-constraints path-constraints
                       :primitive-regex primitive-regex
                       :bindings bindings)))
    (flet ((visit (sd constraintp)
           (when (and (hash-table-p sd)
                      (equal (%present (gethash "resourceType" sd))
                             "StructureDefinition"))
             (let ((name (%present (gethash "name" sd)))
                   (kind (%present (gethash "kind" sd)))
                   (base (or (%present (gethash "baseDefinition" sd)) "")))
               (when name
                 ;; The subsumption chain draws on every definition,
                 ;; profiles included -- but a profile's name is not a
                 ;; type name, and a package carries profiles whose
                 ;; names collide with types (an extension named
                 ;; "markdown" against the primitive). A type always
                 ;; wins: constraint definitions are recorded in a
                 ;; second pass, only where nothing claims the name.
                 (when (and (%prefixp +structure-definition-prefix+ base)
                            (or (not constraintp)
                                (not (nth-value 1 (gethash name bases)))))
                   (setf (gethash name bases) (%last-segment base #\/)))
                 (when (and (member kind +model-kinds+ :test #'equal)
                            (not (equal (%present (gethash "derivation" sd))
                                        "constraint")))
                   (setf (gethash name known) t)
                   (when (equal kind "primitive-type")
                     (setf (gethash name primitives) t))
                   (let ((snapshot (%present (gethash "snapshot" sd))))
                     (loop for element across
                               (or (and snapshot
                                        (%present (gethash "element" snapshot)))
                                   #())
                           for path = (%present (gethash "path" element))
                           when path
                             do (%build-element element kind path name
                                                tables)))))))))
      (flet ((constraintp (sd)
               (and (hash-table-p sd)
                    (equal (%present (gethash "derivation" sd)) "constraint"))))
        (map nil (lambda (sd) (unless (constraintp sd) (visit sd nil)))
             structure-definitions)
        (map nil (lambda (sd) (when (constraintp sd) (visit sd t)))
             structure-definitions)))
    (make-model :elements elements :target-profiles target-profiles
                :bases bases :primitives primitives
                :known known :constraints constraints
                :path-constraints path-constraints
                :primitive-regex primitive-regex :bindings bindings)))
