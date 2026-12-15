;;; SPDX-FileCopyrightText: © 2024 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;;
;;;; Extract the compact FHIR model tables of schematicl-fhirpath.
;;;;
;;;; usage, from the root of the repository:
;;;;   dev/lisp.sh --load script/extract-fhir-model.lisp \
;;;;               --eval '(extract-fhir-model:main "r4")'
;;;;
;;;; Reads the publication bundles of the release from
;;;; vendor/fhir-spec/<release>/, fetching a missing one with curl from
;;;; https://hl7.org/fhir/<RELEASE>/, and writes
;;;; source/fhirpath/model/<release>.json and
;;;; source/fhirpath/model/<release>-terminology.json.

(ql:quickload "jaysimd" :silent t)

(defpackage #:extract-fhir-model
  (:use #:cl)
  (:export #:main))
(in-package #:extract-fhir-model)

(defparameter +profile-sources+
  '("profiles-types.json" "profiles-resources.json"))

(defparameter +terminology-sources+
  '(("r4" "valuesets.json" "v3-codesystems.json" "v2-tables.json")
    ("r5" "valuesets.json")))

(defparameter +regex-extension+
  "http://hl7.org/fhir/StructureDefinition/regex")
(defparameter +structure-definition-prefix+
  "http://hl7.org/fhir/StructureDefinition/")
(defparameter +system-type-prefix+ "http://hl7.org/fhirpath/System.")
(defparameter +kinds+ '("primitive-type" "complex-type" "resource"))

(defun table () (make-hash-table :test #'equal))

(defun field (object key &optional default)
  (multiple-value-bind (value present) (gethash key object)
    (if (and present (not (eq value :null))) value default)))

(defun truthy (value)
  (not (or (member value '(nil :null))
           (and (vectorp value) (zerop (length value))))))

(defun items (object key)
  (coerce (field object key #()) 'list))

(defun prefixp (prefix string)
  (and (>= (length string) (length prefix))
       (string= prefix string :end2 (length prefix))))

(defun after-last (character string)
  (subseq string (1+ (position character string :from-end t))))

(defun before-first (character string)
  (subseq string 0 (position character string)))

(defun sorted-set (strings)
  (sort (remove-duplicates strings :test #'string=) #'string<))

(defun write-json-string (string out)
  (write-char #\" out)
  (loop for character across string
        for code = (char-code character)
        do (case character
             (#\" (write-string "\\\"" out))
             (#\\ (write-string "\\\\" out))
             (#\Newline (write-string "\\n" out))
             (#\Return (write-string "\\r" out))
             (#\Tab (write-string "\\t" out))
             (#\Backspace (write-string "\\b" out))
             (#\Page (write-string "\\f" out))
             (t (cond ((< 31 code 128) (write-char character out))
                      ((< code #x10000) (format out "\\u~(~4,'0X~)" code))
                      (t (let ((rest (- code #x10000)))
                           (format out "\\u~(~4,'0X~)\\u~(~4,'0X~)"
                                   (+ #xD800 (ash rest -10))
                                   (+ #xDC00 (logand rest #x3FF)))))))))
  (write-char #\" out))

(defun write-json (value out)
  (etypecase value
    (string (write-json-string value out))
    (integer (format out "~D" value))
    ((member :true :false :null) (format out "~(~A~)" value))
    (list (write-char #\[ out)
          (loop for item in value
                for first = t then nil
                do (unless first (write-char #\, out))
                   (write-json item out))
          (write-char #\] out))
    (hash-table (write-char #\{ out)
                (let ((first t))
                  (maphash (lambda (key item)
                             (unless first (write-char #\, out))
                             (setf first nil)
                             (write-json-string key out)
                             (write-char #\: out)
                             (write-json item out))
                           value))
                (write-char #\} out))))

(defun bundle-resources (release cache name)
  (let ((path (merge-pathnames name cache)))
    (unless (probe-file path)
      (let ((url (format nil "https://hl7.org/fhir/~:@(~A~)/~A" release name)))
        (format t "~&downloading ~A~%" url)
        (uiop:run-program (list "curl" "-fsSL" "-o" (namestring path) url)
                          :error-output *error-output*)))
    (mapcar (lambda (entry) (field entry "resource"))
            (items (jaysimd:parse (uiop:read-file-string path)) "entry"))))

(defun element-types (element kind name primitive-regex)
  (let ((types '()) (targets '()))
    (if (nth-value 1 (gethash "contentReference" element))
        (push (concatenate 'string "#"
                           (string-left-trim "#" (field element
                                                        "contentReference")))
              types)
        (dolist (type (items element "type"))
          (let ((code (field type "code" "")))
            (push (if (prefixp +system-type-prefix+ code)
                      (concatenate 'string "System." (after-last #\. code))
                      code)
                  types)
            (setf targets (append targets (items type "targetProfile")))
            (when (and (equal kind "primitive-type")
                       (let ((path (field element "path")))
                         (and (>= (length path) 6)
                              (string= ".value" path
                                       :start2 (- (length path) 6)))))
              (dolist (extension (items type "extension"))
                (when (equal (field extension "url") +regex-extension+)
                  (setf (gethash name primitive-regex)
                        (field extension "valueString" :null))))))))
    (values (sorted-set types) (sorted-set targets))))

(defun extract-model (bundles)
  (let ((elements (table)) (target-profiles (table)) (bases (table))
        (constraints (table)) (path-constraints (table))
        (primitive-regex (table)) (bindings (table))
        (kinds (mapcar #'list +kinds+)))
    (dolist (resources bundles)
      (dolist (definition resources)
        (when (equal (field definition "resourceType") "StructureDefinition")
          (let ((base (field definition "baseDefinition" "")))
            (when (prefixp +structure-definition-prefix+ base)
              (setf (gethash (field definition "name") bases)
                    (after-last #\/ base))))))
      (dolist (definition resources)
        (let ((kind (field definition "kind"))
              (name (field definition "name")))
          (when (and (equal (field definition "resourceType")
                            "StructureDefinition")
                     (not (equal (field definition "derivation") "constraint"))
                     (member kind +kinds+ :test #'equal))
            (push name (cdr (assoc kind kinds :test #'equal)))
            (dolist (element (items (field definition "snapshot" (table))
                                    "element"))
              (let ((path (field element "path")))
                (when (find #\. path)
                  (multiple-value-bind (types targets)
                      (element-types element kind name primitive-regex)
                    (when types
                      (setf (gethash path elements)
                            (list types (field element "min" 0)
                                  (field element "max" "*"))))
                    (when targets
                      (setf (gethash path target-profiles) targets))))
                (let ((keys '()))
                  (dolist (constraint (items element "constraint"))
                    (let ((key (field constraint "key"))
                          (expression (field constraint "expression")))
                      (when (and (truthy key) (truthy expression))
                        (unless (nth-value 1 (gethash key constraints))
                          (setf (gethash key constraints)
                                (list (field constraint "severity" "error")
                                      expression
                                      (field constraint "human" ""))))
                        (push key keys))))
                  (when keys
                    (setf (gethash path path-constraints) (sorted-set keys))))
                (let* ((binding (field element "binding" (table)))
                       (value-set (field binding "valueSet"))
                       (strength (field binding "strength")))
                  (when (and (truthy value-set)
                             (member strength '("required" "extensible")
                                     :test #'equal))
                    (setf (gethash path bindings)
                          (list strength (before-first #\| value-set)))))))))))
    (let ((model (table)))
      (loop for (key value)
              on (list "elements" elements "target-profiles" target-profiles
                       "bases" bases
                       "primitives" (sorted-set (cdr (first kinds)))
                       "complex" (sorted-set (cdr (second kinds)))
                       "resources" (sorted-set (cdr (third kinds)))
                       "constraints" constraints
                       "path-constraints" path-constraints
                       "primitive-regex" primitive-regex "bindings" bindings)
            by #'cddr
            do (setf (gethash key model) value))
      model)))

(defun collect-codes (concepts)
  (loop for concept in concepts
        for code = (field concept "code")
        when code collect code
        append (collect-codes (items concept "concept"))))

(defun convert-clauses (clauses)
  (let ((open nil) (result '()))
    (dolist (clause clauses)
      (if (truthy (field clause "filter"))
          (setf open t)
          (let ((entry (table)))
            (when (nth-value 1 (gethash "system" clause))
              (setf (gethash "system" entry) (field clause "system" :null)))
            (when (nth-value 1 (gethash "concept" clause))
              (setf (gethash "codes" entry)
                    (mapcar (lambda (concept) (field concept "code"))
                            (items clause "concept"))))
            (when (nth-value 1 (gethash "valueSet" clause))
              (setf (gethash "import" entry)
                    (mapcar (lambda (url) (before-first #\| url))
                            (items clause "valueSet"))))
            (push entry result))))
    (values (nreverse result) open)))

(defun extract-terminology (bundles)
  (let ((code-systems (table)) (value-sets (table)) (terminology (table)))
    (dolist (resources bundles)
      (dolist (resource resources)
        (let ((type (field resource "resourceType"))
              (url (field resource "url")))
          (cond ((equal type "CodeSystem")
                 (when (equal (field resource "content") "complete")
                   (let ((codes (collect-codes (items resource "concept"))))
                     (when (and codes
                                (not (nth-value 1 (gethash url code-systems))))
                       (setf (gethash url code-systems) codes)))))
                ((equal type "ValueSet")
                 (let ((compose (field resource "compose")))
                   (when (and compose
                              (plusp (hash-table-count compose))
                              (not (nth-value 1 (gethash url value-sets))))
                     (multiple-value-bind (include include-open)
                         (convert-clauses (items compose "include"))
                       (multiple-value-bind (exclude exclude-open)
                           (convert-clauses (items compose "exclude"))
                         (let ((entry (table)))
                           (setf (gethash "include" entry) include
                                 (gethash "exclude" entry) exclude
                                 (gethash "open" entry)
                                 (if (or include-open exclude-open)
                                     :true :false)
                                 (gethash url value-sets) entry)))))))))))
    (setf (gethash "codesystems" terminology) code-systems
          (gethash "valuesets" terminology) value-sets)
    terminology))

(defun write-table (value path)
  (with-open-file (out path :direction :output :external-format :utf-8
                            :if-exists :supersede)
    (write-json value out))
  (with-open-file (in path :element-type '(unsigned-byte 8))
    (file-length in)))

(defun main (&optional (release "r4"))
  (let* ((sources (or (cdr (assoc release +terminology-sources+
                                  :test #'string=))
                      (error "unknown release ~S" release)))
         (cache (merge-pathnames (format nil "vendor/fhir-spec/~A/" release)))
         (target (merge-pathnames "source/fhirpath/model/")))
    (ensure-directories-exist cache)
    (flet ((bundles (names)
             (mapcar (lambda (name) (bundle-resources release cache name))
                     names))
           (output (suffix)
             (merge-pathnames (format nil "~A~A.json" release suffix) target)))
      (let ((model (extract-model (bundles +profile-sources+))))
        (format t "~&~A.json: ~{~A: ~D~^ | ~} | size: ~D~%" release
                (loop for key in '("elements" "target-profiles" "constraints"
                                   "path-constraints" "primitive-regex"
                                   "bindings")
                      collect key
                      collect (hash-table-count (gethash key model)))
                (write-table model (output ""))))
      (let ((terminology (extract-terminology (bundles sources))))
        (format t "~&~A-terminology.json: ~{~A: ~D~^ | ~} | size: ~D~%" release
                (loop for key in '("codesystems" "valuesets")
                      collect key
                      collect (hash-table-count (gethash key terminology)))
                (write-table terminology (output "-terminology")))))))
