;;; SPDX-FileCopyrightText: © 2024 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(defpackage #:schematicl-fhirpath/model-test
  (:use #:cl)
  (:local-nicknames (#:fhirpath #:schematicl-fhirpath))
  (:export #:run-suite))

(in-package #:schematicl-fhirpath/model-test)

(defun %system-relative (subpath)
  (merge-pathnames subpath (asdf:system-source-directory "schematicl-fhirpath")))

(defun read-octets (path)
  (with-open-file (in path :element-type '(unsigned-byte 8))
    (let ((octets (make-array (file-length in)
                              :element-type '(unsigned-byte 8))))
      (read-sequence octets in)
      octets)))

(defun bundle-resources (path)
  (loop for entry across (gethash "entry" (jaysimd:parse (read-octets path)))
        collect (gethash "resource" entry)))

(define-condition model-failure (error)
  ((report :initarg :report :reader model-failure-report))
  (:report (lambda (condition stream)
             (format stream "BUILD-MODEL failures:~%~A"
                     (model-failure-report condition)))))

(defun table-difference (name built reference report)
  (let ((differences 0))
    (flet ((note (control &rest arguments)
             (incf differences)
             (when (<= differences 5)
               (format report "~A: ~?~%" name control arguments))))
      (maphash (lambda (key value)
                 (multiple-value-bind (other present)
                     (gethash key reference)
                   (cond ((not present) (note "~S built but not extracted" key))
                         ((not (equalp value other))
                          (note "~S built ~S, extracted ~S" key value other)))))
               built)
      (maphash (lambda (key value)
                 (declare (ignore value))
                 (unless (nth-value 1 (gethash key built))
                   (note "~S extracted but not built" key)))
               reference))
    (when (plusp differences)
      (format report "~A: ~D difference~:P in total~%" name differences))
    differences))

(defun model-differences (built reference report)
  (loop for (name reader)
          in (list (list "elements" #'fhirpath::model-elements)
                   (list "target-profiles" #'fhirpath::model-target-profiles)
                   (list "bases" #'fhirpath::model-bases)
                   (list "primitives" #'fhirpath::model-primitives)
                   (list "known" #'fhirpath::model-known)
                   (list "constraints" #'fhirpath::model-constraints)
                   (list "path-constraints" #'fhirpath::model-path-constraints)
                   (list "primitive-regex" #'fhirpath::model-primitive-regex)
                   (list "bindings" #'fhirpath::model-bindings))
        sum (table-difference name (funcall reader built)
                              (funcall reader reference) report)))

(defun check-against-extraction (report)
  (let ((cache (%system-relative "vendor/fhir-spec/r4/")))
    (if (not (probe-file (merge-pathnames "profiles-types.json" cache)))
        (progn
          (format t "~&model: r4 parity SKIPPED — no vendor/fhir-spec/r4 ~
                     (run script/extract-fhir-model.lisp to populate it)~%")
          0)
        (let* ((definitions
                 (append (bundle-resources (merge-pathnames "profiles-types.json"
                                                            cache))
                         (bundle-resources (merge-pathnames "profiles-resources.json"
                                                            cache))))
               (differences (model-differences (fhirpath:build-model definitions)
                                               (fhirpath:r4-model) report)))
          (format t "~&model: r4 parity vs the extracted table: ~
                     ~:[~D difference~:P~;clean~]~%"
                  (zerop differences) differences)
          differences))))

(defun package-definitions (directory)
  (loop for file in (directory (merge-pathnames "StructureDefinition-*.json"
                                                directory))
        collect (jaysimd:parse (read-octets file))))

(defun package-model (directory)
  (fhirpath:build-model (package-definitions directory)))

(defun check-package-model (report)
  (let ((directory (%system-relative +r5-core-package+))
        (failures 0))
    (if (not (probe-file directory))
        (progn (format t "~&model: R5 package build SKIPPED — no ~A~%"
                       +r5-core-package+)
               0)
        (let ((model (package-model directory)))
          (flet ((check (control expected got)
                   (unless (equalp expected got)
                     (incf failures)
                     (format report "package model: ~A: expected ~S, got ~S~%"
                             control expected got))))
            (check "Patient is a known context" t
                   (and (fhirpath:known-context-p model "Patient") t))
            (check "Patient.contact is a known context" t
                   (and (fhirpath:known-context-p model "Patient.contact") t))
            (check "Patient.name types" '("HumanName")
                   (fhirpath:element-types model "Patient" "name"))
            (check "Observation.status cardinality" '(("code") 1 "1")
                   (fhirpath:element-definition model "Observation" "status"))
            (check "string is primitive" t
                   (and (fhirpath:model-primitive-p model "string") t))
            (check "id carries a value regex" t
                   (and (fhirpath:primitive-value-regex model "id") t))
            (check "Observation.status binding strength" "required"
                   (first (fhirpath:element-binding model "Observation.status")))
            (check "Patient carries dom-2" t
                   (and (member "dom-2"
                                (fhirpath:path-constraint-keys model "Patient")
                                :test #'equal)
                        t))
            (check "dom-2 has an expression" t
                   (and (second (fhirpath:constraint-definition model "dom-2"))
                        t))
            (check "Age subsumes to Quantity" t
                   (and (fhirpath:subsumes-p model "Age" "Quantity") t))
            ;; an element inside a datatype is keyed under that
            ;; datatype, so reaching it by its instance path takes a
            ;; walk, not a lookup — what a profile comparing a
            ;; snapshot restatement against the base model has to do
            (check "nested datatype path resolves" '("Element")
                   (fhirpath:element-types-at-path
                    model "MedicationRequest.dosageInstruction.doseAndRate"))
            (check "unresolvable path answers NIL" nil
                   (fhirpath:element-types-at-path
                    model "Patient.nosuchelement.deeper")))
          (format t "~&model: R5 package build: ~:[~D failure~:P~;all pass~]~%"
                  (zerop failures) failures)
          failures))))

(defparameter +r4-core-package+
  "vendor/fhir/packages/hl7.fhir.r4.core#4.0.1/")

(defparameter +r5-core-package+
  "vendor/fhir/packages/hl7.fhir.r5.core#5.0.0/")

(defun table-contains (name built reference report)
  (let ((failures 0))
    (maphash (lambda (key value)
               (multiple-value-bind (other present) (gethash key built)
                 (cond ((not present)
                        (incf failures)
                        (when (<= failures 5)
                          (format report "~A: ~S extracted but not built~%"
                                  name key)))
                       ((not (equalp other value))
                        (incf failures)
                        (when (<= failures 5)
                          (format report "~A: ~S built ~S, extracted ~S~%"
                                  name key other value))))))
             reference)
    failures))

(defun check-package-against-extraction (report)
  (let ((directory (%system-relative +r4-core-package+)))
    (if (not (probe-file directory))
        (progn
          (format t "~&model: r4 package parity SKIPPED — no ~A~%"
                  +r4-core-package+)
          0)
        (let* ((built (package-model directory))
               (reference (fhirpath:r4-model))
               (failures
                 (loop for (name reader)
                         in (list (list "elements" #'fhirpath::model-elements)
                                  (list "bases" #'fhirpath::model-bases)
                                  (list "primitives" #'fhirpath::model-primitives)
                                  (list "known" #'fhirpath::model-known)
                                  (list "constraints" #'fhirpath::model-constraints)
                                  (list "path-constraints"
                                        #'fhirpath::model-path-constraints)
                                  (list "primitive-regex"
                                        #'fhirpath::model-primitive-regex)
                                  (list "bindings" #'fhirpath::model-bindings))
                       sum (table-contains name (funcall reader built)
                                           (funcall reader reference) report))))
          (format t "~&model: r4 parity vs the R4 core package: ~
                     ~:[~D failure~:P~;clean~]~%"
                  (zerop failures) failures)
          failures))))

(defun run-suite (&key (errorp t))
  (let* ((report (make-string-output-stream))
         (failures (+ (check-against-extraction report)
                      (check-package-against-extraction report)
                      (check-package-model report))))
    (cond ((zerop failures) t)
          (errorp (error 'model-failure
                         :report (get-output-stream-string report)))
          (t (write-string (get-output-stream-string report) *standard-output*)
             nil))))
