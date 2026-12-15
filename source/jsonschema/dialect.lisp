;;; SPDX-FileCopyrightText: © 2023 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:schematicl-jsonschema)

(defparameter *dialect-names*
  '(:draft4 :draft6 :draft7 :draft2019-09 :draft2020-12))

(defparameter *dialect-uris*
  '(("http://json-schema.org/draft-04/schema" . :draft4)
    ("http://json-schema.org/draft-06/schema" . :draft6)
    ("http://json-schema.org/draft-07/schema" . :draft7)
    ("https://json-schema.org/draft/2019-09/schema" . :draft2019-09)
    ("https://json-schema.org/draft/2020-12/schema" . :draft2020-12)))

(defparameter *keyword-table*
  ;; name, kind of the value, vocabulary, first and last dialect
  '(("id" :id :core :draft4 :draft4)
    ("$id" :id :core :draft6 nil)
    ("$anchor" :anchor :core :draft2019-09 nil)
    ("$dynamicAnchor" :dynamic-anchor :core :draft2020-12 nil)
    ("$recursiveAnchor" :recursive-anchor :core :draft2019-09 :draft2019-09)
    ("$ref" :reference :core :draft4 nil)
    ("$recursiveRef" :reference :core :draft2019-09 :draft2019-09)
    ("$dynamicRef" :reference :core :draft2020-12 nil)
    ("definitions" :schema-map :core :draft4 nil)
    ("$defs" :schema-map :core :draft2019-09 nil)
    ("type" :type :validation :draft4 nil)
    ("enum" :values :validation :draft4 nil)
    ("const" :value :validation :draft6 nil)
    ("multipleOf" :positive-number :validation :draft4 nil)
    ("maximum" :number :validation :draft4 nil)
    ("minimum" :number :validation :draft4 nil)
    ("exclusiveMaximum" :boolean :validation :draft4 :draft4)
    ("exclusiveMinimum" :boolean :validation :draft4 :draft4)
    ("exclusiveMaximum" :number :validation :draft6 nil)
    ("exclusiveMinimum" :number :validation :draft6 nil)
    ("maxLength" :count :validation :draft4 nil)
    ("minLength" :count :validation :draft4 nil)
    ("pattern" :pattern :validation :draft4 nil)
    ("maxItems" :count :validation :draft4 nil)
    ("minItems" :count :validation :draft4 nil)
    ("uniqueItems" :boolean :validation :draft4 nil)
    ("maxContains" :count :validation :draft2019-09 nil)
    ("minContains" :count :validation :draft2019-09 nil)
    ("maxProperties" :count :validation :draft4 nil)
    ("minProperties" :count :validation :draft4 nil)
    ("required" :strings :validation :draft4 nil)
    ("dependentRequired" :strings-map :validation :draft2019-09 nil)
    ("properties" :schema-map :applicator :draft4 nil)
    ("patternProperties" :pattern-map :applicator :draft4 nil)
    ("additionalProperties" :schema :applicator :draft4 nil)
    ("dependencies" :dependencies :applicator :draft4 nil)
    ("dependentSchemas" :schema-map :applicator :draft2019-09 nil)
    ("propertyNames" :schema :applicator :draft6 nil)
    ("items" :schema-or-list :applicator :draft4 :draft2019-09)
    ("items" :schema :applicator :draft2020-12 nil)
    ("additionalItems" :schema :applicator :draft4 :draft2019-09)
    ("prefixItems" :schema-list :applicator :draft2020-12 nil)
    ("contains" :schema :applicator :draft6 nil)
    ("allOf" :schema-list :applicator :draft4 nil)
    ("anyOf" :schema-list :applicator :draft4 nil)
    ("oneOf" :schema-list :applicator :draft4 nil)
    ("not" :schema :applicator :draft4 nil)
    ("if" :schema :applicator :draft7 nil)
    ("then" :schema :applicator :draft7 nil)
    ("else" :schema :applicator :draft7 nil)
    ("unevaluatedItems" :schema :applicator :draft2019-09 :draft2019-09)
    ("unevaluatedProperties" :schema :applicator :draft2019-09 :draft2019-09)
    ("unevaluatedItems" :schema :unevaluated :draft2020-12 nil)
    ("unevaluatedProperties" :schema :unevaluated :draft2020-12 nil)
    ("contentSchema" :schema :content :draft2019-09 nil)))

(defstruct (dialect (:copier nil))
  (name nil :type keyword :read-only t)
  ;; keyword name -> (kind . vocabulary)
  (keywords (make-hash-table :test 'equal) :type hash-table :read-only t))

(defun dialect-index (name)
  (position name *dialect-names*))

(defun make-standard-dialect (name)
  (let ((dialect (make-dialect :name name))
        (index (dialect-index name)))
    (loop for (keyword kind vocabulary first last) in *keyword-table*
          do (when (and (>= index (dialect-index first))
                        (or (null last) (<= index (dialect-index last))))
               (setf (gethash keyword (dialect-keywords dialect))
                     (cons kind vocabulary))))
    dialect))

(defparameter *dialects*
  (loop for name in *dialect-names*
        collect (cons name (make-standard-dialect name))))

(defun standard-dialect (name)
  "The dialect called NAME, one of the keywords in *DIALECT-NAMES*."
  (or (cdr (assoc name *dialects*))
      (schema-error nil "Unknown dialect ~s; the dialects are ~{~s~^, ~}."
                    name *dialect-names*)))

(defun dialect-at-least-p (dialect name)
  (>= (dialect-index (dialect-name dialect)) (dialect-index name)))

(defun keyword-kind (dialect keyword)
  "The kind of the value of KEYWORD in DIALECT, or NIL when the dialect
does not know the keyword."
  (car (gethash keyword (dialect-keywords dialect))))

(defun vocabulary-name (uri)
  "The vocabulary that the vocabulary URI names, or NIL."
  (let ((marker (search "/vocab/" uri)))
    (when (and marker
               (or (eql 0 (search "https://json-schema.org/draft/2019-09/" uri))
                   (eql 0 (search "https://json-schema.org/draft/2020-12/" uri))))
      (cdr (assoc (subseq uri (+ marker 7))
                  '(("core" . :core) ("applicator" . :applicator)
                    ("validation" . :validation) ("unevaluated" . :unevaluated)
                    ("meta-data" . :meta-data) ("format" . :format)
                    ("format-annotation" . :format)
                    ("format-assertion" . :format) ("content" . :content))
                  :test #'string=)))))

(defun restrict-dialect (dialect vocabularies location)
  "DIALECT with the keywords of the vocabularies that the object
VOCABULARIES, the value of $vocabulary, lists."
  (let ((enabled (list :core))
        (restricted (make-dialect :name (dialect-name dialect))))
    (loop for (uri . required) in (json-object-members vocabularies)
          do (let ((name (vocabulary-name uri)))
               (cond (name (push name enabled))
                     ((eq required :true)
                      (schema-error location "Unknown required vocabulary ~a."
                                    uri)))))
    (maphash (lambda (keyword entry)
               (when (member (cdr entry) enabled)
                 (setf (gethash keyword (dialect-keywords restricted)) entry)))
             (dialect-keywords dialect))
    restricted))
