;;; SPDX-FileCopyrightText: © 2023 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:schematicl-jsonschema)

(defstruct (node (:copier nil))
  raw                    ; the value tree: a JSON-OBJECT, :TRUE or :FALSE
  tokens                 ; JSON Pointer tokens from the document root
  document
  dialect
  base-uri
  resource               ; the node that is the root of this node's resource
  (keywords '())         ; association list from keyword name to parsed value
  (dynamic-anchor nil)   ; the name this node declares with $dynamicAnchor
  (recursive-anchor nil) ; true for $recursiveAnchor: true
  (dynamic-anchors '())) ; on a resource root: (name . node) of the resource

(defmethod print-object ((node node) stream)
  (print-unreadable-object (node stream :type t)
    (write-string (node-location node) stream)))

(defstruct (document (:copier nil))
  uri
  raw
  root
  (nodes (make-hash-table :test 'equal))) ; JSON Pointer -> node

(defstruct (reference (:copier nil))
  keyword
  uri                    ; absolute, with fragment
  source                 ; the node that holds the reference
  (target nil))

(defstruct (context (:copier nil))
  default-dialect
  resolver
  (resources (make-hash-table :test 'equal)) ; URI without fragment -> node
  (anchors (make-hash-table :test 'equal))   ; "URI#name" -> node
  (dialects (make-hash-table :test 'equal))  ; metaschema URI -> dialect
  (pending '())
  (node-count 0))

(defun node-location (node)
  (format nil "~a#~a" (document-uri (node-document node))
          (pointer-string (node-tokens node))))

(defun node-keyword (node name)
  "The parsed value of the keyword NAME of NODE, or NIL."
  (cdr (assoc name (node-keywords node) :test #'string=)))

(defvar *input-hashes* :none
  "A list while a schema is compiled for a cache: (location . hash) of
every document read, the location NIL for the schema itself.")

(defun hash-text (data)
  "The MD5 hash of DATA as hexadecimal text. DATA is a vector of bytes,
a string, or a value tree, which is hashed as it prints."
  (format nil "~(~{~2,'0x~}~)"
          (coerce
           (typecase data
             ((simple-array (unsigned-byte 8) (*))
              (sb-md5:md5sum-sequence data))
             (string (sb-md5:md5sum-string data :external-format :utf-8))
             (t (sb-md5:md5sum-string
                 (with-standard-io-syntax (prin1-to-string data))
                 :external-format :utf-8)))
           'list)))

(defun note-input (location data)
  (when (listp *input-hashes*)
    (push (cons location (hash-text data)) *input-hashes*)))

(defun parse-json (input location)
  "The value tree of INPUT: JSON text as a string or a vector of bytes,
a pathname, a jaysimd document or a jaysimd tape."
  (handler-case
      (flet ((tree (tape)
               (read-value (jaysimd:tape-words tape)
                           (jaysimd:tape-strings tape) 1)))
        (etypecase input
          (jaysimd:tape
           (let ((tree (tree input)))
             (note-input location tree)
             tree))
          (jaysimd:document (parse-json (jaysimd:document-tape input) location))
          (pathname
           (with-open-file (stream input :element-type '(unsigned-byte 8))
             (let ((octets (make-array (file-length stream)
                                       :element-type '(unsigned-byte 8))))
               (read-sequence octets stream)
               (parse-json octets location))))
          (string
           (note-input location input)
           (tree (jaysimd:build-tape input)))
          ((vector (unsigned-byte 8))
           (let ((octets (coerce input '(simple-array (unsigned-byte 8) (*)))))
             (note-input location octets)
             (tree (jaysimd:build-tape octets))))))
    (jaysimd:json-parse-error (condition)
      (schema-error location "The schema is not valid JSON: ~a" condition))))

(defun retrieve (context uri)
  "The value tree of the document at URI, or NIL when it is unknown."
  (let ((builtin (cdr (assoc uri *metaschemas* :test #'string=))))
    (if builtin
        (parse-json builtin uri)
        (let ((found (funcall (context-resolver context) uri)))
          (and found (parse-json found uri))))))

(defun schema-dialect (context uri location)
  "The dialect that the value URI of $schema names."
  (let* ((key (multiple-value-bind (base fragment) (split-fragment uri)
                (if (or (null fragment) (string= fragment "")) base uri)))
         (standard (cdr (assoc key *dialect-uris* :test #'string=))))
    (cond (standard (standard-dialect standard))
          ((gethash key (context-dialects context)))
          (t
           (let* ((raw (or (retrieve context key)
                           (schema-error location "Unknown dialect ~a." uri)))
                  (parent (and (json-object-p raw) (member-value raw "$schema")))
                  (base (if (and (stringp parent) (string/= parent uri))
                            (schema-dialect context parent location)
                            (schema-error
                             location
                             "The metaschema ~a names no known dialect." uri)))
                  (vocabularies (member-value raw "$vocabulary")))
             (setf (gethash key (context-dialects context))
                   (if (json-object-p vocabularies)
                       (restrict-dialect base vocabularies location)
                       base)))))))

(defparameter *type-names*
  '("null" "boolean" "object" "array" "number" "string" "integer"))

(defun check-constant (value location)
  "Signal an error when VALUE, a constant of a schema, contains a number
too small to be represented."
  (cond ((tape:tiny-p value)
         (schema-error location "A number of the schema is below 1e~d in ~
magnitude." tape:+tiny-exponent+))
        ((simple-vector-p value)
         (map nil (lambda (element) (check-constant element location)) value))
        ((json-object-p value)
         (loop for (nil . member) in (json-object-members value)
               do (check-constant member location)))))

(defun register-anchor (context node name)
  (setf (gethash (format nil "~a#~a" (node-base-uri node) name)
                 (context-anchors context))
        node))

(defun build-node (context document raw tokens parent)
  "The node for the subschema RAW at the JSON Pointer TOKENS of
DOCUMENT. PARENT is the node of the enclosing schema, NIL at the root."
  (let ((node (make-node :raw raw :tokens tokens :document document
                         :dialect (if parent
                                      (node-dialect parent)
                                      (context-default-dialect context))
                         :base-uri (if parent
                                       (node-base-uri parent)
                                       (document-uri document))
                         :resource (and parent (node-resource parent)))))
    (incf (context-node-count context))
    (unless parent
      (setf (node-resource node) node
            (document-root document) node)
      (unless (gethash (document-uri document) (context-resources context))
        (setf (gethash (document-uri document) (context-resources context))
              node)))
    (setf (gethash (pointer-string tokens) (document-nodes document)) node)
    (cond ((member raw '(:true :false)))
          ((json-object-p raw) (build-keywords context node))
          (t (schema-error (node-location node)
                           "A schema must be an object or a boolean.")))
    node))

(defun build-keywords (context node)
  (let* ((raw (node-raw node))
         (location (node-location node))
         (schema-uri (member-value raw "$schema")))
    (when (and (stringp schema-uri)
               (or (eq (node-resource node) node)
                   (stringp (member-value raw "$id"))
                   (stringp (member-value raw "id"))))
      (setf (node-dialect node) (schema-dialect context schema-uri location)))
    (let* ((dialect (node-dialect node))
           (id (member-value raw (if (dialect-at-least-p dialect :draft6)
                                     "$id"
                                     "id")))
           (reference-only (and (not (dialect-at-least-p dialect :draft2019-09))
                                (stringp (member-value raw "$ref")))))
      (unless reference-only
        (when (and (stringp id) (string/= id ""))
          (multiple-value-bind (base fragment)
              (split-fragment (resolve-uri id (node-base-uri node)))
            (unless (char= (char id 0) #\#)
              (setf (node-base-uri node) base
                    (node-resource node) node
                    (gethash base (context-resources context)) node))
            (when (and fragment (string/= fragment ""))
              (register-anchor context node fragment))))
        (let ((anchor (member-value raw "$anchor")))
          (when (and (stringp anchor) (keyword-kind dialect "$anchor"))
            (register-anchor context node anchor)))
        (let ((anchor (member-value raw "$dynamicAnchor")))
          (when (and (stringp anchor) (keyword-kind dialect "$dynamicAnchor"))
            (register-anchor context node anchor)
            (setf (node-dynamic-anchor node) anchor)
            (push (cons anchor node)
                  (node-dynamic-anchors (node-resource node)))))
        (when (and (eq (member-value raw "$recursiveAnchor") :true)
                   (keyword-kind dialect "$recursiveAnchor"))
          (setf (node-recursive-anchor node) t)))
      (loop for (name . value) in (first-occurrences raw)
            do (let ((kind (keyword-kind dialect name)))
                 (when (and kind
                            (not (member kind '(:id :anchor :dynamic-anchor
                                                :recursive-anchor)))
                            (or (not reference-only) (string= name "$ref")))
                   (push (cons name (parse-keyword context node name kind value))
                         (node-keywords node)))))
      (setf (node-keywords node) (nreverse (node-keywords node))))))

(defun parse-keyword (context node name kind value)
  "The parsed form of the VALUE of the keyword NAME of NODE, according
to KIND. Signals SCHEMA-ERROR when the value is malformed."
  (labels ((bad ()
             (schema-error (node-location node)
                           "Malformed value of the keyword ~a." name))
           (child (value &rest more)
             (build-node context (node-document node) value
                         (append (node-tokens node) (list name) more)
                         node))
           (children (vector)
             (loop for element across vector
                   for i from 0
                   collect (child element (princ-to-string i))))
           (strings (value)
             (if (and (simple-vector-p value) (every #'stringp value))
                 (coerce value 'list)
                 (bad)))
           (members (value)
             (if (json-object-p value) (first-occurrences value) (bad)))
           (pattern (source)
             (if (stringp source)
                 (handler-case (tape:compile-pattern source)
                   (tape:pattern-refused (condition)
                     (schema-error (node-location node)
                                   "The keyword ~a holds a pattern that ~
                                    cannot be matched, ~s: ~a"
                                   name source
                                   (tape:pattern-refused-reason condition))))
                 (bad))))
    (ecase kind
      (:schema (child value))
      (:schema-list
       (if (simple-vector-p value) (children value) (bad)))
      (:schema-map
       (loop for (key . member) in (members value)
             collect (cons key (child member key))))
      (:schema-or-list
       (if (simple-vector-p value)
           (cons :list (children value))
           (child value)))
      (:dependencies
       (loop for (key . member) in (members value)
             collect (cons key (if (simple-vector-p member)
                                   (cons :required (strings member))
                                   (child member key)))))
      (:pattern (pattern value))
      (:pattern-map
       (loop for (key . member) in (members value)
             collect (cons (pattern key) (child member key))))
      (:type
       (let ((types (if (stringp value) (list value) (strings value))))
         (unless (and types
                      (every (lambda (type)
                               (member type *type-names* :test #'string=))
                             types))
           (bad))
         types))
      (:values
       (unless (simple-vector-p value) (bad))
       (check-constant value (node-location node))
       value)
      (:value
       (check-constant value (node-location node))
       value)
      (:number (if (rationalp value) value (bad)))
      (:positive-number
       (if (and (rationalp value) (plusp value)) value (bad)))
      (:count (if (and (integerp value) (>= value 0)) value (bad)))
      (:boolean (if (member value '(:true :false)) value (bad)))
      (:strings (strings value))
      (:strings-map
       (loop for (key . member) in (members value)
             collect (cons key (strings member))))
      (:reference
       (unless (stringp value) (bad))
       (let ((reference (make-reference
                         :keyword name :source node
                         :uri (resolve-uri value (node-base-uri node)))))
         (push reference (context-pending context))
         reference)))))

(defun load-document (context uri raw)
  "Build the nodes of the document RAW retrieved from URI; returns its
root node."
  (build-node context (make-document :uri uri :raw raw) raw '() nil))

(defun find-resource (context base location)
  (or (gethash base (context-resources context))
      (let ((raw (retrieve context base)))
        (and raw (load-document context base raw)))
      (schema-error location "Unresolvable reference to ~s." base)))

(defun node-at (context resource tokens location)
  "The node at the JSON Pointer TOKENS relative to the root of RESOURCE."
  (let* ((document (node-document resource))
         (nodes (document-nodes document))
         (all (append (node-tokens resource) tokens)))
    (or (gethash (pointer-string all) nodes)
        (let ((raw (document-raw document))
              (ancestor (document-root document))
              (path '()))
          (flet ((missing ()
                   (schema-error location "Unresolvable JSON Pointer ~s."
                                 (pointer-string tokens))))
            (dolist (token all)
              (setf raw
                    (cond ((json-object-p raw)
                           (or (member-value raw token) (missing)))
                          ((simple-vector-p raw)
                           (let ((index (and (plusp (length token))
                                             (every #'digit-char-p token)
                                             (parse-integer token))))
                             (if (and index (< index (length raw)))
                                 (aref raw index)
                                 (missing))))
                          (t (missing))))
              (setf path (append path (list token)))
              (let ((known (gethash (pointer-string path) nodes)))
                (when known (setf ancestor known)))))
          (build-node context document raw all ancestor)))))

(defun find-target (context uri location)
  "The node that the absolute URI reference URI names."
  (multiple-value-bind (base fragment) (split-fragment uri)
    (let ((resource (find-resource context base location))
          (fragment (and fragment (percent-decode fragment))))
      (cond ((or (null fragment) (string= fragment "")) resource)
            ((char= (char fragment 0) #\/)
             (node-at context resource (pointer-tokens fragment) location))
            (t (or (gethash (format nil "~a#~a" base fragment)
                            (context-anchors context))
                   (schema-error location "Unresolvable reference to ~s."
                                 uri)))))))

(defun link (context)
  "Resolve every pending reference of CONTEXT."
  (loop while (context-pending context)
        do (let ((reference (pop (context-pending context))))
             (setf (reference-target reference)
                   (find-target context (reference-uri reference)
                                (node-location (reference-source reference)))))))

(defun load-schema (raw default-dialect resolver)
  "The root node of the schema RAW, a value tree, with every reference
resolved, and the context of the compilation as second value."
  (let* ((context (make-context
                   :default-dialect (standard-dialect default-dialect)
                   :resolver resolver))
         (root (load-document context "" raw)))
    (link context)
    (values root context)))
