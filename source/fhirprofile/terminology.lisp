;;; SPDX-FileCopyrightText: © 2024 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:schematicl-fhirprofile)

(defstruct (terminology (:constructor %make-terminology
                         (codesystems valuesets)))
  (codesystems nil :read-only t)        ; url -> hash of codes
  (valuesets nil :read-only t)          ; url -> composition
  (expansions (make-hash-table :test 'equal) :read-only t))

(defun %collect-codes (concepts codes)
  (loop for concept across (or concepts #())
        do (let ((code (gethash "code" concept)))
             (when code (setf (gethash code codes) t))
             (%collect-codes (gethash "concept" concept) codes))))

(defun %strip-version (url)
  (let ((bar (position #\| url)))
    (if bar (subseq url 0 bar) url)))

(defun %composition (compose)
  (let ((open nil))
    (flet ((convert (clauses)
             (let ((result '()))
               (loop for clause across (or clauses #())
                     do (let ((filter (gethash "filter" clause)))
                          ;; presence is not enough -- an empty filter
                          ;; list does not open the value set
                          (if (plusp (length (or filter #())))
                              (setf open t)
                              (let ((entry (make-hash-table :test 'equal)))
                                (multiple-value-bind (system presentp)
                                    (gethash "system" clause)
                                  (when presentp
                                    (setf (gethash "system" entry) system)))
                                (multiple-value-bind (concepts presentp)
                                    (gethash "concept" clause)
                                  (when presentp
                                    (setf (gethash "codes" entry)
                                          (map 'vector
                                               (lambda (concept)
                                                 (gethash "code" concept))
                                               (or concepts #())))))
                                (multiple-value-bind (imports presentp)
                                    (gethash "valueSet" clause)
                                  (when presentp
                                    (setf (gethash "import" entry)
                                          (map 'vector #'%strip-version
                                               (or imports #())))))
                                (push entry result)))))
               (coerce (nreverse result) 'vector))))
      ;; both lists are converted before OPEN is read
      (let* ((include (convert (gethash "include" compose)))
             (exclude (convert (gethash "exclude" compose)))
             (composition (make-hash-table :test 'equal)))
        (setf (gethash "include" composition) include
              (gethash "exclude" composition) exclude
              (gethash "open" composition) open)
        composition))))

(defun build-terminology (resources)
  "Code system and value set tables from parsed terminology resources."
  (let ((codesystems (make-hash-table :test 'equal))
        (valuesets (make-hash-table :test 'equal)))
    (map nil
         (lambda (resource)
           (let ((type (gethash "resourceType" resource))
                 (url (gethash "url" resource)))
             (when url
               (cond
                 ((and (equal type "CodeSystem")
                       (equal (gethash "content" resource) "complete")
                       (not (gethash url codesystems)))
                  (let ((codes (make-hash-table :test 'equal)))
                    (%collect-codes (gethash "concept" resource) codes)
                    (when (plusp (hash-table-count codes))
                      (setf (gethash url codesystems) codes))))
                 ((and (equal type "ValueSet")
                       (gethash "compose" resource)
                       (not (gethash url valuesets)))
                  (setf (gethash url valuesets)
                        (%composition (gethash "compose" resource))))))))
         resources)
    (%make-terminology codesystems valuesets)))

(defvar *r4-terminology* nil)

(defun r4-terminology ()
  (or *r4-terminology*
      (setf *r4-terminology*
            (let* ((path (merge-pathnames
                          "source/fhirpath/model/r4-terminology.json"
                          (asdf:system-source-directory "schematicl-fhirpath")))
                   (raw (jaysimd:parse
                         (with-open-file (in path :element-type
                                                  '(unsigned-byte 8))
                           (let ((octets (make-array (file-length in)
                                                     :element-type
                                                     '(unsigned-byte 8))))
                             (read-sequence octets in)
                             octets))))
                   (codesystems (make-hash-table :test 'equal)))
              (maphash (lambda (url codes)
                         (let ((set (make-hash-table :test 'equal
                                                     :size (length codes))))
                           (loop for code across codes
                                 do (setf (gethash code set) t))
                           (setf (gethash url codesystems) set)))
                       (gethash "codesystems" raw))
              (%make-terminology codesystems (gethash "valuesets" raw))))))

(defun expand-valueset (terminology url &optional cache)
  (if (and cache (eq (first cache) terminology))
      (values (second cache) (third cache) (fourth cache))
      (multiple-value-bind (kind data index) (%expand-valueset terminology url)
        (when cache
          (setf (first cache) terminology
                (second cache) kind
                (third cache) data
                (fourth cache) index))
        (values kind data index))))

(defun octet-index (codes)
  (let ((index (make-hash-table)))
    (flet ((utf8 (string)
             (sb-ext:string-to-octets string :external-format :utf-8)))
      (maphash (lambda (code entry)
                 (let* ((octets (utf8 code))
                        (hash (octets-hash octets 0 (length octets))))
                   (push (list* octets (car entry) (mapcar #'utf8 (cdr entry)))
                         (gethash hash index))))
               codes))
    index))

(defun %expand-valueset (terminology url)
  (multiple-value-bind (cached presentp)
      (gethash url (terminology-expansions terminology))
    (when presentp
      (return-from %expand-valueset
        (values (first cached) (second cached) (third cached)))))
  ;; cycle guard: mark in-progress as open
  (setf (gethash url (terminology-expansions terminology)) (list :open nil nil))
  (let ((composition (gethash url (terminology-valuesets terminology)))
        (codes (make-hash-table :test 'equal))
        (open nil))
    (if (null composition)
        (setf open t)
        (progn
          (when (gethash "open" composition)
            (setf open t))
          (loop for clause across (or (gethash "include" composition) #())
                do (multiple-value-bind (clause-open)
                       (apply-clause terminology clause codes :include)
                     (when clause-open (setf open t))))
          (loop for clause across (or (gethash "exclude" composition) #())
                do (apply-clause terminology clause codes :exclude))))
    (let ((result (if (and open (zerop (hash-table-count codes)))
                      (list :open nil nil)
                      (list (if open :partial :codes) codes (octet-index codes)))))
      (setf (gethash url (terminology-expansions terminology)) result)
      (values (first result) (second result) (third result)))))

(defun apply-clause (terminology clause codes mode)
  (let ((system (gethash "system" clause))
        (concept-codes (gethash "codes" clause))
        (imports (gethash "import" clause))
        (open nil))
    (flet ((put (system code)
             (let ((entry (gethash code codes)))
               (ecase mode
                 (:include
                  (if entry
                      (setf (car entry) t
                            (cdr entry) (adjoin system (cdr entry)
                                                :test #'string=))
                      (setf (gethash code codes) (cons t (list system)))))
                 (:exclude
                  ;; a bare code stays known (the original keyed the
                  ;; bare code separately and never removed it)
                  (when entry
                    (setf (cdr entry)
                          (remove system (cdr entry) :test #'string=))))))))
      (cond
        ((and system concept-codes)
         (loop for code across concept-codes do (put system code)))
        (system
         (let ((known (gethash system (terminology-codesystems terminology))))
           (if known
               (maphash (lambda (code flag)
                          (declare (ignore flag))
                          (put system code))
                        known)
               (setf open t))))
        (imports
         (loop for import across imports
               do (multiple-value-bind (kind data)
                      (expand-valueset terminology import)
                    (case kind
                      ((:codes :partial)
                       (maphash (lambda (code imported)
                                  (let ((entry (gethash code codes)))
                                    (ecase mode
                                      (:include
                                       (if entry
                                           (setf (car entry)
                                                 (or (car entry) (car imported))
                                                 (cdr entry)
                                                 (union (cdr entry) (cdr imported)
                                                        :test #'string=))
                                           (setf (gethash code codes)
                                                 (cons (car imported)
                                                       (copy-list (cdr imported))))))
                                      (:exclude
                                       (when entry
                                         (when (car imported)
                                           (setf (car entry) nil))
                                         (setf (cdr entry)
                                               (set-difference (cdr entry)
                                                               (cdr imported)
                                                               :test #'string=))
                                         (unless (or (car entry) (cdr entry))
                                           (remhash code codes)))))))
                                data)
                       (when (eq kind :partial) (setf open t)))
                      (t (setf open t))))))
        (t (setf open t))))
    open))

(defun code-in-valueset-octets (terminology url strings cstart cend
                                system-start system-end &optional cache)
  (declare (type jaysimd:octet-vector strings)
           (type fixnum cstart cend))
  (multiple-value-bind (kind codes index) (expand-valueset terminology url cache)
    (declare (ignore codes))
    (case kind
      (:open :unknown)
      (t
       (let ((hit
               (and (not (eq system-start :malformed))
                    (loop for (octets bare-p . systems)
                            in (gethash (octets-hash strings cstart cend)
                                        index)
                          thereis (and (octets= strings cstart cend octets)
                                       (if system-start
                                           (loop for system in systems
                                                 thereis (octets=
                                                          strings system-start
                                                          system-end system))
                                           bare-p))))))
         (cond (hit :in)
               ((eq kind :partial) :unknown)
               (t :out)))))))

(defun code-in-valueset (terminology url system code &optional cache)
  (multiple-value-bind (kind codes) (expand-valueset terminology url cache)
    (case kind
      (:open :unknown)
      (t
       (let* ((entry (gethash code codes))
              (hit (and entry
                        (cond ((null system) (car entry))
                              ((stringp system)
                               (member system (cdr entry) :test #'string=))
                              ;; a non-string system never matched
                              ;; anything in the old string-keyed table
                              (t nil)))))
         (cond (hit :in)
               ((eq kind :partial) :unknown)
               (t :out)))))))
