;;;; SPDX-License-Identifier: AGPL-3.0-or-later

(defpackage #:schematicl-fhirprofile/test
  (:use #:cl)
  (:local-nicknames (#:fhirprofile #:schematicl-fhirprofile))
  (:export #:run-suite))

(in-package #:schematicl-fhirprofile/test)

(defun %system-relative (subpath)
  (merge-pathnames subpath (asdf:system-source-directory "schematicl-fhirprofile")))

(defun read-octets (path)
  (with-open-file (in path :element-type '(unsigned-byte 8))
    (let ((octets (make-array (file-length in)
                              :element-type '(unsigned-byte 8))))
      (read-sequence octets in)
      octets)))

(defun load-example (name)
  (jaysimd:parse
   (read-octets (%system-relative (format nil "vendor/fhirpath/input/~A" name)))))

(defun load-test-profile (name)
  (fhirprofile:load-profile
   (jaysimd:parse
    (read-octets (%system-relative (format nil "test/profiles/~A" name))))
   (schematicl-fhirpath:r4-model)))

(defparameter +r4-core-package+
  "vendor/fhir/packages/hl7.fhir.r4.core#4.0.1/")

(defparameter +us-core-package+
  "vendor/fhir/packages/hl7.fhir.us.core#6.1.0/")

(defun package-profile (directory name)
  (fhirprofile:load-profile
   (jaysimd:parse
    (read-octets (merge-pathnames (format nil "StructureDefinition-~A.json" name)
                                  directory)))
   (schematicl-fhirpath:r4-model)))

(defun terminology-from-package (directory)
  (fhirprofile::build-terminology
   (loop for file in (append
                      (directory (merge-pathnames "CodeSystem-*.json" directory))
                      (directory (merge-pathnames "ValueSet-*.json" directory)))
         for resource = (ignore-errors (jaysimd:parse (read-octets file)))
         when resource collect resource)))

(defun terminology-parity (directory)
  (let ((built (terminology-from-package directory))
        (gold (fhirprofile::r4-terminology))
        (codes 0) (sets 0))
    (flet ((clause= (a b)
             (and (equal (gethash "system" a) (gethash "system" b))
                  (equalp (gethash "codes" a) (gethash "codes" b))
                  (equalp (gethash "import" a) (gethash "import" b)))))
      (maphash (lambda (url set)
                 (let ((g (gethash url (fhirprofile::terminology-codesystems gold))))
                   (unless (and g
                                (= (hash-table-count set) (hash-table-count g))
                                (block same
                                  (maphash (lambda (code flag)
                                             (declare (ignore flag))
                                             (unless (gethash code g)
                                               (return-from same nil)))
                                           set)
                                  t))
                     (incf codes))))
               (fhirprofile::terminology-codesystems built))
      (maphash (lambda (url composition)
                 (let ((g (gethash url (fhirprofile::terminology-valuesets gold))))
                   (unless (and g
                                (eq (and (gethash "open" composition) t)
                                    (and (gethash "open" g) t))
                                (= (length (gethash "include" composition))
                                   (length (gethash "include" g)))
                                (= (length (gethash "exclude" composition))
                                   (length (gethash "exclude" g)))
                                (every #'clause= (gethash "include" composition)
                                       (gethash "include" g))
                                (every #'clause= (gethash "exclude" composition)
                                       (gethash "exclude" g)))
                     (incf sets))))
               (fhirprofile::terminology-valuesets built)))
    (values codes sets)))

(defun validate-resource* (resource &rest arguments)
  (apply #'fhirprofile:validate-resource resource
         :model (schematicl-fhirpath:r4-model) arguments))

(defun json-encode (value)
  (with-output-to-string (out)
    (labels ((emit (value)
               (cond ((eq value t) (write-string "true" out))
                     ((null value) (write-string "false" out))
                     ((eq value :null) (write-string "null" out))
                     ((integerp value) (princ value out))
                     ((floatp value)
                      (format out "~F" value))
                     ((stringp value)
                      (write-char #\" out)
                      (loop for char across value
                            do (case char
                                 (#\" (write-string "\\\"" out))
                                 (#\\ (write-string "\\\\" out))
                                 (#\Newline (write-string "\\n" out))
                                 (#\Return (write-string "\\r" out))
                                 (#\Tab (write-string "\\t" out))
                                 (t (if (< (char-code char) 32)
                                        (format out "\\u~4,'0X"
                                                (char-code char))
                                        (write-char char out)))))
                      (write-char #\" out))
                     ((hash-table-p value)
                      (write-char #\{ out)
                      (let ((first t))
                        (maphash (lambda (k v)
                                   (unless first (write-char #\, out))
                                   (setf first nil)
                                   (emit k)
                                   (write-char #\: out)
                                   (emit v))
                                 value))
                      (write-char #\} out))
                     ((vectorp value)
                      (write-char #\[ out)
                      (loop for element across value
                            for index from 0
                            do (when (plusp index) (write-char #\, out))
                               (emit element))
                      (write-char #\] out))
                     (t (error "cannot encode ~S" value)))))
      (emit value))))

(defvar *compiled-cache* (make-hash-table :test 'equal))

(defun conforms-on-tape (resource &optional profile)
  (conforms-on-tape* resource (when profile (list profile))))

(defun conforms-on-tape* (resource profiles)
  (let* ((type (gethash "resourceType" resource))
         (key (cons type profiles))
         (validator (or (gethash key *compiled-cache*)
                        (setf (gethash key *compiled-cache*)
                              (fhirprofile:compile-conformance-validator
                               type :profiles profiles
                               :model (schematicl-fhirpath:r4-model)))))
         (document (jaysimd:parse-document
                    (sb-ext:string-to-octets (json-encode resource)
                                             :external-format :utf-8))))
    (and (funcall validator document) t)))

(defun jobj (&rest pairs)
  (let ((table (make-hash-table :test 'equal)))
    (loop for (key value) on pairs by #'cddr
          do (setf (gethash key table) value))
    table))

(defparameter +examples+
  ;; explanationofbenefit-example.json is deliberately absent: the
  ;; fhir-test-cases copy is a trimmed FHIRPath fixture missing the
  ;; R4-required outcome/insurance/provider, and the validator
  ;; correctly rejects it
  '("patient-example.json" "observation-example.json"
    "questionnaire-example.json" "valueset-example-expansion.json"
    "appointment-examplereq.json" "patient-name-extensions.json"))

(defparameter +root-violating-examples+
  ;; (file key path): FHIRPath fixtures that are invalid on purpose and
  ;; violate a ROOT invariant, which neither tier evaluated before the
  ;; root-constraint work. fhir-test-cases duplicates the CodeSystem's
  ;; first concept code (marked "wrong!" upstream) so that testCombine1's
  ;; isDistinct() answers false, which is csd-1; the container example's
  ;; contained Organization carries nothing but an id, which is org-1.
  ;; Both rejections are spec-correct, so the files stay as two-sided
  ;; fixtures rather than being dropped.
  '(("codesystem-example.json" "csd-1" "CodeSystem")
    ("patient-container-example.json" "org-1" "Patient.contained")))

(defun copy-json (value)
  (cond ((hash-table-p value)
         (let ((copy (make-hash-table :test 'equal
                                      :size (hash-table-count value))))
           (maphash (lambda (k v) (setf (gethash k copy) (copy-json v)))
                    value)
           copy))
        ((and (vectorp value) (not (stringp value)))
         (map 'simple-vector #'copy-json value))
        (t value)))

(defun mutate (resource &rest operations)
  (let ((copy (copy-json resource)))
    (loop for (steps operation value) in operations
          do (let ((node copy))
               (dolist (step (butlast steps))
                 (setf node (if (integerp step)
                                (svref node step)
                                (gethash step node))))
               (let ((last-step (first (last steps))))
                 (ecase operation
                   (:set (setf (gethash last-step node) value))
                   (:remove (remhash last-step node))))))
    copy))

(defun bundle (type &rest entries)
  (jobj "resourceType" "Bundle" "type" type
        "entry" (coerce entries 'simple-vector)))

(defun entry (&key url resource (request "POST") (target "Patient") responsep)
  (apply #'jobj (append (when url (list "fullUrl" url))
                        (when resource (list "resource" resource))
                        ;; bdl-4 makes a response mandatory in a
                        ;; history bundle, where the bdl-7 exemption is
                        (when responsep
                          (list "response" (jobj "status" "200 OK")))
                        (when request
                          (list "request" (jobj "method" request
                                                "url" target))))))

(defun contained-patient (&rest contained)
  (mutate (load-example "patient-example.json")
          `(("contained") :set ,(coerce contained 'simple-vector))))

(defun dated-identifiers (patient count)
  (mutate patient
          (list '("identifier") :set
                (let ((identifier (svref (gethash "identifier" patient) 0)))
                  (coerce (loop repeat count
                                collect (copy-json identifier))
                          'simple-vector)))))

(defun organization (&rest pairs)
  (apply #'jobj "resourceType" "Organization" pairs))

(defun versioned-organization (version)
  (organization "name" "Acme" "meta" (jobj "versionId" version)))

(defparameter +root-cases+
  ;; (name builder expected-key): the constraints that live on a
  ;; resource's root element and fire nowhere else. Both tiers evaluate
  ;; them, so every case is also a parity case; a NIL key means the
  ;; resource must come out clean.
  (list
   (list "org-1 violated" (lambda () (organization "id" "x")) "org-1")
   (list "org-1 satisfied" (lambda () (organization "name" "Acme")) nil)
   ;; dom-2 would reject this one, but it is undecidable here (see the
   ;; probe below); what the case pins is that both tiers walk a
   ;; contained resource's own contained resource alike
   (list "nested contained resources"
         (lambda () (contained-patient
                     (organization "id" "o" "name" "Acme"
                                   "contained" (vector (jobj "resourceType"
                                                             "Patient")))))
         nil)
   (list "dom-4 contained meta.versionId"
         (lambda () (contained-patient
                     (organization "id" "o" "name" "Acme"
                                   "meta" (jobj "versionId" "2"))))
         "dom-4")
   (list "dom-5 contained meta.security"
         (lambda () (contained-patient
                     (organization "id" "o" "name" "Acme"
                                   "meta" (jobj "security"
                                                (vector (jobj "code" "N"))))))
         "dom-5")
   (list "obs-6 value beside dataAbsentReason"
         (lambda () (mutate (load-example "observation-example.json")
                            `(("dataAbsentReason")
                              :set ,(jobj "text" "unknown"))))
         "obs-6")
   (list "bundle: clean transaction"
         (lambda () (bundle "transaction" (entry :url "urn:uuid:1")))
         nil)
   (list "bdl-1 total on a transaction"
         (lambda () (mutate (bundle "transaction" (entry :url "urn:uuid:1"))
                            '(("total") :set 1)))
         "bdl-1")
   (list "bdl-3 entry without a request"
         (lambda () (bundle "transaction" (entry :request nil)))
         "bdl-3")
   ;; bdl-7 is tape-native (TAPE-BDL-7-P), so the compiled tier reaches
   ;; it through neither LOWER-CONSTRAINT nor the interpreted fallback:
   ;; these cases are its only parity coverage
   (list "bdl-7 duplicate fullUrl"
         (lambda () (bundle "transaction"
                            (entry :url "urn:uuid:1")
                            (entry :url "urn:uuid:1")))
         "bdl-7")
   (list "bdl-7 duplicate fullUrl, distinct versionId"
         (lambda () (bundle "transaction"
                            (entry :url "urn:uuid:1" :target "Organization"
                                   :resource (versioned-organization "1"))
                            (entry :url "urn:uuid:1" :target "Organization"
                                   :resource (versioned-organization "2"))))
         nil)
   (list "bdl-7 duplicate fullUrl and versionId"
         (lambda () (bundle "transaction"
                            (entry :url "urn:uuid:1" :target "Organization"
                                   :resource (versioned-organization "1"))
                            (entry :url "urn:uuid:1" :target "Organization"
                                   :resource (versioned-organization "1"))))
         "bdl-7")
   (list "bdl-7 keyed on fullUrl alone where a versionId is absent"
         (lambda () (bundle "transaction"
                            (entry :url "urn:uuid:1" :target "Organization"
                                   :resource (organization "name" "Acme"))
                            (entry :url "urn:uuid:1" :target "Organization"
                                   :resource (versioned-organization "1"))))
         nil)
   (list "bdl-7 exempts history bundles"
         (lambda () (bundle "history"
                            (entry :url "urn:uuid:1" :responsep t)
                            (entry :url "urn:uuid:1" :responsep t)))
         nil)
   (list "bdl-7 skips entries without a fullUrl"
         (lambda () (bundle "transaction" (entry) (entry)))
         nil)
   ;; a bundled resource is its own root: its invariants are evaluated
   ;; there, with itself as %resource
   (list "org-1 in a bundle entry"
         (lambda () (bundle "transaction"
                            (entry :url "urn:uuid:1"
                                   :resource (organization "id" "x")
                                   :target "Organization")))
         "org-1")
   (list "bdl-3 in a bundled bundle"
         (lambda () (bundle "transaction"
                            (entry :url "urn:uuid:1"
                                   :target "Bundle"
                                   :resource (bundle "collection"
                                                     (entry :url "urn:uuid:2")))))
         "bdl-3")
   ;; %rootResource, which ref-1 reads: a contained resource keeps the
   ;; resource it sits in, so a local reference there names a SIBLING
   ;; contained resource; a bundled resource is its own root, so a
   ;; local reference in one names its own contained and nothing else
   (list "ref-1 contained sibling reference"
         (lambda () (contained-patient
                     (jobj "resourceType" "PractitionerRole" "id" "role1"
                           "organization" (jobj "reference" "#org1"))
                     (organization "id" "org1" "name" "Acme")))
         nil)
   (list "ref-1 dangling reference in a contained resource"
         (lambda () (contained-patient
                     (jobj "resourceType" "PractitionerRole" "id" "role1"
                           "organization" (jobj "reference" "#nowhere"))))
         "ref-1")
   (list "ref-1 dangling reference in a bundle entry"
         (lambda () (bundle "transaction"
                            (entry :url "urn:uuid:1" :target "Organization"
                                   :resource
                                   (organization "name" "Acme" "partOf"
                                                 (jobj "reference"
                                                       "#nowhere")))))
         "ref-1")))

(defun quantity-observation (value code)
  (mutate (load-example "observation-example.json")
          (list '("valueQuantity") :set
                (jobj "value" value "code" code
                      "system" "http://unitsofmeasure.org"))))

(defun bare-quantity-observation (value)
  (mutate (load-example "observation-example.json")
          (list '("valueQuantity") :set (jobj "value" value))))

(defun valued-observation (key value)
  (mutate (load-example "observation-example.json")
          '(("valueQuantity") :remove)
          (list (list key) :set value)))

(defun issued-observation (value)
  (mutate (load-example "observation-example.json")
          (list '("issued") :set value)))

(defun born (date)
  (mutate (load-example "patient-example.json") (list '("birthDate") :set date)))

(defun deceased-patient (value)
  (mutate (load-example "patient-example.json")
          '(("deceasedBoolean") :remove)
          (list '("deceasedDateTime") :set value)))

(defun media (duration)
  (jobj "resourceType" "Media" "status" "completed"
        "content" (jobj "title" "clip") "duration" duration))

(defparameter +value-bound-cases+
  ;; (name builder profile expected-message-part): a NIL part means the
  ;; resource must come out clean. Every case is also a parity case.
  (list
   ;; Quantity: the instance's unit and the bound's need not be the
   ;; same one, only commensurable
   (list "1500 mg meets a 1 g minimum"
         (lambda () (quantity-observation 1500 "mg"))
         "quantity-bounds.json" nil)
   (list "500 mg misses a 1 g minimum"
         (lambda () (quantity-observation 500 "mg"))
         "quantity-bounds.json" "below the minimum 1 g")
   (list "300000 mg exceeds a 200 g maximum"
         (lambda () (quantity-observation 300000 "mg"))
         "quantity-bounds.json" "above the maximum 200 g")
   (list "an incommensurable unit cannot meet the bound"
         (lambda () (quantity-observation 1 "m"))
         "quantity-bounds.json" "not commensurable")
   (list "a unitless value cannot meet a bound in g"
         (lambda () (bare-quantity-observation 5))
         "quantity-bounds.json" "cannot be compared with the bound")
   ;; integer
   (list "7 meets a 5..10 integer bound"
         (lambda () (valued-observation "valueInteger" 7))
         "integer-bounds.json" nil)
   (list "3 misses a minimum of 5"
         (lambda () (valued-observation "valueInteger" 3))
         "integer-bounds.json" "below the minimum 5")
   (list "42 exceeds a maximum of 10"
         (lambda () (valued-observation "valueInteger" 42))
         "integer-bounds.json" "above the maximum 10")
   (list "an integer bound says nothing about the Quantity arm"
         (lambda () (load-example "observation-example.json"))
         "integer-bounds.json" nil)
   ;; decimal
   (list "2.5 meets a 1.5..10.25 decimal bound"
         (lambda () (media 2.5d0)) "decimal-bounds.json" nil)
   (list "0.5 misses a minimum of 1.5"
         (lambda () (media 0.5d0)) "decimal-bounds.json"
         "below the minimum 1.5")
   (list "99.5 exceeds a maximum of 10.25"
         (lambda () (media 99.5d0)) "decimal-bounds.json"
         "above the maximum 10.25")
   ;; date, dateTime, time, instant
   (list "1974-12-25 meets a 1900..2000 date bound"
         (lambda () (born "1974-12-25")) "date-bounds.json" nil)
   (list "1899-05-05 misses a minimum of 1900-01-01"
         (lambda () (born "1899-05-05")) "date-bounds.json"
         "below the minimum 1900-01-01")
   (list "2010-01-01 exceeds a maximum of 2000-01-01"
         (lambda () (born "2010-01-01")) "date-bounds.json"
         "above the maximum 2000-01-01")
   (list "1980 meets a 1950 dateTime minimum"
         (lambda () (deceased-patient "1980-06-01T10:00:00Z"))
         "date-bounds.json" nil)
   (list "1940 misses a 1950 dateTime minimum"
         (lambda () (deceased-patient "1940-06-01T10:00:00Z"))
         "date-bounds.json" "below the minimum 1950-01-01T00:00:00Z")
   (list "09:00 meets an 08:00 time minimum"
         (lambda () (valued-observation "valueTime" "09:00:00"))
         "temporal-bounds.json" nil)
   (list "07:00 misses an 08:00 time minimum"
         (lambda () (valued-observation "valueTime" "07:00:00"))
         "temporal-bounds.json" "below the minimum 08:00:00")
   (list "2021 meets a 2020 instant minimum"
         (lambda () (issued-observation "2021-01-01T00:00:00Z"))
         "temporal-bounds.json" nil)
   (list "2019 misses a 2020 instant minimum"
         (lambda () (issued-observation "2019-01-01T00:00:00Z"))
         "temporal-bounds.json" "below the minimum 2020-01-01T00:00:00Z")
   ;; two levels down, where the compiled tier saw no overlay at all
   ;; before the shared walkers learned to specialise on a profile path
   (list "a rank of 1 misses a minimum of 2 two levels down"
         (lambda () (load-example "patient-example.json"))
         "telecom-rank-bound.json" "below the minimum 2")
   (list "every rank meets the minimum two levels down"
         (lambda () (mutate (load-example "patient-example.json")
                            '(("telecom" 1 "rank") :set 3)))
         "telecom-rank-bound.json" nil)))

(defun effective-observation (value)
  (mutate (load-example "observation-example.json")
          (list '("effectiveDateTime") :set value)))

(defparameter +calendar-cases+
  ;; (name builder expected-message-part): a NIL part means the
  ;; resource must come out clean. The base definitions type
  ;; Patient.birthDate as date, Observation.effectiveDateTime as
  ;; dateTime and Observation.issued as instant, so no profile is
  ;; needed. Every case is also a parity case.
  (list
   (list "2026-02-28 is a day February has"
         (lambda () (born "2026-02-28")) nil)
   (list "2026-02-30 is not"
         (lambda () (born "2026-02-30")) "day 30 does not exist in 2026-02")
   (list "April has no thirty-first"
         (lambda () (born "2026-04-31")) "day 31 does not exist in 2026-04")
   (list "a dateTime carries the same calendar"
         (lambda () (effective-observation "2026-02-30T10:00:00Z"))
         "day 30 does not exist in 2026-02")
   (list "a dateTime on a day that exists is clean"
         (lambda () (effective-observation "2026-02-28T10:00:00Z")) nil)
   (list "2024 is a leap year, so an instant may fall on 29 February"
         (lambda () (issued-observation "2024-02-29T10:00:00Z")) nil)
   (list "2025 is not"
         (lambda () (issued-observation "2025-02-29T10:00:00Z"))
         "day 29 does not exist in 2025-02")
   (list "2000 is divisible by 400 and is a leap year"
         (lambda () (born "2000-02-29")) nil)
   (list "1900 is divisible by 100 and is not"
         (lambda () (born "1900-02-29")) "day 29 does not exist in 1900-02")
   (list "a year alone has no day to check"
         (lambda () (born "2026")) nil)
   (list "nor has a year and a month"
         (lambda () (born "2026-02")) nil)))

(defun encounter (&rest pairs)
  (apply #'jobj "resourceType" "Encounter" "status" "finished"
         "class" (jobj "system" "http://terminology.hl7.org/CodeSystem/v3-ActCode"
                       "code" "IMP")
         pairs))

(defun site-coded (code)
  (jobj "coding" (vector (jobj "system" "http://example.org/site-codes"
                               "code" code))))

(defparameter +binding-oracle-sets+
  '(("http://example.org/ValueSet/site-encounter-type" "ADMS" "IMP")
    ("http://example.org/ValueSet/site-priority" "R")
    ("http://example.org/ValueSet/site-gender" "female")
    ("http://example.org/ValueSet/nothing-passes")))

(defun binding-oracle (url system code)
  (let ((set (assoc url +binding-oracle-sets+ :test #'equal)))
    (if set
        (if (member code (rest set) :test #'equal) :in :out)
        (fhirprofile::code-in-valueset (fhirprofile::r4-terminology)
                                       url system code))))

(defparameter +binding-cases+
  ;; (name builder profile severity message-part): the finding the
  ;; profile's binding must produce, NIL where the resource comes out
  ;; without errors. Every case is also a parity case; the compiled
  ;; tier answers accept/reject, so a warning case must be accepted
  ;; there exactly as CLEAN-P accepts it here.
  (list
   (list "a member of the profile's required set is accepted"
         (lambda () (encounter "type" (vector (site-coded "ADMS"))))
         "encounter-bindings.json" nil nil)
   (list "a non-member of the profile's required set is rejected"
         (lambda () (encounter "type" (vector (site-coded "XYZ"))))
         "encounter-bindings.json" :error "required value set")
   (list "an extensible profile binding warns rather than rejects"
         (lambda () (encounter "priority" (site-coded "STAT")))
         "encounter-bindings.json" :warning "extensible value set")
   (list "an extensible profile binding is met"
         (lambda () (encounter "priority" (site-coded "R")))
         "encounter-bindings.json" nil nil)
   (list "an undecidable value set makes no finding"
         (lambda () (encounter "serviceType" (site-coded "anything")))
         "encounter-bindings.json" nil nil)
   (list "a binding on a shape it does not read makes no finding"
         (lambda () (encounter "length"
                               (jobj "value" 3 "unit" "h" "code" "h"
                                     "system" "http://unitsofmeasure.org")))
         "encounter-bindings.json" nil nil)
   (list "the profile's set replaces the base's: an outsider is rejected"
         (lambda () (load-example "patient-example.json"))
         "gender-rebound.json" :error "required value set")
   (list "the profile's set replaces the base's: its own member passes"
         (lambda () (mutate (load-example "patient-example.json")
                            '(("gender") :set "female")))
         "gender-rebound.json" nil nil)
   (list "a binding on the sliced element applies to every item"
         (lambda () (encounter "type" (vector (site-coded "XYZ"))))
         "sliced-type-binding.json" :error "required value set")
   ;; a binding declared ON a slice: this item matches the slice's
   ;; $this pattern, so it is asked about the slice's own value set,
   ;; which holds nothing
   (list "a binding declared on a slice checks the slice's items"
         (lambda () (encounter "type" (vector (site-coded "ADMS"))))
         "sliced-type-binding.json" :error "bound by slice primary")
   ;; and only those: this concept is on another system, so it is not
   ;; in the slice and answers to the sliced element's binding alone
   (list "a slice binding says nothing about an item outside the slice"
         (lambda ()
           (encounter
            "type"
            (vector (jobj "coding"
                          (vector (jobj "system"
                                        "http://terminology.hl7.org/CodeSystem/v3-ActCode"
                                        "code" "IMP"))))))
         "sliced-type-binding.json" nil nil)
   ;; below a resource's direct children: the compiled tier reached
   ;; these only through the interpreted walker until the shared
   ;; walkers learned to specialise on a profile path
   (list "a deep required binding is checked"
         (lambda () (mutate (load-example "patient-example.json")
                            '(("contact" 0 "gender") :set "male")))
         "contact-gender-binding.json" :error "required value set")
   (list "a deep required binding is met"
         (lambda () (load-example "patient-example.json"))
         "contact-gender-binding.json" nil nil)))

(defun unit-observation (&rest pairs)
  (mutate (load-example "observation-example.json")
          (list '("valueQuantity") :set (apply #'jobj pairs))))

(defparameter +sliced-choice-cases+
  ;; (name builder profile message-part path-part): a NIL message part
  ;; means the resource must come out clean. Every case is also a
  ;; parity case.
  (list
   (list "the fixed unit of the slice is met"
         (lambda () (unit-observation "value" 44 "unit" "/min"
                                      "system" "http://unitsofmeasure.org"
                                      "code" "/min"))
         "sliced-choice-unit.json" nil nil)
   (list "a unit the slice does not fix is rejected"
         (lambda () (unit-observation "value" 44 "unit" "kg"
                                      "system" "http://unitsofmeasure.org"
                                      "code" "kg"))
         "sliced-choice-unit.json" "fixed value"
         "Observation.valueQuantity.code")
   (list "a missing unit is rejected by the slice's minimum"
         (lambda () (unit-observation "value" 44 "unit" "/min"
                                      "system" "http://unitsofmeasure.org"))
         "sliced-choice-unit.json" "required element code" nil)
   (list "a system the slice does not fix is rejected"
         (lambda () (unit-observation "value" 44 "unit" "/min"
                                      "system" "http://example.org/units"
                                      "code" "/min"))
         "sliced-choice-unit.json" "fixed value"
         "Observation.valueQuantity.system")
   (list "a pattern inside the slice is met"
         (lambda () (unit-observation "value" 120 "unit" "mmHg"
                                      "system" "http://unitsofmeasure.org"
                                      "code" "mm[Hg]"))
         "sliced-choice-open.json" nil nil)
   (list "a pattern inside the slice is violated"
         (lambda () (unit-observation "value" 120 "unit" "kg"
                                      "system" "http://unitsofmeasure.org"
                                      "code" "kg"))
         "sliced-choice-open.json" "pattern"
         "Observation.valueQuantity.code")
   (list "another arm of the choice is not the slice"
         (lambda () (valued-observation "valueString" "185 lbs"))
         "sliced-choice-open.json" nil nil)))

(defun loinc-component (code &rest pairs)
  (apply #'jobj "code" (jobj "coding"
                             (vector (jobj "system" "http://loinc.org"
                                           "code" code)))
         pairs))

(defun interpretation (code)
  (vector (jobj "coding"
                (vector (jobj "system" "http://terminology.hl7.org/CodeSystem/v3-ObservationInterpretation"
                              "code" code)))))

(defun component-observation (&rest components)
  (mutate (load-example "observation-example.json")
          '(("valueQuantity") :remove)
          (list '("component") :set (coerce components 'vector))))

(defun bp-component (loinc code)
  (loinc-component loinc "valueQuantity"
                   (jobj "value" 120 "unit" "mmHg"
                         "system" "http://unitsofmeasure.org" "code" code)))

(defun blood-pressure (&rest components)
  (mutate (load-example "observation-example.json")
          '(("valueQuantity") :remove)
          (list '("code") :set
                (jobj "coding" (vector (jobj "system" "http://loinc.org"
                                             "code" "85354-9"))))
          (list '("component") :set (coerce components 'vector))))

(defun assessed-observation (&rest pairs)
  (mutate (load-example "observation-example.json")
          (list '("method") :set
                (apply #'jobj "coding"
                       (vector (jobj "system" "http://example.org/methods"
                                     "code" "palpation"))
                       pairs))))

(defun systolic (&rest pairs)
  (apply #'loinc-component "8480-6" pairs))

(defparameter +systolic-quantity+
  (jobj "value" 120 "unit" "mmHg" "system" "http://unitsofmeasure.org"
        "code" "mm[Hg]"))

(defparameter +temperature-component+
  (loinc-component "8310-5" "valueQuantity"
                   (jobj "value" 37 "unit" "C"
                         "system" "http://unitsofmeasure.org" "code" "Cel")))

(defparameter +sliced-item-cases+
  ;; (name builder profile message-part path-part): a NIL message part
  ;; means the resource must come out clean. Every case is also a
  ;; parity case.
  (list
   (list "each slice meets the unit it fixes"
         (lambda () (component-observation
                     (systolic "valueQuantity" +systolic-quantity+)
                     +temperature-component+))
         "sliced-component-unit.json" nil nil)
   (list "the unit the other slice fixes is rejected"
         (lambda () (component-observation
                     (systolic "valueQuantity"
                               (jobj "value" 37 "unit" "C"
                                     "system" "http://unitsofmeasure.org"
                                     "code" "Cel"))
                     +temperature-component+))
         "sliced-component-unit.json" "fixed value in slice pressure"
         "Observation.component.valueQuantity.code")
   (list "a component in no slice carries any unit it likes"
         (lambda () (component-observation
                     (loinc-component "29463-7" "valueQuantity"
                                      (jobj "value" 185 "unit" "lbs"
                                            "system" "http://unitsofmeasure.org"
                                            "code" "[lb_av]"))))
         "sliced-component-unit.json" nil nil)
   (list "a member recording no value is not asked for one"
         (lambda () (component-observation
                     (systolic "dataAbsentReason"
                               (jobj "coding"
                                     (vector (jobj "system" "http://terminology.hl7.org/CodeSystem/data-absent-reason"
                                                   "code" "unknown"))))))
         "sliced-component-unit.json" nil nil)
   (list "a quantity without a code is rejected by the minimum"
         (lambda () (component-observation
                     (systolic "valueQuantity"
                               (jobj "value" 120 "unit" "mmHg"
                                     "system" "http://unitsofmeasure.org"))))
         "sliced-component-unit.json" "required element code is missing"
         "Observation.component.valueQuantity.code")
   (list "a system the slice does not fix is rejected"
         (lambda () (component-observation
                     (systolic "valueQuantity"
                               (jobj "value" 120 "unit" "mmHg"
                                     "system" "http://example.org/units"
                                     "code" "mm[Hg]"))))
         "sliced-component-unit.json" "fixed value in slice pressure"
         "Observation.component.valueQuantity.system")
   (list "a pattern inside the slice is met"
         (lambda () (component-observation
                     (systolic "valueQuantity" +systolic-quantity+
                               "interpretation" (interpretation "H"))))
         "sliced-component-unit.json" nil nil)
   (list "a pattern inside the slice is violated"
         (lambda () (component-observation
                     (systolic "valueQuantity" +systolic-quantity+
                               "interpretation" (interpretation "L"))))
         "sliced-component-unit.json" "pattern in slice pressure"
         "Observation.component.interpretation")
   (list "a slice of an element the base allows once is met"
         (lambda () (assessed-observation "text" "by palpation"))
         "sliced-component-unit.json" nil nil)
   (list "a slice of an element the base allows once is checked"
         (lambda () (assessed-observation))
         "sliced-component-unit.json" "required element text is missing"
         "Observation.method.text")))

(defun differential-lowering-report ()
  (let ((foci (make-hash-table :test 'equal))     ; (key type json) -> capture
        (testers (make-hash-table :test 'equal))) ; (key . type) -> fn | :unlowerable
    (let ((fhirprofile::*constraint-probe*
            (lambda (key expression value type)
              (when (stringp type)
                (let ((id (list key type (json-encode value))))
                  (unless (gethash id foci)
                    (setf (gethash id foci) (list expression value))))))))
      (dolist (example (append +examples+
                               (mapcar #'first +root-violating-examples+)))
        (validate-resource* (load-example example)))
      ;; the root-constraint cases carry the only bdl-*, org-1 and
      ;; obs-6 foci in the suite
      (dolist (entry +root-cases+)
        (validate-resource* (funcall (second entry))))
      ;; the test profiles are StructureDefinition resources: the only
      ;; foci in reach for the ElementDefinition/StructureDefinition
      ;; constraints (eld-*, sdf-*), which no example resource
      ;; exercises. Their validation verdicts do not matter here —
      ;; only the constraint foci the probe collects on the way.
      (dolist (name (directory (%system-relative "test/profiles/*.json")))
        (validate-resource* (jaysimd:parse (read-octets name)))))
    (let ((compared 0) (lowered 0) (mismatches '()))
      (maphash
       (lambda (id capture)
         (destructuring-bind (key type json) id
           (destructuring-bind (expression value) capture
             (let ((tester
                     (or (gethash (cons key type) testers)
                         (setf (gethash (cons key type) testers)
                               (let* ((model (schematicl-fhirpath:r4-model))
                                      (fhirprofile::*cmodel* model)
                                      ;; a focus whose type is a resource
                                      ;; type is a root focus, where
                                      ;; %resource is the focus itself
                                      (fhirprofile::*root-focus*
                                        (when (schematicl-fhirpath:subsumes-p
                                               model type "Resource")
                                          (list "resource"
                                                'fhirprofile::item type))))
                                 (multiple-value-bind (form kind)
                                     (fhirprofile::lower-constraint key expression
                                                           type 'fhirprofile::item)
                                   (if kind
                                       ;; the emitted forms reference
                                       ;; SCHEMATICL-FHIRPROFILE symbols — bind those
                                       (compile
                                        nil
                                        `(lambda (fhirprofile::tape fhirprofile::words
                                                  fhirprofile::strings fhirprofile::item)
                                           (declare
                                            (ignorable fhirprofile::tape fhirprofile::words
                                                       fhirprofile::strings fhirprofile::item)
                                            (optimize (speed 1) (safety 1)
                                                      (compilation-speed 3)))
                                           ,form))
                                       :unlowerable)))))))
               (unless (eq tester :unlowerable)
                 ;; the model is bound around BOTH verdicts: a
                 ;; partially lowered form falls back to the
                 ;; interpreter for the part that did not lower, and
                 ;; the compiled validator has the model bound when it
                 ;; does (COMPILE-CONFORMANCE-VALIDATOR), so a
                 ;; model-free fallback here would compare two
                 ;; different interpreters
                 (let* ((fhirprofile::*model* (schematicl-fhirpath:r4-model))
                        (document (jaysimd:parse-document
                                   (sb-ext:string-to-octets
                                    json :external-format :utf-8)))
                        (tape (jaysimd:document-tape document))
                        (words (jaysimd:tape-words tape))
                        (strings (jaysimd:tape-strings tape))
                        (lowered-verdict
                          (and (funcall tester tape words strings 1) t))
                        (interpreted-verdict
                          (and (fhirprofile::invariant-passes-p
                                (fhirprofile::fast-constraint-ast key expression)
                                value type)
                               t)))
                   (incf compared)
                   (unless (eq lowered-verdict interpreted-verdict)
                     (push (list key type lowered-verdict
                                 interpreted-verdict)
                           mismatches))))))))
       foci)
      (setf lowered (loop for tester being the hash-values of testers
                          count (not (eq tester :unlowerable))))
      (values compared lowered mismatches))))

(defun issue-matching (issues severity &key key path-part message-part)
  (find-if (lambda (issue)
             (and (eq (fhirprofile:issue-severity issue) severity)
                  (or (null key) (equal (fhirprofile:issue-key issue) key))
                  (or (null path-part)
                      (search path-part (fhirprofile:issue-path issue)))
                  (or (null message-part)
                      (search message-part (fhirprofile:issue-message issue)))))
           issues))

(defun run-suite (&key (stream *standard-output*))
  (let ((failures '()))
    (flet ((check (name passed detail)
             (if passed
                 (when stream (format stream "~&ok   ~A~%" name))
                 (progn (push (cons name detail) failures)
                        (when stream
                          (format stream "~&FAIL ~A: ~A~%" name detail))))))
      ;; 1. official examples validate clean
      (dolist (example +examples+)
        (let* ((issues (validate-resource* (load-example example)))
               (errors (fhirprofile:issues-of-severity issues :error)))
          (check (format nil "clean: ~A" example)
                 (null errors)
                 (format nil "~D error(s): ~{~A~^; ~}"
                         (length errors)
                         (mapcar #'princ-to-string
                                 (subseq errors 0 (min 3 (length errors))))))))
      ;; 1b. root invariants: the constraints on a resource's root
      ;; element (dom-*, bdl-*, org-1, obs-6, csd-1) fire there and
      ;; nowhere else
      (dolist (entry +root-violating-examples+)
        (destructuring-bind (example key path) entry
          (check (format nil "root: ~A violates ~A" example key)
                 (issue-matching (validate-resource* (load-example example))
                                 :error :key key :path-part path)
                 "the root invariant did not fire")))
      (dolist (entry +root-cases+)
        (destructuring-bind (name builder key) entry
          (let ((issues (validate-resource* (funcall builder))))
            (check (format nil "root: ~A" name)
                   (if key
                       (issue-matching issues :error :key key)
                       (null (fhirprofile:issues-of-severity issues :error)))
                   (format nil "~{~A~^; ~}"
                           (mapcar #'princ-to-string issues))))))
      ;; the two root constraints both tiers skip: `contained` is typed
      ;; Resource, which the model gives no elements, so the second
      ;; navigation step errors and the constraint degrades to a pass.
      ;; An engine that learns to navigate resource-typed nodes fails
      ;; this check, and +UNDECIDABLE-ROOT-CONSTRAINTS+ shrinks.
      (let ((resource (funcall (second (find "nested contained resources"
                                             +root-cases+
                                             :key #'first :test #'string=))))
            (model (schematicl-fhirpath:r4-model)))
        (dolist (key fhirprofile::+undecidable-root-constraints+)
          (let ((expression (second (schematicl-fhirpath:constraint-definition
                                     model key))))
            (check (format nil "root: ~A is undecidable, not silently dropped"
                           key)
                   (nth-value 1
                              (ignore-errors
                               (schematicl-fhirpath:evaluate
                                (schematicl-fhirpath:parse expression)
                                (schematicl-fhirpath:make-environment
                                 :resource resource :model model)
                                :focus resource :focus-type "Patient")))
                   "the constraint evaluates now: put it back in ~
                    ROOT-CONSTRAINT-KEYS"))))
      ;; dom-6 is severity warning: it is reported, and it never fails
      (let ((issues (validate-resource* (jobj "resourceType" "Organization"
                                              "name" "Acme"))))
        (check "root: dom-6 warns without failing"
               (and (issue-matching issues :warning :key "dom-6")
                    (fhirprofile:clean-p issues))
               "a warning-severity root invariant was missing or fatal"))
      ;; 2. mutations produce their specific issues
      (let ((patient (load-example "patient-example.json"))
            (observation (load-example "observation-example.json")))
        (flet ((errors-of (resource)
                 (validate-resource* resource)))
          (check "mutation: missing required status"
                 (issue-matching
                  (errors-of (mutate observation '(("status") :remove)))
                  :error :message-part "required element status")
                 "no missing-status error")
          (check "mutation: unknown element"
                 (issue-matching
                  (errors-of (mutate patient '(("bogusElement") :set 1)))
                  :error :message-part "no element bogusElement")
                 "no unknown-element error")
          (check "mutation: wrong primitive kind"
                 (issue-matching
                  (errors-of (mutate patient '(("birthDate") :set 19741225)))
                  :error :path-part "birthDate")
                 "no birthDate kind error")
          (check "mutation: date regex"
                 (issue-matching
                  (errors-of (mutate patient
                                     '(("birthDate") :set "25-12-1974")))
                  :error :message-part "not a valid date")
                 "no birthDate regex error")
          (check "mutation: boolean as string"
                 (issue-matching
                  (errors-of (mutate patient '(("active") :set "true")))
                  :error :message-part "expected a boolean")
                 "no boolean-kind error")
          (check "mutation: pat-1 invariant"
                 (issue-matching
                  (errors-of
                   (mutate patient
                           '(("contact" 0 "name") :remove)
                           '(("contact" 0 "telecom") :remove)
                           '(("contact" 0 "address") :remove)
                           '(("contact" 0 "organization") :remove)
                           '(("contact" 0 "relationship") :remove)
                           '(("contact" 0 "period") :remove)))
                  :error :key "pat-1")
                 "no pat-1 invariant error")
          ;; JSON shape rules: the representation follows the base
          ;; definition, and a null is a placeholder for an entry whose
          ;; content is in the _name shadow — never a value of its own
          (check "mutation: repeating element as a bare object"
                 (issue-matching
                  (errors-of (mutate patient
                                     `(("name") :set ,(svref (gethash "name"
                                                                      patient)
                                                             0))))
                  :error :message-part "must be an array")
                 "an object passed for a 0..* element")
          (check "mutation: scalar null"
                 (issue-matching
                  (errors-of (mutate patient '(("birthDate") :set :null)))
                  :error :message-part "must not be null")
                 "a null passed for a value")
          (check "mutation: unshadowed null in a primitive array"
                 (issue-matching
                  (errors-of (mutate patient
                                     `(("name" 0 "given")
                                       :set ,(vector "A" :null))))
                  :error :message-part "without a matching _given")
                 "a null array entry with no _given shadow")
          (check "shadowed null in a primitive array is clean"
                 (not (issue-matching
                       (errors-of
                        (mutate patient
                                `(("name" 0 "given") :set ,(vector "A" :null))
                                `(("name" 0 "_given")
                                  :set ,(vector :null
                                                (jobj "extension"
                                                      (vector
                                                       (jobj "url" "http://example.org/x"
                                                             "valueString" "y")))))))
                       :error :message-part "given"))
                 "a properly shadowed null was rejected")
          (check "mutation: two choices at once"
                 (issue-matching
                  (errors-of (mutate observation
                                     '(("valueString") :set "185 lbs")))
                  :error :message-part "only one choice")
                 "no choice-multiplicity error")
          (check "mutation: cardinality max 1 as array"
                 (issue-matching
                  (errors-of (mutate patient
                                     '(("birthDate")
                                       :set #("1974-12-25" "1975-01-01"))))
                  :error :message-part "max 1 but is an array")
                 "no max-1-array error")
          (dolist (entry +calendar-cases+)
            (destructuring-bind (name builder part) entry
              (let ((issues (errors-of (funcall builder))))
                (check (format nil "calendar: ~A" name)
                       (if part
                           (issue-matching issues :error :message-part part)
                           (fhirprofile:clean-p issues))
                       (format nil "~{~A~^; ~}"
                               (mapcar #'princ-to-string issues))))))))
      ;; 3. differential profiles
      (let ((patient (load-example "patient-example.json"))
            (observation (load-example "observation-example.json")))
        (flet ((validate (resource profile-name)
                 (validate-resource*
                  resource :profile (load-test-profile profile-name))))
          (check "profile: tightened min ok on conforming"
                 (fhirprofile:clean-p (validate patient "gender-required.json"))
                 "unexpected errors on conforming patient")
          (check "profile: tightened min catches removal"
                 (issue-matching
                  (validate (mutate patient '(("gender") :remove))
                            "gender-required.json")
                  :error :message-part "required element gender")
                 "no profile-min error")
          ;; snapshot consumption: a snapshot restates every inherited
          ;; element (backbone contact as BackboneElement, name as
          ;; HumanName, dom-2 at the root) plus one genuine delta
          ;; (gender min 1). Verdicts must equal the differential the
          ;; snapshot was generated from — the type/constraint
          ;; restatements are deltas that record nothing.
          (check "snapshot: restatement stays clean on conforming"
                 (fhirprofile:clean-p (validate patient "patient-snapshot.json"))
                 "unexpected errors from a snapshot restatement")
          (check "snapshot: tightened min catches removal"
                 (issue-matching
                  (validate (mutate patient '(("gender") :remove))
                            "patient-snapshot.json")
                  :error :message-part "required element gender")
                 "no snapshot-min error")
          ;; a restatement below a direct child must record nothing at
          ;; all: an overlay there, however inert, is what pulls a
          ;; profile-specialised walker into being for the datatype it
          ;; sits in, and us-core-patient restates 56 such elements
          (check "snapshot: a deep restatement records no overlay"
                 (let ((overlays (fhirprofile::profile-overlays
                                  (load-test-profile "patient-snapshot.json"))))
                   (notany (lambda (path)
                             (let ((overlay (gethash path overlays)))
                               (and overlay
                                    (fhirprofile::overlay-constrains-p overlay))))
                           '("Patient.name.use" "Patient.name.family")))
                 "a restated deep element was recorded as a narrowing")
          (check "snapshot: verdict-identical to its differential"
                 (let ((snapshot (mutate patient '(("gender") :remove))))
                   (eq (fhirprofile:clean-p (validate snapshot "patient-snapshot.json"))
                       (fhirprofile:clean-p (validate snapshot "gender-required.json"))))
                 "snapshot and differential disagree")
          ;; implementation-guide snapshot shapes, each of which the
          ;; hand-written fixtures missed and a US Core corpus found:
          ;; the FHIRPath system type spelled as a URL, a max narrowed
          ;; below the base's (the JSON representation still follows
          ;; the base, so the value stays an array), and a slice
          ;; discriminated by a binding rather than by a pattern.
          (check "ig snapshot: restated System.String type stays clean"
                 (not (issue-matching (validate patient "ig-snapshot.json")
                                      :error :message-part "System.String"))
                 "a restated http://hl7.org/fhirpath/System.String read as a
                  narrowing")
          (check "ig snapshot: binding-discriminated slice is undecidable"
                 (not (issue-matching (validate patient "ig-snapshot.json")
                                      :error :message-part "slice mrn"))
                 "a slice with no pattern of its own was failed rather than
                  skipped")
          (check "ig snapshot: narrowed max counts entries"
                 (issue-matching (validate patient "ig-snapshot.json")
                                 :error :message-part "at most 1 entry")
                 "four telecom entries passed a profile max of 1")
          (check "ig snapshot: one entry satisfies a narrowed max"
                 (let ((single (mutate patient
                                       (list '("telecom")
                                             :set (vector (svref (gethash "telecom"
                                                                          patient)
                                                                 0))))))
                   (not (issue-matching (validate single "ig-snapshot.json")
                                        :error :message-part "telecom")))
                 "a single-entry array was rejected under a profile max of 1")
          (check "profile: type restriction ok on Quantity"
                 (fhirprofile:clean-p (validate observation "value-quantity-only.json"))
                 "unexpected errors on valueQuantity observation")
          (check "profile: type restriction catches string"
                 (issue-matching
                  (validate (mutate observation
                                    '(("valueQuantity") :remove)
                                    '(("valueString") :set "185 lbs"))
                            "value-quantity-only.json")
                  :error :message-part "not allowed here")
                 "no type-restriction error")
          (check "profile: fixed value ok"
                 (fhirprofile:clean-p (validate observation "fixed-status.json"))
                 "unexpected errors on final status")
          (check "profile: fixed value mismatch"
                 (issue-matching
                  (validate (mutate observation '(("status") :set "amended"))
                            "fixed-status.json")
                  :error :message-part "fixed value")
                 "no fixed-value error")
          ;; the same facet two levels down. Both tiers see it now; the
          ;; parity section is where the compiled one is asked
          (check "profile: fixed value mismatch below a direct child"
                 (issue-matching
                  (validate patient "deep-fixed-family.json")
                  :error :message-part "fixed value")
                 "no fixed-value error at Patient.name.family")
          (check "profile: a deep fixed value that is met stays clean"
                 (fhirprofile:clean-p
                  (validate (mutate patient '(("name" 2 "family")
                                              :set "Chalmers"))
                            "deep-fixed-family.json"))
                 "a matching family name was rejected")
          (check "profile: pattern ok on loinc coding"
                 (fhirprofile:clean-p (validate observation "loinc-coded.json"))
                 "unexpected errors on loinc-coded observation")
          (check "profile: pattern catches wrong system"
                 (issue-matching
                  (validate
                   ;; every coding must lose the loinc system: the
                   ;; pattern needs only ONE matching array entry
                   (mutate observation
                           '(("code" "coding" 0 "system")
                             :set "http://example.org/other")
                           '(("code" "coding" 1 "system")
                             :set "http://example.org/other")
                           '(("code" "coding" 2 "system")
                             :set "http://example.org/other"))
                   "loinc-coded.json")
                  :error :message-part "pattern")
                 "no pattern error")
          (check "profile: added invariant ok"
                 (fhirprofile:clean-p (validate patient "named-names.json"))
                 "unexpected errors from tst-1 on conforming names")
          (check "profile: added invariant catches nameless name"
                 (issue-matching
                  (validate (mutate patient
                                    '(("name" 1 "given") :remove))
                            "named-names.json")
                  :error :key "tst-1")
                 "no tst-1 error")
          (let ((extended
                  (mutate patient
                          `(("extension")
                            :set ,(vector
                                   (jobj "url" "http://example.org/importance"
                                         "valueCode" "vip"))))))
            (check "profile: required extension slice present"
                   (fhirprofile:clean-p (validate extended
                                         "importance-extension.json"))
                   "unexpected errors with the importance extension")
            (check "profile: required extension slice missing"
                   (issue-matching
                    (validate patient "importance-extension.json")
                    :error :message-part "slice importance requires")
                   "no missing-slice error")
            (check "profile: closed slicing rejects foreign extension"
                   (issue-matching
                    (validate
                     (mutate extended
                             `(("extension")
                               :set ,(vector
                                      (jobj "url" "http://example.org/importance"
                                            "valueCode" "vip")
                                      (jobj "url" "http://example.org/other"
                                            "valueCode" "x"))))
                     "importance-extension.json")
                    :error :message-part "closed slicing")
                   "no closed-slicing error")
            (check "binding: bad required code"
                   (issue-matching
                    (validate-resource*
                     (mutate patient '(("gender") :set "banana")))
                    :error :message-part "required value set")
                   "no required-binding error")
            (check "binding: bad extensible coding is a warning"
                   (issue-matching
                    (validate-resource*
                     (mutate patient
                             `(("maritalStatus")
                               :set ,(jobj "coding"
                                           (vector
                                            (jobj "system"
                                                  "http://terminology.hl7.org/CodeSystem/v3-MaritalStatus"
                                                  "code" "XYZZY"))))))
                    :warning :message-part "extensible value set")
                   "no extensible-binding warning")
            (check "binding: good required code stays clean"
                   (fhirprofile:clean-p
                    (validate-resource*
                     (mutate patient '(("gender") :set "female"))))
                   "false positive on a valid gender")
            ;; the definition path of a choice arm is name[x], not
            ;; name[x][x]: a base binding on subject[x] must fire on
            ;; subjectCodeableConcept (regression: the arm resolver
            ;; already appends [x])
            (check "binding: a base binding on a choice arm fires"
                   (issue-matching
                    (validate-resource*
                     (jobj "resourceType" "Measure" "status" "draft"
                           "subjectCodeableConcept"
                           (jobj "coding"
                                 (vector
                                  (jobj "system"
                                        "http://hl7.org/fhir/resource-types"
                                        "code" "Banana")))))
                    :warning :message-part "extensible value set")
                   "no extensible warning through the choice arm")
            (check "profile: slice max 1 exceeded"
                   (issue-matching
                    (validate
                     (mutate extended
                             `(("extension")
                               :set ,(vector
                                      (jobj "url" "http://example.org/importance"
                                            "valueCode" "vip")
                                      (jobj "url" "http://example.org/importance"
                                            "valueCode" "very"))))
                     "importance-extension.json")
                    :error :message-part "at most 1")
                   "no slice-max error"))
          ;; a `$this` discriminator: the value that tells the slices
          ;; apart is on the slice root itself, not on a child element
          (check "profile: $this pattern slice satisfied"
                 (fhirprofile:clean-p
                  (validate patient "identifier-pattern-slice.json"))
                 "the patient's own identifier failed its pattern slice")
          (let ((foreign (mutate patient
                                 '(("identifier" 0 "system")
                                   :set "urn:oid:9.9.9"))))
            (check "profile: $this pattern slice min"
                   (issue-matching (validate foreign
                                             "identifier-pattern-slice.json")
                                   :error :message-part "slice mr requires")
                   "a slice discriminated by $this counted nothing")
            (check "profile: $this pattern closed slicing"
                   (issue-matching (validate foreign
                                             "identifier-pattern-slice.json")
                                   :error :message-part "closed slicing")
                   "the closed rule was suspended by a decidable slice"))
          ;; an `exists` discriminator needs no matcher: the slice is
          ;; decidable without one, so its maximum is enforceable
          (check "profile: exists-discriminated slice satisfied"
                 (fhirprofile:clean-p
                  (validate patient "identifier-exists-slice.json"))
                 "one dated identifier failed a max of 1")
          (check "profile: exists-discriminated slice max"
                 (issue-matching (validate (dated-identifiers patient 3)
                                           "identifier-exists-slice.json")
                                 :error :message-part "at most 1")
                 "three dated identifiers passed a max of 1")
          ;; 3c. UCUM: the syntax of a Quantity.code on the UCUM system,
          ;; and the minValue[x]/maxValue[x] facets, whose Quantity
          ;; flavour converts before it compares
          (check "ucum: a well-formed unit stays clean"
                 (fhirprofile:clean-p (validate-resource* observation))
                 "the example's [lb_av] was rejected")
          (check "ucum: a malformed Quantity.code is an error"
                 (issue-matching
                  (validate-resource*
                   (mutate observation '(("valueQuantity" "code")
                                         :set "gg/dLL")))
                  :error :message-part "not a valid UCUM unit")
                 "a garbage unit passed the syntax check")
          (check "ucum: a non-UCUM system is not checked"
                 (fhirprofile:clean-p
                  (validate-resource*
                   (mutate observation
                           '(("valueQuantity" "system")
                             :set "http://example.org/units")
                           '(("valueQuantity" "code") :set "gg/dLL"))))
                 "a code on a foreign system was read as UCUM")
          (dolist (entry +value-bound-cases+)
            (destructuring-bind (name builder profile-name part) entry
              (let ((issues (validate (funcall builder) profile-name)))
                (check (format nil "bound: ~A" name)
                       (if part
                           (issue-matching issues :error :message-part part)
                           (fhirprofile:clean-p issues))
                       (format nil "~{~A~^; ~}"
                               (mapcar #'princ-to-string issues))))))
          ;; what cannot be compared is skipped, and the skip is
          ;; reported rather than passed in silence
          (check "bound: a precision mismatch is undecidable, not a finding"
                 (let ((issues (validate (born "1900") "date-bounds.json")))
                   (and (fhirprofile:clean-p issues)
                        (issue-matching issues :information
                                        :message-part "minValueDate not checked")))
                 "a year against a day-precision bound was not skipped")
          (check "bound: a facet the choice arm does not carry says nothing"
                 (fhirprofile:clean-p (validate patient "date-bounds.json"))
                 "minValueDateTime spoke about a deceasedBoolean")
          (dolist (entry +sliced-choice-cases+)
            (destructuring-bind (name builder profile-name part path) entry
              (let ((issues (validate (funcall builder) profile-name)))
                (check (format nil "type slice: ~A" name)
                       (if part
                           (issue-matching issues :error :message-part part
                                                         :path-part path)
                           (fhirprofile:clean-p issues))
                       (format nil "~{~A~^; ~}"
                               (mapcar #'princ-to-string issues))))))
          (dolist (entry +sliced-item-cases+)
            (destructuring-bind (name builder profile-name part path) entry
              (let ((issues (validate (funcall builder) profile-name)))
                (check (format nil "value slice: ~A" name)
                       (if part
                           (issue-matching issues :error :message-part part
                                                         :path-part path)
                           (fhirprofile:clean-p issues))
                       (format nil "~{~A~^; ~}"
                               (mapcar #'princ-to-string issues))))))
          (let ((fhirprofile:*membership-oracle* #'binding-oracle))
            (dolist (entry +binding-cases+)
              (destructuring-bind (name builder profile-name severity part) entry
                (let ((issues (validate (funcall builder) profile-name)))
                  (check (format nil "binding: ~A" name)
                         (case severity
                           ((nil) (fhirprofile:clean-p issues))
                           (:warning (and (fhirprofile:clean-p issues)
                                          (issue-matching issues :warning
                                                          :message-part part)))
                           (t (issue-matching issues :error
                                              :message-part part)))
                         (format nil "~{~A~^; ~}"
                                 (mapcar #'princ-to-string issues))))))
            (check "binding: a profile binding needs no base binding at the path"
                   (null (schematicl-fhirpath:element-binding
                          (schematicl-fhirpath:r4-model) "Encounter.type"))
                   "R4 records a binding on Encounter.type after all, so the
                    fixtures no longer prove the profile is what found it")))))
    ;; 4. compiled-tape parity: the one-walk conformance validator must
    ;; agree with CLEAN-P of the interpreted walker on every case
    (flet ((check (name passed detail)
             (if passed
                 (when stream (format stream "~&ok   ~A~%" name))
                 (progn (push (cons name detail) failures)
                        (when stream
                          (format stream "~&FAIL ~A: ~A~%" name detail))))))
      ;; 3b. reference resolution: the targetProfile surface a host
      ;; consumes, and resolve() inside a discriminator path. The
      ;; fixture slices Observation.performer on (value: type,
      ;; exists: resolve()), so a performer counts for the slice only
      ;; when its reference resolves: contained from the document
      ;; itself, everything else through the hook.
      (let* ((model (schematicl-fhirpath:r4-model))
             (profile (load-test-profile "contained-performer.json")))
        (flet ((targets (path &rest arguments)
                 (multiple-value-list
                  (apply #'fhirprofile:element-target-profiles path arguments))))
          (check "targets: base element answers the base definition"
                 (equal (targets "Observation.subject" :model model)
                        (list '("http://hl7.org/fhir/StructureDefinition/Device"
                                "http://hl7.org/fhir/StructureDefinition/Group"
                                "http://hl7.org/fhir/StructureDefinition/Location"
                                "http://hl7.org/fhir/StructureDefinition/Patient")
                              :model))
                 (format nil "~S" (targets "Observation.subject" :model model)))
          (check "targets: a profile narrowing wins"
                 (equal (targets "Observation.subject" :profile profile
                                                       :model model)
                        (list '("http://hl7.org/fhir/StructureDefinition/Patient")
                              :profile))
                 "the narrowed targetProfile was dropped or not preferred")
          (check "targets: an unnarrowed reference stays the base's"
                 (eq (second (targets "Observation.performer" :profile profile
                                                              :model model))
                     :model)
                 "an element the profile does not narrow answered :PROFILE")
          (check "targets: a non-reference element has none"
                 (equal (targets "Patient.gender" :profile profile :model model)
                        '(nil nil))
                 "a non-reference element claimed target profiles")
          ;; an instance spells a choice element by its arm, every
          ;; definition keys it name[x]: a host walking JSON member
          ;; names asks with the arm and gets the element's answer
          (check "targets: a choice arm answers the base element's targets"
                 (equal (targets "MedicationRequest.medicationReference"
                                 :model model)
                        (list
                         '("http://hl7.org/fhir/StructureDefinition/Medication")
                         :model))
                 (format nil "~S"
                         (targets "MedicationRequest.medicationReference"
                                  :model model)))
          (let ((choice (load-test-profile "medication-choice.json")))
            (check "targets: a narrowing keyed name[x] reaches the arm"
                   (equal (targets "MedicationRequest.medicationReference"
                                   :profile choice :model model)
                          (list
                           '("http://example.org/StructureDefinition/dispensed-medication")
                           :profile))
                   (format nil "~S"
                           (targets "MedicationRequest.medicationReference"
                                    :profile choice :model model)))
            (check "targets: an arm spelling needs the model to resolve"
                   (equal (targets "MedicationRequest.medicationReference"
                                   :profile choice)
                          '(nil nil))
                   "a choice arm resolved with no model to key it"))
          (check "type profiles: the profile's own type[].profile"
                 (equal (fhirprofile:element-type-profiles
                         "Observation.subject" :profile profile)
                        '("http://example.org/StructureDefinition/checked-reference"))
                 "type[].profile was dropped at profile load")
          (check "type profiles: none where the profile is silent"
                 (null (fhirprofile:element-type-profiles
                        "Observation.performer" :profile profile))
                 "a type[].profile appeared where none was declared"))
        (let ((observation (load-example "observation-example.json")))
          (flet ((instance (reference &key contained)
                   (apply #'mutate observation
                          (append
                           (when contained
                             (list `(("contained")
                                     :set ,(vector (jobj "resourceType"
                                                         "Practitioner"
                                                         "id" contained)))))
                           (list `(("performer")
                                   :set ,(vector (jobj "reference" reference
                                                       "type" "Practitioner"))))))))
            (let ((resolved (instance "#p1" :contained "p1"))
                  (dangling (instance "#nope" :contained "p1"))
                  (external (instance "Practitioner/999")))
              (flet ((issues (resource)
                       (validate-resource* resource :profile profile))
                     (compiled (resource)
                       (conforms-on-tape resource profile)))
                (check "resolve(): contained target satisfies the slice"
                       (fhirprofile:clean-p (issues resolved))
                       (format nil "~{~A~^; ~}"
                               (mapcar #'princ-to-string (issues resolved))))
                (check "resolve(): contained target satisfies it on the tape"
                       (compiled resolved)
                       "the compiled tier rejected a resolving performer")
                (check "resolve(): a missing contained target fails the slice"
                       (issue-matching (issues dangling)
                                       :error
                                       :message-part "slice practitioner requires")
                       "an unresolvable #id still counted for the slice")
                (check "resolve(): the tape agrees on the missing target"
                       (not (compiled dangling))
                       "tier mismatch on a dangling contained reference")
                ;; no hook: the target is outside the document and
                ;; nothing can decide it, so the slice minimum is
                ;; suspended rather than failed
                (check "resolve(): an undecidable target suspends the minimum"
                       (fhirprofile:clean-p (issues external))
                       (format nil "~{~A~^; ~}"
                               (mapcar #'princ-to-string (issues external))))
                (check "resolve(): the tape suspends it too"
                       (compiled external)
                       "tier mismatch on an undecidable reference")
                ;; the hook, verdict by verdict
                (let ((asked '()))
                  (flet ((hook (verdict resource)
                           (lambda (reference context)
                             (push (cons reference (and context t)) asked)
                             (values resource verdict))))
                    (let ((fhirprofile:*reference-resolver*
                            (hook :resolved (jobj "resourceType" "Practitioner"
                                                  "id" "999"))))
                      (check "hook :resolved: the slice is satisfied"
                             (fhirprofile:clean-p (issues external))
                             "a host-resolved target did not count")
                      (check "hook :resolved: asked with the resource as context"
                             (equal asked '(("Practitioner/999" . t)))
                             (format nil "asked ~S" asked))
                      (check "hook :resolved: the tape agrees"
                             (compiled external)
                             "tier mismatch on a host-resolved target"))
                    (let ((fhirprofile:*reference-resolver* (hook :missing nil)))
                      (check "hook :missing: the slice fails"
                             (issue-matching (issues external)
                                             :error
                                             :message-part
                                             "slice practitioner requires")
                             "a decidably absent target did not fail the slice")
                      (check "hook :missing: the tape agrees"
                             (not (compiled external))
                             "tier mismatch on a decidably absent target"))
                    (let ((fhirprofile:*reference-resolver* (hook :unknown nil)))
                      (check "hook :unknown: the minimum stays suspended"
                             (fhirprofile:clean-p (issues external))
                             "an :UNKNOWN verdict became a finding"))
                    (let ((fhirprofile:*reference-resolver*
                            (hook nil (jobj "resourceType" "Practitioner"
                                            "id" "999"))))
                      (check "hook: a bare resource reads as :RESOLVED"
                             (fhirprofile:clean-p (issues external))
                             "a hook answering without a verdict was ignored"))
                    ;; the contained target never reaches the hook: the
                    ;; document decides what it holds itself
                    (let ((fhirprofile:*reference-resolver*
                            (hook :resolved (jobj "resourceType" "Practitioner"
                                                  "id" "p1"))))
                      (setf asked '())
                      (issues dangling)
                      (check "hook: a #id is decided in-engine, not asked"
                             (null asked)
                             (format nil "asked ~S" asked)))))
                ;; G4: resolution is a validation-time facility. Outside
                ;; a validation run the engine's own hook is untouched,
                ;; so plain FHIRPath still answers empty.
                (let ((fhirprofile:*reference-resolver*
                        (lambda (reference context)
                          (declare (ignore reference context))
                          (values (jobj "resourceType" "Patient" "id" "example")
                                  :resolved))))
                  (check "plain evaluation is unaffected by the hook"
                         (and (null schematicl-fhirpath:*resolver*)
                              (null (schematicl-fhirpath:evaluate
                                     (schematicl-fhirpath:parse
                                      "Observation.subject.resolve()")
                                     (schematicl-fhirpath:make-environment
                                      :resource resolved :model model))))
                         "resolve() answered outside validation")))))))
      (let ((patient (load-example "patient-example.json"))
            (observation (load-example "observation-example.json")))
        (labels ((parity (name resource &optional profile-name)
                   (let* ((profile (and profile-name
                                        (load-test-profile profile-name)))
                          (interpreted (fhirprofile:clean-p
                                        (validate-resource*
                                         resource :profile profile)))
                          (compiled (conforms-on-tape resource profile)))
                     (check (format nil "parity: ~A" name)
                            (eq interpreted compiled)
                            (format nil "interpreted ~A, compiled ~A"
                                    interpreted compiled)))))
          (dolist (example (append +examples+
                                   (mapcar #'first +root-violating-examples+)))
            (parity example (load-example example)))
          (dolist (entry +root-cases+)
            (parity (first entry) (funcall (second entry))))
          (parity "missing status"
                  (mutate observation '(("status") :remove)))
          (parity "unknown element"
                  (mutate patient '(("bogusElement") :set 1)))
          (parity "wrong primitive kind"
                  (mutate patient '(("birthDate") :set 19741225)))
          (parity "date regex"
                  (mutate patient '(("birthDate") :set "25-12-1974")))
          (parity "boolean as string"
                  (mutate patient '(("active") :set "true")))
          (parity "pat-1"
                  (mutate patient
                          '(("contact" 0 "name") :remove)
                          '(("contact" 0 "telecom") :remove)
                          '(("contact" 0 "address") :remove)
                          '(("contact" 0 "organization") :remove)
                          '(("contact" 0 "relationship") :remove)
                          '(("contact" 0 "period") :remove)))
          (parity "two choices"
                  (mutate observation '(("valueString") :set "185 lbs")))
          ;; the JSON shape rules must read the same on both walkers
          ;; one validator for several profiles must answer exactly
          ;; what running them one at a time answers: a resource
          ;; satisfies a set of profiles when it satisfies each
          (let ((pair (list (load-test-profile "gender-required.json")
                            (load-test-profile "named-names.json"))))
            (flet ((combined (resource) (conforms-on-tape* resource pair))
                   (separately (resource)
                     (and (conforms-on-tape resource (first pair))
                          (conforms-on-tape resource (second pair)))))
              (check "combined profiles: clean resource"
                     (eq (combined patient) (separately patient))
                     "combined and separate verdicts differ on a clean patient")
              (check "combined profiles: first one violated"
                     (let ((without (mutate patient '(("gender") :remove))))
                       (and (eq (combined without) (separately without))
                            (not (combined without))))
                     "a violation of one profile survived the combination")
              (check "combined profiles: second one violated"
                     (let ((nameless (mutate patient
                                             '(("name" 1 "given") :remove))))
                       (and (eq (combined nameless) (separately nameless))
                            (not (combined nameless))))
                     "a violation of the other profile survived")
              (check "combined profiles: base violation still caught"
                     (let ((broken (mutate patient
                                           '(("birthDate") :set 19741225))))
                       (and (eq (combined broken) (separately broken))
                            (not (combined broken))))
                     "the base definition stopped being checked")))
          (parity "repeating element as a bare object"
                  (mutate patient
                          `(("name") :set ,(svref (gethash "name" patient) 0))))
          (parity "scalar null"
                  (mutate patient '(("birthDate") :set :null)))
          (parity "unshadowed null in a primitive array"
                  (mutate patient
                          `(("name" 0 "given") :set ,(vector "A" :null))))
          (parity "shadowed null in a primitive array"
                  (mutate patient
                          `(("name" 0 "given") :set ,(vector "A" :null))
                          `(("name" 0 "_given")
                            :set ,(vector :null
                                          (jobj "extension"
                                                (vector
                                                 (jobj "url" "http://example.org/x"
                                                       "valueString" "y")))))))
          (parity "max-1 array"
                  (mutate patient '(("birthDate")
                                    :set #("1974-12-25" "1975-01-01"))))
          (parity "bad required binding"
                  (mutate patient '(("gender") :set "banana")))
          (parity "profile min ok" patient "gender-required.json")
          (parity "profile min violated"
                  (mutate patient '(("gender") :remove))
                  "gender-required.json")
          (parity "snapshot restatement clean" patient
                  "patient-snapshot.json")
          (parity "snapshot min violated"
                  (mutate patient '(("gender") :remove))
                  "patient-snapshot.json")
          (parity "type restriction ok" observation
                  "value-quantity-only.json")
          (parity "type restriction violated"
                  (mutate observation
                          '(("valueQuantity") :remove)
                          '(("valueString") :set "185 lbs"))
                  "value-quantity-only.json")
          (parity "fixed ok" observation "fixed-status.json")
          (parity "fixed violated"
                  (mutate observation '(("status") :set "amended"))
                  "fixed-status.json")
          ;; the depth ceiling: until the shared walkers could be
          ;; specialised on a profile path, the compiled tier accepted
          ;; this and the interpreted one rejected it
          (parity "deep fixed violated" patient "deep-fixed-family.json")
          (parity "deep fixed satisfied"
                  (mutate patient '(("name" 2 "family") :set "Chalmers"))
                  "deep-fixed-family.json")
          (parity "pattern ok" observation "loinc-coded.json")
          (parity "invariant ok" patient "named-names.json")
          (parity "invariant violated"
                  (mutate patient '(("name" 1 "given") :remove))
                  "named-names.json")
          (let ((extended
                  (mutate patient
                          `(("extension")
                            :set ,(vector
                                   (jobj "url" "http://example.org/importance"
                                         "valueCode" "vip"))))))
            (parity "slice present" extended "importance-extension.json")
            (parity "slice missing" patient "importance-extension.json")
            (parity "closed slicing violated"
                    (mutate extended
                            `(("extension")
                              :set ,(vector
                                     (jobj "url" "http://example.org/importance"
                                           "valueCode" "vip")
                                     (jobj "url" "http://example.org/other"
                                           "valueCode" "x"))))
                    "importance-extension.json"))
          (parity "$this pattern slice satisfied" patient
                  "identifier-pattern-slice.json")
          (parity "$this pattern slice violated"
                  (mutate patient '(("identifier" 0 "system")
                                    :set "urn:oid:9.9.9"))
                  "identifier-pattern-slice.json")
          (parity "exists-discriminated slice satisfied" patient
                  "identifier-exists-slice.json")
          (parity "exists-discriminated slice max"
                  (dated-identifiers patient 3)
                  "identifier-exists-slice.json")
          ;; the UCUM checks read the tape rather than a materialized
          ;; node, so both tiers get their own case
          (parity "malformed Quantity.code"
                  (mutate observation '(("valueQuantity" "code")
                                        :set "gg/dLL")))
          (parity "Quantity.code on a foreign system"
                  (mutate observation
                          '(("valueQuantity" "system")
                            :set "http://example.org/units")
                          '(("valueQuantity" "code") :set "gg/dLL")))
          (dolist (entry +value-bound-cases+)
            (destructuring-bind (name builder profile-name part) entry
              (declare (ignore part))
              (parity (format nil "bound: ~A" name)
                      (funcall builder) profile-name)))
          (parity "bound: an undecidable precision mismatch"
                  (born "1900") "date-bounds.json")
          (parity "bound: an inapplicable facet arm"
                  patient "date-bounds.json")
          (dolist (entry +calendar-cases+)
            (destructuring-bind (name builder part) entry
              (declare (ignore part))
              (parity (format nil "calendar: ~A" name) (funcall builder))))
          (dolist (entry +sliced-choice-cases+)
            (destructuring-bind (name builder profile-name part path) entry
              (declare (ignore part path))
              (parity (format nil "type slice: ~A" name)
                      (funcall builder) profile-name)))
          (dolist (entry +sliced-item-cases+)
            (destructuring-bind (name builder profile-name part path) entry
              (declare (ignore part path))
              (parity (format nil "value slice: ~A" name)
                      (funcall builder) profile-name)))
          (let ((fhirprofile:*membership-oracle* #'binding-oracle))
            (dolist (entry +binding-cases+)
              (destructuring-bind (name builder profile-name severity part) entry
                (declare (ignore severity part))
                (parity (format nil "binding: ~A" name)
                        (funcall builder) profile-name)))))
        ;; 5. the *contained-validator* hook: a host-supplied compiled
        ;; validator for the contained type must answer exactly what
        ;; the interpreted fallback answers, and must actually be asked
        (let* ((container
                 ;; the fixture's contained Organization violates org-1
                 ;; (nothing but an id), which is a root invariant of its
                 ;; own now: name it, or this section would measure that
                 ;; rejection instead of the hook
                 (mutate (load-example "patient-container-example.json")
                         '(("contained" 0 "name") :set "Acme")))
               (broken (mutate container
                               '(("contained" 0 "bogusElement") :set 1)))
               (asked '()))
          (let ((fhirprofile:*contained-validator*
                  (lambda (rtype)
                    (push rtype asked)
                    (let ((key (cons rtype nil)))
                      (or (gethash key *compiled-cache*)
                          (setf (gethash key *compiled-cache*)
                                (fhirprofile:compile-conformance-validator
                                 rtype
                                 :model (schematicl-fhirpath:r4-model))))))))
            (check "contained hook: clean container conforms"
                   (conforms-on-tape container nil)
                   "clean container rejected under the hook")
            (check "contained hook: asked for the contained type"
                   (equal asked '("Organization"))
                   (format nil "asked ~S" asked))
            (check "contained hook: broken contained rejected"
                   (not (conforms-on-tape broken nil))
                   "unknown element in contained accepted under the hook")
            ;; the hook is the only path on which a nested resource's
            ;; root invariants are evaluated COMPILED rather than
            ;; through the interpreted fallback, and the nested root is
            ;; its own %resource on both tiers
            (dolist (name '("org-1 in a bundle entry"
                            "bdl-3 in a bundled bundle"))
              (let* ((resource (funcall (second (find name +root-cases+
                                                      :key #'first
                                                      :test #'string=))))
                     (interpreted (fhirprofile:clean-p
                                   (validate-resource* resource)))
                     (compiled (conforms-on-tape resource)))
                (check (format nil "contained hook: parity on ~A" name)
                       (and (eq interpreted compiled) (not compiled))
                       (format nil "interpreted ~A, compiled ~A"
                               interpreted compiled)))))
          (check "contained fallback: broken contained rejected"
                 (not (conforms-on-tape broken nil))
                 "unknown element in contained accepted by the fallback")))
      ;; 5a. terminology gold standard: the tables BUILD-TERMINOLOGY
      ;; derives from the R4 core package are the ones the extraction
      ;; script committed. The package is fetched, not vendored, so
      ;; this skips loudly when it is absent.
      (let ((directory (%system-relative +r4-core-package+)))
        (if (not (probe-file directory))
            (when stream
              (format stream "~&SKIP terminology gold standard — no ~A~%"
                      +r4-core-package+))
            (multiple-value-bind (codes sets) (terminology-parity directory)
              (check "terminology gold standard: package build matches the extraction"
                     (and (zerop codes) (zerop sets))
                     (format nil "~D codesystem and ~D valueset mismatch(es)"
                             codes sets)))))
      ;; 5a2. the published vital-sign profiles, which are where the
      ;; type-sliced choice came from: us-core-heart-rate fixes the
      ;; unit of its valueQuantity and us-core-body-weight binds it,
      ;; and both facets sit on an entry inside the slice. Fetched,
      ;; not vendored, so this skips loudly too.
      (let ((directory (%system-relative +us-core-package+)))
        (if (not (probe-file directory))
            (when stream
              (format stream "~&SKIP published vital-sign profiles — no ~A~%"
                      +us-core-package+))
            (flet ((verdict (profile-name code)
                     (let* ((profile (package-profile directory profile-name))
                            (resource (unit-observation
                                       "value" 72 "unit" code "code" code
                                       "system" "http://unitsofmeasure.org"))
                            (issues (validate-resource* resource
                                                        :profile profile)))
                       (values issues
                               (eq (fhirprofile:clean-p issues)
                                   (conforms-on-tape resource profile))))))
              (multiple-value-bind (issues agreed) (verdict "us-core-heart-rate"
                                                            "kg")
                (check "published: a heart rate in kilograms is rejected"
                       (and agreed
                            (issue-matching
                             issues :error :message-part "fixed value"
                                    :path-part "Observation.valueQuantity.code"))
                       (format nil "~:[tiers disagree; ~;~]~{~A~^; ~}" agreed
                               (mapcar #'princ-to-string issues))))
              (multiple-value-bind (issues agreed) (verdict "us-core-heart-rate"
                                                            "/min")
                (check "published: a heart rate in /min meets the fixed unit"
                       (and agreed
                            (not (issue-matching
                                  issues :error
                                  :path-part "Observation.valueQuantity")))
                       (format nil "~:[tiers disagree; ~;~]~{~A~^; ~}" agreed
                               (mapcar #'princ-to-string issues))))
              ;; the same entry, binding rather than fixing: kg is in
              ;; the profile's set for a body weight and [degF] is not
              (multiple-value-bind (issues agreed) (verdict "us-core-body-weight"
                                                            "[degF]")
                (check "published: a body weight in degrees is rejected"
                       (and agreed
                            (issue-matching issues :error
                                            :message-part "required value set"))
                       (format nil "~:[tiers disagree; ~;~]~{~A~^; ~}" agreed
                               (mapcar #'princ-to-string issues))))
              (multiple-value-bind (issues agreed) (verdict "us-core-body-weight"
                                                            "kg")
                (check "published: a body weight in kilograms is accepted"
                       (and agreed
                            (not (issue-matching issues :error
                                                 :message-part
                                                 "required value set")))
                       (format nil "~:[tiers disagree; ~;~]~{~A~^; ~}" agreed
                               (mapcar #'princ-to-string issues))))
              ;; us-core-blood-pressure slices Observation.component by
              ;; a pattern on the component's code, so the unit it fixes
              ;; belongs to the systolic slice and to no other component
              (let ((profile (package-profile directory
                                              "us-core-blood-pressure")))
                (flet ((bp-verdict (resource)
                         (let ((issues (validate-resource* resource
                                                           :profile profile)))
                           (values issues
                                   (eq (fhirprofile:clean-p issues)
                                       (conforms-on-tape resource profile))))))
                  (multiple-value-bind (issues agreed)
                      (bp-verdict (blood-pressure
                                   (bp-component "8480-6" "mm[Hg]")
                                   (bp-component "8462-4" "mm[Hg]")))
                    (check "published: a blood pressure in mm[Hg] is accepted"
                           (and agreed (fhirprofile:clean-p issues))
                           (format nil "~:[tiers disagree; ~;~]~{~A~^; ~}" agreed
                                   (mapcar #'princ-to-string issues))))
                  (multiple-value-bind (issues agreed)
                      (bp-verdict (blood-pressure
                                   (bp-component "8480-6" "kg")
                                   (bp-component "8462-4" "mm[Hg]")))
                    (check "published: a systolic pressure in kilograms is rejected"
                           (and agreed
                                (issue-matching
                                 issues :error
                                 :message-part "fixed value in slice systolic"
                                 :path-part
                                 "Observation.component.valueQuantity.code"))
                           (format nil "~:[tiers disagree; ~;~]~{~A~^; ~}" agreed
                                   (mapcar #'princ-to-string issues))))
                  (multiple-value-bind (issues agreed)
                      (bp-verdict (blood-pressure
                                   (loinc-component
                                    "8480-6" "dataAbsentReason"
                                    (jobj "coding"
                                          (vector (jobj "system" "http://terminology.hl7.org/CodeSystem/data-absent-reason"
                                                        "code" "unknown"))))
                                   (bp-component "8462-4" "mm[Hg]")))
                    (check "published: a systolic component with no value is accepted"
                           (and agreed (fhirprofile:clean-p issues))
                           (format nil "~:[tiers disagree; ~;~]~{~A~^; ~}" agreed
                                   (mapcar #'princ-to-string issues)))))))))
      ;; 5b. residual invariants — the ones the compiler could not
      ;; lower — carry their own expression, so a constraint key the
      ;; base R4 table does not define is still evaluated. A host with
      ;; implementation guides compiles against its own model.
      (flet ((residual-ok-p (json)
               (let* ((document (jaysimd:parse-document
                                 (sb-ext:string-to-octets
                                  json :external-format :utf-8)))
                      (tape (jaysimd:document-tape document))
                      (fhirprofile::*model* (schematicl-fhirpath:r4-model)))
                 (fhirprofile::fast-invariants-ok-p
                  (vector (list "ig-1" "active"))
                  tape 1 "Patient"))))
        (check "residual invariant: unknown key is evaluated, not skipped"
               (not (residual-ok-p "{\"active\":false}"))
               "a constraint key absent from the base R4 table passed silently")
        (check "residual invariant: conforming resource still passes"
               (residual-ok-p "{\"active\":true}")
               "a satisfied constraint was reported as a violation"))
      ;; 5c. LOWER-CONDITION's tribool: a host trigger condition
      ;; matches on a decidable true only, so the form must answer
      ;; T/NIL/:EMPTY and report every lowered runtime error as
      ;; :EMPTY, where an invariant would pass. What does not lower
      ;; whole refuses with kind NIL, there being no partial tier.
      (let ((observation
              "{\"resourceType\":\"Observation\",\"status\":\"final\",~
               \"valueQuantity\":{\"value\":170.0},~
               \"subject\":{\"reference\":\"Patient/1\"}}"))
        (flet ((verdict (expression &optional (json observation))
                 (multiple-value-bind (function kind)
                     (fhirprofile:compile-condition
                      expression expression "Observation"
                      :model (schematicl-fhirpath:r4-model)
                      :refused-names '("id"))
                   (if (null kind)
                       :unlowerable
                       (let* ((document
                                (jaysimd:parse-document
                                 (sb-ext:string-to-octets
                                  (format nil json)
                                  :external-format :utf-8)))
                              (tape (jaysimd:document-tape document)))
                         (funcall function 1 tape (jaysimd:tape-words tape)
                                  (jaysimd:tape-strings tape)))))))
          (check "condition: decidable true"
                 (eq t (verdict "%current.status = 'final'"))
                 "a matching condition did not answer T")
          (check "condition: decidable false"
                 (eq nil (verdict "%current.status = 'amended'"))
                 "a non-matching condition did not answer NIL")
          (check "condition: absent element is :EMPTY"
                 (eq :empty (verdict "%current.issued = '2026-01-01'"))
                 "an empty operand did not answer :EMPTY")
          (check "condition: %current inside where() is the resource"
                 (eq t (verdict
                        "%current.valueQuantity.where(%current.status = 'final').exists()"))
                 "%current did not resolve to the root inside where()")
          (check "condition: lowered runtime error is :EMPTY, not a pass"
                 (eq :empty (verdict "%current.status > 4"))
                 "a type-mismatch comparison did not answer :EMPTY")
          (check "condition: %previous refuses"
                 (eq :unlowerable
                     (verdict "%previous.status != %current.status"))
                 "a condition over two documents claimed to lower")
          (check "condition: a refused element name refuses"
                 (eq :unlowerable (verdict "%current.id = 'x'"))
                 "a host-refused element name lowered anyway")
          (check "condition: an unsupported function refuses"
                 (eq :unlowerable
                     (verdict "%current.code.coding.aggregate($this).exists()"))
                 "an unlowerable expression did not refuse with kind NIL")))
      ;; 6. lowered invariants agree with the interpreter on every
      ;; constraint focus the walker visits in the official examples
      (multiple-value-bind (compared lowered mismatches)
          (differential-lowering-report)
        (check (format nil "lowering differential: ~D foci over ~D lowered (key,type) pairs"
                       compared lowered)
               (and (plusp compared) (null mismatches))
               (format nil "~D mismatch(es): ~{~A~^, ~}"
                       (length mismatches)
                       (mapcar (lambda (m)
                                 (format nil "~A@~A lowered=~A interpreted=~A"
                                         (first m) (second m)
                                         (third m) (fourth m)))
                               (subseq mismatches
                                       0 (min 5 (length mismatches)))))))
      ;; 7. compiled bodies survive the way through the code cache
      (dolist (result (code-cache-report))
        (apply #'check result)))
    (if failures
        (progn
          (when stream
            (format stream "~&PROFILE SUITE: ~D failure(s)~%"
                    (length failures)))
          (error "profile suite failed: ~{~A~^, ~}" (mapcar #'car failures)))
        (when stream (format stream "~&PROFILE SUITE: all passed~%")))
    (null failures)))

(defun fresh-r4-model ()
  (let ((schematicl-fhirpath::*r4-model* nil))
    (schematicl-fhirpath:r4-model)))

(defun code-cache-report ()
  (let ((directory (merge-pathnames
                    (format nil "schematicl-cache-~36R/"
                            (random (expt 36 8) (make-random-state t)))
                    (uiop:temporary-directory)))
        (patient (jaysimd:parse-document
                  (read-octets (%system-relative
                                "vendor/fhirpath/input/patient-example.json"))))
        (observation (jaysimd:parse-document
                      (read-octets (%system-relative
                                    "vendor/fhirpath/input/observation-example.json")))))
    (unwind-protect
         (let* ((first (fhirprofile:open-code-cache directory))
                (built (fhirprofile:compile-conformance-validator
                        "Patient" :model (fresh-r4-model) :cache first))
                (written (fhirprofile:save-code-cache first))
                (second (fhirprofile:open-code-cache directory))
                (loaded (fhirprofile:compile-conformance-validator
                         "Patient" :model (fresh-r4-model) :cache second))
                (compiled-again (fhirprofile:save-code-cache second)))
           (fhirprofile:open-code-cache directory
                                        :stamp-lines '("another version"))
           (list (list "cache: bodies are written" (plusp written)
                       "nothing was written")
                 (list "cache: an object in a body leaves the form"
                       (let ((table (make-hash-table)))
                         (multiple-value-bind (body objects)
                             (fhirprofile::lift-objects
                              `(f ,table '(1 ,table) '(2 "s")))
                           (and (equalp objects (vector table (list 1 table)))
                                (fhirprofile::form-key body))))
                       "the form kept an object or lost its key")
                 (list "cache: a second build compiles nothing"
                       (zerop compiled-again)
                       (format nil "~D bodies compiled again" compiled-again))
                 (list "cache: the loaded validator accepts what the built one accepts"
                       (and (funcall built patient) (funcall loaded patient))
                       "the Patient example was rejected")
                 (list "cache: the loaded validator rejects another type"
                       (not (funcall loaded observation))
                       "an Observation passed as Patient")
                 (list "cache: another stamp empties the directory"
                       (null (directory (merge-pathnames "*.fasl" directory)))
                       "compiled files survived a changed stamp")))
      (uiop:delete-directory-tree directory :validate t
                                            :if-does-not-exist :ignore))))
