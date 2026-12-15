;;; SPDX-FileCopyrightText: © 2024 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(defpackage #:schematicl-cql
  (:use #:cl)
  (:local-nicknames (#:fhirpath #:schematicl-fhirpath)
                    (#:tape #:schematicl-tape)
                    (#:ucum #:schematicl-ucum))
  (:export
   ;; values.lisp
   #:cql-error #:cql-error-message #:cql-unsupported
   #:cql-null #:cql-null-p #:+null+ #:nullp
   #:interval #:interval-p #:make-interval
   #:interval-low #:interval-high
   #:interval-low-closed #:interval-high-closed
   #:cql-ratio #:cql-ratio-p #:make-cql-ratio
   #:cql-ratio-numerator #:cql-ratio-denominator
   #:terminology #:terminology-p #:make-terminology
   #:terminology-kind #:terminology-name #:terminology-id
   ;; a host builds tuples with MAKE-TUPLE and reads them with
   ;; TUPLE-MEMBER / MAP-TUPLE, which also read the string-keyed hash
   ;; tables *RETRIEVE* is still allowed to answer with
   #:cql-tuple #:cql-tuple-p #:make-tuple #:intern-member-name
   #:tuplep #:tuple-width #:tuple-member #:map-tuple #:tuple-pairs
   #:cql-equal #:cql-equivalent #:cql-compare #:cql-to-string
   ;; parser.lisp
   #:parse #:parse-library
   ;; eval.lisp
   #:evaluate #:evaluate-library #:make-environment
   #:*retrieve* #:*valueset-member* #:*now*
   ;; compiler.lisp
   #:compile-library #:compile-expression #:compiled-library-p
   #:library-values #:library-value))
