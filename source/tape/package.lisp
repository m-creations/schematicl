;;;; SPDX-License-Identifier: AGPL-3.0-or-later

(defpackage #:schematicl-tape
  (:use #:cl)
  (:export
   ;; policy
   #:validator-declarations
   #:validator-lambda
   #:compile-validator
   ;; types
   #:words
   #:octets
   #:word
   #:index
   #:offset
   ;; tags and type tests
   #:tag
   #:+object+ #:+array+ #:+short-string+ #:+long-string+
   #:+signed+ #:+unsigned+ #:+double+
   #:+true+ #:+false+ #:+null+
   #:object-p #:array-p #:string-p #:short-string-p #:number-p
   #:boolean-p #:true-p #:false-p #:null-p
   ;; containers
   #:container-end
   #:container-count
   #:+saturated-count+
   #:child-count
   #:after
   #:do-members
   #:do-elements
   ;; strings
   #:short-length
   #:string-offset
   #:string-range
   #:load-8 #:load-16 #:load-32 #:load-64
   #:count-code-points
   ;; names
   #:utf-8-octets
   #:octets=-form
   #:name=-form
   #:name=
   #:name-case-form
   #:name-case
   #:string-word=
   ;; patterns
   #:simple-pattern
   #:parse-simple-pattern
   #:simple-pattern-form
   #:pattern-form
   ;; numbers
   #:signed-value
   #:unsigned-value
   #:double-value
   #:number-range
   #:read-exact-number
   #:+tiny-exponent+
   #:tiny #:tiny-p #:tiny-negative-p #:tiny-digits #:tiny-exponent
   #:exact-value
   #:exact-compare
   #:exact-at-least-p
   #:exact-at-most-p
   #:exact-multiple-p
   #:exact-member-p
   #:double-bracket
   #:integral-number-p))
