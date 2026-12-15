;;; SPDX-FileCopyrightText: © 2024 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(defpackage #:schematicl-fhirprofile
  (:use #:cl)
  (:local-nicknames (#:fhirpath #:schematicl-fhirpath)
                    (#:tape #:schematicl-tape)
                    (#:ucum #:schematicl-ucum))
  (:export
   #:validate-resource
   #:*membership-oracle*
   #:issue
   #:issue-p
   #:issue-severity
   #:issue-path
   #:issue-key
   #:issue-message
   #:issues-of-severity
   #:clean-p
   #:build-terminology
   #:load-profile
   #:profile
   #:profile-p
   #:profile-name
   #:profile-base
   #:element-target-profiles
   #:element-type-profiles
   #:*reference-resolver*
   #:compile-conformance-validator
   #:open-code-cache
   #:save-code-cache
   #:lower-condition
   #:compile-condition
   #:*contained-validator*))
