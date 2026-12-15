;;; SPDX-FileCopyrightText: © 2023 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(defpackage #:schematicl-jsonschema
  (:use #:cl)
  (:local-nicknames (#:tape #:schematicl-tape))
  (:export
   #:compile-schema
   #:*schema-resolver*
   #:validator
   #:validator-p
   #:validate
   #:compile-units
   #:missing-units
   #:write-units
   #:schema-error
   #:schema-error-message
   #:schema-error-location
   #:validation-error
   #:recursion-limit-exceeded))
