;;;; SPDX-License-Identifier: AGPL-3.0-or-later

(defpackage #:schematicl-jsonschema
  (:use #:cl)
  (:local-nicknames (#:tape #:schematicl-tape))
  (:export
   #:validator
   #:validator-p
   #:validate))
