;;; SPDX-FileCopyrightText: © 2023 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(defsystem "schematicl-ucum"
  :description "The Unified Code for Units of Measure (UCUM): a parser
for unit terms, canonical forms, exact conversion, unit algebra and
display names."
  :author "m-creations GmbH"
  :licence "AGPL-3.0-or-later"
  :version "0.1.0"
  :pathname "source/ucum"
  :serial t
  :components ((:file "package")
               (:file "data")
               (:file "parser")
               (:file "engine"))
  :in-order-to ((test-op (test-op "schematicl-ucum/test"))))

(defsystem "schematicl-ucum/test"
  :description "Runs the UCUM functional test suite against schematicl-ucum."
  :author "m-creations GmbH"
  :licence "AGPL-3.0-or-later"
  :depends-on ("schematicl-ucum")
  :pathname "test"
  :components ((:file "ucum-suite"))
  :perform (test-op (operation component)
             (uiop:symbol-call '#:schematicl-ucum/test '#:run-suite)))
