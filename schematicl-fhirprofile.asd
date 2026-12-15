;;; SPDX-FileCopyrightText: © 2024 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(defsystem "schematicl-fhirprofile"
  :description "Validation of FHIR resources against the definitions of
FHIR release 4 and against profiles: an interpreted validator that
reports issues, and a compiler to validators that walk the tape once."
  :author "m-creations GmbH"
  :licence "AGPL-3.0-or-later"
  :version "0.1.0"
  :depends-on ("schematicl-fhirpath" "schematicl-tape" "schematicl-ucum"
               "jaysimd")
  :pathname "source/fhirprofile"
  :serial t
  :components ((:file "package")
               (:file "tape")
               (:file "terminology")
               (:file "profile")
               (:file "validator")
               (:file "fhirpath-tape")
               (:file "compiler"))
  :in-order-to ((test-op (test-op "schematicl-fhirprofile/test"))))

(defsystem "schematicl-fhirprofile/test"
  :description "Validates examples, which must be clean, and mutations
of them, each of which must produce its issue."
  :author "m-creations GmbH"
  :licence "AGPL-3.0-or-later"
  :depends-on ("schematicl-fhirprofile")
  :pathname "test"
  :components ((:file "profile-suite"))
  :perform (test-op (operation component)
             (uiop:symbol-call '#:schematicl-fhirprofile/test '#:run-suite)))
