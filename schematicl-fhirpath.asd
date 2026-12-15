;;; SPDX-FileCopyrightText: © 2024 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(defsystem "schematicl-fhirpath"
  :description "FHIRPath over parsed JSON: lexer, parser and evaluator,
with the model of FHIR release 4 for typed navigation."
  :author "m-creations GmbH"
  :licence "AGPL-3.0-or-later"
  :version "0.1.0"
  :depends-on ("schematicl-tape" "schematicl-ucum" "jaysimd"
               "tyrannosaurus-regex")
  :pathname "source/fhirpath"
  :serial t
  :components ((:file "package")
               (:file "values")
               (:file "model")
               (:file "parser")
               (:file "eval"))
  :in-order-to ((test-op (test-op "schematicl-fhirpath/test")
                         (test-op "schematicl-fhirpath/fhirpathjs"))))

(defsystem "schematicl-fhirpath/test"
  :description "Runs the FHIRPath test suites of FHIR release 4 and
release 5 and the checks of the model."
  :author "m-creations GmbH"
  :licence "AGPL-3.0-or-later"
  :depends-on ("schematicl-fhirpath")
  :pathname "test"
  :components ((:file "fhirpath-suite")
               (:file "model-suite"))
  :perform (test-op (operation component)
             (uiop:symbol-call '#:schematicl-fhirpath/model-test '#:run-suite)
             (uiop:symbol-call '#:schematicl-fhirpath/test '#:run-suite)))

(defsystem "schematicl-fhirpath/fhirpathjs"
  :description "Runs the test cases of fhirpath.js."
  :author "m-creations GmbH"
  :licence "AGPL-3.0-or-later"
  :depends-on ("schematicl-fhirpath")
  :pathname "test"
  :components ((:file "fhirpathjs-suite"))
  :perform (test-op (operation component)
             (uiop:symbol-call '#:schematicl-fhirpath/fhirpathjs '#:run-suite)))
