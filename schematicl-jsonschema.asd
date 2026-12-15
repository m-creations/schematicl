;;; SPDX-FileCopyrightText: © 2023 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(defsystem "schematicl-jsonschema"
  :description "JSON Schema validation: a schema is compiled to native
code that validates documents on the jaysimd tape."
  :author "m-creations GmbH"
  :licence "AGPL-3.0-or-later"
  :version "0.1.0"
  :depends-on ("schematicl-tape" (:require "sb-md5"))
  :pathname "source/jsonschema"
  :serial t
  :components ((:file "package")
               (:file "conditions")
               (:file "json")
               (:file "uri")
               (:file "dialect")
               (:file "metaschemas")
               (:file "schema")
               (:file "validator")
               (:file "interpreter")
               (:file "normalize")
               (:file "runtime")
               (:file "generate")
               (:file "compile"))
  :in-order-to ((test-op (test-op "schematicl-jsonschema/test"))))

(defsystem "schematicl-jsonschema/test"
  :description "Tests of schematicl-tape and schematicl-jsonschema."
  :depends-on ("schematicl-jsonschema" "hu.dwim.stefil" "cl-ppcre")
  :pathname "test"
  :serial t
  :components ((:file "package")
               (:file "regex")
               (:file "tape")
               (:file "numbers")
               (:file "values")
               (:file "patterns")
               (:file "interface")
               (:file "suite")
               (:file "generated")
               (:file "threads")
               (:file "cache"))
  :perform (test-op (op c)
             (uiop:symbol-call '#:schematicl-jsonschema/test '#:run-tests)))

(defsystem "schematicl-jsonschema/benchmark"
  :description "Benchmark of schematicl-jsonschema."
  :depends-on ("schematicl-jsonschema")
  :pathname "benchmark"
  :serial t
  :components ((:file "package")
               (:file "specimens")
               (:file "benchmark")))
