;;; SPDX-FileCopyrightText: © 2024 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(defsystem "schematicl-cql"
  :description "A subset of the Clinical Quality Language (CQL) 1.5:
lexer, parser, interpreter and a compiler of libraries to native code."
  :author "m-creations GmbH"
  :licence "AGPL-3.0-or-later"
  :version "0.1.0"
  :depends-on ("schematicl-fhirpath" "schematicl-tape" "schematicl-ucum"
               "tyrannosaurus-regex")
  :pathname "source/cql"
  :serial t
  :components ((:file "package")
               (:file "values")
               (:file "lexer")
               (:file "parser")
               (:file "eval")
               (:file "compiler"))
  :in-order-to ((test-op (test-op "schematicl-cql/test"))))

(defsystem "schematicl-cql/test"
  :description "Runs the CQL engine test suite against schematicl-cql."
  :author "m-creations GmbH"
  :licence "AGPL-3.0-or-later"
  :depends-on ("schematicl-cql")
  :pathname "test"
  :components ((:file "cql-suite"))
  :perform (test-op (operation component)
             (uiop:symbol-call '#:schematicl-cql/test '#:run-suite)))
