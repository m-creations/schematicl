;;; SPDX-FileCopyrightText: © 2023 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(defsystem "schematicl-tape"
  :description "Building blocks for validators compiled against the
jaysimd tape: typed access, name matching, exact numbers."
  :author "m-creations GmbH"
  :licence "AGPL-3.0-or-later"
  :version "0.1.0"
  :depends-on ("jaysimd" "tyrannosaurus-regex")
  :pathname "source/tape"
  :serial t
  :components ((:file "package")
               (:file "policy")
               (:file "access")
               (:file "names")
               (:file "numbers")
               (:file "patterns")))
