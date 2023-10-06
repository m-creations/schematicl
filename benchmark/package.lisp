;;;; SPDX-License-Identifier: AGPL-3.0-or-later

(defpackage #:schematicl-jsonschema/benchmark
  (:use #:cl)
  (:local-nicknames (#:tape #:schematicl-tape)
                    (#:jsonschema #:schematicl-jsonschema))
  (:export #:run))
