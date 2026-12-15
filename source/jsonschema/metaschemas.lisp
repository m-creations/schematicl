;;; SPDX-FileCopyrightText: © 2023 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:schematicl-jsonschema)

(defparameter *metaschemas*
  (macrolet ((embed (&rest entries)
               (let ((directory (merge-pathnames
                                 "metaschema/"
                                 (or *compile-file-truename* *load-truename*))))
                 `(list
                   ,@(loop for (uri file) in entries
                           collect
                           (with-open-file (stream (merge-pathnames file directory)
                                                   :element-type '(unsigned-byte 8))
                             (let ((octets (make-array
                                            (file-length stream)
                                            :element-type '(unsigned-byte 8))))
                               (read-sequence octets stream)
                               `(cons ,uri ,octets))))))))
    (embed
     ("http://json-schema.org/draft-04/schema" "draft4.json")
     ("http://json-schema.org/draft-06/schema" "draft6.json")
     ("http://json-schema.org/draft-07/schema" "draft7.json")
     ("https://json-schema.org/draft/2019-09/schema" "draft2019-09/schema.json")
     ("https://json-schema.org/draft/2019-09/meta/core"
      "draft2019-09/meta/core.json")
     ("https://json-schema.org/draft/2019-09/meta/applicator"
      "draft2019-09/meta/applicator.json")
     ("https://json-schema.org/draft/2019-09/meta/validation"
      "draft2019-09/meta/validation.json")
     ("https://json-schema.org/draft/2019-09/meta/meta-data"
      "draft2019-09/meta/meta-data.json")
     ("https://json-schema.org/draft/2019-09/meta/format"
      "draft2019-09/meta/format.json")
     ("https://json-schema.org/draft/2019-09/meta/content"
      "draft2019-09/meta/content.json")
     ("https://json-schema.org/draft/2020-12/schema" "draft2020-12/schema.json")
     ("https://json-schema.org/draft/2020-12/meta/core"
      "draft2020-12/meta/core.json")
     ("https://json-schema.org/draft/2020-12/meta/applicator"
      "draft2020-12/meta/applicator.json")
     ("https://json-schema.org/draft/2020-12/meta/unevaluated"
      "draft2020-12/meta/unevaluated.json")
     ("https://json-schema.org/draft/2020-12/meta/validation"
      "draft2020-12/meta/validation.json")
     ("https://json-schema.org/draft/2020-12/meta/meta-data"
      "draft2020-12/meta/meta-data.json")
     ("https://json-schema.org/draft/2020-12/meta/format-annotation"
      "draft2020-12/meta/format-annotation.json")
     ("https://json-schema.org/draft/2020-12/meta/format-assertion"
      "draft2020-12/meta/format-assertion.json")
     ("https://json-schema.org/draft/2020-12/meta/content"
      "draft2020-12/meta/content.json")))
  "The official metaschemas: a list of (URI . bytes).")
