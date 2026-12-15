;;; SPDX-FileCopyrightText: © 2023 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:schematicl-jsonschema/test)

(defun valid-p (validator json)
  (jsonschema:validate validator (jaysimd:parse-document json)))

(deftest test-schema-inputs ()
  (let ((text "{\"type\":\"integer\"}"))
    (dolist (schema (list text
                          (tape:utf-8-octets text)
                          (jaysimd:parse-document text)
                          (jaysimd:build-tape text)))
      (let ((validator (jsonschema:compile-schema schema)))
        (is (jsonschema:validator-p validator))
        (is (valid-p validator "7"))
        (is (not (valid-p validator "7.5")))
        ;; a bare tape as instance
        (is (jsonschema:validate validator (jaysimd:build-tape "1.0")))))))

(deftest test-default-dialect ()
  ;; the array form of items means positions before 2020-12 and nothing
  ;; a 2020-12 schema may contain
  (let ((schema "{\"items\":[{\"type\":\"string\"}]}"))
    (is (not (valid-p (jsonschema:compile-schema schema :default-dialect :draft7)
                      "[1]")))
    (signals jsonschema:schema-error (jsonschema:compile-schema schema)))
  ;; $schema overrides the default
  (is (not (valid-p (jsonschema:compile-schema
                     "{\"$schema\":\"http://json-schema.org/draft-07/schema#\",
                       \"items\":[{\"type\":\"string\"}]}")
                    "[1]")))
  (signals jsonschema:schema-error
    (jsonschema:compile-schema "{}" :default-dialect :draft3)))

(deftest test-resolver ()
  (let* ((asked '())
         (resolver (lambda (uri)
                     (push uri asked)
                     (when (string= uri "http://example.com/string.json")
                       "{\"type\":\"string\"}")))
         (schema "{\"$id\":\"http://example.com/root.json\",
                   \"properties\":{\"a\":{\"$ref\":\"string.json\"}}}"))
    (let ((validator (jsonschema:compile-schema schema :resolver resolver)))
      (is (equal '("http://example.com/string.json") asked))
      (is (valid-p validator "{\"a\":\"x\"}"))
      (is (not (valid-p validator "{\"a\":1}"))))
    ;; the special variable is the default
    (let ((jsonschema:*schema-resolver* resolver))
      (is (valid-p (jsonschema:compile-schema schema) "{\"a\":\"x\"}")))
    ;; unknown to the resolver
    (signals jsonschema:schema-error (jsonschema:compile-schema schema))
    ;; the metaschemas need no resolver
    (let ((validator (jsonschema:compile-schema
                      "{\"$ref\":\"https://json-schema.org/draft/2020-12/schema\"}")))
      (is (valid-p validator "{\"type\":\"string\"}"))
      (is (not (valid-p validator "{\"type\":7}"))))))

(deftest test-schema-errors ()
  (dolist (schema '("{" "7" "[]" "{\"type\":\"int\"}" "{\"type\":[]}"
                    "{\"minLength\":-1}" "{\"minLength\":1.5}"
                    "{\"required\":\"a\"}" "{\"pattern\":\"(\"}"
                    "{\"pattern\":\"\\\\p{Nonsense}\"}"
                    "{\"properties\":[]}" "{\"allOf\":{}}"
                    "{\"multipleOf\":0}" "{\"minimum\":1e-5000}"
                    "{\"const\":[1e-5000]}"
                    "{\"$ref\":\"#/nowhere\"}" "{\"$ref\":\"#nowhere\"}"
                    "{\"$ref\":\"http://example.com/unknown\"}"
                    "{\"$schema\":\"http://example.com/dialect\"}"))
    (signals jsonschema:schema-error (jsonschema:compile-schema schema)))
  (handler-case (jsonschema:compile-schema
                 "{\"properties\":{\"a\":{\"type\":\"int\"}}}")
    (jsonschema:schema-error (condition)
      (is (string= "#/properties/a"
                   (jsonschema:schema-error-location condition)))
      (is (stringp (jsonschema:schema-error-message condition)))
      (is (search "type" (princ-to-string condition))))))

(deftest test-recursion-limit ()
  (dolist (schema '("{\"$ref\":\"#\"}"
                    "{\"allOf\":[{\"$ref\":\"#\"}]}"
                    "{\"$defs\":{\"a\":{\"$ref\":\"#/$defs/b\"},
                                \"b\":{\"not\":{\"$ref\":\"#/$defs/a\"}}},
                      \"$ref\":\"#/$defs/a\"}"))
    (let ((validator (jsonschema:compile-schema schema)))
      (signals jsonschema:recursion-limit-exceeded (valid-p validator "1"))))
  ;; a cycle that is not reached does no harm
  (let ((validator (jsonschema:compile-schema
                    "{\"if\":{\"type\":\"string\"},\"else\":{\"$ref\":\"#\"}}")))
    (is (valid-p validator "\"x\""))
    (signals jsonschema:validation-error (valid-p validator "1")))
  ;; recursion that consumes the instance is not limited by the counter
  (let ((validator (jsonschema:compile-schema
                    "{\"type\":\"array\",\"items\":{\"$ref\":\"#\"}}"))
        (deep (with-output-to-string (out)
                (dotimes (i 1000) (write-char #\[ out))
                (dotimes (i 1000) (write-char #\] out)))))
    (is (valid-p validator deep))))

(deftest test-duplicate-names ()
  (flet ((check (schema json)
           (valid-p (jsonschema:compile-schema schema) json)))
    ;; every occurrence is checked
    (is (not (check "{\"properties\":{\"a\":{\"type\":\"integer\"}}}"
                    "{\"a\":1,\"a\":\"x\"}")))
    (is (not (check "{\"properties\":{\"a\":{\"type\":\"integer\"}}}"
                    "{\"a\":\"x\",\"a\":1}")))
    (is (not (check "{\"additionalProperties\":{\"type\":\"integer\"}}"
                    "{\"a\":1,\"a\":\"x\"}")))
    ;; occurrences are counted
    (is (not (check "{\"maxProperties\":1}" "{\"a\":1,\"a\":1}")))
    (is (check "{\"minProperties\":2}" "{\"a\":1,\"a\":1}"))
    ;; one occurrence satisfies required, and a repeated name does not
    ;; stand for a missing one
    (is (check "{\"required\":[\"a\"]}" "{\"a\":1,\"a\":2}"))
    (is (not (check "{\"required\":[\"a\",\"b\"]}" "{\"a\":1,\"a\":2}")))
    ;; found by the generated tests: the first occurrence must not make
    ;; the second one count as evaluated
    (is (not (check "{\"unevaluatedProperties\":{\"type\":\"number\"}}"
                    "{\"a\":3,\"a\":{\"c\":2}}")))
    (is (check "{\"properties\":{\"a\":true},\"unevaluatedProperties\":false}"
               "{\"a\":3,\"a\":{\"c\":2}}"))
    ;; equality looks at the first occurrence
    (is (check "{\"const\":{\"a\":1}}" "{\"a\":1,\"a\":2}"))
    (is (not (check "{\"const\":{\"a\":2}}" "{\"a\":1,\"a\":2}")))))

(deftest test-number-meaning ()
  (flet ((check (schema json)
           (valid-p (jsonschema:compile-schema schema) json)))
    (is (check "{\"type\":\"integer\"}" "1.0"))
    (is (check "{\"type\":\"integer\"}" "1e2"))
    (is (not (check "{\"type\":\"integer\"}" "1.0000000000000000000000001")))
    (is (check "{\"const\":1}" "1.0"))
    (is (not (check "{\"const\":0.1}" "0.1000000000000000055511151231257827")))
    (is (check "{\"multipleOf\":0.01}" "0.07"))
    (is (not (check "{\"multipleOf\":0.01}" "0.075")))
    (is (check "{\"minimum\":18446744073709551616}" "18446744073709551616"))
    (is (not (check "{\"minimum\":18446744073709551616}"
                    "18446744073709551615")))
    (is (not (check "{\"maximum\":9007199254740993}" "9007199254740994")))
    (is (check "{\"exclusiveMaximum\":9007199254740993}" "9007199254740992"))
    ;; below the cap: decided by the sign
    (is (check "{\"minimum\":0}" "1e-5000"))
    (is (not (check "{\"minimum\":0}" "-1e-5000")))
    (is (not (check "{\"exclusiveMinimum\":0}" "0e-5000")))
    (is (check "{\"exclusiveMinimum\":0}" "1e-5000"))
    (is (not (check "{\"type\":\"integer\"}" "1e-5000")))
    (is (not (check "{\"multipleOf\":2}" "1e-5000")))
    (is (not (check "{\"const\":0}" "1e-5000")))
    (is (check "{\"uniqueItems\":true}" "[1e-5000,2e-5000,0]"))
    (is (not (check "{\"uniqueItems\":true}" "[1e-5000,10e-5001]")))))

(deftest test-ecmascript-patterns ()
  (flet ((check (pattern string)
           (valid-p (jsonschema:compile-schema
                     (format nil "{\"pattern\":~s}" pattern))
                    (format nil "\"~a\"" string))))
    (is (check "^a$" "a"))
    (is (not (check "^a$" "a\\n")))
    (is (check "^\\d$" "7"))
    (is (not (check "^\\d$" "٧")))
    (is (check "^\\w+$" "a_1"))
    (is (not (check "^\\w+$" "é")))
    (is (check "^\\W$" "é"))
    (is (check "^[\\d-]+$" "1-2"))
    (is (check "^\\p{Letter}+$" "aé"))
    (is (not (check "^\\p{Letter}+$" "a1")))
    (is (check "^\\p{Lu}$" "A"))
    (is (check "^.$" "x"))
    (is (not (check "^.$" "\\r")))
    (is (check "a" "xax"))
    (is (check "^true|false$" "xfalse"))
    (is (not (check "^true|false$" "xtruex")))))

(deftest test-refused-schema-patterns ()
  ;; refused when the schema is compiled, with the pattern and its place
  (dolist (schema '("{\"properties\":{\"a\":{\"pattern\":\"(?=a)b\"}}}"
                    "{\"properties\":{\"a\":{\"patternProperties\":{\"(a)\\\\1\":true}}}}"
                    "{\"properties\":{\"a\":{\"pattern\":\"^\\\\p{Script=Greek}+$\"}}}"))
    (handler-case (progn (jsonschema:compile-schema schema)
                         (is nil "~a compiled" schema))
      (jsonschema:schema-error (condition)
        (is (search "#/properties/a"
                    (jsonschema:schema-error-location condition)))
        (is (or (search "(?=a)b" (jsonschema:schema-error-message condition))
                (search "(a)" (jsonschema:schema-error-message condition))
                (search "Script=Greek"
                        (jsonschema:schema-error-message condition))))))))
