# schematicl

JSON Schema validation for Common Lisp. A schema is compiled to native
code once; the compiled validator then checks instances parsed by
jaysimd without building an
intermediate tree.

Status: work in progress, no release yet.

## Requirements

- SBCL on x86-64 with AVX2
- jaysimd, tyrannosaurus-regex, cl-ppcre

## Use

    (let ((validator (schematicl-jsonschema:compile-schema
                      "{\"type\": \"object\", \"required\": [\"id\"]}")))
      (schematicl-jsonschema:validate
       validator (jaysimd:parse-document "{\"id\": 7}")))

`compile-schema` accepts JSON text, a pathname or a jaysimd document.
The dialects are Draft 4, Draft 6, Draft 7, 2019-09 and 2020-12; a
schema names its dialect with `$schema`, and `:default-dialect`
(`:draft2020-12` unless given) applies otherwise. References to other
documents are resolved through `*schema-resolver*` or the `:resolver`
argument; the library opens no network connection. `validate` returns
true or false.

## Tests

    script/fetch-test-suite.sh
    sbcl --eval '(asdf:test-system "schematicl-jsonschema")'

The first command fetches the official JSON Schema Test Suite at a pinned
commit into `vendor/`. The tests need hu.dwim.stefil.

## Benchmark

    script/benchmark.sh

prints, per workload, the time of one validation in nanoseconds (the
minimum of five runs), the spread of the runs and the bytes allocated.

## Licence

GNU Affero General Public License, version 3 or later.

