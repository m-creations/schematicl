<!--
SPDX-FileCopyrightText: © 2023 m-creations GmbH
SPDX-License-Identifier: AGPL-3.0-or-later
-->

# schematicl

JSON Schema validation for Common Lisp. A schema is compiled to native
code once; the compiled validator then checks instances parsed by
jaysimd without building an
intermediate tree.

Status: passes the required tests of the JSON Schema Test Suite for
Draft 4, Draft 6, Draft 7, 2019-09 and 2020-12. No release yet.

## Requirements

- SBCL on x86-64 with AVX2
- jaysimd, tyrannosaurus-regex
- cl-ppcre, for the tests only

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

What to know:

- A validator may be shared by threads, and schemas may be compiled
  concurrently.
- `format` is an annotation and never fails a validation.
- Numbers are compared by the exact value of their literals: `1.0` is
  an integer and equals `1`, and `multipleOf` is exact for decimals.
- An object with a repeated member name is checked at every occurrence.
- Every pattern is matched in time linear in the string. A pattern
  that cannot be matched so (a backreference, lookaround, a lazy
  quantifier) makes `compile-schema` signal `schema-error`. To have
  such patterns matched by an engine of your choice, bind
  `schematicl-tape:*second-pattern-engine*`.
- `compile-schema` signals `schema-error` for a schema it cannot
  compile. `validate` signals `recursion-limit-exceeded` when a schema
  refers to itself without descending into the instance.
- A very large schema is compiled in parts on first use: the first
  validation that reaches a part pays for its compilation. The next
  section says how to avoid that.

## Large schemas

Compiling a schema of several megabytes takes tens of seconds. Give
`compile-schema` a file to keep the compiled code in:

    (schematicl-jsonschema:compile-schema
     #p"fhir.schema.json" :cache #p"/var/cache/my-app/fhir-r4.fasl")

The first call compiles everything and writes the file; later calls,
in later processes too, load it in well under a second. The file is
replaced when the schema, the library, SBCL or a setting changed; a
text file beside it (type `stamp`) lists what it was written for, and
`:stamp-lines` adds lines of your own. The cache is loaded as code:
put it where only your application writes. The library chooses no
directory.

A server that must answer before the first compilation has finished
passes `:missing-units :interpret`. `validate` then never compiles: a
validation that reaches a part which is not compiled yet is answered
by an interpreter, with the same verdict and a few hundred times more
slowly. `:report-missing` names a function that is called with the
validator and the number of the missing part; `compile-units` compiles
parts, or all of them, on a thread you choose, and `missing-units`
tells what is left. When the last part is compiled, the cache is
written.

## Tests

    script/fetch-test-suite.sh
    sbcl --eval '(asdf:test-system "schematicl-jsonschema")'

The first command fetches the official JSON Schema Test Suite at a pinned
commit into `vendor/`. The tests need hu.dwim.stefil.

## Further systems

Four systems for HL7 FHIR build on the lower system `schematicl-tape`:

| System | Content | Tests |
|---|---|---|
| `schematicl-ucum` | Unified Code for Units of Measure: parser, conversion, unit algebra | `script/fetch-ucum-tests.sh` |
| `schematicl-fhirpath` | FHIRPath with the model of FHIR release 4 | `script/fetch-fhirpath-tests.sh`, `script/fetch-fhirpathjs-cases.sh`, `script/fetch-fhir-packages.sh` |
| `schematicl-fhirprofile` | Validation of resources against FHIR release 4 and profiles, interpreted and compiled | `test/profiles/`, `script/fetch-fhir-packages.sh`, `script/fetch-fhirpath-tests.sh` |
| `schematicl-cql` | A subset of the Clinical Quality Language | `script/fetch-cql-tests.sh` |

Each has a test system of its name: `(asdf:test-system "schematicl-ucum")`.

## Benchmark

    script/benchmark.sh

prints, per workload, the time of one validation in nanoseconds (the
minimum of five runs), the spread of the runs and the bytes allocated,
and at the end the time `compile-schema` takes for some schemas.
`script/fetch-fhir.sh` fetches the JSON Schema of HL7 FHIR release 4
with three example resources into `vendor/`; the benchmark includes
them when they are there.

## Contributions

See [CONTRIBUTING.org](./CONTRIBUTING.org).

## Licence

The software in this project is published under the [GNU Affero General Public License, version 3 or later](./LICENSES/AGPL-3.0-or-later.txt). m-creations GmbH also offers the library under commercial licences.

We use the [REUSE specification](https://reuse.software/) to specify the licence of each file. Third-party material keeps its own copyright and licence: [NOTICE](./NOTICE) lists it, `REUSE.toml` annotates its files, and the licence texts are in `LICENSES/`.
