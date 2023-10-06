# schematicl

JSON Schema validation for Common Lisp. A schema is compiled to native
code once; the compiled validator then checks instances parsed by
jaysimd without building an
intermediate tree.

Status: work in progress, no release yet.

## Requirements

- SBCL on x86-64 with AVX2
- jaysimd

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

