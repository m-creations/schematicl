#!/bin/bash
# SPDX-FileCopyrightText: © 2024 m-creations GmbH
# SPDX-License-Identifier: AGPL-3.0-or-later
# Fetch the FHIRPath test suites of FHIR release 4 and release 5 and
# their input resources at a release tag of fhir-test-cases into
# vendor/fhirpath/ and vendor/fhirpath/r5/, check every file against
# its SHA-256 (a tag can be moved, a hash cannot), then convert the
# suites to JSON.
set -euo pipefail
root="$(cd "$(dirname "$0")/.." && pwd)"
dir="$root/vendor/fhirpath"
tag=1.8.5
cases=https://raw.githubusercontent.com/FHIR/fhir-test-cases/$tag
mkdir -p "$dir/input"
while read -r sum target source; do
    curl -fsSL -o "$dir/$target" "$cases/$source"
    echo "$sum  $dir/$target" | sha256sum --check --quiet
done <<SOURCES
ca5e4d9f8520d588cf43d23456970b57caa6e64f581243cd3b8adec6ddec089e tests-fhir-r4.xml r4/fhirpath/tests-fhir-r4.xml
0bc59eff908363c1183932e15738e288e1fb7dabb643dcdea6cf62e1d9478864 input/appointment-examplereq.json r4/appointment-examplereq.json
8339f2e3de62f81a14c3b8036df7ddc7378c4e6d1e11c81f049db134c6648e83 input/bundle-document-ips.json r4/bundle-document-ips.json
fb6cdaca18a18e2c2b26e93cbe16709c0ff5ca9a15b7725531fa576d5034f899 input/explanationofbenefit-example.json r4/explanationofbenefit-example.json
cec75206b31d2090285908050ab8c8bd11237008bcc36d8a6e6326b9ced4b884 input/patient-container-example.json r4/patient-container-example.json
25d3b1fa540fc4586bee49d5b56106a967d6339461a802fb5e0fa5bb8469b827 input/patient-name-extensions.json r4/patient-name-extensions.json
7cc6b3817264c22e722b6bc10e494d3441341032f8294db7ccec796ca7a0cf81 input/patient-example.json r4/examples/patient-example.json
5c8adb2de88ad6e54bc1e923821b3f57aceae98465fc33f7954ca43f3431badc input/questionnaire-example.json r4/examples/questionnaire-example.json
ff0a6db2c9a29721abf40ff73ff68d5cd7abb555b7efb67acccfea6067f75d75 input/codesystem-example.json r5/examples/codesystem-example.json
977d3821dceab0d0f16589043a8de5645109e714744f7085112985243fada067 input/observation-example.json r5/examples/observation-example.json
91a48a8e338101d4cf7f103219bcf2ed8b147c81ce74d25a2e7e9a385ed12049 input/parameters-example-types.json r5/examples/parameters-example-types.json
c74040f2af5cdee6ff383f32047a2bafb9a74e4053ddb94b537f68278854dc34 input/patient-example-period.json r5/examples/patient-example-period.json
96a49c53bd8a4399b766fcca68343f360a33e5e5d12b97ee7ae3b8ab95afd36a input/valueset-example-expansion.json r5/examples/valueset-example-expansion.json
SOURCES
mkdir -p "$dir/r5/input"
while read -r sum target source; do
    curl -fsSL -o "$dir/r5/$target" "$cases/$source"
    echo "$sum  $dir/r5/$target" | sha256sum --check --quiet
done <<SOURCES
c554e715b12246909cc8d713876255b5c2a726f3a40f274ab5d1b7cebe2fb3d0 tests-fhir-r5.xml r5/fhirpath/tests-fhir-r5.xml
7134d442ded22067c13684a3d628fb94aea8eb3c3e768d23c6e7b48a77ad5aff input/appointment-examplereq.json r5/appointment-examplereq.json
b16a06f623d077a95771c24824a35237520fb37aaced434ac6f1eaaa5f1e2c5f input/bundle-document-ips.json r5/bundle-document-ips.json
32d6c908765127486047326c4abc978ae198d7da780e3483e2b05eaca3c87ca5 input/diagnosticreport-eric.json r5/diagnosticreport-eric.json
fb6cdaca18a18e2c2b26e93cbe16709c0ff5ca9a15b7725531fa576d5034f899 input/explanationofbenefit-example.json r5/explanationofbenefit-example.json
cec75206b31d2090285908050ab8c8bd11237008bcc36d8a6e6326b9ced4b884 input/patient-container-example.json r5/patient-container-example.json
25d3b1fa540fc4586bee49d5b56106a967d6339461a802fb5e0fa5bb8469b827 input/patient-name-extensions.json r5/patient-name-extensions.json
ff0a6db2c9a29721abf40ff73ff68d5cd7abb555b7efb67acccfea6067f75d75 input/codesystem-example.json r5/examples/codesystem-example.json
977d3821dceab0d0f16589043a8de5645109e714744f7085112985243fada067 input/observation-example.json r5/examples/observation-example.json
91a48a8e338101d4cf7f103219bcf2ed8b147c81ce74d25a2e7e9a385ed12049 input/parameters-example-types.json r5/examples/parameters-example-types.json
b88c8b1fb6397953528aad5057e10e08f1a3fbcc7300b8e21975d5c4670a954d input/patient-example-name.json r5/examples/patient-example-name.json
c74040f2af5cdee6ff383f32047a2bafb9a74e4053ddb94b537f68278854dc34 input/patient-example-period.json r5/examples/patient-example-period.json
7cc6b3817264c22e722b6bc10e494d3441341032f8294db7ccec796ca7a0cf81 input/patient-example.json r5/examples/patient-example.json
5c8adb2de88ad6e54bc1e923821b3f57aceae98465fc33f7954ca43f3431badc input/questionnaire-example.json r5/examples/questionnaire-example.json
96a49c53bd8a4399b766fcca68343f360a33e5e5d12b97ee7ae3b8ab95afd36a input/valueset-example-expansion.json r5/examples/valueset-example-expansion.json
SOURCES
python3 "$root/script/convert-fhirpath-suite.py"
