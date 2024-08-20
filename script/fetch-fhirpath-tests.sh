#!/bin/bash
# Fetch the FHIRPath test suite of FHIR release 4 and its input
# resources at pinned commits into vendor/fhirpath/, then convert the
# suite to JSON. Two inputs exist as JSON only in fhirpath.js.
set -euo pipefail
root="$(cd "$(dirname "$0")/.." && pwd)"
dir="$root/vendor/fhirpath"
cases=https://raw.githubusercontent.com/FHIR/fhir-test-cases/989ff8612e7c49615187a77ccf8a7bf4c821f051
js=https://raw.githubusercontent.com/HL7/fhirpath.js
mkdir -p "$dir/input"
curl -fsSL -o "$dir/tests-fhir-r4.xml" "$cases/r4/fhirpath/tests-fhir-r4.xml"
while read -r name source; do
    curl -fsSL -o "$dir/input/$name" "$source"
done <<SOURCES
appointment-examplereq.json $cases/r4/appointment-examplereq.json
explanationofbenefit-example.json $cases/r4/explanationofbenefit-example.json
patient-container-example.json $cases/r4/patient-container-example.json
patient-name-extensions.json $cases/r4/patient-name-extensions.json
patient-example.json $cases/r4/examples/patient-example.json
questionnaire-example.json $cases/r4/examples/questionnaire-example.json
codesystem-example.json $cases/r5/examples/codesystem-example.json
observation-example.json $js/e1e4586a1f6d389be73ca68e85e83464c9024406/test/resources/r4/observation-example.json
valueset-example-expansion.json $js/9fb03e5e235206825adaabf04f6231379b1566e0/test/resources/valueset-example-expansion.json
SOURCES
python3 "$root/script/convert-fhirpath-suite.py"
