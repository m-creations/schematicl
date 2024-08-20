#!/bin/bash
# Fetch the test cases of fhirpath.js at the pinned commit into
# vendor/fhirpathjs/ and convert them from YAML to JSON (needs PyYAML).
set -euo pipefail
commit=e1e4586a1f6d389be73ca68e85e83464c9024406
dir="$(cd "$(dirname "$0")/.." && pwd)/vendor/fhirpathjs"
clone=$(mktemp -d)
trap 'rm -rf "$clone"' EXIT
git init -q "$clone"
git -C "$clone" remote add origin https://github.com/HL7/fhirpath.js.git
git -C "$clone" fetch -q --depth 1 origin "$commit"
git -C "$clone" checkout -q FETCH_HEAD
mkdir -p "$dir/resources"
cp "$clone/LICENSE.md" "$dir/"
for name in observation-example-2 observation-example patient-bundle \
            patient-example-2 patient-example quantity-example \
            questionnaire-example questionnaire-part-example \
            structure-definition-example; do
    cp "$clone/test/resources/r4/$name.json" "$dir/resources/"
done
python3 - "$clone/test/cases" "$dir" <<'PYTHON'
import glob, json, os, sys, yaml
source, target = sys.argv[1:]
for path in glob.glob(os.path.join(source, '*.yaml')):
    cases = yaml.safe_load(open(path))
    name = os.path.basename(path)[:-5] + '.json'
    with open(os.path.join(target, name), 'w') as out:
        out.write(json.dumps({'subject': cases.get('subject'),
                              'tests': cases['tests']}, indent=1))
PYTHON
