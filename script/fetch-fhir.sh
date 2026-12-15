#!/bin/bash
# SPDX-FileCopyrightText: © 2023 m-creations GmbH
# SPDX-License-Identifier: AGPL-3.0-or-later
# Fetch the JSON Schema of FHIR release 4 and three of its official
# example resources into vendor/, for the benchmark.
set -euo pipefail
dir="$(cd "$(dirname "$0")/.." && pwd)/vendor/fhir-r4"
base=https://hl7.org/fhir/R4
mkdir -p "$dir"
curl -fsSL -o "$dir/fhir.schema.json.zip" "$base/fhir.schema.json.zip"
unzip -o -q "$dir/fhir.schema.json.zip" -d "$dir"
for example in patient-example observation-example bundle-example; do
    curl -fsSL -o "$dir/$example.json" "$base/$example.json"
done
