#!/bin/bash
# SPDX-FileCopyrightText: © 2024 m-creations GmbH
# SPDX-License-Identifier: AGPL-3.0-or-later
# Fetch the FHIR packages the model, profile and FHIRPath suites read
# into vendor/fhir/packages/, each checked against its SHA-256.
set -euo pipefail
dir="$(cd "$(dirname "$0")/.." && pwd)/vendor/fhir/packages"
while read -r name version sum; do
    target="$dir/$name#$version"
    [ -e "$target/package.json" ] && continue
    archive=$(mktemp)
    curl -fsSL -o "$archive" "https://packages.fhir.org/$name/$version"
    echo "$sum  $archive" | sha256sum -c --quiet
    mkdir -p "$target"
    tar -xzf "$archive" -C "$target" --strip-components=1 package
    rm -f "$archive"
done <<'PACKAGES'
hl7.fhir.r4.core 4.0.1 ebd7731df7d36b5b7d39d5fb6c9d77b44bb7fe5742f1a2e87f164738c3289d44
hl7.fhir.r5.core 5.0.0 74b27cd1bfce9e80eaceac431edf230b0945a443564fbf5512f82e5fa50a80d4
hl7.fhir.us.core 6.1.0 ec096f29bc4ce8f04117dfc4ef82e7289c67a7e2188892e86288c45389d158d9
PACKAGES
