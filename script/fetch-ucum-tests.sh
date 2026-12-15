#!/bin/bash
# SPDX-FileCopyrightText: © 2023 m-creations GmbH
# SPDX-License-Identifier: AGPL-3.0-or-later
# Fetch the UCUM functional test suite at the pinned commit into vendor/.
set -euo pipefail
commit=70106f43ea1ee9ca04d1f109604f0742021a38eb
dir="$(cd "$(dirname "$0")/.." && pwd)/vendor/ucum"
mkdir -p "$dir"
curl -fsSL -o "$dir/UcumFunctionalTests.xml" \
    "https://raw.githubusercontent.com/FHIR/Ucum-java/$commit/src/test/resources/UcumFunctionalTests.xml"
