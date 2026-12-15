#!/bin/bash
# SPDX-FileCopyrightText: © 2024 m-creations GmbH
# SPDX-License-Identifier: AGPL-3.0-or-later
# Fetch the CQL engine test suite at the pinned commit into vendor/.
set -euo pipefail
commit=727219f492c0c84bf7a9c3589b1214e3b4e60667
dir="$(cd "$(dirname "$0")/.." && pwd)/vendor/cql-tests"
if [ ! -d "$dir/.git" ]; then
    git init -q "$dir"
    git -C "$dir" remote add origin https://github.com/cqframework/cql-tests.git
fi
git -C "$dir" fetch -q --depth 1 origin "$commit"
git -C "$dir" checkout -q FETCH_HEAD
