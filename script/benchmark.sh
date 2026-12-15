#!/bin/bash
# SPDX-FileCopyrightText: © 2023 m-creations GmbH
# SPDX-License-Identifier: AGPL-3.0-or-later
# Run the benchmark and print one line per workload. LISP names the
# command that starts SBCL without a prompt.
set -euo pipefail
cd "$(dirname "$0")/.."
${LISP:-sbcl --non-interactive} \
  --eval '(require "asdf")' \
  --eval '(push (uiop:getcwd) asdf:*central-registry*)' \
  --eval '(asdf:load-system "schematicl-jsonschema/benchmark")' \
  --eval '(uiop:quit (if (schematicl-jsonschema/benchmark:run) 0 1))'
