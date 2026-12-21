#!/usr/bin/env bash
set -euo pipefail

ROOT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"

sbcl --non-interactive \
     --eval '(require :asdf)' \
     --eval "(push #P\"$ROOT_DIR/\" asdf:*central-registry*)" \
     --eval '(asdf:load-system "basic-editor-morph/tests")' \
     --eval '(unless (uiop:symbol-call :basic-editor-morph-test :run-suite) (uiop:quit 1))'
