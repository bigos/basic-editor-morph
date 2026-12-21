#!/usr/bin/env bash
set -euo pipefail

ROOT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"

exec sbcl --noinform --non-interactive \
     --eval '(require :asdf)' \
     --eval "(push #P\"$ROOT_DIR/\" asdf:*central-registry*)" \
     --eval '(asdf:load-system "basic-editor-morph/gtk4")' \
     --eval '(uiop:symbol-call :basic-editor-morph :main)' \
     --end-toplevel-options "$@"
