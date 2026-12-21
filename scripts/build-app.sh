#!/usr/bin/env bash
set -euo pipefail

ROOT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
mkdir -p "$ROOT_DIR/build"
cd "$ROOT_DIR"

sbcl --non-interactive \
     --eval '(require :asdf)' \
     --eval "(push #P\"$ROOT_DIR/\" asdf:*central-registry*)" \
     --eval '(asdf:load-system "basic-editor-morph/gtk4-app")' \
     --eval '(asdf:make "basic-editor-morph/gtk4-app")'
