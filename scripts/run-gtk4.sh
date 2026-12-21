#!/usr/bin/env bash
set -euo pipefail

ROOT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
BIN="$ROOT_DIR/build/basic-editor-morph"

if [[ "${1-}" == "--dev" ]]; then
    shift
    exec sbcl --noinform --non-interactive \
         --eval '(require :asdf)' \
         --eval "(push #P\"$ROOT_DIR/\" asdf:*central-registry*)" \
         --eval '(asdf:load-system "basic-editor-morph/gtk4-app")' \
         --eval '(uiop:symbol-call :basic-editor-morph :main)' \
         --end-toplevel-options "$@"
fi

if [[ ! -x "$BIN" ]]; then
    echo "Missing executable: $BIN (run the build script first, or pass --dev)" >&2
    exit 1
fi

exec "$BIN" "$@"
