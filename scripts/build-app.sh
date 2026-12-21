#!/usr/bin/env bash
set -euo pipefail

mkdir -p build
sbcl --non-interactive \
     --eval '(require :asdf)' \
     --eval '(asdf:load-system "basic-editor-morph/app")' \
     --eval '(asdf:make "basic-editor-morph/app")'
