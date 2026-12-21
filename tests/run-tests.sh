#!/usr/bin/env bash
set -euo pipefail

sbcl --non-interactive \
     --eval '(require :asdf)' \
     --eval '(asdf:load-system "basic-editor-morph/tests")' \
     --eval '(unless (uiop:symbol-call :basic-editor-morph-test :run-suite) (uiop:quit 1))'
