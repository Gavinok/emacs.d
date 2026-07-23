#!/usr/bin/env bash
# Run buzz.el tests in a clean Emacs instance.
# Does not affect running Emacs configuration.
set -euo pipefail

EMACS="${EMACS:-emacs}"
SCRIPT_DIR="$(cd "$(dirname "$0")" && pwd)"

exec "$EMACS" -Q --batch \
  --eval "(setq load-path (cons \"$SCRIPT_DIR\" load-path))" \
  -l ert \
  -l "$SCRIPT_DIR/buzz.el" \
  -l "$SCRIPT_DIR/buzz-test.el" \
  -f ert-run-tests-batch-and-exit
