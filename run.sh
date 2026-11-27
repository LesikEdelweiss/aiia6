#!/usr/bin/env bash
# Run laboratory work No. 6 (variant 1: two jugs, 4 L and 3 L).
#   ./run.sh
#   guix shell -m manifest.scm -- ./run.sh
set -euo pipefail
cd -- "$(dirname -- "$0")"

if command -v sbcl >/dev/null 2>&1; then
    sbcl --script jugs.lisp "$@"
elif command -v guix >/dev/null 2>&1; then
    guix shell -m manifest.scm -- sbcl --script jugs.lisp "$@"
else
    printf 'error: sbcl not found; run "guix shell -m manifest.scm -- ./run.sh"\n' >&2
    exit 127
fi

if command -v dot >/dev/null 2>&1 && [ -f jugs.dot ]; then
    dot -Tsvg jugs.dot -o jugs.svg
    printf '\nRendered jugs.svg\n'
fi
