#!/usr/bin/env bash
# Export the checked per-crate portable LLVM bundle and macOS candidate for qualification.
set -euo pipefail
build=${1:?expected completed bootstrap directory}
if [ "$#" -ne 1 ]; then
  printf 'Usage: %s <completed-bootstrap-dir>\n' "$0" >&2
  exit 2
fi
exec python3 -B "$(dirname -- "$0")/portable-llvm.py" export "$build" .mlf-build/portable-llvm .mlf-build/mac-candidate
