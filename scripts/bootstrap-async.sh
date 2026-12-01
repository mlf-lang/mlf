#!/bin/sh
# Prepare the current checkout's native async tools from GHC or an explicit pair.
set -eu
root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
cd "$root"
case "$(uname -s)" in Linux) ulimit -s unlimited ;; esac
exec python3 -B "$root/tools/shared/prepare_current_async.py" \
  --output "${MLF_SHARED_BOOTSTRAP_DIR:-${MLF_ASYNC_BOOTSTRAP_DIR:-"$root/.mlf-build/async-bootstrap"}}" "$@"
