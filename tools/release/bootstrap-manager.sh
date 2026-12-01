#!/usr/bin/env bash
# Prepare the checkout manager from either an explicit native pair or current source.
set -euo pipefail
root=$(cd -- "$(dirname -- "$0")/../.." && pwd)
cd "$root"
test "$#" -eq 1 || { echo 'Usage: bootstrap-manager.sh FRESH_BUILD_DIRECTORY' >&2; exit 2; }
build=$1
test ! -e "$build" || { printf 'Use a fresh manager bootstrap directory: %s\n' "$build" >&2; exit 2; }
if [ -z "${MLF_COMPILER:-}" ] && [ -z "${MLF_PACKAGE_MANAGER:-}" ]; then
  python3 -B tools/shared/build_native_seed.py "$build"
  cat "$build/manager.path"
  exit 0
fi
compiler=${MLF_COMPILER:?verified native seed compiler required}
manager=${MLF_PACKAGE_MANAGER:?verified native seed manager required}
clang=${CC:-${MLF_CLANG:-clang}}
identity='MLF/shared-haskell-v1 native-MLF'
compiler_identity=$("$compiler" --implementation-identity) || compiler_identity=
manager_identity=$("$manager" --implementation-identity) || manager_identity=
if [ "$compiler_identity" != "$identity" ] || [ "$manager_identity" != "$identity" ]; then
  echo 'Explicit inputs require a native-MLF manager as well as compiler.' >&2
  exit 2
fi
mkdir -p "$build"
build=$(cd -- "$build" && pwd)
"$manager" --manifest "$root/mlf-package.json" --compiler "$compiler" \
  --clang "$clang" --runtime "$root/runtime/mlf_runtime.c" --timeout 21600 \
  --locked --build-dir "$build" build --target mlfpkg
jq -e '.complete == true and .implementation == "MLF"' "$build/build-report.json" >/dev/null
manager_identity=$("$build/bin/mlfpkg" --implementation-identity) || manager_identity=
if [ "$manager_identity" != "$identity" ]; then
  echo 'Produced manager does not identify as native-MLF.' >&2
  exit 2
fi
tools/release/ensure-build-runner.sh "$build/bin" "$clang"
sha256() { shasum -a 256 "$1" | awk '{print $1}'; }
jq -n --arg compiler "$compiler" --arg compiler_hash "$(sha256 "$compiler")" \
  --arg manager_hash "$(sha256 "$manager")" --arg output_hash "$(sha256 "$build/bin/mlfpkg")" \
  --arg runner_hash "$(sha256 "$build/bin/mlf-build-runner")" --arg report "$(sha256 "$build/build-report.json")" \
  '{complete:true,route:"shared-aware-native",compiler:$compiler,compiler_sha256:$compiler_hash,
    seed_manager_sha256:$manager_hash,manager_sha256:$output_hash,build_runner_sha256:$runner_hash,
    build_runner_protocol:1,build_report_sha256:$report}' > "$build/bootstrap.json"
printf '%s\n' "$compiler" > "$build/compiler.path"
printf '%s\n' "$build/bin/mlfpkg" > "$build/manager.path"
cat "$build/manager.path"
