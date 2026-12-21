#!/usr/bin/env bash
# Build prerequisites, never execution verdicts. Every group still runs itself.
set -euo pipefail
cd -- "$(dirname -- "$0")/../.."
backend=llvm
seen_backend=0
while [ "$#" -gt 0 ]; do
  case "$1" in
    --backend=*)
      if [ "$seen_backend" -eq 1 ]; then printf '%s\n' 'Duplicate --backend option.' >&2; exit 2; fi
      backend=${1#--backend=}
      case "$backend" in
        llvm|mlf-ncg) ;;
        *) printf 'Unsupported backend: %s\n' "$backend" >&2; exit 2 ;;
      esac
      seen_backend=1
      shift
      ;;
    *)
      printf 'Usage: %s [--backend=llvm|mlf-ncg]\n' "$0" >&2
      exit 2
      ;;
  esac
done
backend_args=()
if [ "$backend" = mlf-ncg ]; then
  backend_args=(--backend=mlf-ncg)
fi
. tools/release/native-environment.sh
export MLF_COMPILER="$PWD/.mlf-build/bin/emlf"
export MLF_PACKAGE_MANAGER="$PWD/.mlf-build/bin/mlfpkg"
export MLF_BUILD_RUNNER="$PWD/.mlf-build/bin/mlf-build-runner"
test -x "$MLF_COMPILER" && test -x "$MLF_PACKAGE_MANAGER"
test "$("$MLF_BUILD_RUNNER" --protocol-version)" = 1
. tools/release/qualification-jobs.sh
./mlfpkg --locked plan > .mlf-build/qualification-source-plan.json
# The root build used its input compiler. Build the campaign once more with the
# final native compiler/manager, and retain its genuine report separately.
./mlfpkg --locked --compiler "$MLF_COMPILER" \
  --runtime "$PWD/runtime/mlf_runtime.c" --timeout 21600 --jobs "$MLF_TEST_BUILD_JOBS" \
  --cache-dir "$PWD/.mlf-build/cache" \
  --build-dir "$PWD/.mlf-build/prerequisites/compiler-tests" ${backend_args[@]+"${backend_args[@]}"} build --target compiler-tests
cp .mlf-build/prerequisites/compiler-tests/bin/compiler-tests .mlf-build/bin/compiler-tests
# This builds the shared libraries and the port executable. All consumers
# re-enter the ordinary content-addressed builder, including dependency proofs.
# Keep unique parity work out of the longer port dependency chain.
./mlfpkg --manifest tests/mlf-package.json --compiler "$MLF_COMPILER" \
  --runtime "$PWD/runtime/mlf_runtime.c" --timeout 21600 --jobs "$MLF_TEST_BUILD_JOBS" \
  --cache-dir "$PWD/.mlf-build/cache" \
  --build-dir "$PWD/.mlf-build/prerequisites/tests" ${backend_args[@]+"${backend_args[@]}"} build --target port
