#!/usr/bin/env bash
# Materialize a Linux seed from verified, platform-neutral LLVM, then build
# the checkout with native MLF tools. All compiler policy remains in MLF.
set -euo pipefail
cd -- "$(dirname -- "$0")/../.."
release_begin() { :; }
release_pass() { :; }
if [ "${MLF_TEST_SUITE:-}" = bootstrap-linux-llvm ]; then
  . "$(dirname -- "$0")/test-events.sh" bootstrap-linux-llvm
fi
release_begin bootstrap/linux/portable-seed
test "$(uname -s):$(uname -m)" = Linux:x86_64
seed_input=${1:?directory containing manifest.json, emlf.ll, mlfpkg.ll and SHA256SUMS required}
test -d "$seed_input" && test ! -L "$seed_input"
seed_input=$(cd -- "$seed_input" && pwd)
build=${2:-.mlf-build/linux-bootstrap}
test ! -e "$build" || { printf 'Use a fresh bootstrap directory: %s\n' "$build" >&2; exit 1; }
mkdir -p "$build/seed/objects" "$build/seed/plan"
build=$(cd "$build" && pwd)
# Strictly authenticate the exact portable LLVM bundle (manifest, per-crate libraries,
# program IR, SHA256SUMS, directory inventory, no symlinks, no target directives).
python3 -B tools/release/portable-llvm.py verify --plan-dir "$build/seed/plan" "$seed_input"
(cd "$seed_input" && sha256sum --check --strict SHA256SUMS)
release_pass
release_begin bootstrap/linux/native-seed
ulimit -s unlimited
export GC_FREE_SPACE_DIVISOR=${GC_FREE_SPACE_DIVISOR:-1}
cc=${CC:-clang}
# These flags come from the host's pkg-config metadata; paths with spaces are
# handled by the native package manager once the initial seed exists.
# shellcheck disable=SC2046
"$cc" -O2 -std=c11 \
  $(pkg-config --cflags gmp bdw-gc) -c runtime/mlf_runtime.c -o "$build/seed/runtime.o"
"$cc" -O2 -std=c11 -Wall -Wextra -Werror runtime/mlf_build_runner.c -o "$build/seed/mlf-build-runner"
test "$("$build/seed/mlf-build-runner" --protocol-version)" = 1
seed_jobs=${MLF_SEED_JOBS:-$(nproc 2>/dev/null || echo 1)}
case "$seed_jobs" in ''|*[!0-9]*|0) seed_jobs=1 ;; esac
if [ "$seed_jobs" -gt 4 ]; then seed_jobs=4; fi
compile_pids=()
compile_failed=0
wait_one_compile() {
  if ! wait "$1"; then
    compile_failed=1
  fi
}
run_compile() {
  while [ "${#compile_pids[@]}" -ge "$seed_jobs" ]; do
    wait_one_compile "${compile_pids[0]}"
    compile_pids=("${compile_pids[@]:1}")
  done
  "$@" &
  compile_pids+=("$!")
}
# Compile each deduplicated shared crate library .ll once, plus emlf.ll and mlfpkg.ll.
while IFS=$'\t' read -r lib_id lib_rel; do
  [ -n "$lib_id" ] || continue
  run_compile "$cc" -O2 -Wno-override-module -c "$seed_input/$lib_rel" -o "$build/seed/objects/$lib_id.o"
done < "$build/seed/plan/libraries.tsv"
for tool in emlf mlfpkg; do
  run_compile "$cc" -O2 -Wno-override-module -c "$seed_input/$tool.ll" -o "$build/seed/objects/$tool.o"
done
for pid in ${compile_pids[@]+"${compile_pids[@]}"}; do
  wait_one_compile "$pid"
done
test "$compile_failed" -eq 0
for tool in emlf mlfpkg; do
  tool_objects=("$build/seed/objects/$tool.o")
  while IFS= read -r lib_id; do
    [ -n "$lib_id" ] || continue
    tool_objects+=("$build/seed/objects/$lib_id.o")
  done < "$build/seed/plan/$tool.libs"
  # shellcheck disable=SC2046
  "$cc" -O2 -Wno-override-module "${tool_objects[@]}" "$build/seed/runtime.o" \
    $(pkg-config --libs gmp bdw-gc) -lm -o "$build/seed/$tool"
done
cp "$seed_input/SHA256SUMS" "$build/seed/LLVM-SHA256SUMS"
cp "$seed_input/manifest.json" "$build/seed/LLVM-MANIFEST.json"
"$cc" --version > "$build/seed/clang.txt"
uname -a > "$build/seed/host.txt"
export MLF_COMPILER="$build/seed/emlf"
export MLF_PACKAGE_MANAGER="$build/seed/mlfpkg"
for tool in "$MLF_COMPILER" "$MLF_PACKAGE_MANAGER"; do
  test "$("$tool" --implementation-identity)" = 'MLF/shared-haskell-v1 native-MLF'
done
"$MLF_COMPILER" --type --expr '\x -> x'
release_pass
release_begin bootstrap/linux/native-manager
CC="$cc" tools/release/bootstrap-manager.sh "$build/manager-bootstrap"
export MLF_PACKAGE_MANAGER="$build/manager-bootstrap/bin/mlfpkg"
export MLF_COMPILER
MLF_COMPILER=$(cat "$build/manager-bootstrap/compiler.path")
release_pass
release_begin bootstrap/linux/fresh-candidate
"$MLF_PACKAGE_MANAGER" --compiler "$MLF_COMPILER" --clang "$cc" \
  --runtime "$PWD/runtime/mlf_runtime.c" --timeout 21600 --locked \
  --build-dir "${3:-$build/candidate}" build
candidate=$(cd "${3:-$build/candidate}" && pwd)
release_pass
if [ -n "${GITHUB_ENV:-}" ]; then
  printf 'MLF_COMPILER=%s\nMLF_PACKAGE_MANAGER=%s\nGC_FREE_SPACE_DIVISOR=%s\n' \
    "$candidate/bin/emlf" "$candidate/bin/mlfpkg" "$GC_FREE_SPACE_DIVISOR" >> "$GITHUB_ENV"
fi
printf 'Native Linux candidate: %s/bin\n' "$candidate"
