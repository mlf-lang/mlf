#!/usr/bin/env bash
# Time the cold primitive transition and checked root build, without tests.
set -euo pipefail
test "$(uname -s):$(uname -m)" = Darwin:arm64
scripts=$(cd -- "$(dirname -- "$0")" && pwd)
build=${1:-.mlf-build/bootstrap-stage1}
mode=${2:-whole}
case "$#:$mode" in 0:whole|1:whole|2:--through-manager|2:--from-manager) ;;
  *) echo 'Usage: timed-bootstrap.sh [BUILD [--through-manager|--from-manager]]' >&2; exit 2 ;;
esac
if [ "$mode" != whole ]; then
  test -f shared-sources.json || { echo 'A shared-source checkout is required for a manager checkpoint.' >&2; exit 2; }
  if [ -n "${MLF_COMPILER:-}${MLF_PACKAGE_MANAGER:-}${MLF_GHC_BUILD_DIR:-}${MLF_BUILD_RUNNER:-}" ]; then
    echo 'A manager checkpoint requires the current cold source producer.' >&2; exit 2
  fi
fi
if [ "$mode" = --from-manager ]; then
  test "${MLF_TEST_SUITE:-}" = bootstrap-macos-native && test -n "${MLF_TEST_EVENTS:-}" || {
    echo 'Resume through the bootstrap-macos-native test dispatcher.' >&2; exit 2; }
  test -d "$build" && test ! -L "$build"
else
  test ! -e "$build" && test ! -L "$build" || { printf 'Use a fresh bootstrap directory: %s\n' "$build" >&2; exit 1; }
  mkdir -p "$build"
fi
build=$(cd "$build" && pwd -P)
if [ "$mode" = --through-manager ]; then
  export MLF_TEST_SUITE=bootstrap-macos-native MLF_TEST_EVENTS="$build/bridge.events.jsonl"
fi
release_begin() { :; }
release_pass() { :; }
if [ "${MLF_TEST_SUITE:-}" = bootstrap-macos-native ]; then
  . "$scripts/test-events.sh" bootstrap-macos-native
fi
if [ "$mode" != --from-manager ]; then release_begin bootstrap/macos/seed-toolchain; fi
# Current tools release inference graphs per SCC; older seed managers use the
# default separate-module path. Immutable older tags can request source linking.
# Explicit caller collection policies remain authoritative.
if [ -z "${GC_FREE_SPACE_DIVISOR:-}" ]; then
  if jq -e '(.executables.emlf.link // "separate") == "separate"' mlf-package.json >/dev/null; then
    GC_FREE_SPACE_DIVISOR=1
  else
    GC_FREE_SPACE_DIVISOR=4
  fi
fi
export GC_FREE_SPACE_DIVISOR
export MLF_BOOTSTRAP_MAX_RSS_BYTES=${MLF_BOOTSTRAP_MAX_RSS_BYTES:-5500000000}
[[ "$MLF_BOOTSTRAP_MAX_RSS_BYTES" =~ ^[0-9]+$ ]] || { echo 'Invalid bootstrap RSS budget.' >&2; exit 2; }
if [ "$mode" != whole ] && [ "$MLF_BOOTSTRAP_MAX_RSS_BYTES" != 5500000000 ]; then
  echo 'Manager handoff requires the release RSS budget of 5500000000 bytes.' >&2; exit 2
fi
if [ "$mode" != whole ] && [ "$GC_FREE_SPACE_DIVISOR" != 1 ]; then
  echo 'Manager handoff requires the release GC_FREE_SPACE_DIVISOR of 1.' >&2; exit 2
fi
if [ "$mode" = --from-manager ]; then
  test ! -s "$MLF_TEST_EVENTS" || { echo 'Expected a fresh dispatcher event sink.' >&2; exit 1; }
  python3 -B "$scripts/verify-bootstrap-bridge.py" "$build" resume
  # Keep the producer's original coordinate system with its unmodified timings.
  mv "$build/timing/context.json" "$build/timing/bridge-context.json"
  mv "$build/timing/host.txt" "$build/timing/bridge-host.txt"
  cat "$build/bridge.events.jsonl" >> "$MLF_TEST_EVENTS"
  export MLF_COMPILER="$build/current-seed/bin/emlf" MLF_PACKAGE_MANAGER="$build/current-seed/bin/mlfpkg"
elif [ -z "${MLF_COMPILER:-}" ] && [ -z "${MLF_PACKAGE_MANAGER:-}" ]; then
  "$scripts/bootstrap-manager.sh" "$build/current-seed"
  export MLF_COMPILER="$build/current-seed/bin/emlf"
  export MLF_PACKAGE_MANAGER="$build/current-seed/bin/mlfpkg"
fi
export MLF_TIMING_DIR="$build/timing"
export MLF_TIMING_DRIVER="$scripts/time-command.sh"
export MLF_TIMING_COMPILER=${MLF_COMPILER:?verified native seed compiler required}
export MLF_TIMING_CLANG
MLF_TIMING_CLANG=$(command -v clang)
test -x "${MLF_PACKAGE_MANAGER:?verified native seed manager required}"
mkdir -p "$MLF_TIMING_DIR/bin" "$MLF_TIMING_DIR/commands"
touch "$MLF_TIMING_DIR/events.log"
cat > "$MLF_TIMING_DIR/bin/emlf" <<'SH'
#!/bin/sh
exec "$MLF_TIMING_DRIVER" "$MLF_TIMING_DIR" mlf "$MLF_TIMING_COMPILER" "$@"
SH
cat > "$MLF_TIMING_DIR/bin/clang" <<'SH'
#!/bin/sh
exec "$MLF_TIMING_DRIVER" "$MLF_TIMING_DIR" clang "$MLF_TIMING_CLANG" "$@"
SH
chmod 755 "$MLF_TIMING_DIR/bin/"*
if [ "$mode" = --from-manager ]; then
  wrapper_hash=$(shasum -a 256 "$MLF_TIMING_DIR/bin/clang" | awk '{print $1}')
  test "$wrapper_hash" = "$(jq -er '.toolchain.clang.sha256' "$build/manager-bootstrap/build-report.json")" || {
    echo 'Resumed clang timing wrapper differs from its producer.' >&2; exit 1; }
fi
{
  date -u +%Y-%m-%dT%H:%M:%SZ
  uname -a
  sw_vers
  sysctl hw.memsize hw.ncpu hw.physicalcpu hw.logicalcpu machdep.cpu.brand_string
  "$MLF_TIMING_CLANG" --version
  git rev-parse HEAD
  git status --porcelain
} > "$MLF_TIMING_DIR/host.txt"
jq -n --arg commit "$(git rev-parse HEAD)" \
  --arg compiler "$MLF_TIMING_COMPILER" --arg compiler_hash "$(shasum -a 256 "$MLF_TIMING_COMPILER" | awk '{print $1}')" \
  --arg manager "$MLF_PACKAGE_MANAGER" --arg manager_hash "$(shasum -a 256 "$MLF_PACKAGE_MANAGER" | awk '{print $1}')" \
  --arg clang "$MLF_TIMING_CLANG" --arg clang_hash "$(shasum -a 256 "$MLF_TIMING_CLANG" | awk '{print $1}')" \
  --arg divisor "$GC_FREE_SPACE_DIVISOR" --arg initial "${GC_INITIAL_HEAP_SIZE:-}" --arg maximum "${GC_MAXIMUM_HEAP_SIZE:-}" \
  --argjson budget "$MLF_BOOTSTRAP_MAX_RSS_BYTES" \
  '{commit:$commit,compiler:{path:$compiler,sha256:$compiler_hash},seed_manager:{path:$manager,sha256:$manager_hash},clang:{path:$clang,sha256:$clang_hash},gc_environment:{GC_FREE_SPACE_DIVISOR:$divisor,GC_INITIAL_HEAP_SIZE:$initial,GC_MAXIMUM_HEAP_SIZE:$maximum},memory_budget_bytes:$budget,rss_units:"bytes",time_resolution_seconds:0.01}' > "$MLF_TIMING_DIR/context.json"
if [ "$mode" != --from-manager ]; then release_pass; fi
tail -n +1 -f "$MLF_TIMING_DIR/events.log" &
logger=$!
summarized=0
finish() {
  code=$?
  trap - EXIT
  kill "$logger" 2>/dev/null || true
  wait "$logger" 2>/dev/null || true
  if [ "$summarized" -eq 0 ]; then
    "$scripts/summarize-bootstrap.sh" "$build" || { test "$code" -ne 0 || code=1; }
  fi
  exit "$code"
}
trap finish EXIT
if [ "$mode" != --from-manager ]; then release_begin bootstrap/macos/native-bridge; fi
# Select the transition by source architecture, never by a mutable tool hint.
if [ -f shared-sources.json ]; then
  # Measure the native manager rebuild separately from the GHC seed producer.
  if [ "$mode" != --from-manager ]; then
    MLF_COMPILER="$MLF_TIMING_COMPILER" CC="$MLF_TIMING_DIR/bin/clang" \
      "$MLF_TIMING_DRIVER" "$MLF_TIMING_DIR" manager-bootstrap "$scripts/bootstrap-manager.sh" "$build/manager-bootstrap"
    MLF_TIMING_COMPILER=$(realpath "$(cat "$build/manager-bootstrap/compiler.path")")
  fi
  export MLF_PACKAGE_MANAGER="$build/manager-bootstrap/bin/mlfpkg"
  # The rebuilt manager times this executable at launch. Pin its actual bytes.
  root_compiler="$MLF_TIMING_COMPILER"
  test -x "$MLF_TIMING_COMPILER"
  test -x "$MLF_PACKAGE_MANAGER"
  jq --arg path "$MLF_PACKAGE_MANAGER" --arg hash "$(shasum -a 256 "$MLF_PACKAGE_MANAGER" | awk '{print $1}')" \
    --arg compiler "$MLF_TIMING_COMPILER" --arg compiler_hash "$(shasum -a 256 "$MLF_TIMING_COMPILER" | awk '{print $1}')" \
    '.manager = {path:$path,sha256:$hash} | .current_compiler = {path:$compiler,sha256:$compiler_hash}' "$MLF_TIMING_DIR/context.json" > "$MLF_TIMING_DIR/context.tmp"
else
  # The released compiler cannot resolve the current processSupervisor primitive,
  # and its manager cannot decode the extended prelude. Use the same isolated
  # stage-1 bridge and real stage-2 transition as the async-language gate. Measure
  # the whole cold transition here, including its unwrapped stage-2 child calls;
  # the existing seed/Clang wrappers still retain their individual measurements.
  export MLF_ASYNC_BOOTSTRAP_DIR="$build/async-bootstrap"
  MLF_COMPILER="$MLF_TIMING_DIR/bin/emlf" CC="$MLF_TIMING_DIR/bin/clang" \
    "$MLF_TIMING_DRIVER" "$MLF_TIMING_DIR" async-bootstrap "$PWD/scripts/bootstrap-async.sh"
  test "$(cat "$MLF_ASYNC_BOOTSTRAP_DIR/capability.txt")" = 1
  shasum -a 256 -c "$MLF_ASYNC_BOOTSTRAP_DIR/compilers.sha256"
  shasum -a 256 -c "$MLF_ASYNC_BOOTSTRAP_DIR/manager.sha256"
  identity=$(cat "$MLF_ASYNC_BOOTSTRAP_DIR/source-identity.txt")
  [[ "$identity" =~ ^[0-9a-f]{64}$ ]]
  root_compiler="$MLF_TIMING_DIR/bin/emlf"
  export MLF_TIMING_COMPILER="$MLF_ASYNC_BOOTSTRAP_DIR/stage2"
  export MLF_PACKAGE_MANAGER
  MLF_PACKAGE_MANAGER=$(cat "$MLF_ASYNC_BOOTSTRAP_DIR/manager.path")
  test -x "$MLF_TIMING_COMPILER"
  test -x "$MLF_PACKAGE_MANAGER"
  test "$("$(dirname -- "$MLF_PACKAGE_MANAGER")/mlf-build-runner" --protocol-version)" = 1
  jq --arg path "$MLF_PACKAGE_MANAGER" --arg hash "$(shasum -a 256 "$MLF_PACKAGE_MANAGER" | awk '{print $1}')" \
    --arg compiler "$MLF_TIMING_COMPILER" --arg compiler_hash "$(shasum -a 256 "$MLF_TIMING_COMPILER" | awk '{print $1}')" \
    --arg identity "$identity" \
    '.manager = {path:$path,sha256:$hash} | .bootstrap_compiler = {path:$compiler,sha256:$compiler_hash} | .async_source_identity = $identity' \
    "$MLF_TIMING_DIR/context.json" > "$MLF_TIMING_DIR/context.tmp"
fi
mv "$MLF_TIMING_DIR/context.tmp" "$MLF_TIMING_DIR/context.json"
if [ "$mode" != --from-manager ]; then release_pass; fi
if [ "$mode" = --through-manager ]; then
  python3 -B "$scripts/verify-bootstrap-bridge.py" "$build" producer
  # A checkpoint carries raw samples. Only the full root publishes a budget verdict.
  summarized=1
  exit 0
fi
release_begin bootstrap/macos/fresh-candidate
"$MLF_TIMING_DRIVER" "$MLF_TIMING_DIR" package-manager "$PWD/mlfpkg" \
  --compiler "$root_compiler" --clang "$MLF_TIMING_DIR/bin/clang" \
  --runtime "$PWD/runtime/mlf_runtime.c" --timeout 21600 --locked --build-dir "$build" build
release_pass
release_begin bootstrap/macos/native-helper
"$MLF_TIMING_DRIVER" "$MLF_TIMING_DIR" native-helper "$scripts/ensure-build-runner.sh" "$build/bin" "$MLF_TIMING_CLANG"
release_pass
release_begin bootstrap/macos/resource-budget
# The resource gate must succeed before later CI steps receive this candidate.
summarized=1
"$scripts/summarize-bootstrap.sh" "$build"
release_pass
if [ -n "${GITHUB_ENV:-}" ]; then
  printf 'MLF_COMPILER=%s\nMLF_PACKAGE_MANAGER=%s\nGC_FREE_SPACE_DIVISOR=%s\n' "$build/bin/emlf" "$build/bin/mlfpkg" "$GC_FREE_SPACE_DIVISOR" >> "$GITHUB_ENV"
fi
