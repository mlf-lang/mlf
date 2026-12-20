#!/usr/bin/env bash
# Execute the same checked Async.Process target through the candidate's real
# interpreter and the current LLVM runtime. A seed/stage-1 stub is not a pass.
set -euo pipefail
backend_set=false
backend=${MLF_BACKEND:-llvm}
while [ "$#" -gt 0 ]; do
  case "$1" in
    --backend=*)
      if $backend_set; then printf '%s\n' 'Duplicate --backend.' >&2; exit 2; fi
      backend=${1#--backend=}
      backend_set=true
      shift
      ;;
    --backend)
      if $backend_set || [ "$#" -lt 2 ]; then printf '%s\n' 'Invalid --backend option.' >&2; exit 2; fi
      backend=$2
      backend_set=true
      shift 2
      ;;
    *) break ;;
  esac
done
case "$backend" in
  llvm|mlf-ncg) ;;
  *) printf 'Unsupported backend: %s\n' "$backend" >&2; exit 2 ;;
esac
if $backend_set || [ -n "${MLF_BACKEND+x}" ]; then
  export MLF_BACKEND="$backend"
fi
test "$#" -eq 2 || { printf '%s\n' 'Usage: test-async-process.sh [--backend=llvm|mlf-ncg] COMPILER OUTPUT-DIRECTORY' >&2; exit 2; }
root=$(cd -- "$(dirname -- "$0")/../.." && pwd)
. "$root/tools/testing/native-events.sh"
. "$root/tools/testing/compiler-diagnostics.sh"
compiler=$(cd -- "$(dirname -- "$1")" && pwd)/$(basename -- "$1")
test -x "$compiler" || { printf '%s\n' 'Candidate compiler is not executable.' >&2; exit 2; }
mkdir -p -- "$2"
output=$(cd -- "$2" && pwd)
printf '{"complete":false}\n' > "$output/result.json"
work=$(mktemp -d "$output/run.XXXXXXXX")
fixtures="$root/tests/async-process"
clang=$(command -v clang)
command -v jq >/dev/null
command -v pkg-config >/dev/null
cd -- "$root"
case $(uname -s) in Linux) ulimit -s unlimited ;; Darwin) ;; *) printf '%s\n' 'This shell language-parity runner supports Linux and macOS.' >&2; exit 2 ;; esac
timeout_seconds=${MLF_ASYNC_COMMAND_TIMEOUT:-600}
case $timeout_seconds in ''|*[!0-9]*|0) printf '%s\n' 'MLF_ASYNC_COMMAND_TIMEOUT must be a positive number of seconds.' >&2; exit 2 ;; esac
source_compile_seconds=${MLF_ASYNC_SOURCE_COMPILE_TIMEOUT:-$timeout_seconds}
case $source_compile_seconds in ''|*[!0-9]*|0) printf '%s\n' 'MLF_ASYNC_SOURCE_COMPILE_TIMEOUT must be a positive number of seconds.' >&2; exit 2 ;; esac
started=$SECONDS
command_pid=
watchdog_pid=
command_labels=()
fail() { printf 'Async.Process: %s\n' "$*" >&2; exit 1; }
sha256() { shasum -a 256 "$1" | awk '{print $1}'; }
stop_sleep_jobs() {
  trap '' TERM INT
  local child_pid
  for child_pid in $(jobs -p); do kill "$child_pid" 2>/dev/null || true; done
  wait 2>/dev/null || true
  exit 0
}
cleanup() {
  if [ -n "$watchdog_pid" ]; then kill "$watchdog_pid" 2>/dev/null || true; fi
  if [ -n "$command_pid" ]; then kill "$command_pid" 2>/dev/null || true; fi
}
trap 'status=$?; cleanup; mlf_case_cleanup "$status"' EXIT
trap 'exit 130' INT
trap 'exit 143' TERM
run() {
  local label=$1 status=0 limit=$timeout_seconds
  shift
  case $label in
    compile|panic.compile) limit=$source_compile_seconds ;;
    interpreter|llvm|mlf-ncg|panic.interpreter|panic.llvm|panic.mlf-ncg|panic.*.reaped)
      if [ "$limit" -gt 60 ]; then limit=60; fi ;;
  esac
  command_labels+=("$label")
  "$@" < /dev/null > "$work/$label.stdout" 2> "$work/$label.stderr" &
  command_pid=$!
  (
    trap stop_sleep_jobs TERM INT
    sleep "$limit" &
    wait "$!" || exit 0
    printf 'Command exceeded %s seconds.\n' "$limit" > "$work/$label.timed-out"
    kill -TERM "$command_pid" 2>/dev/null || true
    sleep 2 &
    wait "$!" || exit 0
    kill -KILL "$command_pid" 2>/dev/null || true
  ) &
  watchdog_pid=$!
  wait "$command_pid" || status=$?
  command_pid=
  kill "$watchdog_pid" 2>/dev/null || true
  wait "$watchdog_pid" 2>/dev/null || true
  watchdog_pid=
  printf '%s\n' "$status" > "$work/$label.status"
  test ! -e "$work/$label.timed-out" || { mlf_case_result timeout "$status"; fail "$label timed out; see $work"; }
  return "$status"
}
success() {
  local label=$1
  run "$@" || fail "$label failed; see $work/$label.stderr"
  test ! -s "$work/$label.stderr" || fail "$label emitted unexpected diagnostics; see $work/$label.stderr"
}
include_args=(-i "$root/libraries/mlf-foundation" -i "$root/libraries/mlf-async")
source_hashes=(-n)
wanted=${MLF_TEST_EXACT:-}
unset MLF_ASYNC_CASE

compiler_hash=$(sha256 "$compiler")

# An abstract exported type must not leak its data constructor. Check the
# rejected name as well as status so an unrelated parser/import failure fails.
for kind in handle scope; do
  label="opaque-$kind"
  mlf_case_selected "async-process/source-rejection/$label" || continue
  mlf_case_start "async-process/source-rejection/$label"
  status=0
  source_path="tests/async-package/$label.emlf"
  source_hashes+=(--arg "$source_path" "$(sha256 "$source_path")")
  run "$label" "$compiler" "${include_args[@]}" "$source_path" || status=$?
  test "$status" -eq 1 || fail "$label returned $status, expected source rejection 1"
  test ! -s "$work/$label.stdout" || fail "$label produced a target"
  mlf_compiler_diagnostics < "$work/$label.stderr" > "$work/$label.diagnostics"
  mlf_async_rejection_diagnostic "$label" "ModuleResolution: $source_path" |
    cmp - "$work/$label.diagnostics" || fail "$label wrong compiler diagnostic"
  mlf_case_result pass "$status"
  printf 'PASS opaque %s constructor\n' "$kind"
done

# GMP is conventional pkg-config discovery.
case "$wanted" in ''|async-process/parity/*|async-process/panic-cleanup/*)
  success fixture "$clang" -O2 -std=c11 -Wall -Wextra -Werror "$fixtures/fixture.c" -o "$work/fixture"
  ;;
esac
emit_native=false
target_triple=
case "$wanted" in ''|async-process/parity/"$backend"/*|async-process/panic-cleanup/"$backend")
emit_native=true
if [ "$backend" = mlf-ncg ]; then
  target_triple=$("$clang" -dumpmachine)
  test -n "$target_triple" || fail 'clang -dumpmachine returned empty triple'
fi
read -r -a cflags <<< "$(pkg-config --cflags gmp)"
read -r -a libs <<< "$(pkg-config --libs gmp)"
libs+=(-lm -lpthread)
if [ "$(uname -s)" = Linux ]; then libs+=(-ldl); fi
success runtime "$clang" -O2 -std=c11 -Wall -Wextra -Werror "${cflags[@]}" -c "$root/runtime/mlf_runtime.c" -o "$work/runtime.o"
  ;;
esac
parity_cases=0 panic_cleanup_cases=0
ran_interpreter=false ran_native=false
case "$wanted" in ''|async-process/parity/*)
oracle_file="$fixtures/suite.stdout"
if [ -n "$wanted" ]; then
  export MLF_ASYNC_CASE="${wanted##*/}"
  oracle_file="$work/suite.expected"
  grep -Fx "PASS $MLF_ASYNC_CASE" "$fixtures/suite.stdout" > "$oracle_file" || fail 'unknown process case'
fi
mlf_source_success compile "$compiler" "${include_args[@]}" "$fixtures/Main.emlf"
success check "$compiler" --check "$work/compile.stdout"
cmp "$fixtures/io-unit.type" "$work/check.stdout" || fail 'checked target does not have type IO Unit'
if "$emit_native"; then
  if [ "$backend" = mlf-ncg ]; then
    success emit "$compiler" --xmlf-to-object-io --object "$work/emit.o" --target "$target_triple" "$work/compile.stdout"
    test -s "$work/emit.o" || fail 'native object missing'
    nm -u "$work/emit.o" | grep -Eq '(^|[[:space:]])_?mlf_require_runtime_v10_abi([[:space:]]|$)' || fail 'native target lacks the current async primitive capability guard'
    success link "$clang" -O2 "$work/emit.o" "$work/runtime.o" "${libs[@]}" -o "$work/suite.native"
  else
    success emit "$compiler" --xmlf-to-llvm-io-gc "$work/compile.stdout"
    python3 -B "$root/tools/release/check_async_abi.py" "$work/emit.stdout" >/dev/null || fail 'native target lacks the current async primitive capability guard'
    success link "$clang" -O2 -Wno-override-module -x ir "$work/emit.stdout" -x none "$work/runtime.o" "${libs[@]}" -o "$work/suite.native"
  fi
fi
export MLF_ASYNC_FIXTURE="$work/fixture"
for run_backend in interpreter "$backend"; do
  prefix="async-process/parity/$run_backend"
  case "$wanted" in ''|"$prefix/"*) ;; *) continue ;; esac
  mkdir -- "$work/$run_backend"
  status=0
  export MLF_ASYNC_WORK="$work/$run_backend"
  if [ "$run_backend" = interpreter ]; then
    run "$run_backend" "$compiler" --run-xmlf "$work/compile.stdout" || status=$?
  else
    run "$run_backend" "$work/suite.native" || status=$?
  fi
  mlf_report_labeled_output "$prefix" "$oracle_file" "$work/$run_backend.stdout" "$status" || fail "$run_backend differs from the literal oracle"
  test "$status" -eq 0 && test ! -s "$work/$run_backend.stderr" || fail "$run_backend failed"
  if [ "$run_backend" = interpreter ]; then ran_interpreter=true; else ran_native=true; fi
  if [ -z "$wanted" ]; then
    printf 'PASS %s: 13 Async.Process contracts\n' "$run_backend"
  fi
done
if [ -z "$wanted" ]; then
  parity_cases=13
else
  parity_cases=1
fi
  ;;
esac

# A panic bypasses the library's ordinary Either return. Interpreter error
# cleanup and native fail() cleanup are independent paths, so execute both.
case "$wanted" in ''|async-process/panic-cleanup/*)
export MLF_ASYNC_FIXTURE="$work/fixture"
mlf_source_success panic.compile "$compiler" "${include_args[@]}" "$fixtures/Panic.emlf"
success panic.check "$compiler" --check "$work/panic.compile.stdout"
cmp "$fixtures/io-unit.type" "$work/panic.check.stdout" || fail 'panic target does not have type IO Unit'
if "$emit_native"; then
  if [ "$backend" = mlf-ncg ]; then
    success panic.emit "$compiler" --xmlf-to-object-io --object "$work/panic.emit.o" --target "$target_triple" "$work/panic.compile.stdout"
    test -s "$work/panic.emit.o" || fail 'panic object missing'
    success panic.link "$clang" -O2 "$work/panic.emit.o" "$work/runtime.o" "${libs[@]}" -o "$work/panic.native"
  else
    success panic.emit "$compiler" --xmlf-to-llvm-io-gc "$work/panic.compile.stdout"
    success panic.link "$clang" -O2 -Wno-override-module -x ir "$work/panic.emit.stdout" -x none "$work/runtime.o" "${libs[@]}" -o "$work/panic.native"
  fi
fi
for run_backend in interpreter "$backend"; do
  mlf_case_selected "async-process/panic-cleanup/$run_backend" || continue
  mlf_case_start "async-process/panic-cleanup/$run_backend"
  mkdir -- "$work/$run_backend-panic"
  export MLF_ASYNC_WORK="$work/$run_backend-panic"
  status=0
  if [ "$run_backend" = interpreter ]; then
    run "panic.$run_backend" "$compiler" --run-xmlf "$work/panic.compile.stdout" || status=$?
  else
    run "panic.$run_backend" "$work/panic.native" || status=$?
  fi
  test "$status" -eq 1 || fail "panic.$run_backend returned $status instead of error status 1"
  test ! -s "$work/panic.$run_backend.stdout" || fail "panic.$run_backend produced output before failure"
  grep -F 'async-scope-panic' "$work/panic.$run_backend.stderr" >/dev/null || fail "panic.$run_backend failed for an unrelated reason"
  success "panic.$run_backend.reaped" "$work/fixture" assert-gone "$MLF_ASYNC_WORK/panic.pid"
  mlf_case_result pass "$status"
  if [ "$run_backend" = interpreter ]; then ran_interpreter=true; else ran_native=true; fi
  panic_cleanup_cases=1
  printf 'PASS %s panic cancel-and-join\n' "$run_backend"
done
  ;;
esac

printf '{}\n' > "$work/observations.json"
test -n "${MLF_TEST_EXACT:-}" || test "${#command_labels[@]}" -eq 18 || fail 'command coverage changed'
for label in "${command_labels[@]}"; do
  for suffix in stdout stderr status; do
    file="$work/$label.$suffix"
    jq --arg path "$(basename -- "$file")" --arg hash "$(sha256 "$file")" '. + {($path):$hash}' "$work/observations.json" > "$work/observations.tmp"
    mv "$work/observations.tmp" "$work/observations.json"
  done
done
hash_if_present() { if [ -f "$1" ]; then sha256 "$1"; fi; }
rejections=0
for kind in handle scope; do
  if [ -f "$work/opaque-$kind.status" ]; then rejections=$((rejections + 1)); fi
done
jq "${source_hashes[@]}" '$ARGS.named' > "$work/source-inputs.json"
jq -n --slurpfile inputs "$work/source-inputs.json" --arg exact "${MLF_TEST_EXACT:-}" --arg backend "$backend" --arg compiler_sha256 "$compiler_hash" --arg clang_sha256 "$(sha256 "$clang")" \
  --arg target_sha256 "$(hash_if_present "$work/compile.stdout")" --arg runtime_object_sha256 "$(hash_if_present "$work/runtime.o")" \
  --arg native_sha256 "$(hash_if_present "$work/suite.native")" --arg work "$work" \
  --argjson parity "$parity_cases" --argjson panic_cleanup "$panic_cleanup_cases" --argjson rejections "$rejections" \
  --argjson interpreter "$ran_interpreter" --argjson native "$ran_native" \
  --argjson seconds "$((SECONDS - started))" --argjson timeout_seconds "$timeout_seconds" \
  --slurpfile observations "$work/observations.json" \
  '{complete:($exact == ""),cases:$parity,panic_cleanup_cases:$panic_cleanup,source_rejections:$rejections,
    backends:[if $interpreter then "interpreter" else empty end, if $native then $backend else empty end],
    source_inputs:$inputs[0],compiler_sha256:$compiler_sha256,clang_sha256:$clang_sha256,target_sha256:$target_sha256,
    runtime_object_sha256:$runtime_object_sha256,native_sha256:$native_sha256,
    work:$work,seconds:$seconds,timeout_seconds:$timeout_seconds,
    observations:$observations[0]}' > "$output/result.tmp"
mv "$output/result.tmp" "$output/result.json"
if [ -z "${MLF_TEST_EXACT:-}" ]; then
  printf 'Async.Process language parity passed: 13 contracts, panic cleanup, 2 opaque-constructor rejections.\n'
fi
