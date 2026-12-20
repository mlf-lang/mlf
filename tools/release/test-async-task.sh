#!/usr/bin/env bash
# The same checked Task targets run on the current interpreter and LLVM runtime.
# No seed surrogate, timing-only oracle, or extracted native mock is accepted.
set -euo pipefail
backend_set=false
backend=${MLF_BACKEND:-llvm}
while [ "$#" -gt 0 ]; do
  case "$1" in
    --backend=*)
      if $backend_set; then echo 'Duplicate --backend.' >&2; exit 2; fi
      backend=${1#--backend=}
      backend_set=true
      shift
      ;;
    --backend)
      if $backend_set || [ "$#" -lt 2 ]; then echo 'Invalid --backend option.' >&2; exit 2; fi
      backend=$2
      backend_set=true
      shift 2
      ;;
    *) break ;;
  esac
done
case "$backend" in
  llvm|mlf-ncg) ;;
  *) echo "Unsupported backend: $backend" >&2; exit 2 ;;
esac
if $backend_set || [ -n "${MLF_BACKEND+x}" ]; then
  export MLF_BACKEND="$backend"
fi
test "$#" -eq 2 || { echo 'Usage: test-async-task.sh [--backend=llvm|mlf-ncg] COMPILER OUTPUT-DIRECTORY' >&2; exit 2; }
root=$(cd -- "$(dirname -- "$0")/../.." && pwd)
. "$root/tools/testing/native-events.sh"
. "$root/tools/testing/compiler-diagnostics.sh"
compiler=$(cd -- "$(dirname -- "$1")" && pwd)/$(basename -- "$1")
test -x "$compiler"
mkdir -p -- "$2"
output=$(cd -- "$2" && pwd)
printf '{"complete":false}\n' > "$output/result.json"
work=$(mktemp -d "$output/run.XXXXXXXX")
fixtures="$root/tests/async-task"
cd -- "$root"
case $(uname -s) in Linux) ulimit -s unlimited ;; Darwin) ;; *) echo 'Task language runner supports Linux and macOS.' >&2; exit 2 ;; esac
timeout_seconds=${MLF_ASYNC_COMMAND_TIMEOUT:-600}
case $timeout_seconds in ''|*[!0-9]*|0) echo 'MLF_ASYNC_COMMAND_TIMEOUT must be positive.' >&2; exit 2 ;; esac
source_compile_seconds=${MLF_ASYNC_SOURCE_COMPILE_TIMEOUT:-$timeout_seconds}
case $source_compile_seconds in ''|*[!0-9]*|0) echo 'MLF_ASYNC_SOURCE_COMPILE_TIMEOUT must be positive.' >&2; exit 2 ;; esac
command_pid= watchdog_pid=
labels=()
fail() { echo "Async.Task: $*; evidence: $work" >&2; exit 1; }
sha256() { shasum -a 256 "$1" | awk '{print $1}'; }
stop_jobs() { trap '' TERM INT; local pid; for pid in $(jobs -p); do kill "$pid" 2>/dev/null || true; done; wait 2>/dev/null || true; exit 0; }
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
  *.compile) limit=$source_compile_seconds ;;
  *.interpreter|*.llvm|*.mlf-ncg) if [ "$limit" -gt 45 ]; then limit=45; fi ;;
 esac
 labels+=("$label")
 "$@" < /dev/null > "$work/$label.stdout" 2> "$work/$label.stderr" &
 command_pid=$!
 (
  trap stop_jobs TERM INT
  sleep "$limit" & wait "$!" || exit 0
  echo "Exceeded $limit seconds" > "$work/$label.timed-out"
  kill -TERM "$command_pid" 2>/dev/null || true
  sleep 2 & wait "$!" || exit 0
  kill -KILL "$command_pid" 2>/dev/null || true
 ) &
 watchdog_pid=$!
 wait "$command_pid" || status=$?
 command_pid=
 kill "$watchdog_pid" 2>/dev/null || true
 wait "$watchdog_pid" 2>/dev/null || true
 watchdog_pid=
 printf '%s\n' "$status" > "$work/$label.status"
 test ! -e "$work/$label.timed-out" || { mlf_case_result timeout "$status"; fail "$label timed out"; }
 return "$status"
}
success() { local label=$1; run "$@" || fail "$label failed"; test ! -s "$work/$label.stderr" || fail "$label emitted diagnostics"; }
compiler_hash=$(sha256 "$compiler")
include_args=(-i "$root/libraries/mlf-foundation" -i "$root/libraries/mlf-async")
source_hashes=(-n)
wanted=${MLF_TEST_EXACT:-}
unset MLF_ASYNC_CASE
source_rejections=0 cases=0 whitebox_cases=0
ran_interpreter=false ran_native=false
artifact_files=()

for kind in opaque-fiber opaque-task opaque-internal-fiber opaque-internal-task mixed-fiber; do
 mlf_case_selected "async-task/source-rejection/$kind" || continue
 mlf_case_start "async-task/source-rejection/$kind"
 status=0
 source_path="tests/async-package/$kind.emlf"
 source_hashes+=(--arg "$source_path" "$(sha256 "$source_path")")
 run "$kind" "$compiler" "${include_args[@]}" "$source_path" || status=$?
 test "$status" -eq 1 || fail "$kind expected rejection, got $status"
 test ! -s "$work/$kind.stdout" || fail "$kind emitted target"
 mlf_compiler_diagnostics < "$work/$kind.stderr" > "$work/$kind.diagnostics"
 mlf_async_rejection_diagnostic "$kind" "ModuleResolution: $source_path" |
   cmp - "$work/$kind.diagnostics" || fail "$kind wrong compiler diagnostic"
 mlf_case_result pass "$status"
 source_rejections=$((source_rejections + 1))
 echo "PASS $kind rejection"
done

if mlf_case_selected async-task/source-type/inferred-outcome; then
 mlf_case_start async-task/source-type/inferred-outcome
 source_path=tests/async-task/typecheck.emlf
 source_hashes+=(--arg "$source_path" "$(sha256 "$source_path")")
 mlf_source_success inferred-outcome "$compiler" "${include_args[@]}" --type "$source_path"
 printf '%s\n' 'IO (Async.Task.Core.Outcome Int)' | cmp - "$work/inferred-outcome.stdout" || fail 'unexpected inferred Task outcome'
 mlf_case_result pass 0
fi

case "$wanted" in ''|async-task/parity/*)
 clang=$(command -v clang)
 success fixture "$clang" -O2 -std=c11 -Wall -Wextra -Werror "$fixtures/fixture.c" -o "$work/fixture"
 export MLF_ASYNC_FIXTURE="$work/fixture"
 artifact_files+=("$work/fixture")
 ;; esac
emit_native=false
target_triple=
case "$wanted" in ''|async-task/parity/*/"$backend"/*)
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
 artifact_files+=("$work/runtime.o")
 ;; esac

# White-box tests import the committed Async.Task.Core module directly.

for suite in main processes wait-graph guards; do
 case "$wanted" in ''|async-task/parity/"$suite/"*) ;; *) continue ;; esac
 args=("${include_args[@]}")
 case $suite in
  main) entry=Main.emlf; oracle=suite.stdout ;;
  processes) entry=Processes.emlf; oracle=processes.stdout ;;
  wait-graph) entry=WaitGraph.emlf; oracle=wait-graph.stdout ;;
  guards) entry=Guards.emlf; oracle=guards.stdout ;;
 esac
 oracle_file="$fixtures/$oracle"
 if [ -n "$wanted" ]; then
  export MLF_ASYNC_CASE="${wanted##*/}"
  oracle_file="$work/$suite.expected"
  grep -Fx "PASS $MLF_ASYNC_CASE" "$fixtures/$oracle" > "$oracle_file" || fail "unknown $suite case"
 fi
 mlf_source_success "$suite.compile" "$compiler" "${args[@]}" "$fixtures/$entry"
 artifact_files+=("$work/$suite.compile.stdout")
 success "$suite.check" "$compiler" --check "$work/$suite.compile.stdout"
 cmp "$fixtures/io-unit.type" "$work/$suite.check.stdout" || fail "$suite target type"
 if "$emit_native"; then
  if [ "$backend" = mlf-ncg ]; then
   success "$suite.emit" "$compiler" --xmlf-to-object-io --object "$work/$suite.emit.o" --target "$target_triple" "$work/$suite.compile.stdout"
   test -s "$work/$suite.emit.o" || fail "$suite object missing"
   nm -u "$work/$suite.emit.o" | grep -Eq '(^|[[:space:]])_?mlf_require_runtime_v10_abi([[:space:]]|$)' || fail "$suite lacks async ABI guard"
   success "$suite.link" "$clang" -O2 "$work/$suite.emit.o" "$work/runtime.o" "${libs[@]}" -o "$work/$suite.native"
   artifact_files+=("$work/$suite.emit.o" "$work/$suite.native")
  else
   success "$suite.emit" "$compiler" --xmlf-to-llvm-io-gc "$work/$suite.compile.stdout"
   python3 -B "$root/tools/release/check_async_abi.py" "$work/$suite.emit.stdout" >/dev/null || fail "$suite lacks async ABI guard"
   success "$suite.link" "$clang" -O2 -Wno-override-module -x ir "$work/$suite.emit.stdout" -x none "$work/runtime.o" "${libs[@]}" -o "$work/$suite.native"
   artifact_files+=("$work/$suite.emit.stdout" "$work/$suite.native")
  fi
 fi
 for run_backend in interpreter "$backend"; do
  prefix="async-task/parity/$suite/$run_backend"
  case "$wanted" in ''|"$prefix/"*) ;; *) continue ;; esac
  mkdir "$work/$suite.$run_backend"
  status=0
  export MLF_ASYNC_WORK="$work/$suite.$run_backend"
  if [ "$run_backend" = interpreter ]; then
   run "$suite.$run_backend" "$compiler" --run-xmlf "$work/$suite.compile.stdout" || status=$?
  else
   run "$suite.$run_backend" "$work/$suite.native" || status=$?
  fi
  mlf_report_labeled_output "$prefix" "$oracle_file" "$work/$suite.$run_backend.stdout" "$status" || fail "$suite.$run_backend differs from literal oracle"
  test "$status" -eq 0 && test ! -s "$work/$suite.$run_backend.stderr" || fail "$suite.$run_backend failed"
  if [ "$run_backend" = interpreter ]; then ran_interpreter=true; else ran_native=true; fi
  echo "PASS $suite $run_backend"
 done
 suite_cases=$(grep -c '^PASS ' "$oracle_file")
 cases=$((cases + suite_cases))
 if [ "$suite" = wait-graph ]; then whitebox_cases=$suite_cases; fi
done
if [ -z "$wanted" ]; then
 test "${#labels[@]}" -eq 32 || fail 'command coverage changed'
 test "$cases:$whitebox_cases:$source_rejections" = 31:6:5 || fail 'case coverage changed'
fi
printf '{}\n' > "$work/artifacts.json"
for file in ${artifact_files[@]+"${artifact_files[@]}"}; do
 digest=$(sha256 "$file")
 jq --arg path "$(basename "$file")" --arg hash "$digest" '. + {($path):$hash}' "$work/artifacts.json" > "$work/artifacts.tmp"
 mv "$work/artifacts.tmp" "$work/artifacts.json"
done
printf '{}\n' > "$work/observations.json"
for label in "${labels[@]}"; do
 for suffix in stdout stderr status; do
  file="$work/$label.$suffix"
  jq --arg path "$(basename "$file")" --arg hash "$(sha256 "$file")" '. + {($path):$hash}' "$work/observations.json" > "$work/observations.tmp"
  mv "$work/observations.tmp" "$work/observations.json"
 done
done
jq "${source_hashes[@]}" '$ARGS.named' > "$work/source-inputs.json"
jq -n --slurpfile inputs "$work/source-inputs.json" --arg exact "${MLF_TEST_EXACT:-}" --arg backend "$backend" --arg compiler_sha256 "$compiler_hash" --arg work "$work" \
 --arg core_sha256 "$(sha256 "$root/libraries/mlf-async/Async/Task/Core.hs")" \
 --argjson cases "$cases" --argjson source_rejections "$source_rejections" --argjson whitebox_cases "$whitebox_cases" \
 --argjson interpreter "$ran_interpreter" --argjson native "$ran_native" \
 --slurpfile observations "$work/observations.json" --slurpfile artifacts "$work/artifacts.json" \
 '{complete:($exact == ""),cases:$cases,source_rejections:$source_rejections,whitebox_cases:$whitebox_cases,
 backends:[if $interpreter then "interpreter" else empty end, if $native then $backend else empty end],
 source_inputs:$inputs[0],compiler_sha256:$compiler_sha256,work:$work,whitebox_source_sha256:$core_sha256,whitebox_source:"libraries/mlf-async/Async/Task/Core.hs",
 observations:$observations[0],artifacts:$artifacts[0]}' > "$output/result.tmp"
mv "$output/result.tmp" "$output/result.json"
if [ -z "${MLF_TEST_EXACT:-}" ]; then
 echo 'Async.Task language parity passed: 31 contracts (6 white-box), 5 source rejections, inferred Outcome type.'
fi
