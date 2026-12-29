#!/usr/bin/env bash
# Actual opaque primitive gate: inference/checker and interpreted/native effects.
# A seed shim, timed-out process, stale receipt or changed input never passes.
set -euo pipefail
root=$(cd -- "$(dirname -- "$0")/../../.." && pwd)
fixtures="$root/tests/fixtures/async-completion"
native_proofs_enabled=true
backend_set=false
backend=${MLF_BACKEND:-llvm}
while [ "$#" -gt 0 ]; do
  case "$1" in
    --language-only)
      if [ "${MLF_TEST_SUITE:-}" = async-completion-full ]; then
        echo 'async-completion-full does not allow --language-only.' >&2
        exit 2
      fi
      native_proofs_enabled=false
      shift
      ;;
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
    *) exit 2 ;;
  esac
done
case "$backend" in
  llvm|mlf-ncg) ;;
  *) echo "Unsupported backend: $backend" >&2; exit 2 ;;
esac
if $backend_set || [ -n "${MLF_BACKEND+x}" ]; then
  export MLF_BACKEND="$backend"
fi
compiler=$(command -v "${EMLF:-emlf}")
. "$root/tools/testing/native-events.sh"
. "$root/tools/testing/compiler-diagnostics.sh"
compiler=$(cd -- "$(dirname -- "$compiler")" && pwd)/$(basename -- "$compiler")
cc=$(command -v "${CC:-clang}")
output=${MLF_ASYNC_COMPLETION_BUILD_DIR:-"$root/.mlf-build/async-completion-gate"}
mkdir -p "$output"
output=$(cd -- "$output" && pwd)
printf '{"complete":false}\n' > "$output/result.json"
work=$(mktemp -d "$output/run.XXXXXXXX")
command -v jq >/dev/null
command -v pkg-config >/dev/null
cd -- "$root"
case $(uname -s) in Linux) ulimit -s unlimited ;; Darwin) ;; *) echo 'Completion shell parity supports Linux and macOS.' >&2; exit 2 ;; esac
timeout_seconds=${MLF_ASYNC_COMMAND_TIMEOUT:-600}
case $timeout_seconds in ''|*[!0-9]*|0) echo 'MLF_ASYNC_COMMAND_TIMEOUT must be positive.' >&2; exit 2 ;; esac
export GC_FREE_SPACE_DIVISOR=${GC_FREE_SPACE_DIVISOR:-8}
export GC_INITIAL_HEAP_SIZE=${GC_INITIAL_HEAP_SIZE:-1048576}
started=$SECONDS
command_pid= watchdog_pid=
labels=()
fail() { echo "Typed completion: $*; evidence: $work" >&2; exit 1; }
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
  case $label in *.interpreter|*.target-interpreter|*.native|*.execute|capability) if [ "$limit" -gt 45 ]; then limit=45; fi ;; esac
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
success() {
  local label=$1
  run "$@" || fail "$label failed"
  test ! -s "$work/$label.stderr" || fail "$label emitted diagnostics"
}
record_inputs() {
  local destination=$1 file
  printf '{}\n' > "$destination"
  while IFS= read -r file; do
    jq --arg path "${file#"$root"/}" --arg hash "$(sha256 "$file")" '. + {($path):$hash}' "$destination" > "$destination.tmp"
    mv "$destination.tmp" "$destination"
  done < <({ find "$fixtures" "$root/runtime" -type f; printf '%s\n' \
    "$root/tools/release/check_async_abi.py" "$root/tools/testing/native-events.sh" "$root/tools/testing/compiler-diagnostics.sh" "$root/tests/native/completion_cell_tests.c" "$root/tests/native/async_completion_primitives.c" \
    "$root/libraries/mlf-foundation/Bootstrap/Types.hs" \
    "$root/libraries/mlf-language-core/Bootstrap/Data.hs" "$root/libraries/mlf-language-core/Bootstrap/Primitive.hs" \
    "$root/libraries/mlf-frontend/Bootstrap/Module.hs" \
    "$root/libraries/mlf-interpreter/Bootstrap/Runtime.hs" "$root/libraries/mlf-interpreter/Bootstrap/ProcessHost.hs" \
    "$root/libraries/mlf-llvm-core/Bootstrap/LLVM.hs"; } | LC_ALL=C sort)
}
record_inputs "$work/inputs.json"
compiler_hash=$(sha256 "$compiler")
cc_hash=$(sha256 "$cc")
target_triple=
if [ "$backend" = mlf-ncg ]; then
  target_triple=$("$cc" -dumpmachine)
  test -n "$target_triple" || fail 'clang -dumpmachine returned empty triple'
fi
printf 'IO ()\n' > "$work/io-unit.type"
if mlf_case_selected async-completion/capability; then mlf_case_start async-completion/capability; fi
mlf_source_success capability "$compiler" --run --expr 'do { reply <- processSupervisor "MLF-PROCESS-1\0version\0"; printInt (stringCodeAt reply 2) }'
test "$(cat "$work/capability.stdout")" = 49 || fail 'real host bridge required'
mlf_case_result pass 0
read -r -a cflags <<< "$(pkg-config --cflags gmp)"
read -r -a libs <<< "$(pkg-config --libs gmp)"
libs+=(-lm -lpthread)
if [ "$(uname -s)" = Linux ]; then libs+=(-ldl); fi
success runtime "$cc" -O2 -std=c11 -Wall -Wextra -Werror "${cflags[@]}" -c "$root/runtime/mlf_runtime.c" -o "$work/runtime.o"
native_proofs=0
if $native_proofs_enabled; then
for native in completion_cell_tests async_completion_primitives; do
  mlf_case_selected "async-completion/native/$native" || continue
  mlf_case_start "async-completion/native/$native"
  success "$native.link" "$cc" -O2 -std=c11 -Wall -Wextra -Werror "${cflags[@]}" "$root/tests/native/$native.c" "$work/runtime.o" "${libs[@]}" -o "$work/$native"
  success "$native.execute" env -u MLF_TEST_EVENTS -u MLF_TEST_EXACT "$work/$native"
  cat "$work/$native.execute.stdout"
  native_proofs=$((native_proofs + 1))
  mlf_case_result pass 0
done
fi
runtime=0
for source in "$fixtures"/runtime/*.emlf; do
  name=$(basename "$source" .emlf)
  mlf_case_selected "async-completion/runtime/$name" || continue
  mlf_case_start "async-completion/runtime/$name"
  mlf_source_success "$name.compile" "$compiler" -i "$fixtures" "$source"
  success "$name.check" "$compiler" --check "$work/$name.compile.stdout"
  cmp "$work/io-unit.type" "$work/$name.check.stdout" || fail "$name is not IO ()"
  mlf_source_success "$name.interpreter" "$compiler" -i "$fixtures" --run "$source"
  success "$name.target-interpreter" "$compiler" --run-xmlf "$work/$name.compile.stdout"
  cmp "$fixtures/runtime/$name.expected" "$work/$name.interpreter.stdout" || fail "$name source interpreter differs"
  cmp "$fixtures/runtime/$name.expected" "$work/$name.target-interpreter.stdout" || fail "$name target interpreter differs"
  if [ "$backend" = mlf-ncg ]; then
    success "$name.emit" "$compiler" --xmlf-to-object-io --object "$work/$name.emit.o" --target "$target_triple" "$work/$name.compile.stdout"
    test -s "$work/$name.emit.o" || fail "$name did not produce an object"
    nm -u "$work/$name.emit.o" | grep -Eq '(^|[[:space:]])_?mlf_require_runtime_v10_abi([[:space:]]|$)' || fail "$name lacks current ABI guard"
    success "$name.link" "$cc" -O2 "$work/$name.emit.o" "$work/runtime.o" "${libs[@]}" -o "$work/$name.native"
  else
    success "$name.emit" "$compiler" --xmlf-to-llvm-io-gc "$work/$name.compile.stdout"
    python3 -B "$root/tools/release/check_async_abi.py" "$work/$name.emit.stdout" >/dev/null || fail "$name lacks current ABI guard"
    success "$name.link" "$cc" -O2 -Wno-override-module -x ir "$work/$name.emit.stdout" -x none "$work/runtime.o" "${libs[@]}" -o "$work/$name.native"
  fi
  success "$name.native" "$work/$name.native"
  cmp "$fixtures/runtime/$name.expected" "$work/$name.native.stdout" || fail "$name native differs"
  mlf_case_result pass 0
  runtime=$((runtime + 1))
  echo "PASS $name source/target interpreter and native"
done
negative=0
for source in "$fixtures"/negative/*.emlf; do
  name=$(basename "$source" .emlf)
  mlf_case_selected "async-completion/source-rejection/$name" || continue
  mlf_case_start "async-completion/source-rejection/$name"
  label="negative-$name"
  status=0
  run "$label" "$compiler" -i "$fixtures" "$source" || status=$?
  test "$status" -eq 1 || fail "$name expected source rejection 1, got $status"
  test ! -s "$work/$label.stdout" || fail "$name produced target output"
  case "$name" in
    forge-*) expected='(cannot redefine|primitive type)' ;;
    wrong-kind) expected='(kind|arity)' ;;
    generalize-allocated) expected='^Inference: [^:]+:([0-9]+:[0-9]+:| in [A-Za-z0-9_.]+:) cannot raise a protected type variable' ;;
    *) expected='^Inference:' ;;
  esac
  mlf_compiler_diagnostics < "$work/$label.stderr" > "$work/$label.diagnostics"
  grep -Eq "$expected" "$work/$label.diagnostics" || fail "$name wrong rejection phase"
  mlf_case_result pass "$status"
  negative=$((negative + 1))
done
targets=0
for source in "$fixtures"/target-negative/*.xmlf; do
  name=$(basename "$source" .xmlf)
  selected_target=false
  native_target_mode=xmlf-to-llvm
  if [ "$backend" = mlf-ncg ]; then native_target_mode=xmlf-to-object; fi
  for mode in check run-xmlf "$native_target_mode"; do
    mlf_case_selected "async-completion/target-rejection/$name/$mode" || continue
    mlf_case_start "async-completion/target-rejection/$name/$mode"
    selected_target=true
    label="target-$name-$mode"
    status=0
    if [ "$mode" = xmlf-to-object ]; then
      run "$label" "$compiler" --xmlf-to-object --object "$work/$label.o" --target "$target_triple" "$source" || status=$?
      test ! -e "$work/$label.o" || fail "$name produced an object on rejection"
    else
      run "$label" "$compiler" "--$mode" "$source" || status=$?
    fi
    test "$status" -eq 1 || fail "$mode $name expected target rejection 1, got $status"
    test ! -s "$work/$label.stdout" || fail "$name produced effects/output"
    grep -Eiq '(type|kind|primitive|constructor|argument)' "$work/$label.stderr" || fail "$name unrelated target rejection"
    if grep -Eiq '(expected .* at|parse error|unknown primitive)' "$work/$label.stderr"; then fail "$name failed before checking"; fi
    mlf_case_result pass "$status"
  done
  if $selected_target; then targets=$((targets + 1)); fi
done
record_inputs "$work/inputs.final.json"
cmp "$work/inputs.json" "$work/inputs.final.json" || fail 'inputs changed during run'
test "$(sha256 "$compiler")" = "$compiler_hash" || fail 'compiler changed during run'
test "$(sha256 "$cc")" = "$cc_hash" || fail 'C compiler changed during run'
printf '{}\n' > "$work/observations.json"
for label in "${labels[@]}"; do
  for suffix in stdout stderr status; do
    file="$work/$label.$suffix"
    jq --arg path "$(basename "$file")" --arg hash "$(sha256 "$file")" '. + {($path):$hash}' "$work/observations.json" > "$work/observations.tmp"
    mv "$work/observations.tmp" "$work/observations.json"
  done
done
jq -n --arg backend "$backend" --arg compiler_sha256 "$compiler_hash" --arg clang_sha256 "$cc_hash" \
  --arg runtime_object_sha256 "$(sha256 "$work/runtime.o")" --arg work "$work" \
  --arg exact "${MLF_TEST_EXACT:-}" --argjson native_proofs "$native_proofs" \
  --argjson source_native_fixtures "$runtime" --argjson source_rejections "$negative" --argjson target_rejections "$targets" \
  --argjson commands "${#labels[@]}" --argjson seconds "$((SECONDS - started))" --argjson timeout_seconds "$timeout_seconds" \
  --slurpfile inputs "$work/inputs.json" --slurpfile observations "$work/observations.json" \
  '{complete:($exact == ""),source_native_fixtures:$source_native_fixtures,source_rejections:$source_rejections,
    target_rejections:$target_rejections,target_rejection_entrypoints:3,native_proofs:$native_proofs,
    backends:["source-interpreter","target-interpreter",$backend],commands:$commands,
    compiler_sha256:$compiler_sha256,clang_sha256:$clang_sha256,runtime_object_sha256:$runtime_object_sha256,
    work:$work,seconds:$seconds,timeout_seconds:$timeout_seconds,inputs:$inputs[0],observations:$observations[0]}' > "$output/result.tmp"
mv "$output/result.tmp" "$output/result.json"
printf 'Typed completion primitives: %s source/native parity fixtures, %s source negatives, %s independent target negatives passed.\n' "$runtime" "$negative" "$targets" | tee "$output/result.txt"
