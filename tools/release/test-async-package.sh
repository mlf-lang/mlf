#!/usr/bin/env bash
# Qualify real checked-crate imports, native execution, opacity, and cache replay.
# This does not replace the direct interpreter/native Task and Process suites.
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
test "$#" -eq 3 || { echo 'Usage: test-async-package.sh [--backend=llvm|mlf-ncg] COMPILER MANAGER OUTPUT-DIRECTORY' >&2; exit 2; }
root=$(cd -- "$(dirname -- "$0")/../.." && pwd)
. "$root/tools/testing/native-events.sh"
. "$root/tools/testing/compiler-diagnostics.sh"
compiler=$(cd -- "$(dirname -- "$1")" && pwd)/$(basename -- "$1")
manager=$(cd -- "$(dirname -- "$2")" && pwd)/$(basename -- "$2")
runner="$(dirname -- "$manager")/mlf-build-runner"
for tool in "$compiler" "$manager" "$runner"; do
 test -x "$tool" || { echo "Required executable unavailable: $tool" >&2; exit 2; }
done
command -v jq >/dev/null
command -v shasum >/dev/null
clang=$(command -v clang)
mkdir -p -- "$3"
output=$(cd -- "$3" && pwd -P)
printf '{"complete":false}\n' > "$output/result.json"
work=$(mktemp -d "$output/run.XXXXXXXX")
source="$work/source"
mkdir -p "$source/libraries" "$source/tests" "$source/tools/release" "$source/tools/testing"
cd -- "$root"
case $(uname -s) in Linux) ulimit -s unlimited ;; Darwin) ;; *) echo 'Package gate supports Linux and macOS.' >&2; exit 2 ;; esac
timeout_seconds=${MLF_ASYNC_COMMAND_TIMEOUT:-1800}
case $timeout_seconds in ''|*[!0-9]*|0) echo 'MLF_ASYNC_COMMAND_TIMEOUT must be positive.' >&2; exit 2 ;; esac
started=$SECONDS
command_pid= watchdog_pid=
labels=()
fail() { echo "Async package: $*; evidence: $work" >&2; exit 1; }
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
 case $label in *.native|protocol) if [ "$limit" -gt 30 ]; then limit=30; fi ;; esac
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
record_inputs() {
 local base=$1 destination=$2 file
 printf '{}\n' > "$destination"
 while IFS= read -r file; do
  jq --arg path "$file" --arg hash "$(sha256 "$base/$file")" '. + {($path):$hash}' "$destination" > "$destination.tmp"
  mv "$destination.tmp" "$destination"
 done < <(cd "$base"; find libraries/mlf-foundation libraries/mlf-async runtime tests/async-package tools/release/test-async-package.sh tools/testing/native-events.sh tools/testing/compiler-diagnostics.sh -type f | LC_ALL=C sort)
}
record_inputs "$root" "$work/inputs.json"
cp -R "$root/libraries/mlf-foundation" "$root/libraries/mlf-async" "$source/libraries/"
cp -R "$root/runtime" "$source/runtime"
cp -R "$root/tests/async-package" "$source/tests/async-package"
cp "$root/tools/release/test-async-package.sh" "$source/tools/release/"
cp "$root/tools/testing/native-events.sh" "$root/tools/testing/compiler-diagnostics.sh" "$source/tools/testing/"
record_inputs "$source" "$work/snapshot.json"
cmp "$work/inputs.json" "$work/snapshot.json" || fail 'source changed while copying'
compiler_hash=$(sha256 "$compiler")
manager_hash=$(sha256 "$manager")
runner_hash=$(sha256 "$runner")
clang_hash=$(sha256 "$clang")
run protocol "$runner" --protocol-version || fail 'runner protocol query failed'
test "$(cat "$work/protocol.stdout")" = 1 && test ! -s "$work/protocol.stderr" || fail 'runner protocol mismatch'
backend_args=()
lib_stage=library-llvm
if [ "$backend" = mlf-ncg ]; then
 backend_args=("--backend=$backend")
 lib_stage=library-object
fi
args=(--manifest "$source/tests/async-package/mlf-package.json" --compiler "$compiler" --runtime "$source/runtime/mlf_runtime.c" --clang "$clang" --timeout "$timeout_seconds" --jobs 1 --build-dir "$work/build" --cache-dir "$work/cache" ${backend_args[@]+"${backend_args[@]}"})
if mlf_case_selected async-package/fresh-and-cached; then mlf_case_start async-package/fresh-and-cached; fi
for phase in initial cached; do
 run "$phase.build" "$manager" "${args[@]}" build --target answer || fail "$phase package build failed"
 cp "$work/build/build-report.json" "$work/$phase.build-report.json"
 jq -e '.complete == true and (.builds|length > 0)' "$work/$phase.build-report.json" >/dev/null || fail "$phase incomplete build report"
 if [ "$phase" = initial ]; then
  jq -e --arg lib_stage "$lib_stage" 'all(.builds[]; .cached == false) and any(.builds[]; .kind | startswith("crate mlf-async/")) and any(.commands[]; .argv[1:4] == ["build","--emit","checked"] or .argv[1:4] == ["build","--emit",$lib_stage])' "$work/$phase.build-report.json" >/dev/null || fail 'initial build did not compile fresh checked library crates'
  binary_hash=$(sha256 "$work/build/bin/answer")
 else
  jq -e 'all(.builds[]; .cached == true)' "$work/$phase.build-report.json" >/dev/null || fail 'unchanged build missed cache'
  test "$(sha256 "$work/build/bin/answer")" = "$binary_hash" || fail 'cache replay changed binary'
 fi
 run "$phase.native" "$work/build/bin/answer" || fail "$phase native consumer failed"
 test ! -s "$work/$phase.native.stderr" || fail "$phase native consumer emitted diagnostics"
 cmp "$source/tests/async-package/suite.stdout" "$work/$phase.native.stdout" || fail "$phase consumer differs from literal oracle"
 echo "PASS packaged async consumer: $phase native execution"
done
mlf_case_result pass 0
async_key=$(jq -er '.builds[] | select(.kind | startswith("crate mlf-async/")) | .key' "$work/initial.build-report.json")
interface="$work/cache/$async_key/unit.mlfci"
test -s "$interface" || fail 'compiled async interface missing'
for kind in opaque-fiber opaque-task opaque-internal-fiber opaque-internal-task opaque-handle opaque-scope mixed-fiber; do
 mlf_case_selected "async-package/rejection/$kind" || continue
 mlf_case_start "async-package/rejection/$kind"
 status=0
 run "$kind" "$manager" "${args[@]}" build --target "$kind" || status=$?
 test "$status" -eq 1 || fail "$kind expected rejection 1, got $status"
 test ! -e "$work/build/bin/$kind" || fail "$kind published a rejected executable"
 cp "$work/build/build-report.json" "$work/$kind.build-report.json"
 target_job=$(jq -er --arg kind "$kind" '
   ([.scheduler[]?.jobs[]? | select(.kind == "target" and .name == $kind) | .id] | unique) as $ids |
   if ($ids | length) == 1 then $ids[0] else error("expected exactly 1 target job for " + $kind) end
 ' "$work/$kind.build-report.json") || fail "$kind build report missing unique target job"
 failed_cmd=$(jq -er --arg job "$target_job" --arg compiler_hash "$compiler_hash" '
   (.toolchain.compiler.sha256 == $compiler_hash) as $hash_ok |
   (.toolchain.compiler.path) as $compiler_path |
   ([.commands[] | select(.exit_code != 0)]) as $failed |
   if $hash_ok and ($failed | length) == 1
      and $failed[0].exit_code == 1
      and $failed[0].job_id == $job
      and $failed[0].argv[0] == $compiler_path
      and ($failed[0].stdout | type == "string" and length > 0)
      and ($failed[0].stderr | type == "string" and length > 0)
   then $failed[0]
   else error("expected exactly 1 failed compiler command for " + $job)
   end
 ' "$work/$kind.build-report.json") || fail "$kind missing expected failed compiler command in build report"
 cmd_stdout=$(jq -er '.stdout' <<< "$failed_cmd")
 cmd_stderr=$(jq -er '.stderr' <<< "$failed_cmd")
 if ! test -f "$cmd_stdout" || ! cmp -s /dev/null "$cmd_stdout"; then
   cat "$cmd_stdout" >&2 || true
   fail "$kind failed compiler wrote unexpected stdout"
 fi
 test -f "$cmd_stderr" || fail "$kind failed compiler stderr log missing"
 mlf_compiler_diagnostics < "$cmd_stderr" > "$work/$kind.compiler-diagnostics"
 expected=$(mlf_async_rejection_diagnostic "$kind" "$source/tests/async-package/$kind.emlf")
 if [ "$backend" = mlf-ncg ]; then expected="mlfpkg: $expected"; fi
 printf '%s\n' "$expected" | cmp -s - "$work/$kind.compiler-diagnostics" || {
   cat "$work/$kind.compiler-diagnostics" >&2
   fail "$kind compiler diagnostics differed from expected"
 }
 # Require the rejection to have consumed the already-compiled async library.
 jq -e '.complete == false and any(.builds[]; (.kind | startswith("crate mlf-async/")) and .cached == true)' "$work/$kind.build-report.json" >/dev/null || fail "$kind did not validate cached package interface"
 mlf_case_result pass "$status"
 echo "PASS packaged $kind rejection"
done
record_inputs "$source" "$work/snapshot.final.json"
record_inputs "$root" "$work/inputs.final.json"
cmp "$work/snapshot.json" "$work/snapshot.final.json" || fail 'frozen inputs changed'
cmp "$work/inputs.json" "$work/inputs.final.json" || fail 'checkout inputs changed'
test "$(sha256 "$compiler")" = "$compiler_hash" || fail 'compiler changed'
test "$(sha256 "$manager")" = "$manager_hash" || fail 'manager changed'
test "$(sha256 "$runner")" = "$runner_hash" || fail 'runner changed'
test "$(sha256 "$clang")" = "$clang_hash" || fail 'clang changed'
test -n "${MLF_TEST_EXACT:-}" || test "${#labels[@]}" -eq 12 || fail 'command coverage changed'
printf '{}\n' > "$work/observations.json"
for label in "${labels[@]}"; do
 for suffix in stdout stderr status; do
  file="$work/$label.$suffix"
  jq --arg path "$(basename "$file")" --arg hash "$(sha256 "$file")" '. + {($path):$hash}' "$work/observations.json" > "$work/observations.tmp"
  mv "$work/observations.tmp" "$work/observations.json"
 done
done
printf '{}\n' > "$work/reports.json"
for file in "$work/"*.build-report.json; do
 jq --arg path "$(basename "$file")" --arg hash "$(sha256 "$file")" '. + {($path):$hash}' "$work/reports.json" > "$work/reports.tmp"
 mv "$work/reports.tmp" "$work/reports.json"
done
jq -n --arg exact "${MLF_TEST_EXACT:-}" --arg backend "$backend" --arg work "$work" --arg compiler_sha256 "$compiler_hash" --arg manager_sha256 "$manager_hash" \
 --arg runner_sha256 "$runner_hash" --arg clang_sha256 "$clang_hash" --arg native_sha256 "$binary_hash" \
 --arg async_interface_sha256 "$(sha256 "$interface")" --arg async_crate_key "$async_key" \
 --argjson seconds "$((SECONDS-started))" --argjson timeout_seconds "$timeout_seconds" \
 --slurpfile inputs "$work/inputs.json" --slurpfile observations "$work/observations.json" --slurpfile reports "$work/reports.json" \
 '{complete:($exact == ""),backend:$backend,native_executions:2,cache_replay:true,opaque_rejections:6,type_rejections:1,commands:12,
 work:$work,compiler_sha256:$compiler_sha256,manager_sha256:$manager_sha256,runner_sha256:$runner_sha256,
 clang_sha256:$clang_sha256,native_sha256:$native_sha256,async_interface_sha256:$async_interface_sha256,
 async_crate_key:$async_crate_key,seconds:$seconds,timeout_seconds:$timeout_seconds,
 inputs:$inputs[0],observations:$observations[0],reports:$reports[0]}' > "$output/result.tmp"
mv "$output/result.tmp" "$output/result.json"
if [ -z "${MLF_TEST_EXACT:-}" ]; then
 echo 'Async package gate passed: native checked-crate consumer, exact cache replay, 6 opaque and 1 typed rejections.'
fi
