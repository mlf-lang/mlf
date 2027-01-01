#!/usr/bin/env bash
# Complete measured C / candidate comparison. Never reuse test
# verdicts or benchmark outputs, and never convert a failed limit into success.
set -euo pipefail
cd -- "$(dirname -- "$0")/../.."
if [ "${1:-}" = --framework-list ]; then
  exec python3 -B tools/bench/framework_inventory.py
fi
test "$(uname -s):$(uname -m)" = Darwin:arm64
candidate_backend=${MLF_QUALIFICATION_BACKEND:-mlf-ncg}
case "$candidate_backend" in
  mlf-ncg) ;;
  *) printf 'Unsupported candidate backend for Benchmark Game qualification: %s\n' "$candidate_backend" >&2; exit 2 ;;
esac
unset MLF_GC_STATS MLF_NCG_PROFILE MLF_GC_VERIFY
. tools/release/native-environment.sh
tools/release/shared-candidate.sh verify --backend="$candidate_backend"
python3 -B tools/testing/run.py benchmark-provenance
output=$PWD/.mlf-build/benchmark-game
test ! -e "$output"
mkdir -p "$output/timing/commands"
workload_backend="mlf-ncg"
jq -n --arg candidate_backend "$candidate_backend" --arg workload_backend "$workload_backend" \
  '{complete:false,status:"preparing",candidate_backend:$candidate_backend,workload_backend:$workload_backend}' > "$output/gate.json"
finish() {
  status=$?
  trap - EXIT
  rm -f "$output/gate.json.tmp"
  if [ "$status" -ne 0 ]; then
    jq -n --argjson code "$status" --arg candidate_backend "$candidate_backend" --arg workload_backend "$workload_backend" \
      '{complete:false,status:"failed",exit_code:$code,candidate_backend:$candidate_backend,workload_backend:$workload_backend}' > "$output/gate.json.fail.tmp"
    mv -f "$output/gate.json.fail.tmp" "$output/gate.json"
  fi
  exit "$status"
}
trap finish EXIT
candidate=$PWD/.mlf-build/bin/emlf
manager=$PWD/.mlf-build/bin/mlfpkg
candidate_runtime=$PWD/runtime/mlf_runtime.c
test -f "$candidate_runtime"
# Retain candidate runtime source digests before building or measuring.
for file in "$PWD"/runtime/*.{c,h}; do
  if [ -f "$file" ]; then shasum -a 256 "$file"; fi
done > "$output/candidate-runtime.sha256"
llvm=$(brew --prefix llvm)
lld=$(brew --prefix lld)
clang=$llvm/bin/clang
python3 -c 'import json, sys, tomllib; json.dump(tomllib.load(sys.stdin.buffer), sys.stdout)' < benchmarks/manifest.toml > "$output/workloads.json"
test "$(pkg-config --modversion libpcre2-8)" = "$(jq -er '.workloads[] | select(.name == "regex-redux") | .pkg_config_versions["libpcre2-8"]' "$output/workloads.json")"
# Exercise direct mlf-ncg object emission before spending time on the benchmark driver.
"$candidate" --emit-object --object "$output/candidate-smoke.o" examples/io-hello.emlf
test -s "$output/candidate-smoke.o"
cp .mlf-build/shared-candidate/manifest.json "$output/candidate-manifest.json"
cp .github/macos-dependencies.env "$output/toolchain.env"
sw_vers > "$output/os.txt"
uname -a >> "$output/os.txt"
sysctl -n hw.model hw.ncpu hw.memsize > "$output/hardware.txt"
"$clang" --version > "$output/clang.txt"
# Each helper is built by the final native manager and final native compiler.
# Candidate MLF emits native objects directly via mlf-ncg and links with the
# generic prestarted ld64.lld transport; C always invokes real Clang with the
# unchanged manifest flags.
tools/release/time-command.sh "$output/timing" prepare \
  "$manager" --manifest tools/bench/mlf.toml --compiler "$candidate" \
  --runtime "$PWD/runtime/mlf_runtime.c" --backend="$candidate_backend" \
  --build-dir "$output/driver" --timeout 21600 build --target bench --target build-linker
# Build fingerprinted precompiled runtime static libraries (MLF-RUNTIME-LIBS-2)
# and independently time full-runtime cold compilation from source.
tools/release/time-command.sh "$output/timing" runtime-libs \
  "$manager" --clang "$clang" --runtime "$PWD/runtime/mlf_runtime.c" \
  runtime-libs "$output/runtime-libs"
"$output/driver/bin/build-linker" "$clang" "$llvm" "$lld" "$PWD/tools/bench/link-backend.cpp" "$output/linker-helper"
node tools/bench/configure-backend.cjs "$clang" "$llvm/bin/opt" "$lld/bin/ld64.lld" "$output/backend" \
  --prestart-link "$output/linker-helper/mlf-link"
# No workload arguments: the native runner executes every pinned workload, all
# independent correctness sizes and the unchanged measured default inputs.
# Default uses verified MLF-RUNTIME-LIBS-2 precompiled runtime archives; set
# MLF_BENCH_FRESH_RUNTIME=1 for an explicit fresh-source-compile comparison.
# Save failure status only to permit verification/evidence collection, then fail.
status=0
runtime_libs_arg="$output/runtime-libs"
if [ "${MLF_BENCH_FRESH_RUNTIME:-}" = "1" ]; then
  runtime_libs_arg=""
fi
MLF_BENCH_WORKLOAD_BACKEND=mlf-ncg \
  MLF_BENCH_MLF_CLANG="$output/backend/clang-mlf" \
  MLF_BENCH_STREAM_LLVM="" MLF_BENCH_STREAM_LINK=1 \
  MLF_BENCH_RUNTIME_LIBS="$runtime_libs_arg" \
  tools/release/time-command.sh "$output/timing" measurements \
  "$output/driver/bin/bench" "$candidate" "$output/results" 7 "$clang" 3 2 \
  > "$output/benchmark.log" 2>&1 || status=$?
cat "$output/benchmark.log"
# Even a failed benchmark must not mutate any selected tool or source input.
tools/release/shared-candidate.sh verify --backend="$candidate_backend"
shasum -a 256 -c "$output/candidate-runtime.sha256"
runtime_mode=$(jq -r '.runtime_mode // "fresh-source-compile"' "$output/results/results.json")
workload_backend=$(jq -r '.workload_backend // ""' "$output/results/results.json")
if [ "$status" -eq 0 ]; then
  jq -n --arg source "$(git rev-parse HEAD)" --arg run "${GITHUB_RUN_ID:-}" \
    --arg runtime_mode "$runtime_mode" \
    --arg candidate_backend "$candidate_backend" \
    --arg workload_backend "$workload_backend" \
    '{complete:true,status:"passed",source:$source,run:$run,candidate_backend:$candidate_backend,workload_backend:$workload_backend,runtime_mode:$runtime_mode,workloads:10,runs:7,limits:{compilation:3,runtime:2}}' > "$output/gate.json.tmp"
else
  jq -n --argjson code "$status" --arg source "$(git rev-parse HEAD)" --arg run "${GITHUB_RUN_ID:-}" \
    --arg runtime_mode "$runtime_mode" \
    --arg candidate_backend "$candidate_backend" \
    --arg workload_backend "$workload_backend" \
    '{complete:false,status:"failed",exit_code:$code,source:$source,run:$run,candidate_backend:$candidate_backend,workload_backend:$workload_backend,runtime_mode:$runtime_mode,workloads:10,runs:7,limits:{compilation:3,runtime:2}}' > "$output/gate.json.tmp"
fi
node tools/release/verify-benchmarks.mjs --gate "$output/gate.json.tmp" \
  "$output/results/results.json" benchmarks/manifest.toml \
  "$candidate" "$clang" "$output/backend" "$output/linker-helper"
test "$status" -eq 0
mv -f "$output/gate.json.tmp" "$output/gate.json"
