#!/usr/bin/env bash
set -euo pipefail
cd -- "$(dirname -- "$0")/../.."
backend_set=false
backend=${MLF_BACKEND:-llvm}
group=
positionals=0
invalid_arg=
while [ "$#" -gt 0 ]; do
  case "$1" in
    --backend=*)
      if $backend_set; then invalid_arg='Duplicate --backend.'; break; fi
      backend=${1#--backend=}
      backend_set=true
      shift
      ;;
    --backend)
      if $backend_set; then invalid_arg='Duplicate --backend.'; break; fi
      if [ "$#" -lt 2 ]; then invalid_arg='Missing value for --backend.'; break; fi
      backend=$2
      backend_set=true
      shift 2
      ;;
    --*)
      invalid_arg="Unknown option: $1"
      break
      ;;
    *)
      positionals=$((positionals + 1))
      if [ "$positionals" -eq 1 ]; then group=$1; fi
      shift
      ;;
  esac
done
if [ -z "$group" ]; then group=smoke; fi
# Invalidate rerun evidence before argument checks or native environment setup.
# Whitelist groups before using their names in an output path.
case "$group" in
  source-smoke|pr-smoke|extended-pr-smoke)
    mkdir -p ".mlf-build/$group"
    printf '{"complete":false}\n' > ".mlf-build/$group/result.json"
    ;;
esac
if [ -n "$invalid_arg" ]; then printf '%s\n' "$invalid_arg" >&2; exit 2; fi
test "$positionals" -le 1 || { printf '%s\n' 'Expected one test group.' >&2; exit 2; }
case "$backend" in
  llvm|mlf-ncg) ;;
  *) printf 'Unsupported backend: %s\n' "$backend" >&2; exit 2 ;;
esac
case "$group" in
  source-smoke|extended-pr-smoke)
    if [ "$backend" = mlf-ncg ]; then
      printf '%s does not support --backend=mlf-ncg.\n' "$group" >&2
      exit 2
    fi
    ;;
esac
backend_args=()
if $backend_set || [ "$backend" != llvm ]; then
  backend_args=("--backend=$backend")
fi
if $backend_set || [ -n "${MLF_BACKEND+x}" ]; then
  export MLF_BACKEND="$backend"
fi
case "$group" in smoke|source-smoke|pr-smoke|extended-pr-smoke|unit|packages|self-host|parity|backends|backends-shard-1|backends-shard-2|backends-shard-3|backends-shard-4|port|port-prepare-StateTypes|port-prepare-SolverReuse|port-prepare-InferenceConformance|port-prepare-other) ;; *) exit 2 ;; esac
if [ "$group" = self-host ] && [ "${MLF_TEST_SUITE:-}" != self-host-native ]; then
  if [ "${#backend_args[@]}" -gt 0 ]; then
    exec python3 -B tools/testing/run.py self-host-native -- "${backend_args[@]}"
  else
    exec python3 -B tools/testing/run.py self-host-native
  fi
fi
test -z "${MLF_TEST_RUNTIME_PROFILE:-}" || test "$MLF_TEST_RUNTIME_PROFILE" = compact-gc || exit 2
evidence_group=$group
if [ -n "${MLF_SOURCE_SMOKE_RUNNER:-}" ]; then
  printf '%s\n' 'The direct GHC source-smoke route is separate from native CI; invoke tools/release/source-smoke.sh directly.' >&2
  exit 2
fi
if [ -f shared-sources.json ] && [ -n "${MLF_COMPILER:-}" ]; then
  identity=$("$MLF_COMPILER" --implementation-identity 2>/dev/null) || identity=
  if [ "$identity" = 'MLF/shared-haskell-v1 GHC' ]; then
    printf '%s\n' 'Native CI requires a native MLF compiler; the GHC source-smoke route is separately labeled.' >&2
    exit 2
  fi
fi
if [ "$group" = source-smoke ]; then
  # Interpreting sources does not build native code or discover development libraries.
  case "$(uname -s):$(uname -m)" in
    Darwin:arm64) ;;
    Linux:x86_64|Linux:aarch64) ulimit -s unlimited ;;
    *) printf '%s\n' 'Unsupported native test host.' >&2; exit 2 ;;
  esac
else
  . tools/release/native-environment.sh
  . tools/release/qualification-jobs.sh
fi
if [ "$group" = packages ]; then
  command -v llvm-profdata >/dev/null || {
    printf '%s\n' 'Package PGO tests require llvm-profdata from the matching LLVM installation on PATH.' >&2
    exit 2
  }
  llvm-profdata --version
fi
case "$group" in
  unit|packages|self-host|parity|backends|backends-shard-1|backends-shard-2|backends-shard-3|backends-shard-4|port|port-prepare-*)
    case "$(uname -s)" in
      Darwin) host_memory_bytes=$(sysctl -n hw.memsize 2>/dev/null || printf 0) ;;
      Linux) host_memory_bytes=$(awk '/^MemTotal:/ {printf "%.0f\n", $2 * 1024}' /proc/meminfo 2>/dev/null || printf 0) ;;
      *) host_memory_bytes=0 ;;
    esac
    # Small CI hosts (<= 8 GiB, e.g. hosted macos-26) swap-thrash under workflow-level
    # GC_FREE_SPACE_DIVISOR=1 during heavy native compiler preparation and backend runs.
    # For port-prepare-*, divisor 4 triggers excessive stop-the-world GC on StateTypes
    # and InferenceConformance (>6h timeout). Divisor 2 keeps peak RSS at 4.16-4.19 GiB
    # (~46 min without paging on 23.5 GiB Linux; on 7 GiB hosted macos-26, compression/
    # paging stretches StateTypes to 4h11m51s and InferenceConformance to 5h02m45s,
    # with SolverReuse at 21m11s and other at 51m25s, all passing within the 6h limit).
    # preparePortTarget (tests/Tests/CompilerTests.hs) hashes GC_FREE_SPACE_DIVISOR into
    # its cache key, so `port` must share divisor 2 with `port-prepare-*` to hit all 25
    # imported prepared targets instead of rebuilding them from scratch.
    if [ "${host_memory_bytes:-0}" -gt 0 ] && [ "${host_memory_bytes:-0}" -le 8589934592 ]; then
      case "$group" in
        port|port-prepare-*) export GC_FREE_SPACE_DIVISOR=2 ;;
        *) export GC_FREE_SPACE_DIVISOR=4 ;;
      esac
    fi
    ;;
esac
if [[ "$group" = port || "$group" = port-prepare-* || "$group" = backends || "$group" = backends-shard-* ]]; then
  matrix_memory_bytes=$host_memory_bytes
  if [ -z "${MLF_TEST_MATRIX_GC_DIVISOR:-}" ]; then
    # Native compiler workloads may need a larger collector allowance, before
    # accounting for its parent test process and the OS. Small CI hosts trade
    # extra collection work for a measured peak near 3.4 GB with divisor 4 on
    # backends*, and near 4.2 GiB with divisor 2 on port/port-prepare-* (which
    # must match so `port` reuses all 25 prepared targets via shared-port.sh).
    if [ "${matrix_memory_bytes:-0}" -gt 0 ] && [ "$matrix_memory_bytes" -le 8589934592 ]; then
      case "$group" in
        port|port-prepare-*) export MLF_TEST_MATRIX_GC_DIVISOR=2 ;;
        *) export MLF_TEST_MATRIX_GC_DIVISOR=4 ;;
      esac
    else
      export MLF_TEST_MATRIX_GC_DIVISOR=1
    fi
  fi
  case "$MLF_TEST_MATRIX_GC_DIVISOR" in 1|2|4) ;; *) exit 2 ;; esac
  if [[ "$group" = port || "$group" = port-prepare-* ]]; then
    printf 'Port matrix host memory: %s bytes; GC free-space divisor: %s\n' "$matrix_memory_bytes" "$MLF_TEST_MATRIX_GC_DIVISOR"
  else
    printf 'Backends matrix host memory: %s bytes; GC free-space divisor: %s\n' "$matrix_memory_bytes" "$MLF_TEST_MATRIX_GC_DIVISOR"
  fi
fi
# Semantic smoke authenticates its direct GHC producer before exercising the CLI.
if [[ "$group" = pr-smoke || "$group" = extended-pr-smoke || "$group" = source-smoke ]] &&
   [ -f shared-sources.json ] &&
   [ -z "${MLF_COMPILER:-}" ] && [ -z "${MLF_PACKAGE_MANAGER:-}" ]; then
  if [ "$group" = pr-smoke ]; then
    exec "tools/release/$group.sh" ${backend_args[@]+"${backend_args[@]}"}
  else
    exec "tools/release/$group.sh"
  fi
fi
mkdir -p .mlf-build/forbidden-tools
for command_name in ghc ghc-pkg runghc runhaskell cabal python python3; do
  cat > ".mlf-build/forbidden-tools/$command_name" <<'SH'
#!/bin/sh
printf 'Forbidden build dependency: %s\n' "$0" >&2
exit 97
SH
  chmod 755 ".mlf-build/forbidden-tools/$command_name"
done
export PATH="$PWD/.mlf-build/forbidden-tools:$PATH"
if [ "$group" = source-smoke ] || [ "$group" = pr-smoke ] || [ "$group" = extended-pr-smoke ]; then
  if [ "$group" = pr-smoke ]; then
    "tools/release/$group.sh" ${backend_args[@]+"${backend_args[@]}"}
  else
    "tools/release/$group.sh"
  fi
elif [ "$group" = smoke ]; then
  "$MLF_COMPILER" --type --expr '\x -> x'
  ./mlfpkg --compiler "$MLF_COMPILER" --runtime "$PWD/runtime/mlf_runtime.c" --manifest examples/packages/mlf.toml --timeout 21600 ${backend_args[@]+"${backend_args[@]}"} test
else
  case "$group" in unit|packages|self-host|parity|backends|backends-shard-1|backends-shard-2|backends-shard-3|backends-shard-4|port|port-prepare-*) ;; *) exit 2 ;; esac
  # Native test commands retain their primary logs for the release evidence.
  # Follow those same files while tests run so CI also shows suite progress.
  mkdir -p .mlf-build/tests ".mlf-build/compiler-tests/$evidence_group"
  logs=(".mlf-build/tests/$group.log")
  case "$group" in
    unit) suites='core core-crates core-solver core-language core-modules figure12 harness test-framework regex' ;;
    packages) suites='build-runner packages' ;;
    backends|backends-shard-*|port) suites='compact-gc' ;;
    *) suites='' ;;
  esac
  for suite in $suites; do logs+=(".mlf-build/compiler-tests/$evidence_group/$suite.log"); done
  touch "${logs[@]}"
  tail -n +1 -f "${logs[@]}" &
  log_pid=$!
  finish_logs() {
    status=$?
    trap - EXIT
    kill "$log_pid" 2>/dev/null || true
    wait "$log_pid" 2>/dev/null || true
    if [ "$status" -ne 0 ] && [ "$group" = unit ]; then
      verif=".mlf-build/compiler-tests/$evidence_group/verification.json"
      passed_suites=""
      failed_suites=""
      masked_suites=""
      for s in regex harness test-framework core-crates core-solver core-language core-modules core figure12; do
        if [ -f "$verif" ] && command -v jq >/dev/null 2>&1 && jq -e --arg s "$s" '.suites[$s] != null' "$verif" >/dev/null 2>&1; then
          passed_suites="$passed_suites $s"
        elif [ -s ".mlf-build/compiler-tests/$evidence_group/$s.log" ]; then
          failed_suites="$failed_suites $s"
        else
          masked_suites="$masked_suites $s"
        fi
      done
      printf '=== unit fail-fast suite summary (exit=%s) ===\n' "$status" >&2
      printf '  verified_passed:%s\n' "${passed_suites:- (none)}" >&2
      printf '  failed_or_incomplete:%s\n' "${failed_suites:- (none)}" >&2
      printf '  not_executed_masked:%s\n' "${masked_suites:- (none)}" >&2
    fi
    exit "$status"
  }
  trap finish_logs EXIT
  verif="$PWD/.mlf-build/compiler-tests/$evidence_group/verification.json"
  check_verification_backend() {
    if [ "$backend" = mlf-ncg ]; then
      if [ ! -f "$verif" ] || ! command -v jq >/dev/null 2>&1 || ! jq -e '.backend == "mlf-ncg"' "$verif" >/dev/null; then
        printf 'Expected mlf-ncg backend in %s\n' "$verif" >&2
        exit 1
      fi
    elif [ -f "$verif" ] && command -v jq >/dev/null 2>&1; then
      if ! jq -e '(.backend // "llvm") == "llvm"' "$verif" >/dev/null; then
        printf 'Expected llvm backend in %s\n' "$verif" >&2
        exit 1
      fi
    fi
  }
  if [ "${MLF_CI_SHARED_CANDIDATE:-0}" = 1 ]; then
    tools/release/shared-candidate.sh verify --backend="$backend"
    ./mlfpkg --locked plan > .mlf-build/tests/source-plan.json
    # Only the authenticated final-compiler runner is reused. Every campaign
    # still executes here, producing a fresh source-bound verification report.
    "$PWD/.mlf-build/bin/compiler-tests" "$group" ${backend_args[@]+"${backend_args[@]}"} \
      --manager "$MLF_PACKAGE_MANAGER" --compiler "$MLF_COMPILER" \
      --build-dir "$PWD/.mlf-build/compiler-tests/$evidence_group" \
      --cache-dir "$PWD/.mlf-build/cache" > ".mlf-build/tests/$group.log" 2>&1
    check_verification_backend
    tools/release/shared-candidate.sh verify --backend="$backend"
  elif [ "$backend" = mlf-ncg ]; then
    ./mlfpkg --runtime "$PWD/runtime/mlf_runtime.c" --timeout 21600 --locked --backend=mlf-ncg \
      build --target emlf --target mlfpkg --target compiler-tests
    "$PWD/.mlf-build/bin/compiler-tests" "$group" --backend=mlf-ncg \
      --manager "$PWD/.mlf-build/bin/mlfpkg" --compiler "$PWD/.mlf-build/bin/emlf" \
      --build-dir "$PWD/.mlf-build/compiler-tests/$evidence_group" \
      --cache-dir "$PWD/.mlf-build/cache" > ".mlf-build/tests/$group.log" 2>&1
    check_verification_backend
  else
    ./mlfpkg --runtime "$PWD/runtime/mlf_runtime.c" --timeout 21600 --locked ${backend_args[@]+"${backend_args[@]}"} test --target "$group"
    check_verification_backend
  fi
fi
