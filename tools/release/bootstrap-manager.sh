#!/usr/bin/env bash
# Prepare the checkout manager from either an explicit native pair or current source.
set -euo pipefail
root=$(cd -- "$(dirname -- "$0")/../.." && pwd)
cd "$root"
usage='Usage: bootstrap-manager.sh [--backend=llvm|mlf-ncg] FRESH_BUILD_DIRECTORY'
backend=llvm
seen_backend=0
while [ "$#" -gt 0 ]; do
  case "$1" in
    --backend=*)
      if [ "$seen_backend" -eq 1 ]; then
        echo 'Duplicate --backend option.' >&2
        exit 2
      fi
      backend=${1#--backend=}
      case "$backend" in
        llvm|mlf-ncg) ;;
        *) echo "Invalid --backend value: $backend" >&2; exit 2 ;;
      esac
      seen_backend=1
      shift
      ;;
    --)
      shift
      break
      ;;
    -*)
      echo "$usage" >&2
      exit 2
      ;;
    *)
      break
      ;;
  esac
done
test "$#" -eq 1 && test -n "$1" || { echo "$usage" >&2; exit 2; }
build=$1
test ! -e "$build" || { printf 'Use a fresh manager bootstrap directory: %s\n' "$build" >&2; exit 2; }
backend_args=()
if [ "$backend" = mlf-ncg ]; then
  case "$(uname -s):$(uname -m)" in
    Darwin:arm64|Linux:x86_64|Linux:aarch64) ;;
    *)
      echo 'mlf-ncg bootstrap requires Darwin arm64, Linux x86_64, or Linux aarch64.' >&2
      exit 2
      ;;
  esac
  backend_args=(--backend=mlf-ncg)
fi
if [ -z "${MLF_COMPILER:-}" ] && [ -z "${MLF_PACKAGE_MANAGER:-}" ]; then
  python3 -B tools/shared/build_native_seed.py ${backend_args[@]+"${backend_args[@]}"} "$build"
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
  --clang "$clang" --runtime "$root/runtime/mlf_runtime.c" \
  ${backend_args[@]+"${backend_args[@]}"} --timeout 21600 \
  --locked --build-dir "$build" build --target mlfpkg
trace_file=
cleanup() { if [ -n "$trace_file" ]; then rm -f "$trace_file"; fi; }
trap cleanup EXIT
if [ "$backend" = mlf-ncg ]; then
  jq -e '.complete == true and .implementation == "MLF" and .toolchain.backend == "mlf-ncg"' "$build/build-report.json" >/dev/null
  trace_file=$(mktemp "${TMPDIR:-/tmp}/mlf-object-trace.XXXXXXXX")
  python3 -B - "$root" "$build" "$compiler" "$clang" "$trace_file" "$(uname -s)" "$(uname -m)" <<'PY'
import importlib.util
import json
from pathlib import Path
import shutil
import sys

root = Path(sys.argv[1])
build = Path(sys.argv[2])
expected_compiler = shutil.which(sys.argv[3]) or sys.argv[3]
expected_clang = shutil.which(sys.argv[4]) or sys.argv[4]
out_path = Path(sys.argv[5])
sys_name = sys.argv[6]
mach_name = sys.argv[7]

spec = importlib.util.spec_from_file_location("arm64_audit", root / "tools/shared/arm64_audit.py")
arm64_audit = importlib.util.module_from_spec(spec)
spec.loader.exec_module(arm64_audit)

expected_target = arm64_audit.host_target(sys_name, mach_name)
if expected_target is None:
    raise ValueError(f"unsupported mlf-ncg host: {sys_name}:{mach_name}")
report = json.loads((build / "build-report.json").read_text())
tc = report["toolchain"]
compiler_path = tc["compiler"]["path"]
clang_path = tc["clang"]["path"]
if Path(compiler_path).resolve() != Path(expected_compiler).resolve():
    raise ValueError(f"report compiler mismatch: {compiler_path} != {expected_compiler}")
if Path(clang_path).resolve() != Path(expected_clang).resolve():
    raise ValueError(f"report clang mismatch: {clang_path} != {expected_clang}")
libraries = sum(j["kind"] == "library" for s in report["scheduler"] for j in s["jobs"])
trace = arm64_audit.pack_trace(
    report,
    compiler_path,
    clang_path,
    str(root / "runtime/mlf_runtime.c"),
    libraries=libraries,
    programs=1,
    target=expected_target,
)
out_path.write_text(json.dumps(trace) + "\n")
PY
else
  jq -e '.complete == true and .implementation == "MLF" and ((.toolchain.backend // "llvm") != "mlf-ncg")' "$build/build-report.json" >/dev/null
fi
manager_identity=$("$build/bin/mlfpkg" --implementation-identity) || manager_identity=
if [ "$manager_identity" != "$identity" ]; then
  echo 'Produced manager does not identify as native-MLF.' >&2
  exit 2
fi
tools/release/ensure-build-runner.sh "$build/bin" "$clang"
sha256() { if command -v sha256sum >/dev/null 2>&1; then sha256sum "$1"; else shasum -a 256 "$1"; fi | awk '{print $1}'; }
if [ -n "$trace_file" ]; then
  jq -n --arg backend "$backend" --arg compiler "$compiler" --arg compiler_hash "$(sha256 "$compiler")" \
    --arg manager_hash "$(sha256 "$manager")" --arg output_hash "$(sha256 "$build/bin/mlfpkg")" \
    --arg runner_hash "$(sha256 "$build/bin/mlf-build-runner")" --arg report "$(sha256 "$build/build-report.json")" \
    --slurpfile trace "$trace_file" \
    '{complete:true,route:"shared-aware-native",backend:$backend,compiler:$compiler,compiler_sha256:$compiler_hash,
      seed_manager_sha256:$manager_hash,manager_sha256:$output_hash,build_runner_sha256:$runner_hash,
      build_runner_protocol:1,build_report_sha256:$report,object_trace:$trace[0]}' > "$build/bootstrap.json"
else
  jq -n --arg backend "$backend" --arg compiler "$compiler" --arg compiler_hash "$(sha256 "$compiler")" \
    --arg manager_hash "$(sha256 "$manager")" --arg output_hash "$(sha256 "$build/bin/mlfpkg")" \
    --arg runner_hash "$(sha256 "$build/bin/mlf-build-runner")" --arg report "$(sha256 "$build/build-report.json")" \
    '{complete:true,route:"shared-aware-native",backend:$backend,compiler:$compiler,compiler_sha256:$compiler_hash,
      seed_manager_sha256:$manager_hash,manager_sha256:$output_hash,build_runner_sha256:$runner_hash,
      build_runner_protocol:1,build_report_sha256:$report}' > "$build/bootstrap.json"
fi
printf '%s\n' "$compiler" > "$build/compiler.path"
printf '%s\n' "$build/bin/mlfpkg" > "$build/manager.path"
cat "$build/manager.path"
