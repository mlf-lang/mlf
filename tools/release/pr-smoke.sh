#!/usr/bin/env bash
# Build only the checkout tools, then exercise their public CLI directly.
set -euo pipefail
cd -- "$(dirname -- "$0")/../.."
build="$PWD/.mlf-build/pr-smoke"
mkdir -p "$build"
printf '{"complete":false}\n' > "$build/result.json"
backend_set=false
backend=${MLF_BACKEND:-llvm}
while [ "$#" -gt 0 ]; do
  case "$1" in
    --backend=*)
      if $backend_set; then printf '%s\n' 'Duplicate --backend.' >&2; exit 1; fi
      backend=${1#--backend=}
      backend_set=true
      shift
      ;;
    --backend)
      if $backend_set || [ "$#" -lt 2 ]; then printf '%s\n' 'Invalid --backend option.' >&2; exit 1; fi
      backend=$2
      backend_set=true
      shift 2
      ;;
    *) exit 1 ;;
  esac
done
case "$backend" in
  llvm|mlf-ncg) ;;
  *) printf 'Unsupported backend: %s\n' "$backend" >&2; exit 1 ;;
esac
if $backend_set || [ -n "${MLF_BACKEND+x}" ]; then
  export MLF_BACKEND="$backend"
fi
backend_args=()
if $backend_set || [ "$backend" != llvm ]; then backend_args=("--backend=$backend"); fi
started=$SECONDS
. tools/release/prepare-smoke-tools.sh
prepare_smoke_tools "$build" emlf mlfpkg
build_seconds=$((SECONDS - started))
sha256() { shasum -a 256 "$1" | awk '{print $1}'; }
compiler_sha256=$(sha256 "$compiler")
manager_sha256=$(sha256 "$manager")
build_runner_sha256=$(sha256 "$MLF_BUILD_RUNNER")
# No extra compiler generation, test executable, or backend drivers are built.
tools/release/pr-smoke-cli.sh ${backend_args[@]+"${backend_args[@]}"} "$compiler" "$build/cli" 2>&1 | tee "$build/cli.log"
tools/release/pr-smoke-packages.sh ${backend_args[@]+"${backend_args[@]}"} "$compiler" "$manager" "$build/packages" 2>&1 | tee "$build/packages.log"
jq -e --arg compiler "$compiler_sha256" --arg backend "$backend" '
  .complete == true and .compiler_sha256 == $compiler and .cases == 8 and
  .accepted == 2 and .rejected == 2 and .runtime == 3 and .invalid_target == 1 and
  .backends == ["interpreter",$backend]
' "$build/cli/result.json" >/dev/null
jq -e --arg compiler "$compiler_sha256" --arg manager "$manager_sha256" \
  --arg runner "$build_runner_sha256" --arg backend "$backend" '
  .complete == true and .compiler_sha256 == $compiler and .manager_sha256 == $manager and
  .build_runner_sha256 == $runner and .build_runner_protocol == 1 and .jobs == 2 and
  .cases == 3 and .backends == ["interpreter",$backend]
' "$build/packages/result.json" >/dev/null
test "$(sha256 "$compiler")" = "$compiler_sha256"
test "$(sha256 "$manager")" = "$manager_sha256"
test "$(sha256 "$MLF_BUILD_RUNNER")" = "$build_runner_sha256"
if [ "$producer_identity" = 'MLF/shared-haskell-v1 GHC' ]; then
  build_report_sha256=$(jq -er '.stage0.receipt.sha256' "$producer_report")
else
  build_report_sha256=$(sha256 "$producer_report")
fi
jq -n --arg producer "$producer_identity" --arg producer_sha256 "$(sha256 "$producer_report")" \
  --arg commit "$(git rev-parse HEAD)" --argjson build_seconds "$build_seconds" \
  --argjson total_seconds "$((SECONDS - started))" \
  --arg compiler_sha256 "$compiler_sha256" --arg manager_sha256 "$manager_sha256" \
  --arg build_runner_sha256 "$build_runner_sha256" \
  --arg build_report_sha256 "$build_report_sha256" \
  --arg cli_sha256 "$(sha256 "$build/cli/result.json")" \
  --arg packages_sha256 "$(sha256 "$build/packages/result.json")" \
  '{complete:true,producer:$producer,producer_receipt_sha256:$producer_sha256,commit:$commit,build_seconds:$build_seconds,total_seconds:$total_seconds,
    compiler_sha256:$compiler_sha256,manager_sha256:$manager_sha256,
    build_runner_sha256:$build_runner_sha256,build_runner_protocol:1,
    build_report_sha256:$build_report_sha256,cli_sha256:$cli_sha256,packages_sha256:$packages_sha256}' > "$build/result.json"
cat "$build/result.json"
