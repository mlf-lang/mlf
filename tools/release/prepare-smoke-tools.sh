# Source with the fresh smoke directory and requested executable targets.
# A previously built GHC producer can be reused through MLF_GHC_BUILD_DIR.
prepare_smoke_tools() {
  local directory=$1
  shift
  if [ -z "${MLF_COMPILER:-}" ] && [ -z "${MLF_PACKAGE_MANAGER:-}" ]; then
    python3 -B tools/shared/build_native_seed.py --hosted-only "$directory/hosted"
    producer_report="$directory/hosted/bootstrap.json"
    producer_identity='MLF/shared-haskell-v1 GHC'
    compiler=$(jq -er '.stage0.tools.emlf.path' "$producer_report")
    manager=$(jq -er '.stage0.tools.mlfpkg.path' "$producer_report")
    runner=$(jq -er '.stage0.tools["compiler-tests"].path' "$producer_report")
    MLF_BUILD_RUNNER=$(jq -er '.stage0.runner.path' "$producer_report")
  else
    tools/release/bootstrap-manager.sh "$directory/manager-bootstrap" 2>&1 | tee "$directory/manager-bootstrap.log"
    local seed_compiler target expected
    local targets=()
    seed_compiler=$(cat "$directory/manager-bootstrap/compiler.path")
    for target in "$@"; do targets+=(--target "$target"); done
    "$directory/manager-bootstrap/bin/mlfpkg" --compiler "$seed_compiler" --runtime "$PWD/runtime/mlf_runtime.c" \
      --jobs 2 --timeout 21600 --locked --build-dir "$directory/candidate" build "${targets[@]}" 2>&1 | tee "$directory/build.log"
    producer_report="$directory/candidate/build-report.json"
    producer_identity='MLF/shared-haskell-v1 native-MLF'
    expected=$(printf 'executable mlf-compiler:%s\n' "$@" | jq -Rs 'split("\n") | map(select(length > 0)) | sort')
    jq -e --argjson expected "$expected" '
      .complete == true and .implementation == "MLF" and
      ([.builds[].kind | select(startswith("executable mlf-compiler:"))] | sort) == $expected
    ' "$producer_report" >/dev/null
    tools/release/ensure-build-runner.sh "$directory/candidate/bin"
    compiler="$directory/candidate/bin/emlf"
    manager="$directory/candidate/bin/mlfpkg"
    runner="$directory/candidate/bin/compiler-tests"
    MLF_BUILD_RUNNER="$directory/candidate/bin/mlf-build-runner"
    for target in "$compiler" "$manager"; do
      local actual
      actual=$("$target" --implementation-identity)
      test "$actual" = "$producer_identity"
    done
  fi
  export MLF_BUILD_RUNNER
}
