#!/usr/bin/env bash
# Unified controls for source-smoke, native-ci smoke receipts, diagnostics, and CLI watchdogs.
set -euo pipefail
. "$(dirname -- "$0")/test-events.sh" release-source-smoke-controls
scripts=$(cd -- "$(dirname -- "$0")" && pwd)
root=$(cd -- "$scripts/../.." && pwd)

all_ids=()
for group in source-smoke pr-smoke extended-pr-smoke; do
  for sub in wrapper-args runtime-profile native-environment direct-args missing-seed; do
    all_ids+=("release/source-smoke-controls/receipts/$group/$sub")
  done
done
all_ids+=(
  "release/source-smoke-controls/receipts/no-native-dependencies"
  "release/source-smoke-controls/direct/authenticated"
  "release/source-smoke-controls/direct/incomplete"
  "release/source-smoke-controls/direct/source-path"
  "release/source-smoke-controls/direct/runner-hash"
  "release/source-smoke-controls/direct/missing-host-inputs"
  "release/source-smoke-controls/direct/missing-flags"
  "release/source-smoke-controls/direct/changed-source"
  "release/source-smoke-controls/direct/native-route"
  "release/source-smoke-controls/diagnostics/success"
  "release/source-smoke-controls/diagnostics/timeout"
  "release/source-smoke-controls/diagnostics/progress"
  "release/source-smoke-controls/diagnostics/telemetry"
  "release/source-smoke-controls/cli-watchdog/initial"
  "release/source-smoke-controls/cli-watchdog/grace"
)

release_plan "${1:-}" "${all_ids[@]}"

# 1. Smoke receipt invalidation and forbidden-tool guards
if release_group_selected "release/source-smoke-controls/receipts/"; then
  (
    scratch=$(mktemp -d)
    trap 'rm -rf -- "$scratch"' EXIT
    checkout="$scratch/checkout with spaces"
    mkdir -p "$scratch/bin" "$checkout/tools/release"
    for script in native-ci native-environment source-smoke pr-smoke extended-pr-smoke bootstrap-manager prepare-smoke-tools; do
      cp "$scripts/$script.sh" "$checkout/tools/release/"
    done
    export TEST_SMOKE_HOST=unsupported
    cat > "$scratch/bin/uname" <<'SH'
#!/usr/bin/env bash
if [ "$TEST_SMOKE_HOST" = macos ]; then
  case "$1" in -s) printf 'Darwin\n' ;; -m) printf 'arm64\n' ;; *) exit 99 ;; esac
else
  printf '%s\n' UnsupportedSmokeReceiptTestHost
fi
SH
    chmod +x "$scratch/bin/uname"
    export PATH="$scratch/bin:$PATH"
    unset MLF_COMPILER MLF_PACKAGE_MANAGER MLF_TEST_RUNTIME_PROFILE

    expect_invalidated() {
      local identity="release/source-smoke-controls/receipts/$1" label=$2 receipt=$3 expected_status=$4 diagnostic=$5 status=0
      shift 5
      release_selected "$identity" || return 0
      release_begin "$identity"
      mkdir -p "$(dirname -- "$receipt")"
      printf '{"complete":true}\n' > "$receipt"
      "$@" > "$scratch/failure.log" 2>&1 || status=$?
      if [ "$status" -ne "$expected_status" ]; then
        printf '%s returned %s; expected %s.\n' "$label" "$status" "$expected_status" >&2
        cat "$scratch/failure.log" >&2
        false
      fi
      if [ -n "$diagnostic" ]; then
        grep -Fq -- "$diagnostic" "$scratch/failure.log"
      else
        test ! -s "$scratch/failure.log"
      fi
      jq -e '.complete == false' "$receipt" >/dev/null
      release_pass
    }

    for group in source-smoke pr-smoke extended-pr-smoke; do
      receipt="$checkout/.mlf-build/$group/result.json"
      wrapper="$checkout/tools/release/native-ci.sh"
      helper="$checkout/tools/release/$group.sh"
      expect_invalidated "$group/wrapper-args" "$group wrapper arguments" "$receipt" 2 'Expected one test group.' \
        "$wrapper" "$group" unexpected
      expect_invalidated "$group/runtime-profile" "$group runtime profile" "$receipt" 2 '' \
        env MLF_TEST_RUNTIME_PROFILE=invalid "$wrapper" "$group"
      expect_invalidated "$group/native-environment" "$group native environment" "$receipt" 2 'Unsupported native test host.' \
        "$wrapper" "$group"
      expect_invalidated "$group/direct-args" "$group direct arguments" "$receipt" 1 '' \
        "$helper" unexpected
      expect_invalidated "$group/missing-seed" "$group missing compiler with explicit manager" "$receipt" 1 'verified native seed compiler required' \
        env MLF_PACKAGE_MANAGER="$scratch/explicit-manager" "$helper"
    done

    if release_selected "release/source-smoke-controls/receipts/no-native-dependencies"; then
      export TEST_SMOKE_HOST=macos TEST_SMOKE_DEPENDENCIES="$scratch/dependencies.log"
      for command in brew pkg-config; do
        cat > "$scratch/bin/$command" <<'SH'
#!/usr/bin/env bash
printf '%s\n' "$0 $*" >> "$TEST_SMOKE_DEPENDENCIES"
exit 99
SH
        chmod +x "$scratch/bin/$command"
      done
      cat > "$checkout/tools/release/source-smoke.sh" <<'SH'
#!/usr/bin/env bash
set -euo pipefail
test "$#" -eq 0
jq -e '.complete == false' .mlf-build/source-smoke/result.json >/dev/null
for command in ghc ghc-pkg runghc runhaskell cabal python python3; do
  status=0
  "$command" > .mlf-build/forbidden.log 2>&1 || status=$?
  test "$status" -eq 97
  grep -Fq 'Forbidden build dependency:' .mlf-build/forbidden.log
done
SH
      release_begin "release/source-smoke-controls/receipts/no-native-dependencies"
      "$checkout/tools/release/native-ci.sh" source-smoke
      test ! -e "$TEST_SMOKE_DEPENDENCIES"
      release_pass
    fi
  )
fi

# 2. Direct source-smoke receipt authentication controls
if release_group_selected "release/source-smoke-controls/direct/"; then
  (
    work=$(mktemp -d "${TMPDIR:-/tmp}/mlf-direct-smoke.XXXXXXXX")
    trap 'rm -rf "$work"' EXIT
    work=$(cd -- "$work" && pwd -P)
    project="$work/project with spaces"
    mkdir -p "$project/tools/release" "$project/tools/shared" "$project/bootstrap" \
      "$project/libraries/example" "$project/tests/shared/Tests" "$project/tests/pr-smoke" "$project/host" "$project/runtime" "$work/bin"
    cp "$root/tools/release/source-smoke.sh" "$root/tools/release/native-ci.sh" "$project/tools/release/"
    for file in libraries/example/Main.hs libraries/example/mlf-package.json tests/PRQuickMain.emlf \
      tests/shared/Tests/IndependentCheck.hs tests/shared/Tests/IndependentType.hs tests/pr-smoke/example \
      host/Adapter.hs tools/shared/build.py; do
      printf 'test source fixture\n' > "$project/$file"
    done
    cat > "$project/shared-sources.json" <<'MANIFEST'
{"source_syntax":"shared-haskell-v1","frontend_semantics":"test/2","builtin_interface":"test/3","primitive_abi":"test/95","modules":[{"module":"Example","path":"libraries/example/Main.hs"}],"host_only":["host/Adapter.hs"]}
MANIFEST
    cat > "$work/bin/git" <<'GIT'
#!/bin/sh
test "$1 $2" = 'rev-parse HEAD'
printf '%040d\n' 0
GIT
    cat > "$work/runner" <<'RUNNER'
#!/bin/sh
set -eu
test "$#" -eq 2
printf 'called\n' >> "$TEST_CALLS"
printf 'target\n' > "$2/polymorphic-let.xmlf"
printf 'target\n' > "$2/impredicative-self-application.xmlf"
cat "$2/expected.log"
RUNNER
    chmod +x "$work/bin/git" "$work/runner"
    export PATH="$work/bin:$PATH" TEST_CALLS="$work/calls"
    export MLF_SOURCE_SMOKE_RUNNER="$work/runner" MLF_SOURCE_SMOKE_RECEIPT="$work/receipt.json"
    sha256() { shasum -a 256 "$1" | awk '{print $1}'; }
    jq -n --arg runner "$work/runner" --arg binary "$(sha256 "$work/runner")" \
      --arg manifest "$(sha256 "$project/shared-sources.json")" \
      --arg source "$project/libraries/example/Main.hs" --arg source_hash "$(sha256 "$project/libraries/example/Main.hs")" \
      --arg host "$project/host/Adapter.hs" --arg host_hash "$(sha256 "$project/host/Adapter.hs")" \
      '{complete:true,typecheck_only:false,producer_host:"GHC",implementation_identity:"MLF/shared-haskell-v1 GHC",ghc:{version:"9.14.1"},optimization:"0",flags:["-fpedantic-bottoms","-fno-state-hack"],source_syntax:"shared-haskell-v1",frontend_semantics:"test/2",builtin_interface:"test/3",primitive_abi:"test/95",manifest_sha256:$manifest,
        shared_inputs:{Example:{path:$source,sha256:$source_hash}},resolved_modules:{Example:{path:$source,sha256:$source_hash}},
        host_inputs:{"host/Adapter.hs":{path:$host,sha256:$host_hash}},outputs:{"source-smoke":{path:$runner,sha256:$binary}}}' > "$MLF_SOURCE_SMOKE_RECEIPT"
    cp "$MLF_SOURCE_SMOKE_RECEIPT" "$work/valid.json"
    mkdir -p "$project/.mlf-build/source-smoke"

    if release_selected "release/source-smoke-controls/direct/authenticated"; then
      release_begin "release/source-smoke-controls/direct/authenticated"
      rm -f "$TEST_CALLS"
      "$project/tools/release/source-smoke.sh" > "$work/success.log" 2>&1
      jq -e '.complete == true and .mode == "direct-GHC-checkout-source" and (.producer_receipt_sha256 | length) == 64' "$project/.mlf-build/source-smoke/result.json" >/dev/null
      test "$(wc -l < "$TEST_CALLS" | tr -d ' ')" -eq 1
      release_pass
    fi

    expect_rejected() {
      local id="release/source-smoke-controls/direct/$1"
      release_selected "$id" || return 0
      release_begin "$id"
      rm -f "$TEST_CALLS"
      local status=0
      printf '{"complete":true}\n' > "$project/.mlf-build/source-smoke/result.json"
      "$project/tools/release/source-smoke.sh" > "$work/rejected.log" 2>&1 || status=$?
      test "$status" -ne 0
      jq -e '.complete == false' "$project/.mlf-build/source-smoke/result.json" >/dev/null
      test ! -e "$TEST_CALLS"
      release_pass
    }

    jq '.complete = false' "$work/valid.json" > "$MLF_SOURCE_SMOKE_RECEIPT"
    expect_rejected incomplete
    jq '.resolved_modules.Example.path = "/wrong/source.hs"' "$work/valid.json" > "$MLF_SOURCE_SMOKE_RECEIPT"
    expect_rejected source-path
    jq '.outputs["source-smoke"].sha256 = ("0" * 64)' "$work/valid.json" > "$MLF_SOURCE_SMOKE_RECEIPT"
    expect_rejected runner-hash
    jq '.host_inputs = {}' "$work/valid.json" > "$MLF_SOURCE_SMOKE_RECEIPT"
    expect_rejected missing-host-inputs
    jq '.flags = []' "$work/valid.json" > "$MLF_SOURCE_SMOKE_RECEIPT"
    expect_rejected missing-flags

    if release_selected "release/source-smoke-controls/direct/changed-source"; then
      cp "$work/valid.json" "$MLF_SOURCE_SMOKE_RECEIPT"
      printf 'stale source\n' >> "$project/libraries/example/Main.hs"
      expect_rejected changed-source
      grep -F 'Stale direct-source input:' "$work/rejected.log" >/dev/null
    fi

    if release_selected "release/source-smoke-controls/direct/native-route"; then
      release_begin "release/source-smoke-controls/direct/native-route"
      status=0
      "$project/tools/release/native-ci.sh" source-smoke > "$work/native.log" 2>&1 || status=$?
      test "$status" -eq 2
      grep -F 'separate from native CI' "$work/native.log" >/dev/null
      release_pass
    fi
  )
fi

# 3. Source-smoke supervision and retained diagnostics
if release_group_selected "release/source-smoke-controls/diagnostics/"; then
  (
    scratch=$(mktemp -d)
    cleanup_diag() {
      if [ -f "$scratch/sleep-pids.log" ]; then
        while read -r pid seconds; do kill "$pid" 2>/dev/null || true; done < "$scratch/sleep-pids.log"
      fi
      if [ -f "$scratch/seed.pid" ]; then kill "$(cat "$scratch/seed.pid")" 2>/dev/null || true; fi
      rm -rf -- "$scratch"
    }
    trap cleanup_diag EXIT
    checkout="$scratch/checkout with spaces"
    mkdir -p "$scratch/bin" "$checkout/tools/release" "$checkout/tools/testing" "$checkout/bootstrap" \
      "$checkout/tests/Tests" "$checkout/tests/pr-smoke" \
      "$checkout/libraries/mlf-foundation/Bootstrap" "$checkout/libraries/mlf-frontend/Bootstrap"
    cp "$scripts/source-smoke.sh" "$checkout/tools/release/"
    cp "$scripts/../testing/compiler-diagnostics.sh" "$checkout/tools/testing/"
    for source in bootstrap/Fake.emlf libraries/mlf-foundation/Bootstrap/Types.emlf libraries/mlf-frontend/Bootstrap/Compiler.emlf \
      libraries/mlf-foundation/mlf-package.json libraries/mlf-frontend/mlf-package.json \
      tests/PRQuickMain.emlf tests/Tests/IndependentCheck.emlf tests/Tests/IndependentType.emlf tests/pr-smoke/fixture; do
      printf 'test fixture\n' > "$checkout/$source"
    done
    export TEST_SMOKE_SCRATCH="$scratch"
    export TEST_SMOKE_REAL_SLEEP TEST_SMOKE_REAL_UNAME TEST_SMOKE_REAL_SYSCTL TEST_SMOKE_REAL_VM_STAT
    TEST_SMOKE_REAL_SLEEP=$(command -v sleep)
    TEST_SMOKE_REAL_UNAME=$(command -v uname)
    TEST_SMOKE_REAL_SYSCTL=$(command -v sysctl || true)
    TEST_SMOKE_REAL_VM_STAT=$(command -v vm_stat || true)
    cat > "$scratch/bin/uname" <<'SH'
#!/usr/bin/env bash
if [ "$TEST_SMOKE_MODE" = telemetry ] && [ "$1" = -s ]; then printf 'Darwin\n'; else exec "$TEST_SMOKE_REAL_UNAME" "$@"; fi
SH
    cat > "$scratch/bin/sysctl" <<'SH'
#!/usr/bin/env bash
if [ "$TEST_SMOKE_MODE" = telemetry ] && [ "$1" = hw.memsize ]; then
  printf 'Injected host telemetry failure.\n' >&2
  exit 1
elif [ "$TEST_SMOKE_MODE" = telemetry ]; then
  printf 'test memory counters: %s\n' "$*"
else
  exec "$TEST_SMOKE_REAL_SYSCTL" "$@"
fi
SH
    cat > "$scratch/bin/vm_stat" <<'SH'
#!/usr/bin/env bash
if [ "$TEST_SMOKE_MODE" = telemetry ]; then
  printf 'Injected memory telemetry failure.\n' >&2
  exit 1
fi
exec "$TEST_SMOKE_REAL_VM_STAT" "$@"
SH
    cat > "$scratch/bin/ps" <<'SH'
#!/usr/bin/env bash
test "$1" = -p && kill -0 "$2" 2>/dev/null || exit 1
printf ' %s 00:00 0:00.00 0.0 1\n' "$2"
SH
    cat > "$scratch/bin/sleep" <<'SH'
#!/usr/bin/env bash
set -euo pipefail
printf '%s %s\n' "$$" "$1" >> "$TEST_SMOKE_SCRATCH/sleep-pids.log"
case "$1" in
  900)
    touch "$TEST_SMOKE_SCRATCH/watchdog.started"
    if [ "$TEST_SMOKE_MODE" = success ] || [ "$TEST_SMOKE_MODE" = telemetry ]; then exec "$TEST_SMOKE_REAL_SLEEP" 60; fi
    exec "$TEST_SMOKE_REAL_SLEEP" 0.5
    ;;
  30) touch "$TEST_SMOKE_SCRATCH/sampler.started"; exec "$TEST_SMOKE_REAL_SLEEP" 60 ;;
  2) touch "$TEST_SMOKE_SCRATCH/grace.started"; exec "$TEST_SMOKE_REAL_SLEEP" 60 ;;
  *) exit 99 ;;
esac
SH
    cat > "$scratch/bin/git" <<'SH'
#!/usr/bin/env bash
test "$#" -eq 2 && test "$1" = rev-parse && test "$2" = HEAD || exit 99
printf '%040d\n' 0
SH
    export MLF_COMPILER="$scratch/bin/seed"
    unset MLF_SOURCE_SMOKE_RUNNER MLF_SOURCE_SMOKE_RECEIPT
    cat > "$MLF_COMPILER" <<'SH'
#!/usr/bin/env bash
set -euo pipefail
output=${!#}
test "$GC_FREE_SPACE_DIVISOR" = 2
checkout="$TEST_SMOKE_SCRATCH/checkout with spaces"
test "$#" -eq 11
test "$1" = -i && test "$2" = "$checkout/tests"
test "$3" = -i && test "$4" = "$checkout/libraries/mlf-foundation"
test "$5" = -i && test "$6" = "$checkout/libraries/mlf-frontend"
test "$7" = --run && test "$8" = "$checkout/tests/PRQuickMain.emlf"
test "$9" = -- && test "${10}" = "$checkout/tests/pr-smoke"
printf '%s\n' "$$" > "$TEST_SMOKE_SCRATCH/seed.pid"
test ! -e "$output/progress.log"
touch "$TEST_SMOKE_SCRATCH/stale-progress-cleared"
if [ "$TEST_SMOKE_MODE" = progress ]; then
  printf 'Checking accepted polymorphic-let\n' > "$output/progress.log"
fi
if [ "$TEST_SMOKE_MODE" = timeout ]; then
  trap 'while [ ! -e "$TEST_SMOKE_SCRATCH/grace.started" ]; do "$TEST_SMOKE_REAL_SLEEP" 0.01; done; exit 143' TERM
  while :; do :; done
fi
if [ "$TEST_SMOKE_MODE" != success ] && [ "$TEST_SMOKE_MODE" != telemetry ]; then exec "$TEST_SMOKE_REAL_SLEEP" 60; fi
while [ ! -e "$TEST_SMOKE_SCRATCH/watchdog.started" ] || [ ! -e "$TEST_SMOKE_SCRATCH/sampler.started" ]; do
  "$TEST_SMOKE_REAL_SLEEP" 0.01
done
printf 'target\n' > "$output/polymorphic-let.xmlf"
printf 'target\n' > "$output/impredicative-self-application.xmlf"
printf 'Completed all five current-source cases\n' > "$output/progress.log"
printf '%s\n' 'dependency Main: source (root input)' >&2
cat "$output/expected.log"
SH
    chmod +x "$scratch/bin/"*
    export PATH="$scratch/bin:$PATH"
    build="$checkout/.mlf-build/source-smoke"
    mkdir -p "$build"
    assert_stopped_diag() {
      local pid=$1
      if kill -0 "$pid" 2>/dev/null; then
        printf 'Source smoke left process %s running.\n' "$pid" >&2
        exit 1
      fi
    }
    cat > "$scratch/interrupt-watchdog.sed" <<'SED'
s/^\(  sleep 2 &\)\(.*\)$/\1\
  while [ ! -e "$TEST_SMOKE_SCRATCH\/grace.started" ]; do :; done\
  \/bin\/sh -c 'kill -TERM "$PPID"'\
 \2/
SED
    for mode in success timeout progress telemetry; do
      id="release/source-smoke-controls/diagnostics/$mode"
      release_selected "$id" || continue
      release_begin "$id"
      export TEST_SMOKE_MODE=$mode
      cp "$scripts/source-smoke.sh" "$checkout/tools/release/source-smoke.sh"
      if [ "$mode" = timeout ]; then
        sed -f "$scratch/interrupt-watchdog.sed" "$scripts/source-smoke.sh" > "$checkout/tools/release/source-smoke.sh"
        grep -Fq '/bin/sh -c' "$checkout/tools/release/source-smoke.sh"
      fi
      rm -f "$scratch/sleep-pids.log" "$scratch/seed.pid" "$scratch/watchdog.started" "$scratch/sampler.started" "$scratch/stale-progress-cleared" "$scratch/grace.started"
      printf '{"complete":true}\n' > "$build/result.json"
      printf 'stale progress\n' > "$build/progress.log"
      printf 'stale timeout\n' > "$build/timed-out.log"
      status=0
      "$checkout/tools/release/source-smoke.sh" > "$scratch/run.log" 2>&1 || status=$?
      test -e "$scratch/stale-progress-cleared"
      test -s "$build/host.log"
      test -s "$build/memory.log"
      seed_pid=$(cat "$scratch/seed.pid")
      grep -Eq "^ *$seed_pid +" "$build/process.log"
      grep -Eq ' 900$' "$scratch/sleep-pids.log"
      grep -Eq ' 30$' "$scratch/sleep-pids.log"
      assert_stopped_diag "$seed_pid"
      while read -r pid seconds; do assert_stopped_diag "$pid"; done < "$scratch/sleep-pids.log"
      if [ "$mode" = success ] || [ "$mode" = telemetry ]; then
        test "$status" -eq 0
        jq -e '.complete == true and .cases == 5 and .gc_free_space_divisor == 2' "$build/result.json" >/dev/null
        test ! -e "$build/timed-out.log"
        cmp "$build/expected.log" "$build/tests.log"
        if [ "$mode" = telemetry ]; then
          grep -Fxq 'Injected host telemetry failure.' "$build/host.log"
          grep -Fxq 'Injected memory telemetry failure.' "$build/memory.log"
        fi
      else
        test "$status" -eq 1
        jq -e '.complete == false' "$build/result.json" >/dev/null
        grep -Fxq 'Current-source smoke exceeded 900 seconds.' "$scratch/run.log"
        if [ "$mode" = progress ]; then
          grep -Fxq 'Checking accepted polymorphic-let' "$scratch/run.log"
        else
          test ! -e "$build/progress.log"
          grep -Fxq 'No harness progress was recorded.' "$scratch/run.log"
        fi
      fi
      release_pass
    done
  )
fi

# 4. PR CLI watchdog sleep cancellation
if release_group_selected "release/source-smoke-controls/cli-watchdog/"; then
  (
    scratch=$(mktemp -d)
    cleanup_cli() {
      if [ -f "$scratch/sleep-pids.log" ]; then
        while read -r pid seconds; do kill "$pid" 2>/dev/null || true; done < "$scratch/sleep-pids.log"
      fi
      if [ -f "$scratch/compiler.pid" ]; then kill "$(cat "$scratch/compiler.pid")" 2>/dev/null || true; fi
      rm -rf -- "$scratch"
    }
    trap cleanup_cli EXIT
    checkout="$scratch/checkout with spaces"
    mkdir -p "$scratch/bin" "$checkout/tools/release" "$checkout/tools/testing"
    cp "$scripts/../testing/compiler-diagnostics.sh" "$checkout/tools/testing/"
    export TEST_CLI_SCRATCH="$scratch"
    export TEST_CLI_REAL_SLEEP
    TEST_CLI_REAL_SLEEP=$(command -v sleep)
    cat > "$scratch/bin/sleep" <<'SH'
#!/usr/bin/env bash
set -euo pipefail
printf '%s %s\n' "$$" "$1" >> "$TEST_CLI_SCRATCH/sleep-pids.log"
case "$1" in
  60)
    touch "$TEST_CLI_SCRATCH/watchdog.started"
    if [ "$TEST_CLI_MODE" = initial ]; then exec "$TEST_CLI_REAL_SLEEP" 30; fi
    exec "$TEST_CLI_REAL_SLEEP" 0.2
    ;;
  2) touch "$TEST_CLI_SCRATCH/grace.started"; exec "$TEST_CLI_REAL_SLEEP" 30 ;;
  *) exit 99 ;;
esac
SH
    cat > "$scratch/bin/compiler" <<'SH'
#!/usr/bin/env bash
set -euo pipefail
printf '%s\n' "$$" > "$TEST_CLI_SCRATCH/compiler.pid"
if [ "$TEST_CLI_MODE" = initial ]; then
  while [ ! -e "$TEST_CLI_SCRATCH/launch-window" ]; do "$TEST_CLI_REAL_SLEEP" 0.01; done
  "$TEST_CLI_REAL_SLEEP" 0.05
  exit 42
fi
trap 'while [ ! -e "$TEST_CLI_SCRATCH/grace.started" ]; do "$TEST_CLI_REAL_SLEEP" 0.01; done; exit 143' TERM
while :; do :; done
SH
    for command in clang pkg-config; do
      printf '#!/usr/bin/env bash\nexit 99\n' > "$scratch/bin/$command"
    done
    chmod +x "$scratch/bin/"*
    export PATH="$scratch/bin:$PATH"
    cat > "$scratch/initial.sed" <<'SED'
s/^\(    sleep "\$timeout_seconds" &\)\(.*\)$/\1\
    while [ ! -e "$TEST_CLI_SCRATCH\/watchdog.started" ]; do :; done\
    touch "$TEST_CLI_SCRATCH\/launch-window"\
    \/bin\/sh -c 'kill -TERM "$PPID"'\
   \2/
SED
    cat > "$scratch/grace.sed" <<'SED'
s/^\(    sleep 2 &\)\(.*\)$/\1\
    while [ ! -e "$TEST_CLI_SCRATCH\/grace.started" ]; do :; done\
    \/bin\/sh -c 'kill -TERM "$PPID"'\
   \2/
SED
    assert_stopped_cli() {
      local pid=$1
      if kill -0 "$pid" 2>/dev/null; then
        printf 'PR CLI smoke left process %s running.\n' "$pid" >&2
        exit 1
      fi
    }
    for mode in initial grace; do
      id="release/source-smoke-controls/cli-watchdog/$mode"
      release_selected "$id" || continue
      release_begin "$id"
      export TEST_CLI_MODE=$mode
      sed -f "$scratch/$mode.sed" "$scripts/pr-smoke-cli.sh" > "$checkout/tools/release/pr-smoke-cli.sh"
      grep -Fq '/bin/sh -c' "$checkout/tools/release/pr-smoke-cli.sh"
      rm -f "$scratch/sleep-pids.log" "$scratch/compiler.pid" "$scratch/watchdog.started" "$scratch/grace.started" "$scratch/launch-window"
      output="$scratch/output with spaces"
      mkdir -p "$output"
      printf '{"complete":true}\n' > "$output/result.json"
      status=0
      "$BASH" "$checkout/tools/release/pr-smoke-cli.sh" "$scratch/bin/compiler" "$output" > "$scratch/run.log" 2>&1 || status=$?
      test "$status" -eq 1
      jq -e '.complete == false' "$output/result.json" >/dev/null
      grep -Eq ' 60$' "$scratch/sleep-pids.log"
      if [ "$mode" = initial ]; then
        test -e "$scratch/launch-window"
        grep -Fq 'polymorphic-let.compile failed' "$scratch/run.log"
      else
        grep -Eq ' 2$' "$scratch/sleep-pids.log"
        grep -Fq 'polymorphic-let.compile timed out' "$scratch/run.log"
      fi
      assert_stopped_cli "$(cat "$scratch/compiler.pid")"
      while read -r pid seconds; do assert_stopped_cli "$pid"; done < "$scratch/sleep-pids.log"
      release_pass
    done
  )
fi
printf 'Source-smoke receipts, direct authentication, diagnostics, and CLI watchdog controls passed.\n'
