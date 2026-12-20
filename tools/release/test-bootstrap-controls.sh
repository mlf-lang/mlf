#!/usr/bin/env bash
# Unified controls for bootstrap dispatch, timed bootstrap, obsolete seed rejection, and manager identity.
set -euo pipefail
. "$(dirname -- "$0")/test-events.sh" release-bootstrap-controls
scripts=$(cd -- "$(dirname -- "$0")" && pwd)
root=$(cd -- "$scripts/../.." && pwd)

all_ids=(
  "release/bootstrap-controls/dispatch/shared-dispatch"
  "release/bootstrap-controls/dispatch/current-async-capabilities"
  "release/bootstrap-controls/dispatch/source-change-and-retry"
  "release/bootstrap-controls/dispatch/released-seed"
  "release/bootstrap-controls/dispatch/producer/native-MLF"
  "release/bootstrap-controls/dispatch/producer/GHC"
  "release/bootstrap-controls/dispatch/legacy-dispatch"
  "release/bootstrap-controls/timed/primitive/success"
  "release/bootstrap-controls/timed/primitive/transition-failed"
  "release/bootstrap-controls/timed/primitive/bad-capability"
  "release/bootstrap-controls/timed/primitive/bad-hash"
  "release/bootstrap-controls/timed/primitive/missing-helper"
  "release/bootstrap-controls/timed/primitive/root-failed"
  "release/bootstrap-controls/timed/primitive/rss"
  "release/bootstrap-controls/timed/shared/success"
  "release/bootstrap-controls/timed/shared/transition-failed"
  "release/bootstrap-controls/timed/shared/missing-compiler"
  "release/bootstrap-controls/timed/shared/nonexecutable-compiler"
  "release/bootstrap-controls/timed/shared/root-failed"
  "release/bootstrap-controls/timed/shared/rss"
  "release/bootstrap-controls/seed/reject-obsolete-explicit-seed"
  "release/bootstrap-controls/manager/reject-GHC"
  "release/bootstrap-controls/manager/reject-unknown"
  "release/bootstrap-controls/manager/actual-ghc"
  "release/bootstrap-controls/manager/reject-nonnative-output"
  "release/bootstrap-controls/manager/accept-native"
)

actual_ghc_manager=
if [ "${1:-}" = --framework-list ]; then
  release_plan --framework-list "${all_ids[@]}"
elif [ "$#" -gt 1 ]; then
  release_plan "$2" "${all_ids[@]}"
else
  actual_ghc_manager=${1:-}
  release_plan "" "${all_ids[@]}"
fi

# 1. Shared bootstrap and package bootstrap dispatch controls
if release_group_selected "release/bootstrap-controls/dispatch/"; then
  (
    work=$(mktemp -d "${TMPDIR:-/tmp}/mlf-shared-launch.XXXXXXXX")
    work=$(cd -- "$work" && pwd -P)
    trap 'rm -rf "$work"' EXIT
    project="$work/project with spaces"
    mkdir -p "$project/scripts" "$project/tools/shared" "$work/bin"
    cp "$root/scripts/bootstrap-async.sh" "$root/scripts/bootstrap-package.sh" "$project/scripts/"
    printf '{}\n' > "$project/shared-sources.json"
    cat > "$project/tools/shared/prepare_current_async.py" <<'CURRENT'
import os
from pathlib import Path
import sys

assert os.environ['MLF_COMPILER'] == os.environ['TEST_COMPILER']
assert os.environ['MLF_PACKAGE_MANAGER'] == os.environ['TEST_MANAGER']
assert sys.argv[1] == '--output'
Path(os.environ['TEST_DISPATCH']).write_text(sys.argv[2] + '\n' + ' '.join(sys.argv[3:]) + '\n')
print(Path(sys.argv[2]) / 'stage2')
CURRENT
    cat > "$work/compiler" <<'COMPILER'
#!/bin/sh
set -eu
if [ "${1:-}" = --implementation-identity ]; then
  if [ "$TEST_MODE" = legacy ]; then exit 1; fi
  printf 'MLF/shared-haskell-v1 %s\n' "$TEST_MODE"
else
  printf '%s\n' "$*" > "$TEST_EMISSION"
  printf 'mock LLVM output\n'
fi
COMPILER
    cat > "$work/bin/clang" <<'CC'
#!/bin/sh
set -eu
output=
while [ "$#" -gt 0 ]; do case "$1" in -o) output=$2; shift 2 ;; *) shift ;; esac; done
cat > "$output" <<'TOOL'
#!/bin/sh
if [ "${1:-}" = --protocol-version ]; then printf '1\n'; fi
TOOL
chmod +x "$output"
CC
    printf '#!/bin/sh\nexit 0\n' > "$work/bin/pkg-config"
    chmod +x "$project/scripts/"* "$work/compiler" "$work/bin/"*
    export TEST_COMPILER="$work/compiler" TEST_MANAGER="$work/manager" TEST_DISPATCH="$work/dispatch"
    export TEST_EMISSION="$work/emission" TEST_MODE=legacy
    export MLF_COMPILER="$TEST_COMPILER" MLF_PACKAGE_MANAGER="$TEST_MANAGER"
    export PATH="$work/bin:$PATH"
    export CC="$work/bin/clang"
    unset MLF_ASYNC_BOOTSTRAP_DIR MLF_SHARED_BOOTSTRAP_DIR

    if release_selected "release/bootstrap-controls/dispatch/shared-dispatch"; then
      release_begin "release/bootstrap-controls/dispatch/shared-dispatch"
      "$project/scripts/bootstrap-async.sh" --verify-seed-only > "$work/default.out"
      test "$(head -1 "$TEST_DISPATCH")" = "$project/.mlf-build/async-bootstrap"
      test "$(tail -1 "$TEST_DISPATCH")" = --verify-seed-only
      MLF_ASYNC_BOOTSTRAP_DIR="$work/custom" "$project/scripts/bootstrap-async.sh" > "$work/custom.out"
      test "$(cat "$work/custom.out")" = "$work/custom/stage2"
      release_pass
    fi

    mkdir -p "$work/current/bin" "$work/current/runtime" "$work/consumer"
    printf 'compiler runtime source\n' > "$work/current/runtime/mlf_runtime.c"
    printf 'compiler runtime interface\n' > "$work/current/runtime/mlf_runtime.h"
    printf 'compiler runtime helper\n' > "$work/current/runtime/helper.h"
    cat > "$work/current/bin/emlf" <<'TOOL'
#!/bin/sh
case "$1" in
  --implementation-identity) echo 'MLF/shared-haskell-v1 native-MLF' ;;
  --llvm-runtime)
    test -z "${TEST_REJECT_RUNTIME:-}" || exit 1
    python3 -c 'from pathlib import Path; import sys
print((Path(sys.argv[1]).resolve().parents[1] / "runtime/mlf_runtime.c").resolve(strict=True))' "$0" ;;
  --run)
    case "$3" in
      *processSupervisor*) echo 1 ;;
      *asyncResolveCompletion*)
        if [ -n "${TEST_MUTATE_SOURCE:-}" ]; then printf 'changed\n' >> "$TEST_MUTATE_SOURCE"; fi
        echo "${TEST_COMPLETION:-41}" ;;
      *) exit 99 ;;
    esac ;;
  *) exit 99 ;;
esac
TOOL
    cp "$work/current/bin/emlf" "$work/current/bin/mlfpkg"
    printf '#!/bin/sh\ntest "$1" = --protocol-version && echo 1\n' > "$work/current/bin/mlf-build-runner"
    chmod +x "$work/current/bin/"*

    if release_selected "release/bootstrap-controls/dispatch/current-async-capabilities"; then
      release_begin "release/bootstrap-controls/dispatch/current-async-capabilities"
      (
        unset MLF_BUILD_RUNNER
        export MLF_COMPILER="$work/current/bin/emlf" MLF_PACKAGE_MANAGER="$work/current/bin/mlfpkg"
        export MLF_ASYNC_BOOTSTRAP_DIR="$work/async"
        "$root/scripts/bootstrap-async.sh"
        jq -e '.complete and .route == "explicit-native" and .process_capability == 1 and
          .typed_completion_capability == 41 and .runner_protocol == 1' "$work/async/bootstrap.json" >/dev/null
        test "$(cat "$work/async/compiler.path")" = "$work/async/stage2"
        cmp "$MLF_COMPILER" "$work/async/stage2"
        cmp "$MLF_PACKAGE_MANAGER" "$(cat "$work/async/manager.path")"
        shasum -a 256 -c "$work/async/compilers.sha256" "$work/async/manager.sha256" >/dev/null
        runtime=$(cd "$work/consumer" && "$work/async/stage2" --llvm-runtime)
        test "$runtime" = "$(dirname "$(dirname "$(cat "$work/async/manager.path")")")/runtime/mlf_runtime.c"
        diff -r "$work/current/runtime" "$(dirname "$runtime")"
        jq -e '(.runtime | keys) == ["helper.h","mlf_runtime.c","mlf_runtime.h"] and
          (.runtime | map_values(.sha256)) == (.runtime_inputs | map_values(.sha256))' "$work/async/bootstrap.json" >/dev/null
        if TEST_MUTATE_SOURCE="$work/current/runtime/helper.h" "$root/scripts/bootstrap-async.sh" > "$work/runtime-change.log" 2>&1; then exit 1; fi
        grep -F 'published runtime differs from its source' "$work/runtime-change.log" >/dev/null
        jq -e '.complete == false' "$work/async/bootstrap.json" >/dev/null
        test ! -e "$work/async/stage2" && test ! -e "$work/async/compiler.path" && test ! -e "$work/async/manager.path"
        printf 'compiler runtime helper\n' > "$work/current/runtime/helper.h"
        "$root/scripts/bootstrap-async.sh"
        if TEST_COMPLETION=0 "$root/scripts/bootstrap-async.sh" > "$work/bad.log" 2>&1; then exit 1; fi
        jq -e '.complete == false' "$work/async/bootstrap.json" >/dev/null
        test ! -e "$work/async/stage2" && test ! -e "$work/async/manager.path"
        TEST_REJECT_RUNTIME=1 "$root/scripts/bootstrap-async.sh" --verify-seed-only
        jq -e '.complete == false and .phase == "seed-verified-only"' "$work/async/bootstrap.json" >/dev/null
        test ! -e "$work/async/compiler.path"
      )
      release_pass
    fi

    if release_selected "release/bootstrap-controls/dispatch/source-change-and-retry"; then
      release_begin "release/bootstrap-controls/dispatch/source-change-and-retry"
      (
        cp "$root/tools/shared/"{prepare_current_async,prepare_async_ghc,build_native_seed,arm64_audit,test_direct}.py "$project/tools/shared/"
        printf '{"modules":[{"path":"fixture.hs"}]}\n' > "$project/shared-sources.json"
        printf 'module Fixture where\n' > "$project/fixture.hs"
        printf '{}\n' > "$project/mlf-package.json"
        cp "$root/VERSION" "$project/VERSION"
        git -C "$project" init -q
        git -C "$project" -c user.name=Fixture -c user.email=fixture@example.invalid commit -q --allow-empty -m fixture
        unset MLF_BUILD_RUNNER
        export MLF_COMPILER="$work/current/bin/emlf" MLF_PACKAGE_MANAGER="$work/current/bin/mlfpkg"
        export MLF_ASYNC_BOOTSTRAP_DIR="$work/source-retry"
        run="$project/scripts/bootstrap-async.sh"
        "$run" > "$work/before.out"
        original=$(cat "$MLF_ASYNC_BOOTSTRAP_DIR/source-identity.txt")
        if TEST_MUTATE_SOURCE="$project/fixture.hs" "$run" > "$work/change.out" 2>&1; then
          exit 1
        fi
        grep -F 'source inputs changed during bootstrap' "$work/change.out" >/dev/null
        jq -e '.complete == false' "$MLF_ASYNC_BOOTSTRAP_DIR/bootstrap.json" >/dev/null
        for name in stage2 compiler.path manager.path capability.txt completion-capability.txt source-identity.txt; do
          test ! -e "$MLF_ASYNC_BOOTSTRAP_DIR/$name"
        done
        printf 'module Fixture where\n' > "$project/fixture.hs"
        "$run" > "$work/retry.out"
        test "$original" = "$(cat "$MLF_ASYNC_BOOTSTRAP_DIR/source-identity.txt")"
        jq -e '.complete and .runner_protocol == 1 and .typed_completion_capability == 41' "$MLF_ASYNC_BOOTSTRAP_DIR/bootstrap.json" >/dev/null
      )
      release_pass
    fi

    if release_selected "release/bootstrap-controls/dispatch/released-seed"; then
      release_begin "release/bootstrap-controls/dispatch/released-seed"
      printf '{}\n' > "$project/shared-sources.json"
      export TEST_MODE=legacy
      rm -f "$TEST_EMISSION"
      status=0
      MLF_PACKAGE_BOOTSTRAP_DIR="$work/rejected" "$project/scripts/bootstrap-package.sh" > "$work/rejected.out" 2> "$work/rejected.err" || status=$?
      test "$status" -eq 2
      grep -F 'tools/shared/build_native_seed.py' "$work/rejected.err" >/dev/null
      test ! -e "$TEST_EMISSION"
      release_pass
    fi

    for TEST_MODE in native-MLF GHC; do
      if release_selected "release/bootstrap-controls/dispatch/producer/$TEST_MODE"; then
        release_begin "release/bootstrap-controls/dispatch/producer/$TEST_MODE"
        printf '{}\n' > "$project/shared-sources.json"
        export TEST_MODE
        MLF_PACKAGE_BOOTSTRAP_DIR="$work/package-$TEST_MODE" "$project/scripts/bootstrap-package.sh" > "$work/package-$TEST_MODE.out"
        grep -F -- '--emit-llvm-gc package/MLF/Entry/Mlfpkg.hs' "$TEST_EMISSION" >/dev/null
        test -x "$(cat "$work/package-$TEST_MODE.out")"
        release_pass
      fi
    done

    if release_selected "release/bootstrap-controls/dispatch/legacy-dispatch"; then
      release_begin "release/bootstrap-controls/dispatch/legacy-dispatch"
      rm -f "$project/shared-sources.json"
      export TEST_MODE=legacy
      MLF_PACKAGE_BOOTSTRAP_DIR="$work/package-legacy" "$project/scripts/bootstrap-package.sh" > "$work/package-legacy.out"
      grep -F -- '--emit-llvm-gc package/Main.emlf' "$TEST_EMISSION" >/dev/null
      release_pass
    fi
  )
fi

# 2. Timed async/shared bootstrap orchestration controls
if release_group_selected "release/bootstrap-controls/timed/"; then
  (
    work=$(mktemp -d "${TMPDIR:-/tmp}/mlf-timed-async-test.XXXXXXXX")
    work=$(cd -- "$work" && pwd -P)
    trap 'rm -rf "$work"' EXIT
    project="$work/project"
    mkdir -p "$project/tools/release" "$project/scripts" "$project/runtime" "$work/bin"
    cp "$root/tools/release/"{timed-bootstrap,summarize-bootstrap}.sh "$project/tools/release/"
    printf '{"executables":{"emlf":{}}}\n' > "$project/mlf-package.json"
    printf 'runtime fixture\n' > "$project/runtime/mlf_runtime.c"
    cat > "$work/bin/uname" <<'SH'
#!/bin/sh
case "$1" in -m) echo arm64 ;; *) echo Darwin ;; esac
SH
    for tool in sw_vers sysctl clang; do
      printf '#!/bin/sh\nprintf "fixture host/tool\\n"\n' > "$work/bin/$tool"
    done
    printf '#!/bin/sh\necho seed\n' > "$work/seed-compiler"
    printf '#!/bin/sh\necho seed-manager\n' > "$work/seed-manager"
    chmod +x "$work/bin/"* "$work/seed-"*
    cat > "$project/tools/release/time-command.sh" <<'SH'
#!/usr/bin/env bash
set -euo pipefail
directory=$1 kind=$2; shift 2
sample=$(mktemp -d "$directory/commands/$kind.XXXXXX")
code=0
"$@" || code=$?
rss=100
if [[ "$kind" = async-bootstrap || "$kind" = manager-bootstrap ]] && [ "$CONTROL" = rss ]; then rss=2000; fi
jq -n --arg kind "$kind" --argjson rss "$rss" --argjson code "$code" \
  '{kind:$kind,phase:$kind,started_utc:"fixture",complete:true,exit_code:$code,
    wall_seconds:1,user_seconds:1,system_seconds:0,peak_rss_bytes:$rss}' > "$sample/result.json"
exit "$code"
SH
    cat > "$project/scripts/bootstrap-async.sh" <<'SH'
#!/usr/bin/env bash
set -euo pipefail
test "$MLF_COMPILER" = "$MLF_TIMING_DIR/bin/emlf"
test "$MLF_PACKAGE_MANAGER" = "$TEST_SEED_MANAGER"
test "$CC" = "$MLF_TIMING_DIR/bin/clang"
test "$CONTROL" != transition-failed || exit 77
b=$MLF_ASYNC_BOOTSTRAP_DIR
mkdir -p "$b/manager/bin"
printf '#!/bin/sh\necho bridge\n' > "$b/stage1"
printf '#!/bin/sh\necho real-stage2\n' > "$b/stage2"
printf '#!/bin/sh\necho current-manager\n' > "$b/manager/bin/mlfpkg"
printf '#!/bin/sh\ntest "$1" = --protocol-version\necho 1\n' > "$b/manager/bin/mlf-build-runner"
chmod +x "$b/stage1" "$b/stage2" "$b/manager/bin/"*
printf '%s\n' "$b/manager/bin/mlfpkg" > "$b/manager.path"
printf '1\n' > "$b/capability.txt"
printf '%064d\n' 1 > "$b/source-identity.txt"
shasum -a 256 "$b/stage1" "$b/stage2" > "$b/compilers.sha256"
shasum -a 256 "$b/manager/bin/mlfpkg" "$b/manager/bin/mlf-build-runner" > "$b/manager.sha256"
case "$CONTROL" in
  bad-capability) printf '0\n' > "$b/capability.txt" ;;
  bad-hash) printf 'modified\n' >> "$b/stage2" ;;
  missing-helper) rm "$b/manager/bin/mlf-build-runner" ;;
esac
SH
    cat > "$project/mlfpkg" <<'SH'
#!/usr/bin/env bash
set -euo pipefail
test "$MLF_TIMING_COMPILER" = "$MLF_ASYNC_BOOTSTRAP_DIR/stage2"
test "$MLF_PACKAGE_MANAGER" = "$MLF_ASYNC_BOOTSTRAP_DIR/manager/bin/mlfpkg"
compiler= build= locked=no
while [ "$#" -gt 0 ]; do
  case "$1" in
    --compiler) compiler=$2; shift 2 ;;
    --build-dir) build=$2; shift 2 ;;
    --locked) locked=yes; shift ;;
    *) shift ;;
  esac
done
if [ -n "${TEST_SHARED_BUILD:-}" ]; then
  test "$compiler" = "$MLF_TIMING_COMPILER"
  test "$compiler" = "$TEST_SHARED_BUILD/manager-bootstrap/bin/emlf"
else
  test "$compiler" = "$MLF_TIMING_DIR/bin/emlf"
fi
test "$locked" = yes
touch "$build/root-invoked"
test "$CONTROL" != root-failed || exit 79
mkdir -p "$build/bin"
cp "$MLF_ASYNC_BOOTSTRAP_DIR/stage2" "$build/bin/emlf"
cp "$MLF_PACKAGE_MANAGER" "$build/bin/mlfpkg"
printf '{"complete":true,"implementation":"MLF"}\n' > "$build/build-report.json"
SH
    cat > "$project/tools/release/ensure-build-runner.sh" <<'SH'
#!/bin/sh
set -eu
cp "$MLF_ASYNC_BOOTSTRAP_DIR/manager/bin/mlf-build-runner" "$1/mlf-build-runner"
SH
    chmod +x "$project/scripts/bootstrap-async.sh" "$project/mlfpkg" "$project/tools/release/"*.sh
    git -C "$project" init -q
    git -C "$project" add .
    git -C "$project" -c user.name=fixture -c user.email=fixture@example.invalid commit -qm fixture
    export PATH="$work/bin:$PATH" TEST_SEED_MANAGER="$work/seed-manager"

    for control in success transition-failed bad-capability bad-hash missing-helper root-failed rss; do
      id="release/bootstrap-controls/timed/primitive/$control"
      release_selected "$id" || continue
      release_begin "$id"
      build="$work/$control"
      github_env="$work/$control.env"
      status=0
      (cd "$project"; CONTROL="$control" MLF_COMPILER="$work/seed-compiler" \
        MLF_PACKAGE_MANAGER="$TEST_SEED_MANAGER" MLF_BOOTSTRAP_MAX_RSS_BYTES=1500 \
        GITHUB_ENV="$github_env" GITHUB_STEP_SUMMARY= \
        tools/release/timed-bootstrap.sh "$build") > "$work/$control.log" 2>&1 || status=$?
      if [ "$control" = success ]; then
        test "$status" -eq 0
        grep -Fx "MLF_COMPILER=$build/bin/emlf" "$github_env"
        grep -Fx "MLF_PACKAGE_MANAGER=$build/bin/mlfpkg" "$github_env"
        jq -e --arg compiler "$build/async-bootstrap/stage2" \
          '.bootstrap_compiler.path == $compiler and (.async_source_identity|length)==64' "$build/timing/context.json" >/dev/null
        jq -e '.memory_budget.passed and (.async_bootstrap|length)==1 and all(.totals[];.kind!="async-bootstrap")' "$build/timing/summary.json" >/dev/null
        test -e "$build/root-invoked"
      else
        test "$status" -ne 0
        test ! -s "$github_env"
        case "$control" in
          transition-failed) test "$status" -eq 77 ;;
          root-failed) test "$status" -eq 79 ;;
          rss) test "$status" -eq 78; jq -e '.memory_budget.passed==false and .memory_budget.peak_process_rss_bytes==2000' "$build/timing/summary.json" >/dev/null ;;
        esac
        case "$control" in root-failed|rss) ;; *) test ! -e "$build/root-invoked" ;; esac
      fi
      release_pass
    done

    if release_group_selected "release/bootstrap-controls/timed/shared/"; then
      printf '{}\n' > "$project/shared-sources.json"
      cat > "$project/tools/release/bootstrap-manager.sh" <<'SH'
#!/usr/bin/env bash
set -euo pipefail
test "$MLF_COMPILER" = "$TEST_SEED_COMPILER"
test "$MLF_PACKAGE_MANAGER" = "$TEST_SEED_MANAGER"
test "$CC" = "$MLF_TIMING_DIR/bin/clang"
test "$CONTROL" != transition-failed || exit 77
b=$1
mkdir -p "$b/bin"
printf '#!/bin/sh\necho shared-aware-native\n' > "$b/bin/emlf"
printf '#!/bin/sh\necho shared-aware-manager\n' > "$b/bin/mlfpkg"
printf '#!/bin/sh\ntest "$1" = --protocol-version\necho 1\n' > "$b/bin/mlf-build-runner"
chmod +x "$b/bin/"*
printf '%s\n' "$b/bin/emlf" > "$b/compiler.path"
case "$CONTROL" in
  missing-compiler) rm "$b/bin/emlf" ;;
  nonexecutable-compiler) chmod -x "$b/bin/emlf" ;;
esac
SH
      printf '#!/bin/sh\nexit 98\n' > "$project/scripts/bootstrap-async.sh"
      python3 - "$project" <<'PYTHON'
from pathlib import Path
import sys
root = Path(sys.argv[1])
p = root/'mlfpkg'
s = p.read_text().replace('$MLF_ASYNC_BOOTSTRAP_DIR/stage2', '$TEST_SHARED_BUILD/manager-bootstrap/bin/emlf').replace('$MLF_ASYNC_BOOTSTRAP_DIR/manager/bin/mlfpkg', '$TEST_SHARED_BUILD/manager-bootstrap/bin/mlfpkg')
p.write_text(s)
p = root/'tools/release/ensure-build-runner.sh'
p.write_text(p.read_text().replace('$MLF_ASYNC_BOOTSTRAP_DIR/manager/bin/mlf-build-runner', '$TEST_SHARED_BUILD/manager-bootstrap/bin/mlf-build-runner'))
PYTHON
      chmod +x "$project/tools/release/bootstrap-manager.sh"
      export TEST_SEED_COMPILER="$work/seed-compiler"
      for control in success transition-failed missing-compiler nonexecutable-compiler root-failed rss; do
        id="release/bootstrap-controls/timed/shared/$control"
        release_selected "$id" || continue
        release_begin "$id"
        build="$work/shared-$control"
        github_env="$work/shared-$control.env"
        status=0
        (cd "$project"; CONTROL="$control" TEST_SHARED_BUILD="$build" \
          MLF_COMPILER="$TEST_SEED_COMPILER" MLF_PACKAGE_MANAGER="$TEST_SEED_MANAGER" \
          MLF_BOOTSTRAP_MAX_RSS_BYTES=1500 GITHUB_ENV="$github_env" GITHUB_STEP_SUMMARY= \
          tools/release/timed-bootstrap.sh "$build") > "$work/shared-$control.log" 2>&1 || status=$?
        if [ "$control" = success ]; then
          test "$status" -eq 0
          grep -Fx "MLF_COMPILER=$build/bin/emlf" "$github_env"
          jq -e --arg compiler "$build/manager-bootstrap/bin/emlf" \
            '.current_compiler.path == $compiler and .bootstrap_compiler == null and .async_source_identity == null' "$build/timing/context.json" >/dev/null
          jq -e '.memory_budget.passed and (.manager_bootstrap|length)==1 and (.async_bootstrap|length)==0 and all(.totals[];.kind!="manager-bootstrap")' "$build/timing/summary.json" >/dev/null
          test -e "$build/root-invoked"
          test ! -e "$build/async-bootstrap"
        else
          test "$status" -ne 0
          test "$status" -ne 98
          test ! -s "$github_env"
          case "$control" in
            transition-failed) test "$status" -eq 77 ;;
            root-failed) test "$status" -eq 79 ;;
            rss) test "$status" -eq 78; jq -e '.memory_budget.passed==false and .memory_budget.peak_process_rss_bytes==2000' "$build/timing/summary.json" >/dev/null ;;
          esac
          case "$control" in root-failed|rss) ;; *) test ! -e "$build/root-invoked" ;; esac
        fi
        release_pass
      done
    fi
  )
fi

# 3. Obsolete explicit seed rejection control
if release_selected "release/bootstrap-controls/seed/reject-obsolete-explicit-seed"; then
  (
    release_begin "release/bootstrap-controls/seed/reject-obsolete-explicit-seed"
    work=$(mktemp -d "${TMPDIR:-/tmp}/mlf-timed-seed.XXXXXXXX")
    trap 'rm -rf "$work"' EXIT
    project="$work/project"
    mkdir -p "$project/tools/release" "$project/scripts" "$work/bin"
    cp "$root/tools/release/timed-bootstrap.sh" "$root/tools/release/bootstrap-manager.sh" "$project/tools/release/"
    printf '{}\n' > "$project/mlf-package.json"
    printf '{}\n' > "$project/shared-sources.json"
    cat > "$work/bin/uname" <<'STUB'
#!/bin/sh
case "$1" in -s) echo Darwin ;; -m) echo arm64 ;; *) echo 'Darwin control fixture' ;; esac
STUB
    for name in sw_vers sysctl clang git; do
      printf '#!/bin/sh\necho "control fixture"\n' > "$work/bin/$name"
    done
    cat > "$project/tools/release/time-command.sh" <<'STUB'
#!/bin/sh
set -eu
printf '%s\n' "$2" >> "$TEST_TIMED_LABELS"
shift 2
exec "$@"
STUB
    cat > "$project/tools/release/summarize-bootstrap.sh" <<'STUB'
#!/bin/sh
printf 'control-only summarized\n' > "$TEST_SUMMARIZED"
STUB
    printf '#!/bin/sh\nexit 1\n' > "$work/bin/legacy"
    chmod +x "$work/bin/"* "$project/tools/release/"*.sh
    export TEST_TIMED_LABELS="$work/timed-labels" TEST_SUMMARIZED="$work/summarized"
    export MLF_COMPILER="$work/bin/legacy" MLF_PACKAGE_MANAGER="$work/bin/legacy"
    export PATH="$work/bin:$PATH"
    unset MLF_SHARED_BOOTSTRAP_CONTROL_ONLY
    status=0
    (cd "$project"; tools/release/timed-bootstrap.sh "$work/build") > "$work/run.log" 2>&1 || status=$?
    test "$status" -eq 2 || { cat "$work/run.log" >&2; exit 1; }
    grep -F 'native-MLF manager as well as compiler' "$work/run.log" >/dev/null
    grep -Fx manager-bootstrap "$TEST_TIMED_LABELS" >/dev/null
    test -f "$TEST_SUMMARIZED"
    test ! -e "$work/build/manager-bootstrap/compiler.path"
    test ! -e "$work/build/manager-bootstrap/manager.path"
    test ! -e "$work/build/current-seed"
    release_pass
  )
fi

# 4. Native manager identity controls
if release_group_selected "release/bootstrap-controls/manager/"; then
  (
    work=$(mktemp -d "${TMPDIR:-/tmp}/mlf-manager-identity.XXXXXXXX")
    trap 'rm -rf "$work"' EXIT
    project="$work/project"
    mkdir -p "$project/tools/release" "$project/runtime"
    cp "$root/tools/release/bootstrap-manager.sh" "$project/tools/release/"
    printf '{}\n' > "$project/shared-sources.json"
    printf '{}\n' > "$project/mlf-package.json"
    cat > "$work/compiler" <<'STUB'
#!/bin/sh
test "$1" = --implementation-identity
printf 'MLF/shared-haskell-v1 native-MLF\n'
STUB
    cat > "$work/manager" <<'STUB'
#!/bin/sh
set -eu
if [ "$1" = --implementation-identity ]; then
  test "$TEST_MANAGER_HOST" != unknown || exit 1
  printf 'MLF/shared-haskell-v1 %s\n' "$TEST_MANAGER_HOST"
  exit 0
fi
printf 'manager build invoked\n' >> "$TEST_BUILD_CALLS"
build=
while [ "$#" -gt 0 ]; do
 if [ "$1" = --build-dir ]; then build=$2; shift 2; else shift; fi
done
mkdir -p "$build/bin"
if [ "${TEST_BAD_OUTPUT:-0}" = 1 ]; then
 printf '#!/bin/sh\nprintf "MLF/shared-haskell-v1 GHC\\n"\n' > "$build/bin/mlfpkg"
 chmod +x "$build/bin/mlfpkg"
else
 cp "$0" "$build/bin/mlfpkg"
fi
printf '{"complete":true,"implementation":"MLF"}\n' > "$build/build-report.json"
STUB
    cat > "$project/tools/release/ensure-build-runner.sh" <<'STUB'
#!/bin/sh
printf '#!/bin/sh\necho 1\n' > "$1/mlf-build-runner"
chmod +x "$1/mlf-build-runner"
STUB
    chmod +x "$work/compiler" "$work/manager" "$project/tools/release/"*.sh
    export MLF_COMPILER="$work/compiler" MLF_PACKAGE_MANAGER="$work/manager"
    export TEST_BUILD_CALLS="$work/build-calls"

    for TEST_MANAGER_HOST in GHC unknown; do
      id="release/bootstrap-controls/manager/reject-$TEST_MANAGER_HOST"
      release_selected "$id" || continue
      release_begin "$id"
      export TEST_MANAGER_HOST
      status=0
      "$project/tools/release/bootstrap-manager.sh" "$work/rejected-$TEST_MANAGER_HOST" > "$work/$TEST_MANAGER_HOST.log" 2>&1 || status=$?
      test "$status" -eq 2
      grep -F 'native-MLF manager as well as compiler' "$work/$TEST_MANAGER_HOST.log" >/dev/null
      test ! -e "$TEST_BUILD_CALLS"
      release_pass
    done

    if release_selected "release/bootstrap-controls/manager/actual-ghc"; then
      release_begin "release/bootstrap-controls/manager/actual-ghc"
      if [ -n "$actual_ghc_manager" ]; then
        status=0
        MLF_PACKAGE_MANAGER="$actual_ghc_manager" "$project/tools/release/bootstrap-manager.sh" "$work/actual-ghc-rejected" > "$work/actual-ghc.log" 2>&1 || status=$?
        test "$status" -eq 2
        grep -F 'native-MLF manager as well as compiler' "$work/actual-ghc.log" >/dev/null
        test ! -e "$TEST_BUILD_CALLS"
        release_pass
      else
        release_skip
      fi
    fi

    if release_selected "release/bootstrap-controls/manager/reject-nonnative-output"; then
      release_begin "release/bootstrap-controls/manager/reject-nonnative-output"
      export TEST_MANAGER_HOST=native-MLF
      status=0
      TEST_BAD_OUTPUT=1 "$project/tools/release/bootstrap-manager.sh" "$work/bad-output" > "$work/bad-output.log" 2>&1 || status=$?
      test "$status" -eq 2
      grep -F 'Produced manager does not identify as native-MLF' "$work/bad-output.log" >/dev/null
      test ! -e "$work/bad-output/compiler.path"
      release_pass
    fi

    if release_selected "release/bootstrap-controls/manager/accept-native"; then
      release_begin "release/bootstrap-controls/manager/accept-native"
      export TEST_MANAGER_HOST=native-MLF
      "$project/tools/release/bootstrap-manager.sh" "$work/native-pair" > "$work/native.log" 2>&1
      test -f "$TEST_BUILD_CALLS"
      test "$(cat "$work/native-pair/compiler.path")" = "$MLF_COMPILER"
      jq -e '.complete == true and .route == "shared-aware-native"' "$work/native-pair/bootstrap.json" >/dev/null
      release_pass
    fi
  )
fi
printf 'Bootstrap dispatch, timed transition, explicit seed, and manager identity controls passed.\n'
