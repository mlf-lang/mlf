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
  "release/bootstrap-controls/timed/backend/cli-validation"
  "release/bootstrap-controls/timed/backend/default-llvm"
  "release/bootstrap-controls/timed/backend/explicit-llvm"
  "release/bootstrap-controls/timed/backend/mlf-ncg"
  "release/bootstrap-controls/timed/backend/checkpoint-handoff"
  "release/bootstrap-controls/seed/reject-obsolete-explicit-seed"
  "release/bootstrap-controls/manager/reject-GHC"
  "release/bootstrap-controls/manager/reject-unknown"
  "release/bootstrap-controls/manager/actual-ghc"
  "release/bootstrap-controls/manager/reject-nonnative-output"
  "release/bootstrap-controls/manager/accept-native"
  "release/bootstrap-controls/manager/backend-cli-validation"
  "release/bootstrap-controls/manager/stage1-backend"
  "release/bootstrap-controls/manager/mlf-ncg-stage2"
  "release/bootstrap-controls/backend/native-ci-and-pr-smoke"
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
  python3 -B "$TEST_ROOTS" "$TEST_MODE" "$@"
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
    export TEST_ROOTS="$root/tools/shared/manager_entry_controls.py"
    for library in "$root"/libraries/*; do mkdir -p "$project/libraries/${library##*/}"; done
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
        printf '\n' > "$project/mlf.toml"
        mkdir -p "$project/bootstrap/MLF" "$project/libraries/mlf-artifacts" "$project/libraries/mlf-sessions"
        printf '\n' > "$project/libraries/mlf-artifacts/mlf.toml"
        printf '\n' > "$project/libraries/mlf-sessions/mlf.toml"
        printf '\n' > "$project/bootstrap/MLF/mlf.toml"
        cp "$root/VERSION" "$project/VERSION"
        git -C "$project" init -q
        git -C "$project" -c user.name=Fixture -c user.email=fixture@example.invalid commit -q --allow-empty -m fixture
        unset MLF_BUILD_RUNNER
        export MLF_COMPILER="$work/current/bin/emlf" MLF_PACKAGE_MANAGER="$work/current/bin/mlfpkg"
        export MLF_ASYNC_BOOTSTRAP_DIR="$work/source-retry"
        run="$project/scripts/bootstrap-async.sh"
        "$run" > "$work/before.out"
        inputs=$(jq -er '.source_inputs.path' "$MLF_ASYNC_BOOTSTRAP_DIR/bootstrap.json")
        test "$(wc -l < "$inputs")" -eq 9
        grep -Eq '^[0-9a-f]{64}  bootstrap/MLF/mlf\.toml$' "$inputs"
        grep -Eq '^[0-9a-f]{64}  libraries/mlf-artifacts/mlf\.toml$' "$inputs"
        grep -Eq '^[0-9a-f]{64}  libraries/mlf-sessions/mlf\.toml$' "$inputs"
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
    printf '[executables.emlf]\n' > "$project/mlf.toml"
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
    printf '\n' > "$project/mlf.toml"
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
    printf '\n' > "$project/mlf.toml"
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

# 5. Backend parameterization controls for timed-bootstrap.sh and bootstrap-manager.sh
if release_group_selected "release/bootstrap-controls/timed/backend/" ||
   release_selected "release/bootstrap-controls/manager/backend-cli-validation" ||
   release_selected "release/bootstrap-controls/manager/stage1-backend" ||
   release_selected "release/bootstrap-controls/manager/mlf-ncg-stage2"; then
  (
    work=$(mktemp -d "${TMPDIR:-/tmp}/mlf-backend-controls.XXXXXXXX")
    work=$(cd -- "$work" && pwd -P)
    trap 'rm -rf "$work"' EXIT
    project="$work/project"
    mkdir -p "$project/tools/release" "$project/tools/shared" "$project/tools/testing" "$project/runtime" "$work/bin"
    cp "$root/tools/release/timed-bootstrap.sh" "$root/tools/release/bootstrap-manager.sh" \
      "$root/tools/release/summarize-bootstrap.sh" "$root/tools/release/test-events.sh" "$project/tools/release/"
    cp "$root/tools/testing/native-events.sh" "$project/tools/testing/"
    cp "$root/tools/shared/arm64_audit.py" "$project/tools/shared/"
    printf '[executables.emlf]\n' > "$project/mlf.toml"
    printf '{}\n' > "$project/shared-sources.json"
    printf 'runtime fixture\n' > "$project/runtime/mlf_runtime.c"
    cat > "$work/bin/uname" <<'SH'
#!/bin/sh
case "$1" in -s) echo "${TEST_UNAME_S:-Darwin}" ;; -m) echo "${TEST_UNAME_M:-arm64}" ;; *) echo 'Darwin arm64 fixture' ;; esac
SH
    for tool in sw_vers sysctl clang; do
      printf '#!/bin/sh\nprintf "fixture host/tool\\n"\n' > "$work/bin/$tool"
    done
    chmod +x "$work/bin/"* "$project/tools/release/"*.sh
    git -C "$project" init -q
    git -C "$project" add .
    git -C "$project" -c user.name=fixture -c user.email=fixture@example.invalid commit -qm fixture
    export PATH="$work/bin:$PATH"

    write_direct_fixture() {
      python3 -B - "$@" <<'PY'
import hashlib
import json
from pathlib import Path
import struct
import sys

build, compiler_path, clang_path, runtime_source, targets_csv = sys.argv[1:6]
build = Path(build)
cache = build / "cache"
cache.mkdir(parents=True, exist_ok=True)
targets = targets_csv.split(",")

def sha(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()

def macho(tag):
    return struct.pack("<8I", 0xfeedfacf, 0x100000c, 0, 1, 1, 8, 0, 0) + struct.pack("<II", 0, 8) + tag

probe_src = build / "probe/native-target.c"
probe_src.parent.mkdir(parents=True, exist_ok=True)
probe_src.write_text("")
probe_out = build / "probe/native-target.txt"
probe_err = build / "probe/native-target.err"
probe_out.write_text("target\n")
probe_err.write_text("")
probes = [{
    "argv": [clang_path, "-O2", "-Wno-override-module", "-S", "-emit-llvm", "-x", "c", str(probe_src), "-o", "-"],
    "stdout": str(probe_out), "stderr": str(probe_err), "exit_code": 0,
}]
runtime_obj = cache / "runtime.o"
runtime_obj.write_bytes(macho(b"rt"))
commands = [{
    "argv": [clang_path, "-O2", "-std=c11", "-c", runtime_source, "-o", str(runtime_obj)],
    "cwd": str(build), "exit_code": 0,
}]
producer = {"path": compiler_path, "sha256": sha(Path(compiler_path))}
meta = {
    "codegen": {"backend": "mlf-ncg", "codegen_id": "mlf-ncg-darwin-arm64-v1",
                "target": "darwin-arm64", "cpu": "arm64-generic", "layout": "mach-o-64-le-mh-object-v1"},
    "runtime_abi": "mlf_require_runtime_v7_abi",
    "export_abi": "boxed-crate-v1",
    "data_layout": "e-m:o-i64:64",
    "exports_sha256": hashlib.sha256(b"exports").hexdigest(),
    "imports_sha256": hashlib.sha256(b"imports").hexdigest(),
    "constructor_tags_sha256": hashlib.sha256(b"tags").hexdigest(),
}
lib_key = hashlib.sha256(b"fixture-lib").hexdigest()
lib_obj = cache / lib_key / "unit.o"
lib_obj.parent.mkdir(parents=True, exist_ok=True)
lib_obj.write_bytes(macho(b"lib"))
codegen = [{
    "backend": "mlf-ncg", "cached": False, "producer": producer,
    "crate_id": "pkg/lib@0.3.0:library", "kind": "library-object",
    "key": lib_key, "object": {"path": str(lib_obj), "sha256": sha(lib_obj)},
    "emitted_path": str(lib_obj), **meta,
}]
commands.append({
    "argv": [compiler_path, "build", "--emit", "library-object", "--object", str(lib_obj), "-o", str(lib_obj.parent / "library-out")],
    "cwd": str(build), "exit_code": 0,
})
jobs = [{"kind": "library", "id": "lib"}]
pubs = []
for name in targets:
    key = hashlib.sha256(("prog-" + name).encode()).hexdigest()
    prog_obj = cache / key / "program.o"
    prog_obj.parent.mkdir(parents=True, exist_ok=True)
    prog_obj.write_bytes(macho(name.encode()))
    binary = cache / key / "program"
    obj_sha = sha(prog_obj)
    codegen.append({
        "backend": "mlf-ncg", "cached": False, "producer": producer,
        "crate_id": f"mlf-compiler:{name}", "kind": "object",
        "key": key, "object": {"path": str(prog_obj), "sha256": obj_sha},
        "emitted_path": str(prog_obj),
        "queries": {
            "backend": "mlf-ncg", "object_sha256": obj_sha,
            "cache_source": "retained-root",
            "input_reused": False, "optimized_reused": False, "outer_cached": False,
        },
        **meta,
    })
    commands.append({
        "argv": [compiler_path, "build", "--emit", "object", "--object", str(prog_obj), "-o", str(binary)],
        "cwd": str(build), "exit_code": 0,
    })
    commands.append({
        "argv": [clang_path, "-O2", "-lgmp", str(runtime_obj), str(lib_obj), str(prog_obj), "-o", str(binary)],
        "cwd": str(build), "exit_code": 0,
    })
    jobs.append({"kind": "executable", "name": name})
    pubs.append({"name": name, "key": key, "artifact": str(cache / key), "binary": str(binary), "files": {}})
report = {
    "complete": True, "implementation": "MLF",
    "cache_directory": str(cache),
    "toolchain": {
        "backend": "mlf-ncg", "system": "Darwin", "machine": "arm64",
        "runtime-path": runtime_source,
        "compiler": producer,
        "clang": {"path": clang_path, "sha256": sha(Path(clang_path))},
    },
    "probes": probes, "codegen": codegen, "commands": commands,
    "scheduler": [{"jobs": jobs}], "pending-publications": pubs,
}
(build / "build-report.json").write_text(json.dumps(report, indent=2) + "\n")
PY
    }

    if release_selected "release/bootstrap-controls/timed/backend/cli-validation"; then
      release_begin "release/bootstrap-controls/timed/backend/cli-validation"
      for args in \
        "--backend=cpp-ncg" \
        "--backend=" \
        "--backend=llvm --backend=mlf-ncg" \
        "--unknown" \
        "$work/b --through-manager --from-manager" \
        "$work/b --through-manager --through-manager" \
        "--through-manager"; do
        status=0
        # shellcheck disable=SC2086
        (cd "$project"; tools/release/timed-bootstrap.sh $args) > "$work/cli.log" 2>&1 || status=$?
        test "$status" -eq 2 || { printf 'expected exit 2 for: %s (got %s)\n' "$args" "$status" >&2; cat "$work/cli.log" >&2; exit 1; }
      done
      rm "$project/shared-sources.json"
      status=0
      (cd "$project"; tools/release/timed-bootstrap.sh --backend=mlf-ncg "$work/no-shared") > "$work/no-shared.log" 2>&1 || status=$?
      test "$status" -eq 2
      grep -F 'shared-source checkout is required for --backend=mlf-ncg' "$work/no-shared.log" >/dev/null
      printf '{}\n' > "$project/shared-sources.json"
      release_pass
    fi

    if release_group_selected "release/bootstrap-controls/timed/backend/"; then
      tproj="$work/timed-project"
      cp -R "$project" "$tproj"
      cat > "$tproj/tools/release/time-command.sh" <<'SH'
#!/usr/bin/env bash
set -euo pipefail
directory=$1 kind=$2; shift 2
sample=$(mktemp -d "$directory/commands/$kind.XXXXXX")
code=0
"$@" || code=$?
jq -n --arg kind "$kind" --argjson code "$code" \
  '{kind:$kind,phase:$kind,started_utc:"fixture",complete:true,exit_code:$code,
    wall_seconds:1,user_seconds:1,system_seconds:0,peak_rss_bytes:100}' > "$sample/result.json"
exit "$code"
SH
      cat > "$tproj/tools/release/bootstrap-manager.sh" <<'SH'
#!/usr/bin/env bash
set -euo pipefail
stage=stage1
if [ -n "${MLF_COMPILER:-}" ]; then stage=stage2; fi
printf '%s\n' "$stage:$*" >> "$TEST_STAGE_CALLS"
for b in "$@"; do :; done
mkdir -p "$b/bin"
printf '#!/bin/sh\necho emlf\n' > "$b/bin/emlf"
printf '#!/bin/sh\necho mlfpkg\n' > "$b/bin/mlfpkg"
printf '#!/bin/sh\ntest "$1" = --protocol-version\necho 1\n' > "$b/bin/mlf-build-runner"
chmod +x "$b/bin/"*
printf '%s\n' "$b/bin/emlf" > "$b/compiler.path"
printf '%s\n' "$b/bin/mlfpkg" > "$b/manager.path"
if [ "$stage" = stage2 ]; then
  clang_hash=$(shasum -a 256 "$CC" | awk '{print $1}')
  jq -n --arg hash "$clang_hash" '{complete:true,implementation:"MLF",toolchain:{clang:{sha256:$hash}}}' > "$b/build-report.json"
fi
SH
      cat > "$tproj/tools/release/ensure-build-runner.sh" <<'SH'
#!/bin/sh
printf '#!/bin/sh\necho 1\n' > "$1/mlf-build-runner"
chmod +x "$1/mlf-build-runner"
SH
      cat > "$tproj/tools/release/verify-bootstrap-bridge.py" <<'SH'
#!/usr/bin/env python3
import os
from pathlib import Path
import sys
Path(os.environ["TEST_VERIFY_CALLS"]).open("a").write(" ".join(sys.argv[1:]) + "\n")
if os.environ.get("TEST_VERIFY_FAIL") == "1":
    sys.exit("forced backend mismatch")
SH
      cat > "$tproj/mlfpkg" <<'SH'
#!/usr/bin/env bash
set -euo pipefail
printf 'stage3:%s\n' "$*" >> "$TEST_STAGE_CALLS"
compiler= clang= runtime= build= saw_build=0
while [ "$#" -gt 0 ]; do
  case "$1" in
    --compiler) compiler=$2; shift 2 ;;
    --clang) clang=$2; shift 2 ;;
    --runtime) runtime=$2; shift 2 ;;
    --build-dir) build=$2; shift 2 ;;
    --backend=*) test "$saw_build" -eq 0 || exit 91; shift ;;
    build) saw_build=1; shift ;;
    *) shift ;;
  esac
done
mkdir -p "$build/bin"
printf '#!/bin/sh\necho emlf\n' > "$build/bin/emlf"
printf '#!/bin/sh\necho mlfpkg\n' > "$build/bin/mlfpkg"
chmod +x "$build/bin/"*
case "${TEST_REPORT_MODE:-llvm}" in
  llvm) printf '{"complete":true,"implementation":"MLF"}\n' > "$build/build-report.json" ;;
  llvm-claims-ncg) printf '{"complete":true,"implementation":"MLF","toolchain":{"backend":"mlf-ncg"}}\n' > "$build/build-report.json" ;;
  ncg) "$TEST_WRITE_DIRECT" "$build" "$compiler" "$clang" "$runtime" "emlf,mlfpkg" ;;
  ncg-tampered)
    "$TEST_WRITE_DIRECT" "$build" "$compiler" "$clang" "$runtime" "emlf,mlfpkg"
    obj=$(jq -r '.codegen[0].object.path' "$build/build-report.json")
    printf 'corrupt' > "$obj" ;;
esac
SH
      chmod +x "$tproj/mlfpkg" "$tproj/tools/release/"*.sh "$tproj/tools/release/verify-bootstrap-bridge.py"
      cat > "$work/write-direct.sh" <<SH
#!/usr/bin/env bash
set -euo pipefail
$(declare -f write_direct_fixture)
write_direct_fixture "\$@"
SH
      chmod +x "$work/write-direct.sh"
      git -C "$tproj" add -A
      git -C "$tproj" -c user.name=fixture -c user.email=fixture@example.invalid commit -qm timed-backend

      if release_selected "release/bootstrap-controls/timed/backend/default-llvm"; then
        release_begin "release/bootstrap-controls/timed/backend/default-llvm"
        calls="$work/calls-default-llvm"
        (cd "$tproj"; TEST_STAGE_CALLS="$calls" TEST_REPORT_MODE=llvm GITHUB_ENV="$work/env-default-llvm" \
          GITHUB_STEP_SUMMARY= tools/release/timed-bootstrap.sh "$work/b-default-llvm") > "$work/b-default-llvm.log" 2>&1
        if grep -F -- '--backend=' "$calls"; then exit 1; fi
        jq -e '.backend == "llvm"' "$work/b-default-llvm/timing/context.json" >/dev/null
        status=0
        (cd "$tproj"; TEST_STAGE_CALLS="$work/calls-bad-llvm" TEST_REPORT_MODE=llvm-claims-ncg \
          GITHUB_ENV="$work/env-bad-llvm" GITHUB_STEP_SUMMARY= \
          tools/release/timed-bootstrap.sh "$work/b-bad-llvm") > "$work/b-bad-llvm.log" 2>&1 || status=$?
        test "$status" -ne 0
        release_pass
      fi

      if release_selected "release/bootstrap-controls/timed/backend/explicit-llvm"; then
        release_begin "release/bootstrap-controls/timed/backend/explicit-llvm"
        calls="$work/calls-explicit-llvm"
        (cd "$tproj"; TEST_STAGE_CALLS="$calls" TEST_REPORT_MODE=llvm GITHUB_ENV="$work/env-explicit-llvm" \
          GITHUB_STEP_SUMMARY= tools/release/timed-bootstrap.sh --backend=llvm "$work/b-explicit-llvm") > "$work/b-explicit-llvm.log" 2>&1
        if grep -F -- '--backend=' "$calls"; then exit 1; fi
        jq -e '.backend == "llvm"' "$work/b-explicit-llvm/timing/context.json" >/dev/null
        release_pass
      fi

      if release_selected "release/bootstrap-controls/timed/backend/mlf-ncg"; then
        release_begin "release/bootstrap-controls/timed/backend/mlf-ncg"
        calls="$work/calls-ncg"
        (cd "$tproj"; TEST_STAGE_CALLS="$calls" TEST_REPORT_MODE=ncg TEST_WRITE_DIRECT="$work/write-direct.sh" \
          GITHUB_ENV="$work/env-ncg" GITHUB_STEP_SUMMARY= \
          tools/release/timed-bootstrap.sh --backend=mlf-ncg "$work/b-ncg") > "$work/b-ncg.log" 2>&1
        grep -Fx "stage1:--backend=mlf-ncg $work/b-ncg/current-seed" "$calls" >/dev/null
        grep -Fx "stage2:--backend=mlf-ncg $work/b-ncg/manager-bootstrap" "$calls" >/dev/null
        grep -F -- "--backend=mlf-ncg --timeout 21600 --locked --build-dir $work/b-ncg build" "$calls" >/dev/null
        jq -e '.backend == "mlf-ncg"' "$work/b-ncg/timing/context.json" >/dev/null
        status=0
        (cd "$tproj"; TEST_STAGE_CALLS="$work/calls-ncg-bad" TEST_REPORT_MODE=llvm \
          GITHUB_ENV="$work/env-ncg-bad" GITHUB_STEP_SUMMARY= \
          tools/release/timed-bootstrap.sh --backend=mlf-ncg "$work/b-ncg-bad") > "$work/b-ncg-bad.log" 2>&1 || status=$?
        test "$status" -ne 0
        status=0
        (cd "$tproj"; TEST_STAGE_CALLS="$work/calls-ncg-tampered" TEST_REPORT_MODE=ncg-tampered \
          TEST_WRITE_DIRECT="$work/write-direct.sh" GITHUB_ENV="$work/env-ncg-tampered" GITHUB_STEP_SUMMARY= \
          tools/release/timed-bootstrap.sh --backend=mlf-ncg "$work/b-ncg-tampered") > "$work/b-ncg-tampered.log" 2>&1 || status=$?
        test "$status" -ne 0
        release_pass
      fi

      if release_selected "release/bootstrap-controls/timed/backend/checkpoint-handoff"; then
        release_begin "release/bootstrap-controls/timed/backend/checkpoint-handoff"
        vcalls="$work/verify-calls"
        (cd "$tproj"; TEST_STAGE_CALLS="$work/calls-handoff" TEST_VERIFY_CALLS="$vcalls" \
          tools/release/timed-bootstrap.sh --backend=mlf-ncg "$work/b-handoff" --through-manager) > "$work/handoff-prod.log" 2>&1
        grep -Fx "$work/b-handoff producer --backend mlf-ncg" "$vcalls" >/dev/null
        (cd "$tproj"; TEST_STAGE_CALLS="$work/calls-handoff-resume" TEST_VERIFY_CALLS="$vcalls" \
          TEST_REPORT_MODE=ncg TEST_WRITE_DIRECT="$work/write-direct.sh" \
          MLF_TEST_SUITE=bootstrap-macos-native MLF_TEST_EVENTS="$work/resume.events.jsonl" \
          GITHUB_ENV="$work/env-handoff" GITHUB_STEP_SUMMARY= \
          tools/release/timed-bootstrap.sh --backend=mlf-ncg "$work/b-handoff" --from-manager) > "$work/handoff-resume.log" 2>&1
        grep -Fx "$work/b-handoff resume --backend mlf-ncg" "$vcalls" >/dev/null
        # Default llvm handoff passes --backend llvm
        (cd "$tproj"; TEST_STAGE_CALLS="$work/calls-handoff-llvm" TEST_VERIFY_CALLS="$vcalls" \
          tools/release/timed-bootstrap.sh "$work/b-handoff-llvm" --through-manager) > "$work/handoff-llvm.log" 2>&1
        grep -Fx "$work/b-handoff-llvm producer --backend llvm" "$vcalls" >/dev/null
        # Verifier mismatch aborts resume before stage 3
        status=0
        (cd "$tproj"; TEST_STAGE_CALLS="$work/calls-handoff-fail" TEST_VERIFY_CALLS="$vcalls" TEST_VERIFY_FAIL=1 \
          MLF_TEST_SUITE=bootstrap-macos-native MLF_TEST_EVENTS="$work/resume-fail.events.jsonl" \
          tools/release/timed-bootstrap.sh --backend=mlf-ncg "$work/b-handoff" --from-manager) > "$work/handoff-fail.log" 2>&1 || status=$?
        test "$status" -ne 0
        test ! -e "$work/calls-handoff-fail"
        release_pass
      fi
    fi

    if release_selected "release/bootstrap-controls/manager/backend-cli-validation"; then
      release_begin "release/bootstrap-controls/manager/backend-cli-validation"
      for args in \
        "--backend=cpp-ncg $work/m1" \
        "--backend= $work/m2" \
        "--backend=llvm --backend=mlf-ncg $work/m3" \
        "--backend mlf-ncg $work/m4" \
        "$work/m5 extra" \
        "$work/m6 --backend=mlf-ncg"; do
        status=0
        # shellcheck disable=SC2086
        "$project/tools/release/bootstrap-manager.sh" $args > "$work/mcli.log" 2>&1 || status=$?
        test "$status" -eq 2 || { printf 'expected exit 2 for: %s (got %s)\n' "$args" "$status" >&2; exit 1; }
      done
      for pair in "Linux:x86_64" "Linux:aarch64"; do
        sys_name=${pair%%:*}
        mach_name=${pair#*:}
        seed_stub="$work/seed-$sys_name-$mach_name"
        cat > "$project/tools/shared/build_native_seed.py" <<'PY'
from pathlib import Path
import sys
out = Path(sys.argv[-1])
out.mkdir(parents=True, exist_ok=True)
(out / "manager.path").write_text(str(out / "bin/mlfpkg") + "\n")
PY
        TEST_UNAME_S="$sys_name" TEST_UNAME_M="$mach_name" "$project/tools/release/bootstrap-manager.sh" --backend=mlf-ncg "$seed_stub" >/dev/null
      done
      for pair in "Darwin:x86_64" "Linux:riscv64"; do
        sys_name=${pair%%:*}
        mach_name=${pair#*:}
        status=0
        TEST_UNAME_S="$sys_name" TEST_UNAME_M="$mach_name" "$project/tools/release/bootstrap-manager.sh" --backend=mlf-ncg "$work/m-bad-$sys_name-$mach_name" > "$work/m-bad.log" 2>&1 || status=$?
        test "$status" -eq 2
        grep -F 'Darwin arm64, Linux x86_64, or Linux aarch64' "$work/m-bad.log" >/dev/null
      done
      release_pass
    fi

    if release_selected "release/bootstrap-controls/manager/stage1-backend"; then
      release_begin "release/bootstrap-controls/manager/stage1-backend"
      cat > "$project/tools/shared/build_native_seed.py" <<'PY'
import os
from pathlib import Path
import sys

out = Path(sys.argv[-1])
out.mkdir(parents=True, exist_ok=True)
(out / "manager.path").write_text(str(out / "bin/mlfpkg") + "\n")
Path(os.environ["TEST_SEED_CALLS"]).open("a").write(" ".join(sys.argv[1:]) + "\n")
PY
      calls="$work/seed-calls"
      unset MLF_COMPILER MLF_PACKAGE_MANAGER
      TEST_SEED_CALLS="$calls" "$project/tools/release/bootstrap-manager.sh" "$work/s1-default" >/dev/null
      TEST_SEED_CALLS="$calls" "$project/tools/release/bootstrap-manager.sh" --backend=llvm "$work/s1-llvm" >/dev/null
      TEST_SEED_CALLS="$calls" "$project/tools/release/bootstrap-manager.sh" --backend=mlf-ncg "$work/s1-ncg" >/dev/null
      grep -Fx -- "$work/s1-default" "$calls" >/dev/null
      grep -Fx -- "$work/s1-llvm" "$calls" >/dev/null
      grep -Fx -- "--backend=mlf-ncg $work/s1-ncg" "$calls" >/dev/null
      release_pass
    fi

    if release_selected "release/bootstrap-controls/manager/mlf-ncg-stage2"; then
      release_begin "release/bootstrap-controls/manager/mlf-ncg-stage2"
      mkdir -p "$work/wrapper"
      printf '#!/bin/sh\necho wrapper\n' > "$work/wrapper/clang"
      printf '#!/bin/sh\nprintf "MLF/shared-haskell-v1 native-MLF\\n"\n' > "$work/s2-compiler"
      cat > "$project/tools/release/ensure-build-runner.sh" <<'SH'
#!/bin/sh
printf '#!/bin/sh\necho 1\n' > "$1/mlf-build-runner"
chmod +x "$1/mlf-build-runner"
SH
      cat > "$work/write-direct-s2.sh" <<SH
#!/usr/bin/env bash
set -euo pipefail
$(declare -f write_direct_fixture)
write_direct_fixture "\$@"
SH
      cat > "$work/s2-manager" <<'SH'
#!/usr/bin/env bash
set -euo pipefail
if [ "${1:-}" = --implementation-identity ]; then
  printf 'MLF/shared-haskell-v1 native-MLF\n'
  exit 0
fi
printf '%s\n' "$*" >> "$TEST_S2_CALLS"
compiler= clang= runtime= build= saw_build=0
while [ "$#" -gt 0 ]; do
  case "$1" in
    --compiler) compiler=$2; shift 2 ;;
    --clang) clang=$2; shift 2 ;;
    --runtime) runtime=$2; shift 2 ;;
    --build-dir) build=$2; shift 2 ;;
    --backend=*) test "$saw_build" -eq 0 || exit 91; shift ;;
    build) saw_build=1; shift ;;
    *) shift ;;
  esac
done
mkdir -p "$build/bin"
cp "$0" "$build/bin/mlfpkg"
case "$TEST_S2_MODE" in
  ncg) "$TEST_WRITE_DIRECT" "$build" "$compiler" "$clang" "$runtime" "mlfpkg" ;;
  ncg-tampered)
    "$TEST_WRITE_DIRECT" "$build" "$compiler" "$clang" "$runtime" "mlfpkg"
    obj=$(jq -r '.codegen[0].object.path' "$build/build-report.json")
    printf 'corrupt' > "$obj" ;;
  ncg-wrong-clang)
    "$TEST_WRITE_DIRECT" "$build" "$compiler" "$TEST_WRONG_CLANG" "$runtime" "mlfpkg" ;;
  llvm) printf '{"complete":true,"implementation":"MLF"}\n' > "$build/build-report.json" ;;
  llvm-claims-ncg) printf '{"complete":true,"implementation":"MLF","toolchain":{"backend":"mlf-ncg"}}\n' > "$build/build-report.json" ;;
esac
SH
      chmod +x "$work/wrapper/clang" "$work/s2-compiler" "$work/s2-manager" "$work/write-direct-s2.sh" "$project/tools/release/ensure-build-runner.sh"
      export MLF_COMPILER="$work/s2-compiler" MLF_PACKAGE_MANAGER="$work/s2-manager" CC="$work/wrapper/clang"
      export TEST_WRITE_DIRECT="$work/write-direct-s2.sh" TEST_WRONG_CLANG="$work/bin/clang"

      TEST_S2_CALLS="$work/s2-calls-ncg" TEST_S2_MODE=ncg \
        "$project/tools/release/bootstrap-manager.sh" --backend=mlf-ncg "$work/s2-ncg" >/dev/null
      grep -F -- "--backend=mlf-ncg --timeout 21600 --locked --build-dir $work/s2-ncg build --target mlfpkg" "$work/s2-calls-ncg" >/dev/null
      jq -e '.complete == true and .backend == "mlf-ncg" and (.object_trace.units | length) == 2' "$work/s2-ncg/bootstrap.json" >/dev/null

      for bad_mode in llvm ncg-tampered ncg-wrong-clang; do
        status=0
        TEST_S2_CALLS="$work/s2-calls-bad-$bad_mode" TEST_S2_MODE="$bad_mode" \
          "$project/tools/release/bootstrap-manager.sh" --backend=mlf-ncg "$work/s2-bad-$bad_mode" > "$work/s2-bad-$bad_mode.log" 2>&1 || status=$?
        test "$status" -ne 0
        test ! -e "$work/s2-bad-$bad_mode/bootstrap.json"
      done

      TEST_S2_CALLS="$work/s2-calls-llvm" TEST_S2_MODE=llvm \
        "$project/tools/release/bootstrap-manager.sh" "$work/s2-llvm" >/dev/null
      if grep -F -- '--backend=' "$work/s2-calls-llvm"; then exit 1; fi
      jq -e '.complete == true and .backend == "llvm" and (has("object_trace") | not)' "$work/s2-llvm/bootstrap.json" >/dev/null

      status=0
      TEST_S2_CALLS="$work/s2-calls-llvm-bad" TEST_S2_MODE=llvm-claims-ncg \
        "$project/tools/release/bootstrap-manager.sh" --backend=llvm "$work/s2-llvm-bad" > "$work/s2-llvm-bad.log" 2>&1 || status=$?
      test "$status" -ne 0
      test ! -e "$work/s2-llvm-bad/bootstrap.json"
      release_pass
    fi
  )
fi
if release_selected "release/bootstrap-controls/backend/native-ci-and-pr-smoke"; then
  (
    release_begin "release/bootstrap-controls/backend/native-ci-and-pr-smoke"
    work=$(mktemp -d "${TMPDIR:-/tmp}/mlf-backend-prop.XXXXXXXX")
    work=$(cd -- "$work" && pwd -P)
    trap 'rm -rf "$work"' EXIT
    project="$work/repo"
    mkdir -p "$project/tools/release" "$project/tools/testing" "$project/.mlf-build/bin" "$project/runtime" "$work/bin"
    cp "$root/tools/release/native-ci.sh" "$root/tools/release/pr-smoke.sh" "$project/tools/release/"
    chmod +x "$project/tools/release/native-ci.sh" "$project/tools/release/pr-smoke.sh"
    printf '{}\n' > "$project/shared-sources.json"
    printf ':\n' > "$project/tools/release/native-environment.sh"
    printf ':\n' > "$project/tools/release/qualification-jobs.sh"
    printf '// runtime\n' > "$project/runtime/mlf_runtime.c"
    cat > "$work/bin/python3" <<'PY'
#!/bin/sh
printf 'python3 %s | MLF_BACKEND=%s\n' "$*" "${MLF_BACKEND-<unset>}" > "$TEST_PYTHON_LOG"
exit 0
PY
    cat > "$project/tools/release/pr-smoke.sh.capture" <<'CAP'
#!/bin/sh
printf 'pr-smoke %s | MLF_BACKEND=%s\n' "$*" "${MLF_BACKEND-<unset>}" > "$TEST_SMOKE_LOG"
exit 0
CAP
    chmod +x "$work/bin/python3" "$project/tools/release/pr-smoke.sh.capture"

    # 1. Fixed-LLVM groups fail closed on --backend=mlf-ncg and MLF_BACKEND=mlf-ncg.
    for g in source-smoke extended-pr-smoke; do
      rm -f "$work/python.log"
      status=0
      (cd "$project" && PATH="$work/bin:$PATH" TEST_PYTHON_LOG="$work/python.log" \
        tools/release/native-ci.sh "$g" --backend=mlf-ncg) > "$work/$g.out" 2> "$work/$g.err" || status=$?
      test "$status" -eq 2
      test ! -e "$work/python.log"
      status=0
      (cd "$project" && PATH="$work/bin:$PATH" TEST_PYTHON_LOG="$work/python.log" \
        MLF_BACKEND=mlf-ncg tools/release/native-ci.sh "$g") > "$work/$g-env.out" 2> "$work/$g-env.err" || status=$?
      test "$status" -eq 2
      test ! -e "$work/python.log"
    done

    # 2. self-host forwards --backend=mlf-ncg and lets explicit --backend=llvm override inherited MLF_BACKEND=mlf-ncg.
    rm -f "$work/python.log"
    (cd "$project" && PATH="$work/bin:$PATH" TEST_PYTHON_LOG="$work/python.log" \
      tools/release/native-ci.sh self-host --backend=mlf-ncg)
    grep -Fx 'python3 -B tools/testing/run.py self-host-native -- --backend=mlf-ncg | MLF_BACKEND=mlf-ncg' "$work/python.log" >/dev/null
    rm -f "$work/python.log"
    (cd "$project" && PATH="$work/bin:$PATH" TEST_PYTHON_LOG="$work/python.log" \
      MLF_BACKEND=mlf-ncg tools/release/native-ci.sh self-host --backend=llvm)
    grep -Fx 'python3 -B tools/testing/run.py self-host-native -- --backend=llvm | MLF_BACKEND=llvm' "$work/python.log" >/dev/null

    cp "$project/tools/release/pr-smoke.sh" "$work/real-pr-smoke.sh"
    cp "$project/tools/release/pr-smoke.sh.capture" "$project/tools/release/pr-smoke.sh"
    (cd "$project" && TEST_SMOKE_LOG="$work/smoke.log" \
      MLF_BACKEND=mlf-ncg tools/release/native-ci.sh pr-smoke --backend=llvm)
    grep -Fx 'pr-smoke --backend=llvm | MLF_BACKEND=llvm' "$work/smoke.log" >/dev/null
    cp "$work/real-pr-smoke.sh" "$project/tools/release/pr-smoke.sh"

    # 3. Non-shared-candidate native-ci.sh parity --backend=mlf-ncg builds tools with
    #    --backend=mlf-ncg, invokes compiler-tests directly, and checks verification.json.
    cat > "$project/mlfpkg" <<'PKG'
#!/bin/sh
printf 'mlfpkg %s | MLF_BACKEND=%s\n' "$*" "${MLF_BACKEND-<unset>}" >> "$TEST_CALLS"
exit 0
PKG
    cat > "$project/.mlf-build/bin/compiler-tests" <<'CT'
#!/bin/sh
printf 'compiler-tests %s | MLF_BACKEND=%s\n' "$*" "${MLF_BACKEND-<unset>}" >> "$TEST_CALLS"
group=$1
mkdir -p ".mlf-build/compiler-tests/$group"
case "$TEST_VERIF_MODE" in
  ncg) printf '{"backend":"mlf-ncg"}\n' > ".mlf-build/compiler-tests/$group/verification.json" ;;
  llvm) printf '{"backend":"llvm"}\n' > ".mlf-build/compiler-tests/$group/verification.json" ;;
  missing) printf '{}\n' > ".mlf-build/compiler-tests/$group/verification.json" ;;
esac
exit 0
CT
    cat > "$project/.mlf-build/bin/emlf" <<'EMLF'
#!/bin/sh
exit 0
EMLF
    cp "$project/.mlf-build/bin/emlf" "$project/.mlf-build/bin/mlfpkg"
    chmod +x "$project/mlfpkg" "$project/.mlf-build/bin/compiler-tests" "$project/.mlf-build/bin/emlf" "$project/.mlf-build/bin/mlfpkg"
    : > "$work/calls.log"
    (cd "$project" && TEST_CALLS="$work/calls.log" TEST_VERIF_MODE=ncg \
      MLF_COMPILER="$project/.mlf-build/bin/emlf" MLF_PACKAGE_MANAGER="$project/.mlf-build/bin/mlfpkg" \
      tools/release/native-ci.sh parity --backend=mlf-ncg)
    grep -F 'mlfpkg --runtime ' "$work/calls.log" | grep -F ' --backend=mlf-ncg build --target emlf --target mlfpkg --target compiler-tests | MLF_BACKEND=mlf-ncg' >/dev/null
    grep -F 'compiler-tests parity --backend=mlf-ncg ' "$work/calls.log" | grep -F ' | MLF_BACKEND=mlf-ncg' >/dev/null
    for bad_verif in llvm missing; do
      status=0
      (cd "$project" && TEST_CALLS="$work/calls.log" TEST_VERIF_MODE="$bad_verif" \
        MLF_COMPILER="$project/.mlf-build/bin/emlf" MLF_PACKAGE_MANAGER="$project/.mlf-build/bin/mlfpkg" \
        tools/release/native-ci.sh parity --backend=mlf-ncg) > "$work/$bad_verif.out" 2> "$work/$bad_verif.err" || status=$?
      test "$status" -eq 1
    done

    # 4. Bidirectional pr-smoke.sh propagation with fake inner scripts.
    cat > "$project/tools/release/prepare-smoke-tools.sh" <<'PST'
prepare_smoke_tools() {
  compiler="$1/fake-emlf"
  manager="$1/fake-mlfpkg"
  export MLF_BUILD_RUNNER="$1/fake-runner"
  producer_identity="MLF/shared-haskell-v1 native-MLF"
  producer_report="$1/producer.json"
  mkdir -p "$1"
  printf '#!/bin/sh\nexit 0\n' > "$compiler"
  printf '#!/bin/sh\nexit 0\n' > "$manager"
  printf '#!/bin/sh\nexit 0\n' > "$MLF_BUILD_RUNNER"
  chmod +x "$compiler" "$manager" "$MLF_BUILD_RUNNER"
  printf '{}\n' > "$producer_report"
}
PST
    cat > "$project/tools/release/pr-smoke-cli.sh" <<'CLI'
#!/bin/sh
printf 'cli %s | MLF_BACKEND=%s\n' "$*" "${MLF_BACKEND-<unset>}" >> "$TEST_SMOKE_CALLS"
for a in "$@"; do last=$a; done
shift $(($# - 2))
compiler=$1; out=$2
mkdir -p "$out"
ch=$(shasum -a 256 "$compiler" | awk '{print $1}')
jq -n --arg c "$ch" --arg b "${MLF_BACKEND:-llvm}" \
  '{complete:true,compiler_sha256:$c,cases:8,accepted:2,rejected:2,runtime:3,invalid_target:1,backends:["interpreter",$b]}' > "$out/result.json"
CLI
    cat > "$project/tools/release/pr-smoke-packages.sh" <<'SPKG'
#!/bin/sh
printf 'pkg %s | MLF_BACKEND=%s\n' "$*" "${MLF_BACKEND-<unset>}" >> "$TEST_SMOKE_CALLS"
shift $(($# - 3))
compiler=$1; manager=$2; out=$3
mkdir -p "$out"
ch=$(shasum -a 256 "$compiler" | awk '{print $1}')
mh=$(shasum -a 256 "$manager" | awk '{print $1}')
rh=$(shasum -a 256 "$MLF_BUILD_RUNNER" | awk '{print $1}')
jq -n --arg c "$ch" --arg m "$mh" --arg r "$rh" --arg b "${MLF_BACKEND:-llvm}" \
  '{complete:true,compiler_sha256:$c,manager_sha256:$m,build_runner_sha256:$r,build_runner_protocol:1,jobs:2,cases:3,backends:["interpreter",$b]}' > "$out/result.json"
SPKG
    chmod +x "$project/tools/release/pr-smoke-cli.sh" "$project/tools/release/pr-smoke-packages.sh"
    cat > "$work/bin/git" <<'GIT'
#!/bin/sh
echo 0000000000000000000000000000000000000000
GIT
    chmod +x "$work/bin/git"
    : > "$work/smoke-llvm.log"
    (cd "$project" && PATH="$work/bin:$PATH" TEST_SMOKE_CALLS="$work/smoke-llvm.log" \
      MLF_BACKEND=mlf-ncg tools/release/pr-smoke.sh --backend=llvm) >/dev/null
    grep -F 'cli --backend=llvm ' "$work/smoke-llvm.log" | grep -F ' | MLF_BACKEND=llvm' >/dev/null
    grep -F 'pkg --backend=llvm ' "$work/smoke-llvm.log" | grep -F ' | MLF_BACKEND=llvm' >/dev/null
    : > "$work/smoke-ncg.log"
    (cd "$project" && PATH="$work/bin:$PATH" TEST_SMOKE_CALLS="$work/smoke-ncg.log" \
      MLF_BACKEND=llvm tools/release/pr-smoke.sh --backend=mlf-ncg) >/dev/null
    grep -F 'cli --backend=mlf-ncg ' "$work/smoke-ncg.log" | grep -F ' | MLF_BACKEND=mlf-ncg' >/dev/null
    grep -F 'pkg --backend=mlf-ncg ' "$work/smoke-ncg.log" | grep -F ' | MLF_BACKEND=mlf-ncg' >/dev/null
    release_pass
  )
fi
printf 'Bootstrap dispatch, timed transition, explicit seed, and manager identity controls passed.\n'
