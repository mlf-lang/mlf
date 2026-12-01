#!/usr/bin/env bash
# Control-only launch contracts. No MLF or native compiler is executed.
set -euo pipefail
. "$(dirname -- "$0")/test-events.sh" release-shared-bootstrap-dispatch
root=$(cd -- "$(dirname -- "$0")/../.." && pwd)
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
release_begin "release/shared-bootstrap-dispatch/shared-dispatch"
"$project/scripts/bootstrap-async.sh" --verify-seed-only > "$work/default.out"
test "$(head -1 "$TEST_DISPATCH")" = "$project/.mlf-build/async-bootstrap"
test "$(tail -1 "$TEST_DISPATCH")" = --verify-seed-only
MLF_ASYNC_BOOTSTRAP_DIR="$work/custom" "$project/scripts/bootstrap-async.sh" > "$work/custom.out"
test "$(cat "$work/custom.out")" = "$work/custom/stage2"
echo 'PASS shared bootstrap dispatch preserves directory and arguments'
release_pass
release_begin "release/shared-bootstrap-dispatch/current-async-capabilities"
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
release_begin "release/shared-bootstrap-dispatch/source-change-and-retry"
(
  cp "$root/tools/shared/"{prepare_current_async,prepare_async_ghc,build_native_seed,test_direct}.py "$project/tools/shared/"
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
    echo 'Changed source accepted during capability checks' >&2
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
release_begin "release/shared-bootstrap-dispatch/released-seed"
status=0
MLF_PACKAGE_BOOTSTRAP_DIR="$work/rejected" "$project/scripts/bootstrap-package.sh" > "$work/rejected.out" 2> "$work/rejected.err" || status=$?
test "$status" -eq 2
grep -F 'tools/shared/build_native_seed.py' "$work/rejected.err" >/dev/null
test ! -e "$TEST_EMISSION"
echo 'PASS shared package bootstrap rejects a released seed before emission'
release_pass
for TEST_MODE in native-MLF GHC; do
  release_begin "release/shared-bootstrap-dispatch/producer/$TEST_MODE"
  export TEST_MODE
  MLF_PACKAGE_BOOTSTRAP_DIR="$work/package-$TEST_MODE" "$project/scripts/bootstrap-package.sh" > "$work/package-$TEST_MODE.out"
  grep -F -- '--emit-llvm-gc package/MLF/Entry/Mlfpkg.hs' "$TEST_EMISSION" >/dev/null
  test -x "$(cat "$work/package-$TEST_MODE.out")"
  echo "PASS shared package launch with $TEST_MODE identity"
  release_pass
done
release_begin "release/shared-bootstrap-dispatch/legacy-dispatch"
rm "$project/shared-sources.json"
export TEST_MODE=legacy
MLF_PACKAGE_BOOTSTRAP_DIR="$work/package-legacy" "$project/scripts/bootstrap-package.sh" > "$work/package-legacy.out"
grep -F -- '--emit-llvm-gc package/Main.emlf' "$TEST_EMISSION" >/dev/null
echo 'PASS legacy package launch remains unchanged without shared manifest'
release_pass
