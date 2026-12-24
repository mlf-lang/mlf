#!/usr/bin/env bash
set -euo pipefail
backend=llvm
seen_backend=0
while [ "$#" -gt 0 ]; do
  case "$1" in
    --backend=*)
      if [ "$seen_backend" -eq 1 ]; then printf '%s\n' 'Duplicate --backend option.' >&2; exit 2; fi
      backend=${1#--backend=}
      case "$backend" in
        llvm|mlf-ncg) ;;
        *) printf 'Unsupported backend: %s\n' "$backend" >&2; exit 2 ;;
      esac
      seen_backend=1
      shift
      ;;
    --) shift; break ;;
    -*) printf 'Usage: %s [--backend=llvm|mlf-ncg] PACKAGE_DIR\n' "$0" >&2; exit 2 ;;
    *) break ;;
  esac
done
test "$#" -eq 1 || { printf 'Usage: %s [--backend=llvm|mlf-ncg] PACKAGE_DIR\n' "$0" >&2; exit 2; }
if [ -n "${MLF_BACKEND:-}" ] && [ "$MLF_BACKEND" != "$backend" ]; then
  printf 'Conflicting MLF_BACKEND=%s and --backend=%s.\n' "$MLF_BACKEND" "$backend" >&2
  exit 2
fi
release_begin() { :; }
release_pass() { :; }
if [ "${MLF_TEST_SUITE:-}" = sdk-smoke-posix ]; then
  . "$(dirname -- "$0")/test-events.sh" sdk-smoke-posix
fi
release_begin sdk/posix/relocated-install
# Relocation must discover the packaged helper without a checkout override.
unset MLF_BUILD_RUNNER MLF_BUILD_REPORT
package=$(cd -- "${1:?package directory required}" && pwd)
work=$(mktemp -d "${TMPDIR:-/tmp}/mlf release smoke.XXXXXX")
trap 'rm -rf "$work"' EXIT
"$package/install.sh" "$work/prefix with ' quote" >/dev/null
bin="$work/prefix with ' quote/bin"
cd "$work"
release_pass
release_begin sdk/posix/versions
"$bin/emlf" --version
"$bin/mlfpkg" --version
release_pass
release_begin sdk/posix/compiler-and-helper
runner=$(find "$work/prefix with ' quote/lib/mlf" -name mlf-build-runner -type f)
test "$("$runner" --protocol-version)" = 1
"$bin/emlf" --type --expr '\x -> x' | grep -q -- '->'
release_pass
release_begin sdk/posix/interpreter
cat > Main.emlf <<'MLF'
module Main where
import Message
main = putStrLn message
MLF
cat > Message.emlf <<'MLF'
module Message where
message = "native release"
MLF
printf 'native release\n' > expected
"$bin/emlf" --run Main.emlf > interpreted
cmp expected interpreted
release_pass
release_begin "sdk/posix/$backend"
# pkg-config emits native linker flags, as in the seed bootstrap script.
if [ "$backend" = mlf-ncg ]; then
  target_triple=$(clang -dumpmachine)
  test -n "$target_triple"
  "$bin/emlf" --emit-object --target "$target_triple" --object main.o Main.emlf
  test -s main.o
  test ! -e main.ll
  runtime=$("$bin/emlf" --llvm-runtime)
  # shellcheck disable=SC2046
  clang -O2 -std=c11 $(pkg-config --cflags gmp) -c "$runtime" -o runtime.o
  # shellcheck disable=SC2046
  clang -O2 main.o runtime.o $(pkg-config --libs gmp) -lm -o native
else
  "$bin/emlf" --emit-llvm Main.emlf > main.ll
  runtime=$("$bin/emlf" --llvm-runtime)
  # shellcheck disable=SC2046
  clang -O2 -std=c11 $(pkg-config --cflags gmp) -c "$runtime" -o runtime.o
  # shellcheck disable=SC2046
  clang -O2 -Wno-override-module main.ll runtime.o $(pkg-config --libs gmp) -lm -o native
fi
./native > compiled
cmp expected compiled
release_pass
release_begin sdk/posix/package-test
cat > mlf-package.json <<'JSON'
{"format":1,"name":"release-smoke","version":"0.1.0","library":{"modules":{"Message":"Message.emlf"}},"executables":{"hello":{"main":"Main.emlf"}},"tests":{"hello":{"main":"Main.emlf","stdout":"native release\n"}}}
JSON
expected_compiler_sha=$(jq -er '.compiler_sha256 | strings | select(test("^[0-9a-f]{64}$"))' "$package/release.json")
version=$(cat "$package/VERSION")
commit=$(cat "$package/COMMIT")
expected_compiler_dir=$(CDPATH='' cd -- "$work/prefix with ' quote/lib/mlf/$version-$commit/libexec" && pwd -P)
expected_compiler_path="$expected_compiler_dir/emlf"
test -f "$expected_compiler_path"
verify_package_report() {
  local report_path=$1
  if [ "$backend" = mlf-ncg ]; then
    jq -e --arg expected_sha "$expected_compiler_sha" --arg expected_path "$expected_compiler_path" \
      '.complete == true and .toolchain.backend == "mlf-ncg" and .toolchain.compiler.sha256 == $expected_sha and .toolchain.compiler.path == $expected_path and (.toolchain.compiler.path | endswith("/libexec/emlf")) and (.tests | length > 0) and all(.tests[]; .passed == true and .backends == ["interpreter", "mlf-ncg"])' \
      "$report_path" >/dev/null
  else
    jq -e --arg expected_sha "$expected_compiler_sha" --arg expected_path "$expected_compiler_path" \
      '.complete == true and .toolchain.compiler.sha256 == $expected_sha and .toolchain.compiler.path == $expected_path and (.toolchain.compiler.path | endswith("/libexec/emlf")) and (.tests | length > 0) and all(.tests[]; .passed == true)' \
      "$report_path" >/dev/null
  fi
}
if [ "$backend" = mlf-ncg ]; then
  MLF_COMPILER="$bin/emlf" "$bin/mlfpkg" --jobs 2 --backend=mlf-ncg --build-dir "$work/pkg-build" test > package.log
  env -u MLF_COMPILER PATH="$bin:$PATH" mlfpkg --jobs 2 --backend=mlf-ncg --build-dir "$work/pkg-build-path" test > package-path.log
else
  MLF_COMPILER="$bin/emlf" "$bin/mlfpkg" --jobs 2 --build-dir "$work/pkg-build" test > package.log
  env -u MLF_COMPILER PATH="$bin:$PATH" mlfpkg --jobs 2 --build-dir "$work/pkg-build-path" test > package-path.log
fi
verify_package_report "$work/pkg-build/build-report.json"
verify_package_report "$work/pkg-build-path/build-report.json"
grep -q 'test passed' package.log
grep -q 'test passed' package-path.log
release_pass
release_begin sdk/posix/reinstall
# A second install is safe, and an unrelated existing command is preserved.
"$package/install.sh" "$work/prefix with ' quote" >/dev/null
release_pass
release_begin sdk/posix/conflict
mkdir -p "$work/conflict/bin"
printf 'unrelated\n' > "$work/conflict/bin/emlf"
if "$package/install.sh" "$work/conflict" > conflict.log 2>&1; then
  printf '%s\n' 'Installer replaced an unrelated command.' >&2; false
fi
test "$(cat "$work/conflict/bin/emlf")" = unrelated
release_pass
printf 'Release smoke passed (%s): relocated install, modules, interpreter, native, package tests, safe reinstall.\n' "$backend"
