#!/bin/sh
# Exercise the same observations as Tests.Typeclasses through both CLI paths.
set -eu
stage=all
if [ "$#" -ne 0 ]; then
  if [ "$#" -ne 2 ] || [ "$1" != --exact ] || { [ "$2" != interpreter ] && [ "$2" != llvm ]; }; then
    echo "usage: $0 [--exact interpreter|llvm]" >&2
    exit 2
  fi
  stage=$2
fi
fixtures=$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)
project=$(CDPATH= cd -- "$fixtures/../../.." && pwd)
emlf=${EMLF:-emlf}
cc=${CC:-clang}
work=$(mktemp -d "${TMPDIR:-/tmp}/mlf-deriving-via.XXXXXX")
trap 'rm -rf "$work"' EXIT
if [ "$stage" != interpreter ]; then
  "$cc" -O2 -std=c11 $(pkg-config --cflags gmp) -c "$project/runtime/mlf_runtime.c" -o "$work/runtime.o"
fi

observe() {
  backend=$1
  shift
  status=0
  "$@" > "$work/stdout" 2> "$work/stderr" || status=$?
  if [ "$expected" = 42 ]; then
    test "$status" = 0 && test "$(cat "$work/stdout")" = 42 || mismatch
  else
    test "$status" = 1 && test ! -s "$work/stdout" &&
      grep -Fxq "Runtime: $expected" "$work/stderr" || mismatch
  fi
  printf 'PASS %s %s %s\n' "$backend" "$name" "$expected"
}

mismatch() {
  printf 'FAIL %s %s (expected %s, exit %s)\n' "$backend" "$name" "$expected" "$status" >&2
  cat "$work/stdout" "$work/stderr" >&2
  exit 1
}

check() {
  name=$1
  expected=$2
  cat "$fixtures/${3:-Witness}.emlf" > "$work/Main.emlf"
  printf 'main = printInt %s\n' "$name" >> "$work/Main.emlf"
  if [ "$stage" != llvm ]; then
    observe interpreter "$emlf" --run "$work/Main.emlf"
  fi
  if [ "$stage" != interpreter ]; then
    "$emlf" --emit-llvm "$work/Main.emlf" > "$work/Main.ll"
    "$cc" -O2 -Wno-override-module "$work/Main.ll" "$work/runtime.o" $(pkg-config --libs gmp) -lm -o "$work/Main"
    observe llvm "$work/Main"
  fi
}

check forcedResult via-result
check forcedMethod via-method
check forcedPartial via-partial
check forcedCallback via-callback
check lazyResult 42
check lazyArguments 42
check readerAnswer 42 Reader
