#!/usr/bin/env bash
# Run from the checkout root with a matching -O2 tools/shared/build.py
# snapshot and a bootstrapped compiler. Leave producer objects untouched.
set -euo pipefail
mkdir -p "$1"
out=$(cd "$1" && pwd -P)
mode=$2
producer=$(cd "$3" && pwd -P)
main=tests/package-cgu/Main.hs
case "$mode" in
  host|bridge|dev)
    if [[ $mode == bridge ]]; then main=tests/package-cgu/Bridge.hs; fi
    flags=(-package-env - -no-user-package-db -package text -package containers -package bytestring
           -package array -package directory -package filepath -O2 -fpedantic-bottoms -fno-state-hack -i -i"$out" -i"$producer/objects")
    if [[ $mode == dev ]]; then
      main=tests/package-cgu/Dev.hs
      flags+=(-package process)
      for part in DevPlan DevNative; do
        ghc "${flags[@]}" -c "tests/package-cgu/$part.hs" -ohi "$out/$part.hi" -o "$out/$part.o"
      done
    fi
    ghc "${flags[@]}" -c "$main" -ohi "$out/Main.hi" -o "$out/Main.o"
    objs=()
    if [[ $mode == dev ]]; then objs+=("$out/DevPlan.o" "$out/DevNative.o"); fi
    while IFS= read -r -d '' obj; do objs+=("$obj"); done < <(find "$producer/objects" -name '*.o' ! -path "$producer/objects/Main.o" -print0)
    ghc "${flags[@]}" "$out/Main.o" "${objs[@]}" "$producer"/{host,supervisor}.o -o "$out/probe"
    ;;
  native)
    includes=()
    for d in libraries/*; do includes+=(-i "$PWD/$d");done
    MLF_INCREMENTAL=0 "$producer/bin/emlf" --no-prelude "${includes[@]}" --emit-object --target x86_64-unknown-linux-gnu --object "$out/probe.o" "$main"
    clang -O2 -fno-omit-frame-pointer "$out/probe.o" runtime/mlf_runtime.c $(pkg-config --cflags --libs gmp) -lm -o "$out/probe"
    ;;
  *) exit 2 ;;
esac
if command -v sha256sum >/dev/null; then
  sha256sum "$out/probe"
else
  shasum -a 256 "$out/probe"
fi
