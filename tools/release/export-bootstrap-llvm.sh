#!/usr/bin/env bash
# Export the two checked publications and the macOS candidate for qualification.
set -euo pipefail
build=${1:?expected completed bootstrap directory}
jq -e '.complete == true and .implementation == "MLF"' "$build/build-report.json"
mkdir -p .mlf-build/portable-llvm .mlf-build/mac-candidate
for tool in emlf mlfpkg; do
  key=$(jq -er --arg kind "executable mlf-compiler:$tool" '[.builds[] | select(.kind == $kind) | .key] | if length == 1 then .[0] else error("missing unique native tool") end' "$build/build-report.json")
  cmp "$build/cache/$key/program" "$build/bin/$tool"
  target="$build/cache/$key"
  object_count=0
  if [[ -f "$target/native-dependencies.json" ]]; then
    object_count=$(jq -er '.objects | if type == "array" then length else error("missing native object inventory") end' "$target/native-dependencies.json")
  fi
  if (( object_count > 0 )); then
    "$build/bin/emlf" build --emit llvm --interface "$target/unit.mlfci" >".mlf-build/portable-llvm/$tool.ll"
  else
    cp "$target/program.ll" ".mlf-build/portable-llvm/$tool.ll"
  fi
done
(cd .mlf-build/portable-llvm && shasum -a 256 emlf.ll mlfpkg.ll > SHA256SUMS)
cp "$build/build-report.json" .mlf-build/mac-candidate/build-report.json
tar -czf .mlf-build/mac-candidate/tools.tar.gz -C "$build" bin
