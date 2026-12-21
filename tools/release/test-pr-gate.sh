#!/usr/bin/env bash
# Exercise the actual aggregate expression, including fast, full, and skipped inputs.
set -euo pipefail
. "$(dirname -- "$0")/test-events.sh" release-pr-gate
cd -- "$(dirname -- "$0")/../.."
# Select and execute the same step that Actions runs for each event/label state.
gate_step() {
  node --input-type=module - "$1" <<'JS'
import {readWorkflow, selected} from './tools/release/workflow-model.mjs';
const mode = process.argv[2];
const github = mode === 'merge_group'
  ? {event_name:'merge_group', event:{}}
  : mode === 'pr_full'
    ? {event_name:'pull_request', event:{pull_request:{labels:[{name:'ci:full'}]}}}
    : mode === 'skipped_full'
      ? {event_name:'pull_request', event:{pull_request:{labels:[{name:'ci:skip'}, {name:'ci:full'}]}}}
      : mode === 'skipped'
        ? {event_name:'pull_request', event:{pull_request:{labels:[{name:'ci:skip'}]}}}
        : {event_name:'pull_request', event:{pull_request:{labels:[]}}};
const matches = readWorkflow('ci').jobs['pr-gate'].steps.filter(step => selected(step, {github}));
if (matches.length !== 1) throw new Error('Expected one aggregate step for ' + mode);
console.log(matches[0].run);
JS
}
full_filter=$(gate_step merge_group)
pr_full_filter=$(gate_step pr_full)
test "$full_filter" = "$pr_full_filter"
fast_filter=$(gate_step fast)
skipped_filter=$(gate_step skipped)
skipped_full_filter=$(gate_step skipped_full)
test "$skipped_filter" = "$skipped_full_filter"
checks=0
check() {
  local case_id=$1 expected=$2 filter=$3 value=$4 status=0
  release_begin "release/pr-gate/$case_id"
  CHECKS="$value" GITHUB_STEP_SUMMARY=/dev/null bash -e -o pipefail -c "$filter" >/dev/null || status=$?
  if [ "$expected" = pass ]; then test "$status" -eq 0; else test "$status" -ne 0; fi
  checks=$((checks + 1))
  release_pass
}
fast_jobs=(metadata ghc-o2 native-runtime windows-runtime)
heavy_jobs=(async-language backends-suite routine-checks parity-checks lifecycle-checks llvm-control ncg-x86_64-m3-m4 win64-ncg-bundle win64-ncg-qualify native native-parity native-lifecycle optimizer frozen-build-benchmark)
required=("${fast_jobs[@]}" "${heavy_jobs[@]}")
base=$(printf '%s\n' "${required[@]}" | jq -Rn '[inputs | {key:.,value:{result:"success"}}] | from_entries')
base=$(jq '
  .native.outputs={shard_1:"1",shard_4:"4"}
  | .["native-parity"].outputs={shard_2:"2"}
  | .["native-lifecycle"].outputs={shard_3:"3"}
  | .optimizer.outputs={optimizer_stdlib:"stdlib",optimizer_patricia:"patricia",optimizer_graphs:"graphs",optimizer_shapes:"shapes"}
  | (.["routine-checks","parity-checks","lifecycle-checks","llvm-control","ncg-x86_64-m3-m4","win64-ncg-qualify"].outputs)={verified:"passed"}' <<< "$base")
fast_base=$(jq '
  .["async-language","backends-suite","routine-checks","parity-checks","lifecycle-checks","llvm-control","ncg-x86_64-m3-m4","win64-ncg-bundle","win64-ncg-qualify","native","native-parity","native-lifecycle","optimizer","frozen-build-benchmark"] = {result:"skipped"}' <<< "$base")
fast_async_base=$(jq '.["async-language"] = {result:"success"}' <<< "$fast_base")
skipped=$(jq 'map_values({result:"skipped"})' <<< "$base")
check normal/complete pass "$full_filter" "$base"
ASYNC_OPT_IN=false check fast/complete pass "$fast_filter" "$fast_base"
ASYNC_OPT_IN=true check fast/async-opt-in/complete pass "$fast_filter" "$fast_async_base"
ASYNC_OPT_IN=true check fast/async-opt-in/skipped fail "$fast_filter" "$fast_base"
check labeled/complete pass "$skipped_filter" "$skipped"
for name in "${required[@]}"; do
  for result in failure cancelled skipped pending; do
    check "normal/$name/$result" fail "$full_filter" "$(printf '%s\n' "$base" | jq --arg name "$name" --arg result "$result" '.[$name].result=$result')"
  done
  for result in success failure cancelled pending; do
    check "labeled/$name/$result" fail "$skipped_filter" "$(printf '%s\n' "$skipped" | jq --arg name "$name" --arg result "$result" '.[$name].result=$result')"
  done
  check "normal/$name/missing" fail "$full_filter" "$(printf '%s\n' "$base" | jq --arg name "$name" 'del(.[$name])')"
  check "fast/$name/missing" fail "$fast_filter" "$(printf '%s\n' "$fast_base" | jq --arg name "$name" 'del(.[$name])')"
  check "labeled/$name/missing" fail "$skipped_filter" "$(printf '%s\n' "$skipped" | jq --arg name "$name" 'del(.[$name])')"
done
for name in "${fast_jobs[@]}"; do
  for result in failure cancelled skipped pending; do
    check "fast/$name/$result" fail "$fast_filter" "$(printf '%s\n' "$fast_base" | jq --arg name "$name" --arg result "$result" '.[$name].result=$result')"
  done
done
for name in "${heavy_jobs[@]}"; do
  for result in success failure cancelled pending; do
    check "fast/$name/$result" fail "$fast_filter" "$(printf '%s\n' "$fast_base" | jq --arg name "$name" --arg result "$result" '.[$name].result=$result')"
  done
done
check normal/empty fail "$full_filter" '{}'
check fast/empty fail "$fast_filter" '{}'
check labeled/empty fail "$skipped_filter" '{}'
check normal/additional-job fail "$full_filter" "$(printf '%s\n' "$base" | jq '.extra={result:"success"}')"
check fast/additional-job fail "$fast_filter" "$(printf '%s\n' "$fast_base" | jq '.extra={result:"success"}')"
check labeled/additional-job fail "$skipped_filter" "$(printf '%s\n' "$skipped" | jq '.extra={result:"skipped"}')"
for shard in 1 2 3 4; do
  key="shard_$shard"
  case "$shard" in
    2) owner=native-parity ;;
    3) owner=native-lifecycle ;;
    *) owner=native ;;
  esac
  check "normal/shard-$shard/missing" fail "$full_filter" "$(jq --arg owner "$owner" --arg k "$key" 'del(.[$owner].outputs[$k])' <<< "$base")"
  check "normal/shard-$shard/substituted" fail "$full_filter" "$(jq --arg owner "$owner" --arg k "$key" --arg other "$((shard % 4 + 1))" '.[$owner].outputs[$k]=$other' <<< "$base")"
done
for shard in stdlib patricia graphs shapes; do
  key="optimizer_$shard"
  check "normal/optimizer-$shard/missing" fail "$full_filter" "$(jq --arg k "$key" 'del(.optimizer.outputs[$k])' <<< "$base")"
  check "normal/optimizer-$shard/substituted" fail "$full_filter" "$(jq --arg k "$key" '.optimizer.outputs[$k]="other"' <<< "$base")"
done
for owner in routine-checks parity-checks lifecycle-checks llvm-control ncg-x86_64-m3-m4 win64-ncg-qualify; do
  check "normal/$owner/missing-receipt" fail "$full_filter" "$(jq --arg owner "$owner" 'del(.[$owner].outputs.verified)' <<< "$base")"
  check "normal/$owner/wrong-receipt" fail "$full_filter" "$(jq --arg owner "$owner" '.[$owner].outputs.verified="failed"' <<< "$base")"
done
printf '%s PR aggregate controls passed for full, fast, and skipped runs.\n' "$checks"
