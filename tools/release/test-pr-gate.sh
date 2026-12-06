#!/usr/bin/env bash
# Exercise the actual aggregate expression, including skipped/empty inputs.
set -euo pipefail
. "$(dirname -- "$0")/test-events.sh" release-pr-gate
cd -- "$(dirname -- "$0")/../.."
# Select and execute the same step that Actions runs for each label state.
gate_step() {
  node --input-type=module - "$1" <<'JS'
import {readWorkflow, selected} from './tools/release/workflow-model.mjs';
const labels = process.argv[2] === 'skipped' ? [{name:'ci:skip'}] : [];
const github = {event_name:'pull_request', event:{pull_request:{labels}}};
const matches = readWorkflow('ci').jobs['pr-gate'].steps.filter(step => selected(step, {github}));
if (matches.length !== 1) throw new Error('Expected one aggregate step');
console.log(matches[0].run);
JS
}
success_filter=$(gate_step success)
skipped_filter=$(gate_step skipped)
checks=0
check() {
  local case_id=$1 expected=$2 filter=$3 value=$4 status=0
  release_begin "release/pr-gate/$case_id"
  CHECKS="$value" GITHUB_STEP_SUMMARY=/dev/null bash -e -o pipefail -c "$filter" >/dev/null || status=$?
  if [ "$expected" = pass ]; then test "$status" -eq 0; else test "$status" -ne 0; fi
  checks=$((checks + 1))
  release_pass
}
required=(metadata native ghc-o0 ghc-o2 backends-suite optimizer windows-runtime build-runner async-runtime async-language
          frozen-build-benchmark routine-checks parity-checks lifecycle-checks native-parity native-lifecycle)
base=$(printf '%s\n' "${required[@]}" | jq -Rn '[inputs | {key:.,value:{result:"success"}}] | from_entries')
base=$(jq '
  .native.outputs={shard_1:"1",shard_4:"4",shard_5:"5",shard_6:"6",shard_7:"7",shard_8:"8"}
  | .["native-parity"].outputs={shard_2:"2"}
  | .["native-lifecycle"].outputs={shard_3:"3"}
  | .optimizer.outputs={optimizer_stdlib:"stdlib",optimizer_patricia:"patricia",optimizer_graphs:"graphs",optimizer_shapes:"shapes"}
  | (.["routine-checks","parity-checks","lifecycle-checks"].outputs)={verified:"passed"}' <<< "$base")
skipped=$(jq 'map_values({result:"skipped"})' <<< "$base")
check normal/complete pass "$success_filter" "$base"
check labeled/complete pass "$skipped_filter" "$skipped"
for name in "${required[@]}"; do
  for result in failure cancelled skipped pending; do
    check "normal/$name/$result" fail "$success_filter" "$(printf '%s\n' "$base" | jq --arg name "$name" --arg result "$result" '.[$name].result=$result')"
  done
  for result in success failure cancelled pending; do
    check "labeled/$name/$result" fail "$skipped_filter" "$(printf '%s\n' "$skipped" | jq --arg name "$name" --arg result "$result" '.[$name].result=$result')"
  done
  check "normal/$name/missing" fail "$success_filter" "$(printf '%s\n' "$base" | jq --arg name "$name" 'del(.[$name])')"
  check "labeled/$name/missing" fail "$skipped_filter" "$(printf '%s\n' "$skipped" | jq --arg name "$name" 'del(.[$name])')"
done
check normal/empty fail "$success_filter" '{}'
check labeled/empty fail "$skipped_filter" '{}'
check normal/additional-job fail "$success_filter" "$(printf '%s\n' "$base" | jq '.extra={result:"success"}')"
check labeled/additional-job fail "$skipped_filter" "$(printf '%s\n' "$skipped" | jq '.extra={result:"skipped"}')"
for shard in 1 2 3 4 5 6 7 8; do
  key="shard_$shard"
  case "$shard" in
    2) owner=native-parity ;;
    3) owner=native-lifecycle ;;
    *) owner=native ;;
  esac
  check "normal/shard-$shard/missing" fail "$success_filter" "$(jq --arg owner "$owner" --arg k "$key" 'del(.[$owner].outputs[$k])' <<< "$base")"
  check "normal/shard-$shard/substituted" fail "$success_filter" "$(jq --arg owner "$owner" --arg k "$key" --arg other "$((shard % 8 + 1))" '.[$owner].outputs[$k]=$other' <<< "$base")"
done
for shard in stdlib patricia graphs shapes; do
  key="optimizer_$shard"
  check "normal/optimizer-$shard/missing" fail "$success_filter" "$(jq --arg k "$key" 'del(.optimizer.outputs[$k])' <<< "$base")"
  check "normal/optimizer-$shard/substituted" fail "$success_filter" "$(jq --arg k "$key" '.optimizer.outputs[$k]="other"' <<< "$base")"
done
for role in routine parity lifecycle; do
  owner="$role-checks"
  check "normal/$owner/missing-receipt" fail "$success_filter" "$(jq --arg owner "$owner" 'del(.[$owner].outputs.verified)' <<< "$base")"
  check "normal/$owner/wrong-receipt" fail "$success_filter" "$(jq --arg owner "$owner" '.[$owner].outputs.verified="failed"' <<< "$base")"
done
printf '%s PR aggregate controls passed for normal and labeled runs.\n' "$checks"
