#!/usr/bin/env bash
# Verify the four sharded native backends qualification receipts form an exact,
# pairwise-disjoint union covering all 53 catalog families, 541 cases, and 599 rows.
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
    -*) printf 'Usage: %s [--backend=llvm|mlf-ncg] COMPILER_TESTS_DIR [CATALOG_TOML]\n' "$0" >&2; exit 2 ;;
    *) break ;;
  esac
done
dir=${1:?usage: verify-backends-evidence.sh [--backend=llvm|mlf-ncg] COMPILER_TESTS_DIR [CATALOG_TOML]}
catalog=${2:-tests/test-catalog.toml}
sha256() { if command -v sha256sum >/dev/null 2>&1; then sha256sum "$@"; else shasum -a 256 "$@"; fi; }

test -d "$dir"
test -f "$catalog"

shards='1 2 3 4'
base="$dir/backends-shard-1/verification.json"
test -f "$base"

report_files=()
family_files=()
case_files=()
row_files=()

for s in $shards; do
  group="backends-shard-$s"
  sdir="$dir/$group"
  report="$sdir/verification.json"
  log="$sdir/compact-gc.log"
  cases="$sdir/compact-gc.cases.jsonl"
  families="$sdir/compact-gc.families.jsonl"
  rows="$sdir/matrix-compact-gc/rows.jsonl"
  driver="$sdir/driver-build/build-report.json"

  for f in "$report" "$log" "$cases" "$families" "$rows" "$driver"; do
    test -f "$f"
  done

  log_hash=$(sha256 "$log" | awk '{print $1}')
  cases_hash=$(sha256 "$cases" | awk '{print $1}')
  families_hash=$(sha256 "$families" | awk '{print $1}')
  rows_hash=$(sha256 "$rows" | awk '{print $1}')
  driver_hash=$(sha256 "$driver" | awk '{print $1}')

  jq -e \
    --arg group "$group" \
    --arg backend "$backend" \
    --arg log_hash "$log_hash" \
    --arg cases_hash "$cases_hash" \
    --arg families_hash "$families_hash" \
    --arg rows_hash "$rows_hash" \
    --arg driver_hash "$driver_hash" '
    def digest: type == "string" and test("^[0-9a-f]{64}$");
    .complete == true and
    .implementation == "MLF" and
    .group == $group and
    (if $backend == "mlf-ncg" then .backend == "mlf-ncg" else (.backend // "llvm") == "llvm" end) and
    (.compiler_sha256 | digest) and
    (.manager_sha256 | digest) and
    (.runner_sha256 | digest) and
    (.build_runner_sha256 | digest) and
    .driver_build.sha256 == $driver_hash and
    (.matrices | keys) == ["compact-gc"] and
    .matrices["compact-gc"].backends == 2 and
    .matrices["compact-gc"].backend_names == ["interpreter", $backend] and
    (.matrices["compact-gc"].rows | type == "number" and . > 0) and
    .matrices["compact-gc"].log_sha256 == $log_hash and
    .matrices["compact-gc"].case_report_sha256 == $cases_hash and
    .matrices["compact-gc"].row_report_sha256 == $rows_hash and
    .family_reports["backends:compact-gc"].sha256 == $families_hash
  ' "$report" >/dev/null

  if [ "$s" != "1" ]; then
    jq -se '
      .[0] as $a | .[1] as $b |
      $a.compiler_sha256 == $b.compiler_sha256 and
      $a.manager_sha256 == $b.manager_sha256 and
      $a.runner_sha256 == $b.runner_sha256 and
      $a.build_runner_sha256 == $b.build_runner_sha256 and
      $a.sources == $b.sources
    ' "$base" "$report" >/dev/null
  fi

  # Verify per-shard family journal integrity and alignment with verification.json.
  jq -se '
    .[0] as $v | .[1:] as $lines |
    ($lines | length >= 3) and
    ($lines[0].event == "start" and $lines[0].schema_version == 1 and $lines[0].unit == "backends") and
    ($lines[-1].event == "summary" and $lines[-1].schema_version == 1 and $lines[-1].unit == "backends" and $lines[-1].complete == true and $lines[-1].families == ($lines[1:-1] | length)) and
    ($lines[1:-1] | all(.event == "family" and .schema_version == 1 and .unit == "backends" and .status == "passed")) and
    ($lines[0].selected == ($lines[1:-1] | map(.id))) and
    (($lines[0].selected | length) == ($lines[0].selected | unique | length)) and
    ($lines[0].selected == ($v.test_catalog.families | map(.id))) and
    ($lines[0].selected == $v.family_reports["backends:compact-gc"].result.ids)
  ' "$report" "$families" >/dev/null

  # Verify per-shard case journal integrity and alignment with verification.json.
  jq -se '
    .[0] as $v | .[1:] as $lines |
    ($lines | length >= 3) and
    ($lines[0].event == "start" and $lines[0].schema_version == 1) and
    ($lines[-1].event == "summary" and $lines[-1].complete == true and $lines[-1].failed == 0) and
    ($lines[1:-1] | all(.event == "case" and .status == "passed")) and
    ($lines[0].ids == ($lines[1:-1] | map(.id))) and
    (($lines[0].ids | length) == ($lines[0].ids | unique | length)) and
    ($lines[0].ids == $v.matrices["compact-gc"].framework_case_ids)
  ' "$report" "$cases" >/dev/null

  # Verify per-shard rows.jsonl matches recorded matrix row count and paired backends.
  jq -se --arg backend "$backend" '
    .[0] as $v | .[1:] as $rows |
    ($rows | length) == $v.matrices["compact-gc"].rows and
    ($rows | all(.backends == ["interpreter", $backend]))
  ' "$report" "$rows" >/dev/null

  report_files+=("$report")
  family_files+=("$families")
  case_files+=("$cases")
  row_files+=("$rows")
done

# Cross-shard union and pairwise disjointness against tests/test-catalog.toml.
python3 -c 'import json, sys, tomllib; json.dump(tomllib.load(sys.stdin.buffer), sys.stdout)' < "$catalog" |
  jq -nse \
  --slurpfile cat /dev/stdin \
  --slurpfile reports <(cat "${report_files[@]}") \
  --slurpfile fams <(cat "${family_files[@]}") \
  --slurpfile cases <(cat "${case_files[@]}") \
  --slurpfile rows <(cat "${row_files[@]}") '
  def encode_label:
    explode | map(
      if (. >= 48 and . <= 57) or (. >= 65 and . <= 90) or (. >= 97 and . <= 122) or . == 45 or . == 46
      then [.] | implode
      else "_" + tostring + "_"
      end
    ) | join("");

  ($cat[0].families | map(select(.unit == "backends"))) as $cat_fams |
  ($cat_fams | map(.id)) as $expected_fams |
  ([ $cat_fams[] | .id as $fid | .evidence.labels[] | $fid + "/" + encode_label ]) as $expected_cases |
  ([ $cat_fams[] | .evidence.rows ] | add) as $expected_rows |
  ([ $cat_fams[] | .evidence as $e | range(0; ($e.labels | length)) | {label: $e.labels[.], count: $e.row_counts[.]} ] | map(select(.count > 0))) as $expected_label_counts |

  ([ $fams[] | select(.event == "family") | .id ]) as $actual_fams |
  ([ $cases[] | select(.event == "case") | .id ]) as $actual_cases |
  ([ $reports[] | .matrices["compact-gc"].rows ] | add) as $actual_report_rows |

  ($expected_fams | length) == 53 and
  ($actual_fams | length) == 53 and
  ($actual_fams | unique | length) == 53 and
  ($actual_fams | sort) == ($expected_fams | sort) and

  ($expected_cases | length) == 541 and
  ($actual_cases | length) == 541 and
  ($actual_cases | unique | length) == 541 and
  ($actual_cases | sort) == ($expected_cases | sort) and

  $expected_rows == 599 and
  $actual_report_rows == 599 and
  ($rows | length) == 599 and
  (
    ($rows | group_by(.label) | map({label: .[0].label, count: length}) | sort_by(.label)) ==
    ($expected_label_counts | sort_by(.label))
  )
' >/dev/null
