#!/usr/bin/env bash
# Unified controls for qualification-gate.sh and qualification-jobs.sh.
set -euo pipefail
. "$(dirname -- "$0")/test-events.sh" release-qualification-controls
scripts=$(cd -- "$(dirname -- "$0")" && pwd)
cd -- "$scripts/../.."

gate_jobs=(
  benchmark-game linux-arm64-candidate linux-candidate linux-port linux-port-preparation linux-tests
  mac-bootstrap-manager mac-bootstrap-root mac-port mac-port-preparation mac-port-preparation-tail mac-prerequisites
  mac-tests mac-unit metadata windows
)
all_ids=("release/qualification-controls/gate/complete")
for name in "${gate_jobs[@]}"; do
  for result in failure cancelled skipped pending; do
    all_ids+=("release/qualification-controls/gate/$name/$result")
  done
  all_ids+=("release/qualification-controls/gate/$name/missing")
done
all_ids+=(
  "release/qualification-controls/gate/empty"
  "release/qualification-controls/gate/additional-job"
  "release/qualification-controls/gate/legacy-mac-bootstrap"
  "release/qualification-controls/jobs/default"
  "release/qualification-controls/jobs/linux-parallel"
  "release/qualification-controls/jobs/low-memory"
  "release/qualification-controls/jobs/darwin-parallel"
  "release/qualification-controls/jobs/darwin-serial"
)
for value in 0 3 -1 02 invalid; do
  all_ids+=("release/qualification-controls/jobs/invalid/$value")
done

release_plan "${1:-}" "${all_ids[@]}"

if release_group_selected "release/qualification-controls/gate/"; then
  (
    base=$(printf '%s\n' "${gate_jobs[@]}" | jq -Rn '[inputs | {key:.,value:{result:"success"}}] | from_entries')
    if release_selected "release/qualification-controls/gate/complete"; then
      release_begin "release/qualification-controls/gate/complete"
      CHECKS="$base" tools/release/qualification-gate.sh >/dev/null
      release_pass
    fi
    reject_gate() {
      local id="release/qualification-controls/gate/$1"
      release_selected "$id" || return 0
      release_begin "$id"
      if CHECKS="$2" tools/release/qualification-gate.sh >/dev/null 2>&1; then
        echo 'Incomplete qualification was accepted' >&2
        false
      fi
      release_pass
    }
    for name in "${gate_jobs[@]}"; do
      for result in failure cancelled skipped pending; do
        reject_gate "$name/$result" "$(jq --arg name "$name" --arg result "$result" '.[$name].result=$result' <<< "$base")"
      done
      reject_gate "$name/missing" "$(jq --arg name "$name" 'del(.[$name])' <<< "$base")"
    done
    reject_gate empty '{}'
    reject_gate additional-job "$(jq '.extra={result:"success"}' <<< "$base")"
    reject_gate legacy-mac-bootstrap "$(jq '.["mac-bootstrap"]={result:"success"}' <<< "$base")"
  )
fi

if release_group_selected "release/qualification-controls/jobs/"; then
  (
    scratch=$(mktemp -d)
    trap 'rm -rf -- "$scratch"' EXIT
    mkdir -p "$scratch/bin"
    cat > "$scratch/bin/uname" <<'SH'
#!/bin/sh
printf '%s\n' "$TEST_SYSTEM"
SH
    cat > "$scratch/bin/awk" <<'SH'
#!/bin/sh
printf '%s\n' "$TEST_MEMORY"
SH
    chmod +x "$scratch/bin/"*
    export PATH="$scratch/bin:$PATH"
    check_jobs() { ( . "$scripts/qualification-jobs.sh" ) > "$scratch/result.log" 2>&1; }

    if release_selected "release/qualification-controls/jobs/default"; then
      release_begin "release/qualification-controls/jobs/default"
      unset MLF_TEST_BUILD_JOBS
      export TEST_SYSTEM=Linux TEST_MEMORY=17179869184
      check_jobs
      grep -Fxq 'Qualification build jobs: 1' "$scratch/result.log"
      release_pass
    fi
    if release_selected "release/qualification-controls/jobs/linux-parallel"; then
      release_begin "release/qualification-controls/jobs/linux-parallel"
      export TEST_SYSTEM=Linux TEST_MEMORY=17179869184 MLF_TEST_BUILD_JOBS=2
      check_jobs
      release_pass
    fi
    if release_selected "release/qualification-controls/jobs/low-memory"; then
      release_begin "release/qualification-controls/jobs/low-memory"
      export TEST_SYSTEM=Linux TEST_MEMORY=7516192768 MLF_TEST_BUILD_JOBS=2
      if check_jobs; then false; fi
      release_pass
    fi
    if release_selected "release/qualification-controls/jobs/darwin-parallel"; then
      release_begin "release/qualification-controls/jobs/darwin-parallel"
      export TEST_SYSTEM=Darwin TEST_MEMORY=17179869184 MLF_TEST_BUILD_JOBS=2
      if check_jobs; then false; fi
      release_pass
    fi
    if release_selected "release/qualification-controls/jobs/darwin-serial"; then
      release_begin "release/qualification-controls/jobs/darwin-serial"
      export TEST_SYSTEM=Darwin TEST_MEMORY=17179869184 MLF_TEST_BUILD_JOBS=1
      check_jobs
      release_pass
    fi
    for value in 0 3 -1 02 invalid; do
      if release_selected "release/qualification-controls/jobs/invalid/$value"; then
        release_begin "release/qualification-controls/jobs/invalid/$value"
        export TEST_SYSTEM=Linux TEST_MEMORY=17179869184 MLF_TEST_BUILD_JOBS=$value
        if check_jobs; then false; fi
        release_pass
      fi
    done
  )
fi
printf 'Qualification gate and parallelism controls passed.\n'
