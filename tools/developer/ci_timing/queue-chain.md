# Match merge-group CI to merged pull requests

A green job is not a merge. In the other direction, a queued PR can land
**before its own merge-group workflow finishes**. For [#162](https://github.com/mlf-lang/mlf/issues/162)
keep both clocks and count active runner time on either side of the merge.
This offline diagnostic does not change queue policy, cancel jobs, certify
checks or reuse a test result.

## One observed chain

On 2026-12-16 UTC the 12 consecutive main PRs below were each added to the
queue once. Their merge-group heads match their actual merge SHAs and form
a chain of 16 single-parent commits. The first queue event was at 16:18:35,
the final merge at 18:56:29 and the final group gate at 19:07:03. There were
eight distinct merge timestamps, **not** twelve independently timed deliveries.

| Clock or work per PR (seconds) | Median | p95 (nearest rank) | Sum |
|---|---:|---:|---:|
| Added to queue → workflow created | 22 | 2,796 | 10,993 |
| Workflow created → own PR gate end | 3,780 | 4,250 | 41,085 |
| Added to queue → merged | 3,858 | 6,613 | 51,256 |
| Assigned runner-seconds | 8,384 | 9,179 | 102,476 |
| Of those, after merge | 0 | 1,503 | 1,848 |

- [#373](https://github.com/mlf-lang/mlf/actions/runs/49856513168)
  merged at 18:18:19 with the [#375 tip](https://github.com/mlf-lang/mlf/actions/runs/49856657440)
  checked at 18:17:57. Its own gate finished 388 seconds after merge. Two jobs
  contributed 345 runner-seconds after merge.
- [#382](https://github.com/mlf-lang/mlf/actions/runs/49870427412)
  merged at 18:56:29 with the [#378 tip](https://github.com/mlf-lang/mlf/actions/runs/49871029333)
  checked at 18:55:58. Its own gate finished 634 seconds after merge. Seven
  jobs contributed 1,503 runner-seconds after merge. The two backend workers
  for lanes 2 and 3 both started after merge.
- "After merge" counts only the intersection of an assigned job interval with
  the time after that PR's recorded merge. It excludes dispatch gaps and
  skipped jobs. These 30.8 runner-minutes are included in the total, **not**
  a savings estimate. Different heads, receipts and independent assertions
  are not interchangeable. Do not cancel work on this evidence.
- These are successful first-attempt groups under load. They do not count
  failed, cancelled or retried groups, concurrent main or PR work or the
  required checks before queue entry. Use [dispatch](dispatch.md) for
  wider costs. This chain alone neither measures steady-state throughput
  nor chooses a queue limit.

## Reproduce from GitHub REST responses

Use a fresh directory. The report itself needs only Python; this example
collector uses GitHub CLI and jq. Save each queue timeline as a single short
page, *all* attempt Jobs pages, and each linear Git segment in tip-first
order (including intermediate commits). Do not sort the PRs numerically.

```bash
set -euo pipefail
base=repos/mlf-lang/mlf
out=$(mktemp -d)
inputs=()
while read -r pr run; do
  gh api "$base/pulls/$pr" > "$out/pr.json"
  gh api "$base/issues/$pr/timeline?per_page=100" > "$out/events.json"
  gh api "$base/actions/runs/$run/attempts/1" > "$out/run.json"
  gh api --paginate --slurp "$base/actions/runs/$run/attempts/1/jobs?per_page=100" > "$out/pages.json"
  tip=$(jq -er .merge_commit_sha "$out/pr.json")
  count=$(jq -er .commits "$out/pr.json")
  : > "$out/commits.jsonl"
  for ((i=0; i<count; i++)); do
    gh api "$base/git/commits/$tip" > "$out/entry.json"
    jq -c . "$out/entry.json" >> "$out/commits.jsonl"
    tip=$(jq -er '.parents[0].sha' "$out/entry.json")
  done
  jq -n --slurpfile pull "$out/pr.json" --slurpfile run "$out/run.json" \
    --slurpfile jobs "$out/pages.json" --slurpfile timeline "$out/events.json" \
    --slurpfile commits "$out/commits.jsonl" \
    '{pull:$pull[0], run:$run[0], jobs:$jobs[0], timeline:$timeline[0], commits:$commits}' \
    > "$out/$pr.json"
  inputs+=("$out/$pr.json")
done <<'GROUPS'
371 49844339444
370 49844442473
376 49844447114
377 49846190112
374 49846193702
372 49852327480
373 49856513168
375 49856657440
379 49860183195
380 49860186924
382 49870427412
378 49871029333
GROUPS
python3 -B tools/developer/ci_timing/queue_chain.py "${inputs[@]}"
python3 -B tools/developer/ci_timing/test_queue_chain.py
```

This narrow report requires completed successful CI first attempts with a
single measured `PR gate`, all active jobs assigned, identical job selection,
the exact main ref convention, unambiguous queue events and a contiguous
linear chain matching PR merge commits. Timestamps must have offsets. GitHub
records removal up to one second before or after the merge in the accepted
format. Repeated entries, unavailable pages, missing groups and attempts that
do not satisfy the checks must not be filled in with zeroes. Retain the
original responses: repositories, timeline events and API availability can
change. Like the other offline reports, this checks internal consistency;
it cannot authenticate the supplied files or detect a deliberately edited
API response.

The report names the last contiguous head merged in the same timestamp
second. That head must have a completed gate by then. It is a checked
containing revision, not an inference about GitHub's internal merge decision,
or a claim that all commits sharing a timestamp formed a single transaction.
