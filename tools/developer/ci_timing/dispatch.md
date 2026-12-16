# Separate job dispatch gaps from running work

For [#162](https://github.com/mlf-lang/mlf/issues/162), do not pick a queue limit
from one fast gate or count green merge groups as delivered changes. Inspect a
bounded set of completed attempts across **all** repository workflows, including
failures and cancellations. This is a read-only, offline diagnostic, not a
change to the queue, job graph, trust model or test selection.

## A 24-hour sample

Workflow creation in **[2026-12-15 14:00, 2026-12-16 14:00) UTC** selected 143
first attempts, 1,655 jobs, 246 skips and 1,232 measured runner intervals.
Another 177 non-skipped jobs had no measured work interval. In the CI workflow,
the successful selections below each had one consistent job fingerprint across
several revisions. The two PR selections ran 5 vs 19 non-skipped jobs. These
are observations under varying load and cache state, not matched speedups.

| Successful CI selection | n | Creation → PR gate end (s) | Runner work (min) | Sum of job dispatch gaps (s) | Gate dispatch (s) |
| --- | ---: | ---: | ---: | ---: | ---: |
| Fast PR | 10 | 414.5 / 498 | 6.10 / 6.77 | 796.5 / 1,110 | 3 / 96 |
| Full PR | 14 | 1,149.5 / 1,688 | 137.09 / 151.83 | 203 / 2,538 | 3 / 110 |
| Merge group | 22 | 1,219 / 2,042 | 139.43 / 146.58 | 595.5 / 4,818 | 3 / 191 |
| Main push | 5 | 1,312 / 1,408 | 139.07 / 146.67 | 661 / 954 | 3 / 4 |

Pairs are median / nearest-rank p95 per attempt. Main's gate column ends at
`PR gate`, not completion of the additional main qualification. Runner work
includes **all** measured jobs in that workflow, not just upstream jobs.
Examples: [fast PR](https://github.com/mlf-lang/mlf/actions/runs/49586179116),
[full PR](https://github.com/mlf-lang/mlf/actions/runs/49767818452),
[merge group](https://github.com/mlf-lang/mlf/actions/runs/49774551488),
[main](https://github.com/mlf-lang/mlf/actions/runs/49793607485).

- Across **all workflows** 457,880 runner-seconds were observed, of which
  40,055 were in cancelled attempts and 44,168 in failed attempts. Count work
  even on jobs that finished successfully before a sibling failed or the
  attempt was superseded. These are lower bounds when intervals are missing.
- Assignment gaps totalled 74,113 job-seconds. Of these, 38,644 (52.1%) fell
  in periods with 20 measured jobs already running, the observed peak. The
  peak occupied 5,570 elapsed seconds. Overlap argues for measuring contention,
  **not** for assuming a 20-runner quota or a causal queueing effect.
- Closed PR snapshots contained **21 merges into main** in the window. This is
  a separate `merged_at` count, not the 22 successful merge-group attempts.
  Groups can contain several PRs, be superseded or cross the window boundary.
- The full PR and merge-group medians both exceed the provisional 10–12 minute
  target. Neither the sum of waits nor the runner minutes are time one could
  subtract from gate latency. Evaluate queue configurations on comparable
  demand with actual admission, failure and merge evidence before changing one.

## Reproduce from REST records

Use the Actions *list workflow runs for a repository* endpoint, with the same
UTC creation range on every page. The upper bound of that query is inclusive;
the reporter uses an exclusive upper bound. Save each raw page separately.
For these specific counts, the first two run pages and one Jobs page per
run sufficed. Use more pages when needed. Run on a trusted local capture, not
inside CI. Edit the bounds together when sampling a different window.

```sh
repo=mlf-lang/mlf
base="repos/$repo"
out=$(mktemp -d)
for p in 1 2; do
  gh api "$base/actions/runs?per_page=100&exclude_pull_requests=true&created=2026-12-15T14:00:00Z..2026-12-16T13:59:59Z&page=$p" > "$out/runs-$p.json"
done
for run in $(jq -r '.workflow_runs[].id' "$out"/runs-*.json); do
  gh api "$base/actions/runs/$run/attempts/1/jobs?per_page=100" > "$out/jobs-$run.json"
done
gh api "$base/pulls?state=closed&sort=updated&direction=desc&per_page=100" > "$out/pulls-1.json"
python3 -B tools/developer/ci_timing/dispatch.py --repo "$repo" \
  --begin 2026-12-15T14:00:00Z --end 2026-12-16T14:00:00Z \
  --runs "$out"/runs-*.json --jobs "$out"/jobs-*.json --pulls "$out"/pulls-*.json > "$out/dispatch.json"
python3 -B tools/developer/ci_timing/test_dispatch.py
```

Only supply `--pulls` when counting actual merges. Collect further pull pages
until the oldest update precedes the window. The tool counts only supplied
records, never assumes complete PR history and never infers merges from jobs.
Keep the chosen pages: later edits, retries and record expiry can change what
is available. Use a smaller range for API limits or to avoid reruns: only
terminal first attempts with at least one job record are supported.

## Boundaries

- Workflow creation selects the cohort. Keep each selected run's full
  intervals even if it finishes later. This is not an occupancy census of
  precisely those 24 hours; earlier starts, later starts, other repositories
  and unknown runner assignments are not present. Do not infer actual idle
  capacity or billing from the histogram.
- A dispatch gap runs from a non-skipped job's `created_at` to its assigned
  `started_at`. It can include provisioning, not just queueing, and excludes
  the time before a prerequisite releases that job. Gate dispatch is **not**
  last prerequisite → gate start. No workflow dependencies are inferred.
  Missing or reversed intervals stay unknown, not zero.
- Active intervals are half-open, and the sweep applies simultaneous starts
  and completions together. For each clock interval of duration D with N active
  jobs and Q dispatch gaps, record D seconds and D × Q waiting job-seconds
  against N. The active clock spans first start to last finish; assignment
  gaps before the first start are charged against zero observed jobs.
- Compare `runner_groups` by requested label set, event and attempt result.
  `selections` additionally separates workflow and job fingerprint. It keeps
  attempt IDs and heads visible but intentionally describes multiple revisions.
  Inspect producer receipts and case IDs before attributing changes. The
  [existing report](README.md) keeps revisions separate by default.
