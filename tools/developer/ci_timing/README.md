# Inspect one GitHub Actions attempt offline

Use this read-only reporter to separate elapsed feedback time from runner work
when investigating [CI scheduling (#162)](https://github.com/mlf-lang/mlf/issues/162).
It does not alter CI, download data, require a token, or certify a test pass.

Capture the REST **attempt** response and **all** its Jobs pages (not the default
latest jobs endpoint). For example, with GitHub CLI, for an attempt with at most
100 jobs:

```sh
base=repos/mlf-lang/mlf/actions/runs/47739040566/attempts/1
gh api "$base" > run.json
gh api "$base/jobs?per_page=100&page=1" > jobs-1.json
python3 tools/developer/ci_timing/report.py run.json jobs-1.json > timing.json
```

For more jobs, save the subsequent pages as separate JSON files and pass them
after `run.json`. The reporter rejects inconsistent counts, duplicate IDs, and
jobs from another run, attempt or head. Use terminal snapshots for comparisons.

- `run_start_to_last_job_end_seconds` is first-attempt API run start to last
  job completion, **not** the run's last metadata update. On reruns it is null:
  do not combine the original run start with a later attempt. The narrower
  `first_runner_start_to_last_runner_end_seconds` spans the measured jobs on
  a completed, fully timed attempt, excluding the wait before the first job.
- `total_runner_seconds` sums start-to-end intervals of jobs actually assigned
  a runner. Overlapping jobs count separately; these are not wall time,
  billable minutes or CPU time. Skips have no active duration. Failed and
  cancelled jobs with a measured interval still consumed work. If a non-skipped
  interval or runner identity is missing, the total is null; the observed
  subtotal and unmeasured job IDs remain available. A job's conclusion and the
  run's overall conclusion are separate. Keep failed/cancelled and successful
  cohorts separate rather than treating shorter failed runs as speedups.
- `job_selection_sha256` hashes the sorted multiset of display name, requested
  runner labels and skipped flag. Rows expose actual runner names and outcomes.
  Check event, workflow, revision, runner class and selection when comparing.
  This is job-level selection, **not proof** that case inventories, source,
  tools, cache conditions or test assertions were equivalent.
- The Jobs API does not include workflow `needs`. Only when the exact workflow
  and expanded matrix are known, supply `--gate JOB_ID --needs ID1 ID2 ...`
  with **all direct predecessors**, including skipped jobs. The reporter does
  not infer edges from names or chronology. It measures the last predecessor
  completion to gate start, not time waiting on a runner. Without a supplied DAG
  the gate field is null; unavailable or reversed intervals also remain null.

## Example: successful fast PR, not a before/after speedup

[Run 47739040566, attempt 1](https://github.com/mlf-lang/mlf/actions/runs/47739040566/attempts/1)
at [0ca25246](https://github.com/mlf-lang/mlf/blob/0ca2524666426b475ec34db7263cf1f23824e91d/.github/workflows/ci.yml)
had 5 successful jobs and 11 skipped ones. The captured first-attempt span
was **947 s**; summed runner time was **356 s**. For the 14 direct dependencies
at this revision (not the independent, skipped complete-main job):

```sh
python3 tools/developer/ci_timing/report.py run.json jobs-1.json \
  --gate 146370565732 --needs 146365738569 146365738762 146365738778 \
  146365738789 146365740199 146365740555 146369075941 146369076685 \
  146369076835 146369076944 146369076955 146369077235 146369077619 146369078013
```

The last predecessor (Release metadata) completed at 03:10:50 UTC and the PR
gate started at 03:13:10 UTC: **140 s** between Jobs API events. The last/first
runner log lines for those same jobs yield **142.325 s**; those are different
boundaries. Neither measures queue wait alone. Do not reuse these IDs on
another attempt.

CLI regression tests: `python3 tools/developer/ci_timing/test_report.py`.
