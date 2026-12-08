# Inspect GitHub Actions attempts offline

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

## Aggregate previously captured reports

Feed the JSON **outputs of `report.py`**, not raw REST responses, to the
standard-library-only aggregator. It reads local files and prints JSON; it does
not contact GitHub, start workflows, build tools, or change CI policy.

```sh
python3 tools/developer/ci_timing/aggregate.py timing-a.json timing-b.json > cohorts.json
```

Each cohort keeps workflow ID/path, trigger event, source revision, attempt
number, run status/conclusion, job selection fingerprint, and supplied gate
selection separate. Different run IDs with the same grouping fields can be
combined. Repeated `(run ID, attempt)` inputs are rejected, even if their
contents differ: passing a capture twice must not bias the statistics. Reruns
remain separate from first attempts and retain their null first-attempt span.

For an explicitly descriptive trend across revisions:

```sh
python3 tools/developer/ci_timing/aggregate.py --across-revisions timing-a.json timing-b.json
```

Only the source-revision grouping changes. Every contributing run/attempt and
head SHA remains in the output. Success, failure, cancellation, workflow, event,
attempt number and job selection boundaries still apply. Neither mode proves
equivalent cases, compiler inputs, toolchains or cache conditions, nor establishes
an A/B speedup. A revision pool can mix changes to those inputs.

All duration statistics are in seconds. `p50` is the median (the mean of the two
middle values for even sample counts); `p95` uses nearest rank, the sorted value
at one-based position `ceil(0.95 * sample_count)`. With fewer than 20 measured
samples it is the maximum, not a reliable population tail estimate. Every metric
reports its own `sample_count` and `missing_count`; nulls are excluded rather
than converted to zero, and genuine zero durations are retained. `observed_sum`
sums only measured values and is null when none exist. Check missing counts
before treating it as complete work.

`metrics` summarizes elapsed spans, runner work and the supplied gate gap.
`runner_seconds_by_outcome` accounts separately for measured successful, failed,
cancelled and other job work **inside each run cohort**; failure/cancellation
work is not silently discarded or described as saved time. `jobs` also groups
by display name, requested runner labels, status and conclusion. Identical
matrix display names retain all observations, so their sample count is a count
of job instances rather than attempts. Actual runner names are retained for
inspection but ephemeral hosted names do not split cohorts. Requested labels
are not proof of identical hardware or runner images.

Gate grouping uses the name, requested labels and skipped flag of the gate and
each supplied direct predecessor. It preserves repeated entries and keeps a
missing gate selection separate. Jobs with identical values for all three
fields are indistinguishable across attempts. The aggregator does not infer
dependencies or interpret this gap as pure queue time.

The aggregator checks measured job durations, attempt spans and reported gate
gaps against the saved timestamps. Reports omit runner IDs, so missing job and
gate measurements stay missing even if clock values are available. These checks
establish internal consistency only. They cannot authenticate the original
capture or verify the supplied dependency graph.

Invalid timestamps, inconsistent durations or runner totals, duplicate job IDs
and selection-fingerprint mismatches produce exit status 2 with no partial JSON.
The regression command above covers both CLIs using small synthetic captures.
