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
For [incremental rerun work](retry.md), distinguish copied job intervals from
newly executed jobs before adding runner-seconds across attempts.

For [merged queue chains](queue-chain.md), compare delivery time with each
merge group's own gate and count assigned work that ran after that PR landed.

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

## Installed standard library: inspect one complete run

The `optimizer-stdlib` job exposes separate installation, read/runtime checks
and mutation/restoration **steps**. Download its
`source-smoke-evidence-ghc-O2-optimizer-stdlib` artifact for one attempt,
verify the archive digest, and extract into an empty directory. Then run:

```sh
python3 -B tools/developer/ci_timing/stdlib.py evidence > stdlib.json
python3 -B tools/developer/ci_timing/test_stdlib.py
```

The input can also be a local `.mlf-build` directory with those same receipts
and one complete report for each verification suite. The reader does not run
builds or tests, trust paths from the archive, or change the gate. It checks
the installed compiler's recorded producer links and preserves planned and
executed IDs. Mixed receipts, partial runs and multiple reports for the same
suite are not timing samples. This is a consistency check, not authentication:
retain the job, attempt, commit and original artifact. In particular,
`shared-ghc/receipt.json` is *not* the compiler built with installed registries.

- Use the Actions step intervals for elapsed time. Within the installation,
  `library-prepare` and `native-prepare` cover building the two different
  generators and their C support. `*-generate` runs them; `native-objects`
  covers target, provider and runtime commands. The `-independent` rows
  separate deliberate fresh builds and replays. `compiler` includes the type
  audit, code generation, linking and profile checks. `controls` contains the
  installed-library test commands, including expected nonzero exits.
- Command seconds are **subtotals**, not step durations. File staging, hashing,
  checks between calls and other overhead are not attributed to a command.
  Untimed builtin checks are null, not zero. Native installation wall time
  already includes its command times. Never add these numbers to job time
  or treat them as the change in time to the PR gate.
- Repetitions match exact argument vectors, or C compilation with only the
  `-o` destination removed. Neither implies reusable inputs. In particular
  the native replay intentionally compiles to the same paths; the two
  invalid-entry CLI probes rewrite the same file with different programs.
  Check input bytes, generated sources, headers, toolchain, ABI, environment,
  work state and cold-build requirements before proposing reuse.

[Run 49767818452](https://github.com/mlf-lang/mlf/actions/runs/49767818452/job/153320063728)
illustrates the blind spot before the additional receipts: its combined step
took 675 seconds in the Jobs API (about 674 between log markers). Only the
installed controls' 112 commands, 41 cases
and one separate provider-integrity test were available for this installation.
The controls reported 40.95 seconds of command time, with 18 expected nonzero
exits. The remaining elapsed time cannot be called redundant compilation.

## Observe worker exits without changing waits

For a parallel [`backend_shard.py`](../../testing/backend_shard.py) invocation,
use the diagnostics artifact for
the **same job and attempt**. Look under the shard build root for
`backend-exits-*.json` (`backend-worker-exits-v1`). Check the complete worker
list and its ordered family IDs against the pinned catalog/partition and
retain the job's runner, checkout, suite and producer identities. Exclude
missing, malformed or ambiguous reports. No report is read by verification;
even an exit code of zero says nothing about case/coordinate coverage. There
is no listener for the direct one-worker path.

The monotonic origin is immediately before the launch loop, not per worker.
`wait_return_ms` is sampled after each original launch-order wait.
`observed_ms` is an **upper bound**, sampled when a separate thread sees a
Linux pidfd ready. Registration runs synchronously after all launches and
before any wait. The listener never waits for or reaps a child. A
`readable` event indicates exit, while
`reaped` (hangup, including hangup plus readability) may be seen **after**
the wait returned. A ready batch shares one timestamp. Null means unknown,
including unavailable descriptors, observer errors or an unfinished listener.
Never fill it from the log or wait, order tied observations, or infer an
exact exit time. The 50 ms idle poll timeout is not a bound on scheduling
delay. `setup_ms` and `join_ms` report foreground setup and teardown (join
timeout 100 ms), not all overhead: thread CPU, timestamping and sidecar I/O
are not subtracted from job time.

These observations can identify a worker to [measure in isolation](../../../docs/ci-backend-timing.md). They are
neither single-family timings nor proof of a gate or runner-time reduction.
Keep the case journals, paired observations, failure logs and gate as the
source of truth.
