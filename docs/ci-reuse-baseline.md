# Linux async preparation before CI producer reuse

Two successful merge-group attempts establish a baseline for [#162](https://github.com/mlf-lang/mlf/issues/162).
Both ran the independent GHC-hosted async tool build. **Neither is a
reuse-enabled run.** Async preparation used 219–277 runner-seconds, but async
was not the final job holding up either gate. A faster preparation step is not,
by itself, evidence of faster end-to-end CI.

| Attempt 1, UTC start | A: [Dec 6, 22:31:51](https://github.com/mlf-lang/mlf/actions/runs/47710654884/attempts/1) | B: [Dec 7, 00:57:13](https://github.com/mlf-lang/mlf/actions/runs/47725785294/attempts/1) |
|---|---:|---:|
| Merge-group head | [`b6e0fdf5`](https://github.com/mlf-lang/mlf/commit/b6e0fdf5f74e8802abd3504d76d1ea96953ac57d) | [`6e6d5d64`](https://github.com/mlf-lang/mlf/commit/6e6d5d6414a3c6599ab883b5e6f4520faeb0692b) |
| Workflow elapsed (run start to last job end) | 1,244 s | 4,053 s |
| Sum of all assigned job durations | 10,441 runner-s | 9,861 runner-s |
| [Linux async job A](https://github.com/mlf-lang/mlf/actions/runs/47710654884/job/146275292742) / [job B](https://github.com/mlf-lang/mlf/actions/runs/47725785294/job/146323629968) | 438 s | 528 s |
| ↳ Install pinned GHC from restored bindist | 114 s | 128 s |
| ↳ Build and authenticate async tools | 219 s | 277 s |
| ↳ Qualify language / checked packages | 54 s / 20 s | 69 s / 24 s |
| [Shared O2 job A](https://github.com/mlf-lang/mlf/actions/runs/47710654884/job/146275292423) / [job B](https://github.com/mlf-lang/mlf/actions/runs/47725785294/job/146323629982) | 102 s | 88 s |
| ↳ Build shared O2 producer | 47 s | 32 s |
| Async job start minus shared O2 job end | −101 s (overlap) | +133 s (producer already finished) |
| Async end to last successful pre-gate job end | 796 s (stdlib) | 2,885 s (backend shard 3) |
| Last successful pre-gate job end to PR gate start | 3 s | 265 s |

All times use the whole-second Actions Jobs/attempt REST timestamps; step
durations are included in their jobs. Runner-seconds count overlapping jobs
separately, not CPU time. Start/end gaps reflect observed scheduling, not
isolated queue delays or predictions for a different dependency graph. A would
lose existing job-level overlap if async waited on the shared job from the
start. In fact, even in A the async **tool build step** did not start until
22:34:14 UTC, after the shared job ended at 22:33:36. Keep independent setup
and platform jobs off a producer dependency where possible.

## What was actually comparable

- Both attempts had 25 successful jobs, one skipped, none cancelled. The
  [offline reporter](../tools/developer/ci_timing/README.md) returned job-selection
  SHA-256 `6cc056593b6707c4b9f359beee12e3cb4347f78f97caa26022d41c70cc5656b0`
  in both. The top-level `.github/workflows/ci.yml` had the same Git blob
  `67cb81bae311454c817d3a52362510a229a607f6`; the four producer/async jobs
  used separate hosted runners with Ubuntu 24.04 image `20261129.29.1`.
- Both async job logs show an affirmative selector receipt, two passes of 14
  preparation controls, 6 typed-completion parity fixtures plus 9 source
  and 7 target negatives, 13 process contracts plus panic cleanup and 2
  opaque rejections, and 31 task contracts plus 5 source rejections. Both
  checked-package gates report a native consumer, exact cache replay, 6
  opaque and 1 typed rejection. These are matched **async** coverage markers,
  not a claim that every assertion across the workflow or every artifact is
  identical.
- Both async jobs installed GHC 9.14.1 from the same restored bindist key and
  invoked `prepare_async_ghc.py --clang clang --optimization 2` with LLVM 19
  on the path. The shared jobs restored the same installed-prefix key, but
  **different** O2 module-object keys (source runs 47698949163 and 47721173704).
  Both invoked `build.py --bootstrap-only --optimization 2`. Matching a GHC
  version and optimization flag does not prove the compiler or C toolchain
  inputs compatible. Use the authenticated input checks, not these timings,
  to decide whether reuse is valid.
- The two heads differ in compiler frontend, tests and frozen-build work.
  Hardware allocation and runner contention were not experimentally controlled.
  These observations are not a paired speedup, a cold-start benchmark or a
  percentile estimate. Do not pool them with failed/cancelled attempts or
  [a successful async selector job that did not execute parity](https://github.com/mlf-lang/mlf/actions/runs/47762445971/job/146439833993).

## Reproduce and compare a future change

From a checkout containing the reporter, capture **attempt 1**, not the latest
jobs page. Each of these attempts fits on a single page.

```sh
out=$(mktemp -d)
for id in 47710654884 47725785294; do
  base="https://api.github.com/repos/mlf-lang/mlf/actions/runs/$id/attempts/1"
  curl -fsSL "$base" > "$out/$id.run.json" || exit 1
  curl -fsSL "$base/jobs?per_page=100" > "$out/$id.jobs.json" || exit 1
  python3 tools/developer/ci_timing/report.py \
    "$out/$id.run.json" "$out/$id.jobs.json" > "$out/$id.report.json" || exit 1
  jq '{run, job_outcomes, job_selection_sha256, run_start_to_last_job_end_seconds,
       total_runner_seconds}' "$out/$id.report.json"
  jq '.jobs[] | select(.name == "Prepare shared GHC O2" or
       .name == "Async interpreter and native parity (ubuntu-24.04)") |
       {id, name, started_at, completed_at,
        steps: [.steps[] | select(.conclusion == "success") |
        {name, started_at, completed_at}]}' "$out/$id.jobs.json"
done
```

For an actual before/after comparison, pin the compiler inputs and test
inventory, use the same event, runner class and cache policy, and repeat
both paths. Check the async capability, language and checked-package
receipts, transfer/verification time and warm/cold identities. Report both
change in runner work and change in the last required job/gate time. Keep
the independent build as a control; do not count its entire preparation
time as savings, since the consumer still needs transport and local checks.
