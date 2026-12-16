# Gate timeline: full PR and merge-group attempts

Use [the offline reporter](README.md) with `--timeline`, the gate job ID and
**every direct predecessor** from the workflow at that revision. This adds
`timeline` without changing the default report or the existing aggregate
cohorts. No workflow, runner assignment or job dependency changes.

## Reproduce an attempt

[Merge group for #366](https://github.com/mlf-lang/mlf/actions/runs/49774551488)
had this [workflow](https://github.com/mlf-lang/mlf/blob/96fad9c786abf9d483169dec0956109ffdf8b987/.github/workflows/ci.yml).
Its PR gate depends on 14 jobs expanding to 18 instances. The skipped manual
qualification is not a dependency. Do not copy these IDs to other attempts.

```sh
base=repos/mlf-lang/mlf/actions/runs/49774551488/attempts/1
gh api "$base" > run.json
gh api "$base/jobs?per_page=100&page=1" > jobs.json
python3 -B tools/developer/ci_timing/report.py run.json jobs.json --timeline \
  --gate 153353978913 --needs 153341616066 153341616446 153341616509 \
  153341616520 153341616525 153341616700 153342865070 153342865155 \
  153342865178 153342865208 153342865327 153342865339 153342865354 \
  153342865410 153343495622 153343495697 153346561323 153347360128 > timeline.json
jq '.timeline.steps[] | select(.name | test("Int64|authenticated direct|standard library"))' timeline.json
```

The [Patricia step](https://github.com/mlf-lang/mlf/actions/runs/49774551488/job/153342865339)
ran 10:27:29–10:44:17 UTC (1,008 s), the
[direct async/frontend step](https://github.com/mlf-lang/mlf/actions/runs/49774551488/job/153342865178)
10:29:33–10:40:22 (649 s), and the
[stdlib step](https://github.com/mlf-lang/mlf/actions/runs/49774551488/job/153342865327)
10:27:44–10:42:27 (883 s). They overlap. The checks-routine job finished
at 10:43:13, **74 s before** Patricia finished at 10:44:27. The gate started
4 s later and finished at 10:44:36. From workflow creation at 10:24:46 that
is 1,190 s of feedback time, versus 8,385 runner-seconds (139.75 minutes).

## December 16 baseline, not an optimization result

The 12 successful first attempts below used workflow blob
`1fcfd93dcf3e0af1b76622a7748ef184b8ab3c45`. All times are seconds from
Actions REST, not subsecond log markers. Gate = creation through gate
completion. Work = sum of measured job intervals including gate. Stdlib,
Int64/Patricia and Direct are **step** times; the final two are **jobs**
in descending finish order. Gap is their finish difference; delay is the
last dependency completion to gate start, not pure runner queueing.
`routine` is a backend shard, distinct from `checks-routine`.

| Run | Gate | Work | Stdlib | Int64/Patricia | Direct | Last / previous | Gap | Delay |
| --- | ---: | ---: | ---: | ---: | ---: | --- | ---: | ---: |
| [361 PR](https://github.com/mlf-lang/mlf/actions/runs/49709013996) | 1174 | 8287 | 972 | 689 | 606 | stdlib / checks-routine | 69 | 3 |
| [361 MG](https://github.com/mlf-lang/mlf/actions/runs/49720795087) | 1132 | 7804 | 959 | 621 | 462 | stdlib / backends-3 | 174 | 3 |
| [362 PR](https://github.com/mlf-lang/mlf/actions/runs/49709749165) | 1023 | 7787 | 752 | 696 | 438 | patricia / backends-3 | 30 | 3 |
| [362 MG](https://github.com/mlf-lang/mlf/actions/runs/49720864382) | 1201 | 8495 | 971 | 714 | 608 | stdlib / checks-routine | 87 | 3 |
| [363 PR](https://github.com/mlf-lang/mlf/actions/runs/49726206762) | 941 | 7752 | 637 | 691 | 509 | graphs / shapes | 5 | 4 |
| [363 MG](https://github.com/mlf-lang/mlf/actions/runs/49732108188) | 957 | 7910 | 735 | 687 | 435 | stdlib / frozen | 44 | 3 |
| [364 PR](https://github.com/mlf-lang/mlf/actions/runs/49726916512) | 1219 | 8725 | 719 | 908 | 465 | patricia / backends-4 | 101 | 4 |
| [364 MG](https://github.com/mlf-lang/mlf/actions/runs/49732184298) | 1011 | 8119 | 702 | 727 | 518 | routine / patricia | 24 | 3 |
| [365 PR](https://github.com/mlf-lang/mlf/actions/runs/49748092326) | 1125 | 8216 | 669 | 839 | 626 | checks-routine / patricia | 79 | 4 |
| [365 MG](https://github.com/mlf-lang/mlf/actions/runs/49758060734) | 964 | 7753 | 666 | 699 | 492 | frozen / checks-routine | 56 | 3 |
| [366 PR](https://github.com/mlf-lang/mlf/actions/runs/49767818452) | 966 | 7605 | 675 | 697 | 478 | shapes / patricia | 34 | 3 |
| [366 MG](https://github.com/mlf-lang/mlf/actions/runs/49774551488) | 1190 | 8385 | 883 | 1008 | 649 | patricia / checks-routine | 74 | 4 |

| Cohort (n=6 each) | Gate p50 / p95 | Work p50 / p95 (minutes) | Gap p50 / p95 | Delay p50 / p95 |
| --- | ---: | ---: | ---: | ---: |
| Full PR | 1,074 / 1,219 | 133.36 / 145.42 | 51.5 / 101 | 3.5 / 4 |
| Merge group | 1,071.5 / 1,201 | 133.58 / 141.58 | 65 / 174 | 3 / 4 |

PR #363 had two penultimate finishes at 05:40:09 UTC: shapes and
checks-routine. The report lists shapes by descending job ID; both are
five seconds earlier than graphs.

Here p95 is nearest rank (the maximum for six observations). These are
selected successes across revisions, not matched warm/cold comparisons,
failure rates, or a throughput estimate under load. The last job changed
between runs. Removing a second of work from one step need not remove a
second from the gate; measure the resulting gate and total runner cost.

## Missing data and scope

- The timeline only covers the supplied dependencies and gate. IDs map to
  names and outcomes in `jobs`. Skipped jobs do not compete for the last
  two active finishes. A tie has gap zero; IDs break ties deterministically.
  If any active predecessor lacks a measured interval, the pair and its
  gap are unknown. The existing gate delay also considers skipped dependencies.
- The creation offset and elapsed time are unavailable on reruns because
  `created_at` belongs to the original attempt. Raw job/step clocks are
  retained; only assigned, terminal, ordered intervals count as durations.
  Jobs lacking step observations are listed. Partial, failed and cancelled
  work remains distinguishable; do not pool those observations with successes.
- The report cannot establish that a supplied dependency list is complete,
  identify contention or authenticate an input capture. Inspect workflow and
  matrix semantics first. Preserve exact revisions, events, runner types,
  cache state and case inventories for performance comparisons.
