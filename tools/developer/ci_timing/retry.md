# How much work did a GitHub Actions rerun actually repeat?

A rerun's Jobs endpoint can list successful executions copied from an older
attempt under **new job IDs**. Counting every listed interval a second time
can swamp the cost of retrying a single shard. Use `retry.py` offline to
separate the two, not to change which tests run or whether a gate passes.

## Example: a failed-shard retry

[Run 48916833600](https://github.com/mlf-lang/mlf/actions/runs/48916833600)
on `0ffd0352374cff2fa7a3e69a4bbca983ce31000f` failed on
[attempt 1](https://github.com/mlf-lang/mlf/actions/runs/48916833600/attempts/1)
(backends-2 and PR gate). The second attempt began at 02:23:03 UTC on
December 12, 2026. Of its 20 rows, one was skipped and 17 had already ended
before that start. Each matched a single execution from attempt 1.

| Attempt 2 observation | Jobs | Runner-seconds |
| --- | ---: | ---: |
| All timed rows in the API | 19 | 8,128 |
| Inherited from attempt 1 | 17 | 7,920 |
| [backends-2](https://github.com/mlf-lang/mlf/actions/runs/48916833600/job/150452589397) | 1 | 205 |
| [PR gate](https://github.com/mlf-lang/mlf/actions/runs/48916833600/job/150453773978) | 1 | 3 |

The retry added **208 runner-seconds**. This is not elapsed feedback time,
a billing estimate or measured savings. In particular the two Linux async
paths ran once, not twice. Their presence in the successful second attempt
does not supply another matched comparison for
[#162](https://github.com/mlf-lang/mlf/issues/162).

## Reproduce

Capture terminal responses for the same run and consecutive attempt numbers.
For this example one Jobs page per attempt suffices:

```sh
base=repos/mlf-lang/mlf/actions/runs/48916833600/attempts
for n in 1 2; do
  gh api "$base/$n" > "run-$n.json"
  gh api "$base/$n/jobs?per_page=100" > "jobs-$n.json"
done
python3 -B tools/developer/ci_timing/retry.py run-2.json jobs-2.json --previous run-1.json jobs-1.json
python3 -B tools/developer/ci_timing/test_retry.py
```

For larger runs supply *every* Jobs page after its attempt response. Do not
use the latest-run endpoint. The tool checks repository, workflow, revision,
run and attempt identity and reuses the existing report's page checks.

- `listed_runner_seconds` is the original report's total. Existing reports,
  aggregates and raw inputs are unchanged. Do not feed this side report to
  `aggregate.py`.
- `new` requires an assigned, timed job issued and started in the rerun.
  The conclusion need not be successful. A cancelled job without an assigned
  runner remains unknown even when the API gives start and end times. Skips
  do not count.
- `inherited` requires a completed interval **strictly before** the rerun
  start and one matching original in the preceding attempt. Compare runner
  ID, name, group, labels, job name, outcome, start, end and the entire
  nonempty step record. An absent group ID can appear as zero or null.
  Job IDs and creation times can change when GitHub copies a row.
- `unknown` covers incomplete, conflicting, ambiguous or unmatched execution
  evidence. Overlapping same-runner intervals, conflicting reuse of a job ID
  and copies predating the previous attempt are not counted as verified.
  Omitting `--previous` cannot establish inheritance. With any unknowns
  or a nonterminal rerun, `new_runner_seconds` stays null;
  `observed_new_runner_seconds` counts only positively identified new rows.
  Neither field infers missing jobs, scheduler policy or intent.
