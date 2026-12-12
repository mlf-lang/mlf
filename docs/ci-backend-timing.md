# Measure backend families before changing shard weights

**Decision:** start with `backends/primitive-runtime` as a measurement candidate,
not a new weight. With the [partitioner](../tools/testing/backend_shard.py) and
catalog at [0c15f005](https://github.com/mlf-lang/mlf/tree/0c15f0051b2e2d28e8e43ffaaef8150764213669),
it occupies worker 1 of shard 1 by itself: 19 cases, 42 paired interpreter/LLVM
rows. The other three workers run concurrently on the same runner. A short
shard 1 does not imply faster PR feedback.

## Two observed full PR runs, not a speedup comparison

Both are successful attempt 1 of `ci.yml` on PR #170. “Shard step” is the
Jobs API interval for **Exercise hosted backend matrix**; shard 1 is inside
the job named **routine**, not **checks-routine**. “Last” is the last successful
job to finish before the PR gate, not its longest-running prerequisite.

| Observation | [A: 47787765547](https://github.com/mlf-lang/mlf/actions/runs/47787765547/attempts/1) | [B: 47925825021](https://github.com/mlf-lang/mlf/actions/runs/47925825021/attempts/1) |
|---|---:|---:|
| PR head / checkout tested | `f429f0af` / `372a3f9f` | `881b6f9c` / `a019a4c0` |
| Shard steps 1 / 2 / 3 / 4 (s) | 774 / 475 / 731 / 1079 | 551 / 245 / 609 / 555 |
| Last pre-gate job | backends-4 | optimizer-stdlib |
| Last backend job finish to last pre-gate finish | 0 s | 190 s (backends-3) |
| Workflow elapsed / total assigned runner-seconds | 1924 / 9946 | 2038 / 8653 |

The [shard 1 log for A](https://github.com/mlf-lang/mlf/actions/runs/47787765547/job/146526855227)
and [for B](https://github.com/mlf-lang/mlf/actions/runs/47925825021/job/147009052969)
verify the same 15 families, 164 cases, 198 paired rows and four workers.
The exact producer/suite artifact IDs differ (A: 16045332531 / 16045362885;
B: 16108735799 / 16107313172), as do the restored driver-cache keys. Each
job logged a different checkout. Fewer aggregate runner-seconds and shorter
shard steps coincided with **longer workflow elapsed time**; runners and
source/toolchain inputs were not experimentally matched.

To reproduce the table, run the [offline reporter](../tools/developer/ci_timing/README.md)
on each linked **attempt** and all its Jobs pages. In the saved Jobs JSON,
filter successful steps with `.name == "Exercise hosted backend matrix"`,
and subtract their UTC start from end. Sort successful jobs by completion time
to obtain the last pre-gate finisher. Both reports have 19 successful jobs,
one skip and job-selection hash `cf4a540cf31c0c4a9c4efcdaf5916ec674f139709e7ed534d75eb0c5cc516083`.
Do not include the separate cache-cleanup workflow just because its head matches.

## Collect the missing single-family sample

Use an idle Linux runner on a pinned checkout **after** the ordinary shard
setup has authenticated the GHC O2 producer, prepared its drivers and verified
and imported its suite. Record the run/attempt, runner image/CPU, checkout SHA,
producer/suite artifact IDs and digests, driver-cache key and hit/miss. Keep
the prepared cache quiescent for the entire series. A cache copied after
executing a shard is a different cohort. If setup is unavailable or
authentication fails, do not substitute arbitrary binaries or count a pass.

From the repo root, with the normal shard environment, save three **sequential**
standalone samples. Every sample gets the same initial cache bytes at the same
path; none writes back to the prepared cache. Allow room for the retained outputs.

```bash
set -euo pipefail
. tools/release/native-environment.sh
toolset="$PWD/.mlf-build/shared-ghc/bin"
export MLF_BUILD_RUNNER="$toolset/mlf-build-runner"
seed="$PWD/.mlf-build/cache"
test -d "$seed"
# Digest initial entry contents/modes/links, ignoring ownership and timestamps.
seed_hash() { tar -C "$1" --sort=name --format=gnu --mtime=@0 --owner=0 --group=0 -cf - . | sha256sum; }
series=$(mktemp -d "$PWD/.mlf-build/family-series.XXXXXX")
git rev-parse HEAD > "$series/checkout"
seed_hash "$seed" > "$series/seed.sha256"
sha256sum tests/test-catalog.json .mlf-build/shared-ghc/receipt.json \
  "$toolset"/{emlf,mlfpkg,compiler-tests,mlf-build-runner} > "$series/inputs.sha256"
for n in 1 2 3; do
  cp -a --reflink=auto "$seed" "$series/cache"
  seed_hash "$series/cache" | cmp - "$series/seed.sha256"
  python3 -B tools/testing/time_backend_family.py backends/primitive-runtime \
    "$toolset" "$series/sample-$n" "$series/cache"
  mv "$series/cache" "$series/cache-after-$n"
done
sha256sum --check "$series/inputs.sha256"
seed_hash "$seed" | cmp - "$series/seed.sha256"
```

Retain the three `family-command-timing.json` files and their referenced
verification/observation trees. Check their receipt hashes, exact family, case
IDs and coordinates (19 cases / 42 pairs at this catalog). Report every
`wall_ns`, median and range; preserve failures separately and do not pool cold
and warm runs. The monotonic child interval includes startup, build/preparation
and the selected tests; it is **not** marginal family time inside a shared
four-worker batch. Worker exit messages are printed after launch-order waits,
not as independent finish events. Neither these logs nor an assumed zero cost
for shared setup can replace a repeated full-shard and gate comparison before
changing the schedule.
