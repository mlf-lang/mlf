# Process startup and fanout (#558, phase 2C)

This Linux benchmark compares native MLF `Async.Process` (mlf-ncg and LLVM)
with a separate `System.Process` driver. It measures fresh executable starts,
one submit through join, and the time until all 100 jobs are reaped. It does
not test the `Async.Task` scheduler. Pipe versus SHM transfer, asynchronous
file reads and socket I/O are unavailable. The FIFOs below only synchronize
the experiment. No throughput is reported for missing operations.

## Run from the repository root

Use a matching `emlf` producer, Clang, GMP, GHC with the process package,
Python 3.11+, GNU time and Linux procfs with readable `smaps_rollup` and
task children. Allow enough descriptors and processes for 100 children,
100 guardians, the coordinator and the GHC RTS. Use an idle machine and
one CPU affinity mask throughout. All output paths below must be new.

```sh
python3 -B tools/shared/build.py --bootstrap-only --optimization 2 --ghc-jobs 2
suite=tools/performance/async-ipc
work=$(mktemp -d)
python3 -B "$suite/test_run.py" -v
python3 -B "$suite/build.py" --emlf .mlf-build/shared-ghc/bin/emlf --out "$work/bin"
python3 -B "$suite/run.py" --bin "$work/bin" --out "$work/smoke" --smoke
python3 -B "$suite/run.py" --bin "$work/bin" --out "$work/full"
python3 -B "$suite/run.py" --out "$work/full" --verify
```

`build.json` records compiler identities, commands and artifact hashes. Both
native backends consume the same checked xMLF and link the same Clang -O2
runtime. GHC builds each program once with `-O2 -threaded -rtsopts`. Each
binary runs with `+RTS -N -RTS` and `+RTS -N -xn -RTS`. Preserve `run.json`,
`raw.jsonl` and `summary.json` together. Verification replays the fixed plan
and all validation from raw observations, then compares the summary. A
partial run is invalid. A smoke run exercises all cases without a verdict.

## Timed work

* **cold** measures one fresh compiled empty program, from launch through
  exit, including the common Python subprocess overhead. The filesystem
  cache is left warm. MLF runs `ioReturn ()` and GHC runs `pure ()`.
* **single** runs one child at a time. A coordinator handles 25 requests
  per slot. Each MLF request has a fresh process scope. GHC calls
  `createProcess` and `waitForProcess` directly.
* **all100** permits 100 simultaneous children. All record arrival and
  block. A single FIFO write releases 100 bytes, one per waiting child.
* **jobs4** admits at most four at a time and refills on completion. The
  MLF coordinator submits all jobs and calls `waitNext` once per outcome.
  GHC workers draw from one queue, retaining their permit through wait.
  There is no barrier or artificial delay on this timed path.

For process cases the controller starts its monotonic nanosecond timer
immediately before writing `go` to an already ready coordinator. It stops
when it reads the flushed completion count after join. This includes the
request/reply, scheduling, scope management and any release barrier.
Coordinator startup, shutdown and external output checks are excluded.
Wall quantiles describe whole requests, including the entire batch for
fanout. The two runtimes provide different containment guarantees. MLF
pays for its real guardians and checks both exit and cleanup status.

Both sides launch the identical `./child ID MODE` in the same directory,
request only `LC_ALL=C`, use `/dev/null` for input and errors and capture
one numbered stdout file per child. MLF also sets its required PID-valued
`MLF_BUILD_SCOPE`. The helper checks that value when present. The controller
checks the exact record count and format, IDs, PID relationships, digest
and absence of live members after the acknowledgement. It removes each
file before the next request. Child intervals run from C main entry to
just before printing. The maximum number of overlapping half-open
intervals is a lower bound on live processes, independent of permits.

## Memory and missed observations

RSS uses a separate matched pass with one replay per slot. For an empty
program GNU time reports the kernel peak for that one process, in KiB.
For process workloads the harness holds each full cohort at a barrier
(1, 100 or 4). Only the capped memory replay uses private gates to keep
new arrivals from taking older workers' release bytes. This changes
admission timing. RSS describes held populations and may miss transients
between cohorts. It cannot establish a continuous lifetime maximum.

`tree.py` walks every task's children from the coordinator before and after
each pair of sweeps. It checks the graph against child PID/PPID records,
including one guardian per MLF child. Each sampled process must stay
within the controller’s CPU affinity. Reads of `smaps_rollup` are sequential
while membership is held fixed. Sum the RSS within each sweep, then take
the maximum. Shared pages count once per mapping in each process, so this
can greatly exceed physical memory, especially after fork. The external
controller is excluded. No per-PID maxima are added.

The target start interval within each pair is 1 ms. The report includes
sweep durations, observed start gaps, skipped ticks beyond the target,
and missing sweeps. The gap between cohorts is outside the sampling window.
An unreadable process, changed membership, missing sweep or missing child
invalidates the run. Raw timestamps and the PID-ordered RSS vectors allow
recomputing each sum and checking it against every child's live interval.

## Comparisons

Each of 20 groups runs two mirrored eight-slot sequences for each case
and metric. Projecting onto any one MLF (A) and one GHC (B) gives ABBA
and BAAB. The plan alternates which sequence goes first, swaps positions
within the two families and rotates cases. Each variant supplies 1,000
cold and 1,000 single observations **per direction**, plus 40 batches per
fanout case per direction. Quantiles use nearest ranks.

Within a group take the MLF/GHC ratio of total elapsed times for equal
work or the ratio of maximum synchronized peaks. Report both directions
and their within-group combination separately. The paired contrast
`ABBA_over_BAAB` divides each group's ABBA ratio by its BAAB ratio.
Its interval diagnoses order sensitivity and never votes on a win.
Across the 20
group units use the median paired ratio and order statistics 6 and 15,
a two-sided distribution-free sign interval (95.86% nominal coverage
under independent sampling). Machine drift and order effects can violate
independence. These are pointwise intervals. A case earns `win` only when
**every** upper bound for wall time and RSS against both GHC settings
is strictly below one, in both directions and combined. All other
comparisons remain `unresolved`. No claim extends to the missing IPC cases.
