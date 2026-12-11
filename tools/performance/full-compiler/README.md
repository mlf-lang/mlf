# Complete compiler endpoints and private projection views

## Production split measurements for issue #67

On Linux, use matching optimized producer binaries and a single CPU in the
process affinity mask. The GHC-hosted pair can be built with
`python3 tools/shared/build.py --bootstrap-only --optimization 2 --build-dir "$HOST_BUILD"`.
Use the package manager's matching native build runner. For the native lane,
first use that hosted pair to build and publish both native tools from the same
producer checkout. Keep producer construction outside the measured target build.

`split_workload.py` projects the tracked import closure at a target revision
into its original package boundaries. Each projected package contains its local
dependency edges and selected source bytes. It records every module digest and
crate in `workload.json`. Use separate target worktrees for the frozen 103
(`13751c08`), frozen 108 (`67261eb1`), and current compiler.

```sh
perf=tools/performance/full-compiler
python3 "$perf/split_workload.py" --source "$TARGET_CHECKOUT" --output "$PROJECTION"
python3 "$perf/split_run.py" --manifest "$PROJECTION/mlf-package.json" \
  --compiler "$TOOLBIN/emlf" --manager "$TOOLBIN/mlfpkg" --runner "$RUNNER" \
  --clang "$CLANG" --runtime "$PWD/runtime/mlf_runtime.c" --cpu "$CPU" \
  --cache "$RUN/cache" --build-dir "$RUN/products" --output "$RUN/cold" \
  --cache-state cold --target emlf
python3 "$perf/split_ghc.py" --workload "$PROJECTION/workload.json" --ghc "$GHC" \
  --ghc-host-build "$HOST_BUILD" --wrapper "$TARGET_CHECKOUT/host/ghc/app/emlf/Main.hs" \
  --cpu "$CPU" --output "$RUN/ghc"
```

`GHC` names GHC 9.14.1. Its fixed primitive package is prepared before timing.
Later controls can use `--package-db "$RUN/ghc/dependencies/package-db"` with
the same producer. Every GHC control starts in a fresh target directory and
verifies that both the object and interface inventories equal the frozen closure
plus the Main wrapper. For correctness checks on LLVM **emitted by** a frozen
compiler, use the runtime ABI from its frozen source revision.

For a warm build repeat the package command with the same product and cache
directories, `--cache-state warm`, and a fresh measurement output. For the
two-tool workload, use the producer checkout's original root manifest and
pass both `--target emlf` and `--target mlfpkg`. Give each lane and independent
cold replicate its own directory. Record the stack limit for each cohort.

For the checked-IR linking control, pass `--link-mode ir` with its own cold
cache and product directory. The default `--link-mode native` measures the
issue #67 acceptance endpoint. Both use the production split scheduler.

On frozen 103 at producer 49b3598c, two single-worker runs per route gave
134.68 s for native linking and 115.04 s for checked-IR linking, versus 85.01 s
for GHC. The historical direct plan took 94.89 s and produced the same binary
as split IR. Its executable crate identifier differs from the production one.
[Measurements, package identities and per-action timings](evidence/split-hosted-frozen103-link-modes.json).

Use the original frozen source checkout and its full-compiler workload when
replaying the direct oracle with the production executable identity. Select
the same CPU and producer as for the split run.

```sh
taskset -c "$CPU" python3 -B tools/performance/full-compiler/qualify.py \
  --workload "$ORIGINAL_WORKLOAD" --setup "$SETUP/setup.json" \
  --producer "$PRODUCER" --producer-source "$PRODUCER_SOURCE" \
  --lane mlf-native --fused-plan --match-split-endpoint --output "$WORK/direct"
```

This option gives the root the package manager's executable crate name.
The timed worker emits whole-program LLVM, builds the LLVM object, compiles
the producer runtime, and links the executable. Its receipt records the root
identity, the runtime object digest and all four stage timings. Fixed
dependencies and the crate descriptions are prepared before the timer.

With `MLF_QUERY_PROFILE=1`, the compiler writes six query-region clocks to
a `.query-profile` file beside each crate's `.queries` report. Match the crate
identifier and the ordered group IDs and members before comparing these clocks
across routes. The frozen 103-module comparison records one instrumented run per
route alongside uninstrumented scheduler and compiler timings. [Query phase measurements](evidence/split-hosted-frozen103-matched-query-phases.json)

The timed MLF command includes package scheduling, checked artifact admission,
LLVM generation, object compilation, and native linking. The sampler retains
the command, tool identities, cache inventory, process-tree RSS samples, CPU
time, and intermediate package reports. The compact receipt records task times,
dependency modes, cache decisions, inferred groups, and published program
digests. Warm cache inventory hashing occurs outside the timed command.

The [first Linux split baseline](evidence/split-baseline-1da49d32.json) records one
frozen-103 pair and a separate cold/warm two-tool measurement.

### Current compiler at `e2fff438`

The December 9 [split measurements and checked-crate profiles](evidence/split-current-e2fff438.json)
use the 108-module projection of `e2fff438` for both producers. The hosted
compiler took 144.90 s versus 111.60 s for GHC (1.298×). The native compiler
took 252.73 s versus 110.79 s for GHC (2.281×). These are geometric means
of two MLF runs per lane and the GHC controls spanning each pair. All four
MLF runs inferred 8,081 groups from empty target caches and linked identical
executables. Maximum sampled process-tree RSS was 1.28 GiB for hosted MLF
and 3.20 GiB for native MLF.

The two-tool producer build and the separate 25-module `mlf-crates` profiles
are excluded from these times. The profiles cover checked artifact production.
They do not measure LLVM generation or linking.

### Canonical xMLF term rendering

The public term printer was changed to use the existing chunk renderer. The
retained library LLVM action evaluated the printer 156 times and allocated
about 107 MB fewer GHC heap bytes. The separate 25-module checked action
evaluated the public printer zero times. The canonical output matched the
recursive reference on 1,463 terms, 8,778 precedence checks and eight error
cases.

| Producer | Ordinary | Chunk printer | Matched GHC | Candidate/GHC |
| --- | ---: | ---: | ---: | ---: |
| GHC-hosted MLF | 132.59 s | 132.39 s | 116.10 s | 1.140 |
| Native MLF | 230.73 s | 229.05 s | 116.10 s | 1.973 |

The native cold pairs saved 1.38 s and 1.99 s. Its peak individual RSS rose
from 2,026 to 2,190 MiB and the process-tree maximum rose from 2,549 to
2,790 MiB. The hosted pairs moved in opposite directions. At the largest
hosted candidate tree sample (2,135 MiB), two emlf PIDs each reported
1,003,536,384 bytes of RSS. The neighboring samples contained one of those
PIDs. Summed RSS can count shared pages more than once.

The [matched receipt](evidence/split-public-term-chunks.json) records both
GHC control pairs, ordinary split timings, phase samples, peak observations,
warm and real-edit reuse, and the generated-program checks. The
[experimental patch](evidence/public-term-chunks.patch) applies with
`git apply` to `4868cbe88b4553d00b022d5fe333ae800eb1bfed` and includes
the registered regression and the generated prelude identity.

### Writing complete octets in the bitstream encoder

On the frozen 108-module target, writing an entire octet directly took
132.92 s with the GHC-hosted producer. The matched original took 133.83 s
and GHC took 116.42 s. The two candidate builds saved 1.22 s and 0.62 s,
with a candidate/GHC ratio of 1.142. Peak process RSS fell from 959.8 to
899.8 MiB and peak tree RSS from 1,182.6 to 1,132.4 MiB. Each MLF build
inferred all 8,081 target groups and linked the same executable.

The [matched receipt](evidence/split-owned-encoder-octets.json) includes
per-crate wall times, peak-RSS samples, cache decisions and generated-program
checks. The [source patch](evidence/owned-encoder-octets.patch) reproduces
the writer, its registered tests and the generated builtin identity.
Both candidate tools passed the language checks. Their Linux native binaries
were also reproduced at the original source location.

The matched native producer took 232.36 s with the direct writer and 232.47 s
with the original writer. GHC took 118.04 s (candidate/GHC 1.969). Original
and candidate peak process RSS were 2025.9 and 2048.0 MiB, respectively.
Peak tree RSS was 2512.8 and 2567.6 MiB. The paired changes in wall time
(original minus candidate) were +1.03 and -0.81 s. The hosted and native
builds all linked the same target executable.

The native timing pairs changed in opposite directions and both peak
memory measures increased. The direct writer remains an experimental patch.

### Collecting nominal names from checked crate bodies

The checked crate ABI rejects undeclared nominal datatypes in sorted order. The [candidate implementation and regression](evidence/checked-nominal-census.patch) collect names from terms, types, declarations and computation evidence into one set. On the captured 25-module library, the original collector visited terms 458,095 times and types 1,023,247 times. Its retained LLVM and ABI bytes matched across eight uninstrumented runs. Median allocations decreased from 30.61 to 29.91 GB while the highest-residency metric for that isolated action rose by about 18 MiB. An independent differential covered 657 terms, deep left and right spines, 4,096 distinct names and repeated declarations.

The hosted frozen-108 cold build took 134.50 s with the original compiler and 133.28 s with the candidate. GHC took 117.83 s, for a candidate/GHC ratio of 1.1311. The forward and reverse comparisons saved 0.59 and 1.84 s. The highest process RSS fell from 959.8 to 957.8 MiB. The process-tree peak fell from 1206.3 to 1180.6 MiB. All four linked compilers matched byte for byte. The [two-producer receipt](evidence/split-checked-nominal-census.json) includes individual timings, per-crate actions, cold/warm/edit behavior and 80 generated-program executions. The independently checked native producer took 234.28 s with the original collector and 233.35 s with the candidate. GHC took 120.14 s (candidate/GHC 1.9423). The paired baseline-minus-candidate differences were +0.31 s and +1.54 s. The highest individual and tree peaks changed from 2138.2 and 2657.4 MiB to 2070.5 and 2592.6 MiB. All four native linked products matched. Each producer passed its 17 language cases, eight checked-artifact replays and 80 generated-program executions. Both producer lanes ran faster in both pair orders with lower peak RSS. The compiler now uses the shared set.

### Checked scoped fields at the boxed crate boundary

For #229, this [placement experiment](evidence/boxed-checked-scope-placement.patch) combines scoped constructor-field folding with erasure before running the existing erased optimizer. The retained 25-module action exercised the library entry. The separate ABI fixtures exercised the library and factory-root entries 7 and 8 times respectively, with zero visits to the generic root. Both routes produced the same trees as the original pass. All 12 emitted LLVM files matched byte for byte and assembled. A separate differential covered 1,899 scoped comparisons. The retained action median moved from 11.25 to 11.12 s.

| Producer | Baseline s | Candidate s | GHC s | Candidate/GHC | Process MiB, A / B | Tree MiB, A / B |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| GHC-hosted | 134.87 | 134.58 | 117.69 | 1.1435 | 959.8 / 959.8 | 1950.3 / 1912.7 |
| Native stage 2 | 233.48 | 233.18 | 119.03 | 1.9590 | 2051.7 / 2029.7 | 2570.9 / 2548.5 |

The first hosted pair saved 0.83 s and the reverse pair took 0.24 s longer. The first native pair took 1.05 s longer and the reverse pair saved 1.67 s. All eight linked MLF executables matched. Each lane retained warm and edited query reuse. Both hosted maximum tree samples included two emlf processes with equal RSS, and the sampler counted both. The [full receipt](evidence/split-boxed-checked-scope-placement.json) includes individual timings, phase samples, memory, generated-code checks and an additional native-cohort GHC control of 120.19 s. The paired timings support keeping the placement as an experiment.

### Single-shape artifact decoding

The checked artifact reader asks which type shape has already been decoded for a wire node. On the retained 25-module action, 522,833 of 1,625,867 lookups found a single cached shape. The [experiment](evidence/single-shape-decode-memo.patch) stores that first shape and value directly, then creates a list when a second shape appears. On this action the hosted median fell from 11.255 to 11.055 seconds, while peak RSS rose from 504,456 to 559,502 KiB.

| Producer | Baseline s | Candidate s | GHC s | Candidate/GHC | Process MiB, A / B | Tree MiB, A / B |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| GHC-hosted | 132.94 | 132.76 | 117.00 | 1.1347 | 959.8 / 957.8 | 1182.6 / 1183.9 |
| Native stage 2 | 232.86 | 231.75 | 117.39 | 1.9741 | 2029.6 / 2128.0 | 2667.5 / 2619.1 |

The two hosted pairs moved in opposite directions. The native candidate saved 0.22 and 2.00 seconds with a higher single-process peak. Both lanes produced the same linked compiler and preserved warm and edited query reuse. The [full receipt](evidence/split-single-shape-decode-memo.json) records the individual builds, generated programs, and sampled process trees. The source change remains experimental.

### Integer-map reads in the compiler

A 25-module cold checked action evaluated 67,792,896 integer-map reads. Of
those, 25,424,582 came from following graph representatives and 9,651,938
from fetching a representative's node. A separate library LLVM action made
11,887,266 reads. It also evaluated the optimizer's `usesName` wrapper
3,495,432 times. That wrapper calls map membership, which is already included
in the read total. Wall time and peak memory are measured on ordinary producer
binaries. The [source-site receipt](evidence/split-intmap-source-sites.json)
contains every counter and the associated module and artifact digests.

On Linux, run `python3 map_read_overlay.py prepare SOURCE SCRATCH` on a clean
checkout of `4868cbe88b4553d00b022d5fe333ae800eb1bfed`. Use a new scratch
directory. Run `clang -O2 -c SCRATCH/count.c -o SCRATCH/count.o`. For a separate diagnostic
build of the GHC-hosted compiler, put `SCRATCH/overlay` first in the module
search path, use a fresh GHC object directory, and link the counter object.
Run one compiler process on one CPU with one GHC capability and set
`MLF67_MAP_SITES` to a fresh output filename for each invocation. Run
`python3 map_read_overlay.py report SCRATCH/sites.json COUNTS` to join the
counter stream to the originating source lines.

The ordinary and instrumented compilers produced the same checked object,
interface and 3,465 query payloads at each fixed location. Moving the output
prefix or query directory preserved every interface byte. Moving the physical
copy of the dependencies changed seven path strings in the interface. Its
encoded nodes and roots stayed byte-identical, and restoring the original
directory reproduced the original interface. Both compilers also produced
identical LLVM and interface contracts. A second build reproduced all 559
counters on each action. The
receipt includes the separately sampled native worker names from two complete
cold builds. Their instruction samples and the hosted evaluation counts have
different units.

### Fixed-count integer right shifts

Both ordinary split lanes were measured with the same frozen target, fresh
target directories, one Linux CPU, and two GHC controls bracketing four MLF
builds (A, B, B, A). The GHC-hosted compiler took 135.16 s before and 134.60 s
after the change, against 116.05 s for GHC. The native compiler took 233.44 s
before and 232.57 s after, against 117.10 s for GHC. The candidate/GHC ratios
were 1.160 and 1.986. Maximum sampled process-tree RSS rose from 1,183 to
1,237 MiB in the hosted lane and fell from 2,788 to 2,549 MiB in the native
lane. A single high native control contributed to that latter difference.
A brief read-only source search coincided with the hosted series.

The [receipt](evidence/split-fixed-count-right-shift.json) records the two
producer pairs, semantic checks, independently reproduced frozen outputs,
per-run phase measurements, and generated-program checks. To reproduce the
candidate, apply [the patch](evidence/fixed-count-right-shift.patch) to
`4868cbe88b4553d00b022d5fe333ae800eb1bfed` using `git apply` and follow the
ordinary split measurement procedure above. The compiler default is unchanged.

### Linux child process launch

On Linux with glibc 2.24 or later, the compiler and package manager can
use posix_spawnp for inherited streams. An absolute executable
can also use a child working directory on glibc 2.29 or later. Redirections,
relative executables with a new working directory, and failed spawn attempts
keep the existing fork/execvp behavior.

The [matched Linux launch comparison](evidence/split-linux-spawn.json)
holds the target runtime and projected source at `e2fff438`.
Two hosted builds per side took 146.69 s before and 143.57 s after
(geometric means). All four produced identical executables. The largest
sampled process tree fell from 1,773 to 1,294 MiB. A fork can count
shared pages twice in that metric. The largest individual process was
about 889 MiB on both sides.

The native producer took 260.55 s before and 255.64 s after in a
separate four-build block. Its GHC controls averaged 114.34 s. The native
candidate still took 2.236 times as long as GHC. The hosted and native
blocks produced the same executable from the frozen target inputs.

Run `python3 -B -m unittest test_linux_spawn test_runtime_protocol` from
`tools/performance/process-spawn` to check environment and process group
inheritance, descriptors, signals, timeouts, and fallback behavior.

### Combined split producer on the current workload

The [combined producer comparison](evidence/split-integrated-current.json) measures
the parser, package manager and collector changes together on the same frozen
108-module target. Each lane has two runs per producer, bracketed by two fresh
single-core GHC builds. Times below are geometric means.

| Producer | Previous seconds | Combined seconds | GHC seconds | Combined / GHC | Highest process-tree RSS, previous / combined |
| --- | ---: | ---: | ---: | ---: | ---: |
| GHC-hosted MLF | 136.60 | 134.92 | 109.27 | 1.235 | 1,153 / 1,161 MiB |
| MLF-generated native | 244.10 | 236.54 | 109.83 | 2.154 | 2,988 / 2,784 MiB |

Every cold MLF run inferred all 8,081 groups with zero target cache hits and
linked the same executable. Editing one group reinferred one and reused 8,080.
Restoring the source reproduced the original binary. Both combined producers
still take longer than GHC. The native peak fell in this comparison, while the
hosted tree sample rose by 7 MiB. Individual-process peaks, per-crate times
and the separate two-tool bootstrap are in the receipt.

The [generated-program checks](evidence/split-combined-programs.json) compare
ten benchmarks emitted by each compiler in both lanes. Every pair produced
identical LLVM and program output. Each executable used its own runtime, so
the collector change affected the linked bytes. Across the ten benchmarks the
geometric mean elapsed-time ratio was 0.999 for programs emitted by the hosted
producer and 0.976 for programs emitted by the native producer. Individual
programs varied, and these short runs measure the generated programs only.

### Reusing discovery reads during package admission

[Package discovery measurements](evidence/split-package-discovery-reads.json)
cover the 108-module plan. A temporary table retains up to 128 files and
4 MiB of source text during discovery. Admission still reads each file and
checks its owner, exact contents and requested syntax before reusing parsed
metadata. Plan parsing fell from 115 calls to 108. Median time to produce the
plan fell from 1.285 to 1.000 s hosted and from 3.53 to 2.82 s native.

On the frozen current compiler, the two hosted cold builds averaged 134.44 s
against 135.82 s for the paired parent and 109.59 s for GHC. Native builds
averaged 238.27 s against 239.40 s for the parent and 110.12 s for GHC.
The linked products, edited builds and restored cached results agreed between
each pair. Both standalone producers emitted the same ten benchmark
executables as their paired parents. The integrated source also passed the
registered checks, the cold and warm two-tool build, and all 17 language
controls with each producer.

### Published compiler on the historical split targets

The [historical split receipts](evidence/split-published-history.json) use the published
local-evidence compiler at 3ca15bbc125b. Each row has two fresh target builds
bracketed by two GHC controls on one CPU. Times are geometric means.
The memory columns show the largest individual and process-tree RSS
observed across the two MLF builds in that row. The receipt includes
the GHC peaks, per-crate scheduler times, cold-cache decisions, warm
reuse and executable hashes. The two-tool setup is outside the interval.

| Modules | Frozen source | Producer | GHC s | MLF s | MLF/GHC | MLF process MiB | MLF tree MiB |
| ---: | --- | --- | ---: | ---: | ---: | ---: | ---: |
| 103 | 13751c08c8 | hosted | 83.34 | 104.96 | 1.2594 | 758.32 | 1537.07 |
| 103 | 13751c08c8 | native | 84.65 | 180.21 | 2.1288 | 1775.60 | 2155.84 |
| 108 | 67261eb15c | hosted | 92.24 | 113.20 | 1.2273 | 813.74 | 1037.02 |
| 108 | 67261eb15c | native | 91.43 | 191.33 | 2.0926 | 1857.46 | 2288.85 |

The 108-module current-main projection and both historical revisions
have independent source identities and timings. No historical fused
time is part of these comparisons.

### Package-manager file reads

The [Linux file-read receipts](evidence/split-package-read-attribution.json) follow one ordinary split build for each producer, first cold and then with its own cache warm. Each build used one CPU. Only the package manager and its threads contribute bytes. Child compiler and linker reads, memory mappings and physical storage traffic are outside this measurement. Traced time does not contribute to the cold-build speed comparison.

| Manager | Cache | Project MiB returned | Distinct paths | Paths reopened | Query groups reused |
| --- | --- | ---: | ---: | ---: | ---: |
| hosted | cold | 722.0 | 465 | 277 | 0 |
| hosted | warm | 531.4 | 314 | 268 | 8081 |
| native | cold | 691.3 | 466 | 278 | 0 |
| native | warm | 500.7 | 315 | 269 | 8081 |

To reproduce attribution, run the existing single-job command directly under Linux strace. Use a fresh trace directory for each capture and an absolute executable path. Set CPU affinity outside strace. The deepest matching area receives a file when roots overlap. The analyzer emits relative area totals and a digest of the included raw traces. Discard timing from these diagnostic runs.

~~~sh
mkdir "$trace_dir"
taskset -c "$cpu" strace -ff -qq -y -s 0 \
  -e trace=open,openat,openat2,read,pread64,readv,preadv,preadv2,clone,clone3,fork,vfork,execve,execveat \
  -o "$trace_dir/sys" -- "$manager" "$@"
python3 tools/performance/full-compiler/manager_file_reads.py \
  --prefix "$trace_dir/sys" --manager "$manager" \
  --area "target=$target" --area "cache=$cache" --area "products=$products" \
  --area "tools=$tool_dir" --area "source=$producer_source" --area "runtime-source=$runtime_source"
~~~

A successful zero-byte read is counted as a read. Failed calls and opens flagged O_DIRECTORY or O_PATH are excluded. A repeated open counts once per distinct path opened more than once. The root, its pthread and a separate child process were also checked with a small live control.

### Checked dependency reads by compiler process

Run the compiler reader on the same Linux syscall capture. Pass the absolute paths recorded by strace for the package manager, compiler, target and cache. A flat tar archive of the files from one trace prefix can also be read directly with `--archive`. The workload manifest identifies each crate by the complete set of module sources its compiler process read.

~~~sh
python3 tools/performance/full-compiler/compiler_file_reads.py \
  --prefix "$trace_dir/sys" --manager "$manager" --compiler "$compiler" \
  --cache "$cache" --target "$target" --workload "$target/workload.json"
~~~

On the frozen 108-module target at `e2fff438`, ten compiler processes read 79.45 MiB from published dependency and built-in interface and object files in each cold build. For each file, keeping the reader with the most returned bytes leaves 53.21 MiB read by the other processes. Seven of the nine library interfaces and seven of the nine objects had multiple readers. The two warm builds recorded zero positive reads of these files in compiler processes. The hosted and native traces agreed down to the byte counts for each reader of each file. These figures measure bytes returned by system calls. Timing dependency decoding and physical I/O requires separate measurements. [Frozen workload, producer identities and per-crate reads](evidence/split-compiler-dependency-reads.json)

### Query phases inside each source compiler

Set `MLF_QUERY_PROFILE=1` for a separate run of the normal split command with a fresh target cache. Keep the package cache and build report until the query clocks have been read. The following command checks the report against the split receipt and prints each crate's group counts, fingerprints and six clock totals.

~~~sh
python3 tools/performance/full-compiler/compiler_query_phases.py \
  "$output/split-receipt.json" "$build_dir/build-report.json"
~~~

If the cache has moved, pass `--cache NEW_LOCATION`. A package-level hit can retain clocks from a previous invocation. The reader reports each such job separately and adds zero to the current compilation. The clocks use milliseconds and measure work demanded in each region, including raw-query recording in the inference region. Compare the complete compile-and-link endpoints using the ordinary uninstrumented repetitions. [Both production compilers on the same frozen 108-module workload](evidence/split-compiler-query-phases.json)

<!-- historical-resolved-graph-start -->
### Historical cold builds with resolved graph identities

These [matched measurements](evidence/split-resolved-graph-history.json) use [the published producer](https://github.com/zxg0623/mlf/commit/4868cbe88b4553d00b022d5fe333ae800eb1bfed). Each frozen source and producer lane has its own two cold builds and two bracketing GHC controls. All compilers ran on one CPU, with empty target caches. Elapsed times are geometric means. Memory columns show the largest observed process and process-tree RSS in each MLF pair.

| Modules | Frozen source | Lane | GHC s | MLF s | MLF/GHC | Peak process MiB | Peak tree MiB |
| ---: | --- | --- | ---: | ---: | ---: | ---: | ---: |
| 103 | 13751c08c8 | hosted | 84.97 | 103.72 | 1.2207 | 723.3 | 1330.9 |
| 103 | 13751c08c8 | native | 84.49 | 179.62 | 2.1258 | 1757.9 | 2138.7 |
| 108 | 67261eb15c | hosted | 99.71 | 122.63 | 1.2299 | 814.7 | 1036.5 |
| 108 | 67261eb15c | native | 95.18 | 191.40 | 2.0110 | 1820.1 | 2262.5 |

The current complete target at e2fff438 has its own comparison below. The [earlier historical data](evidence/split-published-history.json) retains the identity of its previous compiler.
<!-- historical-resolved-graph-end -->

### Local evaluation of the upstream bitstream reader and type printer

[PR 220](https://github.com/mlf-lang/mlf/pull/220) changes the bitstream reader and type printer. These Linux runs used the same 108-module target as the performance branch and the exact files from upstream commit `61afe4a0013b`. Each producer has its own two GHC controls. The upstream M1 measurements use a different target and are reported separately in that PR.

The [GHC-hosted comparison](evidence/split-upstream220-hosted.json) took 135.13 s on the branch and 132.17 s with the upstream sources, versus 115.57 s for GHC. The candidate-to-GHC ratio was 1.1436. Paired seconds saved were +5.31 and +0.62. Peak individual RSS changed from 960.0 to 939.1 MiB and peak tree RSS from 1182.8 to 1264.3 MiB. The four MLF builds produced the same executable.

The [MLF-generated native comparison](evidence/split-upstream220-native.json) took 227.58 s on the branch and 220.23 s with the upstream sources, versus 113.16 s for GHC. The candidate-to-GHC ratio was 1.9461. Paired seconds saved were +6.25 and +8.46. Peak individual RSS changed from 2029.4 to 2152.9 MiB and peak tree RSS from 2551.9 to 2642.7 MiB. The four MLF builds produced the same executable.

### Direct helper calls in generated native workers

The [allocation-site receipt](evidence/split-native-state-worker-sites.json) supplements the [constructor census](evidence/split-native-allocation-profile.json) with direct calls from specific LLVM functions. A single-threaded native compiler checked the same 25 modules under both binaries. The interface, checked object, query report and all 3,465 query products matched. All ten regenerated instrumented units matched the LLVM used for the measured executable.

The ordinary source worker `Bootstrap.Bitstream.packedField` accounted for 9,480,617 calls to `closure.capture.5` and 9,480,617 to `allocate.thunk.fill.3` across four executed sites. The table in the receipt also covers the general writer, parser combinators and rendering helpers. The source-worker trace did not cover the LLVM or package-core crates. These counts describe this executable and workload. They cannot establish a speed improvement.

Supply the original LLVM units in their original link order. For example, the following commands instrument two units and read back one diagnostic run.

```sh
python3 tools/performance/full-compiler/native_allocation_sites.py instrument new-probes crates=/path/to/crates.ll compiler=/path/to/compiler.ll
# Compile both copies with the recorded Clang flags and link new-probes/site_counters.c with the original remaining objects.
# Run the checked action once with MLF67_ALLOC_SHAPES pointing at a fresh, previously nonexistent counts.tsv.
python3 tools/performance/full-compiler/native_allocation_sites.py summarize new-probes/sites.json counts.tsv sites-report.json
```

Keep each unit and its digest with the site map. Each counter ID identifies the unit, original LLVM line, generated function and helper. Use a source-name trace only when it reproduces the same LLVM for that unit. Validate the exit status and output of each compiler action before interpreting the counts.

### Optional profile feedback for the native C runtime

The example-trained setup accepts `--profile-runtime-frames` on Linux x86-64 with Clang. It applies the independent example profile to the producer runtime, keeps `apply_forced` and `force_fast` separate, and checks the reported stack sizes of `force` and `mlf_apply2`. The default continues to use the ordinary C runtime object. These checks cover individual frames. Both complete producers also ran with the ordinary 8 MiB stack limit.

| Native producer setup | Complete cold s | GHC s | MLF/GHC | Peak process MiB | Peak tree MiB |
| --- | ---: | ---: | ---: | ---: | ---: |
| First training, generated LLVM feedback | 222.64 | 112.29 | 1.9827 | 2088.5 | 2609.7 |
| First training, with runtime feedback | 220.66 | 112.29 | 1.9650 | 2176.4 | 2670.0 |
| Independent retraining, generated LLVM feedback | 222.78 | 112.52 | 1.9799 | 2087.9 | 2609.1 |
| Independent retraining, with runtime feedback | 221.41 | 112.52 | 1.9677 | 2070.3 | 2555.0 |

Seconds saved per matched pair in run order were +2.41, +1.56, +2.02 and +0.72. All eight native cold builds inferred all 8,081 groups from an empty cache, admitted nine native library dependencies and produced identical target executables. Regenerating the example profile changed the producer binaries. Reusing each saved profile reproduced its measured candidate binaries byte for byte.

In a [separate 128 MiB nursery comparison](evidence/split-native-runtime-frame-nursery.json), the same independently trained producer binaries took 224.72 s with LLVM-only feedback and 225.86 s with runtime feedback. The matched GHC control took 119.12 s. Paired seconds saved were +0.02 and -2.31. Peak tree RSS reached 2396.5 and 2444.8 MiB. Both arms used `MLF_NURSERY_MB=128`. Each configuration uses its own GHC controls. The measured effects of training and nursery size cannot be multiplied.

Use the training command below with the extra flag to reproduce this configuration. The target retains the ordinary split scheduler and Clang -O2. The experiment used the default nursery in both arms. [Full cold, warm and single-edit receipts, tool hashes, frame sizes, phase timings and generated-program checks](evidence/split-native-runtime-frame-feedback.json).

### Example-trained native producer setup

This optional Linux x86-64 experiment trained both generated native tools. The default producer is unchanged. The measured complete compiler used ordinary split scheduling, cold checked caches, native linking and Clang -O2. [Per-run wall/CPU time, process and process-tree RSS, query decisions, compiler identities and phase timings](evidence/split-native-ir-feedback.json).

| Native producer | Complete cold s | GHC s | MLF/GHC | Peak process MiB | Peak tree MiB |
| --- | ---: | ---: | ---: | ---: | ---: |
| Ordinary | 233.89 | 117.03 | 1.9985 | 2030.0 | 2552.4 |
| Example-trained | 229.13 | 117.03 | 1.9578 | 2070.0 | 2590.4 |

Run the ordinary cold build of both tools and retain its populated cache, build report and receipt. The training command verifies these inputs and its no-feedback controls. Provide an unused output directory, the matching Clang profile runtime archive and an available Linux CPU. Training uses repository examples only. The earlier configuration that also applied feedback to the C runtime failed to build the full target. Its elapsed time is excluded.

    python3 -B "$perf/train_native_producers.py" --source "$SOURCE" --report "$BUILD/build-report.json" --receipt "$COLD/split-receipt.json" --cache "$CACHE" --stock-bin "$BUILD/bin" --clang "$CLANG" --runner "$RUNNER" --llvm-profdata "$LLVM_PROFDATA" --profile-runtime "$PROFILE_RUNTIME" --cpu "$CPU" --output "$TRAINED"

Repeat the held-out current target with split_run.py, using the trained emlf and mlfpkg. These figures describe the native lane only. Run `python3 -B -m unittest test_train_native_producers` in this directory for the input, ELF equivalence and runtime-selection controls.

### Growing the default native nursery with the old generation

The ordinary native compiler starts with a 64 MiB nursery. On an uncapped default heap it can enable another 64 MiB at the same base once live old-generation data reaches 256 MiB. An explicit nursery size or a heap cap selects a fixed size. The registered nursery suite exercises a pinned object across this transition and allocates into the newly enabled blocks.

On the frozen 108 modules, geometric-mean cold time changed from 231.58 to 228.09 s. GHC took 117.77 s. The native/GHC ratio was 1.9367. The two paired comparisons saved 3.56 and 3.43 s. The maximum individual RSS changed from 2098.9 to 1920.9 MiB and process-tree RSS from 2621.7 to 2441.2 MiB. All four linked frozen outputs were byte-identical. The 25-module checked action took 40.84 and 41.08 s. Both rebuilt GHC-hosted tools matched the preceding revision byte for byte.

For ten generated programs linked with their respective producer runtimes, candidate/control geometric-mean wall ratios were 1.0074 across the standard inputs and 0.9947 across the larger inputs. The [measurements](evidence/split-native-adaptive-nursery.json) include all program samples, source hashes, split phases, cold/warm/edit checks and the earlier collection counters. Reproduce the cold comparison with the production split commands above, using the runtime from each producer to bootstrap both tools and the same frozen runtime in every timed target build. Leave MLF_NURSERY_MB unset.

#### Historical split builds with the adaptive nursery

Each row compares the previous native producer with the adaptive nursery on the same frozen sources. Two fresh builds per producer are bracketed by two GHC builds on one CPU. The memory columns show the largest sampled RSS among the two builds for each producer.

| Modules | Frozen source | Parent s | Adaptive s | GHC s | Adaptive/GHC | Process MiB, parent → adaptive | Tree MiB, parent → adaptive |
| ---: | --- | ---: | ---: | ---: | ---: | ---: | ---: |
| 103 | `13751c08` | 177.70 | 176.77 | 87.49 | 2.0206 | 1711.8 → 1661.2 | 2095.8 → 2041.8 |
| 108 | `67261eb1` | 189.32 | 188.11 | 96.41 | 1.9512 | 1717.7 → 1740.6 | 2147.1 → 2169.8 |

The parent-minus-adaptive elapsed differences were +2.01 and -0.15 s on 103 modules and +1.87 and +0.56 s on the historical 108 modules. Each cohort produced identical linked output in all four native builds. Both warm replays per cohort reused every target query group. The [individual receipts](evidence/split-adaptive-nursery-history.json) include the tool identities, source projection, action times, cache decisions and memory peaks.

### Native producer nursery size

The same example-trained native compiler and package manager built the complete frozen 108-module target twice per setting on one logical CPU. The target used empty caches, ordinary split scheduling, Clang -O2 and native linking. The runtime default remains unchanged. [Individual runs, phases, frozen sources, cache decisions and output checks](evidence/split-trained-native-nursery.json).

| Native producer setting | Cold s | GHC s | MLF/GHC | Peak process MiB | Peak tree MiB |
| --- | ---: | ---: | ---: | ---: | ---: |
| Default (64 MiB) | 234.93 | 119.55 | 1.9651 | 2071.8 | 2593.7 |
| 128 MiB | 225.73 | 119.55 | 1.8881 | 1980.5 | 2398.5 |

Prepare the tools with the example-trained recipe above. Run the same cold `split_run.py` command once with `MLF_NURSERY_MB` unset and once with `MLF_NURSERY_MB=128` in its environment. Use fresh cache, output and build directories for every trial. Keep GHC 9.14.1 `-O2 -j1` unchanged. The two speed ratios are specific to this native producer and machine. RSS values are the largest observed across each pair of runs.

#### Frozen 103 native nursery comparison

The [individual runs and action timings](evidence/split-trained-native-nursery-historical-103.json) cover the 103-module source at [13751c08](https://github.com/mlf-lang/mlf/commit/13751c08c807a64a5790381f4c14bb085f1da888). Each cold build inferred 6,585 groups with empty target caches. Both warm checks reused all groups. The GHC control and the two native settings ran on the same CPU in G, A, B, B, A, G order.

| Native producer setting | Cold s | GHC s | MLF/GHC | Peak process MiB | Peak tree MiB |
| --- | ---: | ---: | ---: | ---: | ---: |
| A, default (64 MiB) | 172.72 | 83.91 | 2.0584 | 1705.6 | 2110.9 |
| B, 128 MiB | 169.36 | 83.91 | 2.0184 | 1718.3 | 2173.6 |

Default minus 128 MiB was +3.28 s in the first pair and +3.44 s in the reversed pair. Times in the table are geometric means. Memory values are the largest observations in the corresponding pair. The runtime default is unchanged.

#### Historical 108 native nursery comparison

The [individual runs and action timings](evidence/split-trained-native-nursery-historical-108.json) cover the 108-module source at [67261eb1](https://github.com/mlf-lang/mlf/commit/67261eb15c88d3f88dc1d0906e71467cb5f3a9b3). Each cold build inferred 7,007 groups with empty target caches. Both warm checks reused all groups. The GHC control and the two native settings ran on the same CPU in G, A, B, B, A, G order.

| Native producer setting | Cold s | GHC s | MLF/GHC | Peak process MiB | Peak tree MiB |
| --- | ---: | ---: | ---: | ---: | ---: |
| A, default (64 MiB) | 182.55 | 92.13 | 1.9815 | 1815.8 | 2254.5 |
| B, 128 MiB | 181.01 | 92.13 | 1.9647 | 1694.0 | 2133.5 |

Default minus 128 MiB was +2.98 s in the first pair and +0.11 s in the reversed pair. Times in the table are geometric means. Memory values are the largest observations in the corresponding pair. The runtime default is unchanged.

### Reuse resolved identities during graph traversal

A graph traversal that has just resolved an identity uses that representative when reading the same immutable graph. The external lookup still reports the original requested identity. A missing kind lookup keeps the previously resolved identity in its diagnostic. Ordered traversal and binder containment keep their original caches, visited sets and short-circuit order.

The [matched production runs](evidence/split-resolved-graph-traversals.json) use the same frozen 108-module source closure, the ordinary split DAG and its native link. Each producer has two cold runs per arm and two GHC controls, all on one CPU. The per-run receipt includes cache decisions, elapsed and CPU time, sampled process and tree memory, and per-task wall time.

| Producer | GHC s | Parent s | Change s | MLF/GHC | Peak process MiB, parent / change | Peak tree MiB, parent / change |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| hosted | 112.16 | 130.79 | 130.82 | 1.1664 | 977.0 / 960.0 | 1214.1 / 1197.3 |
| native | 112.63 | 229.00 | 230.71 | 2.0483 | 2120.8 / 2026.3 | 2643.6 / 2523.7 |

The cold runs inferred all 8,081 groups. Each edited build reused 8,080 and re-inferred one. Warm and restored builds reused all 8,081 groups. Ten generated programs per producer retained identical LLVM and linked executable bytes across the change.

The differential fixture covered 384 cases. The native checked action reproduced 3,465 query payloads. The paired changes below use complete cold runs.

The hosted paired wall-time changes were +0.42 s and -0.36 s. The maximum sampled process changed by -17.0 MiB and the maximum tree by -16.8 MiB.

The native paired wall-time changes were +0.81 s and +2.62 s. The maximum sampled process changed by -94.5 MiB and the maximum tree by -120.0 MiB.

### Compiler-owned declaration use counts

Only declaration rewrites from the compiler-owned analysis use the bounded use classification. Caller-supplied substitution states and cached RHS annotations keep their original signed values and occurrence counts. The compatibility tests exercise 112 supplied spines and 128 external cache cases.

The [matched production runs](evidence/split-owned-declaration-counts.json) use the same frozen 108-module source closure, the ordinary split DAG and its native link. Each producer has two cold runs per arm and two GHC controls, all on one CPU. The per-run receipt includes cache decisions, elapsed and CPU time, sampled process and tree memory, and per-task wall time.

| Producer | GHC s | Parent s | Change s | MLF/GHC | Peak process MiB, parent / change | Peak tree MiB, parent / change |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| hosted | 115.91 | 135.71 | 134.06 | 1.1566 | 976.8 / 977.0 | 1213.8 / 1214.1 |
| native | 115.40 | 234.56 | 231.98 | 2.0102 | 2040.5 / 2144.0 | 2543.3 / 2661.3 |

The cold runs inferred all 8,081 groups. Each edited build reused 8,080 and re-inferred one. Warm and restored builds reused all 8,081 groups. Ten generated programs per producer retained identical LLVM and linked executable bytes across the change.

The native producer was faster in both pairs, with a peak-memory regression. Its largest process rose from 2040.5 to 2144.0 MiB and the largest sampled tree rose by 118.1 MiB. The two hosted pairs moved in opposite directions. These two-run measurements establish neither a hosted speed guarantee nor the final speed or memory goal.

### A structural decline for speculative local evidence

An authenticated compact group can discover a non-ground type while trying
the unsigned local-evidence pass. Carry that outcome as a constructor so the
crate runner can proceed to its canonical fallback. The ordinary compiler
continues to reconstruct detailed errors. Other failures still take their
original route. The retained 25-module action reached this outcome seven
times. Each instance avoided three speculative rechecks. This is a measured
increment toward [#42](https://github.com/mlf-lang/mlf/issues/42).

The [combined compiler comparison](evidence/split-combined-local-evidence.json)
covers the frozen 108-module compiler, single-edit restoration, 17 language
checks per producer and ten generated programs per producer. Each time is
the geometric mean of two independent cold runs. The memory columns give
the largest sampled value in each arm. The hosted single-process peak rose.

| Producer | GHC s | Parent s | Changed s | MLF/GHC | Peak process MiB, parent / changed | Peak tree MiB, parent / changed |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| hosted | 113.11 | 137.29 | 135.17 | 1.1951 | 888.91 / 977.05 | 1240.88 / 1229.42 |
| native | 112.96 | 236.93 | 232.62 | 2.0594 | 2105.22 / 2093.27 | 2625.02 / 2600.93 |

The [independent comparison](evidence/split-local-evidence-decline.json)
isolates the same change on its earlier parent. The registered
`inferred_dictionary_prefix` fixture used that parent, 18 compilations
and 54 executable checks. The hosted candidate took 0.405 and 0.218
seconds at sizes 4 and 12. The corresponding GHC times were 0.900 and
0.360 seconds. These small fixtures do not establish a whole-build win.
A separate
[hosted heap experiment](evidence/split-hosted-heap-tradeoff.json) tested
a smaller GHC heap growth factor on the integrated producer. It reduced
the single-process peak while increasing total wall time and the sampled
process-tree peak. The production build keeps its original heap settings.

### Cold results for the combined pull-request changes

The [combined-source receipt](evidence/split-public-combined-current.json)
matches the measured compiler to the pull request by tracked file modes
and blob IDs. All differences are documentation, profiling tools or
receipts. It also records identical LLVM, native executables and expected
program output for ten generated workloads per producer after package
discovery changed.

On the frozen 108-module target, the hosted producer averaged 137.29
seconds and GHC averaged 113.11 seconds (ratio 1.2138). These are
geometric means of two cold runs each. The hosted producer peaked at
888.91 MiB in one process and 1,240.88 MiB for the sampled process tree.
The separate GHC controls peaked at 1,047.50 and 1,271.04 MiB. The
receipt includes the bracketing order, per-job observations and the
single-edit and cache restoration checks.

The native producer averaged 236.93 seconds and its separate GHC controls averaged 112.96 seconds (ratio 2.0975). Its highest individual and process-tree peaks were 2105.22 and 2625.02 MiB.

### CPU samples in complete GHC-hosted split builds

The Linux sampler observes the original compiler and package manager processes while the ordinary scheduler builds the projected target. It checks the target, producer hashes, cache decisions, package admissions and link against an unprofiled reference. Each sample belongs to the instruction at its recorded address. The tables retain unresolved symbols. They do not estimate time spent in callers.

| Hosted program and capture | Samples in executable | Unresolved | GHC evacuate | IntMap lookupTree worker |
| --- | ---: | ---: | ---: | ---: |
| emlf, 1 | 13,885 | 3,521 | 2,693 | 756 |
| mlfpkg, 1 | 1,713 | 593 | 303 | 54 |
| emlf, 2 | 14,136 | 3,643 | 2,674 | 744 |
| mlfpkg, 2 | 1,698 | 577 | 333 | 38 |

Each capture rebuilt all 8,081 groups from an empty cache, admitted nine native dependencies and produced the reference executable. The largest compiler action by sampled events in both captures was the mlf-crates library emission.

Use an unprofiled cold split receipt from the same projection, toolchain and CPU as the reference. Run from the producer checkout and choose a new output directory. Linux perf needs access to user-space CPU events. The output folder retains the raw capture, observed PIDs, package report and summarized profile.

    python3 -B "$perf/profile_hosted_split.py" record --reference "$REFERENCE/split-receipt.json" --perf "$PERF_BIN" --compiler "$TOOLBIN/emlf" --manager "$TOOLBIN/mlfpkg" --runner "$RUNNER" --clang "$CLANG" --runtime "$RUNTIME" --manifest "$PROJECTION/mlf-package.json" --cpu "$CPU" --scratch "$SCRATCH" --output "$PROFILE"

A child can keep its PID when it replaces the package manager with a compiler or Clang. The sampler starts charging a recorded command at its own executable mapping and ends at the next exec or PID reuse. Replaying these captures removed 231 samples from the first hosted manager count and 1,237 Clang samples from the second native manager count. Both pairs retain the same direct executable and function counts. The native evidence also includes an independent cold recording with the corrected observer.

The summarize subcommand can replay existing captures. Run `python3 -B -m unittest test_profile_hosted_split` in this directory for the parser, identity, routing and cache controls. [Both profiles, per-action counts and original receipt digests](evidence/split-hosted-cpu-samples.json).

### CPU samples in complete native self-builds

Pass `--producer native` to the record and summarize commands above when both tools come from the native bootstrap. Use a cold reference produced with that same compiler and package manager. The default producer remains GHC-hosted.

| Native program and capture | Samples in executable | Unresolved | Old-generation trace hook | Evacuate value pointer |
| --- | ---: | ---: | ---: | ---: |
| emlf, 1 | 28,091 | 14,633 | 2,402 | 1,353 |
| mlfpkg, 1 | 4,727 | 2,428 | 186 | 129 |
| emlf, 2 | 28,005 | 14,690 | 2,354 | 1,314 |
| mlfpkg, 2 | 4,709 | 2,406 | 178 | 111 |

LLVM emission for mlf-crates accounted for 11,862 and 11,792 compiler-process samples across the two captures. That count includes samples in mapped libraries. Both builds linked the same executable as the unprofiled reference. Use unprofiled runs for wall-time comparisons.

[Capture hashes, per-action sample counts and leading symbols](evidence/split-ordinary-native-cpu-samples.json).

### CPU samples during a production native library build

The [native library profile](evidence/split-passive-native-library.json)
records 26,919 user-mode CPU samples from the compiler process that built
the 25-module `mlf-crates` library. Linux `perf` observed the split
scheduler and its children from outside. Both native tools rebuilt to
identical bytes, and all nine library LLVM digests matched the hosted
setup. The scheduler used 17 native and two checked-IR link dependencies.

The old-generation object tracer accounts for 4,348 direct samples.
Of the 4,668 samples assigned to qualified generated source names,
762 landed in `Bootstrap.IntMap.lookupTree`. The receipt records the
unattributed portion and the procedure for matching symbols. These
samples locate work within one process. They do not provide a cold-build
time comparison.

### Clang phases on retained LLVM modules

The [Clang phase receipt](evidence/split-clang-phases.json) covers the ten
LLVM objects linked into the native compiler. Both diagnostic replays
reproduced every original object byte for byte. Each trace lists nested
Clang pass totals, which cannot be added together. LLVM GlobalDCE removed
zero of the 70,812 function definitions in these modules.

To replay a completed Linux split build, keep its cache and build report.
The tool accepts a relocated cache. Repeat `--job` to select individual
jobs when the report includes more than one executable.

```sh
taskset -c "$CPU" python3 -B tools/performance/full-compiler/clang_split_phases.py \
  --report "$BUILD/build-report.json" --cache "$CACHE" --clang "$CLANG" \
  --opt "$LLVM_OPT" --output "$OUTPUT/clang-phases.json"
```

### Allocation requests in the native compiler

The [allocation counts](evidence/split-native-allocation-profile.json) cover
one cold checked action on the 25-module `mlf-crates` library. In two separate
replays, the control and instrumented compilers produced identical interfaces,
objects and all 3,465 query files within each pair. All 654 constructor counts
repeated. The compiler requested 40.12 GB of aligned constructor storage over
the run. List cells accounted for 8.25 GB, IntMap branches for 6.49 GB and
ordered map nodes for 3.82 GB. These totals measure cumulative allocation.
Use an uninstrumented cold build to measure time and peak RSS.

To reproduce the probe, first retain the generated LLVM, objects and commands
from a native split build of both tools. Check that relinking the original
objects reproduces the producer executable. For each generated LLVM input run

```sh
python3 -B tools/performance/full-compiler/native_allocation_profile.py original.ll measured.ll
```

Compile each copy with its original Clang arguments. Compile
`native_allocation_counters.c` with `clang -O2 -std=c11 -c` and include its
object in the recorded link with the instrumented objects and original runtime.
Run an identical single-worker action with each producer. Set
`MLF67_ALLOC_SHAPES` to a fresh output file for the instrumented process.
The seven helper counters can include nested calls. Run
`python3 -B test_native_allocation_profile.py` in this directory to check the
LLVM rewriter, counter output, and fresh-file guard.

## Historical endpoints

Follow-up: the [2026-11-02 UTF-8 host fix](../llvm-memory/README.md) resolves the
LLVM-command memory failure and establishes a complete native MLF/GHC endpoint
comparison. The observations below remain the original, separate cohort.

Baseline is PR #25 at `5172c4ade3b3141da2e64593c383892575b36699`.
This replaces the earlier 14-module/711-group **screen** with the complete
recursive shared-source import closure of `MLF.Entry.Emlf`: 81 modules and
3,549,918 source bytes. Foundational, internal and generated target modules
are freshly compiled too. Other entrypoints, tests and unreachable modules
are excluded. The only external source import is `MLF.Primitive`.

## Complete workload and endpoint qualification

These are separate **single pilot observations**, not a repeated comparison
between equivalent compilation endpoints:

| Compiler | Endpoint | Fresh target | Wall seconds |
| --- | --- | --- | ---: |
| GHC 9.14.1 | Typechecked interfaces, `-fno-code -fwrite-interface` | 81 shared modules + original five-line Main | 4.601 |
| GHC 9.14.1 `-O2 -j1` | Runnable compiler, including link | Same 81 + Main | 53.418 |
| Ordinary GHC-built MLF | Checked MLF/xMLF crate | 3,710 groups / 0 reused | 281.199 |
| Same MLF | Checked crate to LLVM | Same complete checked input | Failed at existing 5 GiB RSS ceiling |

The checked qualification's ordered query members cover all 80 value-bearing
modules; the remaining `Bootstrap.Types` is datatype-only. No unknown or
outside-module member was counted. Fixed primitive/host adapters, installed
GHC packages and builtin/runtime dependencies may be reused. Target query and
object caches may not replace fresh compilation.

The checked stage recorded 273.014s user and 7.137s system CPU, with 281.131s
stage wall (281.199s exact outer child wall). This is coarse CPU evidence, not
an exclusive phase breakdown or an exact estimate of I/O waiting. Checked
artifacts were 5,844,550 bytes `.mlfci` and 168,003,628 bytes `.mlfco`; its fresh
query cache occupied 1,673,402,522 bytes.

A logging-only audit on the second LLVM attempt observed process-group RSS
5,369,446,400 bytes against the unchanged 5,368,709,120-byte limit. The initial
SIGKILL succeeded. Existing Darwin cleanup then mistook transient `?E`/zero-RSS
state for a live descendant, and a later EPERM obscured the original RSS error.
The audit retains both events; no matching descendant remained and no LLVM IR
was produced. The first attempt also overlapped a qualifier-only edit and is
not valid timing evidence. Resource bounds were not raised. **Complete native
MLF compilation, self-bootstrap and a same-endpoint MLF/GHC ratio have not
been established.** Ordinary serial Clang `-O2` remains the native policy.

## Projection and restoration cost map

An independent diagnostic producer recompiled the affected closure and counted
work at ST continuations with CSE/full-laziness disabled. Its full 3,710/0 task
and direct raw-byte comparison against the accepted reference passed. It saw:

- 530,445 projection/restoration operations;
- 18,703,451 selected nodes and 17,261,857 remaining local nodes;
- 6,249,440 node-map updates: 4,011,499 replacements and 2,237,941 deletions.

The sum of global map sizes across those operations is 37,853,823,056. This is
**not** a count of globally visited nodes, a CPU share or evidence of quadratic
scanning. These source-level quantities locate repeated materialization work;
they do not establish which phase dominates ordinary execution.

The first candidate used bulk Patricia difference/union for at least eight
updates. Its fixed full-task ABBA window passed all fresh/raw checks but slowed
from geometric 279.208s to 280.416s: **-0.4325%** point improvement. It was
rejected without extra samples or conditional guard runs. Its complete source,
controls, failed build preflight and closed data are retained separately.

The retained candidate is much smaller: use the selected map's cached
cardinality instead of traversing `originals`, and fold the solved map directly
into its ascending filtered list instead of allocating `toList` followed by
`filter`. Ordinary O2 Core inspection confirms `length originals` became
`sizeTree` and the intermediate filtered list is absent. No removal of checks,
node comparisons, restoration, delta computation, per-key graph updates,
index writes or scope checks is involved. No cache crosses operations.

## Closed structural-change screen

The second candidate and its protocol were frozen before four **new** full-task
executions, ABBA. Each run inferred 3,710 fresh / 0 reused groups, checked ordered
group identities and directly compared `.mlfci` and `.mlfco` raw bytes with the
independent accepted-baseline output. Primary statistic: mean of two adjacent
paired log B/A ratios. Acceptance requires strictly positive **unrounded** point
gain, according to the user's structural-change rule. No sample was excluded,
replaced, pooled with the rejected candidate, or added.

| Input | A/B executions | Geometric A/B seconds | Point improvement |
| --- | ---: | ---: | ---: |
| Complete frozen compiler | 2 / 2 | 279.025345 / 278.983135 | 0.015128% |
| flat_functions-512 | 2 / 2 | 3.726857 / 3.765070 | -1.025343% |
| higher_order_chain-128 | 2 / 2 | 0.911603 / 0.932648 | -2.308531% |

The two compiler pairs point in opposite directions: about 0.126% slower and
0.156% faster. The net saving is only about **0.042 seconds**. This passes the
predeclared positive-point rule but does **not** establish stable acceleration,
significance or a meaningful reduction of the MLF/GHC gap. Both guards are
slower; their roughly 0.038s and 0.021s delays stay below the fixed rejection
rule, which requires both >5% and >0.1s. Both shape cells retain all three
closed-form native execution checks. No independent confirmation was run.

## Semantic domain and qualification

The helper is private. Its callers provide finite canonical maps with strict
integer keys and finite cached counts; Node payloads retain their original
partial-value demand. The complete O0/O2 controls preserve all 63 earlier
physical graph/index/scope traces, exact errors and failure Store epochs, eight
earlier demand observations and 29,160 survivor-delta models. New controls add
720 independent `Data.Map.Lazy` view/cardinality cases over signed/wide IDs,
dense/gapped layouts and cutoff boundaries, plus nine payload-demand/first-error
observations. Dependencies are authenticated ordinary O2; the local owners are
compiled separately at O0 and O2.

The current controls share the [C3 session model](../c3-delayed-index/SessionModel.hs)
and the survivor suite's independent map model. The original comparison is
available with its [historical session owner](https://github.com/mlf-lang/mlf/blob/0704d216b8cf6d887d3737efa30a2eae3c152f0a/tools/performance/full-compiler/oracles/LegacySession.hs).

An additional, deliberately malformed map with a bottom key **and** bottom count
exposed different O2 exception order (old count first, new key first; O0 agreed).
That input cannot arise at this private callsite: map constructors have forced
the keys and cached cardinality. The failed diagnostic is preserved and no
universal forged-state/partial-argument equivalence is claimed. The final gate
uses canonical finite keys/counts with competing partial Node payloads and
retains all earlier public-path demand controls. This scope was documented
before any ordinary timing of the candidate.

All 16 integration checks passed: the original C3 and survivor gates against
their earlier complete owners, P1–P3, graph/transaction, map balance, validation,
builtin, parsed-file controls, native library (ordinary Clang O0/O2), native
containers, fingerprint, direct compiler/entry tests, frozen optimizer, native
IO, actual `mlfpkg --locked plan`, and static snapshot. The candidate also checked
its **current** complete 81-module source with 3,711 fresh / 0 reused groups;
this is a separate correctness qualification, not an extra performance sample.

Source admission changes only `Bootstrap.CrateSession`; all 127 other shared
identities and all historic manifests/oracles remain intact. A pinned exact
inverse recovers the accepted full owner for historical source proofs only;
runtime candidates remain complete. Builtin regeneration is unnecessary because
its entire preparation closure is unchanged. The source lock was refreshed.
CI retains the O2 controls, source copies and logs plus the five arithmetic
fixtures for the descriptive decision.

The optional framework harness controls exposed an existing macOS temporary-path
alias mismatch, reproduced on the frozen baseline (59 subtest failures/one error).
A canonical `TMPDIR` passed all 31 unchanged methods for both baseline and current
sources. No test body, compiler or resource guard was changed for this issue.

## Reproduction and evidence

### Paired native compiler builds

Run one cohort in a fresh work directory on a machine with GHC 9.14.1, Clang,
GMP, BDWGC and `pkg-config`. Set `SOURCE` to the checkout to measure and `WORK`
to an absolute path outside its tracked files. From the checkout containing
this benchmark, prepare the ordinary GHC-hosted O2 producer and fixed inputs:

```sh
mkdir -p "$WORK" "$SOURCE/.mlf-build" .mlf-build
(cd "$SOURCE" && python3 -B tools/shared/build.py --bootstrap-only \
  --optimization 2 --build-dir "$WORK/producer")
python3 -B tools/performance/full-compiler/prepare_workload.py \
  --source "$SOURCE" --label "$(git -C "$SOURCE" rev-parse HEAD)" \
  --output "$WORK/workload.json"
python3 -B tools/performance/compiler-shapes/prepare.py \
  --source "$SOURCE" --producer "$WORK/producer" --endpoint crate-bootstrap-v1 \
  --build-builtin --expose-host-io --output "$WORK/setup"
python3 -B tools/dev.py bench compiler \
  --producer "$WORK/producer" --producer-source "$SOURCE" \
  --workload "$WORK/workload.json" --setup "$WORK/setup/setup.json" \
  --output "$WORK/native-comparison"
```

The framework case is `full-compiler/native-comparison` in
`full-compiler-native-comparison`. `tools/testing/run.py` accepts `--list`,
`--exact`, and `--report` for that case. Pass the benchmark arguments after `--`.

Both lanes build the complete `MLF.Entry.Emlf` import closure to a runnable
compiler. GHC builds the host wrapper and all shared target modules at `-O2 -j1`.
The ordinary GHC-hosted MLF checks the same shared sources, emits LLVM and links
with serial Clang `-O2`. Fixed dependencies and the producer are prepared outside
the timing window. The four measurements use MLF/GHC/GHC/MLF order and fresh
target directories. The receipt records individual wall times and the geometric
mean ratio of the two pairs. It also records agreement of the two fresh checked
MLF results and an authored behavior check of both executable pairs.

The default time limit is 600 seconds per endpoint. `--wall-seconds` sets the
same recorded limit for all four legs when a larger closure requires more time.

For the multi-crate comparison in issue #67, prepare the producer and frozen
workload above, then run the following commands on Linux:

```sh
python3 -B tools/performance/compiler-shapes/prepare.py \
  --source "$SOURCE" --producer "$WORK/producer" --endpoint crate-plan-v1 \
  --build-builtin --expose-host-io --output "$WORK/plan-setup"
python3 -B tools/dev.py bench compiler --fused-plan \
  --producer "$WORK/producer" --producer-source "$SOURCE" \
  --workload "$WORK/workload.json" --setup "$WORK/plan-setup/setup.json" \
  --output "$WORK/fused-comparison" --wall-seconds 1800
```

The worker binds itself and its children to the lowest CPU in its allowed
affinity mask. To select a particular CPU, start the comparison with
`taskset -c CPU`. The package manifests from the **frozen workload checkout**
assign each target source to one crate and supply direct dependency edges.
One `emlf --compile-crate-plan` invocation compiles the library crates, checks
the executable crate and emits LLVM. Clang compiles the IR at `-O2` and links
the resulting object. After timing, the qualifier reads each published
interface through `--show-crate`, checks the module inventory and rejects
any reused query group. Repeated MLF legs must agree on emitted LLVM and
group inventories; the split metadata includes each run's absolute dependency
paths. Per-stage times and individual-process peak RSS are in `stages.json`.
The outer receipt also records sampled process-tree peak RSS. The existing
generated-compiler behavior oracles run on both pairs.

When a frozen compiler emits an older runtime ABI, pass
`--oracle-setup /path/to/frozen-target/setup.json` from that checkout's
preparation. The timed builds still use the producer's `--setup`. After
timing, both generated compilers build the authored test program against
the frozen target's runtime using the same Clang. The comparison pins both
setup files and runtime objects in its plan.

On the original 103-module frozen compiler, the v6 producer built the
compiler successfully, but that compiler emitted a v5 ABI dependency.
Both generated compilers passed all twelve oracle commands against the v5
runtime in each pair. Two complete timing blocks on the same logical CPU
gave geometric MLF/GHC ratios of 1.0115 and 1.0609.
[Per-leg times, peak RSS, input hashes and oracle receipts](evidence/fused-plan-frozen-runtime.json)

Preparation and qualification use a serial lock in the harness checkout's
`.mlf-build` directory. Create that directory in both checkouts when using
separate source and harness trees. The GHC receipt summarizes selected
`-v` phase timers under `ghc_reported_phase_ms`; the raw GHC log includes
all phase messages. Some timers nest and the system-tool timers can exclude
child CPU time. Use the measured endpoint wall time for the comparison.

To run one complete diagnostic leg, pass `--fused-plan` with
`--lane mlf-native` or `--lane ghc-native` to `qualify.py`. An MLF run with
`MLF_QUERY_PROFILE=1` additionally writes one `unit.query-profile` per crate.
Keep that diagnostic run separate from the ordinary paired measurements.

When available, use `--reference-prefix` for an additional raw-byte and group
comparison against an independently built pre-change producer. Qualify
`mlf-checked` on the exact same `workload.json` and fixed setup using the
pre-change `--producer` and `--producer-source`, then pass the resulting `unit`
prefix. To compare producers, use the same frozen workload for both cohorts,
with separate output directories on the same host and toolchain. Identical
builtin inputs can be shared by preparing the second fixed setup with
`--builtin-prefix` pointing to the first setup's builtin pair.

### Individual endpoints and semantic controls

With an authenticated ordinary producer and its source checkout, freeze a fresh
workload (this reads imports and hashes sources; it does not compile):

```sh
python3 -B tools/performance/full-compiler/prepare_workload.py \
  --source "$SOURCE" --label "$SOURCE_ID" --output "$WORK/workload.json"
```

Use fixed dependencies prepared by `compiler-shapes/prepare.py`. For GHC's
original Main wrapper, `--expose-host-io` exposes `MLF.Host.IO` in the private
primitive package. The global package database is untouched.

```sh
python3 -B tools/performance/full-compiler/qualify.py \
  --workload "$WORK/workload.json" --setup "$SETUP/setup.json" \
  --producer "$PRODUCER" --producer-source "$SOURCE" \
  --lane mlf-checked --output "$WORK/checked"
```

Other explicitly qualified lanes are `ghc-check`, `ghc-objects`, `ghc-native`,
`mlf-llvm` (requires `--checked-prefix`) and `mlf-native`. Each output directory
must be fresh. The qualifier independently checks import closure and inventory,
source and producer identity, fresh work, exact GHC source compile provenance,
and authored native CLI behavior. Optional `--reference-prefix` performs direct
checked-byte/group comparison. All timing uses the retained exact-child resource
runner; no native result is inferred from a checked result.

For the narrow semantic gate:

```sh
python3 -B tools/performance/full-compiler/run_controls.py \
  --producer "$PRODUCER" --producer-source "$SOURCE" \
  --optimization 2 --output "$WORK/controls-o2"
python3 -B tools/performance/full-compiler/test_contract.py
python3 -B tools/performance/full-compiler/test_fused_plan.py
```

Use a distinct fresh output for optimization 0. Full Git history is required.
The unchanged `process-spawn/compare.py` executes frozen configs and preserves
all raw bytes and freshness/resource receipts; `full-compiler/analyze.py` adds
the fixed four-run descriptive rule, without editing historical analyzers.

[Machine-readable results](results-20261101.json) bind all closed plans and
receipts. Original full task data are under `.mlf-build/full-compiler-20261101/`;
accepted-candidate data are under its `projection-spine-02/` child. The first
candidate's immutable source/tool snapshot is in `rejected-bulk-patch-01/`.
Its build initially aborted correctly when the mutable-size guard scanned the
historical evidence root. A fresh, bounded candidate-only build scope solved
that preparation error with unchanged limits; no timing sample was replaced.

## Reading a production split measurement

Pass one completed output directory from the split measurement to the phase summary.

    python3 -B tools/performance/full-compiler/summarize_split_phases.py "$WORK/cold"

The summary verifies the stored sampler result and the final package report against the split receipt. It assigns elapsed time to the processes visible in each Linux sample, placing the boundary between samples halfway between their timestamps. Clang or a linker takes precedence over the compiler, and the compiler takes precedence over the package manager. Unrecognised process combinations have their own total. Short subprocesses can fall between samples.

The scheduler also records each job's elapsed time. Those jobs overlap the process categories above. Adding the two sets of figures would count the same time twice. The single-job in-process scheduler writes placeholders for task CPU and memory, shown as null in the summary. The external sampler still measures CPU and peak RSS for the whole build.
