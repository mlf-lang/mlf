# CI: pull requests, main and releases

Test classification is recorded separately in
[`tests/test-catalog.toml`](../tests/test-catalog.toml). Its seven primary groups
are `language`, `code-generation`, `runtime-library`, `packages-build`,
`distribution`, `bootstrap` and `test-infrastructure`. Test level, inputs,
oracles and purposes are separate discovery/selection axes. The catalog selects
complete cases or families within Core, Harness, Backends and Port, batching
them by execution unit. The existing smoke commands and six full qualification
campaigns retain their selection boundaries and full evidence requirements.
Focused catalog selections produce partial reports and cannot stand in for a
complete qualification campaign. The extended framework receipt includes a
fourth, separately reviewed catalog-contract checkpoint, including selection
and evidence-mutation checks. The
[selection guide](../tests/README.md) and
[pre-merge family validation record](https://github.com/mlf-lang/mlf/blob/0704d216b8cf6d887d3737efa30a2eae3c152f0a/docs/test-family-selection-validation.json)
describe the protocol and its verified historical scope. Fresh checks after
integrating the split libraries and parallel-build changes are recorded in the
[PR integration validation record](https://github.com/mlf-lang/mlf/blob/0704d216b8cf6d887d3737efa30a2eae3c152f0a/docs/test-family-pr-integration-validation.json).
`smoke`, `full`, `stress` and `release` remain
execution-profile concepts; this workflow owns its actual CI selections.

The `CI` workflow runs on pull requests, merge groups and pushes to `main`.
Its stable aggregate check is **PR gate**. By default, PRs run fast metadata
and policy checks, the GHC `-O2` build with CLI, package and language smoke
tests, and native runtime and build-tool checks on Linux and Windows.
The full suite covers the following areas as well as the hosted backend
and optimizer shards described [below](#required-compiler-source-coverage).

- **Release metadata**: version/manifest consistency, shell syntax, benchmark
  provenance, smoke-receipt failure regressions and checksum-pinned actionlint
  1.7.12 workflow validation.
- **Compiler source smoke**: five cases against the checkout compiler frontend
  and target checkers, compiled from the shared sources by the authenticated GHC 9.14.1 producer on Linux x64.
- **Native Windows runtime**: compact-GC runtime, filesystem and reproducible
  object/executable checks, plus the 22 native build-runner cases and dynamic
  process-scope lifecycle suite on Windows.
- **Native build runner**: all 22 scheduler and process-lifecycle cases on Linux,
  plus the dynamic process-scope suite.
- **Native async completions**: traced completion storage, the real IO-driver
  primitive ABI, forced collection and timers on Linux. The Windows runtime job
  also executes these probes with its pinned native dependencies.
- **Async interpreter and native parity** uses GHC-built checkout tools for
  typed completion, process and Task language suites on the interpreter and
  LLVM runtime, plus a fresh checked-package consumer, exact cache replay and
  interface-opacity rejections.

## Reading the PR gate

The aggregate runs even when a prerequisite fails. It checks the exact set
of 15 direct `needs` entries in the [CI workflow](../.github/workflows/ci.yml).
Each matrix contributes one entry regardless of how many jobs it expands to.

| Event or PR labels | Required results |
| --- | --- |
| PR with `ci:skip`, including any other CI labels | All 15 report `skipped`. A green gate confirms only the skip. |
| PR without CI labels | `metadata`, `ghc-o2`, `native-runtime` and `windows-runtime` report `success`. The other eleven report `skipped`. |
| PR with only `ci:async-parity` among the CI labels | The four fast checks and `async-language` report `success`. The other ten report `skipped`. |
| PR with `ci:full` and no `ci:skip`, merge group, or push to `main` | All 15 report `success` and the full set of outputs below must match. |

The full gate requires an exact match for each of these output maps.

- `routine-checks`, `parity-checks`, `llvm-control`, `ncg-x86_64-m3-m4` and
  `win64-ncg-qualify` each return `{"verified":"passed"}` (`parity-checks`
  covers the hosted parity corpus, native lifecycle contracts, native
  core-solver suite, native base-library suite, the three-backend
  `arrow-type-synonym` check and the `deriving-via` witnesses).
- `native` returns `{"shard_1":"1","shard_2":"2","shard_3":"3"}`.
- `optimizer` returns four `optimizer_<shard>` outputs, each equal to its
  shard name (`stdlib`, `patricia`, `graphs`, `shapes`).

On PRs, `ci:skip` takes priority over both `ci:full` and `ci:async-parity`.
It skips the entire `async-language` job, including its selector. The gate
records the skip in the run summary. Adding or removing any of the three
CI labels cancels an in-progress run in the PR ref's `CI` group.
Removing `ci:skip` starts checks according to the remaining labels.
Other label changes use a group per run and skip the aggregate as **Unrelated
PR label**. On matching PR paths, the [macOS toolchain](../.github/workflows/macos-toolchain.yml)
and [pinned dependency](../.github/workflows/macos-dependencies.yml) workflows
honor `ci:skip` and treat all other label changes as unrelated. The separate
[formatter workflow](../.github/workflows/formatter-compatibility.yml) runs
on pushes to `main`, on a daily schedule and by manual dispatch.

Required PR, merge-queue, and main-push jobs use Linux or Windows.
Non-Windows-only manual runs also run `native-runtime` and `async-language`
on macOS. On a main push, `frozen-build-benchmark` records that the
[dedicated workflow](#frozen-build-trends-and-qualification) measures the
trend. **PR gate** checks this job without waiting for the trend result.

There are no path filters on the required workflow or lightweight native
checks. A manual `windows_runtime_only` run selects release metadata and the
native Windows runtime job. Otherwise `full_validation` or `self_host` requests
complete qualification. The skipped aggregate on every manual dispatch
is named **Manual CI summary**, so it cannot satisfy the required **PR gate**.

### Frozen cold build gate

The hosted gate in [CI](../.github/workflows/ci.yml) compares a live base with
the candidate on one Ubuntu runner. Both compile the pinned MLF closure with
the direct plan and Clang. The [gate configuration](../tools/performance/frozen-build/config.json)
allows up to 2% more GHC RTS allocation, 8% more kernel peak RSS and 20% more
wall time. GHC ratios are observational. The PR and merge-queue gate retains
its existing selection rules, workload and `frozen-build-gate-evidence-<attempt>`
artifact.

### Frozen build trends and qualification

Every push to `main` runs the [dedicated workflow](../.github/workflows/frozen-build-benchmark.yml)
with `--mode trend --full-matrix`. Each point covers the same frozen source
(`12661950`, 108 modules, 10 crates) on one pinned logical CPU. All five times
include the final link. A, B and C keep their historical report fields.

| Leg | Compiler | Build route | Endpoint |
| --- | --- | --- | --- |
| A | GHC 9.14.1 | `-O2 -j1 -fforce-recomp` reference | GHC |
| B | GHC-hosted MLF | Direct plan | `crate-plan-v1` |
| C | Native MLF | Production split | `production-split-native-v1` |
| D | GHC-hosted MLF | Production split | `production-split-hosted-v1` |
| E | Native MLF | Direct plan | `crate-plan-native-v1` |

Each revision prepares one hosted compiler and one native seed outside the timer.
B and D use the same RTS-enabled hosted `emlf`. C and E use the same authenticated
native `emlf`. B and E use `emlf build --emit llvm --steps`, then Clang
`-O2` object emission and linking with a prepared runtime object. C and D use
`mlfpkg --jobs 1` with `--schedule split --crate-layout multi --link-mode native`,
including package scheduling, runtime preparation and dependency selection.
Route ratios therefore cover the entire build strategy. All target directories
are fresh. The runner checks query reuse, crate inventories, tool identities,
artifacts and the linked compiler's response to a type query outside the timer.

The split legs use **frozen-split-projection-v3**. The frozen commit, 108
sources, 10 crate boundaries and source-tree digest do not change. After
verifying the frozen tree and projecting the closure into a private directory,
the benchmark writes TOML manifests and sets only the projected root's `executables.emlf.profile` to
`compact-gc`. The original spelling was an alias for the same runtime, not a
different code generation option. The package reader still rejects that alias.
All split legs, including both revisions in compare mode and the optional
native lane, must match the same `split_projection` pins in `config.json`.
A manual `--full-matrix` comparison needs both revisions to support `mlf.toml`
and `frozen-split-projection-v3`. The benchmark checks this before preparing
either seed. The regular PR gate and single-revision trends do not need a
TOML-capable baseline.

For verification, hash the original JSON package manifest in the frozen archive, then `mlf.toml` in the output
of `full-compiler/split_workload.py` for that revision, and in the reported
`cold-*/source/` respectively. The SHA-256 prefixes are `b6e5742a2ba0`,
`aab8c6f3ef46` and `824dba54d86b`. The manifest-set hash covers sorted
`[relative POSIX path, SHA-256]` pairs encoded as compact JSON; the separate
`workload.json` digest covers the ordered source and crate inventory.
To replay the post-timing PR check from an isolated copy of the latter
directory, use the authenticated HEAD manager:

```sh
"$producer/bin/mlfpkg" --manifest "$PWD/mlf.toml" --locked --jobs 1 \
  --crate-layout multi --schedule split --link-mode native plan
```

This checks the 100 library modules plus 8 executable modules without
compiling them. It is not evidence that the full native build passed.
Compare split times only when projection receipts match. Keep earlier points
as historical results: they used different manifest bytes. Use the report
artifact to identify this boundary; a dashboard keyed only by the frozen
source digest cannot distinguish the two projections.

Use manual dispatch on the candidate branch with mode `compare` and
`base_ref=origin/main` (or an exact SHA) to run two interleaved rounds.
If the main branch predates the migration, select a compatible baseline SHA
instead of comparing across the manifest change.
Each round measures GHC and four base/candidate pairs. The second round reverses
the pairs and their order. The original hosted thresholds use the first pair,
and the report includes all samples and medians of matched wall ratios.
A single trend point cannot establish a speedup. The same comparison runs
locally on Linux with the workflow's GHC, Clang, GMP and GC dependencies.

```sh
python3 tools/shared/build.py --bootstrap-only --optimization 2 --build-dir .mlf-build/shared-ghc
python3 -B tools/performance/frozen-build/benchmark.py run \
  --mode compare --base-ref origin/main --full-matrix --repeats 2 \
  --producer .mlf-build/shared-ghc --output .mlf-build/frozen-compare
```

Use a new output directory for each invocation. Omitting `--full-matrix`
preserves the hosted gate and the older optional `--include-native` HEAD leg.
The workflow budgets 240 minutes for a trend and 350 for a comparison. The
CLI allows up to four rounds subject to the disk, memory and time limits.

The 90-day `frozen-build-trend-<run>-<attempt>` artifact contains `summary.md`,
`report.json`, producer receipts, command logs and query evidence. For each
round, `matrix.rounds` records order, endpoints, absolute wall and CPU time,
kernel peak RSS, sampled process-tree RSS, and matched ratios to GHC, by
producer and by route. Direct plans report stage times and split reports
contain `package_evidence.scheduler_tasks`. Sampled RSS can double-count shared
pages. Failed legs retain a status and unmeasured legs remain missing.
Incomplete matrices fail validation.

The native [runtime](../runtime/mlf_runtime_core.c) uses MLF's generational
collector. In older reports, the BDWGC version in `collector_version` identifies
a build dependency, not necessarily the collector used.

With `GC_PRINT_STATS` enabled, the [old generation](../runtime/mlf_oldgen.h)
emits a zero-time allocation record at exit if no major collection ran. The
[benchmark parser](../tools/performance/frozen-build/native.py) counts this
record in `collection_count`. The allocation sum is a lower bound: it omits
any unreported tail after the last collection and is not directly comparable
to GHC RTS allocation.

Successful main runs send a compact result to [mlf-perf](https://github.com/mlf-lang/mlf-perf)
using the existing `PERF_REPO_DISPATCH_TOKEN`. The dashboard links back to the
source run. The full report stays in the artifact. Manual comparisons never
enter trend history.

### Explicit PR async parity

Expensive async interpreter/native parity is off for ordinary PRs by default,
including compiler, runtime and async changes. Add the `ci:async-parity` label to
explicitly request it, or use `ci:full` to run it with the full suite. Opt-in runs the
campaign even for documentation-only changes. Main pushes, merge queues and
non-Windows-only manual runs retain async coverage. Adding `ci:async-parity`
alone keeps the fast checks and leaves `routine-checks` skipped.

By default the workflow skips the entire `async-language` job on PRs.
When the workflow schedules it, the job runs its selector. Malformed or missing
PR metadata, or a decision of `parity_execution: not-executed`, fails the
scheduled job before parity and fails the aggregate. See [the exact policy](ci-async-policy.md).
The older dated change-scope census is historical; its checker reports current
selector identities separately and requires the current policy controls.

## Current seed

The macOS producer builds the temporary native seed from GHC 9.14.1 and the
checkout's locked target graph. Linux and Windows link the checked portable
LLVM on their own platforms. The native timing, qualification and packaging
gates then exercise those candidates (separate from the PR and merge-queue
gate above). See the [bootstrap contract](shared-source/Bootstrap-and-CI.md).

## Enforce before merging

The active ruleset for `main` (`#25633210`) requires **PR gate** from GitHub
Actions with strict up-to-date branch checks enabled alongside the GitHub Merge
Queue (`REBASE`, `HEADGREEN`, 180-minute check response timeout). A green
`ci:skip` **PR gate** on a pull request only satisfies the PR-level check.
The merge queue runs the full **PR gate** on the new `merge_group` SHA
regardless of PR labels. A workflow file cannot itself configure
repository branch protection.

## Required compiler source coverage

On a fast PR, `ghc-o2` runs the CLI, package and language smoke tests itself.
In the full suite, `routine-checks` runs the five-case `source-smoke` harness
using the authenticated GHC `-O2` build. After the shared `ghc-o2` producer
finishes, two preparation jobs run the routine checks (`routine-checks`) and
the combined parity, native lifecycle, core-solver, base-library,
`arrow-type-synonym` and `deriving-via` checks (`parity-checks`)
alongside the shared backend suite build and four `optimizer` shards
(`optimizer-stdlib`, `optimizer-patricia`, `optimizer-graphs`,
`optimizer-shapes`). The routine, parity and optimizer jobs install the GHC SDK
they use and authenticate the transferred O2 producer against it. Each job
keeps its own reports in `source-smoke-evidence-ghc-O2-<suite>`, including
reports available after a failure. After packing, uploading and publishing the
backend suite, `backends-suite` optionally warms the content-addressed driver
cache (`backend-drivers-v2-*`, keyed on the transitive driver package sources,
C runtime/headers, trace source, native environment, host toolchain and O2
producer binaries) before any shard starts. This optional warm step can fail
independently of the backend suite build.

### Diagnose the optimizer-graphs probes

From the checkout root, after preparing the matching GHC SDK and the shared
GHC `-O2` producer, use the same index-vector test entry point as
[`optimizer-graphs`](../.github/workflows/ci.yml):

```sh
python3 -B tools/testing/run.py indexvec -- \
  --compiler .mlf-build/shared-ghc/bin/emlf \
  --build-receipt .mlf-build/shared-ghc/receipt.json \
  --output .mlf-build/indexvec-controls
```

Use a fresh output directory outside the producer tree. The receipt must
match the compiler. The runner authenticates and reuses the producer's
objects and interfaces read-only; the local probe modules still compile
with `-O0`. Omitting `--build-receipt` instead rebuilds host probe dependencies
with `-O0`, so that run does not reproduce the optimization settings of CI.

When a timeout names `DeclQueryControls/probe` with the cache-directory
argument, the linked probe was running. That is distinct from a timeout
in the preceding GHC compile or link command.

### Deriving via

The shared frontend checks the public stock parser, instance builder and
frontend context. The Core typeclass and separate compilation families
exercise quantified superclass dictionaries and 24-level diamonds with
local and imported adapters. They also distinguish a cycle through an imported
supplier from unrelated ordinary imported dictionaries. Two clients use
the same checked interface in each wrapper direction, including a phantom
parameter. A reverse adapter must fail if it closes a
quantified witness cycle. An independent implementation must link.
For an adapter using a quantified head such as `f Int`, the checks
cover both a grounded premise and a cycle through the second of two
visible wrappers for the same representation.
MLFI-4 stores ordinary instances with tag 173. Tag 175 adds a sixth field
for the exact via type. DC v2 uses a unary tag 175 only at the beginning
of an instance context. The type contributes to the dictionary name and
semantic fingerprint. Changing an ordinary provider into an adapter must
invalidate the unchanged client, including when the wrapper is private.
Local cases check concrete premise arguments, nested projections and
the laziness of unused fields. Quantified instance and class method
premises remain outside the supported subset.

The interpreter and LLVM each run four forced failures and two lazy successes
from `tests/fixtures/deriving-via/Witness.emlf`. They also evaluate the lifted
reader in `Reader.emlf` and require the result to be 42. Run the parity step
with an authenticated shared build from the repository root.

```sh
python3 -B tools/testing/run.py deriving-via -- --build-receipt .mlf-build/shared-ghc/receipt.json --output .mlf-build/deriving-via
```

Insert `--exact deriving-via/interpreter` or `--exact deriving-via/llvm`
before the separator to isolate a stage. The parity artifact retains
`.mlf-build/deriving-via/receipt.json` even on failure.

### Backend shards

All three backend shards (`routine`, `backends-2`, `backends-3`) run in the
single `native` matrix and require only `ghc-o2` and `backends-suite` to
succeed, starting immediately without waiting on `routine-checks` or
`parity-checks`. Each preparation job records its `verified=passed` receipt
before uploading evidence; `parity-checks` requires hosted parity, native
lifecycle contracts, the native core-solver suite, the native base-library
suite, `arrow-type-synonym` and `deriving-via` to all succeed before emitting
`verified=passed`. Each backend and optimizer shard publishes its
output only after verifying its selection.

The backend suite producer receives the current run's GHC O2 tools and builds
the native `backends` target once. Before the manager invocation it can import
entries from a prior successful `Prepare shared backend suite` job on a push to
`main`. The restore verifies the producing run, attempt, job, cache key and
archive digest before installing candidate entries. An unavailable or rejected
cache takes the cold build path. The manager checks the current checkout and
records its actual decisions in a fresh build report. Only a push to `main`
can publish a cross-run cache and its authority after the current suite upload.

The current producer uploads the cache entries in its own build report and the
native crate objects referenced by the published target's checked and emitted
plans. A warm build can reuse a checked crate without recording a separate
build decision for its native object. For each such object the producer
checks its contract and content digests against the current plan and its cache
stamp against the authenticated main archive. Each shard waits for the
producer, prepares and verifies its drivers on its own runner, imports the
suite artifact by ID, digest, and producer attempt, and invokes its usual
`compiler-tests select`. The manager checks its local inputs and publishes
a fresh invocation report before executing the selected families. Shards
can rebuild their drivers on a cache miss. If driver preparation fails on a
shard, the job fails and still attempts the suite import and backend tests
for diagnostics. A failed suite import blocks selection. Measure workflow
start to gate completion separately from total runner-seconds. Account for
setup, evidence uploads, cache transfers and each manager's actual hits.

The partitioner assigns the longest remaining family to the least-loaded shard.
The catalog tracks `backends/primitive-runtime`, `backends/primitive-failures`
and `backends/primitive-host-io` separately. It also splits
`backends/numeric-failures` from `backends/numeric-runtime`.
Family weights use elapsed wall time from completed GitHub-hosted GHC O2 run
[47658640088](https://github.com/mlf-lang/mlf/actions/runs/47658640088)
(PR #146). The planner starts all three shards evenly at zero offset
(`CAMPAIGN_SECONDS = (0, 0, 0)`). Measure queue delays separately.

On each runner the [shard driver](../tools/testing/backend_shard.py) checks
the full catalog counts, then runs only its assigned families. By default it
uses up to four concurrent `compiler-tests select` workers, each with its own
`--build-dir` and a shared, file-locked `--cache-dir`. Each worker's selection
preserves catalog order. The driver verifies the paired observations and
checks that the workers cover exactly that shard's cases without overlap
before publishing its output. The three disjoint shards together cover all
53 families, 541 cases and 599 paired rows comparing the interpreter against
the selected native backend (defaulting to `mlf-ncg`, with `llvm` available
via workflow dispatch).

`backends-suite` builds the shared target with `--jobs 2`. The `async-language`
job prepares its GHC-origin async tools with `--optimization 2` (matching
`macos-toolchain.yml`).
See the [backend timing baseline and sampling procedure](ci-backend-timing.md)
before changing the partition. Compare whole-job durations, including cold
builds, warm suite cache reuse and shard start dependencies.

The full suite's `routine-checks` job runs five fixed source-smoke cases.

- Two accepted programs: polymorphic let and self-application, compiled to xMLF
  with literal expected types. Serialized targets must pass both checkers and
  preserve erasure.
- Two rejected source programs, each requiring its exact inference-phase
  diagnostic.
- One malformed xMLF program rejected by both target checkers.

These five cases test current frontend and target-checking sources.
They do not establish that the checkout builds native tools or that its current
LLVM backend and POSIX runtime execute programs correctly. Those checks, fresh
native package tests, the full Figure 12 corpus, framework/process contracts and
complete backend/state matrices remain in the separate jobs and full campaigns
below. The required Windows job still exercises the checkout's Windows runtime.

The Linux `native-runtime` job compiles the C scheduler and fixtures
with strict warnings on Ubuntu 24.04. It checks bounded scheduling,
protocol validation, deadlines, cancellation and descendant cleanup. These
process checks do not require bootstrapping the compiler or package manager. The dynamic
suite compiles the reusable supervisor directly and covers the scope API as well
as the preserved static adapter. Compiler/interpreter parity is tested by the MLF-level async language campaign
rather than the C jobs alone; its setup builds the checkout's GHC-hosted `emlf`
and `mlfpkg` alongside the C-compiled scheduler rather than running a
historical two-stage native bootstrap. When selected, the async language
campaign supplies that evidence using
`tools/shared/prepare_async_ghc.py`, `tests/fixtures/async-completion/check.sh`,
`tools/release/test-async-process.sh` and `tools/release/test-async-task.sh`.
`tools/release/test-async-package.sh` separately builds a native consumer through
the real checked library interfaces, replays its cache and rejects access to
hidden constructors and mixed-type fibers through those same interfaces.
Its GHC producer (`tools/shared/prepare_async_ghc.py`) supplies the matching
GHC-hosted compiler and package manager, while the job separately compiles the
C scheduler (`mlf-build-runner`). On the full path, a 900-second source-smoke
timeout in `routine-checks` fails the gate even if all async checks pass.
The language job uploads immutable snapshot identities,
compiler hashes, build reports and per-suite command/observation receipts.
It requires every suite's fail-closed `complete` field and backend inventory,
plus the package gate's cache-replay and rejection inventory.
Windows native probes do not claim Windows MLF language or bootstrap parity.

Main pushes and non-Windows-only manual runs retain the direct macOS
runner/dynamic-supervisor, native-completion and async-language gates. macOS
also executes the 22 static-runner lifecycle cases through `buildRunnerTests`
in the complete `packages` campaign. All six full campaigns and the native
macOS builds remain separate requirements; no skipped macOS job is used as a
passing pre-merge prerequisite.

<a id="optional-complete-qualification-automatic-invocation-paused"></a>

## Complete native qualification

The separate [Nightly native qualification workflow](../.github/workflows/nightly-qualification.yml)
is scheduled daily at 18:00 UTC and also supports manual dispatch. It runs
on the selected source revision (the default branch for scheduled runs).
Ordinary PR, merge-queue and main-push runs of `CI` do not invoke this
qualification graph.

To qualify a feature branch from [CI](../.github/workflows/ci.yml), dispatch
`CI` with either `full_validation=true` or `self_host=true` and leave
`windows_runtime_only` off. Both the nightly workflow and this manual CI path
call [the complete graph](../.github/workflows/native-qualification.yml) with
`build_packages=false`, so they do not create or publish SDK archives. The
qualification runs independently of the [PR gate](#reading-the-pr-gate).

- Linux x64, Linux ARM64 and macOS ARM64 each execute all six full campaigns: `unit`,
  `packages`, `parity`, `backends` (executed as four disjoint shards `backends-shard-1` through `backends-shard-4` whose exact union over all 53 families / 541 cases / 599 rows is verified against `tests/test-catalog.toml` before packaging), `port` and `self-host`.
- The four checked port-preparation shards remain prerequisites of each port
  campaign. Native candidates, producer reports and original dependency receipts
  keep the existing source/platform/toolchain authentication and release gates.
- macOS also retains the eight direct CLI cases and three package/cache states,
  now using its already-built final candidate instead of another tool build.
- Windows retains its native fixed point, independent 7,086-case parity corpus,
  160 runtime executions, 52 package cases, compact-GC runtime checks and 22
  build-runner lifecycle cases. The six POSIX internal campaigns are not claimed
  as Windows coverage.
- A separate fresh macOS runner executes the complete ten-workload Benchmark
  Game. No other builds or benchmark measurements run on that runner during
  measurement. Other workflow jobs run on different hosted machines.

The benchmark compares C and the exact authenticated candidate compiler. LLVM,
LLD, GMP, pkg-config and PCRE2 10.49 come from the immutable Homebrew
core/bottle closure in `.github/macos-dependencies.env`. Adding benchmark
dependencies does not relax the shared candidate's byte-for-byte native-input
checks.

The native MLF runner executes every independent correctness size and all
unchanged default inputs, seven samples per workload, fresh objects/binaries,
checked runtime warm-ups and alternating C/MLF order. Candidate MLF emits
native objects directly via `mlf-ncg` (`emlf --emit-object`) and links with the
generic prestarted `ld64.lld` transport; C retains its manifest flags. Explicit
arguments enforce **3x C compilation and 2x C runtime**. No workload filtering,
threshold relaxation or `continue-on-error` is allowed. A known regex-redux
performance failure stays a failed gate. Historical nine-workload reports do
not establish that the new complete ten-workload gate passes.

`benchmark-game-macos-arm64` retains results, raw outputs, executables, object
hashes, commands, per-stage wall/CPU time and RSS, candidate and
native-dependency identities, OS/hardware context and helper configurations for
30 days, even on failure. The final report verifier enforces `mlf-ncg` backend
credentials across the atomically published gate metadata (`--gate`), report and
environment, verifies exact per-sample MLF and C compilation, linking, runtime
and host target-triple commands against the manifest and real output tree,
confirms pipeline completion (`remaining_children == 0`), stage timing order,
on-disk objects/binaries/`pipeline.json` digests and zero leftover LLVM IR
(`program.ll`), and rejects missing workloads, changed inputs, missing
samples/telemetry and inconsistent performance verdicts.
The always-running **Complete qualification gate** rejects failed, cancelled,
skipped, missing or pending prerequisite jobs. **PR gate** alone is not evidence
of a successful main qualification.

## Release-only SDK packaging and publication

The explicit release entrypoint calls the same graph with `build_packages=true`.
Only then do macOS/Linux packaging and Windows packaging/relocation execute.
Every existing six-campaign receipt check, candidate-identity check, SDK relocation
check and Windows source/dependency check stays in place. Publication depends on
the whole qualification graph, including the benchmark and package results.
Only the release wrapper grants `contents:write`.

Changing `.github/release-request.toml` no longer publishes from a main push.
Dispatch **Native release** or **Cross-platform release** at the existing immutable
version tag and pass that same tag. The tag must resolve to the workflow's exact
SHA so artifact provenance cannot silently refer to a different source. A manual
`platform-release.yml` run with `validation_only=true` is an explicit release
rehearsal: it builds and relocates all SDKs but never publishes or creates tags.
Main CI supersedes older runs on the same branch. Release rehearsals also cancel older rehearsals on the
same branch, even across different commits; other branches remain independent.
Actual releases are serialized by immutable tag and do not cancel an active
release. The reusable qualification workflow has no separate concurrency group,
so it cannot collide with its caller. Cancellation is not instantaneous: bounded
summary and diagnostic-upload steps may finish while workers clean up.
The explicit recovery publisher also requires an existing version tag pointing
to the qualified source, and checks it again before publication; it never
creates a missing tag.
See [release instructions](releases.md). No branch-protection settings are changed.

## Run locally

On Linux x64 or Apple Silicon macOS with GHC 9.14.1 and native dependencies:

```sh
python3 -B tools/shared/build.py --bootstrap-only --build-dir .mlf-build/shared-ghc
export MLF_GHC_BUILD_DIR="$PWD/.mlf-build/shared-ghc"
python3 -B tools/testing/run.py source-smoke
tools/release/native-ci.sh pr-smoke
```

Each smoke invocation clears its success
receipt before argument, runtime-profile or native environment validation,
including when a smoke helper is invoked directly. Fifteen isolated regression
checks cover these early failures and missing seeds across all three smoke groups.
One further check verifies that the source wrapper needs no native build
dependencies and still blocks forbidden tools:

```sh
tools/release/test-source-smoke-controls.sh
```

Four additional supervision checks exercise successful completion, failed
optional memory probes and timeouts before and after harness progress, including
cancellation between launching a watchdog sleep and recording its PID. Watchers
terminate and reap their owned background jobs even in that launch window. Two
CLI supervision checks exercise cancellation while launching the initial and
grace-period watchdog sleeps, preventing orphan children from keeping the CLI
output pipe open. The release metadata check runs these regressions too.
GHC, Cabal and Python are blocked on the native CI path.

To build fresh checkout tools and run the eight CLI and three package checks,
also install LLVM and pkg-config:

```sh
tools/release/native-ci.sh pr-smoke
```

Each full smoke invocation requires a fresh manager bootstrap directory. Before
repeating it, move the previous `.mlf-build/pr-smoke/` directory aside or use a
clean worktree. The three package checks verify cache reuse within the invocation.

For the previous, broader smoke campaign, use the same seed environment and run:

```sh
tools/release/native-ci.sh extended-pr-smoke
```

It retains the native `compiler-tests` runner, framework and process probes,
focused `int-set-unions` suite, all Figure 12 regressions, four frozen independent
checker controls, 12 backend fixtures and three package/cache states. Its evidence
is separate under `.mlf-build/extended-pr-smoke/`. Its checkout manager builds
the explicit test targets with the shared checked cache; the campaign receives
that manager through `--manager` and records the native helper separately. The
six full root groups and release qualification are unchanged.

### Release and workflow controls

`tools/release/check.sh` runs `release-ci-policy`, `release-native-ci-partition`,
`release-macos-toolchain-workflow`, `release-setup-macos` and
`release-unit-evidence`. For a focused check of the [hosted matrix](#required-compiler-source-coverage),
run the schedule case against the checkout workflow.

```sh
python3 -B tools/testing/run.py release-native-ci-partition --exact release/native-ci-partition/schedule
```

The metadata job also runs `release-unit-evidence` with jq 1.8.2 first on
`PATH`. The O2 `routine-checks` job runs the build-receipt regression against its
own GHC-built helper:

```sh
python3 -B tools/testing/run.py release-build-receipts -- \
  --executable .mlf-build/shared-ghc/bin/build-receipts --output .mlf-build/suite-receipt-regression
```

For the separately provisioned [formatter check](shared-source/Formatter-Compatibility.md),
list the corpus with `python3 -B tools/testing/run.py formatter-compatibility --list`.
Run `python3 -B tools/testing/run.py formatter-compatibility --exact formatter/control/parser-rejection`
to exercise that control alone.
The [developer checks](../CONTRIBUTING.md) expose their own selectors, for example
`python3 -B tools/dev.py check-tools --suite python-developer --list`.

## Timing and evidence

Currently, `routine-checks` runs the authenticated compiled `source-smoke`
runner inside its 360-minute job limit (installing the pinned GHC SDK, with a
900-second command watchdog for `source-smoke`) and uploads
`source-smoke-evidence-ghc-O2-checks-routine`.

The historical **Compiler source smoke** observations below come from earlier
revisions of the standalone interpreted-harness job as its setup evolved (from
an initial ten-minute job installing LLVM, GMP, pkg-config and BDWGC with a
480-second deadline and `GC_FREE_SPACE_DIVISOR=4`, to a ten-minute GMP-only
setup with `GC_FREE_SPACE_DIVISOR=2`, and later a twenty-minute hard limit with
a 900-second deadline). A local run at divisor 2 passed in 115 seconds
(67 user CPU seconds) with a 4.27 GB peak resident set. Divisor 4 used about
100 user CPU seconds and 3.1 GB on the same host. These runs support trading
some memory for less collection work within the hosted runner's 7 GiB capacity.
Hosted timing is recorded in each run's evidence; the job limit is a failure
bound, not a promised duration.

In CI run [39804551882](https://github.com/mlf-lang/mlf/actions/runs/39804551882),
the required source-smoke command passed in **4m47s** (287 seconds), and its
complete job took about **5m38s**, including setup and evidence upload. Release
metadata, Native Windows runtime and the aggregate PR gate also passed. The
[Compiler source smoke job](https://github.com/mlf-lang/mlf/actions/runs/39804551882/job/119914162017)
records that run; its original `source-smoke-evidence` artifact (`12437892242`)
with the tested merge commit and source/seed/output fingerprints has expired and
is no longer downloadable.

A later [run 39816731269](https://github.com/mlf-lang/mlf/actions/runs/39816731269)
reached the 480-second command deadline before producing case output, with the
same compiler sources, seed and runner image. Host, process and case-progress
logs were added afterward to distinguish future slowdowns; the successful run
alone does not establish a stable hosted duration. The instrumented
[run 39832295778](https://github.com/mlf-lang/mlf/actions/runs/39832295778)
also timed out before the first case: the seed accumulated over seven minutes
of CPU time, sampled RSS reached 3 GB, and no host swap activity was recorded.
Both timeouts used divisor 4. This motivated divisor 2 without increasing the
command deadline or reducing case coverage. The source job in
[run 39834466286](https://github.com/mlf-lang/mlf/actions/runs/39834466286/job/120018993499)
passed all five cases in **5m30s** (330 seconds) at divisor 2 with identical output
hashes. That run's metadata check exposed the watchdog cleanup race, now covered
by the deterministic supervision regression above.

Later source checks on [main run 39865876405](https://github.com/mlf-lang/mlf/actions/runs/39865876405)
and [PR run 39881997979](https://github.com/mlf-lang/mlf/actions/runs/39881997979)
reached the same 480-second deadline before harness progress at divisor 2. The
PR smoke import closure and script were byte-identical to main. Both seeds
accumulated over seven minutes of CPU time; the retained host logs show heavy
memory compression without swap. The command budget was raised to 900 seconds
for a controlled complete startup measurement, with a twenty-minute job limit
for setup and evidence upload. The subsequent [hosted run 39884741365](https://github.com/mlf-lang/mlf/actions/runs/39884741365)
completed all five cases in 454 seconds on PR #10's pre-integration tree. This
single run finished within the previous 480-second budget; the larger bound is
headroom for startup variability, not a measured speedup or an integrated-tree
qualification result.

In CI run [39798088020](https://github.com/mlf-lang/mlf/actions/runs/39798088020),
the fresh-native smoke command completed in **16m49s** (1,009 seconds): checkout
tool building took **16m17s** (977 seconds), and the remaining smoke checks and
evidence recording took **32 seconds**. In the earlier
[run 39768304978](https://github.com/mlf-lang/mlf/actions/runs/39768304978), the
command took 36m42s and the native job took 37m39s. That campaign built a smoke
executable and two backend drivers; the smaller native suite removes those auxiliary
builds. Fresh native runs remain dominated by building the checkout tools, which
is why they run separately from the required source check.

These are individual hosted observations at different source revisions, not a
controlled benchmark. The 16m49s run predates integration of package-distribution
support. It is not a timing measurement of the new required source check or of
the complete native and package validation jobs.

`routine-checks` uploads `source-smoke-evidence-ghc-O2-checks-routine` on
success or failure (the earlier standalone job uploaded
`source-smoke-evidence`): source, tool and output hashes, logs, emitted
targets and its completion receipt under `.mlf-build/source-smoke/`. `host.log`
records CPU and memory capacity; `process.log` samples elapsed time, CPU
time/utilization and RSS every 30 seconds, while `memory.log` records host load,
swap and paging counters. `progress.log` records which case the harness is
running. Its absence means the harness has not reached the first case. Timeouts
print the last recorded stage (or its absence) and leave the receipt incomplete.
The `source-smoke` command watchdog deadline is 900 seconds within the
360-minute `routine-checks` job limit. This bounded startup measurement
preserves all five cases, source/seed/output hashes and watchdog cleanup.

The former fresh-native job is now covered by the complete candidate build and
the direct CLI/package checks in `candidate-macos-arm64-diagnostics`. Local
`pr-smoke` remains available and retains its original reports. The timings above
are historical observations, not measurements of the new complete graph.

The required Linux native-runtime job has a fifteen-minute limit and retains its
log, task plans and results in `native-runtime-evidence-ubuntu-24.04`.
Manual macOS runs retain the equivalent `native-runtime-evidence-macos-15`,
and the static lifecycle logs also remain in the full package campaign evidence.
Async language receipts use `async-language-evidence-ubuntu-24.04` and, on
manual macOS runs, `async-language-evidence-macos-15`. Windows retains its task plans and results
alongside the runtime verification report. Full qualification artifacts retain
their original build reports, primary verification receipts, coverage and
diagnostics. Bootstrap timing artifacts record the seed generation; benchmark
samples record separate wall/CPU/RSS data.
