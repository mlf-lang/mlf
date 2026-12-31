# Retiring historical test infrastructure

The current test tree no longer authenticates the PR19/22/25/43 release and
squash history as a prerequisite for building or testing the compiler. The
last complete archive of that infrastructure is commit
`496dcae024cae1a93096d9bdb9d6b93e57359dc0`.

## Current checks

- `tools/release/check.sh` runs current metadata, package, benchmark-input,
  runner, workflow and evidence checks. It does not fetch or certify old PRs.
- `tests/golden/core-registry-contract.json` remains the independently reviewed
  public Core ID/name/family contract. Its schema and current catalog agreement
  are checked directly. `Tests.CompilerTests` validates executable discovery;
  `verify-unit-evidence.sh` validates retained discovery and execution reports.
  No historical rename projection or fixed total is needed to add a case.
- `tools/shared/run_direct.py` uses one bounded runner for CRC, UTF8 and
  candidate-selection checks. Ordinary Haskell fixtures, independent expected
  vectors, fresh demand cases, current Classes API checks, timeouts and
  descendant cleanup remain part of the actual campaign.
- Map policy uses a sorted association-list specification at O0 and O2. The
  mutation trace checks contents, order, cached node counts and balance. Demand
  probes check exception order and value laziness.
- Graph and session controls use functional graph rules, explicit equation
  order, and reverse edges and scope tables reconstructed from the graph.
  The permission tests evaluate the binding forest independently. These suites
  share a single graph model, with no compile-time source hash pins.
- Patricia file controls and artifact admission use the independent Python
  reader and schema under `tools/shared`. Named query controls compile the v7
  key model directly against the current AST.
- Hosted parity loads the maintained [case manifest](../tests/golden/parity/manifest.jsonl)
  for discovery and execution. It stages current examples from the checkout and
  reads the other fixtures directly. Independent type, result, error and
  reference-target checks run against those inputs.
- Async and hosted direct suites use isolated builds and check compiler behavior.
  Hosted direct suites validate the build receipt once. Async receipts identify
  the compiler and generated artifacts alongside the observations.
- Patricia collection controls compare operations with Haskell library models
  and exercise signed key boundaries, rank/select and lazy payload behavior.
  Fingerprint controls use a direct arithmetic reference, and the Session
  controls rebuild indexes from published graph edges and check rejection state.
- Current package/lock snapshots, binary admission checks, independent algorithm
  models and failure propagation remain qualification boundaries.

Immutable reference fixtures may retain origin hashes. Those hashes identify
the reference algorithm; they do not admit or reject the current implementation
or require a historical Git checkout at test time.

## Retired material

The removed material includes historical reference preparation and workflow
policy, Core/Tuple-list migration proofs, dated inventory and reconciliation
audits, source-projection/successor replay chains, migration ledgers,
`tools/shared-migration`, and the old framework-reconciliation execution logs.
Obsolete A1 current-source adapters and C4 reproduction wrappers are also
retired. Maintained finite controls use their direct fixtures.

The November 1 inlining experiment is archived at
[`3c1e7bcc`](https://github.com/mlf-lang/mlf/tree/3c1e7bccf0ae1e313c003d49eb139ac7ba3476d5/tools/performance/inline-traversals).
Its instrumentation, counter driver, admission checks, old text dependency
parser and report generator belonged to the same pinned LLVM source pair.
The [batch mechanism wrapper](https://github.com/mlf-lang/mlf/blob/3c1e7bccf0ae1e313c003d49eb139ac7ba3476d5/tools/performance/batch-replacement/mechanism.py)
and [original analyzer](https://github.com/mlf-lang/mlf/blob/3c1e7bccf0ae1e313c003d49eb139ac7ba3476d5/tools/performance/batch-replacement/analyze-v1.py)
are archived with it. The [measurements](../tools/performance/inline-traversals/RESULTS.md)
and [batch evidence](../tools/performance/batch-replacement/README.md)
remain in the tree. Current CI still selects the twelve `batch-replacement/`
checks through `run.py`, including the pinned optimizer comparison for
frontend-produced IO terms.

`tools/performance/artifact-binary` retains `BinaryBuiltinControls.hs`,
`BinaryP2WriterControls.hs`, `API.md` and `WIRE.md`: these still support current
semantic and binary compatibility checks. The rest of that directory's old
source-transition machinery has been removed. Current benchmark sources and
upstream adaptations remain pinned by `benchmarks/manifest.toml`; obsolete
historical transition manifests are no longer benchmark inputs.

The full-compiler timing-analysis tests and current source-manifest checker
remain. Current cache tests exercise warm hits, source and dependency
invalidation, corruption recovery, and replacement of unsupported records.

Source inference requires a fingerprinted binary record, including the bounded
fallback published by the current writer. Lowered inference reads its current
inline binary format. The persistent query graph requires its v3 column index
and the current result-fingerprint contract. An unsupported cache entry takes
the ordinary miss path and can be rebuilt by compiling again.

The parity migration replay, inverse async migrations, fixed A1 experiment,
DeclId comparison scripts, machine-specific source-context launchers and
historical runtime ABI matrix are archived at
[0704d216](https://github.com/mlf-lang/mlf/tree/0704d216b8cf6d887d3737efa30a2eae3c152f0a).
That tree also holds the removed execution logs and October benchmark reports.

The [LLVM entry point](../libraries/mlf-llvm-core/Bootstrap/LLVM.hs) calls
`mlf_require_runtime_v10_abi`. The [runtime](../runtime/mlf_runtime.h)
exports that symbol, and the [native installer](../tools/shared/native_install.py)
checks the same ABI in library manifests. Regenerate LLVM IR, native objects
and installed libraries built for a different runtime ABI. The
[link checks](../tools/shared/test_item4_llvm.py) reject both a runtime
missing the current symbol and a program requesting a retired symbol.

The [Map balance experiment](https://github.com/mlf-lang/mlf/tree/8e1591fd7bb3ca552ccb046fa32ac053cc72330d/tools/performance/map-balance), [source cache studies](https://github.com/mlf-lang/mlf/tree/8e1591fd7bb3ca552ccb046fa32ac053cc72330d/tools/performance/source-query-context),
[validation reuse experiment](https://github.com/mlf-lang/mlf/tree/8e1591fd7bb3ca552ccb046fa32ac053cc72330d/tools/performance/validation-reuse) and [offline artifact prototype](https://github.com/mlf-lang/mlf/tree/8e1591fd7bb3ca552ccb046fa32ac053cc72330d/tools/experimental/artifact-representation)
are available at the last commit containing their full reproduction material.
Unreferenced prelude prototypes (`tools/experimental/installed-prelude` and
`tools/experimental/prepared-prelude`), completed `tools/performance/` study
directories (`pr55-optimizations`, `owned-reservation`, `owned-source-context`,
`source-fingerprints`, `integer-compare`, `crate-prelude`, and `dense-decode`),
and superseded `full-compiler` and `crate-query-graph` JSON snapshots are
archived at commit `b4029e47a74e40efe99308fb568e5598c04211da`.
The source cache controls install an unsupported record at a current address,
check exactly one group is inferred again and verify that the following run is warm.

## Reconciliation and migration records

The four integration records below describe decisions at particular Git trees.
Their counts, source seals and validation results belong to those trees.
Each link opens the original file at a fixed public revision.

- [`docs/main-reconciliation-20261023.md`](https://github.com/mlf-lang/mlf/blob/ed7b2f65045e440c7aaba968090a2cdd758d0c58/docs/main-reconciliation-20261023.md)
- [`docs/test-framework-main-reconciliation-20261105.md`](https://github.com/mlf-lang/mlf/blob/ed7b2f65045e440c7aaba968090a2cdd758d0c58/docs/test-framework-main-reconciliation-20261105.md)
- [`docs/pr22-main-reconciliation-20261106.md`](https://github.com/mlf-lang/mlf/blob/ed7b2f65045e440c7aaba968090a2cdd758d0c58/docs/pr22-main-reconciliation-20261106.md)
- [`docs/macos-async-rpath-source-transition.md`](https://github.com/mlf-lang/mlf/blob/ed7b2f65045e440c7aaba968090a2cdd758d0c58/docs/macos-async-rpath-source-transition.md)

For current CI routing and required results, see [CI policy](ci.md).
`release-async-change-scope` checks job selection and `release-pr-gate` checks
required job outcomes. For the macOS dependency closure, the hosted builder
searches Mach-O `LC_RPATH` entries in order using the declaring loader and
architecture. It skips an unused `$ORIGIN` entry and rejects an unsupported
entry when the search reaches it. Run the registered control with
`python3 -B tools/testing/run.py python-shared-darwin-toolchain`. Actual
toolchain and native fixed-point qualification use the
[bootstrap and CI procedures](shared-source/Bootstrap-and-CI.md).

The framework migration's original plan, 15 subplans, handoff and seven area
notes are preserved below. The first handoff recorded an implemented candidate
awaiting verification. The [suite comparison guide](../tests/README.md#comparing-suite-migrations)
carries its evidence requirements forward. For current commands use the
[CI controls](ci.md#release-and-workflow-controls) and
[native release procedures](releases.md#replaying-native-qualification-and-sdk-smoke).

- [`docs/test-migration-roadmap.md`](https://github.com/mlf-lang/mlf/blob/ed7b2f65045e440c7aaba968090a2cdd758d0c58/docs/test-migration-roadmap.md)
- [`docs/test-migration-subplans.md`](https://github.com/mlf-lang/mlf/blob/ed7b2f65045e440c7aaba968090a2cdd758d0c58/docs/test-migration-subplans.md)
- [`docs/test-migration-phase-1/README.md`](https://github.com/mlf-lang/mlf/blob/ed7b2f65045e440c7aaba968090a2cdd758d0c58/docs/test-migration-phase-1/README.md)
- [`docs/test-migration-phase-1/backend-native.md`](https://github.com/mlf-lang/mlf/blob/ed7b2f65045e440c7aaba968090a2cdd758d0c58/docs/test-migration-phase-1/backend-native.md)
- [`docs/test-migration-phase-1/core-library.md`](https://github.com/mlf-lang/mlf/blob/ed7b2f65045e440c7aaba968090a2cdd758d0c58/docs/test-migration-phase-1/core-library.md)
- [`docs/test-migration-phase-1/harness-packages.md`](https://github.com/mlf-lang/mlf/blob/ed7b2f65045e440c7aaba968090a2cdd758d0c58/docs/test-migration-phase-1/harness-packages.md)
- [`docs/test-migration-phase-1/language.md`](https://github.com/mlf-lang/mlf/blob/ed7b2f65045e440c7aaba968090a2cdd758d0c58/docs/test-migration-phase-1/language.md)
- [`docs/test-migration-phase-1/performance.md`](https://github.com/mlf-lang/mlf/blob/ed7b2f65045e440c7aaba968090a2cdd758d0c58/docs/test-migration-phase-1/performance.md)
- [`docs/test-migration-phase-1/test-debrittling.md`](https://github.com/mlf-lang/mlf/blob/0cee5a0d443154ebb1bd4a05f0ce8592b66842f8/docs/test-migration-phase-1/test-debrittling.md)
- [`docs/test-migration-phase-1/release-tooling.md`](https://github.com/mlf-lang/mlf/blob/13751c08c807a64a5790381f4c14bb085f1da888/docs/test-migration-phase-1/release-tooling.md) is the original public Phase 1 handoff. The final pre-retirement text at the same path in `eb9f3debc91f27ba53b56d9a682156393af73e86` updates its macOS timing row.

## Inspect or reproduce an old record

Use the recorded Git tree, outside the current qualification checkout:

```sh
git show 496dcae024cae1a93096d9bdb9d6b93e57359dc0:tools/shared-migration/README.md
git worktree add --detach ../mlf-history-496dcae0 \
  496dcae024cae1a93096d9bdb9d6b93e57359dc0
```

For an individual historical campaign, use the exact revision, inputs,
toolchain and commands recorded in that campaign. The archive preserves old
claims and limitations; it does not imply that every old registered suite
passed at the retirement commit. Do not update its pins to make it qualify a
different current tree.

Current correctness receipts and current performance measurements should be
produced by the maintained runners in the current checkout.

## Validation of the initial retirement

The following checks were run on Linux with GHC 9.14.1 and a complete current
O0 bootstrap producer. A lane described as O2 below actually recompiles its
tested Haskell modules with O2; it is not inferred from the producer's name.

| Check | Observed result |
| --- | --- |
| `tools/release/check.sh` | Passed all 47 registered suite invocations, including current package/lock, manifest, Core contract and evidence checks. |
| Default gates in a real depth-2 clone | The complete release check passed with old PR source objects absent. Fourteen selected fixture/runner suites and the frozen-query interface tests also passed there. |
| Core registry contract | Six schema, descriptor, ordering and ordinary current-case addition tests passed. |
| Candidate / UTF8 / CRC | All three managed campaigns completed, including real host/interpreter/native paths, demand/error cases and successful process cleanup. Candidate made 263 physical commands; UTF8 made 133. |
| Map policy | Both O0 and O2 lanes passed 24,649 raw tree pairs, 400 mutation steps, 30 retained demand probes and 25 current demand observations. |
| P1 selector differential | Passed 154,072 selector/interface checks and 6,162 collection checks. |
| LLVM Unicode controls | Both O0 and O2 lanes passed all 94 fixtures. |
| Header validation | The selected historical and current native lanes each passed with complete execution receipts and unchanged inputs. |
| Patricia file controls | All nine ordinary file cases and all nine session cases passed, including three real corrupted-artifact rejections. A final selected case also completed through the normal CLI after the session wiring correction. |
| Frozen query | O0 datatype controls passed 5,178 checks; O0 sparse controls passed 186 checks. Each includes 23 unsupported-syntax rejection checks with poisoned payloads to verify rejection before evaluation. |
| Runtime spawn protocol | Five controls passed in normal and optimized Python; the Linux fallback capability probe compiled and ran. |

The first full file-control attempt completed all ordinary cases, then exposed
a session loader access left over from the former dictionary-shaped data. Its
failed receipt was retained. The corrected session stage passed all nine cases;
the subsequent normal-CLI selection completed both routes in one execution.

The pure adapter, runner and fixture controls were also exercised with normal
Python and `python -O`. An independent call-graph review found no active import
or registered command targeting the retired files. The shared provenance suite
passed all 87 tests; the retained full-compiler timing contract passed all five.

These results are correctness evidence. They do not claim a new performance
measurement, a full self-hosting A/B qualification, a complete native-library
matrix, or execution of the Darwin-specific spawn path on this Linux host.
