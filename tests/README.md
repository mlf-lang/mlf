# Native MLF compiler tests

Historical source and release certification has been retired from current
qualification. See [retirement and archival reproduction](../docs/testing-history-retirement.md)
for the preserved behavior checks and the Git snapshot of the old audits.

The root `tuple-list` test target checks tuple/list sugar through the checkout
frontend: fixed ASTs and types, malformed syntax, current and frozen target
checking, serialized-target round trips, module scope and lazy interpretation.
Run `./mlfpkg --timeout 21600 test --target tuple-list` with the configured
native input tools. It also runs as part of the ordinary root `mlfpkg test`.
Its harness deliberately uses the previously released source syntax so a seed
compiler can build it while its string fixtures exercise the new parser.
It is separate from the existing Core inventory and does not change the six
full compiler qualification campaigns. These focused checks do not establish
LLVM execution parity or a self-hosting fixed point.
The POSIX root `tuple-list-native` target builds the checkout compiler and runs
the actual interpreter/native fixture. Run
`./mlfpkg --timeout 21600 test --target tuple-list-native`, or use an already
built toolset with `bash tools/release/test-tuple-list.sh /absolute/path/to/emlf`.
The script uses the sibling `compiler-tests` executable, or the executable selected
by `MLF_TEST_COMPILATION_SERVICE`; the package target builds both required tools. With
Clang and GMP configured, it checks nine independently specified output
lines on both paths, including recursion, tuple arities, do patterns and lazy
fields. Its source and expected output are `fixtures/tuple-list-runtime.*`;
logs and generated LLVM default to `.mlf-build/tuple-list-runtime/`.

Three GHC O0 preparation jobs run the routine checks (source smoke, direct
checks, TupleList, and Figure 12), the parity corpus, and the lifecycle
contracts. Eight GHC O0 backend shards divide the interpreter/LLVM backend
matrix, with shard 2 requiring the parity receipt and shard 3 requiring the
lifecycle receipt. The separate GHC O2 profile retains optimizer checks and the measured
compiler-shape comparison. The Windows runtime and native C lifecycle jobs run their own
platform adapters. Non-Windows-only manual CI (`windows_runtime_only=false`)
with `full_validation` or `self_host` enabled runs native qualification.
Explicit release workflows also rehearse packaging
and relocation. [CI policy](../docs/ci.md)

The expanded native smoke profile remains available as
`tools/release/native-ci.sh extended-pr-smoke`. It checks the framework
contracts, Figure 12, four independent target controls, 12 backend fixtures and
package cache behavior. It uses the same Figure 12 registry as native unit.

The local `mlf-tests` package preserves the original assertions, input corpora,
runtime event traces, generated graph properties, and harness fault injections.
Root `mlfpkg test` builds these executables through the MLF package manager.
The [test catalog](test-catalog.toml) assigns each selectable case or family one
primary contract group, with separate test-level, input, oracle and purpose
metadata. The six root commands remain full-qualification campaigns. Selected
families share their execution unit's setup. Core uses four independent
compilation targets while retaining the same logical execution unit.
The test-owned `compiler-tests` runner is a private root executable; its sources
live in `tests/MLF/Entry/CompilerTests.hs` and `tests/Tests/CompilerTests.hs`. It receives
the real package manager through `--manager`, keeps the existing six root groups
and report paths, and fingerprints the manager and runner separately.
The shared source tree supplies both the GHC-hosted compiler and the native
self-built compiler. Python dispatches specialized producers through the
[external test catalog](external-suites.toml). C fixtures live in `tests/native/`.
See [comparing suite migrations](#comparing-suite-migrations) for the evidence
needed when changing a campaign or sharing its setup.

The reusable [`mlf-test` library](../testing/README.md) provides `Test.Case`,
`Test.Assert` and `Test.Runner`. `int-set-unions` is the first focused runner
target; its existing Core entry still runs the same sorted-list oracle and all
276 distinct inputs. `test-framework` checks failure continuation, selection,
inventory validation, JSON diagnostics and legacy adapters. The root `unit`
group runs both the library and CLI contract checks in addition to the current
928 Core checks, including first-declaration precedence for overlapping instances. The separately reviewed duplicate consolidation below accounts
for the reduction from the original 686 to 684 checks; the guards amendment adds
55 checks and eight interpreter/LLVM runtime rows. These cover first-match
selection, skipped guards and results, contextual `otherwise`, pattern scope,
required fallbacks, existing conditional/layout compatibility, diagnostics, and
independently checked target round trips. The inventory additions are transcribed
from the authored assertions in `Tests.Guards`, without changing existing oracles.
Subsequently, `#589` Phase S2-A retired legacy braced/layout `if { | ... }` / `if | ...`
guards from `mlf-haskell-v1`, narrowing `core/guards` to 41 checks (734 named Core
actions, 747 total Core checks) while preserving all eight `backends/guards`
runtime rows and expected outputs unchanged; `#584` M2-B then added 10 Core
checks (`core/surface-syntax` +7, `core/do-notation` +3) for optional `where`,
backtick infix, general sections, and lazy `~pat` semantics, bringing the
inventory to 744 named Core actions plus 13 `core/substring-adapter` checks =
757 total Core checks. M1-A added 14 kind inference checks, bringing that total
to 771. M1-B added 15 constrained method checks. M4-B adds 100 typeclass
checks and 41 crate checks for deriving via. Four checks cover pruning
with many independent premises in stock and attached deriving, with and
without a path to their class. Two attached clauses check that
a short chain retains its open premise and that an oversized substitution
fails during context simplification. Five typeclass checks cover
direct and projected givens in both orders and a second root, with a
13-level doubling chain on the unused branch. Four exercise the 24-level
superclass diamond, including an adapter loaded from a separate interface.
Two more cover indirect imported suppliers and ordinary imported cycles.
Two client pairs exercise cyclic and grounded quantified witnesses in both
wrapper directions, including a phantom parameter. Three further checks track
a wrapper chosen for a quantified type constructor, distinguish a grounded
premise from a cycle, and retain the second of two compatible wrappers.
Twenty cases cover exact interface origins, ordinary instances with the
same prerequisites, provider changes, growing and decreasing types, private
wrappers, four adapters, intermediate suppliers and phantom arguments.
Four more distinguish a context variable determined by an instance or
a given, with and without a cyclic supplier. One bounds doubling type
arguments before substitution. Only positive clients link. A recursive wrapper has no finite inhabitant,
so its positive client calls the subclass method instead.
Twelve typeclass cases check rule selection, concrete
premise arguments, nested projections and unselected fields.
Seven more lock down quantified superclass evidence and the
existing bans on quantified instance and method premises. Six method
checks cover a constrained fold beside a
plain method, its missing dictionary, a mismatched representation parameter
omitted from both methods, a shadowed binder, reordered method quantifiers
under an instance context and implicitly quantified constrained methods. Their declared labels and order
are mirrored in the Core registry, catalog, descriptor contract and unit inventory (915 named actions,
928 total checks). Core, the interpreter and LLVM share six demand and laziness
cases and a lifted reader whose result follows from a functional dependency.
Cross-crate checks also cover dependency conflicts, coverage and
module-local instance permissions. Run
`EMLF=/path/to/emlf tests/fixtures/deriving-via/check.sh` with Clang and GMP
to compare the exact panic messages and successful results on both backends.

The current [Core descriptor contract](golden/core-registry-contract.json)
records the public IDs, labels, families and discovery order, independently of
the compiler's emitted inventory. Metadata checks compare it directly with the
current catalog. The campaign runner and retained-evidence verifier compare
real discovery and execution reports with that contract. Adding a case requires
updating these current public expectations, without replaying old migrations.
Discovery alone does not establish that an action executed.

Canonical Unit, String equality and MonadFail behavior have explicit oracles;
unsigned same-name functions and divergent loops are type-only positive
controls, not runtime fixtures. See the focused recursion README for scope
and validation limits.

The shared test library contains helper, transport, collection-wrapper and
independent-checker modules, plus `Tests.Coverage`, `Tests.TestDrivers`,
`Tests.TestSources` and `Tests.Selection`. The private root campaign explicitly
maps its support modules alongside `Tests.CompilerTests` and `Tests.Catalog`.
Each executable explicitly lists the private test modules imported by its
entry point. The original modules and added framework and regex checks remain reachable
across those entries. Building `port` and its six reference programs includes
their test dependencies without pulling unrelated suites into those targets.
`mlfpkg --manifest tests/mlf.toml plan` checks those import boundaries;
adding a test module also requires adding it to each importing target's
`modules` map, or to the shared library when it is common support.

The full `unit` campaign builds nine physical executables in one package-manager
DAG: `regex`, `harness`, `int-set-unions`, `test-framework`, `core-crates`,
`core-solver`, `core-language`, `core-modules`, and `figure12`. The four Core
entries import separate private test-module closures. None imports the legacy
`Tests.Core` registry or another shard registry. Common assertion/reporting
helpers stay shared. `MLF_TEST_BUILD_JOBS=1` is the conservative default;
`MLF_TEST_BUILD_JOBS=2` permits two ready build nodes. Other values fail before
building. Test execution stays sequential because suites use process-wide
environment variables and native fixture work directories.

All 35 `core/*` families belong to logical unit `core`; `core/guards` is owned
by `core-language`. A selected Core run builds only the physical targets owning its
requested families. Each target always emits `scope: partial`, including when
all its families run. The parent validates every target's exact family list,
executed IDs, aliases and generated-loop metrics against its reviewed catalog
projection. It then checks the disjoint family union and combines only validated
completed-event bodies. Only the full `unit` campaign produces a full aggregate
`core.coverage.jsonl` and `core.families.jsonl`; an explicit selection of all Core
families remains partial. The aggregate is revalidated against the reviewed
928-check golden inventory and binds all child receipts rather than claiming a
single Core binary.

`verification.json` retains every physical binary in `prepared_suite_targets`,
including the `int-set-unions` CLI helper. `suite_builds` records each command,
requested targets, jobs, exit status, and the hash/path of a unique retained
package build report. Failed invocations retain their own report when one was
written; an older complete report cannot stand in for an invocation that failed
before writing. A full unit batch leaves one complete `suite-build` report for
all nine binaries. Aggregate Core evidence and each partial target's log,
coverage and family receipts are retained separately.

Root builds and nested test builds share a checked artifact store through
`{cache}` and `--cache-dir`. Each test group keeps its own `suite-build` report
and logs. Source/tool identities, artifact checksums and recursive dependency
receipts still control reuse; a fresh self-host stage keeps a new store.
Port preparation resolves each fixture's imports using the compiler's search
order, including `tests/` and the packages under `libraries/`. Each target
retains its independent checking and serialization receipts.

The `GraphDense` Port executable checks the graph corpus against
`bootstrap/tests/GraphDense.expected`. Run the same executable with
`validation` or `unification` to inspect the indexed outcomes that make up
the corresponding checksum. The no-argument run also checks normalization
and dense/sparse fallback on signed 64-bit graph identities.

`bootstrap/mlf.toml` declares the `runtime` and `llvm` driver targets.
On a cache miss, driver preparation executes the package build plan through LLVM
emission, then links the runtime and trace objects required by the matrix.
The transferable LLVM artifact binds the compiler, builder, target manifest
and inputs of the participating packages. A fresh group can reuse that
artifact directly.
Driver LLVM objects, native links, runtime objects and trace objects also share
checked artifacts. Their keys include actual native inputs, resolved C headers,
library bytes, compiler/environment identities and ordered flags. Group reports
identify each reused artifact and its checksums. The cache regressions
exercise source resolution, cross-group reuse, invalidation, corruption repair
and traced runtime behavior with small programs; every selected matrix still runs.
`compiler-tests backend-prepare` prepares only these two drivers and records
`scope: preparation`; it cannot qualify a backend campaign. CI exports the
artifacts named in its completed, hashed build report with
`tools/testing/driver_cache.py`, then saves the snapshot before the matrix runs.
Import validates artifact stamps and bytes, and ordinary build-key validation
still decides reuse. Missing or damaged entries are rebuilt. The full backend
invocation runs independently, including after a failed preparation attempt.
`Tests.TestCompilation` is the common preparation service for checked source,
serialized-target LLVM, native links and C objects. Backend and Port matrices
share successful LLVM/native products across output directories; each matrix
retains its own compilation report, runtime processes, traces and assertions.
Port's runtime preparation uses the same checked C object store as RuntimeDriver.
Parity executes and emits the exact xMLF already produced by its source batch
and independently checked, avoiding two additional source compilations for each
runtime row. Source CLI diagnostic controls still exercise the source route.
The tuple/list native fixture uses `compiler-tests prepare-fixture`; selecting
only its interpreter still requires no native toolchain. See
[Test Compilation Service](../docs/test-compilation-service.md) for stage keys,
failure behavior, fresh-store boundaries and regression commands.
Self-host selects the candidate artifact from its actual package build report,
checks that report's source snapshot and retains a copy. Equal native binary
hashes elsewhere in the shared store do not identify the producing LLVM input.
Port prepares only LLVMDriver. The backends and parity groups exercise the
interpreter, alongside package integration and the LLVM-compiled RuntimeCases
and StateRuntime probes.

Port preparation compiles each of the 25 fixtures once per source/tool identity.
It checks the inferred target with the independent checker, checks its serialized
round trip and erased equality, then checks the canonical transport's `IO Unit`
type. Cached targets retain those check receipts and exact SHA256 bytes. Each
compact-GC matrix runs in a fresh process and executes every target through LLVM;
emission, runtime objects, traces, outputs, six references and generated
inference-source checks remain part of execution. The supervisor checks the
pinned target manifest and files before and after the matrix, and reports all
25 target hashes.

The [port performance record](../docs/port-test-performance.md) describes the
unchanged-input interpreter measurements. Matrix tests default to GC free-space
divisor 1. `MLF_TEST_MATRIX_GC_DIVISOR=1`, `2` or `4` selects an explicit policy;
each native matrix report records it alongside the initial heap. The release
wrapper chooses 4 for port on hosts with at most 8 GiB RAM, while preserving the
8 MiB compact-GC initial heap and every test execution.

| Root group | MLF entry | Preserved coverage |
| --- | --- | --- |
| unit | CoreCratesMain, CoreSolverMain, CoreLanguageMain, CoreModulesMain, Figure12SuiteMain, HarnessMain, TestFrameworkMain, RegexMain | framework API/CLI contracts; 928 compiler checks; 6712 Algorithm W cases represented by 6703 executions; annotations, crate resolution, SCC queries and codegen caching, POSIX/Windows crate paths and native cache commands, indexed optimizer and legacy differential checks; all 43 Figure 12 labels with 41 distinct executions and 36 controls; 73 benchmark/bootstrap/release/cache harness observations including three cache regression families; 56 regex actions |
| packages | PackagesMain | 79 completed cases: 22 resolver checks; 29 compiler integration cases, including native PGO isolation, shared cache survival, corruption recovery and source invalidation; 28 checked-release cases covering source-free builds, relocation, shared dependencies, compatibility, pins, damaged artifacts, GitHub fetching, offline cache repair and packed asset validation; target dependency/instance selection; scheduler diamond and variant deduplication, jobs 1/2/4 equivalence, concurrent cache publication, failure recovery, empty graphs and target-name collisions; 22 native runner lifecycle and protocol checks |
| backends | BackendSuiteMain | 541 fixtures and 599 execution rows on interpreter and LLVM, compact-GC layout |
| port | PortMain, ReferencesMain | 25 LLVM fixtures with compact-GC, six reference programs, generated inference input equality |
| parity | CorpusMain, CheckTarget | All 7086 prescribed acceptance/type/rejection cases, 7075 distinct source compilations, and 80 runtime rows on both backends |
| self-host | Tests.CompilerTests | Fresh next-stage compiler build and LLVM/native binary fixed point |

The seven primary groups describe the contract under test:

| Group | Contract |
| --- | --- |
| `language` | Source syntax, resolution, inference and checked-term rules |
| `code-generation` | Lowering, optimization and target-code behavior |
| `runtime-library` | Runtime primitives, effects, data structures and library operations |
| `packages-build` | Dependency resolution, build inputs, artifacts and cache behavior |
| `distribution` | Packaged releases, installation, relocation and delivery evidence |
| `bootstrap` | Compiler stage construction and reproducibility |
| `test-infrastructure` | Test runners, supervision, manifests and validation evidence |

Each case or family has exactly one primary group and one level. The other
axes allow multiple labels; they describe the methods inside the complete
family, rather than asserting that every contained assertion uses every label.

| Metadata axis | Values |
| --- | --- |
| `level` | `component`, `integration`, `system` |
| `inputs` | `fixed`, `exhaustive`, `seeded-random`, `transformed`, `fault-injected` |
| `oracles` | `fixed-expected`, `independent-reference`, `differential`, `metamorphic`, `contract`, `fixed-point` |
| `purposes` | `regression`, `conformance`, `robustness`, `performance`, `reproducibility` |

Catalog schema 2 declares `granularity: verified-case-or-family`. Core, Harness,
Backends and Port expose independent families, including individual existing
cases where their setup permits it. A family retains its complete original
action, assertions, generated loops and applicable metrics. Selection does not
sample inputs inside a family. The other execution units retain their existing
whole-suite or package-phase boundaries.
The catalog has 170 families: Core exposes 35, Harness 53, Backends 50 and
Port 25; the remaining seven execution units retain one complete family each.

With the compiler and package manager configured, discover the catalog without
executing tests:

```sh
./mlfpkg run compiler-tests -- catalog --format json
./mlfpkg run compiler-tests -- catalog --group runtime-library
./mlfpkg run compiler-tests -- catalog --campaign unit --oracle independent-reference
./mlfpkg --manifest tests/mlf.toml run core-solver -- --list-families
```

Each Core shard (`core-crates`, `core-solver`, `core-language`, `core-modules`),
`harness`, `backends` and `port` accepts `--list-families` without executing
test actions, preparing targets or starting backend drivers. Direct suite
execution accepts `--families ID...`; no arguments retain the original full
behavior. Existing suite helper and legacy CLI modes remain available.

Run focused families through the same build and assertion paths:

```sh
./mlfpkg run compiler-tests -- select --family core/hm-oracle \
  --family core/substring-adapter \
  --compiler /path/to/emlf --manager /path/to/mlfpkg \
  --build-dir .mlf-build/core-oracles
./mlfpkg run compiler-tests -- select --group distribution \
  --compiler /path/to/emlf --manager /path/to/mlfpkg \
  --build-dir .mlf-build/distribution-checks
./mlfpkg run compiler-tests -- select --family core/guards \
  --family backends/guards \
  --compiler /path/to/emlf --manager /path/to/mlfpkg \
  --build-dir .mlf-build/guards-checks
```

`--group`, `--level`, `--unit` and `--campaign` each accept one value. Repeated
`--family` options select the union of those IDs in registry order; duplicate
IDs fail. Metadata constraints combine with AND, including repeated `--input`,
`--oracle` and `--purpose` options. Unknown labels, malformed selectors and empty
selections fail. The catalog's `--category` is a compatibility alias for
`--group`; its old broad category names are replaced by the seven names above.
`--technique` remains a compatibility query derived from the separate axes.
Use `--input`, `--oracle` and `--purpose` for explicit method selection.

`select` requires at least one selector. The full `unit`, `packages`, `backends`,
`port`, `parity` and `self-host` commands reject metadata and family selectors.
Reports bind the catalog hash, exact families and execution units. Focused
campaigns and explicit suite `--families` runs carry `scope: partial`, including
when all families are requested. Original full commands retain `scope: full`.
Each family completion is recorded only after its original actions return.
The parent checks those completions against the reviewed catalog and checks
structural IDs, aliases and metrics against the selected projection of the
reviewed golden inventory. Missing, reordered, stale or forged family evidence
cannot satisfy that validation.

Selected families are batched once per execution unit, sharing setup and
drivers. Within logical Core, the selected physical targets build in one DAG
and run sequentially. Units keep separate output directories and hashed child reports in
`selected_units`, retaining each matrix and driver receipt. Focused Port runs
prepare only their selected fixtures and use a partial manifest pinned to those
names. Full Port still requires all 25 fixtures and rejects a partial manifest.
Some Backends families exercise compiler/type/rejection contracts without
runtime rows. They require nonempty completed-family evidence; the full backend
matrix still requires all 599 rows on both backends.

Backends checks each selected case's runtime row count against its reviewed
catalog entry. The reverse-complement and k-nucleotide input tables compile
and round-trip their fixed source once per table. Their ten input pairs retain
ten separate interpreter and LLVM comparisons, with two source preparations.

Coverage, family, and matrix journals publish ordinary JSONL on completion
and on a recoverable suite failure. After an abrupt interruption, use
`Tests.ReportJournal.recover reportPath` to read the committed prefix. Keep
the report, its `.previous.jsonl` sibling, and its `.journal/` directory
together. Larger runs store alternating snapshots of bounded row blocks.

Package integration and distribution have separate execution units: source
integration retains 51 reviewed IDs and distribution retains 28. Integration
also runs the target-dependency/scheduler fixture and 22 native build-runner
checks. Selecting both phases runs the ordinary 79-case package campaign once,
including those additional checks once. Individual phases emit partial
coverage, checked against the corresponding projection of the reviewed package
inventory. A partial report cannot satisfy the full validator.

`smoke`, `full`, `stress` and `release` remain execution-profile concepts. The
existing CI definitions own their actual selections; listing the vocabulary in
the catalog does not expand or reduce those checks. Fixed expectations, backend
variants, independent implementations, fixture limits and generated-loop counts
are not derived from classification metadata.

The pre-merge family-selection validation record is
[`test-family-selection-validation.json`](https://github.com/mlf-lang/mlf/blob/0704d216b8cf6d887d3737efa30a2eae3c152f0a/docs/test-family-selection-validation.json).
Earlier execution-unit classification results remain separately recorded in
[`test-classification-validation.json`](https://github.com/mlf-lang/mlf/blob/0704d216b8cf6d887d3737efa30a2eae3c152f0a/docs/test-classification-validation.json).
Each record states its tested source/tool identities, scope and command wall
times. Both describe historical snapshots before integration of the split
libraries and parallel-build changes from `main`. The 161 individual-family
timings in the family-selection record apply to that pre-merge snapshot.
Fresh integration results are recorded separately in
[`test-family-pr-integration-validation.json`](https://github.com/mlf-lang/mlf/blob/0704d216b8cf6d887d3737efa30a2eae3c152f0a/docs/test-family-pr-integration-validation.json).
Shared-cache measurements are not a performance comparison against a
previous layout, and a focused pass does not establish a full-campaign pass.

The unit group also runs `RegexMain`, covering the portable regex parser and
ordered matcher. The benchmark harness checks all ten workload manifests and
fixtures, including regex-redux with an independent scanner oracle. It compiles
and runs the actual regex-redux MLF source on native boundary/adversarial inputs
and exercises the same source in the interpreter. C/Rust/Haskell baseline
toolchains are not required for these compiler correctness tests.

`Tests.Oracle` has its own monotypes, substitution, and generalization. It imports
no compiler, graph solver, or target checker. `Tests.GraphUnificationReference`
retains the persistent map algorithm, Kahn traversal, and path-based LCA.
`Tests.SnakeBaseline` independently implements the game and scripted console.
`Tests.IndependentCheck` and `Tests.IndependentType` are frozen test checking
modules rather than aliases to the candidate's checking implementation.

The [parity manifest](golden/parity/manifest.jsonl) defines the IDs, input paths
and independent expectations used by both discovery and execution. It contains
7,086 cases, including 3,204 acceptances with checked types and 80 runtime
cases with exact output on both backends. `Tests.Corpus` unpacks the reviewed
[case sources](golden/parity/cases.tar.gz) and copies the 30 example and
benchmark inputs from the checkout. These 30 files and the stderr control
use the file parser. Only archived inputs opt into inline parsing, so the
original source bytes and the prescribed rejection phases stay intact.
The exporter reproduces the exhaustive, seeded,
annotation and Figure 12 terms and checks their acceptance independently.
The two import-cycle programs each evaluate to the literal 42. The independent
checker checks their reference xMLF and their compiler-emitted targets against
the prescribed type `Int`.

The `unit` and `packages` groups now validate structured execution evidence
against [`golden/unit-inventory.json`](golden/unit-inventory.json). Completed
callbacks emit case IDs, explicit aliases and measured execution counts. The
parent requires a full start, one terminal completion, the exact reviewed ID
sets, and matching metric counts; partial, duplicate, missing and stale reports
fail the gate. Each receipt hashes the report and reviewed inventory alongside
the compiler, manager, runner and source snapshot. Text logs remain diagnostic.

The original checked-package release amendment added 28 `checked release: ` IDs
from `Tests.PackageReleases` to the then-existing 47 package executions, for 75
total. The parallel-build integration below extends that reviewed inventory to 79.
The target-dependency/scheduler integration fixture runs in addition to the 79
structured cases and must report its separate successful completion. Each ID is
emitted only after its scenario assertions complete. The full package
entry wraps resolver, source-package and release scenarios in one coverage
report; `--releases` and the fake `gh` helper remain focused entry points and
cannot substitute for the complete campaign. These additions come from the
reviewed release source, not candidate output.

The parallel-build integration adds four existing resolver scenarios for omitted,
selected, empty and invalid target dependencies to the structured inventory.
Their IDs are reviewed from `Tests.PackageResolver`; the merged inventory therefore
requires 79 package executions (22 resolver, 29 source-package and 28 release).
The separate target-dependency and scheduler fixture still completes in addition
to those IDs and must print its successful completion before the group can pass.

Of the 29 source-package cases, the former target `link` acceptance case now
checks rejection on executable and test targets, then rebuilds and runs the
current manifest on both backends. Its reviewed label changes in both the
catalog and the golden inventory; the number and order of cases do not.

The inventory was transcribed from the verified baseline and existing source
registries. A deliberate coverage change must update it separately with a
reviewable explanation of added or removed executions and aliases. Never
regenerate expectations from the candidate's output to make a run pass. The
reviewed `91962c2` source amendment extends the previous 58 harness IDs with five
benchmark checks and two regex-redux checks. Their inner native and interpreter
loops must complete seven and two oracle comparisons respectively. The separate
regex inventory pins 56 completed actions, including 18 invalid-pattern
rejections (17 counted batch callbacks plus one expansion-limit regression),
27 match cases and 11 other assertions. These additions come from the reviewed
source assertions, not a previously completed baseline run or candidate output.
The harness IDs added by this amendment are:

- `test_regex_redux_oracle_counts_each_variant_and_nonoverlapping_matches`
- `test_regex_redux_cleanup_follows_header_and_linefeed_pattern`
- `test_regex_redux_replacements_are_ordered_and_delimiter_matches_exact`
- `test_regex_redux_requires_all_counts_lengths_order_and_exact_bytes`
- `test_native_dependency_headers_survive_suppressed_system_flags`
- `test_regex_redux_measured_native_source_matches_independent_oracle`
- `test_regex_redux_measured_interpreter_source_matches_independent_oracle`

The required new metrics are `harness.regex-redux-native-executed = 7`,
`harness.regex-redux-interpreted-executed = 2`, and
`regex.invalid-patterns-executed = 17`. The regex IDs and the source hashes
reviewed for this amendment are recorded in the inventory metadata.

The separate `4af369d` source amendment retains the upstream duplicate
consolidation and adds two completed cache controls. The Core inventory removes
`choose id retains an MLF bound`, whose source, principal type and target
roundtrip assertions remain under Figure 12's existing `A2 principal type`.
It replaces `indexed unification agrees with map-based reference` and
`indexed graph analysis preserves sparse and negative identities` with
`indexed unification and identity renaming agree with map-based reference`.
The combined action retains all 5,616 canonical inputs, both graph reference
comparisons and all 320 renamed executions, reusing 80 already checked canonical
results. These are execution consolidations, not new report aliases; the
Figure 12 IDs, aliases and required counts remain unchanged.

The harness inventory grows from 65 to 67 IDs with
`test_source_dependency_cache_controls` and `test_checked_native_driver_cache`.
Only the parent harness records these IDs after each complete control returns;
the driver-cache child branch does not emit another completion. All previously
required numeric oracle metrics remain unchanged. The inventory records the
exact ID changes, canonical owners and reviewed upstream source hashes. The
`71c47ee` integration record is historical evidence for upstream `4af369d`,
not an execution report for this merged framework tree. These expectations were
reviewed from the upstream source and were not regenerated from candidate output.

The framework includes literal report
mutation tests for these rules; compiler oracles and the frozen corpus remain
independent of the runner.

The optional [`mlf-test-tools`](../testing/tools/README.md) package supervises
individual `Test.Case` actions in fresh processes using the existing POSIX
measurement helper. Native framework checks exercise failure continuation,
crashes, timeouts, log capture, workspace freshness and malformed reports.

The [coverage audit](coverage-overlap.md) maps retained and consolidated cases.
The 17 duplicate unit checks now run in the port matrix, whose runtime smoke
case is merged into RuntimeCases. Shared ST input data retains separate
unit/type, CLI parity, and nested compiler execution oracles.
The port inference fixture also prescribes `Int` for its module-import cycle;
its declarations are not mutually recursive. Its other inference expectations
and generated source remain unchanged.

Execution sharing is confined to exact duplicates within one verification path.
The independent HM generator still produces all 5000 seeded terms; unit execution
retains the first original seed for each of its 4991 distinct ASTs. Figure 12 keeps
every paper label and shares only equal source, signature environment and expected
acceptance. Parity keeps every frozen row and records 11 aliases to successful
canonical executions (nine HM and two Figure 12); its key contains the complete
source and all configuration/oracle fields except descriptive identity and source
filename. Runtime and module cases never share parity executions. The independent
unit and parity oracles remain separate. The audit lists the 17 implemented
reductions and the stress and boundary cases retained alongside smaller witnesses.

The two graph-unification methods now run as one check: the first 80 canonical
results also supply the identity-renaming comparisons, avoiding 80 repeated
canonical executions while retaining all 320 renamed executions and both graph
reference comparisons. Figure 12's A2 principal-type control owns the exact
choose-id source/type/roundtrip check previously repeated in Core. These changes
reduce Core's method count from 686 to 684; they preserve the underlying graph
inputs, principal-type assertion, Figure 12 labels and independent parity oracle.

The historical [cache-cleanup validation record](https://github.com/mlf-lang/mlf/blob/0704d216b8cf6d887d3737efa30a2eae3c152f0a/docs/test-cache-cleanup.json)
covers unit, packages, backends and cold/warm port execution on the source
snapshot before upstream integration. The warm port control
changed an unrelated inventory file and corrupted one prepared target: 24
targets were reused, the damaged target was rebuilt, and all driver artifacts
were reused while all 25 fixtures executed again. All prepared target bytes
match the cold run and the prior compact-only baseline. Observed cold/warm port
times were 25m 6s and 5m 13s under concurrent host load; these are not a
controlled before/after speed benchmark. Self-host and parity were not rerun.
These results predate the upstream regex additions and do not validate the
combined source tree.
The subsequent [integration record](https://github.com/mlf-lang/mlf/blob/0704d216b8cf6d887d3737efa30a2eae3c152f0a/docs/test-cache-cleanup-integration.json)
records a rebuilt manager and a passing full unit group on upstream `4af369d`,
including regex, both cache regressions, Core and Figure 12. That record predates
this framework integration and does not validate the current merged source tree.

The C files `tests/native/binary_files.c` and `tests/native/host_support.c` provide binary file transport,
environment-name enumeration, and per-process measurements/process groups.
They contain no test assertions. Existing C ABI fixtures retain their low-level
layout, sharing, and root checks. MLF drives every probe mode and checks exit
status, output, error diagnostics, and allocation counts. The process-group
fault fixture injects a redundant `setpgid` failure; MLF verifies successful
execution and complete child cleanup through both transport APIs.

Historical validation on 2026-10-15 passed all six root groups through the native MLF
package manager, with GHC, Cabal, and Python blocked on `PATH`. The blocker log
was empty. Both matrices ran independently for both backends and runtime
layouts; the fresh self-host build reproduced the compiler's LLVM and binary
hashes. The [validation record](https://github.com/mlf-lang/mlf/blob/0704d216b8cf6d887d3737efa30a2eae3c152f0a/docs/native-tests-validation.json) records
the source manifest, artifact hashes, coverage totals, and local log paths.

After retiring the Haskell compiler and old harnesses, the 2026-10-19
[complete native validation](https://github.com/mlf-lang/mlf/blob/0704d216b8cf6d887d3737efa30a2eae3c152f0a/docs/native-only-validation.json) passed all six
groups with a fresh two-generation native build and `--locked test`. Both full
matrices and the self-host fixed point passed; the forbidden-tool log was
empty. All 72 benchmark pins and the archived measurements remain unchanged.
That record precedes the crate migration and does not validate its changes;
the [crate migration ledger](../docs/crate-migration.md) records separate acceptance.

The 2026-10-20 [crate validation](https://github.com/mlf-lang/mlf/blob/0704d216b8cf6d887d3737efa30a2eae3c152f0a/docs/crate-validation.json) completes all six
native groups against the immutable R11 source and recorded PGO compiler. Both
backend/port layouts pass, and a fresh source self-host reproduces complete LLVM
and native bytes using the same profile. Each group has a successful actual outer
exit and a complete native report; R2's interrupted controller remains historical.
Every test process reran. Self-host and performance builds used fresh empty
directories. The final isolated builds and all nine native workload gates pass.

Future validation must rerun every group against fresh source/tool snapshots.
`--type` and individual module compilation are development checks, not
substitutes for executing the assertions and backend coverage audits. The full
root run uses `./mlfpkg --timeout 21600 test`; individual fixture limits remain
unchanged.

One representation-specific assertion is adapted explicitly: Haskell graph IDs
use bounded machine `Int`, while the MLF graph uses arbitrary-precision `Int`.
The former overflow fixture therefore checks exact allocation across the same
word boundary in MLF. It preserves the three-copy budget and the original
last-representable-ID case, and validates the expanded graph on both sides of
the boundary. Native array size/index overflow remains covered by the C ST ABI
probes.

The source-position assertion checks `original.emlf:2:12:` in the native parser's
diagnostic format. This preserves the original line 2, column 12 check and also
checks the filename; the Haskell parser renders those coordinates in prose.

Native MLF strings contain Unicode scalars, so a surrogate cannot be constructed
as a host string. The forged-surrogate regression injects the same escaped
literal into the serialized target and sends it to both drivers. Both reject it
before encoding, with no console events; the normal status, trace and execution
coverage checks still apply.

The [matrix cleanup](../docs/test-matrix-cleanup.md) records the deliberate removal
of compiler-scale outer interpretation, exact empty-input deduplication and
small semantic matrices with separate scale regressions. The compact-GC layout,
all 25 port fixtures and all 599 differential backend rows remain.

## Dynamic process scopes

The reusable supervisor has a separate native lifecycle suite at
`tests/native/process_supervisor_tests.c`. Build it with the same strict C flags
as the runner fixtures, linking `runtime/mlf_process_supervisor.c`, then run
`process-supervisor-tests FIXTURE SCRATCH`,
where FIXTURE is the existing `build-runner-fixture`. Required pre-merge Linux
and Windows CI runs both suites; `main` pushes and non-Windows-only manual CI
also run them on macOS. The 22 static protocol checks remain unchanged.

See [Async.Process](../docs/async-process.md) for semantics and limits,
`tests/async-process` for interpreter/native API parity, and
[the typed completion gate](../docs/async-typed-completion-gate.md) for separate
compile-positive, compile-negative, and live representation evidence. A type
signature fixture alone is not a mutable-cell or scheduler correctness proof.

## Typed completions and cooperative tasks

`tests/native/completion_cell_tests.c` and
`tests/native/async_completion_primitives.c` exercise traced completion storage,
ordinary IO-driver dispatch, quotas, cancellation, timers and forced collection.
The required Linux native job and Windows runtime job execute both. `main`
pushes and non-Windows-only manual CI additionally execute the same native
probes on macOS.

On ordinary PRs, the Linux `async-language` job is skipped by default (see
[CI policy](../docs/ci.md)). When parity is selected (via `ci:async-parity`, `ci:full`,
merge queue, `main` push, or non-Windows-only manual CI), CI builds the
checkout's GHC-hosted `.mlf-build/async-ghc/bin/emlf` and `mlfpkg` via
`tools/shared/prepare_async_ghc.py` alongside a separately C-compiled
`mlf-build-runner`, then executes these fail-closed parity harnesses
(`scripts/bootstrap-async.sh` remains available separately for local bootstrap
workflows):

- `EMLF=/path/to/emlf tests/fixtures/async-completion/check.sh`: six source,
  checked-target and native fixtures; nine source rejections; seven independent
  target rejections through checking, interpreter and LLVM entrypoints.
- `tools/release/test-async-process.sh /path/to/emlf OUTPUT`: 13 process
  contracts, panic cleanup and opaque-handle rejections.
- `tools/release/test-async-task.sh /path/to/emlf OUTPUT`: 31 runtime contracts
  (including six explicitly white-box scheduler cases), five source rejections
  and the inferred type of an unsigned task expression. Includes
  jobs=1/jobs=4 dynamic dependency/artifact equivalence and
  ordered guards selecting a spawned task and its awaited result.
- `tools/release/test-async-package.sh /path/to/emlf /path/to/matching-mlfpkg OUTPUT`:
  a fresh checked-crate consumer, two literal native executions with exact
  cache replay, six opaque-constructor rejections and one mixed-fiber rejection
  through the compiled library interfaces. The matching manager's adjacent
  protocol-1 build runner is required.

`main` pushes and non-Windows-only manual CI also run the same setup and all
four gates on macOS. Each
records exact source/compiler hashes, observations and completion status.
A seed-only type surrogate is not a passing execution result. See
[Async.Task](../docs/async-task.md) for public semantics and remaining limits.

The hosted `shared-frontend` executable accepts file paths as positional arguments
to parse a source corpus. It reports the first failing file and exits with status 1.
Run `.mlf-build/shared-ghc/bin/shared-frontend --list` to discover the
independently selectable frontend, formatter, and native semantics checks.

## Focused ordinary recursion inference

The direct shared-frontend runner accepts `--recursive-inference` to run the
unsigned-recursion source and frozen-target checks without the native campaign.
Its accepted cases prescribe types independently, check the original and
serialized xMLF with both checkers, and compare erasure. It also covers shared
recursive rejection constraints, whole-group bounded evidence projection,
environment capture and malformed recursive target bindings.

The new `recursive exports preserve scoped identities and independent copies`
Core case tests graph export ownership, outer frontiers, nested bounds/kinds,
copy provenance and scaffold-order invariance. The initial core milestone inventory was
740 cases. The two former unsigned/mixed-signature rejection programs are now
positive cases; recursive existential signatures and actual type errors remain
negative tests. Existing oracle implementations are unchanged.

The same mode now exercises finite lexical dictionary-demand planning and
inferred qualified recursion: 53 independently prescribed source cases, eight
planner groups, and malformed recursive/dictionary-scope targets. Coverage
includes local dictionary abstraction, mixed signatures, generic instances,
first-class recursive values, multiple class parameters, higher kinds, captured
environment variables, and transitive module-instance visibility. Both the
current and frozen target checkers remain unchanged.

The former cross-module unsigned-signature rejection retains its exact divergent
source as a type-only `XBot` positive in both module and separately linked crate
checks. It never enters the runtime program inventory. The subsequent qualified cross-module fixture adds two checks, bringing the
earlier reviewed Core inventory to 742 cases; the separately reviewed canonical
cutover above brought the inventory to 746. Registering the ordered instance-overlap
diagnostic and `#589` Phase S2-A's narrowing of `core/guards` to 41 checks left
the inventory at 747 total Core checks (734 named Core actions plus 13
`core/substring-adapter` checks); `#584` M2-B then added 10 surface/do checks
(`core/surface-syntax` +7, `core/do-notation` +3). M1-A added 14 kind checks,
M1-B added 15 constrained method checks and M4-B added 141 deriving checks
(100 typeclass and 41 crate checks)
for a current total of 928 (915 named Core actions plus 13 `core/substring-adapter` checks).
`tests/recursive-inference/RecursiveInventoryDiscovery.emlf` checks actual
retained test lists against registry/catalog labels and partition totals without
executing native or other test actions.

These focused tests do not constitute full native qualification. Inferred
contexts retain distinct origin slots rather than claiming minimal contexts or
unrestricted polymorphic-recursion inference. See
`docs/inference/Unsigned-Recursion-Implementation-Plan.md` and
`docs/inference/Qualified-Recursion-Implementation-Plan.md`.

The shared-host controls also run `python3 tests/shared-host/test-digest.py`.
It compares file digests against Python hashlib across SHA padding and 64 KiB
read boundaries, binary data and filesystem errors, for both the selected host
implementation and a forced portable implementation. On macOS the selected
implementation uses CommonCrypto from the system library; other platforms retain
the portable SHA-256 implementation.

## Workflow policy controls

The workflow policy controls parse GitHub Actions YAML and execute shell routing
with recording tools. Install their small, test-only parser dependency before
running `tools/release/check.sh` or those controls directly:

```sh
python3 -m venv .mlf-build/workflow-tests
.mlf-build/workflow-tests/bin/python -m pip install -r tools/testing/requirements.txt
PATH="$PWD/.mlf-build/workflow-tests/bin:$PATH" tools/release/check.sh
```

CI installs the pinned dependency in an isolated environment in each metadata or
packaging job that runs the release checks. Tests never install dependencies or
access the network themselves. Actionlint continues to check the complete Actions
schema; behavioral controls check routing, command arguments, failure handling
and retained evidence. Display names, YAML key order and scalar presentation are
not assertions.

## Comparing suite migrations

The framework cutover used baseline `720dd649627fbf8b19c7447493a4fdf6fd05eb39`.
Its Phase 1 handoff recorded implementation and static inspection. To close
a comparison, retain the baseline and candidate revisions, exact commands,
producer, platform, flags, selection and cache state for each affected suite.
Use separate build directories. The [archive index](../docs/testing-history-retirement.md#reconciliation-and-migration-records)
links the original mapping and commands for all 15 areas.

From the checkout root, list the current external suites with
`python3 -B tools/testing/run.py --list`. Use
`python3 -B tools/testing/run.py SUITE --report REPORT -- [producer arguments]`
to retain the results of a run. The root package targets and their contracts
are listed above. The old `benchmark-predecessor-main` and
`benchmark-predecessor-declid` commands belong to the historical comparisons.
Current benchmark input checks run with
`python3 -B tools/testing/run.py benchmark-migration-contract`.

| Area | What to compare on the two revisions |
| --- | --- |
| TupleList | Ordered IDs, grouped arities, exact selection, shared type/runtime compilation and the interpreter/LLVM fixture. |
| Core | Each partition and the full union, aliases and generated-loop multiplicities, continuation after failure and partial evidence after interruption. |
| Figure 12 | Paper labels, shared expressions, independent type or rejection, and the row identified by a wrong expectation. |
| Parity corpus | All prescribed inputs and runtime rows, independently checked targets and both backend results. Exercise a missing row and an interrupted batch. |
| Backends | Each fixture and backend coordinate, exit status, IO events, remaining input and diagnostics. Keep both results when only one backend fails. |
| Port | Every fixture's reference output and checked target. Change a producer input to verify invalidation and count cold and warm preparations and links. |
| Regex and libraries | Regex outputs and rejections, int-set inputs, full and exact selection, and a deliberately failing expectation. |
| Framework and process | Assertion failure, crash, timeout, stale or missing reports, cleanup failure and real descendant joins. |
| Harness | Family membership, selected and full scope, invalid evidence, fixture construction and helper starts. |
| Package integration and distribution | Resolver errors, cold and warm cache transitions, concurrent writers and damaged releases in independent roots. |
| Self-host and bootstrap | Fresh stages on supported seed routes, producer and artifact identities, fixed points and rejection of a mismatched stage. |
| Direct language and smoke | Actual profile selection, source rejection, malformed target, host-specific failure and time to first failure. |
| Native runtime and async | Required platforms, traces, signals, cancellation, interruption and cleanup in real processes. |
| Tooling, platform and release | Actual platform rehearsals, failed command status, missing output, truncated reports, installation and relocation. |
| Benchmarks and performance gates | Original workloads, raw samples, optimization flags and thresholds. Exercise incorrect output and a failing threshold. |

Compare discovery with the IDs actually executed. Preserve the independent
oracle, expected bytes and failure phase, fixture provenance, and ordered steps
for stateful cases. When replacing a source-shape assertion, exercise both a
behavior-preserving edit and a defect that the replacement must detect. Retain
raw reports, partial results and cleanup outcomes. Mark missing platform runs
or outstanding comparisons explicitly.

For timing comparisons, hold inputs, toolchain, parallelism and cache policy
constant. Separate cold and warm runs, setup and execution, compilation counts
and process launches. Repeat noisy samples and report their spread. Record
total runner-minutes separately from elapsed time to the last required check.
Use the [application benchmark contract](../tools/bench/MIGRATION-VALIDATION.md)
and [compiler-shapes guide](../tools/performance/compiler-shapes/README.md)
for their respective workloads.

Use the [CI profiles](../docs/ci.md) for routine GHC O0 semantics and focused
O2 controls. Native self-host, platform and release claims require their own
execution receipts. Use the [native qualification and SDK commands](../docs/releases.md#replaying-native-qualification-and-sdk-smoke)
for a release comparison and the [contributor checks](../CONTRIBUTING.md) for local validation.

The `native-iteration` adapter checks ordinary higher-order folds, concrete
and custom monads, demand, effect order, and retained values across collections
at the requested native optimization level. The Linux stack probe, Windows
commands and historical ClassDemand fixture are documented in the
[native stack controls](../tools/performance/native-stack/README.md).
