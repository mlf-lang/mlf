# Int64 Patricia collection qualification

The compiler now uses a lazy IntMap Patricia tree and a bitmap-leaf IntSet,
ported from `containers-0.8.1`. `provenance.json` pins the downloaded archive and
upstream sources; the complete BSD attribution is in
`tools/release/licenses/containers-0.8.1.txt`. Cached cardinalities retain
constant-time `size` and support rank/select without a second tree. Signed enumeration,
left/right union bias, and lazy map payloads are part of the contract.

This is also an explicit public representation migration. The former balanced
`Map Int` tree is no longer the physical representation of IntMap or IntSet.
The tests do not describe the old BST shape contract as unchanged.

## Retained independent controls

`run_suite.py` (`patricia-controls`) dispatches all nine GHC-hosted and native
Patricia control stages under a unified receipt, while `python-patricia`
discovers and runs all Python unit controls in this directory.

### Local selection by purpose

Use `--purpose` after the framework separator to filter by the contract under
test. The same selector applies to discovery and execution. For example, to
list the library checks and then run only the two host collection checks
against an authenticated producer from this checkout, use

```sh
python3 -B tools/testing/run.py patricia-controls --list -- --purpose library
python3 -B tools/testing/run.py patricia-controls -- --purpose library --suite focused \
  --producer .mlf-build/shared-ghc --output .mlf-build/patricia-library-focused
```

Choose a fresh output directory for each run.

| Purpose | Checks |
| --- | --- |
| `library` | Focused map/set models and the GHC and native collection probes |
| `compiler` | Focused compiler controls at O0 and O2 and compiler source type checking |
| `integration` | Graph routing, index design, P1–P3, graph, validation, builtin, fingerprint and file stages |

Each ID has one primary purpose. Mixed integration stages stay together.
The purpose describes what the test checks. A compiler change can also
affect the native library probes. Keep the full suite for shared inputs,
uncertain dependencies and CI qualification.

An explicit stage must contain checks for the requested purpose. An exact
ID must also belong to that selection. File checks retain the builtin
prerequisite. The suite receipt records each check's purpose and marks
filtered runs as `partial`, even when all selected checks pass. Omitting
all selectors retains the full inventory for the chosen native mode.

### Compilation and timing

The focused programs share GHC dependencies within one fresh output
directory per optimization level. Each program declares `Main`, so the
runner removes the previous entry point's object and interface before
the next build. Each binary runs separately with its own exact expected
output and empty stderr. The focused receipt records build plus execution
time per check in `command_seconds`. Shared compilation time is charged to
the first program that needs it.

`--ghc-jobs` accepts 1 (the default), 2 or 4 total worker slots. CI uses four.
When `--ghc-jobs 1` or only a single stage is selected, `run_suite.py` runs
serially (and a single `focused` or `design` stage retains the full `--ghc-jobs`
GHC worker count). When `--ghc-jobs > 1` across multiple stages, `run_suite.py`
acquires `.mlf-build/.reproduction.lock` once at the suite level and schedules
disjoint stages concurrently within the `--ghc-jobs` slot budget (`design` and
`focused` take 2 slots / `-j2` at budget 4 or 1 slot / `-j1` at budget 2; the
remaining single-core stages take 1 slot each, preserving `builtin -> files`).
Design keeps separate fresh O0, O2 and O2-narrow builds.

### Independent checks

`run_controls.py` checks both optimization levels against independent
`Data.IntMap`/`Data.IntSet` models and an independent bit/routing model. The
kind-routing controls include malformed five-node prefix trees which would
have passed a sorted-leaf check while routing lookups incorrectly.

`run_integrated.py` authenticates an ordinary producer and copies its objects.
Only test modules are compiled; existing production objects must remain
byte-identical. Select `p123`, `graph`, `validation`, or `builtin`.
`--source` identifies the producer's authenticated source snapshot, including
its current private session implementation. Test controls come from this
checkout and are recorded separately in the receipt.

The maintained Haskell controls are direct sources in `controls/`. They already
express the current Int64 ABI and Patricia representation; the runner copies
and compiles them without rewriting types, import lists, labels, or assertion
bodies. Unchanged controls in other performance directories are reused in
place. Ordinary control edits require no fixed SHA update. Receipts record
all control inputs before execution and verify them again afterwards.

The [oracle notes](oracles/README.md) identify the reference algorithms and
the maintained collection models used by the integrated suites.

Private graph checks still need a test-only view of the current
`Bootstrap.CrateSession`. The small header lexer changes its module name and
removes the export restriction, preserving every body byte. Export order,
comments, and whitespace are accepted. The same helper serves the retained C3
checks; actual public-export rejection tests continue to compile against the
ordinary production interfaces.

Historical adapters, `legacy-controls-pins.json`, and source migration manifests
have been retired from the current tree. Their exact sources and old reports
remain available in Git at `496dcae024cae1a93096d9bdb9d6b93e57359dc0` (including
the earlier `171717ad5bd025ee977d4ca9fd8f93abcbc68612` preparation). Routine
controls use the direct fixtures and the actual validation and binary-writer
executions below. They do not replay source projections or inverse diff ledgers.

Map maintenance uses the existing `map-policy` framework entry. That suite
checks contents, balance, cached counts, demand/error order, and the intentional
step-21 shape difference from the old Map. The obsolete integrated `map-balance`
group required the entire current 400-step trace to keep the historical tree
shape and has been retired. Its original runner and source-migration proof
can be inspected in Git at `496dcae024cae1a93096d9bdb9d6b93e57359dc0`.

All retained finite rows remain, including oversized literals which wrap under
Int64 and can duplicate other rows. This does not claim the former arbitrary
precision arithmetic contract.

The graph controls use `Data.Map.Lazy` and `Data.Set` with full-width `Int64`
keys. `OracleTypes.hs` checks finite Patricia spines with `Data.Bits`, reads
their entries and independently encodes the model's results into graph fields.
It also supplies a balanced-tree view for graph algorithms that consume ranks
and ordered projections. All conversions preserve lazy map values.
Wide identity layouts use 2^60 instead of 10^40/10^30, with unchanged injective
relationships, success/rejection expectations, and test count. The 216
heteroinput cases retain all permutations and authored outcomes. Their wide-ID
label and coordinate are explicitly migrated; actual output is not normalized
back into the historical label.

The C4 transaction boundary now checks independent Patricia invariants instead
of the nine historical BST representation probes. All remaining transaction,
public trace, demand, first-error, rollback and private-export cases remain.
The validation suite compares the functional compiler and constraint model with
the session entries. It retains the 20 authored programs, raw solver and
skeleton-demand probes, three malformed graphs, four partial-value orders and
three private-export rejections.

The P3 gate exposed an Int64 boundary bug: composing an encoding with a large
positive seed can differ from the original recurrence because multiplication
wraps before the first remainder. `appendDatatypeEncoding` now admits only
canonical residues to composition. P3 checks the current source key, pooled
datatype fingerprints and the 12 signed seed cases against independent
expectations. Its binary raw-object cases round-trip equal and different
header/body datatype lists, with and without class and instance metadata.

P2 compares the current scalar and block fingerprints against a two-residue
reference using fixed digests, Unicode and block boundaries, signed seeds, and
deterministic generated strings. The binary writer tests exercise publication,
corrupt files, and both supported text and binary reads. The separate summary
controls compare serialized text and pooled chunk digests to the same reference.

`run_fingerprint.py` directly compiles `controls/fingerprint/Oracle.hs`,
`Probe.hs`, and `Tests.hs`, with authored stdout/stderr expectations beside
them. Its explicit Python runners preserve both O0/O2 host builds and the
actual Separate proof without editing a historical Python driver's AST or
rewriting Haskell source at runtime. Both Probe and actual Separate workers
must contain direct Int64 arithmetic, with zero retired Integer-narrowing-rule
firings. The independent `Data.Int.Int64` oracle and 30 full-width pairs per
optimization level remain. The noncanonical divergence seed is -1 because the
old 2^1024 value wraps to zero; unmatched Core must use signed Int64 primitive
operations without the fusion call.

`run_file_controls.py` retains all nine authored file cases and their frozen
handwritten status/type/error expectations. The live gate compiles only the
public file session. The pre-retirement,
independently authenticated C4 reference is stored as bounded compressed
semantic JSON in `fixtures/c4-file-semantics.json.gz`, not as an artifact
accepted by the current compiler. It was captured from revision
`d9b7b26e84f5a115b787e3f9c9509c178a47cfd2` using GHC 9.14.1 -O0, the original
`FileControls` route and a real public checked link. SHA-256 receipts in the
snapshot name the original fixture, reader, producer, and original positive
interface/object/linked bytes. Those old packets are not read or generated
by the live gate. To reproduce the snapshot, run the original entry on the
authored cases with an authenticated producer from the pinned revision, decode
its interface and fragment tree with the independent reader there, and retain
its publicly linked schema-6 XTerm. Only physical dependency paths and the
reference object checksum are removed from the interface comparison; the
actual current wire checksum, pinned builtin path, complete dependency bytes,
and dependency association are checked separately. For the sole builtin
dependency, v14/MLFCI-7 maps the frozen export fingerprint `2068103862-2055615327`
to `1865185170-1779423665` (and empty 6-field `FrontendMetadata` to 7 fields).
The comparison still requires that exact fingerprint. The frozen Query_ labels
are reference data; only current v3 group owners are accepted in live results.

Keep complete ordered parameter, owner, used-reference and datatype inventories,
all original fragment bodies and complete linked terms. An independent closure
over the compared used-reference inventories selects entry-reachable outer
declarations, validating ownership and preserving all selected RHSs and lexical
binding. Missing live groups, retained unreachable groups, owner swaps and
local-shadow changes are still negative controls. This finite C4 oracle is not
a model of the full linker's support roots. Narrow representation allowances
remain external type alpha-renaming, all-Star datatype spelling, and
capture-safe linked identity renaming.

The current public reader, linker, checker, and returned `Open.audit` fragments
are exercised, and fresh/fresh, warm-cache and audited-rebuild paths must emit
byte-identical current pairs. Three genuinely corrupt current objects exercise
receipt checking, independent used-reference rejection, and an interface pin
that disagrees with unchanged object bytes. Exact full diagnostics and case IDs
are unchanged. Source paths in the reference use named placeholders; each
one is resolved to that case's exact path, including the missing source. The
receipts pin the snapshot, source and independent reader plus toolchain
artifacts. Dependency view checks keep the exact
additional Prelude identities 132–157, and own/linked views use 0–131.

## Performance

Correctness runs and instrumentation are not performance samples. A/B timing
uses the existing `process-spawn/compare.py`, a fixed fresh workload, raw-byte
reference checks, and a schedule frozen before sampling. Successful finite
controls alone do not imply a speedup. Sparse lookup and sorted construction
can regress even when a compiler task improves; retain those observations.

## Allocation and index interfaces

`ClassDemand.Universe` now owns a checked `nextSlot` counter. Slot allocation
does not derive identities from container cardinality, and repeated transitions
do not consume identities. The added constructor field is an explicit internal
API change; dense plans retain their previous identities and observations.

`Bootstrap.IntRank` owns rank/select and exposes immutable map/set index views.
Solver and CrateSession share these views without enumerating or copying trees.
The collection entry points delegate for compatibility. Per-node cardinalities
remain because the public constant-time `size` contract also needs them; this
refactor does not claim a smaller ordinary-tree representation.

Interpreter ST/async stores, datatype pool indexes, identity inventories and
renaming tables use the shared Patricia collections. Name-keyed collections
retain their comparison and payload-demand semantics. The GHC IntTable primitive
uses containers IntMap when machine Int can represent every Int64 key, and a
lossless generic fallback on narrower hosts. Writes preserve key-before-value
demand and failed-write behavior.

Run `run_design_controls.py --reference-producer PRODUCER --reference-source SOURCE
--output FRESH_DIRECTORY` before the ordinary installation build. It checks all
shared modules, O0/O2, the narrower-host fallback, 150 planner state and diagnostic cases and
529 identity-inventory cases, plus signed rank/select and demand probes.
The planner checks derive the complete slot and transition tables, node sets
and update count from two successive uses in the shared frame fixture.
They check invalid inputs against their first diagnostic. The shared
`MLF.Tests.ClassDemand` suite also exercises the general solver.
The visitor collects identifiers in `Data.Set Int64` and compares their
signed enumeration and exception behavior to the compiler's inventory.
The runner rejects a stale canonical builtin source identity before compiling;
the normal installation subsequently verifies exact fresh regeneration. These
controls also run in the existing bounded Int64/Patricia CI step.
The fallback test selects that code path; it does not emulate a 32-bit ABI.
Full retained graph/P1/P2/P3/file/native controls and fresh compiler-task raw-byte
checks remain required. Small ordinary A/B screens qualify this design change;
they do not establish an isolated data-structure speedup.

The 2026-10-31 design qualification (archived in Git history) passed the
retained controls, twelve installed direct commands, and the fresh 711/0
compiler task with independent raw-byte equality. The three compiled paths
also exercise 35 explicit rank-view checks, including lazy payloads. The
historical source-admission and `index-design-migration.json` proofs are
archived in Git at `496dcae024cae1a93096d9bdb9d6b93e57359dc0`; they are not
current qualification gates. The retained result file records that dated run.

The fixed ABBA/BAAB screen has eight ordinary legs. Geometric wall times were
47.598 seconds for the previous installed compiler and 47.641 seconds for this
candidate (B/A 1.000897, descriptively 0.090% slower). This supports retaining
the design change under its screening rule, but supplies no speedup or
statistical noninferiority claim. No extra samples were added.
