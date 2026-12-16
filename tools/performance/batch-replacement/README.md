# Restricted batched let substitution

A restricted owned optimizer records already-fresh-copied substitutions while unwinding contiguous nonrecursive lets and materializes the body once at a boundary. The checked standalone and fixed-library LLVM entry points use it; the public raw optimizer remains unchanged.

## Historical adoption (2026-11-01)

**Accepted under the user-updated rule of 2026-11-01: structural improvements require measured gain strictly greater than zero, not at least 5%.** Both required 2048-point whole-compilation gains, 3.14% and 5.07%, are positive; correctness, mechanism qualification and the existing regression guards passed. The [current project rule](../../../docs/performance/optimization-workflow-research.md) applies to subsequent structural optimizations as well.

The fixed discovery window originally required both gains to be at least 5% and did not pass that historical rule. Its samples, frozen protocol and original analysis remain unchanged; `current_acceptance` in the result/qualification records separately applies the new user decision to the existing measurements. No confirmation window or additional performance samples were run. Positive point estimates meet the engineering threshold; they do not establish statistical significance or a stable, portable speedup.

`analyze.py` applies the strict-positive rule to new frozen plans: both
unrounded ratios must have `B/A < 1`; the guard threshold is unchanged.
Pin that analyzer for new plans. For the original discovery window use
[the archived v1 analyzer](https://github.com/mlf-lang/mlf/blob/3c1e7bccf0ae1e313c003d49eb139ac7ba3476d5/tools/performance/batch-replacement/analyze-v1.py)
with its matching plan, not the current threshold. Its SHA-256 is still
recorded in `results-20261101.json` under `discovery.analyzer_sha256`.

## Algorithm and obligations

Admission requires a normalized syntactic lambda with the existing bounded `smallValue` property, one to three free uses, and a scoped sufficient witness that legacy common-call specialization would reject. The 2026-11-15 extension also recognizes a locally bound first argument that is absent from the root free-name inventory; binder identities, not hint strings, establish that scope. Copies execute at the original inner-to-outer decision points. A separate `PendingBody` stores the original skeleton, identity-keyed queues of already-copied replacements, exact root counts capped at four, and sufficient negative-call witnesses. It never presents stale child indices as current.

Each occurrence receives its own fresh copy, at the same original inner-to-outer decision point. Materialization consumes queues in the legacy depth-first occurrence order. Four or more uses take the original fallback. Independent exact-term, fresh-order, scope, demand and interpreted controls cover both admitted multiplicities and fallback cases.

The checked entry also summarizes pure iterator lambdas. It combines finite application counts and folds only literal Int64 add/subtract callbacks and Boolean negation, preserving wrapping arithmetic and demand. Unknown callbacks, effects, recursive bindings and overflowing counts retain the ordinary optimizer. The raw public optimizer remains unchanged. Current performance qualification is the separate polymorphic-chain study; its requirement to beat GHC in both elapsed time and growth slope supersedes the historical positive-gain rule for this task.

Each outer RHS is out of scope of eliminated inner binders; globally unique binder identities make recursive map expansion acyclic and capture-free. Materialization performs no Fresh operation or beta reduction. A missing witness or unsupported let first flushes the body, then uses the original rewrite logic. Existing nonvariable-argument witnesses survive leaf substitution; incomplete witness discovery only falls back. This is an output-sensitive improvement for admitted batches; map lookups/updates, use-index construction and fallback still have costs. It is not a claim that all compiler work is linear.

## Fixed ordinary discovery

Baseline is accepted `7bf7ac6d`; its complete source was frozen and built once independently. Both ordinary producers use GHC 9.14.1 O2 with the existing demand flags. Each workload has one predeclared ABBA/BAAB block, two samples per side. All 16 builds use the standard compiler-shapes worker, serial ordinary Clang O2, fresh target inference, fixed dependencies, exact checked-byte references and three closed-form executable-output checks. Both 2048 chain cases have 2051 fresh / 0 reused groups per run.

Values are descriptive geometric times; no confidence interval or portability claim.

| Input | Baseline seconds | Candidate seconds | Whole-run reduction | Checked-to-LLVM median A / B seconds |
|---|---:|---:|---:|---:|
| dependency_chain-2048 | 18.990 | 18.393 | 3.14% | 7.744 / 7.105 |
| flat_functions-512 | 3.843 | 3.837 | 0.16% | 0.764 / 0.778 |
| inferred_chain-2048 | 20.000 | 18.987 | 5.07% | 7.773 / 7.153 |
| higher_order_chain-128 | 0.937 | 0.983 | -4.92% | 0.455 / 0.481 |

The two non-chain guard cells were added before the first sample because full witness scans and materialization may penalize sparse admissions or repeated fallback. Neither triggered the predefined regression rule (slower by both more than 5% and more than 0.1 second). That limited screen does not prove absence of regressions elsewhere.

## Historical mechanism evidence (2026-11-01)

The [instrumentation wrapper](https://github.com/mlf-lang/mlf/blob/3c1e7bccf0ae1e313c003d49eb139ac7ba3476d5/tools/performance/batch-replacement/mechanism.py)
adapted the [pinned traversal diagnostic](https://github.com/mlf-lang/mlf/tree/3c1e7bccf0ae1e313c003d49eb139ac7ba3476d5/tools/performance/inline-traversals).
It ran against historical sources and checked artifacts, not the current
compiler. The twelve selectable checks below use the separate `run.py`
entry point and do not load this wrapper.

Both chain families gave the following demanded diagnostic events. All eight diagnostic LLVM outputs exactly matched ordinary baseline LLVM bytes.

| Generated functions | Admitted replacements | Nonempty batches | Materialization visits | Negative-witness visits | Remaining common-call visits | Remaining substitution visits |
|---:|---:|---:|---:|---:|---:|---:|
| 32 | 32 | 2: 1 + 31 | 292 | 706 | 133 | 6197 |
| 128 | 128 | 2: 1 + 127 | 1060 | 1474 | 133 | 6197 |
| 512 | 512 | 2: 1 + 511 | 4132 | 4546 | 133 | 6197 |
| 2048 | 2048 | 2: 1 + 2047 | 16420 | 16834 | 133 | 6197 |

At 2048 the prior diagnostic recorded 4,210,819 common-call visits, 6,321,202 substitution visits and 4,209,568 substitution parent rebuilds. The candidate has 133, 6,197 and 2,978 respectively. In this measured shape, materialization visits are `8N + 36` and witness visits `8N + 450`; the base skeleton contributes 42 visits. Remaining full pipeline work is outside this conclusion.

These counters come from private reversible instrumentation with CSE/full-laziness disabled. They count demanded source paths, not physical allocations or ordinary CPU time. Overlapping counters must not be summed as a time breakdown. Exact LLVM equality establishes output equality for these inputs, not identical demand across all possible partial values.

## Correctness and reproduction

The original O0 and O2 private controls compared the full frozen 7bf7ac6d optimizer with the candidate: exact trees, hints, Fresh seeds, independently recomputed per-node counts, witness implication, batches of sizes 2/16/128, explicit inner-before-outer numbering, fallback, public raw partial values and IO behavior. There are 400 generated inputs (ten shape templates at forty IDs/literals) and 18 authored IO source inputs. The witness success control establishes nonvacuity; it is not a mutation-sensitivity experiment.

The O2 driver initially failed before compiling because GHC needed local copied dependency interfaces. The failed attempt remains archived. The corrected O2 run completed twice before the runner was simplified to one execution; O0 ran once. Exact earlier runner snapshots match their receipt hashes, and production sources did not change between these qualifications.

The builtin preparation closure is unchanged, so no builtin regeneration was needed. The source admission is an additive three-owner layer after the existing sparse-contracts layer; all prior manifests and oracles remain pinned. Both checked LLVM callsites are included. The locked source snapshot was refreshed.

Raw evidence is under `.mlf-build/batch-replacement-20261101/`: `controls-o0-01`, `controls-o2-02`, `mechanism-01`, `baseline-producer`, `producer`, `discovery`, and their receipts. [Summary data](results-20261101.json) retains individual ordinary times, stage medians, diagnostic counters and source identities. `protocol.md` beside the raw evidence preserves the unexecuted confirmation schedule as well as the closed discovery rules.

Focused CI reproduction against an ordinary producer:

```sh
python3 -B tools/performance/batch-replacement/run.py \
  --producer .mlf-build/shared-ghc \
  --output .mlf-build/batch-replacement-20261101/ci-controls
```

The current suite retains the same 12 selectable case IDs. For the 400 generated
terms, the expected one-pass, optimized-work and final trees come from ten
fixture shapes. Chain fixtures assign each copy its binder ID from the let
depth and occurrence position. The unsupported, common-call and four handwritten
IO terms have explicit residual trees. These checks compare constructor shape,
all binder/use IDs and display hints, and both Fresh results. The use-count
scan, ordered-call witness model, partial-value checks and interpreter exercise
their respective contracts directly.

Only the 18 IO programs compiled from source have a dynamic expected tree.
Their inputs include the current frontend's generated bindings. The
`exact-pass-optimize-seeds` case compares those inputs with the checked-in
`7bf7ac6d` reference. A full run includes that comparison. Selecting any of
the other eleven cases omits the historical module from the build and receipt.
Neither mode needs Git history. The historical discovery, instrumentation and
native IO reproduction keep their own inputs and measurements.

Both current optimizer entry points share the higher-order specialization pass.
In a mutation that ran `specializeVisit` and discarded its result, all 18 work
seeds still matched the reference. For `ground-string-sharing`, both programs
printed `10` twice. Comparing the trees exposed the missing recursive worker
where the mutated optimizer had kept an ordinary application.

## Integration qualification and decision

The final ordinary producer passed retained P1–P3, graph, Map-balance, validation, builtin, fixed native-library, standalone native-container, fingerprint, direct-entry and lazy-IO suites. The fixed-library gate covers O0/O2 native execution. All 18 IO source cases emitted through the checked owned optimizer and passed native execution; the fixture's direct interpreted optimized-erased leg still deliberately uses the legacy public optimizer. The actual `mlfpkg --locked plan` and manifest snapshot check passed. CI policy and its 34 mutation controls passed; the new frozen-optimizer suite is included in O2 CI.

The first native-IO attempt passed host semantics/emission, then failed C runtime compilation because the macOS GMP header path was missing. The failure and exact earlier wrapper are retained. Adding an explicit recorded GMP include path allowed the unchanged tests to complete in a fresh attempt; no compiler or runtime source changed. [Integration receipts and boundaries](integration-20261101.json) record both attempts, not just the successful one.

The current adoption follows the user's positive-gain rule and values the verified structural removal and scoped ordinary observations. The old discovery outcome remains historical, and its predeclared confirmation window remains unexecuted. Costs include roughly 200 lines of owned-path implementation, duplicated legacy/owned traversal scaffolding, witness discovery and whole-batch materialization. Sparse admission and unrelated inputs remain potential performance costs; the two ordinary guard cells and authored semantics cases cover only the tested scope. No allocation, disk saving, universal growth-class improvement, installed self-bootstrap or 711-group inference speedup is claimed.
