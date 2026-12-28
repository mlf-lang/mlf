# Typed dependency graphs

An index is a zero-based slot in one typed domain. `Bootstrap.IndexVec`
exports `Index d`, `Builder s d a` and immutable `IndexVec d a`. The `d`
parameter distinguishes declaration, module, package and edge slots. Use
`fromInt` at a boundary and `toInt` when a numeric offset is needed. `get`,
`set` and `at` check `0 <= i < length`, including signed negative and very
large inputs. `indices` and `toList` enumerate insertion order. A
`FixedBuilder` allocates exactly its declared length and omits the growable
header; its typed reads and writes have the same bounds checks and its freeze
has the same snapshot semantics.

A builder contains a shared header with its logical length, capacity and
boxed `STArray`. `push` returns the inserted index. On growth it doubles
capacity, copies the live cells and installs the new storage in that same
header, so aliases see subsequent appends. The last growth saturates at
2⁶⁰ − 1 cells, the existing ST array allocation bound. Invalid lengths,
out-of-range access and append at the bound raise distinct errors. Memory
exhaustion can occur earlier.

The new `freezeSTArray :: STArray s a -> ST s (Int -> a)` primitive takes a
snapshot at action execution. The GHC host copies the boxed array. The native
runtime copies pointers into a GC-scanned closure environment. Both look up a
cell in O(1) and preserve element laziness. The region parameter in `runST`
keeps mutable handles local. Freezing a builder takes O(capacity), and
native/GHC append is amortized O(1). The interpreter captures the current
persistent `IntMap` of cells and its lazy default. Its lookup has the cost of
a trie search. `fromList` uses exact allocation when the input is enumerable.

`IOWorld` is the distinguished state token for arrays used by IO actions.
`stToIO :: ST IOWorld a -> IO a` constructs a lazy IO action; executing it
runs the state action, and its result remains lazy. Repeating the IO action
executes the state action again. World arrays may be shared between IO calls
and callbacks, and snapshots retain their old contents. The rank-2 `runST`
interface still prevents world arrays and local region arrays from crossing
one another. The interpreter stores world cells in traced boxed arrays so
unreachable handles can be collected; local `runST` regions retain their
independent persistent store.

The binary graph reader checks the header and checksum before allocating an
exact-size world builder. Each node's child reads, depth and expanded-work
checks, and final write share one `ST IOWorld` action. Its checked entry is
written directly to the canonical slot. The frozen vector serves graph lookup
and canonical-order checks. Legacy `Value` trees are
materialized on demand, while the low-level `decodeTables` compatibility entry
retains its original caller-supplied layout validation path.

## Production paths

| Path | Representation and ordering |
| --- | --- |
| Declaration SCCs | Module resolution assigns each visible value or method entity a typed declaration ID. Each resolved global expression contains that ID. The SCC builder walks the expression to read its edges. One path-based DFS tracks discovery and closure in an indexed mark table. An edge to an open vertex merges candidate roots. Closing a surviving root emits its whole component in the historical finish order. Roots, outgoing edges and members keep their lexical ordering. Duplicate declarations still fail before SCC construction. Only references to active declarations contribute local SCC edges. |
| Module imports and instance reach | `Bootstrap.Module` uses module IDs for the shared-module cycle check and transitive visibility. All modules in an SCC share one reach set. In dependency-first order each component unions its member IDs with the previously computed sets of its successors. External-only names are leaf vertices. It returns the named owner/reach sets consumed by resolution and crate interfaces. Aliases, source positions, import selectors and instance ownership stay on the source and interface records. |
| Datatypes used by crate queries | `Bootstrap.CrateQuery` indexes validated declarations in lexical order. Each SCC query unions the precomputed reach sets for its observed type names, constructor owners and binding schemes, then reads just those declarations by ID. |
| Persistent query graph | During admission, physical wire IDs share decoded and hash-checked read pairs across owners. Closure validation resolves dependency versions and walks typed ordinals with three DFS colours. An exactly equal, previously admitted canonical generation retains its content address. Publication still verifies the retained payloads. |
| Package DAG and scheduling | `Package.Manifest` builds separate typed tables for packages and modules after validating names and canonical paths. Module discovery retains dependency-first order, including cycles inside a crate. `Package.Scheduler.libraryJobs` takes the closure of selected direct dependencies by ID and emits jobs in the original package order. Worker JSON is name-based and reconstructs the index on read. |

The resolver stores the canonical name for each value or method in its declaration
slot. A top-level reference is a `Bootstrap.Resolved.Global (Index Declaration)`.
An overloaded string pattern stores the method IDs for equality and conversion.
Each binding owns its indexed RHS, and both SCC construction and instance helper
capture read that expression directly. Re-exports and qualified imports retain
the defining entity's ID. A local
binder masks a top-level spelling before an edge can be recorded. Distinct
entities can even share an emitted spelling. An inactive external entity never
adds a local edge, and duplicate emitted names among active declarations still
fail. The source-to-ID association belongs to one resolution of one crate.

Class selectors, dictionary bindings and synthetic entries can appear after
resolution. They receive new slots without moving the source IDs. Class
lowering connects resolved method slots to selectors and adds the generated
evidence dependencies. DFS ordering uses separate lexical ranks. Consumers
that start with generated or independently lowered syntax can still build a
graph from names. The file query driver selects the members of each source SCC
from the indexed declaration table, preserving source order within the group.
Named class lowering, xMLF generation and the artifact writer project the
spellings they consume from the table. Only stable names and digests enter
artifacts and cache keys.

## Renamer Invariants, Identity Domains, and Semantic Preservation

The compiler separates five distinct identity domains and keeps diagnostic display
spellings separate from both transient slots and persistent keys:

- **`DeclId` (`V.Index Declaration`)**: Crate-scoped resolution slot for top-level
  declarations, imported entities, and appended generated selectors, dictionaries,
  and synthetic entries. Persistent artifacts and query caches never key on raw
  `DeclId` integers; they key on stable defining identities (`crate`, `module`,
  `namespace`, `role`, canonical `definitionName`) and deterministic per-group
  ordinals sorted by defining identity.
- **`BinderId` (`V.Index LocalBinder`)**: Expression-root-local lexical term slot
  allocated per declaration RHS, instance method body, or entry expression. Each
  root owns its own slot supply. Lambdas (`SLocalLambda`), sequential lets
  (`SLocalLet`), recursive local groups (`SLocalRec`, pre-allocated across the
  whole group before resolving any RHS), case/equation/as/lazy/annotated patterns
  (`SLocalConstructorPattern`, `SLocalVariablePattern`, `SLocalAsPattern`,
  `SLocalAnnotatedPattern`), quantified/existential parameter annotations, and
  shared-`do` `SSharedBind` continuations all retain local term slots through
  file inference. Two binders can share a spelling while holding distinct slots.
- **Explicit type variables (currently string-keyed)**: Explicit `forall`,
  existential, and class-predicate type variables are currently resolved by name
  (via `Map String Int` during constraint generation and canonical `type:N` depth
  positions in query keys); introducing a dedicated `TyBinderId` domain is
  deferred to a follow-up PR under open issue `#42`.
- **`DefiningScope` (`CandidateEnvironment`, `ScopeOwner`, `SDeclScope`)**:
  Associates a declaration or copied helper with the instance and superclass
  candidates visible at its defining module. A local instance method can
  absorb helpers defined in the same module. Their binders and uses move to
  disjoint local slot ranges and keep their defining `DeclId` and
  `DefiningScope`. Calls to imported helpers remain references, including
  calls reached through a local helper. The provider resolves the evidence
  and checks the imports used by its own body. For example, in the
  `candidateError` case, `Provider.helper` calls `Kernel.minus`. A
  `K Bool` instance visible only in `Client` cannot supply the missing
  evidence. The missing instance is the same, but the diagnostic moves
  from the instance in `Client` to the call in `Provider.helper`.
  The changed closure can also change group membership and ordinary
  checked object bytes.
- **Solver `NodeId` (and `Fresh` name allocation)**: Constraint graph nodes
  belong to an independent solver domain. `Fresh` is a collision-free
  name-allocation mechanism (not a separate semantic identity domain) used where
  desugaring or lowering still emits named bindings.
- **Desugaring and evidence boundaries**: In shared `do`, pattern variables are
  bound only in the continuation; the action, bind method, and failure expression
  resolve in the outer scope. Overloaded string literals resolve `fromString`
  through the primitive facade, and overloaded string patterns carry resolved
  `==` and `fromString` `TermRef`s through pattern matrix lowering; pattern hooks
  (`SIndexedStringPattern` / `SOverloadedStringPattern`) always resolve in the
  outer scope, while pattern binders scope only over the matched branch RHS or
  continuation. Evidence selection and solving happen during
  inference/elaboration rather than parsing or renaming.

**Semantic preservation in indexed resolution and lowering**

These controls exercise parsed `mlf-haskell-v1` and `shared-haskell-v1`
sources as well as directly constructed syntax trees.
See `DeclQueryControls.hs` (including `--p0-audit`), `SeparateCrates.hs`,
`SourceCrates.hs`, `SourceChecks.hs`, and `Graphs.hs`.

- *Lossless internal AST wire tags, exact structural equality, and capture-free named projection*:
  `ArtifactStructure.toSExpr`/`fromSExpr` and `toSPattern`/`fromSPattern` preserve
  all legacy `SExpr` (`VNode 120..140`), `SPattern` (`VNode 150..159`), and
  `.mlfci`/`.mlfco` interface/object tags (`VNode 173, 240..244`) byte-for-byte,
  while adding explicit lossless tags (`VNode 250..275`) for compiler-owned
  helper and AST nodes (`Binder`, `TermRef`, `ScopeOwner`, `CandidateEnvironment`,
  `SLocalLambda`, `SLocalLet`, `SLocalRec`, `SLocalUse`, `SGlobal`, `SDeclScope`,
  `SGivenScope`, `SWantedScope`, `SWantedRefs`, `SBindDictionaries`,
  `SApplyDictionaries`, `SLocalConstructorPattern`, `SLocalVariablePattern`,
  `SLocalAnnotatedPattern`, `SLocalAsPattern`, `SIndexedStringPattern`), rejecting
  negative index slots on decode. `BuiltinPreludeLiteral.sourceExpression` and
  `sourcePattern` emit the same lossless constructors directly (via
  `Bootstrap.Types.indexSlot`). In `SourceEquality`, `eqSExpr`/`eqSInstanceDecl`/
  `eqSProgram`/`eqSourceModule` retain IEEE numeric float equality (`eqDouble`),
  while `eqSExprBits`/`eqPreparedSExprBits`/`eqSInstanceDeclBits`/
  `eqSProgramBits`/`eqSourceModuleBits` perform exact constructor-for-constructor
  structural equality using IEEE bit patterns (`doubleToBits`, distinguishing
  `+0.0` from `-0.0` and matching identical NaN payloads) matching the lossless
  wire representation—eliminating all `$MLF.Given.*` / `$MLF.Lexical.*`
  string-marker projection, guard recognition, and scope-erasure heuristics from
  `Std.hs`, `Classes.hs`, `Separate.hs`, `Desugar.hs`, and `CrateQuery.hs`.
  Scope-owner memo tables across `Dependency.hs`, `CrateQuery.hs`, and
  `Constraint.hs` (plus direct owner comparisons in `Constraint.hs`) use the
  injective three-track `ScopeOwnerTable` (`ModuleScope`, `InstanceScope`,
  `GlobalScope`) and `sameScopeOwner`, preventing `Int64` wraparound collisions
  such as `ModuleScope maxBound` vs `InstanceScope maxBound`.
  `Desugar.namedLocalFunction` (retained for `CrateQuery.encodeExpression` and
  `CrateGraph` `WrittenOrigin` streaming) collects non-slot named binders and
  references (including non-empty `SDo` implicit `$MLF.Primitive.{>>,>>=,fail}`
  operators) into a reserved set and projects `BinderId` slots with
  capture-avoiding renaming while preserving managed call-stack fallback frame
  names.
  Lexical-domain traversals (`Classes.planQualifiedAt` case branches, `Dependency`
  value/observation walkers, `Constraint.recursiveRefs`, `Surface.freeNamesRaw` —
  which tracks lexical and declaration free names separately so lexical binders
  never strip free `SGlobal`/`DeclRef` occurrences — `lowerStringDispatch`,
  `Separate.hygieneWith` — which rewrites string-pattern hooks in the pre-match
  outer scope while binding pattern variables in the row scope across `SCase`,
  `SEquations`, and `SSharedBind` — `Prelude.freeNames`, and
  `Standalone.rewriteExpr`) bind only `Desugar.lexicalPatternVariables` in
  lexical namespaces, never register `SDeclScope` binders as lexical shadows, and
  keep local-slot pattern binders in the `LocalRef` domain
  (`Desugar.patternTermRefs`), while duplicate-pattern rejection still checks both
  display spellings and `BinderId`s.
  `Module.resolvePattern` resolves both equality and conversion hooks of
  `SOverloadedStringPattern` in the enclosing lexical/module scope (retaining
  `Resolved.OverloadedStringPattern` for global/method hooks and
  `Resolved.CustomStringPattern` for local or callable primitive hooks while
  rejecting unbound or reserved sentinel hooks), and `Resolved.namedExpr` /
  `Resolved.indexedIn` bind `PrimitiveHook` targets to fresh `$MLF.PrimHook.*`
  primitive aliases (avoiding capture by same-named local or top-level
  definitions) while `Resolved.indexedFallback` keeps binders, local uses, and
  custom hooks in one capture-avoiding namespace, maps unbound local slots to
  reserved `$MLF.Primitive.free-local:` names, and preserves both same-slot and
  same-spelling duplicate collisions within a binding group.
  `Constraint.resolveCandidateEnvironmentIn` (every `CandidateMemo` mode and
  shared-table hit), `InferenceUnit`, and `CrateQuery` enforce decl-only module
  bases and reject arbitrary bare `SWanted` holes in `Classes.hs` with no
  string-marker exceptions.
  Persistent `.mlfci`/`.mlfco` artifacts do not carry raw source method bodies.
- *Recursive generalization, managed intrinsics, and evidence barriers*:
  `Classes.ordinaryRecursiveSource`, `Classes.methodScopeReads`,
  `Classes.managedExpression`, `Classes.eraseCallSites`, `Classes.planQualifiedAt`,
  and `Classes.planQualifiedFunction` handle signatures, `CheckRecursive`,
  qualified/managed annotations (including annotated patterns),
  `SSourceDefinition`, `SDeclScope`, `SGivenScope`, `SBindDictionaries`, and
  `SChecked` consistently across `SLocal*` and named forms. Batched dictionary
  binders (`SBindDictionaries`) and `SGivenScope` preserve `$MLF.Stack.callStack`
  translation in both value and function positions identically to expanded nested
  `SLam` chains through both `InferenceUnit.compileLoweredGroup` and
  `Classes.lowerSeparateClasses`. Owned dictionary batching (`SBindDictionaries`
  for eight or more owned dictionaries) applies uniformly to `SLocalLet` and
  `SLet`.
- *Strict evaluation and first-error order*: In the cases covered by these
  controls, slot-addressed resolution and lowering
  preserve left-to-right binding evaluation, case/equation row priority,
  irrefutable lazy-pattern demand order, and first-diagnostic order.
- *Cache-key discrimination and packed-stream agreement*:
  `CrateQuery.canonicalExpressionIn`, `canonicalPatternIn` (keeping outer scope
  for string-pattern hooks separate from pattern-bound scope for pattern binders,
  preserving `SIndexedStringPattern` `DeclRef` vs `LexicalRef` domains and
  observable call-site spellings, and preserving duplicate spelling/slot
  identities within a single pattern or equation row), and `canonicalRecursiveIn`
  thread `(slots, env, depth)` across every `SExpr` and `SPattern` constructor,
  canonicalizing bound `SLocalUse`/`LocalRef` by unified lexical depth and
  unbound `LocalRef`/`SLocalUse` deterministically by display hint (never raw
  `BinderId` integers). Only ordinary `SVar` and overloaded string-pattern hooks
  that lower to `SVar` apply the managed `$MLF.Stack.callStack` intrinsic
  special-case in `CrateQuery`; type variables (`STVar`, `SAnnotation`, datatype
  `Parameter`/`Quantified` fields), `SApplyDictionaries` callees and arguments,
  and evidence frames always canonicalize strictly in their domain.
  Matching `Constraint.hs` and `ImportedRoot.hs`, `CrateQuery` and `CrateGraph`
  keep declaration-domain references (`SGlobal` encoded under `"decl"`, and
  `DeclRef` encoded as `"decl:<ordinal>"` inside the shared `"wanted-refs"`
  first-use scope pool for both `SWantedRefs` and projected `SWantedScope`, and
  as `DeclRef` in `SApplyDictionaries` / `SIndexedStringPattern`) strictly
  disjoint from lexical references (`SVar` under `"variable"`, `LexicalRef`
  tagged `"local:<k>"`/`"ref:<ordinal>"`/`"global:<name>"`) and bare `SWanted`
  (`"wanted"`), and initialize lexical `env` to `M.empty` whenever
  `Source.usesIndexedTerms` is true (`LoweredOrigin` and `ResolvedOrigin`) so
  declaration-table spellings never alias unbound lexical references in
  `compileLoweredIn` and mixed-in `DeclRef` slots never alias lexical references
  in `prepareSourcePlan -> compileFile`.
  In `Constraint.hs`, `wanted` validates its evidence candidates before looking
  up the dictionary datatype; entering `SGivenScope` resolves its candidate
  names immediately in the entry lexical environment and omits the validation
  frame in `CrateQuery` only when an unconditional leading wanted site
  (`Std.leadingGivenObserved`) validates every resolved entry given in exact
  left-to-right entry order before any earlier potentially failing term. Both
  `CrateGraph.packedOriginReading False` (`packedOriginIn`) and `True` share this
  canonicalization for `SourceOrigin` inputs so packed streams agree with
  canonical written encodings and separate bound from free local slots and
  declaration from lexical references. Together with stable defining-identity
  ordinals, `Scope`/`Binding` digests, and executable `compilerHash`, cache keys
  isolate distinct local, declaration, pattern-hook, and evidence-frame captures
  across cold/warm query compilation.

**Parsed mixed-SCC reachability and production file routing:**

`Bootstrap.Parser` emits no `SSourceDefinition` nodes when parsing either
`mlf-haskell-v1` or `shared-haskell-v1`. `Bootstrap.Module` delivers each
top-level user declaration RHS unchanged to the resolver; only instance-method
closure attaches `SSourceDefinition`, and only inside instance method bodies:
inherited instances run through `Surface.closeSourceInstance`, while local
instances run through `Surface.closeIndexedInstance` (and named compatibility
plans use `Separate.closeInstance`). In `Crate.prepareCratePhasedUsing`, the
instances of a module share a `Surface.helperScope` built with the package
symbol slots and that module's bindings. Both helper discovery and the
component traversal stay inside the module. The package graph still includes
cross-module edges. Absorbed helpers leave no back-edge to the dictionary.
An imported helper can still be in a mixed component with that dictionary.
In `DeclQueryControls.hs`, the parsed
recursive-instance file test compiles, links, and runs to `35` across 6
single-member SCCs (cold and warm, re-inferring 1 group on a `main` edit), while
the multi-member `f,g,dictionary` genuine mixed-SCC positive control is verified
directly by the internal resolved fixture. Whenever closure-boundary
preconditions leave an unabsorbed cycle between source declarations and generated
dictionaries (for example, explicit signatures, imported methods, unabsorbed
recursive helpers, or conservative dictionary edges), ordinary file compilation
(`Crate.prepareFileCrate` -> `CrateSession.PlannedCrate` ->
`CrateGraph.compileFileQueries`) handles that mixed SCC directly inside the
single indexed pipeline without whole-crate fallback, retaining member IDs,
conservative protection, deferred evidence edges, and post-inference
`SourceInference.refineInferredMixed` refinement within the component.

The candidate graph may keep a group together even when lowering splits
its declaration spine into several layers. The typed object index retains
one parameter list and the original binder order. For example, a
sequential `bounce` followed by three mutually recursive definitions uses
widths `[0, 3]`. Each layer can refer to its predecessors, and recursive
peers can refer to one another. The reader reconstructs these scopes
before checking the group. Final free references alone cannot recover
the original layers. See the [object encoding](compiler-entry-unification.md).

**Remaining follow-up work under open issue `#42`:**

- Explicit `forall`, existential, and class-predicate type variables still resolve
  through string maps (`Map String Int` during constraint generation); a
  dedicated `TyBinderId` domain is deferred to a follow-up PR under `#42`.
- Ordinary file loading still runs `Separate.cleanParsedReserving` before module
  resolution, and lowered dictionary parameters (`SBindDictionaries`), refutable
  `shared-do` temporaries, lazy-pattern witnesses, and `deferredEvidenceWorker`
  still allocate `Fresh` spellings rather than typed local slots; removing that
  pre-pass and migrating those generated binders are tracked under `#42`.
- Unifying class-header validation and conditional instance-method construction
  (`Classes.canonicalSourceHeaders` and `Classes.prepareClassesWithHeaders`) so
  ordinary file compilation validates class headers once is also tracked under
  `#42`.

Initial manifest discovery works in IO and identifies local packages by
canonical path, releases by digest, and conflicts by their names. This phase
precedes ID assignment so its cycle and path diagnostics still use the original
trail. Namespace export fixed points operate on visible entities and selectors.
The persistent query format records keys, digests and ordered dependencies.
Its temporary ordinals belong to one admitted graph. The inference constraint
graph keeps its own solver identities.

Primitive codes 132 and 133 append array snapshots and `stToIO` to the wire
inventory. Code 134 appends [`byteArrayCRC32`](byte-array-crc32.md), a read-only IO checksum with a
bounded range treated as zero. Earlier code assignments retain their meaning.
The builtin interface is `/14`, the builtin crate identity ends in `:14`, and
the primitive ABI is `mlf-primitive-135-v10`. The runtime retains the old link
markers and adds a marker for the bulk CRC operation. Standalone name
allocation visits the original entities before the appended primitives and
`IOWorld`, preserving existing generated names. Locks, interfaces, cache keys,
worker JSON and diagnostics continue to use source or crate identities.

## Reproduction

From the repository root, run the GHC, interpreter, LLVM, collector, package
and type-rejection fixtures with the following command.

```sh
python3 -B tests/indexvec/run.py --compiler INSTALL/bin/emlf --output FRESH_DIR
```

Pass `--reference-manager BEFORE/bin/mlfpkg` to check the actual plan and failure
diagnostics byte for byte against the previous implementation. The graph
fixture compiles a library and a client in separate declaration domains.
With a wire-compatible previous compiler, pass
`--reference-compiler BEFORE/bin/emlf` to check every producer/client pairing
and run each linked program with both readers. The ordered SCC
fixture independently derives SCC membership by mutual reachability and checks
ordered output and reach for every three-node graph, deep chains and rings.
It also checks query depth, corrupt dependencies and canonical generation reuse.

The installed compiler measurements and their raw receipts are in the
[comparison report](../benchmarks/results/2026-11-04-indexvec/README.md).
