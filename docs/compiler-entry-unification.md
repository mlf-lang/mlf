# Compiling source and package roots

`emlf` accepts a file, an expression, or standard input. `mlfpkg build` obtains its
roots from the package manifest. Both use the crate compiler to prepare declaration
groups, infer their contracts, and produce checked xMLF. The input determines the
root's namespace and dependencies. The requested output determines how to use the
checked result.

There is one production source compilation engine, with several input adapters.
File, expression, stdin, caller-owned AST, package, and installed-library inputs
all reach the crate declaration graph. Native executables have two ways to
supply a dependency's implementation: compose its checked IR or link its native
object. Compiling available source prepares a checked crate for those consumers;
it is not another inference or native-linking pipeline.

| Invocation | Root and dependencies | Result |
| --- | --- | --- |
| `emlf --type Main.emlf` | File and imports resolved from the entry directory and the ordered `-i` roots | Inferred source type |
| `emlf Main.emlf` | Same source root | Closed, checked xMLF |
| `emlf --run --expr 'printInt 42'` | Expression with the selected Prelude policy | Interpreted IO |
| `emlf --emit-llvm Main.emlf` | Same source root | LLVM IR for a closed program |
| `emlf Main.emlf -o main` | File and the installed compiler's authenticated library and runtime | Native executable |
| `mlfpkg build --target NAME` | Manifest target, private modules, and declared library dependencies | Package target and build receipts |
| `Bootstrap.Compiler.compile*` | Caller-owned source, modules, expression AST, or program AST | An IO action returning a checked crate compilation or a phased error |

A saved xMLF file can enter the backend directly. For example,
`emlf --xmlf-to-llvm term.xmlf` parses and checks the target before emitting LLVM.
`emlf --help tools` lists the other stage entry points.

## Building a planned target

`mlfpkg plan` resolves package ownership, dependencies and targets. With
`--locked`, it also checks the package lock. `emlf build --plan` consumes this
plan and writes the final executable at `-o`.

```sh
mlfpkg --locked plan > plan.json
emlf build --plan plan.json --target app --crate-layout multi --schedule fused --link-mode native -o app
```

| Option | Effect |
|---|---|
| `--crate-layout single\|multi` | Select a single compilation unit or preserve the separate library and target crates. Single layout requires compatible module ownership and package boundaries. |
| `--schedule split\|fused` | Exchange checked artifacts between compiler processes, or retain them in one compiler session. Fused compilation also writes checked artifacts. |
| `--link-mode ir\|native\|installed` | Use whole-program LLVM, use native library objects with checked fallback, or build and link installed module artifacts. |

For a saved plan without strategy options, `emlf build --plan` defaults to
`multi/fused/ir`. Explicit CLI options override the saved options.
Ordinary `mlfpkg build` defaults to `multi/split` and selects native library
objects when the compiler and target profile support them. See the
[package build strategies](package-manager.md#build-strategies) for session
selection and timeout behavior.

`--build-dir DIR` selects a fresh working directory, `--cache-dir DIR` selects
the compiled artifact cache, and `--build-report FILE` records the selected strategies
and build result. The default report is `build-report.json` in the work directory.
The plan records the resolver cache used by `mlfpkg`. Builds verify pinned
GitHub releases offline from that cache, including when `--cache-dir` selects
a fresh directory for compilation.

### Linking a source plan through module artifacts

For source packages and [format-2 releases](checked-package-releases.md#module-releases),
select `--link-mode installed` with multi-crate layout.
The same option works on `mlfpkg build` and on an executable plan.

```sh
mlfpkg build --target app --link-mode installed
mlfpkg plan > plan.json
emlf build --plan plan.json --target app --link-mode installed --schedule fused -o app
```

The scheduler checks source packages with the module checker. It installs
released dependencies from their pinned, ordered closure. It supplies
the compiler with the exact ordered dependencies and the pins of both
files for each package, including the builtin. Each native command uses
`MLF-CRATE-LINK-2`. Library objects use `mlf-crate-boxed/3`. The contract
carries the physical factory symbol. The cache receipt and the pinned
dependency request carry the resolver's logical identity. The library
cache accepts no unfolding file in this mode.

Use `module_checks` in the build report to see which checked pairs were
reused. The `builds` array records separate decisions for machine code
and linking. `dependency_modes` records the selected providers and reasons
for checked fallback. A failed object pin is reported before comparing
factory imports. A missing or damaged checked pair fails validation.
Libraries with no exported value have no factory. Their checked pairs
remain available to the program. The interpreter reads the checked
closure independently of native library selection.

With incremental builds, a private edit can leave the code of dependent
libraries and the program unchanged. The compiler, target, checked root
object, ordered interface digests, dependency edges, builtin files and
factory contracts must still match. A dependent library can reuse its
verified object and contract when its providers are eligible. The build
publishes a fresh receipt for the current checked closure and records
the crate and new cache key in `library_reuse`. A previous program is
a candidate only if every user library was selected for native linking.
The build verifies its files and binds the code to the current library
objects. The query
reports `installed-contracts` for this case and `emission-artifact`
for an exact cache hit. A changed factory import requires new program
code even when the checked root object is identical. Cold builds and
unusable hints go through the compiler.

## Root and inference boundaries

An implicit crate covers the file's resolved module closure. An import establishes
a namespace relationship. The declaration dependency graph determines which
bindings must be inferred together, including mutually recursive bindings across
modules when the language permits them. Files and stdin use declaration modules
with an optional header. A headerless inline entry (`--expr`) can also supply
a result expression after its declarations. Each declaration group
can be checked separately. Bindings inside an expression retain their lexical
scope and generalization boundaries. The compiler retains the source names
needed to print the inferred type and report errors.

A manifest defines a separately compiled library or target. Its root can see its
private modules, the package's own library, and its selected direct dependencies.
Upstream interfaces supply checked contracts, module exports, nominal types,
classes and instance visibility. The implementation objects supply checked
fragments when the program is linked. Changing how the scheduler runs the jobs
preserves these package boundaries.

The group engine records dependencies on source and imported contracts. It
checks the inferred type and elaborated target before admitting a new fragment.
The root adapter closes checked fragments for printing, interpreting, or
ordinary LLVM emission. Native code generation can keep selected values as
typed parameters supplied by native crate objects.

`Bootstrap.Compiler` lives in `mlf-sessions` and delegates its public APIs to
`SourceCrate.compileClosed` and `CrateSession`. Its result exposes the checked
term and rendered source type. It no longer supplies a whole-program
`presolution`; a declaration-group build has several independent inference
results. Solver inspection uses the explicit frontend and solver APIs.
`Bootstrap.SourceFrontend` owns source normalization, class lowering, and
diagnostic rendering. `CompilerCore` remains the lower inference/checking
kernel used by crate groups and builtin preparation.

[Public source and AST API](../libraries/mlf-sessions/Bootstrap/Compiler.hs) ·
[Source root adapter](../libraries/mlf-sessions/Bootstrap/SourceCrate.hs) ·
[crate session](../libraries/mlf-sessions/Bootstrap/CrateSession.hs) ·
[group inference](../libraries/mlf-sessions/Bootstrap/CrateGraph.hs)

## Lifetime of compiled results

| Input | Storage and reuse |
| --- | --- |
| File with `emlf FILE`, `--type`, `--run`, installed `-o` or `--emit-native-llvm` | By default the compiler stores declaration-group queries under `.mlf-build/cache/source-roots/` in the working directory. It reuses checked groups whose inputs and dependencies still match. |
| File with `--emit-llvm`, `--emit-llvm-gc` or `--emit-object` | By default the compiler checks groups directly in memory, skips the query graph and creates no source cache. |
| Expression or stdin | The query graph and pending results live in the invocation. |
| `Bootstrap.Compiler` API | The same crate session uses in-memory query storage, including file and AST requests. |
| Package | `mlfpkg` uses the package build cache and publishes `.mlfci` interfaces and `.mlfco` implementation objects for independently compiled units. |

Set `MLF_SOURCE_CACHE_DIR` to choose a different cache directory. A relative
path is resolved from the working directory. If the compiler cannot create or
lock the default cache, it uses an in-memory session. An explicitly configured
cache must be usable.

For the three standalone emitters, set `MLF_INCREMENTAL=1` to enable the
default disk cache for files. A nonempty `MLF_SOURCE_CACHE_DIR` also enables
caching and selects that directory, even when `MLF_INCREMENTAL` is unset.
`MLF_INCREMENTAL=0` selects direct compilation and conflicts with an explicit
directory for a file. The emitters reject that combination and any nonempty
`MLF_INCREMENTAL` value other than `0` or `1`. Expressions and stdin ignore
`MLF_SOURCE_CACHE_DIR` and still validate `MLF_INCREMENTAL`.

For example, run `emlf --type Main.emlf`, edit a declaration, and invoke the same
command from the same directory. The compiler resolves the current input and
rechecks affected groups. A native build can use that group cache while still
emitting user LLVM and compiling and linking a fresh executable. Its
`--build-dir` selects the directory for that invocation's IR, object, process
logs, and receipt.

The package scheduler can read an admitted crate from disk or pass a freshly
compiled root directly to LLVM emission. A build plan can retain dependency
objects across multiple compilations. These paths share the checks for the
declared interfaces, object contents, and builtin Prelude. The backend test
drivers are package targets with their own runtime and link requirements.

[Query storage](../libraries/mlf-sessions/Bootstrap/QueryGraph.hs) ·
[package scheduler](../libraries/mlf-package-core/Package/Scheduler.hs) ·
[backend driver targets](../bootstrap/mlf.toml)

### Checking a plan with typed artifact pairs

Use a separate output directory for the opt-in format. The command accepts
the same crate spec and optional sequence of prerequisite steps as
`--emit checked`.

```sh
emlf build --emit checked-artifacts --no-incremental --steps PLAN SPEC -o PREFIX
```

Each step checks its source and stages a typed `.mlfco` and `.mlfci` under
the prefix lock. To check the staged bytes independently, add
`--verify-artifacts` immediately before `--steps` or the spec. This reads
both files, checks each body against the source context and compares the
group count, body count and remaining budget with the writer's results.

A later step can use a typed interface published by this invocation after
checking its current bytes and dependency pins. To import a typed interface
from an earlier run, pass a version 2 plan. The caller supplies the complete
installed input list. Each installed input needs only its `.mlfci`. The
compiler reads source for the new steps and the root as usual.

Use the crate spec's length-prefixed string encoding for each list below,
including nested rows. Each field starts with its decimal character count
and a colon. An empty list is the empty string.

- The plan fields are `MLF-CRATE-PLAN-2`, the list of installed rows,
  and the usual list of steps. Each step contains a spec path and output
  prefix. Both lists may be empty.
- Each installed row contains the package identity, canonical absolute
  interface path, lowercase SHA-256 of the file, list of original direct
  interface paths in spec order, and the implicit builtin interface path
  (empty if the producer did not add it). Use the canonical paths from
  earlier rows for every reference. List each package and path once,
  dependencies first.
- Include the compiler's builtin interface when needed. Give it its own
  row with no dependencies. A version 2 plan never installs or repairs
  the builtin pair. Use the original plan for legacy imports.

The caller selects the package graph and pins the exact files it trusts.
Regenerate typed pairs written before the version 3 edge header, which
carries the checker identity. The reader checks that identity, the pinned
dependency graph, module reach, re-exports, declarations and binding
contracts. These checks establish interface consistency for downstream
inference. They cannot recover the intent of missing source. They grant
no object or link qualification. Keep the default format for incremental
checking and release consumers.

The opt-in writer keeps the version 3 interface header. Its version 4
object has a second block for import selections and original checking
groups. The index records ordered layout vectors, binding identities,
parameter targets (even unused ones) and recursion. Groups share equal
layout vectors. Each right-hand side still occurs once, in its defining
module. Regenerate older typed objects before using the object reader.

A candidate component can lower to several ordered declaration layers.
The index keeps one group with its original parameters and binder order.
The group tag is 0 for one sequential binding or 1 for one recursive
layer, including singleton recursion. These encodings are unchanged.
Tag 2 introduces a list of at least two widths, outermost first. Zero
consumes one sequential binder. A positive width consumes that many
recursive peers. The widths must consume exactly the group's binders.
Each right-hand side sees the parameters and earlier layers. Only a
recursive layer also sees its own members. Older version 4 readers reject
tag 2. Upgrade the reader before using objects with multiple layers.

The independent object reader takes an explicit object path alongside
each installed interface except the builtin. It checks the exact object
pinned by that interface. It reconstructs the selected imports and
declaration environments, checks every original group with the X type
checker, then verifies the rescheduled bodies and their permissions.
This includes private bindings unreachable from any export. A successful
read applies only to those snapshots. The installed plan above continues
to read interfaces alone.

Publication replaces the object first. Replacing the interface commits the
pair. If that replacement fails, the writer attempts to restore the previous
object and reports the staging path if recovery fails. A failure during
cleanup, reporting or unlock after commit can leave a new pair on disk.
The plan stops on error. Earlier successful steps remain committed.

### Checking a source package

Use `mlfpkg check` to check a package without compiling a native program.
An equivalent plan invocation can run the compiler in the same process
(`fused`) or in a child process (`split`). Use a fresh plan build directory.

```sh
mlfpkg --cache-dir .cache --build-dir check-cli check --target demo
mlfpkg plan > plan.json
emlf build --check-modules --plan plan.json --target demo --schedule fused \
  --cache-dir .cache --build-dir check-plan
```

Without a target, both commands check all executables and their source
libraries, or the root library if there are no executables. Every library
selected for checking must come from source. A target can exclude a declared
release through its `dependencies` list if its own library does not need it.
Regenerate the plan after changing a source.
Use the default build modes for the existing crate formats.

The package manager keeps the crate spec, any preprocessed sources and
the output prefix under `.module-state` in the cache. Their paths stay
stable across build directories for a given compiler, workspace, package
instance and configuration. A scope lock covers preparation through
verification, even for requests with different source digests. Inside
the package cache lock the compiler acquires the prefix lock before the
generation lock. After compilation the manager reacquires the prefix
lock to copy the results. It checks the interface and report against the
compiler's receipt and compares the actual plan, spec and ordered source
digests with the prepared request. Each publication and cache hit checks
the artifact graph against the scheduler's provider paths, pins and
ordered requests, including the implicit builtin. A new provider path
requires a fresh check even if the provider's public interface is unchanged.

Both commands print the path to `build-report.json`. Its `module_checks`
array records one result per checked crate. A `compiled` result includes
the current `MLF-MODULE-REPORT-1` under `report`. The reasons below
distinguish a generation hit, a reseal, a partial check and a full check.
An `outer-hit` verifies the cached objects without running inference or
reporting past work as current work. Pass `--no-incremental` immediately
after `check` or with `--check-modules` to skip generation lookup and
omit the module report. A fresh check then records `disabled`. A matching
package cache entry can still produce an `outer-hit`. In both cases
`incremental` is false. With incremental checking enabled but no eligible
private store, a fresh check reports `unmanaged`.

### Reporting modules and checking changed import components

Use `checked-modules` to produce the same typed artifacts with a module
report. It accepts the spec and optional plans described above. Use a
dedicated prefix and query directory for each step.

```sh
mkdir -m 700 checked-store
export MLF_CHECKED_STORE="$PWD/checked-store"
emlf build --emit checked-modules --steps PLAN SPEC -o PREFIX
```

Use the canonical absolute path of an existing private directory for the
store. Without an eligible store the compiler checks every step from source.
A fresh check verifies the staged pair against the source projection
before publishing it. Add `--verify-artifacts` to force this path without
reading or sealing a generation. Audit and profiling modes also bypass
generation reuse. With `--no-incremental` or `MLF_INCREMENTAL=0`, a
successful step clears its report.

For `checked-modules`, use `-Zincremental-verify-ich` before `build`,
after `checked-modules` or at the end of the command. This flag overrides
`MLF_INCREMENTAL=0` and conflicts with `--no-incremental`. It applies to
each step and the root. Before reuse the compiler decodes the saved
surfaces, original group index and final bodies, re-encodes them within
the original limits and recomputes both SHA-256 pins. A mismatch triggers
a fresh check of that package. A matching pair remains eligible for
normal reuse, even if the optional dependency trace is empty. This
fingerprint check does not repeat type inference or audit the bodies.
With `--verify-artifacts` there is no saved result to check.
`checked-artifacts` still requires `--no-incremental` and rejects ICH.

Each incremental step writes `PREFIX.queries` in `MLF-MODULE-REPORT-1`
format. The report lists the modules in source table order. Modules in
the same strongly connected component share a representative name.
`self_import` records a direct import of the module itself. Repeated
imports count as one edge for this calculation only. The object index
preserves the original import sites and their selections.

The compiler still parses all sources, loads dependencies and prepares
the crate. It checks the private record, image, interface and object pin.
For a local edit it compares the saved source sizes and digests with the
bytes it parsed. It checks every module in each changed import component.
For example, if A and B import each other, changing A checks both. Other
modules can reuse their original typed groups if the following checks pass.

* The ordered imports and selections match. Each original group belongs
  to one module. A group spanning modules requires a full check.
* The checker follows its usual group and trial order. Reuse requires the
  same preparation and route, matching predecessor contracts and the full
  ordered parameter list, including unused entries. Rejected trials bind
  their complete candidate lists.
* Reused roots retain their owners, roles and slots. A change to a
  public or private contract forces its readers to be checked again.
  Propagation stops when their results are unchanged. A module whose
  interface view changes counts as checked.

The checker scans lowered members on each attempt and records the classes
read by the final dictionary requests. It follows instance heads to their
premises and given dictionaries to their superclasses. For each reached
class the receipt pins the ordered instances returning that class and the
selectors leaving it. An empty list matters because the first instance or
selector can change the result. The receipt also records each selected
candidate's position in the full list. Inserting another class's instance
before it can change the evidence binder number in the object. Changes to
parameters, layouts or trials can also force a check.

The first matching direct given wins. The group proof binds their order,
declaration identities, types and protection independently of the class
lists. The original and lowered terms bind lexical scopes and priorities.
Unresolved class identities, opaque heads, active functional dependencies
and observed search limits require the complete ordered candidate list.
The checker tests current candidates for opaque heads before it can reuse
a previously precise group.

For local edits the compiler rebuilds the package index and directory.
It verifies the staged pair independently and checks each reused module
body against its saved block, allowing for shifts in package ordinals.
If the compiler abandons a partial check, the report separates the
discarded work from the full check.
Errors writing or independently verifying the staged pair, publishing it,
or acquiring or releasing a lock fail the build.

For a physical pin change with the same semantic fingerprints, the
compiler reconstructs the saved input key using the recorded source
stamps and the current paths and spec. It checks the ordered provider
list, including transitive rows, against the admitted interfaces. A pin
can change only for a non-builtin provider admitted at its current digest.
The public fingerprint sorts instances by name. The private input key
also binds each provider's instance names in declaration order because a
permutation can change evidence binder numbers. With unchanged local
sources and instance order the compiler can reseal the interface and
keep the object. An order change requires group checks against the old
and current graphs, or a full check if the old graph is unavailable.

If a provider's public contract changes, the compiler resolves current
sources and imports, including open imports that can become ambiguous.
Before reusing groups it checks the old dependencies against providers
admitted by earlier steps in this plan. It checks the new publication
against the current providers.

With unchanged local sources and an authenticated generation, the compiler
can also reuse encoded module blocks. It checks the search paths, contracts
and actual cross-owner references against the current inputs. Declarations,
exports, layouts, roots and the order of external parameters must still
agree. All groups must be reused. A rejected trial may have run inference,
but no trial may contribute a newly inferred group. The compiler reads
the object index and the metadata around the terms, skips the framed term
bodies, rebuilds both headers and seals, and binds the new observations to
the new object. It charges the saved costs for the unchanged sections and
checks the new sections against the remaining budget.

If those checks fail before any group work, the compiler can recover
the old pair through the ordinary decoder and recheck affected groups.
If it abandons a replay after doing work, it records that work separately
and performs a full check. Explicit `--verify-artifacts` always runs the
independent check. A partial check with changed pins reports
`repinned: true`. An identical subsequent build can restore the new
generation directly.

| Report reason | Module action | Interface and implementation | Each public file |
| --- | --- | --- | --- |
| `exact` | `reuse` | `same` | `retained` if present or `restored` if missing |
| `resealed` | `reuse` | `same` | `written` |
| `partial` | `check` in changed components and `reuse` elsewhere | `unknown` for checked modules and `same` for reused modules | `written` |
| `full-fallback` | `check` after abandoning a partial check | `unknown` | `written` |
| `unmanaged`, `no-exact-generation`, `damaged-generation` or `invalid-interface` | `check` | `unknown` | `written` |

A whole-package hit or a simple interface reseal needs no accounting
fields. A group replay that reports `resealed` can include `repinned: true`,
`work` and `discarded`. In that case every module was reused, `accepted`
and all discarded counts are zero, and every inference call is a rejected
trial. Partial and full checks always report `work` for the final pass and
`discarded` for any abandoned pass. Each counts actual calls to
inference (`inference_calls`), newly inferred groups accepted in that pass
(`accepted`), restored groups (`reused`) and rejected trials
(`rejected_trials`). A trial can return successfully and still be rejected.
A later route can reuse that group, so a reuse count alone does not tell
you how many groups avoided inference entirely.

The report describes this invocation. Only the private commit record can
authorize reuse. See [prefix recovery](#recovering-a-checked-output-prefix)
for the publication order and failure behavior.

### Linking installed typed pairs

Use a separate link plan for a complete installation. For example, a
program and its libraries can be compiled in separate processes after
removing the sources, crate specs and query store.

```sh
emlf --run-crate MAIN.mlfci --installed MAIN.plan -- ARG
emlf build --emit llvm --interface MAIN.mlfci --installed MAIN.plan
emlf build --emit object --object MAIN.o --interface MAIN.mlfci --installed MAIN.plan
emlf build --emit library-llvm LIB.mlfci --installed LIB.plan --native-request LIB.json
emlf build --emit library-object --object LIB.o LIB.mlfci --installed LIB.plan --native-request LIB.json
```

Use the length-prefixed encoding above. A plan has two fields,
`MLF-CRATE-LINK-1` and a list of rows. Each row contains the entire
version 2 installed interface row as one field, the canonical absolute
path of the sibling `.mlfco`, and the lowercase SHA-256 of that file.
Include the builtin object whenever the graph imports the builtin.
Use a dependency-first order with exactly the requested closure and the
requested interface last. Give the same canonical path on the command
line. The resolver supplies trusted digests for both files on each call.

The interpreter accepts either link plan version. It checks the installed
closure and runs the linked term without reading native providers or
unfolding tables. Place program arguments after `--`. Omitting
`--installed` selects the existing crate reader.

Each process rechecks the closure before simplifying projections. The
in-memory link view includes private definitions needed to distinguish
local bindings from external references. It adds no source imports and
never replaces a published interface. Rewrites require a fresh type
check and unchanged binding names and types.

Append `--native-request FILE` to either program command to use pinned
providers. The usual target, ABI, native object and optional unfolding
table checks apply. A checked fallback must match the resolver's object
path and digest. A failed native pin still reserves its declared input
path against output writes. Keep reports, tables, objects and their
staging files separate from each other and all inputs. Keep the files
stable during a call. The plan provides no cross-process validation cache.

Use this opt-in path only with a fixed set of implementations. It keeps
the existing native ABI. Factory contracts and optional unfolding tables
can include private helpers. A change to a private helper can therefore
require downstream native code to be rebuilt. The default checked and
incremental builds must not use these outputs as proof that another
module can reuse code after a private change.

### Isolated installed factories

For native emission use `MLF-CRATE-LINK-2` with the same rows and a
`--native-request` for each library and program. Set the target's `export_abi` to
`mlf-crate-boxed/3`. Keep the resolver's installation identity in the
library request and the dependency row. Both sides derive the physical
identity by hashing the UTF-8 bytes of the ABI string, one LF and the
lowercase identity with SHA-256. The emitted contract records this new
identity. Keep all input pins, including the object and contract, tied
to the same implementation.

This mode orders boxed slots by checked interface key. It numbers type
variables separately for each binding. Restricted support retains its
original permissions. Local helpers stay in the checked implementation
and do not acquire factory slots. Omit direct providers, unfolding
table inputs and table outputs. The compiler skips template discovery
from checked objects too. A contract with direct workers, direct imports
or a different ABI cannot supply native code.

A matching checked object can still provide a fallback in the final
program. Track all implementations used by that link. A private edit
can change the provider's required imports or the final program even
when downstream interfaces stay the same. The isolated plan does not
enable incremental reuse or change the default artifact format.

### Recovering a checked output prefix

The compiler's checked file writers take `PREFIX.lock` before using the
output pair. They reserve `PREFIX.mlf-txn`, `PREFIX.mlf-next` and
`PREFIX.mlf-previous` for recovery, including ordinary, verification and
non-incremental writes. A writer checks these names even when generation
storage is disabled. It rejects orphaned staging files and conflicting
snapshots without replacing the public files.

During a managed installation, the transaction records the prefix and
the sizes and hashes of the old and new files. The object moves first.
Renaming `.mlf-next` to `.mlfci` commits the public pair even when the
old and new interfaces have identical bytes. After interruption the next
writer restores the old object or removes an uncommitted object if the
interface rename is still pending. Otherwise it keeps the complete pair.
This assumes cooperating writers, stable directories and atomic renames.
It covers process interruption. A kill can leave unused scratch directories.
There is no guarantee of persistence across power loss.

The `checked-generations` suite and the explicit `checked-modules`
command use the same publication protocol. Keep `MLF_CHECKED_STORE`
private and stable for all writers to a prefix. Setting it alone leaves
the default artifact format and query behavior unchanged.

The publisher holds the output lock and then the query directory lock.
It writes a self-contained image to one of two slots per prefix in the
query directory. The test suite exercises an image containing the final
query index and reachable payloads, the checked pair, its interface record
and a report basis. The separate `MLF-MODULES-3` image stores the typed
pair, its input binding, source stamps and group labels. Its receipt also
records a digest of the resolved declarations, visible entities and ordered
parameter names, plus the budget charges for unchanged blocks and checks.
The sixth frame holds DP v2 group observations. An empty frame permits
whole-package recovery only. Older module images require a fresh check.
The readers reject each other's images. Each image and public file to
back up must fit in 256 MiB. Control records are bounded to 8 MiB. A
trusted record binds the prefix, query directory, slot, generation,
compiler inputs and complete image. Neither a v3 `CURRENT` file nor an
output transaction establishes that binding.

The publisher replaces the intent before installing the public files.
It replaces the trusted commit only after verifying the pair, report,
image, intent and current inputs. A mismatch between intent and commit
prevents reuse. Under the locks, the reader checks the current pin, input
binding, entire image and remaining public files before restoring missing
files. Invalid cache contents can require a fresh compilation. File I/O,
restoration and lock failures terminate the operation. A late error can
leave a committed pair or record on disk without producing a successful
result for this invocation.

## Choosing dependency implementations

For a native executable the builder chooses an implementation for each crate.
It prefers a compatible native object, then checked xMLF, and compiles source
when it needs a checked implementation. The program can use several native
objects and checked IR in the same link. Type checking uses the crate
interfaces in every case.

| Choice | Inputs and work |
| --- | --- |
| `native` | The builder checks the object digest, compiler and target identity, ABI, constructor layout, and typed exports. Clang links the selected object into the executable. |
| `ir` | The compiler combines checked implementations from `.mlfco` objects or authenticated embedded crate data with the user root before LLVM optimization and machine-code generation. |
| `source` | The compiler checks source declarations and creates the crate's checked implementation. An eligible source library can also produce a native object for later links. |

A dependency with no reachable implementation can appear as `unused`; its interface can still participate in checking.

An IR-only dependency remains usable beside a native dependency. A change to a
library body invalidates its native object even when its interface still allows
consumers to reuse their checked declarations. Whole-program profile-guided builds select checked IR so the optimizer sees
the instrumented program. The package release format
distributes pinned `.mlfci` and `.mlfco` files. The package manager admits
native objects produced for its own toolchain and target.

Each generic native library exports a typed function that accepts the checked
values it imports and returns its exports. The root applies that function once
and shares the result. A native library can therefore use values supplied by
another native library or by checked IR without generating a second copy of the
dependency. The ABI fixes the export order and boxed representation. User
constructor tags derive from qualified names, with collisions checked across
the full target. Both package libraries and installed libraries use
`MLF-NATIVE-CRATE-1` contracts and the `mlf-crate-boxed/2` ABI. Both invoke
`NativeCrate.emitLibrary` to produce objects and
`CrateNativeCommand.emitDependencies` to select providers, compose checked
fallbacks, emit the root, and revalidate selected objects.

Each decision appears on stderr with the dependency identity, mode and reason.
For example, `dependency demo/1.0/library: source (compiled package sources)`
reports preparation of that library. The executable's link decision for the
same library can subsequently say `native`. The package build report's
`dependency_modes` rows distinguish the check and link stages. A direct
`emlf -o` build also saves its decisions in `receipt.json`.

```sh
./mlfpkg build --target app 2>build.log
rg '^dependency ' build.log
jq '.dependency_modes' .mlf-build/build-report.json
```

The package manager writes a versioned native request for the compiler. A
program request identifies the dependency plan, its digest, the target contract
and the report path:

```json
{
  "format": "mlf-native-request-v1",
  "kind": "program",
  "dependencies": "/build/native-plan.json",
  "sha256": "<SHA-256 of the dependency plan>",
  "target": "/build/native-target.json",
  "report": "/build/native-report.json"
}
```

```sh
emlf build --emit llvm --interface "$ROOT_INTERFACE" --native-request "$REQUEST" > program.ll
```

The plan binds the target, dependency interfaces, typed contract, and machine
object digests. An optional checked implementation has its own path and digest.
A selected native dependency can link with its `.mlfco` absent. If the object is
unusable, the compiler loads a pinned checked fallback on demand or identifies
the reachable dependency that lacks an implementation. The report lists the
objects to pass to the native linker.

This optional `.mlfco` applies to the pinned compiler handoff above. Ordinary
`mlfpkg build` still prepares and hashes the checked dependency closure before
selecting native objects, so that preparation requires each dependency's
`.mlfci` and `.mlfco`. Release v1 continues to distribute both files.

The interpreter and standalone xMLF or LLVM output require a closed program.
These commands select checked IR and source implementations. They print their
result on stdout, so a command such as `emlf Main.emlf >main.xmlf` can be used
without filtering compiler diagnostics.

The compiler also has a reserved checked-IR entry in its generated library
registry. The bootstrap and the current library generator leave it empty.
A populated entry fixes the format 2 release digest, producer digest, provider
order and the module names, lexical paths and source digests. It applies only
with the implicit Prelude and a complete match of the parser inputs. Other
source programs keep the ordinary selection rules.

For a matching program, the compiler reads the pinned `prepared-modules`
directory beside its executable. The executable and that directory can move
together. The user cannot register a release through an option or environment
variable. Admission failures stop the selected build. Only the public
interfaces reach source compilation. The checked implementations from that
same read close the program in memory. This entry has no native provider or
private checked-store dependency.

The installed compiler obtains its providers from an authenticated
`MLF-NATIVE-INSTALLATION-1` inventory instead of a package plan on disk. The
inventory can contain multiple native crates and crates that require checked
IR. Its embedded checked libraries retain their interfaces and exact `.mlfco`
images. A requested body is decoded and admitted by the ordinary crate object
reader, preserving open declaration fragments without a legacy closed-spine
conversion or a second independently supplied AST. Source search roots take precedence over
installation defaults. A missing, damaged, or incompatible provider object can
fall back independently to checked IR. Creating the executable still requires
the authenticated runtime, native toolchain, and link inputs.

The direct executable receipt uses `MLF-NATIVE-PROGRAM-BUILD-3`.
`native_providers` records the selected dependency identities, object paths, and
digests; `link_objects` records those objects and the runtime actually linked.
`runtime_reused`, `dependency_modes`, and `fallback_reason` describe the actual
build. There is no separate fixed-library ABI, emitter, or reuse count.

[Native crate ABI](../libraries/mlf-llvm-core/Bootstrap/LLVM/Library.hs) ·
[package artifact admission](../libraries/mlf-package-core/Package/NativeArtifact.hs) ·
[installed compiler](../tools/shared/prepared-build.md)
