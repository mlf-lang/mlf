# Crate compilation

The native compiler separates four graphs:

| Graph | Purpose | Cycle rule |
| --- | --- | --- |
| Crate dependencies | Metadata and implementation ownership | Acyclic |
| Module namespaces | Imports, selection, hiding and reexports | Fixed-point resolution permits cycles |
| Value declarations | Generalization and recursive inference groups | Actual SCCs retain the existing signed-recursion rule |
| Semantic queries | Persistent checked inference results | Dependencies carry closed schemes and required nominal layouts |

A library is a crate. An executable or native test is a crate containing its
entry and private modules; it depends on the package library and direct
dependency libraries. Source CLI compilation treats its reachable module
inventory as one uncached crate. Modules remain visibility and instance-scope
boundaries, rather than independent inference units.

## Inference and identity

Namespace resolution establishes all declarations before resolving bodies.
Type exports and term exports settle to a fixed point, followed by strict
selection, ambiguity and visibility checks. Definition identities include the
crate, module, namespace, declaration role and spelling. Graph allocation IDs
never identify persistent declarations.

Classes are checked and lowered with each declaration's defining-module
instance scope. The lowered selectors and dictionaries become ordinary value
vertices. An indexed deterministic SCC traversal orders inference queries.
Each query receives exactly the observed predecessor schemes and the transitive
nominal context needed by expressions, annotations, constructors and imported
types. Candidate dictionary schemes are conservative dependencies because
instance selection can depend on types still being inferred.

Nonrecursive declarations with closed monomorphic types can use a partial
type-directed checker. Unsigned declarations may first synthesize a monotype
when known calls determine every lambda parameter. Unconstrained parameters,
unknown callees and local generalization use the ordinary solver; no default
type is invented. It checks exact argument and result types, preserves
resolved declaration identities, and obtains its fragment from the independent
xMLF checker. A signed monotype can additionally specialize polymorphic imports
when all lambda types and instance arguments become closed monotypes. Fresh
variables separate uses, an occurs check rejects recursive types, and non-bottom
MLF bounds contribute constraints and explicit instance computations. Sealing
resolves every required type before the independent checker admits a fragment.
This route does not generalize unsigned exports, choose default types, or replace
bounded MLF schemes with rank-1 schemes. The conservative signed checker
rejects local lets that require generalization. The dispatch path can specialize
a nonrecursive local let at exactly one explicit use, with no additional
implicit evidence occurrence of the binder. The use must leave the checked
term fully determined, and its let binding is retained. Multiple uses that
require generalization, ambiguous types, unsupported syntax and failed checks
use the ordinary solver. The general path retains inferred-type and
source-erasure agreement checks.
All paths produce closed normalized schemes
and independently checked implementations abstracted over their imports. Solver
graphs are transient. A cached fragment is decoded and checked again, including
its owned symbols, parameter schemes and datatype context.

Imported binding and datatype input nodes are recorded when a query actually
observes them. The initial imported contracts remain separate from local results:
a missing local producer cannot be manufactured as an input. Observed versions,
candidate dictionary dependencies and publication validation remain mandatory.
After unsigned-root lowering, a root with no evidence slots needs no candidate
inventory: finalization returns directly. Lowering still sees the complete
definition scope, and actual references in its result remain binding/layout
dependencies. A root with any evidence slot keeps all its candidates.
Only inference and evidence results need persistent payload files. Scope,
finish and binding values are reconstructed from current checked inputs; their
content hashes and dependency edges still enter the authenticated generation.
Prepared source inputs, evidence scopes and finish receipts hash their complete,
domain-separated length-framed text after the ordinary wire planner validates
all resource bounds.
They do not encode an unused binary payload. A conservative framing-size bound
keeps the temporary UTF-8 allocation within the existing byte limit; other shapes
or larger frames use the ordinary binary hash. Persisted payloads keep their
canonical binary encoding and checksum checks. The two scope-hash lanes each
retain only their preceding validated wire value; exact structural equality
reuses its digest and bounds check, while
each query records its own key and dependency edges. Changed values receive the
full checks before hashing.

Open packages use [version-3 group owners](compact-declaration-names.md#group-owners).
Each fragment must bind at least one name. Its owner encodes the crate and the
complete sorted names of those bindings. Both publication and loading check the
owner, then compare the bindings in fragment order with the interface. Sorting
within the owner does not permit reordering the interface. A library with no
bindings can have zero fragments. Rebuild packages with older group owners;
the standalone `Query_` identifier is unchanged and is not an open owner.

A module import SCC does not require signatures. An actual recursive value
SCC retains the compiler's existing requirement for closed signatures; this
supports its existing explicitly polymorphic recursion. Acyclic declarations
retain separate generalization. Unrestricted inferred polymorphic recursion is
not added by this migration. See the [migration evidence](crate-migration.md).

## Compiler entry points

Use `emlf` for a source file, an expression or standard input, and `mlfpkg build`
for a package target. An individual file keeps its existing generalization
boundaries across its imports. The package manifest defines which modules form
an independently compiled unit.

Source resolution supplies the names and instance scopes for the root. When
a checked library is available, the root is checked against its selected import
signatures. Installed native code uses that checked root with the installation's
export layout. A separately compiled crate publishes its interface and checked
object before either can be retained in a compiler session. Disk and retained
objects enter the same linker, including its Prelude admission checks.
`emlf --help tools` lists the commands for running a stage independently.

## Artifacts

`emlf build --emit checked SPEC -o PREFIX` writes:

| File | Contents |
| --- | --- |
| `PREFIX.mlfci` | Versioned canonical metadata: ownership, dependency locations, module exports/reach, nominal declarations, class and instance headers, lowered layouts and closed schemes |
| `PREFIX.mlfco` | Independently checked SCC fragments and their import parameters |
| `PREFIX.queries` | Inferred/reused groups, stable member inventories and query fingerprints |

`emlf build --emit checked --steps PLAN SPEC -o PREFIX` compiles each ordered
`(spec, prefix)` step in `PLAN` (`MLF-CRATE-PLAN-1`) followed by `SPEC` in one
retained compiler session. It writes the same `.mlfci`, `.mlfco`, `.queries`,
and query-cache artifacts for every crate while reusing admitted upstream
metadata and dropping upstream implementation objects once published.
`-Zincremental-verify-ich` is supported across all plan steps and `SPEC`.

`emlf build --emit llvm SPEC -o PREFIX > program.ll` writes the same
artifacts and publishes the query generation, then links the retained checked
root and emits LLVM in the same invocation. Dependency implementation objects
still undergo ordinary admission against the metadata snapshot used for
inference. The root comes from an opaque file-owned compilation receipt; it is
not recovered from an unchecked AST or an LLVM cache. The existing linker and
closed-program checks still run. A source or publication failure emits no LLVM;
a later link/code-generation failure can leave the successfully published
checked artifacts. `-Zincremental-verify-ich` is supported by this entry too.

Add `--codegen-cache DIRECTORY --query-report FILE` to use the ordinary
input/optimized LLVM caches and publish an invocation-owned report. The retained
root and the disk CLI use the same admitted-Prelude linking path, canonical
codegen keys and compiler-identity salt. A report is written only after successful
emission; report publication failure produces no LLVM on stdout.

The package manager uses this entry for fresh complete executable/test targets
when the selected compiler advertises the `--codegen-cache` protocol. Library
actions use `build --emit checked`. The compile action stores retained LLVM and
its report in its checksummed artifact; the separate emission action verifies
the compiler, root metadata/object digests and retained-file digests before
copying them into its own cache. The scheduler keeps both action boundaries.
Outer cache hits do not invoke the compiler. Checked-only artifacts and older
seed compilers retain the disk emission route and its codegen cache/report
protocol. Failed compile/emission actions do not publish a new executable.

Compilation reads dependency metadata recursively. It does not read upstream
source or implementation objects. The linker subsequently loads implementation
objects, rejects crate cycles and ownership conflicts, freshens binders, compares
actual consumed schemes and nominal layouts, resolves the entry dictionaries,
and checks the closed program. Reexports retain the original defining identity.
The command-line linker can reuse the compiler-owned Prelude after both installed
binary images match its build-verified images byte for byte. Its entire literal
is independently checked at runtime; only its declarations transitively needed
by the continuation enter the final closed check and code generation. Changed or
unrecognized images use ordinary artifact admission. Other crates retain their
normal metadata, object and import-boundary checks.
Recorded dependency semantic fingerprints must still match: removing an export
or changing a type, class, instance or namespace contract requires fresh consumer
metadata. Implementation and private value changes leave that contract stable.
Each new open object binds its own complete metadata. For dependencies it
records the exported binding contracts. The compiler-owned Prelude keeps its
complete versioned contract. Reading the object still checks each
binding and declaration the compiled fragments use.
An open object with a different dependency association is rejected immediately:
rebuild the consumer against the current dependencies. The reader does not try
an older digest that also included private dependency bindings. When both
associations are identical, the bytes already meet the current contract;
there is no special case for the writer's age. Later private additions or
changes still permit reuse if the current public contract is unchanged.
A fresh consumer can reuse its unchanged inference queries while recording the
updated dependency contract.

The interface points to dependency metadata at stable absolute artifact paths;
its own object is the sibling `.mlfco` with the same basename. Moving an artifact
pair preserves that sibling relationship; moving dependencies requires rebuilding
the metadata locations. Checksums detect damaged or mismatched artifacts and
are not signatures. There is no source fallback.

Package [checked releases](checked-package-releases.md) provide a portable
transport above this format: they replace dependency locations with content
identities, verify the complete closure, and reconstruct local absolute paths
on import. Ordinary compiler artifact paths retain the contract above.

The built-in Prelude has one canonical generated crate identity and artifact
location shared by sibling dependencies. It cannot be redefined by user source.

Disk artifacts require binary metadata and objects; a scalar string is never
an alternate file encoding, even with a current partner and matching hashes.
The closed-object scalar codec used in canonical checks and fingerprints
still uses `MLFCO-2`: one sorted pool of datatype
declarations and, for each fragment, ordered references for its interface and actual term
contexts. Keeping those two contexts separate lets linking detect a forged
layout. `MLFF-2` stores the remaining fragment metadata and canonical body with
a body checksum. Decoding restores the ordinary checked fragment and checks its
closed term independently. The reader rejects invalid references, duplicate or
unused pool entries, noncanonical encodings and checksum failures. `MLFCO-1`
objects and their alternate checksum rules are no longer supported. The
schema-4 structural bit and the bounded envelope mode word are reserved and
must be zero. Existing current binary files do not need a format conversion;
rebuild obsolete inputs with the current compiler.

The decoder retains the opaque `CheckedTerm` returned by the independent checker.
Linking can reuse that result for the exact term; raw fragments still cross the
checker. Cached queries retain the same proof only when their complete canonical
datatype context agrees, and recheck after a context replacement. Ownership,
parameter schemes, layouts and checksums are still validated, and the assembled
whole program receives its final independent check. Binding extraction validates
its initial environment once, then extends it with inferred or explicitly checked
types. Shared datatype checksum prefixes compose the original scalar rolling
hashes exactly; object bytes and checksum formats remain unchanged.

The remaining commands are:

```sh
emlf --show-crate PREFIX.mlfci
emlf --link-crate PREFIX.mlfci > program.xmlf
emlf --run-crate PREFIX.mlfci -- argument
emlf build --emit llvm --interface PREFIX.mlfci > program.ll
```

## Driver protocol and caches

The package manager generates `SPEC`; normal users should use `mlfpkg build`.
It is a sequence of eight length-framed strings (with an optional ninth field
for an authorized `mlf-base` library), each `length:value` with lengths
measured in the language's String units:

1. `MLF-CRATE-1`.
2. Stable crate identity.
3. Entry module, or the empty string for a library.
4. `true` to disable implicit Prelude, otherwise `false`.
5. A framed list of framed `(module name, absolute source path)` pairs.
6. A framed list of direct dependency `.mlfci` paths.
7. Absolute persistent inference cache directory.
8. Absolute prefix for the shared built-in Prelude artifact pair.
9. Optional `allow-prelude-module=true`, valid only when field 2 matches
   `mlf-base/<MAJOR.MINOR.PATCH>/library` and field 3 is empty. Eight-field
   specs never grant `Prelude` definition permission.

Query keys include compiler identity, canonical resolved syntax with lexical
alpha normalization, exact polymorphic predecessor schemes, and needed nominal
layouts/kinds. They retain literal bits, annotation flags and evidence roles.
They exclude predecessor body hashes. SHA-256 addresses cache files. Lowered
inference writes a binary record containing the full key and raw object. The
reader requires that exact key. Historical text entries trigger fresh inference.

Source inference records bind an input hash and a result fingerprint. The
usual layout also exposes the input address in a separate root for early
rejection. When the extra root exceeds a wire limit, the writer can use a
single root that still carries both hashes. Shared contexts are addressed by
their binary content hash and checked against the expected datatype context.
Reloading validates group ownership, schemes, datatype context and the checked
term. Historical text records and binary envelopes that predate the result
fingerprint trigger fresh inference, as do malformed entries. The compiler
replaces each missed group’s entry atomically under the cache lock.

The package manager's outer artifact cache remains conservative about source
and implementation inputs because assembly and final code must reflect changed
bodies. An outer miss can still reuse all unaffected inference groups. Reports
label the source of reuse, so an outer hit cannot masquerade as an exercised
inference-cache test.
The manager loads and validates the complete metadata graph on each new crate
build. It independently decodes the new root object. Upstream object checks can
be reused only through a valid SHA-stamped artifact and recursive dependency
receipt covering both exact metadata and object paths. Conflicting proofs are
rejected, and every reused pair is rehashed. Unproven objects retain independent
decoding. A stamped validation sidecar records checked and reused object counts;
outer hits report zero new checks and identify their artifact-cache provenance.
Build reports embed compact query summaries and retain paths to full per-group
reports. The package manager stamps the saved summary alongside the crate
artifact; outer cache hits read that summary rather than the detailed inventory.

The package driver schedules independent ready crates with a bounded process
pool selected by `--jobs` (default 1). Inference SCCs inside each crate remain
serial, preserving generalization and existing inference-namespace locks.
No parallel speedup is included in the migration's performance claims.

LLVM currently optimizes the linked erased program. Nominal constructor tags,
global optimization and closure layouts remain code-generation inputs.
Inference-fragment reuse does not by itself imply native object reuse. The
[migration ledger](crate-migration.md) records the implemented code-generation
cache boundary and accepted measurements. The [validation record](https://github.com/mlf-lang/mlf/blob/0704d216b8cf6d887d3737efa30a2eae3c152f0a/docs/crate-validation.json)
binds the six native groups, fresh self-hosting, exact tool/source identities
and isolated performance evidence.

Crate code-generation input keys follow the checked entry's transitive value
dependencies. All fragment, scheme, visibility and nominal-layout checks finish
before this lookup. The key retains the declaration spine and complete constructor
and runtime ABI; only bodies unreachable from the entry are masked. Every branch
and captured free reference contributes conservatively, including recursive groups.
Identities are normalized before dependency analysis and again after masking.
The key is versioned separately from the ordinary erased-input query.

This is reuse of one complete linked program. The projection is never sent to the
optimizer or emitter: cold LLVM and optimization rules remain unchanged. A cache
hit may retain older LLVM for irrelevant declarations; it preserves the entry's
behavior and the complete ABI. Final package tests compare clean and incremental
executables and verify that live dependencies still invalidate generation.

The optimizer builds capped free-use counts beside normalized rewrite subtrees,
without first indexing an unused copy of the input. Inlining
uses these counts and retains subtrees with no reference to the substituted
variable. Child order, rewrite rules and fresh-name allocation order are
unchanged. Permanent tests compare each index with independent scoped scans and
compare complete normalized trees with the preceding rewrite algorithm.

### Profiling the disk-to-LLVM entry

Set `MLF_CRATE_PROFILE` to a JSON destination when invoking the uncached disk
entry. This is diagnostic output, separate from LLVM stdout, checked artifacts
and query cache identities:

```sh
MLF_CRATE_PROFILE=/tmp/crate-phases.json emlf build --emit llvm --interface build/unit.mlfci > build/unit.ll
```

The monotonic clock has millisecond resolution. Counters are exclusive, including
nested phases; sum the fields to obtain the measured portion of the invocation.
Process startup, report publication and the later Clang invocation are outside
these counters. The current open-object reader reports:

| Field | Work |
| --- | --- |
| `read_ms` | Bounded interface/object byte reads, including exact Prelude image reads |
| `decode_ms` | Interface wire/UTF-8 decoding |
| `wire_decode_ms` | Open-object wire graph decoding, CRC, canonicality and resource bounds |
| `syntax_decode_ms` | Graph-local typed body reconstruction with its original work bound |
| `image_decode_ms` | Decoding the compiler-owned Prelude images |
| `validate_ms` | Remaining interface/dependency/object admission and exact image comparison |
| `metadata_hash_ms` | Canonical interface association hashes |
| `reference_validate_ms` | Reference inventory and dependency type/layout hash checks |
| `fragment_validate_ms` | Restored fragment fingerprints, inventory and optional semantic audit |
| `prelude_check_ms` | Independent checking of the compiler-owned Prelude witness |
| `link_ms` | Dependency selection and linking preparation |
| `final_check_ms` | Final spine materialization/Prelude selection and independent checking |
| `optimize_ms` | Erasure, checked optimization and wrapper lowering |
| `emit_ms` | LLVM generation and streaming stdout |
| `other_ms` | Remaining disk-entry orchestration |

To compare the five broad phases, sum the four decode fields and, separately,
the four artifact validation fields. Keep Prelude and final independent checking
visible as additional validation costs. Ordinary closed objects retain their
combined syntax/admission steps under `validate_ms`; the bounded envelope
keeps its combined linking/checking under `link_ms`. A zero counter
can mean work below the clock's resolution, or work included in a documented
combined phase.

Pure results are demanded at phase boundaries, including the complete lowered
runtime tree before LLVM emission. Profiling therefore changes demand and adds
traversal/clock overhead; use runs with `MLF_CRATE_PROFILE` unset for end-to-end
performance comparisons. This variable instruments the uncached disk entry,
`--run-crate` and crate display. It does not instrument the codegen cache path.
The ordinary independent checks and artifact limits remain in effect.

Run `python3 tools/shared/test_crate_profile.py --build-receipt PRODUCER/receipt.json
--builtin BUILTIN_PREFIX --output FRESH_DIR` for authenticated fused/disk LLVM
parity, runtime output, artifact immutability, corrupt-object rejection and
missing-file diagnostics with profiling both enabled and disabled.
