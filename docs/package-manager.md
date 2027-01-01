# Package manager (format 1)

`mlfpkg` builds MLF packages and runs their tests without invoking Cabal.
Its command dispatcher is [`Package.Command`](../libraries/mlf-package-core/Package/Command.hs).
TOML parsing, local dependency resolution, content-addressed caching,
compilation, linking, and test orchestration all run in the native MLF
executable. The source-tree `mlfpkg` is a thin shell launcher;
it never invokes a Python package-manager implementation. Parsing, inference,
checked xMLF linking, and LLVM generation use the selected MLF compiler. It uses
local source dependencies, pinned checked release directories, or pinned GitHub
release assets and installed tools. GitHub downloads use `gh`; `--offline`
prohibits downloads. It never downloads a compiler automatically. See
[checked package releases](checked-package-releases.md#github-distribution)
for the dependency schema, shared cache, and publishing workflow.

On Windows, use native `mlfpkg.exe` with `mlf-host.exe`,
`mlf-build-runner.exe`, native `pkg-config`,
MinGW Clang and the GMP SDK described in the
[Windows guide](windows.md). The source launchers are
`mlfpkg.ps1` and `mlfpkg.cmd`; `scripts/bootstrap-package-windows.ps1` builds
the manager from an existing native MLF compiler. Windows supports `plan`,
`lock`, `build`, ordinary package `test`, and `run`, including `.exe` publication,
runtime DLLs, drive/UNC paths, and Unicode. Set `MLF_NATIVE_PREFIX` to the SDK
root when running a manager built outside that SDK, and `MLF_CLANG` to the
MinGW Clang executable. The unit/backend/port compiler-test transports below still
require POSIX. Windows release qualification uses the native package and parity
groups plus Windows runtime and relocation checks.

## Build and test this compiler

Build the temporary native seed from the shared sources with GHC 9.14.1,
Python 3.11 or newer, Clang, GMP, and pkg-config. A previously authenticated
GHC build can be selected with `MLF_GHC_BUILD_DIR`.

```sh
python3 -B tools/shared/build_native_seed.py .mlf-build/native-stage1
export MLF_COMPILER="$PWD/.mlf-build/native-stage1/bin/emlf"
export MLF_PACKAGE_MANAGER="$PWD/.mlf-build/native-stage1/bin/mlfpkg"
./mlfpkg --timeout 21600 --locked build
./.mlf-build/bin/emlf --help
./mlfpkg --timeout 21600 test
```

With an already qualified native pair, select those tool paths directly.
With only a qualified shared-aware compiler, `scripts/bootstrap-package.sh`
builds the matching native manager and scheduler.

The first generation updates the native code generator; the second builds the
candidate with that generator. Keep the stage-1 input tools in their separate
directory when testing, so the candidate and its fresh self-build can reach the
same LLVM fixed point. See the [root build instructions](../README.md#build-and-run).

`--compiler`, `--runtime`, `--runtime-libs`,
`--clang`, and `--pkg-config` can select explicit tools. Global options precede
the command. The [root manifest](../mlf.toml) maps `emlf` to
[`MLF.Entry.Emlf`](../bootstrap/MLF/Entry/Emlf.hs) and `mlfpkg` to
[`MLF.Entry.Mlfpkg`](../package/MLF/Entry/Mlfpkg.hs).
The one-time shell bootstrap compiles and links the manager
and its `mlf-build-runner` helper; it has no manifest or dependency logic. Its seed must support
the host IO primitives listed below. Rerun the bootstrap script after changing
manager sources, or select the newly built `.mlf-build/bin/mlfpkg` through
`MLF_PACKAGE_MANAGER`. That environment variable selects an already-built manager.

When building the `mlf-compiler` checkout without `--compiler` or `MLF_COMPILER`,
the manager first uses `bin/emlf` in the selected build directory, then
`.mlf-build/bin/emlf` and `.mlf-build/mlf-native/bin/emlf` in the checkout, before
searching `PATH`. Explicit compiler selections take precedence. Other packages
default to `emlf` on `PATH`.

`--jobs N` bounds concurrent build actions for `build`, `test`, and `run`:

```sh
./mlfpkg --jobs 1 build
./mlfpkg --jobs 4 build --target emlf
```

The initial default is 1. All job counts use the same dependency scheduler;
shared library variants are built once per invocation, and ready jobs launch
as capacity becomes available. Inference inside each crate and arbitrary test
commands remain serial. Failed jobs stop new launches, cancel active job scopes,
and leave the report incomplete and previously published binaries intact.
See [build strategies](#build-strategies) for timeout scope.
`build-report.json` records the plan,
predecessors, states, artifact locations, cache results, and runner timings.
Each invocation keeps a fresh directory under `invocations/`, so late worker
writes after a coordinator crash cannot overwrite a subsequent build's evidence.
Publication stages and verifies all selected binaries and companions before
replacement. A failed rename restores the prior files; a later locked command
recovers an interrupted publication from its checksum-checked backup journal.
File replacements are individual operations, not an atomic directory switch.

The versioned native helper lives beside the manager. Bootstrap and release
scripts build and package it for POSIX and Windows; relocated installations
verify protocol version 1. `MLF_BUILD_RUNNER` selects an explicit helper. Its
identity is checked before publication, along with source and tool identities.
The helper supervises processes; MLF still owns graph construction, cache
validation, checked artifacts, and publication. Job count is absent from
semantic cache keys. Higher concurrency increases memory use; this change does
not establish a faster default or claim a measured speedup.

The compiler libraries retain the `Bootstrap.*` module names across
`mlf-foundation`, `mlf-language-core`, `mlf-frontend`, `mlf-xmlf`,
`mlf-inference`, `mlf-interpreter`, `mlf-llvm-core`, `mlf-llvm`, `mlf-crates`,
`mlf-artifacts`, and `mlf-sessions`. The LLVM emitter (`Bootstrap.LLVM` and its submodules)
and `Bootstrap.Native.Prepare` live in `mlf-llvm-core`. The native code
generator remains in `mlf-llvm` and depends on that library. Targets that
import modules from both libraries must select both directly.
`mlf-crates` contains the modules needed to build the builtin prelude.
`mlf-artifacts` depends on `mlf-crates` and owns the checked artifact readers,
writers and admission checks, including `Bootstrap.ArtifactGraph`.
`Bootstrap.Compiler` and `Bootstrap.CrateSession` remain in `mlf-sessions`.
Select each library whose modules the target imports directly. For example,
a target importing both `Bootstrap.ArtifactPair` and `Bootstrap.CrateSession`
needs both `mlf-artifacts` and `mlf-sessions`.
`Package.*` modules live in `mlf-package-core` and `mlf-developer-tools`.
Each library declares its direct dependencies and contains its own sources.
The root `emlf` and `mlfpkg` targets select
[`mlf-compiler-image`](../bootstrap/MLF/mlf.toml), which contains only the
generated `MLF.BuiltinPreludeData` module. The [backend drivers](../bootstrap/mlf.toml)
have a separate manifest. The manager also selects `mlf-crates`, `mlf-foundation`,
`mlf-package-core` and `mlf-sessions` directly. It can be built independently
of the `emlf` executable. The fresh Prelude generator remains independent of
the generated module.

`mlfpkg check` validates the embedded Prelude before using its interface as a
reference. If validation fails, the manager prepares the reference from source.
It reads and checks the cached interface and object in either case. If your
installed manager predates this layout, rebuild it with the current bootstrap
script.

Compiler tests are written in MLF under `tests/` and built as the local
`mlf-tests` package. The root's private `compiler-tests` executable starts at
[`MLF.Entry.CompilerTests`](../tests/MLF/Entry/CompilerTests.hs). It passes its arguments to
[`Tests.CompilerTests`](../tests/Tests/CompilerTests.hs), which coordinates the six
compiler campaigns. The package manager provides generic build, cache and
command execution; it does not import the compiler campaign. Root test commands
pass the selected compiler and package manager explicitly, and the campaign
records and rechecks both binaries plus its own runner identity. With those
native tools in place, the six compiler campaigns run without GHC or Cabal.
The separate root target `tuple-list-native` invokes Python 3. Clang builds
the retained C ABI probes and binary/process transports. The probes retain
their low-level ABI checks; MLF runs them and checks their status, output,
error modes, and allocation accounting.
The test package shares only its support modules; each executable's `modules`
map lists its own test-case dependencies. This keeps unrelated test cases out
of individual test builds while retaining the complete root test inventory.
Source discovery and native driver caching live in the test-owned
`Tests.TestSources` and `Tests.TestDrivers` support modules. The root campaign
maps them privately, and the harness privately imports the same campaign to
exercise its real driver construction path.

Shared C fixtures live in `tests/native/`. Expected parity types remain
immutable Haskell-seed oracle data; benchmark baselines are preserved. Exhaustive and seeded
input generators and independent Algorithm W execute in MLF. A frozen test
module checks target terms. Execution uses native interpreter and LLVM drivers
for the compact-GC layout.

The root manifest defines these selectable tests:

| Target | Validation |
| --- | --- |
| `unit` | Compiler unit suite, Figure 12 expectations, native benchmark/bootstrap/release harness tests |
| `packages` | Real compiler tests of local packages, cache invalidation, failures, and both backends |
| `self-host` | Rebuild the compiler with the newly built compiler and compare LLVM and the complete native binary for a fixed point |
| `parity` | Fresh independent corpus export and target checker; full acceptance/rejection and runtime parity |
| `backends` | Full interpreter/LLVM matrix with compact-GC |
| `port` | All compiler-port fixtures through native LLVM, with ported reference oracles |

For example, `./mlfpkg test --target unit --target packages` selects two groups.
Plain `test` runs every declared group. Every selected test command executes;
test-group results are not cached. Checked build artifacts and port preparation
can be shared, while the compact-GC layout and backend executions still run.
Port preparation tracks the resolved source imports of each fixture. The backend
drivers use the same package build actions through LLVM emission as ordinary
executables. Their transferable LLVM artifact covers the target and its declared
dependency inputs. Driver native objects and links
are cached with their native toolchain, headers, libraries and ordered flags;
each group's verification report records the actual artifact keys and reuse.
The retained `driver-build/build-report.json` is bound by its SHA-256 in that
verification report. Release packaging checks this report and the embedded
stage receipts before preserving them as evidence; native cache objects remain
build artifacts rather than cached test verdicts.
Commands, tool/source hashes, cache decisions, and test
results are recorded in `.mlf-build/build-report.json`; compiler groups also
write their detailed evidence under `.mlf-build/compiler-tests/`.
The full port matrix executes large compiled compiler and graph probes through
LLVM. The timeout above allows the complete suite to finish while each
fixture keeps its original execution limit. See
[the verified native coverage](../tests/README.md).

### Build strategies

Select a strategy for an executable using the ordinary package command:

```sh
./mlfpkg --manifest examples/packages/mlf.toml build --target hello \
  --crate-layout multi --schedule fused --link-mode ir
```

The package manager defaults to `--crate-layout multi` and `--schedule split`.
It selects native library linking when the compiler supports it and the target
has no whole-program PGO profile. Otherwise it uses IR linking. Specifying
`--crate-layout multi --link-mode native` leaves the schedule at `split` and
pins the link mode on compilation jobs. Omitting all three options lets the
manager select the link mode without adding that override to the jobs.

For an executable with source or format-2 dependencies, `--link-mode installed`
opts into the [module artifact path](compiler-entry-unification.md#linking-a-source-plan-through-module-artifacts).
It requires multi-crate layout, one backend and a target without
whole-program PGO. Each executable is one build plan.
With `--timeout N`, the runner gives each target N seconds in total,
including when you specify `--jobs 1 --schedule split`.
`split` invokes separate compiler processes for checking and emission.
`fused` uses the configured compiler in the plan process. Both validate
the installed files before using the selected libraries.

For a fresh local `fused` build, the compiler can pass checked bindings
directly to emission. It verifies both files at staging, after publication
and before emission. Only a successfully emitted library can supply
bindings and decoded interfaces to another action in the same target.
Each use checks the current file digests, limits and import visibility.
This handoff excludes existing cache entries, prebuilt releases, private
stores and non-incremental builds.

Set `MLF_DISK_AUDIT=1` to check installed artifacts from disk, including
upstream objects. This also bypasses whole-target restoration from the
private store. A matching action can still keep its generated code.

For local source builds on POSIX, you can set `MLF_CHECKED_STORE` to
an existing, canonical, absolute directory that only the compiler and
package manager can write. Keep it private and separate from all build
and cache directories. A successfully verified plan can commit a private
target record there. Do not share it or include it in release packages.
The record binds the resolved request, source snapshot, compiler and tools
(including the manager's resolved build runner), builtin pair, runtime header
bindings and all recorded product files.
Reuse rechecks file contents, including action stamps and query reports.
For a match, a serial manager without an explicit timeout can avoid
starting a compiler build. Tool identity and header probes still run.

Missing or damaged records, changed inputs, `MLF_INCREMENTAL=0` and
`emlf build --no-incremental` take the full verification path. This
optimization excludes checked releases, CPP inputs, profiling and runtime
archive selection. Ordinary action cache hits still require verification
when the private record cannot be used.

For IR and native linking, both schedules use the same multi-crate dependency DAG and artifact cache.
For multi-crate builds with `--jobs 1`:

| Schedule option | Without `--timeout` | With `--timeout N` |
|---|---|---|
| Omitted | Manager runs split commands | Runner supervises each split action for N seconds |
| `--schedule split` | Manager runs split commands | Manager applies N seconds to individual build commands |
| `--schedule fused` | One compiler session when supported | Runner supervises each action for N seconds |

The serial manager starts separate compiler processes. A fused session requires
a compatible compiler whose executable matches the selected image. Otherwise
the manager uses separate commands. The session has a whole-graph limit of
`1800 * actions + 60` seconds, capped at 2147483647. Ordinary multi-crate
parallel builds (`--jobs N` with `N >= 2`, without explicit
`MLF_BUILD_RUNNER`, active `--runtime-libs` probes, or checked release imports) run
through the manager's in-process concurrent scheduler over `MLF-PROCESS-1`,
sharing the invocation's verification cache while preserving v1 plan/context,
per-job `result.json` + `build-report.json`, and `runner-result.json` evidence.
With `--timeout N`, only explicit `--schedule split` can take this route.
The manager gives each admitted action a single N-second deadline shared
across lock waits and commands. It checks deadlines between synchronous
steps and before releasing dependants. Blocking synchronous I/O can delay
cancellation. A timeout cancels active process groups
and blocks downstream publication. Use an explicit runner for independent
supervision of the entire worker, including synchronous manager I/O.
Omitted and fused schedules with an explicit parallel timeout keep that
external supervision, as do parallel builds with `--crate-layout single`.

The concurrent manager reserves 1024 MiB plus 1792 MiB per active job,
including the guardian process. `MLF_BUILD_MEMORY_MIB` sets its budget
(default 15360, decimal integers from 2816 to 2147483647 without leading
zeros). On Linux the manager also checks `MemAvailable` in `/proc/meminfo`
and the fixed cgroup v2 path `/sys/fs/cgroup/memory.max`. It does not search
nested cgroups. Either reading can lower the budget. Even below 2816 MiB
the manager admits one slot, and it never exceeds the requested job count.
This is an admission estimate. It
does not enforce an OS memory limit on individual commands. The scheduler
result records `memory_budget_mib` and `admitted_slots` alongside `jobs`.

When a concurrent build targets native library linking, the scheduler pipelines
each reachable source library into a checked `library-*` job (`--emit checked`)
and a separate `native-*` job (`native crate library`) so downstream crate
checking overlaps with upstream native code generation while preserving exact
dependency order and byte-identical cache artifacts. Serial `--jobs 1` builds,
whole-program PGO-only builds, `--link-mode ir` builds, and `external-runner`
fallbacks keep the unsplit job graph (including retained library emission).
For a multi-module executable using the direct native backend and split
scheduling, a fresh query cache also permits an early `target-check` job.
It checks the root against checked libraries while their native code builds.
The target waits for the check and its native providers, then emits from the
verified interface using the ordinary retained object key. The report keeps
the extra proof in `target_checks` and counts the root once in `crates`.
For that root, `queries` and `query_report` describe the check, while
`outer_cached` and `validation` describe the retained object. Either artifact
can be reused independently.
An existing query cache skips this extra job so a warm serial build can be
reused without another compiler process.

The scheduler verifies each pipelined library against the package's module
sources, the requested Prelude variant and the ordered checked artifacts of
its direct dependencies. A replay worker verifies those predecessors in plan
order before accepting the library and its native code. Crate and release
results must carry their corresponding provenance rows and agree with the
worker's build report.

`build_strategies` records the selected strategy, and each `scheduler` entry
records both `requested_schedule` and actual `execution` (`in-process-serial`,
`fused-in-compiler`, `in-process-concurrent`, or `external-runner`). Check
`in_session` on compiler commands and worker PIDs in `scheduler_results` for
actual execution. Serial manager execution, a retained session, and pure
cache-hit actions in the in-process concurrent scheduler report task PID zero;
compiled concurrent actions report their supervised child command PID.

To reuse the same inputs in comparisons, save the output of
`mlfpkg plan` once and execute it directly with the compiler.
[Compiler strategy options](compiler-entry-unification.md#building-a-planned-target)

Fresh complete executable and test targets use one compiler invocation for crate
checking and LLVM emission when the selected compiler supports
`build --emit llvm` with `--codegen-cache`. The manager keeps the separate
checked-artifact and LLVM cache actions: a fresh target hands its verified LLVM
to the emission action, while a no-edit build reuses their completed artifacts.
When a source library is compiled, a capable compiler can also produce a
native object. Each native target checks compatible cached objects and links
the ones supplying reachable exports. Checked releases and libraries without
usable native objects supply checked IR. Older seed compilers use the staged
commands. The build report's `dependency_modes` rows give the reason for each
choice, and `native-dependencies.json` in the executable artifact lists the
exact objects passed to the linker.
For a source file, `emlf SOURCE -o OUTPUT` infers an implicit crate and can link
the installed standard-library and runtime objects. See [compiler roots and
caching](compiler-entry-unification.md).

Libraries and targets compile as crates through generated `.mlfci` metadata and
`.mlfco` checked fragments. Declaration SCC inference releases each solver graph
before the next query and persists normalized closed schemes. The final linker
independently checks consumed scheme/layout boundaries and the linked xMLF.
The built-in generational runtime uses the `compact-gc` profile. Omit the field
or set `profile = "compact-gc"`; replace the retired `"compiler"` spelling before
resolving a package. Native executables use a 256 MiB stack on Darwin and Windows.
Remove the retired `link` field (`source` or `separate`) from every target.
Use `--link-mode` for build-time strategy selection. See [crate compilation](crate-compilation.md) and
[the validation ledger](crate-migration.md). Older bootstrap memory reports
measure the retired per-module pipeline.

## Native profile-guided construction

Native PGO is optional and applies to one named root executable. Build an
instrumented target with `--pgo-generate TARGET`; train that executable with
`LLVM_PROFILE_FILE` set to a fresh raw profile for each run, merge those profiles
with the matching LLVM installation's `llvm-profdata`, then rebuild with
`--pgo-target TARGET --pgo-use FILE`. These global options precede `build`
or `test`. Clang keeps the ordinary O2 level, and incompatible-profile
warnings fail the build. The options profile the selected executable's LLVM
and C runtime; other targets keep their ordinary native inputs and caches.

The native cache records the profile's canonical path and SHA-256 along with
the actual Clang, source/LLVM, flags, runtime headers and libraries. Changing
profile contents invalidates the selected native stages; an unchanged profile
can reuse them. The manager rehashes the profile before completing a build,
including builds satisfied from cache. MLF inference and LLVM-emission keys
continue to use the actual MLF compiler identity.

For the compiler, the checked construction script builds both native tools,
trains on fifteen existing standalone language examples through stdin, and
independently repeats training, merging and native production. It requires
byte-identical profiles, LLVM, both objects and complete binaries. Benchmark
programs and Snake inputs do not participate:

```sh
export MLF_PACKAGE_MANAGER=/absolute/path/to/current/mlfpkg
scripts/build-compiler-pgo.sh /absolute/path/to/current/emlf \
  /absolute/path/to/llvm/bin/llvm-profdata \
  "$PWD/.mlf-build/compiler-pgo"
```

Use a fresh output directory and a native seed whose code generator has reached
a fixed point. The resulting tools are `build/bin/emlf` and `build/bin/mlfpkg`
under that directory. Preserve its profiles, build reports and `provenance.json`.
The script also requires Node.js for recording and checking construction
provenance. Package dependency, cache and compilation decisions remain in MLF.

When testing the resulting tools through the root manifest, use the same input
seed, build directory, `--pgo-target emlf` and `--pgo-use .../first.profdata`
so the command's required compiler keeps that native configuration. The
`self-host` group reads the candidate's checked artifact provenance and rebuilds
from a fresh directory with the same Clang and profile. It requires equal LLVM
and complete native bytes; independent profile reproduction and the full test
groups are separate checks. The package group exercises real Clang profiling
and therefore also requires `llvm-profdata` on PATH.
On Ubuntu, install both `clang` and `llvm` and put `$(llvm-config --bindir)`
on PATH so profiling and native compilation use the same LLVM installation.

## Local packages

The complete example in `examples/packages` has a three-package dependency
chain: application → greeting → message. It uses an algebraic datatype and
`do` notation.

```sh
./mlfpkg --manifest examples/packages/mlf.toml plan
./mlfpkg --manifest examples/packages/mlf.toml build
./mlfpkg --manifest examples/packages/mlf.toml test
./mlfpkg --manifest examples/packages/mlf.toml run hello
```

The package manager reads `mlf.toml` by default. Use TOML 1.0 strings,
integers, booleans, arrays and tables. Quote module names containing dots
to keep them as one key. Duplicate keys, floats and date/time values are
rejected with a line and column. For example, an application can declare
a local dependency and a test in the same file.

```toml
format = 1
name = "application"
version = "0.1.0"

[dependencies]
greeting = { path = "../greeting" }

[executables.hello]
main = "Main.emlf"

[tests.hello]
main = "Main.emlf"
stdout = "Hello!\n"
```

A library lists its modules explicitly:

```toml
format = 1
name = "greeting"
version = "0.1.0"

[library.modules]
Greeting = "src/Greeting.emlf"
```

Dependency paths resolve relative to the declaring manifest, not the current
directory. Dependency keys must equal the dependency's declared package name.
Diamond dependencies at the same canonical path are built once. Package cycles,
duplicate package identities at different paths, and conflicting
module names are errors. This version permits one provider per module name in
the graph; it does not implement package-qualified imports or multiple versions
of the same package.

Modules within a crate may import one another cyclically. Library modules are public to direct dependencies. Function/type visibility
still follows MLF module export lists. Importing a transitive dependency directly
requires adding it to `dependencies`. `MLF.Primitive` is built in and cannot be
redefined. Only the `mlf-base` library can opt into the reserved `Prelude`
module with the top-level boolean `"allow-prelude-module"`. The opt-in
defaults to `false` and never applies to private modules, executables or
tests. The module must use `mlf-haskell-v1` and only re-export imported
names. The checked release of an authorized library records the opt-in
as `"allow_prelude_module": true`. Without this permission, the format-1
exporter omits the field and the format-2 exporter writes `false`.

Direct consumers using `mlf-haskell-v1` get that `Prelude` implicitly
unless they explicitly import `Prelude` or `MLF.Primitive`, or select
`no-prelude`. Explicit imports remain available with `no-prelude`.
`shared-haskell-v1` always rejects `Prelude`.

Module names in manifests use ASCII Haskell-style names, such as
`Geometry.Point`. Source files, including symlink targets, must stay within their
declaring package. Local dependency paths can point outside the root package.

Executables and native tests can declare private `modules` using the same map,
`profile` (`compact-gc`, the default), and `no-prelude` (boolean).
An optional `dependencies` array selects direct package
dependencies for that target, for example `dependencies = ["mlf-crates"]`.
Omitting it preserves the default of all package dependencies; `[]` selects none.
Names must be unique and declared in the package's `dependencies` object. Target
imports can see only these selected libraries, the package's own library, and
private target modules. The own library always retains its declared dependencies,
including their instances; dependency selection does not infer dependencies from
imports or change the selected libraries' transitive instance environments. `no-prelude` applies to the complete target build.
Native tests require `stdout` and optionally accept `stdin` and `arguments`.
They execute through both the interpreter and LLVM and assert the prescribed
output. `run TARGET -- ARG...` passes arguments to the native executable.

Command tests are useful for an existing oracle or test harness:

```toml
[tests.check]
requires = ["hello", "check"]
command = ["{bin:check}", "{bin:hello}"]
```

Commands run from the package directory as argument arrays, without shell
expansion. `{root}`, `{build}`, `{cache}`, and `{bin:NAME}` are supported; each
binary placeholder must be listed in `requires`. A nonzero exit fails the test.
Only the selected root package's tests execute; dependency test hooks are not
run implicitly. As with running a local program, command tests execute the code
in the package you selected.

### Select a source syntax

Source syntax is selected per file. An unmarked `.emlf` file defaults to
`mlf-haskell-v1`. Starting an `.emlf` file with the explicit compatibility
marker before its module header or code remains accepted:

```haskell
-- mlf:syntax mlf-haskell-v1
```

`legacy-emlf-v1` is retired and rejected both as a file marker
(`-- mlf:syntax legacy-emlf-v1`) and as a manifest `"source-syntax"` value
(at package root or target level).

A source file contains imports and declarations. Without a module header its
name defaults to `Main`. Define `main` for an executable. Libraries can omit
it. Standard input follows the same rules. For an expression use `emlf --expr`.

The `mlf-haskell-v1` profile follows Haskell syntax and adds
[MLF types and annotations](reference.md#source-language), including
`forall (a >= Type).`, `forall (a = Type).`, `exists` and `bot`.
The [formatter check](shared-source/Formatter-Compatibility.md) covers
named pure-Haskell `.emlf` modules with Ormolu 0.9.0.0. Compiler sources
shared with GHC 9.14.1 use `shared-haskell-v1`. See the
[shared implementation source guide](shared-source/README.md#contract)
for that profile's constraints.

The optional manifest field `"source-syntax"` configures and validates the
source syntax profile for a package or target. Valid values are
`"mlf-haskell-v1"`, `"haskell2010"` (alias of `"mlf-haskell-v1"`), and
`"shared-haskell-v1"`. At package level it is validated immediately (even if
overridden by targets or used in a command-test-only package), applies to
library modules, and serves as the default for executable and native test
targets. A target can override it for its main file and private modules. If
the expectation and the file's actual profile differ, the package manager
rejects that source. The runtime `"profile"` field is independent of source
syntax.

When `"source-syntax"` is omitted or set to `"shared-haskell-v1"`, `.hs`
files keep the strict `shared-haskell-v1` contract (requiring an explicit
`-- mlf:syntax shared-haskell-v1` marker and the exact approved extension
set). Opting into `"mlf-haskell-v1"` or `"haskell2010"` enables guest `.hs`
mode for `.hs` modules in that scope: files do not require a `-- mlf:syntax`
header, may declare standard allowlisted GHC `LANGUAGE` extensions, and may
include skippable GHC pragmas (`OPTIONS_GHC`, `MINIMAL`, `INLINE`,
`INLINABLE`, `INLINEABLE`, `NOINLINE`).

Package `"version"` fields accept three-component (`MAJOR.MINOR.PATCH`) or
four-component Hackage PVP (`MAJOR.MINOR.PATCH.REVISION`) non-negative integer
versions.

For non-`shared-haskell-v1` modules that declare `{-# LANGUAGE CPP #-}` in
their prologue, the package manager preprocesses the source with host
`clang -E -P -traditional-cpp -x c -undef -nostdinc -Wno-invalid-pp-token -Wno-unicode -Wno-trigraphs`
before lexing and parsing. External header inclusion directives (`#include`,
`#include_next`, `#import`, and digraph equivalents) are explicitly rejected
fail-closed. Effective CPP macros are assembled in lowest-to-highest precedence
order: built-in `MIN_VERSION_base(a,b,c)` (`4.17.0`), direct dependency
`MIN_VERSION_<dep>(a,b,c)` macros (with `-` mapped to `_`, using the first three
components of 3- or 4-component dependency versions, each bounded to 9 digits),
package-level `cpp-defines`, and target-level `cpp-defines`. The optional
`cpp-defines` table maps valid macro names or function-like macro signatures
to single-line string values, is forbidden under `"shared-haskell-v1"`, and is
bound together with the `clang` tool identity and preprocessed source SHA-256
into crate cache keys.

## Caching and locks

`mlfpkg --manifest LIBRARY/mlf.toml release DIRECTORY` exports a
source-free checked library and its complete dependency closure. A dependency
can select `{ release = "../DIRECTORY", sha256 = "<release.json SHA-256>" }`
instead of `{ path = "../SOURCE" }`. Release directories are relocatable and
require the producing compiler's exact digest. Their objects are independently
checked on import and reused through the selected cache. See the
[design, compatibility policy, and examples](checked-package-releases.md).
`mlfpkg pack DIRECTORY FILE.mlfr` prepares a deterministic GitHub release asset.
To export [module releases](checked-package-releases.md#module-releases), use
`release DIRECTORY --link-mode installed` and select that link mode on the
consumer executable. Both release formats use the same packing command.
A `github` dependency pins both its `asset_sha256` and release-manifest `sha256`.
Verified downloads are shared under `CACHE/.downloads/`; `--offline` requires
them to be present and intact. Cache locations do not enter GitHub lock rows.

Builds use explicit crate source inventories. Ambient source directories cannot
satisfy undeclared imports. Libraries compile in crate dependency order;
modules within a crate resolve together without a compilation order. Downstream
inference reads metadata only. Final linking checks the implementation objects.

The package cache and checked-object linker answer different questions. A
private dependency change can cause a package cache miss without invalidating
a consumer's checked object at link time. See
[crate artifact compatibility](crate-compilation.md#artifacts) for the public
dependency contract and when an older consumer must be rebuilt.

The outer artifact cache records source content, dependency metadata/objects,
compiler and build-tool identities, runtime sources, native library fingerprints,
and options. `--cache-dir DIR` shares these verified artifacts between build
directories; its default is `BUILD/cache`. Reports and command logs remain in
each build directory, and `cache_directory` records the resolved store. Each
artifact key has a process lock, so concurrent producers publish one complete
artifact. Persistent inference queries live under
`CACHE/.queries/<crate>/<compiler-sha>/`: their keys record resolved syntax and
consumed semantic schemes/layouts, excluding upstream implementation hashes.
The implicit prelude also lives in this store, so deleting a producing build
directory does not remove a shared library's checked dependencies.
Reports distinguish outer artifact hits from actual checked query reuse.
The main build report contains counters, semantic fingerprints and group counts;
its `query_report` paths retain complete per-SCC detail. Each crate artifact also
stores a checked `unit.query-summary.json`, so an outer hit does not parse the
detailed report again. JSON transport scans by scalar offsets and joins string
runs without repeatedly copying the remaining input.
For a native executable, `dependency_modes` in `build-report.json` records
how each library was prepared and linked. The same choices appear on stderr.
The link prefers compatible library machine code, then checked IR. Source
packages can produce both forms. [Dependency selection](compiler-entry-unification.md#choosing-dependency-implementations)

Each crate also records `unit.validation.json`. Its checked/reused object counts
distinguish independent root validation from SHA-verified dependency receipt
reuse; outer hits report no new object checks. Metadata graph and semantic
contract validation still precede dependency reuse.
New `.mlfco` objects pool repeated datatype declarations while retaining separate
interface and implementation contexts and independent fragment checking.
Open object schema 9 can store a repeated application tree once and supply its
integer literals in occurrence order. The reader checks the reconstructed work
and depth before expanding it. The reader accepts open schemas 8 through 11
and rejects schema 7; rebuild those objects from source. The writer emits
schema 8 when the fragments gain no more compact representation.
Schema 10 also stores repeated instantiations of a variable at a nullary type
constructor. Each row preserves the variable identity, spelling hint and
constructor name. Readers restore the original type evidence and charge its
full depth and UTF-8 work for every occurrence. Applications without these
rows retain their previous encoding.
When an older compiler reports a schema mismatch, rebuild the named library
with that compiler, then build its dependents.
Inference cache entries can obtain identical contexts from their full semantic
key. These encodings reduce repeated artifact text without changing exported
schemes or weakening validation; see [crate compilation](crate-compilation.md).
Cached bytes are checked before reuse. A build directory has a process lock.
Failed compilation does not replace an existing working executable, and
incomplete artifacts are not published.

`./mlfpkg lock` writes a format-2 `mlf.lock` for GitHub release dependencies,
including transitive ones. `--locked` requires an exact match. It rejects
format-1 lockfiles even if their remote entries still match; regenerate them
with `./mlfpkg lock` (use `--offline` if all assets are cached). Local source and
local checked-release directories need no lock. Running `lock` after removing
the last remote dependency removes the old file. Plans, cache keys and
build-time source checks still use the full format-1 input snapshot.

Artifacts default to `.mlf-build` beside the selected manifest; `--build-dir`
chooses another directory. POSIX and native Windows implementations support local source packages, checked
release directories, pinned GitHub release assets, executable/library builds,
and tests. Registry indexing, dependency version solving, installation, cross compilation,
and native object-per-module linking are outside format 1. `--timeout` accepts
positive integer seconds and applies to build commands and test processes.
A timed-out process group is killed and returns status 124.

## Host IO primitives

The language now provides `getEnv`, `setEnv`, `unsetEnv`, `directoryExists`,
`listDirectory`, `fileDigest`, `acquireFileLock`, `releaseFileLock`, and
`runProcess`. The checked interpreter and the compact-GC runtime implement
them. `fileDigest` streams arbitrary binary files and returns lowercase SHA-256.
Directory listing returns NUL-terminated names; `Package.OS.entries` sorts them.
Locks use POSIX advisory file locks, are released on process exit, and do not
survive exec.

`runProcess cwd specification : IO Int` is a low-level argv API. The specification
is NUL-terminated fields: timeout seconds, stdin path, stdout path, stderr path,
executable, and its arguments. Empty paths inherit the respective streams;
matching nonempty stdout/stderr paths merge the streams. `Package.OS.exec`
constructs this representation, rejects NUL in arguments, and preserves spaces,
newlines, Unicode, and shell metacharacters literally. Child processes inherit
the environment. No shell parses the command. General filesystem utilities
(`mkdir`, `cp`, `mv`, `rm`) are executed through this argv API.
