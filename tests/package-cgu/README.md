# Package CGU contracts

The six Package.Cgu modules are independently testable building blocks.
They do not select an incremental route for the package manager. The
[installed module path](../../docs/package-manager.md) still owns checking,
factory selection, publication and assembly.

* Keep the dependency-first MLF-CRATE-LINK-2 plan and its pinned interfaces
  and objects in the installed pipeline. A boxed/3 factory uses a logical
  key in its receipt and an ABI-derived physical identity in its contract.
  Its buffer-taking initializer cannot stand in for a zero-argument CGU
  initializer. It has no direct workers, direct imports or unfolding table.
* Give CguCache independent evidence for each object. Keep the original
  origin and ordered signature of each public symbol. Give CguLink the
  checked initialization order and runtime inputs. Its object header and
  digest checks do not admit an installed factory or validate a checker
  certificate. A scheduler hit and a module check are distinct events.
* Keep ordinary calls, helper exports and local address roots separate.
  The helper key uses the union of unresolved helper calls. The linker
  checks the main and mlf_entry signatures and runs runtimeInitOrder on
  actual business calls. Each unit retains its own initializer and the
  sorted IDs of its providers. Only glue carries an ordered trace.
* M2 uses checked saturation and caps of 3 on Win64 and 4 elsewhere.
  Call policy names enter object keys. The 7C mlf.helpers/v1 digest
  and the 7A mlf.wp.helpers/v1 digest belong to different protocols.

## Host smoke tests

Run from the repository root with a fresh output directory and a matching
GHC -O2 snapshot from tools/shared/build.py. The installed test uses an
opaque payload to exercise the real publish and readmission APIs. It
never presents that fixture as linkable code.

~~~bash
bash tests/package-cgu/build.sh "$out/host" host "$producer"
"$out/host/probe" quick
"$out/host/probe" keys
"$out/host/probe" installed "$out/factory"
~~~

The native build and full run.py matrix target Linux x86-64 with both
GNU ld and lld. Use the same prepared fixture for host and native and
a fresh output per stack limit. The response file, target and plan
checks for other platforms do not execute their linkers.

## Darwin arm64 bridge

With the same producer and a fresh output root, run the following commands
on a Darwin arm64 host with Xcode command line tools and pkg-config for GMP.

~~~bash
bash tests/package-cgu/build.sh "$out/bridge" bridge "$producer"
python3 -B tests/package-cgu/bridge.py "$out/bridge/probe" "$out/cases"
~~~

Package.CguBridge adapts one fresh NCG result. A checked plan supplies the
business ports, origins, trace, tags and data references. The adapter keeps
the emitted bytes, verifies helper linkage and separates per-unit entries
from the program entry. The caller still owns the object and link checks.

The first case emits a prepared fused program and omits the empty helper union.
The remaining cases use small typed streams at the NCG planner boundary
for the missing partition entry. They compare cold, warm, added, edited and
removed units using one link slot. H denotes a checked lookup without
re-emission and N a fresh emission. The test pins its own prior receipts
in memory and observes global data with nm. It exercises no source
partitioner, cross-process authorization or default package build path.

## Opt-in checked CGU experiment on Darwin arm64

Use a matching GHC snapshot, an empty output root and the same tools as the
bridge. The driver is deliberately outside the package manager. It runs the
three partitions serially under both 2048 and 8192 KiB hard stack limits.

~~~bash
bash tests/package-cgu/build.sh "$out/dev" dev "$producer"
python3 -B tests/package-cgu/dev.py "$out/measure" \
  --probe "$out/dev/probe" --emlf "$producer/bin/emlf"
python3 -B tests/package-cgu/dev.py "$out/measure" --replay
~~~

The producer runs `build --emit checked --no-incremental` on the library
manifests. A second spec redirects just `Bootstrap.OpenFragment` to a private
copy that tests the same mutually exclusive schema branches in a different
order. The driver checks the changed group, public fingerprint, all binding
schemes, protection, layout, module assignment and exact object differences.
Both stacks produce their own checked inputs from the same source root.
The receipts pin that root because a source location can be embedded in
an object even when the source hashes are identical.

Each slice owns full checked inference groups. Resolve free occurrences by
binder ID, then look up their checked declaration keys. Recheck any group
whose parameter vector shrinks. Sort SCCs inside the library before adding
the observation root. The crate partition keeps all 17 modules together.
The local4 partition minimizes the largest contiguous sum of checked binding
counts in at most four clusters. The module partition uses singletons.
Reject a change to the expected acyclic graph or to frozen membership.
The five dependencies and builtin are a fixed support unit. A separate
consumer reads a lazy anchor from each module so that all units remain
reachable regardless of the two functions used to calculate the answer.

The pilot gives each checked binding a getter within the experiment. This
includes private bindings. These ports never enter an installed interface.
It uses M1 and the existing hybrid helper policy. Only unresolved helper
calls contribute to a shared object. Each object retains address roots
locally. The host rechecks closed products, uses the existing library
optimizer and lowering stream, and replaces the two legacy adapters with
a three-state initializer and zero-argument getters. Ordinary units, the optional shared helper object and the entry glue pass
complete-plan admission through `Package.CguAdmission` (`admitSet`,
covering grant checks, `WorkProduct.admitWorkProduct`,
`admitSharedHelpers`, `admitGlue`, `verifyWithGlue` and object inspection)
and receipt projection (`project`) before any object is published to cache
or linked.

One process per configuration retains independent receipt and manifest
pins for cold, unchanged and edited phases. Every hit rereads object bytes.
The runner checks symbols, object order, linked MSM1 totals, runtime stack
walks and output against the whole-crate result. The consumer requests
a bottom-valued getter without forcing it, triggers one collection after
first publication, then returns the IO root. Repeat initialization reads
only the cached root slot. The force invocation must print both expected
lines before failing. Replay checks the bytes in `*.bottom.out`, the
diagnostic in `*.bottom.err` and exit status 1 in `*.bottom.json`.
The control tests follow the actual LowIR switch edges for early
reads, busy reentry, invalid states and repeat initialization. They also
distinguish a forwarding slot from the defining body and reject a split
cycle. No native trap needs to be executed.

### Reading the measurements

* `pins-*.json` records separate checked production and input hashes. The
  two admitted closures and the frozen partition are prepared before timing.
* `compile_ns` spans the phase from construction of the checked job table
  through 7A verification and acquisition of glue. It includes planning,
  cache reads, fresh optimization and emission, symbol inspection and
  publication. `target_ns` sums just the 1, 4 or 17 library jobs. The
  other columns separate support, consumer, helpers and glue. Counts of
  hits, rebuilds and target bytes include only library jobs.
* `link_ns` includes 7C validation and either retention or driver linking.
  `ld_ns` times a separate native relink of the same inputs using the
  linker's argument vector selected by Clang. Even warm runs relink here.
* RSS is the sampled resident size of the GHC driver. Each `ps` observation
  is followed by a 25 ms pause. Peaks include retained input and cache data,
  exclude subprocesses and can miss brief peaks. Target-only samples
  count when fully inside a library job. Empty windows have no peak.
* `events.log`, `samples.json`, `*.ld.json` and `results.json` support
  offline regeneration of the 18 rows in `summary.csv` and `summary.json`.
  Each configuration is one observation. This experiment measures the
  serial checked-to-object path and makes no parallel speedup claim.
