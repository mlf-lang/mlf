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
