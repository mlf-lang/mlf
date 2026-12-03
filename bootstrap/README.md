# MLF compiler written in MLF

[`MLF.Entry.Emlf`](MLF/Entry/Emlf.hs) is the compiler entry point. The
[`Bootstrap.*` modules](../libraries/) implement parsing, layout, modules,
classes, graph inference, elaboration, independent xMLF checking, interpretation,
and LLVM generation. They use the `shared-haskell-v1` profile in `.hs` files
compiled by both GHC 9.14.1 and MLF. The `.emlf` drivers and port fixtures
in this directory run as MLF programs.

From the repository root, follow the [build instructions](../README.md#build-and-run).
`tools/shared/build_native_seed.py` builds the shared compiler and manager with
GHC 9.14.1, then uses them to produce the native stage-1 tools.
Subsequent builds and tests use `./mlfpkg` with that native pair. The manager
uses locally installed tools and native libraries. Native builds require
Clang/LLVM, GMP, `pkg-config`, and BDWGC for compact allocation.
Set `MLF_GC_PREFIX` to your BDWGC installation or provide its `bdw-gc.pc` metadata.
See [RUNTIME.txt](RUNTIME.txt) for the host primitives and allocator contract.

Keep the input compiler and manager outside the candidate output directory:

```sh
export MLF_COMPILER=/absolute/path/to/native-stage1/bin/emlf
export MLF_PACKAGE_MANAGER=/absolute/path/to/native-stage1/bin/mlfpkg
export MLF_GC_PREFIX=/absolute/path/to/bdwgc-install
./mlfpkg --compiler "$MLF_COMPILER" --timeout 21600 build
./mlfpkg --compiler "$MLF_COMPILER" --timeout 21600 test
```

The six root groups are `unit`, `packages`, `self-host`, `parity`,
`backends`, and `port`. The self-host gate makes a fresh next-stage build
and compares LLVM for a fixed point. Parity checks 7,086 prescribed outcomes
using frozen oracle data and an independent MLF target checker. Backend fixtures run on the interpreter and LLVM; port fixtures run through
LLVM. Native code uses the compact-GC layout. All source snapshots, commands, hashes, coverage audits, and completion
flags are recorded under `.mlf-build/compiler-tests/`. Individual fixture
timeouts are preserved; large compiler graph fixtures need substantial RAM
and the full suite uses the longer package timeout shown above.

Port fixtures and their expected output remain in `bootstrap/tests/`. The six
independent graph/inference reference programs live in `tests/Tests/`; the
shared C ABI and transport fixtures live in `tests/native/`. Frozen
Haskell-seed expectations and generated Unicode tables retain their original
provenance and require no Haskell executable. Do not regenerate golden types
from the compiler under test. See [native coverage](../tests/README.md).

Crate compilation persists independently checked declaration SCCs and generated
`.mlfci`/`.mlfco` artifacts. Both compiler and package-manager targets use the
same crate pipeline. Module cycles are accepted within a crate; dependency
crates form a DAG. See [crate compilation](../docs/crate-compilation.md),
[the migration ledger](../docs/crate-migration.md),
[package builds](../docs/package-manager.md), and
[native C/MLF benchmarks](../tools/bench/README.md). Pinned cross-language
benchmark baselines and historical measurements remain unchanged.

[Native release tools](../docs/releases.md) package only a candidate with all
six complete, matching test reports and a fresh self-host build.
