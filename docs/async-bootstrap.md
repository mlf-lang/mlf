# Bootstrapping the process utility

For process, completion and package semantics, the GHC-hosted producer runs
the shared implementation directly. It checks the supervisor protocol and a
typed completion, and records the pair and its C scheduler in `async-tools.json`.

```sh
python3 -B tools/shared/prepare_async_ghc.py --build-dir .mlf-build/async-ghc
```

For a **native** compiler at the established POSIX `stage2` path, run:

```sh
export MLF_GC_PREFIX=/absolute/path/to/bdwgc
scripts/bootstrap-async.sh
export MLF_COMPILER="$(cat .mlf-build/async-bootstrap/compiler.path)"
export MLF_PACKAGE_MANAGER="$(cat .mlf-build/async-bootstrap/manager.path)"
```

With no explicit pair the script starts from GHC 9.14.1, builds the two
native executables and selects their protocol-1 scheduler. To reuse a complete
direct build, set `MLF_GHC_BUILD_DIR` to its directory. A matched explicit
GHC pair must be the two binaries identified by its authenticated producer
receipt. An explicitly qualified native pair is checked and used directly.
`CC` selects Clang; `MLF_ASYNC_BOOTSTRAP_DIR` overrides the output directory.

Both native tools must report `MLF/shared-haskell-v1 native-MLF`. The compiler
queries the supervisor protocol (1) and resolves and reads a typed completion
(41). A successful run publishes `stage2`, the tool paths, both capability
files, source and tool hashes, and an adjacent scheduler. Each attempt keeps
its commands, stdout and stderr in a separate directory. The candidate's
native fixed point is checked by the self-host campaign.

`scripts/bootstrap-async.sh --verify-seed-only` checks the selected input pair
and runner without publishing the normal compiler and manager paths. The
historical bundle-only verifier is `scripts/bootstrap-shared.sh --verify-seed-only`.

### Historical Linux qualification

On 2026-10-23, the exact production bootstrap completed on Linux from the
released v0.3.0 seed with a fresh output and cache. Its stage-2 compiler and
matching manager then passed the typed completion, Process, Task and
checked-package gates. The stage-2 SHA-256 is
`435204ff829624ffebba7b3515c5b538bcd9548f7edc51d12e6b535451deff6a`.
This qualifies the Linux bootstrap path; other platforms and broader compiler
regressions are reported separately. The completed receipt is
`.mlf-build/async-production-bootstrap-20261023T0422Z/qualification.json`.

See [the public API and lifetime contract](async-process.md),
[the primitive transport specification](../bootstrap/RUNTIME.txt), and
`tools/release/test-async-process.sh` for checked-interpreter/native fixtures.
