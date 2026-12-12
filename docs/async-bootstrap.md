# Bootstrapping the process utility

For process, completion and package semantics, the GHC-hosted producer runs
the shared implementation directly. It checks the supervisor protocol and a
typed completion, and records the pair and its C scheduler in `async-tools.json`.

```sh
python3 -B tools/shared/prepare_async_ghc.py --build-dir .mlf-build/async-ghc
```

On Linux CI, a caller that has already received the current run's authenticated
shared O2 producer can prepare the same async pair without rebuilding GHC tools:

```sh
# After shared-ghc-receive (install: true, optimization: 2), with SHARED_DIGEST
# from the issuing job. The consumer directory must not already exist.
python3 -B tools/shared/prepare_async_ghc.py --reuse-shared-o2 --optimization 2 \
  --producer-cc /usr/bin/cc --clang clang --build-dir .mlf-build/async-ghc
```

This opt-in requires the checked consumer GHC installation, an exact match for
the selected producer C compiler and recorded toolchain files, and a valid
transfer for this checkout, platform and run. It copies only the verified compiler and
manager; the C runner build, protocol, identity, process and completion checks
still run locally. The async proof points to the original producer receipt.
Without the option the existing independent build is unchanged. Do not select
reuse when the producing job is not scheduled or uses a different producer
compiler. `--producer-cc` selects the compiler for the GHC host C inputs, or
the expected identity for a transferred pair. It defaults to `--clang`, which
still selects Clang for the local C runner. Once reuse is selected, invalid
or missing evidence fails the job.

### Linux CI transferred-tool parity pilot

On a non-skipped PR carrying **both** `ci:full` and `ci:async-parity`, two
Linux jobs select `/usr/bin/cc` for the GHC host C inputs, matching the shared
O2 job's default. The shared producer and all other consumers keep their
normal toolchain and cache contract. The parity preparation job already
receives this run's producer and checks its own installed SDK. Its async
probe additionally requires the receipt's resolved producer CC and complete
recorded toolchain to match this runner. LLVM 19 Clang still builds the local
C runner. In `async-o2-pilot/async-tools.json`, look for `complete: true`,
`route: shared-o2`, the source archive digest, producer CC and runner Clang
identities, both binary hashes, the runner protocol and both capability probes.
A missing or incompatible expected transfer fails; there is no build fallback.

The receiver then runs the ordinary completion, process, task and checked-package
suites on the admitted pair, using LLVM 19 for native legs. In the parity job's
evidence, `async-o2-pilot/oracles/*/result.json` has one result per suite.
On each route CI requires one JSON document per tool receipt and per suite,
with a matching suite directory, suite-specific coverage and a nonempty map
of observation hashes. It matches all four compiler hashes, the recorded Clang
hashes and the package manager and scheduler hashes to that route's tools.
Task can omit the Clang hash. The receiver runs every suite itself.

The independent Linux async build uses the same producer CC when the pilot is
enabled, but still uses LLVM 19 Clang for the local C runner and its native
async tests. It runs **all** completion, process, task and checked-package
checks. Its `async-ghc/async-tools.json` records `route: local-build`. The
pilot deliberately runs the same suites twice. Both builds remain in place.
The trial alone cannot establish a timing improvement.
Compare exact-head steps, tool identities, cache state and both receipts
before changing the default route. No new job, event trigger or Linux-to-macOS
dependency is added. Either label alone, merge groups, main pushes and manual
runs retain their existing paths.

#### What the two successful routes prove

In [#194's dual-label run 48916833600](https://github.com/mlf-lang/mlf/actions/runs/48916833600),
both Ubuntu jobs checked out `4c9ef7ae` (PR head `0ffd0352`). The
[transfer job](https://github.com/mlf-lang/mlf/actions/runs/48916833600/job/150452643067)
did **not** invoke the GHC bootstrap builder. The
[independent job](https://github.com/mlf-lang/mlf/actions/runs/48916833600/job/150452645827)
invoked it once. Both jobs built and checked their local C runner.

| Producer receipt | Shared transfer | Independent build |
| --- | --- | --- |
| GHC settings SHA-256 (prefix) | `a6be61b8d7cd` | `ea4d45064fb2` |
| LLVM commands recorded by GHC (`llc`, `opt`, Clang) | 18 | 19 |
| GHC module object cache | 157 candidates, 0 recompiled | no cache supplied |
| `emlf` / `mlfpkg` SHA-256 (prefixes) | `304486bc` / `d4e797a6` | `97a92c43` / `ed0c7ad9` |

The source checkout, primitive ABI, hashes of the installed dependencies,
producer CC and runner Clang matched. These do not establish an identical GHC
configuration. The completion/process/task suites had identical observation
maps (222/54/96 entries). Both package suites passed, including replay and
rejection checks; 27 of 36 raw observation hashes matched. The other nine are
build output or diagnostic logs containing run-specific paths. Preserve each
route's original files; a path-bearing log hash is not a semantic oracle on its own.

To repeat the identity check, download `source-smoke-evidence-ghc-O2-checks-parity`
and `async-language-evidence-ubuntu-24.04` from the **same run and attempt**
into separate directories (here `transfer` and `local`):

```sh
diff -u transfer/shared-ghc/ghc-info.txt local/async-ghc/ghc-info.txt
jq '{route, commands: [.commands[].argv[0:4]], compiler, manager}' \
  transfer/async-o2-pilot/async-tools.json local/async-ghc/async-tools.json
```

Before proposing removal of another build, compare *independent* producers
with the same recorded SDK settings, module-cache inputs, source, units and
flags. Keep the independent bootstrap as a control. This run is not a timing
A/B: report paired end-to-end CI wall time separately from total runner-seconds.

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
files, source and tool hashes, and an adjacent scheduler. Each run places the
runtime C sources and headers in `runtime/` beside `bin/`, so the compiler
can find them from other working directories. A GHC build uses the checkout's
runtime. An explicit native compiler supplies the runtime it locates through
`--llvm-runtime`. Each attempt records the source and delivered hashes in
`bootstrap.json` and keeps its commands, stdout and stderr. The candidate's
native fixed point is checked by the self-host campaign.

`scripts/bootstrap-async.sh --verify-seed-only` checks the selected input pair
and runner without publishing the normal compiler and manager paths.

### Historical checkouts

The historical profiler runs the timing helper with the selected source
checkout as its working directory. For a pre-migration checkout, the helper
invokes that checkout's own bootstrap script. Its stage 1 used an isolated
ProcessHost shim and a seed-schema manifest, then rebuilt the native compiler
and manager for stage 2.
[Historical script and source at 6ec780d1](https://github.com/mlf-lang/mlf/tree/6ec780d1ecf283a9a462ea1956603fe2fa532552/bootstrap/seed-compat)
· [Bootstrap script at the same revision](https://github.com/mlf-lang/mlf/blob/6ec780d1ecf283a9a462ea1956603fe2fa532552/scripts/bootstrap-async.sh).

### Historical Linux qualification

On 2026-10-23, the exact production bootstrap completed on Linux from the
released v0.3.0 seed with a fresh output and cache. Its stage-2 compiler and
matching manager then passed the typed completion, Process, Task and
checked-package gates. The stage-2 SHA-256 is
`435204ff829624ffebba7b3515c5b538bcd9548f7edc51d12e6b535451deff6a`.
This run qualified the Linux transition in that historical checkout. The completed receipt is
`.mlf-build/async-production-bootstrap-20261023T0422Z/qualification.json`.

See [the public API and lifetime contract](async-process.md),
[the primitive transport specification](../bootstrap/RUNTIME.txt), and
`tools/release/test-async-process.sh` for checked-interpreter/native fixtures.
