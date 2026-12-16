# Shared-source bootstrap and CI launch integration

The maintained `.hs` sources are never sent to the released 0.3.0 parser. Native
and direct-GHC qualification are separate routes; neither route translates or
rewrites implementation source during a normal build.

## Current temporary seed

`tools/shared/build_native_seed.py FRESH_DIRECTORY` runs
`tools/shared/build.py --bootstrap-only` with GHC 9.14.1. Set
`MLF_GHC_BUILD_DIR` to reuse a complete direct build from the same checkout.
The driver authenticates the source, toolchain, commands and executable hashes.
With `--hosted-only`, it supplies the GHC binaries and a protocol-1 C runner
for semantic smoke. For a native seed, it runs the hosted manager's locked
two-target build and checks both native identities, publication hashes and
scheduler bytes before exposing `bin/emlf`, `bin/mlfpkg` and `bin/mlf-build-runner`.
`bootstrap.json` records each command, the stage-0 receipt, input/output hashes
and the native build report. Fixed-point evidence comes from the native campaign.

`bootstrap-manager.sh` builds that seed by default. An explicit qualified
`MLF_COMPILER` and `MLF_PACKAGE_MANAGER` use the native manager rebuild path.
Both must report `MLF/shared-haskell-v1 native-MLF`. Linux and Windows
qualification first link the checked portable LLVM on the target host.
The benchmark imports the checked native candidate from the same workflow run.
Its comparison uses the independent C reference, not an archived bootstrap
compiler.

`tools/release/fetch-seed.sh DESTINATION PINS` is for an explicitly selected
release, not the native producer. It requires both executable digests and a
unique matching `SHA256SUMS` entry and checks the archive and source commit
when pinned. Only `release` (the default) is supported. A failed download or
a pin mismatch cannot select another transport or publish the tool paths.
The [temporary Actions archive recovery](../seed-artifact-transport-20261106.md)
expired in November 2026. This is separate from the current per-run candidate
and checkpoint artifacts, which are still authenticated by the native jobs.

## Direct-GHC source smoke

The `native` job identifier is retained for the existing aggregate PR gate, while
its displayed name explicitly identifies GHC and the optimization level. Separate
O0 and O2 jobs install the official GHC 9.14.1 Debian 12 x86-64 bindist, pinned by
SHA-256 `60f7ab75f28df892729fbaff3a54f58ee3ad7e731929f1b2f3eb0208f73de841`.
The hash matches the previously installed, verified bindist used by the local
qualification environment and its GHCup metadata.

Ordered steps build the committed module inventory with `tools/shared/build.py`,
run the actual shared receipt helper executable, and then run the maintained
`MLF.Tests.PRQuickMain` executable. `source-smoke.sh` accepts it only with a
complete direct-build receipt containing the current manifest identity, every
shared module's actual resolved path/hash, host-input hashes and executable hash.
A stale binary, modified input, wrong source resolution or incomplete build is
rejected before the executable runs. This result is labelled
`direct-GHC-checkout-source`. Its receipt and source snapshots are retained.

In the routine CI job, `build-strategies` runs the compiler and manager from
`.mlf-build/shared-ghc/bin`. Both identify as `MLF/shared-haskell-v1 GHC`.
They build and execute a native program for each combination of crate layout,
schedule and link mode. To exercise the same suite with a native producer,
pass a qualified native compiler and manager to `--compiler` and `--manager`
and set `MLF_BUILD_RUNNER` to their scheduler.

The compatible-compiler interpreted smoke path remains available. It rejects the
released seed before interpretation when the shared inventory is present.
`native-ci.sh` rejects a direct runner or GHC-produced compiler so this fast path
cannot accidentally count as no-GHC native qualification.

## Local tools and timed callers

`scripts/bootstrap-async.sh --verify-seed-only` verifies the current inputs
and runner protocol without publishing a compiler or manager. With no explicit
pair it authenticates and checks the hosted GHC pair. An explicit hosted pair
must match its GHC producer receipt. A caller selecting a native pair supplies
its provenance. For that pair both tools must report
`MLF/shared-haskell-v1 native-MLF`. The release qualification workflow binds the
candidate to its producing run, source commit, build report and artifacts.

The normal async command checks process protocol 1 and typed completion 41,
records the checkout's source hashes and publishes the tools together with
their scheduler. A retry clears the previous public paths before checking inputs.

The timed current-source route records the seed preparation separately in
`current-seed/bootstrap.json`. The native manager rebuild and checked root build
retain their timing and RSS gates. `test-bootstrap-controls.sh` checks rejection
of an obsolete explicit seed before tool publication.
