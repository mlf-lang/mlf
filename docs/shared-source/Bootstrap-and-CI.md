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
Its independently pinned historical comparison is downloaded separately.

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

The compatible-compiler interpreted smoke path remains available. It rejects the
released seed before interpretation when the shared inventory is present.
`native-ci.sh` rejects a direct runner or GHC-produced compiler so this fast path
cannot accidentally count as no-GHC native qualification.

## Historical release bridge

The historical 0.3.0 bridge and its provenance-only controls can still be
exercised explicitly with `scripts/bootstrap-shared.sh` and a verified bundle.


The bootstrap receipt now binds the actual native seed executable, not only a
shell launcher. The exact audited 0.3.0 launcher is recognized by its SHA-256;
other shell wrappers are rejected without execution. Official bundle paths and
direct `libexec` paths bind the complete bundle inventory, checksums and release
metadata. Both inputs must belong to the same verified release bundle; an
unbundled ELF/Mach-O executable is not proof of native-MLF producer identity and
is rejected, including a standalone GHC-produced package manager. Undeclared files, symlinks, unsafe checksum paths, modified payloads and
metadata disagreement fail closed. All recorded input bytes are checked again
before a successful bootstrap receipt is published.

`--verify-seed-only` exercises these input checks without building the bridge or
publishing tool pointers. It writes `complete: false`, with phase
`seed-verified-only`. This verifies consistency and records provenance; acquiring
the bundle from the authenticated official release and checking its external
release checksum remains the caller's responsibility. It is not a compiler
correctness or native bootstrap qualification.

Control tests must explicitly set `MLF_SHARED_BOOTSTRAP_CONTROL_ONLY=1` and mark
their shell fixtures. Their receipts carry `control_only: true` and a distinct
`mock-control/...` route, rather than claiming a released-native-seed run.

Run the provenance regression with an already verified bundle:

```sh
tools/release/test-shared-seed-provenance.sh /absolute/path/to/release-bundle
```

The regression copies the bundle into an owned temporary directory before
mutation checks; it never modifies the supplied bundle. It covers launcher and
direct-native inputs, undeclared files, changed payloads, symlinks, parent-path
traversal, inconsistent metadata and rejection without executing an unknown
wrapper. The orchestration regression separately covers control-only labeling,
seed-only non-completion, retries and source mutation rejection.

### Shared-aware local tools and timed callers

A qualified locally built shared-aware native compiler can bypass the released
bridge. This route requires both compiler and manager to answer
`--implementation-identity` with `MLF/shared-haskell-v1 native-MLF`; GHC or unknown
manager identities are rejected before a build. Rebuild an older manager with
`scripts/bootstrap-package.sh` using the qualified native compiler if it lacks
that query. The new manager entry point uses the same host-specific primitive
as the compiler, so a GHC-produced manager answers `MLF/shared-haskell-v1 GHC`.
Final outputs of the frozen bridge transition are checked for both identities.
These identity strings enforce the supported host route; they are not signatures
or cryptographic publisher authentication. Qualified input-tool evidence is
still required, and mutable bundle manifests alone do not establish origin.

The timed current-source route records the seed preparation separately in
`current-seed/bootstrap.json`. The native manager rebuild and checked root build
retain their timing and RSS gates. `test-timed-shared-seed.sh` checks rejection
of an obsolete explicit seed before tool publication.
