# Versions and releases

> Historical evidence notice: Raw files previously stored under
> `tools/profile/results/` were removed from this branch and its Git history.
> References to those files below describe historical evidence that is not
> available in this repository; retained summaries are not independent access
> to the original raw records.


`VERSION` is the toolchain's version. Native package manifests use the same
three-component version. Release tags are `vMAJOR.MINOR.PATCH`. Published tags and assets
must never be replaced; make a new patch release to correct a package.

Before 1.0, patch releases preserve documented behavior and minor releases may
change language or package interfaces. Version 0.1.1 is a developer preview.
It has no stability or cross-platform performance guarantee. Version 0.2.0
adds native Windows x64 and Linux x64 packages alongside macOS ARM64. Version
0.3.0 used compact-GC with BDWGC; regenerate LLVM/object files previously built
with the removed standard layout. Current `main` (post-0.3.0) uses the built-in
generational compact-GC runtime and no longer requires BDWGC (only GMP and
`libm`).

## Install a release

The public release contains `mlf-VERSION-windows-x64.zip`,
`mlf-VERSION-macos-arm64.tar.gz`, `mlf-VERSION-linux-x64.tar.gz`,
`mlf-VERSION-linux-arm64.tar.gz`, and one
`SHA256SUMS` file covering all four archives. Published assets and tags are
immutable. Download the archive matching the host and verify its checksum.

Windows users extract the complete ZIP and, in PowerShell 7, run:

```powershell
. ./mlf-0.3.0-windows-x64/Activate.ps1 -Clang C:/path/to/mingw/bin/clang.exe
emlf --version
mlfpkg --version
```

The ZIP includes native GMP, pkg-config, import libraries, headers and
the runtime DLLs (historical `v0.3.0` archives also bundled BDWGC). Native
linking needs a MinGW-targeting Clang. PowerShell is used by activation and
build helpers; the compiler and manager are native `.exe` files and do not
require WSL, Cygwin or an MSYS shell.

Linux ARM64 builds (`linux-arm64`) target AArch64 on Ubuntu 24.04 (glibc
2.39). Install `libgmp10` to run programs and `clang libgmp-dev pkg-config` to
build them. Use the same tarball installation steps as Linux x64.

Linux x64 builds (`linux-x64`) target Ubuntu 24.04 (glibc 2.39) and require the
full cumulative `x86-64-v3` psABI (including v2 and v3 extensions such as `AVX2`,
`BMI1`, `BMI2`, `F16C`, `FMA`, `LZCNT`/`ABM`, `MOVBE`, `POPCNT`, and OS AVX /
`XCR0` support; Intel Haswell / AMD Excavator or newer). Current builds require
runtime dependency `libgmp10` and, for native linking, `clang libgmp-dev
pkg-config` (historical `v0.3.0` releases also required `libgc1` and
`libgc-dev`). Extract the Linux tarball, run `./install.sh "$HOME/.local"`, and
add `$HOME/.local/bin` to `PATH`. Before installing on Linux `x86_64`, the
versioned installer probes glibc `ld.so --help` (for `x86-64-v3 (supported)`
hwcaps, covering CPUID and OS AVX state) and every processor block in
`/proc/cpuinfo` (for cumulative v1/v2/v3 CPU flags), then checks file hashes,
supports repeat installation, and preserves unrelated commands.

For Apple Silicon on macOS 26+, current post-0.3.0 builds require:

```sh
brew install gmp llvm pkg-config
mkdir mlf-download && cd mlf-download
# Download mlf-VERSION-macos-arm64.tar.gz and SHA256SUMS for the release tag
grep '  mlf-VERSION-macos-arm64.tar.gz$' SHA256SUMS | shasum -a 256 -c -
tar -xzf mlf-VERSION-macos-arm64.tar.gz
./mlf-VERSION-macos-arm64/install.sh "$HOME/.local"
export PATH="$HOME/.local/bin:$PATH"
emlf --version
mlfpkg --version
emlf --type --expr '\x -> x'
```

If installing an existing historical `v0.3.0` archive instead, also install
`bdw-gc` (`brew install gmp bdw-gc llvm pkg-config`) before running
`./mlf-0.3.0-macos-arm64/install.sh "$HOME/.local"`.

The compiler and package manager do not need GHC, Cabal, or Python. GMP is a
dynamic dependency. Clang, GMP headers, and pkg-config are needed for native
linking. The installer keeps
versioned directories, validates file checksums, and preserves unrelated commands.
Installed launchers provide `--version`; the validated native binaries remain
unchanged. Keep the whole package when using its `bin` directory directly.

## Prepare the next release

For complete native qualification and the ten-workload Benchmark Game before
a release, select `full_validation` or `self_host` in a manual CI run and
leave Windows-only mode off. That run sets `build_packages=false`.
The [CI policy](ci.md#complete-native-qualification)
describes the platform coverage, benchmark inputs and performance gate.

For a release on all four platforms, update `VERSION`,
`libraries/mlf-foundation/Bootstrap/Version.hs`, the toolchain manifests,
and `CHANGELOG.md`, then regenerate `mlf.lock` and commit the reviewed candidate.
After its complete qualification passes, create the immutable annotated version
tag. Dispatch **Native release** or **Cross-platform release** at that same tag,
passing it as `tag`. The workflow checks that its own source SHA is the tagged
commit, reruns complete qualification and Benchmark Game, then packages and
relocates all four SDKs before publishing. Existing tags/releases/assets are
never replaced; the workflow does not create tags. A change to
`.github/release-request.json` alone no longer triggers publication.

To qualify a CI change without publishing, push its feature branch and dispatch
**Cross-platform release** on that branch with `validation_only=true` and no
`tag` input:

```sh
gh workflow run platform-release.yml --repo mlf-lang/mlf \
  --ref YOUR_FEATURE_BRANCH -f validation_only=true
```

Validation checks out the dispatch's exact `github.sha`, runs every POSIX and
Windows qualification and all four package relocation checks, and verifies
the packaged commits. The publishing job is skipped. The final
`validation-summary` artifact records the source, run and archive hashes. This
mode never creates a release or changes a tag.

Linux bootstraps one candidate pair per run. macOS prepares its qualification
pair once. Each platform then builds the shared test libraries and port
executable once, and archives their actual content-addressed artifacts with the
unchanged producer reports and dependency receipts. Consumers authenticate the
artifact's workflow run, source and ZIP digest, then check its platform, absolute
workspace, compiler/manager, native toolchain, runtime and dependency hashes.
Ordinary package builds still validate artifact bytes and transitive crate
proofs; a source, flag, ABI or toolchain difference cannot authorize a cache hit.
No native outputs cross platform boundaries and no test execution verdict is
shared. All six groups execute independently against the same candidate pair,
and self-host uses a fresh cache for the next stage.

Port target preparation is divided into four native prerequisite jobs on each
platform: `StateTypes`, `SolverReuse`, `InferenceConformance`, and the other 22
fixtures. Each runs the original source inference, independent target typing,
serialization/erasure and transported-target checks in a fresh preparation.
Only genuine checked-target cache outputs and their original build reports are
transported. Their archives bind the source, platform, workspace, candidate,
checker, target bytes and check receipts. The final port group re-enters the
ordinary checked-artifact cache gates and executes all 25 native fixtures,
independent references and audit checks. Its evidence retains the prerequisite
reports as well as its own fresh execution verdict.

The macOS unit group and all four port preparation jobs obtain runners before
a small Ubuntu start barrier admits the other four qualification groups. The
barrier accepts started or completed jobs regardless of their verdicts, so every
group still executes independently; matrix ordering alone does not provide
runner priority. Each platform packages as soon as its own six groups finish.
Port preparation applies the host memory
collection allowance to `StateTypes`, `SolverReuse` and `InferenceConformance`,
records each fixture's policy in its build
identity, and retains all independent target checks. Other preparation and
native builds keep their ordinary collection policy. Small transports remain local because their
subsecond cost does not justify another artifact transfer.

For measurements, save the run and jobs REST responses and download the run's
logs, then run `node tools/release/measure-ci.mjs RUN.json JOBS.json LOG_DIRECTORY`.
The report separates runner and queue time, candidate/prerequisite builds,
execution, packaging and artifact work. It reports aggregate runner seconds
without OS billing multipliers; parallel build or queue durations must not be
subtracted directly from workflow wall time. Historical benchmark sources,
measurements, pins and thresholds remain separate and unchanged.

The **Native bootstrap timing** workflow also accepts `profile_port_only=true`,
`candidate_run` and the exact `candidate_source`. This diagnostic mode imports
the authenticated candidate and materializes its original port executable
through the ordinary cache gates. It measures fresh `SolverReuse` and
`InferenceConformance` preparations with collector settings 1, 2 and 4, records
elapsed time, peak resident memory and executable/target/check hashes, and
retains every independent preparation check. These measurements are not
qualification verdicts and are never reused by release gates. The default
timing mode still performs the original cold native bootstrap.

Qualification artifacts are downloaded individually, checked against their
recorded SHA-256 digest and workflow source, then extracted sequentially. This
also supports parity archives containing thousands of diagnostic files on
macOS hosts with a small open-file limit.

If qualification succeeds but macOS artifact extraction fails, the manual
**Recover qualified release packaging** workflow accepts the original run ID
and exact source commit. It requires successful jobs for all twelve POSIX
groups, Windows qualification/packaging and the Linux package. It preserves
those original binaries and reports, repeats all macOS package evidence and
relocation checks, then publishes the original qualified source with the
existing Linux and Windows archives. It does not certify the infrastructure
commit as a new compiler candidate or replace a published release.

The macOS bootstrap prepares its native seed with the pinned GHC toolchain. Checked
LLVM from the new macOS build is hashed and transported as a workflow artifact;
Linux and Windows compile it with their native C runtimes, then rebuild the
toolchain natively. No compiler inference/checking is bypassed. Linux and
macOS require all six native compiler groups and a fresh self-host fixed point.
Windows requires fresh compiler and manager LLVM fixed points, 7,086 independent
parity cases and 160 interpreter/native executions, compact-GC runtime tests,
22 native resolver checks, 29 native package integration cases, the separate
target-dependency/scheduler fixture, and SDK relocation and native executable
checks. Its internal POSIX `compiler-tests` transports and historical
performance gates are not claimed as Windows qualification. Each archive
retains the exact source/tool hashes and platform evidence.

The PR semantic smoke reuses the direct GHC producer. Release qualification
builds a native seed from it. The Complete Benchmark Game compares C directly
against the authenticated current candidate compiler.

The **Native release** manual entry delegates to the same three-platform
workflow, so it cannot publish a macOS-only release. Historical macOS previews
used the following sequence:

1. Update `VERSION`, the four toolchain manifests, and `CHANGELOG.md`.
2. Run `./mlfpkg lock`, review the lock changes, and commit the release candidate.
3. Create an annotated version tag and push it. Tags are never moved.
4. Run the **Native release** workflow at that exact tag, passing the same tag. It runs all six
   native groups independently, checks their compiler hashes and source snapshots,
   verifies a fresh self-host fixed point, tests relocation and installation,
   then uploads a new developer-preview release with SHA-256 checksums.

Pull requests and merge queues use the [PR gate](ci.md#enforce-before-merging).
The release workflow enables SDK packaging for a three-platform rehearsal or
a tagged release.
When the code generator changes, an intermediate native generation is built
from the current GHC producer before building the candidate tested by all six groups.
This lets the candidate and its fresh self-build use the same updated generator.
Bootstrap builds explicitly allow six hours; individual fixture limits remain
unchanged. Native release publication still requires every group to pass.
The macOS seed build installs the official SHA-256-pinned GHC 9.14.1 bindist.
The native output of the locked build feeds subsequent compiler, package and
fixed-point qualification. Linux and Windows qualify target-native tools linked
from portable LLVM. The temporary seed is a private build product.

To diagnose bootstrap time without running tests or another compiler generation,
dispatch **Native bootstrap timing** (`gh workflow run bootstrap.yml --ref main`).
It runs one cold seed build on `macos-26`, with the usual compiler and Clang flags.
Each MLF and Clang invocation retains its full arguments, wall/user/system time,
peak RSS, page-fault counts, exit status, and raw `/usr/bin/time` output. The
artifact also includes the native `build-report.json`, command logs, cache
manifests, source/tool hashes, host details, and a summary. LLVM compilation and
linking remain one Clang command. The enclosing package-manager measurement
includes the child commands and must not be added to their totals. Ordinary CI
self-host and native-release bootstrap steps retain the same evidence, including
on failure; started commands without a result record were interrupted.

Current compiler builds resolve each crate together and infer declaration SCCs,
releasing their inference graphs between queries. Checked metadata, fragments,
dependency boundaries and the final linked xMLF remain mandatory. See
[crate compilation](crate-compilation.md) for the current contract and
[the migration ledger](crate-migration.md) for validation and performance evidence.

Three local cold build pairs measured the earlier per-module compiler. Median
sampled aggregate RSS fell from 9.99 GB to 3.27 GB (candidate maximum 3.28 GB),
while median full build time rose from 332.38s to 460.87s. The
[October 19 memory summary](../tools/profile/README.md#bootstrap-memory--2026-10-19)
also records a single cold build on the 7 GiB hosted runner. It passed in
995.59s at 2.73 GB maximum process RSS and reproduced both locally tested
binaries exactly.

The timing helper defaults `MLF_BOOTSTRAP_MAX_RSS_BYTES` to `5500000000` and
fails before publishing candidate paths when a measured command exceeds that
budget. This is a per-command RSS high-water guard, not a hard heap cap or an
aggregate process-tree limit. `0` disables this resource gate for diagnostics.
Explicit caller settings are respected. Crate builds and older separate-module
seed builds keep the runtime's
`GC_FREE_SPACE_DIVISOR=1` policy; immutable older target tags that still request
source linking default to `4`, collecting more frequently. Successful bootstrap
steps pass that policy to subsequent CI steps. No maximum heap size is imposed.
The diagnostic seed comparison driver explicitly keeps divisor `1` and disables
the resource gate by default so historical comparisons retain their conditions
and all over-budget samples.

For local packaging, after all six groups pass on the same candidate:

```sh
tools/release/package.sh .mlf-build .mlf-build/release
```

This script refuses a dirty checkout, stale or missing sources, mismatched
compiler hashes, incomplete groups, altered primary logs, and a reused self-host
build. It packages the tested executables, runtime sources, third-party notices,
release metadata, and native evidence. `tools/release/smoke.sh` tests a relocated
install in a path with spaces, modules, interpreter/LLVM output equality, native
package tests, safe reinstall, and preservation of unrelated commands.

The first seed archive is assembled locally from the retained six-group native
validation. Its executables match [the native tests validation record](https://github.com/mlf-lang/mlf/blob/0704d216b8cf6d887d3737efa30a2eae3c152f0a/docs/native-tests-validation.json); earlier
releases used that published native seed. This establishes the initial bootstrap
anchor without introducing a GHC or Python dependency in CI.

The historical Haskell/Python release and benchmark launchers have been
removed. Use the [native benchmark runner](../tools/bench/README.md) for current
C/MLF performance comparisons. The native developer-preview workflow above
validates compiler correctness and self-hosting; performance remains a separate
gate. Pinned C/Rust/Haskell baseline sources remain available.
Existing benchmark reports retain their original source, binary, and host scope.

### Replaying native qualification and SDK smoke

Use the commands and provisioned environment from the
[native qualification workflow](../.github/workflows/native-qualification.yml)
at the revision being qualified. From the checkout root, invoke
`python3 -B tools/testing/run.py SUITE --report REPORT -- ARGS` (use `python`
on Windows). Use a fresh output directory and retain the framework report
alongside the producer's build reports, hashes, logs and any partial events.
The [POSIX qualification action](../.github/actions/posix-qualification/action.yml)
shows how the self-host group imports the candidate and starts its fresh rebuild.

| Where | Suite | Arguments after `--` | Evidence to inspect |
| --- | --- | --- | --- |
| macOS | `bootstrap-macos-native` | `.mlf-build/bootstrap-stage1` | Seed identity, native manager rebuild, fresh candidate, runner and timing/RSS report. For timing an older checkout, the helper uses that checkout's async bootstrap script. |
| Linux | `bootstrap-linux-llvm` | `.mlf-build/portable-llvm .mlf-build/linux-bootstrap .mlf-build` | Portable per-crate LLVM manifest and checksums, linked seed, native manager and candidate build. |
| POSIX self-host | `self-host-native` | None. Use the qualified candidate environment. | Check the producer chain, fresh build, LLVM and compiler binary fixed points. To test rejection, set `MLF_BUILD_REPORT` to an unrelated candidate's report in an isolated run. |
| Windows bootstrap | `bootstrap-windows-llvm` | `-Seed .mlf-build/portable-llvm -NativePrefix $env:MLF_NATIVE_PREFIX -Clang $env:MLF_CLANG -Output .mlf-build/windows-native` | Native seed and both stage reports. |
| Windows qualification | `windows-release-qualification` | `-Stage1 .mlf-build/windows-native/stage1 -Stage2 .mlf-build/windows-native/stage2 -NativePrefix $env:MLF_NATIVE_PREFIX -Clang $env:MLF_CLANG -Output .mlf-build/windows-evidence` | LLVM fixed points for both tools, each published executable against its own build artifact, stage 2 producer hashes, runtime, packages and parity. For a negative control, substitute an unrelated stage and retain its failure and unreached cases. |
| POSIX SDK | `sdk-smoke-posix` | `"$POSIX_SDK_DIRECTORY"` | Relocated installation, real tool execution and conflict handling. |
| Windows SDK | `sdk-smoke-windows` | `-Package $env:WINDOWS_SDK_DIRECTORY -Clang $env:MLF_CLANG -Output .mlf-build/smoke-work` | Relocation, standalone execution and package commands on Windows. |

For example, run the Linux bootstrap with the downloaded seed:

```sh
python3 -B tools/testing/run.py bootstrap-linux-llvm --report .mlf-build/linux-bootstrap.json -- \
  .mlf-build/portable-llvm .mlf-build/linux-bootstrap .mlf-build
```

The [POSIX packaging script](../tools/release/package.sh) and
[Windows packaging script](../tools/release/package-windows.ps1) retain
`smoke-framework.json` and `smoke.log` with the package. Attribute a result
to the platform and source named in its completed receipt. An interrupted
stage retains its partial events and original failure status.

For [checked library releases](checked-package-releases.md), the
[package workflow](../.github/workflows/package-release.yml) runs
`package-release-tests` when the manifest declares test targets. Discover them
with `python3 -B tools/testing/run.py package-release-tests --list -- --manifest "$PACKAGE_MANIFEST"`.
Execution takes the same manifest plus `--compiler`, `--manager` and
`--build-dir`. Inspect the fresh per-target rows before export or publication.

### Stable macOS qualification dependencies

All macOS stages of the cross-platform qualification use
`tools/release/setup-macos.sh` with the immutable Homebrew core revision in
`.github/macos-dependencies.env`. The script installs the pinned formula's
macOS 26 ARM64 bottles and their runtime dependency closure. It disables
mutable API/automatic-update resolution, uses its own clean formula checkout
while preserving the runner image's original tap, and reinstalls existing packages,
including matching versions, because a bottle rebuild can change bytes without
changing a package version. This setup is restricted to disposable GitHub-hosted
runners; it must not change a developer's Homebrew installation.

To update dependencies, review and update the core commit pin. The path-filtered
`Pinned macOS dependencies` workflow must then pass: it installs independently
on two hosted runners, compares every installed native dependency file, and
compiles and runs a small LLVM/GMP program. Shell fault tests run with
release metadata checks. The [dependency workflow](../.github/workflows/macos-dependencies.yml) runs
`python3 -B tools/testing/run.py macos-dependencies-record` on the producer.
After independent provisioning on the consumer it runs
`python3 -B tools/testing/run.py macos-dependencies-verify -- .mlf-build/producer-dependencies`
against the downloaded inventory. Full qualification remains required evidence
for the compiler itself. Shared-candidate native input hashes and path checks stay
unchanged and still reject any mismatch.
