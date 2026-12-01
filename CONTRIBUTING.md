# Contributing

For routine cleanup, tool and test consolidation, or directory improvements,
follow the [daily housekeeping guide](docs/housekeeping.md).

Use issues for reproducible compiler or tooling defects and
[discussions](https://github.com/orgs/mlf-lang/discussions) for language design
and ecosystem questions. Include a small `.emlf` program, the command, expected
result, actual result, platform, and toolchain version.

## Developer commands

Run `python3 tools/dev.py --help` to see the build, test and benchmark entry
points. Paths in these commands are relative to the checkout root.

| Command | Work performed |
| --- | --- |
| `python3 tools/dev.py build` | Locked native package build using the selected stage-1 compiler and manager |
| `python3 tools/dev.py test` | Native package tests, with a six-hour timeout per build action |
| `python3 tools/dev.py test --target unit` | One native test target. Repeat `--target` to select more |
| `python3 tools/dev.py build-host` | Build the GHC-hosted compiler and fixed native standard library |
| `python3 tools/dev.py check-tools` | Developer command, paired benchmark, and worker cleanup tests |
| `python3 tools/dev.py bench compiler` | Compare fresh builds of the full runnable compiler by GHC and GHC-hosted MLF |
| `python3 tools/dev.py bench shapes` | Prepare the GHC-hosted bootstrap compiler, then run the standard MLF/GHC compilation matrix |
| `python3 tools/dev.py bench apps --baseline PATH --output DIR` | Build the native application benchmark driver, then compare the candidate, baseline and C implementations |

For native build and test, install a published seed, Clang, GMP, pkg-config
and BDWGC. Follow the [package manager guide](docs/package-manager.md) to
build the stage-1 tools. Set `MLF_COMPILER` and `MLF_PACKAGE_MANAGER` to their
absolute paths, and `MLF_GC_PREFIX` if required for your installation.
The native launchers also work directly without Python.

On macOS and Linux, interrupting `check-tools` stops the active test script
and its workers. On Windows the developer commands share the console. Use
Ctrl+C to interrupt the checks there. Forcibly terminating just the Windows
launcher process can leave its active Python script running.

The [full compiler benchmark](tools/performance/full-compiler/README.md#paired-native-compiler-builds)
measures both routes through native linking, with the same frozen shared source
closure in each route and dedicated fresh target directories.

The [compiler-shape benchmark](tools/performance/compiler-shapes/README.md)
runs on macOS and Linux with GHC 9.14.1. Preview the matrix with
`python3 tools/dev.py bench shapes list`. A fresh default run writes
`.mlf-build/compiler-shapes/summary.md` and `summary.csv`. To reuse the fixed
dependencies and record another comparison:

```sh
python3 tools/dev.py bench shapes --workdir .mlf-build/shape-repeat \
  --setup .mlf-build/compiler-shapes/setup/setup.json --family wide_case --size 128
```

The [application benchmark](tools/bench/README.md) uses the native
`tools/bench` package, BDWGC, GMP and pinned PCRE2. Supply a separate baseline
compiler and a fresh output directory. The candidate defaults to
`.mlf-build/bin/emlf`. Use `bench apps --help` for candidate, Clang, workload
and correctness-only selection. Workflow orchestration stays outside timed
compilations and application runs.

## Hosted compiler checks

CI builds one GHC O0 producer and passes its executable and evidence archive to
six backend jobs by artifact ID and SHA-256. Each job checks the producer against
its checkout and runs its own backend selection. The routine and parity jobs
independently restore or install the pinned GHC prefix and verify it against
the producer. Routine checks inspect the live compiler, and parity uses it to
build its corpus exporter and target checker. The other four consumers need
only the shared tools and host libraries. The O2 job
builds and verifies its own optimizer configuration independently.

On a main push, the O0 prepare job can publish O0 modules, and the optimizer
job can publish O2 modules and the pinned GHC installation. A cache can be
restored once its own producer job succeeds, including when another platform
fails. CI verifies the workflow, attempt, job and the uploaded digest receipt
against GitHub before authenticating the cache bytes. The builder compares
module contents, toolchain, configuration,
flags and object hashes, then runs a fresh module resolution and inferred type
audit. A missing or incompatible cross-run cache triggers a cold build. A missing
or invalid current-run producer fails the consuming job.

## Skipping pull request CI

Maintainers can apply the `ci:skip` label to skip automated test jobs on a
pull request. The required PR gate records the skip. Remove the label to
trigger the checks again. Pushes to `main` and manual runs follow their usual
CI settings.

## Where changes belong

- Put compiler and package-manager implementation in `libraries/mlf-*/`. The
  `bootstrap/` and `package/` directories contain executable entry points.
- Put compiler conformance cases and fixtures in [tests/](tests/README.md).
  The reusable assertion, case and runner APIs live in [testing/](testing/README.md).
- Put scalable compiler fixtures and their output oracles in
  [compiler-shapes](tools/performance/compiler-shapes/README.md). Application
  benchmark sources, inputs and pins live in [benchmarks/](benchmarks/README.md).
  The native application benchmark driver lives in [tools/bench/](tools/bench/README.md).
- Put GHC-hosted compiler construction and qualification in `tools/shared/`,
  release and packaging commands in `tools/release/`, and local results under
  the ignored `.mlf-build/` directory.

Use `./mlfpkg lock` after intentional manifest or source changes. Do not regenerate
independent test oracles from the compiler being tested. See
[test coverage](tests/README.md), [release instructions](docs/releases.md), and
[the changelog](CHANGELOG.md). Keep changes focused and explain the validation
performed in the pull request.
