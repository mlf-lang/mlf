# Native object backend (mlf-ncg)

LLVM remains the CLI default when `--backend` is omitted. A matching `emlf`
and `mlfpkg` can select `--backend=mlf-ncg` to lower checked MLF code directly
to native relocatable objects inside the compiler—Mach-O on macOS `arm64`,
ELF on Linux `x86_64` and `arm64`, and PE/COFF on Windows `x86_64`—emitting
per-function `"MSM1"` precise GC stack maps enabled by default at runtime
(including Win64 SEH stack walking on Windows `x86_64`). LLVM remains
available through `--backend=llvm` or per-crate mixed linking.

## Build a program

From the repository root with [the tools on PATH](../README.md#install--quickstart),
Clang, GMP and `pkg-config` available, choose a fresh working directory.

```sh
work=$(mktemp -d)
emlf build --backend=mlf-ncg examples/modules/Main.emlf \
  -o "$work/points" --build-dir "$work/points-build"
"$work/points"
```

The program prints `25`. The compiler prints the path to
`points-build/receipt.json`. Check `complete`, `backend`, `producer`,
`object` and `user_object_sha256`. Direct compilation records one object job
and zero LLVM jobs. The command list includes a target probe, any C
runtime compilation and the final link. Clang can still drive the system
linker. Installed providers can be produced independently of the user
program's backend. See [prepared installations](../tools/shared/prepared-build.md).

To request the object alone, supply a program of type `IO ()` (and optionally
`--target TRIPLE` for `arm64-apple-macos`, `aarch64-unknown-linux-gnu`,
`x86_64-unknown-linux-gnu`, or `x86_64-pc-windows-gnu`):

```sh
emlf --emit-object --object "$work/main.o" examples/modules/Main.emlf
```

This emits a relocatable object directly (defaulting to `arm64-apple-macos`
when `--target` is omitted), including on a host without a target linker. The
executable build checks the host and target before publishing a program.

## Compile and link separate crates

With the matching `mlf-build-runner` installed or selected through
`MLF_BUILD_RUNNER`, the example below builds two libraries and a root.
It prints `Hello, local packages!`.

```sh
mlfpkg --manifest examples/packages/mlf-package.json \
  --compiler "$(command -v emlf)" --runtime "$PWD/runtime/mlf_runtime.c" \
  --build-dir "$work/direct" --cache-dir "$work/cache" --jobs 1 \
  --backend=mlf-ncg build --target hello \
  --crate-layout multi --schedule split --link-mode native
"$work/direct/bin/hello"
```

For a mixed-link test, repeat the command with a new build directory
and add `--backend-crate greeting/0.1.0/library=llvm` before `build`.
To reverse the test, use `--backend=llvm` and
`--backend-crate greeting/0.1.0/library=mlf-ncg`. Use the checked crate
ID from the build report. The root in this example is
`local-packages-example/0.1.0/target-hello`. The manager rejects duplicate
overrides and overrides for unselected crates. Per-crate overrides
require multi-crate native linking.

The standalone object and library stages also accept an admitted interface.
The package manager constructs native requests with pinned dependencies,
contracts, target identity and output paths. For diagnostics, use the
actual request and arguments from a retained build. Work paths in the
command history can be temporary.

```text
emlf build --emit object --object PATH SPEC -o PREFIX
emlf build --emit object --object PATH --interface FILE.mlfci [--cache DIR --query-report FILE]
emlf build --emit object --object PATH --interface FILE.mlfci --native-request FILE
emlf build --emit library-object --object PATH SPEC -o PREFIX --native-request FILE [--closure-report FILE]
emlf build --emit library-object --object PATH FILE.mlfci --native-request FILE
```

`-o PREFIX` names checked metadata. `--object PATH` names a separate
binary output. Keep it separate from inputs, reports and their temporary
files. Use a fresh directory for each diagnostic run.

## Verify the build or switch back

* Check `build-report.json` for `complete`, `toolchain.backend`,
  `toolchain.backend-crates` when present, and the actual `commands`.
  Direct and mixed builds include a `codegen` row per object. Compare
  each object's SHA-256 and producer with the retained cache files.
  For a cold direct job, `emitted_path` ties the compiler invocation to the
  published `object.path`. The object task verifies the compiler's output.
* Check `probes` separately. A C target probe may ask Clang for the
  platform's data layout. Direct MLF jobs write `unit.o` or `program.o`
  without a corresponding `.ll`. Mixed builds also contain the requested
  LLVM jobs. Check `dependency_modes` for checked IR use and the reason.
* Repeating a build can reuse checked metadata and validated objects.
  The direct object key incorporates compiler and target identity,
  object format, CPU, ABI and code generation inputs. A changed dependency
  contract or damaged object can cause a cache miss.
* For a failing job, inspect its command, stdout and stderr in the report.
  A direct lowering failure stops the build. To reproduce with LLVM,
  select `--backend=llvm`, remove all overrides and use fresh build and
  cache directories. The separate `--ncg TOOL` option selects the external
  LLVM-to-object tool and conflicts with explicit backend selection.
  LLVM PGO options are incompatible with direct generation.

Run [the package regression](../tests/direct-package/run.py) with
`--emlf PATH --mlfpkg PATH --runner PATH` to check command provenance,
mixed links, cache repair and source-free emission. On supported hosts
(macOS `arm64`, Linux `arm64`/`x86_64`, and Windows `x86_64`) it exercises
direct and mixed builds; on unsupported hosts it checks cross-emission,
rejection of native package selection and the LLVM control.
