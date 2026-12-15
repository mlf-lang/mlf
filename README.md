<p align="center">
  <picture>
    <source media="(prefers-color-scheme: dark)" srcset="./docs/assets/banner-dark.svg">
    <source media="(prefers-color-scheme: light)" srcset="./docs/assets/banner-light.svg">
    <img alt="MLF — Graphical Second-Order Polymorphism, Self-Hosting Native Compiler (eMLF → xMLF → LLVM)" src="./docs/assets/banner-dark.svg" width="100%">
  </picture>
</p>

<p align="center">
  <a href="https://github.com/mlf-lang/mlf/releases"><img src="https://img.shields.io/badge/Releases-786042?style=flat-square&labelColor=1c2128" alt="Releases"></a>
  <a href="./docs/reference.md"><img src="https://img.shields.io/badge/Docs-Language_Reference-2d4561?style=flat-square&labelColor=1c2128" alt="Language Reference"></a>
  <a href="https://github.com/mlf-lang/mlf/actions/workflows/ci.yml"><img src="https://img.shields.io/badge/CI-GitHub_Actions-2b504e?style=flat-square&labelColor=1c2128" alt="CI"></a>
  <a href="./papers/these-finale-english.txt"><img src="https://img.shields.io/badge/Theory-Yakobowski_2008-52456b?style=flat-square&labelColor=1c2128" alt="Thesis"></a>
  <a href="./LICENSE"><img src="https://img.shields.io/badge/License-BSD--3--Clause-3f4854?style=flat-square&labelColor=1c2128" alt="BSD-3-Clause License"></a>
</p>

**MLF is a lazy functional language with Haskell-style syntax and first-class
polymorphism.** You can pass a polymorphic function as an argument or store it
in a data structure without fixing the type at which it will be used.

The compiler, `emlf`, infers types with a graph solver and translates eMLF
source to **xMLF**, an explicit language with its own type checker. You can
inspect the translation, interpret an `IO` program, or compile it to native
code through LLVM. Both MLF and GHC can build the compiler and package
manager (`mlfpkg`) from the [same core sources](libraries/).

## A Taste of MLF

In [`choose-id.emlf`](examples/choose-id.emlf), `choose` takes two arguments
of the same type and returns the first. What type does `choose id` have?

```haskell
-- mlf:syntax mlf-haskell-v1
let choose = (\x y -> x) :: forall a. a -> a -> a
    id = \x -> x
 in choose id
```

MLF infers `forall (b >= forall a. a -> a). b -> b` (up to variable names).
The caller can choose the polymorphic identity type itself for `b`, or an
instance such as `Int -> Int`. The [self-application test](tests/pr-smoke/impredicative-self-application.emlf)
binds `g = choose id` and checks that `g g id 42` has type `Int`.

The compiler rejects `\f -> f f` without an annotation. In
[`impredicative.emlf`](examples/impredicative.emlf), the annotation on `f`
lets each occurrence use a different instance of its type:

```haskell
-- mlf:syntax mlf-haskell-v1
let id = \x -> x
    use = \(f :: forall a. a -> a) -> f f
 in use id
```

See also [a box holding a polymorphic function](examples/polymorphic-data.emlf)
and [an annotation with an inferred argument type](examples/partial-annotation.emlf).

## Install & Quickstart

On Linux or macOS, start at the root of a Git checkout. You need **GHC 9.14.1**,
Python 3, a C compiler, Clang/LLVM, the GMP development files and `pkg-config`.

The [GHC-hosted build](tools/shared/prepared-build.md) installs the compiler,
standard library and native runtime in a **fresh** directory. Skip this step
if you already have a matching installation on your `PATH`.

```sh
python3 tools/dev.py build-host --build-dir .mlf-build/host
export PATH="$PWD/.mlf-build/host/bin:$PATH"
```

Try the same [two-module program](examples/modules/Main.emlf) in the interpreter
and as a native executable. Both print `25`.

```sh
mkdir -p .mlf-build
emlf --run examples/modules/Main.emlf
emlf examples/modules/Main.emlf -o .mlf-build/points
./.mlf-build/points
```

You can also inspect the type of `choose id` and check its translation:

```sh
emlf --type examples/choose-id.emlf
emlf examples/choose-id.emlf > .mlf-build/choose-id.xmlf
emlf --check .mlf-build/choose-id.xmlf
```

`--type` prints the inferred source type. With no action flag, `emlf` writes
the xMLF term. `--check` prints its target type without repeating inference.
For interactive examples, try `emlf --run examples/io-hello.emlf` or
[Snake](docs/reference.md#snake-example) with `emlf --run examples/snake.emlf`.

For packaged tools, the [release guide](docs/releases.md) covers macOS ARM64,
Linux x64 and Windows x64. Check [GitHub Releases](https://github.com/mlf-lang/mlf/releases)
for available archives and checksums. On Windows, follow the
[PowerShell and MinGW Clang instructions](docs/windows.md).

## Build and run

To build the compiler **with MLF itself**, use the same prerequisites but
start here instead of running the quickstart. The
[bootstrap script](docs/shared-source/Bootstrap-and-CI.md#current-temporary-seed)
uses GHC-hosted tools to build the native stage-1 compiler and package manager.
Clang builds the C runner. The seed directory must be fresh.

```sh
python3 -B tools/shared/build_native_seed.py .mlf-build/native-stage1
export MLF_COMPILER="$PWD/.mlf-build/native-stage1/bin/emlf"
export MLF_PACKAGE_MANAGER="$PWD/.mlf-build/native-stage1/bin/mlfpkg"
```

If you already have matching stage-1 tools, set the two variables to their
absolute paths instead. Keep the runner beside the manager and the stage-1
tools separate from the output in `.mlf-build/bin/`. The checkout's `./mlfpkg`
launcher runs the selected manager.

```sh
./mlfpkg --timeout 21600 --locked build
./.mlf-build/bin/emlf --run examples/modules/Main.emlf
./mlfpkg --manifest examples/packages/mlf-package.json run hello
```

The [local package example](examples/packages/mlf-package.json) prints
`Hello, local packages!`. For a focused test, run
`./mlfpkg --timeout 21600 test --target unit`. Omit `--target unit` for all
[root test targets](mlf-package.json), including the six compiler campaigns
and both tuple/list targets. The `self-host` campaign checks a fresh rebuild
for a fixed point. The `packages` campaign uses `llvm-profdata`, and
`tuple-list-native` uses Python 3.

## Architecture at a Glance

- **Source.** Unmarked `.emlf` files use `mlf-haskell-v1`. The marker in the
  examples is optional. Use `::` for annotations and `:` for list cons.
  The compiler's shared `.hs` files require `shared-haskell-v1`.
  [Source syntax](docs/package-manager.md#select-a-source-syntax)
- **Inference.** Files, expressions and packages use the same crate compiler.
  It infers mutually dependent declarations together. Ordinary recursion
  needs no signature. Polymorphic recursion needs a declared interface.
  Algebraic data types can hold polymorphic fields; GADTs and existential
  fields are not supported. [Recursive bindings](docs/reference.md#recursive-bindings)
  · [Data types](docs/reference.md#algebraic-data-types)
- **Execution.** After xMLF checking, the LLVM backend erases types and
  removes [`newtype` wrappers](libraries/mlf-llvm/Bootstrap/LLVM/NewtypeErasure.hs)
  before optimization. The C runtime uses call-by-need evaluation and
  generational garbage collection. The [backend tests](tests/README.md)
  compare interpreter and native results, including the order of IO actions.
- **Reuse.** File builds can reuse checked declaration groups under
  `.mlf-build/cache/source-roots/`. Packages expose `.mlfci` interfaces and
  `.mlfco` checked objects. A native executable can link compatible native
  objects alongside checked IR. [Compilation and caching](docs/compiler-entry-unification.md)
- **Scheduling.** [`mlfpkg build`](docs/package-manager.md#build-strategies)
  defaults to multiple crates and a split schedule, preferring native objects
  when eligible. [`emlf build --plan`](docs/compiler-entry-unification.md#building-a-planned-target)
  defaults to multiple crates, a fused schedule and IR linking when neither
  the plan nor the command specifies a strategy.

## Documentation & Deep Dive

- [Language reference](docs/reference.md): modules, classes, pattern matching,
  `do` notation, local state and IO.
- [Package manager](docs/package-manager.md) and [crate compilation](docs/crate-compilation.md):
  manifests, dependencies, caching and linking.
- [Cooperative tasks](docs/async-task.md): typed fibers, timers and process scopes.
- [Contributing](CONTRIBUTING.md#developer-commands) and [CI](docs/ci.md#reading-the-pr-gate):
  developer commands, PR checks and native qualification.
- [Compiler benchmarks](tools/performance/full-compiler/README.md):
  compare cold builds on the same runner, separately from trend reports.
- [Theory and implementation](docs/reference.md#implementation-and-thesis-correspondence):
  how the compiler follows [Boris Yakobowski's thesis](papers/these-finale-english.txt).

## License

Released under the [BSD 3-Clause License](LICENSE).
