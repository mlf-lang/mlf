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

Hindley–Milner type inference reaches a fundamental ceiling at first-class, impredicative polymorphism: once polymorphic functions are passed as arguments, stored inside data structures, or returned from higher-order combinators with the expressiveness of System F, principal type inference without pervasive annotations is traditionally lost. **MLF**—graphical second-order polymorphism, introduced by Didier Rémy and Boris Yakobowski—proved that principal inference survives beyond Hindley–Milner when polymorphic types and binding bounds are represented as **directed acyclic graphs** rather than syntax trees.

**`mlf-lang/mlf`** brings that theory from paper into a practical, **self-hosting native programming language** built on a **Haskell 2010 surface baseline**. Its compiler (`emlf`) performs graph-based inference and type-class dictionary resolution, elaborates every program into explicit, **independently type-checked `xMLF`**, and compiles to native code through **LLVM IR** and a compact C11 runtime—paired with **`mlfpkg`**, a native crate package manager written in MLF itself.

---

## A Taste of MLF

In [`choose-id.emlf`](examples/choose-id.emlf), `choose` takes two arguments
of the same type and returns the first. What type does `choose id` have?

```haskell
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
let id = \x -> x
    use = \(f :: forall a. a -> a) -> f f
 in use id
```

See also [a box holding a polymorphic function](examples/polymorphic-data.emlf)
and [an annotation with an inferred argument type](examples/partial-annotation.emlf).

Ordinary `.emlf` files use [`mlf-haskell-v1`](docs/reference.md#source-language)
by default. This profile follows Haskell syntax for declarations and
expressions. MLF extends types and annotations with `forall (a >= T).`,
`forall (a = T).`, `exists`, `bot`, impredicative and qualified type arguments,
and `(x :: Annotation)` parameter signatures. The
[formatter check](docs/shared-source/Formatter-Compatibility.md) covers named
pure-Haskell `.emlf` modules with Ormolu 0.9.0.0.
The `-- mlf:syntax mlf-haskell-v1` header is optional. The compiler rejects
`legacy-emlf-v1`. The compiler's shared `.hs` files use
[`shared-haskell-v1`](docs/shared-source/README.md#contract), a dual-host
portability subset compiled by both GHC 9.14.1 and `emlf`.

## Install & Quickstart

With `emlf` on your `PATH`, try an expression without creating a project:

```sh
emlf --run --expr 'printInt 42'
```

**From source on Linux or macOS**, start at the root of a fresh checkout with
GHC 9.14.1, Python 3, Clang/LLVM, GMP development files and `pkg-config`.
The following builds a GHC-hosted compiler with the
[native standard library](tools/shared/prepared-build.md). You don't need an
existing MLF compiler.

```sh
python3 tools/dev.py build-host --ghc-jobs 2
export PATH="$PWD/.mlf-build/shared-ghc/bin:$PATH"
```

Keep the installation in place. To build again, use `--build-dir` with a
fresh directory and select its `bin` directory instead.

**For prebuilt tools**, check [GitHub Releases](https://github.com/mlf-lang/mlf/releases)
for a matching archive. Verify its checksum and check the
[platform requirements](docs/releases.md#install-a-release) for your version.
Windows uses [native `.exe` tools and PowerShell](docs/windows.md).

From the checkout root, inspect a type and run the same
[multi-module program](examples/modules/Main.emlf) two ways. Both runs print `25`.

```sh
emlf --type examples/choose-id.emlf
emlf --run examples/modules/Main.emlf
mkdir -p .mlf-build
emlf examples/modules/Main.emlf -o .mlf-build/points
.mlf-build/points
```

The `-o` command prints the path to `receipt.json`. It records the output
hash and whether the compiler reused the runtime.
See the [experimental Darwin arm64 backend](docs/native-build.md) for
direct object generation, separate compilation and LLVM fallback.

To inspect xMLF, save it to a file. `--check` prints the checked target type
without repeating source inference:

```sh
emlf examples/choose-id.emlf > .mlf-build/choose-id.xmlf
emlf --check .mlf-build/choose-id.xmlf
```

## Build and run

To build **native MLF tools** on Linux or macOS, use the same prerequisites
as above. This is a separate route: you don't need to run `build-host` first.
The bootstrap uses GHC to build stage 0, then stage 0 to build a native
stage-1 compiler and package manager. Start with a fresh seed directory:

```sh
python3 -B tools/shared/build_native_seed.py .mlf-build/native-stage1
export MLF_COMPILER="$PWD/.mlf-build/native-stage1/bin/emlf"
export MLF_PACKAGE_MANAGER="$PWD/.mlf-build/native-stage1/bin/mlfpkg"
```

If you already have a matching native pair, set those two variables to its
absolute paths. Keep `mlf-build-runner` beside the manager. Leave the seed
separate from the new tools in `.mlf-build/bin`, even when rebuilding.

On Linux, use the [native CI stack setting](tools/release/native-environment.sh)
for self-compilation. The subshell leaves your shell's stack limit unchanged.

```sh
(
  if [ "$(uname -s)" = Linux ]; then ulimit -s unlimited || exit 1; fi
  ./mlfpkg --timeout 21600 --locked build
)
.mlf-build/bin/emlf --run examples/modules/Main.emlf
./mlfpkg --manifest examples/packages/mlf-package.json run hello
```

The last command builds and runs a [local package](examples/packages/)
that imports a library and prints `Hello, local packages!`. The checkout's
`./mlfpkg` launcher uses the selected package manager. Put global options
such as `--jobs N` before the command.

For a focused check, run `./mlfpkg --timeout 21600 test --target unit`.
Omit `--target unit` to run all [root tests](tests/README.md). See the
[package manager guide](docs/package-manager.md#build-and-test-this-compiler)
for prerequisites and build reports.

## Architecture at a Glance

- **Source and inference.** The [language](docs/reference.md) supports modules,
  algebraic data types, `newtype`, type classes, `do` notation, local state
  and `IO`. Files, expressions and package targets share a
  [crate compiler](docs/compiler-entry-unification.md) that groups mutually
  dependent declarations for inference.
- **Checked programs.** The [xMLF checker](libraries/mlf-xmlf/Bootstrap/X/Check.hs)
  checks explicit type operations independently of inference. The interpreter
  and LLVM backend consume checked programs. The [C runtime](runtime/)
  implements lazy evaluation, GMP-backed `Integer` and a built-in generational
  garbage collector with a nursery and a mark-and-sweep old generation.
  Current source builds no longer depend on BDWGC.
- **Packages.** [Crate interfaces](docs/crate-compilation.md) (`.mlfci`) expose
  types to downstream crates. Checked objects (`.mlfco`) carry implementations.
  Ordinary [`mlfpkg build`](docs/package-manager.md#build-strategies) defaults
  to separate crates and a split schedule; it can link compatible native
  objects or use checked IR. [`emlf build --plan`](docs/compiler-entry-unification.md#building-a-planned-target)
  defaults to `multi/fused/ir` when neither the plan nor the command sets
  a strategy.

## Performance and further reading

- **Compiler builds:** The [performance dashboard](https://mlf-lang.github.io/mlf-perf/)
  tracks cold compile-and-link times for one frozen workload against GHC.
  It separates GHC-hosted and native MLF, each using a direct fused plan or a
  split package build. Use the [same-runner comparison](docs/ci.md#frozen-build-trends-and-qualification)
  to evaluate a change; individual trend points are not paired measurements.
- **Generated programs:** The [application benchmarks](tools/bench/README.md)
  compare compilation time and execution time separately against C.
  To investigate a compiler bottleneck, use the
  [compiler shape benchmarks](tools/performance/compiler-shapes/README.md).
- **Libraries:** [Scoped tasks](docs/async-task.md) and
  [subprocesses](docs/async-process.md).
- **Theory:** [Boris Yakobowski's thesis](papers/these-finale-english.txt)
  and its [correspondence with the implementation](docs/reference.md#implementation-and-thesis-correspondence).
- **Contributing:** [Developer commands](CONTRIBUTING.md#developer-commands)
  and [how to read CI results](docs/ci.md#reading-the-pr-gate).

## License

Released under the [BSD 3-Clause License](LICENSE).
