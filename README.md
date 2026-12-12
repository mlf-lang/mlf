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

Unannotated programs infer principal types exactly as in Hindley–Milner, while minimal local annotations unlock full first-class impredicative polymorphism without call-site ceremony.

**Higher-order impredicative application** ([`examples/choose-id.emlf`](examples/choose-id.emlf) and [`examples/impredicative.emlf`](examples/impredicative.emlf)):

```haskell
-- mlf:syntax mlf-haskell-v1
let choose = (\x y -> x) :: forall a. a -> a -> a
    id = \x -> x
 in choose id
```

In Hindley–Milner, applying `choose` to `id` forces `a` to instantiate to a monotype. MLF instead shares `(forall b. b -> b)` as a flexible graph bound (`forall (a >= forall b. b -> b). a -> a`), and permits higher-rank parameters to apply polymorphically to themselves:

```haskell
-- mlf:syntax mlf-haskell-v1
let id = \x -> x
    use = \(f :: forall a. a -> a) -> f f
 in use id
```

**First-class polymorphic values in algebraic data types & partial annotations** ([`examples/polymorphic-data.emlf`](examples/polymorphic-data.emlf) and [`examples/partial-annotation.emlf`](examples/partial-annotation.emlf)):

```haskell
-- mlf:syntax mlf-haskell-v1
data Box a = Box a

let boxed = Box (\x -> x) :: Box (forall a. a -> a)
 in case boxed of
  Box f ->
    let id = f :: forall a. a -> a
        number = id 42
    in id True
```

```haskell
-- mlf:syntax mlf-haskell-v1
-- The existential argument type is inferred; the result remains polymorphic.
((\x -> \y -> y) :: exists a. a -> (forall b. b -> b)) 42
```

---

## Architecture at a Glance

```text
eMLF Source ──▶ Graph Inference ──▶ Explicit xMLF ──▶ xMLF Checker ──▶ LLVM / C11
(.emlf/.hs)     & Class Lowering    (coercions Λ)     (α-equiv/erase)  or Interp
```

- **Graphical Inference & Verifiable Core** — `Bootstrap.Graph` and `Bootstrap.Constraint` embed source terms and partial annotations (`forall`, `exists`) into a graphical constraint DAG, solve unification and instance edges in dependency order, and elaborate post-inference into explicit `xMLF`. Before any backend runs, a standalone checker (`Bootstrap.X.Check`) verifies all eight `xMLF` type-computation rules using only alpha-equivalence and confirms that erasing types and computations yields the exact resolved source term.
- **Haskell 2010–Based Surface Language** — Algebraic data types, single- and multi-parameter type classes with contextual recursive instances, module namespaces with qualified and selective imports, layout-sensitive `do` notation, local mutable state, console/file `IO`, and cooperative scoped fibers (`Async.Task`).
- **LLVM Native Backend & Dual Execution** — Checked `xMLF` lowers after type erasure to native closures and saturated workers compiled via Clang/LLVM (`-O2`), backed by a small C11 runtime supporting call-by-need thunks, tagged 64-bit `Int` and nullary constructors, GMP-backed unbounded `Integer`, and length-delimited UTF-8 strings (currently using BDWGC for heap allocation and collection). An `xMLF` interpreter executes the same checked target programs directly, and backend tests require identical outcomes and ordered `IO` traces across both backends.
- **Self-Hosting Crate Toolchain (`mlfpkg`)** — Both `emlf` and `mlfpkg` are implemented in MLF across shared crates under [`libraries/mlf-*/`](libraries/) and verified to a fresh LLVM self-hosting fixed point on **macOS ARM64**, **Linux x64**, and **Windows x64** (native `.exe` executables without WSL or MSYS). `mlfpkg` compiles each library or executable as a crate: modules within a crate may import one another cyclically, value declarations are inferred in deterministic dependency SCCs, and builds emit versioned `.mlfci` interface metadata (enabling downstream inference without upstream source) alongside `.mlfco` checked SCC objects.

---

## Install & Quickstart

Developer-preview native archives for **macOS ARM64**, **Linux x64**, and **Windows x64** (with `SHA256SUMS`) are documented in [Versions and releases](docs/releases.md) and published under [GitHub Releases](https://github.com/mlf-lang/mlf/releases).

With an installed `emlf` and `mlfpkg` toolchain:

```sh
# Print the inferred source type (including class constraints)
emlf --type examples/choose-id.emlf

# Interpret a multi-module IO program directly (prints 25)
emlf --run examples/modules/Main.emlf

# Compile eMLF through checked xMLF and LLVM IR to a native executable
emlf examples/snake.emlf -o snake

# Emit and independently verify explicit xMLF without invoking inference
emlf examples/choose-id.emlf > choose-id.xmlf
emlf --check choose-id.xmlf

# Build, link, and run a manifest-driven package target
mlfpkg --manifest examples/packages/mlf-package.json run hello
```

## Build and run

Native builds require **Clang/LLVM**, **GMP**, **`pkg-config`**, and **BDWGC**. Creating a fresh stage-0 bootstrap seed from source additionally uses **GHC 9.14.1** and **Python 3** (for native Windows `.exe` bootstrap via PowerShell and `mlfpkg.ps1` / `mlfpkg.cmd`, see [`docs/windows.md`](docs/windows.md); for unified developer entry points, see [`CONTRIBUTING.md`](CONTRIBUTING.md#developer-commands)).

From the repository root, build the stage-1 native seed, compile the native `emlf` and `mlfpkg` tools, and verify sample programs:

```sh
export MLF_GC_PREFIX=/absolute/path/to/bdwgc-install
python3 -B tools/shared/build_native_seed.py .mlf-build/native-stage1
export MLF_COMPILER="$PWD/.mlf-build/native-stage1/bin/emlf"
export MLF_PACKAGE_MANAGER="$PWD/.mlf-build/native-stage1/bin/mlfpkg"
./mlfpkg --compiler "$MLF_COMPILER" --timeout 21600 build
export EMLF_BIN="$PWD/.mlf-build/bin/emlf"
"$EMLF_BIN" --type examples/choose-id.emlf
printf 'Ada\n' | "$EMLF_BIN" --run examples/io-hello.emlf
"$EMLF_BIN" --run examples/modules/Main.emlf
```

Only initial seed creation requires GHC and Python. With an existing qualified stage-1 `MLF_COMPILER` and `MLF_PACKAGE_MANAGER` pair kept in their separate seed directory, rebuild native tools directly with `./mlfpkg --locked build` (pass `--jobs N` before `build` to bound concurrent build actions).

Run an individual native test target or all six verification groups (`unit`, `packages`, `self-host`, `parity`, `backends`, and `port`):

```sh
./mlfpkg --compiler "$MLF_COMPILER" --timeout 21600 test --target unit
./mlfpkg --compiler "$MLF_COMPILER" --timeout 21600 test
```

---

## Documentation & Deep Dive

- **[Language & Implementation Reference](docs/reference.md)** — Complete `mlf-haskell-v1` grammar, layout rules, standard prelude, `xMLF` checking rules, thesis correspondence table, and historical verification records.
- **[Installation & Releases](docs/releases.md)** — Platform archives (`macos-arm64`, `linux-x64`, `windows-x64`), runtime dependencies, checksums, and release qualification gates.
- **[Package Manager (`mlfpkg`)](docs/package-manager.md)** & **[Crate Compilation](docs/crate-compilation.md)** — `mlf-package.json` manifest schema, `.mlfci` / `.mlfco` artifacts, SCC inference queries, and crate linking.
- **[Native Windows Toolchain](docs/windows.md)** — Native `.exe` compiler and package manager setup, MinGW Clang linking, and SDK activation.
- **[Cooperative Typed Tasks](docs/async-task.md)** — Scoped fibers, typed completion endpoints, monotonic timers, and subprocess supervision (`Async.Task` & `Async.Process`).
- **[Test Suites & Conformance](tests/README.md)** — Native test harness, independent Algorithm W typability oracle, *A Quick Look at Impredicativity* Figure 12 suite, and interpreter/LLVM parity checks.
- **[Contributing & Benchmarks](CONTRIBUTING.md)** — `python3 tools/dev.py` workflow, shared-source conventions, and paired compiler-shape benchmarks.
- **[Foundational Thesis](papers/these-finale-english.txt)** — Boris Yakobowski, *Graphical types and constraints — second-order polymorphism and inference* (2008).

## License

Released under the [BSD 3-Clause License](LICENSE).
