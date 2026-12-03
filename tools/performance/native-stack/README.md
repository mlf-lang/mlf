# Native stack of ordinary monadic iteration

Run from the checkout root. Use a fresh output directory for each command.
Pin the producer, source, runtime, native compiler and libraries on both
sides. The GHC-hosted and self-hosted producers are separate configurations.

## Source and output checks

The smoke suite compiles the shared source against the actual
`Bootstrap.Std` and `Bootstrap.Types` definitions. The fixture receives
a mode and size at runtime. Select `--opt O0` or `--opt O2` for the LLVM
translation unit. The matching runtime C translation unit uses O2 in both.

```sh
python3 tools/testing/run.py native-iteration -- \
  --compiler "$E" --opt O0 --gc-stress --output "$OUT/small-O0"
python3 tools/testing/run.py native-iteration -- \
  --compiler "$E" --opt O2 --gc-stress --output "$OUT/small-O2"
```

`--gc-stress` also runs 65,536 writes against the repository's no-interior-
pointers GC driver, checks both final strings and requires a positive observed
collection count. The binary used for stack measurement has its ordinary main.
The small cases exercise first error, poisoned tail, forced and unused payloads,
IO event order, polymorphic discard and an escaping continuation run twice.
The custom Monad counts each bind and return. Its separate dynamic case uses a
runtime-selected operation inside bind. Independent oracles live in `iteration.py`.

On Windows use the same Python entry from a native Windows environment with
the configured producer, Clang and runtime dependencies. For example, after
the repository's `tools/release/setup-windows.ps1` setup, run in PowerShell:

```powershell
python tools/testing/run.py native-iteration -- --compiler $E --clang $env:MLF_CLANG --native-prefix $env:MLF_NATIVE_PREFIX --opt O0 --gc-stress --output "$Out/small-O0"
python tools/testing/run.py native-iteration -- --compiler $E --clang $env:MLF_CLANG --native-prefix $env:MLF_NATIVE_PREFIX --opt O2 --gc-stress --output "$Out/small-O2"
```

Keep the default PE stack reserve. Read it with `llvm-readobj --file-headers`.
A Windows stack overflow has NTSTATUS `0xC00000FD`. Preserve the full Windows
process exit code and the executable hash.

## Linux x86-64 high-water measurement

With an 8 MiB soft stack limit, first calibrate the tracer. Then run small and
deep inputs on the same executable. A budget of 65,536 bytes in this example
allows startup variation, ASLR, page rounding and collector startup. The gate
compares the maximum and minimum upper bounds for each mode over the requested
sizes. It also requires every expected exit code and output. Save the series
together with the budget, since the finite range determines what it tests.

```sh
ulimit -s 8192
python3 tools/performance/native-stack/calibrate.py --output "$OUT/calibration"
python3 tools/performance/native-stack/iteration.py --program "$OUT/small-O2/iteration" \
  --pages --sizes 1024 4096 32769 100000 1000000 --modes mapM_ discard either st io fold mutual \
  --max-growth-bytes 65536 --output "$OUT/scale-O2"
```

Use `--observe` directly on `iteration.py` to record baseline failures while
continuing through the remaining sizes. `non-tail` computes a strict sum with
`foldr`. The pending additions consume stack on the baseline. The early-failure
case stops at item three, so raising its input size does not increase the work
past that point.

The tracer stops its own child at exec and exit and forwards signals. It reads
only the initial thread's `[stack]` mapping and present/swapped bits in the Linux
page table. The receipt reports a lower and upper bound on the deepest touched
stack address below the kernel's initial SP. Resolution is one page. It includes
startup, runtime, GC and any signal handlers on that stack. Other thread stacks,
heap allocations and RSS are outside the measurement. Use this with ordinary
grow-down stacks which retain touched pages through exit. Explicit stack
prefaulting, alternate stacks, dropping stack pages or large untouched frame
reservations require different accounting.

Calibration uses a live 256-byte recursive frame and a volatile shallow loop. It
checks identical output, status and main-to-leaf RSP displacement with the
tracer on and off, the recursive overflow signal, shallow depth and the scale of
recursive growth. The tracer introduces no calls or breakpoints in the child.
The measurements do not provide CPU timings. In particular a bounded native stack
does not establish bounded heap usage by a list-producing traversal.

The minimal foldM fixture uses the last input as accumulator, avoiding a deferred
sum. Its independent answer is n for each nonnegative size.

```sh
"$E" --no-prelude -i libraries/mlf-foundation --emit-llvm-gc tests/fixtures/native-stack/FoldM.hs > "$OUT/fold.ll"
clang -O2 -std=c11 $(pkg-config --cflags bdw-gc gmp) -c runtime/mlf_runtime.c -o "$OUT/runtime.o"
clang -O2 -Wno-override-module "$OUT/fold.ll" "$OUT/runtime.o" $(pkg-config --libs bdw-gc gmp) -lm -o "$OUT/fold"
python3 tools/performance/native-stack/stack_pages.py "$OUT/fold-1m.json" "$OUT/fold" 1000000
python3 tools/performance/compiler-shapes/bench.py list --family ordinary_monadic_fold --size 17
```

## Historical ClassDemand

```sh
python3 tools/performance/native-stack/class_demand.py --compiler "$E" --output "$OUT/original"
python3 tools/performance/native-stack/class_demand.py --compiler "$E" --module current --output "$OUT/workaround"
```

For baselines that exhaust the stack add `--observe`. The original mode checks
both the module from `4a843ace^` and the historical fixture against their fixed
SHA-256 digests. A shallow clone may supply that module with
`--historical-source FILE`. Both versions build the same reachable foundation
library and a separate checked inference library before compiling Main. The
three probes expect the count twice or the first missing dependency at the end
of the input, at 17 and 32,769 nodes. Preserve the crate boundaries when
comparing producers. The single-module-source CLI inlines across a different
compilation boundary.

Use `--emit-only` to produce the same checked-library LLVM on another host.
The receipt records the SHA-256 of the source, interfaces and `main/output.ll`.
For a scaling run, `--sizes 17 1024 4096 32769 100000 1000000` replaces the
historical input-size selector after checking the original fixture digest.
The three probes keep their bodies and independent output oracles. Run the
unmodified small/deep fixture separately to retain the historical comparison.

## Shared results and short-circuiting folds

The companion suite `native-mixed-demand` exercises two consumers of the
same `mapM`, both through a shared function and through a shared lazy let.
Reading the list checks all mapped integers. The discarded branch returns a
distinct error at size four, after running the traversal. The IntMap right fold
checks the full predicate, stops before a poisoned value, and forces that same
value in a separate failing case. By default each discard route and both the
full and short-circuited tree traverse a million-item input as a regression
gate. A three-way algebraic case chooses whether to read, discard or skip a
shared result. Its discard and skip branches also receive a million-item input.
Explicit sizes override that matrix.

```sh
python3 tools/testing/run.py native-mixed-demand -- --compiler "$E" --opt O0 --output "$OUT/mixed-O0"
python3 tools/performance/native-stack/mixed_demand.py --program "$OUT/mixed-O0/iteration" \
  --pages --sizes 1024 4096 32769 100000 1000000 \
  --modes map-drop map-let-drop route-drop route-skip tree tree-short \
  --max-growth-bytes 65536 --output "$OUT/mixed-depth"
```

## Generated-program costs

Use both GHC-hosted tools for one comparison and both MLF-native tools for
another. For each comparison run both LLVM optimization levels on the same
machine with the same checkout and native libraries.

```sh
python3 tools/performance/native-stack/program_cost.py \
  --parent "$PARENT" --candidate "$CANDIDATE" --opt O2 \
  --sizes 0 4096 8192 --repeats 7 --output "$OUT/cost-O2"
```

The harness checks every exit and stdout against the source oracle, including
the input of size zero. The two executables alternate order across rounds.
Each ordinary process supplies its user and system CPU time and peak RSS via
`wait4`. A separate link of the same LLVM object reads `GC_get_total_bytes`
once at exit. This counts collector allocation volume, including startup.
`build.json` identifies sources, producers, LLVM and binaries. `runs.jsonl`
retains every sample and `summary.json` reports medians. Each producer must
complete the selected sizes on the host for its costs to be comparable.

Compiler eligibility, stack bounds and matched measurements are in
[the lowering report](results.md).

## Full cold build and link

Use the same clean source checkout for both arms. Pair the compiler and
package manager from the same revision and producer. Give each run a fresh
build and artifact-cache directory. The two executable targets share dependency
artifacts within a run. Set `MLF_BUILD_RUNNER` to the same native runner on
both arms. The M4 comparison used the following invocation from the frozen
`127f915c` checkout.

```sh
GC_FREE_SPACE_DIVISOR=4 "$MANAGER" --manifest "$SRC/mlf-package.json" \
  --compiler "$COMPILER" --runtime "$SRC/runtime/mlf_runtime.c" \
  --clang "$CLANG" --pkg-config "$PKG_CONFIG" --gc-prefix "$GC_PREFIX" \
  --locked --jobs 1 --timeout 21600 --crate-layout multi --schedule fused \
  --link-mode native --build-dir "$OUT/build" --cache-dir "$OUT/cache" \
  build --target emlf --target mlfpkg
```

Record elapsed time around the manager process, wait for its exit, and retain
user CPU, system CPU and peak RSS from `wait4`. The kernel filesystem cache may
be warm. Each target writes `compiler-report.json` under the invocation's
jobs directory, including dependency compilation, native libraries, LLVM
emission, object compilation, runtime and native link times.
