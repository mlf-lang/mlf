# CPU ray tracer baseline

On this Apple M4, LLVM rendered 2.52 million pixels/s and NCG 1.41 million.
The largest measured difference is 76,978,481 additional heap-boxed
`Double` values on NCG. Both backends allocate the same number of vector
and hit records. This is a single-host baseline for [#622](https://github.com/mlf-lang/mlf/issues/622).

## Reproduce

Build the matching bootstrap compiler as in [README.md](README.md). From
the repository root, run the following on an idle machine. Use a fresh
output directory. The JSON contains each command, sample and stats stream.

```sh
python3 -B benchmarks/raytracer/run.py --mode full --repeats 6 --out /tmp/ray-full
```

The six timed rounds on 2026-12-31 used Git HEAD
`3ee8dcb2d35b201ac4eb1acd423feef44fbe9022` plus the four program sources
and the original driver (index tree `833d0bad86c9fa5a70900707e740340a6b0500bd`).
The SHA-256 of that `run.py` was
`72db8d6440d02ff94c93e17e96b30b853024d93cfd9facc252f48ac5c8abf376`.

The current driver makes the NCG target explicit, protects output files
and cleans the environment for metadata commands. The four source files
are byte-identical. On the same M4, both the smoke and untimed 1080p
builds with `--target arm64-apple-darwin27.3.0` reproduced all four
executable SHA-256 values from the timed run. The tables retain those
original six rounds.

All four backends passed the nine probes, streaming checksums and
byte-for-byte P6 comparisons at both sizes on macOS arm64 and Linux
x86_64 (`x86_64-pc-linux-gnu`). The Linux run checked correctness only.
Linux arm64 was not run.

* Apple M4, 10 CPU cores, 16 GiB, macOS 27.3.1 arm64 (26C91), low power
  mode off. Python 3.9.6, Apple Clang 21.0.0, GHC 9.14.1, emlf 0.3.0
  built with `--bootstrap-only --optimization 2 --ghc-jobs 2`.
* C uses `clang -O3 -std=c11 -ffp-contract=off`. GHC uses
  `-O2 -fforce-recomp -rtsopts`. MLF uses `--emit-object --object` for
  NCG and `--emit-llvm` followed by Clang
  `-O2 -ffp-contract=off -Wno-override-module -c` for LLVM. Both link
  the same freshly compiled C11 runtime (`-O2 -fno-omit-frame-pointer`),
  GMP, libm, pthread and libdl. No LTO or native CPU tuning.
* All four returned `181975647` at 96 × 54 and `611491833` at 1920 × 1080.
  Separate P6 runs matched byte for byte at both sizes. At 1080p, 714,141
  primary rays missed, 300,164 hit spheres and 1,059,295 hit ground.
  24,163 crossed more than one sphere. Of 1,286,583 shadow rays, 45,136
  were occluded. These counts come from a separate scalar replay against
  all 2,073,600 output pixels.
* Both MLF objects also completed full `check` and `ppm` with identical
  output under 2 MiB and 8 MiB stacks. Separate links set Mach-O
  `LC_MAIN.stacksize` to 2,097,152 or 8,388,608 bytes and the process
  soft and hard limits to the same value.

## 1080p end-to-end wall time

One warmup per backend. Six serial rounds, odd rounds left to right,
even rounds right to left. Each cell is a fresh process running
`full check`, including startup, one checksum line and shutdown.
No image I/O, stats or profiling in the timed processes.

| Round | C ms | GHC ms | mlf-ncg ms | mlf-llvm ms | Host idle | End load (1 / 5 / 15 min) |
|---:|---:|---:|---:|---:|---:|---|
| 1 | 25.762 | 94.588 | 1474.479 | 828.040 | 85.29% | 2.55 / 2.40 / 2.41 |
| 2 | 32.113 | 119.174 | 1471.254 | 818.586 | 85.93% | 2.51 / 2.40 / 2.41 |
| 3 | 25.684 | 94.485 | 1466.636 | 822.780 | 85.67% | 2.51 / 2.40 / 2.41 |
| 4 | 30.538 | 129.696 | 1468.924 | 815.107 | 85.91% | 2.47 / 2.39 / 2.40 |
| 5 | 25.583 | 94.425 | 1475.960 | 825.891 | 85.82% | 2.47 / 2.39 / 2.40 |
| 6 | 32.947 | 113.869 | 1483.644 | 822.430 | 85.38% | 2.43 / 2.38 / 2.40 |
| **Median** | **28.150** | **104.229** | **1472.866** | **822.605** | | |
| Min | 25.583 | 94.425 | 1466.636 | 815.107 | | |
| Max | 32.947 | 129.696 | 1483.644 | 828.040 | | |
| **Pixels/s** | **73,663,340** | **19,894,739** | **1,407,867** | **2,520,773** | | |

The host was 92.68% idle just before the run. Idle fractions above include
the rendering core and use deltas of Mach host CPU ticks. Process checks
at round boundaries found no competing compiler or test. An earlier batch
with an overlapping disassembler was excluded in full. Short C and GHC
samples show a visible order effect. GHC's separate RTS run reported
0.036 s in the mutator and 0.053 s in shutdown. Avoid treating these
end-to-end ratios as isolated kernel speedups.

## Allocation and collection

One separate full-size run per backend. C used 1,490,944 bytes peak RSS
(`/usr/bin/time -l`) and no explicit heap allocation in the pixel loop.
GHC `+RTS -s` reported 53,320 heap bytes (0.0257 B/pixel) and 0.000 s CPU
and elapsed GC at the printed precision, with one generation-1 collection.

| MLF metric | NCG | LLVM |
|---|---:|---:|
| Nursery bytes | 1,899,550,672 | 2,028,828,048 |
| Old allocator bytes | 5,166,169,424 | 2,702,845,376 |
| Promoted bytes | 18,920 | 6,616 |
| Nursery B/pixel | 916.06 | 978.41 |
| Old B/pixel | 2,491.40 | 1,303.46 |
| Gross B/pixel | 3,407.47 | 2,281.86 |
| Minor collections / ms | 429 / 0.89 | 224 / 0.45 |
| Major collections / ms | 26 / 38.74 | 13 / 21.90 |

`MLF_GC_STATS=1` supplies nursery bytes and collector times. The separate
stats link adds [mlf/stats.c](mlf/stats.c) to read
`mlf_gc_total_alloc_bytes()` at exit. At this revision that counter tracks
old allocator slots, including promotions and padding. Gross is the sum
of both counters divided by pixel count, so a promoted object contributes
in both generations. RSS, gross allocator traffic and live data measure
different things. The stats run and timed samples are separate processes.

## What the hot loop allocates

For an independent count on macOS use the retained objects from the run
above. This compiles an instrumented copy of the stock runtime and leaves
the measured binaries unchanged.

```sh
set -e
out=/tmp/ray-full
clang -O2 -std=c11 -fno-omit-frame-pointer -Iruntime $(pkg-config --cflags gmp) \
  -fprofile-instr-generate -c runtime/mlf_runtime.c -o "$out/count.o"
for b in mlf-ncg mlf-llvm; do
  clang -fprofile-instr-generate "$out/$b.o" "$out/count.o" \
    $(pkg-config --libs gmp) -lm -lpthread -ldl -o "$out/$b-count"
  LLVM_PROFILE_FILE="$out/$b.raw" "$out/$b-count" full check
  xcrun llvm-profdata merge "$out/$b.raw" -o "$out/$b.prof"
  xcrun llvm-profdata show --all-functions --counts "$out/$b.prof" > "$out/$b.counts"
  grep -A3 -E ' (mlf_double|mlf_prim[12]|mlf_apply[1-4]|mlf_force|.*:fixed_integer):$' "$out/$b.counts"
  otool -tvV "$out/$b.o" > "$out/$b.asm"
  otool -tvV "$out/$b" > "$out/$b.link.asm"
done
```

Clang front-end counters include inlined calls. A second diagnostic link
used post-inlining function hooks to group `mlf_double` entries by arm64
return address, and scanned active nursery object starts immediately before
each minor collection and at exit. The sums matched the runtime's nursery
byte counts. Both methods agreed on the exact number of Double boxes.
At this revision `mlf_double` allocates a 32-byte old-generation object
(`runtime/mlf_runtime_core.c`, `allocate_obj`). Counting only nursery
allocation would reverse the apparent ranking.

| Double boxes, full frame | NCG | LLVM |
|---|---:|---:|
| Total count | 155,238,503 | 78,260,022 |
| Total bytes | 4,967,632,096 | 2,504,320,704 |
| Per pixel, count / bytes | 74.86 / 2,395.66 | 37.74 / 1,207.72 |
| Per ray, count / bytes | 46.20 / 1,478.38 | 23.29 / 745.29 |
| Sphere-local per test, count / bytes | 9.22 / 295.12 | 4.00 / 128.00 |

Per-ray figures amortize the whole frame over 3,360,183 primary and shadow
rays. The last row isolates the sphere body by instruction and branch
counts. It excludes the shared ray length, winning hit and shading.
There are 10,080,549 sphere tests, 596,786 nonnegative discriminants and
226,358 attempts at the far root.

* Both paths box three components of `sub centre o`. LLVM also boxes
  `c` in the deferred `code.191` callback. The remaining discriminant
  arithmetic, square root and division stay in FP registers.
* NCG adds three boxes in `callback.227` for `dot v v`, radius squared
  and their difference, then three for `half²`, `a*c` and the discriminant.
  Each nonnegative discriminant adds three (root, numerator and quotient)
  and each far-root attempt another two. Thus the local counts are
  `9*tests + 3*roots + 2*far` versus `4*tests`. This explains 52,645,819
  boxes, 68.4% of the whole-frame difference.
* On each backend 6,203,689 in-range channel conversions box the rounded
  Double and another 6,203,689 allocate a 32-byte wide integer. The bits
  of `2^52 + channel` exceed the immediate integer limit. The integer part
  alone is 95.74 B/pixel. Together the measured Double and wide integer
  counts account for all but 19,280 and 6,624 old bytes respectively.

### Records, calls and stack traffic

The optimized shared RuntimeIR `CoreExpr` at this revision identifies
`Vec3` as constructor 82 and `Hit` as 80. Each occupies 32 nursery bytes.
Both backends allocate 18,533,414 vectors (286.01 B/pixel) and 1,428,758
hit records (22.05 B/pixel). The vector count is one direction per pixel,
10,380,713 calls to `sub` and 6,079,101 to `step`. Their two result builders
alone account for 49,379,442 component boxes per backend. The hit count
matches strict bound improvements, including intermediate winners. Each
winner boxes its distance. The tiny promotion totals show low aggregate
survival, without identifying individual lifetimes.

* In Core, sphere binding 93 has a Double argument for `a` and Double
  bindings for `c` (103), discriminant (105) and root (106). The vector
  (102) and `half` (104) have pointer annotations. Check the lowered code
  as well. The LLVM worker takes five pointers, defers `c` and computes
  `half` as a scalar.
  Its `result.65` dot product returns a scalar, while `result.74` and
  `result.50` are `noinline` pointer-returning vector helpers. NCG's
  `parts.65` uses three multiplies and two adds, then returns in `d0`.
  It is the surrounding calls that rebox values.
* NCG calls `mlf_prim2` 76,731,438 times and `mlf_prim1` 17,168,479 times,
  versus 2 and 6,203,693 on LLVM. The runtime's `mlf_force` entry counts
  are 160,263,355 and 6,203,697. Both have only two `mlf_apply1` calls
  and zero `mlf_apply2..4`. Generated `force.enter` still dispatches
  indirectly via `blr x2` or `blr x8`. Nursery tag 2 (settled indirections)
  accounts for 33,677,322 objects / 607.98 B per pixel on NCG and
  33,678,022 / 670.33 B on LLVM. These object states give indirect evidence of
  thunk evaluation. They cannot count all indirect branches.
* In `worker.93`, NCG stores three FP components on the stack and reloads
  them before dot, then stores its result and reloads twice to square it.
  There are four scalar FP stores and seven loads in the whole function
  including the two root branches. LLVM saves callee-saved d8–d11 in
  pairs with corresponding restores and has no scalar FP stack spills
  there. These are static instruction counts. Both checksum workers
  (`205`) loop via back edges, consistent with the small-stack checks.

## Follow-ups in measurement order

1. Keep the NCG discriminant and root chain scalar across primitive calls.
   Matching the local LLVM box count would remove about 812 B/pixel.
2. Return unboxed components from `sub` and `step` where the result is
   consumed locally. Their component boxes cost 762 B/pixel on both
   backends, plus the record storage. Start with `sub` inside `sphere`.
3. Test strict evaluation of always-demanded intermediates such as `c`
   and the ray length. Check the indirection census and generated
   callbacks before tuning indirect dispatch or the collector.
4. Compare a direct scalar channel conversion against the two current
   boxes (191.47 B/pixel). Preserve ties-to-even and the exact P6 digests.

These are allocation targets. Their time effects require fresh measurements.
A separately timed buffered frame remains a follow-up. The validated
P6 export also measures encoding and I/O, so it cannot isolate buffer cost.
