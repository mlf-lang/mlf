# Single-threaded CPU ray tracer

This standalone benchmark exercises binary64 vector arithmetic, nearest-hit
branches, deferred computations and short-lived records. One MLF program runs
on NCG and LLVM. C and GHC independently implement the same scene. Results
stay separate from the manifest-driven Benchmarks Game suite.

## Run from the repository root

Supported hosts are macOS arm64, Linux x86_64 and Linux arm64. Install Git,
Python 3.9+, Clang, GHC (including `bytestring`), GMP, `pkg-config` and
`/usr/bin/time` (GNU time on Linux). Use a native Clang. The driver checks
`clang -dumpmachine` against the host and passes that triple to
`emlf --emit-object --target` for NCG. For LLVM, Clang compiles the IR
from `emlf --emit-llvm` for the same host.

Use a compiler from this checkout. To build the bootstrap compiler once, run

```sh
python3 -B tools/shared/build.py --bootstrap-only --optimization 2 --ghc-jobs 2
```

Each invocation builds all four executables and prints one JSON report.
The default compiler is `.mlf-build/shared-ghc/bin/emlf`. Use
`--compiler /path/to/emlf` to select another build of the same revision.

```sh
python3 -B benchmarks/raytracer/run.py --mode smoke
python3 -B benchmarks/raytracer/run.py --mode full --repeats 6
python3 -B benchmarks/raytracer/run.py --mode full --ppm /tmp/ray.ppm
```

Use a new file for `--ppm`. This command compares every P6 byte across the
four renders, checks the streaming result separately, writes the verified
LLVM image and skips timing. Add `--out /tmp/new-ray-dir` to any command to
keep the executables, objects, `program.ll` and `report.json` in a new directory.
The image and report are created exclusively. In the output directory,
`report.json` is reserved, including case variants such as `Report.JSON`.
Without `--out` the build is temporary. See [BASELINE.md](BASELINE.md)
for a measured run, allocation breakdown and code generation findings.

## Rendering contract

All coordinates use binary64 with round-to-nearest, ties-to-even, ordered
operations and no fast math or contraction. Pixels start at the upper left.
For zero-based column `x`, row `y`, width `w` and height `h`, sample once at
`(x + 0.5, y + 0.5)`. The camera is at the origin. Its unnormalized direction is

```text
d = ((2 * (x + 0.5) - w) / h, 0.78 - 2 * (y + 0.5) / h, 1.75)
```

Visit primitives in this order, including for shadows.

| ID | Primitive | Centre or plane | Radius | Base RGB |
|---:|---|---|---:|---|
| 1 | Teal | (0.40, −0.02, 5.85) | 1.23 | (31, 186, 186) |
| 2 | Coral | (−1.12, −0.35, 4.30) | 0.90 | (255, 88, 61) |
| 3 | Gold | (1.14, −0.69, 3.95) | 0.56 | (255, 191, 47) |
| 4 | Ground | y = −1.25 | | (241, 249, 255) + d.y × (48, 36, 17) |

* Start with sky (ID 0) and upper bound `1e30`. Accept a candidate only
  when `tMin < t && t < best.t`, with `tMin = 1e-6` in ray parameter units.
  Equal distances keep the earlier primitive.
* For origin `o`, use `v = centre - o`, `a = dot(d,d)`, `b = dot(v,d)`,
  `c = dot(v,v) - radius * radius` and `D = b*b - a*c`. Accumulate the x and y products
  before adding the z product in each dot. Skip negative `D`.
  Try `(b - sqrt(D)) / a`, falling back to `(b + sqrt(D)) / a` only if
  the near root is at or below `tMin`. For downward rays also consider
  `(-1.25 - o.y) / d.y`.
* Sky RGB is `(225,239,250) + d.y * (-161,-96,-29)`. At a hit, set
  `p = o + t*d`. Use normal `n = (1/radius) * (p-centre)` for spheres
  or `(0,1,0)` for ground. The unit direction towards the single light is
  `L = (-0.48,0.80,-0.36)`. If `dot(n,L) > 0`, cast a shadow ray from
  `p + shadowEps*n` with `shadowEps = 1e-5` along `L`. Any accepted hit
  blocks the light.
* Compute `s + k*base` per channel. Lit surfaces use
  `k = 0.24 + 0.76*dot(n,L)`. Otherwise `k = 0.24`. Only lit spheres
  add a highlight. Start with `max(0,dot(n,(-0.36,0.48,-0.80)))`,
  square five times, then multiply by 105 for `s`. Elsewhere `s = 0`.
* Clamp each channel to [0,255] and round to nearest integer, ties to even.
  C uses `nearbyint`, GHC uses `round` and MLF adds 2^52 and takes the
  low eight significand bits (binary64 spacing there is one).
  Pack `rgb = (R*256 + G)*256 + B`. Starting at zero, for **every** pixel
  in row-major order update `acc = (acc*65599 + rgb) % 1000000007`.
  The largest intermediate is below 2^46. The timed executable prints
  the final decimal accumulator and a newline.

## Correctness and timing

The tolerance is **zero** in quantized RGB, the checksum and probe outputs.
Intermediate binary64 values are not compared. P6 uses the ASCII header
`P6\n<width> <height>\n255\n` followed by RGB bytes without padding.
The driver checks a fixed SHA-256 and independently folds these bytes.

| Case | Pixels | Checksum | SHA-256 of P6 including header |
|---|---:|---:|---|
| smoke | 96 × 54 | 181975647 | `14c9bdcda178f0ca3b661e69bd21a29609177f881150594a8fcace8e9161dd87` |
| full | 1920 × 1080 | 611491833 | `dbb4d76691ace04f935530b915ba84d8abaf8a0cf9abdc45d28e6f058263af18` |

Every run checks the small image and nine probe results, `0 2 2 2 3 1 0 0 2`.
An upward ray misses. Two overlapping spheres have front roots 4 and 2,
so ID 2 wins in either order. For two front roots of 2 the winner follows
the input order (2, then 3 when reversed). Two ground points test shadow
and clear light, respectively. The last probes reject an exact `tMin`
candidate and accept the exit root from inside sphere 2.

After validation, each backend gets one warmup of the requested size.
Four timed rounds by default (minimum two) alternate C, GHC, NCG, LLVM
with the reverse order. Run on an otherwise idle machine. Wall time uses
`perf_counter_ns` from subprocess launch through exit and output capture.
Only `check` runs here, with a strict streaming accumulator, no image
buffer and no file I/O. Compilation, checking the returned scalar,
image export and instrumentation are outside the samples. MLF forces
the next checksum before the tail call. Its separate P6 path reuses one
row (5,760 bytes at full size). A retained RGB frame would need 6,220,800
payload bytes. The driver can hold full images during untimed comparison.

The JSON records the Git HEAD, status, five input hashes, platform, target
triple, tool versions and paths, build and run arguments, stderr, output
hashes, all wall samples, median, range and pixels/s. Metadata queries,
builds and executions run from the repository root with `LC_ALL=C` and
inherited `MLF_*`, `GC_*` and `GHCRTS*` removed.
One additional untimed run per backend collects C peak RSS, GHC RTS stats
or MLF GC and old-generation allocation counters. See the baseline for
their units and limits.
