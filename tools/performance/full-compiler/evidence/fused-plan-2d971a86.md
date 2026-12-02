# Cold self-compilation of emlf at 2d971a86

MLF took 163.295 seconds and GHC took 114.925 seconds (geometric means). The resulting ratio of 1.421 is above issue #67's target of 1.0. The two MLF runs each peaked at approximately 2.81 GiB of process-tree RSS. The memory target also remains open.

All four runs compiled the same 103 source modules from `13751c08`. Each MLF run inferred all 6,585 declaration groups with zero reuse, built the nine library crates and executable through `--compile-crate-plan`, and compiled and linked with Clang 18.1.3 `-O2`. GHC 9.14.1 compiled with `-O2 -j1`. Each executable pair passed 12 post-timing oracle commands that checked types, Unicode interpretation and native execution, LLVM output, and type rejection. The full phase timings, RSS, executable hashes, oracle digests, and original group profile are in [the measurement record](fused-plan-2d971a86.json).

| Producer | Logical CPU | MLF first (s) | GHC first (s) | GHC second (s) | MLF second (s) | MLF/GHC |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| Upstream, first cohort | 2 | 142.741 | 87.617 | 99.246 | 166.082 | 1.651 |
| Upstream, repeated | 2 | 184.961 | 117.484 | 115.654 | 175.659 | 1.546 |
| Published `2d971a86` | 26 | 156.375 | 106.731 | 123.749 | 170.521 | 1.421 |

The host was a Core i9-14900K running Ubuntu 24.04.5 under WSL2. Other measurements occupied separate cores. CPU frequencies and timings varied between cohorts. Each MLF/GHC ratio uses only runs within its own cohort. The two original cohorts initially failed a post-timing assertion that expected empty stderr. Both original executable pairs from each cohort subsequently passed the published checker, which verifies the dependency provenance emitted by the compiler. Their timing samples and binaries were retained.

A separate source-to-LLVM experiment using one candidate binary emitted identical LLVM and compiled 6,585 groups twice. Changing the output path from 29 to 39 characters coincided with a peak increase from 2,467,268 to 2,966,984 KiB and elapsed time from 129.61 to 143.25 seconds. Repeating the comparison in reverse order is necessary to quantify this sensitivity. The MLF and GHC run directory names in the published cohort have equal lengths. Independent before/after compiler comparisons should also use equal-length directories.

## Reproduce the published cohort

In a checkout containing `2d971a86`, start from a fresh output directory on a Linux filesystem. `GHC` and `CLANG` below refer to the actual 9.14.1 and 18.1.3 executables. BDWGC, GMP and pkg-config must be available. Choose a logical CPU allowed by the machine's affinity mask. The second checkout freezes the target independently of changes to the producer.

```bash
set -eu
SRC=$(git rev-parse --show-toplevel)
ART=$(mktemp -d)
TGT="$ART/target"
BASE=13751c08c807a64a5790381f4c14bb085f1da888
HEAD=2d971a8695540f0837f05eed4d98ebe63d96dc0d
GHC=$(command -v ghc-9.14.1)
CLANG=$(command -v clang-18)
export MLF_GC_PREFIX=$(pkg-config --variable=prefix bdw-gc)
CPU=2
git -C "$SRC" worktree add --detach "$ART/producer-source" "$HEAD"
git -C "$SRC" worktree add --detach "$TGT" "$BASE"
cd "$ART/producer-source"
mkdir -p .mlf-build
python3 -B tools/performance/full-compiler/prepare_workload.py \
  --source "$TGT" --label "$BASE" --output "$ART/frozen.json"
python3 -B tools/shared/build.py --bootstrap-only --optimization 2 \
  --ghc "$GHC" --build-dir "$ART/producer"
python3 -B tools/performance/compiler-shapes/prepare.py \
  --endpoint crate-plan-v1 --expose-host-io --build-builtin \
  --source "$PWD" --producer "$ART/producer" --clang "$CLANG" --output "$ART/setup"
taskset -c "$CPU" python3 -B tools/dev.py bench compiler --fused-plan \
  --producer "$ART/producer" --producer-source "$PWD" \
  --workload "$ART/frozen.json" --setup "$ART/setup/setup.json" \
  --output "$ART/cohort" --wall-seconds 1800
```

The recorded campaign prepared the fixed builtin once and passed it to setup with `--builtin-prefix`; `--build-builtin` above creates the same dependency for a fresh reproduction. Local absolute paths and output directory names are part of several receipt hashes. Independently compare the frozen source revision, relative module inventory, per-source content hashes, compile flags, and freshness counts when reproducing on another machine.
