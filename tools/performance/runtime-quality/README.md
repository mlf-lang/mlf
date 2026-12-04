# Runtime-Quality Benchmark Suite (`tools/performance/runtime-quality`)

Independent generated-code runtime-quality regression suite for **Issue `#114`** (*Measure and explain MLF-generated code quality versus GHC on compiler-shaped workloads*).

## Host Requirements

This suite targets **Linux** hosts and relies on:
- `taskset` (`util-linux`) and `os.sched_getaffinity` for CPU pinning
- `ldd` for dynamic SONAME inspection
- `/proc/stat`, `/proc/<pid>/status`, and `/sys/devices/system/cpu/cpu*/topology/thread_siblings_list` for real CPU & SMT sibling telemetry
- `pkg-config` with `bdw-gc` and `gmp` development packages, `clang`, and `ghc`

## Distinction from `tools/performance/compiler-shapes/`

| Suite | Primary Measurement | Workloads |
|---|---|---|
| `tools/performance/compiler-shapes/` | **Compiler throughput & compile-time scaling** (typechecking, lowering, LLVM emission, link time) | Parametric synthetic shapes `N = 1..64` |
| `tools/performance/runtime-quality/` | **Generated native executable runtime quality vs GHC `-O2`** (wall/CPU time, two-point `ns/iter` slopes, heap/GC allocation, closure/thunk/env/app counts, stack safety) | 12 `#114 §2` runtime probe families, strictly matched 3-column cross-crate matrix, and runtime-wrapped existing shapes (`compiler-shapes`, `native-stack`, `patricia`) |

Every benchmark compiles the **exact same `shared-haskell-v1` source bytes** through GHC (`-O2 -rtsopts`) and MLF (`emlf` / `mlfpkg` + `clang -O2` with `emlf --native-target-flags`), verifying every timed run against an independent Python numerical oracle.

## Explicit Compile Routes (Never Pooled)

Results always carry an explicit `compile_route`, unified `toolchain_identity` (`producer`, `receipt`, `builtin-prelude`, `runtime`, `builtin`, and GHC `adapter` hashes with pin-conflict rejection), and exact `ldd` + ELF GC linkage (`dynamic_libgc` via `^libgc\.so(?:\.\d+)*$`, `dynamic_libgc_not_found`, `static_libgc_verified` requiring readable `libgc.a` plus defined BDWGC ELF symbols, `static_libgc_archive_in_link_cmd_unconfirmed_in_elf`, `static_libgc_missing_archive`, `no_dynamic_libgc_unverified_static`, `ldd_failed`, or `missing`):

1. **`single-crate-checked`**: `emlf build --emit checked` → `emlf build --emit llvm --interface` → `clang -O2`.
2. **`multi-crate-fused-ir`**: `emlf build --emit llvm --steps build.plan` → single fused LLVM module → `clang -O2`.
3. **`multi-crate-per-crate-native`**: production `mlfpkg --crate-layout multi --schedule split --link-mode native` compiling separate library crates (`.mlfci` + `library.ll` + `library.o`) and executable (`program.ll` + `program.o`). Every declared provider crate is verified to have `mode=native`, a real `.o` object hash, and presence in the final `link_cmd`; provider IR fallback is rejected as `multi-crate-per-crate-native-fallback` (compiler-owned builtin IR entries are kept separately in `builtin_modes`).
4. **`whole-program-module-emit-llvm-gc`**: `emlf --no-prelude -i libraries/mlf-foundation --emit-llvm-gc` used by `native-stack` and `patricia` fixtures.

## Methodological Invariants (`mlf-114-runtime-quality-v2`)

- **Real CPU affinity & SMT topology**: `--cpu-policy auto` (default) selects from `os.sched_getaffinity(0)` and reads `/sys/devices/system/cpu/cpu<N>/topology/thread_siblings_list` (no hardcoded `cpu+16` or default CPU 8). Missing SMT siblings, unavailable topology, or invalid `--pin-cpu` receive explicit statuses (`no_smt_sibling`, `topology_unavailable`, `stat_unavailable`, `env_error:invalid_pin_cpu`). Dual-CCD hosts may pass `--cpu-policy ccd1` (or `--auto-quiet-ccd1`).
- **Verified effective `RLIMIT_STACK` & per-input status**: `ulimit -s` is pre-checked against the process hard limit and verified with strict `&&` before `exec`; failures are recorded as `env_error:stack_limit_unavailable` (never masked as `status=ok`). A failure in one `(lane, scale)` cell never aborts other inputs or the other lane; `default_8m` is never overwritten by `diagnostic_512m`, and stack threshold binary searches run per actual failing `(lane, scale)` pair.
- **Strict startup-subtracted two-point slopes (`ns/iter`)**: Net slopes are emitted ONLY when non-`n` workload parameters are fixed across scales, a verified `n=0` zero-point exists, `0 < n1 < n2`, both slopes are positive, and both lanes' `N2` medians meet the `30 ms` denominator floor (`min_slope_wall_s=0.030`); otherwise `slopes.status` records the exact ineligibility or warning reason (`ineligible_varying_workload`, `ineligible_no_zero_point`, `non_positive_slope`, `under_resolved_denominator`). `existing --slopes` calibrates GHC and MLF independently so the fast lane meets the `30 ms` floor.
- **Anti-cancellation retained-closure control (Family 10)**: `10_retained_values` and `10_retained_callbacks` default to `k=2049`, `seed=17`, and 5 odd/distinct rounds **`0 / 1 / 1001 / 4001 / 20003`**, yielding 5 pairwise-distinct outputs (`17`, `466856471`, `204236695`, `29993495`, `203383011`). `gc_survival_evidence` explicitly distinguishes GC growth over the zero/baseline round (`observed_gc_growth_over_baseline`, `verified=true`), constant exit GC activity (`observed_gc_activity_constant`), non-growing variation (`observed_gc_variation_without_growth`), `no_gc_observed`, and skipped/failed diagnostics (`not_collected_diagnostics_skipped` / `not_collected_trace_failed`).
- **Lossless raw stdout & fingerprinted helper builds**: Every run records `stdout_raw`, `stdout_sha256`, `stdout_utf8_valid`, and `stdout_base64` (for non-UTF-8 bytes). Cached `trace.o` and `mlf-build-runner` are reused only when their input fingerprint matches.
- **Complete JSON & non-zero exit codes**: Every requested cell is pre-registered before execution, flushed to JSON on every step (never dropped or lost on compile/column failure), and CLI subcommands exit `1` on any unexpected failure or unexecuted cell (exit `2` on invalid CLI/CPU configuration).

## Files

- `cli.py` — Unified CLI (`list`, `probes`, `xc-matrix`, `existing`)
- `runner.py` — Compilation for all 4 routes, exact `ldd` GC linkage & provider verification, real affinity/SMT topology, verified `RLIMIT_STACK`, jointly interleaved execution, strict slopes, and untimed census replay
- `probes.py` — 12-family Issue `#114 §2` probe definitions, matched single-crate counterparts, and independent Python numerical oracles
- `existing_shapes.py` — Runtime wrappers, independent per-lane calibration, and oracles for `compiler-shapes`, `native-stack`, and `patricia`
- `trace_native_allocations.c` — Link-time `--wrap` runtime census shim (`MLF67_GC_CENSUS`)
- `test_runtime_quality.py` — Offline `unittest` suite including negative-control tests for all invariants

## Usage

### 1. Offline inspection & unit tests (no compiler build needed)

```bash
python3 -B -m unittest discover -s tools/performance/runtime-quality -v
python3 -B tools/performance/runtime-quality/cli.py list
```

### 2. Prepare a production toolchain `setup.json`

`tools/performance/compiler-shapes/prepare.py` requires **exactly one** of `--build-builtin` (builds a fresh checked builtin pair) or `--builtin-prefix /path/to/builtin` (reuses an existing prebuilt `.mlfci`/`.mlfco` pair):

```bash
mkdir -p .mlf-build
python3 -B tools/performance/compiler-shapes/prepare.py \
  --output /path/to/setup-prod \
  --endpoint crate-bootstrap-production-v1 \
  --producer /path/to/producer-dir \
  --build-builtin \
  --ghc "$(command -v ghc)" \
  --clang "$(command -v clang)"
```

> **Linux `LD_LIBRARY_PATH` note**: When running dynamically linked MLF binaries on hosts where `libgc.so.1` lives in a non-default prefix, ensure `pkg-config --variable=libdir bdw-gc` is present in `LD_LIBRARY_PATH` (`runner.py` injects this automatically for subprocesses).

### 3. Run probes, 3-column cross-crate matrix, or existing shapes

```bash
export LD_LIBRARY_PATH="$(pkg-config --variable=libdir bdw-gc):${LD_LIBRARY_PATH:-}"

# Auto-select an allowed physical CPU from process affinity (--cpu-policy auto)
python3 -B tools/performance/runtime-quality/cli.py probes \
  --setup-prod /path/to/setup-prod/setup.json \
  --out /path/to/out-probes \
  --filter 01_scalar_loop_small63,10_retained_callbacks \
  --blocks 2

# Explicit dual-CCD host profile (--cpu-policy ccd1 inside taskset -c 8-15,24-31)
taskset -c 8-15,24-31 python3 -B tools/performance/runtime-quality/cli.py probes \
  --setup-prod /path/to/setup-prod/setup.json \
  --out /path/to/out-slopes \
  --filter 01_scalar_loop_small63,09_dict_loop_concrete \
  --mode slopes \
  --blocks 2 \
  --cpu-policy ccd1

# Strictly matched 3-column cross-crate matrix (SC vs fused-IR vs per-crate-native)
taskset -c 8-15,24-31 python3 -B tools/performance/runtime-quality/cli.py xc-matrix \
  --setup-prod /path/to/setup-prod/setup.json \
  --out /path/to/out-xc \
  --blocks 2 \
  --cpu-policy ccd1

# Existing repo shapes with independent per-lane slope calibration
taskset -c 8-15,24-31 python3 -B tools/performance/runtime-quality/cli.py existing \
  --setup-prod /path/to/setup-prod/setup.json \
  --out /path/to/out-existing \
  --families default \
  --cs-size 16 \
  --slopes \
  --blocks 2 \
  --cpu-policy ccd1
```
