# Cold build of the merged 108-module compiler

PR #68 merged upstream commit `8e1591fd` into `ac04460d`. The compiler now includes package planning and scheduling in its import closure. This baseline measures the complete updated executable on an Intel Core i9-14900K with WSL2. Other logical CPUs were active.

| Leg | Compiler | Wall seconds | Largest child MiB | Sampled process tree MiB |
| --- | --- | ---: | ---: | ---: |
| 1 | MLF | 186.809 | 2477.3 | 2490.8 |
| 2 | GHC | 122.979 | 978.4 | 1232.4 |
| 3 | GHC | 131.339 | 978.7 | 1267.2 |
| 4 | MLF | 205.790 | 2477.6 | 2491.1 |

The geometric means were 196.070 seconds for MLF and 127.090 seconds for GHC. The MLF/GHC ratio was 1.54276. The issue requires a ratio below 1.

Both MLF builds used the production `build --emit llvm --steps` path on guest CPU 10. Each inferred all 6,952 groups in ten crates from empty target caches. Clang 18.1.3 compiled and linked the resulting 306,945,161-byte LLVM module at `-O2`. GHC 9.14.1 compiled all 108 identical source modules and its host entry point at `-O2 -j1`. Both executable pairs passed the twelve-command oracle for inferred types, diagnostics, interpreter output, Unicode and generated native execution.

To reproduce, check out the recorded head and build a bootstrap producer with `tools/shared/build.py --bootstrap-only --optimization 2`. Prepare the ten-crate setup with `tools/performance/compiler-shapes/prepare.py --endpoint crate-plan-v1 --build-builtin --expose-host-io`. Freeze the target with `tools/performance/full-compiler/prepare_workload.py` and supply the producer, setup and manifest to `tools/dev.py bench compiler --fused-plan` under single-CPU affinity. Use a fresh output directory. The JSON receipt includes the relative source paths and SHA-256 of every frozen module, per-stage time and RSS, executable identities, and oracle hashes.

[Portable four-leg receipt](fused-plan-merged-compiler-baseline.json)
