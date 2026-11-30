# Disjoint private capture transfers

Two disjoint private capture intervals remain in the original frame until each destination receives its slots. The prologue clears gaps before execution. A single interval uses the same path starting at eight slots. Overlapping intervals retain their snapshots.

The comparison used ten production crates, 108 fixed source modules and 6,952 freshly inferred groups. Each arm used empty target caches. GHC 9.14.1 and Clang 18 used -O2, and all stages including native linking were timed on one guest CPU.

| Order | Implementation | Wall seconds | CPU seconds | Largest process MiB |
| --- | --- | ---: | ---: | ---: |
| matched | parent | 281.030 | 265.769 | 2381.0 |
| matched | candidate | 293.840 | 277.989 | 2381.0 |
| matched | candidate | 259.251 | 246.661 | 2381.1 |
| matched | parent | 279.553 | 264.173 | 2381.0 |
| matched-reverse | candidate | 222.601 | 212.545 | 2402.0 |
| matched-reverse | parent | 255.974 | 242.437 | 2402.0 |
| matched-reverse | parent | 314.732 | 294.486 | 2402.0 |
| matched-reverse | candidate | 347.482 | 323.397 | 2402.2 |

The intervals implementation differed from the timed implementation only in its source comment.

The two blocks gave candidate/parent wall ratios of 0.9847 and 0.9799. The eight-run maximum single-process RSS ratio was 1.0000. All twenty checked-object and query hashes matched across all eight cold runs. Each linked compiler passed twelve behavioral commands.

The Linux and Windows forced-GC tests extracted both actual transfer orders from emitted LLVM. Each platform ran sixteen scenarios, including early-clear negative controls. The independent runtime tests measured the generated compiler on binary-trees, spectral-norm and contextual inference.

The registered wide_private_and_shared_captures benchmark ran three interleaved repeats for GHC, the committed compiler and the candidate. All 36 builds passed their 108 output checks. The JSON contains the separate growth checks.

Against GHC, the four-leg wall ratio was 1.4820 on the frozen 108-module baseline and 1.1449 when both compilers built this candidate’s own 108 source modules.

Reproduce with the production fused-plan example in the full-compiler guide. Use a distinct output directory for each arm. The JSON pins the workload, compilers, timings and semantic evidence.

[Portable measurements](fused-plan-disjoint-captures.json)
