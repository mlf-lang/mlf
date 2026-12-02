# Lazy application suffixes

Materialize a memoizing application cell for each inert trailing operand of an eligible application. Obtain operand handles without forcing user computations and retain specialized saturated calls.

The comparison used ten production crates, 108 fixed source modules and 6,952 freshly inferred groups. Each arm used empty target caches. GHC 9.14.1 and Clang 18 used -O2, and all stages including native linking were timed on one guest CPU.

| Order | Implementation | Wall seconds | CPU seconds | Largest process MiB |
| --- | --- | ---: | ---: | ---: |
| matched | parent | 485.253 | 293.319 | 2382.7 |
| matched | candidate | 266.739 | 245.354 | 2382.0 |
| matched | candidate | 250.995 | 234.050 | 2382.0 |
| matched | parent | 299.627 | 258.016 | 2382.2 |
| matched-reverse | candidate | 221.387 | 211.279 | 2402.2 |
| matched-reverse | parent | 255.936 | 242.144 | 2401.9 |
| matched-reverse | parent | 314.770 | 294.353 | 2402.0 |
| matched-reverse | candidate | 342.381 | 318.438 | 2402.2 |

Another compiler diagnostic shared the virtual CPU for about 30 CPU seconds during the final parent leg of the first block. Treat that block as contended. The independent reverse-order block found a 3.00% wall reduction.

The two blocks gave candidate/parent wall ratios of 0.6786 and 0.9700. The eight-run maximum single-process RSS ratio was 1.0000. All twenty checked-object and query hashes matched across all eight cold runs. Each linked compiler passed twelve behavioral commands.

The authored native fixture checks escaping closures, partial workers, shared parameters, unused failures and strict failure order. Its nine inputs cover the parent and seven candidate strategies. The selected suffix strategy is also recorded separately in the native compiler runtime comparison.

The registered nested_worker_applications benchmark ran three interleaved repeats for GHC, the committed compiler and the candidate. All 36 builds passed their 243 output checks. The JSON contains the separate growth checks.

Against GHC, the four-leg wall ratio was 1.5056 on the frozen 108-module baseline and 1.2477 when both compilers built this candidate’s own 108 source modules.

Reproduce with the production fused-plan example in the full-compiler guide. Use a distinct output directory for each arm. The JSON pins the workload, compilers, timings and semantic evidence.

[Portable measurements](fused-plan-lazy-application-suffixes.json)
