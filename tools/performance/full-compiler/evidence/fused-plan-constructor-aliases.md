# Nested constructor aliases in the fused compiler build

Commit `88f48a96` reduced complete cold-build wall time by **4.35%** against its parent on the same frozen compiler. The four builds ran in parent, candidate, candidate, parent order and took 115.071, 107.931, 116.685 and 119.630 seconds. The candidate was faster in both adjacent pairs. CPU time fell 4.26%. The optimization avoids repeated renaming of constructor-alias suffixes while preserving the identity supply consumed by the original traversal. [Source change](https://github.com/mlf-lang/mlf/pull/68/commits/88f48a96ccbaba8baf298d0944c2fa5f493ea0c6)

| Complete target | Fresh MLF groups | MLF | GHC | MLF/GHC |
| --- | ---: | ---: | ---: | ---: |
| Frozen compiler at `13751c08` | 6,585 | 109.205 s | 94.856 s | 1.1513 |
| Candidate’s own compiler | 6,612 | 111.362 s | 95.533 s | 1.1657 |

Each comparison built all 103 modules and linked a native executable in MLF, GHC, GHC, MLF order. The numbers are geometric means. All legs used WSL2 logical CPU 23 on an i9-14900K, GHC 9.14.1 with `-O2 -j1`, or the GHC-hosted MLF producer and Clang 18.1.3 with `-O2`. Each leg started with fresh target artifacts. Fixed dependencies and the OS page cache were available. Other cores were active. Both complete targets remain above the required ratio of 1.0.

On the matched frozen-target builds, peak individual-process RSS stayed close to 1,191 MiB. Sampled process-tree peaks were 1,794.9, 1,794.5, 1,794.5 and 1,204.1 MiB in run order, a 22.1% increase in the candidate’s geometric mean. This comparison establishes no memory saving. The ten interface fingerprints and twenty query and checked-object hashes agreed in every leg. All four builds emitted byte-identical LLVM, and each passed twelve native command checks.

The direct checked-input comparison emitted the same 101,349,888-byte LLVM module on every run. Wall time fell 12.15% and CPU time fell 12.06% on that stage. Differential tests compared 7,200 exact results and identity supplies, plus 90 boundary cases including 60 expected exhaustion failures. The native graph and package test program passed 1,032 checks.

The registered constructor-alias shape completed 48 builds across the parent and candidate cohorts and passed 144 independent output checks. Widths 0 and 32 triggered zero nested copies. Widths 128 and 256 exercised 109 and 219 nested copies and 4,359 and 16,497 overwritten binder visits respectively. Median candidate MLF/GHC compilation times were 0.338/0.481 seconds at width 128 and 0.341/0.447 seconds at width 256. Compilers built by GHC and by MLF reproduced the reference LLVM for all four shapes. The compiler-shapes harness passed 118 tests.

The companion record includes each full-build leg, phase timings, both RSS metrics for the matched comparison, source identities, and original receipt digests. To reproduce this cohort, use the linked procedure with source commit `88f48a96ccbaba8baf298d0944c2fa5f493ea0c6`, its parent `6e04320f29b5c21dfbf55d25c4fd55e2794730a8`, frozen target `13751c08c807a64a5790381f4c14bb085f1da888`, and guest logical CPU 23 throughout. [Machine-readable evidence](fused-plan-constructor-aliases.json) · [Cold-build reproduction procedure](fused-plan-2d971a86.md#reproduce-the-published-cohort)
