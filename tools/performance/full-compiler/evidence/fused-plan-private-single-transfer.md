# Single transfers from private capture frames

When a straight-line callback copies one contiguous interval of at least 128 pointers from its private frame, leave that interval rooted in the original frame until the destination receives it. Clear both surrounding intervals on entry. The copy is followed by a volatile scrub and an explicit GC root barrier. Multiple transfers keep their independent snapshots.

The production multi-crate fused plan compiled the same frozen 108-module compiler on logical CPU 30 on an i9-14900K under WSL2. Each build started with zero target cache reuse and inferred 6,952 groups. Clang 18 compiled the LLVM at -O2 and linked the executable. Other logical CPUs were active.

| Order | Compiler | Wall seconds | Largest process MiB |
| --- | --- | ---: | ---: |
| 1 | Parent | 232.221 | 2297.1 |
| 2 | Private transfer | 233.762 | 2297.2 |
| 3 | Private transfer | 237.263 | 2297.2 |
| 4 | Parent | 280.437 | 2297.0 |
| 5 | Private transfer | 277.674 | 2452.2 |
| 6 | Parent | 283.198 | 2452.2 |
| 7 | Parent | 257.770 | 2452.2 |
| 8 | Private transfer | 210.255 | 2452.2 |

The geometric-mean end-to-end wall reduction was 7.71% in the first block and 10.57% with the order reversed. Across both blocks the reduction was 9.15%. The peak individual-process RSS ratio was 1.0000. Absolute timings varied across arms. All ten checked objects, all ten query records and all ten semantic fingerprints matched across all eight builds. Each linked compiler passed twelve commands.

The separate four-leg comparisons with GHC 9.14.1 -O2 -j1 gave an MLF/GHC ratio of 1.3725 on the original frozen target and 1.3080 on the modified compiler sources. Both comparisons used the same inputs on each side and included linking.

The collector controls force collections before the copy. Native Linux and Windows tests retained the required pointers and detected the dropped-reference controls. Generated compiler outputs for binary-trees, spectral-norm and contextual type inference matched GHC byte for byte. The JSON records separate application runtime, source runtime and cold compiler measurements.

[Raw timings and controls](fused-plan-private-single-transfer.json)
