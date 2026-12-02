# Bulk transfer of contiguous closure captures

The LLVM backend recognizes consecutive, unforced slots in the entry block of a generated closure. A reusable incoming environment stays live through the transfer. A private environment first copies the selected values to a bounded stack buffer or a traced heap object so it can clear the incoming slots. The generated code clears the temporary after filling the destination.

An Intel Core i9-14900K running WSL2 compiled the same 108-module snapshot on logical processor 16. Other logical processors were active. The parent and candidate each built ten crates from empty target caches. All 6,952 groups were fresh. Clang 18.1.3 compiled and linked each LLVM module at -O2.

| Compiler | Wall time (s) | Largest child (MiB) | Process tree (MiB) |
| --- | ---: | ---: | ---: |
| base | 193.155 | 2477.3 | 2490.6 |
| direct-release | 161.385 | 2297.1 | 2310.2 |
| direct-release | 159.378 | 2297.2 | 2310.4 |
| base | 194.034 | 2477.3 | 2490.8 |

The geometric-mean wall-time reduction was 17.16%. All ten checked objects and all ten query records matched byte for byte. Each of the four executables passed the twelve-command native oracle.

The separate four-leg comparison with GHC 9.14.1 -O2 -j1 measured an MLF/GHC ratio of 1.4321 on the original frozen sources and 1.4494 on the modified compiler sources. Each row compared identical inputs and included linking. The acceptance threshold is below 1.

Disappearing-link probes on Linux and Windows forced the collector before the final copy. Every required pointer survived. Deliberately losing the final strong reference released all or all but one allocation. Running the generated compilers on binary-trees, spectral-norm and contextual type inference produced identical outputs. Synthetic callback runtime results include a 2.2% CPU increase in the 513-field unforced case and a 5.6% decrease in its forced counterpart.

Use the merged-compiler baseline recipe with the original frozen manifest and candidate producer. The portable receipt records source hashes, four cold legs, per-crate output hashes and the collector and native execution checks.

[Measurements and checks](fused-plan-bulk-capture-transfer.json)
