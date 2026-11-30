# Sparse capture frames in native compiler builds

Forwarding an unchanged capture frame and loading only its used slots reduced peak process RSS by **9.52%** on the frozen compiler target. In a parent/candidate/candidate/parent comparison, the geometric mean fell from 1,316.5 to 1,191.2 MiB. Clang was the peak process in every run. Generated LLVM shrank from 120,077,699 to 100,240,772 bytes and the linked executable from 21,490,768 to 18,340,944 bytes.

All four runs compiled the same 103 modules from `13751c08`, inferred 6,585 groups with zero reuse, and used equal-length output paths on logical CPU 24. Wall times were 104.970, 108.057, 102.010 and 108.238 seconds. The candidate's geometric mean was **1.50% lower**, with opposite directions in the two pairs. The ten semantic interface fingerprints and twenty query and checked-object digests agreed across all four builds. Each executable passed the 12-command native oracle.

| Separate MLF/GHC comparison | Fresh groups per MLF run | Geometric MLF time | Geometric GHC time | MLF/GHC |
| --- | ---: | ---: | ---: | ---: |
| Frozen upstream target | 6,585 | 101.883 s | 86.144 s | 1.183 |
| Candidate's own compiler sources | 6,604 | 99.276 s | 81.940 s | 1.212 |

These single-CPU ABBA runs used GHC 9.14.1, Clang 18.1.3, production `-O2` builds and fresh target artifacts under WSL2. Fixed dependencies and the OS page cache were available. Each executable pair passed the same oracle. Full compilation remained slower than GHC on both targets.

The registered `backends/environment-slots` family passed all four selected cases on both interpreter and LLVM. A separate fixture repair accounts for six implicit Prelude dictionaries ahead of the user constructor. Both compilers assigned `Cell` tag 75 and arity 3. The opt-in `nested_thunk_frames` shape passed 30 builds and 90 output checks, and all 166 shape-harness tests passed. Its median build time beat GHC at widths 15, 16, 24 and 32. The aggregate growth verdict was **unmet** on exponent and memory-slope checks.

In three targeted runtime cases, the MLF-built and GHC-built candidate executables emitted identical LLVM containing 42 forwarding sites. Over 30,000 iterations, median time fell from 45.7–46.8 ms with the parent to 19.4–20.3 ms with the candidate. Three shipped programs (`binary-trees`, `spectral-norm`, `fasta`) produced identical LLVM under the parent and candidate and exercised zero sites. Their 95% runtime intervals and those of two compiler invocations included parity.

Public commit `221b75a74f580fed00418bd3d231dd4410ec922b` has parent `cedd4c3108ff0e983dd871facaa9d1a5dc8552c7` and tree `cc0e5ca142bf04055e63feaf83bb1db450d8173e`. All 103 measured compiler modules and 151 producer shared sources match the tested files. The companion record gives file hashes, per-leg observations, growth checks and SHA-256 digests of the original receipts. [Machine-readable evidence](fused-plan-sparse-frames.json) · [Cold-build reproduction procedure](fused-plan-2d971a86.md#reproduce-the-published-cohort)
