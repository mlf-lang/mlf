# Indexed validation of nominal datatype fields

The candidate reduced elapsed time by 8.47% and peak resident memory by 11.03% in a single-core cold compilation of the 108-module compiler sources at `ac04460d`. The measured command ended when the compiler emitted LLVM. The comparison used two GHC 9.14.1 `-O2` builds of the MLF producer and the same fixed package inputs. GHC also compiled the separate smaller generated programs below.

| Cold compilation, CPU 5 | CPU seconds | Wall seconds | Peak RSS, KiB |
| --- | ---: | ---: | ---: |
| Parent A | 148.034 | 148.054 | 2,583,808 |
| Candidate B | 127.183 | 127.194 | 2,298,760 |
| Candidate B | 139.038 | 139.091 | 2,298,740 |
| Parent A | 142.054 | 142.622 | 2,583,808 |

All four runs checked 6,952 fresh groups in ten crates with zero reused groups. Their checked objects, query reports and 306,945,161-byte LLVM output matched the frozen reference byte for byte. At the shared build path all ten interfaces also matched byte for byte. An independent reader compared all 7,350 exported types to the original interfaces across the path change. The table reports one ABBA series on one machine. Its geometric-mean candidate/parent ratios are 0.91701 for CPU, 0.91534 for elapsed time and 0.88968 for peak RSS.

## Validation

The batch validator already constructs a set to reject duplicate datatype names. The candidate retains that set for field membership checks. It computes each declaration's parameter map once and reuses each applied field head's kind for arity checking and application. Primitive kinds have priority. The standalone `fieldKind`, `validateConstructor` and `validateDeclaration` entry points retain their open-environment behavior, including both fallback arities when callers supply inconsistent declaration and kind inventories. The measured parent and `86a849bc` have identical `Bootstrap/Data.hs` bytes.

An independent original implementation and the candidate agreed on 8,215 raw cases, covering the three standalone entry points and batch validation. The comparison observed the full first diagnostic, a demanded Haskell exception, or the returned kind or environment. Cases included missing and duplicate names, higher kinds, inconsistent maps, shadowing and partially defined fields and lists. Both producers also checked and interpreted their own `Bootstrap.Data` source in a guest that verified higher kinds, diagnostic order and the public fallback. The inferred type was `IO ()`. Both Clang `-O2` guest executables printed the expected line.

## Where the improvement occurs

A separate ordinary host executable validated cumulative declarations from ten actual lowered interfaces. On the largest input, 564 declarations with 2,736 constructor fields, mean CPU time per validation fell from 12.84 ms to 2.53 ms. Allocation fell from 38.52 MB to 5.03 MB. The CPU ratios in opposite ABBA and BAAB orders were 0.1961 and 0.1973. Preparation, input decoding and the deep comparison of returned environments were outside the measured interval. These cumulative inputs characterize the algorithm's scaling.

For 512 generated declarations whose fields refer to the final user datatype, the long-window CPU ratio was 0.0346. A mixed nominal field distribution gave 0.0699. Primitive scalar fields gave 0.7873. A control containing exclusively applications of bound parameters took 10.0% more CPU at width 512 while allocating 3.8% fewer bytes. This control exercises field traversal without a nominal head lookup.

The opt-in `forward_nominal_fields` shape uses two forward nominal fields per owner and reads every generated datatype. The contract suite passed 130 tests. At widths 0, 8, 32 and 128, parent MLF, candidate MLF and GHC produced twelve native executables with 36 independently checked outputs. Both MLF producers emitted identical LLVM at each width. These individual builds check semantics. A statistical growth or cross-compiler performance claim requires repeated timed cohorts.

The machine-readable record includes the source and test patch digests, raw receipt hashes, fixed interface identities and measurements. [Verification record](fused-plan-datatype-kinds.json)

## Complete builds on the current PR parent

The change was rebuilt on `86a849bc` with GHC 9.14.1. On the original 103 frozen modules, two four-leg cold series ran in opposite orders on one logical CPU. Each of the eight builds inferred 6,585 groups with zero reuse. The checked objects, query reports, emitted LLVM and linked executable were identical, and all 96 native command comparisons passed.

| Candidate/parent | First series | Reverse series | All eight |
| --- | ---: | ---: | ---: |
| Complete wall time | 0.9256 | 0.9589 | 0.9421 |

Across the eight legs, source-to-LLVM wall time had a ratio of 0.9410. Clang processing identical LLVM had a ratio of 0.9436, which measures host timing variability. Maximum single-process RSS had a ratio of 1.0000. An independent four-leg source-stage measurement retained the same optimized module objects, used a fixed physical output path, and enabled GHC runtime statistics. It measured an allocation ratio of 0.9907 and a maximum live heap ratio of 0.8211.

| Fixed source per comparison | MLF seconds | GHC seconds | MLF/GHC |
| --- | ---: | ---: | ---: |
| Original 103 modules | 157.598 | 130.077 | 1.2116 |
| Merged baseline, 108 modules | 220.357 | 186.518 | 1.1814 |
| Candidate sources, 108 modules | 184.483 | 142.200 | 1.2974 |

The registered crate-plan benchmark also ran three interleaved repetitions per lane on sizes 0, 8, 32 and 128, for 36 builds and 108 checked outputs. Candidate medians were lower than GHC at each positive size. The exponent and RSS slope confidence intervals left the aggregate growth criterion unmet.

Reproduce the complete builds with the production `tools/dev.py bench compiler --fused-plan` command and a new output directory per cohort. The accompanying JSON pins both workloads, build receipts and measurements.
