# Checked LLVM replacement queues

On the complete frozen compiler, integer-keyed replacement queues reduced allocation in checked-to-LLVM emission by 427.5 MB (0.44%) and increased peak RSS by 26.8 MiB (3.16%). Across eight cold source-to-native builds they saved 893.5–893.9 MB (0.231%) per adjacent pair. Three cold pairs took longer on the candidate and one took less time.

The baseline is `0be9c85e83ab3b3b851b7d5d8094d9b8eee5303d` and the candidate is `3ac688ae84bf50145fc021f5961efbbd3c45c33a`. Both consumed the baseline's 108-module, ten-crate compiler closure. The measurements ran serially on the same physical core of one shared Ryzen 9 9950X3D Linux host with GHC 9.14.1 and Clang/LLVM 19.1.1. The measured baseline ELF begins `5375855c` and the candidate ELF begins `fd3a9d67`. [Inputs and reproduction commands](README.md)

## Checked-to-LLVM emission

The full input exercised 10,139 queue insertions, 10,798 replacement lookups and 1,138,982 subtree overlap checks. All three operated on integer identities in the candidate. Five diagnostic workloads recorded zero requests for complete named count tables, complete named witness sets or indexed-to-named use-count conversions on the baseline. [Baseline demand](results/baseline-demand.json) · [Candidate demand](results/candidate-demand.json)

Four adjacent pairs produced full-compiler wall changes of −0.17%, −0.68%, +2.19% and +2.92%. The baseline/candidate medians were 126.381/127.748 s wall, 126.344/127.714 s CPU, 96,297,133,752/95,869,638,664 allocated bytes and 868,334/895,756 KiB peak RSS. All 40 emissions across the five workloads matched their baseline LLVM digests. [All sample values](results/receipt.json) · [Per-workload comparisons](results/summary.csv) · [RTS heap statistics](results/checked-rts.csv)

## Cold production split build

| Candidate change against its adjacent baseline | ABBA 1 | ABBA 2 | BAAB 1 | BAAB 2 |
| --- | ---: | ---: | ---: | ---: |
| Wall | +8.32% | +2.34% | +13.02% | −11.97% |
| CPU | +6.73% | +2.09% | +12.18% | −11.67% |
| Compiler allocations | −0.2310% | −0.2310% | −0.2310% | −0.2309% |
| Maximum individual RSS | +1.37% | +1.33% | +1.33% | +1.46% |
| Sampled process-tree RSS peak | −0.75% | +0.45% | +0.10% | +0.09% |

The candidate's two legs in the first block took 808.58 and 568.71 seconds. That spread prompted a second block in reverse order, scheduled before the last baseline leg of the first block finished. Median wall times for baseline/candidate were 651.09/688.64 s in ABBA and 533.20/535.44 s in BAAB. The median of the four adjacent percentage changes was +5.33%. The scale and direction of a wall-time effect are uncertain on this shared host. [ABBA legs](results/cold-abba/receipt.json) · [BAAB legs](results/cold-baab/receipt.json) · [ABBA host samples by leg](results/cold-abba/lane.json) · [BAAB host samples by leg](results/cold-baab/lane.json)

Each leg missed all 24 entries in its empty private target cache, inferred 7,019 fresh groups and reused 49 within-build dependency-object validations. The stage totals locate the saving in the nine library LLVM emissions (about 468 MB) and the final executable LLVM emission (about 426 MB). Individual peak RSS rose by 15,440–17,008 KiB. In all four baseline legs Clang's final object compilation set that peak. In all four candidate legs the hosted compiler's final LLVM emission set it. Every produced native compiler had the same SHA-256, `9f1e0f87b94843e6677a07095c32d8d5e5a0addb2546ac3008ad722b568ef359`. [ABBA stage totals](results/cold-abba/phases.csv) · [BAAB stage totals](results/cold-baab/phases.csv)

## Registered callback-chain benchmark

The official 128-let source-to-executable comparison used the same source for all three lanes. Median wall was 0.3013 s for the candidate, 0.3290 s for the baseline and 0.6820 s for GHC. All 27 native executions produced their independent expected values. The sampled process-tree peak was 178.1 MB for the candidate and 91.0 MB for the baseline. Two baseline samples missed the individual child peak seen by `wait4`, whose median was 101.5 MB in both MLF lanes. These data cover one input size. [All nine builds](results/callback-shape.json) · [Execution artifacts](results/callback-shape-executions.json)

## Behavior

The baseline and candidate each passed 59 registered controls. Eighteen native programs agreed on their checked outputs, LLVM, exit status and output streams. Across native, interpreted and batch checks, 76 observable files were byte-identical. The original indexvec suite passed its 1,032 ordered SCC and reachability comparisons. The candidate preserves a public observation of a partially defined removed-ID set that failed on the preceding candidate. [Semantic comparison](results/semantics.json) · [Public demand probe](results/public-demand.json) · [Additional contract checks](results/additional-controls.json)
