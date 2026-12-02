# Source-signed string-list fallthroughs

The matched cold build against the preceding compiler (`2d971a86`) took 11.75% less wall time. Maximum individual process RSS fell from 2.85 GiB to 1.29 GiB. The highest-RSS process can change between stages. The geometric ratio of sampled process-tree peaks was 0.601. All four native executables passed the same 12-command oracle. All ten crates in each run retained the same public interface, group identities, and semantic fingerprints.

| Frozen target | Logical CPU | MLF / GHC / GHC / MLF (seconds) | Geometric MLF/GHC |
| --- | ---: | --- | ---: |
| Original upstream (`13751c08`, 6,585 groups) | 2 | 154.089 / 125.919 / 134.333 / 177.218 | 1.271 |
| Exact changed compiler sources (6,594 groups) | 26 | 157.015 / 150.400 / 144.133 / 161.464 | 1.081 |

Each comparison compiled and linked all 103 modules, including the nine library crates and the executable. MLF used the production fused plan and Clang 18.1.3 with `-O2`. GHC 9.14.1 used `-O2 -j1`. Every MLF invocation reported zero reused groups. Both timed cohorts passed both linked executable-pair oracles. The change remains above the issue's wall-time threshold on both workloads.

The independent A/B/B/A trial kept the original target, logical CPU 2 and equal-length output directories fixed. Full cold times were 173.643, 161.652, 144.278 and 172.459 seconds. Other experiments ran on separate logical CPUs of the same host. The comparison against the preceding commit produced nearly identical LLVM text sizes. Most of the reduction in LLVM size relative to unmodified upstream already existed in the preceding compiler.

One hundred direct comparisons preserved inferred types, diagnostics, acceptance and execution results. A separate 32-command linked program matrix covered polymorphism, classes, recursion, generated LLVM, Unicode I/O and rejection. The incremental replay exercised cold, warm, invalid, restored and edited sources with `-Zincremental-verify-ich`.

The [machine-readable record](fused-plan-ground-dispatch.json) includes stage times, both memory measures, oracle and artifact hashes, and the incremental outcomes. To reproduce, use the [cold build commands](fused-plan-2d971a86.md#reproduce-the-published-cohort), select the compiler source revision containing this change, and freeze either `13751c08` or that same compiler source revision as the target. Keep the compiler sources, manifests, and output paths fixed within each comparison.
