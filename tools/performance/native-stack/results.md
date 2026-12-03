# Bounded native stack for ordinary iteration

Compiler `1b643446` was compared with `127f915c`. All fixtures use the source
library functions and instances. Both producers emitted identical LLVM for
`FoldM`, `Iteration`, `MixedDemand` and the three checked-library ClassDemand
variants. Compiler, LLVM, runtime and binary hashes are in [provenance.json](evidence/provenance.json).

## Where frames accumulated

* In `foldM`, the recursive call is inside a continuation passed to a projected
  dictionary method. Specializing an invariant, known constructor argument makes
  the actual method visible to the inliner. A saturated tail call can then use
  the boxed worker entry. The analysis uses constructor shape and local callee
  identity. A runtime-selected method keeps its normal application semantics.
* In a discarded `mapM`, the worker inspected the recursive result, built a cons
  and returned that list in a success constructor. Forwarding the recursive
  result requires every return to preserve the constructor tag and all fields
  observed at that consumer. A different branch can still demand the original
  result. The nonstandard dictionary fixture counts the individual calls to
  bind and return, including calls made when the final list is ignored.
* In the historical checked solver, `IntMap.foldrWithKey` suspended the second
  subtree in an accumulator. Each successful predicate forced the next thunk,
  which called back into the worker. A private worker used by memoizing thunks
  returns the pending accumulator to the existing force loop. Ordinary worker
  calls retain their WHNF result. Captured values and arguments use the same
  rooted preparation and physical worker arity, including padding.

The tail-transfer proof requires saturation and compatible worker entries. An
escaping continuation, a partial application, or an unproven result observation
keeps the ordinary path. A demanded result-producing `mapM` can still exhaust
the stack while rebuilding a large list. The strict `foldr (+)` control has
pending additions. Heap allocation can grow with input size on the bounded-stack
paths too.

## Native stack

Linux x86-64 had an 8 MiB soft stack limit, 4 KiB pages and Clang 21.1.8.
Each cell gives the upper bound in bytes for O0 / O2. Both levels used the
same O2 C runtime. The Linux records include 64 parent and 238 candidate runs
with matching outputs. The largest within-case spread for the candidate was
22,784 bytes. The source-level early error and poison cases have separate
oracles. [Linux page bounds and per-platform outputs](evidence/native-runs.csv)

| Ordinary source | 1,024 iterations | 32,769 iterations | 1,000,000 iterations |
| --- | ---: | ---: | ---: |
| `foldM` | 30,608 / 28,400 | 30,704 / 30,896 | 27,552 / 28,208 |
| `mapM_` | 29,824 / 28,992 | 31,152 / 31,600 | 30,944 / 28,304 |
| Discarded `mapM` | 28,208 / 31,072 | 31,792 / 31,200 | 28,016 / 31,648 |
| Concrete `Either` bind | 28,128 / 32,064 | 29,616 / 30,000 | 31,024 / 28,736 |
| Shared let, discarded branch | 28,816 / 28,656 | 29,872 / 29,920 | 30,256 / 30,128 |
| Short-circuiting tree, full traversal | 30,880 / 31,904 | 31,040 / 32,320 | 34,752 / 31,248 |

On the same `foldM` input, the parent at O0 went from 372,272 bytes at 1,024
to 1,400,080 at 4,096. Discarded `mapM` went from 528,544 to 2,108,576 bytes.
Concrete ST and IO bind, strict higher-order fold and mutually recursive controls
already succeeded at a million iterations in the baseline. Windows Clang 23.1.3
ran the same 238 candidate cases and produced each expected output and exit code.
All 14 PE headers reserved 1,048,576 bytes of stack and committed 4,096 initially.

## Historical solver

The checked foundation and inference libraries were separate compilation units.
With the original module and original 32,769-node fixture, `checked`, `ordered`
and `invalid` reached 36,736 / 31,920, 35,568 / 29,616 and 35,232 / 31,056
bytes respectively. Changing only the fixture's size selector allowed a million
nodes. The three upper bounds were 37,456 / 32,176, 39,376 / 31,072 and
35,744 / 29,712 bytes. Both successful modes printed `1000000/1000000` and the
invalid case diagnosed dependency `1000000` on Linux and Windows.

The explicit traversal in the current solver is still cheaper. At 32,769
nodes the original `checked` form allocated 116,165,632 bytes and took a median
48.37 ms of CPU at O2. The current form allocated 107,777,072 bytes and took
44.44 ms on the same inputs and compiler. The other two modes also retained an
allocation advantage. This supports keeping the existing solver implementation.
[Paired ClassDemand measurements](evidence/class-demand-cost.csv)

## Generated-program cost

The M4 comparison used eight ordinary workloads, sizes 0, 4,096 and 8,192, and
seven alternating ordinary-process samples per side. Times include process and
collector startup. The table shows O2 at 8,192 iterations. The two producer
lanes were measured separately. [All O0/O2 samples and allocation volumes](evidence/generated-programs.csv)

| Producer | Workload | Parent / candidate CPU (ms) | Parent / candidate GC bytes | Parent / candidate peak RSS (bytes) |
| --- | --- | ---: | ---: | ---: |
| GHC-hosted MLF | `foldM` | 3.58 / 2.52 | 4,873,792 / 1,993,744 | 9,863,168 / 3,997,696 |
| MLF-native MLF | `foldM` | 5.59 / 4.48 | 4,873,792 / 1,993,744 | 9,863,168 / 3,997,696 |
| GHC-hosted MLF | discarded `mapM` | 5.02 / 2.63 | 8,573,168 / 1,497,824 | 15,745,024 / 3,457,024 |
| MLF-native MLF | discarded `mapM` | 6.99 / 4.48 | 8,573,168 / 1,497,824 | 15,745,024 / 3,457,024 |

On both producer lanes the `FoldM` translation unit shrank from 55,140 to
51,513 bytes of LLVM text. `Iteration` shrank from 213,619 to 199,974 bytes.

## Full compiler build and link

The GHC-hosted tools built and linked both native executables from the same
1,969 tracked files at `127f915c`, in fresh build and cache directories. The
parent took 252.39 s wall and 250.31 s CPU with a peak RSS of 1,061,961,728
bytes. The candidate took 252.98 s wall and 247.01 s CPU with a peak RSS of
1,066,778,624 bytes. This is one sequential pair on the M4. The 0.58 s elapsed
difference is smaller than the variation across earlier runs. Each target's
receipt records its LLVM emission, object compilation, link, dependencies and
cache status. [Frozen inputs and GHC-hosted cold receipts](evidence/cold-ghc.json)
