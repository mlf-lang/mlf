# Share a local worker’s invariant call across callback invocations

The checked LLVM optimizer can bind a saturated call outside a callback when the callee is a local worker and every argument is a variable already in scope there. The binding stays lazy. A second call with different arguments receives a separate binding. The transformation uses lexical identities and the worker’s arity. It runs after type checking, including elaboration of class dictionaries.

## Generated program behavior

The original compiler’s query-index publisher has two row callbacks that request the same declaration rank table on every visit. Each callback receives a different pair of enclosing evidence variables. A diagnostic compared the ordinary and instrumented LLVM byte for byte, then identified two separate lifted calls with those exact pairs.

Two generation files from the frozen 103-module compiler workload were decoded and re-encoded. Each digest matched the existing SHA-256 filename. The generated publisher ran in candidate, parent, parent, candidate order on one CPU with a fixed input path, runtime object and 256 MiB stack. Times below measure index preparation. The final column covers the entire probe process, including loading the saved graph and printing its digest.

| Frozen crate | Parent preparation | Candidate preparation | Candidate / parent process time |
| --- | ---: | ---: | ---: |
| mlf-inference | 19.888 s, 21.334 s | 0.174 s, 0.185 s | 0.0496 |
| mlf-llvm | 9.684 s, 10.286 s | 0.058 s, 0.060 s | 0.0643 |

A separate higher-order fold used two different functions to calculate row scores. For 4,096 rows, the original generated program took 1.635 and 1.177 seconds. The candidate took 0.0063 and 0.0040 seconds. GHC and a Python calculation independently agreed on the result for representative inputs, and the longer runs matched the independent formula. The checked controls also cover distinct class instances, lexical shadowing, partial applications, unused failures and the identity of the first demanded exception.

## Compiler qualification on 6a4f9d0e

The stock MLF compiler checked the modified backend in 860 fresh groups. All 968 existing exports retained their checked types and six optimizer helpers were added. Regenerating the builtin produced exactly the same bytes. The project graph suite passed its 1,032 SCC and reachability comparisons and its query and package checks. The new tests passed 11 structural checks and 39 independent evaluation and demand checks. The generated-program fixtures supplied 120 additional observations across GHC and two native code generators.

Both compilers built the candidate’s own 108-module source. The MLF lane finished in 150.397 seconds with 6,992 fresh groups and zero reused. The GHC lane finished in 122.707 seconds. Both linked programs passed the 12-command behavior comparison. This was one qualification run per lane.

The two GHC-hosted MLF producers also built the unmodified frozen 103-module target in four cold, same-CPU runs. Each used the original builtin and an equal-length output path. Each inferred 6,585 fresh groups, reused zero and passed a 12-command comparison with the frozen GHC executable.

| Cold stage | Parent 1 | Candidate 1 | Candidate 2 | Parent 2 | Candidate / parent |
| --- | ---: | ---: | ---: | ---: | ---: |
| Source to LLVM, wall seconds | 91.246 | 93.300 | 88.874 | 93.034 | 0.9883 |
| Clang compilation, CPU seconds | 30.734 | 37.588 | 33.787 | 34.809 | 1.0896 |
| Full linked endpoint, wall seconds | 123.112 | 132.459 | 123.892 | 129.196 | 1.0158 |

The complete cold build took 1.58% longer in this comparison. The source-to-LLVM stage used 1.25% less process CPU. The generated-program speedups above apply to execution of those programs.

The original frozen 103-module input was also compiled by two MLF-generated versions of the same checked compiler. The candidate wrote all ten checked objects and query reports in about 500 seconds. All twenty files matched the parent byte for byte and covered 6,585 fresh groups. The earlier parent wrote its last report at about 940 seconds. Both processes exhausted the 6 GiB address-space limit during final LLVM emission. They used the same 128 MiB stack. The earlier parent ran on a different CPU and at a different output path. These runs left the full native-hosted endpoint unqualified.

## Integration on c7e90976

The parent already uses direct integer comparison in the query publisher. The earlier publisher timings measure the isolated change on 6a4f9d0e. The incremental publisher speedup on c7e90976 remains unmeasured.

The unmodified parent compiler checked the new optimizer. Regenerating the builtin produced exactly its committed bytes. Across the ten interfaces of the 108-module build, all 7,387 existing value types matched syntactically and all 566 datatype declarations matched structurally. The optimizer adds six signed helpers.

The two ordinary lanes compiled the candidate's own 108-module source. The GHC-hosted MLF producer took 131.808 seconds end to end, with 6,993 fresh groups and zero reused. GHC took 115.881 seconds. Both linked compilers passed the 12-command comparison. The MLF-to-GHC wall-time ratio was 1.1374 in this single pair.

The registered graph suite and all 120 generated-program observations also passed on the integrated source. In four alternating runs of the independent 4,096-row two-function fold, the unmodified parent took 1.035 and 1.043 seconds. The candidate took 0.00397 and 0.00419 seconds. All four printed the independently calculated value 240719513600.

The [machine-readable evidence](fused-plan-scoped-local-calls.json) records raw timings, digests, stage limits and source identities.
