# Independent batch-replacement oracle

`Optimize.hs` is the complete source from `7bf7ac6db5e3db2daff2e0a1c249e68ae0db2d0c:libraries/mlf-llvm/Bootstrap/LLVM/Optimize.hs`.
Its original SHA-256 is `b1a1e81d21a81300e8df8be5c62d21c824496e77c8040e3ca5cc122c4334fee4`.
Only `exact-pass-optimize-seeds` uses this reference, for the 18 IO programs
that the current frontend translates before comparison. The other eleven case
IDs run independently when selected. A full suite includes the reference.
It gives the module a separate test name when compiling alongside the current
implementation; the algorithm body is unchanged. The run receipt binds both
the current source and the reference fixture to the actual execution.
