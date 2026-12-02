# Declare the concrete IO type of the package-plan compiler

The unannotated GHC 9.14.1 build inferred `(CheckedTerm -> Either String [String]) -> Builder -> Package -> String -> Json -> Json -> IO Json` for `MLF.PlanBuild.compileInPlan`. The change adds that signature and its qualified type import. The function body is byte-for-byte unchanged. The root package builds executables and exposes no library.

MLF checks the annotated source with the available concrete dictionaries. The two admitted root interfaces contain the same 272 binders. The ordinary argument and result types are alpha-equivalent for all 272. Four checked xMLF calling conventions change because their leading concrete evidence parameters change.

| Binding | Previous dictionary parameters | With the signature |
| --- | ---: | ---: |
| MLF.PlanBuild.compileInPlan | 642 | 0 |
| MLF.PlanBuild.compileTarget | 654 | 12 |
| MLF.PlanBuild.run | 672 | 30 |
| MLF.Entry.Emlf.buildCommand | 1,348 | 64 |

For `compileInPlan` the original open type included 110 copies of `Monad IO` and 532 copies of `IsString String`. All four affected function tails were compared by the compiler’s `T.alphaEq` after removing only the concrete leading evidence. The package’s newly built checked artifacts and generated executable use the updated calling conventions.

The isolated final-root test freshly checked 272 groups against nine already-published dependencies. Eight alternating trials on logical CPU 22 gave geometric CPU times of 15.030 seconds before and 5.883 seconds after. Geometric peak RSS was 2206.9 MiB and 364.1 MiB respectively. Every repeated checked object matched its own configuration’s SHA-256.

The certified whole-compiler cohort used the annotated package as its own target on CPU 23. Both MLF arms built all ten crates and 6,952 fresh groups from empty target caches. Each GHC arm rebuilt the same 108 source modules with `-O2 -j1`. Both native executable pairs passed all twelve behavior checks. Single-process MLF peak RSS was 1577.75 and 1577.75 MiB. The geometric MLF time was 160.691 seconds and GHC took 129.467 seconds, giving 1.24117×. The emitted LLVM was 149,587,141 bytes. These figures apply to compiling the changed source. The unmodified source remains an independent workload. Other logical CPUs were active.

The public package-level `build --plan` matrix exercises a different CLI path from the timed `build --emit llvm --steps` endpoint. With Linux’s 8 MiB soft stack, the generated baseline, direct-frame, and annotated executables all received SIGSEGV in single/split/ir, multi/fused/ir, and multi/split/ir. The GHC-generated controls completed those paths. The annotated GHC host passed the complete ten-case matrix at the default stack size. At a 128 MiB soft stack all three MLF-generated executables passed the eight build strategies, the offline release, and rejection cases. Each of the eight linked programs printed 42. A separate ordinary MLF client localized the default-stack failure to decoding the installed binary Prelude object.

[Portable measurements and hashes](plan-build-explicit-io-type-ac04460d.json)
