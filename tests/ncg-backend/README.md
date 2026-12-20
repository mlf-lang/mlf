# Darwin arm64 backend differential tests

Run from the repository with Python 3.9+, Xcode command line tools, GMP, a
trusted S0 compiler and the compiler under test.
Use a fresh directory with room for the reference cache, traces, objects and
linked programs. The default GMP path is Homebrew's arm64 static library.
Pass `--gmp /prefix/lib/libgmp.a` to select another installation.

```sh
python3 -B tests/ncg-backend/run.py "$EMLF" \
  --seed "$S0" --output "$WORK/new-matrix"
```

Add `--family backends/native-arithmetic-boundaries` for a smoke test.
This filters the reference suite and its replay. It retains the command-line
checks, source modules, example programs and two worker tests.

The runner builds the existing interpreter, LLVM driver and suite with S0 and
uses the original interpreter and LLVM oracles (compiling S0 LLVM output via
Clang `-O2`, or an optional `--bridge` tool). The host wrapper records arguments and
temporary inputs before delegating to the original test supervisor. The
existing suite's fixture assertions, compiler checks and evidence remain
in place.

A full run requires 599 paired serialized coordinates. Each direct invocation
receives the corresponding checked xMLF, the original program or IO entry
mode and a PATH without tools. Native objects must have a Mach-O header.
The test calls the system linker separately via clang, using the same
traced runtime as the reference. Each executable runs once with default GC
settings and once with `MLF_GC_VERIFY=2 MLF_NURSERY_MB=1`. The runner checks
exit code, stdout, stderr and native trace bytes against the LLVM execution.
For rejected targets it requires that no object was published and compares
diagnostics. It strips the optional LLVM prefix and maps the CLI's input
filename to the reference drivers' `<target>` source name.

Additional tests use source-file object emission for every
`Tests.Modules.modulePrograms` fixture and three example programs.
Two cases outside the serialized matrix reuse the original definitions
from `Tests.NativeOptimization`. One emits an erased term through
`prepareBody` and `emitObject` in the interpreter. The other compiles the
unboxed-result source. Both verify the original expected output.

Inspect `control/suite.log`, `modules/summary.json`, `direct/rows.jsonl` and
`direct/summary.json` under the output directory. A successful run writes
`completed.json` with producer identities. To retest the same trusted
matrix at its original location, keep the original checkout, paths,
runtime and scratch snapshots in place and choose a fresh output directory.

```sh
python3 -B tests/ncg-backend/replay.py "$EMLF" \
  "$WORK/new-matrix/control/matrix-compact-gc" "$WORK/new-matrix/trace.o" \
  --output "$WORK/replay"
```

For a filtered run, also pass `--rows N` with the recorded matrix row count.
Replay runs local programs and restores test-specific files. Only use a
matrix you generated and trust. Run one replay per matrix at a time.

## Direct generation of the test generators

The following test takes hosted and native compilers from the same source
revision. It runs the existing machine and runtime tests, including their
GHC and interpreter checks and C oracles. Both compilers then build the
fixture generators as direct objects with an empty tool PATH. Their objects
must match byte for byte. Each linked generator must itself reproduce the
GHC reference object under `MLF_GC_VERIFY=2 MLF_NURSERY_MB=1` and report
at least one minor collection. The existing runtime checks use pkg-config
for GMP.

```sh
python3 -B tests/ncg-backend/generators.py "$HOSTED" "$NATIVE" \
  --output "$WORK/generators"
```
