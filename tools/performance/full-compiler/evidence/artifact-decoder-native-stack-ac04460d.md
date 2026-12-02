# Bounded native stack during typed artifact decoding

The MLF-native package compiler on `ac04460d` reached the end of its 8 MiB Linux thread stack while reading the builtin crate object. A single tail-recursive driver in `Bootstrap.ArtifactStructure` now handles every successful decode step. The fixed native compiler reads the original artifacts through the public package command.

## Reproduction

The original native compiler crashed with SIGSEGV in single/split, multi/split, and multi/fused package builds using the IR link mode. In a separate reproduction the closed 182,111-byte builtin object passed the binary graph reader. Typed field decoding then exhausted the stack. GDB reported 70,114 native frames in that standalone reader. On the older archived compiler, whose decoder matches `d7676bfc`, the corresponding archived builtin produced the same failure at 8 MiB and decoded successfully at 128 MiB.

The previous task list bounded graph work, but continuation calls between shape dispatch, field scheduling and the driver kept native frames active. The new driver receives the next task list, result stack, work budget and memo in one value. A task returns an error immediately or returns the next state. Checks for shape, order, expansion and memoized values still run at their existing points.

## Verification

| Check | Original | Fixed |
| --- | --- | --- |
| Distinct ordered text fields, default 8 MiB | 2,048 and 4,096 pass. SIGSEGV at 8,192, 16,384 and 32,768 | All five sizes pass, with every field verified |
| Registered native `RawBinaryShared` typed fixture at 8 MiB | SIGSEGV | PASS |
| Native Windows reader, default 1 MiB PE stack | 256 fields pass. Windows returns `STATUS_STACK_OVERFLOW` at 8,192 | 256, 8,192 and 32,768 fields pass, with every field verified |
| Native package strategy suite | Three original IR controls fail at 8 MiB. All ten pass at 128 MiB | All ten cases pass at 8 MiB. Each of the eight linked executables prints `42` |

GHC-hosted tests passed for 271 artifact constructors, wide/deep/shared graphs, root limits, admission, distribution and open interfaces. All 43 modular artifact tests passed. Both native writers also produced the same 69,632 bytes for the 8,192-field case at the default stack.

Two independent end-to-end builds compiled all 108 shared modules in ten crates, with 6,958 fresh inference groups and zero reused groups each. The first used the public GHC producer to compile the changed decoder. The second used a fresh GHC 9.14.1 `-O2` producer rebuilt from the fixed source, including the regenerated builtin identity. Clang 18 `-O2` linked both MLF-emitted compilers. Each ran the complete package suite at the default stack.

Both GHC producers also emitted byte-identical LLVM from the same unmodified checked compiler program. All 306,945,161 bytes matched the original source build. The Windows test ran native PE executables linked with the project runtime, BDWGC and GMP. Their PE headers had equal 1 MiB reserve and 4 KiB commit values.

## Native reader cost

Identical inputs were read four times per version on one logical CPU in ABBABAAB order. Each arm used a 128 MiB stack so the original program could finish. The table reports geometric means. These measurements cover the generated reader. Cross-core host work could affect wall time.

| Input | Original CPU | Fixed CPU | Original peak RSS | Fixed peak RSS |
| --- | ---: | ---: | ---: | ---: |
| Closed builtin crate object | 1.288 s | 1.198 s | 593.6 MiB | 560.2 MiB |
| 32,768 ordered text fields | 1.249 s | 1.044 s | 616.2 MiB | 566.6 MiB |

## Repeat the package checks

Use the MLF-generated compiler and its matching package manager, set the runtime GC prefix for the local build, and choose a fresh writable output directory. Both tools are executable paths.

```sh
ulimit -s 8192
MLF_COMPILER="$native" MLF_PACKAGE_MANAGER="$manager" \
  python3 -B tools/shared/test_build_strategies.py \
  --compiler "$native" --manager "$manager" --output "$fresh_output"
```

The JSON receipt contains source, wire, binary, compiler and oracle hashes, per-arm costs, and test outcomes. The generated builtin file on this base changed only its sixty-four-character source identity. Regenerate it from the final sources when integrating the two-file implementation and regression patch.
