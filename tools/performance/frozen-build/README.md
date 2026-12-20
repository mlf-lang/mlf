# Frozen arm64 backend experiment

Keep the producer, source checkout, SDK and tool paths fixed. The producer must
be an authenticated GHC `-O2` build of this checkout. For external IR-bridge
comparisons, pass an external Darwin arm64 LLVM-to-object tool via `--ncg`.
All output directories must be empty. Use a fresh directory for each
independent run.

On Darwin arm64 the full trend experiment prepares two native tool pairs once
and measures four combinations. The first letter selects the seed compiler's
backend, the second selects the backend compiling the frozen input. A uses
LLVM text and the external C++ tool. B emits objects inside `emlf`.

```sh
python3 -B tools/performance/frozen-build/benchmark.py run \
  --mode trend --backend-matrix --repeats 4 \
  --producer "$HOSTED" --ncg "$BRIDGE" --output "$RUN"
```

Each round measures GHC once, then hosted and native Fused and Split for
every combination. That is 17 fresh builds per round. Only the GHC reference
is shared across combinations. A balanced order rotates the combinations
within each lane. The lane order reverses on alternate rounds. Every MLF
measurement includes object generation, linking and signing. Tool preparation,
product checks and formatting the report stay outside the measured commands.
With `--repeats 1` the output describes one observation.

On machines with limited disk space add `--archive-rounds` to the backend
matrix command. After every group of 17 builds and product probes, the
driver writes `cold-round-N.tar.gz`, verifies every path, mode, file size
and SHA-256 against the raw tree, then checkpoints the archive digest in
`backend_matrix.archives` before releasing that round's cold directories.
Each archive is relative to the output directory. Restore one round with
`tar -xzf "$RUN/cold-round-1.tar.gz" -C "$RUN"` after checking its digest.
Setup inputs, the seed caches, frozen source and top-level reports stay
uncompressed. Keep space for them, all archives and one complete raw round.
Archiving runs synchronously between rounds and outside the reported times.

The regular matrix and first-round aliases in `report.json` describe A/A.
`backend_matrix` records the second seed, all other cells, exact order, medians
and ratios. For each ratio take the median of **within-round** ratios.
Use `sampled_process_tree_peak_rss_bytes` for the tree memory comparison.
`peak_rss_bytes` is the kernel process high-water mark. The samples may count
shared pages twice. Keep GC and GHC RTS allocation measures separate.
A passing receipt establishes the benchmark contract. The performance criteria
require two independent runs and a separate evaluation of baseline variation.

Recheck a completed arm64 trend with `audit_batches.py`. Keep the cold
directories or the round archives next to the original JSON. The verifier
accepts moved output directories and streams archives without extracting
their trees. Pass `--codesign` on macOS to materialize one executable at a
time in a private temporary directory for signature verification. It never
runs those executables. This audit also reads query groups and package
manifests, checks generated files against their hashes and reconstructs the
serial scheduler evidence. With `--reports-only` it skips the product checks.

```sh
python3 -B tools/performance/frozen-build/audit_batches.py --codesign \
  --require-m4 "$FIRST/report.json" "$SECOND/report.json" > audit.json
```

Omit the second path for a single run. Two inputs require independent
four-round backend matrices and matching CPU, toolchain, producer and seed
identities. The comparison gives the A/A range and median absolute deviation,
the paired ratios per cell, per-batch metrics and median stage times.
`--require-m4` checks the CPU model reported by macOS. A successful audit
alone makes no decision about acceptable performance.

To inspect one combination use `--full-matrix` with independent
`--seed-backend` and `--output-backend`. Allowed values are `llvm`, `cpp-ncg`
and `mlf-ncg`. Selecting `cpp-ncg` also requires the corresponding tool path
through `--seed-ncg` or `--ncg`. Supplying the path alone still selects the
bridge. For example, to build the seed with the bridge and measure direct
output, use

```sh
python3 -B tools/performance/frozen-build/benchmark.py run \
  --mode trend --full-matrix --producer "$HOSTED" \
  --seed-ncg "$BRIDGE" --output-backend mlf-ncg --output "$AB"
```

For an LLVM reference or an explicit recovery build use
`--seed-backend llvm --output-backend llvm` in a new output directory
and omit both external tool paths. The direct route rejects hidden IR
intermediates, wrong compiler identities and mismatches between generated
objects and the final link. Retain failed directories for inspection.

Run the local harness regression tests from this directory with
`python3 -B -m unittest discover`. The simulated backend combinations exercise
receipt validation and scheduling. Real backend semantics and byte stability
are checked separately by the native bootstrap harness.
