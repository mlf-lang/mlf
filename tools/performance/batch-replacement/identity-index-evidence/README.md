# Checked LLVM replacement queues

The baseline is `0be9c85e83ab3b3b851b7d5d8094d9b8eee5303d`. The measured candidate is `3ac688ae84bf50145fc021f5961efbbd3c45c33a`. It changes how the checked optimizer stores and consumes admitted replacements. Public named operations remain observable to the semantic controls.

## Reproduce the checked emissions

Use Linux x86-64 and Python 3.11 or newer. The original machine used GHC 9.14.1, Clang and LLVM 19.1.1, BDWGC 8.2.6 and GMP 6.3.0. Put these programs on `PATH` and make the GC and GMP headers and libraries visible. Use a fresh experiment directory containing this package's `drivers/`. Run each command from that directory. Reserve one physical core and its SMT sibling for the timed group. The examples use logical CPU 2 on a 9950X3D, whose sibling is CPU 18.

```sh
git clone https://github.com/mlf-lang/mlf.git base
git -C base fetch origin refs/pull/105/head
git -C base checkout --detach 0be9c85e83ab3b3b851b7d5d8094d9b8eee5303d
git -C base worktree add --detach ../integrated-src 47d21ce9de069a9b4f452d4cf24903bbc5651c02
git -C base worktree add --detach ../reviewed-src 3ac688ae84bf50145fc021f5961efbbd3c45c33a
python3 -B base/tools/shared/build.py --bootstrap-only --optimization 2 --build-dir "$PWD/build-a"
python3 -B integrated-src/tools/shared/build.py --bootstrap-only --optimization 2 --build-dir "$PWD/build-e"
python3 -B reviewed-src/tools/shared/build.py --bootstrap-only --optimization 2 --object-cache "$PWD/build-e" --build-dir "$PWD/build-f"
FREEZE_EMLF="$PWD/build-a/bin/emlf" python3 -B drivers/freeze.py base frozen
python3 -B drivers/driver.py base diag --diagnostic
python3 -B drivers/reviewed_driver.py reviewed-src diag-f --diagnostic --producer build-e
python3 -B drivers/measure.py diagnostic results/baseline-demand --diag diag/emlf
python3 -B drivers/measure.py diagnostic results/reviewed-demand --diag diag-f/emlf
python3 -B drivers/driver.py base meter-a --producer build-a
python3 -B drivers/driver.py reviewed-src meter-f --producer build-e
taskset -c 2 python3 -B drivers/measure.py paired results/checked --cpu 2 --b meter-f/emlf --block ABBA --block BAAB
python3 -B drivers/summarize.py results/checked/receipt.json
```

The freezer calls the real compiler's checked emission to produce every interface and object pair once. All later runs consume those same files. The four generated shapes are the 512-declaration dependency chain, 128-binding queued callback chain, 96-way case and 64-binding recursive ring. The full workload is the actual `MLF.Entry.Emlf` closure of 108 modules in ten crates. Its checked stage inferred 7,019 groups. Input filenames inside the resulting interfaces can depend on the checkout directory. Hash once there and reuse that one preparation for every leg.

Both metered binaries use identical O2 flags, the same host C sources and GHC RTS `-F2 -A32m`. The metering driver links the public CLI with RTS statistics enabled. Every timed candidate invocation used ELF `fd3a9d67c1e6fd60b9bef1217dd14cee003d6c0050841f8689f3d4cb93aa2b81`. Its object seed came from `47d21ce9`. All 204 source and configuration hashes were checked on both revisions. Only `Bootstrap.LLVM.Optimize` changed. The build log records GHC recompiling that module from `3ac688ae` and the CLI wrapper. Replaying that recipe in another output directory reproduced the optimizer object byte for byte. The complete replayed ELF had a different digest. The separate canonical O2 build from `3ac688ae` supplied the tools for the semantic checks.

Each measured invocation is `emlf build --emit llvm --interface FILE`. The driver hashes the LLVM after stopping the timer. Diagnostic O2 binaries contain demand probes and run separately. Compare their output hashes against both measured binaries before using their event counts. An absent event has count zero.

## Reproduce the cold native package build

```sh
set -e
PYTHONPATH="$PWD/base/tools/performance/full-compiler" python3 -B drivers/freeze_split.py --source base --output split-input
sha256sum split-input/workload.json
build-a/bin/mlfpkg --manifest "$PWD/split-input/mlf-package.json" lock
cc -std=c11 -O2 -Wall -Wextra -Werror base/runtime/mlf_build_runner.c -o mlf-build-runner
ulimit -s unlimited
mkdir -p results

run_cold_block() (
  set -eu
  order=$1
  block=$2
  mkdir "$block"
  taskset -c 15 python3 -B drivers/quiet_lane.py > "$block/preflight.log"
  taskset -c 15 python3 -B drivers/cpu_observe.py "$block/host.jsonl" \
    --seconds 21600 --until "$block/finished" &
  observer=$!
  trap 'touch "$block/finished"' 0
  taskset -c 2 python3 -B drivers/split_candidate.py \
    --candidate meter-f --order "$order" --output "$block"
  touch "$block/finished"
  wait "$observer"
  trap - 0
)

run_cold_block ABBA results/reviewed-split
# The recorded run placed the registered callback-chain benchmark here.
run_cold_block BAAB results/opposite-split
```

The manifest hash is `8b982426af3dcc4b2e7c36802b331e548ea1298e9c71d82c6323b4d3e70c5638`. Each leg uses `mlfpkg --jobs 1 --locked build --crate-layout multi --schedule split --link-mode native --target emlf` with its own empty build and cache directories. The hosted compilers read identical MLF sources and use the same package manager, runner, Clang, C runtime and lock. Each of the eight legs recorded 24 outer target cache misses and inferred all 7,019 groups afresh. The ten crates also reused 49 dependency-object validations within each build. The driver checks the one-job schedule, native compiler digest, implementation identity, inferred type and runtime output.

Archive the per-leg outputs from each block before generating its tables. POSIX tar preserves subsecond package-report modification times for aligning host samples to each leg. Run the following from the experiment directory with GNU tar.

```sh
set -e
for block in results/reviewed-split results/opposite-split
do
  (
    cd "$block"
    tar --format=posix -czf raw.tar.gz \
      [0-3][AB]/alloc/*.rts [0-3][AB]/build/build-report.json [0-3][AB]/build.log
  )
  python3 -B drivers/split_phases.py "$block/raw.tar.gz" \
    --receipt "$block/receipt.json" --tasks "$block/tasks.csv" > "$block/phases.csv"
  python3 -B drivers/lane_summary.py "$block/host.jsonl" \
    --cold-receipt "$block/receipt.json" > "$block/lane.json"
done
python3 -B drivers/summarize_cold.py results/reviewed-split/receipt.json \
  results/opposite-split/receipt.json > results/cold-combined.json
```

## Read the measurements

Each adjacent pair contains one baseline and one candidate. In the raw receipts `A` is the baseline and `B` denotes the candidate identified by its executable digest. Report the wall and CPU changes per adjacent pair as well as across-leg medians. The short shape timings include process startup and shared-machine noise. Report RSS and allocation effects independently.

Wall time covers process launch through exit. CPU is the sum of user and system time from `wait4`. Checked-emission RSS is the compiler's peak KiB. For the cold package build, the process-tree maximum of individual RSS comes from `wait4`. A second process-tree figure samples and sums the current RSS of descendants every 250 ms. Shared mappings can contribute to several processes and short peaks can fall between samples. Allocated bytes are from individual GHC RTS records. The cold total sums the hosted compiler processes. The wall and CPU measurements also include the manager, runner, Clang and native link.

The observer on CPU15 records CPU2 frequency, machine load, CPU18 user, nice and system ticks, and the affinity of local tools about every two seconds. Each cold block starts its own observer with a six-hour limit and signals it at completion. The recorded ABBA and BAAB builds took about 45 and 36 minutes. `lane_summary.py` selects the sampling intervals inside each leg using the package report's write time and measured wall duration. `split_phases.py` checks all 21 compiler invocations per leg against the package report before emitting the phase and task tables.

## Repository controls

The qualification driver runs the registered batch, IO and graph adapters against a source-matched O2 producer, then builds and runs the original indexvec graph test at O0. Run it on the candidate and on the scratch baseline checkout. Set `MLF_GC_PREFIX` to the BDWGC prefix and make the GMP headers and libraries visible through `CPATH` and `LIBRARY_PATH`.

```sh
mkdir -p results
fixture=tools/performance/batch-replacement/Main.hs
git -C base diff --exit-code HEAD -- "$fixture"
cp "reviewed-src/$fixture" "base/$fixture"
python3 -B drivers/qualify_candidate.py base build-a results/semantic-baseline.tar.gz
git -C base restore --worktree -- "$fixture"
python3 -B drivers/qualify_candidate.py reviewed-src build-f results/semantic-candidate.tar.gz
python3 -B drivers/compare_semantics.py results/semantic-baseline.tar.gz results/semantic-candidate.tar.gz
(cd reviewed-src && python3 -B tools/testing/run.py benchmark-provenance)
```

Both arms exercise the batch fixture through the public API. The baseline runs its original graph suite. The candidate adds the heterogeneous `IntMap.disjoint` oracle to that suite. The comparison checks the registered test IDs and the bytes of the native, interpreted and batch outputs. Each run also checks the indexvec probe and its empty standard error.

To replay the public laziness regression by itself, copy `probes/PendingDemand.hs` to the experiment directory and run `python3 -B drivers/partial_queue.py`. The baseline prints `1`, revision `47d21ce9` raises `removed forced`, and the reviewed candidate prints `1`. The additional cache and signed-key checks are in `probes/CachedContracts.hs` and `probes/SignedDisjoint.hs`. The two declaration-route fixtures, their independent arithmetic check and `route-89.patch` document the integration with #89 at `96176479`. The patch applies to a combined checkout of #89 and the reviewed candidate.

From the experiment directory, build both native tools together and use them for the repository's fresh self-host gate. The build runner compiled above and a working `MLF_GC_PREFIX` are required. The last command verifies the on-disk LLVM and executables and archives the two package reports and the six native gate observations.

```sh
experiment="$PWD"
export MLF_BUILD_RUNNER="$experiment/mlf-build-runner"
export MLF_CLANG="$(command -v clang)"
(
  cd reviewed-src
  native_build="$PWD/.mlf-build/issue41-native"
  "$experiment/build-f/bin/mlfpkg" --manifest "$PWD/mlf-package.json" \
    --compiler "$experiment/build-f/bin/emlf" --runtime "$PWD/runtime/mlf_runtime.c" \
    --clang "$MLF_CLANG" --build-dir "$native_build" --cache-dir "$PWD/.mlf-build/issue41-native-cache" \
    --jobs 2 --timeout 21600 --locked build --target emlf --target mlfpkg
  export MLF_COMPILER="$native_build/bin/emlf" MLF_PACKAGE_MANAGER="$native_build/bin/mlfpkg"
  export MLF_BUILD_REPORT="$native_build/build-report.json"
  python3 -B tools/testing/run.py self-host-native --report "$PWD/.mlf-build/issue41-selfhost.json"
)
python3 -B drivers/verify_fixed_point.py reviewed-src build-f results/self-host
```

For the official compiler-shapes comparison, apply the candidate diff to a separate checkout of the baseline. The harness uses that checkout's HEAD as its reference. It authenticates source paths and digests, so build the ordinary O2 candidate producer in that checkout. The recorded run reused the ordinary baseline producer from the checked experiments. Register it using the harness's own authentication and let the harness prepare its compiler-specific fixed dependencies.

```sh
git -C base worktree add --detach ../shape-src 0be9c85e83ab3b3b851b7d5d8094d9b8eee5303d
git -C base diff --binary 0be9c85e 3ac688ae | git -C shape-src apply -
git -C shape-src diff --exit-code 3ac688ae
python3 -B shape-src/tools/shared/build.py --bootstrap-only --optimization 2 --build-dir "$PWD/build-shape"
python3 -B drivers/prepare_shape_reference.py shape-src build-shape base build-a
(
  cd shape-src
  taskset -c 2 python3 -B tools/performance/compiler-shapes/bench.py all \
    --workdir "$PWD/.mlf-build/issue41-shapes" --cohort issue41-queue --label issue41-queue \
    --endpoint crate-fused-v1 --family queued_callback_let_chain --size 128 --repeats 3 \
    --producer "$experiment/build-shape" --source "$PWD" --builtin-prefix "$experiment/frozen/builtin" \
    --ghc "$(command -v ghc)" --clang "$MLF_CLANG"
)
```
