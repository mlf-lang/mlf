# Map policy controls

This suite compiles the current Map implementation against a sorted association-list model and checks contents, key representatives, balance, counts, exception
order and value demand. Both `-O0` and `-O2` lanes are retained, with fresh Haskell
and C objects, bounded execution and owned-process-tree cleanup.

```sh
python3 -B tools/testing/run.py python-map-policy-prepare-map-policy
python3 -B tools/testing/run.py map-policy -- \
  --source "$PWD" --producer .mlf-build/shared-ghc \
  --output .mlf-build/map-policy-controls
```

The producer must be a complete current `-O0` or `-O2` GHC producer. Its receipt still
checks the current build inputs and toolchain. Preparation follows local Haskell
imports and quoted project C includes, copies that closure and the controls, and
records their actual digests. It checks these same inputs and outputs again after
execution. An edit before preparation creates a new run identity; an edit during
the run or a stale snapshot fails. There is no source-revision allowlist.

The 400-step mutation trace checks ordering, cached sizes, balance and map contents
after each operation. The dataset matrix exercises duplicates, signed key extremes,
custom comparator equivalence and noncommutative combines. Thirty balance probes
and 25 construction and union probes check value demand and first exceptions.
Rank and select for signed integer keys are exercised in the Patricia controls.
