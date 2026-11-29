# Independent runtime reference programs

These fixed programs are independent inputs to the maintained differential
tests. They are copied and compiled directly. Current compiler sources are
separately authenticated by their ordinary build receipt and exercised by the
tests; changing current source does not regenerate an oracle.

## Direct source inventory

| Fixed reference | Established input | One-time compile-ready change |
| --- | --- | --- |
| `graph/FrozenGraph.hs`, `FrozenSolver.hs` | C4 graph algorithms from `875e483de49655030c4ffba1995b60610a50273a` | Reference graph operations use the collection models below. Reverse-edge insertion and removal operate on set membership. Disjointness checks key membership. |
| `graph/GraphMapModel.hs`, `GraphSetModel.hs` | Standard-library `Data.Map.Lazy` and `Data.Set` over signed `Int64` | `OracleTypes` converts between the finite model and graph fields and checks prefixes, cardinalities and bitmaps with `Data.Bits`. |

P1 uses the sorted-entry collection models and selector rules under
`crate-optimizations/p1`. P3 checks the public unit metadata fields, scalar framing, fingerprints,
and a closed inference example in `controls/p123`.

The established Patricia preparation is recorded at
`171717ad5bd025ee977d4ca9fd8f93abcbc68612`. The current graph suite uses
the maintained collection models directly and records their bytes in each run.

`controls/` contains ordinary maintained tests, fixtures, and comparison
helpers. In particular, names such as `SessionOracle`, `TransactionOracle`,
and `C4ProjectionOracle` describe comparison helpers, not frozen algorithms.
Their Int64 annotations, Patricia boundary checks, compact-scope comparisons,
and authored expectations are explicit Haskell/JSON source. They have no fixed
SHA admission rule; receipts hash the inputs used by each run. The same applies
to the existing `OracleTypes.hs` bridge and `PatriciaOracleControls.hs`.

## Validation reference

`graph/ConstraintModel.hs` describes the ordered equation and projection stream.
The validation suite compares the public functional compiler and the session
compiler, checks the authored acceptance and demand cases, and compares both
session solve entries with the functional constraint model.
