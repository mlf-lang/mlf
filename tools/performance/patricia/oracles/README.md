# Graph and constraint reference models

The graph model unifies first-order equations and rebuilds binders on immutable
maps. Validation checks the binding forest, dominance, kinds and the first error.
The bounded and sparse input cases keep their specified error priorities.
The solver reconstructs reverse edges and the scope index from the graph for
its final audit. Jump tables extend to the depth of the generalization forest.
Projection, grafting and witness construction retain functional rules derived
from the C4 reference at `875e483de49655030c4ffba1995b60610a50273a`.

`GraphMapModel` and `GraphSetModel` use `Data.Map.Lazy` and `Data.Set` over
signed 64-bit keys. `OracleTypes` independently checks Patricia prefixes,
cardinalities and bitmaps when converting between these models and graph fields.
The integrated controls and permission-view suite use the same graph model.

P1 uses the sorted-entry collection models and selector rules under
`crate-optimizations/p1`. P3 checks the public unit metadata fields, scalar framing, fingerprints,
and a closed inference example in `controls/p123`.

The runner records hashes of the model and test sources it compiles. Test cases
include identity permutations, invalid indexes, public first errors, private
export boundaries, and checks that reject redundant jump levels.

## Validation reference

`graph/ConstraintModel.hs` describes the ordered equation and projection stream.
The validation suite compares the public functional compiler and the session
compiler, checks the authored acceptance and demand cases, and compares both
session solve entries with the functional constraint model.
