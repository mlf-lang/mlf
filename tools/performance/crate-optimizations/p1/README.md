# Selector differential controls

`run_selector_differential.py` compiles `P1Controls.hs` against an
existing authenticated GHC producer. It checks 154,072 selector, interface,
identity, error-order and demand cases, plus 6,162 collection cases.

`SelectorModel.hs` implements the reference selection rules. Its Map and Set
models operate on sorted entries. A balanced tree conversion at the interface
boundary lets the same fixtures drive the reference and compiler. The standalone
runner and the integrated Patricia suite use the same Haskell controls.

The runner records the exact files used in each invocation, verifies those files
and the producer after execution, and checks observed result counts and failure
propagation. Current source edits do not need new historical hash allowlists or
inverse source transformations. Old migration manifests and audit prose remain
available in the cited Git commit.

```sh
python3 -B tools/performance/crate-optimizations/p1/run_selector_differential.py \
  --source-root . --build-receipt .mlf-build/shared-ghc/receipt.json \
  --output .mlf-build/selector-differential
```
