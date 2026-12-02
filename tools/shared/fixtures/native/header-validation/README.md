# Header naming reference and controls

These are ordinary, directly compiled Haskell fixtures. The native-library gate
copies them together with `../HeaderNamingOracle.hs`, records their actual input
bytes and verifies the snapshots before and after execution. It does not read
old Git objects, extract function bodies or reverse source transformations.

`HeaderValidationCurrent.hs` is the prepared control source. It retains the
original duplicate error, datatype/constructor table, complete entity identity,
Unicode/NUL naming, encoded-prefix and forged-primitive checks. It invokes
production naming and the independent current oracle.

The materialized modules are verified byte-for-byte against the preparation;
current qualification uses only the checked-in sources and real compiler
execution.
