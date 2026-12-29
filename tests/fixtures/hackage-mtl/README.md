# Unmodified Hackage packages for #584

These are overlays for the 24 public modules in `transformers-0.6.3.0` and
the 24 public modules in `mtl-2.3.2`. The upstream sources stay outside the
repository. The live gate is opt-in. Only the offline driver controls run
in the release suite `python-shared-controls`.

## Running the gate

Run from the repository root on a host with a matching build receipt, the
package toolchain and native support for both backends. Set `RECEIPT` to the
receipt and `ARCHIVES` to the directory containing both named tarballs.

```sh
python3 -B -m unittest tools/shared/test_hackage_mtl_controls.py
python3 -B tools/shared/test_hackage_mtl.py --build-receipt "$RECEIPT" \
  --tarball-dir "$ARCHIVES" --mode probe --report probe.json
```

Replace `--tarball-dir "$ARCHIVES"` with `--fetch` to download the two
archives from Hackage. The compressed size limit is 16 MiB per archive.
Use a separate report per mode outside the build receipt directory,
archive directory, temporary work tree, fixtures, mlf-base and runtime.
An existing output must be a regular, unshared report for these pins.
This also protects a missing or aliased `transfer-receipt.json` that would
change how the next run authenticates the producer. Without `--report`,
the driver prints JSON. Each child has a 2 MiB hard stack and a configurable
timeout, by default 900 seconds per command.

Paths are relative to the invoking directory. Optional `--compiler` and
`--mlfpkg` pins must resolve to the producer's `bin/emlf` and `bin/mlfpkg`.
The driver resolves `CC` (falling back to `MLF_CLANG` and then `clang`),
`pkg-config` and `MLF_BUILD_RUNNER` (default beside `mlfpkg`) before
changing directories. These exact tools appear in the report and run
with `--jobs 1` on the package manager.

| Mode | Selected modules | Required observations |
| --- | ---: | --- |
| `probe` | 48 individual roots | A separate full-syntax plan and an LLVM build of each transitive closure |
| `transformers` | 24 | 19 results covering Identity, the transformer families and the four applicative/functor wrappers |
| `mtl-core22` | 24 + 22 | Both stack orders, CPS logging, continuation escape and re-entry, IO errors and first-class constrained actions |
| `mtl-full24` | 24 + 24 | Two derived ReaderT instances, accumulation and two searches with different optima |

Run all three smoke modes for full acceptance. Each has its own `Main.emlf`
and exact `stdout.txt`. The two-line input in `mtl-core22-smoke/stdin.txt`
makes `label_` jump once and then resume. The two error handlers see state
9 and 4 respectively. The same two constrained actions run in both stacks.
With ReaderT outside and environment 3, the state goes from 1 to 4 to 10
and prints `(410,10)`. With StateT outside and environment 5, the state
goes from 2 to 7 to 17 and prints `(717,17)`. Each RWS fixture formats the
three fields separately because Prelude supplies Show only for pairs among
tuple types. In the search test fixing the second digit at 1 would pick 11,
while scoring possible continuations finds 22 for the first ranking.

* `tools/shared/test_hackage_mtl.py` authenticates the producer, verifies
  both pins, checks the unconditional Cabal lists and extracts only the
  listed regular files under their original paths in a temporary directory.
  Every mode compares all 48 raw SHA-256 digests before and after, including
  unsuccessful builds. The overlays change only package membership. The
  real Guest loader performs CPP. Before a build the driver snapshots each
  manifest, the application entry, all selected Guest sources and the
  checkout's mlf-base version and sources. A passing receipt must match
  these bytes, the authenticated tools, the library and target crates, and
  the multi-crate native build strategy. Each checked library must name
  the exact source modules, paths, raw digests, syntax and producer. Guest
  sources must also match the profile, CPP participation, expected macro
  names, mtl switch and Clang identity. Each direct dependency must match
  the selected library's interface path and the SHA-256 digests of its
  interface and object, in package name order. The target's checked interface and
  object must match the executable artifact. Its cached program and the
  published `bin/probe` must have the same digest. The JSON preserves the
  keys and SHA-256 values by backend or probe root.
* For a single module the probe points a private target at the original
  file. `plan` selects full syntax (`Package/Command.hs:520–525` and
  `Package/Manifest.hs:1063–1097`). A direct dependency deliberately withheld
  from this isolated plan may produce `parsed-isolated` only for that exact
  package, module and import on a single diagnostic line with exit status 1
  (`Manifest.hs:2155–2169`). A successful plan that silently accepts a
  withheld import is a failure. Isolation shows parser progress only.
  A tiny consumer imports the root for instances and builds the complete dependency closure
  separately. A downstream failure can originate in a dependency. Inspect
  the diagnostic, direct edges and closure before attributing it to the
  root. The driver removes the previous binary and build report before each
  build and atomically replaces the JSON report after each pair. Blockers
  make the final exit status nonzero. The module graph check introduced
  by #619 (`Package/Scheduler.hs:235–269`) reports `module_checks` for
  `mlfpkg check`. It cannot attest to native publication or execution.
* Smoke modes use `mlfpkg --offline --locked` with multi-crate native linking.
  Each successful build keeps its exit code. A separate `receipt-<backend>`
  step records validation and reports mismatches under `receipt`.
  `emlf --run-crate` interprets the checked LLVM build input. `--link-crate`
  supplies the term for `--check` (expected `IO ()`) and `--run-xmlf`.
  LLVM and mlf-ncg executables run separately with `MLF_GC_VERIFY=2`.
  Each of the four executions must match the same stdout bytes.

| Archive | SHA-256 |
| --- | --- |
| `transformers-0.6.3.0.tar.gz` | `5168de8f2f07932968eb8349da1093b3c1f1e63fb7a5447b481618ea733ff683` |
| `mtl-2.3.2.tar.gz` | `3f9aa94facd3927a2a0f18968bfc3200b6a48ab5112ed0c7ec34c53785fd64b6` |

## Static review at `1d91c3f8509f`

At `5448f1136`, isolated plans yielded four successes, 36 exact missing
imports and eight syntax failures. Only `Control.Monad.Signatures` built.
Of the other 47 closures, 34 failed at a class method implementation and
13 at a class method context. The seven old failures at `|` now exercise
#617. Collect a fresh probe with the matching frontend and producer.
These historical counts are diagnostic context, never a pass threshold.
#618 removed the redundant syntax line from all 39 base sources without
changing exports. All three smoke entries use the default .emlf syntax.

All upstream line numbers below refer to the original archive files. `T/`
and `M/` are the two unpacked roots in the order above. Base paths are
relative to `libraries/mlf-base/`. Compiler files below come from
`mlf-frontend/Bootstrap` (Lexer, Parser, Module, Prelude), `mlf-language-core/Bootstrap`
(Kinding, Data), `mlf-inference/Bootstrap` (Classes) and
`mlf-package-core/Package` (Manifest, Command), all under `libraries/`.

The review used the unconditional lists at `T/transformers.cabal:69–93`
and `M/mtl.cabal:33–57`. There are 367 active explicit import statements,
including 155 from 20 modules exported by the 39-module base. The other
212 give 192 distinct package-internal and cross-package edges (39 from
T, 153 from M). Repeated imports with different qualifications explain
the difference. The graph is acyclic. All 24/46/48 selections are closed.
The 46-module selection excludes only `Control.Monad.Accum` and
`Control.Monad.Select` from mtl. Their transformers counterparts stay in.

| Dependency of a root, including the root itself | T roots | M roots | Total |
| --- | ---: | ---: | ---: |
| Constrained `MonadTrans.lift` (M1-B) | 19 | 24 | 43 |
| A module defining a missing base class method (B2) | 11 | 23 | 34 |
| Functional dependency syntax (M1-C) | 0 | 20 | 20 |
| Quantified predicate (M3-B) | 0 | 2 | 2 |
| Deriving via (M4-B) | 0 | 2 | 2 |
| `IOException` synonym head | 0 | 2 | 2 |

Counts overlap. Only `Control.Monad.Signatures` is outside the union of
the first two rows. These are static reachability counts. They predict
which fixes unblock further diagnostics, without asserting build outcomes.

### Two additional acceptance blockers

1. `M/Control/Monad/Error/Class.hs:75,127–129` uses `IOException` as the
   first argument of the `MonadError` instance for `IO`. The exported
   `Control/Exception.emlf:34` is a type synonym for `IOError`. Even after
   parsing functional dependencies, `Module.hs:3566–3577,3614–3616` checks
   **each** outer head before synonym expansion. The wired exceptions in
   `Data.hs:140–147,259–260` do not include this name. The expected error
   is `type synonym is not allowed as outermost instance head: IOException`.
   `catch` and `ioError` themselves exist (`Control/Exception.emlf:2–7,28,45–46`).
   This affects the class module and `M/Control/Monad/Except.hs:34–64`.
   A fix needs canonical instance identity after expansion, including
   duplicate detection against an equivalent `IOError` head.
2. `mtl-core22-smoke/Main.emlf:68–93` needs evidence for a polymorphic
   constrained **element** inside a list. `Parser.hs:4687–4694,5006–5018`
   admits the element type. `Classes.hs:511–521` rejects constraints in the
   body after peeling the outer scheme. The kind traversal also descends
   into constructor arguments in `QualDisallowed` mode
   (`Kinding.hs:729,774–783,809`). This is a consumer requirement beyond
   handling the quantified premise of `M/Control/Monad/Cont/Class.hs:216`.
   A green 48-module build alone cannot establish this M4-A requirement.
   Keep the explicit list and both stack instantiations as the acceptance
   test when nested evidence translation is available.

### CPP and frontend boundaries

`Manifest.hs:85–94,200–226,244–266,517–545,596–635` maps Guest
`haskell2010` to `mlf-haskell-v1`, seeds `base` at 4.17.0, derives
`MIN_VERSION_transformers` from 0.6.3.0 using the first three components
for mtl, and preprocesses only CPP sources. The review compared active
lines with `clang -E -P -traditional-cpp -x c -undef -nostdinc` using these
version macros. `__GLASGOW_HASKELL__` is undefined.

* **T** leaves `__MHS__` undefined. Defining it adds only 15 import lines
  in nine files. The B2 table gives their exact locations. There are nine
  extra Traversable imports, three Foldable imports and three Monoid
  imports. The first twelve ask for class members that are currently
  adapters. `Module.hs:1293–1320` checks parent membership. No declaration
  or method body changes. `T/Control/Monad/Trans/Reader.hs:61–63` requires
  base below 4.6 for `Control.Monad.Instances ()`. The Foldable1 import in
  `T/Control/Monad/Trans/Identity.hs:39–41` requires base 4.18. Neither is
  active. The GHC-only Generic and quantified-superclass paths are inactive.
* **M** sets `__MHS__=1`. `M/Control/Monad/Cont/Class.hs:117–123` selects
  the monokinded `ContT` instance. Line 215 simultaneously **enables** the
  quantified premise at 216 even with transformers 0.6.3. Switching the
  macro off would select the kind-variable instance at 121 and lose that
  premise. The T class has no quantified superclass on this profile.

**B4b.** All 86 active LANGUAGE occurrences use names whitelisted by
`Lexer.hs:1135–1164,1244–1253`. Counts are CPP 25, Safe 22, FlexibleInstances
7, FunctionalDependencies 7, UndecidableInstances 7, MultiParamTypeClasses
5, DerivingVia 2, KindSignatures 2, StandaloneDeriving 2, Trustworthy 2,
and one each of PolyKinds, QuantifiedConstraints, RankNTypes,
ScopedTypeVariables and TupleSections. The six OPTIONS_GHC, six MINIMAL,
538 INLINE and three INLINEABLE pragmas fall under the skip rules at
`Lexer.hs:1174–1207`. Examples include `M/Control/Monad/Reader/Class.hs:10,82`
and `T/Control/Monad/Trans/Except.hs:213,225,257`. Skipping MINIMAL does
not supply missing method defaults.

| Active form | Upstream witnesses | Frontend status |
| --- | --- | --- |
| Hiding, aliases, qualified exports, re-exports | `T/Control/Applicative/Backwards.hs:41–43`, `M/Control/Monad/State/Class.hs:46–49`, `M/Control/Monad/Cont.hs:53–86` | `Parser.hs:1038–1141`, `Module.hs:1193–1219,1254–1266,1381–1419`. The two Lazy imports contribute distinct StateT and WriterT names. All 48 have export lists. |
| Records, lazy tuples, local patterns, infix definitions and sections | `T/Control/Monad/Trans/Reader.hs:127,156,179`, `T/Control/Monad/Trans/State/Lazy.hs:181,220–221,256`, `T/Control/Monad/Trans/RWS/CPS.hs:98`, `M/Control/Monad/Error/Class.hs:142–143` | `Parser.hs:1375–1390,1549–1572,1903–1926,3674–3676,5037–5048,5106–5154,6299–6319,6469–6510` covers these shapes. |
| Arrow and pair constructors, concrete multi-argument heads, qualified classes, no where clause | `M/Control/Monad/Reader/Class.hs:108`, `M/Control/Monad/Writer/Class.hs:105`, `M/Control/Monad/RWS/Class.hs:46–68`, `T/Control/Monad/Trans/Cont.hs:196` | `Parser.hs:2159–2182,2224–2248,4969–5004` accepts those parts. The source syntax also admits functional dependencies. |
| Tuple section and stock deriving | `M/Control/Monad/Accum.hs:8,165`, `T/Data/Functor/Constant.hs:62–70` | `Parser.hs:6510–6585,5155–5187` covers the enabled tuple section and active Eq/Ord. |

No additional unsupported pragma spelling or general record/import form
was found in this profile. The following checks distinguish the active frontend requirements.

* **M1-B**. `T/Control/Monad/Trans/Class.hs:8–10,77–87` activates the
  ordinary class with a `Monad m` constraint on `lift`. `Parser.hs:2113–2125`
  takes a type here. `Kinding.hs:369–389` and `Classes.hs:51–69,602–606`
  only admit managed HasCallStack method predicates. Method evidence
  is needed both for this class and for base methods such as `traverse`.
* **M1-C**. All seven class modules enable FunctionalDependencies and
  UndecidableInstances. `Parser.hs:2140–2182` normalizes nine dependencies
  including the three on the empty-body RWS class. `Module.hs:537–554,691–692`
  checks their indices and associates the relaxation with instances from
  the declaring module. `Classes.hs:3005,3321` still checks coverage and
  conflicts. In `MonadRWS r w s (IdentityT m)` the determining argument
  alone does not mention r, w or s. They come from the context. Exercise
  the lifted instances at `M/Control/Monad/Error/Class.hs:156–211` and
  `M/Control/Monad/RWS/Class.hs:59–68` through checked imports. Use
  `tools/shared/test_functional_dependencies.py` with the same O2 build
  for the DC v2 wire, cold and warm consumer regression tests.
* **M3-B**. `M/Control/Monad/Cont/Class.hs:212–220` needs a local quantified
  implication to prove `Monad (t m')`. `Parser.hs:2070–2108` expects a
  class reference and type atoms for each predicate. The support for
  outer `forall` alone cannot parse the predicate at 216.
* **M4-B**. `M/Control/Monad/Accum.hs:187–290` and
  `M/Control/Monad/Select.hs:133–290` each contain fourteen standalone
  via declarations. Both also derive Functor, Applicative and Monad via
  `t m` at 302–312. `Parser.hs:1143–1154,5155–5187` lacks a standalone
  deriving alternative and limits attached deriving to Eq, Ord and Show.
  The active signatures use concrete Type arrows. General PolyKinds is
  relevant to the alternative Cont instance described above.

**Higher kinds.** `Parser.hs:2611–2622` and `Module.hs:2207–2232` wrap
implicit variables with flexible unannotated bounds. `Kinding.hs:730–754,964–969,1533–1553`
and `Classes.hs:521` infer their kinds from uses. Class methods also have
a free-variable pass at `Kinding.hs:1465–1510`. The aliases in
`T/Control/Monad/Signatures.hs:34,44,52,60` constrain `m` by application.
`T/Control/Monad/Trans/State/Lazy.hs:327` and
`T/Control/Monad/Trans/Maybe.hs:122` are useful probes. There is no
blanket default to star at B3 insertion. Explicit Type annotations are
checked against the `Data.Kind` entity at `Module.hs:64–71`.

### B2 method and instance audit

Every number in the next table is an original source line. The last column
shows imports added by the optional T macro. All nine modules already
define the three methods in the middle columns **without** that macro.

| T file | `showsPrec` | `foldMap` | `traverse` | Extra imports with `__MHS__` |
| --- | ---: | ---: | ---: | ---: |
| `Control/Applicative/Backwards.hs` | 76 | 111 | 135 | 45 |
| `Control/Applicative/Lift.hs` | 87 | 95–96 | 100–101 | 43–45 |
| `Control/Monad/Trans/Except.hs` | 171 | 193 | 197–198 | 74–76 |
| `Control/Monad/Trans/Identity.hs` | 92 | 99 | 121 | 58 |
| `Control/Monad/Trans/Maybe.hs` | 112 | 142 | 146 | 65–66 |
| `Control/Monad/Trans/Writer/Lazy.hs` | 165 | 189 | 197 | 74 |
| `Control/Monad/Trans/Writer/Strict.hs` | 168 | 192 | 200 | 77 |
| `Data/Functor/Constant.hs` | 82 | 119 | 127 | 40–41 |
| `Data/Functor/Reverse.hs` | 82 | 131 | 154–155 | 47 |

* **Show.** `Prelude.emlf:105–107,209–236` and
  `MLF/Base/ReadShow.emlf:47–54,76–80` expose a value adapter.
  `Module.hs:1365–1379,3593–3600` hides the primitive method and explicitly
  rejects these implementations. `readsPrec` and `readList` are real
  members at `MLF/Base/ReadShow.emlf:297–299`.
* **Foldable.** `Data/Foldable.emlf:53–86,179–180` requires `foldr` and
  provides `foldMap` as a separate function. Lift, ExceptT, MaybeT,
  both ordinary WriterTs and Constant omit `foldr`. They need a working
  default from `foldMap` as well as the method slot. Backwards, IdentityT
  and Reverse also provide `foldr` at 113, 101 and 133 respectively.
* **Traversable.** `Data/Traversable.emlf:35–48` requires `traverseWith`.
  Neither `traverse` nor `sequenceA` is a class method. Backwards also
  overrides `sequenceA` at line 137. None of the nine supplies `traverseWith`.
* **Bifoldable and Bitraversable.** `T/Data/Functor/Constant.hs:50–51,160–165`
  implements `bifoldMap` and `bitraverse`. The base classes require
  `bifoldr` and `bitraverseWith` and provide the requested spellings as
  helpers (`Data/Bifoldable.emlf:22–31,43–44` and
  `Data/Bitraversable.emlf:23–34`). Its `first` and `second` at 153–155
  do satisfy `Data/Bifunctor.emlf:12–18` through the `bimap` default.
* `Module.hs:3601–3610,3993–3994` checks class membership by owner and
  role. `Classes.hs:2920–2929` also checks the completed method set. Making
  a helper importable alone cannot satisfy either contract.

**Other base surfaces checked.** The nine uses of `Data.Functor.Classes`
match the lifted Eq/Ord/Read/Show signatures and helper argument order at
`Data/Functor/Classes.emlf:60–141`. Check especially
`T/Control/Monad/Trans/Writer/Lazy.hs:137–158` and
`T/Control/Monad/Trans/Writer/Strict.hs:140–161` for paired read/list and
show/list functions. The needed Maybe, Identity, tuple and Either lifting
instances are present at 163–183, 223–232, 247–302 and 304–336.
`T/Control/Applicative/Lift.hs:75–77` can combine readers using the
function and list instances in `Data/Monoid.emlf:45,66` and
`Data/Semigroup.emlf:65,102`. `T/Data/Functor/Reverse.hs:131` uses
`Dual` and `getDual` (`Data/Monoid.emlf:4,22–29` and
`Data/Semigroup.emlf:105–107`).

The arrow, pair, Product, Maybe, Either and Identity Monad instances needed
by the concrete heads are at `Data/Function.emlf:39–47`,
`Data/Monoid.emlf:87–94`, `Data/Functor/Product.emlf:35,77–91`,
`Data/Maybe.emlf:31–53`, `Data/Either.emlf:27–43` and
`Data/Functor/Identity.emlf:29–50`. For `M/Control/Monad/Cont/Class.hs:68–69,188,220`
see `Data/Kind.emlf:8`, `Control/Monad/Fix.emlf:1–8`,
`Data/Function.emlf:33` and `Control/Monad.emlf` (join).
`M/Control/Monad/Error/Class.hs:75–79` can import the Monad operators
through `Control/Monad.emlf:2–4,46` and Pair from `Data/Functor/Product.emlf:35`.
Other checked members include `liftIO` (`Control/Monad/IO/Class.emlf:8–12`),
`mzero` and `mplus` (`Control/Monad.emlf:51–55`), `mfix`
(`Control/Monad/Fix.emlf:15–16`), `mzipWith` (`Control/Monad/Zip.emlf:14–20`),
`contramap` (`Data/Functor/Contravariant.emlf:30–33`), `fromMaybe`
(`Data/Maybe.emlf:80–81`) and `error` (`MLF/Base/Internal.emlf:47–48`).
The qualified Fail imports are visible through `Control/Monad/Fail.emlf`.

**Fixities.** `Parser.hs:83–107` and `Module.hs:603–630` cover primitive
`$` (right 0), `==` (non-associative 4), `<$`, `<*>`, `*>`, `<*`
(left 4), `>>=` and `>>` (left 1). The remaining active value operators
are `.` (right 9, `Data/Function.emlf:15`), `$!` (right 0,
`MLF/Base/Internal.emlf:37`), `<$>` and `$>` (left 4,
`Data/Functor.emlf:13`), `<|>` (left 3), `<**>` (left 4,
`Control/Applicative.emlf:29–30`), `=<<` (right 1, `Control/Monad.emlf:48`)
and `<>` (right 6, `Data/Semigroup.emlf:35`). No separate symbolic fixity
gap was found in the active branches.

### Per-module inspection

Ranges cover the module header through the last active import, or the
export list alone when there are no imports. D/C counts distinct upstream
dependencies and the size of the transitive closure including the root.
I counts explicit instance declarations, excluding derived instances.
The last column gives local witnesses. Inherited failures follow the
closure in the probe report.

| Upstream file and header lines | D/C | I | Direct checks and original line numbers |
| --- | ---: | ---: | --- |
| `T/Control/Applicative/Backwards.hs:26–43` | 0/1 | 14 | B2, hiding 41, reversed application 89–98, sequenceA 137 |
| `T/Control/Applicative/Lift.hs:22–41` | 1/2 | 13 | B2, reader combination 75–77, Errors alias 165 |
| `T/Control/Monad/Signatures.hs:22–24` | 0/1 | 0 | CallCC, Catch, Listen and Pass aliases 34–60 |
| `T/Control/Monad/Trans/Accum.hs:29–71` | 5/9 | 9 | AccumT 150–158, lazy bind 214–217, liftCallCC 266 |
| `T/Control/Monad/Trans/Class.hs:31–50` | 0/1 | 0 | M1-B, active class 84 and constrained method 87 |
| `T/Control/Monad/Trans/Cont.hs:30–60` | 1/2 | 6 | ContT 144, MonadTrans 201, callCC 224–225, liftLocal 246–250 |
| `T/Control/Monad/Trans/Except.hs:31–71` | 2/3 | 21 | B2, INLINEABLE 213/225/257, liftCallCC 342 |
| `T/Control/Monad/Trans/Identity.hs:27–60` | 2/3 | 21 | B2, hiding 60, MonadZip 173, liftCallCC 200 |
| `T/Control/Monad/Trans/Maybe.hs:30–63` | 3/4 | 21 | B2, hoistMaybe 122, MonadZip 221, liftCallCC 233 |
| `T/Control/Monad/Trans/Reader.hs:27–65` | 2/3 | 11 | Inactive legacy import 62, ReaderT 127, liftCallCC 269 |
| `T/Control/Monad/Trans/RWS.hs:23–27` | 1/4 | 0 | Lazy RWS re-export 24/27 |
| `T/Control/Monad/Trans/RWS/CPS.hs:30–84` | 2/3 | 9 | RWST 151, listen/pass/censor 319–359, liftCallCC 399 |
| `T/Control/Monad/Trans/RWS/Lazy.hs:27–79` | 2/3 | 10 | RWST 145, MonadTrans 239, liftCallCC 379 |
| `T/Control/Monad/Trans/RWS/Strict.hs:30–82` | 2/3 | 10 | RWST 148, MonadTrans 243, liftCallCC 383 |
| `T/Control/Monad/Trans/Select.hs:33–55` | 2/3 | 8 | select/runSelect 64–71, scoring a continuation 131–134 |
| `T/Control/Monad/Trans/State.hs:29–33` | 1/5 | 0 | Lazy State re-export 30/33 |
| `T/Control/Monad/Trans/State/Lazy.hs:39–95` | 3/4 | 10 | Strict import 84, irrefutable binds 220–221, liftCallCC 327 |
| `T/Control/Monad/Trans/State/Strict.hs:36–88` | 2/3 | 10 | StateT 163, lazy mfix 253, strict update 302, liftCallCC 324 |
| `T/Control/Monad/Trans/Writer.hs:21–25` | 1/4 | 0 | Lazy Writer re-export 22/25 |
| `T/Control/Monad/Trans/Writer/CPS.hs:33–70` | 2/3 | 9 | WriterT 129, listen/pass/censor 240–282, liftCallCC 289 |
| `T/Control/Monad/Trans/Writer/Lazy.hs:31–76` | 2/3 | 21 | B2, lifted pair methods 137–158, liftCallCC 323 |
| `T/Control/Monad/Trans/Writer/Strict.hs:34–79` | 2/3 | 21 | B2, lifted pair methods 140–161, liftCallCC 326 |
| `T/Data/Functor/Constant.hs:28–53` | 0/1 | 20 | B2, Eq/Ord deriving 62–70, bi-methods 152–165 |
| `T/Data/Functor/Reverse.hs:26–49` | 1/2 | 17 | B2, Dual fold 131, Backwards traversal 154–155 |
| `M/Control/Monad/Cont.hs:53–86` | 2/20 | 0 | Qualified class and constructor exports from Cont.Class and Trans.Cont |
| `M/Control/Monad/Cont/Class.hs:61–92` | 16/19 | 14 | M3-B, class 94, instance 119, label/label_ 180–188, premise 216 |
| `M/Control/Monad/Error/Class.hs:45–79` | 14/18 | 17 | M1-C 99, B7+ synonym 127, Product 211, modifyError 294 |
| `M/Control/Monad/Except.hs:34–64` | 2/19 | 0 | Qualified Error.Class and Trans.Except exports, inherits synonym issue |
| `M/Control/Monad/Identity.hs:36–42` | 1/4 | 0 | Identity and IdentityT module re-exports |
| `M/Control/Monad/RWS.hs:22–26` | 1/26 | 0 | Lazy RWS re-export |
| `M/Control/Monad/RWS/Class.hs:27–44` | 9/23 | 7 | M1-C 46–47, no methods, lifted instances 63–68 |
| `M/Control/Monad/RWS/CPS.hs:24–48` | 3/25 | 0 | Abstract RWST and RWS.Class re-export |
| `M/Control/Monad/RWS/Lazy.hs:21–45` | 3/25 | 0 | RWST constructor, runRWST and RWS.Class re-export |
| `M/Control/Monad/RWS/Strict.hs:21–45` | 3/25 | 0 | RWST constructor, runRWST and RWS.Class re-export |
| `M/Control/Monad/Reader.hs:39–67` | 3/22 | 0 | Qualified class export, ReaderT constructor and Trans re-export |
| `M/Control/Monad/Reader/Class.hs:48–72` | 16/20 | 17 | M1-C 81, defaults 82–100, arrow head 108, Product 208 |
| `M/Control/Monad/State.hs:22–26` | 1/23 | 0 | Lazy State re-export |
| `M/Control/Monad/State/Class.hs:32–55` | 16/20 | 16 | M1-C 60, defaults 62–76, shared aliases 46–49, Product 198 |
| `M/Control/Monad/State/Lazy.hs:22–50` | 3/22 | 0 | Qualified class export, StateT constructor and runStateT |
| `M/Control/Monad/State/Strict.hs:22–50` | 3/22 | 0 | Qualified class export, StateT constructor and runStateT |
| `M/Control/Monad/Trans.hs:29–35` | 1/2 | 0 | Trans.Class and base IO.Class re-exports |
| `M/Control/Monad/Writer.hs:22–26` | 1/21 | 0 | Lazy Writer re-export |
| `M/Control/Monad/Writer/Class.hs:27–51` | 14/18 | 15 | M1-C 65, lazy writer default 69–75, pair head 105, Product 211 |
| `M/Control/Monad/Writer/CPS.hs:24–45` | 3/20 | 0 | Abstract WriterT, writerT and runWriterT |
| `M/Control/Monad/Writer/Lazy.hs:21–41` | 3/20 | 0 | WriterT constructor and runWriterT |
| `M/Control/Monad/Writer/Strict.hs:21–40` | 3/20 | 0 | WriterT with all visible children, including runWriterT |
| `M/Control/Monad/Accum.hs:82–128` | 16/20 | 2 | M1-C 162, tuple section 165, M4-B 187–312, lifting 315–318 |
| `M/Control/Monad/Select.hs:79–106` | 16/20 | 2 | M1-C 121, Identity head 125, M4-B 133–312, lifting 315–316 |
