#!/usr/bin/env python3
"""Issue #114 §2 12-family generated-code runtime-quality probes and matched cross-crate matrix.

All 12 families from mlf-lang/mlf#114 §2:
  1. scalar_loop         : strict 63-bit immediate vs full-64-bit wrapping + lazy-unused negative control
  2. local_pair          : direct 2-accumulator loop vs local Pair constructor return & destructure
  3. known_callback      : direct call `mix63` vs HOF `loopWith mix63`
  4. selected_callback   : runtime-selected direct branch vs runtime-selected unknown callback (with capture)
  5. curried_callback    : saturated 4-arg call vs hoisted PAP vs per-iter PAP chain vs reused PAP
  6. either_bind         : concrete Either-like `case` vs concrete `bindRes` vs polymorphic `Monad` `foldCountM`
  7. st_cell             : ST mutable array read/write loop vs IO array loop vs combined ST+Either loop
  8. list_fold           : strict list build+fold vs map/filter/fold pipeline vs lazy poisoned-tail control
  9. dictionary_loop     : concrete class dictionary loop vs runtime-selected two-instance dispatch
 10. retained_callbacks  : retained boxed Pair records vs truly escaping retained closures
                           (Auditor-verified default k=2049, 5 pairwise-distinct rounds 0/1/1001/4001/20003)
 11. cross_crate         : strictly matched 3-layer single-crate vs multi-crate workloads:
                             L1: closed small helper (`mix63`)
                             L2: Monad/Either dictionary (`Res`, `Monad Res`, `foldCountM`)
                             L3a: polymorphic HOF (`loopPoly :: forall a. (a -> Int -> a) -> Int -> a -> a`)
                             L3b: polymorphic class dictionary (`Stepper`, `runStepper`)
 12. compiler_workers    : real compiler kernel shapes (`graph_dense` STArray+Either, `bitstream_decode`)
"""

from functools import lru_cache
from pathlib import Path

from runner import s64

HEADER = """-- mlf:syntax shared-haskell-v1
{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes,
             KindSignatures, FlexibleContexts, FlexibleInstances,
             MultiParamTypeClasses, OverloadedStrings #-}
module Main (main) where {
import MLF.Primitive;
"""

MOD_HEADER = """-- mlf:syntax shared-haskell-v1
{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes,
             KindSignatures, FlexibleContexts, FlexibleInstances,
             MultiParamTypeClasses, OverloadedStrings #-}
module __NAME__ where {
import MLF.Primitive;
"""

MIX63_HS = """
mix63 :: Int -> Int -> Int;
mix63 a k = andInt (xorInt (addInt (mulInt a 1103515245) (addInt k 12345)) (unsignedShiftRInt a 11)) 1073741823;
"""

MIX64_HS = """
mix64 :: Int -> Int -> Int;
mix64 a k = xorInt (addInt (mulInt a 6364136223846793005) (addInt k 1442695040888963407)) (unsignedShiftRInt a 17);
"""

RES_DEF = MIX63_HS + """
data Res a = Fail Int | Ok a;
stepRes :: Int -> Int -> Int -> Res Int;
stepRes fault a k = if eqInt k fault then Fail (subInt 0 k) else let { next = mix63 a k } in seq next (Ok next);
unwrapRes :: Res Int -> Int;
unwrapRes r = case r of { Fail e -> e; Ok v -> v };
"""

DICT_BASE = MIX63_HS + """
class Stepper t where {
  stepVal :: t -> Int -> Int -> Int
};
data StepA = StepA;
data StepB = StepB Int;
instance Stepper StepA where {
  stepVal _ a k = mix63 a k
};
instance Stepper StepB where {
  stepVal (StepB salt) a k = mix63 (addInt a 1) (addInt k salt)
};
runStepper :: forall t. Stepper t => t -> Int -> Int -> Int;
runStepper tag n acc = if eqInt n 0 then acc else let {
  next = stepVal tag acc n
} in seq next (runStepper tag (subInt n 1) next);
"""

CURRY_COMMON = MIX63_HS + """
comb4 :: Int -> Int -> Int -> Int -> Int;
comb4 p1 p2 a k = mix63 (addInt a p1) (addInt k p2);
apply2 :: (Int -> Int -> Int) -> Int -> Int -> Int;
apply2 f x y = f x y;
"""

# Auditor-verified default parameters for Family 10 (k=2049, odd/distinct rounds):
# All 5 round counts yield pairwise-distinct outputs, and every positive round != seed (17),
# preventing even-round XOR self-cancellation while testing GC survival across rounds.
RETAINED_DEFAULT_K = 2049
RETAINED_DEFAULT_SEED = 17
RETAINED_DEFAULT_ROUNDS = (0, 1, 1001, 4001, 20003)


# =============================================================================
# Independent Python Numerical Oracles
# =============================================================================

def mix63_py(a: int, k: int) -> int:
    u_a = a & ((1 << 64) - 1)
    t = s64(s64(a * 1103515245) + s64(k + 12345))
    return s64((t ^ (u_a >> 11)) & 1073741823)


def mix64_py(a: int, k: int) -> int:
    u_a = a & ((1 << 64) - 1)
    t = s64(s64(a * 6364136223846793005) + s64(k + 1442695040888963407))
    return s64(t ^ (u_a >> 17))


@lru_cache(maxsize=None)
def oracle_scalar_63(n: int, seed: int) -> int:
    acc = seed
    mask = 1073741823
    m64 = (1 << 64) - 1
    for k in range(n, 0, -1):
        t = ((acc * 1103515245) + (k + 12345)) & m64
        acc = (t ^ (acc >> 11)) & mask
    return acc


@lru_cache(maxsize=None)
def oracle_scalar_64(n: int, seed: int) -> int:
    acc = seed
    m64 = (1 << 64) - 1
    s63 = 1 << 63
    for k in range(n, 0, -1):
        u_a = acc & m64
        t = (acc * 6364136223846793005 + k + 1442695040888963407) & m64
        u = t ^ (u_a >> 17)
        acc = u - (1 << 64) if u >= s63 else u
    return acc


@lru_cache(maxsize=None)
def oracle_local_pair(n: int, seed: int) -> int:
    a = seed
    b = seed + 7
    mask = 1073741823
    m64 = (1 << 64) - 1
    for k in range(n, 0, -1):
        t1 = ((a * 1103515245) + (b + k + 12345)) & m64
        a2 = (t1 ^ (a >> 11)) & mask
        t2 = ((b * 1103515245) + (a2 + k + 12345)) & m64
        b2 = (t2 ^ (b >> 11)) & mask
        a, b = a2, b2
    return s64(a + b)


@lru_cache(maxsize=None)
def oracle_selected(n: int, sel: int, salt: int) -> int:
    acc = salt
    mask = 1073741823
    m64 = (1 << 64) - 1
    if sel == 0:
        return oracle_scalar_63(n, salt)
    if sel == 1:
        for k in range(n, 0, -1):
            t = ((acc * 1103515245) + (k + 12348)) & m64
            acc = (t ^ (acc >> 11)) & mask
        return acc
    for k in range(n, 0, -1):
        a1 = acc + 1
        t = ((a1 * 1103515245) + (k + salt + 12345)) & m64
        acc = (t ^ (a1 >> 11)) & mask
    return acc


@lru_cache(maxsize=None)
def oracle_curried(mode: str, n: int, s1: int, s2: int) -> int:
    mask = 1073741823
    m64 = (1 << 64) - 1
    acc = s1
    if mode in ("saturated", "pap_hoisted"):
        for k in range(n, 0, -1):
            a1 = acc + s1
            t = ((a1 * 1103515245) + (k + s2 + 12345)) & m64
            acc = (t ^ (a1 >> 11)) & mask
        return acc
    if mode == "pap_per_iter":
        for k in range(n, 0, -1):
            a1 = acc + s1
            t = ((a1 * 1103515245) + ((acc ^ k) + k + 12345)) & m64
            acc = (t ^ (a1 >> 11)) & mask
        return acc
    if mode == "pap_reused":
        for k in range(n, 0, -1):
            a1 = acc + s1
            t1 = ((a1 * 1103515245) + (k + s2 + 12345)) & m64
            r1 = (t1 ^ (a1 >> 11)) & mask
            a2 = r1 + s1
            t2 = ((a2 * 1103515245) + (k + 1 + s2 + 12345)) & m64
            r2 = (t2 ^ (a2 >> 11)) & mask
            acc = r1 ^ r2
        return acc
    raise ValueError(mode)


@lru_cache(maxsize=None)
def oracle_either(n: int, seed: int, fault: int) -> int:
    if fault <= 0 or fault > n:
        return oracle_scalar_63(n, seed)
    return s64(-fault)


@lru_cache(maxsize=None)
def oracle_st_cell(mode: str, n: int, seed: int, fault: int) -> int:
    arr = [s64(seed + i) for i in range(64)]
    acc = seed
    for k in range(n, 0, -1):
        if mode == "st_either" and k == fault:
            return s64(-k)
        idx = k & 63
        prev = arr[idx]
        nxt = mix63_py(s64(acc ^ prev), k)
        arr[idx] = nxt
        acc = nxt
    total = acc
    for v in arr:
        total = s64(total + v)
    return total


@lru_cache(maxsize=None)
def oracle_list_fold(mode: str, n: int, seed: int) -> int:
    if mode in ("direct", "strict"):
        return oracle_scalar_63(n, seed)
    if mode == "map_filter":
        acc = seed
        for k in range(n, 0, -1):
            if (k & 1) == 0:
                acc = mix63_py(acc, s64(k + 3))
        return acc
    if mode == "lazy_short":
        stop = n // 2
        acc = seed
        for i in range(1, stop + 1):
            acc = mix63_py(acc, i)
        return acc
    raise ValueError(mode)


def oracle_retained_bruteforce(k_live: int, rounds: int, seed: int) -> int:
    """Reference O(k_live * rounds) implementation directly mirroring the Haskell traversal."""
    c1s = [s64(seed + j * 13) for j in range(k_live, 0, -1)]
    c2s = [s64(j + 7) for j in range(k_live, 0, -1)]
    acc = seed
    mask = 1073741823
    for _ in range(rounds):
        s = 0
        for c1, c2 in zip(c1s, c2s):
            v = (s64(c1 * acc) + c2) & mask
            s = s64(s + v)
        acc = (acc ^ s) & mask
    return acc


@lru_cache(maxsize=None)
def oracle_retained(k_live: int, rounds: int, seed: int) -> int:
    """Exact O(rounds) closed-form oracle for `10_retained_values` & `10_retained_callbacks`.

    Since every element `v_j = (c1_j * acc + c2_j) mod 2^30` and the round update
    `(acc ^ sum(v_j)) mod 2^30` depends only on `sum(v_j) mod 2^30`, summing mod 2^30
    commutes identically with summing the masked terms:
      A = sum_{j=1..k} (seed + 13*j) = seed*k + 13*k*(k+1)//2
      B = sum_{j=1..k} (j + 7)       = k*(k+1)//2 + 7*k
    Verified against `oracle_retained_bruteforce` in `test_runtime_quality.py`.
    """
    mask = 1073741823
    tri = k_live * (k_live + 1) // 2
    coef_a = (seed * k_live + 13 * tri) & mask
    coef_b = (tri + 7 * k_live) & mask
    acc = seed
    for _ in range(rounds):
        s = (coef_a * acc + coef_b) & mask
        acc = (acc ^ s) & mask
    return acc


@lru_cache(maxsize=None)
def oracle_graph_dense(n_nodes: int, iters: int, seed: int) -> int:
    acc = seed
    for r in range(iters, 0, -1):
        chk = r
        for i in range(n_nodes):
            v = mix63_py(s64(i + r), seed)
            b = i - 1 if i > 0 else -1
            if b >= 0:
                chk = mix63_py(chk, s64(v + b))
            else:
                chk = mix63_py(chk, v)
        acc = s64((acc + chk) & 1073741823)
    return acc


@lru_cache(maxsize=None)
def oracle_bitstream_decode(n_records: int, iters: int, seed: int) -> int:
    acc = seed
    for r in range(iters, 0, -1):
        s = r
        for i in range(n_records):
            tag = (i + r) & 3
            val = mix63_py(s64(i + seed), r)
            if tag == 0:
                s = mix63_py(s, val)
            elif tag == 1:
                s = mix63_py(s, s64(val + 17))
            elif tag == 2:
                s = mix63_py(s, s64(val ^ 255))
            else:
                s = mix63_py(s, s64(val + i))
        acc = s64((acc + s) & 1073741823)
    return acc


# =============================================================================
# Probe Definitions (lazy scale evaluation so listing/filtering is instantaneous)
# =============================================================================

def _scalar63_runs(ns, seed=17):
    return [{"scale": f"n{n}", "n": n, "args": [str(n), str(seed)], "expected": f"{oracle_scalar_63(n, seed)}\n"} for n in ns]


def _scalar63_slope_runs(ghc_ns, mlf_ns, seed=17):
    out = []
    for idx, (gn, mn) in enumerate(zip(ghc_ns, mlf_ns)):
        lbl = f"pt{idx}"
        out.append({
            "scale": lbl,
            "ghc_n": gn,
            "mlf_n": mn,
            "ghc_args": [str(gn), str(seed)],
            "mlf_args": [str(mn), str(seed)],
            "ghc_expected": f"{oracle_scalar_63(gn, seed)}\n",
            "mlf_expected": f"{oracle_scalar_63(mn, seed)}\n",
            "args": [str(mn), str(seed)],
            "expected": f"{oracle_scalar_63(mn, seed)}\n",
        })
    return out


def _scalar64_slope_runs(ghc_ns, mlf_ns, seed=17):
    out = []
    for idx, (gn, mn) in enumerate(zip(ghc_ns, mlf_ns)):
        out.append({
            "scale": f"pt{idx}",
            "ghc_n": gn,
            "mlf_n": mn,
            "ghc_args": [str(gn), str(seed)],
            "mlf_args": [str(mn), str(seed)],
            "ghc_expected": f"{oracle_scalar_64(gn, seed)}\n",
            "mlf_expected": f"{oracle_scalar_64(mn, seed)}\n",
            "args": [str(mn), str(seed)],
            "expected": f"{oracle_scalar_64(mn, seed)}\n",
        })
    return out


def _local_pair_slope_runs(ghc_ns, mlf_ns, seed=17):
    out = []
    for idx, (gn, mn) in enumerate(zip(ghc_ns, mlf_ns)):
        out.append({
            "scale": f"pt{idx}",
            "ghc_n": gn,
            "mlf_n": mn,
            "ghc_args": [str(gn), str(seed)],
            "mlf_args": [str(mn), str(seed)],
            "ghc_expected": f"{oracle_local_pair(gn, seed)}\n",
            "mlf_expected": f"{oracle_local_pair(mn, seed)}\n",
            "args": [str(mn), str(seed)],
            "expected": f"{oracle_local_pair(mn, seed)}\n",
        })
    return out


def _either_slope_runs(ghc_ns, mlf_ns, seed=17):
    out = []
    for idx, (gn, mn) in enumerate(zip(ghc_ns, mlf_ns)):
        out.append({
            "scale": f"pt{idx}",
            "ghc_n": gn,
            "mlf_n": mn,
            "ghc_args": [str(gn), str(seed), "0"],
            "mlf_args": [str(mn), str(seed), "0"],
            "ghc_expected": f"{oracle_either(gn, seed, 0)}\n",
            "mlf_expected": f"{oracle_either(mn, seed, 0)}\n",
            "args": [str(mn), str(seed), "0"],
            "expected": f"{oracle_either(mn, seed, 0)}\n",
        })
    return out


def _retained_runs(k=RETAINED_DEFAULT_K, rounds=RETAINED_DEFAULT_ROUNDS, seed=RETAINED_DEFAULT_SEED):
    return [
        {
            "scale": f"k{k}_r{r}",
            "n": r,
            "args": [str(k), str(r), str(seed)],
            "expected": f"{oracle_retained(k, r, seed)}\n",
            "slope_fixed_params": {"k_live": k, "seed": seed},
        }
        for r in rounds
    ]


def _probe_catalog() -> list:
    """Return full catalog of Issue #114 §2 probes (metadata + Haskell source + lazy run factories)."""
    return [
        # 1. scalar_loop
        {
            "id": "01_scalar_loop_small63",
            "family": "scalar_loop",
            "variant": "small63_direct",
            "multi_crate": False,
            "body": MIX63_HS + """
go :: Int -> Int -> Int;
go n acc = if eqInt n 0 then acc else let { next = mix63 acc n } in seq next (go (subInt n 1) next);
main :: IO ();
main = ioBind (getArg 0) (\\t0 -> ioBind (getArg 1) (\\t1 -> printInt (go (readInt t0) (readInt t1))));
""",
            "paired_fn": lambda: _scalar63_runs([0, 5_000_000, 20_000_000]),
            "slope_fn": lambda: _scalar63_slope_runs([0, 10_000_000, 40_000_000], [0, 5_000_000, 20_000_000]),
            "note": "Strict 63-bit immediate accumulator loop",
        },
        {
            "id": "01_scalar_loop_int64",
            "family": "scalar_loop",
            "variant": "full64_wrapping",
            "multi_crate": False,
            "body": MIX64_HS + """
go :: Int -> Int -> Int;
go n acc = if eqInt n 0 then acc else let { next = mix64 acc n } in seq next (go (subInt n 1) next);
main :: IO ();
main = ioBind (getArg 0) (\\t0 -> ioBind (getArg 1) (\\t1 -> printInt (go (readInt t0) (readInt t1))));
""",
            "paired_fn": lambda: [
                {"scale": "n0", "n": 0, "args": ["0", "17"], "expected": f"{oracle_scalar_64(0, 17)}\n"},
                {"scale": "small", "n": 2_000_000, "args": ["2000000", "17"], "expected": f"{oracle_scalar_64(2_000_000, 17)}\n"},
                {"scale": "large", "n": 10_000_000, "args": ["10000000", "17"], "expected": f"{oracle_scalar_64(10_000_000, 17)}\n"},
            ],
            "slope_fn": lambda: _scalar64_slope_runs([0, 10_000_000, 40_000_000], [0, 2_000_000, 10_000_000]),
            "note": "Strict full-64-bit wrapping Int accumulator (tests Int64 boxing beyond 63-bit immediate)",
        },
        {
            "id": "01_scalar_loop_lazy_unused",
            "family": "scalar_loop",
            "variant": "lazy_unused_control",
            "multi_crate": False,
            "body": MIX63_HS + """
goLazy :: Int -> Int -> Int -> Int;
goLazy unused n acc = if eqInt n 0 then acc else let { next = mix63 acc n } in seq next (goLazy unused (subInt n 1) next);
main :: IO ();
main = ioBind (getArg 0) (\\t0 -> ioBind (getArg 1) (\\t1 -> printInt (goLazy (panic "forced unused") (readInt t0) (readInt t1))));
""",
            "paired_fn": lambda: _scalar63_runs([0, 5_000_000]),
            "slope_fn": lambda: _scalar63_slope_runs([0, 5_000_000, 20_000_000], [0, 2_000_000, 10_000_000]),
            "note": "Negative anti-cheat control: passes failing lazy argument through strict loop",
        },
        # 2. local_pair
        {
            "id": "02_local_pair_direct",
            "family": "local_pair",
            "variant": "direct_2arg",
            "multi_crate": False,
            "body": MIX63_HS + """
go :: Int -> Int -> Int -> Int;
go n a b = if eqInt n 0 then addInt a b else let {
  a2 = mix63 a (addInt b n);
  b2 = mix63 b (addInt a2 n)
} in seq a2 (seq b2 (go (subInt n 1) a2 b2));
main :: IO ();
main = ioBind (getArg 0) (\\t0 -> ioBind (getArg 1) (\\t1 -> let { s = readInt t1 } in printInt (go (readInt t0) s (addInt s 7))));
""",
            "paired_fn": lambda: [
                {"scale": "n0", "n": 0, "args": ["0", "17"], "expected": f"{oracle_local_pair(0, 17)}\n"},
                {"scale": "small", "n": 2_000_000, "args": ["2000000", "17"], "expected": f"{oracle_local_pair(2_000_000, 17)}\n"},
                {"scale": "large", "n": 10_000_000, "args": ["10000000", "17"], "expected": f"{oracle_local_pair(10_000_000, 17)}\n"},
            ],
            "slope_fn": lambda: _local_pair_slope_runs([0, 5_000_000, 25_000_000], [0, 2_000_000, 10_000_000]),
            "note": "Direct 2-accumulator strict loop",
        },
        {
            "id": "02_local_pair_ctor",
            "family": "local_pair",
            "variant": "local_pair_return",
            "multi_crate": False,
            "body": MIX63_HS + """
data Pair = Pair Int Int;
step :: Int -> Int -> Int -> Pair;
step a b k = let {
  a2 = mix63 a (addInt b k);
  b2 = mix63 b (addInt a2 k)
} in seq a2 (seq b2 (Pair a2 b2));
go :: Int -> Int -> Int -> Int;
go n a b = if eqInt n 0 then addInt a b else case step a b n of {
  Pair a2 b2 -> go (subInt n 1) a2 b2
};
main :: IO ();
main = ioBind (getArg 0) (\\t0 -> ioBind (getArg 1) (\\t1 -> let { s = readInt t1 } in printInt (go (readInt t0) s (addInt s 7))));
""",
            "paired_fn": lambda: [
                {"scale": "n0", "n": 0, "args": ["0", "17"], "expected": f"{oracle_local_pair(0, 17)}\n"},
                {"scale": "small", "n": 2_000_000, "args": ["2000000", "17"], "expected": f"{oracle_local_pair(2_000_000, 17)}\n"},
                {"scale": "large", "n": 10_000_000, "args": ["10000000", "17"], "expected": f"{oracle_local_pair(10_000_000, 17)}\n"},
            ],
            "slope_fn": lambda: _local_pair_slope_runs([0, 5_000_000, 25_000_000], [0, 2_000_000, 10_000_000]),
            "note": "Returns local Pair constructor every iteration and immediately destructures it (CPR / unboxing test)",
        },
        # 3. known_callback
        {
            "id": "03_known_callback_direct",
            "family": "known_callback",
            "variant": "direct",
            "multi_crate": False,
            "body": MIX63_HS + """
go :: Int -> Int -> Int;
go n acc = if eqInt n 0 then acc else let { next = mix63 acc n } in seq next (go (subInt n 1) next);
main :: IO ();
main = ioBind (getArg 0) (\\t0 -> ioBind (getArg 1) (\\t1 -> printInt (go (readInt t0) (readInt t1))));
""",
            "paired_fn": lambda: _scalar63_runs([0, 2_000_000, 10_000_000]),
            "slope_fn": lambda: _scalar63_slope_runs([0, 10_000_000, 40_000_000], [0, 5_000_000, 20_000_000]),
            "note": "Direct loop calling mix63",
        },
        {
            "id": "03_known_callback_hof",
            "family": "known_callback",
            "variant": "hof_known_mix",
            "multi_crate": False,
            "body": MIX63_HS + """
loopWith :: (Int -> Int -> Int) -> Int -> Int -> Int;
loopWith f n acc = if eqInt n 0 then acc else let { next = f acc n } in seq next (loopWith f (subInt n 1) next);
main :: IO ();
main = ioBind (getArg 0) (\\t0 -> ioBind (getArg 1) (\\t1 -> printInt (loopWith mix63 (readInt t0) (readInt t1))));
""",
            "paired_fn": lambda: _scalar63_runs([0, 2_000_000, 10_000_000]),
            "slope_fn": lambda: _scalar63_slope_runs([0, 10_000_000, 40_000_000], [0, 5_000_000, 20_000_000]),
            "note": "HOF loopWith called with statically known mix63",
        },
        # 4. selected_callback
        {
            "id": "04_selected_direct",
            "family": "selected_callback",
            "variant": "selected_direct",
            "multi_crate": False,
            "body": MIX63_HS + """
go :: Int -> Int -> Int -> Int -> Int;
go sel salt n acc = if eqInt n 0 then acc else let {
  next = if eqInt sel 0 then mix63 acc n
         else if eqInt sel 1 then mix63 acc (addInt n 3)
         else mix63 (addInt acc 1) (addInt n salt)
} in seq next (go sel salt (subInt n 1) next);
main :: IO ();
main = ioBind (getArg 0) (\\t0 -> ioBind (getArg 1) (\\t1 -> ioBind (getArg 2) (\\t2 ->
  let { n = readInt t0; sel = readInt t1; salt = readInt t2 } in printInt (go sel salt n salt))));
""",
            "paired_fn": lambda: [
                {"scale": "sel0_2M", "n": 2_000_000, "args": ["2000000", "0", "17"], "expected": f"{oracle_selected(2_000_000, 0, 17)}\n", "slope_eligible": False, "slope_fixed_params": {"sel": 0, "salt": 17}},
                {"scale": "sel2_2M", "n": 2_000_000, "args": ["2000000", "2", "17"], "expected": f"{oracle_selected(2_000_000, 2, 17)}\n", "slope_eligible": False, "slope_fixed_params": {"sel": 2, "salt": 17}},
            ],
            "slope_fn": lambda: [
                {"scale": f"sel2_n{n}", "n": n, "args": [str(n), "2", "17"], "expected": f"{oracle_selected(n, 2, 17)}\n"}
                for n in (0, 2_000_000, 8_000_000)
            ],
            "note": "Runtime-selected direct branch inside loop",
        },
        {
            "id": "04_selected_callback",
            "family": "selected_callback",
            "variant": "selected_unknown_callee",
            "multi_crate": False,
            "body": MIX63_HS + """
op0 :: Int -> Int -> Int;
op0 a k = mix63 a k;
op1 :: Int -> Int -> Int;
op1 a k = mix63 a (addInt k 3);
loopWith :: (Int -> Int -> Int) -> Int -> Int -> Int;
loopWith f n acc = if eqInt n 0 then acc else let { next = f acc n } in seq next (loopWith f (subInt n 1) next);
main :: IO ();
main = ioBind (getArg 0) (\\t0 -> ioBind (getArg 1) (\\t1 -> ioBind (getArg 2) (\\t2 ->
  let {
    n = readInt t0; sel = readInt t1; salt = readInt t2;
    f = if eqInt sel 0 then op0
        else if eqInt sel 1 then op1
        else (\\a k -> mix63 (addInt a 1) (addInt k salt))
  } in printInt (loopWith f n salt))));
""",
            "paired_fn": lambda: [
                {"scale": "sel0_2M", "n": 2_000_000, "args": ["2000000", "0", "17"], "expected": f"{oracle_selected(2_000_000, 0, 17)}\n", "slope_eligible": False, "slope_fixed_params": {"sel": 0, "salt": 17}},
                {"scale": "sel2_cap_2M", "n": 2_000_000, "args": ["2000000", "2", "17"], "expected": f"{oracle_selected(2_000_000, 2, 17)}\n", "slope_eligible": False, "slope_fixed_params": {"sel": 2, "salt": 17}},
            ],
            "slope_fn": lambda: [
                {"scale": f"sel2_n{n}", "n": n, "args": [str(n), "2", "17"], "expected": f"{oracle_selected(n, 2, 17)}\n"}
                for n in (0, 2_000_000, 8_000_000)
            ],
            "note": "Negative/dynamic control: runtime-selected unknown callee (sel=2 captures runtime salt)",
        },
        # 5. curried_callback
        {
            "id": "05_curried_saturated",
            "family": "curried_callback",
            "variant": "saturated",
            "multi_crate": False,
            "body": CURRY_COMMON + """
go :: Int -> Int -> Int -> Int -> Int;
go s1 s2 n acc = if eqInt n 0 then acc else let { next = comb4 s1 s2 acc n } in seq next (go s1 s2 (subInt n 1) next);
main :: IO ();
main = ioBind (getArg 0) (\\t0 -> ioBind (getArg 1) (\\t1 -> ioBind (getArg 2) (\\t2 ->
  let { n = readInt t0; s1 = readInt t1; s2 = readInt t2 } in printInt (go s1 s2 n s1))));
""",
            "paired_fn": lambda: [
                {"scale": "n0", "n": 0, "args": ["0", "17", "29"], "expected": f"{oracle_curried('saturated', 0, 17, 29)}\n"},
                {"scale": "small", "n": 2_000_000, "args": ["2000000", "17", "29"], "expected": f"{oracle_curried('saturated', 2_000_000, 17, 29)}\n"},
                {"scale": "large", "n": 8_000_000, "args": ["8000000", "17", "29"], "expected": f"{oracle_curried('saturated', 8_000_000, 17, 29)}\n"},
            ],
            "slope_fn": lambda: [
                {"scale": f"n{n}", "n": n, "args": [str(n), "17", "29"], "expected": f"{oracle_curried('saturated', n, 17, 29)}\n"}
                for n in (0, 2_000_000, 8_000_000)
            ],
            "note": "Saturated 4-arg direct call",
        },
        {
            "id": "05_curried_pap_hoisted",
            "family": "curried_callback",
            "variant": "pap_hoisted",
            "multi_crate": False,
            "body": CURRY_COMMON + """
go :: (Int -> Int -> Int) -> Int -> Int -> Int;
go f n acc = if eqInt n 0 then acc else let { next = f acc n } in seq next (go f (subInt n 1) next);
main :: IO ();
main = ioBind (getArg 0) (\\t0 -> ioBind (getArg 1) (\\t1 -> ioBind (getArg 2) (\\t2 ->
  let { n = readInt t0; s1 = readInt t1; s2 = readInt t2; f = comb4 s1 s2 } in printInt (go f n s1))));
""",
            "paired_fn": lambda: [
                {"scale": "n0", "n": 0, "args": ["0", "17", "29"], "expected": f"{oracle_curried('pap_hoisted', 0, 17, 29)}\n"},
                {"scale": "small", "n": 2_000_000, "args": ["2000000", "17", "29"], "expected": f"{oracle_curried('pap_hoisted', 2_000_000, 17, 29)}\n"},
                {"scale": "large", "n": 8_000_000, "args": ["8000000", "17", "29"], "expected": f"{oracle_curried('pap_hoisted', 8_000_000, 17, 29)}\n"},
            ],
            "slope_fn": lambda: [
                {"scale": f"n{n}", "n": n, "args": [str(n), "17", "29"], "expected": f"{oracle_curried('pap_hoisted', n, 17, 29)}\n"}
                for n in (0, 2_000_000, 8_000_000)
            ],
            "note": "Partial application built once outside loop, called inside loop",
        },
        {
            "id": "05_curried_pap_per_iter",
            "family": "curried_callback",
            "variant": "pap_per_iter",
            "multi_crate": False,
            "body": CURRY_COMMON + """
go :: Int -> Int -> Int -> Int;
go s1 n acc = if eqInt n 0 then acc else let {
  next = apply2 (comb4 s1 n) acc (xorInt acc n)
} in seq next (go s1 (subInt n 1) next);
main :: IO ();
main = ioBind (getArg 0) (\\t0 -> ioBind (getArg 1) (\\t1 ->
  let { n = readInt t0; s1 = readInt t1 } in printInt (go s1 n s1)));
""",
            "paired_fn": lambda: [
                {"scale": "n0", "n": 0, "args": ["0", "17"], "expected": f"{oracle_curried('pap_per_iter', 0, 17, 0)}\n"},
                {"scale": "small", "n": 1_000_000, "args": ["1000000", "17"], "expected": f"{oracle_curried('pap_per_iter', 1_000_000, 17, 0)}\n"},
                {"scale": "large", "n": 4_000_000, "args": ["4000000", "17"], "expected": f"{oracle_curried('pap_per_iter', 4_000_000, 17, 0)}\n"},
            ],
            "slope_fn": lambda: [
                {"scale": f"n{n}", "n": n, "args": [str(n), "17"], "expected": f"{oracle_curried('pap_per_iter', n, 17, 0)}\n"}
                for n in (0, 1_000_000, 4_000_000)
            ],
            "note": "Partial application allocated & applied per iteration (Codegen closure chain)",
        },
        {
            "id": "05_curried_pap_reused",
            "family": "curried_callback",
            "variant": "pap_reused",
            "multi_crate": False,
            "body": CURRY_COMMON + """
applyTwice :: (Int -> Int -> Int) -> Int -> Int -> Int;
applyTwice f acc k = let { r1 = f acc k; r2 = f r1 (addInt k 1) } in seq r1 (seq r2 (xorInt r1 r2));
go :: Int -> Int -> Int -> Int -> Int;
go s1 s2 n acc = if eqInt n 0 then acc else let {
  g = comb4 s1 s2;
  next = applyTwice g acc n
} in seq next (go s1 s2 (subInt n 1) next);
main :: IO ();
main = ioBind (getArg 0) (\\t0 -> ioBind (getArg 1) (\\t1 -> ioBind (getArg 2) (\\t2 ->
  let { n = readInt t0; s1 = readInt t1; s2 = readInt t2 } in printInt (go s1 s2 n s1))));
""",
            "paired_fn": lambda: [
                {"scale": "n0", "n": 0, "args": ["0", "17", "29"], "expected": f"{oracle_curried('pap_reused', 0, 17, 29)}\n"},
                {"scale": "small", "n": 1_000_000, "args": ["1000000", "17", "29"], "expected": f"{oracle_curried('pap_reused', 1_000_000, 17, 29)}\n"},
            ],
            "slope_fn": lambda: [
                {"scale": f"n{n}", "n": n, "args": [str(n), "17", "29"], "expected": f"{oracle_curried('pap_reused', n, 17, 29)}\n"}
                for n in (0, 1_000_000, 3_000_000)
            ],
            "note": "Reusable partial application applied twice per iteration",
        },
        # 6. either_bind
        {
            "id": "06_either_case",
            "family": "either_bind",
            "variant": "direct_case",
            "multi_crate": False,
            "body": RES_DEF + """
go :: Int -> Int -> Int -> Res Int;
go fault n acc = if eqInt n 0 then Ok acc else case stepRes fault acc n of {
  Fail e -> Fail e;
  Ok next -> go fault (subInt n 1) next
};
main :: IO ();
main = ioBind (getArg 0) (\\t0 -> ioBind (getArg 1) (\\t1 -> ioBind (getArg 2) (\\t2 ->
  printInt (unwrapRes (go (readInt t2) (readInt t0) (readInt t1))))));
""",
            "paired_fn": lambda: [
                {"scale": "ok_2M", "n": 2_000_000, "args": ["2000000", "17", "0"], "expected": f"{oracle_either(2_000_000, 17, 0)}\n", "slope_eligible": False, "slope_fixed_params": {"fault": 0}},
                {"scale": "fault_mid", "n": 1_000_000, "args": ["2000000", "17", "1000000"], "expected": f"{oracle_either(2_000_000, 17, 1_000_000)}\n", "slope_eligible": False, "slope_fixed_params": {"fault": 1_000_000}},
            ],
            "slope_fn": lambda: _either_slope_runs([0, 4_000_000, 16_000_000], [0, 2_000_000, 8_000_000]),
            "note": "Direct pattern-match case loop over Either-like Res",
        },
        {
            "id": "06_either_bind_concrete",
            "family": "either_bind",
            "variant": "concrete_bind",
            "multi_crate": False,
            "body": RES_DEF + """
bindRes :: forall a b. Res a -> (a -> Res b) -> Res b;
bindRes r k = case r of { Fail e -> Fail e; Ok x -> k x };
go :: Int -> Int -> Int -> Res Int;
go fault n acc = if eqInt n 0 then Ok acc else bindRes (stepRes fault acc n) (\\next -> go fault (subInt n 1) next);
main :: IO ();
main = ioBind (getArg 0) (\\t0 -> ioBind (getArg 1) (\\t1 -> ioBind (getArg 2) (\\t2 ->
  printInt (unwrapRes (go (readInt t2) (readInt t0) (readInt t1))))));
""",
            "paired_fn": lambda: [
                {"scale": "ok_2M", "n": 2_000_000, "args": ["2000000", "17", "0"], "expected": f"{oracle_either(2_000_000, 17, 0)}\n", "slope_eligible": False, "slope_fixed_params": {"fault": 0}},
                {"scale": "fault_mid", "n": 1_000_000, "args": ["2000000", "17", "1000000"], "expected": f"{oracle_either(2_000_000, 17, 1_000_000)}\n", "slope_eligible": False, "slope_fixed_params": {"fault": 1_000_000}},
            ],
            "slope_fn": lambda: _either_slope_runs([0, 4_000_000, 16_000_000], [0, 2_000_000, 8_000_000]),
            "note": "Concrete bindRes continuation loop",
        },
        {
            "id": "06_either_bind_monad",
            "family": "either_bind",
            "variant": "monad_dict_bind",
            "multi_crate": False,
            "body": RES_DEF + """
instance Functor Res where {
  fmap f r = case r of { Fail e -> Fail e; Ok x -> Ok (f x) }
};
instance Applicative Res where {
  pure = Ok;
  (<*>) mf mx = case mf of { Fail e -> Fail e; Ok f -> fmap f mx }
};
instance Monad Res where {
  (>>=) r k = case r of { Fail e -> Fail e; Ok x -> k x }
};
foldCountM :: forall (m :: (* -> *)) a. Monad m => (a -> Int -> m a) -> Int -> a -> m a;
foldCountM f n acc = if eqInt n 0 then return acc else f acc n >>= (\\next -> foldCountM f (subInt n 1) next);
main :: IO ();
main = ioBind (getArg 0) (\\t0 -> ioBind (getArg 1) (\\t1 -> ioBind (getArg 2) (\\t2 ->
  printInt (unwrapRes (foldCountM (stepRes (readInt t2)) (readInt t0) (readInt t1))))));
""",
            "paired_fn": lambda: [
                {"scale": "ok_1M", "n": 1_000_000, "args": ["1000000", "17", "0"], "expected": f"{oracle_either(1_000_000, 17, 0)}\n", "slope_eligible": False, "slope_fixed_params": {"fault": 0}},
                {"scale": "fault_mid", "n": 500_000, "args": ["1000000", "17", "500000"], "expected": f"{oracle_either(1_000_000, 17, 500_000)}\n", "slope_eligible": False, "slope_fixed_params": {"fault": 500_000}},
            ],
            "slope_fn": lambda: _either_slope_runs([0, 2_000_000, 10_000_000], [0, 1_000_000, 4_000_000]),
            "note": "Polymorphic Monad dictionary bind loop instantiated at Res",
        },
        # 7. st_cell
        {
            "id": "07_st_cell_bind",
            "family": "st_cell",
            "variant": "st_array_bind",
            "multi_crate": False,
            "body": MIX63_HS + """
initArr :: forall s. STArray s Int -> Int -> Int -> ST s ();
initArr arr seed i = if eqInt i 64 then stReturn () else
  stBind (writeSTArray arr i (addInt seed i)) (\\_ -> initArr arr seed (addInt i 1));
sumArr :: forall s. STArray s Int -> Int -> Int -> ST s Int;
sumArr arr i acc = if eqInt i 64 then stReturn acc else
  stBind (readSTArray arr i) (\\v -> let { next = addInt acc v } in seq next (sumArr arr (addInt i 1) next));
go :: forall s. STArray s Int -> Int -> Int -> ST s Int;
go arr n acc = if eqInt n 0 then sumArr arr 0 acc else let { idx = andInt n 63 } in
  stBind (readSTArray arr idx) (\\prev -> let { next = mix63 (xorInt acc prev) n } in
    seq next (stBind (writeSTArray arr idx next) (\\_ -> go arr (subInt n 1) next)));
runLoop :: Int -> Int -> Int;
runLoop n seed = runST (stBind (newSTArray 64 0) (\\arr -> stBind (initArr arr seed 0) (\\_ -> go arr n seed)));
main :: IO ();
main = ioBind (getArg 0) (\\t0 -> ioBind (getArg 1) (\\t1 -> printInt (runLoop (readInt t0) (readInt t1))));
""",
            "paired_fn": lambda: [
                {"scale": "n0", "n": 0, "args": ["0", "17"], "expected": f"{oracle_st_cell('st', 0, 17, 0)}\n"},
                {"scale": "small", "n": 500_000, "args": ["500000", "17"], "expected": f"{oracle_st_cell('st', 500_000, 17, 0)}\n"},
                {"scale": "large", "n": 2_000_000, "args": ["2000000", "17"], "expected": f"{oracle_st_cell('st', 2_000_000, 17, 0)}\n"},
            ],
            "slope_fn": lambda: [
                {"scale": f"n{n}", "n": n, "args": [str(n), "17"], "expected": f"{oracle_st_cell('st', n, 17, 0)}\n"}
                for n in (0, 500_000, 2_000_000)
            ],
            "note": "ST array read/write loop via stBind",
        },
        {
            "id": "07_st_cell_io",
            "family": "st_cell",
            "variant": "io_array_bind",
            "multi_crate": False,
            "body": MIX63_HS + """
initArr :: IntArray -> Int -> Int -> IO ();
initArr arr seed i = if eqInt i 64 then ioReturn () else
  ioBind (writeIntArray arr i (addInt seed i)) (\\_ -> initArr arr seed (addInt i 1));
sumArr :: IntArray -> Int -> Int -> IO Int;
sumArr arr i acc = if eqInt i 64 then ioReturn acc else
  ioBind (readIntArray arr i) (\\v -> let { next = addInt acc v } in seq next (sumArr arr (addInt i 1) next));
go :: IntArray -> Int -> Int -> IO Int;
go arr n acc = if eqInt n 0 then sumArr arr 0 acc else let { idx = andInt n 63 } in
  ioBind (readIntArray arr idx) (\\prev -> let { next = mix63 (xorInt acc prev) n } in
    seq next (ioBind (writeIntArray arr idx next) (\\_ -> go arr (subInt n 1) next)));
main :: IO ();
main = ioBind (getArg 0) (\\t0 -> ioBind (getArg 1) (\\t1 ->
  let { n = readInt t0; seed = readInt t1 } in
  ioBind (newIntArray 64 0) (\\arr -> ioBind (initArr arr seed 0) (\\_ -> ioBind (go arr n seed) printInt))));
""",
            "paired_fn": lambda: [
                {"scale": "n0", "n": 0, "args": ["0", "17"], "expected": f"{oracle_st_cell('io', 0, 17, 0)}\n"},
                {"scale": "small", "n": 500_000, "args": ["500000", "17"], "expected": f"{oracle_st_cell('io', 500_000, 17, 0)}\n"},
                {"scale": "large", "n": 2_000_000, "args": ["2000000", "17"], "expected": f"{oracle_st_cell('io', 2_000_000, 17, 0)}\n"},
            ],
            "slope_fn": lambda: [
                {"scale": f"n{n}", "n": n, "args": [str(n), "17"], "expected": f"{oracle_st_cell('io', n, 17, 0)}\n"}
                for n in (0, 500_000, 2_000_000)
            ],
            "note": "Matched IO IntArray read/write loop via ioBind",
        },
        {
            "id": "07_st_cell_either",
            "family": "st_cell",
            "variant": "st_either_bind",
            "multi_crate": False,
            "body": MIX63_HS + """
data Res a = Fail Int | Ok a;
bindSTE :: forall s a b. ST s (Res a) -> (a -> ST s (Res b)) -> ST s (Res b);
bindSTE action k = stBind action (\\r -> case r of { Fail e -> stReturn (Fail e); Ok v -> k v });
initArr :: forall s. STArray s Int -> Int -> Int -> ST s ();
initArr arr seed i = if eqInt i 64 then stReturn () else
  stBind (writeSTArray arr i (addInt seed i)) (\\_ -> initArr arr seed (addInt i 1));
sumArr :: forall s. STArray s Int -> Int -> Int -> ST s Int;
sumArr arr i acc = if eqInt i 64 then stReturn acc else
  stBind (readSTArray arr i) (\\v -> let { next = addInt acc v } in seq next (sumArr arr (addInt i 1) next));
stepCell :: forall s. STArray s Int -> Int -> Int -> Int -> ST s (Res Int);
stepCell arr fault acc k = if eqInt k fault then stReturn (Fail (subInt 0 k)) else let { idx = andInt k 63 } in
  stBind (readSTArray arr idx) (\\prev -> let { next = mix63 (xorInt acc prev) k } in
    seq next (stBind (writeSTArray arr idx next) (\\_ -> stReturn (Ok next))));
go :: forall s. STArray s Int -> Int -> Int -> Int -> ST s (Res Int);
go arr fault n acc = if eqInt n 0 then stBind (sumArr arr 0 acc) (\\tot -> stReturn (Ok tot)) else
  bindSTE (stepCell arr fault acc n) (\\next -> go arr fault (subInt n 1) next);
runLoop :: Int -> Int -> Int -> Int;
runLoop n seed fault = case runST (stBind (newSTArray 64 0) (\\arr -> stBind (initArr arr seed 0) (\\_ -> go arr fault n seed))) of {
  Fail e -> e; Ok v -> v
};
main :: IO ();
main = ioBind (getArg 0) (\\t0 -> ioBind (getArg 1) (\\t1 -> ioBind (getArg 2) (\\t2 ->
  printInt (runLoop (readInt t0) (readInt t1) (readInt t2)))));
""",
            "paired_fn": lambda: [
                {"scale": "n0", "n": 0, "args": ["0", "17", "0"], "expected": f"{oracle_st_cell('st_either', 0, 17, 0)}\n"},
                {"scale": "ok_500k", "n": 500_000, "args": ["500000", "17", "0"], "expected": f"{oracle_st_cell('st_either', 500_000, 17, 0)}\n"},
            ],
            "slope_fn": lambda: [
                {"scale": f"n{n}", "n": n, "args": [str(n), "17", "0"], "expected": f"{oracle_st_cell('st_either', n, 17, 0)}\n"}
                for n in (0, 250_000, 1_000_000)
            ],
            "note": "Combined ST + Either continuation loop (Bootstrap.Graph dense validation pattern)",
        },
        # 8. list_fold
        {
            "id": "08_list_fold_strict",
            "family": "list_fold",
            "variant": "build_and_foldlStrict",
            "multi_crate": False,
            "body": MIX63_HS + """
buildDown :: Int -> [] Int;
buildDown n = if eqInt n 0 then [] else (:) n (buildDown (subInt n 1));
foldlS :: forall a b. (a -> b -> a) -> a -> [] b -> a;
foldlS f acc xs = case xs of {
  [] -> acc;
  (:) y ys -> let { next = f acc y } in seq next (foldlS f next ys)
};
main :: IO ();
main = ioBind (getArg 0) (\\t0 -> ioBind (getArg 1) (\\t1 ->
  printInt (foldlS mix63 (readInt t1) (buildDown (readInt t0)))));
""",
            "paired_fn": lambda: [
                {"scale": "n0", "n": 0, "args": ["0", "17"], "expected": f"{oracle_list_fold('strict', 0, 17)}\n"},
                {"scale": "small", "n": 500_000, "args": ["500000", "17"], "expected": f"{oracle_list_fold('strict', 500_000, 17)}\n"},
                {"scale": "large", "n": 2_000_000, "args": ["2000000", "17"], "expected": f"{oracle_list_fold('strict', 2_000_000, 17)}\n"},
            ],
            "slope_fn": lambda: [
                {"scale": f"n{n}", "n": n, "args": [str(n), "17"], "expected": f"{oracle_list_fold('strict', n, 17)}\n"}
                for n in (0, 500_000, 2_000_000)
            ],
            "note": "List production + polymorphic strict foldl",
        },
        {
            "id": "08_list_fold_map_filter",
            "family": "list_fold",
            "variant": "map_filter_fold",
            "multi_crate": False,
            "body": MIX63_HS + """
buildDown :: Int -> [] Int;
buildDown n = if eqInt n 0 then [] else (:) n (buildDown (subInt n 1));
filterL :: forall a. (a -> Bool) -> [] a -> [] a;
filterL p xs = case xs of {
  [] -> [];
  (:) y ys -> if p y then (:) y (filterL p ys) else filterL p ys
};
mapL :: forall a b. (a -> b) -> [] a -> [] b;
mapL f xs = case xs of {
  [] -> [];
  (:) y ys -> (:) (f y) (mapL f ys)
};
foldlS :: forall a b. (a -> b -> a) -> a -> [] b -> a;
foldlS f acc xs = case xs of {
  [] -> acc;
  (:) y ys -> let { next = f acc y } in seq next (foldlS f next ys)
};
main :: IO ();
main = ioBind (getArg 0) (\\t0 -> ioBind (getArg 1) (\\t1 ->
  printInt (foldlS mix63 (readInt t1) (mapL (\\x -> addInt x 3) (filterL (\\x -> eqInt (andInt x 1) 0) (buildDown (readInt t0)))))));
""",
            "paired_fn": lambda: [
                {"scale": "n0", "n": 0, "args": ["0", "17"], "expected": f"{oracle_list_fold('map_filter', 0, 17)}\n"},
                {"scale": "small", "n": 500_000, "args": ["500000", "17"], "expected": f"{oracle_list_fold('map_filter', 500_000, 17)}\n"},
                {"scale": "large", "n": 2_000_000, "args": ["2000000", "17"], "expected": f"{oracle_list_fold('map_filter', 2_000_000, 17)}\n"},
            ],
            "slope_fn": lambda: [
                {"scale": f"n{n}", "n": n, "args": [str(n), "17"], "expected": f"{oracle_list_fold('map_filter', n, 17)}\n"}
                for n in (0, 500_000, 2_000_000)
            ],
            "note": "List pipeline: build -> filter -> map -> foldlStrict",
        },
        {
            "id": "08_list_fold_lazy_short",
            "family": "list_fold",
            "variant": "lazy_poisoned_tail_control",
            "multi_crate": False,
            "body": MIX63_HS + """
buildPoisoned :: Int -> Int -> [] Int;
buildPoisoned stop i = if ltInt stop i then panic "forced poisoned tail" else (:) i (buildPoisoned stop (addInt i 1));
takeFold :: Int -> Int -> [] Int -> Int;
takeFold remCount acc xs = if eqInt remCount 0 then acc else case xs of {
  [] -> acc;
  (:) y ys -> let { next = mix63 acc y } in seq next (takeFold (subInt remCount 1) next ys)
};
main :: IO ();
main = ioBind (getArg 0) (\\t0 -> ioBind (getArg 1) (\\t1 ->
  let { n = readInt t0; stop = quotInt n 2 } in
  printInt (takeFold stop (readInt t1) (buildPoisoned stop 1))));
""",
            "paired_fn": lambda: [
                {"scale": "small", "n": 500_000, "args": ["500000", "17"], "expected": f"{oracle_list_fold('lazy_short', 500_000, 17)}\n"},
            ],
            "slope_fn": lambda: [
                {"scale": f"n{n}", "n": n, "args": [str(n), "17"], "expected": f"{oracle_list_fold('lazy_short', n, 17)}\n"}
                for n in (0, 200_000, 800_000)
            ],
            "note": "Negative laziness control: list tail panics if forced past stop",
        },
        # 9. dictionary_loop
        {
            "id": "09_dict_loop_concrete",
            "family": "dictionary_loop",
            "variant": "concrete_class_dict",
            "multi_crate": False,
            "body": DICT_BASE + """
main :: IO ();
main = ioBind (getArg 0) (\\t0 -> ioBind (getArg 1) (\\t1 ->
  printInt (runStepper StepA (readInt t0) (readInt t1))));
""",
            "paired_fn": lambda: _scalar63_runs([0, 2_000_000, 10_000_000]),
            "slope_fn": lambda: _scalar63_slope_runs([0, 10_000_000, 40_000_000], [0, 2_000_000, 8_000_000]),
            "note": "Polymorphic runStepper called at concrete StepA class instance",
        },
        {
            "id": "09_dict_loop_selected",
            "family": "dictionary_loop",
            "variant": "runtime_selected_2inst",
            "multi_crate": False,
            "body": DICT_BASE + """
dispatch :: Int -> Int -> Int -> Int;
dispatch sel salt n = if eqInt sel 0 then runStepper StepA n salt else runStepper (StepB salt) n salt;
main :: IO ();
main = ioBind (getArg 0) (\\t0 -> ioBind (getArg 1) (\\t1 -> ioBind (getArg 2) (\\t2 ->
  printInt (dispatch (readInt t1) (readInt t2) (readInt t0)))));
""",
            "paired_fn": lambda: [
                {"scale": "instA_2M", "n": 2_000_000, "args": ["2000000", "0", "17"], "expected": f"{oracle_selected(2_000_000, 0, 17)}\n", "slope_eligible": False, "slope_fixed_params": {"inst": "A"}},
                {"scale": "instB_2M", "n": 2_000_000, "args": ["2000000", "2", "17"], "expected": f"{oracle_selected(2_000_000, 2, 17)}\n", "slope_eligible": False, "slope_fixed_params": {"inst": "B"}},
            ],
            "slope_fn": lambda: [
                {"scale": f"instB_n{n}", "n": n, "args": [str(n), "2", "17"], "expected": f"{oracle_selected(n, 2, 17)}\n"}
                for n in (0, 2_000_000, 8_000_000)
            ],
            "note": "Two concrete class instances selected at runtime through shared polymorphic runStepper",
        },
        # 10. retained_callbacks (Auditor-verified default k=2049, 5 pairwise-distinct rounds 0/1/1001/4001/20003)
        {
            "id": "10_retained_values",
            "family": "retained_callbacks",
            "variant": "retained_values",
            "multi_crate": False,
            "body": """
data Pair = Pair Int Int;
data Vals = VEnd | VMore Pair Vals;
buildVals :: Int -> Int -> Vals;
buildVals seed j = if eqInt j 0 then VEnd else
  let { c1 = addInt seed (mulInt j 13); c2 = addInt j 7 } in
  seq c1 (seq c2 (VMore (Pair c1 c2) (buildVals seed (subInt j 1))));
applyVals :: Int -> Int -> Vals -> Int;
applyVals x acc vs = case vs of {
  VEnd -> acc;
  VMore p rest -> case p of {
    Pair c1 c2 -> let { v = andInt (addInt (mulInt c1 x) c2) 1073741823; next = addInt acc v } in
      seq next (applyVals x next rest)
  }
};
runRounds :: Vals -> Int -> Int -> Int;
runRounds vs r acc = if eqInt r 0 then acc else let {
  s = applyVals acc 0 vs;
  next = andInt (xorInt acc s) 1073741823
} in seq next (runRounds vs (subInt r 1) next);
main :: IO ();
main = ioBind (getArg 0) (\\t0 -> ioBind (getArg 1) (\\t1 -> ioBind (getArg 2) (\\t2 ->
  let { k = readInt t0; rounds = readInt t1; seed = readInt t2; vs = buildVals seed k } in
  printInt (runRounds vs rounds seed))));
""",
            "paired_fn": _retained_runs,
            "slope_fn": lambda: _retained_runs(RETAINED_DEFAULT_K, (0, 4001, 20003), RETAINED_DEFAULT_SEED),
            "note": "Retained boxed Pair records traversed repeatedly (k=2049, 5 pairwise-distinct rounds 0/1/1001/4001/20003)",
        },
        {
            "id": "10_retained_callbacks",
            "family": "retained_callbacks",
            "variant": "retained_escaping_closures",
            "multi_crate": False,
            "body": """
data Fns = FEnd | FMore (Int -> Int) Fns;
buildFns :: Int -> Int -> Fns;
buildFns seed j = if eqInt j 0 then FEnd else
  let { c1 = addInt seed (mulInt j 13); c2 = addInt j 7 } in
  seq c1 (seq c2 (FMore (\\x -> andInt (addInt (mulInt c1 x) c2) 1073741823) (buildFns seed (subInt j 1))));
applyFns :: Int -> Int -> Fns -> Int;
applyFns x acc fs = case fs of {
  FEnd -> acc;
  FMore f rest -> let { next = addInt acc (f x) } in seq next (applyFns x next rest)
};
runRounds :: Fns -> Int -> Int -> Int;
runRounds fs r acc = if eqInt r 0 then acc else let {
  s = applyFns acc 0 fs;
  next = andInt (xorInt acc s) 1073741823
} in seq next (runRounds fs (subInt r 1) next);
main :: IO ();
main = ioBind (getArg 0) (\\t0 -> ioBind (getArg 1) (\\t1 -> ioBind (getArg 2) (\\t2 ->
  let { k = readInt t0; rounds = readInt t1; seed = readInt t2; fs = buildFns seed k } in
  printInt (runRounds fs rounds seed))));
""",
            "paired_fn": _retained_runs,
            "slope_fn": lambda: _retained_runs(RETAINED_DEFAULT_K, (0, 4001, 20003), RETAINED_DEFAULT_SEED),
            "note": "Negative escape control: truly escaping closures retained and invoked repeatedly (k=2049, 5 distinct rounds)",
        },
        # 11. cross_crate (multi-crate definitions; strictly matched single-crate counterparts live in build_xc_matrix_specs)
        {
            "id": "11_xc_L1_helper",
            "family": "cross_crate",
            "variant": "L1_closed_helper_imported",
            "multi_crate": True,
            "dep_modules": [("HelperLib", MIX63_HS, [])],
            "body": """
import HelperLib;
go :: Int -> Int -> Int;
go n acc = if eqInt n 0 then acc else let { next = mix63 acc n } in seq next (go (subInt n 1) next);
main :: IO ();
main = ioBind (getArg 0) (\\t0 -> ioBind (getArg 1) (\\t1 -> printInt (go (readInt t0) (readInt t1))));
""",
            "paired_fn": lambda: _scalar63_runs([0, 2_000_000, 8_000_000]),
            "slope_fn": lambda: _scalar63_slope_runs([0, 10_000_000, 40_000_000], [0, 2_000_000, 8_000_000]),
            "note": "Cross-crate Layer 1: closed small helper mix63 defined in imported crate",
        },
        {
            "id": "11_xc_L2_monad_either",
            "family": "cross_crate",
            "variant": "L2_monad_either_imported",
            "multi_crate": True,
            "dep_modules": [(
                "MonadLib",
                RES_DEF + """
instance Functor Res where {
  fmap f r = case r of { Fail e -> Fail e; Ok x -> Ok (f x) }
};
instance Applicative Res where {
  pure = Ok;
  (<*>) mf mx = case mf of { Fail e -> Fail e; Ok f -> fmap f mx }
};
instance Monad Res where {
  (>>=) r k = case r of { Fail e -> Fail e; Ok x -> k x }
};
foldCountM :: forall (m :: (* -> *)) a. Monad m => (a -> Int -> m a) -> Int -> a -> m a;
foldCountM f n acc = if eqInt n 0 then return acc else f acc n >>= (\\next -> foldCountM f (subInt n 1) next);
""",
                [],
            )],
            "body": """
import MonadLib;
main :: IO ();
main = ioBind (getArg 0) (\\t0 -> ioBind (getArg 1) (\\t1 -> ioBind (getArg 2) (\\t2 ->
  printInt (unwrapRes (foldCountM (stepRes (readInt t2)) (readInt t0) (readInt t1))))));
""",
            "paired_fn": lambda: [
                {"scale": "ok_1M", "n": 1_000_000, "args": ["1000000", "17", "0"], "expected": f"{oracle_either(1_000_000, 17, 0)}\n", "slope_eligible": False, "slope_fixed_params": {"fault": 0}},
                {"scale": "fault_mid", "n": 500_000, "args": ["1000000", "17", "500000"], "expected": f"{oracle_either(1_000_000, 17, 500_000)}\n", "slope_eligible": False, "slope_fixed_params": {"fault": 500_000}},
            ],
            "slope_fn": lambda: _either_slope_runs([0, 2_000_000, 10_000_000], [0, 500_000, 1_500_000]),
            "note": "Cross-crate Layer 2: Monad/Either dictionary + foldCountM in imported crate",
        },
        {
            "id": "11_xc_L3_poly_hof",
            "family": "cross_crate",
            "variant": "L3_poly_hof_imported",
            "multi_crate": True,
            "dep_modules": [(
                "HofLib",
                """
loopPoly :: forall a. (a -> Int -> a) -> Int -> a -> a;
loopPoly f n acc = if eqInt n 0 then acc else let { next = f acc n } in seq next (loopPoly f (subInt n 1) next);
""",
                [],
            )],
            "body": """
import HofLib;
""" + MIX63_HS + """
main :: IO ();
main = ioBind (getArg 0) (\\t0 -> ioBind (getArg 1) (\\t1 ->
  printInt (loopPoly mix63 (readInt t0) (readInt t1))));
""",
            "paired_fn": lambda: _scalar63_runs([0, 2_000_000, 8_000_000]),
            "slope_fn": lambda: _scalar63_slope_runs([0, 5_000_000, 20_000_000], [0, 2_000_000, 8_000_000]),
            "note": "Cross-crate Layer 3a: polymorphic HOF `loopPoly :: forall a. ...` in imported crate",
        },
        {
            "id": "11_xc_L3_poly_dict",
            "family": "cross_crate",
            "variant": "L3_poly_dict_imported",
            "multi_crate": True,
            "dep_modules": [("DictLib", DICT_BASE, [])],
            "body": """
import DictLib;
main :: IO ();
main = ioBind (getArg 0) (\\t0 -> ioBind (getArg 1) (\\t1 ->
  printInt (runStepper StepA (readInt t0) (readInt t1))));
""",
            "paired_fn": lambda: _scalar63_runs([0, 2_000_000, 8_000_000]),
            "slope_fn": lambda: _scalar63_slope_runs([0, 5_000_000, 20_000_000], [0, 2_000_000, 8_000_000]),
            "note": "Cross-crate Layer 3b: polymorphic class dictionary loop in imported crate",
        },
        # 12. compiler_workers
        {
            "id": "12_worker_graph_dense",
            "family": "compiler_workers",
            "variant": "graph_dense_st_either",
            "multi_crate": False,
            "body": MIX63_HS + """
data Res a = Fail Int | Ok a;
data GNode = GNode Int Int;
data DenseState s = DenseState Int (STArray s GNode) (STArray s Int);
bindSTE :: forall s a b. ST s (Res a) -> (a -> ST s (Res b)) -> ST s (Res b);
bindSTE act k = stBind act (\\r -> case r of { Fail e -> stReturn (Fail e); Ok v -> k v });
loadNodes :: forall s. DenseState s -> Int -> Int -> Int -> ST s ();
loadNodes st seed r i = case st of {
  DenseState n nodes seen ->
    if eqInt i n then stReturn () else let {
      v = mix63 (addInt i r) seed;
      b = subInt i 1
    } in seq v (stBind (writeSTArray nodes i (GNode b v)) (\\_ -> stBind (writeSTArray seen i 0) (\\_ -> loadNodes st seed r (addInt i 1))))
};
validatePass :: forall s. DenseState s -> Int -> Int -> ST s (Res Int);
validatePass st i chk = case st of {
  DenseState n nodes seen ->
    if eqInt i n then stReturn (Ok chk) else
    stBind (readSTArray nodes i) (\\nd -> case nd of {
      GNode b v ->
        if ltInt b 0 then
          let { next = mix63 chk v } in seq next (stBind (writeSTArray seen i 1) (\\_ -> validatePass st (addInt i 1) next))
        else if ltInt (subInt n 1) b then stReturn (Fail (subInt 0 i))
        else
          stBind (readSTArray seen b) (\\mark ->
            if eqInt mark 0 then stReturn (Fail (subInt 0 i))
            else let { next = mix63 chk (addInt v b) } in
              seq next (stBind (writeSTArray seen i 1) (\\_ -> validatePass st (addInt i 1) next)))
    })
};
runOnePass :: Int -> Int -> Int -> Res Int;
runOnePass n seed r = runST (
  stBind (newSTArray n (GNode (subInt 0 1) 0)) (\\nodes ->
    stBind (newSTArray n 0) (\\seen ->
      let { st = DenseState n nodes seen } in
      stBind (loadNodes st seed r 0) (\\_ -> validatePass st 0 r)))
);
runAll :: Int -> Int -> Int -> Int -> Int;
runAll n seed r acc = if eqInt r 0 then acc else case runOnePass n seed r of {
  Fail e -> e;
  Ok chk -> let { next = andInt (addInt acc chk) 1073741823 } in seq next (runAll n seed (subInt r 1) next)
};
main :: IO ();
main = ioBind (getArg 0) (\\t0 -> ioBind (getArg 1) (\\t1 -> ioBind (getArg 2) (\\t2 ->
  printInt (runAll (readInt t0) (readInt t2) (readInt t1) (readInt t2)))));
""",
            "paired_fn": lambda: [
                {"scale": "n256_r1000", "n": 1000, "args": ["256", "1000", "17"], "expected": f"{oracle_graph_dense(256, 1000, 17)}\n", "slope_eligible": False, "slope_fixed_params": {"n_nodes": 256, "seed": 17}},
                {"scale": "n512_r2000", "n": 2000, "args": ["512", "2000", "17"], "expected": f"{oracle_graph_dense(512, 2000, 17)}\n", "slope_eligible": False, "slope_fixed_params": {"n_nodes": 512, "seed": 17}},
            ],
            "slope_fn": lambda: [
                {"scale": f"n256_r{r}", "n": r, "args": ["256", str(r), "17"], "expected": f"{oracle_graph_dense(256, r, 17)}\n", "slope_fixed_params": {"n_nodes": 256, "seed": 17}}
                for r in (0, 500, 2000)
            ],
            "note": "Compiler worker kernel matching Bootstrap/Graph.hs dense STArray + Either validation",
        },
        {
            "id": "12_worker_bitstream_decode",
            "family": "compiler_workers",
            "variant": "bitstream_decode_monad",
            "multi_crate": False,
            "body": MIX63_HS + """
data Dec a = DErr Int | DOk a Int;
data Wire = WInt Int | WTag1 Int | WTag2 Int | WTag3 Int Int;
instance Functor Dec where {
  fmap f d = case d of { DErr e -> DErr e; DOk v s -> DOk (f v) s }
};
instance Applicative Dec where {
  pure x = DOk x 0;
  (<*>) df dx = case df of { DErr e -> DErr e; DOk f _ -> fmap f dx }
};
bindDec :: forall a b. Dec a -> (a -> Int -> Dec b) -> Dec b;
bindDec d k = case d of { DErr e -> DErr e; DOk v s -> k v s };
decodeItem :: Int -> Int -> Int -> Int -> Dec Wire;
decodeItem seed r i s = let {
  tag = andInt (addInt i r) 3;
  val = mix63 (addInt i seed) r
} in seq val (
  if eqInt tag 0 then DOk (WInt val) s
  else if eqInt tag 1 then DOk (WTag1 val) s
  else if eqInt tag 2 then DOk (WTag2 val) s
  else DOk (WTag3 val i) s
);
foldWire :: Int -> Int -> Int -> Int -> Int -> Dec Int;
foldWire n seed r i s = if eqInt i n then DOk s s else
  bindDec (decodeItem seed r i s) (\\w s0 -> let {
    s1 = case w of {
      WInt v -> mix63 s0 v;
      WTag1 v -> mix63 s0 (addInt v 17);
      WTag2 v -> mix63 s0 (xorInt v 255);
      WTag3 v idx -> mix63 s0 (addInt v idx)
    }
  } in seq s1 (foldWire n seed r (addInt i 1) s1));
runAll :: Int -> Int -> Int -> Int -> Int;
runAll n seed r acc = if eqInt r 0 then acc else case foldWire n seed r 0 r of {
  DErr e -> e;
  DOk s _ -> let { next = andInt (addInt acc s) 1073741823 } in seq next (runAll n seed (subInt r 1) next)
};
main :: IO ();
main = ioBind (getArg 0) (\\t0 -> ioBind (getArg 1) (\\t1 -> ioBind (getArg 2) (\\t2 ->
  printInt (runAll (readInt t0) (readInt t2) (readInt t1) (readInt t2)))));
""",
            "paired_fn": lambda: [
                {"scale": "n256_r2000", "n": 2000, "args": ["256", "2000", "17"], "expected": f"{oracle_bitstream_decode(256, 2000, 17)}\n", "slope_eligible": False, "slope_fixed_params": {"n_records": 256, "seed": 17}},
                {"scale": "n512_r4000", "n": 4000, "args": ["512", "4000", "17"], "expected": f"{oracle_bitstream_decode(512, 4000, 17)}\n", "slope_eligible": False, "slope_fixed_params": {"n_records": 512, "seed": 17}},
            ],
            "slope_fn": lambda: [
                {"scale": f"n256_r{r}", "n": r, "args": ["256", str(r), "17"], "expected": f"{oracle_bitstream_decode(256, r, 17)}\n", "slope_fixed_params": {"n_records": 256, "seed": 17}}
                for r in (0, 1000, 4000)
            ],
            "note": "Compiler worker kernel matching Bootstrap/Bitstream.hs stateful tag/wire decoder",
        },
    ]


def _matched_single_crate_catalog() -> dict:
    """Strictly matched single-crate counterparts for all 4 `11_xc_*` cross-crate probes.

    Every single-crate entry matches its `11_xc_*` counterpart in:
      - exact function definitions & type signatures (including `forall a` polymorphism on L3a)
      - exact scale labels, argv inputs, and expected stdout outputs.
    """
    return {
        "11_xc_L1_helper": {
            "id": "11_sc_L1_helper",
            "body": MIX63_HS + """
go :: Int -> Int -> Int;
go n acc = if eqInt n 0 then acc else let { next = mix63 acc n } in seq next (go (subInt n 1) next);
main :: IO ();
main = ioBind (getArg 0) (\\t0 -> ioBind (getArg 1) (\\t1 -> printInt (go (readInt t0) (readInt t1))));
""",
        },
        "11_xc_L2_monad_either": {
            "id": "11_sc_L2_monad_either",
            "body": RES_DEF + """
instance Functor Res where {
  fmap f r = case r of { Fail e -> Fail e; Ok x -> Ok (f x) }
};
instance Applicative Res where {
  pure = Ok;
  (<*>) mf mx = case mf of { Fail e -> Fail e; Ok f -> fmap f mx }
};
instance Monad Res where {
  (>>=) r k = case r of { Fail e -> Fail e; Ok x -> k x }
};
foldCountM :: forall (m :: (* -> *)) a. Monad m => (a -> Int -> m a) -> Int -> a -> m a;
foldCountM f n acc = if eqInt n 0 then return acc else f acc n >>= (\\next -> foldCountM f (subInt n 1) next);
main :: IO ();
main = ioBind (getArg 0) (\\t0 -> ioBind (getArg 1) (\\t1 -> ioBind (getArg 2) (\\t2 ->
  printInt (unwrapRes (foldCountM (stepRes (readInt t2)) (readInt t0) (readInt t1))))));
""",
        },
        "11_xc_L3_poly_hof": {
            "id": "11_sc_L3_poly_hof",
            "body": """
loopPoly :: forall a. (a -> Int -> a) -> Int -> a -> a;
loopPoly f n acc = if eqInt n 0 then acc else let { next = f acc n } in seq next (loopPoly f (subInt n 1) next);
""" + MIX63_HS + """
main :: IO ();
main = ioBind (getArg 0) (\\t0 -> ioBind (getArg 1) (\\t1 ->
  printInt (loopPoly mix63 (readInt t0) (readInt t1))));
""",
        },
        "11_xc_L3_poly_dict": {
            "id": "11_sc_L3_poly_dict",
            "body": DICT_BASE + """
main :: IO ();
main = ioBind (getArg 0) (\\t0 -> ioBind (getArg 1) (\\t1 ->
  printInt (runStepper StepA (readInt t0) (readInt t1))));
""",
        },
    }


def list_probe_metadata() -> list:
    """Return lightweight metadata for all 12-family probes without executing oracles."""
    return [
        {
            "id": entry["id"],
            "family": entry["family"],
            "variant": entry["variant"],
            "multi_crate": entry["multi_crate"],
            "note": entry["note"],
        }
        for entry in _probe_catalog()
    ]


def list_xc_matrix_layers() -> list:
    """Return the 4 strictly matched cross-crate matrix layer IDs."""
    return list(_matched_single_crate_catalog().keys())


def _materialize_entry(src_root: Path, entry: dict, mode: str = "paired") -> dict:
    pdir = Path(src_root) / entry["id"]
    pdir.mkdir(parents=True, exist_ok=True)
    deps = []
    if entry.get("multi_crate"):
        for mod_name, mod_body, mod_imports in entry["dep_modules"]:
            df = pdir / f"{mod_name}.hs"
            imp_lines = "".join(f"import {im};\n" for im in mod_imports)
            df.write_text(MOD_HEADER.replace("__NAME__", mod_name) + imp_lines + mod_body + "\n}\n")
            dep = {"module": mod_name, "source": df}
            if mod_imports:
                dep["imports"] = list(mod_imports)
            deps.append(dep)
    mf = pdir / "Main.hs"
    mf.write_text(HEADER + entry["body"] + "\n}\n")
    runs = entry["slope_fn"]() if mode == "slopes" else entry["paired_fn"]()
    return {
        "id": entry["id"],
        "family": entry["family"],
        "variant": entry["variant"],
        "multi_crate": entry["multi_crate"],
        "main_source": mf,
        "dependencies": deps,
        "runs": runs,
        "note": entry["note"],
    }


def build_probe_specs(src_root: Path, filters: list = None, mode: str = "paired") -> list:
    """Materialize source files and oracle scale specs for selected (or all) 12-family probes."""
    if mode not in ("paired", "slopes"):
        raise ValueError(f"Unsupported mode: {mode}")
    catalog = _probe_catalog()
    if filters:
        catalog = [e for e in catalog if any(f in e["id"] or f in e["family"] for f in filters)]
    return [_materialize_entry(src_root, e, mode=mode) for e in catalog]


def build_xc_matrix_specs(src_root: Path, filters: list = None, mode: str = "paired") -> list:
    """Materialize strictly matched (single-crate, multi-crate) pairs for the 3-column cross-crate matrix.

    Every pair guarantees identical:
      - source definitions & polymorphism (`forall a` preserved on L3a)
      - scale labels, argv inputs, and expected stdout outputs.
    """
    if mode not in ("paired", "slopes"):
        raise ValueError(f"Unsupported mode: {mode}")
    xc_by_id = {e["id"]: e for e in _probe_catalog() if e["family"] == "cross_crate"}
    sc_map = _matched_single_crate_catalog()
    layers = list(sc_map.keys())
    if filters:
        layers = [lid for lid in layers if any(f in lid or f in sc_map[lid]["id"] for f in filters)]

    pairs = []
    for lid in layers:
        xc_entry = xc_by_id[lid]
        xc_spec = _materialize_entry(src_root, xc_entry, mode=mode)
        sc_raw = sc_map[lid]
        sc_entry = {
            "id": sc_raw["id"],
            "family": "cross_crate_single_baseline",
            "variant": xc_entry["variant"] + "_single_crate",
            "multi_crate": False,
            "body": sc_raw["body"],
            # Share the exact resolved runs list so SC, fused-IR, and per-crate-native are 100% locked!
            "paired_fn": lambda r=xc_spec["runs"]: [dict(x) for x in r],
            "slope_fn": lambda r=xc_spec["runs"]: [dict(x) for x in r],
            "note": f"Strictly matched single-crate baseline for {lid}",
        }
        sc_spec = _materialize_entry(src_root, sc_entry, mode=mode)
        pairs.append({
            "layer": lid,
            "sc_spec": sc_spec,
            "xc_spec": xc_spec,
        })
    return pairs
