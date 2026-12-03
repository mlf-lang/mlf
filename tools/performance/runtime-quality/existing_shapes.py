#!/usr/bin/env python3
"""Runtime-quality harness for existing MLF repository program shapes.

Covers three existing shape groups with explicit compile-route separation:
  1. `compiler-shapes` (`tools/performance/compiler-shapes/`):
       - Routes: `single-crate-checked` (single-crate families) and `multi-crate-fused-ir`
         (multi-crate families via crate-plan-v1).
       - Wraps `entry` in a data-dependent `repeatEntry` loop (iters & seed from argv) with
         an exact 64-bit signed-wrapping Python oracle derived from `generate.expected`.
  2. `native-stack` (`tests/fixtures/native-stack/{Iteration.hs,FoldM.hs}`):
       - Route: `whole-program-module-emit-llvm-gc` (explicitly tagged; never pooled with crate routes).
  3. `patricia` (`Bootstrap.IntMap` / `Bootstrap.IntSet` shared-Haskell driver):
       - Route: `whole-program-module-emit-llvm-gc` (explicitly tagged; never pooled with crate routes).
"""

import concurrent.futures
import json
import sys
from pathlib import Path

from runner import (
    build_runtime_env,
    compile_single_or_fused,
    measure_probe_interleaved,
    pin_driver_cpu,
    run_pinned_once,
    s64,
)

DEFAULT_COMPILER_SHAPES = (
    # 25 default matrix families
    "flat_functions",
    "inferred_functions",
    "inferred_poly_functions",
    "dependency_chain",
    "inferred_chain",
    "inferred_poly_chain",
    "recursive_ring",
    "mono_calls",
    "poly_calls",
    "tree_chain",
    "balanced_tree",
    "literal_table",
    "higher_order_chain",
    "local_functions",
    "wide_case",
    "class_instances",
    "dependency_diamonds",
    "state_updates",
    "captured_closures",
    "wide_product",
    "rank2_arguments",
    "irregular_literal_table",
    "nested_poly_types",
    "rank2_callbacks",
    "decoder_pipeline",
    # 16 high-value opt-in families (including all 5 multi-crate families)
    "ordinary_monadic_fold",
    "escaping_curried_jobs",
    "captured_application_spines",
    "curried_environment_prefix",
    "polymorphic_fanout",
    "polymorphic_tree_fold",
    "recursive_dictionary_forwarding",
    "recursive_lookup_workers",
    "mixed_parser_recursion",
    "wide_thunk_captures",
    "nested_worker_applications",
    "tail_forwarding_import",
    "retained_curried_job_list",
    "retained_packet_dependency",
    "retained_curried_dependencies",
    "metadata_import_fanout",
)

REPEAT_PURE = r"""
repeatEntry :: Int -> Int -> Int -> Int;
repeatEntry n seed acc = if eqInt n 0 then acc else let {
  arg = subInt (remInt (xorInt (addInt n seed) (andInt acc 31)) 32) 8;
  next = addInt acc (entry arg)
} in seq next (repeatEntry (subInt n 1) seed next);
main :: IO ();
main = ioBind (getArg 0) (\t0 -> ioBind (getArg 1) (\t1 -> printInt (repeatEntry (readInt t0) (readInt t1) 0)))
}
"""

REPEAT_IO = r"""
repeatEntryIO :: Int -> Int -> Int -> IO Int;
repeatEntryIO n seed acc = if eqInt n 0 then ioReturn acc else
  ioBind (entry (subInt (remInt (xorInt (addInt n seed) (andInt acc 31)) 32) 8)) (\v -> let {
    next = addInt acc v
  } in seq next (repeatEntryIO (subInt n 1) seed next));
main :: IO ();
main = ioBind (getArg 0) (\t0 -> ioBind (getArg 1) (\t1 -> ioBind (repeatEntryIO (readInt t0) (readInt t1) 0) printInt))
}
"""

PATRICIA_SHARED_SRC = r"""-- mlf:syntax shared-haskell-v1
{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes,
             KindSignatures, FlexibleContexts, FlexibleInstances,
             MultiParamTypeClasses, OverloadedStrings #-}
module Main (main) where {
  import MLF.Primitive;
  import Bootstrap.Types;
  import qualified Bootstrap.IntMap as M;
  import qualified Bootstrap.IntSet as S;

  keyOf :: Int -> Int -> Int -> Int;
  keyOf dense count i =
    if eqInt dense 1 then subInt i (quotInt count 2)
    else mulInt i (subInt 0 7046029254386353131);

  buildPairs :: Int -> Int -> Int -> Int -> [] ((,) Int Int);
  buildPairs dense count start stop =
    if ltInt stop start then []
    else (:) ((,) (keyOf dense count start) start) (buildPairs dense count (addInt start 1) stop);

  buildKeys :: Int -> Int -> Int -> Int -> [] Int;
  buildKeys dense count start stop =
    if ltInt stop start then []
    else (:) (keyOf dense count start) (buildKeys dense count (addInt start 1) stop);

  buildSortedPairs :: Int -> Int -> Int -> [] ((,) Int Int);
  buildSortedPairs base j count =
    if ltInt (subInt count 1) j then []
    else (:) ((,) (addInt j base) j) (buildSortedPairs base (addInt j 1) count);

  buildSortedKeys :: Int -> Int -> Int -> [] Int;
  buildSortedKeys base j count =
    if ltInt (subInt count 1) j then []
    else (:) (addInt j base) (buildSortedKeys base (addInt j 1) count);

  sumList :: Int -> [] Int -> Int;
  sumList acc xs = case xs of {
    [] -> acc;
    (:) v rest -> let { next = addInt acc v } in seq next (sumList next rest)
  };

  loopLookup :: Int -> Int -> Int -> IntMap Int -> Int -> Int -> Int;
  loopLookup dense count total m i acc =
    if eqInt i total then acc
    else let {
      k = keyOf dense count (remInt i (mulInt 2 count));
      v = case M.lookup k m of { Nothing -> 0; Just n -> n };
      next = addInt acc v
    } in seq next (loopLookup dense count total m (addInt i 1) next);

  loopUpdate :: Int -> Int -> Int -> Int -> IntMap Int -> IntMap Int;
  loopUpdate dense count total i m =
    if eqInt i total then m
    else let {
      k = keyOf dense count (remInt i count);
      m' = M.insert k i m
    } in seq m' (loopUpdate dense count total (addInt i 1) m');

  loopMapMerge :: Int -> Int -> Int -> IntMap Int -> IntMap Int -> Int -> Int -> Int;
  loopMapMerge dense count repeats left right i acc =
    if eqInt i repeats then acc
    else let {
      u = M.union left (M.insert (keyOf dense count (addInt (mulInt count 2) i)) 1 right);
      next = addInt acc (M.size u)
    } in seq next (loopMapMerge dense count repeats left right (addInt i 1) next);

  loopSetMerge :: Int -> Int -> Int -> IntSet -> IntSet -> Int -> Int -> Int;
  loopSetMerge dense count repeats left right i acc =
    if eqInt i repeats then acc
    else let {
      u = S.union left (S.insert (keyOf dense count (addInt (mulInt count 2) i)) right);
      next = addInt acc (S.size u)
    } in seq next (loopSetMerge dense count repeats left right (addInt i 1) next);

  loopMapSorted :: Int -> Int -> Int -> Int -> Int;
  loopMapSorted count repeats i acc =
    if eqInt i repeats then acc
    else let {
      m = M.fromDistinctAscList (buildSortedPairs (mulInt i 10000000) 0 count);
      next = addInt acc (M.size m)
    } in seq next (loopMapSorted count repeats (addInt i 1) next);

  loopSetSorted :: Int -> Int -> Int -> Int -> Int;
  loopSetSorted count repeats i acc =
    if eqInt i repeats then acc
    else let {
      s = S.fromDistinctAscList (buildSortedKeys (mulInt i 10000000) 0 count);
      next = addInt acc (S.size s)
    } in seq next (loopSetSorted count repeats (addInt i 1) next);

  main :: IO ();
  main = do {
    mode <- getArg 0;
    shape <- getArg 1;
    rawSize <- getArg 2;
    rawRepeats <- getArg 3;
    let {
      dense = if eqString shape "dense" then 1 else 0;
      count = readInt rawSize;
      repeats = readInt rawRepeats;
      half = quotInt count 2
    };
    if eqString mode "lookup" then
      let { left = M.fromList (buildPairs dense count 0 (subInt count 1)) }
      in printInt (loopLookup dense count (mulInt count repeats) left 0 0)
    else if eqString mode "update" then
      let {
        left = M.fromList (buildPairs dense count 0 (subInt count 1));
        changed = loopUpdate dense count (mulInt count repeats) 0 left
      } in printInt (addInt (M.size changed) (sumList 0 (M.elems changed)))
    else if eqString mode "map-merge" then
      let {
        left = M.fromList (buildPairs dense count 0 (subInt count 1));
        right = M.fromList (buildPairs dense count half (subInt (addInt count half) 1))
      } in printInt (loopMapMerge dense count repeats left right 0 0)
    else if eqString mode "set-merge" then
      let {
        leftSet = S.fromList (buildKeys dense count 0 (subInt count 1));
        rightSet = S.fromList (buildKeys dense count half (subInt (addInt count half) 1))
      } in printInt (loopSetMerge dense count repeats leftSet rightSet 0 0)
    else if eqString mode "map-sorted" then
      printInt (loopMapSorted count repeats 0 0)
    else if eqString mode "set-sorted" then
      printInt (loopSetSorted count repeats 0 0)
    else panic "unknown patricia mode"
  }
}
"""


def patricia_oracle(mode: str, shape: str, count: int, repeats: int) -> str:
    dense = 1 if shape == "dense" else 0

    def key_of(i):
        if dense == 1:
            return s64(i - (count // 2))
        return s64(i * (-7046029254386353131))

    half = count // 2
    if mode == "lookup":
        left = {key_of(i): i for i in range(count)}
        acc = 0
        for i in range(count * repeats):
            acc = s64(acc + left.get(key_of(i % (2 * count)), 0))
        return f"{acc}\n"
    if mode == "update":
        left = {key_of(i): i for i in range(count)}
        for i in range(count * repeats):
            left[key_of(i % count)] = i
        res = s64(len(left) + sum(left.values()))
        return f"{res}\n"
    if mode == "map-merge":
        left = {key_of(i): i for i in range(count)}
        right = {key_of(i): i for i in range(half, count + half)}
        acc = 0
        for i in range(repeats):
            u = set(left.keys()) | set(right.keys()) | {key_of(2 * count + i)}
            acc = s64(acc + len(u))
        return f"{acc}\n"
    if mode == "set-merge":
        left = {key_of(i) for i in range(count)}
        right = {key_of(i) for i in range(half, count + half)}
        acc = 0
        for i in range(repeats):
            u = left | right | {key_of(2 * count + i)}
            acc = s64(acc + len(u))
        return f"{acc}\n"
    if mode in ("map-sorted", "set-sorted"):
        return f"{s64(count * repeats)}\n"
    raise ValueError(f"Unknown patricia mode: {mode}")


def wrap_compiler_shape_source(generate_mod, family: str, size: int, out_dir: Path) -> dict:
    """Generate a wrapped runtime-scalable version of a `compiler-shapes` cell."""
    cells = generate_mod.generate_cells(out_dir / "orig", [(family, size)])
    cell = cells[0]
    src_path = Path(cell["source"])
    orig_src = src_path.read_text()

    if family == "state_updates":
        marker = "\nmain :: IO ();\nmain = ioBind (getArg 0) (\\text -> ioBind (entry (readInt text)) printInt)\n}\n"
        if not orig_src.endswith(marker):
            raise ValueError(f"Unexpected state_updates tail: {orig_src[-160:]!r}")
        wrapped_src = orig_src[:-len(marker)] + REPEAT_IO
    elif family == "wide_case":
        marker = "\nmain :: IO ();\n"
        idx = orig_src.rfind(marker)
        if idx <= 0:
            raise ValueError("Unexpected wide_case tail")
        wrapped_src = orig_src[:idx] + REPEAT_PURE
    else:
        if not orig_src.endswith(generate_mod.MAIN):
            raise ValueError(f"{family} does not end with generate.MAIN")
        wrapped_src = orig_src[:-len(generate_mod.MAIN)] + REPEAT_PURE

    wrapped_main = Path(out_dir) / "Main.hs"
    wrapped_main.parent.mkdir(parents=True, exist_ok=True)
    wrapped_main.write_text(wrapped_src)
    deps = cell.get("dependencies", [cell["dependency"]] if "dependency" in cell else [])
    norm_deps = []
    for d in deps:
        nd = {"module": d["module"], "source": Path(d["source"])}
        if "imports" in d:
            nd["imports"] = list(d["imports"])
        norm_deps.append(nd)
    return {
        "family": family,
        "size": size,
        "compile_route": "multi-crate-fused-ir" if norm_deps else "single-crate-checked",
        "main_source": wrapped_main,
        "dependencies": norm_deps,
    }


def compiler_shape_oracle(generate_mod, family: str, size: int, iters: int, seed: int) -> str:
    table = {arg: s64(generate_mod.expected(family, size, arg)) for arg in range(-8, 24)}
    acc = 0
    m64 = (1 << 64) - 1
    s63 = 1 << 63
    for n in range(iters, 0, -1):
        arg = (((n + seed) ^ (acc & 31)) % 32) - 8
        u = (acc + table[arg] + s63) & m64
        acc = u - s63
    return f"{acc}\n"


NATIVE_STACK_MODES = (
    ("mapM_", 200_000), ("discard", 200_000), ("either", 200_000),
    ("st", 200_000), ("io", 200_000), ("st-bind", 200_000), ("io-bind", 200_000),
    ("fold", 200_000), ("non-tail", 100_000), ("mutual", 500_000),
    ("custom", 100_000), ("dynamic", 100_000), ("escape", 100_000),
    ("poly", 100_000), ("unused", 100_000),
)

NATIVE_STACK_EXPECTED_DEFAULT_OVERFLOW = frozenset({"custom", "dynamic", "escape", "poly"})

PATRICIA_CASES = (
    ("lookup", "dense", 1024, 200),
    ("lookup", "sparse", 1024, 200),
    ("update", "dense", 1024, 100),
    ("update", "sparse", 1024, 100),
    ("map-merge", "dense", 1024, 100),
    ("map-merge", "sparse", 1024, 100),
    ("set-merge", "dense", 1024, 100),
    ("map-sorted", "dense", 1024, 100),
    ("set-sorted", "dense", 1024, 100),
)


def calibrate_lane_iters(
    binary: Path,
    seed: int,
    env: dict,
    pin_cpu: int,
    target_s: float = 0.08,
    min_s: float = 0.035,
    min_iters: int = 200,
    max_iters: int = 50_000_000,
) -> dict:
    """Independently calibrate one lane's N2 iteration count so measured wall_s >= min_s (Blocker 3)."""
    r0 = run_pinned_once(binary, ["0", str(seed)], env, pin_cpu, timeout=15.0)
    floor_s = r0["wall_s"] if r0["status"] == "ok" else 0.003
    iters = max(min_iters, 500)
    last_wall = floor_s
    for _ in range(6):
        r = run_pinned_once(binary, [str(iters), str(seed)], env, pin_cpu, timeout=20.0)
        if r["status"] != "ok":
            return {"iters": iters, "status": r["status"], "measured_wall_s": r["wall_s"]}
        last_wall = r["wall_s"]
        net_s = max(1e-6, last_wall - floor_s)
        if last_wall >= min_s and net_s >= 0.025:
            # Fine-scale to target_s without exceeding 1.0s
            scaled = int(iters * min(4.0, max(1.0, target_s / net_s)))
            iters = max(iters, min(max_iters, scaled))
            return {"iters": iters, "status": "ok", "measured_wall_s": last_wall}
        if iters >= max_iters:
            return {"iters": max_iters, "status": "hit_max_iters", "measured_wall_s": last_wall}
        # Scale up cleanly toward target_s (cap 10x jump per step to avoid runaway)
        factor = min(10.0, max(4.0, target_s / net_s))
        iters = min(max_iters, max(iters * 2, int(iters * factor)))
    return {"iters": iters, "status": "ok" if last_wall >= min_s else "below_min_s", "measured_wall_s": last_wall}


def calibrate_iters(
    ghc_bin: Path,
    mlf_bin: Path,
    seed: int,
    env: dict,
    pin_cpu: int,
    target_slow_s: float = 0.25,
    min_iters: int = 200,
    max_iters: int = 500_000,
) -> int:
    """Select a shared iteration count for paired mode so the slower lane runs ~target_slow_s."""
    probe_iters = 500
    r_g = run_pinned_once(ghc_bin, [str(probe_iters), str(seed)], env, pin_cpu, timeout=15.0)
    r_m = run_pinned_once(mlf_bin, [str(probe_iters), str(seed)], env, pin_cpu, timeout=15.0)
    if r_g["status"] != "ok" or r_m["status"] != "ok":
        return probe_iters
    per_m = max(1e-7, (r_m["wall_s"] - 0.003) / probe_iters)
    per_g = max(1e-7, (r_g["wall_s"] - 0.003) / probe_iters)
    est = int(target_slow_s / max(per_m, per_g))
    if est * min(per_m, per_g) < 0.015:
        est = min(int(1.2 / max(per_m, per_g)), int(0.02 / min(per_m, per_g)))
    return max(min_iters, min(max_iters, est))


def run_existing_shapes(
    mlf_root: Path,
    setup_prod: dict,
    target_flags: list,
    trace_obj: Path,
    out_dir: Path,
    pin_cpu: int,
    parent_cpu: int = None,
    compile_workers: int = 6,
    blocks: int = 2,
    cs_size: int = 16,
    families_arg: str = "default",
    skip_compiler_shapes: bool = False,
    skip_native_stack: bool = False,
    skip_patricia: bool = False,
    slope_mode: bool = False,
    run_diag: bool = True,
    on_update=None,
) -> list:
    """Compile and measure existing repo program shapes without ever dropping requested rows (Blocker 4)."""
    sys.path.insert(0, str(mlf_root / "tools/performance/compiler-shapes"))
    import generate as cs_generate
    sys.path.insert(0, str(mlf_root / "tools/performance/native-stack"))
    import iteration as ns_iteration

    env = build_runtime_env(setup_prod)

    # Pre-register EVERY requested cell up front so compile/runtime errors NEVER silently drop rows!
    results = []
    idx_by_id = {}

    def register(case_id: str, group: str, family: str, route: str, extra: dict = None):
        row = {
            "case_id": case_id,
            "group": group,
            "family": family,
            "compile_route": route,
            "status": "not_executed",
        }
        if extra:
            row.update(extra)
        idx_by_id[case_id] = len(results)
        results.append(row)

    def set_result(case_id: str, row: dict):
        results[idx_by_id[case_id]] = row
        if on_update:
            on_update(results)

    cs_families = []
    if not skip_compiler_shapes:
        matrix = json.loads((mlf_root / "tools/performance/compiler-shapes/matrix.json").read_text())
        if not families_arg or families_arg == "default":
            cs_families = list(DEFAULT_COMPILER_SHAPES)
        elif families_arg == "all":
            cs_families = [f for f in sorted(matrix["families"]) if f != "baseline"]
        else:
            cs_families = [x.strip() for x in families_arg.split(",") if x.strip()]
        for fam in cs_families:
            register(f"cs/{fam}/n{cs_size}", "compiler-shapes", fam, "single-crate-checked", {"size": cs_size})

    if not skip_native_stack:
        for mode, n in NATIVE_STACK_MODES:
            register(
                f"ns/Iteration/{mode}/n{n}", "native-stack", f"Iteration/{mode}",
                "whole-program-module-emit-llvm-gc",
                {"expected_default_stack_overflow": mode in NATIVE_STACK_EXPECTED_DEFAULT_OVERFLOW},
            )
        register("ns/FoldM/n200000", "native-stack", "FoldM", "whole-program-module-emit-llvm-gc", {"expected_default_stack_overflow": False})

    if not skip_patricia:
        for mode, shape, count, repeats in PATRICIA_CASES:
            register(f"patricia/{mode}/{shape}/n{count}x{repeats}", "patricia", f"{mode}/{shape}", "whole-program-module-emit-llvm-gc")

    if on_update:
        on_update(results)

    # 1. compiler-shapes
    if not skip_compiler_shapes:
        cs_specs = []
        for fam in cs_families:
            cdir = out_dir / "compiler-shapes" / f"{fam}-n{cs_size}"
            cdir.mkdir(parents=True, exist_ok=True)
            spec = wrap_compiler_shape_source(cs_generate, fam, cs_size, cdir)
            spec["out_dir"] = cdir
            spec["case_id"] = f"cs/{fam}/n{cs_size}"
            results[idx_by_id[spec["case_id"]]]["compile_route"] = spec["compile_route"]
            cs_specs.append(spec)

        compiled = {}
        with concurrent.futures.ThreadPoolExecutor(max_workers=compile_workers) as pool:
            futs = {
                pool.submit(
                    compile_single_or_fused,
                    spec["case_id"],
                    spec["main_source"],
                    spec["dependencies"],
                    setup_prod,
                    target_flags,
                    trace_obj,
                    spec["out_dir"],
                ): spec
                for spec in cs_specs
            }
            for fut in concurrent.futures.as_completed(futs):
                spec = futs[fut]
                compiled[spec["case_id"]] = fut.result()

        seed = 13
        with pin_driver_cpu(parent_cpu):
            for spec in cs_specs:
                cid = spec["case_id"]
                comp = compiled[cid]
                if not (comp["ghc"]["ok"] and comp["mlf"]["ok"]):
                    set_result(cid, {
                        "case_id": cid,
                        "group": "compiler-shapes",
                        "family": spec["family"],
                        "size": spec["size"],
                        "compile_route": comp["compile_route"],
                        "status": "compile_failed",
                        "compile": comp,
                    })
                    continue

                if slope_mode:
                    # Independent per-lane calibration so fast GHC reaches N2 >= 35ms (Blocker 3)
                    g_cal = calibrate_lane_iters(Path(comp["ghc"]["binary"]), seed, env, pin_cpu, target_s=0.08, min_s=0.035)
                    m_cal = calibrate_lane_iters(Path(comp["mlf"]["binary"]), seed, env, pin_cpu, target_s=0.20, min_s=0.035, max_iters=5_000_000)
                    g_ns = [0, max(100, g_cal["iters"] // 4), g_cal["iters"]]
                    m_ns = [0, max(100, m_cal["iters"] // 4), m_cal["iters"]]
                    scale_specs = [
                        {
                            "scale": f"pt{i}",
                            "ghc_n": gn,
                            "mlf_n": mn,
                            "ghc_args": [str(gn), str(seed)],
                            "mlf_args": [str(mn), str(seed)],
                            "ghc_expected": compiler_shape_oracle(cs_generate, spec["family"], spec["size"], gn, seed),
                            "mlf_expected": compiler_shape_oracle(cs_generate, spec["family"], spec["size"], mn, seed),
                            "args": [str(mn), str(seed)],
                            "expected": compiler_shape_oracle(cs_generate, spec["family"], spec["size"], mn, seed),
                            "slope_fixed_params": {"family": spec["family"], "size": spec["size"], "seed": seed},
                        }
                        for i, (gn, mn) in enumerate(zip(g_ns, m_ns))
                    ]
                    cal_meta = {"ghc": g_cal, "mlf": m_cal}
                else:
                    iters = calibrate_iters(Path(comp["ghc"]["binary"]), Path(comp["mlf"]["binary"]), seed, env, pin_cpu)
                    scale_specs = [
                        {
                            "scale": f"n{nv}",
                            "n": nv,
                            "args": [str(nv), str(seed)],
                            "expected": compiler_shape_oracle(cs_generate, spec["family"], spec["size"], nv, seed),
                            "slope_fixed_params": {"family": spec["family"], "size": spec["size"], "seed": seed},
                        }
                        for nv in (0, iters)
                    ]
                    cal_meta = {"shared_iters": iters}

                m = measure_probe_interleaved(
                    cid, comp["compile_route"],
                    Path(comp["ghc"]["binary"]), Path(comp["mlf"]["binary"]),
                    Path(comp["mlf"]["traced_binary"]) if comp["mlf"].get("traced_binary") else None,
                    scale_specs, setup_prod, pin_cpu=pin_cpu, blocks=blocks, timeout=60.0,
                    run_diag=run_diag, diag_dir=spec["out_dir"] / "diag",
                    link_cmd=comp["mlf"].get("link_cmd"),
                    traced_link_cmd=comp["mlf"].get("traced_link_cmd"),
                )
                m["group"] = "compiler-shapes"
                m["family"] = spec["family"]
                m["size"] = spec["size"]
                m["calibration"] = cal_meta
                m["compile"] = comp
                set_result(cid, m)

    # 2. native-stack (ALL 16 cases always recorded even on compile failure!)
    if not skip_native_stack:
        foundation_dir = mlf_root / "libraries/mlf-foundation"
        iter_comp = compile_single_or_fused(
            "native-stack/Iteration", mlf_root / "tests/fixtures/native-stack/Iteration.hs", [],
            setup_prod, target_flags, trace_obj, out_dir / "native-stack/Iteration",
            extra_include_dirs=[foundation_dir], whole_program_module_mode=True,
        )
        foldm_comp = compile_single_or_fused(
            "native-stack/FoldM", mlf_root / "tests/fixtures/native-stack/FoldM.hs", [],
            setup_prod, target_flags, trace_obj, out_dir / "native-stack/FoldM",
            extra_include_dirs=[foundation_dir], whole_program_module_mode=True,
        )
        with pin_driver_cpu(parent_cpu):
            for mode, n in NATIVE_STACK_MODES:
                cid = f"ns/Iteration/{mode}/n{n}"
                exp_ovf = mode in NATIVE_STACK_EXPECTED_DEFAULT_OVERFLOW
                if not (iter_comp["ghc"]["ok"] and iter_comp["mlf"]["ok"]):
                    set_result(cid, {
                        "case_id": cid, "group": "native-stack", "family": f"Iteration/{mode}",
                        "compile_route": "whole-program-module-emit-llvm-gc",
                        "expected_default_stack_overflow": exp_ovf,
                        "status": "compile_failed", "compile": iter_comp,
                    })
                    continue
                exp_exit, exp_out, _ = ns_iteration.expected(mode, n)
                scale_specs = [{"scale": f"n{n}", "n": n, "args": [mode, str(n)], "expected": exp_out, "expected_exit": exp_exit, "slope_eligible": False}]
                m = measure_probe_interleaved(
                    cid, "whole-program-module-emit-llvm-gc",
                    Path(iter_comp["ghc"]["binary"]), Path(iter_comp["mlf"]["binary"]),
                    Path(iter_comp["mlf"]["traced_binary"]) if iter_comp["mlf"].get("traced_binary") else None,
                    scale_specs, setup_prod, pin_cpu=pin_cpu, blocks=blocks, timeout=45.0,
                    run_diag=run_diag, diag_dir=out_dir / "native-stack/diag" / mode,
                    link_cmd=iter_comp["mlf"].get("link_cmd"),
                    traced_link_cmd=iter_comp["mlf"].get("traced_link_cmd"),
                )
                m["group"] = "native-stack"
                m["family"] = f"Iteration/{mode}"
                m["expected_default_stack_overflow"] = exp_ovf
                set_result(cid, m)

            foldm_n = 200_000
            foldm_cid = f"ns/FoldM/n{foldm_n}"
            if not (foldm_comp["ghc"]["ok"] and foldm_comp["mlf"]["ok"]):
                set_result(foldm_cid, {
                    "case_id": foldm_cid, "group": "native-stack", "family": "FoldM",
                    "compile_route": "whole-program-module-emit-llvm-gc",
                    "expected_default_stack_overflow": False,
                    "status": "compile_failed", "compile": foldm_comp,
                })
            else:
                scale_specs = [{"scale": f"n{foldm_n}", "n": foldm_n, "args": [str(foldm_n)], "expected": f"{foldm_n}\n", "slope_eligible": False}]
                m = measure_probe_interleaved(
                    foldm_cid, "whole-program-module-emit-llvm-gc",
                    Path(foldm_comp["ghc"]["binary"]), Path(foldm_comp["mlf"]["binary"]),
                    Path(foldm_comp["mlf"]["traced_binary"]) if foldm_comp["mlf"].get("traced_binary") else None,
                    scale_specs, setup_prod, pin_cpu=pin_cpu, blocks=blocks, timeout=45.0,
                    run_diag=run_diag, diag_dir=out_dir / "native-stack/diag/FoldM",
                    link_cmd=foldm_comp["mlf"].get("link_cmd"),
                    traced_link_cmd=foldm_comp["mlf"].get("traced_link_cmd"),
                )
                m["group"] = "native-stack"
                m["family"] = "FoldM"
                m["expected_default_stack_overflow"] = False
                set_result(foldm_cid, m)

    # 3. patricia (ALL 9 cases always recorded even on compile failure!)
    if not skip_patricia:
        foundation_dir = mlf_root / "libraries/mlf-foundation"
        pdir = out_dir / "patricia"
        pdir.mkdir(parents=True, exist_ok=True)
        psrc = pdir / "Main.hs"
        psrc.write_text(PATRICIA_SHARED_SRC)
        pcomp = compile_single_or_fused(
            "patricia/MicroShared", psrc, [], setup_prod, target_flags, trace_obj,
            pdir / "build", extra_include_dirs=[foundation_dir], whole_program_module_mode=True,
        )
        with pin_driver_cpu(parent_cpu):
            for mode, shape, count, repeats in PATRICIA_CASES:
                cid = f"patricia/{mode}/{shape}/n{count}x{repeats}"
                if not (pcomp["ghc"]["ok"] and pcomp["mlf"]["ok"]):
                    set_result(cid, {
                        "case_id": cid, "group": "patricia", "family": f"{mode}/{shape}",
                        "compile_route": "whole-program-module-emit-llvm-gc",
                        "status": "compile_failed", "compile": pcomp,
                    })
                    continue
                exp = patricia_oracle(mode, shape, count, repeats)
                scale_specs = [{"scale": f"n{count}x{repeats}", "n": repeats, "args": [mode, shape, str(count), str(repeats)], "expected": exp, "slope_eligible": False}]
                m = measure_probe_interleaved(
                    cid, "whole-program-module-emit-llvm-gc",
                    Path(pcomp["ghc"]["binary"]), Path(pcomp["mlf"]["binary"]),
                    Path(pcomp["mlf"]["traced_binary"]) if pcomp["mlf"].get("traced_binary") else None,
                    scale_specs, setup_prod, pin_cpu=pin_cpu, blocks=blocks, timeout=45.0,
                    run_diag=run_diag, diag_dir=pdir / "diag" / f"{mode}_{shape}",
                    link_cmd=pcomp["mlf"].get("link_cmd"),
                    traced_link_cmd=pcomp["mlf"].get("traced_link_cmd"),
                )
                m["group"] = "patricia"
                m["family"] = f"{mode}/{shape}"
                set_result(cid, m)

    return results
