#!/usr/bin/env python3
"""Command-line entry point for tools/performance/runtime-quality (Issue #114).

Subcommands:
  list       List all 4 compile routes, 12-family runtime probes, and cross-crate matrix layers.
  probes     Compile and run selected/all 12-family runtime-quality probes (paired or slopes mode).
  xc-matrix  Run strictly matched 3-column cross-crate comparison:
               single-crate-checked vs multi-crate-fused-ir vs multi-crate-per-crate-native.
  existing   Compile and run existing repo program shapes (compiler-shapes, native-stack, patricia).

Exit codes:
  0  All requested cells passed (or hit only declared expected default-8m stack overflow with passing 512m diagnostic).
  1  At least one unexpected failure (compile failure, native provider fallback, oracle mismatch, env error, or missing cell).
     Complete JSON is ALWAYS flushed to disk before exiting non-zero.
  2  Invalid CLI arguments or unavailable requested CPU/policy.
"""

import argparse
import concurrent.futures
import json
import os
import subprocess
import sys
import time
import uuid
from pathlib import Path

HERE = Path(__file__).resolve().parent
if str(HERE) not in sys.path:
    sys.path.insert(0, str(HERE))

from existing_shapes import (
    DEFAULT_COMPILER_SHAPES,
    NATIVE_STACK_EXPECTED_DEFAULT_OVERFLOW,
    NATIVE_STACK_MODES,
    PATRICIA_CASES,
    run_existing_shapes,
)
from probes import (
    RETAINED_DEFAULT_K,
    RETAINED_DEFAULT_ROUNDS,
    build_probe_specs,
    build_xc_matrix_specs,
    list_probe_metadata,
    list_xc_matrix_layers,
)
from runner import (
    COMPILE_ROUTES,
    SCHEMA_VERSION,
    collect_provenance,
    compile_per_crate_native,
    compile_single_or_fused,
    compile_trace_object,
    ensure_build_runner,
    get_allowed_cpus,
    get_native_target_flags,
    measure_probe_interleaved,
    pick_quiet_cpu,
    pin_driver_cpu,
    read_smt_siblings,
)

XC_EXPECTED_DEFAULT_STACK_OVERFLOW = {
    ("11_xc_L2_monad_either", "multi_crate_per_crate_native"): frozenset({"ok_1M", "fault_mid"}),
}


def _new_run_id() -> str:
    return f"{time.strftime('%Y%m%dT%H%M%SZ', time.gmtime())}-{os.getpid()}-{uuid.uuid4().hex[:8]}"


def _atomic_write_json(path: Path, doc: dict) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    tmp = path.parent / f".{path.name}.tmp.{os.getpid()}.{uuid.uuid4().hex[:6]}"
    tmp.write_text(json.dumps(doc, indent=2) + "\n")
    os.replace(tmp, path)


def _request_metadata(args) -> dict:
    meta = {
        "command": getattr(args, "command", None),
        "setup_prod": str(args.setup_prod) if getattr(args, "setup_prod", None) is not None else None,
        "out": str(args.out) if getattr(args, "out", None) is not None else None,
        "blocks": getattr(args, "blocks", None),
        "pin_cpu": getattr(args, "pin_cpu", None),
        "cpu_policy": getattr(args, "cpu_policy", None),
        "auto_quiet_ccd1": getattr(args, "auto_quiet_ccd1", False),
        "parent_cpu": getattr(args, "parent_cpu", None),
        "no_diagnostics": getattr(args, "no_diagnostics", False),
    }
    for opt in ("mode", "filter", "families", "cs_size", "skip_compiler_shapes", "skip_native_stack", "skip_patricia", "slopes"):
        if hasattr(args, opt):
            meta[opt] = getattr(args, opt)
    return meta


def _write_preflight_report(
    report_path: Path,
    suite: str,
    run_id: str,
    status: str,
    args,
    error: str = None,
    total_requested: int = 0,
    not_executed: int = 0,
    extra: dict = None,
) -> dict:
    preflight_errors = 1 if status == "preflight_failed" else 0
    doc = {
        "schema": SCHEMA_VERSION,
        "suite": suite,
        "run_id": run_id,
        "status": status,
        "preflight_error": error,
        "command": getattr(args, "command", None),
        "request": _request_metadata(args),
        "compile_routes": list(COMPILE_ROUTES),
        "summary": {
            "total_requested": total_requested,
            "passed": 0,
            "expected_default_stack_failure": 0,
            "unexpected_failure": preflight_errors,
            "not_executed": not_executed,
            "preflight_errors": preflight_errors,
            "diagnostics_all_complete": False,
        },
    }
    if extra:
        doc.update(extra)
    _atomic_write_json(report_path, doc)
    return doc


def _default_mlf_root() -> Path:
    return HERE.parents[2]


def _resolve_pin_and_parent(args) -> tuple:
    """Resolve real allowed physical pin CPU and optional parent CPU using affinity + sysfs SMT topology (Blocker 5)."""
    allowed = get_allowed_cpus()
    policy = "ccd1" if args.auto_quiet_ccd1 else args.cpu_policy
    parent_cpu = args.parent_cpu

    if args.pin_cpu is not None:
        if args.pin_cpu not in allowed:
            raise ValueError(f"--pin-cpu {args.pin_cpu} is not in allowed CPU affinity {allowed}")
        pin_cpu = args.pin_cpu
        sel_info = {
            "cpu": pin_cpu,
            "policy": "explicit",
            "allowed_cpus": allowed,
            "topology": read_smt_siblings(pin_cpu),
            "selection_status": "explicit",
        }
    else:
        excl = (parent_cpu,) if parent_cpu is not None else ((15,) if (policy == "ccd1" and 15 in allowed) else ())
        sel_info = pick_quiet_cpu(policy=policy, allowed_cpus=allowed, exclude=excl)
        pin_cpu = sel_info["cpu"]
        if parent_cpu is None and policy == "ccd1" and 15 in allowed and 15 != pin_cpu:
            parent_cpu = 15

    if parent_cpu is not None:
        if parent_cpu not in allowed:
            raise ValueError(f"--parent-cpu {parent_cpu} is not in allowed CPU affinity {allowed}")
    return pin_cpu, parent_cpu, sel_info


def _classify_cell_outcome(
    row: dict,
    expected_default_stack_overflow: bool = False,
    expected_default_stack_scales=None,
) -> str:
    """Strictly classify one cell's outcome across EVERY default_8m scale and diagnostic_512m scale.

    An expected default-8m SIGSEGV on one input MUST NEVER mask a stdout_mismatch, exit(139),
    other signal, GHC error, or diagnostic_512m failure on any input of the same cell.
    """
    st = row.get("status")
    if st == "not_executed":
        return "not_executed"

    d8 = row.get("default_8m")
    if isinstance(d8, dict):
        scales_8 = d8.get("scales") or {}
        failed_cells = d8.get("failed_cells") or []
        all_scales_ok = bool(scales_8) and all(
            (sc.get("ghc_status") == "ok" and sc.get("mlf_status") == "ok")
            for sc in scales_8.values()
        )
        if st == "ok" and not failed_cells and all_scales_ok:
            return "passed"

        if not expected_default_stack_overflow or not failed_cells:
            return "unexpected_failure"

        # Verify EVERY failing (lane, scale) in scales_8 is represented in failed_cells
        fc_keys = {(fc.get("lane"), fc.get("scale")) for fc in failed_cells}
        for lbl, sc in scales_8.items():
            for lane in ("ghc", "mlf"):
                if sc.get(f"{lane}_status") != "ok" and (lane, lbl) not in fc_keys:
                    return "unexpected_failure"

        # Verify EVERY failed cell is an exempted MLF real-signal SIGSEGV (-11)
        for fc in failed_cells:
            if fc.get("lane") != "mlf":
                return "unexpected_failure"
            if expected_default_stack_scales is not None and fc.get("scale") not in expected_default_stack_scales:
                return "unexpected_failure"
            is_real_sigsegv = (
                fc.get("failure_kind") == "sigsegv_signal"
                or (fc.get("terminated_by_signal") is True and fc.get("signal_num") == 11)
            )
            if not is_real_sigsegv:
                return "unexpected_failure"

        # Verify diagnostic_512m passed cleanly on EVERY scale (zero failed_cells, both lanes ok)
        d512 = row.get("diagnostic_512m") or {}
        if d512.get("status") != "ok" or d512.get("failed_cells"):
            return "unexpected_failure"
        scales_512 = d512.get("scales") or {}
        for lbl in scales_8:
            sc512 = scales_512.get(lbl) or {}
            if sc512.get("ghc_status") != "ok" or sc512.get("mlf_status") != "ok":
                return "unexpected_failure"
        return "expected_default_stack_failure"

    if st == "ok":
        return "passed"
    return "unexpected_failure"


def _summarize_outcomes(outcomes: list, diag_complete_flags: list) -> dict:
    return {
        "total_requested": len(outcomes),
        "passed": sum(1 for o in outcomes if o == "passed"),
        "expected_default_stack_failure": sum(1 for o in outcomes if o == "expected_default_stack_failure"),
        "unexpected_failure": sum(1 for o in outcomes if o == "unexpected_failure"),
        "not_executed": sum(1 for o in outcomes if o == "not_executed"),
        "diagnostics_all_complete": bool(diag_complete_flags) and all(diag_complete_flags),
    }


def _add_common_exec_args(sub):
    sub.add_argument("--mlf-root", type=Path, default=_default_mlf_root(), help="Path to MLF repository root")
    sub.add_argument("--setup-prod", type=Path, required=True, help="Path to compiler-shapes setup.json (production toolchain)")
    sub.add_argument("--out", type=Path, required=True, help="Output directory for builds, diagnostics, and results.json")
    sub.add_argument("--blocks", type=int, default=2, help="Number of forward+reverse counterbalanced blocks (default: 2)")
    sub.add_argument("--compile-workers", type=int, default=6, help="Parallel compile workers (default: 6)")
    sub.add_argument("--pin-cpu", type=int, default=None, help="Explicit allowed CPU core to pin timed binaries to (default: auto-select from affinity)")
    sub.add_argument("--cpu-policy", choices=("auto", "ccd1"), default="auto", help="CPU auto-selection policy when --pin-cpu is omitted (default: auto)")
    sub.add_argument("--auto-quiet-ccd1", action="store_true", help="Alias for --cpu-policy ccd1 (select quietest allowed core in 8..14)")
    sub.add_argument("--parent-cpu", type=int, default=None, help="Optional allowed CPU core to pin the Python driver to during timing")
    sub.add_argument("--no-diagnostics", action="store_true", help="Skip separate untimed GHC +RTS -s and MLF trace_native_allocations replays")


def cmd_list(_args) -> int:
    print(f"Schema: {SCHEMA_VERSION}")
    print("Compile routes (never pooled):")
    for r in COMPILE_ROUTES:
        print(f"  - {r}")
    meta = list_probe_metadata()
    print(f"\n12-family runtime-quality probes ({len(meta)} probes):")
    for m in meta:
        route_hint = "multi-crate-fused-ir" if m["multi_crate"] else "single-crate-checked"
        print(f"  {m['id']:30s}  [{m['family']:18s}]  ({route_hint})  {m['note']}")
    print(f"\nFamily 10 default retained config: k={RETAINED_DEFAULT_K}, rounds={list(RETAINED_DEFAULT_ROUNDS)}")
    print("\nStrictly matched 3-column cross-crate matrix layers:")
    for lid in list_xc_matrix_layers():
        print(f"  - {lid}")
    return 0


def cmd_probes(args) -> int:
    mlf_root = args.mlf_root.resolve()
    out = args.out.resolve()
    out.mkdir(parents=True, exist_ok=True)
    report_path = out / "results.json"
    run_id = _new_run_id()

    # Overwrite any stale report immediately before any external preflight command runs (Blocker 4)
    _write_preflight_report(report_path, "12-family-probes", run_id, "preflight_running", args, extra={"mode": args.mode, "results": []})

    results = []
    try:
        filters = [k.strip() for k in args.filter.split(",") if k.strip()] if args.filter else None
        specs = build_probe_specs(out / "sources", filters=filters, mode=args.mode)
        if not specs:
            msg = f"No probes matched filter={args.filter!r}"
            _write_preflight_report(report_path, "12-family-probes", run_id, "preflight_failed", args, error=msg, extra={"mode": args.mode, "results": []})
            print(msg, file=sys.stderr)
            return 2
        # Pre-register EVERY requested probe BEFORE reading setup or invoking external preflight tools!
        results = [
            {
                "case_id": s["id"],
                "family": s["family"],
                "variant": s["variant"],
                "compile_route": "multi-crate-fused-ir" if s["multi_crate"] else "single-crate-checked",
                "status": "not_executed",
                "outcome": "not_executed",
                "note": s["note"],
            }
            for s in specs
        ]
        _write_preflight_report(
            report_path, "12-family-probes", run_id, "preflight_running", args,
            total_requested=len(results), not_executed=len(results),
            extra={"mode": args.mode, "results": results},
        )
        setup_prod = json.loads(args.setup_prod.resolve().read_text())
        pin_cpu, parent_cpu, cpu_sel = _resolve_pin_and_parent(args)
        target_flags = get_native_target_flags(setup_prod)
        trace_obj = compile_trace_object(setup_prod, mlf_root, HERE / "trace_native_allocations.c", out / "trace.o")
        provenance = collect_provenance(setup_prod, target_flags, pin_cpu, parent_cpu=parent_cpu, mlf_root=mlf_root, cpu_selection=cpu_sel)
    except ValueError as exc:
        _write_preflight_report(
            report_path, "12-family-probes", run_id, "preflight_failed", args, error=str(exc),
            total_requested=len(results), not_executed=len(results),
            extra={"mode": args.mode, "results": results},
        )
        print(f"[runtime-quality/probes] CPU/config error: {exc}", file=sys.stderr)
        return 2
    except Exception as exc:
        _write_preflight_report(
            report_path, "12-family-probes", run_id, "preflight_failed", args, error=f"{type(exc).__name__}: {exc}",
            total_requested=len(results), not_executed=len(results),
            extra={"mode": args.mode, "results": results},
        )
        print(f"[runtime-quality/probes] Preflight failed: {exc}", file=sys.stderr)
        return 1

    idx_by_id = {s["id"]: i for i, s in enumerate(specs)}

    def flush_report():
        outcomes = [r.get("outcome", _classify_cell_outcome(r)) for r in results]
        diag_flags = [r.get("diagnostics_status") == "complete" for r in results]
        report = {
            "schema": SCHEMA_VERSION,
            "suite": "12-family-probes",
            "run_id": run_id,
            "mode": args.mode,
            "provenance": provenance,
            "compile_routes": list(COMPILE_ROUTES),
            "summary": _summarize_outcomes(outcomes, diag_flags),
            "results": results,
        }
        _atomic_write_json(report_path, report)
        return report["summary"]

    flush_report()

    print(f"[runtime-quality/probes] Compiling {len(specs)} probes (mode={args.mode}, workers={args.compile_workers})...", flush=True)
    compiled = {}
    with concurrent.futures.ThreadPoolExecutor(max_workers=args.compile_workers) as pool:
        futs = {
            pool.submit(
                compile_single_or_fused,
                s["id"],
                s["main_source"],
                s["dependencies"],
                setup_prod,
                target_flags,
                trace_obj,
                out / "builds" / s["id"],
            ): s
            for s in specs
        }
        for fut in concurrent.futures.as_completed(futs):
            s = futs[fut]
            try:
                c = fut.result()
            except Exception as exc:
                c = {
                    "case_id": s["id"],
                    "compile_route": "multi-crate-fused-ir" if s["multi_crate"] else "single-crate-checked",
                    "ghc": {"ok": False, "error": f"{type(exc).__name__}: {exc}"},
                    "mlf": {"ok": False, "error": f"{type(exc).__name__}: {exc}"},
                }
            compiled[s["id"]] = c
            print(
                f"  compiled {s['id']:30s}: route={c['compile_route']} "
                f"ghc={c['ghc']['ok']} mlf={c['mlf']['ok']} gc={((c['mlf'].get('gc_linkage') or {}).get('mode'))}",
                flush=True,
            )

    sibs = provenance["sibling_cpus"]
    print(f"[runtime-quality/probes] Measuring on cpu {pin_cpu} (smt={provenance['smt_topology_status']} siblings={sibs}, blocks={args.blocks})...", flush=True)
    with pin_driver_cpu(parent_cpu):
        for s in specs:
            comp = compiled[s["id"]]
            if not (comp["ghc"]["ok"] and comp["mlf"]["ok"]):
                st = comp["mlf"].get("status") or "compile_failed"
                if st == "ok":
                    st = "compile_failed"
                row = {
                    "case_id": s["id"],
                    "family": s["family"],
                    "variant": s["variant"],
                    "compile_route": comp["compile_route"],
                    "status": st,
                    "outcome": "unexpected_failure",
                    "note": s["note"],
                    "compile": comp,
                }
                results[idx_by_id[s["id"]]] = row
                flush_report()
                continue

            m = measure_probe_interleaved(
                s["id"],
                comp["compile_route"],
                Path(comp["ghc"]["binary"]),
                Path(comp["mlf"]["binary"]),
                Path(comp["mlf"]["traced_binary"]) if comp["mlf"].get("traced_binary") else None,
                s["runs"],
                setup_prod,
                pin_cpu=pin_cpu,
                blocks=args.blocks,
                timeout=60.0,
                run_diag=not args.no_diagnostics,
                diag_dir=out / "builds" / s["id"] / "diag",
                link_cmd=comp["mlf"].get("link_cmd"),
                traced_link_cmd=comp["mlf"].get("traced_link_cmd"),
            )
            m["family"] = s["family"]
            m["variant"] = s["variant"]
            m["note"] = s["note"]
            m["outcome"] = _classify_cell_outcome(m)
            m["compile"] = comp
            results[idx_by_id[s["id"]]] = m
            flush_report()

            sl = (m["default_8m"] or {}).get("slopes") or {}
            last_scale = s["runs"][-1]["scale"]
            ls = (m["default_8m"]["scales"].get(last_scale) or {}).get("summary") or {}
            ratio_str = f"{ls['wall_ratio_mlf_over_ghc']}x" if ls.get("wall_ratio_mlf_over_ghc") is not None else "n/a"
            sl_ratio_str = f"{sl['wall_slope_ratio_mlf_over_ghc']}x" if sl.get("wall_slope_ratio_mlf_over_ghc") is not None else sl.get("status", "n/a")
            print(
                f"  TIMED {s['id']:30s} status={m['status']:10s} "
                f"[{last_scale}: ghc={ls.get('ghc_wall_median_s')}s mlf={ls.get('mlf_wall_median_s')}s ratio={ratio_str}] "
                f"[slope: {sl_ratio_str}]",
                flush=True,
            )

    summary = flush_report()
    print(f"[runtime-quality/probes] Wrote {report_path} summary={summary}", flush=True)
    return 0 if (summary["unexpected_failure"] == 0 and summary["not_executed"] == 0) else 1


def _safe_build_single_or_fused(route: str, fn, *fn_args, **fn_kwargs) -> dict:
    try:
        return fn(*fn_args, **fn_kwargs)
    except subprocess.TimeoutExpired as exc:
        return {
            "compile_route": route,
            "ghc": {"ok": False, "status": "compile_timeout", "error": str(exc)},
            "mlf": {"ok": False, "status": "compile_timeout", "error": str(exc)},
        }
    except Exception as exc:
        return {
            "compile_route": route,
            "ghc": {"ok": False, "status": "compile_exception", "error": f"{type(exc).__name__}: {exc}"},
            "mlf": {"ok": False, "status": "compile_exception", "error": f"{type(exc).__name__}: {exc}"},
        }


def _safe_build_native(fn, *fn_args, **fn_kwargs) -> dict:
    try:
        return fn(*fn_args, **fn_kwargs)
    except subprocess.TimeoutExpired as exc:
        return {
            "ok": False,
            "status": "compile_timeout",
            "compile_route": "multi-crate-per-crate-native",
            "error": f"TimeoutExpired: {exc}",
            "native_provider_verified": False,
        }
    except Exception as exc:
        return {
            "ok": False,
            "status": "compile_exception",
            "compile_route": "multi-crate-per-crate-native",
            "error": f"{type(exc).__name__}: {exc}",
            "native_provider_verified": False,
        }


def cmd_xc_matrix(args) -> int:
    mlf_root = args.mlf_root.resolve()
    out = args.out.resolve()
    out.mkdir(parents=True, exist_ok=True)
    report_path = out / "xc-matrix-results.json"
    run_id = _new_run_id()

    col_routes = (
        ("single_crate_checked", "single-crate-checked"),
        ("multi_crate_fused_ir", "multi-crate-fused-ir"),
        ("multi_crate_per_crate_native", "multi-crate-per-crate-native"),
    )

    # Overwrite any stale report immediately before any external preflight command runs (Blocker 4)
    _write_preflight_report(
        report_path, "cross-crate-3-column-matrix", run_id, "preflight_running", args,
        extra={"mode": args.mode, "compile_routes": [rt for _, rt in col_routes], "layers": []},
    )

    layers = []
    idx_by_layer = {}
    total_cells = 0
    try:
        filters = [k.strip() for k in args.filter.split(",") if k.strip()] if args.filter else None
        pairs = build_xc_matrix_specs(out / "sources", filters=filters, mode=args.mode)
        if not pairs:
            msg = f"No cross-crate layers matched filter={args.filter!r}"
            _write_preflight_report(
                report_path, "cross-crate-3-column-matrix", run_id, "preflight_failed", args, error=msg,
                extra={"mode": args.mode, "compile_routes": [rt for _, rt in col_routes], "layers": []},
            )
            print(msg, file=sys.stderr)
            return 2
        # Pre-register EVERY requested layer and column BEFORE reading setup or running flags/helper preflight!
        for pair in pairs:
            lid = pair["layer"]
            row = {"layer": lid, "scales": [r["scale"] for r in pair["xc_spec"]["runs"]]}
            for ck, rt in col_routes:
                row[ck] = {"case_id": f"{lid}/{ck}", "compile_route": rt, "status": "not_executed", "outcome": "not_executed"}
            idx_by_layer[lid] = len(layers)
            layers.append(row)
        total_cells = len(layers) * len(col_routes)
        _write_preflight_report(
            report_path, "cross-crate-3-column-matrix", run_id, "preflight_running", args,
            total_requested=total_cells, not_executed=total_cells,
            extra={"mode": args.mode, "compile_routes": [rt for _, rt in col_routes], "layers": layers},
        )

        setup_prod = json.loads(args.setup_prod.resolve().read_text())
        pin_cpu, parent_cpu, cpu_sel = _resolve_pin_and_parent(args)
        target_flags = get_native_target_flags(setup_prod)
        trace_obj = compile_trace_object(setup_prod, mlf_root, HERE / "trace_native_allocations.c", out / "trace.o")
        runner_bin = ensure_build_runner(setup_prod, mlf_root, out / "mlf-build-runner")
        provenance = collect_provenance(setup_prod, target_flags, pin_cpu, parent_cpu=parent_cpu, mlf_root=mlf_root, cpu_selection=cpu_sel)
    except ValueError as exc:
        _write_preflight_report(
            report_path, "cross-crate-3-column-matrix", run_id, "preflight_failed", args, error=str(exc),
            total_requested=total_cells, not_executed=total_cells,
            extra={"mode": args.mode, "compile_routes": [rt for _, rt in col_routes], "layers": layers},
        )
        print(f"[runtime-quality/xc-matrix] CPU/config error: {exc}", file=sys.stderr)
        return 2
    except Exception as exc:
        _write_preflight_report(
            report_path, "cross-crate-3-column-matrix", run_id, "preflight_failed", args, error=f"{type(exc).__name__}: {exc}",
            total_requested=total_cells, not_executed=total_cells,
            extra={"mode": args.mode, "compile_routes": [rt for _, rt in col_routes], "layers": layers},
        )
        print(f"[runtime-quality/xc-matrix] Preflight failed: {exc}", file=sys.stderr)
        return 1

    def flush_report():
        outcomes = []
        diag_flags = []
        for lrow in layers:
            for ck, _ in col_routes:
                cell = lrow[ck]
                exp_scales = XC_EXPECTED_DEFAULT_STACK_OVERFLOW.get((lrow["layer"], ck))
                outcomes.append(
                    cell.get(
                        "outcome",
                        _classify_cell_outcome(
                            cell,
                            expected_default_stack_overflow=exp_scales is not None,
                            expected_default_stack_scales=exp_scales,
                        ),
                    )
                )
                diag_flags.append(cell.get("diagnostics_status") == "complete")
        report = {
            "schema": SCHEMA_VERSION,
            "suite": "cross-crate-3-column-matrix",
            "run_id": run_id,
            "mode": args.mode,
            "provenance": provenance,
            "compile_routes": [rt for _, rt in col_routes],
            "summary": _summarize_outcomes(outcomes, diag_flags),
            "layers": layers,
        }
        _atomic_write_json(report_path, report)
        return report["summary"]

    flush_report()

    print(f"[runtime-quality/xc-matrix] Compiling {len(pairs)} matched 3-column layers (mode={args.mode})...", flush=True)
    built = {}
    for pair in pairs:
        lid = pair["layer"]
        sc_spec = pair["sc_spec"]
        xc_spec = pair["xc_spec"]
        sc_comp = _safe_build_single_or_fused(
            "single-crate-checked",
            compile_single_or_fused,
            sc_spec["id"], sc_spec["main_source"], [], setup_prod, target_flags, trace_obj, out / "builds" / sc_spec["id"],
        )
        fu_comp = _safe_build_single_or_fused(
            "multi-crate-fused-ir",
            compile_single_or_fused,
            xc_spec["id"], xc_spec["main_source"], xc_spec["dependencies"], setup_prod, target_flags, trace_obj, out / "builds" / f"{xc_spec['id']}_fused",
        )
        na_comp = _safe_build_native(
            compile_per_crate_native,
            xc_spec["id"], xc_spec["main_source"], xc_spec["dependencies"], setup_prod, mlf_root, runner_bin, trace_obj, out / "builds" / f"{xc_spec['id']}_native",
        )
        built[lid] = (pair, sc_comp, fu_comp, na_comp)
        print(
            f"  built {lid:24s}: "
            f"SC(ghc={sc_comp['ghc']['ok']}, mlf={sc_comp['mlf']['ok']}, gc={(sc_comp['mlf'].get('gc_linkage') or {}).get('mode')}) | "
            f"FUSED(ghc={fu_comp['ghc']['ok']}, mlf={fu_comp['mlf']['ok']}, gc={(fu_comp['mlf'].get('gc_linkage') or {}).get('mode')}) | "
            f"NATIVE(ok={na_comp.get('ok')}, verified={na_comp.get('native_provider_verified')}, gc={(na_comp.get('gc_linkage') or {}).get('mode')})",
            flush=True,
        )

    print(f"[runtime-quality/xc-matrix] Measuring on cpu {pin_cpu} (smt={provenance['smt_topology_status']}, blocks={args.blocks})...", flush=True)
    with pin_driver_cpu(parent_cpu):
        for lid, (pair, sc_comp, fu_comp, na_comp) in built.items():
            runs = pair["xc_spec"]["runs"]
            lrow = layers[idx_by_layer[lid]]

            # Column 1: single-crate-checked (guarded — never Path(None)!)
            if sc_comp["ghc"]["ok"] and sc_comp["mlf"]["ok"]:
                sc_m = measure_probe_interleaved(
                    pair["sc_spec"]["id"], "single-crate-checked",
                    Path(sc_comp["ghc"]["binary"]), Path(sc_comp["mlf"]["binary"]),
                    Path(sc_comp["mlf"]["traced_binary"]) if sc_comp["mlf"].get("traced_binary") else None,
                    runs, setup_prod, pin_cpu=pin_cpu, blocks=args.blocks, timeout=60.0,
                    run_diag=not args.no_diagnostics, diag_dir=out / "diag" / f"{lid}_sc",
                    link_cmd=sc_comp["mlf"].get("link_cmd"),
                    traced_link_cmd=sc_comp["mlf"].get("traced_link_cmd"),
                )
                sc_m["toolchain_identity"] = sc_comp.get("toolchain_identity")
                sc_m["link_cmd"] = sc_comp["mlf"].get("link_cmd")
                sc_m["traced_link_cmd"] = sc_comp["mlf"].get("traced_link_cmd")
                sc_m["outcome"] = _classify_cell_outcome(sc_m)
                lrow["single_crate_checked"] = sc_m
            else:
                st = sc_comp["mlf"].get("status") or sc_comp["ghc"].get("status") or "compile_failed"
                if st == "ok":
                    st = "compile_failed"
                lrow["single_crate_checked"] = {
                    "case_id": pair["sc_spec"]["id"],
                    "compile_route": "single-crate-checked",
                    "status": st,
                    "outcome": "unexpected_failure",
                    "toolchain_identity": sc_comp.get("toolchain_identity"),
                    "compile": sc_comp,
                }
            flush_report()

            # Column 2: multi-crate-fused-ir
            if fu_comp["ghc"]["ok"] and fu_comp["mlf"]["ok"]:
                fu_m = measure_probe_interleaved(
                    f"{lid}__fused", "multi-crate-fused-ir",
                    Path(fu_comp["ghc"]["binary"]), Path(fu_comp["mlf"]["binary"]),
                    Path(fu_comp["mlf"]["traced_binary"]) if fu_comp["mlf"].get("traced_binary") else None,
                    runs, setup_prod, pin_cpu=pin_cpu, blocks=args.blocks, timeout=60.0,
                    run_diag=not args.no_diagnostics, diag_dir=out / "diag" / f"{lid}_fused",
                    link_cmd=fu_comp["mlf"].get("link_cmd"),
                    traced_link_cmd=fu_comp["mlf"].get("traced_link_cmd"),
                )
                fu_m["toolchain_identity"] = fu_comp.get("toolchain_identity")
                fu_m["link_cmd"] = fu_comp["mlf"].get("link_cmd")
                fu_m["traced_link_cmd"] = fu_comp["mlf"].get("traced_link_cmd")
                fu_m["outcome"] = _classify_cell_outcome(fu_m)
                lrow["multi_crate_fused_ir"] = fu_m
            else:
                st = fu_comp["mlf"].get("status") or fu_comp["ghc"].get("status") or "compile_failed"
                if st == "ok":
                    st = "compile_failed"
                lrow["multi_crate_fused_ir"] = {
                    "case_id": f"{lid}__fused",
                    "compile_route": "multi-crate-fused-ir",
                    "status": st,
                    "outcome": "unexpected_failure",
                    "toolchain_identity": fu_comp.get("toolchain_identity"),
                    "compile": fu_comp,
                }
            flush_report()

            # Column 3: multi-crate-per-crate-native (requires BOTH ghc binary AND verified native providers!)
            if fu_comp["ghc"]["ok"] and na_comp.get("ok") and na_comp.get("binary"):
                na_m = measure_probe_interleaved(
                    f"{lid}__native", "multi-crate-per-crate-native",
                    Path(fu_comp["ghc"]["binary"]), Path(na_comp["binary"]),
                    Path(na_comp["traced_binary"]) if na_comp.get("traced_binary") else None,
                    runs, setup_prod, pin_cpu=pin_cpu, blocks=args.blocks, timeout=60.0,
                    run_diag=not args.no_diagnostics, diag_dir=out / "diag" / f"{lid}_native",
                    link_cmd=na_comp.get("link_cmd"),
                    traced_link_cmd=na_comp.get("traced_link_cmd"),
                )
                # Preserve full native build provenance, objects, and link commands (Blocker 2)
                na_m["toolchain_identity"] = na_comp.get("toolchain_identity")
                na_m["runtime_c_used"] = na_comp.get("runtime_c_used")
                na_m["runtime_c_sha256"] = na_comp.get("runtime_c_sha256")
                na_m["dependency_modes"] = na_comp.get("dependency_modes", [])
                na_m["builtin_modes"] = na_comp.get("builtin_modes", [])
                na_m["provider_verification"] = na_comp.get("provider_verification")
                na_m["publication_verification"] = na_comp.get("publication_verification")
                na_m["gc_prefix_used"] = na_comp.get("gc_prefix_used")
                na_m["native_provider_verified"] = na_comp.get("native_provider_verified")
                na_m["crate_artifacts"] = na_comp.get("crate_artifacts", [])
                na_m["link_cmd"] = na_comp.get("link_cmd")
                na_m["traced_link_cmd"] = na_comp.get("traced_link_cmd")
                exp_scales = XC_EXPECTED_DEFAULT_STACK_OVERFLOW.get((lid, "multi_crate_per_crate_native"))
                na_m["outcome"] = _classify_cell_outcome(
                    na_m,
                    expected_default_stack_overflow=exp_scales is not None,
                    expected_default_stack_scales=exp_scales,
                )
                lrow["multi_crate_per_crate_native"] = na_m
            else:
                if na_comp.get("fallback_reason"):
                    fail_status = "native_provider_fallback"
                elif na_comp.get("status") in ("compile_timeout", "compile_exception", "toolchain_identity_conflict"):
                    fail_status = na_comp["status"]
                else:
                    fail_status = "compile_failed"
                lrow["multi_crate_per_crate_native"] = {
                    "case_id": f"{lid}__native",
                    "compile_route": na_comp.get("compile_route", "multi-crate-per-crate-native"),
                    "status": fail_status,
                    "outcome": "unexpected_failure",
                    "error": na_comp.get("error"),
                    "fallback_reason": na_comp.get("fallback_reason"),
                    "toolchain_identity": na_comp.get("toolchain_identity"),
                    "dependency_modes": na_comp.get("dependency_modes", []),
                    "builtin_modes": na_comp.get("builtin_modes", []),
                    "provider_verification": na_comp.get("provider_verification"),
                    "native_provider_verified": na_comp.get("native_provider_verified", False),
                    "crate_artifacts": na_comp.get("crate_artifacts", []),
                    "link_cmd": na_comp.get("link_cmd"),
                    "traced_link_cmd": na_comp.get("traced_link_cmd"),
                    "compile": na_comp,
                    "ghc_compile_ok": fu_comp["ghc"]["ok"],
                }
            flush_report()

            last_s = runs[-1]["scale"]
            sc_cell = lrow["single_crate_checked"]
            fu_cell = lrow["multi_crate_fused_ir"]
            na_cell = lrow["multi_crate_per_crate_native"]
            sc_r = (((sc_cell.get("default_8m") or {}).get("scales") or {}).get(last_s) or {}).get("summary", {}).get("wall_ratio_mlf_over_ghc")
            fu_r = (((fu_cell.get("default_8m") or {}).get("scales") or {}).get(last_s) or {}).get("summary", {}).get("wall_ratio_mlf_over_ghc")
            na_r = (((na_cell.get("default_8m") or {}).get("scales") or {}).get(last_s) or {}).get("summary", {}).get("wall_ratio_mlf_over_ghc")
            print(
                f"  3COL {lid:24s} [{last_s}]: "
                f"SC={sc_r}x ({sc_cell['status']}) | "
                f"FUSED={fu_r}x ({fu_cell['status']}) | "
                f"NATIVE={na_r}x ({na_cell['status']})",
                flush=True,
            )

    summary = flush_report()
    print(f"[runtime-quality/xc-matrix] Wrote {report_path} summary={summary}", flush=True)
    return 0 if (summary["unexpected_failure"] == 0 and summary["not_executed"] == 0) else 1


def _plan_existing_skeleton(mlf_root: Path, args) -> list:
    rows = []
    if not args.skip_compiler_shapes:
        if not args.families or args.families == "default":
            cs_fams = list(DEFAULT_COMPILER_SHAPES)
        elif args.families == "all":
            mpath = mlf_root / "tools/performance/compiler-shapes/matrix.json"
            if mpath.is_file():
                matrix = json.loads(mpath.read_text())
                cs_fams = [f for f in sorted(matrix["families"]) if f != "baseline"]
            else:
                cs_fams = list(DEFAULT_COMPILER_SHAPES)
        else:
            cs_fams = [x.strip() for x in args.families.split(",") if x.strip()]
        for fam in cs_fams:
            rows.append({
                "case_id": f"cs/{fam}/n{args.cs_size}",
                "group": "compiler-shapes",
                "family": fam,
                "size": args.cs_size,
                "compile_route": "single-crate-checked",
                "status": "not_executed",
                "outcome": "not_executed",
            })
    if not args.skip_native_stack:
        for mode, n in NATIVE_STACK_MODES:
            rows.append({
                "case_id": f"ns/Iteration/{mode}/n{n}",
                "group": "native-stack",
                "family": f"Iteration/{mode}",
                "compile_route": "whole-program-module-emit-llvm-gc",
                "expected_default_stack_overflow": mode in NATIVE_STACK_EXPECTED_DEFAULT_OVERFLOW,
                "status": "not_executed",
                "outcome": "not_executed",
            })
        rows.append({
            "case_id": "ns/FoldM/n200000",
            "group": "native-stack",
            "family": "FoldM",
            "compile_route": "whole-program-module-emit-llvm-gc",
            "expected_default_stack_overflow": False,
            "status": "not_executed",
            "outcome": "not_executed",
        })
    if not args.skip_patricia:
        for mode, shape, count, repeats in PATRICIA_CASES:
            rows.append({
                "case_id": f"patricia/{mode}/{shape}/n{count}x{repeats}",
                "group": "patricia",
                "family": f"{mode}/{shape}",
                "compile_route": "whole-program-module-emit-llvm-gc",
                "status": "not_executed",
                "outcome": "not_executed",
            })
    return rows


def cmd_existing(args) -> int:
    mlf_root = args.mlf_root.resolve()
    out = args.out.resolve()
    out.mkdir(parents=True, exist_ok=True)
    report_path = out / "existing-results.json"
    run_id = _new_run_id()

    planned = _plan_existing_skeleton(mlf_root, args)
    # Overwrite any stale report immediately before any external preflight command runs (Blocker 4)
    _write_preflight_report(
        report_path, "existing-program-shapes", run_id, "preflight_running", args,
        total_requested=len(planned), not_executed=len(planned),
        extra={"results": planned},
    )

    try:
        setup_prod = json.loads(args.setup_prod.resolve().read_text())
        pin_cpu, parent_cpu, cpu_sel = _resolve_pin_and_parent(args)
        target_flags = get_native_target_flags(setup_prod)
        trace_obj = compile_trace_object(setup_prod, mlf_root, HERE / "trace_native_allocations.c", out / "trace.o")
        provenance = collect_provenance(setup_prod, target_flags, pin_cpu, parent_cpu=parent_cpu, mlf_root=mlf_root, cpu_selection=cpu_sel)
    except ValueError as exc:
        _write_preflight_report(
            report_path, "existing-program-shapes", run_id, "preflight_failed", args, error=str(exc),
            total_requested=len(planned), not_executed=len(planned),
            extra={"results": planned},
        )
        print(f"[runtime-quality/existing] CPU/config error: {exc}", file=sys.stderr)
        return 2
    except Exception as exc:
        _write_preflight_report(
            report_path, "existing-program-shapes", run_id, "preflight_failed", args, error=f"{type(exc).__name__}: {exc}",
            total_requested=len(planned), not_executed=len(planned),
            extra={"results": planned},
        )
        print(f"[runtime-quality/existing] Preflight failed: {exc}", file=sys.stderr)
        return 1

    def flush_existing(cur_results):
        for r in cur_results:
            r["outcome"] = _classify_cell_outcome(r, expected_default_stack_overflow=bool(r.get("expected_default_stack_overflow")))
        outcomes = [r["outcome"] for r in cur_results]
        diag_flags = [r.get("diagnostics_status") == "complete" for r in cur_results]
        report = {
            "schema": SCHEMA_VERSION,
            "suite": "existing-program-shapes",
            "run_id": run_id,
            "provenance": provenance,
            "compile_routes": list(COMPILE_ROUTES),
            "summary": _summarize_outcomes(outcomes, diag_flags),
            "results": cur_results,
        }
        _atomic_write_json(report_path, report)
        return report["summary"]

    results = run_existing_shapes(
        mlf_root=mlf_root,
        setup_prod=setup_prod,
        target_flags=target_flags,
        trace_obj=trace_obj,
        out_dir=out,
        pin_cpu=pin_cpu,
        parent_cpu=parent_cpu,
        compile_workers=args.compile_workers,
        blocks=args.blocks,
        cs_size=args.cs_size,
        families_arg=args.families,
        skip_compiler_shapes=args.skip_compiler_shapes,
        skip_native_stack=args.skip_native_stack,
        skip_patricia=args.skip_patricia,
        slope_mode=args.slopes,
        run_diag=not args.no_diagnostics,
        on_update=flush_existing,
    )
    summary = flush_existing(results)
    print(f"[runtime-quality/existing] Completed {len(results)} cases -> {report_path} summary={summary}", flush=True)
    return 0 if (summary["unexpected_failure"] == 0 and summary["not_executed"] == 0) else 1


def main(argv=None) -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    sub = parser.add_subparsers(dest="command", required=True)

    p_list = sub.add_parser("list", help="List compile routes, 12-family probes, and cross-crate layers (offline)")
    p_list.set_defaults(func=cmd_list)

    p_probes = sub.add_parser("probes", help="Compile and run 12-family runtime-quality probes")
    _add_common_exec_args(p_probes)
    p_probes.add_argument("--filter", help="Comma-separated substring filter on probe id or family")
    p_probes.add_argument("--mode", choices=("paired", "slopes"), default="paired", help="Timing mode: paired scales or two-point slopes")
    p_probes.set_defaults(func=cmd_probes)

    p_xc = sub.add_parser("xc-matrix", help="Run strictly matched 3-column cross-crate comparison")
    _add_common_exec_args(p_xc)
    p_xc.add_argument("--filter", help="Comma-separated substring filter on layer id (e.g. 11_xc_L1_helper)")
    p_xc.add_argument("--mode", choices=("paired", "slopes"), default="paired", help="Timing mode: paired scales or two-point slopes")
    p_xc.set_defaults(func=cmd_xc_matrix)

    p_ex = sub.add_parser("existing", help="Compile and run existing repo program shapes")
    _add_common_exec_args(p_ex)
    p_ex.add_argument("--cs-size", type=int, default=16, help="compiler-shapes size parameter N (default: 16)")
    p_ex.add_argument("--families", default="default", help="'default', 'all', or comma-separated family names")
    p_ex.add_argument("--skip-compiler-shapes", action="store_true")
    p_ex.add_argument("--skip-native-stack", action="store_true")
    p_ex.add_argument("--skip-patricia", action="store_true")
    p_ex.add_argument("--slopes", action="store_true", help="Independently calibrate each lane (N2 >= 35ms) and compute [0, N//4, N] two-point slopes")
    p_ex.set_defaults(func=cmd_existing)

    args = parser.parse_args(argv)
    return args.func(args)


if __name__ == "__main__":
    raise SystemExit(main())
