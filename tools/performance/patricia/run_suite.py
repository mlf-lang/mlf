#!/usr/bin/env python3
"""Unified dispatcher for all GHC-hosted and native Int64/Patricia controls."""

import argparse
import hashlib
import json
import os
from pathlib import Path
import subprocess
import sys
import time

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[2]
for entry in (HERE, ROOT / "tools/testing"):
    if str(entry) not in sys.path:
        sys.path.insert(0, str(entry))

import file_cases
from receipt_selection import identity, inventory_json, select
import run_controls
import run_design_controls
import run_fingerprint
import run_integrated
import run_native

PREFIX = "patricia-controls/"

# Classify the contract under test, independently of the compiler used to run it.
# Keep cross-component stages together, including their setup and type checks.
STAGE_PURPOSE = {
    "native": "library",
    "design": "integration",
    "p123": "integration",
    "graph": "integration",
    "validation": "integration",
    "builtin": "integration",
    "fingerprint": "integration",
    "files": "integration",
}


def purpose_of(stage, label):
    if stage == "focused":
        return run_controls.PURPOSES[label]
    return STAGE_PURPOSE[stage]


def sha256(path):
    digest = hashlib.sha256()
    with Path(path).open("rb") as stream:
        for chunk in iter(lambda: stream.read(65536), b""):
            digest.update(chunk)
    return digest.hexdigest()


def save_json(path, payload):
    temporary = path.with_suffix(path.suffix + ".tmp")
    temporary.write_text(json.dumps(payload, indent=2, sort_keys=True) + "\n", encoding="utf-8")
    temporary.replace(path)


def integrated_labels(suite):
    labels = list(run_integrated.SUITES[suite])
    if suite == "graph":
        inventory = json.loads(run_integrated.GRAPH_EXPECTATIONS.read_text(encoding="utf-8"))
        labels.extend("private-" + row["name"] for row in inventory["negative_cases"])
    return labels


def stage_definitions(mode):
    return [
        ("focused", "patricia-focused/", "focused", list(run_controls.LABELS)),
        ("design", "patricia-design/", "design", list(run_design_controls.LABELS)),
        ("native", "patricia-native/", "native", list(run_native.case_labels(mode))),
        ("p123", "patricia-integrated/", "integrated/p123", integrated_labels("p123")),
        ("graph", "patricia-integrated/", "integrated/graph", integrated_labels("graph")),
        ("validation", "patricia-integrated/", "integrated/validation", integrated_labels("validation")),
        ("builtin", "patricia-integrated/", "integrated/builtin", integrated_labels("builtin")),
        ("fingerprint", "patricia-fingerprint/", "fingerprint", list(run_fingerprint.LABELS)),
        ("files", "patricia-file-controls/", "files", [row["name"] for row in file_cases.load_cases()]),
    ]


def stage_command(stage, args, out, builtin_prefix):
    producer = str(args.producer.resolve())
    source = str(args.source.resolve())
    ref_producer = str((args.reference_producer or args.producer).resolve())
    ref_source = str((args.reference_source or args.source).resolve())
    stage_out = str(out / stage)
    python = [sys.executable, "-B"]
    if stage in ("focused", "design"):
        script = "run_controls.py" if stage == "focused" else "run_design_controls.py"
        selection = ["--purpose", args.purpose] if stage == "focused" and args.purpose else []
        return [*python, str(HERE / script), *selection, "--ghc-jobs", str(args.ghc_jobs),
                "--reference-source", ref_source,
                "--reference-producer", ref_producer,
                "--output", stage_out]
    if stage == "native":
        cmd = [*python, str(HERE / "run_native.py"),
               "--producer", producer,
               "--source", source,
               "--mode", args.mode,
               "--clang", args.clang,
               "--output", stage_out]
        if args.runtime_source is not None:
            cmd.extend(["--runtime-source", str(args.runtime_source.resolve())])
        return cmd
    if stage in ("p123", "graph", "validation", "builtin"):
        return [*python, str(HERE / "run_integrated.py"),
                "--suite", stage,
                *(["--graft-depth", str(args.graft_depth)] if stage == "graph" else []),
                "--producer", producer,
                "--source", source,
                "--output", stage_out]
    if stage == "fingerprint":
        return [*python, str(HERE / "run_fingerprint.py"),
                "--producer", producer,
                "--source", source,
                "--output", stage_out]
    if stage == "files":
        return [*python, str(HERE / "run_file_controls.py"),
                "--reference-source", ref_source,
                "--reference-producer", ref_producer,
                "--producer", producer,
                "--source", source,
                "--builtin-prefix", str(builtin_prefix),
                "--output", stage_out]
    raise ValueError(f"unknown Patricia stage: {stage}")


def run_stage_process(stage, argv, env):
    completed = subprocess.run(argv, cwd=ROOT, env=env)
    return completed.returncode


def stage_receipt_path(out, stage):
    top = out / stage / "receipt.json"
    if stage == "fingerprint" and not top.is_file():
        nested = out / stage / "checks" / "receipt.json"
        if nested.is_file():
            return nested
    return top


def resolve_selected_stages(stages, raw_suites, purpose=None):
    names = {entry[0] for entry in stages}
    requested = set()
    for raw in raw_suites:
        parts = [part.strip() for part in raw.split(",")]
        if not parts or any(not part for part in parts):
            raise ValueError(f"empty Patricia suite selector: {raw!r}")
        for part in parts:
            if part not in names:
                raise ValueError(f"unknown Patricia suite stage: {part}")
            requested.add(part)
    selected = []
    for name, prefix, group, labels in stages:
        if requested and name not in requested:
            continue
        if purpose is not None:
            labels = [label for label in labels if purpose_of(name, label) == purpose]
            if not labels:
                if requested:
                    raise ValueError(f"no {purpose} checks in Patricia stage {name}")
                continue
        selected.append((name, prefix, group, labels))
    if not selected:
        raise ValueError("empty Patricia selection")
    return selected


def execute_suite(args, all_stages, selected_stages, exact):
    all_labels = [f"{group}/{label}" for _, _, group, labels in selected_stages for label in labels]
    planned = [exact] if exact is not None else all_labels
    planned_set = set(planned)
    selected_stage_names = {name for name, *_ in selected_stages}
    out = args.output.resolve()
    producer = args.producer.resolve()
    source = args.source.resolve()
    if (
        out.exists()
        or out.is_relative_to(producer)
        or producer.is_relative_to(out)
        or ROOT.is_relative_to(out)
        or source.is_relative_to(out)
    ):
        raise ValueError("fresh output separate from the producer and source ancestors required")
    out.mkdir(parents=True, exist_ok=False)

    plans_files = any(item.startswith("files/") for item in planned)
    plans_builtin = any(item.startswith("integrated/builtin/") for item in planned)
    needs_builtin_prereq = (
        plans_files
        and not plans_builtin
        and args.builtin_prefix is None
    )
    builtin_prefix = (
        args.builtin_prefix.resolve()
        if args.builtin_prefix is not None
        else out / "builtin" / "builtin"
    )

    suite_start = time.monotonic()
    record = {
        "complete": False,
        "format": "patricia-controls-suite-v1",
        "mode": args.mode,
        "ghc_jobs": args.ghc_jobs,
        "graft_depth": args.graft_depth,
        "scope": "partial" if args.purpose or args.suite or exact else "full",
        "purpose": args.purpose,
        "selected_stages": [name for name, *_ in selected_stages],
        "planned_checks": planned,
        "checks": [],
        "stages": {},
    }
    receipt_file = out / "receipt.json"
    save_json(receipt_file, record)

    try:
        for stage, child_prefix, group, child_labels in all_stages:
            selected_children = (
                [label for label in child_labels if f"{group}/{label}" in planned_set]
                if stage in selected_stage_names
                else []
            )
            is_prereq = stage == "builtin" and needs_builtin_prereq and not selected_children
            if not selected_children and not is_prereq:
                continue
            expected_children = list(child_labels) if is_prereq else selected_children
            env = os.environ.copy()
            for var in ("MLF_TEST_SUITE", "MLF_TEST_EVENTS", "MLF_TEST_LIST",
                        "MLF_TEST_ID_PREFIX", "MLF_TEST_EXACT"):
                env.pop(var, None)
            if exact is not None and not is_prereq:
                if len(expected_children) != 1:
                    raise ValueError(f"expected single selected child in {stage}")
                env["MLF_TEST_ID_PREFIX"] = child_prefix
                env["MLF_TEST_EXACT"] = identity(child_prefix, expected_children[0])

            argv = stage_command(stage, args, out, builtin_prefix)
            stage_start = time.monotonic()
            code = run_stage_process(stage, argv, env)
            stage_elapsed = round(time.monotonic() - stage_start, 3)
            sub_receipt_path = stage_receipt_path(out, stage)
            sub_receipt = None
            if sub_receipt_path.is_file():
                try:
                    sub_receipt = json.loads(sub_receipt_path.read_text(encoding="utf-8"))
                except (OSError, json.JSONDecodeError):
                    sub_receipt = None
            observed = sub_receipt.get("checks", []) if isinstance(sub_receipt, dict) else []
            stage_entry = {
                "exit_code": code,
                "elapsed_seconds": stage_elapsed,
                "expected_checks": expected_children,
                "observed_checks": observed,
                "prerequisite": is_prereq,
                "receipt": str(sub_receipt_path) if sub_receipt is not None else None,
                "receipt_sha256": sha256(sub_receipt_path) if sub_receipt is not None else None,
                "complete": bool(isinstance(sub_receipt, dict) and sub_receipt.get("complete") is True),
            }
            record["stages"][stage] = stage_entry
            if not is_prereq or (exact is not None and not args.suite):
                for child in observed:
                    if child in expected_children:
                        entry = {"id": f"{group}/{child}", "passed": True, "stage": stage,
                                 "purpose": purpose_of(stage, child)}
                        if is_prereq:
                            entry["prerequisite"] = True
                        record["checks"].append(entry)
            save_json(receipt_file, record)
            if code != 0 or not stage_entry["complete"] or observed != expected_children:
                record["failed_stage"] = stage
                record["elapsed_seconds"] = round(time.monotonic() - suite_start, 3)
                save_json(receipt_file, record)
                raise RuntimeError(f"Patricia stage failed or left incomplete receipt: {stage} (exit {code})")
            role = " (prerequisite)" if is_prereq else ""
            print(f"PASS Patricia stage {stage}{role}: {len(observed)} checks in {stage_elapsed:.3f}s", flush=True)

        completed = [row["id"] for row in record["checks"] if not row.get("prerequisite")]
        if completed != planned:
            raise RuntimeError("completed Patricia checks differ from planned inventory")
        record["elapsed_seconds"] = round(time.monotonic() - suite_start, 3)
        record["complete"] = True
        save_json(receipt_file, record)
    except BaseException as error:
        record["complete"] = False
        record["elapsed_seconds"] = round(time.monotonic() - suite_start, 3)
        record["error"] = str(error)
        save_json(receipt_file, record)
        raise
    return record


def build_parser(listing):
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--framework-list", action="store_true")
    parser.add_argument("--purpose", choices=("library", "compiler", "integration"),
                        help="select checks by purpose within the requested stages")
    parser.add_argument("--graft-depth", type=int, choices=(32, 64), default=32,
                        help="shared arrow chain depth for graph PublicControls")
    parser.add_argument("--ghc-jobs", type=int, choices=(1, 2, 4), default=1,
                        help="GHC module workers for focused and design builds")
    parser.add_argument("--suite", action="append", default=[],
                        help="run only the named stage(s) (repeatable or comma-separated)")
    parser.add_argument("--producer", type=Path, required=not listing)
    parser.add_argument("--source", type=Path, default=ROOT)
    parser.add_argument("--reference-producer", type=Path)
    parser.add_argument("--reference-source", type=Path)
    parser.add_argument("--mode", choices=["standalone", "installed", "both"], default="standalone")
    parser.add_argument("--clang", default="/usr/bin/clang")
    parser.add_argument("--runtime-source", type=Path)
    parser.add_argument("--builtin-prefix", type=Path)
    parser.add_argument("--output", type=Path, required=not listing)
    return parser


def main(argv=None):
    raw = list(sys.argv[1:] if argv is None else argv)
    listing = "--framework-list" in raw
    args = build_parser(listing).parse_args(raw)
    all_stages = stage_definitions(args.mode)
    selected_stages = resolve_selected_stages(all_stages, args.suite, args.purpose)
    all_labels = [f"{group}/{label}" for _, _, group, labels in selected_stages for label in labels]
    exact = select(PREFIX, all_labels)
    planned = [exact] if exact is not None else all_labels
    if args.framework_list:
        print(inventory_json(PREFIX, planned))
        return 0
    record = execute_suite(args, all_stages, selected_stages, exact)
    executed = [row["id"] for row in record["checks"] if not row.get("prerequisite")]
    print(
        f"PASS Patricia controls: {len(executed)} checks across {len(record['stages'])} stages "
        f"in {record['elapsed_seconds']:.3f}s",
        flush=True,
    )
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
