#!/usr/bin/env python3
"""Inspect one completed optimizer-stdlib evidence directory, offline."""

import argparse
from collections import Counter, defaultdict
import hashlib
import json
import math
from pathlib import Path


def require(condition, message):
    if not condition:
        raise ValueError(message)


def seconds(value):
    require(type(value) in (float, int) and math.isfinite(value) and value >= 0,
            "invalid command duration")
    return value


UNPINNED = object()


def read(path, digest=UNPINNED):
    raw = path.read_bytes()
    if digest is not UNPINNED:
        require(hashlib.sha256(raw).hexdigest() == digest, f"receipt digest differs: {path}")
    data = json.loads(raw)
    require(data["complete"] is True, f"incomplete report: {path}")
    return data


def suite(root, name):
    reports = list((root / "test-framework" / name).glob("*.json"))
    require(len(reports) == 1, f"expected one {name} report")
    data = read(reports[0])
    plan = data["expected_ids"]
    require(data["suite"] == name and data["status"] == "pass" and data["exit_code"] == 0
            and not data["missing_ids"] and isinstance(plan, list) and plan
            and all(isinstance(item, str) and item.startswith(name + "/") for item in plan)
            and len(set(plan)) == len(plan)
            and Counter(plan) == Counter(row["id"] for row in data["results"])
            and all(row["status"] == "pass" for row in data["results"]),
            f"missing or failed cases: {name}")
    return data


def inventory(root):
    # Only read fixed paths in this artifact, not runner paths from a receipt.
    installed = suite(root, "installed-native-library")
    mutations = suite(root, "native-install-verification")
    controls = read(root / "stdlib-default-controls/receipt.json", installed["adapter_receipt"]["sha256"])
    require(controls["status"] == "passed" and controls["framework_selection"] is None
            and controls["framework_plan"] == controls["framework_cases_passed"]
            == [row["evidence"] for row in installed["results"]], "installed case inventory differs")
    require(mutations["expected_ids"] == ["native-install-verification/provider-integrity"],
            "missing restoration controls")
    directory = root / "stdlib-default"
    compiler = read(directory / "receipt.json", controls["producer_receipt_sha256"])
    prepared = compiler["prepared_verification"]
    require(prepared["kind"] == "prepared" and prepared["native"]["kind"] == "installed",
            "not the installed compiler")
    producer = Path(controls["producer_receipt"]).parent

    def generation(name):
        relative = f"{name}/receipt.json"
        receipt = read(directory / relative, prepared["evidence"][str(producer / relative)])
        require(receipt["input_identity"] == prepared["input_identity"], "mixed generation inputs")
        return receipt

    first, second = generation("build"), generation("regeneration")
    native = read(directory / "native/receipt.json", prepared["native"]["receipt_sha256"])
    builtin = read(directory / "builtin-verification/receipt.json", compiler["builtin_verification"]["sha256"])
    for receipt in (second, native):
        require(receipt["comparisons"] and all(c["bytes_equal"] is True for c in receipt["comparisons"]),
                "missing or unequal regeneration outputs")

    for receipt in (first, second, native, compiler, builtin, controls):
        require(isinstance(receipt["commands"], list) and receipt["commands"], "missing command inventory")

    rows = []
    groups = defaultdict(list)

    def add(scope, command, label, duration, independent=False):
        argv = command["argv"]
        require(isinstance(argv, list) and argv and all(isinstance(arg, str) for arg in argv),
                "invalid command arguments")
        # A negative oracle can PASS after observing non-zero exit. Its command
        # must remain visible; neither the exit code nor argv is a test verdict.
        require(type(command["exit_code"]) is int and
                (command["state"] == "passed" if scope == "controls" else command["exit_code"] == 0),
                f"failed command: {scope}/{label}")
        tool = Path(argv[0]).name
        row = {"scope": scope, "label": label, "tool": tool, "seconds": duration,
               "exit_code": command["exit_code"], "independent_replay": independent,
               "force_recompile": "-fforce-recomp" in argv,
               "argv_sha256": hashlib.sha256(json.dumps(argv, separators=(",", ":")).encode()).hexdigest()}
        rows.append(row)
        # Group exact argv and also compare single-source C object builds
        # differing only in -o. Never discard flags, input paths or -O levels.
        key = list(argv)
        if "-c" in argv and argv.count("-o") == 1 and any(x.endswith(".c") for x in argv):
            key[argv.index("-o") + 1] = None
        groups[tuple(key)].append(row)

    for receipt, replay in [(first, False), (second, True)]:
        for command in receipt["commands"]:
            label = command["label"]
            phase = "generate" if label in ("generate", "regenerate") else "prepare"
            add(f"library-{phase}", command, label, seconds(command["diagnostic_seconds"]), replay)
    for command in native["commands"]:
        prefix, label = command["label"].split("-", 1)
        require(prefix in ("first", "fresh"), "unknown native pass")
        phase = ("prepare" if label in ("host", "supervisor", "producer") else
                 "generate" if label == "generate" else "objects")
        add(f"native-{phase}", command, command["label"], seconds(command["wall_seconds"]), prefix == "fresh")
    for command in compiler["commands"]:
        add("compiler", command, Path(command["log"]).stem, seconds(command["seconds"]))
    for command in builtin["commands"]:
        add("builtin", command, command["label"], None)
    for command in controls["commands"]:
        add("controls", command, command["name"], seconds(command["seconds"]))

    totals = {}
    for row in rows:
        key = row["scope"] + ("-independent" if row["independent_replay"] else "")
        entry = totals.setdefault(key, {"calls": 0, "command_seconds": 0})
        entry["calls"] += 1
        if row["seconds"] is None:
            entry["command_seconds"] = None
        elif entry["command_seconds"] is not None:
            entry["command_seconds"] += row["seconds"]
    repeats = []
    for group in groups.values():
        if len(group) > 1:
            exact = len({r["argv_sha256"] for r in group}) == 1
            repeats.append({"match": "exact-argv" if exact else "c-output-only",
                            "includes_independent_replay": any(r["independent_replay"] for r in group),
                            "members": [r["scope"] + "/" + r["label"] for r in group]})
    return {
        "schema": "mlf-stdlib-timing-v1",
        "scope": "Recorded commands only. Repeated argv is not input identity or permission to reuse.",
        "input_identity": prepared["input_identity"],
        "ghc": compiler["ghc"], "optimization": compiler["optimization"], "ghc_jobs": compiler["ghc_jobs"],
        "native_installation_wall_seconds_including_commands": seconds(native["installation_wall_seconds"]),
        "byte_comparisons": {"library": len(second["comparisons"]), "native": len(native["comparisons"])},
        "planned_ids": {s["suite"]: s["expected_ids"] for s in (installed, mutations)},
        "executed_ids": {s["suite"]: [r["id"] for r in s["results"]] for s in (installed, mutations)},
        "phases": totals, "repetitions": repeats, "commands": rows,
    }


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("root", type=Path, help="extracted stdlib evidence root or local .mlf-build")
    args = parser.parse_args()
    try:
        print(json.dumps(inventory(args.root), allow_nan=False, indent=2, sort_keys=True))
    except (OSError, ValueError, TypeError, KeyError, IndexError, OverflowError) as exc:
        parser.exit(2, f"invalid stdlib evidence: {exc}\n")


if __name__ == "__main__":
    main()
