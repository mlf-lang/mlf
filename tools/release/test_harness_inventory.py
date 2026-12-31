#!/usr/bin/env python3
"""Static consistency checks for harness/NativeABI test registrations and unit inventories.

Runs in <1s without compiling MLF/GHC so missing registrations in
tests/test-catalog.toml or tests/golden/unit-inventory.json fail immediately
in fast PR CI rather than only during heavy native qualification
(tests/Tests/Selection.hs).
"""
import json
import re
import tomllib
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
COVERAGE_SUITE_UNITS = {
    "core": ("core",),
    "harness": ("harness",),
    "figure12": ("figure12",),
    "test-framework": ("test-framework",),
    "regex": ("regex",),
    "packages": ("package-integration", "package-distribution"),
}


def case_identity(label: str) -> str:
    body = label[5:] if label.startswith("test_") else label
    return "harness/" + body.replace("_", "-")


def strip_line_comments(text: str) -> str:
    return "\n".join(line for line in text.splitlines() if not line.lstrip().startswith("--"))


def extract_harness_sources(root: Path):
    """Extract expected harness family IDs and execution labels from source files."""
    harness_main = strip_line_comments((root / "tests/HarnessMain.emlf").read_text(encoding="utf-8"))
    native_abi = strip_line_comments((root / "tests/Tests/NativeABI.emlf").read_text(encoding="utf-8"))
    bench_suite = strip_line_comments((root / "tests/Tests/BenchmarkSuite.emlf").read_text(encoding="utf-8"))

    # 1. BenchmarkSuite + NativeABI dynamic (label, action) tuples
    bench_labels = re.findall(r'\("(test_[a-zA-Z0-9_]+)",', bench_suite)
    if "suite ::" not in native_abi:
        raise ValueError("tests/Tests/NativeABI.emlf is missing 'suite ::' declaration")
    native_suite_block = native_abi.split("suite ::", 1)[1]
    native_labels = re.findall(r'\("(test_[a-zA-Z0-9_]+)",', native_suite_block)

    # 2. Explicit family IDs registered in HarnessMain.registry (preserving order around Bench.cases)
    if "registry ::" not in harness_main or "manifestFamilies =" not in harness_main:
        raise ValueError("tests/HarnessMain.emlf is missing registry section")
    registry_block = harness_main.split("registry ::", 1)[1].split("manifestFamilies =", 1)[0]
    if registry_block.count("Bench.cases") != 1:
        raise ValueError("tests/HarnessMain.emlf registry must reference Bench.cases exactly once")
    pre_bench_block, post_bench_block = registry_block.split("Bench.cases", 1)
    pre_explicit = re.findall(r'(?:ioFamily|family)\s+"(harness/[a-zA-Z0-9_-]+)"', pre_bench_block)
    post_explicit = re.findall(r'(?:ioFamily|family)\s+"(harness/[a-zA-Z0-9_-]+)"', post_bench_block)

    expected_families = (
        pre_explicit
        + [case_identity(lbl) for lbl in bench_labels + native_labels]
        + post_explicit
    )

    # 3. Direct Coverage.passed "harness" "<label>" calls across HarnessMain & tests/Tests/
    direct_labels = []
    scan_files = [root / "tests/HarnessMain.emlf"] + sorted((root / "tests/Tests").glob("*.emlf"))
    for path in scan_files:
        text = strip_line_comments(path.read_text(encoding="utf-8"))
        direct_labels.extend(re.findall(r'Coverage\.passed\s+"harness"\s+"([^"]+)"', text))

    expected_executions = direct_labels + bench_labels + native_labels
    return expected_families, expected_executions


def check_consistency(catalog: dict, inventory: dict, expected_harness_families, expected_harness_executions):
    errors = []

    # Check duplicate definitions in harness sources
    if len(expected_harness_families) != len(set(expected_harness_families)):
        dups = sorted({x for x in expected_harness_families if expected_harness_families.count(x) > 1})
        errors.append(f"Duplicate harness family IDs in source: {dups}")
    if len(expected_harness_executions) != len(set(expected_harness_executions)):
        dups = sorted({x for x in expected_harness_executions if expected_harness_executions.count(x) > 1})
        errors.append(f"Duplicate harness execution labels in source: {dups}")

    # 1. Harness family IDs vs test-catalog.toml
    cat_harness_families = [
        f["id"] for f in catalog.get("families", [])
        if f.get("unit") == "harness"
    ]
    if len(cat_harness_families) != len(set(cat_harness_families)):
        dups = sorted({x for x in cat_harness_families if cat_harness_families.count(x) > 1})
        errors.append(f"Duplicate harness family IDs in test-catalog.toml: {dups}")

    src_fam_set = set(expected_harness_families)
    cat_fam_set = set(cat_harness_families)
    if src_fam_set != cat_fam_set:
        missing = sorted(src_fam_set - cat_fam_set)
        extra = sorted(cat_fam_set - src_fam_set)
        errors.append(f"Harness family drift vs test-catalog.toml (missing={missing}, extra={extra})")
    elif len(expected_harness_families) == len(cat_harness_families) and expected_harness_families != cat_harness_families:
        first_diff = next(
            i for i, (exp, got) in enumerate(zip(expected_harness_families, cat_harness_families))
            if exp != got
        )
        errors.append(
            "Harness family order drift vs test-catalog.toml "
            "(tests/Tests/Selection.hs requires exact registry order; "
            f"first mismatch at index {first_diff}: "
            f"expected={expected_harness_families[first_diff]!r}, "
            f"catalog={cat_harness_families[first_diff]!r})"
        )

    # 2. Harness executions vs unit-inventory.json
    inv_harness_list = inventory.get("suites", {}).get("harness", {}).get("executions", [])
    if len(inv_harness_list) != len(set(inv_harness_list)):
        dups = sorted({x for x in inv_harness_list if inv_harness_list.count(x) > 1})
        errors.append(f"Duplicate harness executions in unit-inventory.json: {dups}")

    src_exec_set = set(expected_harness_executions)
    inv_exec_set = set(inv_harness_list)
    if src_exec_set != inv_exec_set:
        missing = sorted(src_exec_set - inv_exec_set)
        extra = sorted(inv_exec_set - src_exec_set)
        errors.append(f"Harness execution drift vs unit-inventory.json (missing={missing}, extra={extra})")

    # 3. Cross-file parity between test-catalog.toml and unit-inventory.json for all coverage suites
    suites = inventory.get("suites", {})
    unexpected_suites = sorted(set(suites.keys()) - set(COVERAGE_SUITE_UNITS.keys()))
    if unexpected_suites:
        errors.append(f"Unmapped suites in tests/golden/unit-inventory.json: {unexpected_suites}")

    for suite_name, catalog_units in COVERAGE_SUITE_UNITS.items():
        if suite_name not in suites:
            errors.append(f"Missing suite {suite_name!r} in tests/golden/unit-inventory.json")
            continue
        inv_suite = suites[suite_name]
        inv_exec_list = inv_suite.get("executions", [])
        if len(inv_exec_list) != len(set(inv_exec_list)):
            dups = sorted({x for x in inv_exec_list if inv_exec_list.count(x) > 1})
            errors.append(f"Duplicate executions in unit-inventory.json for suite {suite_name!r}: {dups}")
        inv_execs = set(inv_exec_list)
        inv_aliases = inv_suite.get("aliases", {})
        inv_metrics = inv_suite.get("metrics", {})

        cat_exec_list = []
        cat_aliases = {}
        cat_metrics = {}
        dup_alias_keys = set()
        dup_metric_keys = set()
        for fam in catalog.get("families", []):
            if fam.get("unit") in catalog_units and (fam.get("evidence") or {}).get("kind") == "coverage":
                ev = fam["evidence"]
                cat_exec_list.extend(ev.get("executions", []))
                for k, v in ev.get("aliases", {}).items():
                    if k in cat_aliases:
                        dup_alias_keys.add(k)
                    cat_aliases[k] = v
                for k, v in ev.get("metrics", {}).items():
                    if k in cat_metrics:
                        dup_metric_keys.add(k)
                    cat_metrics[k] = v

        if len(cat_exec_list) != len(set(cat_exec_list)):
            dups = sorted({x for x in cat_exec_list if cat_exec_list.count(x) > 1})
            errors.append(f"Duplicate executions across families in test-catalog.toml for suite {suite_name!r}: {dups}")
        if dup_alias_keys:
            errors.append(f"Duplicate alias keys across families in test-catalog.toml for suite {suite_name!r}: {sorted(dup_alias_keys)}")
        if dup_metric_keys:
            errors.append(f"Duplicate metric keys across families in test-catalog.toml for suite {suite_name!r}: {sorted(dup_metric_keys)}")

        cat_execs = set(cat_exec_list)
        if inv_execs != cat_execs:
            errors.append(
                f"Suite {suite_name!r} executions drift between unit-inventory.json and test-catalog.toml "
                f"(only_in_inventory={sorted(inv_execs - cat_execs)}, only_in_catalog={sorted(cat_execs - inv_execs)})"
            )
        if inv_aliases != cat_aliases:
            errors.append(f"Suite {suite_name!r} aliases drift between unit-inventory.json and test-catalog.toml")
        if inv_metrics != cat_metrics:
            errors.append(f"Suite {suite_name!r} metrics drift between unit-inventory.json and test-catalog.toml")

    return errors


class HarnessInventoryConsistencyTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.catalog = tomllib.loads((ROOT / "tests/test-catalog.toml").read_text(encoding='utf-8'))
        cls.inventory = json.loads((ROOT / "tests/golden/unit-inventory.json").read_text(encoding="utf-8"))
        cls.families, cls.executions = extract_harness_sources(ROOT)

    def test_repository_harness_and_unit_inventories_have_zero_drift(self):
        self.assertGreaterEqual(len(self.families), 60)
        self.assertGreaterEqual(len(self.executions), 70)
        errors = check_consistency(self.catalog, self.inventory, self.families, self.executions)
        self.assertEqual(errors, [], "\n".join(errors))

    def test_unregistered_native_abi_case_is_rejected(self):
        extra_label = "test_runtime_unregistered_probe"
        errors = check_consistency(
            self.catalog,
            self.inventory,
            self.families + [case_identity(extra_label)],
            self.executions + [extra_label],
        )
        joined = "\n".join(errors)
        self.assertIn("harness/runtime-unregistered-probe", joined)
        self.assertIn(extra_label, joined)

    def test_inventory_catalog_drift_is_rejected(self):
        broken_inventory = json.loads(json.dumps(self.inventory))
        removed = broken_inventory["suites"]["packages"]["executions"].pop()
        errors = check_consistency(self.catalog, broken_inventory, self.families, self.executions)
        joined = "\n".join(errors)
        self.assertIn(removed, joined)
        self.assertIn("packages", joined)

    def test_duplicate_executions_and_metric_keys_are_rejected(self):
        broken_catalog = json.loads(json.dumps(self.catalog))
        broken_inventory = json.loads(json.dumps(self.inventory))
        # 1. Duplicate execution in non-harness unit-inventory.json suite
        dup_core = broken_inventory["suites"]["core"]["executions"][0]
        broken_inventory["suites"]["core"]["executions"].append(dup_core)
        # 2. Duplicate execution + conflicting metric key across catalog families
        core_fams = [
            f for f in broken_catalog["families"]
            if f.get("unit") == "core" and (f.get("evidence") or {}).get("kind") == "coverage"
        ]
        exec_fams = [f for f in core_fams if f["evidence"].get("executions")]
        self.assertGreaterEqual(len(exec_fams), 2)
        first_exec = exec_fams[0]["evidence"]["executions"][0]
        exec_fams[1]["evidence"]["executions"].append(first_exec)
        metric_fam = next(f for f in core_fams if f["evidence"].get("metrics"))
        other_fam = next(f for f in core_fams if f is not metric_fam)
        metric_key = next(iter(metric_fam["evidence"]["metrics"]))
        other_fam["evidence"].setdefault("metrics", {})[metric_key] = 999999

        errors = check_consistency(broken_catalog, broken_inventory, self.families, self.executions)
        joined = "\n".join(errors)
        self.assertIn("Duplicate executions in unit-inventory.json for suite 'core'", joined)
        self.assertIn("Duplicate executions across families in test-catalog.toml for suite 'core'", joined)
        self.assertIn("Duplicate metric keys across families in test-catalog.toml for suite 'core'", joined)

    def test_reordered_harness_families_are_rejected(self):
        broken_catalog = json.loads(json.dumps(self.catalog))
        harness_indices = [
            i for i, f in enumerate(broken_catalog["families"])
            if f.get("unit") == "harness"
        ]
        self.assertGreaterEqual(len(harness_indices), 2)
        i0, i1 = harness_indices[-2], harness_indices[-1]
        broken_catalog["families"][i0], broken_catalog["families"][i1] = (
            broken_catalog["families"][i1],
            broken_catalog["families"][i0],
        )
        errors = check_consistency(broken_catalog, self.inventory, self.families, self.executions)
        joined = "\n".join(errors)
        self.assertIn("Harness family order drift vs test-catalog.toml", joined)
        self.assertIn(f"first mismatch at index {len(harness_indices) - 2}", joined)


if __name__ == "__main__":
    unittest.main()
