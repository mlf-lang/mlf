#!/usr/bin/env python3
"""Check the hosted partition and its per-case backend evidence."""
import json
from pathlib import Path
import re
import tempfile
import unittest

from backend_shard import CAMPAIGN_SECONDS, FAMILY_SECONDS, case_inventory, partition, verify_execution


class HostedBackendTests(unittest.TestCase):
    def test_catalog_partition(self):
        catalog = json.loads(Path("tests/test-catalog.json").read_text())
        families = [family for family in catalog["families"] if family["unit"] == "backends"]
        original = case_inventory(families)
        groups = partition(families)
        self.assertEqual((len(groups), len(families), len(original)), (len(CAMPAIGN_SECONDS), len(FAMILY_SECONDS), 541))
        self.assertEqual((len(groups), len(families)), (8, 53))
        suite_source = Path("tests/Tests/BackendSuite.emlf").read_text()
        match = re.search(r'^familyNames = O\.words "([^"]+)"', suite_source, re.M)
        self.assertIsNotNone(match)
        suite_families = match.group(1).split()
        self.assertEqual(suite_families, [family["id"] for family in families])
        self.assertEqual(re.findall(r'\(,\) "(backends/[^"]+)"', suite_source), suite_families)
        seen = {}
        for group in groups:
            cases = case_inventory(group)
            self.assertGreater(sum(n for _, n in cases.values()), 0)
            self.assertTrue(seen.keys().isdisjoint(cases))
            seen.update(cases)
        self.assertEqual(seen, original)
        self.assertEqual(sum(n for _, n in seen.values()), 599)

    def setUp(self):
        self.directory = Path(self.enterContext(tempfile.TemporaryDirectory()))
        self.matrix = self.directory / "matrix-compact-gc"
        self.matrix.mkdir()
        self.expected = {"id/a": ("multi", 2), "id/b": ("component", 0)}
        cases = [{"event": "start", "total": 541}]
        cases.extend({"event": "case", "status": "passed", "id": identity, "name": label}
                     for identity, (label, _) in self.expected.items())
        (self.directory / "compact-gc.cases.jsonl").write_text("".join(json.dumps(row) + "\n" for row in cases))
        rows = []
        for i in range(2):
            rows.append({"index": i, "label": "multi", "backends": ["interpreter", "llvm"]})
            for backend in rows[-1]["backends"]:
                self.write_observation(i, backend)
        (self.matrix / "rows.jsonl").write_text("".join(json.dumps(row) + "\n" for row in rows))

    def write_observation(self, index, driver, **updates):
        obs = {"case_id": "id/a", "coordinate": index, "backend": driver, "label": "multi", "status": "observed"}
        (self.matrix / f"case-{index}-{driver}.observation.json").write_text(json.dumps({**obs, **updates}))

    def verify(self):
        return verify_execution(self.directory, self.expected, 541)

    def test_component_and_multiline_fixture(self):
        self.assertEqual(self.verify(), 2)

    def test_invalid_pair(self):
        for change in ({"coordinate": 0}, {"coordinate": 2}, {"case_id": "id/b"}, {"label": "component"},
                       {"status": "started"}, {"backend": "llvm"}):
            with self.subTest(change=change), self.assertRaises(ValueError):
                self.write_observation(1, "interpreter", **change)
                self.verify()
            self.write_observation(1, "interpreter")

    def test_peer_coordinate_mismatch(self):
        self.write_observation(0, "llvm", coordinate=1)
        with self.assertRaisesRegex(ValueError, "Unpaired"):
            self.verify()

    def test_missing_or_extra_observation(self):
        path = self.matrix / "case-1-llvm.observation.json"
        path.unlink()
        with self.assertRaises(ValueError):
            self.verify()
        self.write_observation(1, "llvm")
        self.write_observation(2, "llvm")
        with self.assertRaises(ValueError):
            self.verify()


if __name__ == "__main__":
    unittest.main()
