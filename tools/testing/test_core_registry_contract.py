#!/usr/bin/env python3
"""Check current Core descriptors without historical source projections."""
import copy
import json
from pathlib import Path
import re
import tomllib
import unittest

from core_registry_contract import verify_contract

ROOT = Path(__file__).resolve().parents[2]


class CoreRegistryContract(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.contract = json.loads((ROOT / "tests/golden/core-registry-contract.json").read_text())
        cls.catalog = tomllib.loads((ROOT / "tests/test-catalog.toml").read_text(encoding='utf-8'))

    def test_current_public_descriptors_match_catalog(self):
        self.assertEqual(verify_contract(self.contract, self.catalog), self.contract['cases'])

    def test_renamed_id_label_and_moved_family_are_rejected(self):
        index = next(i for i, row in enumerate(self.contract['cases'])
                     if row['family'] != 'core/substring-adapter')
        for key, value in [('id', 'core/renamed/case'),
                           ('name', 'changed independent label'),
                           ('family', 'core/renamed')]:
            with self.subTest(key=key):
                contract = copy.deepcopy(self.contract)
                contract['cases'][index][key] = value
                with self.assertRaises(ValueError):
                    verify_contract(contract, self.catalog)

    def test_missing_duplicate_and_reordered_cases_are_rejected(self):
        for mutation in ('missing', 'duplicate', 'reordered'):
            with self.subTest(mutation=mutation):
                contract = copy.deepcopy(self.contract)
                rows = contract['cases']
                if mutation == 'missing':
                    rows.pop()
                elif mutation == 'duplicate':
                    rows[-1] = rows[0]
                else:
                    rows[-1], rows[-2] = rows[-2], rows[-1]
                with self.assertRaises(ValueError):
                    verify_contract(contract, self.catalog)

    def test_schema_and_unknown_fields_are_rejected(self):
        for extra in ({'schema_version': True}, {'schema_version': 2},
                      {'cases': None}, {'cases': []}, {'unexpected': 'metadata'}):
            with self.subTest(extra=extra):
                contract = copy.deepcopy(self.contract)
                contract.update(extra)
                with self.assertRaises(ValueError):
                    verify_contract(contract, self.catalog)

    def test_malformed_descriptors_are_rejected(self):
        for extra in ({'name': ''}, {'name': False}, {'family': 'other'},
                      {'id': 'core/substring-adapter/'}, {'unknown': 'field'}):
            with self.subTest(extra=extra):
                contract = copy.deepcopy(self.contract)
                contract['cases'][0].update(extra)
                with self.assertRaises(ValueError):
                    verify_contract(contract, self.catalog)

    def test_explicit_public_addition_needs_only_current_data(self):
        contract, catalog = copy.deepcopy(self.contract), copy.deepcopy(self.catalog)
        family = next(row for row in catalog['families']
                      if row['id'] == contract['cases'][-1]['family'])
        label = 'new explicit behavior case'
        family['evidence']['executions'].append(label)
        contract['cases'].append({'id': family['id'] + '/new-explicit-behavior-case',
                                  'name': label, 'family': family['id']})
        self.assertEqual(verify_contract(contract, catalog), contract['cases'])

    def test_aggregate_core_derives_inventory_from_contract_without_hardcoded_count(self):
        source = (ROOT / "tests/Tests/CompilerTests.hs").read_text()
        match = re.search(
            r"aggregateCore\s+c\s+full\s+entries\s+targets\s+inventory\s*=(.*?)pieces\s*<-",
            source,
            re.DOTALL,
        )
        self.assertIsNotNone(match, "aggregateCore body not found in tests/Tests/CompilerTests.hs")
        header = match.group(1)
        self.assertIn("tests/golden/core-registry-contract.json", header)
        self.assertIn("Coverage.registryProjection contract CorePartitions.familyNames", header)
        self.assertIsNone(
            re.search(r"S\.length\s+caseIds\s*==\s*\d+", header),
            "aggregateCore must derive its full Core case count from core-registry-contract.json, not a hardcoded integer",
        )

    def test_core_partitions_cover_every_contract_family(self):
        partitions_src = (ROOT / "tests/Tests/CorePartitions.hs").read_text()
        match = re.search(r'familyNames\s*=\s*O\.words\s*"([^"]+)"', partitions_src)
        self.assertIsNotNone(match, "CorePartitions.familyNames not found")
        partition_families = match.group(1).split()
        self.assertEqual(len(partition_families), len(set(partition_families)))
        contract_families = {row['family'] for row in self.contract['cases']}
        self.assertEqual(set(partition_families), contract_families)


if __name__ == '__main__':
    unittest.main()
