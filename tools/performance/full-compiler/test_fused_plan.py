import json
from pathlib import Path
import sys
import tempfile
import tomllib
import unittest

sys.path.insert(0, str(Path(__file__).resolve().parents[2] / 'shared'))
import manifest_toml

from fused_plan import checked_crate, partition, write_plan
from qualify import ghc_reported_phase_ms


def unpack(text):
    result = []
    while text:
        count, _, text = text.partition(':')
        size = int(count)
        if len(text) < size:
            raise ValueError('truncated field')
        result.append(text[:size])
        text = text[size:]
    return result


class FusedPlanTests(unittest.TestCase):
    def setUp(self):
        temp = tempfile.TemporaryDirectory()
        self.addCleanup(temp.cleanup)
        self.root = Path(temp.name).resolve()
        self.sources = []
        for name, dependencies in [('Leaf', []), ('Left', ['Leaf']), ('Right', ['Leaf'])]:
            directory = self.root / name
            directory.mkdir()
            self.add_source(directory, name)
            self.manifest(directory, name, {d: '../' + d for d in dependencies},
                          library={'modules': {name: name + '.hs', 'Unused' + name: 'Unused.hs'}})
        self.add_source(self.root, 'Main')
        self.manifest(self.root, 'compiler', {'Left': 'Left', 'Right': 'Right', 'Other': 'other'},
                      executables={'emlf': {'main': 'Main.hs', 'modules': {}, 'dependencies': ['Right', 'Left']}})
        self.workload = {'entry': 'Main', 'modules': self.sources}

    def manifest(self, directory, name, dependencies, **fields):
        data = {'name': name, 'version': '1', 'dependencies': {d: {'path': path} for d, path in dependencies.items()},
                **fields}
        manifest_toml.write(directory / 'mlf.toml', data)

    def add_source(self, directory, name):
        path = directory / (name + '.hs')
        path.write_text('module ' + name + ' where\n')
        self.sources.append({'module': name, 'source': str(path)})

    def test_historical_inputs_require_exact_archive_revision(self):
        current, paths = partition(self.root, self.workload)
        for path in paths:
            package = tomllib.loads(path.read_text(encoding='utf-8'))
            path.with_name('mlf-package.json').write_text(json.dumps(package))
            path.unlink()
        with self.assertRaises(FileNotFoundError):
            partition(self.root, self.workload)
        for revision in ('13751c08c807a64a5790381f4c14bb085f1da888',
                         '67261eb15c88d3f88dc1d0906e71467cb5f3a9b3',
                         '12661950e73943b1272188d3e59683650ea42fb6'):
            archived, _ = partition(self.root, dict(self.workload, baseline_ref=revision))
            self.assertEqual(archived, current)

    def test_plan_has_exact_module_ownership_and_a_single_diamond_dependency(self):
        rows, manifests = partition(self.root, self.workload)
        self.assertEqual([list(r['modules']) for r in rows], [['Leaf'], ['Left'], ['Right'], ['Main']])
        self.assertEqual(len(manifests), 4)
        output = self.root / 'build λ'
        crates, inputs = write_plan(output, rows, 'Main', '/fixed/builtin')
        self.assertEqual(len(inputs), 5)
        marker, entries = unpack((output/'build.plan').read_text(encoding='utf-8'))
        self.assertEqual(marker, 'MLF-CRATE-PLAN-1')
        self.assertEqual([unpack(step)[1] for step in unpack(entries)], [c['prefix'] for c in crates[:-1]])
        for index, parents in enumerate([[], [0], [0], [1, 2]]):
            unit = Path(crates[index]['prefix'])
            fields = unpack((unit.parent/'crate.spec').read_text(encoding='utf-8'))
            self.assertEqual(fields[:4], ['MLF-CRATE-1', rows[index]['id'], 'Main' if index == 3 else '', 'false'])
            self.assertEqual(unpack(fields[5]), ['/fixed/builtin.mlfci', *[crates[j]['prefix'] + '.mlfci' for j in parents]])
            self.assertEqual(dict(map(unpack, unpack(fields[4]))), rows[index]['modules'])
            self.assertEqual(list(Path(fields[6]).iterdir()), [])
            self.assertFalse(unit.with_suffix('.mlfci').exists())
        with self.assertRaises(FileExistsError):
            write_plan(output, rows, 'Main', '/fixed/builtin')

    def test_production_id_preserves_crate_boundaries_and_edges(self):
        historical, manifests = partition(self.root, self.workload)
        matched, consumed = partition(self.root, self.workload, production_target=True)
        self.assertEqual(manifests, consumed)
        self.assertEqual(historical[-1]['id'], 'compiler/1/target-e-emlf')
        self.assertEqual(matched[-1]['id'], 'compiler/1/target-emlf')
        self.assertEqual(matched, [*historical[:-1], {**historical[-1], 'id': matched[-1]['id']}])

    def test_missing_module_rejected(self):
        self.add_source(self.root, 'Missing')
        with self.assertRaisesRegex(ValueError, 'entire frozen import closure'):
            partition(self.root, self.workload)

    def test_manifest_cannot_substitute_different_source_for_the_same_name(self):
        self.sources[0]['source'] = self.sources[1]['source']
        with self.assertRaisesRegex(ValueError, 'package ownership'):
            partition(self.root, self.workload)

    def test_cycle_rejected_before_compilation(self):
        self.manifest(self.root/'Leaf', 'Leaf', {'Left': '../Left'}, library={'modules': {}})
        with self.assertRaisesRegex(ValueError, 'cyclic'):
            partition(self.root, self.workload)

    def test_receipt_checks_actual_metadata_and_every_group(self):
        row = {'id': 'test/1/library', 'modules': {'One': '/one', 'Two': '/two'}}
        group = {'id': 'g', 'members': ['x'], 'cached': False}
        q = {'format': 1, 'crate': row['id'], 'semantic_fingerprint': 'hash',
             'reused_groups': 0, 'inferred_groups': 1, 'groups': [group]}
        desc = 'crate test/1/library\ninterface hash\nmodule Two\n  export x\nmodule One\n'
        self.assertEqual(checked_crate(row, q, desc), [{'id': 'g', 'members': ['x']}])
        for damaged in [desc.replace('Two', 'One'), desc.replace('Two', 'Three'),
                        desc.replace('interface hash', 'interface wrong')]:
            with self.subTest(description=damaged), self.assertRaises(ValueError):
                checked_crate(row, q, damaged)
        for changes in [{'crate': 'other'}, {'reused_groups': 1}, {'inferred_groups': 2},
                        {'inferred_groups': 2, 'groups': [group, group]},
                        {'groups': [{**group, 'cached': True}]}]:
            with self.subTest(report=changes), self.assertRaises(ValueError):
                checked_crate(row, {**q, **changes}, desc)
        empty = {**q, 'groups': [], 'inferred_groups': 0}
        self.assertEqual(checked_crate(row, empty, desc), [])
        with self.assertRaises(ValueError):
            checked_crate(row, empty, desc, executable=True)

    def test_phase_summary_uses_completed_ghc_timers(self):
        log = ('*** Simplifier [Main]:\n'
               '!!! Simplifier [Main]: finished in 1.23 milliseconds, allocated 0.1 megabytes\n'
               '!!! Simplifier [Other]: finished in 2.01 milliseconds, allocated 1.0 megabytes\n'
               '!!! systool:linker: finished in 0.67 milliseconds, allocated 0.3 megabytes\n')
        self.assertEqual(ghc_reported_phase_ms(log), {'Simplifier': 3.24, 'systool:linker': 0.67})


if __name__ == '__main__':
    unittest.main()
