"""Fail-closed controls for the live C4 session runner, not a second old runner."""
import hashlib
import json
from pathlib import Path
import tempfile
from types import SimpleNamespace
import unittest
from unittest import mock

import run_open_file_controls as F


def require(condition, message):
    if not condition:
        raise ValueError(message)


def sha(path):
    return hashlib.sha256(Path(path).read_bytes()).hexdigest()


class FileCaseControls(unittest.TestCase):
    cases = [
        {'name': 'accepted', 'modules': {'Main': 'module Main where\nmain = 42\n'},
         'expected_type': 'Int', 'identity': 'test'},
        {'name': 'rejected', 'modules': {'Main': 'module Main where\nmain = False + 1\n'},
         'expected_type': 'reject', 'required_error_fragments': ['type mismatch']},
    ]
    oracles = {
        'accepted': {'stdout': 'PASS file checked Int\n',
                     'groups': [{'id': 'Query_116_101_115_116_z_109_97_105_110_', 'members': ['main']}]},
        'rejected': {'stdout': 'REJECT "Inference: {source:Main}:2:8: type mismatch"\n'},
    }

    def setUp(self):
        directory = tempfile.TemporaryDirectory()
        self.addCleanup(directory.cleanup)
        self.out = Path(directory.name).resolve()
        self.builtin = self.out / 'Builtin'
        self.builtin.with_suffix('.mlfci').write_bytes(b'pinned builtin interface')
        self.calls = []
        self.inputs = {}
        self.record = {'routes': {}}
        self.H = SimpleNamespace(require=require, sha=sha,
            load=lambda path: json.loads(Path(path).read_text()),
            check_pins=lambda pins: [require(sha(path) == digest, 'changed input')
                                     for path, digest in pins.items()])
        self.control = lambda *args: None

    def run_probe(self, argv, cwd, log, expected_exit):
        self.assertEqual(expected_exit, 0)
        self.calls.append((argv[0], cwd.name))
        log.mkdir()
        (log / 'stderr').write_bytes(b'')
        if argv[0] == 'viewer':
            _, prefix, target = argv
            for suffix in F.SUFFIXES:
                (target / ('audited-open' + suffix)).write_bytes(Path(str(prefix) + suffix).read_bytes())
            (target / 'session.xterm-v6.bin').write_bytes(b'linked')
            (target / 'dependency-0.mlfci').write_bytes(self.builtin.with_suffix('.mlfci').read_bytes())
            (log / 'stdout').write_bytes(b'PASS C4 public views 1 1\n')
            self.control('viewer', target, log)
            return
        _, spec, prefix, expected_type = argv
        fields = F.unpack(spec.read_text())
        source = F.unpack(F.unpack(fields[4])[0])[1]
        if expected_type == 'reject':
            (log / 'stdout').write_text(f'REJECT "Inference: {source}:2:8: type mismatch"\n')
        else:
            warm = cwd.name == 'warm'
            cache = Path(fields[6])
            self.assertEqual(cache.is_dir(), warm)
            if not warm:
                cache.mkdir()
            for suffix in F.SUFFIXES:
                Path(str(prefix) + suffix).write_bytes(('complete fixture ' + suffix).encode())
            self.write_report(prefix, warm)
            (log / 'stdout').write_bytes(b'PASS file checked Int\n')
        self.control(cwd.name, prefix, log)

    @staticmethod
    def write_report(prefix, cached):
        # Hand-build the current public owner rather than ask production.
        owner = F.pack(['MLF-OPEN-GROUP-3', 'test', F.pack([F.pack(['raw', 'main'])])])
        report = {'crate': 'test', 'inferred_groups': int(not cached), 'reused_groups': int(cached),
                  'groups': [{'id': owner, 'members': ['main'], 'cached': cached}]}
        Path(str(prefix) + '.queries').write_text(json.dumps(report))

    def run_cases(self, selected=None):
        self.H.Runner = lambda *args: SimpleNamespace(run=self.run_probe)
        with mock.patch.object(F, 'load_cases', return_value=self.cases), \
                mock.patch.object(F, 'frozen_cases', return_value=self.oracles), \
                mock.patch.object(F, 'build_views', return_value=('viewer', {})), \
                mock.patch.object(F.Comparison, 'check_builtin_path'), \
                mock.patch.object(F.Comparison, 'compare_frozen_file',
                                  return_value={'open_wire_schema': 8, 'fragment_count': 1}), \
                mock.patch.object(F, 'native_negative_controls') as negative:
            F.run_session_files(self.H, self.out, self.record, self.inputs, 'probe',
                                None, self.out, None, str(self.builtin), lambda: None, {},
                                selected=selected)
        self.assertEqual(negative.call_count, 0 if selected == 'rejected' else 1)
        self.assertTrue(self.record['routes']['session']['complete'])
        return self.record['routes']['session']['file_cases']

    def test_selected_execution_cold_repeat_warm_and_audit(self):
        rows = self.run_cases('accepted')
        self.assertEqual([row['name'] for row in rows], ['accepted'])
        self.assertEqual(self.calls, [('probe', 'cold'), ('probe', 'fresh-repeat'),
                                      ('probe', 'warm'), ('viewer', self.out.name)])
        self.assertTrue(rows[0]['same_format_fresh_fresh_and_warm_bytes_equal'])
        self.assertTrue(rows[0]['audited_open_complete_bytes_equal'])

    def test_accept_and_reject_preserve_authored_order(self):
        rows = self.run_cases()
        self.assertEqual([row['name'] for row in rows], ['accepted', 'rejected'])
        self.assertEqual(self.calls[-1], ('probe', 'cold'))
        self.assertEqual(len(self.calls), 5)

    def test_selected_reject_has_no_positive_subprocess(self):
        self.assertEqual([r['name'] for r in self.run_cases('rejected')], ['rejected'])
        self.assertEqual(self.calls, [('probe', 'cold')])

    def test_same_stdout_cannot_hide_changed_artifact(self):
        def changed(mode, prefix, log):
            if mode == 'fresh-repeat':
                prefix.with_suffix('.mlfco').write_bytes(b'changed')
        self.control = changed
        with self.assertRaisesRegex(ValueError, 'complete same-format artifact bytes'):
            self.run_cases('accepted')
        self.assertFalse(self.record['routes']['session']['complete'])

    def test_warm_cannot_hide_reinference(self):
        def changed(mode, prefix, log):
            if mode == 'warm':
                self.write_report(prefix, False)
        self.control = changed
        with self.assertRaisesRegex(ValueError, 'genuine complete warm reuse'):
            self.run_cases('accepted')

    def test_rejection_cannot_publish_artifacts_or_query_receipt(self):
        for suffix in ('.mlfco', '.mlfci', '.queries'):
            with self.subTest(suffix=suffix), tempfile.TemporaryDirectory() as tmp:
                self.out = Path(tmp).resolve()
                self.control = lambda mode, prefix, log: prefix.with_suffix(suffix).write_bytes(b'bad')
                with self.assertRaisesRegex(ValueError, 'rejection publishes neither artifacts nor'):
                    self.run_cases('rejected')

    def test_rejection_requires_exact_phase_location_and_message(self):
        self.control = lambda mode, prefix, log: (log / 'stdout').write_bytes(b'REJECT "type mismatch"\n')
        with self.assertRaisesRegex(ValueError, 'complete frozen diagnostics'):
            self.run_cases('rejected')

    def test_cached_result_is_not_fresh_inference(self):
        self.control = lambda mode, prefix, log: self.write_report(prefix, True)
        with self.assertRaisesRegex(ValueError, 'genuinely fresh inference'):
            self.run_cases('accepted')

    def test_failed_execution_propagates_without_passing_receipt(self):
        self.control = mock.Mock(side_effect=RuntimeError('producer failed'))
        with self.assertRaisesRegex(RuntimeError, 'producer failed'):
            self.run_cases('accepted')
        self.assertFalse(self.record['routes']['session']['complete'])
        self.assertFalse(self.record['routes']['session']['file_cases'][0]['complete'])

    def test_unknown_selection_fails_before_any_execution(self):
        with self.assertRaisesRegex(ValueError, 'at least one authored case selected'):
            self.run_cases('missing')
        self.assertEqual(self.calls, [])

    def test_rebuilt_dependency_snapshot_must_be_exact_pinned_input(self):
        def changed(mode, prefix, log):
            if mode == 'viewer':
                (prefix / 'dependency-0.mlfci').write_bytes(b'altered')
        self.control = changed
        with self.assertRaisesRegex(ValueError, 'actual dependency snapshot'):
            self.run_cases('accepted')

    def test_audit_must_preserve_exact_bytes(self):
        def changed(mode, prefix, log):
            if mode == 'viewer':
                (prefix / 'audited-open.mlfci').write_bytes(b'altered')
        self.control = changed
        with self.assertRaisesRegex(ValueError, 'audit rebuild preserves all open bytes'):
            self.run_cases('accepted')


class ReferenceControls(unittest.TestCase):
    def test_frozen_inventory_and_diagnostics(self):
        authored = F.load_cases()
        frozen = F.frozen_cases(authored)
        self.assertEqual(list(frozen), [
            'polymorphic-two-uses', 'higher-rank-argument', 'project-polymorphic-field',
            'recursive-import-cycle', 'field-not-generalisable', 'annotation-mismatch',
            'missing-else', 'empty-crate-identity', 'missing-source-file'])
        self.assertEqual([frozen[name]['stdout'] for name in list(frozen)[:4]],
                         ['PASS file checked ' + t + '\n' for t in ['Bool', 'Int', 'Bool', 'Bottom']])
        self.assertEqual([len(row['units']) for row in frozen.values() if 'units' in row],
                         [4, 4, 2, 3])
        self.assertEqual(sum(row['stdout'].startswith('REJECT ') for row in frozen.values()), 5)
        del frozen
        authored[0]['modules']['Main'] += '\n'
        with self.assertRaisesRegex(ValueError, 'exact authored source inventory'):
            F.frozen_cases(authored)

    def test_unpinned_oracle_is_not_an_input(self):
        with mock.patch.object(F, 'FROZEN_SHA256', 'a' * 64):
            with self.assertRaisesRegex(ValueError, 'unexpected C4 semantic reference digest'):
                F.frozen_cases(F.load_cases())


if __name__ == '__main__':
    unittest.main()
