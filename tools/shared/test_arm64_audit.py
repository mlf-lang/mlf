"""Offline negative controls for claimed in-process Darwin arm64 builds."""

from copy import deepcopy
from pathlib import Path
import struct
import tempfile
import unittest

import arm64_audit as audit


def command(*argv):
    return {'argv': list(argv), 'exit_code': 0}


class DirectEvidenceTests(unittest.TestCase):
    def setUp(self):
        self.commands = [
            command('/emlf', 'build', '--emit', 'library-object', '--object', '/tmp/unit.o',
                    '/a.spec', '-o', '/a'),
            command('/clang', '-O2', '-std=c11', '-c', '/runtime.c', '-o', '/runtime.o'),
            command('/emlf', 'build', '--emit', 'object', '--object', '/program.o',
                    '--object-context', 'a' * 64, '/b.spec', '-o', '/b'),
            command('/clang', '-O2', '/program.o', '/unit.o', '/runtime.o', '-lgmp', '-o', '/emlf2'),
        ]
        self.units = [
            {'backend': audit.DIRECT, 'emitted_path': '/tmp/unit.o', 'kind': 'library-object',
             'object': {'path': '/unit.o', 'sha256': 'a' * 64}},
            {'backend': audit.DIRECT, 'emitted_path': '/program.o', 'kind': 'object',
             'object': {'path': '/program.o', 'sha256': 'b' * 64}},
        ]

    def verify(self, commands, units=None):
        audit.validate_direct(commands, '/emlf', '/clang', self.units if units is None else units,
                              runtime_source='/runtime.c', libraries=1, programs=1)

    def test_recorded_commands(self):
        self.verify(self.commands)
        for cache in ('--codegen-cache', '--object-cache', '--cache-dir', '--cache'):
            commands = deepcopy(self.commands)
            commands[2]['argv'] += [cache, '/warm']
            with self.subTest(cache=cache), self.assertRaises(ValueError):
                self.verify(commands)
        for extra in (command('/cpp-ncg', '/program.ll', '-o', '/program.o'),
                      command('/as', '/program.s', '-o', '/program.o'),
                      command('/clang', '-c', '/program.ll', '-o', '/program.o'),
                      command('/emlf', 'build', '--emit', 'llvm', '/b.spec', '-o', '/b'),
                      self.commands[0]):
            with self.subTest(extra=extra), self.assertRaises(ValueError):
                self.verify(self.commands[:3] + [extra] + self.commands[3:])
        for index in range(len(self.commands)):
            with self.assertRaises(ValueError):
                self.verify(self.commands[:index] + self.commands[index+1:])

    def test_identity_and_link_inputs(self):
        for index, key, value in [(0, 0, '/other/emlf'), (0, 3, 'library-llvm'),
                                  (0, 5, '/other/unit.o'), (1, 4, '/other.c'),
                                  (2, 7, 'incomplete'), (3, 2, '/stale.o'),
                                  (3, 3, '/runtime.o'), (3, 5, '@extra'),
                                  (3, 5, '-Wl,-force_load,/unrecorded.a')]:
            commands = deepcopy(self.commands)
            commands[index]['argv'][key] = value
            with self.subTest(value=value), self.assertRaises(ValueError):
                self.verify(commands)
        for field, value in [('backend', audit.CPP), ('kind', 'library-object'),
                             ('emitted_path', '/tmp/unit.o')]:
            units = deepcopy(self.units)
            units[1][field] = value
            with self.assertRaises(ValueError):
                self.verify(self.commands, units)

    def test_backend_selection(self):
        self.assertEqual('llvm', audit.backend_name(None, None))
        self.assertEqual('cpp-ncg', audit.backend_name(None, '/ncg'))
        self.assertEqual('mlf-ncg', audit.backend_name('mlf-ncg', None))
        for selected, tool in [('mlf-ncg', '/ncg'), ('llvm', '/ncg'), ('cpp-ncg', None), ('', None)]:
            with self.assertRaises(ValueError):
                audit.backend_name(selected, tool)

    def test_object_header(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / 'program.o'
            for magic, cpu, kind in [(0, 0, 0), (0xfeedfacf, 0x1000007, 1), (0xfeedfacf, 0x100000c, 2)]:
                path.write_bytes(struct.pack('<8I', magic, cpu, 0, kind, 1, 8, 0, 0) + bytes(8))
                with self.assertRaises(ValueError):
                    audit.object_file(path)

    def test_cold_cache_record_and_replay(self):
        with tempfile.TemporaryDirectory() as tmp:
            cache = Path(tmp)
            units, commands = deepcopy(self.units), deepcopy(self.commands)
            for i, row in enumerate(units):
                key = str(i) * 64
                folder = cache / key
                folder.mkdir()
                path = folder / Path(row['object']['path']).name
                path.write_bytes(struct.pack('<8I', 0xfeedfacf, 0x100000c, 0, 1, 1, 8, 0, 0)
                                 + struct.pack('<II', 0, 8))
                commands[-1]['argv'][3-i] = str(path)
                row.update(crate_id='crate-' + str(i), key=key, object=audit.object_file(path),
                           producer={'path': '/emlf', 'sha256': 'e'*64}, cached=False,
                           codegen=dict(backend=audit.DIRECT, target='darwin-arm64', cpu='arm64',
                                        layout='macho', codegen_id='test'),
                           runtime_abi='abi', export_abi='export', data_layout='layout',
                           exports_sha256=key, imports_sha256=key, constructor_tags_sha256=key)
            for row in commands:
                row['cwd'] = tmp
            units[-1]['queries'] = dict(backend='mlf-ncg', cache_source='retained-root',
                                        object_sha256=units[-1]['object']['sha256'], input_reused=False,
                                        optimized_reused=False, outer_cached=False)
            source = cache / 'native-target.c'
            source.touch()
            probe = command('/clang', '-O2', '-Wno-override-module', '-mno-outline',
                            '-S', '-emit-llvm', '-x', 'c', str(source), '-o', '-')
            probe.update(stdout=str(source.with_suffix('.txt')), stderr=str(source.with_suffix('.err')))
            report = {'probes': [probe], 'toolchain': {'backend': 'mlf-ncg', 'compiler': units[0]['producer'],
                                    'clang': {'path': '/clang'}, 'runtime-path': '/runtime.c',
                                    'machine': 'arm64', 'system': 'Darwin'},
                      'complete': True, 'cache_directory': tmp, 'codegen': units, 'commands': commands}
            args = ('/emlf', '/clang', '/runtime.c')
            evidence = audit.pack_trace(report, *args, libraries=1, programs=1)
            audit.validate_pack_trace(evidence, *args, libraries=1, programs=1)
            for key, value in [('input_reused', True), ('optimized_reused', True), ('outer_cached', True),
                               ('cache_source', 'emission-artifact'), ('backend', 'llvm'),
                               ('object_sha256', 'f' * 64)]:
                changed = deepcopy(report)
                changed['codegen'][-1]['queries'][key] = value
                with self.subTest(key=key), self.assertRaisesRegex(ValueError, 'codegen queries'):
                    audit.pack_trace(changed, *args, libraries=1, programs=1)
            source.write_text('int main(void) { return 0; }')
            with self.assertRaisesRegex(ValueError, 'empty C'):
                audit.pack_trace(report, *args, libraries=1, programs=1)
            source.write_bytes(b'')
            probe['argv'][-4] = 'ir'
            with self.assertRaisesRegex(ValueError, 'probe'):
                audit.validate_pack_trace(evidence, *args, libraries=1, programs=1)
            probe['argv'][-4] = 'c'
            intermediate = cache / 'program.ll'
            intermediate.touch()
            with self.assertRaisesRegex(ValueError, 'intermediate'):
                audit.pack_trace(report, *args, libraries=1, programs=1)
            intermediate.unlink()
            with path.open('ab') as stream:
                stream.write(b'unexpected data')
            with self.assertRaisesRegex(ValueError, 'digest'):
                audit.pack_trace(report, *args, libraries=1, programs=1)
            report['commands'].insert(1, {'cwd': tmp, **command('/external', 'program.ll', '-o', 'unit.o')})
            with self.assertRaisesRegex(ValueError, 'undeclared'):
                audit.pack_trace(report, *args, libraries=1, programs=1)


if __name__ == '__main__':
    unittest.main()
