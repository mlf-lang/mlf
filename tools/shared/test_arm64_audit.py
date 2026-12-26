"""Offline negative controls for claimed in-process direct-object builds."""

from copy import deepcopy
from pathlib import Path
import shutil
import struct
import subprocess
import tempfile
import types
import unittest
from unittest import mock

import arm64_audit as audit
import build_native_seed as seed_builder


def command(*argv):
    return {'argv': list(argv), 'exit_code': 0}


def macho_arm64():
    return struct.pack('<8I', 0xfeedfacf, 0x100000c, 0, 1, 1, 8, 0, 0) + struct.pack('<II', 0, 8)


def elf64_object(*, ident=b'\x7fELF\x02\x01\x01' + bytes(9), e_type=1, e_machine=62, e_version=1,
                 e_phnum=0, e_shoff=128, e_ehsize=64, e_shentsize=64, e_shnum=4, e_shstrndx=3,
                 sh0_type=0, text_type=1, text_offset=64, text_size=4,
                 sym_type=2, sym_offset=72, sym_size=24, sym_link=3, sym_info=1, sym_entsize=24,
                 shstr_type=3, shstr_offset=96, shstr_bytes=b'\x00.text\x00.symtab\x00.shstrtab\x00',
                 shstr_size=None, extra_sh=None):
    strtab_size = len(shstr_bytes) if shstr_size is None else shstr_size
    ehdr = struct.pack('<16sHHIQQQIHHHHHH', ident, e_type, e_machine, e_version,
                       0, 0, e_shoff, 0, e_ehsize, 0, e_phnum, e_shentsize, e_shnum, e_shstrndx)
    body = b'\x00' * 4 + bytes(4) + bytes(24) + shstr_bytes + bytes(max(0, 32 - len(shstr_bytes)))
    if extra_sh is not None:
        return ehdr + body + extra_sh
    sh0 = struct.pack('<IIQQQQIIQQ', 0, sh0_type, 0, 0, 0, 0, 0, 0, 0, 0)
    sh_text = struct.pack('<IIQQQQIIQQ', 1, text_type, 6, 0, text_offset, text_size, 0, 0, 4, 0)
    sh_sym = struct.pack('<IIQQQQIIQQ', 7, sym_type, 0, 0, sym_offset, sym_size, sym_link, sym_info, 8, sym_entsize)
    sh_str = struct.pack('<IIQQQQIIQQ', 15, shstr_type, 0, 0, shstr_offset, strtab_size, 0, 0, 1, 0)
    return ehdr + body + sh0 + sh_text + sh_sym + sh_str


def real_clang_object(tmp_dir, target):
    clang = shutil.which('clang')
    if not clang:
        return None
    src = Path(tmp_dir) / 'probe.c'
    obj = Path(tmp_dir) / f'{target}.o'
    src.write_text('int mlf_probe(void) { return 0; }\n', encoding='utf-8')
    triple = {
        'darwin-arm64': 'arm64-apple-macos',
        'linux-arm64': 'aarch64-unknown-linux-gnu',
        'linux-x86_64': 'x86_64-unknown-linux-gnu',
        'windows-x86_64': 'x86_64-pc-windows-gnu',
    }[target]
    result = subprocess.run([clang, '--target=' + triple, '-c', str(src), '-o', str(obj)],
                            capture_output=True)
    if result.returncode != 0 or not obj.is_file():
        return None
    return obj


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

    def test_target_helpers(self):
        self.assertEqual(audit.SUPPORTED_TARGETS, ('darwin-arm64', 'linux-arm64', 'linux-x86_64', 'windows-x86_64'))
        for system, machine, expected in [
                ('Darwin', 'arm64', 'darwin-arm64'),
                ('darwin', 'aarch64', 'darwin-arm64'),
                ('Linux', 'aarch64', 'linux-arm64'),
                ('linux', 'arm64', 'linux-arm64'),
                ('Linux', 'x86_64', 'linux-x86_64'),
                ('linux', 'AMD64', 'linux-x86_64'),
                ('Windows', 'AMD64', 'windows-x86_64'),
                ('windows', 'x86_64', 'windows-x86_64'),
                ('Windows', 'arm64', None),
                ('Darwin', 'x86_64', None),
                ('Linux', 'riscv64', None),
                (None, 'x86_64', None)]:
            with self.subTest(system=system, machine=machine):
                self.assertEqual(audit.host_target(system, machine), expected)
        self.assertEqual(audit.target_args('darwin-arm64'), [])
        self.assertEqual(audit.target_args('linux-arm64'), ['--target', 'aarch64-unknown-linux-gnu'])
        self.assertEqual(audit.target_args('windows-x86_64'), ['--target', 'x86_64-pc-windows-gnu'])
        self.assertEqual(audit.OBJECT_FORMATS['windows-x86_64'], {
            'backend': 'mlf-ncg',
            'codegen_id': 'mlf-ncg-windows-x86_64-v1',
            'target': 'windows-x86_64',
            'cpu': 'x86-64-v2',
            'layout': 'coff-64-le-amd64-v1',
        })
        for triple in (
                'x86_64-pc-windows-gnu', 'x86_64-w64-windows-gnu', 'x86_64-w64-mingw32',
                'x86_64-unknown-windows-gnu', 'x86_64-windows-gnu',
                'amd64-pc-windows-gnu', 'amd64-w64-windows-gnu', 'amd64-w64-mingw32',
                'amd64-unknown-windows-gnu', 'amd64-windows-gnu'):
            self.assertEqual(audit.parse_triple(triple), 'windows-x86_64')
        for bad in ('x86_64-pc-windows-msvc', 'aarch64-pc-windows-gnu', 'i686-w64-mingw32'):
            self.assertIsNone(audit.parse_triple(bad))
        self.assertEqual(audit.target_args('linux-x86_64'), ['--target', 'x86_64-unknown-linux-gnu'])
        for bad in ('linux-riscv64', 'darwin-x86_64', None):
            with self.assertRaises(ValueError):
                audit.target_triple(bad)
            with self.assertRaises(ValueError):
                audit.target_args(bad)
        self.assertEqual(audit.OBJECT_FORMATS['linux-x86_64'], {
            'backend': 'mlf-ncg',
            'codegen_id': 'mlf-ncg-linux-x86_64-v1',
            'target': 'linux-x86_64',
            'cpu': 'x86-64-v2',
            'layout': 'elf-64-le-et-rel-v1',
        })
        for triple in (
                'arm64-apple-darwin', 'arm64-apple-darwin25.0.0', 'arm64-apple-macosx14.0',
                'arm64-apple-macos', 'aarch64-apple-darwin24.1', 'aarch64-apple-macos15'):
            self.assertEqual(audit.parse_triple(triple), 'darwin-arm64')
        for triple in (
                'aarch64-unknown-linux-gnu', 'aarch64-linux-gnu',
                'aarch64-unknown-linux-musl', 'aarch64-linux-musl',
                'arm64-unknown-linux-gnu', 'arm64-linux-gnu',
                'arm64-unknown-linux-musl', 'arm64-linux-musl'):
            self.assertEqual(audit.parse_triple(triple), 'linux-arm64')
        for triple in (
                'x86_64-unknown-linux-gnu', 'x86_64-pc-linux-gnu', 'x86_64-linux-gnu',
                'x86_64-unknown-linux-musl', 'x86_64-pc-linux-musl', 'x86_64-linux-musl',
                'amd64-unknown-linux-gnu', 'amd64-pc-linux-gnu', 'amd64-linux-gnu',
                'amd64-unknown-linux-musl', 'amd64-pc-linux-musl', 'amd64-linux-musl'):
            self.assertEqual(audit.parse_triple(triple), 'linux-x86_64')
        for bad in (
                None, '', 'aarch64-pc-linux-gnu', 'x86_64-apple-darwin',
                'x86_64-redhat-linux-gnu', 'x86_64-pc-windows-msvc',
                'i686-pc-linux-gnu', 'riscv64-unknown-linux-gnu',
                'arm64-apple-darwin25.', 'x86_64-unknown-linux-gnu-extra'):
            self.assertIsNone(audit.parse_triple(bad))

    def test_linux_elf64_objects_and_cross_format_rejection(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / 'program.o'
            path.write_bytes(elf64_object(e_machine=183))
            self.assertEqual(audit.object_file(path, target='linux-arm64')['path'], str(path))
            for wrong in ('darwin-arm64', 'linux-x86_64'):
                with self.subTest(wrong=wrong), self.assertRaises(ValueError):
                    audit.object_file(path, target=wrong)
            path.write_bytes(elf64_object(e_machine=62))
            self.assertEqual(audit.object_file(path, target='linux-x86_64')['path'], str(path))
            for wrong in ('darwin-arm64', 'linux-arm64'):
                with self.subTest(wrong=wrong), self.assertRaises(ValueError):
                    audit.object_file(path, target=wrong)
            path.write_bytes(macho_arm64())
            for wrong in ('linux-arm64', 'linux-x86_64'):
                with self.subTest(wrong=wrong), self.assertRaises(ValueError):
                    audit.object_file(path, target=wrong)
            hollow_193 = (
                struct.pack('<16sHHIQQQIHHHHHH', b'\x7fELF\x02\x01\x01' + bytes(9),
                            1, 62, 1, 0, 0, 64, 0, 64, 0, 0, 64, 2, 1)
                + bytes(64)
                + struct.pack('<IIQQQQIIQQ', 0, 3, 0, 0, 192, 1, 0, 0, 0, 0)
                + b'\x00'
            )
            bad_cases = [
                b'short',
                hollow_193,
                elf64_object(ident=b'\x7fELF\x01\x01\x01' + bytes(9)),
                elf64_object(ident=b'\x7fELF\x02\x02\x01' + bytes(9)),
                elf64_object(e_type=2),
                elf64_object(e_version=2),
                elf64_object(e_ehsize=63),
                elf64_object(e_phnum=1),
                elf64_object(e_shentsize=63),
                elf64_object(e_shnum=0),
                elf64_object(e_shnum=1, e_shstrndx=0),
                elf64_object(e_shstrndx=0),
                elf64_object(e_shstrndx=4),
                elf64_object(e_shoff=56),
                elf64_object(e_shoff=65),
                elf64_object(e_shoff=256),
                elf64_object(sh0_type=1),
                elf64_object(shstr_type=1),
                elf64_object(shstr_size=0),
                elf64_object(shstr_offset=63),
                elf64_object(shstr_offset=128, shstr_size=1),
                elf64_object(shstr_offset=384, shstr_size=1),
                elf64_object(shstr_bytes=b'x.text\x00.symtab\x00.shstrtab\x00'),
                elf64_object(shstr_bytes=b'\x00.text\x00.symtab\x00.shstrtabx'),
                elf64_object(text_offset=128, text_size=4),
                elf64_object(text_offset=72, text_size=4),
                elf64_object(text_offset=64, text_size=36),
                elf64_object(text_type=0),
                elf64_object(sym_type=0),
                elf64_object(sym_entsize=16),
                elf64_object(sym_size=20),
                elf64_object(sym_info=0),
                elf64_object(sym_link=1),
            ]
            for i, payload in enumerate(bad_cases):
                path.write_bytes(payload)
                with self.subTest(case=i), self.assertRaises(ValueError):
                    audit.object_file(path, target='linux-x86_64')
            # Real clang objects for all supported targets when clang supports them.
            emitted = 0
            for target in audit.SUPPORTED_TARGETS:
                obj = real_clang_object(tmp, target)
                if obj is None:
                    continue
                emitted += 1
                self.assertEqual(
                    audit.object_file(obj, target=target, strict_ncg=(target != 'windows-x86_64'))['path'],
                    str(obj))
                for wrong in audit.SUPPORTED_TARGETS:
                    if wrong != target:
                        with self.subTest(real=target, wrong=wrong), self.assertRaises(ValueError):
                            audit.object_file(obj, target=wrong, strict_ncg=(wrong != 'windows-x86_64'))
            self.assertGreaterEqual(emitted, 1)

    def test_target_binding_and_platform_flags(self):
        # Darwin rejects --target on both --emit-object and build --emit.
        self.assertEqual(
            audit.emitted_object(['/emlf', '--emit-object', '--object', '/p.o', '/in.mlf'], '/emlf'),
            ('probe', '/p.o'))
        for bad in (
                ['/emlf', '--emit-object', '--object', '/p.o', '--target', 'arm64-apple-macos', '/in.mlf'],
                ['/emlf', 'build', '--emit', 'object', '--object', '/p.o', '--target', 'arm64-apple-macos',
                 '/b.spec', '-o', '/b']):
            with self.subTest(bad=bad), self.assertRaises(ValueError):
                audit.emitted_object(bad, '/emlf', target='darwin-arm64')

        for target, triple in [('linux-arm64', 'aarch64-unknown-linux-gnu'),
                               ('linux-x86_64', 'x86_64-unknown-linux-gnu')]:
            other = 'x86_64-unknown-linux-gnu' if target == 'linux-arm64' else 'aarch64-unknown-linux-gnu'
            self.assertEqual(
                audit.emitted_object(
                    ['/emlf', '--emit-object', '--object', '/p.o', '--target', triple, '/in.mlf'],
                    '/emlf', target=target),
                ('probe', '/p.o'))
            self.assertEqual(
                audit.emitted_object(
                    ['/emlf', 'build', '--emit', 'object', '--object', '/p.o', '--target', triple,
                     '--steps', '/b.plan', '/b.spec', '-o', '/b'],
                    '/emlf', target=target),
                ('object', '/p.o'))
            for bad in (
                    ['/emlf', '--emit-object', '--object', '/p.o', '/in.mlf'],
                    ['/emlf', '--emit-object', '--object', '/p.o', '--target', other, '/in.mlf'],
                    ['/emlf', 'build', '--emit', 'object', '--object', '/p.o', '/b.spec', '-o', '/b'],
                    ['/emlf', 'build', '--emit', 'object', '--object', '/p.o', '--target', other,
                     '/b.spec', '-o', '/b'],
                    ['/emlf', 'build', '--emit', 'object', '--object', '/p.o', f'--target={triple}',
                     '/b.spec', '-o', '/b'],
                    ['/emlf', 'build', '--emit', 'object', '--object', '/p.o', '--target', triple,
                     '--target', triple, '/b.spec', '-o', '/b'],
                    ['/emlf', 'build', '--emit', 'object', '--object', '/p.o', '--steps', '/b.plan',
                     '--target', triple, '/b.spec', '-o', '/b']):
                with self.subTest(target=target, bad=bad), self.assertRaises(ValueError):
                    audit.emitted_object(bad, '/emlf', target=target)

        # -Wl,-stack_size,0x10000000 is Darwin-only.
        darwin_cmds = deepcopy(self.commands)
        darwin_cmds[3]['argv'].insert(4, '-Wl,-stack_size,0x10000000')
        audit.validate_direct(darwin_cmds, '/emlf', '/clang', self.units,
                              runtime_source='/runtime.c', libraries=1, programs=1, target='darwin-arm64')
        for target, triple in [('linux-arm64', 'aarch64-unknown-linux-gnu'),
                               ('linux-x86_64', 'x86_64-unknown-linux-gnu')]:
            linux_cmds = deepcopy(self.commands)
            linux_cmds[0]['argv'][6:6] = ['--target', triple]
            linux_cmds[2]['argv'][6:6] = ['--target', triple]
            audit.validate_direct(linux_cmds, '/emlf', '/clang', self.units,
                                  runtime_source='/runtime.c', libraries=1, programs=1, target=target)
            with_stack = deepcopy(linux_cmds)
            with_stack[3]['argv'].insert(4, '-Wl,-stack_size,0x10000000')
            with self.subTest(target=target, flag='stack_size'), self.assertRaises(ValueError):
                audit.validate_direct(with_stack, '/emlf', '/clang', self.units,
                                      runtime_source='/runtime.c', libraries=1, programs=1, target=target)
            with_x86 = deepcopy(linux_cmds)
            with_x86[1]['argv'][3:3] = ['-fno-plt', '-march=x86-64-v3']
            if target == 'linux-x86_64':
                audit.validate_direct(with_x86, '/emlf', '/clang', self.units,
                                      runtime_source='/runtime.c', libraries=1, programs=1, target=target)
            else:
                with self.subTest(target=target, flag='x86-runtime'), self.assertRaises(ValueError):
                    audit.validate_direct(with_x86, '/emlf', '/clang', self.units,
                                          runtime_source='/runtime.c', libraries=1, programs=1, target=target)
        darwin_x86 = deepcopy(self.commands)
        darwin_x86[1]['argv'][3:3] = ['-fno-plt', '-march=x86-64-v3']
        with self.assertRaises(ValueError):
            audit.validate_direct(darwin_x86, '/emlf', '/clang', self.units,
                                  runtime_source='/runtime.c', libraries=1, programs=1, target='darwin-arm64')

    def test_frame_pointer_flag_is_linux_runtime_only(self):
        for target in audit.SUPPORTED_TARGETS:
            commands = deepcopy(self.commands)
            for i in (0, 2):
                commands[i]['argv'][6:6] = audit.target_args(target)
            opts = dict(runtime_source='/runtime.c', libraries=1, programs=1,
                        target=target, producer_os='posix')
            audit.validate_direct(commands, '/emlf', '/clang', self.units, **opts)
            commands[1]['argv'].insert(3, '-fno-omit-frame-pointer')
            if target in ('linux-x86_64', 'linux-arm64'):
                audit.validate_direct(commands, '/emlf', '/clang', self.units, **opts)
                commands[3]['argv'].insert(2, '-fno-omit-frame-pointer')
                with self.subTest(target=target), self.assertRaisesRegex(ValueError, 'linker input'):
                    audit.validate_direct(commands, '/emlf', '/clang', self.units, **opts)
            else:
                with self.subTest(target=target), self.assertRaisesRegex(ValueError, 'C runtime'):
                    audit.validate_direct(commands, '/emlf', '/clang', self.units, **opts)

    def test_probe_flags_by_target(self):
        def make_probe(extra):
            return {**command('/clang', '-O2', '-Wno-override-module', *extra,
                              '-S', '-emit-llvm', '-x', 'c', '/tmp/native-target.c', '-o', '-'),
                    'stdout': '/tmp/native-target.txt', 'stderr': '/tmp/native-target.err'}

        for target, allowed, rejected in [
                ('darwin-arm64', ([], ['-mno-outline']), (['-fno-plt', '-march=x86-64-v3'],)),
                ('linux-arm64', ([],), (['-mno-outline'], ['-fno-plt', '-march=x86-64-v3'])),
                ('linux-x86_64', ([], ['-fno-plt', '-march=x86-64-v3']), (['-mno-outline'], ['-fno-plt']))]:
            for extra in allowed:
                audit.validate_probe([make_probe(extra)], '/clang', target=target)
            for extra in (*rejected, ['-fno-omit-frame-pointer']):
                with self.subTest(target=target, extra=extra), self.assertRaises(ValueError):
                    audit.validate_probe([make_probe(extra)], '/clang', target=target)

    def test_linux_pack_trace_and_unsupported_host(self):
        for system, machine, target, e_machine, probe_extra in [
                ('Linux', 'aarch64', 'linux-arm64', 183, []),
                ('Linux', 'x86_64', 'linux-x86_64', 62, ['-fno-plt', '-march=x86-64-v3'])]:
            with tempfile.TemporaryDirectory() as tmp:
                cache = Path(tmp)
                units, commands = deepcopy(self.units), deepcopy(self.commands)
                triple = audit.target_triple(target)
                commands[0]['argv'][6:6] = ['--target', triple]
                commands[2]['argv'][6:6] = ['--target', triple]
                commands[1]['argv'][3:3] = [*probe_extra, '-fno-omit-frame-pointer']
                for i, row in enumerate(units):
                    key = str(i) * 64
                    folder = cache / key
                    folder.mkdir()
                    path = folder / Path(row['object']['path']).name
                    path.write_bytes(elf64_object(e_machine=e_machine))
                    commands[-1]['argv'][3 - i] = str(path)
                    row.update(crate_id='crate-' + str(i), key=key,
                               object=audit.object_file(path, target=target),
                               producer={'path': '/emlf', 'sha256': 'e' * 64}, cached=False,
                               codegen=dict(audit.OBJECT_FORMATS[target]),
                               runtime_abi='abi', export_abi='export', data_layout='layout',
                               exports_sha256=key, imports_sha256=key, constructor_tags_sha256=key)
                for row in commands:
                    row['cwd'] = tmp
                units[-1]['queries'] = dict(backend='mlf-ncg', cache_source='retained-root',
                                            object_sha256=units[-1]['object']['sha256'], input_reused=False,
                                            optimized_reused=False, outer_cached=False)
                source = cache / 'native-target.c'
                source.touch()
                probe = command('/clang', '-O2', '-Wno-override-module', *probe_extra,
                                '-S', '-emit-llvm', '-x', 'c', str(source), '-o', '-')
                probe.update(stdout=str(source.with_suffix('.txt')), stderr=str(source.with_suffix('.err')))
                report = {'probes': [probe],
                          'toolchain': {'backend': 'mlf-ncg', 'compiler': units[0]['producer'],
                                        'clang': {'path': '/clang'}, 'runtime-path': '/runtime.c',
                                        'machine': machine, 'system': system},
                          'complete': True, 'cache_directory': tmp, 'codegen': units, 'commands': commands}
                args = ('/emlf', '/clang', '/runtime.c')
                evidence = audit.pack_trace(report, *args, libraries=1, programs=1)
                self.assertEqual(audit.pack_trace(report, *args, libraries=1, programs=1, target=target), evidence)
                audit.validate_pack_trace(evidence, *args, libraries=1, programs=1, target=target)
                other = 'linux-x86_64' if target == 'linux-arm64' else 'linux-arm64'
                with self.assertRaises(ValueError):
                    audit.validate_pack_trace(evidence, *args, libraries=1, programs=1, target=other)
                for bad_target in (other, 'darwin-arm64'):
                    with self.subTest(bad_target=bad_target), self.assertRaisesRegex(ValueError, 'target'):
                        audit.pack_trace(report, *args, libraries=1, programs=1, target=bad_target)
                # P2-B: synchronized tampering of cpu/layout/codegen_id across all rows must be rejected.
                for field, value in (('cpu', 'generic'), ('layout', 'elf64'), ('codegen_id', 'test')):
                    tampered = deepcopy(evidence)
                    for row in tampered['units']:
                        row['codegen'][field] = value
                    with self.subTest(tampered=field), self.assertRaises(ValueError):
                        audit.validate_pack_trace(tampered, *args, libraries=1, programs=1, target=target)
                with self.assertRaisesRegex(ValueError, 'unsupported direct target'):
                    audit.pack_trace(report, *args, libraries=1, programs=1, target='linux-riscv64')
                for bad_host in [('Linux', 'riscv64'), ('Darwin', 'x86_64'), ('FreeBSD', 'amd64')]:
                    changed = deepcopy(report)
                    changed['toolchain'].update(system=bad_host[0], machine=bad_host[1])
                    with self.subTest(bad_host=bad_host), self.assertRaises(ValueError):
                        audit.pack_trace(changed, *args, libraries=1, programs=1)

    def test_build_native_seed_host_guard(self):
        with tempfile.TemporaryDirectory() as tmp:
            existing = Path(tmp)
            # Passing the guard reaches output.mkdir(exist_ok=False) and raises FileExistsError.
            for system, machine in [('Darwin', 'arm64'), ('Linux', 'aarch64'), ('Linux', 'x86_64')]:
                with (mock.patch.object(seed_builder.platform, 'system', return_value=system),
                      mock.patch.object(seed_builder.platform, 'machine', return_value=machine)):
                    with self.assertRaises(FileExistsError):
                        seed_builder.build(existing, 'native-tools', None, backend=audit.DIRECT)
                    with self.assertRaisesRegex(ValueError, 'mlf-ncg requires a native seed'):
                        seed_builder.build(existing, 'hosted', None, backend=audit.DIRECT)
            for system, machine in [('Linux', 'riscv64'), ('Darwin', 'x86_64')]:
                with (mock.patch.object(seed_builder.platform, 'system', return_value=system),
                      mock.patch.object(seed_builder.platform, 'machine', return_value=machine)):
                    with self.assertRaisesRegex(ValueError, 'mlf-ncg requires a native seed'):
                        seed_builder.build(existing, 'native-tools', None, backend=audit.DIRECT)
            with (mock.patch.object(seed_builder.platform, 'system', return_value='Darwin'),
                  mock.patch.object(seed_builder.platform, 'machine', return_value='arm64')):
                with self.assertRaises(FileExistsError):
                    seed_builder.build(existing, 'native-tools', None, ncg=Path('/ncg'), backend=audit.CPP)
                with self.assertRaisesRegex(ValueError, 'cpp-ncg requires a native Darwin arm64 seed'):
                    seed_builder.build(existing, 'hosted', None, ncg=Path('/ncg'), backend=audit.CPP)
            for system, machine in [('Linux', 'x86_64'), ('Linux', 'aarch64'), ('Darwin', 'x86_64')]:
                with (mock.patch.object(seed_builder.platform, 'system', return_value=system),
                      mock.patch.object(seed_builder.platform, 'machine', return_value=machine)):
                    with self.assertRaisesRegex(ValueError, 'cpp-ncg requires a native Darwin arm64 seed'):
                        seed_builder.build(existing, 'native-tools', None, ncg=Path('/ncg'), backend=audit.CPP)

    def test_build_native_seed_stage0_o2_and_ghc_jobs(self):
        for cpus, expected in [(1, 1), (2, 2), (3, 2), (4, 4), (16, 4)]:
            with self.subTest(cpus=cpus):
                self.assertEqual(seed_builder.default_ghc_jobs(cpus), expected)
        for bad_cpus in (0, -1, True, '4'):
            with self.subTest(bad_cpus=bad_cpus), self.assertRaises(ValueError):
                seed_builder.default_ghc_jobs(bad_cpus)

        with mock.patch.object(seed_builder.os, 'sched_getaffinity', return_value={0, 1, 2}, create=True):
            self.assertEqual(seed_builder.available_cpu_count(), 3)
            self.assertEqual(seed_builder.default_ghc_jobs(), 2)
        with mock.patch.object(seed_builder.os, 'sched_getaffinity', return_value=set(), create=True):
            self.assertEqual(seed_builder.available_cpu_count(), 1)
            self.assertEqual(seed_builder.default_ghc_jobs(), 1)
        for cpu_count, expected_cpus, expected_jobs in [(8, 8, 4), (3, 3, 2), (None, 1, 1), (0, 1, 1)]:
            with (self.subTest(affinity_error=cpu_count),
                  mock.patch.object(seed_builder.os, 'sched_getaffinity',
                                    side_effect=OSError('no affinity'), create=True),
                  mock.patch.object(seed_builder.os, 'cpu_count', return_value=cpu_count)):
                self.assertEqual(seed_builder.available_cpu_count(), expected_cpus)
                self.assertEqual(seed_builder.default_ghc_jobs(), expected_jobs)
        for cpu_count, expected_cpus, expected_jobs in [(3, 3, 2), (8, 8, 4), (None, 1, 1), (0, 1, 1)]:
            with (self.subTest(no_affinity=cpu_count),
                  mock.patch.object(seed_builder, 'os',
                                    types.SimpleNamespace(cpu_count=lambda c=cpu_count: c))):
                self.assertEqual(seed_builder.available_cpu_count(), expected_cpus)
                self.assertEqual(seed_builder.default_ghc_jobs(), expected_jobs)

        class StopAfterStage0(RuntimeError):
            pass

        for affinity, expected_jobs in [({0, 1, 2}, '2'), ({0, 1, 2, 3}, '4')]:
            with self.subTest(build_affinity=sorted(affinity)), tempfile.TemporaryDirectory() as tmp:
                output = Path(tmp) / 'seed'
                seen = []

                def fake_run(argv, **kwargs):
                    seen.append(argv)
                    raise StopAfterStage0()

                with (mock.patch.object(seed_builder.platform, 'system', return_value='Linux'),
                      mock.patch.object(seed_builder.platform, 'machine', return_value='x86_64'),
                      mock.patch.object(seed_builder.os, 'sched_getaffinity',
                                        return_value=affinity, create=True),
                      mock.patch.object(seed_builder.subprocess, 'check_output', return_value='0' * 40 + '\n'),
                      mock.patch.object(seed_builder.subprocess, 'run', side_effect=fake_run)):
                    with self.assertRaises(StopAfterStage0):
                        seed_builder.build(output, 'native-tools', None, backend=audit.DIRECT)
                self.assertEqual(len(seen), 1)
                self.assertEqual(seen[0][1:], [
                    '-B', str(seed_builder.ROOT / 'tools/shared/build.py'),
                    '--bootstrap-only', '--optimization', '2', '--ghc-jobs', expected_jobs,
                    '--build-dir', str(output / 'stage0'),
                ])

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
                           codegen=dict(audit.OBJECT_FORMATS['darwin-arm64']),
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
            self.assertEqual(audit.pack_trace(report, *args, libraries=1, programs=1, target='darwin-arm64'), evidence)
            with self.assertRaisesRegex(ValueError, 'target'):
                audit.pack_trace(report, *args, libraries=1, programs=1, target='linux-x86_64')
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

    def test_coff64_structure_positive_and_negatives(self):
        def build_coff(machine=0x8664, timestamp=0, raw_text=b'\xc3\xe8\x00\x00\x00\x00',
                       relocs=None, ovfl=False, sec_name=b'.text\x00\x00\x00',
                       sym_sec=1, sym_naux=0, strtab=None, rela_off_override=None):
            if relocs is None:
                relocs = [(2, 0, 4)]
            raw_off = 60
            rela_off = raw_off + len(raw_text) if rela_off_override is None else rela_off_override
            rel_bytes = bytearray()
            if ovfl:
                rel_bytes.extend(struct.pack('<IIH', len(relocs) + 1, 0, 0))
            for va, sym, ty in relocs:
                rel_bytes.extend(struct.pack('<IIH', va, sym, ty))
            sym_off = max(raw_off + len(raw_text), rela_off + len(rel_bytes))
            sym = struct.pack('<8sIHHBB', b'main\x00\x00\x00\x00', 0, sym_sec, 0x20, 2, sym_naux)
            str_data = struct.pack('<I', 4) if strtab is None else strtab
            nrel_field = 0xFFFF if ovfl else len(relocs)
            sflags = 0x20 | 0x40 | (0x01000000 if ovfl else 0)
            hdr = struct.pack('<HHIIIHH', machine, 1, timestamp, sym_off, 1, 0, 0)
            sec = struct.pack('<8sIIIIIIHHI', sec_name, 0, 0, len(raw_text), raw_off, rela_off, 0, nrel_field, 0, sflags)
            body = bytearray(hdr + sec + raw_text)
            if len(body) < rela_off:
                body.extend(b'\x00' * (rela_off - len(body)))
            body.extend(rel_bytes)
            if len(body) < sym_off:
                body.extend(b'\x00' * (sym_off - len(body)))
            body.extend(sym)
            body.extend(str_data)
            return bytes(body)

        good = build_coff()
        summary = audit.validate_coff64_structure('good.obj', good, strict_ncg=True)
        self.assertEqual(summary['total_relocs'], 1)
        self.assertEqual(summary['rel32_zero_checked'], 1)

        with tempfile.TemporaryDirectory() as tmp:
            p = Path(tmp) / 'good.obj'
            p.write_bytes(good)
            rec = audit.object_file(p, target='windows-x86_64')
            self.assertEqual(rec['path'], str(p))
            with self.assertRaises(ValueError):
                audit.object_file(p, target='linux-x86_64')

        ovfl_good = build_coff(relocs=[(2, 0, 4)] * 65536, ovfl=True)
        self.assertTrue(audit.validate_coff64_structure('ovfl.obj', ovfl_good, strict_ncg=True)['sections']['.text']['overflow'])

        for label, bad in [
            ('bad-machine', build_coff(machine=0xAA64)),
            ('nonzero-timestamp', build_coff(timestamp=123)),
            ('nonzero-rel32', build_coff(raw_text=b'\xc3\xe8\x01\x00\x00\x00')),
            ('overlap-relocs', build_coff(rela_off_override=61)),
            ('bad-sym-sec', build_coff(sym_sec=9)),
            ('aux-overflow', build_coff(sym_naux=1)),
            ('bad-strtab-size', build_coff(strtab=struct.pack('<I', 99))),
            ('reloc-oob', build_coff(relocs=[(4, 0, 4)])),
            ('non-ncg-reloc', build_coff(relocs=[(2, 0, 3)])),
            ('signed-long-sec-name', build_coff(sec_name=b'/+4\x00\x00\x00\x00\x00', strtab=struct.pack('<I', 10) + b'.text\x00')),
            ('empty-long-sec-name', build_coff(sec_name=b'/4\x00\x00\x00\x00\x00\x00', strtab=struct.pack('<I', 5) + b'\x00')),
        ]:
            with self.subTest(case=label), self.assertRaises(ValueError):
                audit.validate_coff64_structure(label, bad, strict_ncg=True)

        # 65,535 relocations without IMAGE_SCN_LNK_NRELOC_OVFL must be rejected by strict_ncg,
        # while non-NCG callers retain compatibility for signed/empty section names.
        no_ovfl_65535 = build_coff(relocs=[(2, 0, 4)] * 65535, ovfl=False)
        with self.assertRaisesRegex(ValueError, '65535'):
            audit.validate_coff64_structure('no-ovfl-65535', no_ovfl_65535, strict_ncg=True)
        signed_sec = build_coff(sec_name=b'/+4\x00\x00\x00\x00\x00', strtab=struct.pack('<I', 10) + b'.text\x00')
        self.assertIn('.text', audit.validate_coff64_structure('non-ncg-signed', signed_sec, strict_ncg=False)['sections'])

        # Duplicate COMDAT section names are allowed only when strict_ncg=False and still fully validated.
        raw1 = b'\xc3\xe8\x00\x00\x00\x00'
        raw2 = b'\x90\xe8\x00\x00\x00\x00'
        hdr2 = struct.pack('<HHIIIHH', 0x8664, 2, 0, 20 + 80 + 12 + 20, 1, 0, 0)
        sec1 = struct.pack('<8sIIIIIIHHI', b'.text\x00\x00\x00', 0, 0, len(raw1), 100, 112, 0, 1, 0, 0x60)
        sec2 = struct.pack('<8sIIIIIIHHI', b'.text\x00\x00\x00', 0, 0, len(raw2), 106, 122, 0, 1, 0, 0x60)
        rel1 = struct.pack('<IIH', 2, 0, 4)
        rel2 = struct.pack('<IIH', 2, 0, 4)
        sym2 = struct.pack('<8sIHHBB', b'main\x00\x00\x00\x00', 0, 1, 0x20, 2, 0)
        dup_coff = hdr2 + sec1 + sec2 + raw1 + raw2 + rel1 + rel2 + sym2 + struct.pack('<I', 4)
        dup_summary = audit.validate_coff64_structure('dup-comdat', dup_coff, strict_ncg=False)
        self.assertIn('.text', dup_summary['sections'])
        self.assertIn('.text#2', dup_summary['sections'])
        self.assertEqual(dup_summary['total_relocs'], 2)
        with self.assertRaisesRegex(ValueError, 'duplicate section'):
            audit.validate_coff64_structure('dup-comdat', dup_coff, strict_ncg=True)


if __name__ == '__main__':
    unittest.main()
