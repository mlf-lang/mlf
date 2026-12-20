"""Exercise the direct plan driver with small process fixtures and real receipts."""
import os
from pathlib import Path
import sys
import tempfile
import unittest
from unittest import mock

import benchmark


# A one-crate plan uses the real writer, CLI protocol selector and query checker.
COMPILER = r'''
import json, os, sys
from pathlib import Path

if sys.argv[1] == '--implementation-identity':
    print('MLF/shared-haskell-v1', 'native-MLF' if native else 'GHC')
elif sys.argv[1] == '--version':
    print('emlf 0.3.0')
elif sys.argv[1] == '--help':
    print('Tool capabilities: crate-build-v1')
elif sys.argv[1] == '--show-crate':
    print(Path(sys.argv[2]).read_text())
else:
    direct = sys.argv[3] == 'object'
    if direct:
        import struct
        assert sys.argv[4] == '--object' and Path(sys.argv[5]).name == 'program.o'
        if sys.argv[6] == '--target':
            machine = {'aarch64-unknown-linux-gnu': 183,
                       'x86_64-unknown-linux-gnu': 62}[sys.argv[7]]
            strtab = b'\x00.text\x00.symtab\x00.shstrtab\x00'
            ehdr = struct.pack('<16sHHIQQQIHHHHHH', b'\x7fELF\x02\x01\x01' + bytes(9),
                               1, machine, 1, 0, 0, 128, 0, 64, 0, 0, 64, 4, 3)
            body = b'\x00\x00\x00\x00' + bytes(4) + bytes(24) + strtab + bytes(7)
            sh0 = bytes(64)
            sh_text = struct.pack('<IIQQQQIIQQ', 1, 1, 6, 0, 64, 4, 0, 0, 4, 0)
            sh_sym = struct.pack('<IIQQQQIIQQ', 7, 2, 0, 0, 72, 24, 3, 1, 8, 24)
            sh_str = struct.pack('<IIQQQQIIQQ', 15, 3, 0, 0, 96, len(strtab), 0, 0, 1, 0)
            Path(sys.argv[5]).write_bytes(ehdr + body + sh0 + sh_text + sh_sym + sh_str)
            sys.argv[3:8] = ['llvm']
        else:
            Path(sys.argv[5]).write_bytes(
                struct.pack('<8I', 0xfeedfacf, 0x100000c, 0, 1, 1, 8, 0, 0)
                + struct.pack('<II', 0, 8))
            sys.argv[3:6] = ['llvm']
    assert sys.argv[1:5] == ['build', '--emit', 'llvm', '--steps']
    assert Path(sys.argv[5]).read_text().startswith('16:MLF-CRATE-PLAN-1')
    assert Path(sys.argv[6]).is_file() and sys.argv[7] == '-o'
    if native:
        assert 'GHCRTS' not in os.environ and 'GC_LOG_FILE' not in os.environ
        assert os.environ['GC_PRINT_STATS'] == '1'
        print('--> Marking for collection #1 after 99 allocated bytes\n'
              'World-stopped marking took 2 ms 300 ns\nComplete collection took 3 ms 500 ns',
              file=sys.stderr)
    else:
        assert os.environ['GHCRTS'] == '-temlf.rts.stats --machine-readable'
        Path('emlf.rts.stats').write_text('[("bytes allocated","42")]')
    Path('unit.mlfci').write_text('crate sample\ninterface fp\nmodule Main')
    Path('unit.queries').write_text(json.dumps({
        'format': 1, 'crate': 'sample', 'semantic_fingerprint': 'fp',
        'reused_groups': 0, 'inferred_groups': 1,
        'groups': [{'id': 'g', 'members': ['entry'], 'cached': False}],
    }))
    if not direct:
        print('LLVM')
'''

CLANG = '''
from pathlib import Path
import shutil, sys
assert sys.argv[1] == '-O2'
out = Path(sys.argv[-1])
if '-c' in sys.argv:
    assert Path('program.ll').read_text() == 'LLVM\\n'
    out.write_text('object')
else:
    assert Path(sys.argv[2]).read_bytes()[:4] in (b'obje', bytes.fromhex('cffaedfe'), b'\x7fELF')
    assert Path(sys.argv[3]).name == 'runtime.o'
    shutil.copy(Path(__file__).with_name('seed'), out)
'''


class DirectPlan(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        root = Path(tmp.name).resolve()
        (root / 'bin').mkdir()
        for name, body in [('bin/emlf', 'native = False\n' + COMPILER),
                           ('seed', 'native = True\n' + COMPILER), ('clang', CLANG)]:
            tool = root / name
            tool.write_text(f'#!{sys.executable}\n' + body)
            tool.chmod(0o755)
        for name in ('runtime.o', 'builtin.mlfci', 'builtin.mlfco', 'Main.hs'):
            (root / name).write_text(name)
        hosted = root / 'bin/emlf'
        self.setup = dict(emlf_rts=str(hosted), emlf_rts_sha256=benchmark.sha256_file(hosted),
                          builtin_prefix=str(root / 'builtin'), runtime_obj=str(root / 'runtime.o'),
                          clang=str(root / 'clang'), libs=[], crate_cli='build')
        seed = root / 'seed'
        digest = benchmark.sha256_file(seed)
        cpu = min(os.sched_getaffinity(0)) if hasattr(os, 'sched_getaffinity') else 0
        self.native = dict(identity='MLF/shared-haskell-v1 native-MLF', source_commit='a' * 40,
                           hosted_compiler=str(hosted), cpu_pinned=cpu,
                           tools={'emlf': {'path': str(seed), 'sha256': digest}},
                           input_sha256={str(seed): digest}, clang=self.setup['clang'])
        _, plan, cli, _, _ = benchmark.load_repo_modules()
        self.args = dict(commit_sha='a' * 40, producer=root, setup=self.setup,
                         workload={'entry': 'Main', 'module_count': 1},
                         crate_rows=[dict(id='sample', modules={'Main': str(root / 'Main.hs')},
                                          dependencies=[])],
                         gate_cfg=dict(wall_limit_seconds_per_leg=20, process_tree_rss_limit_mib=512,
                                       address_space_limit_mib=0, disk_free_floor_mib=0,
                                       gc_free_space_divisor=1),
                         pin_cpu=cpu, fused_plan=plan, crate_cli=cli)

    def measure(self, name, native):
        cold = benchmark.ensure_cold_directory(self.args['producer'] / name, name)
        return benchmark.run_cold_build_direct_mlf(
            label=name, cold_dir=cold, native_setup=native, **self.args)

    def test_receipts_include_link_and_use_the_selected_binary_and_collector(self):
        hosted = self.measure('hosted', None)
        with mock.patch.dict(os.environ, GHCRTS='-s', GC_LOG_FILE='other.log'):
            native = self.measure('native', self.native)
        self.assertEqual(hosted['endpoint'], 'crate-plan-v1')
        self.assertEqual(native['endpoint'], 'crate-plan-native-v1')
        self.assertEqual(hosted['rts']['bytes_allocated'], 42)
        self.assertEqual(native['gc']['observed_allocated_bytes_at_collections'], 99)
        self.assertNotIn('rts', native)
        self.assertNotIn('gc', hosted)
        self.assertEqual(native['runtime_object_sha256'], hosted['runtime_object_sha256'])
        self.assertNotEqual(native['cold_dir'], hosted['cold_dir'])
        for run, compiler in [(hosted, self.setup['emlf_rts']), (native, self.native['tools']['emlf']['path'])]:
            stages = run['stages']
            self.assertEqual(stages[0]['argv'][0], compiler)
            self.assertEqual(run['producer_sha256'], benchmark.sha256_file(Path(compiler)))
            self.assertEqual([s['name'].split(':')[-1] for s in stages],
                             ['source-to-llvm', 'llvm-to-object', 'native-link'])
            self.assertEqual(run['wall_seconds'], round(sum(s['wall_seconds'] for s in stages), 6))
            self.assertEqual(run['artifacts']['program_o']['bytes'], len('object'))
            self.assertEqual((run['fresh_groups'], run['reused_groups']), (1, 0))

    def test_explicit_ir_compiler_is_timed_and_pinned_for_both_producers(self):
        tool = self.args['producer'] / 'ncg'
        tool.write_text(f'#!{sys.executable}\nfrom pathlib import Path\nimport sys\n'
                        'assert len(sys.argv) == 4 and sys.argv[2] == "-o"\n'
                        'assert Path(sys.argv[1]).read_text().strip() == "LLVM"\n'
                        'Path(sys.argv[3]).write_text("object")\n')
        tool.chmod(0o755)
        self.setup['ncg'] = {'path': str(tool), 'sha256': benchmark.sha256_file(tool)}
        for name, seed in [('hosted', None), ('native', self.native)]:
            run = self.measure(name, seed)
            self.assertEqual(run['ncg'], self.setup['ncg'])
            self.assertEqual(run['input_sha256'][str(tool)], run['ncg']['sha256'])
            self.assertEqual(run['stages'][1]['argv'][0], str(tool))
            self.assertEqual(run['stages'][2]['argv'][0], self.setup['clang'])
        tool.write_text('changed')
        with self.assertRaisesRegex(benchmark.ContractError, 'IR compiler changed'):
            self.measure('replaced', self.native)

    @mock.patch.object(benchmark, 'darwin_arm64', return_value=True)
    def test_in_process_object_uses_one_planned_emission_and_one_link(self, _):
        self.setup['output_backend'] = 'mlf-ncg'
        for name, seed in [('hosted', None), ('native', self.native)]:
            run = self.measure(name, seed)
            self.assertEqual(run['output_backend'], 'mlf-ncg')
            self.assertEqual([s['name'].split(':')[-1] for s in run['stages']],
                             ['source-to-object', 'native-link'])
            self.assertEqual(run['wall_seconds'], round(sum(s['wall_seconds'] for s in run['stages']), 6))
            self.assertNotIn('program_ll', run['artifacts'])
            self.assertFalse((Path(run['cold_dir']) / 'program.ll').exists())
            self.assertEqual(run['artifacts']['program_o']['bytes'], 40)
        tool = Path(self.setup['emlf_rts'])
        tool.write_text(tool.read_text() + "\nPath('hidden.ll').touch()\n")
        self.setup['emlf_rts_sha256'] = benchmark.sha256_file(tool)
        with self.assertRaises(benchmark.ContractError):
            self.measure('leaked', None)

    def test_linux_in_process_object_places_target_before_steps(self):
        import struct
        self.setup['output_backend'] = 'mlf-ncg'
        macho = struct.pack('<8I', 0xfeedfacf, 0x100000c, 0, 1, 1, 8, 0, 0) + struct.pack('<II', 0, 8)
        for machine, triple, wrong_bytes in [
                ('x86_64', 'x86_64-unknown-linux-gnu', macho),
                ('aarch64', 'aarch64-unknown-linux-gnu',
                 struct.pack('<16sHHIQQQIHHHHHH', b'\x7fELF\x02\x01\x01' + bytes(9),
                             1, 62, 1, 0, 0, 128, 0, 64, 0, 0, 64, 4, 3)
                 + b'\x00\x00\x00\x00' + bytes(4) + bytes(24) + b'\x00.text\x00.symtab\x00.shstrtab\x00' + bytes(7)
                 + bytes(64)
                 + struct.pack('<IIQQQQIIQQ', 1, 1, 6, 0, 64, 4, 0, 0, 4, 0)
                 + struct.pack('<IIQQQQIIQQ', 7, 2, 0, 0, 72, 24, 3, 1, 8, 24)
                 + struct.pack('<IIQQQQIIQQ', 15, 3, 0, 0, 96, 25, 0, 0, 1, 0))]:
            with (mock.patch.object(benchmark, 'darwin_arm64', return_value=False),
                  mock.patch.object(benchmark.platform, 'system', return_value='Linux'),
                  mock.patch.object(benchmark.platform, 'machine', return_value=machine)):
                for name, seed in [(f'{machine}-hosted', None), (f'{machine}-native', self.native)]:
                    run = self.measure(name, seed)
                    self.assertEqual(run['output_backend'], 'mlf-ncg')
                    self.assertEqual([s['name'].split(':')[-1] for s in run['stages']],
                                     ['source-to-object', 'native-link'])
                    self.assertEqual(
                        run['stages'][0]['argv'][4:9],
                        ['--object', str(Path(run['cold_dir']) / 'program.o'), '--target', triple, '--steps'])
                    self.assertNotIn('program_ll', run['artifacts'])
                    self.assertEqual(run['artifacts']['program_o']['bytes'], 384)
                tool = Path(self.setup['emlf_rts'])
                saved = tool.read_text()
                try:
                    tool.write_text(saved + f"\nif sys.argv[1] == 'build':\n    Path('program.o').write_bytes({wrong_bytes!r})\n")
                    self.setup['emlf_rts_sha256'] = benchmark.sha256_file(tool)
                    with self.subTest(machine=machine), self.assertRaises(ValueError):
                        self.measure(f'{machine}-wrong-obj', None)
                finally:
                    tool.write_text(saved)
                    self.setup['emlf_rts_sha256'] = benchmark.sha256_file(tool)
        with (mock.patch.object(benchmark, 'darwin_arm64', return_value=False),
              mock.patch.object(benchmark.platform, 'system', return_value='Linux'),
              mock.patch.object(benchmark.platform, 'machine', return_value='riscv64')):
            with self.assertRaisesRegex(benchmark.ContractError, 'supported direct target'):
                self.measure('unsupported-host', None)

    def test_pinned_hosted_substitute_and_modified_seed_are_rejected(self):
        tool = self.native['tools']['emlf']
        Path(tool['path']).write_text('changed')
        with self.assertRaisesRegex(ValueError, 'input changed'):
            self.measure('modified', self.native)
        tool.update(path=self.setup['emlf_rts'], sha256=self.setup['emlf_rts_sha256'])
        self.native['input_sha256'] = {tool['path']: tool['sha256']}
        with self.assertRaisesRegex(benchmark.ContractError, 'did not select native'):
            self.measure('substitute', self.native)

    def test_cross_cohort_and_warm_target_are_rejected(self):
        for key, value in [('source_commit', 'b' * 40), ('hosted_compiler', '/other/emlf'),
                           ('cpu_pinned', None)]:
            with self.subTest(key=key), self.assertRaisesRegex(benchmark.ContractError, 'pinned'):
                self.measure(key, {**self.native, key: value})
        cold = benchmark.ensure_cold_directory(self.args['producer'] / 'warm', 'warm')
        (cold / 'unit.queries').touch()
        with self.assertRaises(benchmark.ColdnessError):
            benchmark.run_cold_build_direct_mlf(
                label='warm', cold_dir=cold, native_setup=self.native, **self.args)


if __name__ == '__main__':
    unittest.main()
