#!/usr/bin/env python3
"""Controls for cross-image shared-GHC transfer authentication for O0 and O2 consumers."""
from __future__ import annotations

import copy
import hashlib
import importlib.util
import json
import os
from pathlib import Path
import shutil
import stat
import subprocess
import sys
import tarfile
import tempfile
import types
import unittest
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
SHARED_DIR = ROOT / 'tools/shared'
if str(SHARED_DIR) not in sys.path:
    sys.path.insert(0, str(SHARED_DIR))

import manifest_toml


def load_module(name, path):
    spec = importlib.util.spec_from_file_location(name, path)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


direct = load_module('test_direct_transfer_target', ROOT / 'tools/shared/test_direct.py')
builtin_controls = load_module('test_builtin_prelude_transfer', ROOT / 'tools/shared/test_builtin_prelude_verification.py')
snapshot = load_module('ghc_snapshot_transfer_target', ROOT / 'tools/release/ghc-snapshot.py')
seed_module = load_module('build_native_seed_transfer_target', ROOT / 'tools/shared/build_native_seed.py')
parity_module = load_module('prepare_parity_transfer_target', ROOT / 'tools/shared/prepare_parity.py')
focus_module = load_module('direct_candidate_focus_transfer_target', ROOT / 'tools/shared/direct_candidate_focus.py')
framework_module = load_module('test_framework_direct_transfer_target', ROOT / 'tools/shared/test_framework_direct.py')
figure12_module = load_module('test_figure12_direct_transfer_target', ROOT / 'tools/shared/test_figure12_direct.py')

DELEGATE_MODULES = (
    'test_ordered_map',
    'test_crc32',
    'test_query_json',
    'test_byte_array_copy',
    'test_utf8_length',
    'test_byte_array_equal',
    'test_parser_satisfy',
    'test_candidate_selection',
    'test_metadata_receipt',
)


def make_executable(path, content):
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(content, encoding='utf-8')
    path.chmod(path.stat().st_mode | stat.S_IXUSR | stat.S_IXGRP | stat.S_IXOTH)
    return path


class SharedTransferFixture:
    """Self-contained checkout, pinned GHC prefix, host toolchain, and O0 producer."""

    def __init__(self, base, *, optimization='0'):
        self.optimization = optimization
        self.base = Path(base).resolve()
        self.root = self.base / 'repo'
        self.runner_temp = self.base / 'runner-temp'
        self.host_usr = self.base / 'host-usr'
        self.root.mkdir(parents=True)
        self.runner_temp.mkdir(parents=True)
        self.host_usr.mkdir(parents=True)

        self.ghc_prefix = self.runner_temp / 'ghc'
        self.shared_dir = self.root / '.mlf-build/shared-ghc'
        self.bin_dir = self.shared_dir / 'bin'
        self.receipt_path = self.shared_dir / 'receipt.json'
        self.ghc_info_bytes = b'[("Project name","The Glorious Glasgow Haskell Compilation System"),("Project version","9.14.1")]\n'
        self.packages_bytes = b'name: base\nid: base-4.22.0.0\n---\nname: text\nid: text-2.1\n'
        self.packages_reordered = b'name: text\nid: text-2.1\n---\nname: base\nid: base-4.22.0.0\n'

        self.builtin = builtin_controls.BuiltinFixture(self.root)
        manifest = copy.deepcopy(self.builtin.manifest)
        manifest['host_only'] = [
            'host/ghc/MLF/Primitive.hs',
            'host/ghc/MLF/Host/Base.hs',
            'host/ghc/MLF/Host/IO.hs',
            'host/ghc/MLF/Host/Async.hs',
            'host/ghc/cbits/host.c',
            'runtime/mlf_process_supervisor.c',
        ]
        extra_executables = [
            'mlfpkg', 'compiler-tests', 'source-smoke', 'tuple-list',
            'shared-frontend', 'build-receipts', 'async-task',
            'async-task-processes', 'async-task-wait-graph',
            'async-process', 'async-process-panic',
        ]
        for name in extra_executables:
            manifest['executables'].append({'name': name, 'module': 'Example'})
        # Add Tests.IndependentCheck and Tests.IndependentType for prepare_parity.py.
        for mod, rel in [('Tests.IndependentCheck', 'tests/Tests/IndependentCheck.hs'),
                         ('Tests.IndependentType', 'tests/Tests/IndependentType.hs')]:
            self.write_repo_file(rel, f'module {mod} where\n')
            manifest['modules'].append({'module': mod, 'path': rel})
        self.write_repo_file('shared-sources.toml', manifest_toml.dumps(manifest))

        modules = {row['module']: self.root / row['path'] for row in manifest['modules']}
        hosts = {
            'MLF.Primitive': self.write_repo_file('host/ghc/MLF/Primitive.hs'),
            'MLF.Host.Base': self.write_repo_file('host/ghc/MLF/Host/Base.hs'),
            'MLF.Host.IO': self.write_repo_file('host/ghc/MLF/Host/IO.hs'),
            'MLF.Host.Async': self.write_repo_file('host/ghc/MLF/Host/Async.hs'),
        }
        host_c = self.write_repo_file('host/ghc/cbits/host.c', 'int host_stub(void) { return 0; }\n')
        supervisor_c = self.write_repo_file('runtime/mlf_process_supervisor.c', 'int sup_stub(void) { return 0; }\n')
        self.write_repo_file('runtime/mlf_build_runner.c', 'int main(void) { return 0; }\n')
        self.write_repo_file('bootstrap/MLF/PreparedLibraryData.hs',
                             (ROOT / 'bootstrap/MLF/PreparedLibraryData.hs').read_text(encoding='utf-8'))
        for rel in [
            'tools/shared/verify_prepared_libraries.py',
            'tools/shared/verify_builtin_prelude.py',
            'tools/shared/builtin_prelude_identity.py',
            'tools/shared/build.py',
            'tools/shared/test_direct.py',
            'tools/release/cleanup-ghc-install.py',
            'tools/release/ghc-snapshot.py',
            '.github/actions/shared-ghc-install/action.yml',
        ]:
            self.write_repo_file(rel, (ROOT / rel).read_text(encoding='utf-8'))

        configs = [
            'cabal.project', 'mlf-shared.cabal', 'shared-sources.toml', 'mlf.toml',
            'bootstrap/MLF/mlf.toml',
            'tests/mlf.toml', 'tests/shared/mlf.toml',
            'testing/mlf.toml', 'testing/tools/mlf.toml',
        ]
        for rel in configs:
            if not (self.root / rel).exists():
                self.write_repo_file(rel, '{}\n')

        # Parity fixture sources expected by prepare_parity.py.
        for mod in (*parity_module.CORPUS, 'CheckTarget'):
            rel = Path('tests') / Path(*mod.split('.')).with_suffix('.emlf')
            self.write_repo_file(str(rel), f'module {mod} where\nimport MLF.Primitive\nmain = ()\n')

        # Pinned GHC prefix files (identical across images).
        self.ghc_info_source = self.ghc_prefix / 'info-fixture.txt'
        self.ghc_info_source.parent.mkdir(parents=True, exist_ok=True)
        self.ghc_info_source.write_bytes(self.ghc_info_bytes)
        self.pkg_dump_source = self.ghc_prefix / 'pkg-fixture.txt'
        self.pkg_dump_source.write_bytes(self.packages_bytes)

        self.ghc_bin = make_executable(
            self.ghc_prefix / 'bin/ghc-9.14.1',
            '#!/bin/sh\n'
            'if [ "$1" = "--info" ]; then cat "' + str(self.ghc_info_source) + '"; exit 0; fi\n'
            'if [ "$1" = "--numeric-version" ]; then printf "9.14.1\\n"; exit 0; fi\n'
            'out=""\n'
            'ohi=""\n'
            'prev=""\n'
            'for arg in "$@"; do\n'
            '  if [ "$prev" = "-o" ]; then out="$arg"; prev=""; continue; fi\n'
            '  if [ "$prev" = "-ohi" ]; then ohi="$arg"; prev=""; continue; fi\n'
            '  if [ "$arg" = "-o" ] || [ "$arg" = "-ohi" ]; then prev="$arg"; continue; fi\n'
            'done\n'
            'if [ -n "$out" ]; then\n'
            '  mkdir -p "$(dirname "$out")"\n'
            '  printf "compiled:%s\\n" "$out" > "$out"\n'
            '  case "$out" in *.o) ;; *) chmod +x "$out" ;; esac\n'
            'fi\n'
            'if [ -n "$ohi" ]; then\n'
            '  mkdir -p "$(dirname "$ohi")"\n'
            '  printf "iface:%s\\n" "$ohi" > "$ohi"\n'
            'fi\n'
            'exit 0\n',
        )
        self.ghc_pkg_bin = make_executable(
            self.ghc_prefix / 'bin/ghc-pkg',
            '#!/bin/sh\n'
            'cat "' + str(self.pkg_dump_source) + '"\n',
        )
        self.ghc_settings = self.ghc_prefix / 'lib/ghc-9.14.1/lib/settings'
        self.ghc_settings.parent.mkdir(parents=True, exist_ok=True)
        self.ghc_settings.write_text('settings-v1\n', encoding='utf-8')
        self.actual_ghc = self.ghc_prefix / 'lib/ghc-9.14.1/bin/ghc-9.14.1'
        self.actual_ghc.parent.mkdir(parents=True, exist_ok=True)
        self.actual_ghc.write_text('actual-ghc-binary\n', encoding='utf-8')
        self.installed_dep = self.ghc_prefix / 'lib/ghc-9.14.1/lib/base.hi'
        self.installed_dep.parent.mkdir(parents=True, exist_ok=True)
        self.installed_dep.write_text('base-interface-v1\n', encoding='utf-8')

        # Host OS toolchain files outside $RUNNER_TEMP/ghc (differ across runner images).
        self.cc_bin = make_executable(
            self.host_usr / 'bin/x86_64-linux-gnu-gcc-13',
            '#!/bin/sh\n'
            'out=""\n'
            'prev=""\n'
            'for arg in "$@"; do\n'
            '  if [ "$prev" = "-o" ]; then out="$arg"; prev=""; continue; fi\n'
            '  if [ "$arg" = "-o" ]; then prev="$arg"; continue; fi\n'
            'done\n'
            'if [ -n "$out" ]; then\n'
            '  mkdir -p "$(dirname "$out")"\n'
            '  printf "cc-obj-v1:%s\\n" "$out" > "$out"\n'
            'fi\n'
            'exit 0\n',
        )
        self.orchestrator_bin = make_executable(self.host_usr / 'bin/python3.12', '#!/bin/sh\nexit 0\n')
        self.ar_bin = make_executable(self.host_usr / 'bin/x86_64-linux-gnu-ar', '#!/bin/sh\n# binutils-old\n')
        self.ld_bin = make_executable(self.host_usr / 'bin/x86_64-linux-gnu-ld.bfd', '#!/bin/sh\n# ld-old\n')
        self.libbfd = self.host_usr / 'lib/x86_64-linux-gnu/libbfd-2.42-system.so'
        self.libbfd.parent.mkdir(parents=True, exist_ok=True)
        self.libbfd.write_text('libbfd-old\n', encoding='utf-8')

        # Producer outputs, objects, logs, and builtin verification under .mlf-build/shared-ghc.
        self.bin_dir.mkdir(parents=True, exist_ok=True)
        for name in extra_executables:
            make_executable(self.bin_dir / name, '#!/bin/sh\necho "MLF/shared-haskell-v1 GHC"\n')
        # Re-create builtin verification pointing at .mlf-build/shared-ghc/bin/{emlf,builtin-prelude}.
        shutil.copy2(self.root / 'build/bin/emlf', self.bin_dir / 'emlf')
        shutil.copy2(self.root / 'build/bin/builtin-prelude', self.bin_dir / 'builtin-prelude')
        self.builtin.compiler = self.bin_dir / 'emlf'
        self.builtin.generator = self.bin_dir / 'builtin-prelude'
        self.builtin.output = self.shared_dir / 'builtin-verification'
        builtin_receipt = self.builtin.verify()

        (self.shared_dir / 'packages.txt').write_bytes(self.packages_bytes)
        (self.shared_dir / 'ghc-info.txt').write_bytes(self.ghc_info_bytes)
        compile_log = self.shared_dir / 'compile.log'
        compile_log.write_text('compile ok\n', encoding='utf-8')
        obj_dir = self.shared_dir / 'objects'
        obj_dir.mkdir(parents=True, exist_ok=True)
        (obj_dir / 'Example.o').write_bytes(b'example-object-bytes')
        (obj_dir / 'Example.hi').write_bytes(b'example-iface-bytes')
        object_inputs = {
            'objects/Example.o': direct.sha(obj_dir / 'Example.o'),
            'objects/Example.hi': direct.sha(obj_dir / 'Example.hi'),
        }

        audit = '  value :: Int\n'
        self.receipt = {
            'complete': True,
            'typecheck_only': False,
            'producer_host': 'GHC',
            'implementation_identity': 'MLF/shared-haskell-v1 GHC',
            'optimization': self.optimization,
            'flags': [
                '-fpedantic-bottoms', '-fno-state-hack',
                '-clear-package-db', '-global-package-db', '-no-user-package-db',
            ],
            **{k: manifest[k] for k in ['source_syntax', 'frontend_semantics', 'builtin_interface', 'primitive_abi']},
            'manifest_sha256': direct.sha(self.root / 'shared-sources.toml'),
            'shared_inputs': {name: direct.identified(path) for name, path in modules.items()},
            'resolved_modules': {name: direct.identified(path) for name, path in modules.items()},
            'inferred_shared_interfaces': {
                name: {
                    'signatures': audit,
                    'sha256': hashlib.sha256(audit.encode()).hexdigest(),
                    'unresolved_literal_constraints': False,
                }
                for name in modules
            },
            'host_inputs': {
                **{str(path.relative_to(self.root)): direct.identified(path) for path in hosts.values()},
                'host/ghc/cbits/host.c': direct.identified(host_c),
                'runtime/mlf_process_supervisor.c': direct.identified(supervisor_c),
            },
            'resolved_host_modules': {name: direct.identified(path) for name, path in hosts.items()},
            'configuration_inputs': {rel: direct.identified(self.root / rel) for rel in configs},
            'build_driver': direct.identified(self.root / 'tools/shared/build.py'),
            'cabal_manifest': direct.identified(self.root / 'mlf-shared.cabal'),
            'cc': direct.identified(self.cc_bin),
            'orchestrator': direct.identified(self.orchestrator_bin),
            'ghc': {**direct.identified(self.ghc_bin), 'version': '9.14.1'},
            'ghc_settings': direct.identified(self.ghc_settings),
            'toolchain': {
                'actual_ghc': direct.identified(self.actual_ghc),
                'files': {
                    str(self.actual_ghc.resolve()): direct.sha(self.actual_ghc),
                    str(self.ghc_bin.resolve()): direct.sha(self.ghc_bin),
                    str(self.ar_bin.resolve()): direct.sha(self.ar_bin),
                    str(self.ld_bin.resolve()): direct.sha(self.ld_bin),
                    str(self.libbfd.resolve()): direct.sha(self.libbfd),
                    str(self.cc_bin.resolve()): direct.sha(self.cc_bin),
                },
            },
            'installed_dependencies': {'files': {str(self.installed_dep.resolve()): direct.sha(self.installed_dep)}},
            'package_database_sha256': direct.sha(self.shared_dir / 'packages.txt'),
            'ghc_info_sha256': direct.sha(self.shared_dir / 'ghc-info.txt'),
            'outputs': {row['name']: direct.identified(self.bin_dir / row['name']) for row in manifest['executables']},
            'object_inputs': object_inputs,
            'commands': [{'exit_code': 0, 'log': str(compile_log.resolve()), 'log_sha256': direct.sha(compile_log)}],
            'builtin_verification_helpers': {
                name: direct.identified(self.root / name) for name in builtin_controls.verifier.HELPERS
            },
            'builtin_verification': direct.identified(builtin_receipt),
            'prepared_verification_helper': direct.identified(self.root / 'tools/shared/verify_prepared_libraries.py'),
            'prepared_verification': direct.prepared_verifier().verify(self.root),
        }
        self.write_receipt()

    def write_repo_file(self, relative, content='fixture\n'):
        path = self.root / relative
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(content, encoding='utf-8')
        return path

    def write_receipt(self):
        self.receipt_path.write_text(json.dumps(self.receipt, indent=2) + '\n', encoding='utf-8')

    def ci_env(self, *, image='20261122.23.1', shared_digest=None):
        env = {
            'RUNNER_TEMP': str(self.runner_temp),
            'GITHUB_REPOSITORY': 'mlf-lang/mlf',
            'RUNNER_OS': 'Linux',
            # ghc-snapshot selects the runner's GHC bindist when it is imported.
            'RUNNER_ARCH': os.environ.get('RUNNER_ARCH', 'X64'),
            'ImageVersion': image,
            'GITHUB_RUN_ID': '46746202525',
            'GITHUB_RUN_ATTEMPT': '1',
            'GITHUB_SHA': '928ddc5e5a5b5586beac35c104f6b0a70b960f6d',
            'GITHUB_OUTPUT': str(self.base / 'github-output'),
        }
        if shared_digest is not None:
            env['SHARED_DIGEST'] = shared_digest
        return env

    def mutate_consumer_host_toolchain(self):
        self.ar_bin.write_text('#!/bin/sh\n# binutils-new-20261129\n', encoding='utf-8')
        self.ld_bin.write_text('#!/bin/sh\n# ld-new-20261129\n', encoding='utf-8')
        self.libbfd.write_text('libbfd-new-20261129\n', encoding='utf-8')
        self.cc_bin.write_text(
            self.cc_bin.read_text(encoding='utf-8').replace('cc-obj-v1', 'cc-obj-v2'),
            encoding='utf-8',
        )
        self.orchestrator_bin.write_text('#!/bin/sh\n# python3-new\nexit 0\n', encoding='utf-8')

    def pack_and_unpack_across_images(self, *, check_installed=True, reorder_packages=True):
        import test_direct as live_direct
        with mock.patch.object(snapshot, 'ROOT', self.root), \
             mock.patch.object(snapshot, 'SHARED', self.shared_dir), \
             mock.patch.object(snapshot, 'CLEANUP', self.root / '.mlf-build/ghc-install-cleanup.json'), \
             mock.patch.object(live_direct, 'ROOT', self.root), \
             mock.patch.dict(os.environ, self.ci_env(image='20261122.23.1'), clear=False):
            snapshot.pack('shared', self.optimization)
        archive = self.runner_temp / 'shared.tar.gz'
        archive_sha = direct.sha(archive)
        shutil.rmtree(self.shared_dir)
        self.mutate_consumer_host_toolchain()
        if reorder_packages:
            self.pkg_dump_source.write_bytes(self.packages_reordered)
        env = self.ci_env(image='20261129.29.1', shared_digest=archive_sha)
        with mock.patch.object(snapshot, 'ROOT', self.root), \
             mock.patch.object(snapshot, 'SHARED', self.shared_dir), \
             mock.patch.object(snapshot, 'CLEANUP', self.root / '.mlf-build/ghc-install-cleanup.json'), \
             mock.patch.object(live_direct, 'ROOT', self.root), \
             mock.patch.dict(os.environ, env, clear=False):
            snapshot.unpack('shared', self.optimization, archive, archive_sha, check_installed=check_installed)
        return archive, archive_sha, env


class SharedTransferAuthTests(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory(prefix='mlf-shared-transfer-test-')
        self.addCleanup(self.tmp.cleanup)
        self.fixture = SharedTransferFixture(self.tmp.name)

    def test_local_build_retains_strict_host_toolchain_rejection(self):
        # Local producer succeeds before mutation.
        self.assertTrue(direct.authenticate_build(self.fixture.receipt_path, self.fixture.bin_dir, self.fixture.root)['complete'])
        with mock.patch.object(seed_module, 'ROOT', self.fixture.root), \
             mock.patch.object(seed_module, 'authenticate_build', direct.authenticate_build):
            self.assertTrue(seed_module.authenticate_hosted(self.fixture.receipt_path, self.fixture.bin_dir)['complete'])

        # Mutate /usr/bin/x86_64-linux-gnu-ar without unpack transfer proof -> every entrypoint MUST reject.
        self.fixture.ar_bin.write_text('#!/bin/sh\n# binutils-mutated-locally\n', encoding='utf-8')
        with mock.patch.dict(os.environ, {}, clear=False):
            os.environ.pop('SHARED_DIGEST', None)
            with self.assertRaisesRegex(ValueError, 'producer input changed'):
                direct.authenticate_build(self.fixture.receipt_path, self.fixture.bin_dir, self.fixture.root)
            with mock.patch.object(seed_module, 'ROOT', self.fixture.root), \
                 mock.patch.object(seed_module, 'authenticate_build', direct.authenticate_build), \
                 self.assertRaisesRegex(ValueError, 'producer input changed'):
                seed_module.authenticate_hosted(self.fixture.receipt_path, self.fixture.bin_dir)
            with mock.patch.object(parity_module, 'ROOT', self.fixture.root), \
                 mock.patch.object(parity_module, 'authenticate_build',
                                   lambda r, b: direct.authenticate_build(r, b, self.fixture.root)), \
                 self.assertRaisesRegex(ValueError, 'producer input changed'):
                parity_module.prepare(self.fixture.receipt_path, self.fixture.base / 'parity-local-reject')

    def test_cross_image_transfer_passes_all_o0_downstream_entrypoints(self):
        _, archive_sha, env = self.fixture.pack_and_unpack_across_images(check_installed=True)
        transfer_path = self.fixture.shared_dir / 'transfer-receipt.json'
        self.assertTrue(transfer_path.is_file())
        transfer = json.loads(transfer_path.read_text(encoding='utf-8'))
        self.assertEqual(transfer['archive_sha256'], archive_sha)
        self.assertTrue(transfer['check_installed'])

        with mock.patch.dict(os.environ, env, clear=False):
            # 1. Core test_direct.authenticate_build
            producer = direct.authenticate_build(self.fixture.receipt_path, self.fixture.bin_dir, self.fixture.root)
            self.assertEqual(producer['optimization'], '0')

            # 2. build_native_seed.py (pr-smoke)
            with mock.patch.object(seed_module, 'ROOT', self.fixture.root), \
                 mock.patch.object(seed_module, 'authenticate_build', direct.authenticate_build):
                hosted = seed_module.authenticate_hosted(self.fixture.receipt_path, self.fixture.bin_dir)
                self.assertEqual(hosted['optimization'], '0')

            # 3. test_direct.main (direct-candidate)
            calls = []

            class RecordingRunner:
                def __init__(self, root, output, receipt, save):
                    self.root, self.output, self.receipt, self.save = root, output, receipt, save

                def run(self, name, command, **kwargs):
                    calls.append((name, command))
                    return types.SimpleNamespace(stdout=b'', stderr=b'async-scope-panic')

            argv = [
                'test_direct.py', '--bin-dir', str(self.fixture.bin_dir),
                '--build-receipt', str(self.fixture.receipt_path),
                '--output', str(self.fixture.base / 'direct-out'),
                '--cc', str(self.fixture.cc_bin),
            ]
            with mock.patch.object(direct, 'ROOT', self.fixture.root), \
                 mock.patch.object(sys, 'argv', argv), \
                 mock.patch.object(direct, 'ORACLES', ['shared-sources.toml'] * 4):
                direct.main(runner_factory=RecordingRunner)
            self.assertTrue(json.loads((self.fixture.base / 'direct-out/receipt.json').read_text())['complete'])
            self.assertIn('metadata-receipt', [name for name, _ in calls])

            # 4. direct_candidate_focus.py
            focus_calls = []

            class FocusRunner:
                def __init__(self, root, output, receipt, save):
                    self.root, self.output, self.receipt, self.save = root, output, receipt, save

                def run(self, name, command, **kwargs):
                    focus_calls.append((name, command))
                    return types.SimpleNamespace(stdout=b'', stderr=b'')

            focus_argv = [
                'direct_candidate_focus.py', '--bin-dir', str(self.fixture.bin_dir),
                '--build-receipt', str(self.fixture.receipt_path),
                '--output', str(self.fixture.base / 'focus-out'),
                '--cc', str(self.fixture.cc_bin),
            ]
            with mock.patch.object(direct, 'ROOT', self.fixture.root), \
                 mock.patch.object(focus_module, 'ROOT', self.fixture.root), \
                 mock.patch.object(sys, 'argv', focus_argv):
                focus_module.run(direct, 'metadata-receipt', runner_factory=FocusRunner)
            self.assertTrue(json.loads((self.fixture.base / 'focus-out/receipt.json').read_text())['complete'])

            # 5. All 9 delegate scripts spawned by test_direct.py / direct_candidate_focus.py
            for delegate_name in DELEGATE_MODULES:
                with self.subTest(delegate=delegate_name):
                    mod = load_module(f'delegate_{delegate_name}', ROOT / 'tools/shared' / f'{delegate_name}.py')
                    auth_fn = mod.authenticate_build
                    self.assertTrue(auth_fn(self.fixture.receipt_path, self.fixture.bin_dir, self.fixture.root)['complete'])

            # 6. test_framework_direct.py main() with real pre- and post-run authenticate_build (lines 112 & 210)
            for rel in ['tools/shared/test_framework_direct.py', 'tools/shared/FrameworkDirect.hs',
                        'tools/testing/tuple-list-active-contract.json', 'tests/Tests/TupleList.hs',
                        'tools/testing/events.py', 'tests/MLF/Entry/TupleList.hs']:
                self.fixture.write_repo_file(rel, (ROOT / rel).read_text(encoding='utf-8'))
            fw_out = self.fixture.base / 'framework-out'
            fw_argv = [
                'test_framework_direct.py', '--build-receipt', str(self.fixture.receipt_path),
                '--output', str(fw_out), '--suite', 'all',
            ]
            fw_env = {**os.environ, **env, 'MLF_TEST_EXACT': 'framework-direct/producer-receipt'}
            for key in ('MLF_TEST_EVENTS', 'MLF_TEST_SUITE', 'MLF_TEST_ID_PREFIX'):
                fw_env.pop(key, None)
            with mock.patch.object(framework_module, 'ROOT', self.fixture.root), \
                 mock.patch.object(framework_module, 'authenticate_build',
                                   lambda r, b: direct.authenticate_build(r, b, self.fixture.root)), \
                 mock.patch.dict(os.environ, fw_env, clear=True), \
                 mock.patch.object(sys, 'argv', fw_argv):
                framework_module.main()
            self.assertTrue(json.loads((fw_out / 'receipt.json').read_text(encoding='utf-8'))['complete'])

            # 7. test_figure12_direct.py main() with real pre- and post-run authenticate_build (lines 95 & 158)
            for rel in ['tools/shared/test_figure12_direct.py', 'tools/shared/figure12_data.py',
                        'tools/shared/Figure12Direct.hs', figure12_module.REFERENCE]:
                self.fixture.write_repo_file(rel, (ROOT / rel).read_text(encoding='utf-8'))
            f12_out = self.fixture.base / 'figure12-out'
            f12_case = 'figure12-direct/oracle/lexical-binder'
            f12_argv = [
                'test_figure12_direct.py', '--build-receipt', str(self.fixture.receipt_path),
                '--output', str(f12_out), '--exact', f12_case,
            ]
            f12_header = json.dumps({
                'assumptions': list(range(29)),
                'programs': list(range(43)),
                'aliases': [['A12.1', 'A10.1'], ['E3a', 'A12.2']],
            })
            f12_row = json.dumps({'id': f12_case, 'status': 'pass', 'detail': 'ok'})
            real_f12_run = figure12_module.subprocess.run

            def fake_f12_subprocess(command, *args, **kwargs):
                if Path(command[0]).name == 'figure12-direct':
                    return figure12_module.subprocess.CompletedProcess(
                        command, 0, (f12_header + '\n' + f12_row + '\n').encode('utf-8'), b'')
                return real_f12_run(command, *args, **kwargs)

            f12_env = {**os.environ, **env}
            for key in ('MLF_TEST_EVENTS', 'MLF_TEST_SUITE', 'MLF_TEST_ID_PREFIX', 'MLF_TEST_EXACT'):
                f12_env.pop(key, None)
            with mock.patch.object(figure12_module, 'ROOT', self.fixture.root), \
                 mock.patch.object(figure12_module, '__file__', str(self.fixture.root / 'tools/shared/test_figure12_direct.py')), \
                 mock.patch.object(figure12_module, 'authenticate_build',
                                   lambda r, b: direct.authenticate_build(r, b, self.fixture.root)), \
                 mock.patch.object(figure12_module.subprocess, 'run', side_effect=fake_f12_subprocess), \
                 mock.patch.dict(os.environ, f12_env, clear=True), \
                 mock.patch.object(sys, 'argv', f12_argv):
                figure12_module.main()
            self.assertTrue(json.loads((f12_out / 'receipt.json').read_text(encoding='utf-8'))['complete'])

            # 8. prepare_parity.py end-to-end (compiles & links with local GHC + CC, verifies local GHC/CC/objects/outputs)
            parity_out = self.fixture.base / 'parity-ok'
            with mock.patch.object(parity_module, 'ROOT', self.fixture.root), \
                 mock.patch.object(parity_module, 'authenticate_build',
                                   lambda r, b: direct.authenticate_build(r, b, self.fixture.root)):
                parity_module.prepare(self.fixture.receipt_path, parity_out)
            parity_receipt = json.loads((parity_out / 'receipt.json').read_text(encoding='utf-8'))
            self.assertTrue(parity_receipt['complete'])
            self.assertEqual(parity_receipt['local_ghc']['ghc']['sha256'], direct.sha(self.fixture.ghc_bin))
            self.assertEqual(parity_receipt['local_cc']['sha256'], direct.sha(self.fixture.cc_bin))
            self.assertIn('corpus', parity_receipt['outputs'])
            self.assertIn('check-target', parity_receipt['outputs'])
            self.assertGreaterEqual(len(parity_receipt['compiled_objects']), len(parity_module.CORPUS) + 3)

    def test_tampering_and_forged_or_missing_transfer_proof_are_rejected(self):
        archive, archive_sha, env = self.fixture.pack_and_unpack_across_images(check_installed=True)
        transfer_path = self.fixture.shared_dir / 'transfer-receipt.json'
        original_transfer = transfer_path.read_text(encoding='utf-8')

        # A. Forged transfer-receipt without SHARED_DIGEST is rejected.
        env_no_digest = {k: v for k, v in env.items() if k != 'SHARED_DIGEST'}
        with mock.patch.dict(os.environ, env_no_digest, clear=True):
            with self.assertRaisesRegex(ValueError, 'SHARED_DIGEST'):
                direct.authenticate_build(self.fixture.receipt_path, self.fixture.bin_dir, self.fixture.root)

        # B. Mismatched SHARED_DIGEST / GITHUB_RUN_ID / GITHUB_SHA / GITHUB_REPOSITORY / RUNNER_OS rejected.
        for key, bad_val in [
            ('SHARED_DIGEST', '0' * 64),
            ('GITHUB_RUN_ID', '99999999'),
            ('GITHUB_SHA', 'deadbeef'),
            ('GITHUB_REPOSITORY', 'fork/mlf'),
            ('RUNNER_OS', 'macOS'),
        ]:
            with self.subTest(env_tamper=key), mock.patch.dict(os.environ, {**env, key: bad_val}, clear=False):
                with self.assertRaises(ValueError):
                    direct.authenticate_build(self.fixture.receipt_path, self.fixture.bin_dir, self.fixture.root)

        # C. Tampered transfer-receipt fields rejected.
        for field, mutator in [
            ('archive_sha256', lambda d: d.update(archive_sha256='f' * 64)),
            ('receipt_sha256', lambda d: d.update(receipt_sha256='f' * 64)),
            ('snapshot_tool_sha256', lambda d: d.update(snapshot_tool_sha256='f' * 64)),
            ('outputs', lambda d: d['outputs'].update(emlf='f' * 64)),
            ('object_inputs', lambda d: d['object_inputs'].update({'objects/Example.o': 'f' * 64})),
            ('optimization', lambda d: d.update(optimization='2')),
        ]:
            with self.subTest(transfer_field=field), mock.patch.dict(os.environ, env, clear=False):
                data = json.loads(original_transfer)
                mutator(data)
                transfer_path.write_text(json.dumps(data), encoding='utf-8')
                try:
                    with self.assertRaises(ValueError):
                        direct.authenticate_build(self.fixture.receipt_path, self.fixture.bin_dir, self.fixture.root)
                finally:
                    transfer_path.write_text(original_transfer, encoding='utf-8')

        # D. Missing transfer-receipt rejected (both with and without SHARED_DIGEST).
        transfer_path.unlink()
        try:
            with mock.patch.dict(os.environ, env, clear=False), self.assertRaisesRegex(ValueError, 'missing transfer receipt'):
                direct.authenticate_build(self.fixture.receipt_path, self.fixture.bin_dir, self.fixture.root)
            with mock.patch.dict(os.environ, env_no_digest, clear=True), self.assertRaisesRegex(ValueError, 'producer input changed'):
                direct.authenticate_build(self.fixture.receipt_path, self.fixture.bin_dir, self.fixture.root)
        finally:
            transfer_path.write_text(original_transfer, encoding='utf-8')

        # E. Symlinked transfer-receipt rejected.
        outside_transfer = self.fixture.base / 'external-transfer.json'
        outside_transfer.write_text(original_transfer, encoding='utf-8')
        transfer_path.unlink()
        transfer_path.symlink_to(outside_transfer)
        try:
            with mock.patch.dict(os.environ, env, clear=False), self.assertRaises(ValueError):
                direct.authenticate_build(self.fixture.receipt_path, self.fixture.bin_dir, self.fixture.root)
        finally:
            transfer_path.unlink()
            transfer_path.write_text(original_transfer, encoding='utf-8')

        # F. Re-packing a transferred directory with ghc-snapshot.py pack MUST be rejected.
        with mock.patch.object(snapshot, 'ROOT', self.fixture.root), \
             mock.patch.object(snapshot, 'SHARED', self.fixture.shared_dir), \
             mock.patch.dict(os.environ, env, clear=False), \
             self.assertRaises(ValueError):
            snapshot.pack('shared', '0')

        # G. Tampering shared_inputs, host_inputs, outputs, object_inputs, or consumer GHC rejected.
        target_checks = [
            ('shared_inputs', self.fixture.root / 'tests/Tests/IndependentCheck.hs', b'tampered shared\n'),
            ('host_inputs', self.fixture.root / 'host/ghc/cbits/host.c', b'tampered host\n'),
            ('outputs', self.fixture.bin_dir / 'emlf', b'tampered emlf\n'),
            ('object_inputs', self.fixture.shared_dir / 'objects/Example.o', b'tampered obj\n'),
            ('consumer_ghc', self.fixture.ghc_bin, b'tampered ghc\n'),
            ('consumer_ghc_settings', self.fixture.ghc_settings, b'tampered settings\n'),
            ('consumer_installed_dep', self.fixture.installed_dep, b'tampered dep\n'),
        ]
        for label, path, bad_bytes in target_checks:
            with self.subTest(tamper=label), mock.patch.dict(os.environ, env, clear=False):
                orig = path.read_bytes()
                path.write_bytes(bad_bytes)
                try:
                    with self.assertRaises(ValueError):
                        direct.authenticate_build(self.fixture.receipt_path, self.fixture.bin_dir, self.fixture.root)
                finally:
                    path.write_bytes(orig)

        # H. Extra unexpected object file in objects/ rejected.
        extra_obj = self.fixture.shared_dir / 'objects/Injected.o'
        extra_obj.write_bytes(b'injected')
        try:
            with mock.patch.dict(os.environ, env, clear=False), self.assertRaises(ValueError):
                direct.authenticate_build(self.fixture.receipt_path, self.fixture.bin_dir, self.fixture.root)
        finally:
            extra_obj.unlink()

        # I. Smuggled files/transfer-receipt.json inside archive rejected by unpack.
        smuggled = self.fixture.base / 'smuggled.tar.gz'
        with tarfile.open(archive, 'r:gz') as src, tarfile.open(smuggled, 'w:gz') as dst:
            for member in src.getmembers():
                dst.addfile(member, src.extractfile(member) if member.isfile() else None)
            info = tarfile.TarInfo('files/transfer-receipt.json')
            raw = original_transfer.encode('utf-8')
            info.size = len(raw)
            dst.addfile(info, io_bytes(raw))
        shutil.rmtree(self.fixture.shared_dir)
        with mock.patch.object(snapshot, 'ROOT', self.fixture.root), \
             mock.patch.object(snapshot, 'SHARED', self.fixture.shared_dir), \
             mock.patch.dict(os.environ, env, clear=False), \
             self.assertRaisesRegex(ValueError, 'transfer receipt'):
            snapshot.unpack('shared', '0', smuggled, direct.sha(smuggled), check_installed=True)
        self.assertFalse(self.fixture.shared_dir.exists())

    def test_prepare_parity_rejects_local_ghc_cc_and_object_drift(self):
        _, _, env = self.fixture.pack_and_unpack_across_images(check_installed=True)
        with mock.patch.dict(os.environ, env, clear=False):
            # 1. Consumer GHC --info mismatch rejected by prepare_parity.py.
            orig_info = self.fixture.ghc_info_source.read_bytes()
            self.fixture.ghc_info_source.write_bytes(b'wrong-ghc-info\n')
            try:
                with mock.patch.object(parity_module, 'ROOT', self.fixture.root), \
                     mock.patch.object(parity_module, 'authenticate_build',
                                       lambda r, b: direct.authenticate_build(r, b, self.fixture.root)), \
                     self.assertRaisesRegex(ValueError, 'local GHC'):
                    parity_module.prepare(self.fixture.receipt_path, self.fixture.base / 'parity-bad-info')
            finally:
                self.fixture.ghc_info_source.write_bytes(orig_info)

            # 2. Consumer ghc-pkg dump mismatch rejected by prepare_parity.py.
            orig_pkg = self.fixture.pkg_dump_source.read_bytes()
            self.fixture.pkg_dump_source.write_bytes(b'name: base\nid: base-wrong\n')
            try:
                with mock.patch.object(parity_module, 'ROOT', self.fixture.root), \
                     mock.patch.object(parity_module, 'authenticate_build',
                                       lambda r, b: direct.authenticate_build(r, b, self.fixture.root)), \
                     self.assertRaisesRegex(ValueError, 'package database'):
                    parity_module.prepare(self.fixture.receipt_path, self.fixture.base / 'parity-bad-pkg')
            finally:
                self.fixture.pkg_dump_source.write_bytes(orig_pkg)

            # 3. Local CC mutation mid-run rejected by prepare_parity.py.
            orig_cc = self.fixture.cc_bin.read_bytes()
            real_run = parity_module.CommandRunner.run

            def mutate_cc_during_link(runner_self, name, command, **kwargs):
                result = real_run(runner_self, name, command, **kwargs)
                if name == 'link-check-target':
                    self.fixture.cc_bin.write_bytes(orig_cc + b'# drifted\n')
                return result

            try:
                with mock.patch.object(parity_module, 'ROOT', self.fixture.root), \
                     mock.patch.object(parity_module, 'authenticate_build',
                                       lambda r, b: direct.authenticate_build(r, b, self.fixture.root)), \
                     mock.patch.object(parity_module.CommandRunner, 'run', mutate_cc_during_link), \
                     self.assertRaisesRegex(ValueError, 'input changed'):
                    parity_module.prepare(self.fixture.receipt_path, self.fixture.base / 'parity-cc-drift')
            finally:
                self.fixture.cc_bin.write_bytes(orig_cc)

            # 4. Compiled object or linked output mutation mid-run rejected by prepare_parity.py.
            def mutate_output_during_link(runner_self, name, command, **kwargs):
                result = real_run(runner_self, name, command, **kwargs)
                if name == 'link-check-target':
                    (runner_self.output / 'objects/host.o').write_bytes(b'corrupted-transport-obj\n')
                return result

            with mock.patch.object(parity_module, 'ROOT', self.fixture.root), \
                 mock.patch.object(parity_module, 'authenticate_build',
                                   lambda r, b: direct.authenticate_build(r, b, self.fixture.root)), \
                 mock.patch.object(parity_module.CommandRunner, 'run', mutate_output_during_link), \
                 self.assertRaisesRegex(ValueError, 'input changed'):
                parity_module.prepare(self.fixture.receipt_path, self.fixture.base / 'parity-obj-drift')

    def test_non_sdk_consumer_shard_unpack_without_installed_ghc_succeeds(self):
        # Shards 3-6 and backends-suite unpack without --check-installed and without $RUNNER_TEMP/ghc.
        with mock.patch.object(snapshot, 'ROOT', self.fixture.root), \
             mock.patch.object(snapshot, 'SHARED', self.fixture.shared_dir), \
             mock.patch.object(snapshot, 'CLEANUP', self.fixture.root / '.mlf-build/ghc-install-cleanup.json'), \
             mock.patch.dict(os.environ, self.fixture.ci_env(image='20261122.23.1'), clear=False):
            snapshot.pack('shared', '0')
        archive = self.fixture.runner_temp / 'shared.tar.gz'
        archive_sha = direct.sha(archive)
        shutil.rmtree(self.fixture.shared_dir)
        shutil.rmtree(self.fixture.ghc_prefix)
        self.fixture.mutate_consumer_host_toolchain()
        env = self.fixture.ci_env(image='20261129.29.1', shared_digest=archive_sha)
        with mock.patch.object(snapshot, 'ROOT', self.fixture.root), \
             mock.patch.object(snapshot, 'SHARED', self.fixture.shared_dir), \
             mock.patch.object(snapshot, 'CLEANUP', self.fixture.root / '.mlf-build/ghc-install-cleanup.json'), \
             mock.patch.dict(os.environ, env, clear=False):
            snapshot.unpack('shared', '0', archive, archive_sha, check_installed=False)
            transfer = json.loads((self.fixture.shared_dir / 'transfer-receipt.json').read_text(encoding='utf-8'))
            self.assertFalse(transfer['check_installed'])
            producer = direct.authenticate_build(self.fixture.receipt_path, self.fixture.bin_dir, self.fixture.root)
            self.assertEqual(producer['optimization'], '0')

    def test_cross_image_o2_transfer_and_parity_preparation_and_invalid_level_rejection(self):
        with tempfile.TemporaryDirectory(prefix='mlf-shared-o2-transfer-test-') as tmp_o2:
            o2_fixture = SharedTransferFixture(tmp_o2, optimization='2')
            _, _, env = o2_fixture.pack_and_unpack_across_images(check_installed=True)
            with mock.patch.dict(os.environ, env, clear=False):
                producer = direct.authenticate_build(o2_fixture.receipt_path, o2_fixture.bin_dir, o2_fixture.root)
                self.assertEqual(producer['optimization'], '2')
                parity_out = o2_fixture.base / 'parity-o2'
                seen_commands = []
                real_run = parity_module.CommandRunner.run

                def record_run(runner_self, name, command, **kwargs):
                    seen_commands.append((name, list(map(str, command))))
                    return real_run(runner_self, name, command, **kwargs)

                with mock.patch.object(parity_module, 'ROOT', o2_fixture.root), \
                     mock.patch.object(parity_module, 'authenticate_build',
                                       lambda r, b: direct.authenticate_build(r, b, o2_fixture.root)), \
                     mock.patch.object(parity_module.CommandRunner, 'run', record_run):
                    parity_module.prepare(o2_fixture.receipt_path, parity_out)

                parity_receipt = json.loads((parity_out / 'receipt.json').read_text(encoding='utf-8'))
                self.assertTrue(parity_receipt['complete'])
                self.assertEqual(parity_receipt['optimization'], '2')
                ghc_commands = [cmd for name, cmd in seen_commands if name.startswith('compile-') or name.startswith('link-')]
                self.assertTrue(ghc_commands)
                for cmd in ghc_commands:
                    self.assertIn('-O2', cmd)
                    self.assertNotIn('-O0', cmd)

                with mock.patch.object(parity_module, 'ROOT', o2_fixture.root), \
                     mock.patch.object(parity_module, 'authenticate_build',
                                       lambda r, b: {**producer, 'optimization': '1'}), \
                     self.assertRaisesRegex(ValueError, 'GHC O0 or O2'):
                    parity_module.prepare(o2_fixture.receipt_path, o2_fixture.base / 'parity-invalid-opt')


class AsyncO2TransferTests(unittest.TestCase):
    """Real snapshot pack, unpack and authentication; only async subprocesses are fixtures."""
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix='mlf-async-o2-transfer-')
        self.addCleanup(tmp.cleanup)
        self.fixture = f = SharedTransferFixture(tmp.name, optimization='2')
        path = 'tools/shared/prepare_async_ghc.py'
        self.prepare = load_module('async_transfer_target', f.write_repo_file(path, (ROOT / path).read_text()))
        self.output = f.root / '.mlf-build/async-ghc'

    def receive(self, *, checked=True):
        # The existing transfer fixture normally varies the host-side linker and
        # compiler between images. Exercise an exact toolchain match first.
        with mock.patch.object(self.fixture, 'mutate_consumer_host_toolchain'):
            return self.fixture.pack_and_unpack_across_images(check_installed=checked)[2]

    def execute(self, env, command, *, cc=None, producer_cc=None, output=None):
        f = self.fixture
        # The synthetic producer pinned the verifier at its actual repository
        # path, so use the very same real authenticator as pack/unpack above.
        with mock.patch.object(self.prepare, 'authenticator', return_value=direct), \
             mock.patch.dict(os.environ, env), mock.patch.object(sys, 'platform', 'linux'), \
             mock.patch.object(subprocess, 'run', side_effect=command):
            return self.prepare.prepare(f.root, output or self.output, str(cc or f.cc_bin), '2',
                                        producer_cc=producer_cc, reuse_shared_o2=True)

    def test_checked_transfer_skips_ghc_and_runs_all_async_probes_on_local_copies(self):
        env = self.receive()
        f = self.fixture
        calls = []
        runner_clang = make_executable(f.base / 'runner-clang', 'local runner compiler')

        def command(argv, **kw):
            label = Path(kw['stdout'].name).stem
            calls.append(label)
            if label == 'runner-build':
                self.assertEqual(Path(argv[0]), runner_clang)
                Path(argv[-1]).write_bytes(b'local C runner')
            elif label == 'runner-protocol':
                kw['stdout'].write(b'1\n')
            else:
                binary = Path(argv[0])
                self.assertEqual(binary.parent, self.output / 'bin')
                self.assertEqual(direct.sha(binary), f.receipt['outputs'][binary.name]['sha256'])
                kw['stdout'].write((self.prepare.IDENTITY + '\n').encode() if label.endswith('-identity')
                                   else {'process-capability': b'1\n', 'completion-capability': b'41\n'}[label])
            return subprocess.CompletedProcess(argv, 0)
        receipt = self.execute(env, command, cc=runner_clang, producer_cc=str(f.cc_bin))
        self.assertTrue(receipt['complete'])
        self.assertEqual(receipt['route'], 'shared-o2')
        self.assertEqual(receipt['producer_cc'], direct.identified(f.cc_bin))
        self.assertEqual(receipt['runner_clang'], direct.identified(runner_clang))
        self.assertEqual(receipt['archive_sha256'], env['SHARED_DIGEST'])
        self.assertEqual(receipt['producer_receipt'], direct.identified(f.receipt_path))
        self.assertEqual(receipt['manager'], direct.identified(self.output / 'bin/mlfpkg'))
        self.assertEqual(calls, ['runner-build', 'runner-protocol', 'emlf-identity', 'mlfpkg-identity',
                                 'process-capability', 'completion-capability'])
        self.assertFalse((f.bin_dir / 'mlf-build-runner').exists())
        self.assertFalse((self.output / 'receipt.json').exists())

    def test_invalid_transfer_or_different_toolchain_never_runs_a_command(self):
        env = self.receive()
        f = self.fixture
        other_arch = 'X64' if env['RUNNER_ARCH'] == 'ARM64' else 'ARM64'
        fixtures = [(dict(env, SHARED_DIGEST='f' * 64), f.cc_bin),
                    (dict(env, GITHUB_SHA='dead' * 10), f.cc_bin),
                    (dict(env, RUNNER_ARCH=other_arch), f.cc_bin),
                    (env, make_executable(f.base / 'other-clang', 'other compiler'))]
        for i, (context, cc) in enumerate(fixtures):
            out = self.output.with_name('reject-' + str(i))
            with self.subTest(i=i), self.assertRaises(ValueError):
                self.execute(context, AssertionError('unexpected subprocess'), cc=cc, output=out)
            self.assertFalse(json.loads((out / 'async-tools.json').read_text())['complete'])
        wrong_cc = make_executable(f.base / 'wrong-producer-cc', 'other compiler')
        with self.assertRaisesRegex(ValueError, 'producer resolved a different input'):
            self.execute(env, AssertionError('unexpected subprocess'), producer_cc=str(wrong_cc),
                         output=self.output.with_name('wrong-producer-cc'))
        f.ar_bin.write_bytes(b'different archive tool')
        with self.assertRaisesRegex(ValueError, 'producer input changed'):
            self.execute(env, AssertionError('unexpected subprocess'))

    def test_other_optimization_and_overlapping_directories_are_rejected(self):
        self.fixture.optimization = self.fixture.receipt['optimization'] = '0'
        self.fixture.write_receipt()
        env = self.receive()
        for out in (self.fixture.shared_dir, self.fixture.shared_dir / 'child', self.fixture.shared_dir.parent):
            with self.subTest(out=out), self.assertRaisesRegex(ValueError, 'separate'):
                self.execute(env, AssertionError('unexpected subprocess'), output=out)
        with self.assertRaisesRegex(ValueError, 'transferred O2 producer'):
            self.execute(env, AssertionError('unexpected subprocess'))

    def test_unchecked_sdk_and_missing_transfer_do_not_fall_back_to_a_build(self):
        env = self.receive(checked=False)
        with self.assertRaisesRegex(ValueError, 'checked SDK'):
            self.execute(env, AssertionError('unexpected subprocess'))
        (self.fixture.shared_dir / direct.TRANSFER_RECEIPT).unlink()
        with self.assertRaises((FileNotFoundError, ValueError)):
            self.execute(env, AssertionError('unexpected subprocess'), output=self.output.with_name('missing'))


def io_bytes(raw):
    import io
    return io.BytesIO(raw)


if __name__ == '__main__':
    unittest.main(verbosity=2)
