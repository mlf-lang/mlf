"""Test per-crate portable LLVM export, verification, Linux bootstrap and Windows verifier."""
import hashlib
import json
import os
from pathlib import Path
import shutil
import stat
import subprocess
import sys
import tarfile
import tempfile
import unittest


ROOT = Path(__file__).resolve().parents[2]
EXPORT_SCRIPT = ROOT / 'tools/release/export-bootstrap-llvm.sh'
PORTABLE_TOOL = ROOT / 'tools/release/portable-llvm.py'
LINUX_SCRIPT = ROOT / 'tools/release/bootstrap-linux.sh'
WINDOWS_COMMON = ROOT / 'tools/release/windows-common.ps1'
WINDOWS_BOOTSTRAP = ROOT / 'tools/release/bootstrap-windows-release.ps1'
WINDOWS_MANAGER = ROOT / 'tools/release/bootstrap-manager.ps1'
WINDOWS_QUALIFY = ROOT / 'tools/release/qualify-windows.ps1'


def write(path, value, executable=False):
    path.parent.mkdir(parents=True, exist_ok=True)
    if isinstance(value, bytes):
        path.write_bytes(value)
    else:
        path.write_text(value, encoding='utf-8')
    if executable:
        path.chmod(0o755)
    return path


def save(path, value):
    return write(path, json.dumps(value, sort_keys=True, indent=2) + '\n')


def sha(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def rewrite_checksums(seed):
    entries = {}
    for root, _, files in os.walk(seed, followlinks=False):
        for name in files:
            if name == 'SHA256SUMS' and Path(root) == seed:
                continue
            fpath = Path(root) / name
            rel = fpath.relative_to(seed).as_posix()
            entries[rel] = sha(fpath)
    write(seed / 'SHA256SUMS', ''.join(f'{entries[k]}  {k}\n' for k in sorted(entries)))


class PortableLlvmTests(unittest.TestCase):
    def setUp(self):
        work = tempfile.TemporaryDirectory(prefix='mlf-portable-llvm-test-')
        self.addCleanup(work.cleanup)
        self.base = Path(work.name).resolve()
        self.work = self.base / 'work'
        self.work.mkdir()
        self.build = self.work / '.mlf-build/bootstrap-stage1'

    def add_library(self, name, extra_ir=''):
        dep = f'pkg/{name}@0.3.0:library'
        lib_id = hashlib.sha256(('symbol:' + dep).encode()).hexdigest()
        lib_key = hashlib.sha256(('cache:' + dep).encode()).hexdigest()
        lib_dir = self.build / 'cache' / lib_key
        lib_dir.mkdir(parents=True, exist_ok=True)
        ir = ('; Generated from checked xMLF using the boxed crate object ABI.\n'
              'source_filename = "emlf-native-crate"\n'
              f'{extra_ir}'
              f'define ptr @mlf_crate_{lib_id}_get(i64 %index) {{\nentry:\n  ret ptr null\n}}\n')
        write(lib_dir / 'library.ll', ir)
        write(lib_dir / 'unit.o', f'mach-o fixture {name}\n')
        save(lib_dir / 'contract.json', {
            'format': 'MLF-NATIVE-CRATE-1', 'export_abi': 'boxed-crate-v1',
            'runtime_abi': 'mlf_require_runtime_v7_abi', 'crate_id': dep,
            'identity': lib_id, 'status': 'eligible',
            'exports': [], 'imports': [], 'constructor_tags': []})
        contract_sha = sha(lib_dir / 'contract.json')
        obj_sha = sha(lib_dir / 'unit.o')
        save(lib_dir / 'native.json', {
            'format': 'MLF-NATIVE-ARTIFACT-1', 'status': 'eligible',
            'crate_id': dep, 'identity': lib_id,
            'contract_sha256': contract_sha, 'sha256': obj_sha})
        files = {p.name: sha(p) for p in lib_dir.iterdir()}
        save(lib_dir / 'artifact.json', {'key': lib_key, 'files': files})
        return {
            'key': lib_key,
            'id': lib_id,
            'dir': lib_dir,
            'row': {
                'dependency': dep, 'identity': lib_id,
                'path': str(lib_dir / 'unit.o'),
                'sha256': obj_sha, 'contract_sha256': contract_sha,
            },
        }

    def make_build(self, *, with_libraries=True, remove_unit_o=False):
        if self.build.exists():
            shutil.rmtree(self.build)
        self.emlf_called = self.base / 'emlf.called'
        if self.emlf_called.exists():
            self.emlf_called.unlink()
        libs = {}
        builds = []
        if with_libraries:
            # Include a quoted string constant containing "target triple" to verify
            # target-directive validation does not false-positive on string literals.
            quoted = '@str.0 = private unnamed_addr constant [14 x i8] c"target triple\\00"\n'
            libs['foundation'] = self.add_library('mlf-foundation')
            libs['llvm'] = self.add_library('mlf-llvm')
            libs['package'] = self.add_library('mlf-package-core', extra_ir=quoted)
            for lib in libs.values():
                builds.append({'kind': 'native crate library', 'key': lib['key']})
                if remove_unit_o:
                    (lib['dir'] / 'unit.o').unlink()
        write(self.build / 'bin/mlf-build-runner', '#!/bin/sh\necho 1\n', executable=True)
        publications = []
        for tool in ('emlf', 'mlfpkg'):
            key = hashlib.sha256(('tool:' + tool).encode()).hexdigest()
            target = self.build / 'cache' / key
            target.mkdir(parents=True)
            stub = (f'#!/bin/sh\nprintf called > "{self.emlf_called}"\nexit 99\n'
                    if tool == 'emlf' else '#!/bin/sh\nexit 99\n')
            bin_file = write(self.build / 'bin' / tool, stub, executable=True)
            shutil.copy2(bin_file, target / 'program')
            tool_libs = []
            if with_libraries:
                if tool == 'emlf':
                    tool_libs = [libs['llvm']['row'], libs['foundation']['row']]
                else:
                    tool_libs = [libs['foundation']['row'], libs['package']['row']]
            decls = ''.join(f'declare ptr @mlf_crate_{row["identity"]}_get(i64)\n' for row in tool_libs)
            write(target / 'program.ll',
                  '; Generated from checked xMLF using the boxed crate object ABI.\n'
                  'source_filename = "emlf-native-crate"\n'
                  f'{decls}'
                  'define i32 @main(i32 %argc, ptr %argv) {\nentry:\n  ret i32 0\n}\n')
            save(target / 'native-dependencies.json', {'dependency_modes': [], 'objects': tool_libs})
            files = {p.name: sha(p) for p in target.iterdir()}
            save(target / 'artifact.json', {'key': key, 'files': files})
            publications.append({
                'name': tool, 'key': key, 'artifact': str(target),
                'binary': str(target / 'program'), 'files': files,
            })
            builds.append({'kind': 'executable mlf-compiler:' + tool, 'key': key})
        save(self.build / 'build-report.json', {
            'complete': True, 'implementation': 'MLF',
            'cache_directory': str(self.build / 'cache'),
            'pending-publications': publications,
            'builds': builds,
        })
        return libs

    def run_export(self, *, error=False):
        result = subprocess.run(
            ['bash', str(EXPORT_SCRIPT), str(self.build)],
            cwd=self.work, text=True, capture_output=True, timeout=30,
        )
        if error:
            self.assertNotEqual(result.returncode, 0, result.stdout)
        else:
            self.assertEqual(result.returncode, 0, result.stderr)
        return result

    def run_verify(self, seed, *, error=False):
        result = subprocess.run(
            [sys.executable, '-B', str(PORTABLE_TOOL), 'verify', str(seed)],
            cwd=self.work, text=True, capture_output=True, timeout=30,
        )
        if error:
            self.assertNotEqual(result.returncode, 0, result.stdout)
        else:
            self.assertEqual(result.returncode, 0, result.stderr)
        return result

    def test_export_multicrate_deduplicated_and_zero_emlf_calls(self):
        # Also simulate a restored root checkpoint where unit.o was not packed.
        libs = self.make_build(with_libraries=True, remove_unit_o=True)
        self.run_export()
        self.assertFalse(self.emlf_called.exists(), 'export must never invoke emlf')

        portable = self.work / '.mlf-build/portable-llvm'
        manifest = json.loads((portable / 'manifest.json').read_text())
        self.assertEqual(manifest['format'], 'mlf-portable-llvm-v2')
        self.assertEqual(len(manifest['libraries']), 3)
        self.assertEqual(
            manifest['tools']['emlf']['libraries'],
            [f"libraries/{libs['llvm']['id']}.ll", f"libraries/{libs['foundation']['id']}.ll"],
        )
        self.assertEqual(
            manifest['tools']['mlfpkg']['libraries'],
            [f"libraries/{libs['foundation']['id']}.ll", f"libraries/{libs['package']['id']}.ll"],
        )
        checksum_lines = (portable / 'SHA256SUMS').read_text().splitlines()
        self.assertEqual(len(checksum_lines), 6)  # 3 libs + emlf.ll + mlfpkg.ll + manifest.json
        self.run_verify(portable)

        candidate = self.work / '.mlf-build/mac-candidate'
        self.assertTrue((candidate / 'build-report.json').is_file())
        with tarfile.open(candidate / 'tools.tar.gz', 'r:gz') as archive:
            names = set(archive.getnames())
            self.assertIn('bin/emlf', names)
            self.assertIn('bin/mlfpkg', names)

    def test_export_single_file_mode_with_empty_objects(self):
        self.make_build(with_libraries=False)
        self.run_export()
        self.assertFalse(self.emlf_called.exists())
        portable = self.work / '.mlf-build/portable-llvm'
        manifest = json.loads((portable / 'manifest.json').read_text())
        self.assertEqual(manifest['format'], 'mlf-portable-llvm-v2')
        self.assertEqual(manifest['libraries'], [])
        self.assertEqual(manifest['tools']['emlf']['libraries'], [])
        self.assertEqual(manifest['tools']['mlfpkg']['libraries'], [])
        self.assertFalse((portable / 'libraries').exists())
        self.assertEqual(len((portable / 'SHA256SUMS').read_text().splitlines()), 3)
        self.run_verify(portable)

    def test_export_rejects_target_directives_and_missing_crate_entry(self):
        libs = self.make_build(with_libraries=True)
        # 1. Inject target triple into library.ll (and update artifact.json so only IR guard catches it)
        lib_dir = libs['foundation']['dir']
        lib_ll = lib_dir / 'library.ll'
        good_ll = lib_ll.read_text()
        lib_ll.write_text('target triple = "arm64-apple-macosx26.0.0"\n' + good_ll)
        art = json.loads((lib_dir / 'artifact.json').read_text())
        art['files']['library.ll'] = sha(lib_ll)
        save(lib_dir / 'artifact.json', art)
        self.assertIn('target-specific LLVM directive', self.run_export(error=True).stderr)
        self.assertFalse((self.work / '.mlf-build/portable-llvm').exists())

        # 2. Missing crate export entry in library.ll
        lib_ll.write_text('; valid header without crate_get\n')
        art['files']['library.ll'] = sha(lib_ll)
        save(lib_dir / 'artifact.json', art)
        self.assertIn('missing crate export entry', self.run_export(error=True).stderr)

        # Restore library.ll and inject target datalayout into emlf program.ll
        lib_ll.write_text(good_ll)
        art['files']['library.ll'] = sha(lib_ll)
        save(lib_dir / 'artifact.json', art)
        emlf_key = hashlib.sha256(b'tool:emlf').hexdigest()
        prog_ll = self.build / 'cache' / emlf_key / 'program.ll'
        prog_ll.write_text('target datalayout = "e-m:o-i64:64"\n' + prog_ll.read_text())
        p_art = json.loads((self.build / 'cache' / emlf_key / 'artifact.json').read_text())
        p_art['files']['program.ll'] = sha(prog_ll)
        save(self.build / 'cache' / emlf_key / 'artifact.json', p_art)
        report = json.loads((self.build / 'build-report.json').read_text())
        for pub in report['pending-publications']:
            if pub['name'] == 'emlf':
                pub['files'] = p_art['files']
        save(self.build / 'build-report.json', report)
        self.assertIn('target-specific LLVM directive', self.run_export(error=True).stderr)
        self.assertFalse((self.work / '.mlf-build/portable-llvm').exists())

    def test_export_rejects_tampering_symlink_traversal_and_existing_output(self):
        libs = self.make_build(with_libraries=True)
        lib_ll = libs['foundation']['dir'] / 'library.ll'
        good = lib_ll.read_bytes()
        lib_ll.write_text('; tampered\n')
        self.assertIn('SHA-256 mismatch', self.run_export(error=True).stderr)
        lib_ll.write_bytes(good)

        # Symlinked library.ll
        outside = write(self.base / 'outside.ll', good)
        lib_ll.unlink()
        lib_ll.symlink_to(outside)
        self.assertIn('non-symlink', self.run_export(error=True).stderr)
        lib_ll.unlink()
        lib_ll.write_bytes(good)

        # Pre-existing output rejected
        (self.work / '.mlf-build/portable-llvm').mkdir(parents=True)
        self.assertIn('fresh portable-llvm', self.run_export(error=True).stderr)

    def test_verify_rejects_tampered_bundle_variants(self):
        libs = self.make_build(with_libraries=True)
        self.run_export()
        good_seed = self.work / '.mlf-build/portable-llvm'
        foundation_rel = f"libraries/{libs['foundation']['id']}.ll"

        def clone_seed(name):
            dst = self.base / ('seed-' + name)
            shutil.copytree(good_seed, dst)
            return dst

        # 1. Tampered library.ll
        s = clone_seed('tampered-lib')
        (s / foundation_rel).write_text('; tampered\n')
        self.assertIn('SHA-256 mismatch', self.run_verify(s, error=True).stderr)

        # 2. Tampered manifest.json
        s = clone_seed('tampered-manifest')
        m = json.loads((s / 'manifest.json').read_text())
        m['tools']['emlf']['libraries'].reverse()
        save(s / 'manifest.json', m)
        self.assertIn('SHA-256 mismatch for manifest.json', self.run_verify(s, error=True).stderr)

        # 3. Missing library file (even after updating SHA256SUMS)
        s = clone_seed('missing-lib')
        (s / foundation_rel).unlink()
        rewrite_checksums(s)
        self.assertIn('checksum mismatch in manifest', self.run_verify(s, error=True).stderr)

        # 4. Extra rogue file in directory
        s = clone_seed('extra-file')
        write(s / 'rogue.ll', '; rogue\n')
        self.assertIn('file inventory differs', self.run_verify(s, error=True).stderr)

        # 5. Orphan unreferenced library (consistent manifest + SHA256SUMS, but unused by both tools)
        s = clone_seed('orphan-lib')
        orphan_id = 'a' * 64
        orphan_rel = f'libraries/{orphan_id}.ll'
        write(s / orphan_rel, f'define ptr @mlf_crate_{orphan_id}_get(i64 %i) {{\n  ret ptr null\n}}\n')
        m = json.loads((s / 'manifest.json').read_text())
        m['libraries'].append({
            'contract_sha256': 'b' * 64, 'dependency': 'pkg/orphan@0.3.0:library',
            'identity': orphan_id, 'path': orphan_rel, 'sha256': sha(s / orphan_rel),
        })
        m['libraries'].sort(key=lambda e: e['path'])
        save(s / 'manifest.json', m)
        rewrite_checksums(s)
        self.assertIn('unreferenced shared library', self.run_verify(s, error=True).stderr)

        # 6. Path traversal in SHA256SUMS
        s = clone_seed('traversal')
        write(s / 'SHA256SUMS', (s / 'SHA256SUMS').read_text() + f"{'0'*64}  ../escape.ll\n")
        self.assertIn('invalid relative path', self.run_verify(s, error=True).stderr)

        # 7. Symlink in seed directory
        s = clone_seed('symlink')
        target_outside = write(self.base / 'sym.ll', (s / foundation_rel).read_bytes())
        (s / foundation_rel).unlink()
        (s / foundation_rel).symlink_to(target_outside)
        self.assertIn('symlink', self.run_verify(s, error=True).stderr)

        # 8. Injected target triple even with re-signed manifest.json and SHA256SUMS
        s = clone_seed('triple')
        (s / foundation_rel).write_text('target triple = "x86_64-pc-linux-gnu"\n' + (s / foundation_rel).read_text())
        m = json.loads((s / 'manifest.json').read_text())
        for entry in m['libraries']:
            if entry['path'] == foundation_rel:
                entry['sha256'] = sha(s / foundation_rel)
        save(s / 'manifest.json', m)
        rewrite_checksums(s)
        self.assertIn('target-specific LLVM directive', self.run_verify(s, error=True).stderr)

    def test_bootstrap_linux_compiles_each_library_once_and_links_exact_order(self):
        libs = self.make_build(with_libraries=True)
        self.run_export()
        seed = self.work / '.mlf-build/portable-llvm'

        # Build a minimal sandbox checkout that runs the real bootstrap-linux.sh.
        sandbox = self.base / 'linux-sandbox'
        for rel in ('tools/release/bootstrap-linux.sh', 'tools/release/portable-llvm.py',
                    'tools/release/test-events.sh', 'tools/testing/native-events.sh'):
            dst = sandbox / rel
            dst.parent.mkdir(parents=True, exist_ok=True)
            shutil.copy2(ROOT / rel, dst)
        write(sandbox / 'runtime/mlf_runtime.c', '/* fixture runtime */\n')
        write(sandbox / 'runtime/mlf_build_runner.c', '/* fixture runner */\n')
        write(sandbox / 'tools/release/bootstrap-manager.sh',
              '#!/usr/bin/env bash\n'
              'set -euo pipefail\n'
              'mkdir -p "$1/bin"\n'
              'cp "$MLF_PACKAGE_MANAGER" "$1/bin/mlfpkg"\n'
              'printf "%s\\n" "$MLF_COMPILER" > "$1/compiler.path"\n',
              executable=True)

        fake_bin = self.base / 'fake-bin'
        clang_log = self.base / 'clang-calls.jsonl'
        write(fake_bin / 'uname',
              '#!/bin/sh\n'
              'case "${1:-}" in -s) echo Linux ;; -m) echo x86_64 ;; *) echo Linux x86_64 ;; esac\n',
              executable=True)
        write(fake_bin / 'pkg-config',
              '#!/bin/sh\n'
              'case "${1:-}" in --cflags) echo -I/stub/include ;; --libs) echo -lgmp ;; esac\n',
              executable=True)
        write(fake_bin / 'nproc', '#!/bin/sh\necho 2\n', executable=True)
        write(fake_bin / 'sha256sum',
              f'#!{sys.executable}\n'
              'import hashlib, pathlib, re, sys\n'
              'assert sys.argv[1:] == ["--check", "--strict", "SHA256SUMS"], sys.argv\n'
              'for line in pathlib.Path("SHA256SUMS").read_text().splitlines():\n'
              '    m = re.fullmatch(r"([0-9a-f]{64})  (.+)", line)\n'
              '    assert m, line\n'
              '    assert hashlib.sha256(pathlib.Path(m.group(2)).read_bytes()).hexdigest() == m.group(1), line\n',
              executable=True)
        write(fake_bin / 'fake-clang',
              f'#!{sys.executable}\n'
              'import json, os, pathlib, sys\n'
              'argv = sys.argv[1:]\n'
              'if argv == ["--version"]:\n'
              '    print("clang version 20.0.0 stub")\n'
              '    raise SystemExit(0)\n'
              'with open(os.environ["CLANG_LOG"], "a", encoding="utf-8") as log:\n'
              '    log.write(json.dumps(argv) + "\\n")\n'
              'out = pathlib.Path(argv[argv.index("-o") + 1])\n'
              'out.parent.mkdir(parents=True, exist_ok=True)\n'
              'if "-c" in argv:\n'
              '    out.write_text("stub object\\n")\n'
              'else:\n'
              '    ident = os.environ.get("FAKE_IDENTITY", "MLF/shared-haskell-v1 native-MLF")\n'
              '    out.write_text(\n'
              '        "#!/bin/sh\\n"\n'
              '        "if [ \\"${1:-}\\" = --protocol-version ]; then echo 1; exit 0; fi\\n"\n'
              '        f"if [ \\"${1:-}\\" = --implementation-identity ]; then echo \'{ident}\'; exit 0; fi\\n"\n'
              '        "if [ \\"${1:-}\\" = --type ]; then echo \'a -> a\'; exit 0; fi\\n"\n'
              '        "for arg in \\"$@\\"; do\\n"\n'
              '        "  if [ \\"${prev:-}\\" = --build-dir ]; then mkdir -p \\"$arg/bin\\"; touch \\"$arg/bin/emlf\\" \\"$arg/bin/mlfpkg\\"; fi\\n"\n'
              '        "  prev=$arg\\n"\n'
              '        "done\\n"\n'
              '        "exit 0\\n"\n'
              '    )\n'
              '    out.chmod(0o755)\n',
              executable=True)

        events_path = self.base / 'linux.events.jsonl'
        env = {
            **os.environ,
            'PATH': str(fake_bin) + os.pathsep + os.environ['PATH'],
            'CC': str(fake_bin / 'fake-clang'),
            'CLANG_LOG': str(clang_log),
            'MLF_TEST_SUITE': 'bootstrap-linux-llvm',
            'MLF_TEST_EVENTS': str(events_path),
        }
        if sys.platform == 'darwin':
            # macOS caps hard stack limit at 64 MiB; Linux permits ulimit -s unlimited.
            bash_env = write(self.base / 'darwin-bash-env.sh', 'ulimit() { :; }\n')
            env['BASH_ENV'] = str(bash_env)
        out_dir = self.base / 'linux-out'
        cand_dir = self.base / 'linux-cand'
        res = subprocess.run(
            ['bash', str(sandbox / 'tools/release/bootstrap-linux.sh'), str(seed), str(out_dir), str(cand_dir)],
            cwd=sandbox, env=env, text=True, capture_output=True, timeout=30,
        )
        self.assertEqual(res.returncode, 0, res.stderr)

        # Verify test event contract preserved
        ev = [json.loads(line) for line in events_path.read_text().splitlines()]
        passed = [row['id'] for row in ev if row.get('status') == 'pass']
        self.assertEqual(passed, [
            'bootstrap/linux/portable-seed',
            'bootstrap/linux/native-seed',
            'bootstrap/linux/native-manager',
            'bootstrap/linux/fresh-candidate',
        ])

        # Verify each shared library .ll was compiled ONCE and each tool linked its exact ordered libs.
        calls = [json.loads(line) for line in clang_log.read_text().splitlines()]
        compiled_libs = [
            Path(c[c.index('-c') + 1]).name
            for c in calls
            if '-c' in c and c[c.index('-c') + 1].endswith('.ll') and '/libraries/' in c[c.index('-c') + 1]
        ]
        self.assertEqual(len(compiled_libs), 3)
        self.assertEqual(len(set(compiled_libs)), 3)

        link_calls = {
            Path(c[c.index('-o') + 1]).name: c
            for c in calls
            if '-c' not in c and Path(c[c.index('-o') + 1]).name in ('emlf', 'mlfpkg')
        }
        self.assertEqual(
            [Path(arg).name for arg in link_calls['emlf'] if arg.endswith('.o')],
            ['emlf.o', f"{libs['llvm']['id']}.o", f"{libs['foundation']['id']}.o", 'runtime.o'],
        )
        self.assertEqual(
            [Path(arg).name for arg in link_calls['mlfpkg'] if arg.endswith('.o')],
            ['mlfpkg.o', f"{libs['foundation']['id']}.o", f"{libs['package']['id']}.o", 'runtime.o'],
        )
        self.assertTrue((out_dir / 'seed/LLVM-SHA256SUMS').is_file())
        self.assertTrue((out_dir / 'seed/LLVM-MANIFEST.json').is_file())

        # Negative: wrong --implementation-identity fails closed
        bad_out = self.base / 'linux-bad-id'
        bad_res = subprocess.run(
            ['bash', str(sandbox / 'tools/release/bootstrap-linux.sh'), str(seed), str(bad_out), str(self.base / 'cand2')],
            cwd=sandbox, env={**env, 'FAKE_IDENTITY': 'MLF/shared-haskell-v1 GHC'},
            text=True, capture_output=True, timeout=30,
        )
        self.assertNotEqual(bad_res.returncode, 0)

        # Negative: tampered library.ll fails closed in bootstrap-linux.sh before clang runs
        tampered_seed = self.base / 'seed-linux-tampered'
        shutil.copytree(seed, tampered_seed)
        (tampered_seed / f"libraries/{libs['foundation']['id']}.ll").write_text('; tampered\n')
        clang_log.unlink()
        bad_res2 = subprocess.run(
            ['bash', str(sandbox / 'tools/release/bootstrap-linux.sh'), str(tampered_seed), str(self.base / 'linux-bad-seed'), str(self.base / 'cand3')],
            cwd=sandbox, env=env, text=True, capture_output=True, timeout=30,
        )
        self.assertNotEqual(bad_res2.returncode, 0)
        self.assertFalse(clang_log.exists(), 'clang must not run on unverified seed')

    def test_windows_shared_source_lf_and_manager_contract(self):
        hs_attr = subprocess.check_output(
            ['git', '-C', str(ROOT), 'check-attr', 'text', 'eol', '--', 'package/MLF/Entry/Mlfpkg.hs'],
            text=True,
        )
        self.assertIn('text: set', hs_attr)
        self.assertIn('eol: lf', hs_attr)
        bench_attr = subprocess.check_output(
            ['git', '-C', str(ROOT), 'check-attr', 'text', '--', 'benchmarks/regex-redux/haskell/main.hs'],
            text=True,
        )
        self.assertIn('text: unset', bench_attr)
        script = WINDOWS_MANAGER.read_text(encoding='utf-8')
        self.assertNotIn('mlf-bootstrap-manager', script)
        self.assertIn('"$root/mlf-package.json"', script)
        self.assertIn("'--locked'", script)
        self.assertIn("'21600'", script)
        self.assertIn('MLF/shared-haskell-v1 native-MLF', script)
        qualify_script = WINDOWS_QUALIFY.read_text(encoding='utf-8')
        self.assertIn("'--timeout','21600','--locked','build','--target','compiler-tests'", qualify_script)

    @unittest.skipUnless(shutil.which('pwsh'), 'pwsh not installed on this host')
    def test_windows_verifier_and_ps1_syntax(self):
        libs = self.make_build(with_libraries=True)
        self.run_export()
        good_seed = self.work / '.mlf-build/portable-llvm'
        foundation_rel = f"libraries/{libs['foundation']['id']}.ll"

        # 1. Syntax-check all Windows bootstrap and qualification PowerShell scripts with PowerShell AST parser.
        parse_cmd = (
            "$ErrorActionPreference = 'Stop'; "
            "foreach ($p in @($env:PS_FILE_1, $env:PS_FILE_2, $env:PS_FILE_3, $env:PS_FILE_4, "
            "$env:PS_FILE_5, $env:PS_FILE_6)) { "
            "  $tokens = $null; $errors = $null; "
            "  $null = [System.Management.Automation.Language.Parser]::ParseFile($p, [ref]$tokens, [ref]$errors); "
            "  if ($errors.Count -gt 0) { throw ($errors | Out-String) } "
            "}"
        )
        res = subprocess.run(
            ['pwsh', '-NoProfile', '-Command', parse_cmd],
            env={**os.environ, 'PS_FILE_1': str(WINDOWS_COMMON), 'PS_FILE_2': str(WINDOWS_BOOTSTRAP),
                 'PS_FILE_3': str(WINDOWS_MANAGER), 'PS_FILE_4': str(WINDOWS_QUALIFY),
                 'PS_FILE_5': str(ROOT / 'tools/release/test-windows-runtime.ps1'),
                 'PS_FILE_6': str(ROOT / 'tests/native/win64_stackmap/run.ps1')},
            text=True, capture_output=True, timeout=30,
        )
        self.assertEqual(res.returncode, 0, res.stderr)

        # Verify Invoke-ReleaseCommand prints the last 60 lines of log on failure.
        fail_log = self.base / 'fail-tail.log'
        tail_cmd = (
            "$ErrorActionPreference = 'Stop'; "
            ". $env:PS_COMMON; "
            "Invoke-ReleaseCommand $env:PY_EXE @('-c', 'import sys; [print(f\"line-{i}\") for i in range(1, 81)]; sys.exit(7)') $env:FAIL_LOG $env:WORK_DIR"
        )
        tail_res = subprocess.run(
            ['pwsh', '-NoProfile', '-Command', tail_cmd],
            env={**os.environ, 'PS_COMMON': str(WINDOWS_COMMON), 'PY_EXE': sys.executable,
                 'FAIL_LOG': str(fail_log), 'WORK_DIR': str(self.base)},
            text=True, capture_output=True, timeout=30,
        )
        self.assertNotEqual(tail_res.returncode, 0)
        self.assertIn('last 60 of 80 lines', tail_res.stderr)
        self.assertIn('line-21', tail_res.stderr)
        self.assertIn('line-80', tail_res.stderr)
        self.assertNotIn('line-20\n', tail_res.stderr)
        self.assertEqual(len(fail_log.read_text().splitlines()), 80)

        def run_ps_verify(seed_dir, expect_error=False):
            cmd = (
                "$ErrorActionPreference = 'Stop'; "
                ". $env:PS_COMMON; "
                "$r = Read-PortableLlvmSeed $env:PS_SEED; "
                "Write-Output ($r['manifest']['format'] + ':' + $r['libraries'].Count)"
            )
            r = subprocess.run(
                ['pwsh', '-NoProfile', '-Command', cmd],
                env={**os.environ, 'PS_COMMON': str(WINDOWS_COMMON), 'PS_SEED': str(seed_dir)},
                text=True, capture_output=True, timeout=30,
            )
            if expect_error:
                self.assertNotEqual(r.returncode, 0, r.stdout)
            else:
                self.assertEqual(r.returncode, 0, r.stderr)
            return r

        # 2. Valid multi-crate seed passes
        ok = run_ps_verify(good_seed)
        self.assertEqual(ok.stdout.strip(), 'mlf-portable-llvm-v2:3')

        # 3. Negative controls in PowerShell verifier
        tampered = self.base / 'ps-tampered'
        shutil.copytree(good_seed, tampered)
        (tampered / foundation_rel).write_text('; tampered\n')
        run_ps_verify(tampered, expect_error=True)

        tampered_manifest = self.base / 'ps-manifest'
        shutil.copytree(good_seed, tampered_manifest)
        m = json.loads((tampered_manifest / 'manifest.json').read_text())
        m['tools']['emlf']['libraries'].reverse()
        save(tampered_manifest / 'manifest.json', m)
        run_ps_verify(tampered_manifest, expect_error=True)

        extra = self.base / 'ps-extra'
        shutil.copytree(good_seed, extra)
        write(extra / 'extra.ll', '; rogue\n')
        run_ps_verify(extra, expect_error=True)

        missing = self.base / 'ps-missing'
        shutil.copytree(good_seed, missing)
        (missing / foundation_rel).unlink()
        rewrite_checksums(missing)
        run_ps_verify(missing, expect_error=True)

        orphan = self.base / 'ps-orphan'
        shutil.copytree(good_seed, orphan)
        orphan_id = 'c' * 64
        orphan_rel = f'libraries/{orphan_id}.ll'
        write(orphan / orphan_rel, f'define ptr @mlf_crate_{orphan_id}_get(i64 %i) {{\n  ret ptr null\n}}\n')
        m = json.loads((orphan / 'manifest.json').read_text())
        m['libraries'].append({
            'contract_sha256': 'd' * 64, 'dependency': 'pkg/orphan@0.3.0:library',
            'identity': orphan_id, 'path': orphan_rel, 'sha256': sha(orphan / orphan_rel),
        })
        m['libraries'].sort(key=lambda e: e['path'])
        save(orphan / 'manifest.json', m)
        rewrite_checksums(orphan)
        run_ps_verify(orphan, expect_error=True)

        traversal = self.base / 'ps-traversal'
        shutil.copytree(good_seed, traversal)
        write(traversal / 'SHA256SUMS', (traversal / 'SHA256SUMS').read_text() + f"{'0'*64}  ../escape.ll\n")
        run_ps_verify(traversal, expect_error=True)

        symlink_seed = self.base / 'ps-symlink'
        shutil.copytree(good_seed, symlink_seed)
        outside = write(self.base / 'ps-sym.ll', (symlink_seed / foundation_rel).read_bytes())
        (symlink_seed / foundation_rel).unlink()
        (symlink_seed / foundation_rel).symlink_to(outside)
        run_ps_verify(symlink_seed, expect_error=True)

        triple = self.base / 'ps-triple'
        shutil.copytree(good_seed, triple)
        (triple / foundation_rel).write_text('target triple = "x86_64-pc-windows-gnu"\n' + (triple / foundation_rel).read_text())
        m = json.loads((triple / 'manifest.json').read_text())
        for entry in m['libraries']:
            if entry['path'] == foundation_rel:
                entry['sha256'] = sha(triple / foundation_rel)
        save(triple / 'manifest.json', m)
        rewrite_checksums(triple)
        run_ps_verify(triple, expect_error=True)

        # 4. Valid single-file seed (libraries: []) passes
        shutil.rmtree(self.work / '.mlf-build/portable-llvm')
        shutil.rmtree(self.work / '.mlf-build/mac-candidate')
        self.make_build(with_libraries=False)
        self.run_export()
        ok_single = run_ps_verify(self.work / '.mlf-build/portable-llvm')
        self.assertEqual(ok_single.stdout.strip(), 'mlf-portable-llvm-v2:0')


if __name__ == '__main__':
    unittest.main()
