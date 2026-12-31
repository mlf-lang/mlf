#!/usr/bin/env python3
"""Prepare a native compiler for the public POSIX async bootstrap entry point."""
import argparse
import fcntl
import json
import os
from pathlib import Path
import shutil
import subprocess
import tempfile

from build_native_seed import GHC, NATIVE, ROOT, build, identified, verify_file
from prepare_async_ghc import COMPLETION, PROCESS
import tomllib


def source_inventory():
    manifest = ROOT / 'shared-sources.toml'
    paths = {ROOT / row['path'] for row in tomllib.loads(manifest.read_text(encoding='utf-8'))['modules']}
    paths.update(ROOT.glob('libraries/*/mlf.toml'))
    paths.update(ROOT.glob('runtime/*.[ch]'))
    paths.update([manifest, ROOT / 'mlf.toml', ROOT / 'bootstrap/MLF/mlf.toml',
                  ROOT / 'VERSION',
                  ROOT / 'scripts/bootstrap-async.sh', Path(__file__).resolve()])
    return ''.join(identified(path)['sha256'] + '  ' + str(path.relative_to(ROOT)) + '\n'
                   for path in sorted(paths))


def runtime_inventory(directory):
    return {path.name: identified(path) for path in sorted(directory.glob('*.[ch]'))}


def prepare(output, verify_only):
    output.mkdir(parents=True, exist_ok=True)
    with (output / '.async-bootstrap.lock').open('a') as lock:
        fcntl.flock(lock, fcntl.LOCK_EX)
        run = Path(tempfile.mkdtemp(prefix='run-', dir=output))
        proof = {'complete': False, 'commands': [], 'directory': str(run),
                 'source': subprocess.check_output(['git', 'rev-parse', 'HEAD'], cwd=ROOT, text=True).strip()}

        def save():
            path = run / 'receipt.tmp'
            path.write_text(json.dumps(proof, indent=2) + '\n')
            path.replace(output / 'bootstrap.json')

        def probe(label, args, expected=None):
            command = {'argv': list(map(str, args)), 'cwd': str(ROOT)}
            proof['commands'].append(command)
            save()
            result = subprocess.run(command['argv'], cwd=ROOT, capture_output=True, timeout=120)
            command['exit_code'] = result.returncode
            for suffix, data in [('stdout', result.stdout), ('stderr', result.stderr)]:
                path = run / (label + '.' + suffix)
                path.write_bytes(data)
                command[suffix] = identified(path)
            save()
            result.check_returncode()
            value = result.stdout.decode().rstrip('\n')
            if expected is not None and result.stdout != (expected + '\n').encode():
                raise ValueError(f'{label} returned {value!r}, expected {expected!r}')
            return value

        save()
        public = ['stage1', 'stage2', 'compiler.path', 'manager.path', 'compilers.sha256', 'manager.sha256',
                  'capability.txt', 'completion-capability.txt', 'source-identity.txt',
                  'implementation-identity.txt', 'manager-implementation-identity.txt']
        for name in public:
            (output / name).unlink(missing_ok=True)

        compiler, manager = (os.environ.get(k) for k in ('MLF_COMPILER', 'MLF_PACKAGE_MANAGER'))
        ghc_build = os.environ.get('MLF_GHC_BUILD_DIR')
        ghc_build = Path(ghc_build).resolve() if ghc_build else None
        if bool(compiler) != bool(manager):
            raise ValueError('supply both MLF_COMPILER and MLF_PACKAGE_MANAGER')
        if not verify_only:
            inputs = source_inventory()
            listing = run / 'source-inputs.sha256'
            listing.write_text(inputs)
            proof['source_inputs'] = identified(listing)
            save()
        identity = GHC
        if compiler:
            compiler, manager = (Path(shutil.which(p) or p).resolve(strict=True) for p in (compiler, manager))
            identity = probe('input-compiler', [compiler, '--implementation-identity'])
            probe('input-manager', [manager, '--implementation-identity'], identity)
            if identity == GHC:
                ghc_build = ghc_build or compiler.parent.parent
                if (compiler, manager) != (ghc_build / 'bin/emlf', ghc_build / 'bin/mlfpkg'):
                    raise ValueError('explicit hosted tools differ from the selected GHC receipt')
            elif identity != NATIVE:
                raise ValueError('expected a current GHC or native-MLF input pair')
        if identity == GHC:
            seed = run / 'seed'
            build(seed, 'hosted' if verify_only else 'native-tools', ghc_build)
            seed_receipt = json.loads((seed / 'bootstrap.json').read_text())
            stage = seed_receipt['stage0' if verify_only else 'stage1']
            compiler, manager, runner = (Path(item['path']) for item in
                                         [stage['tools']['emlf'], stage['tools']['mlfpkg'], stage['runner']])
            proof.update(route=seed_receipt['route'], producer=identified(seed / 'bootstrap.json'))
        else:
            runner = Path(os.environ.get('MLF_BUILD_RUNNER') or manager.with_name('mlf-build-runner'))
            proof['route'] = 'explicit-native'
        tools = {k: identified(p) for k, p in [('compiler', compiler), ('manager', manager), ('runner', runner)]}
        proof['tools'] = tools
        probe('runner-protocol', [runner, '--protocol-version'], '1')
        if verify_only:
            for item in tools.values():
                verify_file(item)
            proof.update(phase='seed-verified-only', identity=identity)
            save()
            return
        probe('compiler-identity', [compiler, '--implementation-identity'], NATIVE)
        probe('manager-identity', [manager, '--implementation-identity'], NATIVE)
        # The GHC build links the checkout's runtime explicitly. An external
        # native compiler can have its own SDK runtime beside the executable.
        runtime_dir = ROOT / 'runtime'
        if identity == NATIVE:
            runtime = Path(probe('input-runtime', [compiler, '--llvm-runtime']))
            if not runtime.is_absolute() or runtime.name != 'mlf_runtime.c':
                raise ValueError(f'unexpected compiler runtime path: {runtime}')
            runtime_dir = runtime.parent
        runtime_inputs = runtime_inventory(runtime_dir)
        proof['runtime_inputs'] = runtime_inputs
        if not {'mlf_runtime.c', 'mlf_runtime.h'} <= runtime_inputs.keys():
            raise ValueError(f'missing native runtime in {runtime_dir}')
        probe('process', [compiler, '--run', '--expr', PROCESS], '1')
        probe('completion', [compiler, '--run', '--expr', COMPLETION], '41')
        for item in tools.values():
            verify_file(item)
        # Preserve the published stage2 entry point and keep the runner adjacent to its manager.
        binary_dir = run / 'bin'
        binary_dir.mkdir()
        for role, name in [('compiler', 'emlf'), ('manager', 'mlfpkg'), ('runner', 'mlf-build-runner')]:
            item = tools[role]
            destination = binary_dir / name
            shutil.copy2(item['path'], destination)
            if identified(destination)['sha256'] != item['sha256']:
                raise ValueError('tool changed while copying: ' + name)
        published_runtime = run / 'runtime'
        published_runtime.mkdir()
        for name, item in runtime_inputs.items():
            shutil.copyfile(item['path'], published_runtime / name)
        probe('published-runtime', [binary_dir / 'emlf', '--llvm-runtime'],
              str(published_runtime / 'mlf_runtime.c'))
        delivered = runtime_inventory(published_runtime)
        if ({k: v['sha256'] for k, v in delivered.items()} !=
                {k: v['sha256'] for k, v in runtime_inputs.items()}):
            raise ValueError('published runtime differs from its source')
        if runtime_inventory(runtime_dir) != runtime_inputs:
            raise ValueError('runtime inputs changed during bootstrap')
        # The checkout digest identifies the sources against which these tools
        # were probed. An explicit native pair retains its caller's provenance.
        if source_inventory() != inputs:
            raise ValueError('source inputs changed during bootstrap')
        verify_file(proof['source_inputs'])
        final = output / 'stage2'
        final.symlink_to(binary_dir / 'emlf')
        files = {'compiler.path': str(final), 'manager.path': str(binary_dir / 'mlfpkg'),
                 'implementation-identity.txt': NATIVE, 'manager-implementation-identity.txt': NATIVE,
                 'capability.txt': '1', 'completion-capability.txt': '41',
                 'source-identity.txt': proof['source_inputs']['sha256'],
                 'compilers.sha256': f"{tools['compiler']['sha256']}  {final}",
                 'manager.sha256': f"{tools['manager']['sha256']}  {binary_dir / 'mlfpkg'}\n"
                                   f"{tools['runner']['sha256']}  {binary_dir / 'mlf-build-runner'}"}
        for name, value in files.items():
            (output / name).write_text(value + '\n')
        proof.update(complete=True, identity=NATIVE, runtime=delivered,
                     process_capability=1, typed_completion_capability=41,
                     runner_protocol=1, fixed_point_qualified=False,
                     published={name: identified(output / name) for name in files})
        save()
        print(final)


if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--output', type=Path, required=True)
    parser.add_argument('--verify-seed-only', action='store_true')
    args = parser.parse_args()
    prepare(args.output.resolve(), args.verify_seed_only)
