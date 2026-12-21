#!/usr/bin/env python3
"""Cheap shell-orchestration controls; these do not qualify any compiler."""
import hashlib
import json
import os
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / 'testing'))
import events

ROOT = Path(__file__).resolve().parents[2]
CASES = ['pass', 'pass-ncg', 'wrong-backend-report', 'dirty-source', 'unauthenticated', 'build-failure', 'bad-build-report',
         'harness-failure', 'missing-marker', 'native-failure',
         'mutated-source', 'mutated-tool', 'post-auth-failure']

def executable(path, text):
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(text)
    path.chmod(0o755)


def verify_artifacts(evidence, receipt):
    runs = {p.name: p for p in evidence.glob('run-*') if p.is_dir() and not p.is_symlink()}
    run_dir = runs[receipt['run']]
    manifest = run_dir / 'artifacts.sha256'
    if manifest.is_symlink() or not manifest.is_file():
        raise AssertionError(f'missing regular artifact manifest at {manifest}')
    data = manifest.read_bytes()
    if hashlib.sha256(data).hexdigest() != receipt.get('artifacts_sha256'):
        raise AssertionError('receipt does not match the artifact manifest')

    retained = {path.relative_to(run_dir): hashlib.sha256(path.read_bytes()).hexdigest()
                for path in run_dir.rglob('*') if path != manifest and not path.is_symlink() and path.is_file()}
    if not {Path('build/bin/tuple-list'), Path('runtime/native.stdout'),
            Path('candidate-manifest.json'), Path('source.before.sha256')} <= retained.keys():
        raise AssertionError('missing focused harness, native output, candidate manifest, or source inventory')
    if receipt.get('harness_sha256') != retained[Path('build/bin/tuple-list')]:
        raise AssertionError('receipt does not match the focused harness')
    if receipt.get('candidate_manifest_sha256') != retained[Path('candidate-manifest.json')]:
        raise AssertionError('receipt does not match candidate-manifest.json')
    if receipt.get('source_inventory_sha256') != retained[Path('source.before.sha256')]:
        raise AssertionError('receipt does not match source.before.sha256')
    root = evidence.parents[1]
    lock_file = root / 'mlf.lock'
    expected_lock = hashlib.sha256(lock_file.read_bytes()).hexdigest() if lock_file.is_file() and not lock_file.is_symlink() else None
    if receipt.get('lock_sha256') != expected_lock:
        raise AssertionError('receipt does not match mlf.lock')

    entries = []
    for line in data.decode().splitlines():
        digest, name = line.split(maxsplit=1)
        entries.append((Path(name.removeprefix('*')), digest))
    if sorted(entries) != sorted(retained.items()):
        raise AssertionError('artifact manifest differs from the retained files')


def run_case(case):
    with tempfile.TemporaryDirectory(prefix='tuple-list-gate-') as temp:
        root = Path(temp)
        (root / 'tools/release').mkdir(parents=True)
        shutil.copy(ROOT / 'tools/release/qualify-tuple-list.sh', root / 'tools/release/')
        (root / 'source').write_text('original\n')
        (root / 'mlf.lock').write_text('{}')
        (root / '.mlf-build/shared-candidate').mkdir(parents=True)
        (root / '.mlf-build/shared-candidate/manifest.json').write_text('{}')
        executable(root / 'mock-bin/git', '#!/bin/sh\nif [ "$1" = ls-files ]; then printf "source\\0"; elif [ "$1" = diff ]; then [ "$CASE" != dirty-source ]; else printf "test-source\\n"; fi\n')
        for tool in ['emlf', 'mlfpkg', 'mlf-build-runner', 'compiler-tests']:
            executable(root / '.mlf-build/bin' / tool, '#!/bin/sh\nexit 0\n')
        executable(root / 'tools/release/shared-candidate.sh', '''#!/bin/sh
n=0; test ! -f auth-count || n=$(cat auth-count)
n=$((n + 1)); echo "$n" > auth-count
if [ "$CASE" = pass-ncg ] || [ "$CASE" = wrong-backend-report ]; then
  [ "$1" = verify ] && [ "$2" = --backend=mlf-ncg ] || exit 9
fi
[ "$CASE" != unauthenticated ] || exit 1
[ "$CASE" != post-auth-failure ] || [ "$n" = 1 ]
''')
        (root / 'tools/release/native-environment.sh').write_text(':\n')
        (root / 'tools/release/qualification-jobs.sh').write_text('export MLF_TEST_BUILD_JOBS=1\n')
        executable(root / 'mlfpkg', '''#!/usr/bin/env python3
import hashlib,json,os,pathlib,sys
if os.environ['CASE']=='build-failure': sys.exit(1)
out=pathlib.Path(sys.argv[sys.argv.index('--build-dir')+1]);(out/'bin').mkdir(parents=True)
b=out/'bin/tuple-list';b.write_text('#!/bin/sh\\n[ "$CASE" != harness-failure ] || exit 1\\n[ "$CASE" = missing-marker ] || echo "Tuple/list focused checks passed."\\nexit 0\\n');b.chmod(0o755)
def tool(key):
 p=os.environ[key];return {'path':p,'sha256':hashlib.sha256(pathlib.Path(p).read_bytes()).hexdigest()}
tc={'compiler':tool('MLF_COMPILER'),'manager':tool('MLF_PACKAGE_MANAGER')}
files={'program':hashlib.sha256(b.read_bytes()).hexdigest()}
if os.environ['CASE']=='pass-ncg':
 assert '--backend=mlf-ncg' in sys.argv
 tc['backend']='mlf-ncg'
 files['program.o']='0'*64
elif os.environ['CASE']=='wrong-backend-report':
 tc['backend']='llvm'
 files['program.ll']='0'*64
r={'format':1,'complete':True,'implementation':'MLF','toolchain':tc,'scheduler':[{'helper':tool('MLF_BUILD_RUNNER'),'invocation_id':'fresh'}],'scheduler_results':[{'complete':True,'exit_code':0,'invocation_id':'fresh'}],'pending-publications':[{'name':'tuple-list','files':files}]}
if os.environ['CASE']=='bad-build-report': r['toolchain']['compiler']['sha256']='0'*64
(out/'build-report.json').write_text(json.dumps(r))
''')
        executable(root / 'tools/release/test-tuple-list.sh', '''#!/bin/sh
if [ "$CASE" = pass-ncg ]; then [ "$1" = --backend=mlf-ncg ] || exit 9; shift; fi
[ "$CASE" != native-failure ] || exit 1
mkdir -p "$2"; echo pass > "$2/native.stdout"
[ "$CASE" != mutated-source ] || echo changed >> source
[ "$CASE" != mutated-tool ] || echo changed >> .mlf-build/bin/emlf
exit 0
''')
        # Match the real tracked script mode: the gate must invoke bash.
        (root / 'tools/release/test-tuple-list.sh').chmod(0o644)
        evidence = root / '.mlf-build/tuple-list-qualification'
        evidence.mkdir()
        (evidence / 'verification.json').write_text('{"complete":true}')
        env = dict(os.environ, CASE=case, MLF_CI_SHARED_CANDIDATE='1',
                   PATH=str(root / 'mock-bin') + os.pathsep + os.environ['PATH'])
        cli_args = ['bash', 'tools/release/qualify-tuple-list.sh']
        if case in ('pass-ncg', 'wrong-backend-report'):
            cli_args.append('--backend=mlf-ncg')
        run = subprocess.run(cli_args, cwd=root,
                             env=env, stdout=subprocess.PIPE, stderr=subprocess.STDOUT, text=True)
        receipt = json.loads((evidence / 'verification.json').read_text())
        if case in ('pass', 'pass-ncg'):
            if run.returncode != 0 or receipt.get('complete') is not True:
                raise AssertionError(f'{case}: exit {run.returncode}, receipt={receipt!r}\n{run.stdout}')
            expected_backend = 'mlf-ncg' if case == 'pass-ncg' else 'llvm'
            if receipt.get('backend') != expected_backend:
                raise AssertionError(f'{case}: expected backend {expected_backend}, got {receipt.get("backend")!r}')
            verify_artifacts(evidence, receipt)
            for field in ('artifacts_sha256', 'harness_sha256', 'candidate_manifest_sha256',
                          'source_inventory_sha256', 'lock_sha256'):
                tampered = dict(receipt)
                tampered[field] = '0' * 64
                try:
                    verify_artifacts(evidence, tampered)
                except AssertionError:
                    pass
                else:
                    raise AssertionError(f'verify_artifacts accepted zeroed {field}')
        elif run.returncode == 0 or set(receipt) != {'complete'} or receipt['complete'] is not False:
            raise AssertionError(f'{case}: expected rejection and incomplete receipt, '
                                 f'exit {run.returncode}, receipt={receipt!r}\n{run.stdout}')
        print('PASS orchestration control:', case)


if __name__ == '__main__':
    prefix = 'release/tuple-list-qualification/'
    exact = os.environ.get('MLF_TEST_EXACT') if os.environ.get('MLF_TEST_SUITE') == 'release-tuple-list-qualification' else None
    for case in CASES:
        identity = prefix + case
        if exact and identity != exact:
            continue
        events.start(identity)
        try:
            run_case(case)
        except Exception as error:
            events.result(identity, 'fail', detail=str(error))
            raise
        events.result(identity, 'pass')
