#!/usr/bin/env python3
"""Bounded direct-adapter qualification; does not build the compiler or install packages."""
import argparse, datetime, functools, hashlib, json, os, pathlib, re, shutil, subprocess, sys

root = pathlib.Path(__file__).resolve().parents[2]
sys.path.insert(0, str(root / 'tools/testing'))
from receipt_selection import identity, select

PREFIX = 'shared-host/'
MODES = ('O0', 'O2')
LOCALES = ('C', 'C.UTF-8')
FILE_KINDS = ('regular', 'directory', 'fifo', 'device', 'missing')
CANONICAL_MODES = ('canonical-discard', 'canonical-force')


def labels(gc_enabled, compilers):
    host = (
        'contracts', 'byte-array-storage', 'integer-demand', 'literal-arithmetic', 'string-compare', 'numeric', 'identity',
        *(f'file-exists-{kind}' for kind in FILE_KINDS), *CANONICAL_MODES,
        'canonical-valid', 'canonical-missing', 'contents-byte-line',
        'executable-valid', 'executable-invalid',
        *(f'unicode-file-{locale}' for locale in LOCALES),
        *(f'argv-{validity}-{locale}' for locale in LOCALES for validity in ('valid', 'invalid')),
        'literal-rts-arguments', 'cancellation',
        *(f'panic-{probe}-{locale}' for locale in LOCALES for probe in ('nested', 'unicode')),
    )
    result = [f'{label}-{opt}' for opt in MODES for label in host]
    result.extend(('array-types-are-distinct', 'digest-controls', 'ownership'))
    if gc_enabled:
        result.extend(('native-file-device', 'native-canonical-invalid', 'native-contents-byte-line'))
        result.extend(f'native-environment-{probe}-{compiler}'
                      for compiler in compilers for probe in ('name', 'nul'))
    return result

p=argparse.ArgumentParser()
p.add_argument('ghc', nargs='?')
p.add_argument('--framework-list', action='store_true')
p.add_argument('--gc-root',type=pathlib.Path)
p.add_argument('--output',type=pathlib.Path)
a=p.parse_args()
compilers = [name for name in ('gcc', 'clang') if a.gc_root and shutil.which(name)]
available = labels(a.gc_root is not None, compilers)
focused = select(PREFIX, available)
selected = [focused] if focused is not None else available
if a.framework_list:
    print(json.dumps([identity(PREFIX, label) for label in selected]))
    raise SystemExit(0)
if a.ghc is None:
    p.error('the GHC executable is required')
os.chdir(root)
tests=root/'tests/shared-host'
stamp=datetime.datetime.now(datetime.timezone.utc).strftime('%Y%m%dT%H%M%SZ')
out=(a.output or tests/'.runs'/stamp).resolve(); out.mkdir(parents=True,exist_ok=True)
steps=[]
def verify_ghc_type_error(name, stderr_text, fixture_path, primitive, required, supplied):
    header = re.compile(r'^(?P<path>[^\s][^:]*):\d+:\d+:\s*(?P<kind>error|warning):')
    blocks = []
    current = None
    for line in stderr_text.splitlines():
        match = header.match(line)
        if match:
            current = (match.group('kind'), match.group('path'), [line])
            blocks.append(current)
        elif current is not None:
            current[2].append(line)
        elif line.strip():
            raise RuntimeError(f'{name}: unexpected stderr outside GHC diagnostic block:\n{stderr_text}')
    errors = [(path, '\n'.join(lines)) for kind, path, lines in blocks if kind == 'error']
    if len(errors) != 1:
        raise RuntimeError(f'{name}: expected exactly 1 GHC error block on stderr, got {len(errors)}:\n{stderr_text}')
    path, block = errors[0]
    normalized_path = path.replace('\\', '/')
    if not (normalized_path == fixture_path or normalized_path.endswith('/' + fixture_path)):
        raise RuntimeError(f'{name}: GHC error reported for wrong file {path!r} (expected {fixture_path!r}):\n{block}')
    patterns = (
        rf"^\s*(?:\*\s+)?Couldn't match expected type `{re.escape(required)}'\s*$",
        rf"^\s*with actual type `{re.escape(supplied)}'\s*$",
        rf"^\s*(?:\*\s+)?In the expression: {re.escape(primitive)}\s*$",
    )
    for pattern in patterns:
        if not re.search(pattern, block, re.MULTILINE):
            raise RuntimeError(f'{name}: target GHC error block missing pattern {pattern!r}:\n{block}')


def run(name,argv,expected=0,text=None,stdin=None,env=None,setup=False,stdout=None,stderr=None,stderr_check=None):
    if not setup and name not in selected:
        return None
    argv = [item() if callable(item) else item for item in argv]
    separate = stdout is not None or stderr is not None or stderr_check is not None
    result=subprocess.run([str(x) for x in argv],cwd=root,input=stdin,env=None if env is None else {**os.environ,**env},stdout=subprocess.PIPE,stderr=subprocess.PIPE if separate else subprocess.STDOUT,timeout=60)
    output=result.stdout.decode('utf-8','replace')
    (out/(name+'.log')).write_bytes(result.stdout)
    markers = (text,) if isinstance(text, str) else (text or ())
    ok=result.returncode==expected and all(marker in output for marker in markers)
    step = dict(name=name,argv=[str(x) for x in argv],environment=env,returncode=result.returncode,expected_returncode=expected,expected_text=text,log=name+'.log')
    # Historical receipts expose the exact payload when one stream carries it.
    if stderr_check is None and (stdout is None or stderr is None):
        step['expected_exact'] = stdout if stderr is None else stderr
    if separate:
        (out/(name+'.stderr')).write_bytes(result.stderr)
        step['stderr_log'] = name+'.stderr'
        if stderr_check is not None:
            stderr_text = result.stderr.decode('utf-8','replace')
            if ok:
                try:
                    stderr_check(name, stderr_text)
                except RuntimeError as check_error:
                    ok = False
                    output += '\n' + str(check_error)
        else:
            stdout, stderr = stdout or '', stderr or ''
            ok = ok and result.stdout == stdout.encode('utf-8') and result.stderr == stderr.encode('utf-8')
            step.update(expected_stdout=stdout, expected_stderr=stderr)
        if result.stderr:
            output += '\nstderr:\n' + result.stderr.decode('utf-8','replace')
    steps.append(dict(step, passed=ok))
    if not ok: raise RuntimeError(name+' failed:\n'+output)
    return output

def build(name,source,opt,extra=()):
    @functools.cache
    def prepared():
        build=out/(name+'-'+opt); build.mkdir(exist_ok=True)
        binary=build/'probe'
        flags=['--make','-'+opt,'-XHaskell2010','-fpedantic-bottoms','-fno-state-hack','-dcore-lint','-rtsopts=ignoreAll','-package-env','-','-ihost/ghc','-itests/shared-host','-odir',build,'-hidir',build,'-Iruntime']
        run(name+'-'+opt+'-build',[a.ghc,*flags,tests/source,'host/ghc/cbits/host.c','runtime/mlf_process_supervisor.c',*extra,'-o',binary], setup=True)
        return binary
    return prepared


def copy_invalid(probe, destination):
    shutil.copyfile(os.fsencode(probe()), destination)
    os.chmod(destination, 0o755)
    return os.fsdecode(destination)

error='Left (HostError "IO error: invalid UTF-8 input")'
invalid=os.fsencode(out)+b'/invalid-\xff'
link=out/'invalid-target-link'
regular=out/'regular'
fifo=out/'fifo'
receipt={'selected_cases':selected,'started_utc':stamp,'ghc':str(pathlib.Path(a.ghc).resolve()),'platform':os.uname().sysname+' '+os.uname().machine,'steps':steps}
try:
    invalid_paths = ('canonical-discard-', 'canonical-force-', 'executable-invalid-', 'native-canonical-invalid')
    if any(label.startswith(invalid_paths) for label in selected):
        os.mkdir(invalid)
        os.symlink(b'invalid-\xff', os.fsencode(link))
    if any(label.startswith(('file-exists-regular-', 'canonical-valid-')) for label in selected):
        regular.write_text('file\n')
    if any(label.startswith('file-exists-fifo-') for label in selected):
        os.mkfifo(fifo)
    if any(not name.startswith('native-') and name not in ('digest-controls', 'ownership') for name in selected):
        run('ghc-version',[a.ghc,'--version'],setup=True)
    for opt in MODES:
        b=build('contracts','ContractProbe.hs',opt)
        run('contracts-'+opt,[b],text='TOTAL 89 FAILED 0')
        if 'byte-array-storage-' + opt in selected:
            probe = build('byte-array-storage', root/'tools/shared/fixtures/HostByteArray.hs', opt)
            sizes = (0, 1, 7, 4095, 4096, 4097, 65537)
            expected = ''.join(f'{n} {hashlib.sha256(bytes((37*i+11) % 256 for i in range(n))).hexdigest()}\n'
                               for n in sizes)
            run('byte-array-storage-'+opt, [probe, out/('byte-array-storage-'+opt)/'snapshot'], stdout=expected)
        b=build('integer-demand',root/'tools/shared/fixtures/IntDemandControls.hs',opt)
        run('integer-demand-'+opt,[b],text='PASS integer results, nested demand order')
        b=build('literal-arithmetic',root/'tools/shared/fixtures/HostLiteralRules.hs',opt)
        run('literal-arithmetic-'+opt,[b],stdout='PASS literal arithmetic, exact errors, nested demand and lazy IO results\n')
        b=build('string-compare','StringCompareProbe.hs',opt)
        run('string-compare-'+opt,[b],text='PASS string comparison: 11664 codepoint pairs and 8 demand/error controls per host/primitive lane')
        b=build('numeric','NumericProbe.hs',opt,['tests/shared-host/NumericOracle.c'])
        run('numeric-'+opt,[b],text='TOTAL 722 FAILED 0')
        b=build('identity','IdentityProbe.hs',opt)
        run('identity-'+opt,[b],text='PASS actual Prelude.Bool')
        b=build('filesystem','FilesystemProbe.hs',opt)
        for label,path,expected in [('regular',regular,'True'),('directory',out,'False'),('fifo',fifo,'False'),('device','/dev/null','False'),('missing',out/'missing','False')]:
            run('file-exists-'+label+'-'+opt,[b,'file-exists',path],stdout=expected+'\n')
        for mode in CANONICAL_MODES:
            run(mode+'-'+opt,[b,mode,link],stdout=error+'\n')
        run('canonical-valid-'+opt,[b,'canonical-discard',regular],stdout='Right ()\n')
        run('canonical-missing-'+opt,[b,'canonical-discard',out/'missing'],stdout='Left (HostError "IO error: canonical path failed")\n')
        run('contents-byte-line-'+opt,[b,'contents-byte-line'],stdout='Right 0\n',stdin=b'some input\n')
        run('executable-valid-'+opt,[b,'executable-discard'],stdout='Right ()\n')
        invalid_binary=invalid+b'/probe-'+opt.encode()
        run('executable-invalid-'+opt,[lambda: copy_invalid(b, invalid_binary),'executable-discard'],stdout=error+'\n')
        for locale in LOCALES:
            run('unicode-file-'+locale+'-'+opt,[b,'unicode-roundtrip',out],stdout='(4,True)\n',env={'LC_ALL':locale})
        b=build('arguments','ArgumentProbe.hs',opt)
        # Pass the same UTF-8 bytes even when Python's own filesystem encoding is ASCII.
        emoji = os.fsdecode('😀'.encode('utf-8'))
        for locale in LOCALES:
            run('argv-valid-'+locale+'-'+opt,[b,emoji],stdout='Right (1,128512)\n',env={'LC_ALL':locale})
            run('argv-invalid-'+locale+'-'+opt,[b,os.fsdecode(b'\xff')],stdout=error+'\n',env={'LC_ALL':locale})
        b=build('literal-arguments','LiteralArgumentsProbe.hs',opt)
        run('literal-rts-arguments-'+opt,[b,'+RTS','-N2','-RTS'],stdout='3\n["+RTS","-N2","-RTS"]\n')
        b=build('cancellation','CancellationProbe.hs',opt,['tests/shared-host/CancellationProbe.c','-threaded','-optl-Wl,--wrap=mlf_ghc_host','-optl-Wl,--wrap=free'])
        run('cancellation-'+opt,[b],text='returned C buffer freed=True')
        b=build('panic','PanicProbe.hs',opt)
        for locale in LOCALES:
            run('panic-nested-'+locale+'-'+opt,[b,'nested'],expected=1,stderr='Runtime: inner\n',env={'LC_ALL':locale})
            run('panic-unicode-'+locale+'-'+opt,[b,'unicode'],expected=1,stderr='Runtime: 😀\n',env={'LC_ALL':locale})
    if 'array-types-are-distinct' in selected:
        observation = dict(name='array-types-are-distinct', passed=False, checks=[])
        steps.append(observation)
        probes = [('CrossArrayRead', 'readByteArray', 'ByteArray', 'IntArray'),
                  ('CrossArrayWrite', 'writeIntArray', 'IntArray', 'ByteArray')]
        for fixture, primitive, required, supplied in probes:
            build_dir = out/fixture
            build_dir.mkdir(exist_ok=True)
            name = fixture + '-build'
            observation['checks'].append(name)
            run(name, [a.ghc, '--make', '-fno-code', '-XHaskell2010', '-package-env', '-', '-ihost/ghc',
                       '-itests/shared-host', '-odir', build_dir, '-hidir', build_dir, tests/(fixture + '.hs')],
                expected=1, env={'LC_ALL': 'C'}, setup=True,
                stderr_check=lambda label, err, fp=f'tests/shared-host/{fixture}.hs', prim=primitive, req=required, sup=supplied:
                    verify_ghc_type_error(label, err, fp, prim, req, sup))
        observation['passed'] = True
    run('digest-controls',[sys.executable,tests/'test-digest.py'],
        env={'PYTHONOPTIMIZE': str(sys.flags.optimize)})
    if 'ownership' in selected:
        run('ownership-build',['cc','-std=c11','-D_POSIX_C_SOURCE=200809L','-Iruntime',tests/'c-ownership-probe.c','runtime/mlf_process_supervisor.c','-o',out/'ownership'],setup=True)
    run('ownership',[out/'ownership'],text='outstanding_adapter_allocations=0')
    if any(label in selected for label in ('native-file-device', 'native-canonical-invalid', 'native-contents-byte-line')):
        run('native-oracle-build',['cc','-std=c11','-O0','-I'+str(a.gc_root/'include'),'-Iruntime',tests/'NativeFilesystemOracle.c',a.gc_root/'lib/libgc.a','-lgmp','-lm','-lpthread','-o',out/'native-oracle'],setup=True)
        run('native-file-device',[out/'native-oracle','file-exists','/dev/null'],stdout='False\n')
        run('native-canonical-invalid',[out/'native-oracle','canonical',link],expected=1,stderr='Runtime: IO error: invalid UTF-8 input\n')
        run('native-contents-byte-line',[out/'native-oracle','contents-byte-line'],stdout='0\n',stdin=b'some input\n')
    for compiler in compilers:
        if any(f'native-environment-{probe}-{compiler}' in selected for probe in ('name', 'nul')):
            binary=out/('native-environment-'+compiler)
            run('native-environment-build-'+compiler,[compiler,'-std=c11','-O0','-I'+str(a.gc_root/'include'),'-Iruntime',tests/'NativeEnvironmentOracle.c',a.gc_root/'lib/libgc.a','-lgmp','-lm','-lpthread','-o',binary],setup=True)
            run('native-environment-name-'+compiler,[binary,'both-bottom'],expected=1,stderr='Runtime: name\n')
            run('native-environment-nul-'+compiler,[binary,'nul-name'],expected=1,stderr='Runtime: file path contains NUL\n')
    completed = [step['name'] for step in steps if step['name'] in available]
    if set(completed) != set(selected) or len(completed) != len(selected):
        raise RuntimeError('shared host observation set differs from its selected inventory')
    receipt['passed']=True
except BaseException as error:
    receipt['error'] = type(error).__name__ + ': ' + str(error)
    raise
finally:
    sources=list((root/'host/ghc/MLF').rglob('*.hs'))+[root/'host/ghc/cbits/host.c',root/'tools/shared/fixtures/IntDemandControls.hs',root/'tools/shared/fixtures/HostByteArray.hs',root/'tools/shared/fixtures/HostLiteralRules.hs']+list(tests.glob('*.hs'))+list(tests.glob('*.c'))+[tests/'run.py',tests/'test-digest.py',root/'tools/testing/receipt_selection.py']+[root/'runtime'/x for x in ['mlf_runtime.c','mlf_runtime_core.c','mlf_runtime_sys.c','mlf_runtime_sys_stub.c','mlf_runtime_internal.h','mlf_system.h','mlf_build_runner_hash.h','mlf_process_binding.h','mlf_process_supervisor.c','mlf_completion.h']]
    receipt['sources']={str(x.relative_to(root)):hashlib.sha256(x.read_bytes()).hexdigest() for x in sorted(sources)}
    receipt.setdefault('passed',False)
    (out/'receipt.json').write_text(json.dumps(receipt,indent=2)+'\n')
    print(out/'receipt.json')
