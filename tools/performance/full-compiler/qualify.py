#!/usr/bin/env python3
"""Frozen complete emlf closure, exact-child guard and explicit endpoint audit."""
from pathlib import Path
import argparse,hashlib,inspect,json,os,re,subprocess,sys,time,types
import fused_plan
from crate_workload import read_manifest, shared_sources_name
ROOT=Path(__file__).resolve().parents[3]
HERE=Path(__file__).resolve().parent
sys.path.insert(0, str(HERE.parent / 'compiler-shapes'))
import crate_cli

DEFAULT_WALL_SECONDS = 600


def pack(xs):return ''.join(str(len(x))+':'+x for x in xs)


def ghc_reported_phase_ms(log):
    # These GHC-reported timers can nest and exclude time spent in subprocesses.
    # The enclosing wait4 interval is the separate end-to-end measurement.
    phases = re.compile(r'^!!! (Parser|Renamer/typechecker|Desugar|Simplifier|CorePrep|CoreToStg|CodeGen|'
                        r'WriteIface|systool:as|systool:cc|systool:linker)(?: \[[^\n]*?\])?: '
                        r'finished in ([\d.]+) milliseconds', re.MULTILINE)
    totals = {}
    for phase, millis in phases.findall(log):
        totals[phase] = round(totals.get(phase, 0) + float(millis), 2)
    return totals


def target_inventory(workload, H):
    rows = workload['modules']
    H.require(workload['format'] == 'full-emlf-source-closure-v1' and workload['entry'] == 'MLF.Entry.Emlf',
              'complete emlf workload format and entry')
    H.require(workload['module_count'] == len(rows) > 0, 'nonempty declared target inventory')
    listed = {row['module']: row['source'] for row in rows}
    pins = {row['source']: row['sha256'] for row in rows}
    H.require(len(listed) == len(pins) == len(rows) and
              pins == workload['input_files'], 'unique complete target inventory and source pins')
    # Reconstruct the closure from the checkout manifest and actual imports
    # independently of the supplied workload and its module count.
    entry = Path(listed[workload['entry']]).resolve(strict=True)
    source = entry.parents[3]
    manifest_path = source / shared_sources_name(workload)
    H.require(manifest_path.is_file(), 'frozen checkout source root')
    manifest = read_manifest(manifest_path, workload)
    known = {row['module']: source / row['path'] for row in manifest['modules']}
    H.require(len(known) == len(manifest['modules']), 'unique checkout manifest modules')
    closure, outside = {}, set()

    def visit(name):
        if name in closure or name in outside:
            return
        if name not in known:
            outside.add(name)
            return
        path = known[name].resolve(strict=True)
        H.require(path.is_relative_to(source), 'shared source resolves outside checkout')
        closure[name] = str(path)
        for dependency in re.findall(r'(?m)^\s*import\s+(?:qualified\s+)?([A-Z][\w.]*)', path.read_text()):
            visit(dependency)

    visit(workload['entry'])
    H.require(closure == listed and outside == {'MLF.Primitive'},
              'independent current complete import closure and paths')
    H.check_pins(pins)
    return source, manifest_path, manifest, closure


def load_guard(helper_path):
    H = types.ModuleType('guard')
    H.__file__ = str(helper_path)
    exec(compile(helper_path.read_bytes(), str(helper_path), 'exec'), H.__dict__)
    return H


def target_version_info(source, H):
    source = Path(source).resolve(strict=True)
    version_path = H.regular(source / 'VERSION')
    H.require(version_path.is_relative_to(source), 'target checkout VERSION resolves inside checkout')
    raw = version_path.read_bytes()
    digest = hashlib.sha256(raw).hexdigest()
    if raw.endswith(b'\r\n'):
        body = raw[:-2]
    elif raw.endswith(b'\n'):
        body = raw[:-1]
    else:
        body = raw
    H.require(bool(body) and all(33 <= byte <= 126 for byte in body),
              'clean single-line ASCII target checkout VERSION')
    return version_path, body.decode('ascii'), digest


def verify_native_cli(out, source, lane, limits, target_version, H, commands):
    identity = b'MLF/shared-haskell-v1 ' + (b'GHC' if lane.startswith('ghc-') else b'native-MLF') + b'\n'
    expected_version = f'emlf {target_version}\n'.encode('utf-8')
    for name, args, expected in [('version', ['--version'], expected_version),
                                 ('identity', ['--implementation-identity'], identity)]:
        check = H.Runner(out, limits).run([out / 'program', *args], source, out / name)
        commands.append(check)
        H.require((out / name / 'stdout').read_bytes() == expected, 'independent authored CLI result ' + name)


def main():
    p=argparse.ArgumentParser(description=__doc__)
    p.add_argument('--workload',type=Path,required=True);p.add_argument('--setup',type=Path,required=True)
    p.add_argument('--producer',type=Path,required=True);p.add_argument('--producer-source',type=Path,required=True)
    p.add_argument('--lane',choices=['mlf-checked','mlf-llvm','mlf-native','ghc-check','ghc-objects','ghc-native'],required=True)
    p.add_argument('--checked-prefix',type=Path);p.add_argument('--reference-prefix',type=Path)
    p.add_argument('--fused-plan', action='store_true',
                   help='Use the single-CPU native comparison with package library boundaries.')
    p.add_argument('--match-split-endpoint', action='store_true',
                   help='Use the production executable crate identity and compile its runtime inside the timed direct link.')
    p.add_argument('--audit-guard',action='store_true',help='Log existing guard kill attempts; resource limits and kill behavior are unchanged.')
    p.add_argument('--wall-seconds', type=int, default=DEFAULT_WALL_SECONDS,
                   help='Wall-time limit per endpoint (default: %(default)s seconds).')
    p.add_argument('--output',type=Path,required=True)
    a=p.parse_args()
    if a.wall_seconds < 1:
        p.error('--wall-seconds must be positive')
    if a.fused_plan and (a.lane not in ('mlf-native', 'ghc-native') or a.reference_prefix or a.checked_prefix):
        p.error('--fused-plan requires a fresh native lane without a staged checked prefix')
    if a.match_split_endpoint and (not a.fused_plan or a.lane != 'mlf-native'):
        p.error('--match-split-endpoint requires --fused-plan and --lane mlf-native')
    w=json.loads(a.workload.read_text());setup=json.loads(a.setup.read_text());out=a.output.resolve();out.mkdir(parents=True,exist_ok=False)
    hp=ROOT/'tools/performance/a1-private-index/helper.py';H=load_guard(hp)
    limits={'address_space_per_process_bytes':6*1024**3,'disk_free_floor_bytes':5*1024**3,'host_available_floor_bytes':3*1024**3,'max_work_bytes':4*1024**3,'process_tree_rss_bytes':5*1024**3,'wall_seconds':a.wall_seconds}
    record={'complete':False,'lane':a.lane,'performance_samples':0,'workload_sha256':H.sha(a.workload),'commands':[]};save=lambda:H.save(out/'receipt.json',record);save()
    if a.audit_guard:
        real_killpg=H.os.killpg;attempts=[]
        def logged_killpg(group,sig):
            scope=inspect.currentframe().f_back.f_locals
            row={'group':group,'signal':int(sig),'time':time.time(),'reason':scope.get('reason'),'sampled_peak':scope.get('peak'),'waited':bool(scope.get('waited'))}
            row['processes']=H.process_group(group);attempts.append(row);H.save(out/'guard-kill-audit.json',attempts)
            try:return real_killpg(group,sig)
            except BaseException as e:
                row['syscall_error']=repr(e);H.save(out/'guard-kill-audit.json',attempts);raise
        H.os.killpg=logged_killpg
    try:
        with H.SerialLock(ROOT/'.mlf-build'):
            auth=H.authenticate(a.producer,a.producer_source)
            source, manifest_path, manifest, compiled_modules = target_inventory(w, H)
            version_path, target_version, version_sha256 = target_version_info(source, H)
            roots=[str(source/x) for x in manifest['source_roots'] if x!='host/ghc'];wrapper=source/'host/ghc/app/emlf/Main.hs'
            inputs={**w['input_files'],str(version_path):version_sha256,**{str(x):H.sha(x) for x in [a.workload.resolve(),a.setup.resolve(),Path(__file__),HERE/'worker.py',HERE.parent/'compiler-shapes/crate_cli.py',hp,wrapper,manifest_path]}}
            if a.reference_prefix:
                reference = a.reference_prefix.resolve()
                for suffix in ('.mlfci', '.mlfco', '.queries'):
                    path = Path(str(reference) + suffix)
                    inputs[str(path)] = H.sha(path)
            job={'lane':a.lane,'output':str(out),'setup':setup,'producer':str(a.producer.resolve()),'source_roots':roots,'wrapper':str(wrapper)}
            if a.match_split_endpoint:
                from prepare import runtime_command
                producer_source = a.producer_source.resolve()
                job['runtime_compile_argv'] = runtime_command(setup['clang'], producer_source,
                                                             setup['runtime_cflags'], out / 'runtime.o')
                runtime_inputs = [path for path in sorted((producer_source / 'runtime').iterdir())
                                  if path.suffix in {'.c', '.h'} and path.is_file()]
                runtime_inputs.append(HERE.parent / 'compiler-shapes/prepare.py')
                inputs.update({str(p): H.sha(p) for p in runtime_inputs})
            if a.lane.startswith('mlf-'):
                job['crate_cli'] = crate_cli.detect(a.producer / 'bin/emlf')
            if a.fused_plan:
                H.require(hasattr(os, 'sched_getaffinity'), 'Linux CPU affinity is required for --fused-plan')
                H.require(setup['complete'] and setup['endpoint'] == 'crate-plan-v1'
                          and Path(setup['producer']).resolve() == a.producer.resolve()
                          and setup['identity']['producer_receipt_sha256'] == H.sha(a.producer/'receipt.json')
                          and subprocess.check_output([setup['ghc'], '--numeric-version'], text=True).strip() == '9.14.1',
                          'fused comparison requires the matching crate-plan-v1 setup and GHC 9.14.1')
                job['cpu'] = min(os.sched_getaffinity(0))
                job['fused_plan'] = True
                record.update(cpu=job['cpu'], endpoint='crate-plan-v1')
                rows, manifests = fused_plan.partition(source, w, production_target=a.match_split_endpoint)
                pinned = [HERE/'fused_plan.py', HERE/'crate_workload.py', *manifests, Path(setup['ghc']).resolve(),
                          Path(setup['clang']).resolve(), Path(setup['runtime']),
                          *(Path(setup['builtin'] + ext) for ext in ('.mlfci', '.mlfco'))]
                if a.lane == 'mlf-native':
                    crates, specs = fused_plan.write_plan(out, rows, w['entry'], setup['builtin'])
                    pinned.extend(specs)
                    record['crate_plan'] = crates
                else:
                    (out/'objects').mkdir()
                inputs.update({str(path): H.sha(path) for path in pinned})
            elif a.lane in ['mlf-checked','mlf-native']:
                queries=out/'queries';queries.mkdir()
                fields=['MLF-CRATE-1','full-compiler/current',w['entry'],'false',pack([pack([x['module'],x['source']]) for x in sorted(w['modules'],key=lambda x:x['module'])]),pack([setup['builtin']+'.mlfci']),str(queries),setup['builtin']]
                (out/'crate.spec').write_text(pack(fields));inputs[str(out/'crate.spec')]=H.sha(out/'crate.spec')
            elif a.lane=='mlf-llvm':
                H.require(a.checked_prefix is not None,'checked input for LLVM-only qualification');job['checked_prefix']=str(a.checked_prefix.resolve())
                for suffix in ['.mlfci','.mlfco']:inputs[str(a.checked_prefix.resolve())+suffix]=H.sha(str(a.checked_prefix)+suffix)
            else:(out/'objects').mkdir()
            H.save(out/'job.json',job);inputs[str(out/'job.json')]=H.sha(out/'job.json');record.update(inputs=inputs,producer_receipt_sha256=H.sha(a.producer/'receipt.json'));save()
            cmd=[sys.executable,'-B',ROOT/'tools/performance/process-spawn/with_scope.py',sys.executable,'-B',HERE/'worker.py','--job',out/'job.json']
            result=H.Runner(out,limits).run(cmd,source,out/'command',timed=True);record['commands'].append(result);save()
            stages=H.load(out/'stages.json');H.require(stages['complete'] and all(x['exit_code']==0 for x in stages['stages']),'complete endpoint stages');record['stages']=stages['stages']
            if a.match_split_endpoint:
                H.require([stage['name'] for stage in stages['stages']] ==
                          ['source-to-llvm', 'llvm-to-object', 'runtime-object', 'native-link'],
                          'fresh runtime compilation before linking')
                record['runtime_object_sha256'] = H.sha(out / 'runtime.o')
                record['root_crate'] = crates[-1]['id']
            if a.fused_plan:
                H.require(stages['cpu_affinity'] == [job['cpu']], 'worker and descendants pinned to the selected CPU')
            if a.fused_plan and a.lane == 'mlf-native':
                record.update(groups={}, checked_artifacts={}, fresh=0, reused=0, llvm_sha256=H.sha(out/'unit.ll'))
                for index, crate in enumerate(crates):
                    prefix = Path(crate['prefix'])
                    check = out / ('inspect-' + str(index))
                    cmd = [a.producer.resolve()/'bin/emlf', '--show-crate', prefix.with_suffix('.mlfci')]
                    H.Runner(out, limits).run(cmd, source, check)
                    report = H.load(prefix.with_suffix('.queries'))
                    groups = fused_plan.checked_crate(crate, report, (check/'stdout').read_text(),
                                                      executable=index == len(crates) - 1)
                    record['groups'][crate['id']] = groups
                    record['fresh'] += len(groups)
                    for suffix in ('.mlfci', '.mlfco', '.queries'):
                        artifact = prefix.with_suffix(suffix)
                        record['checked_artifacts'][str(artifact)] = H.sha(artifact)
                save()
            elif a.lane in ['mlf-checked','mlf-native']:
                q=H.load(out/'unit.queries');H.require(q['reused_groups']==0 and q['inferred_groups']==len(q['groups'])>0 and all(x['cached'] is False for x in q['groups']),'complete fresh inference');H.require(len({x['id'] for x in q['groups']})==len(q['groups']),'unique group identities');record.update(fresh=q['inferred_groups'],reused=0,groups=[{k:g[k] for k in ['id','members']} for g in q['groups']],checked_artifacts={str(out/('unit'+s)):H.sha(out/('unit'+s)) for s in ['.mlfci','.mlfco']})
                if a.reference_prefix:
                    H.require(all((out/('unit'+s)).read_bytes()==Path(str(reference)+s).read_bytes() for s in ['.mlfci','.mlfco']),'independent full raw-byte comparison');oldq=H.load(str(reference)+'.queries');H.require(record['groups']==[{k:g[k] for k in ['id','members']} for g in oldq['groups']],'same full fresh group inventory');record['raw_bytes_equal']=True
            elif a.lane.startswith('ghc-'):
                log='\n'.join((out/('source-to-'+a.lane+suffix)).read_text() for suffix in ['.stdout','.stderr']);actual=[]
                for name,path in re.findall(r'Compiling\s+([\w.]+)\s+\(\s*([^,\n]+),',log):
                    resolved=Path(path.strip());resolved=resolved if resolved.is_absolute() else out/resolved;actual.append((name,str(resolved.resolve())))
                expected={**compiled_modules,'Main':str(wrapper.resolve())}
                H.require(len(actual)==len(expected) and dict(actual)==expected,
                          'all fresh shared modules plus the host entry wrapper, with exact source provenance')
                record.update(fresh_shared_modules=len(compiled_modules),fresh_host_wrapper=1,
                              reused_shared_target_modules=0,compiled=actual)
                if a.fused_plan:
                    record['ghc_reported_phase_ms'] = ghc_reported_phase_ms(log)
            if a.lane.endswith('native'):
                verify_native_cli(out, source, a.lane, limits, target_version, H, record['commands'])
                record['native_cli_checks']=True
            H.check_pins(inputs);H.require(H.authenticate(a.producer,a.producer_source)==auth,'ordinary producer unchanged');record.update(complete=True,endpoint_wall_seconds=result['wall_seconds']);save();print('PASS',a.lane,record.get('fresh',record.get('fresh_shared_modules')),result['wall_seconds'],flush=True)
    except BaseException as e:record['error']=repr(e);save();raise


if __name__=='__main__':main()
