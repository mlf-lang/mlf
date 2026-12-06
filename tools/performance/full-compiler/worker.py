#!/usr/bin/env python3
"""One fresh compiler build; outer exact-child runner owns all resource guards."""
from pathlib import Path
import argparse,json,os,subprocess,sys,time

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / 'compiler-shapes'))
import crate_cli


def main():
    p=argparse.ArgumentParser(description=__doc__)
    p.add_argument('--job',type=Path,required=True)
    a=p.parse_args();job=json.loads(a.job.read_text());out=Path(job['output']);setup=job['setup'];lane=job['lane'];stages=[]
    affinity = {}
    if job.get('fused_plan'):
        os.sched_setaffinity(0, {job['cpu']})
        affinity['cpu_affinity'] = sorted(os.sched_getaffinity(0))
    def save(complete=False):
        (out/'stages.json').write_text(json.dumps({'complete':complete,'lane':lane,'stages':stages,**affinity},indent=2)+'\n')
    def run(name,argv,stdout=None):
        stdout = stdout or out / (name + '.stdout')
        stderr = out / (name + '.stderr')
        start = time.perf_counter_ns()
        with stdout.open('wb') as output,stderr.open('wb') as error:
            with subprocess.Popen([str(x) for x in argv],cwd=out,stdout=output,stderr=error) as result:
                _, status, usage = os.wait4(result.pid, 0)
                result.returncode = os.waitstatus_to_exitcode(status)
        stages.append({'name': name, 'argv': list(map(str, argv)), 'exit_code': result.returncode,
                       'wall_seconds': (time.perf_counter_ns() - start) / 1e9,
                       'user_seconds': usage.ru_utime, 'system_seconds': usage.ru_stime,
                       'max_individual_process_rss_bytes': usage.ru_maxrss * (1 if sys.platform == 'darwin' else 1024),
                       'stdout': str(stdout), 'stderr': str(stderr)})
        save()
        if result.returncode:raise SystemExit(result.returncode)
    if lane.startswith('ghc-'):
        flags=['--make','-j1','-O2','-fforce-recomp','-fpedantic-bottoms','-fno-state-hack','-v',
            '-package-env','-','-clear-package-db','-global-package-db','-package-db',setup['package_db'],
            '-no-user-package-db','-hide-all-packages','-package','base','-package','mlf-shape-primitives','-i']
        flags+=['-i'+x for x in job['source_roots']]+['-odir',str(out/'objects'),'-hidir',str(out/'objects')]
        if lane=='ghc-check':flags+=['-fno-code','-fwrite-interface','-no-link']
        elif lane=='ghc-objects':flags+=['-no-link']
        elif lane=='ghc-native':flags+=['-rtsopts=ignoreAll','-o',str(out/'program')]
        else:raise ValueError('unknown GHC lane')
        run('source-to-'+lane,[setup['ghc'],*flags,job['wrapper']])
    else:
        emlf=Path(job['producer'])/'bin/emlf'
        protocol=job.get('crate_cli')
        if job.get('fused_plan'):
            run('source-to-llvm', [emlf, *crate_cli.stage(protocol, 'planned'), out/'build.plan', out/'crate.spec',
                                   '-o', out/'unit'], out/'unit.ll')
            run('llvm-to-object', [setup['clang'], '-O2', '-Wno-override-module', '-c',
                                   out/'unit.ll', '-o', out/'unit.o'])
            runtime = setup['runtime']
            if 'runtime_compile_argv' in job:
                run('runtime-object', job['runtime_compile_argv'])
                runtime = out / 'runtime.o'
            run('native-link', [setup['clang'], '-O2', out/'unit.o', runtime, *setup['libs'],
                                '-lm', '-lpthread', '-ldl', '-o', out/'program'])
            save(True)
            return
        if lane in ['mlf-checked','mlf-native']:
            run('source-to-checked',[emlf,*crate_cli.stage(protocol, 'checked'),out/'crate.spec','-o',out/'unit'])
            prefix=out/'unit'
        else:prefix=Path(job['checked_prefix'])
        if lane in ['mlf-llvm','mlf-native']:
            run('checked-to-llvm',[emlf,*crate_cli.stage(protocol, 'interface'),str(prefix)+'.mlfci'],out/'unit.ll')
        if lane=='mlf-native':
            run('llvm-to-executable',[setup['clang'],'-O2','-Wno-override-module',out/'unit.ll',setup['runtime'],*setup['libs'],'-lm','-lpthread','-ldl','-o',out/'program'])
        elif lane not in ['mlf-checked','mlf-llvm']:raise ValueError('unknown MLF lane')
    save(True)


if __name__=='__main__':main()
