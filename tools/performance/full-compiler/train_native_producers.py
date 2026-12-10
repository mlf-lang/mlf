"""Build example-trained native producers from an ordinary Linux split two-tool build.

Only producer setup uses instrumentation. A future measured target still uses
the normal package manager, its ordinary cache, and unmodified Clang -O2.
"""
import argparse
import hashlib
import json
import os
from pathlib import Path
import re
import shutil
import struct
import subprocess
import sys
import tempfile

from clang_split_phases import digest, jobs, retained
from split_run import report_evidence

TOOLS = ('emlf', 'mlfpkg')
UNIT = re.compile(r'[a-zA-Z0-9_-]+')
SOURCE_NAME = re.compile(br'(?m)^source_filename = "(?:emlf|emlf-native-crate)"$')


def require(ok, msg):
    if not ok:
        raise ValueError(msg)


def named_ir(unit, data):
    require(UNIT.fullmatch(unit), 'invalid LLVM unit name')
    result, count = SOURCE_NAME.subn(b'source_filename = "profile-' + unit.encode('ascii') + b'"', data)
    require(count == 1, 'missing or repeated MLF source_filename for ' + unit)
    return result


def loaded_sections(path):
    """Hash each allocatable ELF section, omitting only the GNU build ID."""
    blob = path.read_bytes()
    require(blob[:6] == b'\x7fELF\x02\x01' and len(blob) >= 64, 'expected little-endian ELF64')
    h = struct.unpack_from('<16sHHIQQQIHHHHHH', blob)
    offset, width, count, names = h[6], h[11], h[12], h[13]
    require(h[2] == 62 and width == 64 and 0 < count < 65535 and names < count
            and offset + count * width <= len(blob), 'unsupported x86-64 ELF section table')
    rows = [struct.unpack_from('<IIQQQQIIQQ', blob, offset + i*width) for i in range(count)]
    name_table = rows[names]
    require(name_table[1] == 3 and name_table[4]+name_table[5] <= len(blob), 'invalid ELF section names')
    strings = blob[name_table[4]:name_table[4]+name_table[5]]
    result = {}
    for at, kind, flags, addr, start, size, _, _, align, entsize in rows:
        if not flags & 2:
            continue
        end = strings.find(b'\0', at)
        require(0 <= at < len(strings) and end >= at, 'invalid section name index')
        name = strings[at:end].decode('ascii')
        if name == '.note.gnu.build-id':
            continue
        require(name not in result and (kind == 8 or start + size <= len(blob)), 'invalid ELF section ' + name)
        value = None if kind == 8 else hashlib.sha256(memoryview(blob)[start:start+size]).hexdigest()
        result[name] = [kind, flags, addr, size, align, entsize, value]
    require('.text' in result and '.rodata' in result, 'missing program sections')
    return result


def loader_layout(path):
    with path.open('rb') as f:
        raw = f.read(64)
        require(len(raw) == 64 and raw[:6] == b'\x7fELF\x02\x01', 'expected little-endian ELF64')
        ident, kind, machine, version, entry, off, _, flags, _, width, count, _, _, _ = struct.unpack('<16sHHIQQQIHHHHHH', raw)
        require(machine == 62 and width == 56 and count > 0 and off + width * count <= path.stat().st_size,
                'invalid ELF program header table')
        f.seek(off)
        segments = [struct.unpack('<IIQQQQQQ', f.read(width)) for _ in range(count)]
        require(any(s[0] == 1 for s in segments), 'missing loadable program segment')
    return ident, kind, machine, version, entry, flags, segments


def driver_flags(args, link=False):
    options = list(args)
    require(options and options[0] == '-O2', 'unexpected Clang optimization')
    for a in options[1:]:
        if a == '-Wno-override-module' or (not link and a == '-std=c11'):
            continue
        if a.startswith('-I') and Path(a[2:]).is_absolute() and Path(a[2:]).is_dir():
            continue
        if link and re.fullmatch(r'-l[A-Za-z0-9_+.-]+', a):
            continue
        if link and Path(a).is_absolute() and a.endswith('.a') and Path(a).is_file():
            continue
        raise ValueError('unsupported flag in the split Clang report: ' + a)
    return options


def frame_source(source):
    """Place the existing noinline annotation on two evaluator function definitions."""
    definitions = (
        ('static MlfValue *apply_forced(MlfValue *function, MlfValue *argument) {',
         'static MLF_NOINLINE MlfValue *apply_forced(MlfValue *function, MlfValue *argument) {'),
        ('static inline MlfValue *force_fast(MlfValue *entry) {',
         'static MLF_NOINLINE MlfValue *force_fast(MlfValue *entry) {'),
    )
    result=source
    for previous, annotated in definitions:
        needle='\n'+previous+'\n'
        require(result.count(needle)==1,'unrecognized evaluator definition '+previous)
        result=result.replace(needle,'\n'+annotated+'\n')
    return result


def observed_frames(path):
    frames={}
    for line in path.read_text(encoding='utf-8').splitlines():
        fields=line.rsplit('\t',2)
        require(len(fields)==3,'invalid Clang stack-usage row')
        name=fields[0].rsplit(':',1)[-1]
        if name not in ('force','mlf_apply2','apply_forced','force_fast'):
            continue
        require(name not in frames and fields[1].isdecimal() and fields[2]=='static',
                'missing unique static stack measurement for '+name)
        frames[name]=int(fields[1])
    require({'force','mlf_apply2'}<=frames.keys(),'missing evaluator stack measurements')
    return frames


def confirm_frames(ordinary, trained):
    for name in ('force','mlf_apply2'):
        require(name in ordinary and name in trained and trained[name]<=ordinary[name],
                'profiled runtime increased the measured frame for '+name)
    require({'apply_forced','force_fast'}<=trained.keys(),'missing separate evaluator functions')


def feedback_flags(variant, unit, profile, runtime_include=None):
    if variant == 'control':
        return ['-fstack-usage'] if runtime_include is not None and unit=='runtime' else []
    if variant == 'instrumented':
        return ['-fprofile-generate']
    require(variant == 'pgo' and profile is not None, 'invalid producer setup phase')
    if unit == 'runtime' and runtime_include is None:
        return []
    flags=['-fprofile-use='+str(profile),'-Werror=profile-instr-out-of-date']
    if unit == 'runtime':
        flags+=['-iquote',str(runtime_include),'-fstack-usage']
    return flags


def recipe(report, cache, clang, runtime, work):
    original = Path(report['cache_directory'])
    entries = jobs(report, cache, set())
    names, sources, args, pins, links = {}, {}, {}, {}, {}
    for unit, (ir, obj) in entries.items():
        require(UNIT.fullmatch(unit) and unit != 'runtime' and obj not in names, 'duplicate or invalid LLVM unit')
        data = ir.read_bytes()
        generated = work / (unit+'.ll')
        generated.write_bytes(named_ir(unit, data))
        names[obj] = unit
        sources[unit] = generated
        args[unit] = ['-O2', '-Wno-override-module']
        pins[unit] = {'original_ir': hashlib.sha256(data).hexdigest(), 'profile_ir': digest(generated), 'stock_object': digest(obj)}
    for row in report['commands']:
        a, unit = row['argv'], row['job_id']
        if a[0] != str(clang) or '-c' not in a or not unit.startswith('runtime-'):
            continue
        require('runtime' not in sources and a[-4]=='-c' and Path(a[-3]).resolve(strict=True) == runtime
                and a[-2]=='-o', 'ambiguous runtime compile')
        obj = retained(a[-1], original, cache)
        require(obj not in names, 'duplicate runtime object')
        names[obj] = 'runtime'
        sources['runtime'] = runtime
        args['runtime'] = driver_flags(a[1:-4])
        pins['runtime'] = {'source': digest(runtime), 'stock_object': digest(obj)}
    require('runtime' in sources, 'missing runtime object')
    for name in TOOLS:
        rows = [r['argv'] for r in report['commands'] if r['job_id']=='link-e-'+name and r['argv'][0]==str(clang)]
        require(len(rows)==1 and rows[0][-2]=='-o', 'missing or duplicate target link '+name)
        options = rows[0][1:-2]
        driver_flags([a for a in options if not a.endswith('.o')], link=True)
        links[name] = [('@'+names[retained(a, original, cache)]) if a.endswith('.o') else a for a in options]
        slots = [a for a in links[name] if a.startswith('@')]
        require(slots.count('@runtime')==1 and slots.count('@object-e-'+name)==1 and len(set(slots))==len(slots),
                'incomplete or repeated native link input for '+name)
    require(set(names.values()) == {a[1:] for row in links.values() for a in row if a.startswith('@')}, 'unused compiled units')
    require(all(r['argv'][0] == str(clang) for r in report['commands'] if '-c' in r['argv'] and any(a.endswith('.ll') for a in r['argv'])),
            'inconsistent Clang path for the LLVM inputs')
    return sources, args, links, pins


def train(source, products, runner, clang, runtime, profdata, work, env, run):
    raw=work/'counters'
    raw.mkdir()
    env=dict(env, LLVM_PROFILE_FILE=str(raw/'%m.profraw'), MLF_BUILD_RUNNER=str(runner), TMPDIR=str(work))
    language=work/'training-language'
    run([sys.executable,'-B',source/'tools/testing/fast-language-smoke.py',products/'emlf',language],source,env)
    smoke=json.loads((language/'receipt.json').read_bytes())
    require(smoke['complete'] and smoke['passed']==17 and not smoke['failed'], 'language training check failed')
    snake=source/'examples/snake.emlf'
    ir=work/'training-snake.ll'
    with ir.open('wb') as out:
        run([products/'emlf','--emit-llvm',snake],source,env,stdout=out)
    require(b'define' in ir.read_bytes(), 'Snake training did not emit LLVM')
    pkg=work/'example-packages'
    shutil.copytree(source/'examples/packages',pkg)
    inputs={p.relative_to(pkg).as_posix():digest(p) for p in sorted(pkg.rglob('*')) if p.is_file()}
    target=work/'training-products'
    run([products/'mlfpkg','--manifest',pkg/'mlf-package.json','--compiler',products/'emlf','--runtime',runtime,
         '--clang',clang,'--cache-dir',work/'training-cache','--build-dir',target,'--jobs','1','build',
         '--crate-layout','multi','--schedule','split','--link-mode','native','--target','hello'],pkg,env)
    report=json.loads((target/'build-report.json').read_bytes())
    report_evidence(report,['hello'],'cold',digest(runner))
    hello=subprocess.check_output([target/'bin/hello'],cwd=pkg,env=env)
    require(hello==b'Hello, local packages!\n', 'example package output changed')
    counters=sorted(raw.glob('*.profraw'))
    require(len(counters)>=2 and all(p.stat().st_size>0 for p in counters), 'missing native training counters')
    merged=work/'training.profdata'
    run([profdata,'merge','--num-threads=1','-o',merged,*counters],work,env)
    summary=subprocess.check_output([profdata,'show','--counts','--all-functions',merged],env=env)
    marker=b'Instrumentation level:'
    require(marker in summary and b'Instrumentation level: IR' in summary and b'profile-object-e-mlfpkg' in summary
            and b'profile-library-' in summary and b'Total functions:' in summary,'incomplete LLVM function profile')
    receipt={'language_cases':smoke['passed'],'language_script':digest(source/'tools/testing/fast-language-smoke.py'),
             'language_receipt':digest(language/'receipt.json'),'snake_source':digest(snake),'snake_llvm':digest(ir),
             'example_packages':inputs,'hello_stdout':hello.decode(),'llvm_profile_summary':summary[summary.rindex(marker):].decode().strip(),
             'raw_profiles':{p.name:digest(p) for p in counters},'profile':digest(merged)}
    return merged,receipt


def build(opt):
    require(sys.platform.startswith('linux') and opt.cpu in os.sched_getaffinity(0),'select an available Linux CPU')
    os.sched_setaffinity(0,{opt.cpu})
    source,report_path,receipt_path,cache,stock,clang,runner,profdata,profile_rt=(
        p.resolve(strict=True) for p in (opt.source,opt.report,opt.receipt,opt.cache,opt.stock_bin,opt.clang,opt.runner,opt.llvm_profdata,opt.profile_runtime))
    runtime=(source/'runtime/mlf_runtime.c').resolve(strict=True)
    proof=json.loads(receipt_path.read_bytes())
    report=json.loads(report_path.read_bytes())
    require(proof['package_report_sha256']==digest(report_path) and proof['cache_state']=='cold'
            and set(proof['targets'])==set(TOOLS) and proof['schedule']=='split' and proof['link_mode']=='native'
            and proof['manifest_sha256']==digest(source/'mlf-package.json'), 'mismatched cold two-tool build')
    evidence=report_evidence(report,list(TOOLS),'cold',digest(runner))
    require(all(proof[k]==evidence[k] for k in ('cache_hits','cache_lookups','queries','dependency_modes')), 'inconsistent split evidence')
    require(proof['tool_sha256']['runner']==digest(runner) and proof['tool_sha256']['runtime']==digest(runtime)
            and proof['tool_sha256']['clang']==digest(clang)==report['toolchain']['clang']['sha256'], 'mismatched input tool or runtime')
    pinned={k:digest(stock/k) for k in TOOLS}
    require(pinned==proof['products'], 'stock producers differ from split receipt')
    require(digest(runner)==report['scheduler'][0]['helper']['sha256'], 'mismatched package runner')
    output=opt.output.absolute()
    output.mkdir(parents=True,exist_ok=False)
    (output/'bin').mkdir()
    info={'format':1,'complete':False,'source_commit':proof.get('source_commit'),'cpu':opt.cpu,'stock':pinned,
          'split_report':digest(report_path),'split_receipt':digest(receipt_path),
          'tools':{'clang':digest(clang),'profdata':digest(profdata),'profile_runtime':digest(profile_rt),'runner':digest(runner)}}
    def save():
        tmp=output/'receipt.tmp'
        tmp.write_text(json.dumps(info,indent=2)+'\n',encoding='utf-8')
        tmp.replace(output/'receipt.json')
    save()
    with tempfile.TemporaryDirectory(prefix='mlf67-native-pgo-',dir=opt.scratch) as td, (output/'setup.log').open('wb') as log:
        work=Path(td).resolve()
        def run(cmd,cwd,env,stdout=None):
            subprocess.run(cmd,cwd=cwd,env=env,stdout=log if stdout is None else stdout,stderr=log,check=True)
        env=dict(os.environ,PATH=str(clang.parent)+os.pathsep+os.environ['PATH'],CC=str(clang),MAKEFLAGS='-j1',OMP_NUM_THREADS='1',OPENBLAS_NUM_THREADS='1',MLF_TEST_BUILD_JOBS='1',PYTHONDONTWRITEBYTECODE='1')
        env.pop('LLVM_PROFILE_FILE',None)
        ir=work/'ir'
        ir.mkdir()
        units,flags,links,pins=recipe(report,cache,clang,runtime,ir)
        info.update(units=pins,compile_flags=flags,link_inputs=links,feedback_units=sorted(k for k in units if k!='runtime'),
                    linked_archives={a:digest(Path(a)) for row in links.values() for a in row if a.endswith('.a') and Path(a).is_absolute()})
        info['no_feedback_control']={}
        runtime_include=None
        feedback_source=None
        if getattr(opt,'profile_runtime_frames',False):
            runtime_include=runtime.parent
            private_runtime=work/'runtime'
            private_runtime.mkdir()
            feedback_source=private_runtime/runtime.name
            with feedback_source.open('w',encoding='utf-8',newline='\n') as f:
                f.write(frame_source(runtime.read_text(encoding='utf-8')))
            info['feedback_units']=sorted(units)
            info['runtime_feedback']={'source_sha256':digest(feedback_source),'observed_frames':{}}
        merged=None
        for variant in ('control','instrumented','pgo'):
            directory=work/variant
            directory.mkdir()
            for k,path in units.items():
                obj=directory/(k+'.o')
                extra=feedback_flags(variant,k,merged,runtime_include)
                if feedback_source is not None and variant=='pgo' and k=='runtime':
                    path=feedback_source
                run([clang,*flags[k],*extra,'-c',path,'-o',obj],work,env)
                if variant=='instrumented':
                    require(b'__llvm_prf_cnts' in obj.read_bytes(),'missing IR counters for '+k)
                if runtime_include is not None and k=='runtime' and variant in ('control','pgo'):
                    data=info['runtime_feedback']['observed_frames']
                    data[variant]=observed_frames(obj.with_suffix('.su'))
                    if variant=='control':
                        require(digest(obj)==pins[k]['stock_object'],'stock runtime rebuild differs')
                    else:
                        confirm_frames(data['control'],data['pgo'])
                if variant=='pgo' and k=='runtime':
                    if runtime_include is None:
                        require(digest(obj)==pins[k]['stock_object'], 'final native runtime object differs from the ordinary split input')
                    info['final_runtime_object_sha256']=digest(obj)
            for k in TOOLS:
                args=[directory/(a[1:]+'.o') if a.startswith('@') else a for a in links[k]]
                if variant=='instrumented':
                    args+=['-Wl,-u,__llvm_profile_runtime',profile_rt]
                exe=directory/k
                run([clang,*args,'-o',exe],work,env)
                if variant=='control':
                    loadable=loaded_sections(stock/k)
                    layout=loader_layout(stock/k)
                    require(loaded_sections(exe)==loadable and loader_layout(exe)==layout,
                            'no-feedback program layout or loadable sections differ for '+k)
                    info['no_feedback_control'][k]={'sha256':digest(exe),'matched_sections':len(loadable),
                                                     'matched_program_headers':len(layout[-1]),'entrypoint':layout[4]}
                if variant=='pgo':
                    shutil.copy2(exe,output/'bin'/k)
            if variant=='instrumented':
                merged,info['training']=train(source,directory,runner,clang,runtime,profdata,work,env,run)
                shutil.copyfile(merged,output/'examples.profdata')
            save()
        info['products']={k:digest(output/'bin'/k) for k in TOOLS}
        require(all(info['products'][k]!=pinned[k] for k in TOOLS),'profile feedback left a stock producer unchanged')
        shutil.copy2(runner,output/'bin'/'mlf-build-runner')
        info['complete']=True
        save()
    return info


def main():
    cli=argparse.ArgumentParser(description=__doc__)
    cli.add_argument('--source',type=Path,default=Path(__file__).resolve().parents[3])
    for name in ('report','receipt','cache','stock-bin','clang','runner','llvm-profdata','profile-runtime','output'):
        cli.add_argument('--'+name,type=Path,required=True)
    cli.add_argument('--cpu',type=int,required=True)
    cli.add_argument('--scratch',type=Path)
    cli.add_argument('--profile-runtime-frames',action='store_true',
                     help='apply example feedback to the native C runtime with separate force/apply boundaries and record Clang stack sizes')
    build(cli.parse_args())


if __name__=='__main__':
    main()
