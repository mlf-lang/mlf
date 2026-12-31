import assert from 'node:assert/strict';
import fs, {appendFileSync} from 'node:fs';
import os from 'node:os';
import path from 'node:path';
import {createHash} from 'node:crypto';
import {spawnSync} from 'node:child_process';
import {verify, workloads} from './verify-benchmarks.mjs';
const digest = 'a'.repeat(64);
const metric = {wall_seconds:1,cpu_seconds:1,peak_rss_bytes:1024,exit_code:0,timed_out:false,interrupted:false,termination_signal:0};
const summary = {median_wall_seconds:1,min_wall_seconds:1,max_wall_seconds:1,median_absolute_deviation_seconds:0,samples:Array.from({length:7},()=>({...metric}))};
const manifest = {workloads:workloads.map(name=>({name,default_input:100}))};
const manifestToml = manifest.workloads.map(({name, default_input}) =>
  `[[workloads]]\nname = "${name}"\ndefault_input = ${default_input}\n`).join('\n');
const directory = fs.realpathSync(fs.mkdtempSync(path.join(os.tmpdir(), 'mlf-bench-gate-')));
process.on('exit', () => fs.rmSync(directory, {recursive:true, force:true}));
const runtimes = {}, fingerprints = {};
for (const language of ['mlf']) {
 const folder = path.join(directory, 'runtime');
 fs.mkdirSync(folder);
 runtimes[language] = path.join(folder, 'mlf_runtime.c');
 const files = ['mlf_runtime.c', 'mlf_runtime.h'];
 if (language === 'mlf') files.push('mlf_process_supervisor.c');
 for (const name of files) {
   const file = path.join(folder, name);
   fs.writeFileSync(file, language + name);
   fingerprints[file] = createHash('sha256').update(fs.readFileSync(file)).digest('hex');
 }
}
const clangStandin = path.join(directory, 'runtime', 'mlf_runtime.h');
const clangStandinSha = fingerprints[clangStandin];
function compilation(language) {
 if (language === 'c') return summary;
 const stages = [
   {...metric,phase:'frontend',command:['emlf','--emit-llvm-gc','main.emlf']},
   {...metric,phase:'runtime',command:['clang','-O2','-c',runtimes[language],'-o','/work/runtime.o']},
   {...metric,phase:'runtime-supervisor',command:['clang','-O2','-c',path.join(directory, 'runtime', 'mlf_process_supervisor.c'),'-o','/work/runtime-supervisor.o']},
   {...metric,phase:'llvm',command:['clang','-O2','-Wno-override-module','-c','/work/program.ll','-o','/work/program.o']},
   {...metric,phase:'link',command:['clang','/work/program.o','/work/runtime.o','/work/runtime-supervisor.o','-lm','-o','/work/pending-executable']},
 ];
 return {...summary, samples:summary.samples.map(sample => ({...sample,stages}))};
}
const fixture = {
 runtimes, fingerprints, status:'passed',implementation:'MLF',runs:7,limits:{compilation:3,runtime:2},workload_selection:workloads,
 build_environment:{MLF_BENCH_STREAM_LLVM:'',MLF_BENCH_STREAM_LINK:''},
 benchmarks:workloads.map(benchmark=>({benchmark,input:100,stdin_sha256:digest,
   languages:Object.fromEntries(['c','mlf'].map(language=>[language,{compilation:compilation(language),runtime:summary}])),
   binary_samples:Array.from({length:7},()=>Object.fromEntries(['c','mlf'].map(language=>[language,{binary_sha256:digest,artifacts_sha256:{'program.ll':digest,'runtime.o':digest,'program.o':digest,...(language === 'mlf' ? {'runtime-supervisor.o':digest} : {})}}])))})),
 performance_checks:workloads.flatMap(benchmark=>['compilation','runtime'].map(dimension=>({benchmark,dimension,maximum_ratio:dimension==='compilation'?3:2,passed:true,mlf_over_c:1})))
};
const checks = [['benchmark-gate-controls/canonical-report', () => verify(fixture,manifest,runtimes)]];
function reject(label, mutate, expected, source = fixture) {
 const id = 'benchmark-gate-controls/' + label.replaceAll(' ', '-').toLowerCase();
 checks.push([id, () => {
   const report=structuredClone(source), inputs=structuredClone(manifest);
   mutate(report,inputs);
   assert.throws(()=>verify(report,inputs,runtimes),expected,label);
 }]);
}
for (const state of ['running','failed','preparing',undefined]) reject(`reject ${state}`,r=>r.status=state);
reject('nine selected workloads',r=>r.workload_selection.pop());
reject('nine report rows',r=>r.benchmarks.pop());
reject('duplicate workload',r=>r.benchmarks[0].benchmark=r.benchmarks[1].benchmark);
reject('unknown manifest workload',(r,m)=>m.workloads[0].name='unknown');
reject('changed default input',r=>r.benchmarks[0].input=99);
reject('historical 5x limit',r=>r.limits.compilation=5);
reject('relaxed runtime',r=>r.limits.runtime=3);
reject('three instead of seven samples',r=>r.runs=3);
reject('unexpected extra runtime entry',r=>r.runtimes.extra=r.runtimes.mlf);
reject('missing candidate runtime header fingerprint',r=>delete r.fingerprints[path.join(directory,'runtime','mlf_runtime.h')]);
reject('changed candidate runtime fingerprint',r=>r.fingerprints[r.runtimes.mlf]=digest);
reject('wrong measured runtime source',r=>r.benchmarks[0].languages.mlf.compilation.samples[0].stages[1].command[3]=path.join(directory,'mlf','other.c'));
reject('missing measured runtime compile',r=>r.benchmarks[0].languages.mlf.compilation.samples[0].stages.splice(1,1));
reject('wrong split supervisor source',r=>r.benchmarks[0].languages.mlf.compilation.samples[0].stages[2].command[3]=r.runtimes.mlf);
reject('missing split supervisor object',r=>delete r.benchmarks[0].binary_samples[0].mlf.artifacts_sha256['runtime-supervisor.o']);
reject('fresh mode missing link stage',r=>r.benchmarks[0].languages.mlf.compilation.samples[0].stages.pop(),/compilation stage sequence mismatch/);
reject('fresh mode link mismatched program.o path',r=>r.benchmarks[0].languages.mlf.compilation.samples[0].stages[4].command[1]='/other/program.o',/exact llvm program\.o path/);
reject('fresh mode link mismatched runtime.o path',r=>r.benchmarks[0].languages.mlf.compilation.samples[0].stages[4].command[2]='/other/runtime.o',/exact runtime\.o path/);
reject('fresh mode streaming link without streaming llvm',r=>{r.build_environment.MLF_BENCH_STREAM_LINK='1';},/streaming link requires streaming LLVM/);
reject('missing mlf language',r=>delete r.benchmarks[0].languages.mlf);
reject('unexpected baseline language',r=>r.benchmarks[0].languages.baseline=structuredClone(r.benchmarks[0].languages.mlf));
reject('missing timed sample',r=>r.benchmarks[0].languages.mlf.runtime.samples.pop());
reject('missing binary identity',r=>r.benchmarks[0].binary_samples[0].mlf.binary_sha256='');
reject('missing LLVM identity',r=>delete r.benchmarks[0].binary_samples[0].mlf.artifacts_sha256['program.ll']);
reject('missing RSS',r=>delete r.benchmarks[0].languages.c.runtime.samples[0].peak_rss_bytes);
reject('timeout',r=>r.benchmarks[0].languages.c.runtime.samples[0].timed_out=true);
reject('failed process',r=>r.benchmarks[0].languages.c.runtime.samples[0].exit_code=1);
reject('wrong median',r=>r.benchmarks[0].languages.c.runtime.median_wall_seconds=0.5);
reject('missing check',r=>r.performance_checks.pop());
reject('duplicate check',r=>r.performance_checks[0]=r.performance_checks[1]);
reject('native failed check',r=>r.performance_checks[0].passed=false);
reject('native relaxed check',r=>r.performance_checks[0].maximum_ratio=5);
reject('native ratio exceeds limit',r=>r.performance_checks[0].mlf_over_c=3.01);
reject('ratio inconsistent with samples',r=>r.performance_checks[0].mlf_over_c=2);

function setCheck(report, benchmark, dimension, {passed, ratio, wall = ratio}) {
 const check = report.performance_checks.find(c => c.benchmark === benchmark && c.dimension === dimension);
 Object.assign(check, {passed, mlf_over_c:ratio});
 const mlf = report.benchmarks.find(row => row.benchmark === benchmark).languages.mlf;
 // The canonical fixture shares summaries between workloads and languages.
 const measured = structuredClone(mlf[dimension]);
 measured.min_wall_seconds = measured.median_wall_seconds = measured.max_wall_seconds = wall;
 for (const sample of measured.samples) sample.wall_seconds = wall;
 mlf[dimension] = measured;
}
// The consistency tolerance must never relax either limit check on a pass.
reject('rounded pass above limit', r=>setCheck(r, 'binary-trees', 'compilation',
 {passed:true, ratio:3.000000000001, wall:3}), /inconsistent performance verdict/);
reject('passing medians above limit', r=>setCheck(r, 'spectral-norm', 'runtime',
 {passed:true, ratio:2, wall:2.000000000001}), /inconsistent performance verdict/);
// A native failure can round to the limit in the serialized report.
const failed = structuredClone(fixture);
failed.status = 'failed';
setCheck(failed, 'binary-trees', 'compilation', {passed:false, ratio:3});
setCheck(failed, 'spectral-norm', 'runtime', {passed:false, ratio:2.500000000001});
failed.performance_checks.reverse();
const diagnostic = [
 'MLF/C performance checks failed (2/20)',
 '  binary-trees/compilation passed=false mlf_over_c=3 maximum_ratio=3',
 '  spectral-norm/runtime passed=false mlf_over_c=2.500000000001 maximum_ratio=2',
].join('\n');
reject('recorded failures at rounded limit', () => {}, {message:diagnostic}, failed);
reject('failed report missing checks', r=>delete r.performance_checks, /missing performance checks/, failed);
reject('failed report missing check', r=>r.performance_checks.pop(), /performance check count/, failed);
reject('failed report duplicate check', r=>r.performance_checks[1]=r.performance_checks[0], /expected one performance check/, failed);
reject('failed report invalid verdict', r=>r.performance_checks[0].passed='false', /invalid performance verdict/, failed);
reject('failed report invalid ratio', r=>r.performance_checks[0].mlf_over_c=NaN, /invalid measurement/, failed);
reject('failed report inconsistent ratio', r=>r.performance_checks[0].mlf_over_c=4, /inconsistent performance ratio/, failed);
reject('failed report relaxed limit', r=>r.performance_checks[0].maximum_ratio=3, /invalid performance limit/, failed);
reject('passed status with failed checks', r=>r.status='passed', /status/, failed);

function canonicalJson(value) {
 if (value === null || typeof value !== 'object') return JSON.stringify(value);
 if (Array.isArray(value)) return '[' + value.map(canonicalJson).join(',') + ']';
 return '{' + Object.keys(value).sort().map(k => JSON.stringify(k) + ':' + canonicalJson(value[k])).join(',') + '}';
}
const archiveDir = path.join(directory, 'runtime-libs');
fs.mkdirSync(archiveDir);
const coreArchive = path.join(archiveDir, 'libmlf_runtime_core.a');
const sysArchive = path.join(archiveDir, 'libmlf_runtime_sys.a');
const archiveManifestPath = path.join(archiveDir, 'runtime-libs.json');
fs.writeFileSync(coreArchive, 'core-archive-bytes');
fs.writeFileSync(sysArchive, 'sys-archive-bytes');
const coreSha = createHash('sha256').update(fs.readFileSync(coreArchive)).digest('hex');
const sysSha = createHash('sha256').update(fs.readFileSync(sysArchive)).digest('hex');
function buildArchiveInputs(system = 'Darwin') {
 return {
   archiver:{path:'/usr/bin/ar',sha256:digest},
   cflags:['-O2','-std=c11'],
   clang:{path:clangStandin,sha256:clangStandinSha},
   data_layout:'e-m:o-i64:64-i128:128-n32:64-S128',
   format:'MLF-RUNTIME-LIBS-2',
   gmp:{flags:['-lgmp'],headers:{},libraries:{}},
   machine:'arm64',
   native_environment:{CPATH:'',C_INCLUDE_PATH:'',LIBRARY_PATH:'',MACOSX_DEPLOYMENT_TARGET:'',SDKROOT:''},
   runtime_abi:'mlf_require_runtime_v10_abi',
   runtime_entry:{path:runtimes.mlf,sha256:fingerprints[runtimes.mlf]},
   runtime_sources:{...fingerprints},
   system,
   target_triple:system === 'Darwin' ? 'arm64-apple-darwin25.0.0' : 'x86_64-pc-linux-gnu',
 };
}
const archiveInputs = buildArchiveInputs('Darwin');
const archiveFp = createHash('sha256').update(canonicalJson(archiveInputs)).digest('hex');
const hdrPath = path.join(directory, 'runtime', 'mlf_runtime.h');
const archiveManifest = {
 format:'MLF-RUNTIME-LIBS-2',
 runtime_abi:'mlf_require_runtime_v10_abi',
 input_fingerprint:archiveFp,
 inputs:archiveInputs,
 header_dependencies:{[hdrPath]:fingerprints[hdrPath]},
 header_dependency_bindings:[[hdrPath, hdrPath, fingerprints[hdrPath]]],
 core:{path:coreArchive,sha256:coreSha},
 sys:{path:sysArchive,sha256:sysSha},
};
fs.writeFileSync(archiveManifestPath, canonicalJson(archiveManifest) + '\n');
const archiveManifestSha = createHash('sha256').update(fs.readFileSync(archiveManifestPath)).digest('hex');
const archiveFingerprints = {...fingerprints, [coreArchive]:coreSha, [sysArchive]:sysSha, [archiveManifestPath]:archiveManifestSha};
function archiveCompilation(language, mode = 'plain', linkArchives = [coreArchive, sysArchive]) {
 if (language === 'c') return summary;
 let stages;
 if (mode === 'stream-link') {
   stages = [
     {...metric,phase:'setup',command:['/usr/bin/mkfifo','/work/program.ll.pipe']},
     {...metric,phase:'frontend',command:['/bin/bash','-o','pipefail','-c','fifo=$1; shift; "$@" | /bin/cat > "$fifo"','mlf-stream','/work/program.ll.pipe','emlf','--emit-llvm-gc','main.emlf']},
     {...metric,phase:'llvm',command:['clang','--mlf-stream-ir','-O2','-Wno-override-module','-c','/work/program.ll','-o','/work/program.o']},
     {...metric,phase:'llvm-ready',command:['/usr/bin/touch','/work/program.o.ready']},
     {...metric,phase:'link',command:['clang','--mlf-wait-objects','/work/program.o',...linkArchives,'-lm','-o','/work/pending-executable']},
   ];
 } else if (mode === 'stream') {
   stages = [
     {...metric,phase:'setup',command:['/usr/bin/mkfifo','/work/program.ll.pipe']},
     {...metric,phase:'frontend',command:['/bin/bash','-o','pipefail','-c','fifo=$1; shift; "$@" | /bin/cat > "$fifo"','mlf-stream','/work/program.ll.pipe','emlf','--emit-llvm-gc','main.emlf']},
     {...metric,phase:'llvm',command:['clang','--mlf-stream-ir','-O2','-Wno-override-module','-c','/work/program.ll','-o','/work/program.o']},
     {...metric,phase:'link',command:['clang','/work/program.o',...linkArchives,'-lm','-o','/work/pending-executable']},
   ];
 } else {
   stages = [
     {...metric,phase:'frontend',command:['emlf','--emit-llvm-gc','main.emlf']},
     {...metric,phase:'llvm',command:['clang','-O2','-Wno-override-module','-c','/work/program.ll','-o','/work/program.o']},
     {...metric,phase:'link',command:['clang','/work/program.o',...linkArchives,'-lm','-o','/work/pending-executable']},
   ];
 }
 return {...summary, samples:summary.samples.map(sample => ({...sample,stages}))};
}
const archiveFixture = {
 runtimes, fingerprints:archiveFingerprints, status:'passed',implementation:'MLF',runs:7,limits:{compilation:3,runtime:2},workload_selection:workloads,
 build_environment:{MLF_BENCH_STREAM_LLVM:'',MLF_BENCH_STREAM_LINK:''},
 runtime_mode:'precompiled-archive', runtime_fallback_reason:'', runtime_libs:archiveManifest,
 benchmarks:workloads.map(benchmark=>({benchmark,input:100,stdin_sha256:digest,
   languages:Object.fromEntries(['c','mlf'].map(language=>[language,{compilation:archiveCompilation(language),runtime:summary}])),
   binary_samples:Array.from({length:7},()=>Object.fromEntries(['c','mlf'].map(language=>[language,{binary_sha256:digest,artifacts_sha256:{'program.ll':digest,'program.o':digest}}])))})),
 performance_checks:workloads.flatMap(benchmark=>['compilation','runtime'].map(dimension=>({benchmark,dimension,maximum_ratio:dimension==='compilation'?3:2,passed:true,mlf_over_c:1})))
};
const streamingArchiveFixture = structuredClone(archiveFixture);
streamingArchiveFixture.build_environment = {MLF_BENCH_STREAM_LLVM:'1',MLF_BENCH_STREAM_LINK:'1'};
for (const row of streamingArchiveFixture.benchmarks) {
 row.languages.mlf.compilation = archiveCompilation('mlf', 'stream-link');
}
const linuxArchiveFixture = structuredClone(archiveFixture);
linuxArchiveFixture.runtime_libs.inputs = buildArchiveInputs('Linux');
linuxArchiveFixture.runtime_libs.input_fingerprint = createHash('sha256').update(canonicalJson(linuxArchiveFixture.runtime_libs.inputs)).digest('hex');
for (const row of linuxArchiveFixture.benchmarks) {
 row.languages.mlf.compilation = archiveCompilation('mlf', 'plain', [coreArchive, sysArchive, coreArchive]);
}
checks.push(['benchmark-gate-controls/canonical-archive-report', () => verify(archiveFixture,manifest,runtimes)]);
checks.push(['benchmark-gate-controls/canonical-streaming-archive-report', () => verify(streamingArchiveFixture,manifest,runtimes)]);
checks.push(['benchmark-gate-controls/canonical-linux-archive-report', () => verify(linuxArchiveFixture,manifest,runtimes)]);
reject('invalid runtime mode', r=>r.runtime_mode='hybrid', /invalid runtime_mode/, archiveFixture);
reject('fresh mode unexpected runtime_libs', r=>{r.runtime_mode='fresh-source-compile'; r.runtime_libs=archiveManifest;}, /unexpected runtime_libs/, fixture);
reject('fresh mode unexpected archive link', r=>r.benchmarks[0].languages.mlf.compilation.samples[0].stages[4].command=['clang','/work/program.o','/work/runtime.o','/work/runtime-supervisor.o',coreArchive,sysArchive,'-o','/work/pending-executable'], /unexpected precompiled archive/, fixture);
reject('archive missing runtime_libs', r=>delete r.runtime_libs, /missing runtime_libs/, archiveFixture);
reject('archive non-empty fallback reason', r=>r.runtime_fallback_reason='stale', /unexpected fallback reason/, archiveFixture);
reject('archive wrong format', r=>r.runtime_libs.format='MLF-RUNTIME-LIBS-1', /format mismatch/, archiveFixture);
reject('archive wrong abi', r=>r.runtime_libs.runtime_abi='mlf_require_runtime_v8_abi', /runtime_abi mismatch/, archiveFixture);
reject('archive tampered fingerprint', r=>r.runtime_libs.input_fingerprint=digest, /input_fingerprint mismatch/, archiveFixture);
reject('archive missing required input key', r=>{
 delete r.runtime_libs.inputs.clang;
 r.runtime_libs.input_fingerprint=createHash('sha256').update(canonicalJson(r.runtime_libs.inputs)).digest('hex');
}, /missing runtime_libs\.inputs\.clang/, archiveFixture);
reject('archive legacy gc input key', r=>{
 r.runtime_libs.inputs.gc={flags:['-lgc'],headers:{},libraries:{}};
 r.runtime_libs.input_fingerprint=createHash('sha256').update(canonicalJson(r.runtime_libs.inputs)).digest('hex');
}, /unexpected runtime_libs\.inputs\.gc/, archiveFixture);
reject('archive empty gmp object', r=>{
 r.runtime_libs.inputs.gmp={};
 r.runtime_libs.input_fingerprint=createHash('sha256').update(canonicalJson(r.runtime_libs.inputs)).digest('hex');
}, /invalid runtime_libs\.inputs\.gmp\.flags/, archiveFixture);
reject('archive missing manifest fingerprint', r=>delete r.fingerprints[archiveManifestPath], /missing artifact digest/, archiveFixture);
reject('archive stale runtime source', r=>{
 r.runtime_libs.inputs.runtime_sources[runtimes.mlf]=digest;
 r.runtime_libs.input_fingerprint=createHash('sha256').update(canonicalJson(r.runtime_libs.inputs)).digest('hex');
}, /runtime_sources mismatch/, archiveFixture);
reject('archive empty header deps', r=>r.runtime_libs.header_dependencies={}, /empty runtime_libs header_dependencies/, archiveFixture);
reject('archive missing header bindings', r=>delete r.runtime_libs.header_dependency_bindings, /missing runtime_libs header_dependency_bindings/, archiveFixture);
reject('archive header bindings disagree', r=>r.runtime_libs.header_dependency_bindings[0][2]=digest, /header_dependency_bindings disagrees/, archiveFixture);
reject('archive core sha mismatch', r=>r.runtime_libs.core.sha256=digest, /core archive fingerprint mismatch/, archiveFixture);
reject('archive sys sha mismatch', r=>r.runtime_libs.sys.sha256=digest, /sys archive fingerprint mismatch/, archiveFixture);
reject('archive unexpected runtime compile stage', r=>r.benchmarks[0].languages.mlf.compilation.samples[0].stages.unshift({...metric,phase:'runtime',command:['clang','-c',runtimes.mlf,'-o','/work/runtime.o']}), /compilation stage sequence mismatch/, archiveFixture);
reject('archive dropped frontend and llvm stages', r=>r.benchmarks[0].languages.mlf.compilation.samples[0].stages=[r.benchmarks[0].languages.mlf.compilation.samples[0].stages[2]], /compilation stage sequence mismatch/, archiveFixture);
reject('archive renamed stage to runtime-core', r=>r.benchmarks[0].languages.mlf.compilation.samples[0].stages[1].phase='runtime-core', /compilation stage sequence mismatch/, archiveFixture);
reject('archive llvm compiles c source instead of program.ll', r=>r.benchmarks[0].languages.mlf.compilation.samples[0].stages[1].command=['clang','-O2','-Wno-override-module','-c',runtimes.mlf,'-o','/work/program.o'], /unexpected C source in llvm stage/, archiveFixture);
reject('archive llvm input outside sample dir', r=>r.benchmarks[0].languages.mlf.compilation.samples[0].stages[1].command=['clang','-O2','-Wno-override-module','-c','/other/program.ll','-o','/work/program.o'], /exact sample program\.ll input/, archiveFixture);
reject('archive streaming llvm-ready hijacked to compile c', r=>r.benchmarks[0].languages.mlf.compilation.samples[0].stages[3].command=['clang','-c',runtimes.mlf,'-o','/work/runtime.o'], /invalid archive llvm-ready command/, streamingArchiveFixture);
reject('archive streaming setup hijacked', r=>r.benchmarks[0].languages.mlf.compilation.samples[0].stages[0].command=['/usr/bin/mkfifo','/other/program.ll.pipe'], /invalid streaming setup command/, streamingArchiveFixture);
reject('archive contradicted by fresh env flag', r=>{r.build_environment.MLF_BENCH_FRESH_RUNTIME='1';}, /MLF_BENCH_FRESH_RUNTIME=1 contradicts/, archiveFixture);
reject('archive link mismatched program.o path', r=>r.benchmarks[0].languages.mlf.compilation.samples[0].stages[2].command=['clang','/other/program.o',coreArchive,sysArchive,'-lm','-o','/work/pending-executable'], /exact llvm program\.o path/, archiveFixture);
reject('archive link missing sys archive', r=>r.benchmarks[0].languages.mlf.compilation.samples[0].stages[2].command=['clang','/work/program.o',coreArchive,'-lm','-o','/work/pending-executable'], /archive order mismatch/, archiveFixture);
reject('archive link reversed archive order', r=>r.benchmarks[0].languages.mlf.compilation.samples[0].stages[2].command=['clang','/work/program.o',sysArchive,coreArchive,'-lm','-o','/work/pending-executable'], /archive order mismatch/, archiveFixture);
reject('archive linux missing trailing core archive', r=>r.benchmarks[0].languages.mlf.compilation.samples[0].stages[2].command=['clang','/work/program.o',coreArchive,sysArchive,'-lm','-o','/work/pending-executable'], /archive order mismatch/, linuxArchiveFixture);
reject('archive link unexpected runtime.o', r=>r.benchmarks[0].languages.mlf.compilation.samples[0].stages[2].command=['clang','/work/program.o','/work/runtime.o',coreArchive,sysArchive,'-lm','-o','/work/pending-executable'], /unexpected runtime object\/source/, archiveFixture);
reject('archive unexpected runtime object artifact', r=>r.benchmarks[0].binary_samples[0].mlf.artifacts_sha256['runtime.o']=digest, /unexpected runtime\.o/, archiveFixture);

const verifier = new URL('./verify-benchmarks.mjs', import.meta.url);
checks.push(['benchmark-gate-controls/cli-import', () => {
 const input = `import ${JSON.stringify(verifier.href)};`;
 for (const args of [['-'], ['-e',input], ['-e',input,'missing'], ['-e',input,fs.realpathSync(verifier)]]) {
   const child = spawnSync(process.execPath, ['--input-type=module', ...args], {input, encoding:'utf8'});
   assert.equal(child.status, 0, child.stderr);
   assert.equal(child.stdout + child.stderr, '');
 }
}]);
checks.push(['benchmark-gate-controls/cli-print-import', () => {
 const input = `void import(${JSON.stringify(verifier.href)})`;
 for (const mode of ['-p','--print','-pe']) for (const arg of ['missing',fs.realpathSync(verifier)]) {
   const child = spawnSync(process.execPath, [mode, input, arg], {encoding:'utf8'});
   assert.equal(child.status, 0, child.stderr);
   assert.equal(child.stdout, 'undefined\n');
   assert.equal(child.stderr, '');
 }
}]);
checks.push(['benchmark-gate-controls/cli-output', () => {
 const folder = path.join(directory, 'with space');
 fs.mkdirSync(folder);
 const script = path.join(folder, 'verify-benchmarks.mjs');
 fs.copyFileSync(verifier, script);
 fs.writeFileSync(path.join(directory, 'manifest.toml'), manifestToml);
 const backend = path.join(directory, 'config', 'backend');
 fs.mkdirSync(backend, {recursive:true});
 fs.writeFileSync(path.join(backend, 'toolchain.json'), JSON.stringify({sha256:fingerprints}));
 function run(entry, report, flags = []) {
   fs.writeFileSync(path.join(directory, 'results.json'), JSON.stringify(report));
   // Stand in for the candidate and Clang with two fingerprinted files.
   const args = [entry, 'results.json', 'manifest.toml', runtimes.mlf, clangStandin, backend];
   return spawnSync(process.execPath, [...flags, ...args], {cwd:directory, encoding:'utf8'});
 }
 const good = run(script, fixture);
 assert.equal(good.status, 0, good.stderr);
 assert.equal(good.stderr, '');
 assert.equal(good.stdout, 'Complete ten-workload benchmark gate passed (7 samples, 3x compilation / 2x runtime).\n');
 function checkFailure(entry, flags) {
   const bad = run(entry, failed, flags);
   assert.equal(bad.status, 1, entry);
   assert.equal(bad.stdout, '');
   assert.equal(bad.stderr, diagnostic + '\n');
 }
 checkFailure(fs.realpathSync(verifier));
 checkFailure(script);
 checkFailure(script, ['--print','--']);
 for (const [target, name, type] of [[script, 'alias.mjs', 'file'], [folder, 'alias', 'dir']]) {
   const link = path.join(directory, name);
   try {
     fs.symlinkSync(target, link, type);
   } catch (error) {
     if (process.platform === 'win32' && ['EPERM','EACCES'].includes(error.code)) continue;
     throw error;
   }
   checkFailure(type === 'file' ? link : path.join(link, path.basename(script)));
 }
}]);
checks.push(['benchmark-gate-controls/cli-archive-manifest-binding', () => {
 const backend = path.join(directory, 'config', 'backend');
 fs.mkdirSync(backend, {recursive:true});
 fs.writeFileSync(path.join(backend, 'toolchain.json'), JSON.stringify({sha256:fingerprints}));
 fs.writeFileSync(path.join(directory, 'manifest.toml'), manifestToml);
 const script = fs.realpathSync(verifier);
 function runArchive(report, clangArg = clangStandin) {
   fs.writeFileSync(path.join(directory, 'results-archive.json'), JSON.stringify(report));
   const args = [script, 'results-archive.json', 'manifest.toml', runtimes.mlf, clangArg, backend];
   return spawnSync(process.execPath, args, {cwd:directory, encoding:'utf8'});
 }
 const ok = runArchive(archiveFixture);
 assert.equal(ok.status, 0, ok.stderr);
 assert.equal(ok.stdout, 'Complete ten-workload benchmark gate passed (7 samples, 3x compilation / 2x runtime).\n');
 const badClang = runArchive(archiveFixture, runtimes.mlf);
 assert.notEqual(badClang.status, 0, 'mismatched inputs.clang must fail');
 assert.match(badClang.stderr, /inputs\.clang\.path mismatch/);
 const divergedOnDisk = structuredClone(archiveManifest);
 divergedOnDisk.header_dependencies[runtimes.mlf] = fingerprints[runtimes.mlf];
 divergedOnDisk.header_dependency_bindings.push([runtimes.mlf, runtimes.mlf, fingerprints[runtimes.mlf]]);
 const savedManifest = fs.readFileSync(archiveManifestPath, 'utf8');
 try {
   fs.writeFileSync(archiveManifestPath, canonicalJson(divergedOnDisk) + '\n');
   const divergedSha = createHash('sha256').update(fs.readFileSync(archiveManifestPath)).digest('hex');
   const divergedReport = structuredClone(archiveFixture);
   divergedReport.fingerprints[archiveManifestPath] = divergedSha;
   const bad = runArchive(divergedReport);
   assert.notEqual(bad.status, 0, 'diverged on-disk runtime-libs.json must fail');
   assert.match(bad.stderr, /diverges from report\.runtime_libs/);
 } finally {
   fs.writeFileSync(archiveManifestPath, savedManifest);
 }
}]);
const registered = process.env.MLF_TEST_SUITE === 'benchmark-gate-controls';
const exact = registered ? process.env.MLF_TEST_EXACT : undefined;
const selected = exact ? checks.filter(([id]) => id === exact) : checks;
const ids = selected.map(([id]) => id);
assert.ok(ids.length && ids.length === new Set(ids).size, 'unknown or duplicate benchmark gate control');
if (process.argv.includes('--framework-list')) {
 console.log(JSON.stringify(ids));
} else {
 const events = registered && process.env.MLF_TEST_EVENTS;
 const emit = entry => {
   if (events) appendFileSync(events, JSON.stringify(entry) + '\n');
 };
 emit({plan: ids});
 let passed = 0;
 for (const [id, run] of selected) {
   emit({start:id});
   try {
     run();
     passed++;
     emit({id,status:'pass'});
   } catch (error) {
     console.error(error);
     emit({id,status:'fail',detail:String(error)});
   }
 }
 console.log(`${passed} benchmark gate checks passed.`);
 if (passed !== selected.length) process.exitCode = 1;
}
