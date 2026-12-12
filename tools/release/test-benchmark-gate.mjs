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
function compilation(language) {
 if (language === 'c') return summary;
 const stages = [{...metric,phase:'runtime',command:['clang','-c',runtimes[language],'-o','runtime.o']}];
 if (language === 'mlf') stages.push({...metric,phase:'runtime-supervisor',
   command:['clang','-c',path.join(directory, 'runtime', 'mlf_process_supervisor.c'),'-o','runtime-supervisor.o']});
 return {...summary, samples:summary.samples.map(sample => ({...sample,stages}))};
}
const fixture = {
 runtimes, fingerprints, status:'passed',implementation:'MLF',runs:7,limits:{compilation:3,runtime:2},workload_selection:workloads,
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
reject('wrong measured runtime source',r=>r.benchmarks[0].languages.mlf.compilation.samples[0].stages[0].command[2]=path.join(directory,'mlf','other.c'));
reject('missing measured runtime compile',r=>r.benchmarks[0].languages.mlf.compilation.samples[0].stages.shift());
reject('wrong split supervisor source',r=>r.benchmarks[0].languages.mlf.compilation.samples[0].stages[1].command[2]=r.runtimes.mlf);
reject('missing split supervisor object',r=>delete r.benchmarks[0].binary_samples[0].mlf.artifacts_sha256['runtime-supervisor.o']);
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
 fs.writeFileSync(path.join(directory, 'manifest.json'), JSON.stringify(manifest));
 const backend = path.join(directory, 'config', 'backend');
 fs.mkdirSync(backend, {recursive:true});
 fs.writeFileSync(path.join(backend, 'toolchain.json'), JSON.stringify({sha256:fingerprints}));
 function run(entry, report, flags = []) {
   fs.writeFileSync(path.join(directory, 'results.json'), JSON.stringify(report));
   // Stand in for the candidate and Clang with two fingerprinted files.
   const args = [entry, 'results.json', 'manifest.json', runtimes.mlf, path.join(directory,'runtime','mlf_runtime.h'), backend];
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
