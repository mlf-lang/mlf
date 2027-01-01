import assert from 'node:assert/strict';
import fs, {appendFileSync} from 'node:fs';
import os from 'node:os';
import path from 'node:path';
import {createHash} from 'node:crypto';
import {spawnSync} from 'node:child_process';
import {verify, workloads} from './verify-benchmarks.mjs';
const digest = 'a'.repeat(64);
const shaBytes = bytes => createHash('sha256').update(bytes).digest('hex');
const fastaWorkloads = new Set(['reverse-complement', 'k-nucleotide', 'regex-redux']);
const gmpFlags = ['-I/mock/gmp/include', '-L/mock/gmp/lib', '-lgmp'];
const pcre2Flags = ['-I/mock/pcre2/include', '-L/mock/pcre2/lib', '-lpcre2-8'];
const metric = {
  wall_seconds:1,cpu_seconds:1,peak_rss_bytes:1024,exit_code:0,
  timed_out:false,interrupted:false,termination_signal:0,
  started_seconds:0.01,finished_seconds:0.50,
};
const pipelineTop = {
  wall_seconds:1,cpu_seconds:1,peak_rss_bytes:1024,exit_code:0,
  remaining_children:0,timed_out:false,interrupted:false,termination_signal:0,
};
const readyMetric = {
  ...metric,
  started_seconds:0.51,finished_seconds:0.52,
};
const prestartLinkMetric = {
  ...metric,
  started_seconds:0.02,finished_seconds:0.80,
};
const plainLinkMetric = {
  ...metric,
  started_seconds:0.55,finished_seconds:0.80,
};
const manifest = {
  workloads:workloads.map(name=>({
    name,
    default_input:100,
    input_kind:fastaWorkloads.has(name) ? 'fasta' : 'integer',
    flags:{c:['-O3'],mlf:['-O2','-Wno-override-module']},
    sources:{c:`benchmarks/${name}/c/main.c`,mlf:`benchmarks/${name}/mlf/main.emlf`},
    mlf_include_dirs:name === 'regex-redux' ? ['libraries/mlf-foundation'] : [],
    gmp_languages:name === 'pidigits' ? ['c', 'rust'] : [],
    pkg_config:name === 'regex-redux' ? {c:['libpcre2-8']} : {},
    pkg_config_versions:name === 'regex-redux' ? {'libpcre2-8':'10.49'} : {},
  })),
};
const manifestToml = manifest.workloads.map(w => {
  const lines = [
    '[[workloads]]',
    `name = "${w.name}"`,
    `default_input = ${w.default_input}`,
    `input_kind = "${w.input_kind}"`,
    `mlf_include_dirs = [${w.mlf_include_dirs.map(p => JSON.stringify(p)).join(', ')}]`,
  ];
  if (w.gmp_languages.length) {
    lines.push(`gmp_languages = [${w.gmp_languages.map(x => JSON.stringify(x)).join(', ')}]`);
  }
  lines.push(
    '[workloads.flags]',
    `c = [${w.flags.c.map(f => JSON.stringify(f)).join(', ')}]`,
    `mlf = [${w.flags.mlf.map(f => JSON.stringify(f)).join(', ')}]`,
    '[workloads.sources]',
    `c = ${JSON.stringify(w.sources.c)}`,
    `mlf = ${JSON.stringify(w.sources.mlf)}`,
  );
  if (w.pkg_config.c) {
    lines.push('[workloads.pkg_config]', `c = [${w.pkg_config.c.map(x => JSON.stringify(x)).join(', ')}]`);
  }
  if (w.pkg_config_versions['libpcre2-8']) {
    lines.push('[workloads.pkg_config_versions]', `"libpcre2-8" = "10.49"`);
  }
  return lines.join('\n');
}).join('\n\n') + '\n';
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
    fingerprints[file] = shaBytes(fs.readFileSync(file));
  }
}
const binDir = path.join(directory, 'bin');
fs.mkdirSync(binDir);
const candidateStandin = path.join(binDir, 'emlf');
const clangStandin = path.join(binDir, 'clang');
fs.writeFileSync(candidateStandin, 'emlf-standin');
fs.writeFileSync(clangStandin, 'clang-standin');
fingerprints[candidateStandin] = shaBytes(fs.readFileSync(candidateStandin));
fingerprints[clangStandin] = shaBytes(fs.readFileSync(clangStandin));
const clangStandinSha = fingerprints[clangStandin];
const backendDir = path.join(directory, 'config', 'backend');
fs.mkdirSync(backendDir, {recursive:true});
const mlfClangStandin = path.join(backendDir, 'clang-mlf');
fs.writeFileSync(mlfClangStandin, '#!/bin/sh\nexit 0\n', {mode:0o755});
fingerprints[mlfClangStandin] = shaBytes(fs.readFileSync(mlfClangStandin));
fs.writeFileSync(path.join(backendDir, 'toolchain.json'), JSON.stringify({sha256:fingerprints}));
const nativeDependencies = {
  'libpcre2-8':{version:'10.49',flags:pcre2Flags,headers:{},libraries:{}},
};
const resultsRootFresh = path.join(directory, 'results-fresh');
const resultsRootArchive = path.join(directory, 'results-archive');
function makeGate(runtimeMode, overrides = {}) {
  return {
    complete:true,
    status:'passed',
    candidate_backend:'mlf-ncg',
    workload_backend:'mlf-ncg',
    runtime_mode:runtimeMode,
    workloads:10,
    runs:7,
    limits:{compilation:3,runtime:2},
    ...overrides,
  };
}
const freshOptions = {
  candidate:candidateStandin,
  clang:clangStandin,
  repoRoot:directory,
  resultsRoot:resultsRootFresh,
  backendDir,
  gate:makeGate('fresh-source-compile'),
};
const archiveOptions = {
  candidate:candidateStandin,
  clang:clangStandin,
  repoRoot:directory,
  resultsRoot:resultsRootArchive,
  backendDir,
  gate:makeGate('precompiled-archive'),
};
function sampleDirFor(root, benchmark, index, language) {
  return path.join(root, benchmark, `sample-${index + 1}`, language, 'build');
}
function cCompilation(root, benchmark) {
  const w = manifest.workloads.find(x => x.name === benchmark);
  const cSource = path.join(directory, w.sources.c);
  const extra = [
    ...(w.gmp_languages.includes('c') ? gmpFlags : []),
    ...((w.pkg_config.c ?? []).includes('libpcre2-8') ? pcre2Flags : []),
  ];
  return {
    median_wall_seconds:1,min_wall_seconds:1,max_wall_seconds:1,median_absolute_deviation_seconds:0,
    samples:Array.from({length:7}, (_, index) => {
      const dir = sampleDirFor(root, benchmark, index, 'c');
      return {
        ...metric,
        command:[clangStandin, ...w.flags.c, cSource, ...extra, '-lm', '-o', path.join(dir, 'program')],
      };
    }),
  };
}
function runtimeSummary(root, benchmark, language) {
  const w = manifest.workloads.find(x => x.name === benchmark);
  return {
    median_wall_seconds:1,min_wall_seconds:1,max_wall_seconds:1,median_absolute_deviation_seconds:0,
    samples:Array.from({length:7}, (_, index) => {
      const dir = sampleDirFor(root, benchmark, index, language);
      const bin = path.join(dir, language === 'c' ? 'program' : 'pending-executable');
      const command = language === 'c' && w.input_kind !== 'fasta' ? [bin, String(w.default_input)] : [bin];
      return {...metric, command};
    }),
  };
}
function ncgFrontendCommand(benchmark, sampleDir, targetTriple = '') {
  const w = manifest.workloads.find(x => x.name === benchmark);
  const includes = w.mlf_include_dirs.flatMap(inc => ['-i', path.join(directory, inc)]);
  const target = targetTriple ? ['--target', targetTriple] : [];
  return [
    candidateStandin,
    ...includes,
    '--emit-object',
    '--object',
    path.join(sampleDir, 'program.o'),
    ...target,
    path.join(directory, w.sources.mlf),
  ];
}
function freshCompilation(root, benchmark, language, mode = 'plain', targetTriple = '') {
  if (language === 'c') return cCompilation(root, benchmark);
  const streamLink = mode === 'prestarted';
  return {
    median_wall_seconds:1,min_wall_seconds:1,max_wall_seconds:1,median_absolute_deviation_seconds:0,
    samples:Array.from({length:7}, (_, index) => {
      const dir = sampleDirFor(root, benchmark, index, 'mlf');
      const progObj = path.join(dir, 'program.o');
      const rtObj = path.join(dir, 'runtime.o');
      const supObj = path.join(dir, 'runtime-supervisor.o');
      const stages = [
        {...metric,phase:'frontend',command:ncgFrontendCommand(benchmark, dir, targetTriple)},
        {...metric,phase:'runtime',command:[mlfClangStandin,'-O2','-std=c11','-c','-DMLF_RUNTIME_EXTERNAL_PROCESS_SUPERVISOR=1',runtimes[language],...gmpFlags,'-o',rtObj]},
        {...metric,phase:'runtime-supervisor',command:[mlfClangStandin,'-O2','-std=c11','-c',path.join(directory,'runtime','mlf_process_supervisor.c'),...gmpFlags,'-o',supObj]},
      ];
      if (streamLink) {
        stages.push(
          {...readyMetric,phase:'runtime-ready',command:['/usr/bin/touch',`${rtObj}.ready`]},
          {...readyMetric,phase:'runtime-supervisor-ready',command:['/usr/bin/touch',`${supObj}.ready`]},
          {...readyMetric,phase:'object-ready',command:['/usr/bin/touch',`${progObj}.ready`]},
        );
      }
      stages.push({
        ...(streamLink ? prestartLinkMetric : plainLinkMetric),
        phase:'link',
        command:[
          mlfClangStandin,
          ...(streamLink ? ['--mlf-wait-objects'] : []),
          progObj,rtObj,supObj,...gmpFlags,'-lm','-o',path.join(dir,'pending-executable'),
        ],
      });
      return {...pipelineTop,stages};
    }),
  };
}
const fixture = {
  runtimes, fingerprints, status:'passed',implementation:'MLF',
  workload_backend:'mlf-ncg', requested_workload_backend:'mlf-ncg',
  host:{system:'Darwin',machine:'arm64'},
  gmp_flags:gmpFlags,
  native_dependencies:nativeDependencies,
  runs:7,limits:{compilation:3,runtime:2},workload_selection:workloads,
  build_environment:{
    MLF_BENCH_WORKLOAD_BACKEND:'mlf-ncg',
    MLF_BENCH_SPLIT_RUNTIME:'1',
    MLF_BENCH_STREAM_LLVM:'',
    MLF_BENCH_STREAM_LINK:'',
    MLF_BENCH_MLF_CLANG:mlfClangStandin,
    MLF_BENCH_FRESH_RUNTIME:'1',
  },
  runtime_mode:'fresh-source-compile',
  runtime_fallback_reason:'MLF_BENCH_FRESH_RUNTIME=1',
  benchmarks:workloads.map(benchmark=>({
    benchmark,input:100,stdin_sha256:digest,
    languages:Object.fromEntries(['c','mlf'].map(language=>[language,{
      compilation:freshCompilation(resultsRootFresh, benchmark, language),
      runtime:runtimeSummary(resultsRootFresh, benchmark, language),
    }])),
    binary_samples:Array.from({length:7},()=>Object.fromEntries(['c','mlf'].map(language=>[language,{
      binary_sha256:digest,
      artifacts_sha256:language === 'mlf' ? {'runtime.o':digest,'runtime-supervisor.o':digest,'program.o':digest} : {},
    }]))),
  })),
  performance_checks:workloads.flatMap(benchmark=>['compilation','runtime'].map(dimension=>({benchmark,dimension,maximum_ratio:dimension==='compilation'?3:2,passed:true,mlf_over_c:1}))),
};
const prestartedFreshFixture = structuredClone(fixture);
prestartedFreshFixture.build_environment.MLF_BENCH_STREAM_LINK = '1';
for (const row of prestartedFreshFixture.benchmarks) {
  row.languages.mlf.compilation = freshCompilation(resultsRootFresh, row.benchmark, 'mlf', 'prestarted');
}
const checks = [
  ['benchmark-gate-controls/canonical-report', () => verify(fixture, manifest, runtimes, freshOptions)],
  ['benchmark-gate-controls/canonical-prestarted-fresh-report', () => verify(prestartedFreshFixture, manifest, runtimes, freshOptions)],
  ['benchmark-gate-controls/prestarted-touch-visible-before-reap-accepted', () => {
    const lateReap = structuredClone(prestartedFreshFixture);
    // Legitimate macOS wait4 reap ordering: ready.started <= link.finished < ready.finished
    const stages = lateReap.benchmarks[0].languages.mlf.compilation.samples[0].stages;
    stages[5].started_seconds = 0.51;
    stages[5].finished_seconds = 0.85;
    stages[6].started_seconds = 0.02;
    stages[6].finished_seconds = 0.80;
    verify(lateReap, manifest, runtimes, freshOptions);
  }],
];
function reject(label, mutate, expected, source = fixture, opts = freshOptions) {
  const id = 'benchmark-gate-controls/' + label.replaceAll(' ', '-').toLowerCase();
  checks.push([id, () => {
    const report = structuredClone(source), inputs = structuredClone(manifest);
    const localOpts = structuredClone(opts);
    mutate(report, inputs, localOpts);
    assert.throws(() => verify(report, inputs, runtimes, localOpts), expected, label);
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
reject('missing workload_backend',r=>delete r.workload_backend,/results\.workload_backend must be mlf-ncg/);
reject('llvm workload_backend',r=>r.workload_backend='llvm',/results\.workload_backend must be mlf-ncg/);
reject('missing env workload backend',r=>delete r.build_environment.MLF_BENCH_WORKLOAD_BACKEND,/MLF_BENCH_WORKLOAD_BACKEND must be mlf-ncg/);
reject('llvm env workload backend',r=>r.build_environment.MLF_BENCH_WORKLOAD_BACKEND='llvm',/MLF_BENCH_WORKLOAD_BACKEND must be mlf-ncg/);
reject('stream llvm enabled under mlf-ncg',r=>r.build_environment.MLF_BENCH_STREAM_LLVM='1',/MLF_BENCH_STREAM_LLVM must be empty/);
reject('invalid stream link value',r=>r.build_environment.MLF_BENCH_STREAM_LINK='2',/invalid MLF_BENCH_STREAM_LINK/);
reject('diagnostic env MLF_NCG_PROFILE rejected',r=>{r.build_environment.MLF_NCG_PROFILE='1';},/diagnostic override build_environment\.MLF_NCG_PROFILE/);
reject('diagnostic env MLF_GC_STATS rejected',r=>{r.build_environment.MLF_GC_STATS='1';},/diagnostic override build_environment\.MLF_GC_STATS/);
reject('diagnostic env MLF_GC_VERIFY rejected',r=>{r.build_environment.MLF_GC_VERIFY='1';},/diagnostic override build_environment\.MLF_GC_VERIFY/);
reject('inconsistent profile field',r=>{r.profile='standard';},/inconsistent profile field/);
reject('check-only mode rejected',r=>{r.mode='check-only';},/check-only report/);
reject('gate candidate_backend llvm',(r,m,o)=>{o.gate.candidate_backend='llvm';},/gate\.candidate_backend must be mlf-ncg/);
reject('gate workload_backend llvm',(r,m,o)=>{o.gate.workload_backend='llvm';},/gate\.workload_backend must be mlf-ncg/);
reject('gate not complete for passed report',(r,m,o)=>{o.gate.complete=false;},/gate\.complete must be true/);
reject('gate failed status for passed report',(r,m,o)=>{o.gate.status='failed';},/gate\.status must be passed/);
reject('gate exit_code nonzero for passed report',(r,m,o)=>{o.gate.exit_code=1;},/gate\.exit_code must be unset or 0/);
reject('gate mode inconsistency',(r,m,o)=>{o.gate.runtime_mode='precompiled-archive';},/gate\.runtime_mode disagrees/);
reject('fresh darwin with linux target',r=>{
  const cmd = r.benchmarks[0].languages.mlf.compilation.samples[0].stages[0].command;
  cmd.splice(cmd.length - 1, 0, '--target', 'x86_64-unknown-linux-gnu');
},/unexpected --target override on Darwin arm64/);
reject('remaining children non-zero',r=>{
  r.benchmarks[0].languages.mlf.compilation.samples[2].remaining_children = 1;
},/remaining_children > 0/);
reject('compilation wall smaller than stage finished',r=>{
  const s = r.benchmarks[0].languages.mlf.compilation.samples[0];
  s.wall_seconds = 0.70;
  r.benchmarks[0].languages.mlf.compilation.min_wall_seconds = 0.70;
},/compilation wall_seconds .* smaller than stage/);
reject('c runtime top-level exit=1 with forged stages rejected',r=>{
  const s = r.benchmarks[0].languages.c.runtime.samples[0];
  s.exit_code = 1;
  s.stages = [{...metric, exit_code:0}];
},/single-process c\.runtime sample must not contain stages/);
reject('c compilation with forged stages rejected',r=>{
  r.benchmarks[0].languages.c.compilation.samples[0].stages = [{...metric, exit_code:0}];
},/single-process c\.compilation sample must not contain stages/);
reject('mlf runtime with forged stages rejected',r=>{
  r.benchmarks[0].languages.mlf.runtime.samples[0].stages = [{...metric, exit_code:0}];
},/single-process mlf\.runtime sample must not contain stages/);
reject('plain link starts before frontend finishes',r=>{
  r.benchmarks[0].languages.mlf.compilation.samples[3].stages[3].started_seconds = 0.40;
},/plain link started before frontend finished/);
reject('link finishes before frontend finishes',r=>{
  r.benchmarks[0].languages.mlf.compilation.samples[1].stages[6].finished_seconds = 0.45;
},/link finished before runtime-ready started|link finished before/,prestartedFreshFixture);
reject('prestarted link serial degeneration after ready rejected',r=>{
  r.benchmarks[0].languages.mlf.compilation.samples[1].stages[6].started_seconds = 0.55;
},/prestarted link started after .* \(serial degeneration\)/,prestartedFreshFixture);
reject('split runtime different flags -O0',r=>{
  r.benchmarks[0].languages.mlf.compilation.samples[1].stages[2].command[1] = '-O0';
},/fresh runtime-supervisor compile argv mismatch/);
reject('wrong measured runtime source',r=>r.benchmarks[0].languages.mlf.compilation.samples[0].stages[1].command[5]=path.join(directory,'mlf','other.c'));
reject('missing measured runtime compile',r=>r.benchmarks[0].languages.mlf.compilation.samples[0].stages.splice(1,1));
reject('wrong split supervisor source',r=>r.benchmarks[0].languages.mlf.compilation.samples[0].stages[2].command[4]=r.runtimes.mlf);
reject('missing split supervisor object',r=>delete r.benchmarks[0].binary_samples[0].mlf.artifacts_sha256['runtime-supervisor.o']);
reject('fresh mode missing link stage',r=>r.benchmarks[0].languages.mlf.compilation.samples[0].stages.pop(),/compilation stage sequence mismatch/);
reject('fresh mode link mismatched program.o path',r=>r.benchmarks[0].languages.mlf.compilation.samples[0].stages[3].command[1]='/other/program.o',/fresh link command argv mismatch/);
reject('fresh mode link mismatched runtime.o path',r=>r.benchmarks[0].languages.mlf.compilation.samples[0].stages[3].command[2]='/other/runtime.o',/fresh link command argv mismatch/);
reject('fresh prestarted object-ready precedes frontend',r=>{r.benchmarks[0].languages.mlf.compilation.samples[0].stages[5].started_seconds=0.40;},/object-ready started before frontend finished/,prestartedFreshFixture);
reject('fresh prestarted runtime-ready precedes runtime',r=>{r.benchmarks[0].languages.mlf.compilation.samples[0].stages[3].started_seconds=0.40;},/runtime-ready started before runtime finished/,prestartedFreshFixture);
reject('fresh prestarted supervisor-ready precedes supervisor',r=>{r.benchmarks[0].languages.mlf.compilation.samples[0].stages[4].started_seconds=0.40;},/runtime-supervisor-ready started before runtime-supervisor finished/,prestartedFreshFixture);
reject('fresh prestarted missing supervisor-ready stage',r=>{r.benchmarks[0].languages.mlf.compilation.samples[0].stages.splice(4,1);},/compilation stage sequence mismatch/,prestartedFreshFixture);
reject('missing mlf language',r=>delete r.benchmarks[0].languages.mlf);
reject('unexpected baseline language',r=>r.benchmarks[0].languages.baseline=structuredClone(r.benchmarks[0].languages.mlf));
reject('missing timed sample',r=>r.benchmarks[0].languages.mlf.runtime.samples.pop());
reject('missing binary identity',r=>r.benchmarks[0].binary_samples[0].mlf.binary_sha256='');
reject('forbidden program.ll artifact',r=>r.benchmarks[0].binary_samples[0].mlf.artifacts_sha256['program.ll']=digest,/forbidden program\.ll artifact/);
reject('missing program.o artifact',r=>delete r.benchmarks[0].binary_samples[0].mlf.artifacts_sha256['program.o']);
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
// 70-sample per-element MLF/C compilation + runtime argv controls (including all controls.json cases)
reject('wrong mlf candidate path',r=>{r.benchmarks[0].languages.mlf.compilation.samples[0].stages[0].command[0]='/other/emlf';},/candidate path mismatch/);
reject('regex-redux missing -i include dir',r=>{
  const rr = r.benchmarks.find(b => b.benchmark === 'regex-redux');
  rr.languages.mlf.compilation.samples[0].stages[0].command.splice(1, 2);
},/missing -i for regex-redux/);
reject('regex-redux wrong -i include dir',r=>{
  const rr = r.benchmarks.find(b => b.benchmark === 'regex-redux');
  rr.languages.mlf.compilation.samples[0].stages[0].command[2]='/wrong/include';
},/include path mismatch for regex-redux/);
reject('mlf frontend emit-llvm-gc instead of emit-object',r=>{
  r.benchmarks[0].languages.mlf.compilation.samples[0].stages[0].command[1]='--emit-llvm-gc';
},/forbidden LLVM artifact\/flag/);
reject('mlf frontend cross-sample object path reuse',r=>{
  const sample0Obj = r.benchmarks[0].languages.mlf.compilation.samples[0].stages[0].command[3];
  r.benchmarks[0].languages.mlf.compilation.samples[1].stages[0].command[3] = sample0Obj;
},/build dir outside verified results root/);
reject('mlf frontend wrong source file',r=>{
  const cmd = r.benchmarks[0].languages.mlf.compilation.samples[0].stages[0].command;
  cmd[cmd.length - 1] = path.join(directory, 'benchmarks', 'fasta', 'mlf', 'main.emlf');
},/mlf frontend source mismatch/);
reject('c compilation uses clang-mlf',r=>{
  r.benchmarks[0].languages.c.compilation.samples[0].command[0] = '/work/clang-mlf';
},/must not use clang-mlf/);
reject('c compilation wrong clang path',r=>{
  r.benchmarks[0].languages.c.compilation.samples[0].command[0] = '/usr/bin/clang';
},/must invoke real clang/);
reject('c compilation weakened -O3 flag',r=>{
  r.benchmarks[0].languages.c.compilation.samples[0].command[1] = '-O0';
},/C compilation flags mismatch/);
reject('c addition -g rejected',r=>{
  r.benchmarks[0].languages.c.compilation.samples[2].command.splice(3, 0, '-g');
},/C compilation library\/extra flags mismatch/);
reject('c unsupported extra -fno-vectorize rejected',r=>{
  r.benchmarks[0].languages.c.compilation.samples[4].command.splice(3, 0, '-fno-vectorize');
},/C compilation library\/extra flags mismatch/);
reject('c pidigits missing gmp flags rejected',r=>{
  const pi = r.benchmarks.find(b => b.benchmark === 'pidigits');
  pi.languages.c.compilation.samples[1].command.splice(3, gmpFlags.length);
},/C compilation library\/extra flags mismatch for pidigits/);
reject('c regex-redux missing pcre2 flags rejected',r=>{
  const rr = r.benchmarks.find(b => b.benchmark === 'regex-redux');
  rr.languages.c.compilation.samples[1].command.splice(3, pcre2Flags.length);
},/C compilation library\/extra flags mismatch for regex-redux/);
reject('c regex-redux pcre2 -lpcre2-8 stripped from both metadata and commands rejected',r=>{
  r.native_dependencies['libpcre2-8'].flags = ['-I/mock/pcre2/include', '-L/mock/pcre2/lib'];
  const rr = r.benchmarks.find(b => b.benchmark === 'regex-redux');
  for (const s of rr.languages.c.compilation.samples) {
    s.command.splice(s.command.indexOf('-lpcre2-8'), 1);
  }
},/native_dependencies\.libpcre2-8\.flags missing -lpcre2-8/);
reject('c compilation wrong source file',r=>{
  r.benchmarks[0].languages.c.compilation.samples[0].command[2] = path.join(directory, 'benchmarks', 'fasta', 'c', 'main.c');
},/C compilation source mismatch/);
reject('c output in other results root rejected',r=>{
  const cmd = r.benchmarks[0].languages.c.compilation.samples[1].command;
  cmd[cmd.length - 1] = path.join('/other-root', workloads[0], 'sample-2', 'c', 'build', 'program');
},/build dir outside verified results root/);
reject('c compilation cross-sample output reuse',r=>{
  const cmd0 = r.benchmarks[0].languages.c.compilation.samples[0].command;
  const cmd1 = r.benchmarks[0].languages.c.compilation.samples[1].command;
  cmd1[cmd1.length - 1] = cmd0[cmd0.length - 1];
},/build dir outside verified results root/);
reject('mlf runtime command from another sample rejected',r=>{
  const bin0 = r.benchmarks[0].languages.mlf.runtime.samples[0].command[0];
  r.benchmarks[0].languages.mlf.runtime.samples[3].command = [bin0];
},/mlf runtime command mismatch/);
reject('wrong runtime size argument in c rejected',r=>{
  r.benchmarks[0].languages.c.runtime.samples[2].command[1] = '1';
},/c runtime command mismatch/);
reject('linker tool mismatch rejected',r=>{
  r.benchmarks[0].languages.mlf.compilation.samples[2].stages[3].command[0] = '/usr/bin/clang';
},/fresh link tool mismatch/);
reject('unrelated object also linked rejected',r=>{
  r.benchmarks[0].languages.mlf.compilation.samples[2].stages[3].command.splice(2, 0, '/tmp/extra.o');
},/fresh link command argv mismatch/);

function setCheck(report, benchmark, dimension, {passed, ratio, wall = ratio}) {
  const check = report.performance_checks.find(c => c.benchmark === benchmark && c.dimension === dimension);
  Object.assign(check, {passed, mlf_over_c:ratio});
  const mlf = report.benchmarks.find(row => row.benchmark === benchmark).languages.mlf;
  const measured = structuredClone(mlf[dimension]);
  measured.min_wall_seconds = measured.median_wall_seconds = measured.max_wall_seconds = wall;
  for (const sample of measured.samples) sample.wall_seconds = wall;
  mlf[dimension] = measured;
}
reject('rounded pass above limit', r=>setCheck(r, 'binary-trees', 'compilation',
  {passed:true, ratio:3.000000000001, wall:3}), /inconsistent performance verdict/);
reject('passing medians above limit', r=>setCheck(r, 'spectral-norm', 'runtime',
  {passed:true, ratio:2, wall:2.000000000001}), /inconsistent performance verdict/);
const failed = structuredClone(fixture);
failed.status = 'failed';
setCheck(failed, 'binary-trees', 'compilation', {passed:false, ratio:3});
setCheck(failed, 'spectral-norm', 'runtime', {passed:false, ratio:2.500000000001});
failed.performance_checks.reverse();
const failedFreshOptions = {
  ...freshOptions,
  gate:makeGate('fresh-source-compile', {complete:false, status:'failed', exit_code:1}),
};
const diagnostic = [
  'MLF/C performance checks failed (2/20)',
  '  binary-trees/compilation passed=false mlf_over_c=3 maximum_ratio=3',
  '  spectral-norm/runtime passed=false mlf_over_c=2.500000000001 maximum_ratio=2',
].join('\n');
reject('recorded failures at rounded limit', () => {}, {message:diagnostic}, failed, failedFreshOptions);
reject('failed report missing checks', r=>delete r.performance_checks, /missing performance checks/, failed, failedFreshOptions);
reject('failed report missing check', r=>r.performance_checks.pop(), /performance check count/, failed, failedFreshOptions);
reject('failed report duplicate check', r=>r.performance_checks[1]=r.performance_checks[0], /expected one performance check/, failed, failedFreshOptions);
reject('failed report invalid verdict', r=>r.performance_checks[0].passed='false', /invalid performance verdict/, failed, failedFreshOptions);
reject('failed report invalid ratio', r=>r.performance_checks[0].mlf_over_c=NaN, /invalid measurement/, failed, failedFreshOptions);
reject('failed report inconsistent ratio', r=>r.performance_checks[0].mlf_over_c=4, /inconsistent performance ratio/, failed, failedFreshOptions);
reject('failed report relaxed limit', r=>r.performance_checks[0].maximum_ratio=3, /invalid performance limit/, failed, failedFreshOptions);
reject('passed status with failed checks', r=>r.status='passed', /gate\.complete must be true|status/, failed, failedFreshOptions);
reject('failed report paired with passed gate', ()=>{}, /gate\.complete must be false/, failed, freshOptions);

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
const coreSha = shaBytes(fs.readFileSync(coreArchive));
const sysSha = shaBytes(fs.readFileSync(sysArchive));
function buildArchiveInputs(system = 'Darwin') {
  const runtimeOnlyFingerprints = Object.fromEntries(
    Object.entries(fingerprints).filter(([p]) => p.startsWith(path.join(directory, 'runtime') + path.sep))
  );
  return {
    archiver:{path:'/usr/bin/ar',sha256:digest},
    cflags:['-O2','-std=c11'],
    clang:{path:clangStandin,sha256:clangStandinSha},
    data_layout:'e-m:o-i64:64-i128:128-n32:64-S128',
    format:'MLF-RUNTIME-LIBS-2',
    gmp:{flags:gmpFlags,headers:{},libraries:{}},
    machine:system === 'Darwin' ? 'arm64' : 'x86_64',
    native_environment:{CPATH:'',C_INCLUDE_PATH:'',LIBRARY_PATH:'',MACOSX_DEPLOYMENT_TARGET:'',SDKROOT:''},
    runtime_abi:'mlf_require_runtime_v10_abi',
    runtime_entry:{path:runtimes.mlf,sha256:fingerprints[runtimes.mlf]},
    runtime_sources:runtimeOnlyFingerprints,
    system,
    target_triple:system === 'Darwin' ? 'arm64-apple-darwin25.0.0' : 'x86_64-pc-linux-gnu',
  };
}
const archiveInputs = buildArchiveInputs('Darwin');
const archiveFp = shaBytes(canonicalJson(archiveInputs));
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
const archiveManifestSha = shaBytes(fs.readFileSync(archiveManifestPath));
const archiveFingerprints = {...fingerprints, [coreArchive]:coreSha, [sysArchive]:sysSha, [archiveManifestPath]:archiveManifestSha};
function archiveCompilation(root, benchmark, language, mode = 'plain', linkArchives = [coreArchive, sysArchive], targetTriple = '') {
  if (language === 'c') return cCompilation(root, benchmark);
  const streamLink = mode === 'prestarted';
  return {
    median_wall_seconds:1,min_wall_seconds:1,max_wall_seconds:1,median_absolute_deviation_seconds:0,
    samples:Array.from({length:7}, (_, index) => {
      const dir = sampleDirFor(root, benchmark, index, 'mlf');
      const progObj = path.join(dir, 'program.o');
      const stages = [
        {...metric,phase:'frontend',command:ncgFrontendCommand(benchmark, dir, targetTriple)},
      ];
      if (streamLink) {
        stages.push({...readyMetric,phase:'object-ready',command:['/usr/bin/touch',`${progObj}.ready`]});
      }
      stages.push({
        ...(streamLink ? prestartLinkMetric : plainLinkMetric),
        phase:'link',
        command:[
          mlfClangStandin,
          ...(streamLink ? ['--mlf-wait-objects'] : []),
          progObj,...linkArchives,...gmpFlags,'-lm','-o',path.join(dir,'pending-executable'),
        ],
      });
      return {...pipelineTop,stages};
    }),
  };
}
const archiveFixture = {
  runtimes, fingerprints:archiveFingerprints, status:'passed',implementation:'MLF',
  workload_backend:'mlf-ncg', requested_workload_backend:'mlf-ncg',
  host:{system:'Darwin',machine:'arm64'},
  gmp_flags:gmpFlags,
  native_dependencies:nativeDependencies,
  runs:7,limits:{compilation:3,runtime:2},workload_selection:workloads,
  build_environment:{
    MLF_BENCH_WORKLOAD_BACKEND:'mlf-ncg',
    MLF_BENCH_SPLIT_RUNTIME:'',
    MLF_BENCH_STREAM_LLVM:'',
    MLF_BENCH_STREAM_LINK:'',
    MLF_BENCH_MLF_CLANG:mlfClangStandin,
    MLF_BENCH_RUNTIME_LIBS:archiveDir,
    MLF_BENCH_FRESH_RUNTIME:'',
  },
  runtime_mode:'precompiled-archive', runtime_fallback_reason:'', runtime_libs:archiveManifest,
  benchmarks:workloads.map(benchmark=>({
    benchmark,input:100,stdin_sha256:digest,
    languages:Object.fromEntries(['c','mlf'].map(language=>[language,{
      compilation:archiveCompilation(resultsRootArchive, benchmark, language),
      runtime:runtimeSummary(resultsRootArchive, benchmark, language),
    }])),
    binary_samples:Array.from({length:7},()=>Object.fromEntries(['c','mlf'].map(language=>[language,{
      binary_sha256:digest,
      artifacts_sha256:language === 'mlf' ? {'program.o':digest} : {},
    }]))),
  })),
  performance_checks:workloads.flatMap(benchmark=>['compilation','runtime'].map(dimension=>({benchmark,dimension,maximum_ratio:dimension==='compilation'?3:2,passed:true,mlf_over_c:1}))),
};
const prestartedArchiveFixture = structuredClone(archiveFixture);
prestartedArchiveFixture.build_environment.MLF_BENCH_STREAM_LINK = '1';
for (const row of prestartedArchiveFixture.benchmarks) {
  row.languages.mlf.compilation = archiveCompilation(resultsRootArchive, row.benchmark, 'mlf', 'prestarted');
}
const linuxArchiveFixture = structuredClone(archiveFixture);
linuxArchiveFixture.host = {system:'Linux',machine:'x86_64'};
linuxArchiveFixture.runtime_libs.inputs = buildArchiveInputs('Linux');
linuxArchiveFixture.runtime_libs.input_fingerprint = shaBytes(canonicalJson(linuxArchiveFixture.runtime_libs.inputs));
for (const row of linuxArchiveFixture.benchmarks) {
  row.languages.mlf.compilation = archiveCompilation(resultsRootArchive, row.benchmark, 'mlf', 'plain', [coreArchive, sysArchive, coreArchive], 'x86_64-unknown-linux-gnu');
}
// Historical 0.3.0 run 52982069345 legacy 20/20 LLVM negative regression replica:
const legacyLlvm20of20Fixture = structuredClone(archiveFixture);
delete legacyLlvm20of20Fixture.workload_backend;
legacyLlvm20of20Fixture.build_environment = {MLF_BENCH_STREAM_LLVM:'1',MLF_BENCH_STREAM_LINK:'1',MLF_BENCH_MLF_CLANG:mlfClangStandin,MLF_BENCH_RUNTIME_LIBS:archiveDir};
for (const row of legacyLlvm20of20Fixture.benchmarks) {
  const w = manifest.workloads.find(x => x.name === row.benchmark);
  const includes = w.mlf_include_dirs.flatMap(inc => ['-i', path.join(directory, inc)]);
  row.languages.mlf.compilation = {
    median_wall_seconds:1,min_wall_seconds:1,max_wall_seconds:1,median_absolute_deviation_seconds:0,
    samples:Array.from({length:7}, (_, index) => {
      const dir = sampleDirFor(resultsRootArchive, row.benchmark, index, 'mlf');
      const ir = path.join(dir, 'program.ll');
      const progObj = path.join(dir, 'program.o');
      return {
        ...pipelineTop,
        stages:[
          {...metric,phase:'setup',command:['/usr/bin/mkfifo',`${ir}.pipe`]},
          {...metric,phase:'frontend',command:['/bin/bash','-o','pipefail','-c','fifo=$1; shift; "$@" | /bin/cat > "$fifo"','mlf-stream',`${ir}.pipe`,candidateStandin,...includes,'--emit-llvm-gc',path.join(directory,w.sources.mlf)]},
          {...metric,phase:'llvm',command:[mlfClangStandin,'--mlf-stream-ir','-O2','-Wno-override-module','-c',ir,'-o',progObj]},
          {...readyMetric,phase:'llvm-ready',command:['/usr/bin/touch',`${progObj}.ready`]},
          {...prestartLinkMetric,phase:'link',command:[mlfClangStandin,'--mlf-wait-objects',progObj,coreArchive,sysArchive,...gmpFlags,'-lm','-o',path.join(dir,'pending-executable')]},
        ],
      };
    }),
  };
  for (const bin of row.binary_samples) {
    bin.mlf.artifacts_sha256 = {'program.ll':digest,'program.o':digest};
  }
}
checks.push(['benchmark-gate-controls/canonical-archive-report', () => verify(archiveFixture, manifest, runtimes, archiveOptions)]);
checks.push(['benchmark-gate-controls/canonical-prestarted-archive-report', () => verify(prestartedArchiveFixture, manifest, runtimes, archiveOptions)]);
checks.push(['benchmark-gate-controls/canonical-linux-archive-report', () => verify(linuxArchiveFixture, manifest, runtimes, archiveOptions)]);
reject('legacy 20of20 llvm 52982069345 raw rejected', () => {}, /results\.workload_backend must be mlf-ncg/, legacyLlvm20of20Fixture, archiveOptions);
reject('legacy 20of20 llvm 52982069345 forged workload_backend rejected', r => {
  r.workload_backend = 'mlf-ncg';
}, /MLF_BENCH_WORKLOAD_BACKEND must be mlf-ncg/, legacyLlvm20of20Fixture, archiveOptions);
reject('legacy 20of20 llvm 52982069345 forged backend and env rejected', r => {
  r.workload_backend = 'mlf-ncg';
  r.build_environment.MLF_BENCH_WORKLOAD_BACKEND = 'mlf-ncg';
}, /MLF_BENCH_STREAM_LLVM must be empty/, legacyLlvm20of20Fixture, archiveOptions);
reject('legacy 20of20 llvm 52982069345 forged env and cleared stream rejected', r => {
  r.workload_backend = 'mlf-ncg';
  r.build_environment.MLF_BENCH_WORKLOAD_BACKEND = 'mlf-ncg';
  r.build_environment.MLF_BENCH_STREAM_LLVM = '';
}, /forbidden program\.ll artifact/, legacyLlvm20of20Fixture, archiveOptions);
reject('legacy 20of20 llvm 52982069345 stripped program.ll still rejected on stages', r => {
  r.workload_backend = 'mlf-ncg';
  r.build_environment.MLF_BENCH_WORKLOAD_BACKEND = 'mlf-ncg';
  r.build_environment.MLF_BENCH_STREAM_LLVM = '';
  for (const row of r.benchmarks) for (const b of row.binary_samples) delete b.mlf.artifacts_sha256['program.ll'];
}, /forbidden legacy LLVM phase/, legacyLlvm20of20Fixture, archiveOptions);
reject('linux x86_64 archive missing target rejected', r => {
  const cmd = r.benchmarks[0].languages.mlf.compilation.samples[0].stages[0].command;
  const i = cmd.indexOf('--target');
  cmd.splice(i, 2);
}, /missing required --target for Linux:x86_64/, linuxArchiveFixture, archiveOptions);
reject('linux x86_64 archive wrong target rejected', r => {
  const cmd = r.benchmarks[0].languages.mlf.compilation.samples[0].stages[0].command;
  const i = cmd.indexOf('--target');
  cmd[i + 1] = 'aarch64-unknown-linux-gnu';
}, /mlf-ncg --target mismatch for Linux:x86_64/, linuxArchiveFixture, archiveOptions);
reject('invalid runtime mode', r=>r.runtime_mode='hybrid', /invalid runtime_mode/, archiveFixture, archiveOptions);
reject('fresh mode unexpected runtime_libs', r=>{r.runtime_mode='fresh-source-compile'; r.runtime_libs=archiveManifest;}, /unexpected runtime_libs/, fixture, freshOptions);
reject('fresh mode unexpected archive link', r=>r.benchmarks[0].languages.mlf.compilation.samples[0].stages[3].command=[mlfClangStandin,path.join(sampleDirFor(resultsRootFresh,workloads[0],0,'mlf'),'program.o'),path.join(sampleDirFor(resultsRootFresh,workloads[0],0,'mlf'),'runtime.o'),path.join(sampleDirFor(resultsRootFresh,workloads[0],0,'mlf'),'runtime-supervisor.o'),coreArchive,sysArchive,...gmpFlags,'-lm','-o',path.join(sampleDirFor(resultsRootFresh,workloads[0],0,'mlf'),'pending-executable')], /fresh link command argv mismatch/, fixture, freshOptions);
reject('archive missing runtime_libs', r=>delete r.runtime_libs, /missing runtime_libs/, archiveFixture, archiveOptions);
reject('archive non-empty fallback reason', r=>r.runtime_fallback_reason='stale', /unexpected fallback reason/, archiveFixture, archiveOptions);
reject('archive wrong format', r=>r.runtime_libs.format='MLF-RUNTIME-LIBS-1', /format mismatch/, archiveFixture, archiveOptions);
reject('archive wrong abi', r=>r.runtime_libs.runtime_abi='mlf_require_runtime_v8_abi', /runtime_abi mismatch/, archiveFixture, archiveOptions);
reject('archive tampered fingerprint', r=>r.runtime_libs.input_fingerprint=digest, /input_fingerprint mismatch/, archiveFixture, archiveOptions);
reject('archive missing required input key', r=>{
  delete r.runtime_libs.inputs.clang;
  r.runtime_libs.input_fingerprint=shaBytes(canonicalJson(r.runtime_libs.inputs));
}, /missing runtime_libs\.inputs\.clang/, archiveFixture, archiveOptions);
reject('archive legacy gc input key', r=>{
  r.runtime_libs.inputs.gc={flags:['-lgc'],headers:{},libraries:{}};
  r.runtime_libs.input_fingerprint=shaBytes(canonicalJson(r.runtime_libs.inputs));
}, /unexpected runtime_libs\.inputs\.gc/, archiveFixture, archiveOptions);
reject('archive empty gmp object', r=>{
  r.runtime_libs.inputs.gmp={};
  r.runtime_libs.input_fingerprint=shaBytes(canonicalJson(r.runtime_libs.inputs));
}, /invalid runtime_libs\.inputs\.gmp\.flags/, archiveFixture, archiveOptions);
reject('archive missing manifest fingerprint', r=>delete r.fingerprints[archiveManifestPath], /missing artifact digest/, archiveFixture, archiveOptions);
reject('archive stale runtime source', r=>{
  r.runtime_libs.inputs.runtime_sources[runtimes.mlf]=digest;
  r.runtime_libs.input_fingerprint=shaBytes(canonicalJson(r.runtime_libs.inputs));
}, /runtime_sources mismatch/, archiveFixture, archiveOptions);
reject('archive empty header deps', r=>r.runtime_libs.header_dependencies={}, /empty runtime_libs header_dependencies/, archiveFixture, archiveOptions);
reject('archive missing header bindings', r=>delete r.runtime_libs.header_dependency_bindings, /missing runtime_libs header_dependency_bindings/, archiveFixture, archiveOptions);
reject('archive header bindings disagree', r=>r.runtime_libs.header_dependency_bindings[0][2]=digest, /header_dependency_bindings disagrees/, archiveFixture, archiveOptions);
reject('archive core sha mismatch', r=>r.runtime_libs.core.sha256=digest, /core archive fingerprint mismatch/, archiveFixture, archiveOptions);
reject('archive sys sha mismatch', r=>r.runtime_libs.sys.sha256=digest, /sys archive fingerprint mismatch/, archiveFixture, archiveOptions);
reject('archive unexpected runtime compile stage', r=>r.benchmarks[0].languages.mlf.compilation.samples[0].stages.unshift({...metric,phase:'runtime',command:[mlfClangStandin,'-c',runtimes.mlf,'-o','/work/runtime.o']}), /compilation stage sequence mismatch/, archiveFixture, archiveOptions);
reject('archive dropped frontend stage', r=>r.benchmarks[0].languages.mlf.compilation.samples[0].stages=[r.benchmarks[0].languages.mlf.compilation.samples[0].stages[1]], /compilation stage sequence mismatch/, archiveFixture, archiveOptions);
reject('archive renamed stage to llvm', r=>r.benchmarks[0].languages.mlf.compilation.samples[0].stages[1].phase='llvm', /forbidden legacy LLVM phase/, archiveFixture, archiveOptions);
reject('archive darwin unexpected --target flag', r=>{
  const cmd = r.benchmarks[0].languages.mlf.compilation.samples[0].stages[0].command;
  cmd.splice(cmd.length - 1, 0, '--target', 'x86_64-unknown-linux-gnu');
}, /unexpected --target override on Darwin arm64/, archiveFixture, archiveOptions);
reject('archive prestarted object-ready hijacked', r=>r.benchmarks[0].languages.mlf.compilation.samples[0].stages[1].command=[mlfClangStandin,'-c',runtimes.mlf,'-o','/work/runtime.o'], /invalid object-ready command/, prestartedArchiveFixture, archiveOptions);
reject('archive prestarted object-ready precedes frontend', r=>{r.benchmarks[0].languages.mlf.compilation.samples[0].stages[1].started_seconds=0.49;}, /object-ready started before frontend finished/, prestartedArchiveFixture, archiveOptions);
reject('archive prestarted link finishes before object-ready starts', r=>{r.benchmarks[0].languages.mlf.compilation.samples[1].stages[2].finished_seconds=0.50;}, /link finished before object-ready started/, prestartedArchiveFixture, archiveOptions);
reject('archive prestarted link serial degeneration after object-ready', r=>{r.benchmarks[0].languages.mlf.compilation.samples[1].stages[2].started_seconds=0.55;}, /prestarted link started after object-ready \(serial degeneration\)/, prestartedArchiveFixture, archiveOptions);
reject('archive env runtime libs empty rejected', r=>{r.build_environment.MLF_BENCH_RUNTIME_LIBS='';}, /missing build_environment\.MLF_BENCH_RUNTIME_LIBS/, archiveFixture, archiveOptions);
reject('archive contradicted by fresh env flag', r=>{r.build_environment.MLF_BENCH_FRESH_RUNTIME='1';}, /MLF_BENCH_FRESH_RUNTIME=1 contradicts/, archiveFixture, archiveOptions);
reject('archive link mismatched program.o path', r=>{
  const dir = sampleDirFor(resultsRootArchive, workloads[0], 0, 'mlf');
  r.benchmarks[0].languages.mlf.compilation.samples[0].stages[1].command=[mlfClangStandin,'/other/program.o',coreArchive,sysArchive,...gmpFlags,'-lm','-o',path.join(dir,'pending-executable')];
}, /archive link command argv mismatch/, archiveFixture, archiveOptions);
reject('archive link tool mismatch', r=>{
  r.benchmarks[0].languages.mlf.compilation.samples[2].stages[1].command[0]='/usr/bin/clang';
}, /archive link tool mismatch/, archiveFixture, archiveOptions);
reject('archive link unrelated object injected', r=>{
  r.benchmarks[0].languages.mlf.compilation.samples[2].stages[1].command.splice(2, 0, '/tmp/extra.o');
}, /archive link command argv mismatch/, archiveFixture, archiveOptions);
reject('archive link missing sys archive', r=>{
  const dir = sampleDirFor(resultsRootArchive, workloads[0], 0, 'mlf');
  r.benchmarks[0].languages.mlf.compilation.samples[0].stages[1].command=[mlfClangStandin,path.join(dir,'program.o'),coreArchive,...gmpFlags,'-lm','-o',path.join(dir,'pending-executable')];
}, /archive link command argv mismatch/, archiveFixture, archiveOptions);
reject('archive link reversed archive order', r=>{
  const dir = sampleDirFor(resultsRootArchive, workloads[0], 0, 'mlf');
  r.benchmarks[0].languages.mlf.compilation.samples[0].stages[1].command=[mlfClangStandin,path.join(dir,'program.o'),sysArchive,coreArchive,...gmpFlags,'-lm','-o',path.join(dir,'pending-executable')];
}, /archive link command argv mismatch/, archiveFixture, archiveOptions);
reject('archive linux missing trailing core archive', r=>{
  const dir = sampleDirFor(resultsRootArchive, workloads[0], 0, 'mlf');
  r.benchmarks[0].languages.mlf.compilation.samples[0].stages[1].command=[mlfClangStandin,path.join(dir,'program.o'),coreArchive,sysArchive,...gmpFlags,'-lm','-o',path.join(dir,'pending-executable')];
}, /archive link command argv mismatch/, linuxArchiveFixture, archiveOptions);
reject('archive link unexpected runtime.o', r=>{
  const dir = sampleDirFor(resultsRootArchive, workloads[0], 0, 'mlf');
  r.benchmarks[0].languages.mlf.compilation.samples[0].stages[1].command=[mlfClangStandin,path.join(dir,'program.o'),path.join(dir,'runtime.o'),coreArchive,sysArchive,...gmpFlags,'-lm','-o',path.join(dir,'pending-executable')];
}, /archive link command argv mismatch/, archiveFixture, archiveOptions);
reject('archive unexpected runtime object artifact', r=>r.benchmarks[0].binary_samples[0].mlf.artifacts_sha256['runtime.o']=digest, /unexpected runtime\.o/, archiveFixture, archiveOptions);
reject('archive forbidden program.ll artifact', r=>r.benchmarks[0].binary_samples[0].mlf.artifacts_sha256['program.ll']=digest, /forbidden program\.ll artifact/, archiveFixture, archiveOptions);

function stripCmd(sample) {
  const out = {};
  for (const [k, v] of Object.entries(sample)) {
    if (k !== 'command') out[k] = v;
  }
  return out;
}
function materializeResultsTree(resultsDir, report) {
  fs.rmSync(resultsDir, {recursive:true, force:true});
  fs.mkdirSync(resultsDir, {recursive:true});
  fs.writeFileSync(path.join(resultsDir, 'gmp.flags'), report.gmp_flags.join(' ') + '\n');
  fs.writeFileSync(path.join(resultsDir, 'native-dependencies.json'), JSON.stringify(report.native_dependencies, null, 2) + '\n');
  for (const row of report.benchmarks) {
    const name = row.benchmark;
    fs.mkdirSync(path.join(resultsDir, name, 'warmup', 'c'), {recursive:true});
    fs.mkdirSync(path.join(resultsDir, name, 'warmup', 'mlf'), {recursive:true});
    for (let i = 0; i < 7; i++) {
      const cBuildDir = path.join(resultsDir, name, `sample-${i + 1}`, 'c', 'build');
      const mlfBuildDir = path.join(resultsDir, name, `sample-${i + 1}`, 'mlf', 'build');
      const cRunDir = path.join(resultsDir, name, `sample-${i + 1}`, 'c', 'run');
      const mlfRunDir = path.join(resultsDir, name, `sample-${i + 1}`, 'mlf', 'run');
      fs.mkdirSync(cBuildDir, {recursive:true});
      fs.mkdirSync(mlfBuildDir, {recursive:true});
      fs.mkdirSync(cRunDir, {recursive:true});
      fs.mkdirSync(mlfRunDir, {recursive:true});
      const cBytes = Buffer.from(`c-bin-${name}-${i}`);
      const mlfBytes = Buffer.from(`mlf-bin-${name}-${i}`);
      fs.writeFileSync(path.join(cBuildDir, 'program'), cBytes);
      fs.writeFileSync(path.join(mlfBuildDir, 'pending-executable'), mlfBytes);
      row.binary_samples[i].c.binary_sha256 = shaBytes(cBytes);
      row.binary_samples[i].mlf.binary_sha256 = shaBytes(mlfBytes);
      for (const artName of Object.keys(row.binary_samples[i].mlf.artifacts_sha256)) {
        const artBytes = Buffer.from(`art-${name}-${i}-${artName}`);
        fs.writeFileSync(path.join(mlfBuildDir, artName), artBytes);
        row.binary_samples[i].mlf.artifacts_sha256[artName] = shaBytes(artBytes);
      }
      fs.writeFileSync(
        path.join(mlfBuildDir, 'pipeline.json'),
        JSON.stringify(row.languages.mlf.compilation.samples[i]) + '\n'
      );
      fs.writeFileSync(
        path.join(cBuildDir, 'sample.json'),
        JSON.stringify(stripCmd(row.languages.c.compilation.samples[i])) + '\n'
      );
      fs.writeFileSync(
        path.join(cRunDir, 'sample.json'),
        JSON.stringify(stripCmd(row.languages.c.runtime.samples[i])) + '\n'
      );
      fs.writeFileSync(
        path.join(mlfRunDir, 'sample.json'),
        JSON.stringify(stripCmd(row.languages.mlf.runtime.samples[i])) + '\n'
      );
    }
  }
}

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
  const freshPassGate = path.join(directory, 'gate-fresh.json');
  const freshFailGate = path.join(directory, 'gate-fresh-fail.json');
  fs.writeFileSync(freshPassGate, JSON.stringify(makeGate('fresh-source-compile')));
  fs.writeFileSync(freshFailGate, JSON.stringify(makeGate('fresh-source-compile', {complete:false, status:'failed', exit_code:1})));
  const diskFixture = structuredClone(fixture);
  materializeResultsTree(resultsRootFresh, diskFixture);
  const diskFailed = structuredClone(diskFixture);
  diskFailed.status = 'failed';
  setCheck(diskFailed, 'binary-trees', 'compilation', {passed:false, ratio:3});
  setCheck(diskFailed, 'spectral-norm', 'runtime', {passed:false, ratio:2.500000000001});
  diskFailed.performance_checks.reverse();
  function run(entry, report, flags = [], extra = ['--gate', freshPassGate]) {
    fs.writeFileSync(path.join(resultsRootFresh, 'results.json'), JSON.stringify(report));
    const args = [entry, ...extra, path.join('results-fresh', 'results.json'), 'manifest.toml', candidateStandin, clangStandin, backendDir];
    return spawnSync(process.execPath, [...flags, ...args], {cwd:directory, encoding:'utf8'});
  }
  const good = run(script, diskFixture);
  assert.equal(good.status, 0, good.stderr);
  assert.equal(good.stderr, '');
  assert.equal(good.stdout, 'Complete ten-workload benchmark gate passed (mlf-ncg, 7 samples, 3x compilation / 2x runtime).\n');
  // Missing --gate and duplicate --gate must both fail closed.
  const noGate = run(script, diskFixture, [], []);
  assert.notEqual(noGate.status, 0, 'missing --gate must fail');
  assert.match(noGate.stderr, /requires exactly one --gate/);
  const dupGate = run(script, diskFixture, [], ['--gate', freshPassGate, '--gate', freshPassGate]);
  assert.notEqual(dupGate.status, 0, 'duplicate --gate must fail');
  assert.match(dupGate.stderr, /requires exactly one --gate/);
  // On-disk leftover program.ll in warmup and sample build dirs must fail closed.
  const strayWarmupLl = path.join(resultsRootFresh, workloads[0], 'warmup', 'mlf', 'program.ll');
  fs.writeFileSync(strayWarmupLl, '; stray\n');
  try {
    const stray = run(script, diskFixture);
    assert.notEqual(stray.status, 0, 'stray warmup program.ll must fail');
    assert.match(stray.stderr, /forbidden leftover program\.ll on disk/);
  } finally {
    fs.rmSync(strayWarmupLl, {force:true});
  }
  const straySampleLl = path.join(resultsRootFresh, workloads[0], 'sample-1', 'mlf', 'build', 'program.ll');
  fs.writeFileSync(straySampleLl, '; stray\n');
  try {
    const stray = run(script, diskFixture);
    assert.notEqual(stray.status, 0, 'stray sample program.ll must fail');
    assert.match(stray.stderr, /forbidden leftover program\.ll on disk/);
  } finally {
    fs.rmSync(straySampleLl, {force:true});
  }
  // Missing warmup directory must fail closed.
  const missingWarmup = path.join(resultsRootFresh, workloads[0], 'warmup', 'mlf');
  fs.rmdirSync(missingWarmup);
  try {
    const bad = run(script, diskFixture);
    assert.notEqual(bad.status, 0, 'missing warmup dir must fail');
    assert.match(bad.stderr, /missing warmup directory/);
  } finally {
    fs.mkdirSync(missingWarmup);
  }
  // Tampered on-disk artifact digest must fail closed.
  const sampleObj = path.join(resultsRootFresh, workloads[0], 'sample-1', 'mlf', 'build', 'program.o');
  const savedObj = fs.readFileSync(sampleObj);
  fs.writeFileSync(sampleObj, 'tampered-obj');
  try {
    const bad = run(script, diskFixture);
    assert.notEqual(bad.status, 0, 'tampered on-disk program.o must fail');
    assert.match(bad.stderr, /on-disk MLF artifact digest mismatch/);
  } finally {
    fs.writeFileSync(sampleObj, savedObj);
  }
  // Tampered on-disk pipeline.json must fail closed.
  const pipeFile = path.join(resultsRootFresh, workloads[0], 'sample-1', 'mlf', 'build', 'pipeline.json');
  const savedPipe = fs.readFileSync(pipeFile);
  const badPipe = JSON.parse(savedPipe);
  badPipe.remaining_children = 1;
  fs.writeFileSync(pipeFile, JSON.stringify(badPipe));
  try {
    const bad = run(script, diskFixture);
    assert.notEqual(bad.status, 0, 'tampered pipeline.json must fail');
    assert.match(bad.stderr, /on-disk pipeline\.json diverges/);
  } finally {
    fs.writeFileSync(pipeFile, savedPipe);
  }
  // Shell-quoted gmp.flags on disk must parse identically to Package/Build.hs.
  const gmpFile = path.join(resultsRootFresh, 'gmp.flags');
  const savedGmp = fs.readFileSync(gmpFile, 'utf8');
  fs.writeFileSync(gmpFile, '"-I/mock/gmp/include" \'-L/mock/gmp/lib\' -lgmp\n');
  try {
    const quotedOk = run(script, diskFixture);
    assert.equal(quotedOk.status, 0, quotedOk.stderr);
  } finally {
    fs.writeFileSync(gmpFile, savedGmp);
  }
  // Missing native-dependencies.json on disk must fail closed.
  const nativeDepsFile = path.join(resultsRootFresh, 'native-dependencies.json');
  const savedNativeDeps = fs.readFileSync(nativeDepsFile, 'utf8');
  fs.rmSync(nativeDepsFile);
  try {
    const bad = run(script, diskFixture);
    assert.notEqual(bad.status, 0, 'missing native-dependencies.json must fail');
    assert.match(bad.stderr, /missing on-disk native-dependencies\.json/);
  } finally {
    fs.writeFileSync(nativeDepsFile, savedNativeDeps);
  }
  // Coordinated tamper of report.native_dependencies + all 7 regex-redux C commands while on-disk native-dependencies.json stays intact must fail closed.
  const pcreTampered = structuredClone(diskFixture);
  pcreTampered.native_dependencies['libpcre2-8'].flags = ['-I/mock/pcre2/include', '-L/mock/pcre2/lib', '-O0'];
  const rrTampered = pcreTampered.benchmarks.find(b => b.benchmark === 'regex-redux');
  for (const s of rrTampered.languages.c.compilation.samples) {
    const idx = s.command.indexOf('-lpcre2-8');
    s.command[idx] = '-O0';
  }
  const badPcre = run(script, pcreTampered);
  assert.notEqual(badPcre.status, 0, 'coordinated PCRE2 drift from native-dependencies.json must fail');
  assert.match(badPcre.stderr, /disagrees with on-disk native-dependencies\.json/);
  // Tampered on-disk sample.json must fail closed.
  const cRunSampleFile = path.join(resultsRootFresh, workloads[0], 'sample-1', 'c', 'run', 'sample.json');
  const savedCRunSample = fs.readFileSync(cRunSampleFile, 'utf8');
  const badCRunSample = JSON.parse(savedCRunSample);
  badCRunSample.exit_code = 1;
  fs.writeFileSync(cRunSampleFile, JSON.stringify(badCRunSample));
  try {
    const bad = run(script, diskFixture);
    assert.notEqual(bad.status, 0, 'tampered on-disk sample.json must fail');
    assert.match(bad.stderr, /on-disk sample\.json diverges/);
  } finally {
    fs.writeFileSync(cRunSampleFile, savedCRunSample);
  }
  // Bad gate.json (backend mismatch or incomplete) must fail closed.
  const badGatePath = path.join(directory, 'bad-gate.json');
  fs.writeFileSync(badGatePath, JSON.stringify(makeGate('fresh-source-compile', {candidate_backend:'llvm'})));
  const badGateRun = run(script, diskFixture, [], ['--gate', badGatePath]);
  assert.notEqual(badGateRun.status, 0, 'bad gate.json must fail');
  assert.match(badGateRun.stderr, /gate\.candidate_backend must be mlf-ncg/);
  const incompleteGateRun = run(script, diskFixture, [], ['--gate', freshFailGate]);
  assert.notEqual(incompleteGateRun.status, 0, 'incomplete gate with passed report must fail');
  assert.match(incompleteGateRun.stderr, /gate\.complete must be true/);
  function checkFailure(entry, flags) {
    // Update pipeline.json and sample.json on disk to match diskFailed's mutated wall_seconds.
    const btSamples = diskFailed.benchmarks.find(b => b.benchmark === 'binary-trees').languages.mlf.compilation.samples;
    const snSamples = diskFailed.benchmarks.find(b => b.benchmark === 'spectral-norm').languages.mlf.runtime.samples;
    for (let i = 0; i < 7; i++) {
      fs.writeFileSync(
        path.join(resultsRootFresh, 'binary-trees', `sample-${i + 1}`, 'mlf', 'build', 'pipeline.json'),
        JSON.stringify(btSamples[i]) + '\n'
      );
      fs.writeFileSync(
        path.join(resultsRootFresh, 'spectral-norm', `sample-${i + 1}`, 'mlf', 'run', 'sample.json'),
        JSON.stringify(stripCmd(snSamples[i])) + '\n'
      );
    }
    const bad = run(entry, diskFailed, flags, ['--gate', freshFailGate]);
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
  fs.writeFileSync(path.join(directory, 'manifest.toml'), manifestToml);
  const archiveGatePath = path.join(directory, 'gate-archive.json');
  fs.writeFileSync(archiveGatePath, JSON.stringify(makeGate('precompiled-archive')));
  const diskArchive = structuredClone(prestartedArchiveFixture);
  materializeResultsTree(resultsRootArchive, diskArchive);
  const script = fs.realpathSync(verifier);
  function runArchive(report, clangArg = clangStandin) {
    fs.writeFileSync(path.join(resultsRootArchive, 'results.json'), JSON.stringify(report));
    const args = [script, '--gate', archiveGatePath, path.join('results-archive', 'results.json'), 'manifest.toml', candidateStandin, clangArg, backendDir];
    return spawnSync(process.execPath, args, {cwd:directory, encoding:'utf8'});
  }
  const ok = runArchive(diskArchive);
  assert.equal(ok.status, 0, ok.stderr);
  assert.equal(ok.stdout, 'Complete ten-workload benchmark gate passed (mlf-ncg, 7 samples, 3x compilation / 2x runtime).\n');
  const badClang = runArchive(diskArchive, runtimes.mlf);
  assert.notEqual(badClang.status, 0, 'mismatched inputs.clang must fail');
  assert.match(badClang.stderr, /C compilation must invoke real clang|inputs\.clang\.path mismatch/);
  const divergedOnDisk = structuredClone(archiveManifest);
  divergedOnDisk.header_dependencies[runtimes.mlf] = fingerprints[runtimes.mlf];
  divergedOnDisk.header_dependency_bindings.push([runtimes.mlf, runtimes.mlf, fingerprints[runtimes.mlf]]);
  const savedManifest = fs.readFileSync(archiveManifestPath, 'utf8');
  try {
    fs.writeFileSync(archiveManifestPath, canonicalJson(divergedOnDisk) + '\n');
    const divergedSha = shaBytes(fs.readFileSync(archiveManifestPath));
    const divergedReport = structuredClone(diskArchive);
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
