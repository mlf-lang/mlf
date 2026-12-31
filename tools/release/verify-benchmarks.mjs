// Fail closed on incomplete/filtered runs, weakened limits, stale inputs,
// missing measurement telemetry or an inconsistent native performance verdict.
import {execFileSync} from 'node:child_process';
import fs from 'node:fs';
import path from 'node:path';
import crypto from 'node:crypto';
import assert from 'node:assert/strict';
export const workloads = ['binary-trees','fannkuch-redux','fasta','k-nucleotide','mandelbrot','n-body','pidigits','regex-redux','reverse-complement','spectral-norm'].sort();
const hash = p => crypto.createHash('sha256').update(fs.readFileSync(p)).digest('hex');
const dimensions = ['compilation','runtime'];
const sameNames = (actual, expected) => assert.deepEqual([...actual].sort(), expected);
const finite = n => assert(Number.isFinite(n) && n >= 0, 'missing/invalid measurement');
const sha = h => assert(typeof h === 'string' && /^[0-9a-f]{64}$/.test(h), 'missing artifact digest');
const isPlainObject = v => v !== null && typeof v === 'object' && !Array.isArray(v);
const nonEmptyString = (v, msg) => assert(typeof v === 'string' && v.length > 0, msg);
const requiredRuntimeInputKeys = [
  'archiver',
  'cflags',
  'clang',
  'data_layout',
  'format',
  'gmp',
  'machine',
  'native_environment',
  'runtime_abi',
  'runtime_entry',
  'runtime_sources',
  'system',
  'target_triple',
];
function canonicalJson(value) {
  if (value === null || typeof value !== 'object') return JSON.stringify(value);
  if (Array.isArray(value)) return '[' + value.map(canonicalJson).join(',') + ']';
  const keys = Object.keys(value).sort();
  return '{' + keys.map(k => JSON.stringify(k) + ':' + canonicalJson(value[k])).join(',') + '}';
}
function verifyRuntimeInputs(report, runtimes) {
  assert.deepEqual(report.runtimes, runtimes, 'compiler/runtime pairing');
  assert.deepEqual(Object.keys(runtimes), ['mlf'], 'candidate runtime pairing');
  const runtimeSourceMap = {};
  for (const runtime of Object.values(runtimes)) {
    assert.equal(fs.realpathSync(runtime), runtime);
    const directory = path.dirname(runtime);
    for (const name of fs.readdirSync(directory).filter(name => /\.[ch]$/.test(name))) {
      const file = path.join(directory, name);
      const digest = hash(file);
      assert.equal(report.fingerprints[file], digest, `runtime input fingerprint: ${file}`);
      runtimeSourceMap[file] = digest;
    }
  }
  return runtimeSourceMap;
}
function verifyRuntimeMode(report, runtimeSourceMap, runtimes) {
  const mode = report.runtime_mode ?? 'fresh-source-compile';
  assert.ok(mode === 'fresh-source-compile' || mode === 'precompiled-archive', `invalid runtime_mode: ${mode}`);
  if (mode !== 'precompiled-archive') {
    assert.equal(report.runtime_libs, undefined, 'unexpected runtime_libs in fresh-source-compile mode');
    return {mode};
  }
  assert.equal(report.runtime_fallback_reason ?? '', '', 'unexpected fallback reason in precompiled-archive mode');
  if (isPlainObject(report.build_environment)) {
    assert.notEqual(report.build_environment.MLF_BENCH_FRESH_RUNTIME, '1',
      'MLF_BENCH_FRESH_RUNTIME=1 contradicts precompiled-archive mode');
  }
  const libs = report.runtime_libs;
  assert.ok(isPlainObject(libs), 'missing runtime_libs manifest');
  assert.equal(libs.format, 'MLF-RUNTIME-LIBS-2', 'runtime_libs format mismatch');
  assert.equal(libs.runtime_abi, 'mlf_require_runtime_v10_abi', 'runtime_libs runtime_abi mismatch');
  sha(libs.input_fingerprint);
  const inputs = libs.inputs;
  assert.ok(isPlainObject(inputs), 'missing runtime_libs inputs');
  for (const key of requiredRuntimeInputKeys) {
    assert.ok(Object.hasOwn(inputs, key), `missing runtime_libs.inputs.${key}`);
  }
  for (const key of Object.keys(inputs)) {
    assert.ok(requiredRuntimeInputKeys.includes(key), `unexpected runtime_libs.inputs.${key}`);
  }
  assert.equal(inputs.format, 'MLF-RUNTIME-LIBS-2', 'runtime_libs.inputs.format mismatch');
  assert.equal(inputs.runtime_abi, 'mlf_require_runtime_v10_abi', 'runtime_libs.inputs.runtime_abi mismatch');
  for (const toolKey of ['archiver', 'clang', 'runtime_entry']) {
    assert.ok(isPlainObject(inputs[toolKey]), `invalid runtime_libs.inputs.${toolKey}`);
    nonEmptyString(inputs[toolKey].path, `missing runtime_libs.inputs.${toolKey}.path`);
    sha(inputs[toolKey].sha256);
  }
  assert.equal(inputs.runtime_entry.path, runtimes.mlf, 'runtime_libs runtime_entry path mismatch');
  assert.equal(inputs.runtime_entry.sha256, runtimeSourceMap[runtimes.mlf], 'runtime_libs runtime_entry sha256 mismatch');
  assert.ok(Array.isArray(inputs.cflags) && inputs.cflags.length > 0 && inputs.cflags.every(x => typeof x === 'string' && x.length > 0),
    'invalid runtime_libs.inputs.cflags');
  for (const field of ['system', 'machine', 'target_triple', 'data_layout']) {
    nonEmptyString(inputs[field], `invalid runtime_libs.inputs.${field}`);
  }
  for (const field of ['gmp', 'native_environment']) {
    assert.ok(isPlainObject(inputs[field]), `invalid runtime_libs.inputs.${field}`);
  }
  assert.ok(Array.isArray(inputs.gmp.flags) && inputs.gmp.flags.every(x => typeof x === 'string' && x.length > 0),
    'invalid runtime_libs.inputs.gmp.flags');
  for (const sub of ['headers', 'libraries']) {
    assert.ok(isPlainObject(inputs.gmp[sub]), `invalid runtime_libs.inputs.gmp.${sub}`);
    for (const [, digest] of Object.entries(inputs.gmp[sub])) sha(digest);
  }
  const expectedFp = crypto.createHash('sha256').update(canonicalJson(inputs)).digest('hex');
  assert.equal(libs.input_fingerprint, expectedFp, 'runtime_libs input_fingerprint mismatch');
  assert.deepEqual(inputs.runtime_sources, runtimeSourceMap, 'runtime_libs runtime_sources mismatch');
  assert.ok(isPlainObject(libs.header_dependencies), 'missing runtime_libs header_dependencies');
  const headers = Object.entries(libs.header_dependencies);
  assert.ok(headers.length > 0, 'empty runtime_libs header_dependencies');
  for (const [, digest] of headers) sha(digest);
  assert.ok(Array.isArray(libs.header_dependency_bindings) && libs.header_dependency_bindings.length > 0,
    'missing runtime_libs header_dependency_bindings');
  const bindingMap = {};
  for (const entry of libs.header_dependency_bindings) {
    assert.ok(Array.isArray(entry) && entry.length === 3, 'invalid header_dependency_bindings entry');
    const [origPath, realPath, digest] = entry;
    nonEmptyString(origPath, 'invalid header binding origPath');
    nonEmptyString(realPath, 'invalid header binding realPath');
    sha(digest);
    assert.ok(!Object.hasOwn(bindingMap, origPath), `duplicate header binding: ${origPath}`);
    bindingMap[origPath] = digest;
  }
  assert.deepEqual(bindingMap, libs.header_dependencies, 'header_dependency_bindings disagrees with header_dependencies');
  const core = libs.core, sys = libs.sys;
  assert.ok(isPlainObject(core) && isPlainObject(sys), 'missing runtime_libs archive entries');
  assert.equal(path.basename(core.path ?? ''), 'libmlf_runtime_core.a', 'invalid core archive path');
  assert.equal(path.basename(sys.path ?? ''), 'libmlf_runtime_sys.a', 'invalid sys archive path');
  assert.equal(path.dirname(core.path), path.dirname(sys.path), 'runtime archive directory mismatch');
  sha(core.sha256);
  sha(sys.sha256);
  const manifestPath = path.join(path.dirname(core.path), 'runtime-libs.json');
  assert.equal(report.fingerprints[core.path], core.sha256, 'core archive fingerprint mismatch');
  assert.equal(report.fingerprints[sys.path], sys.sha256, 'sys archive fingerprint mismatch');
  sha(report.fingerprints[manifestPath]);
  return {mode, corePath: core.path, sysPath: sys.path, manifestPath, system: inputs.system};
}
function outputArg(command, expectedBase, label) {
  const index = command.indexOf('-o');
  assert.ok(index !== -1 && typeof command[index + 1] === 'string' && path.basename(command[index + 1]) === expectedBase, label);
  return command[index + 1];
}
function verifyRuntimeCompile(stage, source, object) {
  const command = stage.command;
  assert.ok(Array.isArray(command) && command.includes('-c'), 'missing runtime compile command');
  assert.deepEqual(command.filter(arg => arg.endsWith('.c')), [source], 'measured runtime source');
  return outputArg(command, object, 'runtime object output');
}
function resolveStreamingFlags(report, phases, sequences) {
  const env = isPlainObject(report.build_environment) ? report.build_environment : null;
  if (env && (Object.hasOwn(env, 'MLF_BENCH_STREAM_LLVM') || Object.hasOwn(env, 'MLF_BENCH_STREAM_LINK'))) {
    const isStreaming = env.MLF_BENCH_STREAM_LLVM === '1';
    const isStreamLink = env.MLF_BENCH_STREAM_LINK === '1';
    assert.ok(!isStreamLink || isStreaming, 'streaming link requires streaming LLVM');
    const expected = isStreamLink ? sequences.streamLink : isStreaming ? sequences.stream : sequences.plain;
    assert.deepEqual(phases, expected, 'compilation stage sequence mismatch');
    return {isStreaming, isStreamLink};
  }
  const matches = seq => phases.length === seq.length && phases.every((p, i) => p === seq[i]);
  if (matches(sequences.streamLink)) return {isStreaming: true, isStreamLink: true};
  if (matches(sequences.stream)) return {isStreaming: true, isStreamLink: false};
  if (matches(sequences.plain)) return {isStreaming: false, isStreamLink: false};
  assert.fail(`invalid compilation stage sequence: ${JSON.stringify(phases)}`);
}
function verifyFrontendAndLlvm(byPhase, isStreaming) {
  const llvmCmd = byPhase.llvm.command;
  assert.ok(Array.isArray(llvmCmd) && llvmCmd.includes('-c'), 'llvm stage missing -c');
  assert.ok(llvmCmd.every(arg => !arg.endsWith('.c')), 'unexpected C source in llvm stage command');
  const programObj = outputArg(llvmCmd, 'program.o', 'llvm stage missing program.o output');
  const sampleDir = path.dirname(programObj);
  const expectedIr = path.join(sampleDir, 'program.ll');
  assert.ok(llvmCmd.includes(expectedIr), 'llvm stage missing exact sample program.ll input');
  assert.equal(llvmCmd.includes('--mlf-stream-ir'), isStreaming, 'llvm streaming flag mismatch');
  const frontendCmd = byPhase.frontend.command;
  assert.ok(Array.isArray(frontendCmd) && (frontendCmd.includes('--emit-llvm-gc') || frontendCmd.includes('--interface')),
    'frontend command missing MLF emit flag');
  assert.ok(frontendCmd.every(arg => !arg.endsWith('.c')), 'unexpected C source in frontend command');
  if (isStreaming) {
    const expectedPipe = path.join(sampleDir, 'program.ll.pipe');
    assert.deepEqual(byPhase.setup.command, ['/usr/bin/mkfifo', expectedPipe], 'invalid streaming setup command');
    assert.ok(frontendCmd.includes('mlf-stream') && frontendCmd.includes(expectedPipe),
      'streaming frontend command missing exact sample pipe');
  }
  return {programObj, sampleDir};
}
function verifyArchiveCompilationStages(report, processes, runtimeInfo) {
  const phases = processes.map(stage => stage.phase);
  const {isStreaming, isStreamLink} = resolveStreamingFlags(report, phases, {
    plain: ['frontend', 'llvm', 'link'],
    stream: ['setup', 'frontend', 'llvm', 'link'],
    streamLink: ['setup', 'frontend', 'llvm', 'llvm-ready', 'link'],
  });
  const byPhase = Object.fromEntries(processes.map(stage => [stage.phase, stage]));
  const {programObj, sampleDir} = verifyFrontendAndLlvm(byPhase, isStreaming);
  if (isStreamLink) {
    assert.deepEqual(byPhase['llvm-ready'].command, ['/usr/bin/touch', path.join(sampleDir, 'program.o.ready')],
      'invalid archive llvm-ready command');
  }
  const linkCmd = byPhase.link.command;
  assert.ok(Array.isArray(linkCmd), 'archive link command missing');
  assert.equal(linkCmd.includes('--mlf-wait-objects'), isStreamLink, 'archive link streaming flag mismatch');
  const linkOutput = outputArg(linkCmd, 'pending-executable', 'archive link command missing executable output');
  assert.equal(linkOutput, path.join(sampleDir, 'pending-executable'), 'archive link output outside sample dir');
  assert.ok(linkCmd.includes(programObj), 'archive link command missing exact llvm program.o path');
  const forbiddenLinkFiles = new Set([
    'runtime.o',
    'runtime-supervisor.o',
    'mlf_runtime_core.o',
    'mlf_runtime_sys.o',
    'mlf_process_supervisor.o',
  ]);
  for (const arg of linkCmd) {
    assert.ok(!arg.endsWith('.c') && !forbiddenLinkFiles.has(path.basename(arg)),
      `unexpected runtime object/source in archive link command: ${arg}`);
  }
  const expectedArchiveSeq = runtimeInfo.system === 'Darwin'
    ? [runtimeInfo.corePath, runtimeInfo.sysPath]
    : [runtimeInfo.corePath, runtimeInfo.sysPath, runtimeInfo.corePath];
  const firstCore = linkCmd.indexOf(runtimeInfo.corePath);
  assert.ok(firstCore !== -1, 'link command missing verified precompiled runtime archives');
  assert.deepEqual(
    linkCmd.slice(firstCore, firstCore + expectedArchiveSeq.length),
    expectedArchiveSeq,
    'link command runtime archive order mismatch'
  );
  assert.equal(
    linkCmd.filter(arg => arg === runtimeInfo.corePath).length,
    expectedArchiveSeq.filter(arg => arg === runtimeInfo.corePath).length,
    'unexpected core archive count in link command'
  );
  assert.equal(
    linkCmd.filter(arg => arg === runtimeInfo.sysPath).length,
    1,
    'unexpected sys archive count in link command'
  );
}
function verifyFreshCompilationStages(report, processes, runtimes, language, artifacts) {
  const hasSupervisor = Object.hasOwn(artifacts, 'runtime-supervisor.o');
  const runtimePhases = hasSupervisor ? ['runtime', 'runtime-supervisor'] : ['runtime'];
  const readyPhases = hasSupervisor
    ? ['runtime-ready', 'runtime-supervisor-ready', 'llvm-ready']
    : ['runtime-ready', 'llvm-ready'];
  const phases = processes.map(stage => stage.phase);
  const {isStreaming, isStreamLink} = resolveStreamingFlags(report, phases, {
    plain: ['frontend', ...runtimePhases, 'llvm', 'link'],
    stream: ['setup', 'frontend', ...runtimePhases, 'llvm', 'link'],
    streamLink: ['setup', 'frontend', ...runtimePhases, 'llvm', ...readyPhases, 'link'],
  });
  const byPhase = Object.fromEntries(processes.map(stage => [stage.phase, stage]));
  const {programObj, sampleDir} = verifyFrontendAndLlvm(byPhase, isStreaming);
  const runtimeObj = verifyRuntimeCompile(byPhase.runtime, runtimes[language], 'runtime.o');
  assert.equal(runtimeObj, path.join(sampleDir, 'runtime.o'), 'fresh runtime.o outside sample dir');
  let supervisorObj = null;
  if (hasSupervisor) {
    const source = path.join(path.dirname(runtimes[language]), 'mlf_process_supervisor.c');
    sha(report.fingerprints[source]);
    sha(artifacts['runtime-supervisor.o']);
    supervisorObj = verifyRuntimeCompile(byPhase['runtime-supervisor'], source, 'runtime-supervisor.o');
    assert.equal(supervisorObj, path.join(sampleDir, 'runtime-supervisor.o'), 'fresh runtime-supervisor.o outside sample dir');
  }
  if (isStreamLink) {
    assert.deepEqual(byPhase['runtime-ready'].command, ['/usr/bin/touch', path.join(sampleDir, 'runtime.o.ready')],
      'invalid fresh runtime-ready command');
    if (hasSupervisor) {
      assert.deepEqual(byPhase['runtime-supervisor-ready'].command,
        ['/usr/bin/touch', path.join(sampleDir, 'runtime-supervisor.o.ready')],
        'invalid fresh runtime-supervisor-ready command');
    }
    assert.deepEqual(byPhase['llvm-ready'].command, ['/usr/bin/touch', path.join(sampleDir, 'program.o.ready')],
      'invalid fresh llvm-ready command');
  }
  for (const stage of processes) {
    if (Array.isArray(stage.command)) {
      for (const arg of stage.command) {
        const base = path.basename(arg);
        assert.ok(base !== 'libmlf_runtime_core.a' && base !== 'libmlf_runtime_sys.a',
          `unexpected precompiled archive in fresh-source-compile mode: ${arg}`);
      }
    }
  }
  const linkCmd = byPhase.link.command;
  assert.ok(Array.isArray(linkCmd), 'fresh link command missing');
  assert.equal(linkCmd.includes('--mlf-wait-objects'), isStreamLink, 'fresh link streaming flag mismatch');
  const linkOutput = outputArg(linkCmd, 'pending-executable', 'fresh link command missing executable output');
  assert.equal(linkOutput, path.join(sampleDir, 'pending-executable'), 'fresh link output outside sample dir');
  assert.ok(linkCmd.includes(programObj), 'fresh link command missing exact llvm program.o path');
  assert.ok(linkCmd.includes(runtimeObj), 'fresh link command missing exact runtime.o path');
  if (supervisorObj !== null) {
    assert.ok(linkCmd.includes(supervisorObj), 'fresh link command missing exact runtime-supervisor.o path');
  }
}
class PerformanceLimitError extends Error {}
export function verify(report, manifest, runtimes) {
  const runtimeSourceMap = verifyRuntimeInputs(report, runtimes);
  const runtimeInfo = verifyRuntimeMode(report, runtimeSourceMap, runtimes);
  assert.equal(report.implementation, 'MLF');
  assert.equal(report.runs, 7);
  assert.deepEqual(report.limits, {compilation:3,runtime:2});
  sameNames(manifest.workloads.map(w => w.name), workloads);
  sameNames(report.workload_selection, workloads);
  sameNames(report.benchmarks.map(w => w.benchmark), workloads);
  assert(Array.isArray(report.performance_checks), 'missing performance checks');
  assert.equal(report.performance_checks.length, workloads.length * dimensions.length, 'invalid performance check count');
  const failures = [];
  for (const row of report.benchmarks) {
    assert.equal(row.input, manifest.workloads.find(w => w.name === row.benchmark).default_input);
    sha(row.stdin_sha256);
    sameNames(Object.keys(row.languages), ['c','mlf']);
    assert.equal(row.binary_samples.length, 7);
    for (const binary of row.binary_samples) for (const language of ['c','mlf']) {
      sha(binary[language].binary_sha256);
      if (language !== 'c') {
        const required = runtimeInfo.mode === 'precompiled-archive'
          ? ['program.ll','program.o']
          : ['program.ll','runtime.o','program.o'];
        for (const file of required) sha(binary[language].artifacts_sha256[file]);
        if (runtimeInfo.mode === 'precompiled-archive') {
          assert.ok(!Object.hasOwn(binary[language].artifacts_sha256, 'runtime.o'), 'unexpected runtime.o in precompiled-archive mode');
          assert.ok(!Object.hasOwn(binary[language].artifacts_sha256, 'runtime-supervisor.o'), 'unexpected runtime-supervisor.o in precompiled-archive mode');
        }
      }
    }
    for (const language of ['c','mlf']) for (const dimension of dimensions) {
      const summary = row.languages[language][dimension];
      assert.equal(summary.samples.length, 7);
      const times = [];
      for (const [index, sample] of summary.samples.entries()) {
        finite(sample.wall_seconds); finite(sample.cpu_seconds);
        assert(sample.wall_seconds > 0);
        times.push(sample.wall_seconds);
        const processes = sample.stages ?? [sample];
        assert(processes.length > 0);
        if (language !== 'c' && dimension === 'compilation') {
          if (runtimeInfo.mode === 'precompiled-archive') {
            verifyArchiveCompilationStages(report, processes, runtimeInfo);
          } else {
            const artifacts = row.binary_samples[index][language].artifacts_sha256;
            verifyFreshCompilationStages(report, processes, runtimes, language, artifacts);
          }
        }
        for (const process of processes) {
          finite(process.wall_seconds); finite(process.cpu_seconds); finite(process.peak_rss_bytes);
          assert(process.peak_rss_bytes > 0);
          assert.equal(process.exit_code, 0);
          assert(!process.timed_out && !process.interrupted && !process.termination_signal);
        }
      }
      times.sort((a,b) => a-b);
      assert.equal(summary.median_wall_seconds, times[3]);
      assert.equal(summary.min_wall_seconds, times[0]);
      assert.equal(summary.max_wall_seconds, times[6]);
      finite(summary.median_absolute_deviation_seconds);
    }
    for (const dimension of dimensions) {
      const id = `${row.benchmark}/${dimension}`;
      const checks = report.performance_checks.filter(c => c?.benchmark === row.benchmark && c.dimension === dimension);
      assert.equal(checks.length, 1, `expected one performance check for ${id}`);
      const check = checks[0], limit = dimension === 'compilation' ? 3 : 2;
      const ratio = row.languages.mlf[dimension].median_wall_seconds / row.languages.c[dimension].median_wall_seconds;
      assert.equal(check.maximum_ratio, limit, `invalid performance limit for ${id}`);
      assert.equal(typeof check.passed, 'boolean', `invalid performance verdict for ${id}`);
      finite(check.mlf_over_c);
      assert(Math.abs(check.mlf_over_c - ratio) < 1e-6, `inconsistent performance ratio for ${id}`);
      // A native failure can round to the limit. Never infer its verdict from the displayed ratio.
      if (check.passed) {
        assert(check.mlf_over_c <= limit && ratio <= limit, `inconsistent performance verdict for ${id}`);
      } else {
        failures.push(`  ${id} passed=${check.passed} mlf_over_c=${check.mlf_over_c} maximum_ratio=${check.maximum_ratio}`);
      }
    }
  }
  assert.equal(report.status, failures.length ? 'failed' : 'passed', 'status disagrees with performance checks');
  if (failures.length) {
    const summary = `MLF/C performance checks failed (${failures.length}/${report.performance_checks.length})`;
    throw new PerformanceLimitError([summary, ...failures].join('\n'));
  }
}
function main() {
  const [reportFile, manifestFile, candidate, clang, ...configs] = process.argv.slice(2);
  const report = JSON.parse(fs.readFileSync(reportFile));
  const runtimes = {
    mlf: fs.realpathSync('runtime/mlf_runtime.c'),
  };
  const manifest = execFileSync('python3', ['-c', 'import json, sys, tomllib; json.dump(tomllib.load(sys.stdin.buffer), sys.stdout)'], {
    input: fs.readFileSync(manifestFile), encoding: 'utf8',
  });
  verify(report, JSON.parse(manifest), runtimes);
  for (const file of [candidate, clang]) assert.equal(report.fingerprints[fs.realpathSync(file)], hash(file));
  for (const [file, digest] of Object.entries(report.fingerprints)) assert.equal(hash(file), digest, `changed benchmark input: ${file}`);
  if (report.runtime_mode === 'precompiled-archive') {
    const realClang = fs.realpathSync(clang);
    assert.equal(report.runtime_libs.inputs.clang.path, realClang, 'runtime_libs.inputs.clang.path mismatch');
    assert.equal(report.runtime_libs.inputs.clang.sha256, hash(clang), 'runtime_libs.inputs.clang.sha256 mismatch');
    const manifestPath = path.join(path.dirname(report.runtime_libs.core.path), 'runtime-libs.json');
    assert.equal(hash(manifestPath), report.fingerprints[manifestPath], 'on-disk runtime-libs.json digest mismatch');
    const onDiskManifest = JSON.parse(fs.readFileSync(manifestPath, 'utf8'));
    assert.equal(canonicalJson(onDiskManifest), canonicalJson(report.runtime_libs),
      'on-disk runtime-libs.json diverges from report.runtime_libs');
    assert.equal(hash(report.runtime_libs.core.path), report.runtime_libs.core.sha256, 'on-disk core archive mismatch');
    assert.equal(hash(report.runtime_libs.sys.path), report.runtime_libs.sys.sha256, 'on-disk sys archive mismatch');
    for (const [origPath, realPath, digest] of report.runtime_libs.header_dependency_bindings) {
      assert.equal(fs.realpathSync(origPath), realPath, `changed runtime header dependency target: ${origPath}`);
      assert.equal(hash(origPath), digest, `changed runtime header dependency: ${origPath}`);
    }
  }
  for (const directory of configs) {
    const file = path.join(directory, path.basename(directory) === 'backend' ? 'toolchain.json' : 'build.json');
    for (const [input, digest] of Object.entries(JSON.parse(fs.readFileSync(file)).sha256)) assert.equal(hash(input), digest, `changed backend input: ${input}`);
  }
  console.log('Complete ten-workload benchmark gate passed (7 samples, 3x compilation / 2x runtime).');
}
function isMain() {
  if (import.meta.main !== undefined) return import.meta.main;
  // Older Node exposes the evaluated source as _eval for both eval and print.
  // In those modes argv[1] is user input, even when it names this script.
  const entry = process.argv[1];
  if (!entry || entry === '-' || process._eval !== undefined || !fs.existsSync(entry)) return false;
  return fs.realpathSync(entry) === fs.realpathSync(new URL(import.meta.url));
}
if (isMain()) {
  try {
    main();
  } catch (error) {
    if (!(error instanceof PerformanceLimitError)) throw error;
    console.error(error.message);
    process.exitCode = 1;
  }
}
