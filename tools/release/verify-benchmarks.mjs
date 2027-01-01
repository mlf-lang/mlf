// Fail closed on incomplete/filtered runs, weakened limits, stale inputs,
// non-mlf-ncg execution, forged commands/trees, missing telemetry or an
// inconsistent native performance verdict.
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
function parsePkgConfigFlags(text) {
  const out = [];
  let quote = 0;
  let escaped = false;
  let word = '';
  for (let i = 0; i < text.length; i++) {
    const ch = text[i];
    const code = text.charCodeAt(i);
    if (escaped) {
      word += ch;
      escaped = false;
    } else if (code === 92 && quote !== 39) {
      escaped = true;
    } else if (quote !== 0) {
      if (code === quote) quote = 0;
      else word += ch;
    } else if (code === 34 || code === 39) {
      quote = code;
    } else if (code === 32 || code === 9 || code === 10 || code === 13) {
      if (word.length > 0) {
        out.push(word);
        word = '';
      }
    } else {
      word += ch;
    }
  }
  assert.ok(quote === 0 && !escaped, 'invalid pkg-config quoting in gmp.flags');
  if (word.length > 0) out.push(word);
  return out;
}
function stripCommand(sample) {
  const copy = {};
  for (const [k, v] of Object.entries(sample)) {
    if (k !== 'command') copy[k] = v;
  }
  return copy;
}
function resolveExpectedPath(repoRoot, relPath) {
  const joined = path.resolve(repoRoot, relPath);
  return fs.existsSync(joined) ? fs.realpathSync(joined) : joined;
}
function assertPathMatch(actual, relPath, repoRoot, label) {
  nonEmptyString(actual, label);
  if (repoRoot) {
    assert.equal(actual, resolveExpectedPath(repoRoot, relPath), label);
  } else {
    assert.ok(actual === relPath || actual.endsWith('/' + relPath) || actual.endsWith(path.sep + relPath), label);
  }
}
function assertSampleBuildDir(actualDir, workloadName, sampleIndex, language, resultsRoot, label) {
  const expectedRel = path.join(workloadName, `sample-${sampleIndex + 1}`, language, 'build');
  if (resultsRoot) {
    assert.equal(actualDir, path.join(resultsRoot, expectedRel), `${label}: build dir outside verified results root`);
  } else {
    const matches = actualDir === expectedRel || actualDir.endsWith(path.sep + expectedRel);
    assert.ok(matches, `${label}: expected suffix ${expectedRel}, got ${actualDir}`);
  }
}
function expectedTargetForHost(system, machine) {
  if (system === 'Darwin' && machine === 'arm64') return null;
  if (system === 'Linux' && machine === 'x86_64') return 'x86_64-unknown-linux-gnu';
  if (system === 'Linux' && (machine === 'aarch64' || machine === 'arm64')) return 'aarch64-unknown-linux-gnu';
  assert.fail(`unsupported mlf-ncg host: ${system}:${machine}`);
}
function verifyHostAndTarget(report, runtimeInfo) {
  assert.ok(isPlainObject(report.host), 'missing report.host metadata');
  const system = report.host.system;
  const machine = report.host.machine;
  nonEmptyString(system, 'missing report.host.system');
  nonEmptyString(machine, 'missing report.host.machine');
  if (runtimeInfo.mode === 'precompiled-archive') {
    assert.equal(system, runtimeInfo.system, 'report.host.system disagrees with runtime_libs.inputs.system');
    assert.equal(machine, runtimeInfo.machine, 'report.host.machine disagrees with runtime_libs.inputs.machine');
  }
  const expectedTarget = expectedTargetForHost(system, machine);
  return {system, machine, expectedTarget};
}
function verifyBackendCredentials(report, options) {
  assert.equal(report.workload_backend, 'mlf-ncg', 'results.workload_backend must be mlf-ncg');
  if (report.requested_workload_backend !== undefined) {
    assert.ok(
      report.requested_workload_backend === '' || report.requested_workload_backend === 'mlf-ncg',
      `invalid requested_workload_backend: ${JSON.stringify(report.requested_workload_backend)}`
    );
  }
  assert.equal(report.mode, undefined, 'check-only report cannot satisfy measured benchmark gate');
  assert.equal(report.performance_checked, undefined, 'unexpected performance_checked field in measured report');
  if (report.profile !== undefined) {
    assert.equal(report.profile, 'compact-gc', `inconsistent profile field: ${JSON.stringify(report.profile)}`);
  }
  assert.ok(isPlainObject(report.build_environment), 'missing build_environment');
  const env = report.build_environment;
  assert.equal(
    env.MLF_BENCH_WORKLOAD_BACKEND,
    'mlf-ncg',
    'build_environment.MLF_BENCH_WORKLOAD_BACKEND must be mlf-ncg'
  );
  const streamLlvm = env.MLF_BENCH_STREAM_LLVM;
  assert.ok(
    streamLlvm === undefined || streamLlvm === '',
    `MLF_BENCH_STREAM_LLVM must be empty/unset under mlf-ncg, got ${JSON.stringify(streamLlvm)}`
  );
  const streamLink = env.MLF_BENCH_STREAM_LINK;
  assert.ok(
    streamLink === undefined || streamLink === '' || streamLink === '1',
    `invalid MLF_BENCH_STREAM_LINK value: ${JSON.stringify(streamLink)}`
  );
  const splitRuntime = env.MLF_BENCH_SPLIT_RUNTIME;
  assert.ok(
    splitRuntime === undefined || splitRuntime === '' || splitRuntime === '1',
    `invalid MLF_BENCH_SPLIT_RUNTIME value: ${JSON.stringify(splitRuntime)}`
  );
  const freshRuntime = env.MLF_BENCH_FRESH_RUNTIME;
  assert.ok(
    freshRuntime === undefined || freshRuntime === '' || freshRuntime === '1',
    `invalid MLF_BENCH_FRESH_RUNTIME value: ${JSON.stringify(freshRuntime)}`
  );
  for (const diagVar of ['MLF_NCG_PROFILE', 'MLF_GC_STATS', 'MLF_GC_VERIFY']) {
    const val = env[diagVar];
    assert.ok(
      val === undefined || val === '',
      `diagnostic override build_environment.${diagVar} must be empty/unset, got ${JSON.stringify(val)}`
    );
  }
  if (options.gate !== undefined) {
    assert.ok(isPlainObject(options.gate), 'invalid gate report');
    assert.equal(options.gate.candidate_backend, 'mlf-ncg', 'gate.candidate_backend must be mlf-ncg');
    assert.equal(options.gate.workload_backend, 'mlf-ncg', 'gate.workload_backend must be mlf-ncg');
  }
}
function verifyGateConsistency(report, runtimeInfo, gate) {
  if (gate === undefined) return;
  assert.equal(gate.runtime_mode, runtimeInfo.mode, 'gate.runtime_mode disagrees with report.runtime_mode');
  assert.equal(gate.workloads, 10, 'gate.workloads must be 10');
  assert.equal(gate.runs, 7, 'gate.runs must be 7');
  assert.deepEqual(gate.limits, {compilation: 3, runtime: 2}, 'gate.limits must be {compilation:3,runtime:2}');
  if (report.status === 'passed') {
    assert.equal(gate.complete, true, 'gate.complete must be true for passed report');
    assert.equal(gate.status, 'passed', 'gate.status must be passed for passed report');
    assert.ok(
      gate.exit_code === undefined || gate.exit_code === 0,
      `gate.exit_code must be unset or 0 for passed report, got ${JSON.stringify(gate.exit_code)}`
    );
  } else if (report.status === 'failed') {
    assert.equal(gate.complete, false, 'gate.complete must be false for failed report');
    assert.equal(gate.status, 'failed', 'gate.status must be failed for failed report');
    if (gate.exit_code !== undefined) {
      assert.ok(
        Number.isInteger(gate.exit_code) && gate.exit_code !== 0,
        `gate.exit_code must be non-zero integer for failed report, got ${JSON.stringify(gate.exit_code)}`
      );
    }
  }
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
  const env = report.build_environment;
  if (mode !== 'precompiled-archive') {
    assert.equal(report.runtime_libs, undefined, 'unexpected runtime_libs in fresh-source-compile mode');
    if (env.MLF_BENCH_FRESH_RUNTIME === '1' && report.runtime_fallback_reason !== undefined) {
      assert.equal(report.runtime_fallback_reason, 'MLF_BENCH_FRESH_RUNTIME=1', 'fresh fallback reason mismatch');
    }
    return {mode};
  }
  assert.equal(report.runtime_fallback_reason ?? '', '', 'unexpected fallback reason in precompiled-archive mode');
  assert.notEqual(env.MLF_BENCH_FRESH_RUNTIME, '1',
    'MLF_BENCH_FRESH_RUNTIME=1 contradicts precompiled-archive mode');
  assert.notEqual(env.MLF_BENCH_SPLIT_RUNTIME, '1',
    'MLF_BENCH_SPLIT_RUNTIME=1 contradicts precompiled-archive mode');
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
  nonEmptyString(env.MLF_BENCH_RUNTIME_LIBS, 'missing build_environment.MLF_BENCH_RUNTIME_LIBS in precompiled-archive mode');
  const envDir = fs.existsSync(env.MLF_BENCH_RUNTIME_LIBS)
    ? fs.realpathSync(env.MLF_BENCH_RUNTIME_LIBS)
    : env.MLF_BENCH_RUNTIME_LIBS;
  assert.equal(path.dirname(core.path), envDir, 'MLF_BENCH_RUNTIME_LIBS disagrees with runtime_libs archive directory');
  return {
    mode,
    corePath: core.path,
    sysPath: sys.path,
    manifestPath,
    system: inputs.system,
    machine: inputs.machine,
    gmpFlags: inputs.gmp.flags,
  };
}
function verifyFlagMetadata(report, manifest, runtimeInfo, options) {
  assert.ok(
    Array.isArray(report.gmp_flags) && report.gmp_flags.length > 0 &&
      report.gmp_flags.every(x => typeof x === 'string' && x.length > 0 && !x.startsWith('-O') && !x.startsWith('-g')),
    'missing or invalid report.gmp_flags'
  );
  assert.ok(
    report.gmp_flags.some(x => x === '-lgmp' || path.basename(x).startsWith('libgmp.')),
    'report.gmp_flags missing libgmp link flag'
  );
  if (runtimeInfo.mode === 'precompiled-archive') {
    assert.deepEqual(report.gmp_flags, runtimeInfo.gmpFlags, 'report.gmp_flags disagrees with runtime_libs.inputs.gmp.flags');
  }
  assert.ok(isPlainObject(report.native_dependencies), 'missing report.native_dependencies');
  if (options.verifyOnDisk) {
    const nativeDepsPath = path.join(options.resultsRoot, 'native-dependencies.json');
    assert.ok(
      fs.existsSync(nativeDepsPath) && fs.statSync(nativeDepsPath).isFile(),
      `missing on-disk native-dependencies.json: ${nativeDepsPath}`
    );
    const onDiskNativeDeps = JSON.parse(fs.readFileSync(nativeDepsPath, 'utf8'));
    assert.deepEqual(
      report.native_dependencies,
      onDiskNativeDeps,
      'report.native_dependencies disagrees with on-disk native-dependencies.json'
    );
  }
  for (const w of manifest.workloads) {
    const pkgConfig = w.pkg_config ?? {};
    const versions = w.pkg_config_versions ?? {};
    for (const lang of ['c', 'mlf']) {
      for (const name of pkgConfig[lang] ?? []) {
        const dep = report.native_dependencies[name];
        assert.ok(isPlainObject(dep), `missing native_dependencies.${name}`);
        assert.ok(
          Array.isArray(dep.flags) &&
            dep.flags.length > 0 &&
            dep.flags.every(x => typeof x === 'string' && x.length > 0 && !x.startsWith('-O') && !x.startsWith('-g')),
          `missing or invalid native_dependencies.${name}.flags`
        );
        if (name === 'libpcre2-8') {
          assert.ok(
            dep.flags.some(x => x === '-lpcre2-8' || path.basename(x).startsWith('libpcre2-8.')),
            'native_dependencies.libpcre2-8.flags missing -lpcre2-8'
          );
        }
        if (versions[name] !== undefined) {
          assert.equal(dep.version, versions[name], `native_dependencies.${name}.version pin mismatch`);
        }
      }
    }
  }
}
function packageFlagsFor(report, workloadManifest, language) {
  const names = workloadManifest.pkg_config?.[language] ?? [];
  const out = [];
  for (const name of names) {
    out.push(...report.native_dependencies[name].flags);
  }
  return out;
}
function resolveExpectedMlfTool(report, options) {
  const envTool = report.build_environment.MLF_BENCH_MLF_CLANG ?? '';
  if (options.backendDir) {
    const expectedBackendTool = fs.realpathSync(path.join(options.backendDir, 'clang-mlf'));
    assert.equal(envTool, expectedBackendTool, 'MLF_BENCH_MLF_CLANG disagrees with configured backend/clang-mlf');
    return expectedBackendTool;
  }
  if (envTool.length > 0) return envTool;
  return options.clang ?? null;
}
function resolveNcgLinkMode(report, phases, sequences) {
  const env = report.build_environment;
  const isStreamLink = env.MLF_BENCH_STREAM_LINK === '1';
  const expected = isStreamLink ? sequences.streamLink : sequences.plain;
  assert.deepEqual(phases, expected, 'compilation stage sequence mismatch');
  return {isStreamLink};
}
function verifyStageTimings(sample, processes) {
  for (const stage of processes) {
    finite(stage.started_seconds);
    finite(stage.finished_seconds);
    assert.ok(
      stage.finished_seconds >= stage.started_seconds,
      `stage ${stage.phase} finished before it started`
    );
    assert.ok(
      sample.wall_seconds >= stage.finished_seconds,
      `compilation wall_seconds (${sample.wall_seconds}) smaller than stage ${stage.phase} finished_seconds (${stage.finished_seconds})`
    );
  }
}
function verifyReadyStage(byPhase, readyPhase, producerPhase, expectedReadyPath) {
  const readyStage = byPhase[readyPhase];
  const producerStage = byPhase[producerPhase];
  const linkStage = byPhase.link;
  assert.deepEqual(
    readyStage.command,
    ['/usr/bin/touch', expectedReadyPath],
    `invalid ${readyPhase} command`
  );
  assert.ok(
    readyStage.started_seconds >= producerStage.finished_seconds,
    `${readyPhase} started before ${producerPhase} finished`
  );
  assert.ok(
    linkStage.finished_seconds >= readyStage.started_seconds,
    `link finished before ${readyPhase} started`
  );
  assert.ok(
    linkStage.started_seconds <= readyStage.started_seconds,
    `prestarted link started after ${readyPhase} (serial degeneration)`
  );
}
function verifyPlainLinkOrdering(byPhase, producerPhases) {
  const linkStage = byPhase.link;
  for (const producer of producerPhases) {
    assert.ok(
      linkStage.started_seconds >= byPhase[producer].finished_seconds,
      `plain link started before ${producer} finished`
    );
    assert.ok(
      linkStage.finished_seconds >= byPhase[producer].finished_seconds,
      `link finished before ${producer} finished`
    );
  }
}
function verifyNcgFrontend(byPhase, workloadManifest, sampleIndex, options, hostInfo, seenMlfSampleDirs, seenCandidateRef) {
  const frontendCmd = byPhase.frontend.command;
  assert.ok(Array.isArray(frontendCmd) && frontendCmd.length >= 5, 'mlf-ncg frontend command missing');
  for (const arg of frontendCmd) {
    nonEmptyString(arg, 'empty argument in mlf-ncg frontend command');
    assert.ok(
      arg !== '--emit-llvm-gc' &&
        arg !== '--emit-llvm' &&
        arg !== '--interface' &&
        arg !== '--mlf-stream-ir' &&
        arg !== 'mlf-stream' &&
        !arg.endsWith('.ll') &&
        !arg.endsWith('.ll.pipe') &&
        !arg.endsWith('.c'),
      `forbidden legacy/C argument in mlf-ncg frontend command: ${arg}`
    );
  }
  if (options.candidate) {
    assert.equal(frontendCmd[0], options.candidate, 'mlf frontend candidate path mismatch');
  } else if (seenCandidateRef.value === null) {
    seenCandidateRef.value = frontendCmd[0];
  } else {
    assert.equal(frontendCmd[0], seenCandidateRef.value, 'inconsistent mlf frontend candidate across samples');
  }
  const expectedIncludes = workloadManifest.mlf_include_dirs ?? [];
  let pos = 1;
  for (const inc of expectedIncludes) {
    assert.equal(frontendCmd[pos], '-i', `mlf frontend missing -i for ${workloadManifest.name}`);
    assertPathMatch(
      frontendCmd[pos + 1],
      inc,
      options.repoRoot,
      `mlf frontend include path mismatch for ${workloadManifest.name}`
    );
    pos += 2;
  }
  assert.equal(frontendCmd[pos], '--emit-object', 'mlf frontend missing --emit-object');
  assert.equal(frontendCmd[pos + 1], '--object', 'mlf frontend missing --object');
  const programObj = frontendCmd[pos + 2];
  assert.equal(path.basename(programObj ?? ''), 'program.o', 'mlf frontend --object must target program.o');
  const sampleDir = path.dirname(programObj);
  assertSampleBuildDir(sampleDir, workloadManifest.name, sampleIndex, 'mlf', options.resultsRoot, 'mlf sample build dir');
  assert.ok(!seenMlfSampleDirs.has(sampleDir), `duplicate mlf sample build directory: ${sampleDir}`);
  seenMlfSampleDirs.add(sampleDir);
  pos += 3;
  if (hostInfo.expectedTarget === null) {
    assert.notEqual(frontendCmd[pos], '--target', 'unexpected --target override on Darwin arm64');
  } else {
    assert.equal(frontendCmd[pos], '--target', `missing required --target for ${hostInfo.system}:${hostInfo.machine}`);
    assert.equal(frontendCmd[pos + 1], hostInfo.expectedTarget, `mlf-ncg --target mismatch for ${hostInfo.system}:${hostInfo.machine}`);
    pos += 2;
  }
  assert.equal(frontendCmd.length, pos + 1, 'unexpected extra arguments in mlf frontend command');
  const mlfSourceRel = workloadManifest.sources?.mlf;
  nonEmptyString(mlfSourceRel, `manifest missing sources.mlf for ${workloadManifest.name}`);
  assertPathMatch(
    frontendCmd[pos],
    mlfSourceRel,
    options.repoRoot,
    `mlf frontend source mismatch for ${workloadManifest.name}`
  );
  return {programObj, sampleDir};
}
function verifyToolArg(actualTool, expectedTool, seenToolRef, label) {
  nonEmptyString(actualTool, label);
  if (expectedTool !== null) {
    assert.equal(actualTool, expectedTool, label);
  } else if (seenToolRef.value === null) {
    seenToolRef.value = actualTool;
  } else {
    assert.equal(actualTool, seenToolRef.value, label);
  }
}
function verifyCCompilationCommand(report, sample, workloadManifest, sampleIndex, options, seenCSampleDirs, seenCClangRef) {
  const cmd = sample.command;
  assert.ok(Array.isArray(cmd) && cmd.length >= 5, 'missing C compilation command');
  nonEmptyString(cmd[0], 'missing C compiler executable');
  assert.notEqual(path.basename(cmd[0]), 'clang-mlf', 'C compilation must not use clang-mlf');
  verifyToolArg(cmd[0], options.clang ?? null, seenCClangRef, 'C compilation must invoke real clang');
  const expectedFlags = workloadManifest.flags?.c;
  assert.ok(Array.isArray(expectedFlags) && expectedFlags.length > 0, `manifest missing flags.c for ${workloadManifest.name}`);
  assert.deepEqual(
    cmd.slice(1, 1 + expectedFlags.length),
    expectedFlags,
    `C compilation flags mismatch for ${workloadManifest.name}`
  );
  const sourcePos = 1 + expectedFlags.length;
  const cSourceRel = workloadManifest.sources?.c;
  nonEmptyString(cSourceRel, `manifest missing sources.c for ${workloadManifest.name}`);
  assertPathMatch(
    cmd[sourcePos],
    cSourceRel,
    options.repoRoot,
    `C compilation source mismatch for ${workloadManifest.name}`
  );
  const expectedGmp = (workloadManifest.gmp_languages ?? []).includes('c') ? report.gmp_flags : [];
  const expectedPkg = packageFlagsFor(report, workloadManifest, 'c');
  const expectedMiddle = [...expectedGmp, ...expectedPkg];
  assert.deepEqual(
    cmd.slice(sourcePos + 1, cmd.length - 3),
    expectedMiddle,
    `C compilation library/extra flags mismatch for ${workloadManifest.name}`
  );
  assert.equal(cmd[cmd.length - 3], '-lm', 'C compilation missing trailing -lm');
  assert.equal(cmd[cmd.length - 2], '-o', 'C compilation missing trailing -o');
  const cOutput = cmd[cmd.length - 1];
  assert.equal(path.basename(cOutput ?? ''), 'program', 'C compilation output must be program');
  const cSampleDir = path.dirname(cOutput);
  assertSampleBuildDir(cSampleDir, workloadManifest.name, sampleIndex, 'c', options.resultsRoot, 'C sample build dir');
  assert.ok(!seenCSampleDirs.has(cSampleDir), `duplicate C sample build directory: ${cSampleDir}`);
  seenCSampleDirs.add(cSampleDir);
  return {cSampleDir, cBinary: cOutput};
}
function verifyRuntimeCommand(sample, workloadManifest, language, expectedBinary) {
  const cmd = sample.command;
  assert.ok(Array.isArray(cmd) && cmd.length >= 1, `missing ${language} runtime command`);
  const expected = language === 'c' && workloadManifest.input_kind !== 'fasta'
    ? [expectedBinary, String(workloadManifest.default_input)]
    : [expectedBinary];
  assert.deepEqual(cmd, expected, `${language} runtime command mismatch for ${workloadManifest.name}`);
}
function verifyNoLlvmStageArgs(processes) {
  for (const stage of processes) {
    assert.ok(
      stage.phase !== 'llvm' && stage.phase !== 'setup' && stage.phase !== 'llvm-ready',
      `forbidden legacy LLVM phase under mlf-ncg: ${stage.phase}`
    );
    if (Array.isArray(stage.command)) {
      for (const arg of stage.command) {
        assert.ok(
          arg !== '--emit-llvm-gc' &&
            arg !== '--mlf-stream-ir' &&
            arg !== '/usr/bin/mkfifo' &&
            !String(arg).endsWith('.ll') &&
            !String(arg).endsWith('.ll.pipe'),
          `forbidden LLVM artifact/flag in stage ${stage.phase}: ${arg}`
        );
      }
    }
  }
}
function verifyPipelineTopLevel(sample) {
  assert.equal(sample.exit_code, 0, 'compilation pipeline exit_code must be 0');
  assert.equal(sample.remaining_children, 0, 'compilation pipeline left remaining_children > 0');
  assert.ok(!sample.timed_out && !sample.interrupted && !sample.termination_signal, 'compilation pipeline abnormal termination');
}
function verifyArchiveCompilationStages(
  report,
  sample,
  processes,
  runtimeInfo,
  hostInfo,
  workloadManifest,
  sampleIndex,
  options,
  expectedMlfTool,
  seenMlfToolRef,
  seenMlfSampleDirs,
  seenCandidateRef
) {
  verifyPipelineTopLevel(sample);
  verifyNoLlvmStageArgs(processes);
  verifyStageTimings(sample, processes);
  const phases = processes.map(stage => stage.phase);
  const {isStreamLink} = resolveNcgLinkMode(report, phases, {
    plain: ['frontend', 'link'],
    streamLink: ['frontend', 'object-ready', 'link'],
  });
  const byPhase = Object.fromEntries(processes.map(stage => [stage.phase, stage]));
  const {programObj, sampleDir} = verifyNcgFrontend(
    byPhase,
    workloadManifest,
    sampleIndex,
    options,
    hostInfo,
    seenMlfSampleDirs,
    seenCandidateRef
  );
  if (isStreamLink) {
    verifyReadyStage(byPhase, 'object-ready', 'frontend', path.join(sampleDir, 'program.o.ready'));
  } else {
    verifyPlainLinkOrdering(byPhase, ['frontend']);
  }
  const linkCmd = byPhase.link.command;
  assert.ok(Array.isArray(linkCmd) && linkCmd.length >= 5, 'archive link command missing');
  verifyToolArg(linkCmd[0], expectedMlfTool, seenMlfToolRef, 'archive link tool mismatch');
  const expectedArchiveSeq = runtimeInfo.system === 'Darwin'
    ? [runtimeInfo.corePath, runtimeInfo.sysPath]
    : [runtimeInfo.corePath, runtimeInfo.sysPath, runtimeInfo.corePath];
  const expectedMlfLibs = [...report.gmp_flags, ...packageFlagsFor(report, workloadManifest, 'mlf')];
  const expectedBinary = path.join(sampleDir, 'pending-executable');
  const expectedLinkTail = [
    ...(isStreamLink ? ['--mlf-wait-objects'] : []),
    programObj,
    ...expectedArchiveSeq,
    ...expectedMlfLibs,
    '-lm',
    '-o',
    expectedBinary,
  ];
  assert.deepEqual(
    linkCmd.slice(1),
    expectedLinkTail,
    `archive link command argv mismatch for ${workloadManifest.name} sample ${sampleIndex + 1}`
  );
  return {sampleDir, mlfBinary: expectedBinary};
}
function verifyFreshCompilationStages(
  report,
  sample,
  processes,
  runtimes,
  language,
  artifacts,
  hostInfo,
  workloadManifest,
  sampleIndex,
  options,
  expectedMlfTool,
  seenMlfToolRef,
  seenMlfSampleDirs,
  seenCandidateRef
) {
  verifyPipelineTopLevel(sample);
  verifyNoLlvmStageArgs(processes);
  verifyStageTimings(sample, processes);
  const splitEnabled = report.build_environment.MLF_BENCH_SPLIT_RUNTIME === '1';
  const hasSupervisor = Object.hasOwn(artifacts, 'runtime-supervisor.o');
  assert.equal(hasSupervisor, splitEnabled, 'runtime-supervisor.o presence disagrees with MLF_BENCH_SPLIT_RUNTIME');
  const runtimePhases = hasSupervisor ? ['runtime', 'runtime-supervisor'] : ['runtime'];
  const readyPhases = hasSupervisor
    ? ['runtime-ready', 'runtime-supervisor-ready', 'object-ready']
    : ['runtime-ready', 'object-ready'];
  const phases = processes.map(stage => stage.phase);
  const {isStreamLink} = resolveNcgLinkMode(report, phases, {
    plain: ['frontend', ...runtimePhases, 'link'],
    streamLink: ['frontend', ...runtimePhases, ...readyPhases, 'link'],
  });
  const byPhase = Object.fromEntries(processes.map(stage => [stage.phase, stage]));
  const {programObj, sampleDir} = verifyNcgFrontend(
    byPhase,
    workloadManifest,
    sampleIndex,
    options,
    hostInfo,
    seenMlfSampleDirs,
    seenCandidateRef
  );
  const expectedMlfLibs = [...report.gmp_flags, ...packageFlagsFor(report, workloadManifest, 'mlf')];
  const runtimeObj = path.join(sampleDir, 'runtime.o');
  const runtimeCmd = byPhase.runtime.command;
  assert.ok(Array.isArray(runtimeCmd) && runtimeCmd.length >= 6, 'fresh runtime compile command missing');
  verifyToolArg(runtimeCmd[0], expectedMlfTool, seenMlfToolRef, 'fresh runtime compiler tool mismatch');
  assert.deepEqual(
    runtimeCmd.slice(1),
    [
      '-O2',
      '-std=c11',
      '-c',
      ...(hasSupervisor ? ['-DMLF_RUNTIME_EXTERNAL_PROCESS_SUPERVISOR=1'] : []),
      runtimes[language],
      ...expectedMlfLibs,
      '-o',
      runtimeObj,
    ],
    `fresh runtime compile argv mismatch for ${workloadManifest.name} sample ${sampleIndex + 1}`
  );
  let supervisorObj = null;
  if (hasSupervisor) {
    const source = path.join(path.dirname(runtimes[language]), 'mlf_process_supervisor.c');
    sha(report.fingerprints[source]);
    sha(artifacts['runtime-supervisor.o']);
    supervisorObj = path.join(sampleDir, 'runtime-supervisor.o');
    const supCmd = byPhase['runtime-supervisor'].command;
    assert.ok(Array.isArray(supCmd) && supCmd.length >= 6, 'fresh runtime-supervisor compile command missing');
    verifyToolArg(supCmd[0], expectedMlfTool, seenMlfToolRef, 'fresh supervisor compiler tool mismatch');
    assert.deepEqual(
      supCmd.slice(1),
      ['-O2', '-std=c11', '-c', source, ...expectedMlfLibs, '-o', supervisorObj],
      `fresh runtime-supervisor compile argv mismatch for ${workloadManifest.name} sample ${sampleIndex + 1}`
    );
  }
  if (isStreamLink) {
    verifyReadyStage(byPhase, 'runtime-ready', 'runtime', path.join(sampleDir, 'runtime.o.ready'));
    if (hasSupervisor) {
      verifyReadyStage(
        byPhase,
        'runtime-supervisor-ready',
        'runtime-supervisor',
        path.join(sampleDir, 'runtime-supervisor.o.ready')
      );
    }
    verifyReadyStage(byPhase, 'object-ready', 'frontend', path.join(sampleDir, 'program.o.ready'));
  } else {
    verifyPlainLinkOrdering(byPhase, ['frontend', ...runtimePhases]);
  }
  const linkCmd = byPhase.link.command;
  assert.ok(Array.isArray(linkCmd) && linkCmd.length >= 5, 'fresh link command missing');
  verifyToolArg(linkCmd[0], expectedMlfTool, seenMlfToolRef, 'fresh link tool mismatch');
  const expectedBinary = path.join(sampleDir, 'pending-executable');
  const expectedLinkTail = [
    ...(isStreamLink ? ['--mlf-wait-objects'] : []),
    programObj,
    runtimeObj,
    ...(supervisorObj !== null ? [supervisorObj] : []),
    ...expectedMlfLibs,
    '-lm',
    '-o',
    expectedBinary,
  ];
  assert.deepEqual(
    linkCmd.slice(1),
    expectedLinkTail,
    `fresh link command argv mismatch for ${workloadManifest.name} sample ${sampleIndex + 1}`
  );
  return {sampleDir, mlfBinary: expectedBinary};
}
export function verifyResultsTree(resultsDir, report) {
  const gmpFlagsPath = path.join(resultsDir, 'gmp.flags');
  assert.ok(fs.existsSync(gmpFlagsPath) && fs.statSync(gmpFlagsPath).isFile(), `missing on-disk gmp.flags: ${gmpFlagsPath}`);
  const onDiskGmp = parsePkgConfigFlags(fs.readFileSync(gmpFlagsPath, 'utf8'));
  assert.deepEqual(report.gmp_flags, onDiskGmp, 'report.gmp_flags disagrees with on-disk gmp.flags');
  const nativeDepsPath = path.join(resultsDir, 'native-dependencies.json');
  assert.ok(
    fs.existsSync(nativeDepsPath) && fs.statSync(nativeDepsPath).isFile(),
    `missing on-disk native-dependencies.json: ${nativeDepsPath}`
  );
  const onDiskNativeDeps = JSON.parse(fs.readFileSync(nativeDepsPath, 'utf8'));
  assert.deepEqual(
    report.native_dependencies,
    onDiskNativeDeps,
    'report.native_dependencies disagrees with on-disk native-dependencies.json'
  );
  for (const row of report.benchmarks) {
    const name = row.benchmark;
    for (const lang of ['c', 'mlf']) {
      const warmupDir = path.join(resultsDir, name, 'warmup', lang);
      assert.ok(
        fs.existsSync(warmupDir) && fs.statSync(warmupDir).isDirectory(),
        `missing warmup directory: ${warmupDir}`
      );
    }
    const warmupLl = path.join(resultsDir, name, 'warmup', 'mlf', 'program.ll');
    assert.ok(!fs.existsSync(warmupLl), `forbidden leftover program.ll on disk: ${warmupLl}`);
    for (let i = 0; i < 7; i++) {
      const cBuildDir = path.join(resultsDir, name, `sample-${i + 1}`, 'c', 'build');
      const mlfBuildDir = path.join(resultsDir, name, `sample-${i + 1}`, 'mlf', 'build');
      assert.ok(fs.existsSync(cBuildDir) && fs.statSync(cBuildDir).isDirectory(), `missing C sample build dir: ${cBuildDir}`);
      assert.ok(fs.existsSync(mlfBuildDir) && fs.statSync(mlfBuildDir).isDirectory(), `missing MLF sample build dir: ${mlfBuildDir}`);
      const sampleLl = path.join(mlfBuildDir, 'program.ll');
      assert.ok(!fs.existsSync(sampleLl), `forbidden leftover program.ll on disk: ${sampleLl}`);
      const cBin = path.join(cBuildDir, 'program');
      assert.ok(fs.existsSync(cBin) && fs.statSync(cBin).isFile(), `missing C sample executable: ${cBin}`);
      assert.equal(hash(cBin), row.binary_samples[i].c.binary_sha256, `on-disk C binary digest mismatch: ${cBin}`);
      const mlfBin = path.join(mlfBuildDir, 'pending-executable');
      assert.ok(fs.existsSync(mlfBin) && fs.statSync(mlfBin).isFile(), `missing MLF sample executable: ${mlfBin}`);
      assert.equal(hash(mlfBin), row.binary_samples[i].mlf.binary_sha256, `on-disk MLF binary digest mismatch: ${mlfBin}`);
      for (const [artName, artSha] of Object.entries(row.binary_samples[i].mlf.artifacts_sha256)) {
        const artPath = path.join(mlfBuildDir, artName);
        assert.ok(fs.existsSync(artPath) && fs.statSync(artPath).isFile(), `missing on-disk MLF artifact: ${artPath}`);
        assert.equal(hash(artPath), artSha, `on-disk MLF artifact digest mismatch: ${artPath}`);
      }
      const pipePath = path.join(mlfBuildDir, 'pipeline.json');
      assert.ok(fs.existsSync(pipePath) && fs.statSync(pipePath).isFile(), `missing on-disk pipeline.json: ${pipePath}`);
      const onDiskPipeline = JSON.parse(fs.readFileSync(pipePath, 'utf8'));
      assert.equal(
        canonicalJson(onDiskPipeline),
        canonicalJson(row.languages.mlf.compilation.samples[i]),
        `on-disk pipeline.json diverges from report: ${pipePath}`
      );
      for (const [samplePath, reported] of [
        [path.join(cBuildDir, 'sample.json'), row.languages.c.compilation.samples[i]],
        [path.join(resultsDir, name, `sample-${i + 1}`, 'c', 'run', 'sample.json'), row.languages.c.runtime.samples[i]],
        [path.join(resultsDir, name, `sample-${i + 1}`, 'mlf', 'run', 'sample.json'), row.languages.mlf.runtime.samples[i]],
      ]) {
        assert.ok(fs.existsSync(samplePath) && fs.statSync(samplePath).isFile(), `missing on-disk sample.json: ${samplePath}`);
        const onDiskSample = JSON.parse(fs.readFileSync(samplePath, 'utf8'));
        assert.equal(
          canonicalJson(onDiskSample),
          canonicalJson(stripCommand(reported)),
          `on-disk sample.json diverges from report: ${samplePath}`
        );
      }
    }
  }
}
class PerformanceLimitError extends Error {}
export function verify(report, manifest, runtimes, options = {}) {
  verifyBackendCredentials(report, options);
  const runtimeSourceMap = verifyRuntimeInputs(report, runtimes);
  const runtimeInfo = verifyRuntimeMode(report, runtimeSourceMap, runtimes);
  const hostInfo = verifyHostAndTarget(report, runtimeInfo);
  verifyGateConsistency(report, runtimeInfo, options.gate);
  verifyFlagMetadata(report, manifest, runtimeInfo, options);
  const expectedMlfTool = resolveExpectedMlfTool(report, options);
  assert.equal(report.implementation, 'MLF');
  assert.equal(report.runs, 7);
  assert.deepEqual(report.limits, {compilation:3,runtime:2});
  sameNames(manifest.workloads.map(w => w.name), workloads);
  sameNames(report.workload_selection, workloads);
  sameNames(report.benchmarks.map(w => w.benchmark), workloads);
  assert(Array.isArray(report.performance_checks), 'missing performance checks');
  assert.equal(report.performance_checks.length, workloads.length * dimensions.length, 'invalid performance check count');
  const seenMlfSampleDirs = new Set();
  const seenCSampleDirs = new Set();
  const seenCandidateRef = {value: null};
  const seenCClangRef = {value: null};
  const seenMlfToolRef = {value: null};
  const failures = [];
  for (const row of report.benchmarks) {
    const workloadManifest = manifest.workloads.find(w => w.name === row.benchmark);
    assert.equal(row.input, workloadManifest.default_input);
    sha(row.stdin_sha256);
    sameNames(Object.keys(row.languages), ['c','mlf']);
    assert.equal(row.binary_samples.length, 7);
    for (const binary of row.binary_samples) for (const language of ['c','mlf']) {
      sha(binary[language].binary_sha256);
      if (language !== 'c') {
        const artifacts = binary[language].artifacts_sha256;
        assert.ok(isPlainObject(artifacts), 'missing mlf artifacts_sha256');
        assert.ok(!Object.hasOwn(artifacts, 'program.ll'), 'forbidden program.ll artifact under mlf-ncg');
        if (runtimeInfo.mode === 'precompiled-archive') {
          assert.ok(!Object.hasOwn(artifacts, 'runtime.o'), 'unexpected runtime.o in precompiled-archive mode');
          assert.ok(!Object.hasOwn(artifacts, 'runtime-supervisor.o'), 'unexpected runtime-supervisor.o in precompiled-archive mode');
          sameNames(Object.keys(artifacts), ['program.o']);
          sha(artifacts['program.o']);
        } else {
          const splitEnabled = report.build_environment.MLF_BENCH_SPLIT_RUNTIME === '1';
          const expectedKeys = splitEnabled
            ? ['program.o', 'runtime-supervisor.o', 'runtime.o']
            : ['program.o', 'runtime.o'];
          sameNames(Object.keys(artifacts), expectedKeys);
          for (const file of expectedKeys) sha(artifacts[file]);
        }
      }
    }
    const sampleBinaries = {c: [], mlf: []};
    for (const language of ['c','mlf']) for (const dimension of dimensions) {
      const summary = row.languages[language][dimension];
      assert.equal(summary.samples.length, 7);
      const times = [];
      for (const [index, sample] of summary.samples.entries()) {
        finite(sample.wall_seconds); finite(sample.cpu_seconds);
        assert(sample.wall_seconds > 0);
        times.push(sample.wall_seconds);
        const isMlfCompilation = language !== 'c' && dimension === 'compilation';
        let processes;
        if (isMlfCompilation) {
          assert.ok(Array.isArray(sample.stages) && sample.stages.length > 0, 'mlf compilation sample missing stages');
          processes = sample.stages;
        } else {
          assert.equal(sample.stages, undefined, `single-process ${language}.${dimension} sample must not contain stages`);
          processes = [sample];
        }
        if (language === 'c' && dimension === 'compilation') {
          const {cBinary} = verifyCCompilationCommand(
            report,
            sample,
            workloadManifest,
            index,
            options,
            seenCSampleDirs,
            seenCClangRef
          );
          sampleBinaries.c.push(cBinary);
        } else if (language !== 'c' && dimension === 'compilation') {
          if (runtimeInfo.mode === 'precompiled-archive') {
            const {mlfBinary} = verifyArchiveCompilationStages(
              report,
              sample,
              processes,
              runtimeInfo,
              hostInfo,
              workloadManifest,
              index,
              options,
              expectedMlfTool,
              seenMlfToolRef,
              seenMlfSampleDirs,
              seenCandidateRef
            );
            sampleBinaries.mlf.push(mlfBinary);
          } else {
            const artifacts = row.binary_samples[index][language].artifacts_sha256;
            const {mlfBinary} = verifyFreshCompilationStages(
              report,
              sample,
              processes,
              runtimes,
              language,
              artifacts,
              hostInfo,
              workloadManifest,
              index,
              options,
              expectedMlfTool,
              seenMlfToolRef,
              seenMlfSampleDirs,
              seenCandidateRef
            );
            sampleBinaries.mlf.push(mlfBinary);
          }
        } else if (dimension === 'runtime') {
          verifyRuntimeCommand(sample, workloadManifest, language, sampleBinaries[language][index]);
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
  assert.equal(seenMlfSampleDirs.size, workloads.length * 7, 'incomplete distinct mlf compilation sample count');
  assert.equal(seenCSampleDirs.size, workloads.length * 7, 'incomplete distinct C compilation sample count');
  if (options.verifyOnDisk) {
    verifyResultsTree(options.resultsRoot, report);
  }
  assert.equal(report.status, failures.length ? 'failed' : 'passed', 'status disagrees with performance checks');
  if (failures.length) {
    const summary = `MLF/C performance checks failed (${failures.length}/${report.performance_checks.length})`;
    throw new PerformanceLimitError([summary, ...failures].join('\n'));
  }
}
function main() {
  const rawArgs = process.argv.slice(2);
  const gateFiles = [];
  const positional = [];
  for (let i = 0; i < rawArgs.length; i++) {
    if (rawArgs[i] === '--gate') {
      assert.ok(i + 1 < rawArgs.length, 'missing path after --gate');
      gateFiles.push(rawArgs[++i]);
    } else if (rawArgs[i].startsWith('--gate=')) {
      gateFiles.push(rawArgs[i].slice('--gate='.length));
    } else {
      positional.push(rawArgs[i]);
    }
  }
  assert.equal(gateFiles.length, 1, 'verify-benchmarks.mjs requires exactly one --gate <gate.json>');
  const gateFile = gateFiles[0];
  nonEmptyString(gateFile, 'empty path for --gate');
  const [reportFile, manifestFile, candidate, clang, ...configs] = positional;
  assert.ok(reportFile && manifestFile && candidate && clang, 'usage: verify-benchmarks.mjs --gate GATE RESULTS MANIFEST CANDIDATE CLANG [CONFIG...]');
  const report = JSON.parse(fs.readFileSync(reportFile));
  const gate = JSON.parse(fs.readFileSync(gateFile, 'utf8'));
  const runtimes = {
    mlf: fs.realpathSync('runtime/mlf_runtime.c'),
  };
  const manifest = execFileSync('python3', ['-c', 'import json, sys, tomllib; json.dump(tomllib.load(sys.stdin.buffer), sys.stdout)'], {
    input: fs.readFileSync(manifestFile), encoding: 'utf8',
  });
  const manifestReal = fs.realpathSync(manifestFile);
  const repoRoot = path.basename(path.dirname(manifestReal)) === 'benchmarks'
    ? path.dirname(path.dirname(manifestReal))
    : path.dirname(manifestReal);
  const resultsRoot = fs.realpathSync(path.dirname(reportFile));
  const backendDirArg = configs.find(d => path.basename(d) === 'backend');
  const backendDir = backendDirArg ? fs.realpathSync(backendDirArg) : undefined;
  verify(report, JSON.parse(manifest), runtimes, {
    candidate: fs.realpathSync(candidate),
    clang: fs.realpathSync(clang),
    repoRoot,
    resultsRoot,
    backendDir,
    gate,
    verifyOnDisk: true,
  });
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
  console.log('Complete ten-workload benchmark gate passed (mlf-ncg, 7 samples, 3x compilation / 2x runtime).');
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
