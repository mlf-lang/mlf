// Policy is evaluated from parsed workflow values. Actionlint covers syntax;
// the native partition and macOS suites execute their actual shell commands.
import assert from 'node:assert/strict';
import fs from 'node:fs';
import os from 'node:os';
import path from 'node:path';
import {createHash} from 'node:crypto';
import {execFileSync, spawnSync} from 'node:child_process';
import {projectAdapterCommands} from './workflow-test-adapters.mjs';
import {releaseTestEvent} from './test-events.mjs';
import {parseWorkflow, readWorkflow, job, steps, actionSteps, actionStep, commandStep, list, paths,
  expression, selected, render, clone, reformatted} from './workflow-model.mjs';
import {shellCalls, successfulCalls} from './workflow-shell.mjs';

const suite = 'release-ci-policy';
let active;
const check = (name, action) => {
  active = 'release/ci/' + name;
  releaseTestEvent(suite, {start: active});
  action();
  releaseTestEvent(suite, {id: active, status: 'pass'});
  active = undefined;
};
process.on('uncaughtExceptionMonitor', error => {
  if (active) releaseTestEvent(suite, {id: active, status: 'fail', detail: String(error)});
});
const ci = readWorkflow('ci'), qualify = readWorkflow('native-qualification'), release = readWorkflow('platform-release'),
  frozenBench = readWorkflow('frozen-build-benchmark'), frozenBenchNcg = readWorkflow('frozen-build-benchmark-ncg'),
  bootstrap = readWorkflow('bootstrap'), nightly = readWorkflow('nightly-qualification');
const requiredJobs = ['metadata', 'ghc-o2', 'backends-suite', 'routine-checks', 'parity-checks',
  'llvm-control', 'ncg-x86_64-m3-m4', 'win64-ncg-bundle', 'win64-ncg-qualify', 'native', 'optimizer',
  'windows-runtime', 'native-runtime', 'async-language', 'frozen-build-benchmark'];
const context = github => ({github, matrix: {optimization: '2', suite: 'routine', os: 'ubuntu-24.04'}});

check('concurrency', () => {
  const verify = workflow => {
    const concurrency = (inputs, github) => ({group: render(workflow.concurrency.group, {inputs, github}),
      cancel: expression(workflow.concurrency['cancel-in-progress'], {inputs, github})});
    const rehearsal = (ref, sha) => concurrency({validation_only:true, tag:''}, {ref, sha});
    const publishing = (tag, sha) => concurrency({validation_only:false, tag}, {ref:'refs/heads/main', sha});
    const old = rehearsal('refs/heads/feature', 'a'.repeat(40));
    const current = rehearsal('refs/heads/feature', 'b'.repeat(40));
    assert.deepEqual(old, current);
    assert.equal(current.cancel, true);
    assert.notEqual(current.group, rehearsal('refs/heads/another', 'b'.repeat(40)).group);
    assert.deepEqual(publishing('v0.3.0', 'a'.repeat(40)), publishing('v0.3.0', 'b'.repeat(40)));
    assert.equal(publishing('v0.3.0', 'a'.repeat(40)).cancel, false);
    assert.notEqual(publishing('v0.3.0', 'a'.repeat(40)).group, publishing('v0.4.0', 'a'.repeat(40)).group);
    assert.notEqual(current.group, publishing('v0.3.0', 'b'.repeat(40)).group);
    assert.notEqual(publishing('', 'a'.repeat(40)).group, publishing('', 'b'.repeat(40)).group);
  };
  verify(release); verify(reformatted(release));
  const changed = clone(release); changed.concurrency['cancel-in-progress'] = true;
  assert.throws(() => verify(changed));
});

check('required-checks', () => {
  assert.equal(qualify.concurrency, undefined, 'Reusable workflow must not cancel its caller');
  assert.equal(String(qualify.env.MLF_TEST_BUILD_JOBS), '1');
  const consumers = Object.values(qualify.jobs).flatMap(entry => actionSteps(entry, './.github/actions/posix-qualification'));
  assert.equal(consumers.length, 8);
  for (const step of consumers) {
    assert.equal(String(step.with['build-jobs']), '1');
    assert.equal(step.with.backend, 'mlf-ncg');
  }
  for (const name of ['mac-prerequisites','linux-candidate','linux-arm64-candidate']) {
    const retained=actionSteps(job(qualify,name),'actions/upload-artifact').filter(step=>
      paths(step).includes('.mlf-build/prerequisites/compiler-tests/build-report.json'));
    assert.equal(retained.length,1,'Every platform retains its authenticated campaign-runner report');
    assert.equal(selected(retained[0],{success:()=>false,failure:()=>true}),true);
  }

  assert.deepEqual(ci.on.push.branches, ['main']);
  assert.deepEqual(ci.on.workflow_dispatch.inputs.backend.options, ['mlf-ncg', 'llvm']);
  assert.equal(ci.on.workflow_dispatch.inputs.backend.default, 'mlf-ncg');
  assert.equal(render(ci.env.MLF_CI_BACKEND, {inputs: {}}), 'mlf-ncg');
  assert.equal(render(ci.env.MLF_CI_BACKEND, {inputs: {backend: 'llvm'}}), 'llvm');
  const control = job(ci, 'llvm-control');
  assert.deepEqual(list(control.needs), ['ghc-o2']);
  assert.equal(control.env.MLF_CI_BACKEND, 'llvm');
  assert.equal(control.env.MLF_BACKEND, 'llvm');
  assert.equal(control.outputs.verified, '${{ steps.attest.outputs.verified }}');
  const attest = commandStep(control, 'LLVM_CONTROL_ATTESTED');
  assert.ok(attest.run.includes('LLVM emission') && attest.run.includes('program.ll'));
  assert.ok(attest.run.includes('initial-suite-build-report.json') && attest.run.includes('pending-publications'));
  assert.ok(!/^\s*assert\b/m.test(attest.run), 'llvm-control attestation must not rely on removable Python assert statements');
  const m3m4 = job(ci, 'ncg-x86_64-m3-m4');
  assert.deepEqual(list(m3m4.needs), ['ghc-o2']);
  assert.equal(m3m4['runs-on'], 'ubuntu-24.04');
  assert.equal(m3m4.outputs.verified, '${{ steps.qualify.outputs.verified }}');
  const m3m4Step = commandStep(m3m4, 'tests/ncg-x86_64-m3-m4/run.py');
  assert.match(m3m4Step.run, /--mode\s+pr\b/);
  assert.ok(m3m4Step.run.includes('.m3.combinations_verified == 4')
    && m3m4Step.run.includes('.command_count == 0')
    && m3m4Step.run.includes('.source_label')
    && m3m4Step.run.includes('verified=passed'));
  assert.ok(!steps(job(ci, 'routine-checks')).some(step => (step.run || '').includes('tests/ncg-x86_64-m3-m4/run.py')),
    'routine-checks must delegate M3/M4 to the parallel ncg-x86_64-m3-m4 job');
  const nightlyM3M4 = job(nightly, 'ncg-x86_64-m3-m4-full');
  assert.equal(nightlyM3M4['runs-on'], 'ubuntu-24.04');
  const nightlyM3M4Step = commandStep(nightlyM3M4, 'tests/ncg-x86_64-m3-m4/run.py');
  assert.match(nightlyM3M4Step.run, /--mode\s+full\b/);
  assert.ok(nightlyM3M4Step.run.includes('.m3.combinations_verified == 30')
    && nightlyM3M4Step.run.includes('.command_count == 0')
    && nightlyM3M4Step.run.includes('.source_label')
    && nightlyM3M4Step.run.includes('.m4.fixed_point.llvm_fused_l1_eq_l2 == true'));
  const winBundle = job(ci, 'win64-ncg-bundle'), winQualify = job(ci, 'win64-ncg-qualify');
  assert.deepEqual(list(winBundle.needs), ['ghc-o2']);
  assert.equal(winBundle['runs-on'], 'ubuntu-24.04');
  assert.equal(winBundle.outputs.bundle_id, '${{ steps.bundle_upload.outputs.artifact-id }}');
  const emitStep = commandStep(winBundle, 'tests/ncg-win64-qualify/run.py');
  const checkWinBundleStep = runText => {
    assert.match(runText, /python3\s+-B\s+tests\/ncg-coff\/run\.py\s+"\$emlf"\s+--ghc\s+"\$ghc_bin"/);
    assert.ok(runText.includes('--with-compiler') && runText.includes('MLF/shared-haskell-v1 GHC'));
  };
  checkWinBundleStep(emitStep.run);
  assert.throws(() => checkWinBundleStep(emitStep.run.replace(' "$emlf"', '')), 'missing positional emlf in ncg-coff invocation must fail policy');
  assert.deepEqual(list(winQualify.needs), ['win64-ncg-bundle']);
  assert.equal(winQualify['runs-on'], 'windows-2025');
  assert.equal(winQualify.outputs.verified, '${{ steps.qualify.outputs.verified }}');
  assert.equal(actionStep(winQualify, 'actions/download-artifact').with['artifact-ids'],
    '${{ needs.win64-ncg-bundle.outputs.bundle_id }}');
  const runWinStep = commandStep(winQualify, 'tests/ncg-win64-qualify/run.py');
  for (const flag of ['--run-windows', '--expected-commit', '--expected-manifest-sha256', '--expected-emlf-sha256', 'MLF/shared-haskell-v1 GHC']) {
    assert.ok(runWinStep.run.includes(flag), 'win64-ncg-qualify missing ' + flag);
  }
  assert.deepEqual(list(job(ci, 'windows-runtime').needs), [], 'fast windows-runtime must remain independent of ghc-o2');
  assert.equal(qualify.on.workflow_call.inputs.backend, undefined, 'native-qualification.yml fixes mlf-ncg at workflow layer without changing ci.yml inputs');
  assert.equal(qualify.env.MLF_QUALIFICATION_BACKEND, 'mlf-ncg');
  assert.ok(!('mac-bootstrap' in qualify.jobs), 'mac-bootstrap must be removed in Phase 3b');
  const rawQualify = JSON.stringify(qualify);
  assert.ok(!rawQualify.includes('portable-llvm'), 'native-qualification.yml must not reference portable-llvm');
  assert.ok(!rawQualify.includes('export-bootstrap-llvm.sh'), 'native-qualification.yml must not call export-bootstrap-llvm.sh');
  const recover = readWorkflow('recover-release');
  assert.ok(!JSON.stringify(recover).includes('mlf-ncg'), 'recover-release.yml must remain isolated to legacy LLVM recovery');
  assert.ok(commandStep(job(recover, 'macos-package'), 'package.sh').run.includes('--legacy-recovery'));
  assert.ok(commandStep(job(release, 'publish'), 'verify-release-archives.py').run.includes('--backend mlf-ncg'));
  assert.ok(commandStep(job(release, 'validation'), 'verify-release-archives.py').run.includes('--backend mlf-ncg'));
  assert.equal(job(ci, 'qualification').with.backend, undefined);
  assert.deepEqual(bootstrap.on.workflow_dispatch.inputs.backend.options, ['mlf-ncg', 'llvm']);
  assert.equal(bootstrap.on.workflow_dispatch.inputs.backend.default, 'mlf-ncg');
  const macBootstrap = job(bootstrap, 'bootstrap');
  const macBootStep = commandStep(macBootstrap, 'bootstrap-macos-native');
  assert.equal(render(macBootStep.env.MLF_BOOTSTRAP_BACKEND, {inputs: {}}), 'mlf-ncg');
  assert.equal(render(macBootStep.env.MLF_BOOTSTRAP_BACKEND, {inputs: {backend: 'llvm'}}), 'llvm');
  assert.ok(macBootStep.run.includes('"--backend=$MLF_BOOTSTRAP_BACKEND"'));
  assert.equal(job(ci, 'qualification').uses, './.github/workflows/native-qualification.yml');
  assert.equal(job(ci, 'qualification').with.build_packages, false);
  assert.equal(render(job(ci, 'qualification').with.source, {github:{sha:'checked-source'}}), 'checked-source');
  for (const event_name of ['push', 'pull_request', 'workflow_dispatch']) {
    for (const full_validation of [false, true]) for (const self_host of [false, true]) {
      for (const windows_runtime_only of [false, true]) {
        assert.equal(selected(job(ci, 'qualification'), {github:{event_name}, inputs:{full_validation,self_host,windows_runtime_only}}),
          event_name === 'workflow_dispatch' && (full_validation || self_host) && !windows_runtime_only);
      }
    }
  }
  assert.equal(selected(job(ci,'pr-gate'),{github:{event_name:'workflow_dispatch',event:{}}}),false);
  const verifyRouting = (name, workflow, ids) => {
    assert.deepEqual(new Set(workflow.on.pull_request.types), new Set(['opened','synchronize','reopened','labeled','unlabeled']));
    assert.equal(workflow.concurrency['cancel-in-progress'], true);
    const event = (action, changed, labels, id=1) => ({event_name:'pull_request',workflow:name,
      ref:'refs/pull/55/merge',run_id:id,event:{action,...(changed && {label:{name:changed}}),pull_request:{labels:labels.map(name => ({name}))}}});
    const revision = event('synchronize', null, []);
    const baseline = render(workflow.concurrency.group, context(revision));
    const fastCiJobs = new Set(['metadata', 'ghc-o2', 'native-runtime', 'windows-runtime']);
    const fastAsyncCiJobs = new Set([...fastCiJobs, 'async-language']);
    const contexts = [
      [revision, true, name === 'ci' ? 'fast' : true],
      [event('opened', null, []), true, name === 'ci' ? 'fast' : true],
      [{...revision,event_name:'push',event:{}},true,true],
      [{...revision,event_name:'merge_group',event:{}},true,true],
      [event('labeled','ci:skip',['ci:skip']),true,false],
      [event('unlabeled','ci:skip',[]),true,name === 'ci' ? 'fast' : true],
      [event('labeled','ci:full',['ci:full']),name==='ci',name==='ci'],
      [event('unlabeled','ci:full',[]),name==='ci',name==='ci' ? 'fast' : false],
      [event('labeled','ci:full',['ci:async-parity','ci:full']),name==='ci',name==='ci'],
      [event('labeled','ci:skip',['ci:skip','ci:full']),true,false],
      [event('labeled','ci:skip',['ci:skip','ci:full','ci:async-parity']),true,false],
      [event('labeled','ci:async-parity',['ci:async-parity']),name==='ci',name==='ci' ? 'fast-async' : false],
      [event('unlabeled','ci:async-parity',[]),name==='ci',name==='ci' ? 'fast' : false],
      [event('labeled','documentation',['documentation']),false,false],
      [event('unlabeled','documentation',['ci:async-parity']),false,false],
      [event('unlabeled','documentation',['ci:full']),false,false],
      [event('unlabeled','documentation',['ci:skip']),false,false],
    ];
    for (const [github,relevant,runs] of contexts) {
      assert.equal(render(workflow.concurrency.group, context(github)) === baseline, relevant);
      const eligible=id=>{
        const entry=job(workflow,id), prerequisites=list(entry.needs);
        if (!prerequisites.every(eligible)) return false;
        const needs=Object.fromEntries(prerequisites.map(name=>[name,{result:'success',outputs:{verified:'passed'}}]));
        const condition=typeof entry.if==='string'?entry.if.replace(/needs[.]([a-z]+-[a-z0-9-]+)/g,"needs['$1']"):entry.if;
        return selected({if:condition},{...context(github),needs});
      };
      for (const id of ids) {
        const expectedRun = runs === 'fast' ? fastCiJobs.has(id)
          : runs === 'fast-async' ? fastAsyncCiJobs.has(id) : runs;
        assert.equal(eligible(id),expectedRun,name+'/'+id);
        assert.equal(render(job(workflow,id).name,context(github)) === render(job(workflow,id).name,context(revision)), relevant);
      }
      if (name === 'ci') {
        assert.equal(selected(job(workflow,'pr-gate'),context(github)),relevant);
        assert.equal(render(job(workflow,'pr-gate').name,context(github)) === 'PR gate', relevant);
      }
    }
    assert.notEqual(render(workflow.concurrency.group,context(event('labeled','docs',['docs'],11))),
      render(workflow.concurrency.group,context(event('unlabeled','docs',[],12))));
  };
  for (const [name,ids] of [['ci',requiredJobs],
    ['macos-toolchain',['provenance']],['macos-dependencies',['producer']]]) {
    const workflow = readWorkflow(name);
    verifyRouting(name, workflow, ids); verifyRouting(name,reformatted(workflow),ids);
    const changed = clone(workflow); changed.concurrency.group = '${{ github.ref }}';
    assert.throws(() => verifyRouting(name,changed,ids));
  }
  const formatter = readWorkflow('formatter-compatibility');
  assert.equal(formatter.on.pull_request, undefined);
  assert.deepEqual(formatter.on.push.branches, ['main']);
  assert.ok(Array.isArray(formatter.on.schedule) && formatter.on.schedule.length === 1);
  assert.ok('workflow_dispatch' in formatter.on);
  const verifyDependencyArtifact = workflow => {
    const producer = job(workflow,'producer'), consumer = job(workflow,'consumer');
    const upload = actionSteps(producer,'actions/upload-artifact').filter(step => step.with.name === 'pinned-macos-dependency-hashes');
    const download = actionSteps(consumer,'actions/download-artifact').filter(step => step.with.name === 'pinned-macos-dependency-hashes');
    assert.equal(upload.length,1); assert.equal(download.length,1);
    assert.deepEqual(paths(upload[0]).sort(), ['closure.txt','files.sha256','homebrew-core-commit','installed.json']
      .map(file => '.mlf-build/macos-dependencies/'+file));
    assert.deepEqual(list(consumer.needs),['producer']);
    const calls = successfulCalls(commandStep(consumer,'tools/testing/run.py macos-dependencies-verify').run);
    assert.deepEqual(calls.map(call => call.argv),[['python3','-B','tools/testing/run.py','macos-dependencies-verify','--',download[0].with.path]]);
  };
  const deps = readWorkflow('macos-dependencies'); verifyDependencyArtifact(deps); verifyDependencyArtifact(reformatted(deps));
  const changed = clone(deps); actionStep(job(changed,'consumer'),'actions/download-artifact').with.path = '.mlf-build/wrong';
  assert.throws(() => verifyDependencyArtifact(changed));
});

check('bootstrap-checkpoints', () => {
  const build = '.mlf-build/bootstrap-stage1';
  const receiver = './.github/actions/restore-bootstrap-checkpoint';
  const expectedGateNeeds = [
    'metadata', 'mac-bootstrap-manager', 'mac-bootstrap-root', 'mac-prerequisites',
    'linux-candidate', 'linux-arm64-candidate', 'mac-port-preparation', 'mac-port-preparation-tail', 'mac-port', 'mac-unit',
    'mac-tests', 'linux-port-preparation', 'linux-port', 'linux-tests', 'windows', 'benchmark-game',
  ];
  const verify = workflow => {
    const gate = job(workflow, 'qualification-gate');
    assert.deepEqual(new Set(list(gate.needs)), new Set(expectedGateNeeds));
    assert.equal(list(gate.needs).length, expectedGateNeeds.length);
    assert.ok(!('mac-bootstrap' in workflow.jobs));
    assert.ok(!('mac-started' in workflow.jobs));
    assert.ok(!fs.existsSync('tools/release/wait-for-priority-jobs.sh'), 'legacy priority polling script must be removed');
    const manager = job(workflow, 'mac-bootstrap-manager');
    const rootJob = job(workflow, 'mac-bootstrap-root');
    assert.deepEqual(list(manager.needs), ['metadata']);
    assert.deepEqual(list(rootJob.needs), ['metadata', 'mac-bootstrap-manager']);
    actionStep(manager, './.github/actions/macos-stage0-ghc');
    const managerStep = commandStep(manager, 'tools/release/timed-bootstrap.sh');
    assert.deepEqual(
      successfulCalls(managerStep.run, {env: {...workflow.env, ...manager.env, ...managerStep.env}, commands: ['tools/release/timed-bootstrap.sh']}).map(c => c.argv),
      [['tools/release/timed-bootstrap.sh', '--backend=mlf-ncg', build, '--through-manager']],
    );
    const rootStep = commandStep(rootJob, 'tools/testing/run.py bootstrap-macos-native');
    assert.deepEqual(
      successfulCalls(rootStep.run, {env: {...workflow.env, ...rootJob.env, ...rootStep.env, GITHUB_WORKSPACE: '/checkout'}, commands: ['python3']}).map(c => c.argv),
      [['python3', '-B', 'tools/testing/run.py', 'bootstrap-macos-native',
        '--report', '/checkout/.mlf-build/mac-bootstrap-root-framework.json', '--',
        '--backend=mlf-ncg', build, '--from-manager']],
    );
    const pack = commandStep(manager, 'bootstrap-checkpoint.py pack manager --backend mlf-ncg');
    const managerUpload = actionSteps(manager, 'actions/upload-artifact')
      .find(step => step.with.name === 'mac-bootstrap-manager-${{ github.run_attempt }}');
    assert.ok(managerUpload);
    assert.equal(managerUpload.with['if-no-files-found'], 'error');
    assert.ok(steps(manager).indexOf(pack) < steps(manager).indexOf(managerUpload));
    const restore = actionStep(rootJob, receiver);
    assert.equal(restore.with.phase, 'manager');
    assert.equal(restore.with.backend, 'mlf-ncg');
    assert.equal(restore.with['producer-attempt'], '${{ needs.mac-bootstrap-manager.outputs.attempt }}');
    for (const key of ['artifact-id', 'artifact-digest', 'manifest-digest']) {
      assert.equal(restore.with[key], '${{ needs.mac-bootstrap-manager.outputs.' + key + ' }}');
    }
    const rootExport = commandStep(rootJob, 'bootstrap-checkpoint.py export-candidate root --backend mlf-ncg');
    const rootUpload = actionSteps(rootJob, 'actions/upload-artifact')
      .find(step => step.with.name === 'mac-candidate-${{ github.run_attempt }}');
    assert.ok(rootUpload);
    assert.equal(rootUpload.with['if-no-files-found'], 'error');
    assert.ok(steps(rootJob).indexOf(restore) < steps(rootJob).indexOf(rootStep));
    assert.ok(steps(rootJob).indexOf(rootStep) < steps(rootJob).indexOf(rootExport));
    assert.ok(steps(rootJob).indexOf(rootExport) < steps(rootJob).indexOf(rootUpload));
    for (const key of ['manifest-digest', 'archive-digest', 'attempt', 'source', 'emlf-sha256', 'mlfpkg-sha256']) {
      assert.equal(rootJob.outputs[key], '${{ steps.' + rootExport.id + '.outputs.' + key + ' }}');
    }
    const macPrereq = job(workflow, 'mac-prerequisites');
    assert.deepEqual(list(macPrereq.needs), ['metadata', 'mac-bootstrap-root']);
    const macVerify = commandStep(macPrereq, 'bootstrap-checkpoint.py verify-candidate root --backend mlf-ncg');
    assert.ok(macVerify.run.includes('--expected-emlf-sha256') && macVerify.run.includes('--expected-mlfpkg-sha256'));
    assert.ok(commandStep(macPrereq, 'prepare-qualification.sh').run.includes('--backend=mlf-ncg'));
    assert.ok(commandStep(macPrereq, 'shared-candidate.sh export').run.includes('--backend=mlf-ncg'));

    const linux = job(workflow, 'linux-candidate');
    assert.deepEqual(list(linux.needs), ['metadata']);
    actionStep(linux, './.github/actions/shared-ghc-install');
    const linuxEmit = commandStep(linux, 'windows-cross-seed.py emit');
    const linuxSeedUpload = actionSteps(linux, 'actions/upload-artifact')
      .find(step => step.with.name === 'windows-coff-seed-${{ github.run_attempt }}');
    assert.ok(linuxSeedUpload);
    const arm = job(workflow, 'linux-arm64-candidate');
    assert.deepEqual(arm.steps, linux.steps);
    assert.equal(linux.env.PLATFORM, 'linux-x64');
    assert.equal(arm.env.PLATFORM, 'linux-arm64');
    assert.equal(arm['runs-on'], 'ubuntu-24.04-arm');
    for (const step of [linuxEmit, linuxSeedUpload]) {
      assert.equal(selected(step, {env: linux.env}), true);
      assert.equal(selected(step, {env: arm.env}), false);
    }
    for (const name of ['linux-port-preparation', 'linux-port', 'linux-tests', 'linux-package']) {
      const consumer = job(workflow, name);
      assert.deepEqual(consumer.strategy.matrix.host, [
        {platform: 'linux-x64', runner: 'ubuntu-24.04'},
        {platform: 'linux-arm64', runner: 'ubuntu-24.04-arm'},
      ]);
      for (const host of consumer.strategy.matrix.host) {
        const context = {matrix: {host}};
        assert.equal(render(consumer['runs-on'], context), host.runner);
        if (name === 'linux-package') {
          const upload = actionSteps(consumer, 'actions/upload-artifact')[0];
          assert.equal(render(upload.with.name, context), 'release-' + host.platform);
        } else {
          assert.ok(list(consumer.needs).includes('linux-arm64-candidate'));
          const qualifyStep = actionStep(consumer, './.github/actions/posix-qualification');
          assert.equal(render(qualifyStep.with.platform, context), host.platform);
        }
      }
    }
    assert.equal(linuxSeedUpload.with['if-no-files-found'], 'error');
    assert.ok(steps(linux).indexOf(linuxEmit) < steps(linux).indexOf(linuxSeedUpload));
    assert.equal(linux.outputs['win64-seed-artifact-id'], '${{ steps.' + linuxSeedUpload.id + '.outputs.artifact-id }}');
    assert.equal(linux.outputs['win64-seed-manifest-sha256'], '${{ steps.' + linuxEmit.id + '.outputs.manifest-sha256 }}');
    assert.equal(linux.outputs['win64-seed-producer-emlf-sha256'], '${{ steps.' + linuxEmit.id + '.outputs.producer-emlf-sha256 }}');

    const winBoot = job(workflow, 'windows-bootstrap'), windows = job(workflow, 'windows');
    assert.deepEqual(list(winBoot.needs), ['metadata', 'linux-candidate']);
    assert.deepEqual(list(windows.needs), ['metadata', 'windows-bootstrap']);
    for (const stage of [winBoot, windows]) {
      assert.equal(stage['runs-on'], 'windows-2025');
      assert.equal(stage['timeout-minutes'], 360);
      assert.deepEqual(actionStep(stage, 'actions/checkout').with, {ref: '${{ needs.metadata.outputs.source }}'});
    }
    const seedDownload = actionStep(winBoot, 'actions/download-artifact');
    assert.equal(seedDownload.with['artifact-ids'], '${{ needs.linux-candidate.outputs.win64-seed-artifact-id }}');
    const winBootRun = commandStep(winBoot, 'run.py bootstrap-windows-ncg');
    assert.ok(winBootRun.run.includes('-Backend mlf-ncg') && winBootRun.run.includes('-ExpectedManifestSha256'));
    const archive = actionSteps(winBoot, 'actions/upload-artifact').find(s => s.id === 'checkpoint');
    assert.equal(archive.with['if-no-files-found'], 'error');
    assert.equal(winBoot.outputs['artifact-id'], '${{ steps.checkpoint.outputs.artifact-id }}');
    assert.equal(winBoot.outputs.sha256, '${{ steps.pack.outputs.sha256 }}');
    assert.equal(winBoot.outputs['audit-sha256'], '${{ steps.pack.outputs.audit-sha256 }}');
    assert.ok(commandStep(winBoot, 'tar -cf').run.includes('program.o'));
    assert.ok(!commandStep(winBoot, 'tar -cf').run.includes('program.ll'));
    const winRestore = actionStep(windows, 'actions/download-artifact');
    assert.equal(winRestore.with['artifact-ids'], '${{ needs.windows-bootstrap.outputs.artifact-id }}');
    const winExtract = commandStep(windows, 'tar -xf');
    assert.equal(winExtract.env.CHECKPOINT_SHA256, '${{ needs.windows-bootstrap.outputs.sha256 }}');
    assert.equal(winExtract.env.AUDIT_SHA256, '${{ needs.windows-bootstrap.outputs.audit-sha256 }}');
    const winQual = commandStep(windows, 'run.py windows-release-qualification');
    assert.ok(winQual.run.includes('-Backend mlf-ncg'));
    const winPkg = commandStep(windows, 'package-windows.ps1');
    assert.ok(winPkg.run.includes('-Backend mlf-ncg'));
    assert.equal(job(workflow, 'mac-tests').strategy['max-parallel'], 3);
    assert.equal(job(workflow, 'linux-tests').strategy['max-parallel'], 5);
    // Declarative 4-wave macos-26 concurrency cap (<= 3 hosted macOS VMs in every wave)
    // with failure isolation so a failed benchmark or test wave never suppresses later evidence.
    const macJobs = Object.entries(workflow.jobs)
      .filter(([, entry]) => entry['runs-on'] === 'macos-26')
      .map(([name]) => name);
    assert.deepEqual(new Set(macJobs), new Set([
      'mac-bootstrap-manager', 'mac-bootstrap-root', 'mac-prerequisites',
      'benchmark-game', 'mac-port-preparation', 'mac-port-preparation-tail', 'mac-port', 'mac-unit', 'mac-tests', 'mac-package',
    ]));
    const macPortPrep = job(workflow, 'mac-port-preparation');
    const macPortPrepTail = job(workflow, 'mac-port-preparation-tail');
    const benchGame = job(workflow, 'benchmark-game');
    const macPort = job(workflow, 'mac-port');
    const macUnit = job(workflow, 'mac-unit');
    const macTests = job(workflow, 'mac-tests');
    const macPkg = job(workflow, 'mac-package');
    const prepShards = list(macPortPrep.strategy?.matrix?.shard);
    const prepTailShards = list(macPortPrepTail.strategy?.matrix?.shard);
    assert.deepEqual(prepShards, ['StateTypes', 'SolverReuse']);
    assert.deepEqual(prepTailShards, ['InferenceConformance', 'other']);
    assert.deepEqual(new Set([...prepShards, ...prepTailShards]),
      new Set(['StateTypes', 'SolverReuse', 'InferenceConformance', 'other']));
    assert.equal(macPortPrep.strategy['max-parallel'], 2);
    assert.equal(macPortPrepTail.strategy['max-parallel'], 2);
    assert.deepEqual(new Set(list(macPortPrep.needs)), new Set(['metadata', 'mac-prerequisites']));
    assert.deepEqual(new Set(list(macPortPrepTail.needs)), new Set(['metadata', 'mac-prerequisites', 'mac-port-preparation']));
    assert.deepEqual(new Set(list(benchGame.needs)), new Set(['metadata', 'mac-prerequisites']));
    assert.deepEqual(new Set(list(macPort.needs)), new Set(['metadata', 'mac-prerequisites', 'mac-port-preparation', 'mac-port-preparation-tail', 'benchmark-game']));
    assert.deepEqual(new Set(list(macUnit.needs)), new Set(['metadata', 'mac-prerequisites', 'mac-port-preparation', 'mac-port-preparation-tail', 'benchmark-game']));
    assert.deepEqual(new Set(list(macTests.needs)), new Set(['metadata', 'mac-prerequisites', 'mac-port', 'mac-unit']));
    assert.deepEqual(new Set(list(macPkg.needs)), new Set(['metadata', 'mac-port', 'mac-unit', 'mac-tests']));
    const vmWidth = entry => {
      const matrix = entry.strategy?.matrix;
      if (!matrix) return 1;
      const total = Object.values(matrix).reduce((acc, values) => acc * (Array.isArray(values) ? values.length : 1), 1);
      return entry.strategy['max-parallel'] ?? total;
    };
    const wave1aVms = vmWidth(benchGame) + vmWidth(macPortPrep);
    const wave1bVms = vmWidth(benchGame) + vmWidth(macPortPrepTail);
    const wave2Vms = vmWidth(macPort) + vmWidth(macUnit);
    const wave3Vms = vmWidth(macTests);
    const wave4Vms = vmWidth(macPkg);
    assert.ok(wave1aVms <= 3, `Wave 1a macos-26 concurrency ${wave1aVms} exceeds 3`);
    assert.ok(wave1bVms <= 3, `Wave 1b macos-26 concurrency ${wave1bVms} exceeds 3`);
    assert.ok(wave2Vms <= 3, `Wave 2 macos-26 concurrency ${wave2Vms} exceeds 3`);
    assert.ok(wave3Vms <= 3, `Wave 3 macos-26 concurrency ${wave3Vms} exceeds 3`);
    assert.ok(wave4Vms <= 3, `Wave 4 macos-26 concurrency ${wave4Vms} exceeds 3`);
    const evalJobIf = (entry, needsResults, isCancelled = false) => {
      const needs = Object.fromEntries(Object.entries(needsResults).map(([k, result]) => [k, {result}]));
      const condition = typeof entry.if === 'string'
        ? entry.if.replace(/needs[.]([a-z]+-[a-z0-9-]+)/g, "needs['$1']")
        : entry.if;
      return selected({if: condition}, {needs, cancelled: () => isCancelled});
    };
    assert.equal(evalJobIf(benchGame, {metadata: 'success', 'mac-prerequisites': 'success'}), true);
    assert.equal(evalJobIf(benchGame, {metadata: 'success', 'mac-prerequisites': 'failure'}), false);
    assert.equal(evalJobIf(benchGame, {metadata: 'success', 'mac-prerequisites': 'success'}, true), false);
    assert.equal(evalJobIf(macPortPrepTail, {metadata: 'success', 'mac-prerequisites': 'success', 'mac-port-preparation': 'failure'}), true);
    assert.equal(evalJobIf(macPortPrepTail, {metadata: 'success', 'mac-prerequisites': 'failure', 'mac-port-preparation': 'success'}), false);
    assert.equal(evalJobIf(macPortPrepTail, {metadata: 'success', 'mac-prerequisites': 'success', 'mac-port-preparation': 'success'}, true), false);
    assert.equal(evalJobIf(macPort, {metadata: 'success', 'mac-prerequisites': 'success', 'mac-port-preparation': 'success', 'mac-port-preparation-tail': 'success', 'benchmark-game': 'failure'}), true);
    assert.equal(evalJobIf(macPort, {metadata: 'success', 'mac-prerequisites': 'success', 'mac-port-preparation': 'failure', 'mac-port-preparation-tail': 'success', 'benchmark-game': 'success'}), false);
    assert.equal(evalJobIf(macPort, {metadata: 'success', 'mac-prerequisites': 'success', 'mac-port-preparation': 'success', 'mac-port-preparation-tail': 'failure', 'benchmark-game': 'success'}), false);
    assert.equal(evalJobIf(macPort, {metadata: 'success', 'mac-prerequisites': 'success', 'mac-port-preparation': 'success', 'mac-port-preparation-tail': 'success', 'benchmark-game': 'success'}, true), false);
    assert.equal(evalJobIf(macUnit, {metadata: 'success', 'mac-prerequisites': 'success', 'mac-port-preparation': 'failure', 'mac-port-preparation-tail': 'failure', 'benchmark-game': 'failure'}), true);
    assert.equal(evalJobIf(macUnit, {metadata: 'success', 'mac-prerequisites': 'failure', 'mac-port-preparation': 'success', 'mac-port-preparation-tail': 'success', 'benchmark-game': 'success'}), false);
    assert.equal(evalJobIf(macUnit, {metadata: 'success', 'mac-prerequisites': 'success', 'mac-port-preparation': 'success', 'mac-port-preparation-tail': 'success', 'benchmark-game': 'success'}, true), false);
    assert.equal(evalJobIf(macTests, {metadata: 'success', 'mac-prerequisites': 'success', 'mac-port': 'skipped', 'mac-unit': 'failure'}), true);
    assert.equal(evalJobIf(macTests, {metadata: 'success', 'mac-prerequisites': 'failure', 'mac-port': 'success', 'mac-unit': 'success'}), false);
    assert.equal(evalJobIf(macTests, {metadata: 'success', 'mac-prerequisites': 'success', 'mac-port': 'success', 'mac-unit': 'success'}, true), false);
    // Every fixed-name qualification upload must set overwrite: true so
    // `gh run rerun --failed` stays idempotent without relaxing
    // download-artifact.sh's length == 1 provenance check.
    const fixedQualifyUploads = Object.entries(workflow.jobs).flatMap(([jobId, entry]) =>
      actionSteps(entry, 'actions/upload-artifact')
        .filter(step => !String(step.with?.name ?? '').includes('github.run_attempt'))
        .map(step => ({jobId, name: String(step.with?.name ?? ''), overwrite: step.with?.overwrite})));
    assert.equal(fixedQualifyUploads.length, 14, 'expected 14 fixed-name uploads in native-qualification.yml');
    for (const upload of fixedQualifyUploads) {
      assert.equal(upload.overwrite, true, `${upload.jobId} upload ${upload.name} must set overwrite: true`);
    }
  };
  verify(qualify);
  verify(reformatted(qualify));
  const wrongOverwrite = clone(qualify);
  actionSteps(job(wrongOverwrite, 'benchmark-game'), 'actions/upload-artifact')[0].with.overwrite = false;
  assert.throws(() => verify(wrongOverwrite));
  const missingOverwrite = clone(qualify);
  delete actionSteps(job(missingOverwrite, 'mac-package'), 'actions/upload-artifact')[0].with.overwrite;
  assert.throws(() => verify(missingOverwrite));
  const verifyPosixActionUploads = actionRuns => {
    const uploads = actionSteps(actionRuns, 'actions/upload-artifact');
    assert.equal(uploads.length, 3, 'expected 3 uploads in posix-qualification action');
    for (const upload of uploads) {
      assert.equal(upload.with?.overwrite, true,
        `posix-qualification upload ${String(upload.with?.name ?? '')} must set overwrite: true`);
    }
  };
  const posixAction = parseWorkflow(fs.readFileSync('.github/actions/posix-qualification/action.yml', 'utf8')).runs;
  verifyPosixActionUploads(posixAction);
  const badPosixAction = clone(posixAction);
  delete actionSteps(badPosixAction, 'actions/upload-artifact')[2].with.overwrite;
  assert.throws(() => verifyPosixActionUploads(badPosixAction));
  const verifyReleaseUploads = workflow => {
    const uploads = Object.entries(workflow.jobs).flatMap(([jobId, entry]) =>
      actionSteps(entry, 'actions/upload-artifact')
        .filter(step => !String(step.with?.name ?? '').includes('github.run_attempt'))
        .map(step => ({jobId, name: String(step.with?.name ?? ''), overwrite: step.with?.overwrite})));
    assert.equal(uploads.length, 1, 'expected 1 fixed-name upload in platform-release.yml');
    for (const upload of uploads) {
      assert.equal(upload.overwrite, true, `platform-release ${upload.jobId} upload ${upload.name} must set overwrite: true`);
    }
  };
  verifyReleaseUploads(release);
  verifyReleaseUploads(reformatted(release));
  const badReleaseFalse = clone(release);
  actionSteps(job(badReleaseFalse, 'validation'), 'actions/upload-artifact')[0].with.overwrite = false;
  assert.throws(() => verifyReleaseUploads(badReleaseFalse));
  const badReleaseMissing = clone(release);
  delete actionSteps(job(badReleaseMissing, 'validation'), 'actions/upload-artifact')[0].with.overwrite;
  assert.throws(() => verifyReleaseUploads(badReleaseMissing));
  const wrong = clone(qualify);
  job(wrong, 'windows-bootstrap').needs = ['metadata', 'mac-bootstrap-root'];
  assert.throws(() => verify(wrong));
  const stale = clone(qualify);
  actionStep(job(stale, 'mac-bootstrap-root'), receiver).with['artifact-id'] = '123';
  assert.throws(() => verify(stale));
  const overWave1 = clone(qualify);
  job(overWave1, 'mac-port-preparation').strategy['max-parallel'] = 3;
  assert.throws(() => verify(overWave1));
  const overWave1b = clone(qualify);
  job(overWave1b, 'mac-port-preparation-tail').strategy['max-parallel'] = 3;
  assert.throws(() => verify(overWave1b));
  const overlapWave1b = clone(qualify);
  job(overlapWave1b, 'mac-port-preparation-tail').needs = ['metadata', 'mac-prerequisites'];
  assert.throws(() => verify(overlapWave1b));
  const suppressedTail = clone(qualify);
  job(suppressedTail, 'mac-port-preparation-tail').if = "${{ !cancelled() && needs.metadata.result == 'success' && needs.mac-prerequisites.result == 'success' && needs.mac-port-preparation.result == 'success' }}";
  assert.throws(() => verify(suppressedTail));
  const overlapWave2 = clone(qualify);
  job(overlapWave2, 'mac-unit').needs = ['metadata', 'mac-prerequisites'];
  assert.throws(() => verify(overlapWave2));
  const overWave3 = clone(qualify);
  job(overWave3, 'mac-tests').strategy['max-parallel'] = 4;
  assert.throws(() => verify(overWave3));
  const suppressedPort = clone(qualify);
  job(suppressedPort, 'mac-port').if = "${{ !cancelled() && needs.metadata.result == 'success' && needs.mac-prerequisites.result == 'success' && needs.mac-port-preparation.result == 'success' && needs.mac-port-preparation-tail.result == 'success' && needs.benchmark-game.result == 'success' }}";
  assert.throws(() => verify(suppressedPort));
  const unguardedTail = clone(qualify);
  job(unguardedTail, 'mac-port').if = "${{ !cancelled() && needs.metadata.result == 'success' && needs.mac-prerequisites.result == 'success' && needs.mac-port-preparation.result == 'success' }}";
  assert.throws(() => verify(unguardedTail));

  const action = parseWorkflow(fs.readFileSync(receiver + '/action.yml', 'utf8')).runs;
  const restore = commandStep(action, 'bootstrap-checkpoint.py restore');
  const temp = fs.mkdtempSync(path.join(os.tmpdir(), 'mlf-checkpoint-policy-'));
  try {
    const archive = path.join(temp, 'artifact.zip');
    const manifest = Buffer.from('{}\n');
    const digest = bytes => createHash('sha256').update(bytes).digest('hex');
    fs.writeFileSync(path.join(temp, 'manifest.json'), manifest);
    fs.writeFileSync(path.join(temp, 'state.tar.gz'), 'stand-in for the authenticated inner archive');
    execFileSync('zip', ['-q', archive, 'manifest.json', 'state.tar.gz'], {cwd: temp});
    const zipDigest = digest(fs.readFileSync(archive));
    fs.writeFileSync(path.join(temp, 'gh'), `#!/bin/sh
set -eu
test "$1" = api
case "$2" in
  --paginate)
    test "$3" = --slurp
    test "$4" = 'repos/example/repo/actions/runs/42/artifacts?per_page=100'
    printf '[{"artifacts":[%s]}]\n' "$ROW" ;;
  --help) echo --allow-escape-sequences ;;
  repos/example/repo/actions/artifacts/12/zip) test "$3" = --allow-escape-sequences; cat "$ZIP" ;;
  *) exit 45 ;;
esac
`, {mode: 0o755});
    const row = {id: 12, name: 'mac-bootstrap-manager-2', expired: false, digest: 'sha256:' + zipDigest,
      workflow_run: {id: 42, head_sha: 'c'.repeat(40)}};
    const input = path.join(temp, 'bootstrap-input');
    const env = {PATH: temp + path.delimiter + process.env.PATH, RUNNER_TEMP: temp,
      PHASE: 'manager', BACKEND: 'mlf-ncg', ARTIFACT_ID: '12', ARTIFACT_DIGEST: zipDigest, MANIFEST_DIGEST: digest(manifest),
      MLF_BOOTSTRAP_PRODUCER_ATTEMPT: '2', GITHUB_REPOSITORY: 'example/repo', GITHUB_RUN_ID: '42',
      GITHUB_RUN_ATTEMPT: '2', GITHUB_SHA: row.workflow_run.head_sha, ZIP: archive};
    const inspect = (artifact, extra = {}) => {
      fs.rmSync(input, {recursive: true, force: true});
      return shellCalls(restore.run, {env: {...env, ROW: JSON.stringify(artifact), ...extra}});
    };
    for (const attempt of ['2', '3']) {
      const result = inspect(row, {GITHUB_RUN_ATTEMPT: attempt});
      assert.equal(result.status, 0, result.stderr);
      assert.deepEqual(result.calls.map(call => call.argv),
        [['python3', '-B', 'tools/release/bootstrap-checkpoint.py', 'restore', 'manager', '--backend', 'mlf-ncg', build, input]]);
      assert.deepEqual(fs.readFileSync(path.join(input, 'manifest.json')), manifest);
    }
    const reject = (artifact, extra) => {
      const result = inspect(artifact, extra);
      assert.notEqual(result.status, 0, JSON.stringify({artifact, extra}));
      assert.deepEqual(result.calls, []);
    };
    for (const changed of [{id:13}, {name:'mac-bootstrap-manager-1'}, {name:'mac-bootstrap-root-2'},
      {expired:true}, {digest:'sha256:' + 'e'.repeat(64)}, {workflow_run:{...row.workflow_run, id:41}},
      {workflow_run:{...row.workflow_run, head_sha:'a'.repeat(40)}}]) {
      reject({...row, ...changed});
    }
    for (const extra of [{BACKEND:'cpp-ncg'}, {ARTIFACT_ID:''}, {ARTIFACT_DIGEST:''}, {MANIFEST_DIGEST:'e'.repeat(64)},
      {GITHUB_RUN_ATTEMPT:'1'}, {MLF_BOOTSTRAP_PRODUCER_ATTEMPT:''}]) reject(row, extra);
    const original = shellCalls('tools/release/download-artifact.sh 42 "$NAME" "$RUNNER_TEMP/legacy" "$GITHUB_SHA"',
      {env: {...env, NAME: row.name, ROW: JSON.stringify(row)}});
    assert.equal(original.status, 0, original.stderr);
    fs.appendFileSync(archive, 'modified ZIP');
    reject(row);
  } finally {
    fs.rmSync(temp, {recursive:true, force:true});
  }
});

check('hosted-guest', () => {
  const native = job(ci,'native');
  const upload = actionStep(native,'actions/upload-artifact');
  const expected = ['framework-direct/*.json*','guest-framework-source/**/*.json','guest-state-laws/**/*.json',
    'guest-state-laws/**/*.log','figure12-direct/*.json'];
  for (const path of expected) assert.ok(paths(upload).includes('.mlf-build/'+path));
  for (const adapter of ['guest-framework','guest-state-laws']) {
    const step = commandStep(native,'tools/testing/run.py '+adapter+' --');
    for (const optimizer_shard of ['','stdlib','patricia','graphs','shapes']) {
      assert.equal(selected(step,{matrix:{optimizer_shard}}),optimizer_shard === 'graphs');
    }
  }
});
check('resource-and-output-bounds', () => {
  const upload = actionStep(job(ci,'native'),'actions/upload-artifact');
  assert.ok(paths(upload).includes('.mlf-build/patricia-controls-guard/'));
  for (const root of ['patricia-*','int64-*','llp64-*']) for (const suffix of ['**/*.json','**/stdout','**/stderr','**/*.hs']) {
    assert.ok(paths(upload).includes(`.mlf-build/${root}/${suffix}`));
  }
  for (const suffix of ['**/*.stdout','**/*.stderr','**/*.mlfci','**/*.mlfco','**/*.queries','**/*.spec',
    '**/*.xterm-v6.bin','**/source/Probe.dump-*','**/actual-source/Separate.dump-*']) {
    assert.ok(paths(upload).includes(`.mlf-build/patricia-*/${suffix}`));
  }
});
check('async-platforms', () => {
  for (const name of ['native-runtime','async-language']) {
    for (const event_name of ['pull_request','merge_group','push','workflow_dispatch']) {
      assert.deepEqual(expression(job(ci,name).strategy.matrix.os,{github:{event_name}}),
        event_name === 'workflow_dispatch' ? ['ubuntu-24.04','macos-15'] : ['ubuntu-24.04']);
    }
  }
  commandStep(job(ci,'native-runtime'),'tools/testing/run.py native-build-tools');
  commandStep(job(ci,'native-runtime'),'tools/testing/run.py native-async-runtime');
  commandStep(job(ci,'native-runtime'),'tools/testing/run.py native-runtime-abi');
  const async = clone(job(ci,'async-language'));
  for (const step of async.steps) if (step.run) step.run = projectAdapterCommands(step.run);
  const scope = commandStep(async,'tools/release/async-change-scope.py');
  assert.ok(scope.id);
  const [scopeCall] = successfulCalls(scope.run);
  assert.ok(scopeCall.argv.includes('--expect-required'), 'admitted async jobs must not silently opt out');
  const commands = ['tools/shared/prepare_async_ghc.py','tests/fixtures/async-completion/check.sh',
    'tools/release/test-async-process.sh','tools/release/test-async-task.sh','tools/release/test-async-package.sh'];
  for (const command of commands) {
    const step = commandStep(async,command);
    for (const required of ['true','',undefined,'unknown','false']) {
      assert.equal(selected(step,{steps:{[scope.id]:{outputs:{required}}}}),required !== 'false');
    }
  }
  const archive = actionStep(async,'./.github/actions/linux-ghc-bindist');
  for (const os of ['Linux','macOS']) for (const required of ['true','false','']) {
    assert.equal(selected(archive,{steps:{[scope.id]:{outputs:{required}}},runner:{os}}),os === 'Linux' && required !== 'false');
  }
  for (const name of ['native-runtime','windows-runtime','native','frozen-build-benchmark','ncg-x86_64-m3-m4','win64-ncg-bundle','win64-ncg-qualify']) {
    assert.ok(!steps(job(ci,name)).some(step => (step.run || '').includes('async-change-scope')));
  }
});
check('native-and-publishing', () => {
  for (const workflow of [ci,qualify,frozenBench,frozenBenchNcg,nightly]) {
    assert.equal(workflow.permissions.contents,'read');
    for (const [id,entry] of Object.entries(workflow.jobs)) {
      assert.ok(!entry['continue-on-error']);
      assert.ok(!entry.permissions || entry.permissions.contents !== 'write');
      for (const step of steps(entry)) {
        if (workflow===ci && step.uses==='./.github/actions/prepare-backend-drivers') {
          if (id==='backends-suite') {
            assert.equal(step['continue-on-error'],true);
          } else {
            assert.ok(!step['continue-on-error']);
          }
        } else assert.ok(!step['continue-on-error']);
      }
    }
  }
  assert.deepEqual(frozenBench.on.push.branches, ['main']);
  assert.ok(frozenBench.on.workflow_dispatch);
  assert.equal(frozenBench.permissions.actions, 'read');
  assert.equal(frozenBench.concurrency['cancel-in-progress'], false);
  assert.deepEqual(Object.keys(frozenBench.jobs), ['benchmark'],
    'LLVM frozen-build-benchmark.yml must remain an independent single-job workflow');
  assert.deepEqual(Object.keys(frozenBenchNcg.on), ['push'],
    'frozen-build-benchmark-ncg.yml must trigger on main pushes only');
  assert.deepEqual(frozenBenchNcg.on.push.branches, ['main']);
  assert.equal(frozenBenchNcg.permissions.actions, 'read');
  assert.equal(frozenBenchNcg.concurrency['cancel-in-progress'], false);
  assert.deepEqual(Object.keys(frozenBenchNcg.jobs), ['benchmark-ncg'],
    'mlf-ncg trend must run in its own independent workflow/run_id');
  const benchCi = job(ci, 'frozen-build-benchmark');
  const benchMain = job(frozenBench, 'benchmark');
  const benchNcg = job(frozenBenchNcg, 'benchmark-ncg');
  const nightlyNcg = job(nightly, 'ncg-x86_64-m3-m4-full');
  // A different worker count makes the builder discard verified O2 objects.
  for (const hit of ['', 'false', 'true']) {
    const prepare = owner => {
      const restore = actionSteps(owner, './.github/actions/shared-ghc-cache')
        .find(s => s.with.kind === 'objects' && s.with.operation === 'restore');
      assert.equal(restore.with.optimization, '2');
      const step = commandStep(owner, 'tools/shared/build.py --bootstrap-only');
      const verified = render(step.env.VERIFIED_OBJECTS, {steps: {[restore.id]: {outputs: {hit}}}});
      return successfulCalls(step.run, {env: {VERIFIED_OBJECTS: verified}});
    };
    const published = prepare(job(ci, 'ghc-o2'));
    for (const consumer of [benchCi, benchMain, benchNcg, nightlyNcg]) assert.deepEqual(prepare(consumer), published);
  }
  const gate = commandStep(benchCi, 'tools/performance/frozen-build/benchmark.py');
  assert.ok(!gate.run.includes('--full-matrix'), 'Keep the matrix off the PR gate');
  const mainRun = commandStep(benchMain, 'tools/performance/frozen-build/benchmark.py');
  assert.deepEqual(frozenBench.on.workflow_dispatch.inputs.backend.options, ['llvm', 'mlf-ncg']);
  assert.equal(frozenBench.on.workflow_dispatch.inputs.backend.default, 'llvm');
  const mainUpload = actionStep(benchMain, 'actions/upload-artifact');
  const mainDispatch = commandStep(benchMain, 'tools/performance/frozen-build/dispatch.py');
  assert.equal(render(mainRun.env.BENCH_BACKEND, {inputs: {}}), 'llvm');
  for (const mode of ['trend', 'compare']) {
    for (const backend of ['llvm', 'mlf-ncg']) {
      const calls = successfulCalls(mainRun.run, {
        env: {
          BENCH_MODE: render(mainRun.env.BENCH_MODE, {inputs: {mode}}),
          BASE_REF: '',
          BENCH_BACKEND: render(mainRun.env.BENCH_BACKEND, {inputs: {backend}}),
          GITHUB_STEP_SUMMARY: '/step-summary',
        },
      });
      assert.equal(calls.length, 1);
      assert.ok(calls[0].argv.includes('--full-matrix'), 'Main and dispatch measure all four MLF lanes');
      const repeat = calls[0].argv.indexOf('--repeats');
      assert.equal(repeat >= 0 ? calls[0].argv[repeat + 1] : '1', mode === 'compare' ? '2' : '1');
      assert.equal(calls[0].argv[calls[0].argv.indexOf('--mode') + 1], mode);
      const hasSeed = calls[0].argv.includes('--seed-backend');
      const hasOutput = calls[0].argv.includes('--output-backend');
      if (backend === 'mlf-ncg') {
        assert.equal(calls[0].argv[calls[0].argv.indexOf('--seed-backend') + 1], 'mlf-ncg');
        assert.equal(calls[0].argv[calls[0].argv.indexOf('--output-backend') + 1], 'mlf-ncg');
      } else {
        assert.equal(hasSeed, false);
        assert.equal(hasOutput, false);
      }
      const artifactName = render(mainUpload.with.name, {inputs: {backend}, github: {run_id: '7', run_attempt: '1'}});
      assert.equal(artifactName, backend === 'mlf-ncg' ? 'frozen-build-trend-ncg-7-1' : 'frozen-build-trend-7-1');
    }
  }
  const badBench = shellCalls(mainRun.run, {
    env: {BENCH_MODE: 'trend', BASE_REF: '', BENCH_BACKEND: 'unsupported', GITHUB_STEP_SUMMARY: '/step-summary'},
  });
  assert.notEqual(badBench.status, 0, 'Unsupported BENCH_BACKEND must fail closed');
  assert.equal(badBench.calls.length, 0, 'Unsupported BENCH_BACKEND must not invoke benchmark.py');
  assert.equal(selected(mainDispatch, {github: {event_name: 'push', ref: 'refs/heads/main'}, inputs: {}, success: () => true}), true);
  assert.equal(selected(mainDispatch, {github: {event_name: 'push', ref: 'refs/heads/main'}, inputs: {backend: 'llvm'}, success: () => true}), true);
  assert.equal(selected(mainDispatch, {github: {event_name: 'push', ref: 'refs/heads/main'}, inputs: {backend: 'mlf-ncg'}, success: () => true}), false);
  assert.equal(selected(mainDispatch, {github: {event_name: 'workflow_dispatch', ref: 'refs/heads/main'}, inputs: {backend: 'llvm'}, success: () => true}), false);
  assert.equal(selected(mainDispatch, {github: {event_name: 'workflow_dispatch', ref: 'refs/heads/main'}, inputs: {backend: 'mlf-ncg'}, success: () => true}), false);
  assert.ok(!mainDispatch.run.includes('mlf-ncg') && !mainDispatch.run.includes('mlf-main-push-ncg'),
    'LLVM frozen-build-benchmark.yml dispatch must stay isolated from mlf-ncg');

  // Independent mlf-ncg trend workflow runs on main pushes only and dispatches mlf-main-push-ncg.
  const ncgRun = commandStep(benchNcg, 'tools/performance/frozen-build/benchmark.py');
  const ncgCalls = successfulCalls(ncgRun.run, {env: {GITHUB_STEP_SUMMARY: '/step-summary'}});
  assert.equal(ncgCalls.length, 1);
  assert.ok(ncgCalls[0].argv.includes('--full-matrix'));
  assert.equal(ncgCalls[0].argv[ncgCalls[0].argv.indexOf('--mode') + 1], 'trend');
  assert.equal(ncgCalls[0].argv[ncgCalls[0].argv.indexOf('--seed-backend') + 1], 'mlf-ncg');
  assert.equal(ncgCalls[0].argv[ncgCalls[0].argv.indexOf('--output-backend') + 1], 'mlf-ncg');
  const ncgUpload = actionStep(benchNcg, 'actions/upload-artifact');
  assert.equal(render(ncgUpload.with.name, {github: {run_id: '7', run_attempt: '1'}}), 'frozen-build-trend-ncg-7-1');
  const ncgDispatch = commandStep(benchNcg, 'tools/performance/frozen-build/dispatch.py');
  assert.equal(selected(ncgDispatch, {github: {event_name: 'push', ref: 'refs/heads/main'}, success: () => true}), true);
  assert.equal(selected(ncgDispatch, {github: {event_name: 'push', ref: 'refs/heads/topic'}, success: () => true}), false);
  assert.equal(selected(ncgDispatch, {github: {event_name: 'workflow_dispatch', ref: 'refs/heads/main'}, success: () => true}), false);
  assert.match(ncgDispatch.run, /tools\/performance\/frozen-build\/dispatch\.py\s+--backend=mlf-ncg\b/);
  assert.ok(ncgDispatch.run.includes('"mlf-main-push-ncg"'));
  const trendGroup = run_id => render(frozenBench.concurrency.group,
    {github: {ref: 'refs/heads/main', run_id, run_attempt: 1}});
  const ncgTrendGroup = run_id => render(frozenBenchNcg.concurrency.group,
    {github: {ref: 'refs/heads/main', run_id, run_attempt: 1}});
  assert.notEqual(trendGroup(1), trendGroup(2), 'Later main pushes must not replace pending measurements');
  assert.notEqual(ncgTrendGroup(1), ncgTrendGroup(2), 'Later main pushes must not replace pending mlf-ncg measurements');
  assert.notEqual(trendGroup(1), ncgTrendGroup(1), 'LLVM and mlf-ncg trend concurrency groups must be disjoint');
  for (const [event_name, labels] of [['pull_request', []], ['pull_request', [{name:'ci:full'}]], ['merge_group', []], ['push', []], ['workflow_dispatch', []]]) {
    for (const windows_runtime_only of [false, true]) {
      const expected = event_name === 'pull_request'
        ? labels.some(l => l.name === 'ci:full')
        : (event_name !== 'workflow_dispatch' || !windows_runtime_only);
      assert.equal(selected(benchCi, {github:{event_name, event:{pull_request:{labels}}}, inputs:{windows_runtime_only}}), expected);
    }
  }
  assert.deepEqual(job(qualify,'linux-tests').strategy.matrix.group,['unit','backends-shard-1','backends-shard-2','backends-shard-3','backends-shard-4','parity','packages','self-host']);
  assert.deepEqual(job(qualify,'mac-tests').strategy.matrix.group,['backends-shard-1','backends-shard-2','backends-shard-3','backends-shard-4','parity','packages','self-host']);
  for (const pkgJob of ['mac-package','linux-package']) {
    const dlStep = steps(job(qualify,pkgJob)).find(s => (s.run || '').includes('download-artifact.sh'));
    assert.ok(dlStep, pkgJob + ' missing download step');
    for (const shard of ['backends-shard-1','backends-shard-2','backends-shard-3','backends-shard-4']) {
      assert.ok(dlStep.run.includes(shard), pkgJob + ' missing ' + shard);
    }
  }
  for (const name of ['mac-port','mac-unit','linux-port','windows','benchmark-game','qualification-gate']) job(qualify,name);
  for (const value of [false,true]) {
    for (const name of ['mac-package','linux-package']) assert.equal(selected(job(qualify,name),{inputs:{build_packages:value}}),value);
    const windows = commandStep(job(qualify,'windows'),'package-windows.ps1');
    assert.equal(selected(windows,{inputs:{build_packages:value}}),value);
  }
  assert.equal(selected(job(qualify,'qualification-gate'),{failure:()=>true}),true);
  assert.equal(release.on.push,undefined);
  assert.equal(job(release,'qualification').uses,'./.github/workflows/native-qualification.yml');
  assert.equal(job(release,'qualification').with.build_packages,true);
  assert.deepEqual(list(job(release,'qualification').needs),['metadata']);
  assert.equal(render(job(release,'qualification').with.source,{needs:{metadata:{outputs:{source:'selected-sha'}}}}),'selected-sha');
  assert.equal(steps(job(release,'metadata')).some(step => step.run?.includes('tools/release/check.sh')),false);
  commandStep(job(qualify,'metadata'),'tools/release/check.sh');
  const standalone = commandStep(job(readWorkflow('formatter-compatibility'),'formatter-compatibility'),'python-testing-manifest-snapshot');
  for (const event_name of ['workflow_dispatch','push','pull_request']) {
    assert.equal(selected(standalone,{github:{event_name}}),event_name==='workflow_dispatch');
  }
  assert.deepEqual(list(job(release,'publish').needs),['metadata','qualification']);
  const divTemp = fs.mkdtempSync(path.join(os.tmpdir(), 'mlf-native-ci-divisor-'));
  try {
    // Regression guard: preparePortTarget hashes GC_FREE_SPACE_DIVISOR into its cache key,
    // so `port` and `port-prepare-*` must pick identical divisors on <= 8 GiB hosts.
    const fakeBin = path.join(divTemp, 'fake-bin');
    fs.mkdirSync(path.join(divTemp, 'tools/release'), {recursive: true});
    fs.mkdirSync(path.join(divTemp, '.mlf-build/bin'), {recursive: true});
    fs.mkdirSync(fakeBin, {recursive: true});
    fs.copyFileSync('tools/release/native-ci.sh', path.join(divTemp, 'tools/release/native-ci.sh'));
    fs.chmodSync(path.join(divTemp, 'tools/release/native-ci.sh'), 0o755);
    for (const rel of ['tools/release/native-environment.sh', 'tools/release/qualification-jobs.sh']) {
      fs.writeFileSync(path.join(divTemp, rel), ':\n', {mode: 0o644});
    }
    for (const rel of ['tools/release/shared-candidate.sh', 'mlfpkg']) {
      fs.writeFileSync(path.join(divTemp, rel), '#!/bin/sh\nexit 0\n', {mode: 0o755});
    }
    fs.writeFileSync(path.join(fakeBin, 'uname'), '#!/bin/sh\necho Darwin\n', {mode: 0o755});
    fs.writeFileSync(path.join(fakeBin, 'sysctl'), '#!/bin/sh\necho "$FAKE_MEM_BYTES"\n', {mode: 0o755});
    fs.writeFileSync(path.join(divTemp, '.mlf-build/bin/compiler-tests'),
      '#!/bin/sh\nprintf "%s %s %s\n" "$1" "${GC_FREE_SPACE_DIVISOR:-}" "${MLF_TEST_MATRIX_GC_DIVISOR:-}" > "$CAPTURE_FILE"\n',
      {mode: 0o755});
    const probeDivisor = (group, memBytes) => {
      const cap = path.join(divTemp, `cap-${group}-${memBytes}.txt`);
      const env = {...process.env, PATH: fakeBin + path.delimiter + process.env.PATH,
        FAKE_MEM_BYTES: String(memBytes), CAPTURE_FILE: cap, MLF_CI_SHARED_CANDIDATE: '1',
        MLF_COMPILER: '/fake/emlf', MLF_PACKAGE_MANAGER: '/fake/mlfpkg', GC_FREE_SPACE_DIVISOR: '1'};
      delete env.MLF_TEST_MATRIX_GC_DIVISOR;
      delete env.MLF_SOURCE_SMOKE_RUNNER;
      delete env.MLF_TEST_RUNTIME_PROFILE;
      delete env.MLF_BACKEND;
      execFileSync('bash', [path.join(divTemp, 'tools/release/native-ci.sh'), group], {env, stdio: 'pipe'});
      const [g, gc, matrix] = fs.readFileSync(cap, 'utf8').trim().split(' ');
      assert.equal(g, group);
      return {gc, matrix};
    };
    const smallPort = probeDivisor('port', 7516192768);
    assert.deepEqual(smallPort, {gc: '2', matrix: '2'});
    for (const shard of ['StateTypes', 'SolverReuse', 'InferenceConformance', 'other']) {
      assert.deepEqual(probeDivisor('port-prepare-' + shard, 7516192768), smallPort);
    }
    assert.deepEqual(probeDivisor('backends-shard-1', 7516192768), {gc: '4', matrix: '4'});
    assert.deepEqual(probeDivisor('port', 17179869184), {gc: '1', matrix: '1'});
    assert.deepEqual(probeDivisor('port-prepare-StateTypes', 17179869184), {gc: '1', matrix: '1'});
    // Regression guard: a fail-fast failure in `native-ci.sh unit` must print
    // verified-passed, failed/incomplete, and masked suites so downstream
    // unexecuted suites are never silently mistaken for passes.
    fs.writeFileSync(path.join(divTemp, '.mlf-build/bin/compiler-tests'),
      '#!/bin/sh\nmkdir -p .mlf-build/compiler-tests/unit\n' +
      'printf \'{"suites":{"regex":{"ok":true}}}\n\' > .mlf-build/compiler-tests/unit/verification.json\n' +
      'printf "FAIL harness/sample\n" > .mlf-build/compiler-tests/unit/harness.log\nexit 1\n',
      {mode: 0o755});
    const unitEnv = {...process.env, PATH: fakeBin + path.delimiter + process.env.PATH,
      FAKE_MEM_BYTES: '17179869184', MLF_CI_SHARED_CANDIDATE: '1',
      MLF_COMPILER: '/fake/emlf', MLF_PACKAGE_MANAGER: '/fake/mlfpkg', GC_FREE_SPACE_DIVISOR: '1'};
    delete unitEnv.MLF_BACKEND;
    const unitRes = spawnSync('bash', [path.join(divTemp, 'tools/release/native-ci.sh'), 'unit'],
      {cwd: divTemp, env: unitEnv, encoding: 'utf8'});
    assert.equal(unitRes.status, 1);
    assert.match(unitRes.stderr, /=== unit fail-fast suite summary \(exit=1\) ===/);
    assert.match(unitRes.stderr, /verified_passed: regex\b/);
    assert.match(unitRes.stderr, /failed_or_incomplete: harness\b/);
    assert.match(unitRes.stderr, /not_executed_masked: test-framework core-crates core-solver core-language core-modules core figure12/);
  } finally {
    fs.rmSync(divTemp, {recursive: true, force: true});
  }
});
check('bench-llvm-passes', () => {
  // Both benchmark backend transports must execute the exact same lite LLVM
  // pass pipeline, and disable LLVM 22+'s standalone 1-iteration instcombine
  // fixpoint abort (which fails on valid GC-root IR across collecting calls).
  const cSource = fs.readFileSync('tools/bench/llvm-backend.c', 'utf8');
  const jsSource = fs.readFileSync('tools/bench/configure-backend.cjs', 'utf8');
  const cMatches = [...cSource.matchAll(/"(globaldce,[^"]+)"/g)].map(m => m[1]);
  const jsMatches = [...jsSource.matchAll(/const passes='(globaldce,[^']+)';/g)].map(m => m[1]);
  assert.equal(cMatches.length, 1, 'expected one pass pipeline in tools/bench/llvm-backend.c');
  assert.equal(jsMatches.length, 1, 'expected one pass pipeline in tools/bench/configure-backend.cjs');
  assert.equal(cMatches[0], jsMatches[0], 'llvm-backend.c and configure-backend.cjs pass pipelines differ');
  assert.match(cMatches[0], /(?:^|[,(])instcombine<no-verify-fixpoint>(?:[,)]|$)/,
    'bench pass pipeline must use instcombine<no-verify-fixpoint> for LLVM 22+ compatibility');
  assert.doesNotMatch(cMatches[0], /(?:^|[,(])instcombine(?:[,)]|$)/,
    'bench pass pipeline must not contain bare instcombine');
});
console.log('PR/main/release workflow semantics passed.');
