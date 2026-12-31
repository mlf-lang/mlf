// Execute the workflow's shell routing with private fixtures and recording
// tools. The policy observes calls, environments and outcomes, not shell text.
import fs from 'node:fs';
import os from 'node:os';
import path from 'node:path';
import {isDeepStrictEqual} from 'node:util';
import assert from 'node:assert/strict';
import {spawnSync} from 'node:child_process';
import {projectAdapterCommands} from './workflow-test-adapters.mjs';
import {releaseTestCase, releaseTestEvent} from './test-events.mjs';
import {parseWorkflow, readWorkflow, job, steps, commandStep, actionStep, paths, list, selected,
  render, expression, clone, reformatted} from './workflow-model.mjs';
import {shellCalls, successfulCalls, requireFailurePropagation} from './workflow-shell.mjs';

const workflow = readWorkflow('ci');
const projected = value => {
  const copy = clone(value);
  for (const entry of Object.values(copy.jobs)) for (const step of steps(entry)) {
    if (step.run) step.run = projectAdapterCommands(step.run);
  }
  return copy;
};
const composite = name => parseWorkflow(fs.readFileSync('.github/actions/'+name+'/action.yml','utf8')).runs;
const native = value => job(value,'native');
const preparationRoles=['routine','parity'];
const shardJobs={native:[1,2,3]};
const smokeJobs=[...Object.keys(shardJobs),...preparationRoles.map(role=>role+'-checks'),'optimizer'];
const allLegs=value=>smokeJobs.flatMap(id=>job(value,id).strategy.matrix.include);
const command = (value, needle) => commandStep(native(value),needle);
const campaignStep = (value, group) => {
  const matches=steps(native(value)).filter(step=>/compiler-tests\b/.test(step.run || '') &&
    new RegExp('\\b'+group+'\\s+--manager\\b').test(step.run || ''));
  assert.equal(matches.length,1,'Exactly one hosted '+group+' campaign');return matches[0];
};
const sorted = calls => calls.map(call => JSON.stringify(call)).sort();
const argvCalls = (step, context = {}, options = {}) => successfulCalls(render(step.run,context), {shell:step.shell,...options});
const context = (matrix, outcomes = {}, cancelled = false) => ({matrix, cancelled:()=>cancelled,
  steps:Object.fromEntries(Object.entries(outcomes).map(([id,outcome]) => [id,{outcome}]))});
const inFixture = action => {
  const root = fs.mkdtempSync(path.join(fs.realpathSync(os.tmpdir()),'mlf-ci-routing-'));
  try { return action(root); } finally { fs.rmSync(root,{recursive:true,force:true}); }
};
const option = (argv, flag) => {
  assert.equal(argv.filter(value => value === flag).length,1,'One '+flag+' argument');
  return argv[argv.indexOf(flag)+1];
};
const parseParallelTasks = call => {
  const argv = call.argv;
  assert.deepEqual(argv.slice(0,3),['python3','-B','tools/shared/run_parallel_steps.py']);
  let i = 3;
  let jobs = null;
  while (i < argv.length && argv[i] !== '--task') {
    if (argv[i] === '--jobs') {
      jobs = positive(argv[i+1], 'parallel --jobs');
      assert.ok(jobs <= 4, 'CI parallel step runner must not oversubscribe 4-vCPU runners');
      i += 2;
    } else if (argv[i] === '--cancel-grace') {
      assert.ok(Number(argv[i+1]) > 0, 'invalid --cancel-grace');
      i += 2;
    } else {
      assert.fail('Unexpected run_parallel_steps.py option: ' + argv[i]);
    }
  }
  assert.ok(jobs !== null, 'CI run_parallel_steps.py invocation must declare explicit --jobs');
  const tasks = [];
  const names = new Set();
  while (i < argv.length) {
    assert.equal(argv[i], '--task', 'Expected --task token');
    const name = argv[i+1];
    assert.ok(name && !names.has(name), 'Duplicate or empty parallel task name: ' + name);
    names.add(name);
    i += 2;
    let slots = 1, weight = 1;
    const after = [];
    while (i < argv.length && argv[i] !== '--') {
      if (argv[i] === '--slots') { slots = positive(argv[i+1], name + ' --slots'); i += 2; }
      else if (argv[i] === '--weight') {
        weight = Number(argv[i+1]);
        assert.ok(Number.isSafeInteger(weight) && weight >= 0, name + ' --weight must be non-negative');
        i += 2;
      } else if (argv[i] === '--after') { after.push(argv[i+1]); i += 2; }
      else assert.fail('Unexpected task option: ' + argv[i]);
    }
    assert.ok(slots <= jobs, `Task ${name} slots (${slots}) exceed --jobs (${jobs})`);
    assert.equal(argv[i], '--', 'Missing -- for task ' + name);
    i += 1;
    const end = argv.indexOf('--end-task', i);
    assert.ok(end > i, 'Missing --end-task or empty command for task ' + name);
    tasks.push({name, slots, weight, after, argv: argv.slice(i, end)});
    i = end + 1;
  }
  assert.ok(tasks.length > 0, 'run_parallel_steps.py requires at least one task');
  for (const task of tasks) {
    for (const dep of task.after) {
      assert.ok(names.has(dep) && dep !== task.name, `Invalid --after ${dep} on task ${task.name}`);
    }
  }
  return {jobs, tasks};
};
const expandStepCalls = calls => calls.flatMap(call =>
  call.argv[2] === 'tools/shared/run_parallel_steps.py'
    ? parseParallelTasks(call).tasks.map(task => ({...call, argv: task.argv, task}))
    : [call]);
const positive = (value, label) => {
  const number = Number(value);
  assert.ok(Number.isSafeInteger(number) && number > 0, label + ' must be a positive integer');
  return number;
};
const enclosingSeconds = (value, step = {}) => {
  const jobSeconds = positive(native(value)['timeout-minutes'], 'Job timeout') * 60;
  const stepSeconds = step['timeout-minutes'] === undefined ? jobSeconds :
    positive(step['timeout-minutes'], 'Step timeout') * 60;
  assert.ok(stepSeconds <= jobSeconds, 'A step must fit within its job budget');
  return stepSeconds;
};
const parseWatchdog = (argv, outerSeconds, requireOutputBound = false) => {
  assert.deepEqual(argv.slice(0,3),['python3','-B','tools/shared/resource_watchdog.py']);
  const allowed = new Set(['--seconds','--address-space-mib','--rss-mib','--disk-free-mib','--max-output-mib']);
  const seen = new Map();
  let i = 3;
  while (i < argv.length && argv[i].startsWith('-')) {
    const flag = argv[i];
    assert.ok(allowed.has(flag), 'Disallowed or unexpected resource_watchdog.py option: ' + flag);
    assert.ok(!seen.has(flag), 'Duplicate resource_watchdog.py option: ' + flag);
    assert.ok(i + 1 < argv.length, 'Missing value for ' + flag);
    seen.set(flag, positive(argv[i + 1], flag));
    i += 2;
  }
  for (const required of ['--seconds','--address-space-mib','--rss-mib','--disk-free-mib']) {
    assert.ok(seen.has(required), 'Missing required resource_watchdog.py option: ' + required);
  }
  if (requireOutputBound) assert.ok(seen.has('--max-output-mib'), 'Missing required --max-output-mib');
  const seconds = seen.get('--seconds');
  assert.ok(seconds < outerSeconds, 'The watchdog must finish before its enclosing timeout');
  assert.ok(seen.get('--rss-mib') <= seen.get('--address-space-mib'), 'RSS must fit within the address-space limit');
  assert.ok(i < argv.length && !argv[i].startsWith('-'), 'Missing resource_watchdog.py output directory');
  const outDir = argv[i];
  const inner = argv.slice(i + 1);
  assert.ok(inner.length > 0, 'Missing inner command after resource_watchdog.py output directory');
  return {seconds, outDir, inner, options: seen};
};
const guard = (argv, outerSeconds, requireOutputBound = false) =>
  parseWatchdog(argv, outerSeconds, requireOutputBound).seconds;
const expectProducerQuery = query => {
  const good = {complete:true,producer_host:'GHC',typecheck_only:false};
  for (const [change, status] of [[{},0],[{complete:false},1],[{producer_host:'MLF'},1],[{typecheck_only:true},1]]) {
    const result=spawnSync('jq',['-e',query],{input:JSON.stringify({...good,...change}),encoding:'utf8'});
    assert.equal(result.status,status,result.stderr);
  }
};
const fixtureProgram = (root, name, variables=[]) => {
  const filename=path.join(root,'.mlf-build/shared-ghc/bin',name);
  fs.mkdirSync(path.dirname(filename),{recursive:true});
  fs.writeFileSync(filename, '#!/bin/bash\nprintf \'%s\\0\' "$(($# + 1))" '+name+' "$@" '+
    variables.map(variable=>'"${'+variable+'-}"').join(' ')+ ' >&3\n'+
    'if [ "$(printf \'%s\\037\' '+name+' "$@")" = "$MLF_WORKFLOW_FAIL_ARGUMENTS" ]; then exit 73; fi\n');
  fs.chmodSync(filename,0o755);
};

function verifyContextInputs(value) {
  const entry=native(value);
  const datatype=command(value,'tools/performance/datatype-context/run_controls.py');
  const digest='a'.repeat(64);
  const receipt='.mlf-build/datatype-context/receipt.json';
  inFixture(root=>{
    const output=path.join(root,'outputs');
    const options={env:{GITHUB_OUTPUT:output},
      stubs:'sha256sum() { [[ "$1" == "'+receipt+'" ]] && echo "'+digest+'  $1"; }'};
    const calls=argvCalls(datatype,{},options);
    assert.equal(fs.readFileSync(output,'utf8').trim(),'receipt='+digest);
    requireFailurePropagation(datatype.run,options,calls);
  });
  for(const suite of ['contract-context','sparse-contracts']) {
    const consumer=command(value,'tools/performance/'+suite+'/run_controls.py');
    assert.ok(entry.steps.indexOf(datatype)<entry.steps.indexOf(consumer));
    const actual=render(consumer.env.DATATYPE_DIGEST,{steps:{[datatype.id]:{outputs:{receipt:digest}}}});
    const calls=argvCalls(consumer,{},{env:{DATATYPE_DIGEST:actual}});
    assert.equal(calls.length,1);
    assert.deepEqual(calls[0].argv.slice(-3),['--reuse-datatype',receipt,digest]);
  }
}

function verifyPartition(value) {
  const entry = native(value);
  enclosingSeconds(value);
  assert.equal(entry.strategy['fail-fast'],false);
  assert.ok(!entry['continue-on-error']);
  // These retired public entrypoints bypass the bounded composite campaign.
  // Keep this narrow invocation policy; display text and comments are harmless.
  for (const step of entry.steps) assert.doesNotMatch(step.run || '',
    /^\s*python3?(?:\s+-[A-Za-z]+)*\s+['"]?tools\/shared\/test_direct(?:_crc_successor|_bounded)?\.py(?:['"]?)(?=\s|$)/m,
    'The native job must use the maintained composite direct-test entrypoint');

  assert.ok(Object.keys(entry.strategy.matrix).every(key=>['include','exclude'].includes(key)));
  assert.deepEqual(entry.strategy.matrix.exclude || [],[]);
  const optimizer=job(value,'optimizer'), upstream=job(value,'ghc-o2');
  const optimizerShards=['stdlib','patricia','graphs','shapes'];
  assert.deepEqual(new Set(list(entry.needs)),new Set(['ghc-o2','backends-suite']));
  assert.deepEqual(list(job(value,'backends-suite').needs),['ghc-o2']);
  assert.deepEqual(list(optimizer.needs),['ghc-o2']);
  assert.equal(optimizer.strategy['fail-fast'],false);
  assert.equal(optimizer['continue-on-error'],undefined);
  assert.equal(upstream.needs,undefined);
  assert.equal(upstream['continue-on-error'],undefined);
  assert.equal(value.jobs['ghc-o0'],undefined);
  for (const retired of ['lifecycle-checks','native-parity','native-lifecycle']) {
    assert.equal(value.jobs[retired],undefined,'Retired split job must remain absent: '+retired);
  }
  for (const [owner,shards] of Object.entries(shardJobs)) {
    const worker=job(value,owner);
    assert.deepEqual(new Set(list(worker.needs)),new Set(['ghc-o2','backends-suite']));
    assert.deepEqual(worker.strategy.matrix.include.map(leg=>[leg.backend_shard,leg.suite,leg.optimization]).sort(),
      shards.map(n=>[n,n===1?'routine':'backends-'+n,'2']).sort());
    assert.deepEqual(Object.keys(worker.outputs).sort(),shards.map(n=>'shard_'+n).sort());
  }
  for (const role of preparationRoles) {
    const worker=job(value,role+'-checks');
    assert.deepEqual(list(worker.needs),['ghc-o2']);
    const [{suite,preparation,optimization,backend_shard,optimizer_shard}]=worker.strategy.matrix.include;
    assert.equal(worker.strategy.matrix.include.length,1);
    assert.deepEqual([suite,preparation,optimization,backend_shard,optimizer_shard],['checks-'+role,role,'2',0,'']);
  }
  assert.deepEqual(optimizer.strategy.matrix.include.map(leg=>[leg.suite,leg.optimization,leg.optimizer_shard]),
    optimizerShards.map(shard=>['optimizer-'+shard,'2',shard]));
  assert.deepEqual(Object.keys(optimizer.outputs).sort(),optimizerShards.map(shard=>'optimizer_'+shard).sort());
  const legs=allLegs(value);
  for (const id of smokeJobs) {
    const worker=job(value,id);
    assert.ok(!worker['continue-on-error']);
    assert.deepEqual(worker.strategy.matrix.exclude || [],[]);
  }
  for (const [event_name, labels] of [['pull_request', []], ['pull_request', [{name:'ci:full'}]], ['merge_group', []], ['push', []], ['workflow_dispatch', []]]) {
    for (const windows_runtime_only of [false,true]) {
      const fullAllowed = event_name === 'pull_request'
        ? labels.some(l => l.name === 'ci:full')
        : (event_name !== 'workflow_dispatch' || !windows_runtime_only);
      for (const id of ['ghc-o2','native-runtime']) {
        assert.equal(selected(job(value,id),{github:{event_name,event:{pull_request:{labels}}},inputs:{windows_runtime_only}}),
          event_name !== 'workflow_dispatch' || !windows_runtime_only);
      }
      for (const id of ['native',...preparationRoles.map(role=>role+'-checks'),'optimizer']) {
        assert.equal(selected(job(value,id),{github:{event_name,event:{pull_request:{labels}}},inputs:{windows_runtime_only}}),
          fullAllowed);
      }
    }
  }
  const install=actionStep(entry,'./.github/actions/shared-ghc-install');
  const producer=command(value,'.producer_host ==');
  const receive=actionStep(entry,'./.github/actions/shared-ghc-receive');
  const checkout=actionStep(entry,'actions/checkout');
  assert.equal(checkout.if,undefined);
  for (const [owner,level] of [[upstream,'2']]) {
    const installed=actionStep(owner,'./.github/actions/shared-ghc-install');
    const built=commandStep(owner,'--bootstrap-only');
    const regeneration=commandStep(owner,'tools/shared/generate_builtin_evidence.py');
    assert.ok(owner.steps.indexOf(installed)<owner.steps.indexOf(built));
    assert.ok(owner.steps.indexOf(built)<owner.steps.indexOf(regeneration));
    const restore=owner.steps.find(step=>step.with?.kind==='objects' && step.with?.operation==='restore');
    assert.ok(restore && owner.steps.indexOf(restore)<owner.steps.indexOf(built));
    assert.ok(!steps(owner).some(step => step.run?.includes('clang-19')));
    const consumerPilot=commandStep(entry,'--reuse-shared-o2');
    const installConsumer=commandStep(entry,'apt-get install -y clang-19');
    const control=job(value,'async-language');
    const independent=commandStep(control,'tools/shared/prepare_async_ghc.py');
    const oracleScripts=['tests/fixtures/async-completion/check.sh','tools/release/test-async-package.sh'];
    const pilotSuites=oracleScripts.map(script=>commandStep(entry,script));
    const join=commandStep(entry,'--slurpfile proof');
    const localJoin=commandStep(control,'--slurpfile proof');
    assert.equal(localJoin.run,join.run);
    assert.equal(join.env.ASYNC_ROUTE,'shared-o2');
    assert.equal(localJoin.env.ASYNC_ROUTE,'local-build');
    assert.equal(localJoin.if,independent.if);
    assert.ok(control.steps.indexOf(localJoin)>control.steps.indexOf(commandStep(control,oracleScripts[1])));
    const pilotSteps=[installConsumer,receive,consumerPilot,...pilotSuites,join];
    assert.deepEqual(pilotSteps,entry.steps.filter(s=>pilotSteps.includes(s)));
    assert.ok(entry.steps.indexOf(installConsumer)<entry.steps.indexOf(receive));
    assert.ok(entry.steps.indexOf(receive)<entry.steps.indexOf(consumerPilot));
    for (const event_name of ['pull_request','push','merge_group','workflow_dispatch']) {
      for (const labels of [[],['ci:async-parity'],['ci:full'],['ci:full','ci:async-parity']]) {
        const github={event_name,event:{pull_request:{labels:labels.map(name=>({name}))}}};
        const pilot=render(value.env.ASYNC_O2_PILOT,{github});
        const active=event_name==='pull_request' && labels.length===2;
        assert.equal(pilot,String(active)); // ci:skip is enforced by the enclosing job.
        const env={ASYNC_O2_PILOT:pilot};
        for (const matrix of allLegs(value)) for (const step of [consumerPilot,installConsumer,...pilotSuites,join]) {
          assert.equal(selected(step,{env,matrix}),active && matrix.preparation==='parity');
        }
      }
    }
    const pilotCC=value.env.ASYNC_O2_PILOT_PRODUCER_CC;
    const runnerClang='/usr/lib/llvm-19/bin/clang';
    assert.equal(pilotCC,'/usr/bin/cc');
    const installArgs={commands:['sudo']};
    const installCalls=argvCalls(installConsumer,{},installArgs);
    assert.deepEqual(installCalls,[{argv:['sudo','apt-get','install','-y','clang-19']}]);
    requireFailurePropagation(installConsumer.run,installArgs,installCalls);
    const pilotEnv={env:{ASYNC_O2_PILOT_PRODUCER_CC:pilotCC}};
    const prep=argvCalls(consumerPilot,{},pilotEnv);
    assert.deepEqual(prep,[{argv:['python3','-B','tools/shared/prepare_async_ghc.py','--reuse-shared-o2',
      '--optimization','2','--clang',runnerClang,'--producer-cc',pilotCC,'--build-dir','.mlf-build/async-o2-pilot']}]);
    requireFailurePropagation(consumerPilot.run,pilotEnv,prep);
    for (const os of ['Linux','macOS']) for (const pilot of ['true','false']) {
      const options={env:{...pilotEnv.env,RUNNER_OS:os,ASYNC_O2_PILOT:pilot}};
      const calls=argvCalls(independent,{},options);
      assert.deepEqual(calls,[{argv:['python3','-B','tools/shared/prepare_async_ghc.py',
        '--build-dir','.mlf-build/async-ghc','--clang','clang','--optimization','2',
        ...(os==='Linux' && pilot==='true'?['--producer-cc',pilotCC]:[])]}]);
      requireFailurePropagation(independent.run,options,calls);
    }
    // Execute the registered fixture invocations and their receipt checks on both routes.
    for (const backend of ['mlf-ncg', 'llvm']) {
      for (const [jobEntry,dir,out,binPath] of [
        [entry,'.mlf-build/async-o2-pilot','.mlf-build/async-o2-pilot/oracles','/usr/lib/llvm-19/bin:/nonexistent'],
        [control,'.mlf-build/async-ghc','.mlf-build','/nonexistent']]) {
        const compiler=path.join(process.cwd(),dir,'bin/emlf'), manager=path.join(process.cwd(),dir,'bin/mlfpkg');
        const [language,packages]=oracleScripts.map(script=>commandStep(jobEntry,script));
        for (const [step,expected] of [[language,[
          ['tests/fixtures/async-completion/check.sh','--language-only','--backend='+backend],
          ['tools/release/test-async-process.sh','--backend='+backend,compiler,out+'/async-process-parity'],
          ['tools/release/test-async-task.sh','--backend='+backend,compiler,out+'/async-task-parity']]],
          [packages,[['tools/release/test-async-package.sh','--backend='+backend,compiler,manager,out+'/async-package-parity']]]]) {
          const options={env:{...step.env,MLF_CI_BACKEND:backend},commands:['bash','jq'],
            variables:['EMLF','MLF_ASYNC_COMPLETION_BUILD_DIR','MLF_ASYNC_SOURCE_COMPILE_TIMEOUT','PATH']};
          const calls=argvCalls(step,{},options), fixtures=calls.filter(c=>c.argv[0]==='bash');
          assert.deepEqual(fixtures.map(c=>c.argv.slice(1)),expected);
          assert.ok(fixtures.every(c=>c.PATH===binPath));
          if (step===language) {
            assert.equal(fixtures[0].EMLF,compiler);
            assert.equal(fixtures[0].MLF_ASYNC_COMPLETION_BUILD_DIR,out+'/async-completion-gate');
            assert.deepEqual(fixtures.slice(1).map(c=>c.MLF_ASYNC_SOURCE_COMPILE_TIMEOUT),['1800','2100']);
          }
          requireFailurePropagation(step.run,options,calls);
        }
      }
    }
    inFixture(root=>{
      const dirs=['async-completion-gate','async-process-parity','async-task-parity','async-package-parity'];
      const sha=letter=>letter.repeat(64), id=letter=>({sha256:sha(letter)});
      const proof={complete:true,route:'shared-o2',archive_sha256:sha('a'),compiler:id('b'),
        manager:id('c'),runner:id('d'),runner_clang:id('e')};
      const results=step=>[
        {source_native_fixtures:1,clang_sha256:sha('e')},
        {panic_cleanup_cases:1,clang_sha256:sha('e')},
        {whitebox_cases:1}, // Task records its compiler, not Clang.
        {cache_replay:true,clang_sha256:sha('e'),manager_sha256:sha('c'),runner_sha256:sha('d')},
      ].map((fields,i)=>({...fields,complete:true,compiler_sha256:sha('b'),observations:{stdout:sha('1')},
        work:path.join(root,step.env.ASYNC_RESULTS,dirs[i],'run.example')}));
      const receipts=results(join);
      const write=(rel,data)=>{
        const file=path.join(root,rel);
        if (data===undefined) return fs.rmSync(file,{force:true});
        fs.mkdirSync(path.dirname(file),{recursive:true});
        fs.writeFileSync(file,[].concat(data).map(item=>JSON.stringify(item)).join('\n'));
      };
      const check=(p,rs,pass,step=join)=>{
        write(step.env.ASYNC_TOOLS+'/async-tools.json',p);
        dirs.forEach((dir,i)=>write(step.env.ASYNC_RESULTS+'/'+dir+'/result.json',rs[i]));
        const env={PATH:process.env.PATH,GITHUB_WORKSPACE:root,...step.env};
        if (step===join) env.SHARED_DIGEST=sha('a');
        const result=spawnSync('/bin/bash',['-e','-c',step.run],{cwd:root,encoding:'utf8',env});
        assert.equal(result.status===0,pass,result.stderr);
      };
      check(proof,receipts,true);
      const local={...proof,route:'local-build'};
      delete local.archive_sha256;
      check(local,results(localJoin),true,localJoin);
      check(proof,results(localJoin),false,localJoin);
      check(local,receipts,false,localJoin); // Even identical tool hashes cannot mix routes.
      check(undefined,receipts,false);
      check([proof,proof],receipts,false);
      for (const [i,r] of receipts.entries()) {
        for (const replacement of [undefined,[],[r,r],{...r,observations:{}},receipts[(i+1)%dirs.length]]) {
          check(proof,receipts.map((item,j)=>i===j?replacement:item),false);
        }
      }
      // Both report interpreter + LLVM. Rewriting a Process path cannot make it a Task proof.
      check(proof,receipts.map((r,i)=>i===2?{...receipts[1],work:r.work}:r),false);
      check(proof,receipts.map((r,i)=>i===2?{...r,clang_sha256:sha('f')}:r),false);
      check(proof,receipts.map((r,i)=>i===1?{...r,work:receipts[2].work}:r),false);
      for (const wrong of [{route:'local-build'},{complete:false},{archive_sha256:sha('f')},{compiler:{}}])
        check({...proof,...wrong},receipts,false);
      for (const [i,fields] of receipts.entries()) for (const key of Object.keys(fields)) {
        check(proof,receipts.map((r,j)=>j!==i?r:{...r,[key]:key==='complete'?false:sha('f')}),false);
      }
    });
    const pilotEvidence=actionStep(entry,'actions/upload-artifact');
    assert.ok(paths(pilotEvidence).includes('.mlf-build/async-o2-pilot/oracles/**/*.json'));
    assert.ok(paths(pilotEvidence).includes('.mlf-build/async-o2-pilot/async-tools.json'));
    for(const hit of ['true','false','']) for(const pilot of ['true','false']) {
      const actual=render(built.env.VERIFIED_OBJECTS,{steps:{[restore.id]:{outputs:{hit}}}});
      const options={env:{RUNNER_TEMP:'/tmp/cache',VERIFIED_OBJECTS:actual,ASYNC_O2_PILOT:pilot},commands:['python3']};
      const calls=argvCalls(built,{},options);
      const args=['python3','tools/shared/build.py','--bootstrap-only','--optimization',level,'--ghc-jobs','4',
        '--build-dir','.mlf-build/shared-ghc'];
      assert.deepEqual(calls,[{argv:hit==='true'?[...args,'--object-cache','/tmp/cache/prior-objects']:args}]);
      requireFailurePropagation(built.run,options,calls);
    }
    for (const failed of [false,true]) for (const outcome of ['success','failure','skipped']) {
      assert.equal(selected(regeneration,{steps:{[built.id]:{outcome}},failure:()=>failed}),failed && outcome==='failure');
    }
    const regenerationCalls=argvCalls(regeneration);
    assert.equal(regenerationCalls.length,1);
    const ownerSeconds=positive(owner['timeout-minutes'],'Job timeout')*60;
    const regenStepSeconds=regeneration['timeout-minutes']===undefined?ownerSeconds:positive(regeneration['timeout-minutes'],'Step timeout')*60;
    assert.ok(regenStepSeconds<=ownerSeconds);
    const regenerationBudget=guard(regenerationCalls[0].argv,regenStepSeconds,true);
    for (const [flag,expected] of [['--root',process.cwd()],['--build-receipt','.mlf-build/shared-ghc/receipt.json']]) {
      assert.equal(option(regenerationCalls[0].argv,flag),expected);
    }
    assert.ok(positive(option(regenerationCalls[0].argv,'--timeout'),'Generator timeout') < regenerationBudget,
      'Generation must finish before its watchdog');
  }
  assert.ok(entry.steps.indexOf(receive)<entry.steps.indexOf(producer));
  assert.ok(entry.steps.indexOf(producer)<entry.steps.indexOf(command(value,'tools/performance/crate-query-graph/verify.py')));
  for (const leg of legs) {
    assert.equal(selected(install,{matrix:leg}),!!leg.optimizer_shard || ['routine','parity'].includes(leg.preparation));
    assert.equal(selected(receive,{matrix:leg}),true);
    assert.equal(selected(producer,{matrix:leg}),true);
    const calls=argvCalls(producer,{matrix:leg},{commands:['jq']});
    assert.equal(calls.length,1);
    assert.deepEqual([calls[0].argv[0],calls[0].argv[1],calls[0].argv[3]],['jq','-e','.mlf-build/shared-ghc/receipt.json']);
    expectProducerQuery(calls[0].argv[2]);
    requireFailurePropagation(render(producer.run,{matrix:leg}),{commands:['jq']},calls);
  }
  const routine=['tests/shared-host/run.py','tools/release/source-smoke.sh',
    'tools/shared/run_direct.py','tools/shared/test_figure12_direct.py','tools/release/test-tuple-list.sh',
    'tools/release/native-ci.sh pr-smoke','tools/shared/test_build_strategies.py',
    'tests/ncg-x86_64-encode/run.py'];
  const optimizedShards={
    'tools/performance/datatype-context/run_controls.py':'graphs',
    'tools/performance/contract-context/run_controls.py':'graphs',
    'tools/performance/sparse-contracts/run_controls.py':'graphs',
    'tools/performance/patricia/run_suite.py':'patricia',
    'tools/performance/int64/run_llp64.py':'patricia',
    'tools/performance/int64/run_controls.py':'patricia',
    'tools/performance/map-policy/run_controls.py':'shapes',
    'tools/performance/crate-query-graph/verify.py':'shapes',
    'tools/performance/crate-query-graph/source_checks.py':'shapes',
    'tools/shared/test_source_context_cache.py':'shapes',
    'tools/shared/test_recursive_managed.py':'shapes',
    'tools/shared/test_artifact_binary.py':'graphs',
    'tools/shared/test_guest_framework.py':'graphs',
    'tools/shared/test_guest_state_laws.py':'graphs',
    'tools/shared/test_io_action_sharing.py':'graphs',
    'tools/shared/test_header_validation_adapter.py':'graphs',
  };
  const optimized=Object.keys(optimizedShards);
  verifyContextInputs(value);
  for (const leg of legs) {
    for (const name of routine) assert.equal(selected(command(value,name),{matrix:leg}),leg.preparation==='routine',name);
    for (const [name,shard] of Object.entries(optimizedShards)) {
      assert.equal(selected(command(value,name),{matrix:leg}),leg.optimizer_shard===shard,name);
    }
  }
  // The full invocation includes host classes, tuple CLI and producer receipts.
  // Keep exactly one owner, including after a shard or display name change.
  const framework=command(value,'tools/shared/test_framework_direct.py');
  for (const leg of legs) assert.equal(selected(framework,{matrix:leg}),leg.optimizer_shard==='graphs');
  const frameworkOuterCalls=argvCalls(framework,{matrix:legs.find(leg=>leg.optimizer_shard==='graphs')});
  const frameworkCalls=expandStepCalls(frameworkOuterCalls).filter(call=>call.argv.includes('tools/shared/test_framework_direct.py'));
  assert.equal(frameworkCalls.length,1);
  const frameworkArgv=[...frameworkCalls[0].argv];
  assert.ok(positive(option(frameworkArgv,'--suite-timeout'),'Framework timeout') < enclosingSeconds(value,framework),
    'The framework must finish before its enclosing timeout');
  frameworkArgv.splice(frameworkArgv.indexOf('--suite-timeout'),2);
  assert.deepEqual(frameworkArgv,['python3','tools/shared/test_framework_direct.py',
    '--build-receipt','.mlf-build/shared-ghc/receipt.json','--output','.mlf-build/framework-direct','--suite','all']);
  requireFailurePropagation(framework.run,{},frameworkOuterCalls);
  for (const script of ['tools/shared/test_artifact_binary_modular.py']) {
    const step=command(value,script);
    const calls=argvCalls(step);
    for (const flags of [['-B'],['-O','-B']]) assert.equal(calls.filter(call=>JSON.stringify(call.argv)===JSON.stringify(['python3',...flags,script])).length,1);
    for (const leg of legs) assert.equal(selected(step,{matrix:leg}),leg.optimizer_shard==='graphs');
    assert.ok(entry.steps.indexOf(step) < entry.steps.indexOf(install));
  }
  const metadata=job(value,'metadata');
  for (const script of ['tools/shared/test_generate_builtin_evidence.py','tools/release/test-ghc-install-cleanup.py']) {
    const calls=argvCalls(commandStep(metadata,script));
    assert.deepEqual(sorted(calls),sorted([['-B'],['-O','-B']].map(flags=>({argv:['python3',...flags,script]}))));
  }
  const parallelMetaStep=commandStep(metadata,'tools/shared/test_run_parallel_steps.py');
  const parallelMetaCalls=argvCalls(parallelMetaStep);
  assert.deepEqual(sorted(parallelMetaCalls),sorted(
    ['tools/shared/test_run_parallel_steps.py','tests/ncg-win64-qualify/test_emit_parallel.py']
      .flatMap(script=>[['-W','error::ResourceWarning','-B'],['-W','error::ResourceWarning','-O','-B']]
        .map(flags=>({argv:['python3',...flags,script]})))));
  requireFailurePropagation(parallelMetaStep.run,{},parallelMetaCalls);
  const campaign=command(value,'runtime/mlf_build_runner.c');
  const parity=campaignStep(value,'parity');
  const lifecycle=command(value,'--locked test --target lifecycle');
  const coreSolver=command(value,'build --target core-solver');
  assert.ok(!coreSolver['continue-on-error']);
  const baseLibrary=command(value,'build --target base-library');
  assert.ok(!baseLibrary['continue-on-error']);
  const arrowSynonym=command(value,'tools/shared/test_arrow_type_synonym.py');
  assert.ok(!arrowSynonym['continue-on-error']);
  const derivingVia=command(value,'tools/shared/test_deriving_via.py');
  assert.ok(!derivingVia['continue-on-error']);
  const backends=command(value,'tools/testing/backend_shard.py');
  assert.ok(!backends['continue-on-error']);
  const receiveSuite=actionStep(entry,'./.github/actions/receive-backend-suite');
  assert.ok(receiveSuite.id && !receiveSuite['continue-on-error']);
  assert.ok(entry.steps.indexOf(receiveSuite)<entry.steps.indexOf(backends));
  const indexvec=command(value,'tests/indexvec/run.py');
  assert.ok(campaign.id && parity.id && lifecycle.id && coreSolver.id && baseLibrary.id && arrowSynonym.id && derivingVia.id && backends.id);
  const drivers=actionStep(entry,'./.github/actions/prepare-backend-drivers');
  assert.ok(drivers.id && entry.steps.indexOf(drivers)<entry.steps.indexOf(receiveSuite));
  for (const owner of Object.keys(shardJobs)) {
    const worker=job(value,owner);
    for (const {backend_shard} of worker.strategy.matrix.include) {
      const outputs={['shard_'+backend_shard]:String(backend_shard)};
      const ctx={steps:{[backends.id]:{outputs}}};
      const published=Object.fromEntries(Object.entries(worker.outputs)
        .map(([key,value])=>[key,expression(value,ctx)]).filter(([,value])=>value));
      assert.deepEqual(published,outputs,'Only the completed selection publishes a job output');
    }
  }
  const states=['success','failure','skipped','cancelled'];
  for (const leg of legs) for (const cancelled of [false,true]) for (const state of states) {
    const enabled=!cancelled && state==='success';
    const ctx=context(leg,{[producer.id]:state,[campaign.id]:state,[drivers.id]:state,[receiveSuite.id]:state},cancelled);
    assert.equal(selected(campaign,ctx),enabled && !leg.optimizer_shard);
    assert.equal(selected(parity,ctx),enabled && leg.preparation==='parity');
    assert.equal(selected(lifecycle,ctx),enabled && leg.preparation==='parity');
    assert.equal(selected(coreSolver,ctx),enabled && leg.preparation==='parity');
    assert.equal(selected(baseLibrary,ctx),enabled && leg.preparation==='parity');
    assert.equal(selected(arrowSynonym,ctx),enabled && leg.preparation==='parity');
    assert.equal(selected(derivingVia,ctx),enabled && leg.preparation==='parity');
    assert.ok(!drivers['continue-on-error']);
    assert.equal(selected(drivers,ctx),enabled && !!leg.backend_shard);
    assert.equal(selected(receiveSuite,ctx),enabled && !!leg.backend_shard);
    assert.equal(selected(backends,ctx),enabled && !!leg.backend_shard);
    assert.equal(selected(indexvec,ctx),enabled && leg.optimizer_shard==='graphs');
    for (const [step,prerequisite] of [[campaign,producer],[drivers,campaign],[parity,campaign],
                                      [lifecycle,campaign],[lifecycle,producer],
                                      [coreSolver,campaign],[coreSolver,producer],
                                      [baseLibrary,campaign],[baseLibrary,producer],
                                      [arrowSynonym,campaign],[arrowSynonym,producer],
                                      [derivingVia,campaign],[derivingVia,producer],
                                      [receiveSuite,campaign],[backends,receiveSuite],[backends,campaign]]) {
      if (state==='success') continue;
      const outcomes=Object.fromEntries([producer,campaign,drivers,receiveSuite].map(s=>[s.id,'success']));
      outcomes[prerequisite.id]=state;
      assert.equal(selected(step,context(leg,outcomes,cancelled)),false,'Require '+prerequisite.id+' before '+step.id);
    }
  }
  // A failed driver preparation still leaves the hosted selection and its first error observable.
  for (const leg of legs.filter(leg=>leg.backend_shard)) {
    const outcomes={[campaign.id]:'success',[drivers.id]:'failure',[receiveSuite.id]:'success'};
    const afterDriver={...context(leg,outcomes),success:()=>false,failure:()=>true};
    assert.equal(selected(receiveSuite,afterDriver),true);
    assert.equal(selected(backends,afterDriver),true);
  }
  // Failed parity, lifecycle, core-solver, or base-library checks still leave downstream diagnostics observable in parity-checks.
  for (const leg of legs.filter(leg=>leg.preparation==='parity')) {
    const afterParity={...context(leg,{[producer.id]:'success',[campaign.id]:'success',[parity.id]:'failure'}),success:()=>false,failure:()=>true};
    assert.equal(selected(lifecycle,afterParity),true);
    assert.equal(selected(coreSolver,afterParity),true);
    assert.equal(selected(baseLibrary,afterParity),true);
    assert.equal(selected(arrowSynonym,afterParity),true);
    assert.equal(selected(derivingVia,afterParity),true);
    const afterLifecycle={...context(leg,{[producer.id]:'success',[campaign.id]:'success',[parity.id]:'success',[lifecycle.id]:'failure'}),success:()=>false,failure:()=>true};
    assert.equal(selected(coreSolver,afterLifecycle),true);
    assert.equal(selected(baseLibrary,afterLifecycle),true);
    assert.equal(selected(arrowSynonym,afterLifecycle),true);
    assert.equal(selected(derivingVia,afterLifecycle),true);
    const afterCoreSolver={...context(leg,{[producer.id]:'success',[campaign.id]:'success',[parity.id]:'success',[lifecycle.id]:'success',[coreSolver.id]:'failure'}),success:()=>false,failure:()=>true};
    assert.equal(selected(baseLibrary,afterCoreSolver),true);
    assert.equal(selected(arrowSynonym,afterCoreSolver),true);
    assert.equal(selected(derivingVia,afterCoreSolver),true);
    const afterBaseLibrary={...context(leg,{[producer.id]:'success',[campaign.id]:'success',[parity.id]:'success',[lifecycle.id]:'success',[coreSolver.id]:'success',[baseLibrary.id]:'failure'}),success:()=>false,failure:()=>true};
    assert.equal(selected(arrowSynonym,afterBaseLibrary),true);
    assert.equal(selected(derivingVia,afterBaseLibrary),true);
    const afterArrow={...context(leg,{[producer.id]:'success',[campaign.id]:'success',[parity.id]:'success',[lifecycle.id]:'success',[coreSolver.id]:'success',[baseLibrary.id]:'success',[arrowSynonym.id]:'failure'}),success:()=>false,failure:()=>true};
    assert.equal(selected(derivingVia,afterArrow),true);
  }
  const receipt=command(value,'verified=passed');
  const fixtures=command(value,'tools/shared/test_figure12_direct.py');
  const roleSteps={routine:[fixtures],parity:[parity,lifecycle,coreSolver,baseLibrary,arrowSynonym,derivingVia]};
  const allRoleSteps=Object.values(roleSteps).flat();
  for (const leg of legs) {
    const matrix={preparation:'',...leg};
    assert.equal(selected(receipt,{matrix}),!!leg.preparation);
    if (!leg.preparation) continue;
    assert.ok(!receipt['continue-on-error']);
    const worker=job(value,leg.preparation+'-checks');
    assert.deepEqual(Object.keys(worker.outputs),['verified']);
    assert.equal(expression(worker.outputs.verified,{steps:{[receipt.id]:{outputs:{verified:'actual-receipt'}}}}),'actual-receipt');
    for (const requiredStep of roleSteps[leg.preparation]) for (const state of states) {
      const outcomes=Object.fromEntries(allRoleSteps.map(step=>[step.id,'success']));
      outcomes[requiredStep.id]=state;
      outcomes[drivers.id]='failure'; // The extra cache seed cannot veto completed routine checks.
      const verified=render(receipt.env.VERIFIED,context(leg,outcomes));
      inFixture(root=>{
        const output=path.join(root,'output');
        const result=spawnSync('/bin/bash',['-e','-c',receipt.run],{env:{PATH:process.env.PATH,VERIFIED:verified,GITHUB_OUTPUT:output}});
        assert.equal(result.status===0,state==='success');
        assert.equal(fs.existsSync(output)?fs.readFileSync(output,'utf8'):'',state==='success'?'verified=passed\n':'');
      });
    }
  }
  assert.ok(entry.steps.indexOf(campaign)<entry.steps.indexOf(parity) && entry.steps.indexOf(parity)<entry.steps.indexOf(lifecycle) && entry.steps.indexOf(lifecycle)<entry.steps.indexOf(coreSolver) && entry.steps.indexOf(coreSolver)<entry.steps.indexOf(baseLibrary) && entry.steps.indexOf(baseLibrary)<entry.steps.indexOf(arrowSynonym) && entry.steps.indexOf(arrowSynonym)<entry.steps.indexOf(derivingVia) && entry.steps.indexOf(derivingVia)<entry.steps.indexOf(backends));
  assert.ok(entry.steps.indexOf(command(value,'tools/shared/test_figure12_direct.py'))<entry.steps.indexOf(lifecycle));
  for (const name of optimized) assert.ok(entry.steps.indexOf(command(value,name))<entry.steps.indexOf(indexvec));
  assert.ok(entry.steps.indexOf(command(value,'tools/shared/test_io_action_sharing.py'))<entry.steps.indexOf(command(value,'tools/shared/test_artifact_binary.py')));
  assert.deepEqual(argvCalls(indexvec).map(call=>call.argv),[['python3','-B','tests/indexvec/run.py','--compiler','.mlf-build/shared-ghc/bin/emlf','--build-receipt','.mlf-build/shared-ghc/receipt.json','--output','.mlf-build/indexvec-controls']]);
  const upload=actionStep(entry,'actions/upload-artifact');
  assert.equal(upload.with['include-hidden-files'],true);
  assert.equal(selected(upload,{failure:()=>true,cancelled:()=>true,success:()=>false}),true);
  for (const matrix of legs) assert.equal(render(upload.with.name,{matrix}),
    'source-smoke-evidence-ghc-O'+matrix.optimization+'-'+matrix.suite);
  assert.equal(new Set(legs.map(matrix=>render(upload.with.name,{matrix}))).size,legs.length);
  for (const pattern of ['compiler-tests/**/*.json*','compiler-tests/**/*.stderr','shared-ghc/receipt.json',
    'source-smoke/*.log*','shared-host-contracts/receipt.json','direct-host-tests/build-receipts-report.*.events.jsonl','ghc-install-cleanup.json','tuple-list-runtime/','figure12-direct/*.stderr',
    'arrow-type-synonym/**/*.json',
    'deriving-via/**/*.json',
    ...['interpreter.out','interpreter.err','llvm.out','llvm.err','mlf-ncg.out','mlf-ncg.err','emit.err'].map(extension=>'compiler-tests/parity/parity/*.'+extension)]) {
    assert.ok(paths(upload).includes('.mlf-build/'+pattern),'Retain failure diagnostics: '+pattern);
  }
  assert.ok(entry.steps.indexOf(receipt)<entry.steps.indexOf(upload),
    'Publish the completed role before its diagnostic upload can fail');
  for (const step of allRoleSteps) assert.ok(entry.steps.indexOf(step)<entry.steps.indexOf(receipt));
  assert.ok(entry.steps.indexOf(framework)<entry.steps.indexOf(indexvec));
  for (const step of routine.map(name=>command(value,name))) {
    assert.ok(entry.steps.indexOf(step)<entry.steps.indexOf(drivers),'Preserve the routine checks’ original cache state');
  }
}

const directExpected = [
  ...['normal', 'optimized'].map(mode => ({
    argv: ['python3', ...(mode === 'optimized' ? ['-O'] : []), '-B', 'tools/shared/test_crc_process_supervisor.py'],
    MLF_CRC_TEST_EVIDENCE: '.mlf-build/crc-supervisor-controls/' + mode, MLF_DIRECT_TEST_EVIDENCE: ''
  })),
  ...['utf8_batch_contract', 'utf8_batch_worker', 'candidate_batch_contract', 'candidate_batch_worker']
    .flatMap(name => [[], ['-O']].map(flags => ({
      argv: ['python3', ...flags, '-B', 'tools/shared/test_' + name + '.py'],
      MLF_CRC_TEST_EVIDENCE: '', MLF_DIRECT_TEST_EVIDENCE: ''
    }))),
  ...['normal', 'optimized'].map(mode => ({
    argv: ['python3', ...(mode === 'optimized' ? ['-O'] : []), '-B', 'tools/shared/test_direct_managed.py'],
    MLF_CRC_TEST_EVIDENCE: '', MLF_DIRECT_TEST_EVIDENCE: '.mlf-build/direct-supervisor-controls/' + mode
  })),
  {argv: ['python3', '-B', 'tools/shared/run_direct.py', '--bin-dir', '.mlf-build/shared-ghc/bin',
    '--build-receipt', '.mlf-build/shared-ghc/receipt.json', '--output', '.mlf-build/direct-host-tests'],
    MLF_CRC_TEST_EVIDENCE: '', MLF_DIRECT_TEST_EVIDENCE: ''}
];
function verifyDirect(value) {
  const step=command(value,'tools/shared/run_direct.py');
  const options={variables:['MLF_CRC_TEST_EVIDENCE','MLF_DIRECT_TEST_EVIDENCE']};
  const calls=argvCalls(step,{},options);
  assert.deepEqual(sorted(calls),sorted(directExpected));
  assert.deepEqual(calls.at(-1),directExpected.at(-1),'The direct runner follows its process and batch controls');
  requireFailurePropagation(step.run,options,calls);
}
function verifyGuarded(value) {
  const names=['tools/performance/patricia/run_suite.py','tools/performance/int64/run_llp64.py',
    'tools/performance/int64/run_controls.py','tools/performance/crate-query-graph/verify.py','tools/performance/crate-query-graph/source_checks.py',
    'tools/shared/test_artifact_binary.py'];
  for (const step of new Set(names.map(name=>command(value,name)))) {
    const options={stubs:'pkg-config() { printf "/fixture/lib\\n"; }\ntest() { return 0; }'};
    const outerCalls=argvCalls(step,{},options);
    const calls=expandStepCalls(outerCalls);
    for (const name of names.filter(name=>step.run.includes(name))) {
      const [script,...tokens]=name.split(' ');
      const matches=calls.filter(call=>call.argv.includes(script) && tokens.every(token=>call.argv.includes(token)));
      assert.equal(matches.length,script==='tools/performance/int64/run_controls.py'?3:1,name);
      for (const call of matches) guard(call.argv,enclosingSeconds(value,step),
        script.includes('crate-query-graph') || script==='tools/shared/test_artifact_binary.py');
      if (script==='tools/performance/int64/run_controls.py') {
        assert.deepEqual(matches.map(call=>option(call.argv,'--suite')).sort(),['host','legacy','native']);
      }
      if (script==='tools/performance/patricia/run_suite.py') {
        const argv=matches[0].argv;
        const args=argv.slice(argv.indexOf(script)+1);
        assert.equal(option(args,'--mode'),'standalone');
        assert.equal(option(args,'--producer'),'.mlf-build/shared-ghc');
        assert.equal(option(args,'--source'),process.cwd());
        assert.equal(option(args,'--ghc-jobs'),'4');
        assert.equal(option(args,'--output'),'.mlf-build/patricia-controls');
        assert.equal(args.length,10,'Run the complete Patricia inventory without local selectors');
      }
      if (script==='tools/shared/test_artifact_binary.py') {
        const {inner}=parseWatchdog(matches[0].argv,enclosingSeconds(value,step),true);
        const outputDir=option(inner,'--output');
        assert.deepEqual(inner,['python3','-B','tools/shared/test_artifact_binary.py',
          '--source-root',process.cwd(),
          '--build-receipt','.mlf-build/shared-ghc/receipt.json',
          '--clang','clang',
          '--partial-write-sink','/dev/full',
          '--output',outputDir],'artifact-binary-native inner argv must match exact contract');
      }
    }
    requireFailurePropagation(step.run,options,outerCalls);
  }
  const map=command(value,'tools/performance/map-policy/run_controls.py');
  const options={variables:['MAP_POLICY_SOURCE']};
  const calls=argvCalls(map,{},options);
  assert.equal(calls.length,3);
  assert.deepEqual(sorted(calls.slice(0,2)),sorted([['-B'],['-O','-B']].map(flags=>({argv:['python3',...flags,'tools/performance/map-policy/test_prepare_map_policy.py'],MAP_POLICY_SOURCE:process.cwd()}))));
  guard(calls[2].argv,enclosingSeconds(value,map));
  assert.equal(option(calls[2].argv,'--source'),process.cwd());
  assert.equal(option(calls[2].argv,'--producer'),'.mlf-build/shared-ghc');
  requireFailurePropagation(map.run,options,calls);
}
function verifyHeader(value) {
  const step=command(value,'tools/shared/test_header_validation_adapter.py');
  const outerCalls=argvCalls(step);
  const expanded=expandStepCalls(outerCalls);
  const headerCalls=expanded.filter(call=>call.argv.includes('tools/shared/test_header_validation_adapter.py'));
  const nativeLibCalls=expanded.filter(call=>call.argv.includes('tools/shared/test_native_library.py'));
  assert.equal(headerCalls.length,2);
  assert.equal(nativeLibCalls.length,1);
  const pure=[['-B'],['-O','-B']].map(flags=>({argv:['python3',...flags,'tools/shared/test_header_validation_adapter.py']}));
  assert.deepEqual(sorted(headerCalls.map(c=>({argv:c.argv}))),sorted(pure));
  assert.deepEqual(nativeLibCalls[0].argv,['python3','tools/shared/test_native_library.py',
    '--build-receipt','.mlf-build/shared-ghc/receipt.json',
    '--output','.mlf-build/native-library','--clang','clang']);
  if (nativeLibCalls[0].task) {
    const byName=Object.fromEntries(expanded.map(c=>[c.task.name,c]));
    assert.deepEqual(Object.keys(byName).sort(),[
      'artifact-binary-native','framework-direct','guest-framework','guest-state-laws',
      'header-validation-normal','header-validation-opt','native-library',
    ],'optimizer-graphs parallel step must contain the exact 7 reviewed qualification tasks');
    for (const [name,call] of Object.entries(byName)) {
      assert.equal(call.task.slots,1,name + ' must charge 1 slot');
    }
    const headerNames=headerCalls.map(c=>c.task.name).sort();
    assert.deepEqual([...nativeLibCalls[0].task.after].sort(),headerNames,
      'native-library must wait for both header validation adapter checks');
    assert.deepEqual(byName['guest-framework'].argv,['python3','tools/shared/test_guest_framework.py',
      '--build-receipt','.mlf-build/shared-ghc/receipt.json','--output','.mlf-build/guest-framework-source']);
    assert.deepEqual(byName['guest-state-laws'].argv,['python3','tools/shared/test_guest_state_laws.py',
      '--build-receipt','.mlf-build/shared-ghc/receipt.json','--output','.mlf-build/guest-state-laws']);
  }
  requireFailurePropagation(step.run,{},outerCalls);
}
function verifyUnprojectedGuards(value) {
  // Projection consumes the separator, so inspect the original adapter argv.
  inFixture(root=>{
    fs.mkdirSync(path.join(root,'tools/release'),{recursive:true});
    fs.writeFileSync(path.join(root,'tools/release/native-environment.sh'),'');
    for (const owner of smokeJobs) {
      const step=findAdapter(value,'deriving-via',owner);
      assert.deepEqual(argvCalls(step,{},{cwd:root}).map(call=>call.argv),[
        ['python3','-B','tools/testing/run.py','deriving-via','--',
          '--build-receipt','.mlf-build/shared-ghc/receipt.json','--output','.mlf-build/deriving-via'],
      ]);
    }
  });
  // Check raw (pre-projection) workflow commands across ALL independent smoke
  // jobs so --inherit-process-group or strict watchdog prefixes cannot be
  // weakened in native, optimizer, or any preparation job.
  const seenKeys=new Set();
  let checked=0;
  for (const id of smokeJobs) {
    const entry=job(value,id);
    const jobSeconds=positive(entry['timeout-minutes'],id + ' timeout') * 60;
    for (const step of entry.steps) {
      if (!step.run || !step.run.includes('tools/shared/resource_watchdog.py')) continue;
      const stepSeconds=step['timeout-minutes']===undefined ? jobSeconds : positive(step['timeout-minutes'], 'Step timeout') * 60;
      const key=jobSeconds + ':' + stepSeconds + ':' + step.run;
      if (seenKeys.has(key)) continue;
      seenKeys.add(key);
      const options={stubs:'pkg-config() { printf "/fixture/lib\\n"; }\ntest() { return 0; }\nsha256sum() { printf "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa  %s\\n" "$1"; }',
        variables:['MAP_POLICY_SOURCE'],env:{DATATYPE_DIGEST:'a'.repeat(64),GITHUB_OUTPUT:'/dev/null'}};
      const expanded=expandStepCalls(argvCalls(step,{},options));
      for (const call of expanded) {
        if (call.argv[2]!=='tools/shared/resource_watchdog.py') continue;
        const {inner}=parseWatchdog(call.argv,stepSeconds);
        if (inner[0]==='python3' && inner[1]==='-B' && inner[2]==='tools/testing/run.py') {
          assert.equal(inner[3],'--inherit-process-group',
            `${id}: every resource_watchdog.py invocation of tools/testing/run.py must pass --inherit-process-group`);
          checked+=1;
        }
      }
    }
  }
  assert.ok(checked>=10,'Expected to audit all watchdog-wrapped tools/testing/run.py invocations across smoke jobs');
}
function verifyRoutineParallel(value) {
  const step=command(value,'tests/ncg-x86_64-encode/run.py');
  inFixture(root=>{
    fs.mkdirSync(path.join(root,'tools/release'),{recursive:true});
    fs.writeFileSync(path.join(root,'tools/release/native-environment.sh'),'');
    fixtureProgram(root,'emlf',['MLF_BUILD_RUNNER']);
    const probeBin=path.join(root,'.mlf-build/ncg-x86_64-probe');
    fs.mkdirSync(probeBin,{recursive:true});
    for (const name of ['parts-normal','parts-profile']) {
      fs.writeFileSync(path.join(probeBin,name),
        '#!/bin/bash\nif [ "$1" = "4" ]; then printf "28\\n28\\n"; else printf -- "-15\\n-15\\n"; fi\n');
      fs.chmodSync(path.join(probeBin,name),0o755);
    }
    const stubs=[
      'command() { if [ "$1" = "-v" ]; then case "$2" in llvm-objdump) printf "/usr/bin/llvm-objdump\\n";; ghc) printf "/usr/bin/ghc\\n";; clang) printf "/usr/bin/clang\\n";; *) return 1;; esac; return 0; fi; builtin command "$@"; }',
      'clang() { if [ "$1" = "--version" ]; then printf "clang version 19\\n"; else printf "x86_64-pc-linux-gnu\\n"; fi; }',
      'head() { IFS= read -r _ || true; }',
      'rm() { :; }',
      'mkdir() { :; }',
      'cmp() { :; }',
      'sha256sum() { :; }',
      'nm() { printf "mlf.parts.a t 0\\nmlf.parts.b t 0\\nmlf.parts.c t 0\\n"; }',
      // Drain nm's output so pipefail cannot turn an early reader exit into SIGPIPE.
      'awk() { while IFS= read -r _; do :; done; }',
      'test() { return 0; }',
    ].join('\n');
    const options={cwd:root,env:{MLF_CI_BACKEND:'mlf-ncg'},commands:['python3'],
      variables:['MLF_BUILD_RUNNER'],stubs};
    const outerCalls=argvCalls(step,{},options);
    const parallelCalls=outerCalls.filter(c=>c.argv[2]==='tools/shared/run_parallel_steps.py');
    const emlfCalls=outerCalls.filter(c=>c.argv[0]==='emlf');
    assert.equal(parallelCalls.length,1);
    assert.equal(emlfCalls.length,2,'Parts.hs normal + MLF_NCG_PROFILE determinism probe must remain intact');
    const toolset=root+'/.mlf-build/shared-ghc/bin';
    const emlf=toolset+'/emlf';
    const runtimeC=root+'/runtime/mlf_runtime.c';
    assert.equal(parallelCalls[0].MLF_BUILD_RUNNER,toolset+'/mlf-build-runner');
    const {jobs,tasks}=parseParallelTasks(parallelCalls[0]);
    assert.ok(jobs>=1 && jobs<=4);
    const byName=Object.fromEntries(tasks.map(t=>[t.name,t]));
    const expected={
      'build-strategies':{slots:2,argv:['python3','-B','tools/shared/test_build_strategies.py',
        '--backend=mlf-ncg','--compiler',emlf,'--manager',toolset+'/mlfpkg']},
      'direct-package':{slots:1,argv:['python3','-B','tests/direct-package/run.py',
        '--emlf',emlf,'--mlfpkg',toolset+'/mlfpkg','--runner',toolset+'/mlf-build-runner','--clang','/usr/bin/clang']},
      'ncg-x86_64-encode':{slots:1,argv:['python3','-B','tests/ncg-x86_64-encode/run.py','--ghc','/usr/bin/ghc']},
      'ncg-machine':{slots:1,argv:['python3','-B','tests/ncg-machine/run.py',emlf,'--ghc','/usr/bin/ghc']},
      'ncg-runtime':{slots:1,argv:['python3','-B','tests/ncg-runtime/run.py',emlf,'--ghc','/usr/bin/ghc']},
      'ncg-constants':{slots:1,argv:['python3','-B','tests/ncg-constants/run.py',emlf,runtimeC]},
      'ncg-effects':{slots:1,argv:['python3','-B','tests/ncg-effects/run.py',emlf,runtimeC]},
      'ncg-effects-results':{slots:1,argv:['python3','-B','tests/ncg-effects/results.py',emlf,runtimeC]},
      'ncg-tail-padding':{slots:1,argv:['python3','-B','tests/ncg-tail-padding/run.py',emlf,runtimeC]},
      'ncg-curry':{slots:1,argv:['python3','-B','tests/ncg-curry/run.py',emlf,'--ghc','/usr/bin/ghc']},
      'ncg-entry':{slots:1,argv:['python3','-B','tests/ncg-entry/run.py',emlf,'--ghc','/usr/bin/ghc']},
    };
    assert.deepEqual(Object.keys(byName).sort(),Object.keys(expected).sort());
    for (const [name,spec] of Object.entries(expected)) {
      assert.equal(byName[name].slots,spec.slots,name + ' slot mismatch');
      assert.deepEqual(byName[name].argv,spec.argv,name + ' exact argv mismatch');
    }
    requireFailurePropagation(step.run,options,outerCalls);
  });
}
function verifyInstall(value) {
  for (const arch of ['x86_64', 'aarch64']) inFixture(root=>{
    const staging='ghc-9.14.1-' + arch + '-unknown-linux';
    const unpacked=path.join(root,staging);
    fs.mkdirSync(unpacked,{recursive:true}); fs.mkdirSync(path.join(root,'ghc/bin'),{recursive:true});
    fs.writeFileSync(path.join(unpacked,'configure'), '#!/bin/bash\nprintf \'%s\\0\' "$(($# + 1))" configure "$@" >&3\n');
    fs.chmodSync(path.join(unpacked,'configure'),0o755);
    fs.writeFileSync(path.join(root,'ghc/bin/ghc'),'#!/bin/bash\nprintf \'%s\\0\' "$(($# + 1))" ghc "$@" >&3\nprintf \'%s\\n\' "$FIXTURE_GHC_VERSION"\n');
    fs.chmodSync(path.join(root,'ghc/bin/ghc'),0o755);
    const action=composite('shared-ghc-install');
    const step=commandStep(action,'tools/release/cleanup-ghc-install.py');
    const archive=actionStep(action,'./.github/actions/linux-ghc-bindist');
    for(const hit of ['true','false']) for(const candidate of [step,archive]) {
      assert.equal(selected(candidate,{steps:{prefix:{outputs:{hit}}}}),hit!=='true');
    }
    assert.ok(action.steps.indexOf(archive)<action.steps.indexOf(step));
    const STAGING=render(step.env.STAGING, {steps:{[archive.id]:{outputs:{staging}}}});
    assert.equal(STAGING, staging);
    const options={cwd:root,env:{STAGING,RUNNER_TEMP:root,GITHUB_PATH:path.join(root,'path'),FIXTURE_GHC_VERSION:'9.14.1'},commands:['sudo','tar','make','python3']};
    const calls=argvCalls(step,{},options);
    const installed=calls.findIndex(call=>JSON.stringify(call.argv)===JSON.stringify(['make','install']));
    const cleanup=calls.findIndex(call=>call.argv.includes('tools/release/cleanup-ghc-install.py'));
    assert.ok(installed>=0 && cleanup>installed,'Cleanup follows completed installation');
    const configured=calls.findIndex(call=>call.argv[0]==='configure');
    assert.ok(configured>=0 && configured<installed);
    assert.deepEqual(calls[configured].argv,['configure','--prefix='+root+'/ghc']);
    const version=calls.findIndex(call=>call.argv[0]==='ghc');
    assert.ok(version>installed && version<cleanup);
    assert.deepEqual(calls[version].argv,['ghc','--numeric-version']);
    const wrong=shellCalls(step.run,{...options,env:{...options.env,FIXTURE_GHC_VERSION:'9.12.2'}});
    assert.notEqual(wrong.status,0);
    assert.ok(!wrong.calls.some(call=>call.argv.includes('tools/release/cleanup-ghc-install.py')),
      'A wrong installed version must fail before cleanup');

    assert.deepEqual(calls[cleanup].argv,['python3','-B','tools/release/cleanup-ghc-install.py','--receipt','.mlf-build/ghc-install-cleanup.json']);
    requireFailurePropagation(step.run,options,[calls[installed],calls[cleanup]]);
  });
}
function verifyIo(value) {
  inFixture(root=>{
    const step=command(value,'tools/shared/test_io_action_sharing.py');
    enclosingSeconds(value,step);
    const options={cwd:root,commands:['python3']};
    const calls=argvCalls(step,{},options);
    assert.deepEqual(calls.map(call=>call.argv),[
      ['python3','-B','tools/shared/test_io_action_sharing.py','--build-receipt','.mlf-build/shared-ghc/receipt.json',
        '--output','.mlf-build/io-action-sharing','--clang','clang','--native'],
    ]);
    requireFailurePropagation(step.run,options,calls);
  });
}
function verifyCampaignCalls(value) {
  inFixture(root=>{
    const variables=['MLF_BUILD_RUNNER','MLF_PACKAGE_MANAGER'];
    for (const name of ['compiler-tests','mlfpkg']) fixtureProgram(root,name,variables);
    fs.mkdirSync(path.join(root,'tools/release'),{recursive:true});
    fs.writeFileSync(path.join(root,'tools/release/native-environment.sh'),'# Environment setup is covered by its own controls.\n');
    const toolset=root+'/.mlf-build/shared-ghc/bin';
    for (const ciBackend of ['mlf-ncg', 'llvm']) {
      const step=campaignStep(value,'parity');
      const options={cwd:root,env:{MLF_CI_BACKEND:ciBackend},variables};
      const calls=argvCalls(step,{},options);
      const argv=['compiler-tests','parity','--manager',toolset+'/mlfpkg','--compiler',toolset+'/emlf',
        '--backend='+ciBackend,
        '--build-dir',root+'/.mlf-build/compiler-tests/parity','--cache-dir',root+'/.mlf-build/cache'];
      argv.push('--compiler-receipt',root+'/.mlf-build/shared-ghc/receipt.json');
      assert.deepEqual(calls,[{argv,MLF_BUILD_RUNNER:toolset+'/mlf-build-runner',MLF_PACKAGE_MANAGER:''}]);
      requireFailurePropagation(step.run,options,calls);
    }
    const backend=command(value,'tools/testing/backend_shard.py');
    for (const ciBackend of ['mlf-ncg', 'llvm']) for (const matrix of allLegs(value).filter(leg=>leg.backend_shard)) {
      const options={cwd:root,env:{MLF_CI_BACKEND:ciBackend},variables};
      const script=render(backend.run,{matrix});
      const calls=argvCalls(backend,{matrix},options);
      assert.deepEqual(calls,[{argv:['python3','-B','tools/testing/backend_shard.py','--backend',ciBackend,String(matrix.backend_shard),toolset,
        root+'/.mlf-build/compiler-tests/backends',root+'/.mlf-build/cache'],MLF_BUILD_RUNNER:toolset+'/mlf-build-runner',MLF_PACKAGE_MANAGER:''}]);
      requireFailurePropagation(script,options,calls);
    }
    for (const ciBackend of ['mlf-ncg', 'llvm']) {
      const step=command(value,'--locked test --target lifecycle');
      const options={cwd:root,env:{MLF_CI_BACKEND:ciBackend},variables};
      const calls=argvCalls(step,{},options);
      assert.equal(calls.length,1);
      assert.deepEqual(calls,[{argv:['mlfpkg','--backend='+ciBackend,'--manifest','testing/tools/mlf.toml','--compiler',toolset+'/emlf',
        '--runtime',root+'/runtime/mlf_runtime.c','--build-dir',root+'/.mlf-build/compiler-tests/lifecycle',
        '--cache-dir',root+'/.mlf-build/cache','--locked','test','--target','lifecycle'],
        MLF_BUILD_RUNNER:toolset+'/mlf-build-runner',MLF_PACKAGE_MANAGER:toolset+'/mlfpkg'}]);
      requireFailurePropagation(step.run,options,calls);
    }
  });
}
const qualificationAction = () => parseWorkflow(fs.readFileSync('.github/actions/posix-qualification/action.yml','utf8'));
const collectionStep = value => commandStep(value.runs,'tools/release/time-stage.sh evidence');
function verifyQualificationEvidence(value) {
  const step=collectionStep(value);
  const timer=fs.readFileSync('tools/release/time-stage.sh');
  inFixture(root=>{
    const put=(relative,content)=>{
      const target=path.join(root,relative);
      fs.mkdirSync(path.dirname(target),{recursive:true});fs.writeFileSync(target,content);
      return target;
    };
    fs.chmodSync(put('tools/release/time-stage.sh',timer),0o755);
    const files={'verification.json':'{"complete":true}\n','suite-build/bin/core-language':'retained executable\n'};
    for(const shard of ['core-crates','core-language','core-solver','core-modules']) {
      for(const suffix of ['inventory.json','cases.jsonl','coverage.jsonl','families.jsonl']) {
        files[shard+'.'+suffix]=JSON.stringify({shard,evidence:suffix})+'\n';
      }
    }
    for(const [name,content] of Object.entries(files)) put('.mlf-build/compiler-tests/unit/'+name,content);
    put('.mlf-build/compiler-tests/unit/intermediate.o','discard object\n');
    put('.mlf-build/compiler-tests/unit/scratch.hs','discard source\n');
    const result=spawnSync('/bin/bash',['--noprofile','--norc','-e','-o','pipefail','-c',step.run],{
      cwd:root,encoding:'utf8',timeout:10000,env:{PATH:process.env.PATH,TEST_GROUP:'unit'},
    });
    assert.equal(result.error,undefined);assert.equal(result.status,0,result.stderr);
    const destination=path.join(root,'.mlf-build/release-evidence/compiler-tests/unit');
    for(const [name,content] of Object.entries(files)) {
      const retained=path.join(destination,name);
      assert.ok(fs.existsSync(retained),'Retain qualification evidence: '+name);
      assert.equal(fs.readFileSync(retained,'utf8'),content,'Preserve evidence bytes: '+name);
    }
    for(const name of ['intermediate.o','scratch.hs']) assert.ok(!fs.existsSync(path.join(destination,name)));
  });
}
function verifyAggregate(value) {
  const gate=job(value,'pr-gate');
  const fastNames=new Set(['metadata','ghc-o2','windows-runtime','native-runtime']);
  const fastAsyncNames=new Set([...fastNames,'async-language']);
  const names=['metadata','ghc-o2','backends-suite','llvm-control','ncg-x86_64-m3-m4','win64-ncg-bundle','win64-ncg-qualify',...smokeJobs,'windows-runtime','native-runtime','async-language','frozen-build-benchmark'];
  assert.deepEqual(new Set(list(gate.needs)),new Set(names));
  const modes=[
    ['fast',{event_name:'pull_request',event:{pull_request:{labels:[]}}}],
    ['fast-async',{event_name:'pull_request',event:{pull_request:{labels:[{name:'ci:async-parity'}]}}}],
    ['full',{event_name:'merge_group',event:{}}],
    ['full',{event_name:'pull_request',event:{pull_request:{labels:[{name:'ci:full'}]}}}],
    ['skipped',{event_name:'pull_request',event:{pull_request:{labels:[{name:'ci:skip'}]}}}],
  ];
  for (const [mode,github] of modes) {
    const candidates=gate.steps.filter(step=>selected(step,{github}));
    assert.equal(candidates.length,1);
    const statuses=['success','failure','cancelled','skipped','pending'];
    const execute=results=>{
      const result=spawnSync('/bin/bash',['-e','-c',candidates[0].run],{encoding:'utf8',timeout:5000,
        env:{PATH:process.env.PATH,GITHUB_STEP_SUMMARY:'/dev/null',...Object.fromEntries(
          Object.entries(candidates[0].env || {}).map(([name,value])=>[name,render(value,{github,needs:results})]))}});
      assert.equal(result.error,undefined);
      return result.status;
    };
    const expectedFor=name=>mode==='full'?'success':mode==='skipped'?'skipped'
      :mode==='fast-async'?(fastAsyncNames.has(name)?'success':'skipped')
      :(fastNames.has(name)?'success':'skipped');
    const good=Object.fromEntries(names.map(name=>[name,{result:expectedFor(name)}]));
    if (mode==='full') {
      for (const [name,numbers] of Object.entries(shardJobs)) good[name].outputs=Object.fromEntries(numbers.map(n=>['shard_'+n,String(n)]));
      for (const role of preparationRoles) good[role+'-checks'].outputs={verified:'passed'};
      good['llvm-control'].outputs={verified:'passed'};
      good['ncg-x86_64-m3-m4'].outputs={verified:'passed'};
      good['win64-ncg-qualify'].outputs={verified:'passed'};
      good.optimizer.outputs={optimizer_stdlib:'stdlib',optimizer_patricia:'patricia',optimizer_graphs:'graphs',optimizer_shapes:'shapes'};
    }
    assert.equal(execute(good),0);
    for (const name of names) for (const status of statuses.filter(status=>status!==expectedFor(name))) {
      assert.notEqual(execute({...good,[name]:{result:status}}),0,mode+' '+name+' '+status);
    }
    const missing={...good};delete missing.native;assert.notEqual(execute(missing),0);
    assert.notEqual(execute({...good,unexpected:{result:mode==='skipped'?'skipped':'success'}}),0);
  }
}
function verifySharing(value) {
  const upstream=job(value,'ghc-o2');
  const entry=native(value);
  // Evaluate GitHub's hyphenated property names in the local JS expression model.
  const interpolate=(value,ctx)=>render(value.replace(/[.]([a-z]+-[a-z0-9-]+)/g,"['$1']"),ctx);
  const example={};
  const pack=commandStep(upstream,'pack shared 2');
  const commands=argvCalls(pack,{},{commands:['cp','python3']}).map(call=>call.argv);
  assert.deepEqual(commands.filter(argv=>argv[0]==='python3'),[['python3','-B','tools/release/ghc-snapshot.py','pack','shared','2']]);
  assert.ok(upstream.steps.some(step=>step.with?.kind==='prefix' && step.with?.operation==='save'));
  example[pack.id]={outputs:{shared_digest:'shared-hash'}};
  const upload=upstream.steps.filter(step=>step.uses?.startsWith('actions/upload-artifact@') && !step.if);
  assert.equal(upload.length,1);
  assert.deepEqual(paths(upload[0]),['${{ runner.temp }}/shared.tar.gz']);
  assert.equal(upload[0].with['if-no-files-found'],'error');
  assert.ok(!upload[0]['continue-on-error']);
  example[upload[0].id]={outputs:{'artifact-id':'shared-id'}};
  const resolve=(fields,ctx)=>Object.fromEntries(Object.entries(fields).map(([k,v])=>[k,interpolate(v,ctx)]));
  const outputs=resolve(upstream.outputs,{steps:example});
  const suite=job(value,'backends-suite');
  const suitePack=commandStep(suite,'backend_suite_cache.py pack');
  const scheduler=commandStep(suite,'runtime/mlf_build_runner.c');
  const buildStep=commandStep(suite,'--target backends');
  const [mainRestore,mainSave]=suite.steps.filter(step=>step.uses==='./.github/actions/main-backend-suite-cache');
  const suiteDrivers=actionStep(suite,'./.github/actions/prepare-backend-drivers');
  const mainAction=composite('main-backend-suite-cache');
  const suiteUpload=suite.steps.find(step=>step.uses?.startsWith('actions/upload-artifact@') && !step.if);
  assert.ok(suiteUpload && suite.steps.indexOf(suitePack)<suite.steps.indexOf(suiteUpload));
  assert.ok(!suite['continue-on-error'] && !suitePack.if && !suitePack['continue-on-error']);
  assert.ok(!suiteUpload['continue-on-error']);
  assert.equal(suiteUpload.with['if-no-files-found'],'error');
  const suiteSteps={[suitePack.id]:{outputs:{suite_digest:'suite-hash',suite_attempt:'2'}},
    [suiteUpload.id]:{outputs:{'artifact-id':'suite-id'}}};
  const order=[actionStep(suite,'./.github/actions/shared-ghc-receive'),scheduler,mainRestore,buildStep,suitePack,suiteUpload,mainSave,suiteDrivers];
  assert.deepEqual(suite.steps.filter(step=>order.includes(step)),order);
  assert.equal(suiteDrivers['continue-on-error'],true);
  assert.ok(!suiteDrivers.if);
  const driverAction=composite('prepare-backend-drivers');
  const driverKey=commandStep(driverAction,'driver_cache.py key');
  const driverRestore=actionStep(driverAction,'actions/cache/restore');
  const driverImport=commandStep(driverAction,'driver_cache.py import');
  const driverBuild=commandStep(driverAction,'compiler-tests" backend-prepare');
  const driverExport=commandStep(driverAction,'driver_cache.py export');
  const driverSave=actionStep(driverAction,'actions/cache/save');
  assert.deepEqual(driverAction.steps,[driverKey,driverRestore,driverImport,driverBuild,driverExport,driverSave]);
  assert.ok(!driverBuild['continue-on-error'] && !driverBuild.if);
  assert.equal(driverRestore.with['restore-keys'],undefined,'Driver cache must require exact content-addressed key');
  assert.ok(!driverRestore.with.key.includes('github.sha'),'Driver cache key must be content-addressed, not commit SHA');
  assert.equal(driverRestore.with.key,driverSave.with.key);
  assert.equal(render(driverRestore.with.key,{steps:{[driverKey.id]:{outputs:{key:'driver-key'}}}}),'driver-key');
  for (const outcome of ['success','failure']) for (const key of ['driver-key','']) {
    assert.equal(selected(driverRestore,{steps:{[driverKey.id]:{outcome,outputs:{key}}}}),outcome==='success' && !!key);
  }
  const exportCondition={if:driverExport.if.replace('.cache-hit',"['cache-hit']")};
  const importCondition={if:driverImport.if.replace('.cache-hit',"['cache-hit']")};
  for (const hit of ['true','false','']) {
    assert.equal(selected(importCondition,{steps:{[driverRestore.id]:{outputs:{'cache-hit':hit}}}}),hit==='true');
  }
  for (const hit of ['true','false','']) for (const outcome of ['success','failure']) for (const key of ['driver-key','']) {
    assert.equal(selected(exportCondition,{steps:{[driverRestore.id]:{outputs:{'cache-hit':hit}},[driverKey.id]:{outcome,outputs:{key}}}}),
      hit!=='true' && outcome==='success' && !!key);
  }
  for (const outcome of ['success','failure','skipped']) for (const key of ['driver-key','']) {
    assert.equal(selected(driverSave,{steps:{[driverExport.id]:{outcome},[driverKey.id]:{outputs:{key}}}}),outcome==='success' && !!key);
  }
  assert.deepEqual(mainRestore.with,{operation:'restore',optimization:'2',backend:'${{ env.MLF_CI_BACKEND }}'});
  assert.deepEqual(resolve(mainSave.with,{steps:suiteSteps,env:{MLF_CI_BACKEND:'mlf-ncg'}}),{operation:'save',optimization:'2',backend:'mlf-ncg','suite-digest':'suite-hash'});
  assert.equal(mainSave.with.backend,'${{ env.MLF_CI_BACKEND }}');
  assert.deepEqual(suiteDrivers.with,{backend:'${{ env.MLF_CI_BACKEND }}'});
  assert.ok(!mainRestore.if);
  assert.ok(!scheduler.if && !scheduler['continue-on-error'] && !buildStep.if && !buildStep['continue-on-error']);
  const cacheDownload=actionStep(mainAction,'actions/cache/restore'),cacheSave=actionStep(mainAction,'actions/cache/save');
  const cacheKeys=commandStep(mainAction,'keys suite "$LEVEL"'),cacheVerify=commandStep(mainAction,'restore suite "$LEVEL"');
  const stage=commandStep(mainAction,'cp --'),authorize=commandStep(mainAction,'authorize suite "$LEVEL"');
  const authority=actionStep(mainAction,'actions/upload-artifact');
  const mainOrder=[cacheKeys,cacheDownload,cacheVerify,stage,cacheSave,authorize,authority];
  assert.deepEqual(mainAction.steps,mainOrder);
  assert.ok(mainOrder.every(s=>s['continue-on-error'] === true));
  const cachePin=actionStep(composite('shared-ghc-cache'),'actions/cache/restore').uses.split('@')[1];
  assert.equal(cacheDownload.uses,'actions/cache/restore@'+cachePin);
  assert.equal(cacheSave.uses,'actions/cache/save@'+cachePin);
  assert.equal(authority.uses,suiteUpload.uses);
  const cacheCtx={runner:{temp:'/workflow-test'},github:{token:'read-token',run_attempt:2},
    inputs:{operation:'restore',optimization:'2',backend:'mlf-ncg','suite-digest':'suite-hash'},
    steps:{keys:{outputs:{key:'exact',source:'matching-',family:'family-',variant:'suite-mlf-ncg-linux-x86_64'}},restore:{outcome:'success',outputs:{'cache-matched-key':'matched'}}}};
  assert.deepEqual(resolve(cacheDownload.with,cacheCtx),{path:'/workflow-test/suite.zip',key:'exact','restore-keys':'matching-\nfamily-\n'});
  assert.deepEqual(resolve(cacheSave.with,cacheCtx),{path:'/workflow-test/suite.zip',key:'exact'});
  assert.equal(interpolate(authority.with.name,cacheCtx),'ghc-authority-suite-mlf-ncg-linux-x86_64-2');
  assert.equal(interpolate(authority.with.name,{...cacheCtx,steps:{...cacheCtx.steps,keys:{outputs:{...cacheCtx.steps.keys.outputs,variant:'suite'}}}}),'ghc-authority-suite-2');
  assert.equal(interpolate(authority.with.path,cacheCtx),'/workflow-test/suite-authority.json');
  assert.equal(interpolate(cacheKeys.env.OPERATION,cacheCtx),'restore');
  assert.equal(interpolate(cacheKeys.env.LEVEL,cacheCtx),'2');
  assert.equal(interpolate(cacheKeys.env.BACKEND,cacheCtx),'mlf-ncg');
  assert.deepEqual(resolve(cacheVerify.env,cacheCtx),{MATCHED_KEY:'matched',GH_TOKEN:'read-token',LEVEL:'2',BACKEND:'mlf-ncg'});
  assert.deepEqual(resolve(authorize.env,cacheCtx),{EXPECTED_SHA256:'suite-hash',CACHE_KEY:'exact',LEVEL:'2',BACKEND:'mlf-ncg'});
  for(const operation of ['restore','save']) for(const key of ['exact','']) for(const outcome of ['success','failure']) {
    assert.equal(selected(cacheDownload,{inputs:{operation},steps:{keys:{outcome,outputs:{key}}}}),operation==='restore' && outcome==='success' && !!key);
  }
  for(const operation of ['restore','save']) for(const matched of ['matched','']) for(const outcome of ['success','failure']) {
    const verifyCondition={if:cacheVerify.if.replace('.cache-matched-key',"['cache-matched-key']")};
    const ctx={inputs:{operation},steps:{restore:{outcome,outputs:{'cache-matched-key':matched}}}};
    assert.equal(selected(verifyCondition,ctx),operation==='restore' && outcome==='success' && !!matched);
  }
  for (const event_name of ['push','pull_request','merge_group','workflow_dispatch']) for (const ref of ['refs/heads/main','refs/heads/topic']) {
    const github={event_name,ref};
    const main=event_name==='push' && ref==='refs/heads/main';
    assert.equal(selected(mainSave,{github}),main);
    for (const operation of ['save','restore']) for(const outcome of ['success','failure','skipped']) {
      for(const reuse of ['true','false']) {
        const ctx={github,inputs:{operation},steps:{keys:{outcome,outputs:{save:reuse}}}};
        assert.equal(selected(stage,ctx),main && operation==='save' && outcome==='success' && reuse==='true');
      }
      for(const [step,prerequisite] of [[cacheSave,stage.id],[authorize,cacheSave.id],[authority,authorize.id]]) {
        const ctx={github,inputs:{operation},steps:{[prerequisite]:{outcome}}};
        assert.equal(selected(step,ctx),main && operation==='save' && outcome==='success');
      }
    }
  }
  const needs={'ghc-o2':{outputs},'backends-suite':{outputs:resolve(suite.outputs,{steps:suiteSteps})}};
  const env=resolve(entry.env,{needs});
  const suiteReceive=actionStep(entry,'./.github/actions/receive-backend-suite');
  const suiteInputs=resolve(suiteReceive.with,{env,needs});
  const suiteAction=composite('receive-backend-suite');
  const suiteDownload=actionStep(suiteAction,'actions/download-artifact');
  assert.equal(interpolate(suiteDownload.with['artifact-ids'],{inputs:suiteInputs}),'suite-id');
  assert.ok(!suiteDownload.if && !suiteDownload['continue-on-error'] && !suiteDownload.with['run-id']);
  const suiteRestore=commandStep(suiteAction,'backend_suite_cache.py restore');
  assert.ok(!suiteRestore.if && !suiteRestore['continue-on-error']);
  assert.ok(suiteAction.steps.indexOf(suiteDownload)<suiteAction.steps.indexOf(suiteRestore));
  assert.equal(suiteInputs['suite-digest'],'suite-hash');
  assert.equal(suiteInputs['suite-attempt'],'2');
  inFixture(root=>{
    const toolset=root+'/.mlf-build/shared-ghc/bin';
    const cache=root+'/.mlf-build/cache';
    const buildRoot=root+'/.mlf-build/compiler-tests/backends/selected/backends/suite-build';
    fs.mkdirSync(path.join(root,'tools/release'),{recursive:true});
    fs.writeFileSync(path.join(root,'tools/release/native-environment.sh'),'');
    fixtureProgram(root,'mlfpkg',['MLF_BUILD_RUNNER']);
    fixtureProgram(root,'compiler-tests',['MLF_BUILD_RUNNER']);
    const buildOptions={cwd:root,commands:['clang'],variables:['MLF_BUILD_RUNNER']};
    const compilerCalls=argvCalls(scheduler,{},buildOptions);
    assert.deepEqual(compilerCalls.map(c=>c.argv),[
      ['clang','-O2','-std=c11','-Wall','-Wextra','-Werror','runtime/mlf_build_runner.c','-o',toolset+'/mlf-build-runner']]);
    requireFailurePropagation(scheduler.run,buildOptions,compilerCalls);
    const artifactName=path.basename(paths(suiteUpload)[0]);
    const transferred=render(suiteDownload.with.path,{runner:{temp:'/workflow-test'}})+'/'+artifactName;
    for (const ciBackend of ['mlf-ncg', 'llvm']) {
      const ciEnv={...env,MLF_CI_BACKEND:ciBackend};
      const mainRestoreInputs=resolve(mainRestore.with,{env:ciEnv,steps:suiteSteps});
      const mainSaveInputs=resolve(mainSave.with,{env:ciEnv,steps:suiteSteps});
      const suiteReceiveInputs=resolve(suiteReceive.with,{env:ciEnv,needs});
      const suiteDriverInputs=resolve(suiteDrivers.with,{env:ciEnv});
      const entryDrivers=actionStep(entry,'./.github/actions/prepare-backend-drivers');
      const entryDriverInputs=resolve(entryDrivers.with,{env:ciEnv});
      assert.deepEqual(entryDriverInputs,suiteDriverInputs);
      const buildOpts={...buildOptions,env:{MLF_CI_BACKEND:ciBackend}};
      const calls=argvCalls(buildStep,{},buildOpts);
      assert.deepEqual(calls.map(call=>call.argv),[
        ['mlfpkg','--backend='+ciBackend,'--manifest',root+'/tests/mlf.toml','--compiler',toolset+'/emlf','--runtime',root+'/runtime/mlf_runtime.c',
          '--build-dir',buildRoot,'--cache-dir',cache,'--timeout','21600','--jobs','2','build','--target','backends'],
      ]);
      assert.equal(calls[0].MLF_BUILD_RUNNER,toolset+'/mlf-build-runner');
      requireFailurePropagation(buildStep.run,buildOpts,calls);
      for (const [step,verb,actionInputs] of [[cacheKeys,'keys',mainRestoreInputs],[cacheVerify,'restore',mainRestoreInputs],[authorize,'authorize',mainSaveInputs]]) {
        const stepEnv=resolve(step.env,{inputs:actionInputs,steps:{keys:{outputs:{key:'exact'}},restore:{outputs:{'cache-matched-key':'matched'}}},github:{token:'read-token'}});
        assert.deepEqual(argvCalls(step,{},{env:stepEnv}),[{argv:['python3','-B','tools/release/ghc-snapshot.py',verb,'suite','2','--backend',ciBackend]}]);
      }
      const restoreOptions={cwd:root,env:{...resolve(suiteRestore.env,{inputs:suiteReceiveInputs}),TIMEFORMAT:''}};
      const restoreCalls=argvCalls(suiteRestore,{},restoreOptions);
      assert.deepEqual(restoreCalls.map(c=>c.argv),[
        ['python3','-B','tools/testing/backend_suite_cache.py','restore',transferred,'suite-hash',cache,'--producer-attempt','2','--backend',ciBackend],
      ]);
      requireFailurePropagation(suiteRestore.run,restoreOptions,restoreCalls);
      const packOptions={cwd:root,env:{TIMEFORMAT:'',MLF_CI_BACKEND:ciBackend}};
      const packCalls=argvCalls(suitePack,{},packOptions);
      assert.deepEqual(packCalls.map(c=>c.argv),[
        ['python3','-B','tools/testing/backend_suite_cache.py','pack','--backend',ciBackend,buildRoot+'/build-report.json',
          render(paths(suiteUpload)[0],{runner:{temp:'/workflow-test'}})],
      ]);
      requireFailurePropagation(suitePack.run,packOptions,packCalls);
      const driverKeyEnv={cwd:root,env:{...resolve(driverKey.env,{inputs:suiteDriverInputs}),GITHUB_OUTPUT:path.join(root,'driver-out')},variables:['MLF_BUILD_RUNNER']};
      const driverKeyCalls=argvCalls(driverKey,{},driverKeyEnv);
      assert.deepEqual(driverKeyCalls,[{argv:['python3','-B','tools/testing/driver_cache.py','key','--backend',ciBackend,'--toolset',toolset,'--github-output',path.join(root,'driver-out')],MLF_BUILD_RUNNER:toolset+'/mlf-build-runner'}]);
      requireFailurePropagation(driverKey.run,driverKeyEnv,driverKeyCalls);
      const driverImportEnv={cwd:root,env:resolve(driverImport.env,{inputs:suiteDriverInputs})};
      const driverImportCalls=argvCalls(driverImport,{},driverImportEnv);
      assert.deepEqual(driverImportCalls.map(c=>c.argv),[['python3','-B','tools/testing/driver_cache.py','import','--backend',ciBackend,'--snapshot','.mlf-build/driver-cache','--cache','.mlf-build/cache']]);
      requireFailurePropagation(driverImport.run,driverImportEnv,driverImportCalls);
      const driverBuildEnv={cwd:root,env:resolve(driverBuild.env,{inputs:suiteDriverInputs}),variables:['MLF_BUILD_RUNNER']};
      const driverBuildCalls=argvCalls(driverBuild,{},driverBuildEnv);
      assert.deepEqual(driverBuildCalls,[{argv:['compiler-tests','backend-prepare','--backend='+ciBackend,'--manager',toolset+'/mlfpkg','--compiler',toolset+'/emlf','--build-dir',root+'/.mlf-build/compiler-tests/backend-prepare','--cache-dir',cache],MLF_BUILD_RUNNER:toolset+'/mlf-build-runner'}]);
      requireFailurePropagation(driverBuild.run,driverBuildEnv,driverBuildCalls);
      const driverExportEnv={cwd:root,env:resolve(driverExport.env,{inputs:suiteDriverInputs})};
      const driverExportCalls=argvCalls(driverExport,{},driverExportEnv);
      assert.deepEqual(driverExportCalls.map(c=>c.argv),[['python3','-B','tools/testing/driver_cache.py','export','--backend',ciBackend,'--report','.mlf-build/compiler-tests/backend-prepare/verification.json','--output','.mlf-build/driver-cache']]);
      requireFailurePropagation(driverExport.run,driverExportEnv,driverExportCalls);
    }
    assert.deepEqual(argvCalls(stage,{},{cwd:root,commands:['cp']}).map(c=>c.argv),[
      ['cp','--remove-destination','--no-target-directory','--','/workflow-test/backends-suite.zip','/workflow-test/suite.zip']]);
  });
  const receive=actionStep(entry,'./.github/actions/shared-ghc-receive');
  assert.ok(!receive['continue-on-error']);
  const inputs=resolve(receive.with,{env,matrix:{suite:'routine',optimizer_shard:'',preparation:''}});
  for (const id of smokeJobs) {
    const worker=job(value,id);
    const incoming=resolve(worker.env,{needs:(id.endsWith('-checks') || id==='optimizer')?{'ghc-o2':needs['ghc-o2']}:needs});
    for (const matrix of worker.strategy.matrix.include) {
      const toolInputs=resolve(actionStep(worker,'./.github/actions/shared-ghc-receive').with,{env:incoming,matrix});
      assert.deepEqual(toolInputs,{...inputs,install:(matrix.optimizer_shard || ['routine','parity'].includes(matrix.preparation))?'true':'false'});
      if (matrix.backend_shard) assert.deepEqual(resolve(actionStep(worker,'./.github/actions/receive-backend-suite').with,{env:incoming}),suiteInputs);
    }
  }
  const action=composite('shared-ghc-receive');
  const download=actionStep(action,'actions/download-artifact');
  assert.equal(interpolate(download.with['artifact-ids'],{inputs}),'shared-id');
  assert.ok(!download.if && !download['continue-on-error'] && !download.with['run-id']);
  const unpack=commandStep(action,'unpack shared "$LEVEL"');
  assert.equal(interpolate(unpack.env.EXPECTED_SHA256,{inputs}),'shared-hash');
  assert.equal(interpolate(unpack.env.LEVEL,{inputs}),'2');
  assert.ok(action.steps.indexOf(download)<action.steps.indexOf(unpack));
  assert.ok(!unpack.if && !unpack['continue-on-error']);
  for(const install of ['true','false']) {
    const options={commands:['python3','cp','rm'],env:{LIVE_SDK:install,LEVEL:'2',RUNNER_TEMP:'/tmp/cache'}};
    const calls=argvCalls(unpack,{},options);
    const argv=['python3','-B','tools/release/ghc-snapshot.py','unpack','shared','2'];
    assert.deepEqual(calls[0].argv,install==='true'?[...argv,'--check-installed']:argv);
    requireFailurePropagation(unpack.run,options,calls);
  }
  const cache=composite('shared-ghc-cache');
  const restored=actionStep(cache,'actions/cache/restore'),saved=actionStep(cache,'actions/cache/save');
  assert.match(restored.uses,/@[a-f0-9]{40}$/);
  assert.equal(saved.uses.split('@')[1],restored.uses.split('@')[1]);
  const keys={key:'exact',source:'source-',family:'family-'};
  const ctx={steps:{keys:{outputs:keys}},inputs:{kind:'objects'},runner:{temp:'/tmp'}};
  assert.equal(render(restored.with.key,ctx),'exact');
  assert.deepEqual(render(restored.with['restore-keys'],ctx).trim().split(/\s+/),['source-','family-']);
  assert.equal(render(restored.with.path,ctx),'/tmp/objects.tar.gz');
  assert.equal(render(saved.with.path,ctx),render(restored.with.path,ctx));
  for(const event_name of ['push','pull_request','workflow_dispatch']) for(const ref of ['refs/heads/main','refs/heads/topic']) {
    for(const save of ['true','false']) for(const step of [saved,actionStep(cache,'actions/upload-artifact')]) {
      assert.equal(selected(step,{github:{event_name,ref},steps:{keys:{outputs:{save}},save:{outcome:save==='true'?'success':'skipped'}}}),
        event_name==='push' && ref==='refs/heads/main' && save==='true');
    }
  }
}

const validators=[verifySharing,verifyPartition,verifyDirect,verifyGuarded,verifyHeader,verifyRoutineParallel,verifyInstall,verifyIo,verifyCampaignCalls,verifyAggregate];
const verify=value=>{
  if (smokeJobs.some(id=>job(value,id).steps.some(step=>(step.run || '').includes('tools/testing/run.py')))) {
    verifyUnprojectedGuards(value);
  }
  const checked=projected(value);
  for (const validate of validators) validate(checked);
  // Validate independently if one worker diverges from the common smoke steps.
  const verified=[native(checked).steps];
  for (const owner of smokeJobs.filter(id=>id!=='native')) {
    const other=job(checked,owner);
    if (verified.some(steps=>isDeepStrictEqual(steps,other.steps))) continue;
    verified.push(other.steps);
    const variant=clone(checked);
    native(variant).steps=other.steps;
    for (const validate of validators) validate(variant);
  }
};
const mutate=(value,change,validate=verify)=>{const changed=clone(value);change(changed);assert.throws(()=>validate(changed));};
const findAdapter=(value,adapter,owner='native')=>{
  const matches=steps(job(value,owner)).filter(step=>new RegExp('tools/testing/run[.]py (?:--inherit-process-group )?'+adapter+'(?=\\s|$)').test(step.run || ''));
  assert.equal(matches.length,1,'Exactly one adapter step: '+adapter);return matches[0];
};
const suite='release-native-ci-partition', prefix='release/native-ci-partition/';
const changeOption=(step,flag,replacement)=>{
  const token=`(?:"${flag}"|'${flag}'|${flag})`;
  const pattern=new RegExp(`(${token}\\s+)(?:"[^"\\n]*"|'[^'\\n]*'|[^\\s;]+)`,'g');
  step.run=step.run.replace(/\\\n/g,'').replace(pattern,(_,prefix)=>prefix+replacement);
};
const cases=[
  ['schedule',()=>verify(workflow)],
  ['shared-ghc-host-libraries',()=>{
    const source='/etc/apt/sources.list.d/ubuntu.sources';
    const apt=['sudo','apt-get','-o','Dir::Etc::SourceList='+source,'-o','Dir::Etc::SourceParts=/dev/null'];
    for(const name of ['shared-ghc-install','shared-ghc-receive']) {
      const step=commandStep(composite(name),'apt-get');
      assert.equal(step.shell,'bash');
      assert.ok(!step['continue-on-error']);
      for(const install of ['true','false']) {
        assert.equal(selected(step,{inputs:{install}}),name==='shared-ghc-install'||install!=='true');
      }
      const options={commands:['test','sudo'],shell:step.shell};
      const calls=argvCalls(step,{},options);
      assert.deepEqual(calls.map(call=>call.argv),[
        ['test','-s',source],
        [...apt,'update','--error-on=any','--no-list-cleanup'],
        [...apt,'install','-y','build-essential','clang','libgmp-dev','libnuma-dev',
          'libncurses-dev','pkg-config','xz-utils'],
      ]);
      requireFailurePropagation(step.run,options,calls);
    }
  }],
  ['ubuntu-ci-host-libraries',()=>{
    const source='/etc/apt/sources.list.d/ubuntu.sources';
    const apt=['sudo','apt-get','-o','Dir::Etc::SourceList='+source,'-o','Dir::Etc::SourceParts=/dev/null'];
    // Required non-BDWGC packages per Linux job; intentionally omit libgc-dev so
    // BDWGC retirement can drop it without breaking this source-isolation contract.
    const jobs=[
      ['native-runtime',['libgmp-dev','pkg-config']],
      ['async-language',['build-essential','clang-19','llvm-19','libgmp-dev','libnuma-dev',
        'libncurses-dev','pkg-config','jq','xz-utils']],
    ];
    for(const [jobId,requiredPackages] of jobs) {
      inFixture(root=>{
        const step=commandStep(job(workflow,jobId),'apt-get');
        assert.equal(step.shell,'bash');
        assert.ok(!step['continue-on-error']);
        const options={commands:['test','sudo'],shell:step.shell,
          env:{RUNNER_OS:'Linux',GITHUB_PATH:path.join(root,'path'),GITHUB_ENV:path.join(root,'env')}};
        const calls=argvCalls(step,{},options);
        assert.equal(calls.length,3,'Expected test, apt-get update, and apt-get install in '+jobId);
        assert.deepEqual(calls[0].argv,['test','-s',source]);
        assert.deepEqual(calls[1].argv,[...apt,'update','--error-on=any','--no-list-cleanup']);
        const installPrefix=[...apt,'install','-y'];
        assert.deepEqual(calls[2].argv.slice(0,installPrefix.length),installPrefix);
        const installed=new Set(calls[2].argv.slice(installPrefix.length));
        for(const pkg of requiredPackages) assert.ok(installed.has(pkg),jobId+' must install '+pkg);
        requireFailurePropagation(step.run,options,calls);
      });
    }
  }],
  ['core-solver-timeout-budget',()=>{
    inFixture(root=>{
      const step=command(workflow,'build --target core-solver');
      assert.ok(!step['continue-on-error']);
      const outerSeconds=enclosingSeconds(workflow,step);
      fs.mkdirSync(path.join(root,'tools/release'),{recursive:true});
      fs.writeFileSync(path.join(root,'tools/release/native-environment.sh'),'');
      const writeRecorder=(rel,name)=>{
        const full=path.join(root,rel);
        fs.mkdirSync(path.dirname(full),{recursive:true});
        fs.writeFileSync(full,'#!/bin/bash\nprintf \'%s\\0\' "$(($# + 1))" '+name+' "$@" >&3\n'+
          'if [ "$(printf \'%s\\037\' '+name+' "$@")" = "$MLF_WORKFLOW_FAIL_ARGUMENTS" ]; then exit 73; fi\n');
        fs.chmodSync(full,0o755);
      };
      writeRecorder('.mlf-build/shared-ghc/bin/mlfpkg','mlfpkg');
      writeRecorder('.mlf-build/compiler-tests/core-solver/build/bin/core-solver','core-solver');
      for (const ciBackend of ['mlf-ncg', 'llvm']) {
        const options={cwd:root,env:{MLF_CI_BACKEND:ciBackend},commands:[],shell:step.shell};
        const calls=argvCalls(step,{},options);
        assert.equal(calls.length,2);
        assert.equal(calls[0].argv[0],'mlfpkg');
        assert.equal(calls[0].argv[1],'--backend='+ciBackend);
        assert.equal(calls[1].argv[0],'core-solver');
        const caseTimeout=positive(option(calls[1].argv,'--timeout'),'core-solver per-case timeout');
        assert.ok(caseTimeout>=300,'core-solver per-case timeout must leave slow-runner headroom (>=300s)');
        assert.ok(caseTimeout<outerSeconds,'core-solver per-case timeout must fit within step timeout');
        requireFailurePropagation(step.run,options,calls);
      }
    });
  }],
  ['base-library-and-arrow-synonym-commands',()=>{
    inFixture(root=>{
      const baseStep=command(workflow,'build --target base-library');
      assert.ok(!baseStep['continue-on-error']);
      assert.ok(enclosingSeconds(workflow,baseStep)>=600,'base-library step must cover its build timeout');
      fs.mkdirSync(path.join(root,'tools/release'),{recursive:true});
      fs.writeFileSync(path.join(root,'tools/release/native-environment.sh'),'');
      const baseVars=['MLF_BUILD_RUNNER','MLF_BOOTSTRAP_COMPILER','MLF_PACKAGE_MANAGER','MLF_TEST_SOURCE_ROOT','MLF_TEST_WORK'];
      const writeRecorder=(rel,name,variables=[])=>{
        const full=path.join(root,rel);
        fs.mkdirSync(path.dirname(full),{recursive:true});
        fs.writeFileSync(full,'#!/bin/bash\nprintf \'%s\\0\' "$(($# + 1))" '+name+' "$@" '+
          variables.map(v=>'"${'+v+'-}"').join(' ')+' >&3\n'+
          'if [ "$(printf \'%s\\037\' '+name+' "$@")" = "$MLF_WORKFLOW_FAIL_ARGUMENTS" ]; then exit 73; fi\n');
        fs.chmodSync(full,0o755);
      };
      writeRecorder('.mlf-build/shared-ghc/bin/mlfpkg','mlfpkg',baseVars);
      writeRecorder('.mlf-build/compiler-tests/base-library/build/bin/base-library','base-library',baseVars);
      for (const ciBackend of ['mlf-ncg', 'llvm']) {
        const options={cwd:root,env:{MLF_CI_BACKEND:ciBackend},commands:[],shell:baseStep.shell,
          variables:baseVars};
        const calls=argvCalls(baseStep,{},options);
        assert.equal(calls.length,2);
        assert.equal(calls[0].argv[0],'mlfpkg');
        assert.equal(calls[0].argv[1],'--backend='+ciBackend);
        assert.ok(calls[0].argv.includes('base-library'));
        assert.equal(calls[1].argv[0],'base-library');
        assert.ok(calls[1].argv.includes('--report'));
        assert.ok(calls[1].MLF_BOOTSTRAP_COMPILER.endsWith('/.mlf-build/shared-ghc/bin/emlf'));
        assert.ok(calls[1].MLF_PACKAGE_MANAGER.endsWith('/.mlf-build/shared-ghc/bin/mlfpkg'));
        assert.ok(calls[1].MLF_BUILD_RUNNER.endsWith('/.mlf-build/shared-ghc/bin/mlf-build-runner'));
        assert.equal(calls[1].MLF_TEST_SOURCE_ROOT,root);
        assert.equal(calls[1].MLF_TEST_WORK,path.join(root,'.mlf-build/compiler-tests/base-library/work'));
        requireFailurePropagation(baseStep.run,options,calls);
      }
      const arrowStep=command(projected(workflow),'tools/shared/test_arrow_type_synonym.py');
      assert.ok(!arrowStep['continue-on-error']);
      const arrowOpts={cwd:root,variables:['MLF_BUILD_RUNNER'],shell:arrowStep.shell};
      const arrowCalls=argvCalls(arrowStep,{},arrowOpts);
      assert.deepEqual(arrowCalls.map(c=>c.argv),[['python3','-B','tools/shared/test_arrow_type_synonym.py',
        '--build-receipt','.mlf-build/shared-ghc/receipt.json','--output','.mlf-build/arrow-type-synonym']]);
      assert.ok(arrowCalls[0].MLF_BUILD_RUNNER.endsWith('/.mlf-build/shared-ghc/bin/mlf-build-runner'));
      requireFailurePropagation(arrowStep.run,arrowOpts,arrowCalls);
      const viaStep=command(projected(workflow),'tools/shared/test_deriving_via.py');
      assert.ok(!viaStep['continue-on-error']);
      const viaOpts={cwd:root,variables:['MLF_BUILD_RUNNER'],shell:viaStep.shell};
      const viaCalls=argvCalls(viaStep,{},viaOpts);
      assert.deepEqual(viaCalls.map(c=>c.argv),[['python3','-B','tools/shared/test_deriving_via.py',
        '--build-receipt','.mlf-build/shared-ghc/receipt.json','--output','.mlf-build/deriving-via']]);
      assert.ok(viaCalls[0].MLF_BUILD_RUNNER.endsWith('/.mlf-build/shared-ghc/bin/mlf-build-runner'));
      requireFailurePropagation(viaStep.run,viaOpts,viaCalls);
    });
  }],
  ['qualification-evidence-transport',()=>verifyQualificationEvidence(qualificationAction())],
  ['mutation/qualification-discovery-deleted',()=>{
    const value=qualificationAction();
    collectionStep(value).run+="\nfind .mlf-build/release-evidence -name '*.inventory.json' -delete\n";
    assert.throws(()=>verifyQualificationEvidence(value),/Retain qualification evidence:/);
  }],
  ['equivalent-yaml-and-display-names',()=>verify(reformatted(workflow))],
  ['equivalent-shell-locals',()=>{
    const changed=clone(workflow);
    native(changed).strategy.matrix.exclude=[];
    const direct=findAdapter(changed,'direct-candidate');
    direct.run='# python3 -B tools/shared/test_direct.py is retired\n'+direct.run;
    for (const step of native(changed).steps) {
      for (const [before,after] of [['shared_build','host_compiler'],['hosted_campaign_tools','host_runner'],['native_lifecycle','lifecycle_checks'],['native_core_solver','core_solver_checks'],['native_base_library','base_library_checks'],['arrow_type_synonym','arrow_synonym_checks'],['deriving_via','via_checks']]) {
        if(step.id===before)step.id=after;
        if(typeof step.if==='string')step.if=step.if.replaceAll(before,after);
        for (const [key,expression] of Object.entries(step.env || {})) {
          if (typeof expression==='string') step.env[key]=expression.replaceAll('steps.'+before+'.','steps.'+after+'.');
        }
      }
      if(step.run)step.run=step.run.replaceAll('toolset','executables').replaceAll('$suite','$variant').replace('for suite in','for variant in')
        .replace(/(^|\s)prefix=/gm,'$1gcRoot=').replaceAll('$prefix','$gcRoot')
        .replace(/(^|\s)archive=/gm,'$1gcArchive=').replaceAll('$archive','$gcArchive');
    }
    // Independent pure checks may run in either order before the campaign.
    const lines=direct.run.split('\n');
    const pure=lines.map((line,index)=>line.includes('tools/testing/run.py python-shared-direct-managed')?index:-1).filter(index=>index>=0);
    [lines[pure[0]],lines[pure[1]]]=[lines[pure[1]],lines[pure[0]]];direct.run=lines.join('\n');
    verify(changed);
  }],
  ['valid-policy-tuning-and-output-location',()=>{
    const value=projected(workflow);
    native(value)['timeout-minutes']-=1;
    const framework=command(value,'--suite all');
    const frameworkCall=expandStepCalls(argvCalls(framework)).find(c=>c.argv.includes('tools/shared/test_framework_direct.py')).argv;
    changeOption(framework,'--suite-timeout',String(Number(option(frameworkCall,'--suite-timeout'))+1));
    const binary=command(value,'tools/shared/test_artifact_binary.py');
    const binaryCall=expandStepCalls(argvCalls(binary,{},{stubs:'test() { return 0; }'})).find(c=>c.argv.includes('tools/shared/test_artifact_binary.py')).argv;
    changeOption(binary,'--seconds',String(Number(option(binaryCall,'--seconds'))+1));
    changeOption(binary,'--rss-mib',String(Number(option(binaryCall,'--rss-mib'))-128));
    changeOption(binary,'--max-output-mib',String(Number(option(binaryCall,'--max-output-mib'))+1));
    const before=option(binaryCall,'--output'),after='.mlf-build/relocated-artifact-results';
    binary.run=binary.run.replace(before,after);
    const upload=actionStep(native(value),'actions/upload-artifact');
    upload.with.path=[...paths(upload).filter(pattern=>!pattern.startsWith(before+'/')),after+'/**'].join('\n');
    verify(value);
  }],
  // A few invariant defects exercise the policy checks. Each baseline shell
  // validator already injects failures into the real commands it records.
  ['mutation/wrong-producer-artifact',()=>mutate(workflow,value=>{
    const receive=actionStep(native(value),'./.github/actions/shared-ghc-receive');
    receive.with['shared-id']=receive.with['shared-digest'];
  },verifySharing)],
  ['mutation/wrong-suite-artifact',()=>mutate(workflow,value=>{
    const receive=actionStep(native(value),'./.github/actions/receive-backend-suite');
    receive.with['suite-id']=receive.with['suite-digest'];
  },verifySharing)],
  ['mutation/routine-waits-for-suite',()=>mutate(workflow,value=>job(value,'routine-checks').needs='backends-suite')],
  ['mutation/unrelated-shards-wait-for-parity',()=>mutate(workflow,value=>native(value).needs.push('parity-checks'))],
  ['mutation/parity-drops-lifecycle-verification',()=>mutate(workflow,value=>{
    const receipt=command(value,'verified=passed');
    receipt.env.VERIFIED=receipt.env.VERIFIED.replace(" && steps.native_lifecycle.outcome == 'success'",'');
  })],
  ['mutation/parity-drops-base-library-verification',()=>mutate(workflow,value=>{
    const receipt=command(value,'verified=passed');
    receipt.env.VERIFIED=receipt.env.VERIFIED.replace(" && steps.native_base_library.outcome == 'success'",'');
  })],
  ['mutation/parity-drops-arrow-synonym-verification',()=>mutate(workflow,value=>{
    const receipt=command(value,'verified=passed');
    receipt.env.VERIFIED=receipt.env.VERIFIED.replace(" && steps.arrow_type_synonym.outcome == 'success'",'');
  })],
  ['mutation/deriving-via-drops-separator',()=>mutate(workflow,value=>{
    const step=findAdapter(value,'deriving-via');
    step.run=step.run.replace('deriving-via -- ','deriving-via ');
  },verifyUnprojectedGuards)],
  ['mutation/parity-drops-deriving-via-verification',()=>mutate(workflow,value=>{
    const receipt=command(value,'verified=passed');
    receipt.env.VERIFIED=receipt.env.VERIFIED.replace(" && steps.deriving_via.outcome == 'success'",'');
  })],
  ['mutation/suite-warms-drivers-before-pack',()=>mutate(workflow,value=>{
    const suite=job(value,'backends-suite');
    const idx=suite.steps.findIndex(step=>step.uses==='./.github/actions/prepare-backend-drivers');
    const [step]=suite.steps.splice(idx,1);
    const packIdx=suite.steps.findIndex(s=>(s.run || '').includes('backend_suite_cache.py pack'));
    suite.steps.splice(packIdx,0,step);
  },verifySharing)],
  ['mutation/driver-failure-hides-selection',()=>mutate(workflow,value=>{
    const entry=native(value);
    const receive=actionStep(entry,'./.github/actions/receive-backend-suite');
    const drivers=actionStep(entry,'./.github/actions/prepare-backend-drivers');
    receive.if='!cancelled() && matrix.backend_shard > 0 && steps.'+drivers.id+".outcome == 'success'";
  })],
  ['mutation/dropped-parity-diagnostics',()=>mutate(workflow,value=>{
    const upload=actionStep(job(value,'parity-checks'),'actions/upload-artifact');
    upload.with.path=paths(upload).filter(pattern=>!pattern.endsWith('*.llvm.err')).join('\n');
  })],
  ['mutation/optimizer-needs-suite',()=>mutate(workflow,value=>job(value,'optimizer').needs='backends-suite')],
  ['mutation/missing%20shard',()=>mutate(workflow,value=>native(value).strategy.matrix.include.pop())],
  ['mutation/duplicate-shard',()=>mutate(workflow,value=>native(value).strategy.matrix.include[1].backend_shard=1)],
  ['mutation/nonblocking%20failures',()=>mutate(workflow,value=>native(value)['continue-on-error']=true)],
  ['mutation/skipped-campaign',()=>mutate(workflow,value=>findAdapter(value,'direct-candidate').if=false)],
  ['mutation/partial-patricia',()=>{
    const value=projected(workflow);
    const step=command(value,'tools/performance/patricia/run_suite.py');
    step.run=step.run.replace('--mode standalone','--mode standalone --purpose library');
    assert.throws(()=>verifyGuarded(value),/complete Patricia inventory/);
  }],
  ['mutation/swallowed-failure',()=>{
    const value=projected(workflow),needle='tools/shared/run_direct.py';
    const step=command(value,needle);
    step.run=step.run.replace(/\\\n\s*/g,' ');
    const line=step.run.split('\n').find(line=>line.includes(needle));
    assert.ok(line);
    step.run=step.run.replace(line,line+' || :');
    assert.throws(()=>verifyDirect(value));
  }],
  ['mutation/missing-budget',()=>mutate(workflow,value=>delete native(value)['timeout-minutes'])],
  ['mutation/artifact%20collision',()=>mutate(workflow,value=>actionStep(native(value),'actions/upload-artifact').with.name='shared')],
  ['mutation/artifact-success-only',()=>mutate(workflow,value=>actionStep(native(value),'actions/upload-artifact').if='success()')],
  ['mutation/aggregate%20missing%20matrix',()=>mutate(workflow,value=>job(value,'pr-gate').needs=job(value,'pr-gate').needs.filter(name=>name!=='native'))],
  ['mutation/parallel-oversubscribed-jobs',()=>{
    mutate(workflow,value=>{
      const step=command(value,'tools/testing/run.py framework-direct');
      step.run=step.run.replace('--jobs 4','--jobs 5');
    },value=>verifyHeader(projected(value)));
    mutate(workflow,value=>{
      const step=command(value,'tests/ncg-x86_64-encode/run.py');
      step.run=step.run.replace('--jobs 4','--jobs 5');
    },value=>verifyRoutineParallel(projected(value)));
  }],
  ['mutation/parallel-dropped-ncg-task',()=>mutate(workflow,value=>{
    const step=command(value,'tests/ncg-x86_64-encode/run.py');
    step.run=step.run.replace(/--task ncg-entry[\s\S]*?--end-task\s*\\\n\s*/,'');
  },value=>verifyRoutineParallel(projected(value)))],
  ['mutation/parallel-ncg-help-bypass',()=>mutate(workflow,value=>{
    const step=command(value,'tests/ncg-x86_64-encode/run.py');
    step.run=step.run.replace('tests/ncg-entry/run.py "$emlf" --ghc "$ghc_bin"','tests/ncg-entry/run.py --help');
  },value=>verifyRoutineParallel(projected(value)))],
  ['mutation/parallel-ncg-missing-arg',()=>mutate(workflow,value=>{
    const step=command(value,'tests/ncg-x86_64-encode/run.py');
    step.run=step.run.replace('tests/ncg-machine/run.py "$emlf" --ghc "$ghc_bin"','tests/ncg-machine/run.py "$emlf"');
  },value=>verifyRoutineParallel(projected(value)))],
  ['mutation/watchdog-missing-inherit-pgid',()=>mutate(workflow,value=>{
    const step=command(value,'tools/testing/run.py --inherit-process-group artifact-binary-native');
    step.run=step.run.replace('tools/testing/run.py --inherit-process-group artifact-binary-native','tools/testing/run.py artifact-binary-native');
  },verifyUnprojectedGuards)],
  ['mutation/watchdog-help-bypass',()=>{
    mutate(workflow,value=>{
      const step=command(value,'tools/testing/run.py --inherit-process-group artifact-binary-native');
      step.run=step.run.replace('tools/shared/resource_watchdog.py --seconds 1800','tools/shared/resource_watchdog.py --help --seconds 1800');
    },verifyUnprojectedGuards);
    mutate(workflow,value=>{
      const step=command(value,'tools/testing/run.py --inherit-process-group artifact-binary-native');
      step.run=step.run.replace('tools/shared/resource_watchdog.py --seconds 1800','tools/shared/resource_watchdog.py --help --seconds 1800');
    },value=>verifyGuarded(projected(value)));
  }],
  ['mutation/optimizer-only-missing-inherit-pgid',()=>mutate(workflow,value=>{
    const opt=job(value,'optimizer');
    const step=commandStep(opt,'tools/testing/run.py --inherit-process-group artifact-binary-native');
    step.run=step.run.replace('tools/testing/run.py --inherit-process-group artifact-binary-native','tools/testing/run.py artifact-binary-native');
  },verifyUnprojectedGuards)],
];
const exact=process.env.MLF_TEST_SUITE===suite?process.env.MLF_TEST_EXACT:undefined;
const chosen=cases.filter(([label])=>!exact||prefix+label===exact);
assert.ok(chosen.length,'Unknown CI partition case');
if(process.argv.includes('--framework-list')) console.log(JSON.stringify(chosen.map(([label])=>prefix+label)));
else {
  releaseTestEvent(suite,{plan:chosen.map(([label])=>prefix+label)});
  for(const [label,run] of chosen) releaseTestCase(suite,prefix+label,run);
  console.log(`Native CI behavioral partition: ${chosen.length} checks passed.`);
}
