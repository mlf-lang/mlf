// Exercise the recovery and platform workflows' tag guards in a disposable local
// repository. No GitHub access, tag pushes or release publication is performed.
import assert from 'node:assert/strict';
import fs from 'node:fs';
import os from 'node:os';
import path from 'node:path';
import {execFileSync, spawnSync} from 'node:child_process';
import {isMainModule, runRegisteredCases} from './test-events.mjs';

const suite = 'release-tag-controls';
const prefix = 'release/tag/';

const loadGuards = () => {
  const workflow = fs.readFileSync('.github/workflows/recover-release.yml', 'utf8');
  const guards = [...workflow.matchAll(/^          (test "\$\(git rev-parse "refs\/tags\/.*\^\{commit\}"\)" = "\$SOURCE_COMMIT")$/gm)].map(match => match[1]);
  const platform = fs.readFileSync('.github/workflows/platform-release.yml', 'utf8');
  const platformGuards = [...platform.matchAll(/^\s*(test "\$\(git rev-parse "refs\/tags\/.*\^\{commit\}"\)" = "\$(?:source|SOURCE_COMMIT)")$/gm)].map(match => match[1]);
  return {workflow, guards, platform, platformGuards};
};

let repoState;
const ensureRepo = () => {
  if (repoState) return repoState;
  const directory = fs.mkdtempSync(path.join(os.tmpdir(), 'mlf-release-tag-'));
  process.on('exit', () => fs.rmSync(directory, {recursive: true, force: true}));
  const env = {
    ...process.env,
    GIT_AUTHOR_NAME: 'Tag test',
    GIT_AUTHOR_EMAIL: 'test@example.invalid',
    GIT_COMMITTER_NAME: 'Tag test',
    GIT_COMMITTER_EMAIL: 'test@example.invalid',
  };
  const git = (...args) => execFileSync('git', args, {cwd: directory, env, encoding: 'utf8', stdio: ['ignore', 'pipe', 'pipe']}).trim();
  git('init', '-q');
  git('commit', '--allow-empty', '-qm', 'qualified source');
  const source = git('rev-parse', 'HEAD');
  git('commit', '--allow-empty', '-qm', 'different source');
  const other = git('rev-parse', 'HEAD');
  const reset = () => {
    try { git('tag', '-d', 'v0.3.0'); } catch {}
    try { git('branch', '-D', 'v0.3.0'); } catch {}
  };
  repoState = {directory, env, git, source, other, reset};
  return repoState;
};

const runGuardCase = (phaseIndex, setup, accepted, label) => () => {
  const {guards, platformGuards} = loadGuards();
  const {directory, env, git, source, other, reset} = ensureRepo();
  reset();
  setup({git, source, other});
  for (const script of [guards[phaseIndex], platformGuards[phaseIndex]]) {
    const result = spawnSync('bash', ['-euo', 'pipefail', '-c', script], {
      cwd: directory,
      env: {...env, version: '0.3.0', tag: 'v0.3.0', source, RELEASE_TAG: 'v0.3.0', SOURCE_COMMIT: source},
    });
    assert.equal(result.status === 0, accepted, label);
  }
};

export const cases = [
  ['workflow-protection', () => {
    const {workflow, guards, platform, platformGuards} = loadGuards();
    assert.deepEqual(guards, [
      'test "$(git rev-parse "refs/tags/v$version^{commit}")" = "$SOURCE_COMMIT"',
      'test "$(git rev-parse "refs/tags/$RELEASE_TAG^{commit}")" = "$SOURCE_COMMIT"',
    ]);
    assert.doesNotMatch(workflow, /git tag -a|git push origin/);
    assert.ok(workflow.indexOf(guards[0]) < workflow.indexOf('  macos-package:'));
    assert.ok(workflow.indexOf(guards[1]) < workflow.indexOf('gh release create'));
    assert.deepEqual(platformGuards, [
      'test "$(git rev-parse "refs/tags/$tag^{commit}")" = "$source"',
      'test "$(git rev-parse "refs/tags/$RELEASE_TAG^{commit}")" = "$SOURCE_COMMIT"',
    ]);
    assert.ok(platform.indexOf(platformGuards[0]) < platform.indexOf('  qualification:'));
    assert.ok(platform.indexOf(platformGuards[1]) < platform.indexOf('gh release create'));
  }],
  ...[
    ['missing', () => {}, false, 'Missing tag must fail in metadata and immediately before publishing'],
    ['same-named-branch', ({git, source}) => git('branch', 'v0.3.0', source), false, 'A branch with the tag name must not substitute for an existing tag'],
    ['lightweight', ({git, source}) => git('tag', 'v0.3.0', source), true, 'An exact lightweight tag is accepted'],
    ['annotated', ({git, source}) => git('tag', '-a', 'v0.3.0', source, '-m', 'qualified tag'), true, 'An exact annotated tag is accepted'],
    ['moved', ({git, other}) => git('tag', '-f', 'v0.3.0', other), false, 'A moved tag must fail, including the publication recheck'],
  ].flatMap(([id, setup, accepted, label]) => [
    [`metadata/${id}`, runGuardCase(0, setup, accepted, label)],
    [`publish/${id}`, runGuardCase(1, setup, accepted, label)],
  ]),
];

if (isMainModule(import.meta.url)) {
  runRegisteredCases(suite, prefix, cases, 'Recovery and platform tag guards');
}
