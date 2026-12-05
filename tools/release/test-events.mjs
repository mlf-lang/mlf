import assert from 'node:assert/strict';
import fs from 'node:fs';
import {pathToFileURL} from 'node:url';

export function isMainModule(metaUrl) {
  if (!process.argv[1]) return false;
  try {
    if (metaUrl === pathToFileURL(fs.realpathSync(process.argv[1])).href) return true;
  } catch {}
  return metaUrl === pathToFileURL(process.argv[1]).href;
}

export function releaseTestEvent(suite, event) {
  if (process.env.MLF_TEST_SUITE === suite && process.env.MLF_TEST_EVENTS) {
    fs.appendFileSync(process.env.MLF_TEST_EVENTS, JSON.stringify(event) + '\n');
  }
}

export function releaseTestCase(suite, id, action) {
  releaseTestEvent(suite, {start: id});
  try {
    action();
    releaseTestEvent(suite, {id, status: 'pass'});
  } catch (error) {
    releaseTestEvent(suite, {id, status: 'fail', detail: String(error)});
    throw error;
  }
}

export function runRegisteredCases(suite, prefix, cases, summaryLabel) {
  const exact = process.env.MLF_TEST_SUITE === suite ? process.env.MLF_TEST_EXACT : undefined;
  const chosen = cases.filter(([label]) => !exact || prefix + label === exact);
  assert.ok(chosen.length, `Unknown ${suite} case`);
  const plan = chosen.map(([label]) => prefix + label);
  assert.equal(plan.length, new Set(plan).size, `Duplicate ${suite} case ID`);
  if (process.argv.includes('--framework-list')) {
    console.log(JSON.stringify(plan));
    return;
  }
  releaseTestEvent(suite, {plan});
  for (const [label, run] of chosen) {
    releaseTestCase(suite, prefix + label, run);
  }
  if (summaryLabel) console.log(`${summaryLabel}: ${chosen.length} checks passed.`);
}
