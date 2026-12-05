// Unified dispatcher for all workflow, tag, partition, and benchmark-gate controls.
import {runRegisteredCases} from './test-events.mjs';
import {cases as ciCases} from './test-ci-policy.mjs';
import {cases as partitionCases} from './test-native-ci-partition.mjs';
import {cases as macosCases} from './test-macos-toolchain-workflow.mjs';
import {cases as tagCases} from './test-release-tag.mjs';
import {cases as benchmarkGateCases} from './test-benchmark-gate.mjs';

const groups = [
  ['ci', ciCases],
  ['native-ci-partition', partitionCases],
  ['macos-toolchain', macosCases],
  ['tag', tagCases],
  ['benchmark-gate', benchmarkGateCases],
];

export const cases = groups.flatMap(([group, entries]) =>
  entries.map(([label, action]) => [`${group}/${label}`, action])
);

runRegisteredCases(
  'release-workflow-policy',
  'release/workflow-policy/',
  cases,
  'Unified workflow and gate policy controls'
);
