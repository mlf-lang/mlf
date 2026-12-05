#!/usr/bin/env bash
set -euo pipefail
cd -- "$(dirname -- "$0")/../.."

# Preserve this entry point for release rehearsals and older callers.
if [ "${1:-}" = --metadata-only ]; then
  . tools/release/test-events.sh release-metadata
  release_begin release/metadata/version
  version=$(cat VERSION)
  [[ "$version" =~ ^[0-9]+\.[0-9]+\.[0-9]+$ ]]
  grep -Eq "^[[:space:]]*version = \"$version\";?[[:space:]]*$" libraries/mlf-foundation/Bootstrap/Version.hs
  release_pass
  release_begin release/metadata/manifest-versions
  for manifest in mlf-package.json libraries/*/mlf-package.json tests/mlf-package.json; do
    test "$(jq -r .version "$manifest")" = "$version"
  done
  release_pass
  release_begin release/metadata/changelog
  grep -q "^## $version " CHANGELOG.md
  release_pass
  release_begin release/metadata/shell-syntax
  for script in tools/release/*.sh; do bash -n "$script"; done
  release_pass
  release_begin release/metadata/license
  test -s LICENSE
  release_pass
  release_begin release/metadata/diff
  python3 -B tools/release/check_diff.py
  release_pass
  exit
fi
if [ "$#" -ne 0 ]; then
  printf 'Usage: %s\n' "$0" >&2
  exit 2
fi

python3 -B tools/testing/run.py --batch \
  release-metadata \
  release-metadata-diff \
  benchmark-provenance \
  release-setup-macos \
  release-package-publishing \
  release-smoke-receipts \
  release-fetch-seed \
  release-seed-artifact \
  release-pr-gate \
  release-qualification-gate \
  benchmark-gate-controls \
  release-ci-policy \
  python-testing-backend-shard \
  python-testing-backend-suite-cache \
  python-release-ghc-snapshot \
  release-native-ci-partition \
  release-macos-toolchain-workflow \
  release-shared-provenance \
  python-shared-darwin-toolchain \
  release-generated-string-pool \
  release-prepared-verification \
  release-performance-a1-platform \
  release-performance-local-transaction \
  python-patricia-fingerprint-core \
  release-performance-inference-controls \
  release-io-action-controls \
  release-framework-controls \
  release-framework-policy \
  release-source-field-controls \
  release-parameter-field-controls \
  release-watchdog-tests \
  release-watchdog-output \
  release-guest-framework-controls \
  release-guest-state-controls \
  release-tag-controls \
  release-shared-candidate \
  release-unit-evidence \
  release-tuple-list-qualification \
  release-qualification-jobs \
  release-source-smoke-diagnostics \
  release-pr-smoke-cli-watchdog \
  release-shared-bootstrap-dispatch \
  release-native-manager-identity \
  release-direct-source-smoke \
  release-timed-shared-seed \
  release-timed-async-bootstrap \
  release-async-change-scope \
  python-testing-manifest-snapshot \
  python-indexvec-codec-output \
  release-manifest-snapshot \
  release-core-registry-controls \
  python-frozen-build-benchmark
printf 'Release metadata and shell syntax passed for %s.\n' "$(cat VERSION)"
