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
  python3 - "$version" mlf.toml bootstrap/{,MLF/}mlf.toml libraries/*/mlf.toml tests/{,shared/}mlf.toml <<'PYTHON'
import sys
import tomllib

for path in sys.argv[2:]:
    with open(path, 'rb') as source:
        if tomllib.load(source)['version'] != sys.argv[1]:
            raise SystemExit(f'Version mismatch: {path}')
PYTHON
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
if [ "${1:-}" = --fast-pr ]; then
  python3 -B tools/testing/run.py --batch \
    release-metadata \
    release-metadata-diff \
    release-harness-inventory \
    release-pr-gate \
    release-ci-policy \
    release-async-change-scope \
    release-native-ci-partition \
    python-testing-backend-shard \
    python-testing-run-batch \
    python-native-runtime-build-controls \
    release-shared-provenance \
    python-testing-manifest-snapshot \
    release-manifest-snapshot
  printf 'Fast PR metadata, policy, and provenance checks passed for %s.\n' "$(cat VERSION)"
  exit
fi
if [ "$#" -ne 0 ]; then
  printf 'Usage: %s [--metadata-only|--fast-pr]\n' "$0" >&2
  exit 2
fi

python3 -B tools/testing/run.py --batch \
  release-metadata \
  release-metadata-diff \
  release-harness-inventory \
  benchmark-provenance \
  release-setup-macos \
  release-package-publishing \
  release-fetch-seed \
  release-pinned-seed \
  release-bootstrap-checkpoint \
  release-windows-cross-seed \
  release-package-controls \
  release-portable-llvm \
  release-pr-gate \
  benchmark-gate-controls \
  release-ci-policy \
  python-testing-backend-shard \
  python-testing-backend-suite-cache \
  python-testing-run-batch \
  python-native-runtime-build-controls \
  python-release-ghc-snapshot \
  release-native-ci-partition \
  release-macos-toolchain-workflow \
  release-shared-provenance \
  python-shared-darwin-toolchain \
  python-developer \
  python-performance-controls \
  python-patricia \
  python-shared-controls \
  python-shared-stage-controls \
  release-tag-controls \
  release-shared-candidate \
  release-unit-evidence \
  release-tuple-list-qualification \
  release-qualification-controls \
  release-source-smoke-controls \
  release-bootstrap-controls \
  release-async-change-scope \
  python-testing-manifest-snapshot \
  python-indexvec-codec-output \
  release-manifest-snapshot \
  release-core-registry-controls \
  python-frozen-build-benchmark
python3 -B tools/testing/run.py --python-optimization --batch \
  python-testing-backend-suite-cache \
  python-shared-darwin-toolchain \
  python-frozen-build-benchmark \
  release-windows-cross-seed \
  release-package-controls
printf 'Release metadata and shell syntax passed for %s.\n' "$(cat VERSION)"
