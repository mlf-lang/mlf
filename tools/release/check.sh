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
  benchmark-provenance \
  release-setup-macos \
  release-package-publishing \
  release-fetch-seed \
  release-shared-candidate \
  release-unit-evidence \
  release-tuple-list-qualification \
  release-manifest-snapshot \
  release-qualification-controls \
  release-source-smoke-controls \
  release-bootstrap-controls \
  release-workflow-policy \
  python-release \
  python-developer \
  python-testing \
  python-indexvec-codec-output \
  python-shared-controls \
  python-performance-controls \
  python-patricia
printf 'Release metadata and shell syntax passed for %s.\n' "$(cat VERSION)"
