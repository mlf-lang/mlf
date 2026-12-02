#!/usr/bin/env bash
set -euo pipefail
root=$(cd -- "$(dirname -- "$0")/../.." && pwd)
# Historical comparisons select an explicit archive and executable pin.
# shellcheck disable=SC1090
source "${2:?explicit seed pin file required}"
destination=${1:?seed destination required}
# Existing bootstrap callers retain their historical macOS archive by default.
platform=${MLF_SEED_PLATFORM:-macos-arm64}
case "$platform" in
  macos-arm64|linux-x64) ;;
  *) printf 'Unsupported seed platform: %s\n' "$platform" >&2; exit 2 ;;
esac
mkdir -p "$destination"
destination=$(cd "$destination" && pwd)
archive="mlf-$MLF_SEED_VERSION-$platform.tar.gz"
case "${MLF_SEED_TRANSPORT:-release}" in
  release)
    gh release download "v$MLF_SEED_VERSION" --repo mlf-lang/mlf --pattern "$archive" --pattern SHA256SUMS --dir "$destination"
    ;;
  repository-benchmark)
    baseline="$root/benchmarks/baselines/v$MLF_SEED_VERSION"
    : "${MLF_SEED_ARCHIVE_SHA256:?benchmark transport requires an archive pin}"
    : "${MLF_SEED_SOURCE_COMMIT:?benchmark transport requires a source pin}"
    cp "$baseline/$archive" "$baseline/SHA256SUMS" "$destination/"
    (cd "$destination" && printf '%s  %s\n' "${MLF_SEED_SUMS_SHA256:?benchmark checksum list pin required}" SHA256SUMS | shasum -a 256 -c -)
    ;;
  github-actions-artifact)
    # Temporary, explicitly pinned transport for the original release bytes.
    # Never select a new artifact or fall back after a release download fails.
    : "${MLF_SEED_SOURCE_COMMIT:?artifact transport requires a source pin}"
    : "${MLF_SEED_ARCHIVE_SHA256:?artifact transport requires an archive pin}"
    : "${MLF_SEED_COMPILER_SHA256:?artifact transport requires a compiler pin}"
    : "${MLF_SEED_MANAGER_SHA256:?artifact transport requires a manager pin}"
    python3 "$root/tools/release/fetch-seed-artifact.py" \
      --run-id "${MLF_SEED_ARTIFACT_RUN_ID:?artifact run pin required}" \
      --artifact-id "${MLF_SEED_ARTIFACT_ID:?artifact ID pin required}" \
      --name "${MLF_SEED_ARTIFACT_NAME:?artifact name pin required}" \
      --sha256 "${MLF_SEED_ARTIFACT_SHA256:?artifact ZIP digest pin required}" \
      --source "$MLF_SEED_SOURCE_COMMIT" --archive "$archive" \
      --archive-sha256 "$MLF_SEED_ARCHIVE_SHA256" --destination "$destination"
    ;;
  *) printf 'Unsupported seed transport: %s\n' "$MLF_SEED_TRANSPORT" >&2; exit 2 ;;
esac
# A release can also publish supplementary validation archives. Verify the
# archive downloaded here; both native executable hashes are checked below.
awk -v archive="$archive" '$2 == archive { print; found++ } END { if (found != 1) exit 1 }' \
  "$destination/SHA256SUMS" > "$destination/archive.sha256"
(cd "$destination" && shasum -a 256 -c archive.sha256)
if [ -n "${MLF_SEED_ARCHIVE_SHA256:-}" ]; then
  test "$(shasum -a 256 "$destination/$archive" | awk '{print $1}')" = "$MLF_SEED_ARCHIVE_SHA256"
fi
tar -xzf "$destination/$archive" -C "$destination"
package="$destination/mlf-$MLF_SEED_VERSION-$platform"
if [ -n "${MLF_SEED_SOURCE_COMMIT:-}" ]; then
  test "$(cat "$package/COMMIT")" = "$MLF_SEED_SOURCE_COMMIT"
fi
test "$(shasum -a 256 "$package/libexec/emlf" | awk '{print $1}')" = "$MLF_SEED_COMPILER_SHA256"
test "$(shasum -a 256 "$package/libexec/mlfpkg" | awk '{print $1}')" = "$MLF_SEED_MANAGER_SHA256"
if [ -n "${GITHUB_ENV:-}" ]; then
  printf 'MLF_COMPILER=%s\nMLF_PACKAGE_MANAGER=%s\n' "$package/libexec/emlf" "$package/libexec/mlfpkg" >> "$GITHUB_ENV"
fi
printf '%s\n' "$package"
