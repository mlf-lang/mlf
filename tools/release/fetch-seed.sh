#!/usr/bin/env bash
set -euo pipefail
# Explicit release comparisons only. Bootstrap builds the seed from current source.
# shellcheck disable=SC1090
source "${2:?explicit seed pin file required}"
destination=${1:?seed destination required}
# The release archive defaults to macOS arm64.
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
    : "${MLF_SEED_COMPILER_SHA256:?release requires a compiler pin}"
    : "${MLF_SEED_MANAGER_SHA256:?release requires a manager pin}"
    gh release download "v$MLF_SEED_VERSION" --repo mlf-lang/mlf --pattern "$archive" --pattern SHA256SUMS --dir "$destination"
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
