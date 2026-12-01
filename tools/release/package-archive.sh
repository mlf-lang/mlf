# POSIX SDK packaging functions, shared with the unit-evidence transport tests.
sha256() { if command -v sha256sum >/dev/null 2>&1; then sha256sum "$@"; else shasum -a 256 "$@"; fi; }

copy_unit_build_reports() {
  local unit=$1 destination=$2 report invocation
  mkdir -p "$destination"
  while IFS= read -r report; do
    invocation=$(basename "$(dirname "$report")")
    cp "$report" "$destination/$invocation.json"
  done < <(find "$unit" -path '*/suite-build-invocation-*/build-report.json' -type f)
}

archive_sdk_bundle() (
  cd -- "$(dirname -- "$1")"
  bundle_name=$(basename -- "$1")
  COPYFILE_DISABLE=1 tar -czf "$bundle_name.tar.gz" "$bundle_name"
  sha256 "$bundle_name.tar.gz" > SHA256SUMS
  printf 'Release package: %s/%s.tar.gz\n' "$PWD" "$bundle_name"
)
