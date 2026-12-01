#!/usr/bin/env bash
# Control-only regression: an obsolete explicit seed must fail before publication.
set -euo pipefail
root=$(cd -- "$(dirname -- "$0")/../.." && pwd)
test "$#" -eq 0
work=$(mktemp -d "${TMPDIR:-/tmp}/mlf-timed-seed.XXXXXXXX")
trap 'rm -rf "$work"' EXIT
project="$work/project"
mkdir -p "$project/tools/release" "$project/scripts" "$work/bin"
cp "$root/tools/release/timed-bootstrap.sh" "$root/tools/release/bootstrap-manager.sh" "$project/tools/release/"
printf '{}\n' > "$project/mlf-package.json"
printf '{}\n' > "$project/shared-sources.json"
cat > "$work/bin/uname" <<'STUB'
#!/bin/sh
case "$1" in -s) echo Darwin ;; -m) echo arm64 ;; *) echo 'Darwin control fixture' ;; esac
STUB
for name in sw_vers sysctl clang git; do
 printf '#!/bin/sh\necho "control fixture"\n' > "$work/bin/$name"
done
cat > "$project/tools/release/time-command.sh" <<'STUB'
#!/bin/sh
set -eu
printf '%s\n' "$2" >> "$TEST_TIMED_LABELS"
shift 2
exec "$@"
STUB
cat > "$project/tools/release/summarize-bootstrap.sh" <<'STUB'
#!/bin/sh
printf 'control-only summarized\n' > "$TEST_SUMMARIZED"
STUB
printf '#!/bin/sh\nexit 1\n' > "$work/bin/legacy"
chmod +x "$work/bin/"* "$project/tools/release/"*.sh
export TEST_TIMED_LABELS="$work/timed-labels" TEST_SUMMARIZED="$work/summarized"
export MLF_COMPILER="$work/bin/legacy" MLF_PACKAGE_MANAGER="$work/bin/legacy"
export PATH="$work/bin:$PATH"
unset MLF_SHARED_BOOTSTRAP_CONTROL_ONLY
status=0
(cd "$project"; tools/release/timed-bootstrap.sh "$work/build") > "$work/run.log" 2>&1 || status=$?
test "$status" -eq 2 || { cat "$work/run.log" >&2; exit 1; }
grep -F 'native-MLF manager as well as compiler' "$work/run.log" >/dev/null
grep -Fx manager-bootstrap "$TEST_TIMED_LABELS" >/dev/null
test -f "$TEST_SUMMARIZED"
test ! -e "$work/build/manager-bootstrap/compiler.path"
test ! -e "$work/build/manager-bootstrap/manager.path"
test ! -e "$work/build/current-seed"
echo 'PASS obsolete explicit tools cannot fall back to another seed or publish native pointers'
