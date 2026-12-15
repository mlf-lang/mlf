#!/bin/sh
set -eu
package=$(CDPATH='' cd -- "$(dirname -- "$0")" && pwd)
prefix=${1:-"$HOME/.local"}
case "$prefix" in /*) ;; *) printf '%s\n' 'Use an absolute install prefix.' >&2; exit 1 ;; esac
check_linux_x86_64_v3() {
  host_os=${MLF_UNAME_S:-$(uname -s)}
  host_arch=${MLF_UNAME_M:-$(uname -m)}
  if [ "$host_os" != Linux ] || [ "$host_arch" != x86_64 ]; then
    return 0
  fi
  ldso=${MLF_LDSO_PATH:-/lib64/ld-linux-x86-64.so.2}
  cpuinfo=${MLF_CPUINFO_PATH:-/proc/cpuinfo}
  ldso_verified=0
  cpuinfo_verified=0
  if [ -x "$ldso" ]; then
    ldso_help=$("$ldso" --help 2>&1 || true)
    ldso_v3_line=$(printf '%s\n' "$ldso_help" | awk '/^[[:space:]]*x86-64-v3([[:space:]]|$)/ { print; exit }')
    if [ -n "$ldso_v3_line" ]; then
      case "$ldso_v3_line" in
        *'(supported'*) ldso_verified=1 ;;
        *)
          printf 'MLF Linux x64 requires full x86-64-v3 CPU and OS AVX (XCR0) support (Haswell/Excavator or newer).\n%s --help reported: %s\n' "$ldso" "$ldso_v3_line" >&2
          exit 1
          ;;
      esac
    fi
  fi
  if [ -r "$cpuinfo" ]; then
    cpuinfo_err=$(awk -v req_str='cmov cx8 fpu fxsr lm mmx sse sse2 cx16 lahf_lm popcnt pni ssse3 sse4_1 sse4_2 abm avx avx2 bmi1 bmi2 f16c fma movbe xsave' '
      BEGIN {
        n_req = split(req_str, req)
        proc_blocks = 0
        flags_seen = 0
        cur_proc = "0"
        cur_has_flags = 0
        failed = 0
      }
      /^processor[[:space:]]*:/ {
        if (proc_blocks > 0 && !cur_has_flags) {
          printf "missing flags line for processor %s\n", cur_proc
          failed = 1
          exit 1
        }
        proc_blocks++
        val = $0
        sub(/^[^:]*:[[:space:]]*/, "", val)
        sub(/[[:space:]]*$/, "", val)
        cur_proc = (val != "" ? val : (proc_blocks - 1))
        cur_has_flags = 0
        next
      }
      /^flags[[:space:]]*:/ {
        flags_seen++
        cur_has_flags = 1
        val = $0
        sub(/^[^:]*:/, "", val)
        for (k in have) delete have[k]
        n_tok = split(val, toks)
        for (i = 1; i <= n_tok; i++) have[toks[i]] = 1
        missing = ""
        for (i = 1; i <= n_req; i++) {
          if (!(req[i] in have)) {
            missing = (missing == "" ? req[i] : missing " " req[i])
          }
        }
        if (missing != "") {
          printf "processor %s missing CPU flags: %s\n", cur_proc, missing
          failed = 1
          exit 1
        }
        next
      }
      END {
        if (failed) exit 1
        if (proc_blocks > 0 && !cur_has_flags) {
          printf "missing flags line for processor %s\n", cur_proc
          exit 1
        }
        if (flags_seen == 0) {
          printf "no CPU flags found\n"
          exit 1
        }
      }
    ' "$cpuinfo") || {
      printf 'MLF Linux x64 requires a full x86-64-v3 CPU (cumulative v1/v2/v3 psABI with OS AVX support; Haswell/Excavator or newer).\nCheck failed for %s: %s\n' "$cpuinfo" "$cpuinfo_err" >&2
      exit 1
    }
    cpuinfo_verified=1
  fi
  if [ "$ldso_verified" -eq 0 ] && [ "$cpuinfo_verified" -eq 0 ]; then
    printf 'MLF Linux x64 requires a full x86-64-v3 CPU, but neither %s --help nor %s could verify support.\n' "$ldso" "$cpuinfo" >&2
    exit 1
  fi
}
check_linux_x86_64_v3
sha256() { if command -v sha256sum >/dev/null 2>&1; then sha256sum "$@"; else shasum -a 256 "$@"; fi; }
(cd "$package" && sha256 -c CHECKSUMS >/dev/null)
version=$(cat "$package/VERSION")
commit=$(cat "$package/COMMIT")
mkdir -p "$prefix/lib/mlf" "$prefix/bin"
destination="$prefix/lib/mlf/$version-$commit"
if [ -e "$destination" ]; then
  cmp "$package/CHECKSUMS" "$destination/CHECKSUMS"
  (cd "$destination" && sha256 -c CHECKSUMS >/dev/null)
else
  staged=$(mktemp -d "$prefix/lib/mlf/.install.XXXXXX")
  trap 'rm -rf "$staged"' EXIT HUP INT TERM
  cp -R "$package/." "$staged/"
  (cd "$staged" && sha256 -c CHECKSUMS >/dev/null)
  mv "$staged" "$destination"
  trap - EXIT HUP INT TERM
fi
# Real launcher files preserve relative package discovery even through PATH.
# Do not replace unrelated commands or symlinks in the user's bin directory.
for command_name in emlf mlfpkg; do
  launcher="$prefix/bin/$command_name"
  if [ -e "$launcher" ] || [ -L "$launcher" ]; then
    if [ -L "$launcher" ] || ! grep -q '^# MLF installed command$' "$launcher"; then
      printf 'Refusing to replace unrelated command: %s\n' "$launcher" >&2
      exit 1
    fi
  fi
done
for command_name in emlf mlfpkg; do
  launcher="$prefix/bin/$command_name"
  temporary=$(mktemp "$prefix/bin/.mlf-launcher.XXXXXX")
  # Pass the package path through a quoted shell literal, including apostrophes.
  quoted=$(printf '%s' "$destination/bin/$command_name" | sed "s/'/'\\\\''/g")
  printf '#!/bin/sh\n# MLF installed command\nexec '\''%s'\'' "$@"\n' "$quoted" > "$temporary"
  chmod 755 "$temporary"
  mv "$temporary" "$launcher"
done
printf 'Installed MLF %s in %s\nAdd %s/bin to PATH.\n' "$version" "$destination" "$prefix"
