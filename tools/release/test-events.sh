# Bash adapters use the same event sink as the native fixture adapters.
# Enable it only for the outer suite named by the dispatcher.
release_begin() { :; }
release_pass() { :; }
release_skip() { :; }
mlf_release_suite=${1:-}
mlf_case_subshell=0

if [ "${MLF_TEST_SUITE:-}" = "$mlf_release_suite" ] && [ -n "${MLF_TEST_EVENTS:-}" ]; then
  . "$(dirname -- "${BASH_SOURCE[0]}")/../testing/native-events.sh"

  release_begin() {
    mlf_case_subshell=${BASH_SUBSHELL:-0}
    mlf_case_start "$1"
  }
  release_pass() { mlf_case_result pass 0; }
  release_skip() { mlf_case_result skip 0; }

  release_failed() {
    local code=$1
    if [ "${BASH_SUBSHELL:-0}" -eq "${mlf_case_subshell:-0}" ]; then
      mlf_case_cleanup "$code" || true
    fi
    return "$code"
  }

  set -E
  trap 'release_failed "$?"' ERR
fi

release_selected() {
  test -z "${MLF_TEST_EXACT:-}" || test "$MLF_TEST_EXACT" = "$1"
}

release_group_selected() {
  test -z "${MLF_TEST_EXACT:-}" || case "$MLF_TEST_EXACT" in "$1"*) return 0 ;; *) return 1 ;; esac
}

release_plan() {
  local list_mode=$1 item found=0
  shift
  if [ -n "${MLF_TEST_EXACT:-}" ]; then
    for item in "$@"; do
      if [ "$item" = "$MLF_TEST_EXACT" ]; then found=1; break; fi
    done
    if [ "$found" -ne 1 ]; then
      printf 'Unknown %s case: %s\n' "$mlf_release_suite" "$MLF_TEST_EXACT" >&2
      exit 2
    fi
    set -- "$MLF_TEST_EXACT"
  fi
  if [ "$list_mode" = --framework-list ]; then
    jq -nc '$ARGS.positional' --args -- "$@"
    exit 0
  fi
  if [ -n "$list_mode" ]; then
    printf 'Unexpected argument: %s\n' "$list_mode" >&2
    exit 2
  fi
  if [ "${MLF_TEST_SUITE:-}" = "$mlf_release_suite" ] && [ -n "${MLF_TEST_EVENTS:-}" ]; then
    jq -nc '{plan:$ARGS.positional}' --args -- "$@" >> "$MLF_TEST_EVENTS"
  fi
}
