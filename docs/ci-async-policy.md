# Explicit async parity on pull requests

CI skips the entire async job, including its selector, on PRs labeled
`ci:skip`. See [Reading the PR gate](ci.md#reading-the-pr-gate).

Pull requests do not run the expensive async interpreter/native parity campaign
by default. A maintainer can add **`ci:async-parity`** to request parity alone
on top of the fast checks, or **`ci:full`** for the full suite including parity.
Adding or removing either label triggers CI again. An explicit opt-in runs parity
even for documentation-only changes. Alternatively, manually run the CI workflow
on the desired branch (without `windows_runtime_only`).

Main pushes, merge queues and non-Windows-only manual runs retain async coverage. Fast native
completion/runtime, Windows runtime, build-runner, source-smoke and metadata jobs
are unchanged.

On a default PR the workflow skips the entire async job. A scheduled async job
retains its selector receipt (`decision.json`) and must select parity: an opt-out
or malformed PR metadata fails the job before parity rather than reporting success. The
full-native qualification and its supplemental tuple/list checks are unchanged.
