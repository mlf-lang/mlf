# Explicit async parity on pull requests

CI skips the entire async job, including its selector, on PRs labeled
`ci:skip`. See [Reading the PR gate](ci.md#reading-the-pr-gate).

Pull requests do not run the expensive async interpreter/native parity campaign
by default. A maintainer can add the **`ci:async-parity`** label to request it;
adding or removing that label triggers CI again. An explicit opt-in runs parity
even for documentation-only changes. Alternatively, manually run the CI workflow
on the desired branch (without `windows_runtime_only`).

Main pushes, merge queues and non-Windows-only manual runs retain async coverage. Fast native
completion/runtime, Windows runtime, build-runner, source-smoke and metadata jobs
are unchanged.

On a normal PR run the async job runs its cheap selector and retains `decision.json`.
A default PR receipt records `parity_execution: not-executed`.
Only that explicit decision skips the expensive steps. Malformed/missing PR metadata
fails the cheap selector without executing parity and fails the normal PR gate. The
full-native qualification and its supplemental tuple/list checks are unchanged.
