"""Select the crate CLI of each measured compiler before timing starts."""
import subprocess


def detect(compiler):
    help_text = subprocess.check_output([compiler, '--help'], text=True)
    return 'build' if 'crate-build-v1' in help_text.split() else 'legacy'


def stage(protocol, emission):
    if protocol == 'build':
        return {
            'checked': ['build', '--emit', 'checked'],
            'llvm': ['build', '--emit', 'llvm'],
            'planned': ['build', '--emit', 'llvm', '--steps'],
            'interface': ['build', '--emit', 'llvm', '--interface'],
        }[emission]
    if protocol == 'legacy':
        # Frozen producers and their setup files predate the unified CLI.
        return [{
            'checked': '--compile-crate',
            'llvm': '--compile-crate-to-llvm-gc',
            'planned': '--compile-crate-plan',
            'interface': '--crate-to-llvm-gc',
        }[emission]]
    raise ValueError('unknown crate CLI protocol: ' + protocol)
