"""Select the public crate build stages before a current measurement starts."""
import subprocess


def detect(compiler):
    help_text = subprocess.check_output([compiler, '--help'], text=True)
    if not any('crate-build-v1' in line.removeprefix('Tool capabilities:').split()
               for line in help_text.splitlines() if line.startswith('Tool capabilities:')):
        raise ValueError(f'{compiler}: benchmark requires crate-build-v1')
    return 'build'


def stage(protocol, emission):
    if protocol != 'build':
        raise ValueError(f'benchmark requires a crate-build-v1 preparation; recorded crate_cli={protocol!r}')
    return {
        'checked': ['build', '--emit', 'checked'],
        'llvm': ['build', '--emit', 'llvm'],
        'planned': ['build', '--emit', 'llvm', '--steps'],
        'interface': ['build', '--emit', 'llvm', '--interface'],
    }[emission]
