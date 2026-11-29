"""Integrity of fixed independent reference programs, never current-source admission.

Origins and the one-time compile-ready adaptations are in oracles/README.md.
Maintained controls are only hashed as inputs to the current run.
"""
import hashlib
from pathlib import Path

DIRECTORY = Path('tools/performance/patricia/oracles')
FILES = {'tools/performance/patricia/oracles/graph/FrozenGraph.hs': '9e5b9bae98da5de3e55fa15f506e265cb3391701e4eb6f83546d5e86ef4462e7',
 'tools/performance/patricia/oracles/graph/FrozenSolver.hs': 'f6d537e02316f5cc466a1e2294d44fdcd5df5c55a4d7b06247393cffe36dd2e8'}


def read_oracle(root, relative):
    path = Path(root) / relative
    raw = path.read_bytes()
    if hashlib.sha256(raw).hexdigest() != FILES[relative]:
        raise ValueError('frozen runtime oracle changed: ' + relative)
    return path, raw
