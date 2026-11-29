"""Integrity of fixed independent reference programs, never current-source admission.

Origins and the one-time compile-ready adaptations are in oracles/README.md.
Maintained controls are only hashed as inputs to the current run.
"""
import hashlib
from pathlib import Path

DIRECTORY = Path('tools/performance/patricia/oracles')
FILES = {'tools/performance/crate-optimizations/p3/FrozenInferenceUnit.hs': '4693d0bc2a733200f9916fc756ab5a2df8736e95a0fdd3e625600725f5578351',
 'tools/performance/crate-optimizations/p3/FrozenPrefix.hs': '22a89fc850a30823aa6a005913396aaf0bf2fc74c649ba6ee9d7f8e865b8a896',
 'tools/performance/patricia/oracles/graph/FrozenGraph.hs': '9e5b9bae98da5de3e55fa15f506e265cb3391701e4eb6f83546d5e86ef4462e7',
 'tools/performance/patricia/oracles/graph/FrozenSolver.hs': 'f6d537e02316f5cc466a1e2294d44fdcd5df5c55a4d7b06247393cffe36dd2e8'}


def read_oracle(root, relative):
    path = Path(root) / relative
    raw = path.read_bytes()
    if hashlib.sha256(raw).hexdigest() != FILES[relative]:
        raise ValueError('frozen runtime oracle changed: ' + relative)
    return path, raw
