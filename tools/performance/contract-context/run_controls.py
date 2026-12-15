#!/usr/bin/env python3
"""Contract encoding reuse against the named v7 query-key model."""
from pathlib import Path
import sys

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / 'source-key-builtins'))
from context_controls import run

if __name__ == '__main__':
    run(__file__, 'contract-context', 'contract encoding reuse', __doc__)
