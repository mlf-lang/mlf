#!/usr/bin/env python3
"""Datatype context memoization against the named v7 query-key model."""
from pathlib import Path
import sys

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / 'source-key-builtins'))
from context_controls import run

if __name__ == '__main__':
    run(__file__, 'datatype-context', 'datatype context reuse', __doc__)
