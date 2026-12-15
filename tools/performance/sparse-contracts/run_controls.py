#!/usr/bin/env python3
"""Sparse source contract selection against explicit named fixtures and the v7 query-key model."""
from pathlib import Path
import sys

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / 'source-key-builtins'))
from context_controls import run

if __name__ == '__main__':
    run(__file__, 'owned-source-context', 'sparse contract selection', __doc__)
