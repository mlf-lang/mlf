"""Authored C4 source and status contracts for the file session and dispatcher."""
import json
from pathlib import Path

FIXTURE = Path(__file__).with_name('fixtures') / 'file-cases.json'


def load_cases(path=FIXTURE):
    authored = json.loads(path.read_text())
    cases = authored['cases']
    names = [case['name'] for case in cases]
    if len(cases) != authored['case_count'] or len(names) != len(set(names)) or not names:
        raise ValueError('file cases need unique names and a matching case count')
    return cases


def pack(values):
    return ''.join(str(len(value)) + ':' + value for value in values)
