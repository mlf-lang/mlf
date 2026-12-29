"""Worker for run.py. Rendezvous proves concurrency without a timing threshold."""
import json
import os
from pathlib import Path
import resource
import sys
import time

root, number, failures = sys.argv[1:]
path, i = Path(root), int(number)
width = int((path / 'width').read_text())


def publish(event, data):
    # Cancellation may interrupt any write. The rendezvous and the parent
    # must observe only complete records, even in a later failing wave.
    tmp = path / f'.{i}.{os.getpid()}.{event}.tmp'
    tmp.write_text(json.dumps(data))
    tmp.replace(path / f'{i}.{event}')


publish('start', [os.getpid(), time.monotonic_ns(), resource.getrlimit(resource.RLIMIT_STACK)])
if i >= 16 - width:
    # Force the highest plan position to finish ahead of its batch peers.
    limit = time.monotonic() + 30
    while len(list(path.glob('*.start'))) < width or (i != 15 and not (path / '15.end').exists()):
        if time.monotonic() > limit:
            sys.exit(95)
        time.sleep(0.005)
if i == 14 and failures == '1,9,15':
    # The barrier above guarantees this worker has started when #9 fails.
    # Timely cancellation leaves no .end file behind.
    time.sleep(30)
if str(i) in failures.split(','):
    publish('end', time.monotonic_ns())
    sys.exit(i + 10)
sys.stdout.write(number)
publish('end', time.monotonic_ns())
