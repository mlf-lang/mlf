"""Check CPU18 for other low-priority jobs and record the resident host load before a cohort."""
from pathlib import Path
import time

def read_ticks():
    line = next(r for r in Path('/proc/stat').read_text().splitlines() if r.startswith('cpu18 '))
    return list(map(int, line.split()[1:9]))

streak = 0
previous = read_ticks()
deadline = time.monotonic() + 3600
while time.monotonic() < deadline:
    time.sleep(2)
    current = read_ticks()
    delta = [b-a for a,b in zip(previous, current)]
    previous = current
    total = max(1, sum(delta))
    nice = 100 * delta[1] / total
    host = 100 * (delta[0] + delta[2]) / total
    streak = streak + 1 if nice <= 0.5 and host <= 15 else 0
    print(f'{time.time():.3f} CPU18 nice {nice:.3f}%, user+sys {host:.3f}% ({streak}/3)', flush=True)
    if streak == 3:
        break
else:
    raise RuntimeError('no three consecutive samples within the reserved lane limits')
