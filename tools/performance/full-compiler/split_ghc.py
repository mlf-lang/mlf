"""Measure the GHC control on exactly the source files in a split workload."""
import argparse
import json
import os
from pathlib import Path
import subprocess
import sys

from split_workload import digest, source_roots


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    for name in ('workload', 'ghc', 'wrapper', 'output'):
        parser.add_argument('--' + name, type=Path, required=True)
    deps = parser.add_mutually_exclusive_group(required=True)
    deps.add_argument('--package-db', type=Path, help='reuse a fixed primitive package database')
    deps.add_argument('--ghc-host-build', type=Path,
                      help='prepare the fixed package from this GHC bootstrap build before timing')
    parser.add_argument('--cpu', type=int, required=True)
    args = parser.parse_args()
    if args.cpu not in os.sched_getaffinity(0):
        parser.error('select an available CPU')
    ghc, wrapper, workload = (v.resolve(strict=True) for v in
                              (args.ghc, args.wrapper, args.workload))
    version = subprocess.check_output([ghc, '--numeric-version'], text=True).strip()
    if version != '9.14.1':
        parser.error('the issue #67 GHC control requires version 9.14.1')
    data = json.loads(workload.read_bytes())
    roots = source_roots(workload.parent, data['modules'])
    out = args.output.resolve()
    out.mkdir(parents=True, exist_ok=False)
    objects = out / 'objects'
    objects.mkdir()
    here = Path(__file__).resolve().parent
    source = here.parents[2]
    if args.ghc_host_build:
        sys.path.insert(0, str(here.parent / 'compiler-shapes'))
        from prepare import prepare_host_package

        def run(label, command):
            with (out / (label + '.log')).open('wb') as log:
                subprocess.run(command, check=True, stdout=log, stderr=subprocess.STDOUT)

        db = prepare_host_package(ghc, source, args.ghc_host_build.resolve(strict=True),
                                  out / 'dependencies', run, expose_host_io=True)
    else:
        db = args.package_db.resolve(strict=True)
    job = dict(output=str(out), lane='ghc-native', setup=dict(ghc=str(ghc), package_db=str(db)),
               source_roots=roots, wrapper=str(wrapper))
    job_path = out / 'job.json'
    job_path.write_text(json.dumps(job, indent=2) + '\n')
    measure = out / 'measurement'
    subprocess.run([sys.executable, '-B', source / 'tools/profile/measure-process-tree.py',
                    '--source-root', source, '--output', measure, '--label', 'GHC/frozen-emlf',
                    '--tool', ghc, '--', 'taskset', '-c', str(args.cpu), sys.executable, '-B',
                    here / 'worker.py', '--job', job_path], check=True)
    expected = {v['module'] for v in data['modules']} | {'Main'}
    for extension in ('.hi', '.o'):
        compiled = {'.'.join(p.relative_to(objects).with_suffix('').parts)
                    for p in objects.rglob('*' + extension)}
        if compiled != expected:
            raise ValueError(f'GHC {extension} module set differs from the frozen closure')
    stages = json.loads((out / 'stages.json').read_bytes())
    result = json.loads((measure / 'result.json').read_bytes())
    if not stages['complete'] or not result['command_started'] or result['returncode']:
        raise ValueError('GHC build is incomplete')
    stage = stages['stages'][0]
    receipt = dict(producer='GHC ' + version, cpu=args.cpu, workload_sha256=digest(workload),
                   source_ref=data['baseline_ref'], module_count=data['module_count'],
                   wrapper_sha256=digest(wrapper), ghc_sha256=digest(ghc),
                   primitive_package_sha256=digest(db.parent / 'libHSmlf-shape-primitives-0.1.a'),
                   product_sha256=digest(out / 'program'), wall_seconds=result['wall_seconds'],
                   cpu_seconds=result['process_tree_cpu_seconds'],
                   max_individual_process_rss_bytes=stage['max_individual_process_rss_bytes'],
                   sampled_process_tree_peak_rss_bytes=result['sampled_process_tree_peak_rss_bytes'],
                   sampler_result_sha256=digest(measure / 'result.json'))
    (out / 'ghc-receipt.json').write_text(json.dumps(receipt, indent=2) + '\n')


if __name__ == '__main__':
    main()
