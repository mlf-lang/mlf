"""Summarize MLF_QUERY_PROFILE clocks from one completed production split build."""
import argparse
from collections import Counter
import hashlib
import json
from pathlib import Path, PurePosixPath, PureWindowsPath

from summarize_split_phases import digest, read


CLOCKS = ('graph_ms', 'load_ms', 'infer_ms', 'finish_ms', 'output_ms', 'publish_ms')


def query_path(report, job, cache):
    recorded = job['query_report']
    if cache is None:
        return Path(recorded)
    original = report['cache_directory']
    path_type = PureWindowsPath if PureWindowsPath(original).drive else PurePosixPath
    relative = path_type(recorded).relative_to(original)
    if '..' in relative.parts:
        raise ValueError(f"query is outside the recorded cache for {job['job_id']}")
    return cache.joinpath(*relative.parts)


def observed_job(report, job, cache):
    path = query_path(report, job, cache)
    clock = path.with_suffix('.query-profile')
    query = read(path)
    times = read(clock)
    if set(times) != set(CLOCKS) or any(type(ms) is not int or ms < 0 for ms in times.values()):
        raise ValueError(f'invalid query clock in {clock}')
    groups = query['groups']
    if any(type(group['cached']) is not bool for group in groups):
        raise ValueError(f'invalid cache decision in {path}')
    reused = sum(group['cached'] for group in groups)
    counts = dict(group_count=len(groups), reused_groups=reused, inferred_groups=len(groups) - reused)
    expected = job['queries']
    if (any(expected[key] != value for key, value in counts.items())
            or query['reused_groups'] != reused or query['inferred_groups'] != counts['inferred_groups']
            or query['crate'] != job['crate'] or expected['crate'] != job['crate']
            or query['semantic_fingerprint'] != expected['semantic_fingerprint']):
        raise ValueError(f'query identity or cache counts disagree for {job["job_id"]}')
    members = [{'id': group['id'], 'members': group['members']} for group in groups]
    ordered = json.dumps(members, sort_keys=True, separators=(',', ':')).encode()
    return dict(crate=job['crate'], queries_sha256=digest(path), profile_sha256=digest(clock),
                ordered_groups_sha256=hashlib.sha256(ordered).hexdigest(), counts=counts, ms=times)


def summary(receipt_path, report_path, cache=None):
    receipt = read(receipt_path)
    if receipt['schedule'] != 'split' or digest(report_path) != receipt['package_report_sha256']:
        raise ValueError('supply the package report referenced by the completed split receipt')
    report = read(report_path)
    if not report['complete']:
        raise ValueError('incomplete package build')
    compiler = report['toolchain']['compiler']
    if receipt['tool_sha256']['compiler'] != compiler['sha256']:
        raise ValueError('package report and split receipt identify different compilers')
    actions = Counter()
    for command in report['commands']:
        argv = command['argv']
        if (len(argv) > 4 and argv[0] == compiler['path'] and argv[1:3] == ['build', '--emit']
                and argv[3] in ('checked', 'library-llvm', 'llvm') and '-o' in argv[4:]
                and '--interface' not in argv[4:] and '--steps' not in argv[4:]):
            if command['exit_code'] != 0:
                raise ValueError(f"failed source compilation for {command['job_id']}")
            actions[command['job_id']] += 1
    rows = {}
    cached = []
    seen = set()
    claimed = Counter()
    for job in report['crates']:
        key = job['job_id']
        if key in seen:
            raise ValueError(f'duplicate package job {key}')
        seen.add(key)
        query = job['queries']
        if query['outer_cached'] is not job['outer_cached']:
            raise ValueError(f'inconsistent package cache decision for {key}')
        for field in ('group_count', 'inferred_groups', 'reused_groups'):
            if type(query[field]) is not int or query[field] < 0:
                raise ValueError(f'invalid package query count for {key}')
            claimed[field] += query[field]
        if job['outer_cached'] is True:
            if key in actions or query['inferred_groups'] != 0 or query['reused_groups'] != query['group_count']:
                raise ValueError(f'cached job {key} claims current compilation work')
            cached.append(key)
            continue
        if job['outer_cached'] is not False or actions[key] != 1:
            raise ValueError(f'expected one successful source compilation for {key}')
        rows[key] = observed_job(report, job, cache)
    if set(actions) - seen:
        raise ValueError('source compilation missing from the package job table')
    if dict(claimed) != receipt['queries']:
        raise ValueError('package job counts differ from the complete split receipt')
    totals = {field: sum(row['ms'][field] for row in rows.values()) for field in CLOCKS}
    return dict(compiler_sha256=compiler['sha256'], package_report_sha256=digest(report_path),
                split_receipt_sha256=digest(receipt_path), workload_sha256=receipt['workload_sha256'],
                products=receipt['products'], cpu=receipt['cpu'], outer_cached_jobs=sorted(cached),
                jobs=rows, totals_ms=totals)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('split_receipt', type=Path)
    parser.add_argument('package_report', type=Path)
    parser.add_argument('--cache', type=Path, help='read the published files from a relocated package cache')
    args = parser.parse_args()
    print(json.dumps(summary(args.split_receipt, args.package_report, args.cache), indent=2, sort_keys=True))


if __name__ == '__main__':
    main()
