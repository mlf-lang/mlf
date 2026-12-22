"""Forward a successful trend without sending logs, paths or command lines."""
import argparse
import json
import os
from pathlib import Path
import re

import benchmark

DISPATCH_EVENTS = {
    benchmark.arm64.LLVM: 'mlf-main-push',
    benchmark.arm64.DIRECT: 'mlf-main-push-ncg',
}
SEMANTIC_BACKEND_KEYS = ('backend', 'seed_backend', 'output_backend')
FUSED_STAGES_NCG = ['source-to-object', 'native-link']


def take(item, fields):
    return {key: item[key] for key in fields.split() if key in item}


def metrics(run, *, include_output_backend=False):
    fields = ('status passed endpoint commit_sha cpu_pinned jobs reused_groups fresh_groups '
              'producer_sha256 runtime_sha256 wall_seconds cpu_seconds user_seconds system_seconds '
              'peak_rss_bytes emlf_peak_rss_bytes sampled_process_tree_peak_rss_bytes')
    if include_output_backend:
        fields += ' output_backend'
    result = take(run, fields)
    result['stages'] = [take(s, 'name wall_seconds cpu_seconds') for s in run['stages']]
    result['artifacts'] = {name: take(art, 'bytes count sha256') for name, art in run['artifacts'].items()}
    if 'rts' in run:
        result['rts'] = take(run['rts'], 'bytes_allocated max_live_bytes')
    if 'gc' in run:
        result['gc'] = take(run['gc'], 'measurement allocation_is_lower_bound '
                            'observed_allocated_bytes_at_collections collection_count '
                            'complete_collection_seconds world_stopped_seconds peak_heap_bytes '
                            'stream_count compiler_stream_count manager_stream_count')
    if run.get('endpoint') in ('crate-plan-v1', 'production-split-native-v1'):
        result['cold_dir_bytes'] = sum(p.stat().st_size for p in Path(run['cold_dir']).rglob('*')
                                       if p.is_file() and not p.is_symlink())
    return result


def _artifact_positive(artifacts, key, *, need_count=False, expected_count=None):
    if not isinstance(artifacts, dict):
        return False
    art = artifacts.get(key)
    if not isinstance(art, dict):
        return False
    size = art.get('bytes')
    if type(size) is not int or size <= 0:
        return False
    if need_count:
        count = art.get('count')
        if type(count) is not int or count <= 0:
            return False
        if expected_count is not None and count != expected_count:
            return False
    return True


def _stage_names(run, *, fused=False):
    stages = run.get('stages')
    if not isinstance(stages, list):
        return []
    out = []
    for stage in stages:
        if not isinstance(stage, dict) or not isinstance(stage.get('name'), str):
            return []
        name = stage['name']
        out.append(name.rsplit(':', 1)[-1] if fused else name)
    return out


def _legacy_llvm_provenance(report, cohort):
    host = report['host']
    if set(host) != {'cpu_pinned'} or not benchmark._is_nonneg_int(host['cpu_pinned']):
        raise ValueError('legacy trend dispatch requires Linux cpu_pinned host affinity')
    setup_argv = report['native_producer'].get('setup_measurement', {}).get('argv', [])
    if any(token.startswith('--backend=') or token in ('--ncg', '--backend') or token.startswith('--ncg=')
           for token in setup_argv):
        raise ValueError('legacy trend dispatch rejected non-LLVM seed command')
    for lane, run in cohort['head'].items():
        if any(any(token.startswith('--backend=') or token in ('--ncg', '--backend') or token.startswith('--ncg=')
                   for token in stage.get('argv', []))
               for stage in run['stages']):
            raise ValueError(f'legacy trend dispatch rejected non-LLVM {lane} command')
        if lane.endswith('_fused'):
            stage_names = [stage['name'].split(':')[-1] for stage in run['stages']]
            if (stage_names != ['source-to-llvm', 'llvm-to-object', 'native-link']
                    or 'program_ll' not in run.get('artifacts', {})):
                raise ValueError(f'legacy trend dispatch lacks positive LLVM evidence for {lane}')
            benchmark.matrix.validate_llvm_fused_argv(f'head.{lane}', run)
        else:
            artifacts = run.get('artifacts', {})
            if 'llvm' not in artifacts or 'objects' in artifacts:
                raise ValueError(f'legacy trend dispatch lacks positive LLVM evidence for {lane}')


def _validate_semantic_containers(report, cohort, head_producer, native_producer, target_backend):
    ghc_containers = [('matrix.ghc', cohort['ghc'])]
    if isinstance(report.get('cold_build_a_ghc'), dict):
        ghc_containers.append(('cold_build_a_ghc', report['cold_build_a_ghc']))
    for label, obj in ghc_containers:
        if (obj.get('ncg') is not None or obj.get('seed_ncg') is not None
                or any(key in obj for key in SEMANTIC_BACKEND_KEYS)):
            raise ValueError(f'{target_backend} trend dispatch rejects backend metadata on {label}')

    containers = [
        ('report', report),
        ('head_producer', head_producer),
        ('native_producer', native_producer),
    ]
    for alias in ('cold_build_head_hosted_mlf', 'cold_build_head_native_mlf'):
        if isinstance(report.get(alias), dict):
            containers.append((alias, report[alias]))
    for lane, run in cohort['head'].items():
        if isinstance(run, dict):
            containers.append((f'matrix.head.{lane}', run))

    for label, obj in containers:
        if obj.get('ncg') is not None or obj.get('seed_ncg') is not None:
            raise ValueError(f'{target_backend} trend dispatch rejects external NCG tool metadata on {label}')
        for key in SEMANTIC_BACKEND_KEYS:
            if key in obj and obj[key] != target_backend:
                raise ValueError(f'{target_backend} trend dispatch rejects {label}.{key}={obj[key]!r}')


def _validate_ncg_dispatch(report, cohort, host, head_producer, native_producer, config):
    audit = benchmark.arm64
    if (host.get('os') != 'linux'
            or host.get('machine') != 'x86_64'
            or host.get('scheduling') != 'linux-affinity'
            or not benchmark._is_nonneg_int(host.get('cpu_pinned'))
            or 'cpu_model' in host):
        raise ValueError('mlf-ncg trend dispatch requires explicit Linux x86_64 linux-affinity host metadata')
    if head_producer.get('ghc_version') != config['environment']['ghc_version']:
        raise ValueError('mlf-ncg trend dispatch ghc_version does not match pinned config')
    if report.get('frozen_source') != config['frozen_source']:
        raise ValueError('mlf-ncg trend dispatch frozen_source does not match pinned config')

    ghc_run = cohort['ghc']
    if _stage_names(ghc_run, fused=False) != ['ghc-o2-cold'] or not _artifact_positive(ghc_run.get('artifacts'), 'emlf'):
        raise ValueError('mlf-ncg trend dispatch requires ghc-o2-cold stage and positive emlf artifact on GHC leg')

    head_lanes = cohort['head']
    expected_lanes = set(benchmark.matrix.LANES)
    if set(head_lanes) != expected_lanes:
        raise ValueError('mlf-ncg trend dispatch requires all four matrix lanes')

    if (head_producer.get('output_backend') != audit.DIRECT
            or native_producer.get('seed_backend') != audit.DIRECT
            or native_producer.get('output_backend') != audit.DIRECT):
        raise ValueError('mlf-ncg trend dispatch requires explicit mlf-ncg seed and output producers')

    expected_crates = config['frozen_source']['crate_count']
    for lane, run in head_lanes.items():
        if run.get('status') != 'passed' or run.get('passed') is not True:
            raise ValueError(f'mlf-ncg trend dispatch requires all four lanes to pass ({lane})')
        if run.get('output_backend') != audit.DIRECT:
            raise ValueError(f'mlf-ncg trend dispatch requires {lane}.output_backend == {audit.DIRECT!r}')
        artifacts = run.get('artifacts') if isinstance(run.get('artifacts'), dict) else {}
        if lane.endswith('_fused'):
            if _stage_names(run, fused=True) != FUSED_STAGES_NCG:
                raise ValueError(f'mlf-ncg trend dispatch requires {FUSED_STAGES_NCG} stages on {lane}')
            if (not _artifact_positive(artifacts, 'emlf')
                    or not _artifact_positive(artifacts, 'program_o')
                    or 'program_ll' in artifacts
                    or 'llvm' in artifacts
                    or 'objects' in artifacts):
                raise ValueError(f'mlf-ncg trend dispatch fused lane {lane} requires emlf + program_o without LLVM IR')
        else:
            expected_stage = ['hosted-cold-build' if lane == 'hosted_split' else 'native-cold-build']
            if _stage_names(run, fused=False) != expected_stage:
                raise ValueError(f'mlf-ncg trend dispatch requires {expected_stage} stage on {lane}')
            if (not _artifact_positive(artifacts, 'emlf')
                    or not _artifact_positive(artifacts, 'objects', need_count=True, expected_count=expected_crates)
                    or 'llvm' in artifacts
                    or 'program_ll' in artifacts):
                raise ValueError(
                    f'mlf-ncg trend dispatch split lane {lane} requires emlf + objects (count={expected_crates}) without LLVM IR'
                )


def payload(report, sha, run_id, backend=None):
    audit = benchmark.arm64
    target_backend = audit.LLVM if backend is None else backend
    if target_backend not in DISPATCH_EVENTS:
        raise ValueError(f'unsupported trend dispatch backend: {target_backend!r}')
    if not isinstance(sha, str) or not re.fullmatch(r'[0-9a-f]{40}', sha):
        raise ValueError(f'{target_backend} trend dispatch requires a 40-character lowercase hex SHA')
    if isinstance(run_id, bool) or not re.fullmatch(r'[1-9][0-9]*', str(run_id)):
        raise ValueError(f'{target_backend} trend dispatch requires a positive integer run_id')
    evaluation = report.get('evaluation')
    matrix = report.get('matrix')
    if (report.get('schema') != benchmark.REPORT_SCHEMA
            or report.get('head_sha') != sha
            or report.get('base_sha') is not None
            or report.get('error') not in (None, '')
            or report.get('mode') != 'trend'
            or not isinstance(matrix, dict)
            or type(matrix.get('repeats')) is not int
            or matrix['repeats'] != 1
            or not isinstance(evaluation, dict)
            or evaluation.get('passed') is not True
            or report.get('complete') is not True):
        raise ValueError('only successful matched main trend reports can be dispatched')
    host = report.get('host')
    if (report.get('backend_matrix_requested') or 'backend_matrix' in report
            or not isinstance(host, dict) or not benchmark._is_nonneg_int(host.get('cpu_pinned'))
            or 'cpu_model' in host
            or (isinstance(host.get('platform'), str)
                and any(tag in host['platform'].lower() for tag in ('darwin', 'macos')))):
        raise ValueError(f'only Linux {target_backend} trend reports can be dispatched')
    config = benchmark.load_json_unique(benchmark.HERE / 'config.json')
    cohort, = report['matrix']['rounds']
    projection = benchmark.matrix.split_projection(cohort)
    if projection != config['split_projection']:
        raise ValueError('unexpected frozen split projection')
    try:
        benchmark.matrix.validate(benchmark, report, config)
    except KeyError as exc:
        raise ValueError(f'missing report field required for trend dispatch: {exc}') from exc
    head_producer = report['head_producer']
    native_producer = report['native_producer']
    _validate_semantic_containers(report, cohort, head_producer, native_producer, target_backend)

    if target_backend == audit.LLVM:
        if 'cross_seed_llvm' in report:
            raise ValueError('llvm trend dispatch rejects cross_seed_llvm metadata')
        if 'pinned_codegen' in report:
            raise ValueError('llvm trend dispatch rejects pinned_codegen metadata')
        modern = (
            any(key in host for key in ('os', 'scheduling', 'machine', 'platform', 'node', 'python'))
            or any(key in item
                   for item in (head_producer, native_producer, *cohort['head'].values())
                   for key in ('output_backend', 'seed_backend', 'ncg', 'seed_ncg',
                               'seed_object_actions', 'object_actions'))
        )
        if modern:
            if host.get('os') != 'linux' or host.get('scheduling') != 'linux-affinity':
                raise ValueError('current trend dispatch requires explicit Linux affinity host metadata')
            if (head_producer.get('ncg') is not None
                    or head_producer.get('output_backend') != audit.LLVM
                    or native_producer.get('ncg') is not None
                    or native_producer.get('seed_ncg') is not None
                    or native_producer.get('seed_backend') != audit.LLVM
                    or native_producer.get('output_backend') != audit.LLVM
                    or any(run.get('ncg') is not None or run.get('output_backend') != audit.LLVM
                           for run in cohort['head'].values())):
                raise ValueError('legacy trend dispatch only accepts explicit LLVM seed and output reports')
        else:
            _legacy_llvm_provenance(report, cohort)
        ghc = metrics(cohort['ghc'])
        head = {key: metrics(run) for key, run in cohort['head'].items()}
        compact = take(report, 'schema mode complete head_sha timestamp_utc frozen_source ratios')
        compact.update(
            split_projection=projection,
            evaluation={'passed': True}, host=take(report['host'], 'cpu_pinned'),
            head_producer=take(report['head_producer'], 'ghc_version emlf_bytes'),
            native_producer=take(report['native_producer'], 'setup_wall_seconds'),
            cold_build_a_ghc=ghc, cold_build_head_hosted_mlf=head['hosted_fused'],
            cold_build_head_native_mlf=head['native_split'],
            matrix={'schema': report['matrix']['schema'], 'repeats': 1,
                    'rounds': [{'order': cohort['order'], 'ghc': ghc, 'head': head}]})
        run_id_value = str(run_id)
    else:
        _validate_ncg_dispatch(report, cohort, host, head_producer, native_producer, config)
        ghc = metrics(cohort['ghc'])
        head = {key: metrics(run, include_output_backend=True) for key, run in cohort['head'].items()}
        compact = take(report, 'schema mode complete head_sha timestamp_utc frozen_source ratios')
        compact.update(
            seed_backend=audit.DIRECT,
            output_backend=audit.DIRECT,
            split_projection=projection,
            evaluation={'passed': True},
            host=take(report['host'], 'os machine scheduling cpu_pinned'),
            head_producer=take(report['head_producer'], 'ghc_version emlf_bytes output_backend'),
            native_producer=take(report['native_producer'], 'setup_wall_seconds seed_backend output_backend'),
            cold_build_a_ghc=ghc,
            cold_build_head_hosted_mlf=head['hosted_fused'],
            cold_build_head_native_mlf=head['native_split'],
            matrix={'schema': report['matrix']['schema'], 'repeats': 1,
                    'rounds': [{'order': cohort['order'], 'ghc': ghc, 'head': head}]})
        if 'cross_seed_llvm' in report:
            cross = report['cross_seed_llvm']
            if (not isinstance(cross, dict)
                    or cross.get('seed_backend') != audit.LLVM
                    or cross.get('output_backend') != audit.DIRECT
                    or cross.get('ncg') is not None
                    or cross.get('seed_ncg') is not None):
                raise ValueError('cross_seed_llvm requires seed_backend=llvm and output_backend=mlf-ncg')
            cross_prod = cross.get('native_producer')
            if (not isinstance(cross_prod, dict)
                    or cross_prod.get('seed_backend') != audit.LLVM
                    or cross_prod.get('output_backend') != audit.DIRECT):
                raise ValueError('cross_seed_llvm.native_producer requires seed_backend=llvm and output_backend=mlf-ncg')
            cross_lanes = cross.get('lanes')
            if not isinstance(cross_lanes, dict) or set(cross_lanes) != {'native_fused', 'native_split'}:
                raise ValueError('cross_seed_llvm requires exactly native_fused and native_split lanes')
            for lane_key, lane_run in cross_lanes.items():
                if (not isinstance(lane_run, dict)
                        or lane_run.get('status') != 'passed'
                        or lane_run.get('passed') is not True
                        or lane_run.get('output_backend') != audit.DIRECT):
                    raise ValueError(f'cross_seed_llvm.{lane_key} must pass with output_backend=mlf-ncg')
                artifacts = lane_run.get('artifacts') if isinstance(lane_run.get('artifacts'), dict) else {}
                if lane_key == 'native_fused':
                    if (_stage_names(lane_run, fused=True) != FUSED_STAGES_NCG
                            or not _artifact_positive(artifacts, 'emlf')
                            or not _artifact_positive(artifacts, 'program_o')
                            or 'program_ll' in artifacts or 'llvm' in artifacts or 'objects' in artifacts):
                        raise ValueError('cross_seed_llvm.native_fused requires emlf + program_o without LLVM IR')
                else:
                    expected_crates = config['frozen_source']['crate_count']
                    if (_stage_names(lane_run, fused=False) != ['native-cold-build']
                            or not _artifact_positive(artifacts, 'emlf')
                            or not _artifact_positive(artifacts, 'objects', need_count=True, expected_count=expected_crates)
                            or 'llvm' in artifacts or 'program_ll' in artifacts):
                        raise ValueError('cross_seed_llvm.native_split requires emlf + objects without LLVM IR')
            compact['cross_seed_llvm'] = {
                'seed_backend': audit.LLVM,
                'output_backend': audit.DIRECT,
                'native_producer': take(cross_prod, 'setup_wall_seconds seed_backend output_backend'),
                'lanes': {
                    k: metrics(cross_lanes[k], include_output_backend=True)
                    for k in ('native_fused', 'native_split')
                },
                'ratios': cross.get('ratios'),
            }
        if 'pinned_codegen' in report:
            pinned = report['pinned_codegen']
            pin_cfg = config.get('pinned_codegen_source')
            if (not isinstance(pinned, dict)
                    or not isinstance(pin_cfg, dict)
                    or pinned.get('schema') != benchmark.pinned_codegen.SCHEMA
                    or pinned.get('pin_commit') != pin_cfg.get('commit')
                    or pinned.get('pin_source_tree_sha256') != pin_cfg.get('source_tree_sha256')
                    or pinned.get('pin_runtime_tree_sha256') != pin_cfg.get('runtime_tree_sha256')
                    or pinned.get('output_backend') != audit.DIRECT):
                raise ValueError('pinned_codegen metadata does not match pinned_codegen_source config')
            pin_lanes = pinned.get('lanes')
            if not isinstance(pin_lanes, dict) or set(pin_lanes) != set(benchmark.pinned_codegen.SEEDS):
                raise ValueError('pinned_codegen requires ghc_seed, llvm_seed, and ncg_seed lanes')
            for seed_key in benchmark.pinned_codegen.SEEDS:
                lane_run = pin_lanes[seed_key]
                if (not isinstance(lane_run, dict)
                        or lane_run.get('status') != 'passed'
                        or lane_run.get('passed') is not True
                        or lane_run.get('commit_sha') != pin_cfg['commit']
                        or lane_run.get('output_backend') != audit.DIRECT
                        or lane_run.get('ncg') is not None
                        or lane_run.get('seed_ncg') is not None):
                    raise ValueError(f'pinned_codegen.{seed_key} must pass at pin_commit with output_backend=mlf-ncg')
                artifacts = lane_run.get('artifacts') if isinstance(lane_run.get('artifacts'), dict) else {}
                if (_stage_names(lane_run, fused=True) != FUSED_STAGES_NCG
                        or not _artifact_positive(artifacts, 'emlf')
                        or not _artifact_positive(artifacts, 'program_o')
                        or 'program_ll' in artifacts or 'llvm' in artifacts or 'objects' in artifacts):
                    raise ValueError(f'pinned_codegen.{seed_key} requires emlf + program_o without LLVM IR')
            ratios = pinned.get('ratios')
            if (not isinstance(ratios, dict)
                    or any(not benchmark._is_pos_number(ratios.get(k))
                           for k in ('ncg_over_llvm_wall', 'ncg_over_ghc_wall', 'llvm_over_ghc_wall'))):
                raise ValueError('pinned_codegen requires positive ratios')
            compact['pinned_codegen'] = {
                'schema': pinned['schema'],
                'pin_commit': pinned['pin_commit'],
                'pin_source_tree_sha256': pinned['pin_source_tree_sha256'],
                'pin_runtime_tree_sha256': pinned['pin_runtime_tree_sha256'],
                'compiler_runtime_tree_sha256': pinned.get('compiler_runtime_tree_sha256'),
                'output_backend': audit.DIRECT,
                'setup_wall_seconds': pinned.get('setup_wall_seconds'),
                'producers': pinned.get('producers'),
                'lanes': {
                    k: metrics(pin_lanes[k], include_output_backend=True)
                    for k in benchmark.pinned_codegen.SEEDS
                },
                'ratios': ratios,
            }
        run_id_value = str(run_id)

    event_type = DISPATCH_EVENTS[target_backend]
    data = json.dumps({'event_type': event_type,
                       'client_payload': {'sha': sha, 'run_id': run_id_value, 'report': compact}},
                      separators=(',', ':'), allow_nan=False)
    if len(data.encode()) >= 65535:
        raise ValueError('trend payload exceeds the repository dispatch budget')
    return data


def main(argv=None):
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument(
        '--backend',
        choices=(benchmark.arm64.LLVM, benchmark.arm64.DIRECT),
        default=benchmark.arm64.LLVM,
        help='Target dispatch series (llvm -> mlf-main-push, mlf-ncg -> mlf-main-push-ncg)',
    )
    parser.add_argument(
        '--report',
        type=Path,
        default=Path('.mlf-build/frozen-build-benchmark/report.json'),
        help='Path to frozen-build-benchmark report.json',
    )
    parser.add_argument('--sha', default=None, help='Expected commit SHA (defaults to GITHUB_SHA)')
    parser.add_argument('--run-id', default=None, help='Source Actions run ID (defaults to GITHUB_RUN_ID)')
    args = parser.parse_args(argv)
    sha = args.sha if args.sha is not None else os.environ['GITHUB_SHA']
    run_id = args.run_id if args.run_id is not None else os.environ['GITHUB_RUN_ID']
    print(payload(benchmark.load_json_unique(args.report), sha, run_id, backend=args.backend))
    return 0


if __name__ == '__main__':
    raise SystemExit(main())
