"""Verify direct compiler search roots against the manager's actual imports."""
from pathlib import Path
import sys

import build


def manager_modules():
    manifest = build.load_manifest()
    sources = {row['module']: build.ROOT / row['path'] for row in manifest['modules']}
    pending, modules = ['MLF.Entry.Mlfpkg'], {}
    while pending:
        name = pending.pop()
        if name == 'MLF.Primitive' or name in modules:
            continue
        modules[name] = sources[name]
        pending.extend(build.source_imports(sources[name].read_text(encoding='utf-8'),
                                            manifest['source_syntax']))
    return modules


def check_roots(project, legacy, args):
    # The mock is called in a project with spaces. Preserve individual argv
    # elements, and map its library directories back to this checkout.
    entry = 'package/Main.emlf' if legacy else 'package/MLF/Entry/Mlfpkg.hs'
    flags = args[:-2]
    if (args[-2:] != ['--emit-llvm-gc', entry] or len(flags) % 2 or
            any(flag != '-i' for flag in flags[::2])):
        raise ValueError(f'invalid manager compiler arguments: {args}')
    roots = [Path(arg).relative_to(project) for arg in flags[1::2]]
    expected = [p.relative_to(build.ROOT) for p in (build.ROOT / 'libraries').iterdir() if p.is_dir()]
    if not legacy:
        expected.append(Path('bootstrap'))
    if sorted(roots) != sorted(expected):
        raise ValueError(f'incorrect search roots for {entry}: {roots}')
    if legacy:
        return

    modules = manager_modules()

    def unresolved(directories):
        # The entry supplies its own package root. Reject ambiguous and
        # shadowing sources as well as paths missing from the search.
        bases = [build.ROOT / path for path in [*directories, Path('package')]]
        missing = set()
        for name, source in modules.items():
            path = Path(*name.split('.'))
            matches = [p for base in bases for ext in ('.emlf', '.hs')
                       if (p := (base / path).with_suffix(ext)).is_file()]
            if matches != [source]:
                missing.add(name)
        return missing

    missing = unresolved(roots)
    if missing:
        raise ValueError(f'unresolved manager imports: {sorted(missing)}')
    roots.remove(Path('bootstrap'))
    if unresolved(roots) != {'MLF.BuiltinPreludeData'}:
        raise ValueError('expected only MLF.BuiltinPreludeData to require the bootstrap root')
    print(f'{len(modules)} manager modules resolved, only MLF.BuiltinPreludeData needs bootstrap',
          file=sys.stderr)


def check_fallback(runner, producer_dir, links, transports, ghc, flags, fixtures, artifacts):
    """Recompile the unmodified entry against private images, never into the producer."""
    from test_direct import sha

    modules = manager_modules()
    entry = modules.pop('MLF.Entry.Mlfpkg')
    modules.pop('MLF.BuiltinPreludeData')
    # No compiler entry or other consumer of the production image may be
    # linked into the test. Use only the manager's imports and GHC adapters.
    names = set(modules) | {'MLF.Primitive', 'MLF.Host.IO', 'MLF.Host.Async', 'MLF.Host.Base'}
    objects = producer_dir / 'objects'
    deps = [objects / (name.replace('.', '/') + '.o') for name in sorted(names)]
    if not set(deps).issubset(links):
        raise ValueError('missing authenticated manager dependency')
    digest = sha(producer_dir / 'bin/emlf')
    for case, options, expected in [
            ('stale', ['-DSTALE_COUNT'], b'prepared Prelude primitive ABI is stale\nno prior, no witness\n'),
            ('empty', [], b'valid primitive ABI\nno prior, verified witness\n')]:
        work = runner.output / ('manager-' + case)
        (work / 'MLF/Entry').mkdir(parents=True)
        private = []
        for name, source, extra in [
                ('MLF/BuiltinPreludeData', fixtures / 'ManagerImage.hs', options),
                ('MLF/Entry/Mlfpkg', entry, []),
                ('Main', fixtures / 'ManagerEntry.hs', [])]:
            obj, hi = (work / (name + suffix) for suffix in ('.o', '.hi'))
            runner.run(f'{case}-compile-{source.stem}', [ghc, '-c', *flags, *build.EXHAUSTIVENESS_FLAGS,
                       *extra, '-i', '-i' + str(work), '-i' + str(objects), '-o', obj, '-ohi', hi, source])
            private.append(obj)
            artifacts.update({str(p): sha(p) for p in (obj, hi)})
        binary = work / 'driver'
        runner.run(case + '-link', [ghc, *flags, *build.LINK_FLAGS, *private, *deps, *transports, '-o', binary])
        artifacts[str(binary)] = sha(binary)
        runner.run(case + '-entry', [binary, digest, work / 'probe', work / 'fresh'], expected=expected)
        for suffix in ('.mlfci', '.mlfco'):
            pair = Path('cache/.module-state/builtin') / digest / ('unit' + suffix)
            actual, fresh = (work / mode / pair for mode in ('probe', 'fresh'))
            if not fresh.stat().st_size or actual.read_bytes() != fresh.read_bytes():
                raise ValueError(f'{case}: manager fallback differs from fresh {suffix}')
            artifacts.update({str(p): sha(p) for p in (actual, fresh)})


if __name__ == '__main__':
    check_roots(Path.cwd(), sys.argv[1] == 'legacy', sys.argv[2:])
