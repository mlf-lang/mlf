#!/usr/bin/env python3
"""Private return conventions must preserve lazy values and closure entry."""
import argparse
import os
from pathlib import Path
import platform
import shlex
import shutil
import subprocess
import tempfile
import sys

sys.path.insert(0, str(Path(__file__).resolve().parents[2] / 'tools/shared'))
import manifest_toml


def host_target_args():
    sys_name = platform.system()
    if sys_name == 'Linux':
        arch = platform.machine().lower()
        triple = 'x86_64-unknown-linux-gnu' if arch in ('x86_64', 'amd64') else 'aarch64-unknown-linux-gnu'
        return ['--target', triple]
    if sys_name == 'Windows':
        return ['--target', 'x86_64-pc-windows-gnu']
    return []


def check_private_parts_symbols(nm, obj, marker, strict_local, min_unique):
    lines = subprocess.check_output([nm, '-P', obj], text=True).splitlines()
    defined = []
    for line in lines:
        parts = line.split()
        if len(parts) < 2:
            continue
        name, sym_type = parts[0], parts[1]
        if not name.startswith(marker) or sym_type == 'U':
            continue
        defined.append((name, sym_type))
    if strict_local:
        non_local = [(n, t) for n, t in defined if t != 't']
        if non_local:
            raise ValueError(f'private result workers must be local (t), got {non_local}')
    else:
        bad_kind = [(n, t) for n, t in defined if t not in ('t', 'T')]
        if bad_kind:
            raise ValueError(f'unexpected symbol type for private result workers: {bad_kind}')
    unique_names = {n for n, _ in defined}
    if len(unique_names) < min_unique:
        raise ValueError(f'expected at least {min_unique} unique private result workers in {obj}, got {sorted(unique_names)}')


def check_normal_equals_profile(driver, target_args, source, obj, work):
    prof_obj = work / (obj.stem + '.profile.o')
    subprocess.run(
        [*driver, '--emit-object', *target_args, '--object', prof_obj, source],
        check=True,
        cwd=work,
        env=dict(os.environ, PATH=str(work / 'no-tools'), MLF_NCG_PROFILE='1'),
        capture_output=True,
    )
    if obj.read_bytes() != prof_obj.read_bytes():
        raise ValueError(f'MLF_NCG_PROFILE=1 changed generated object bytes for {source.name}')


def exercise_open_world_split(compiler, runtime, clang, work):
    """P1-1: LibraryEntry & RootEntry must stay open-world across bidirectional LLVM/NCG links."""
    exe_suffix = '.exe' if platform.system() == 'Windows' else ''
    mlfpkg = compiler.with_name('mlfpkg' + exe_suffix)
    runner = compiler.with_name('mlf-build-runner' + exe_suffix)
    if not (mlfpkg.is_file() and runner.is_file()):
        return
    proj = work / 'open-world'
    (proj / 'lib').mkdir(parents=True)
    (proj / 'root').mkdir(parents=True)
    header = (
        '-- mlf:syntax shared-haskell-v1\n'
        '{-# LANGUAGE FlexibleContexts, FlexibleInstances, KindSignatures, '
        'MultiParamTypeClasses, OverloadedStrings, RankNTypes, NoImplicitPrelude, '
        'NoMonomorphismRestriction #-}\n'
    )
    # Library defines OpenBox and only constructs eager OpenBox 1 internally,
    # while Root passes a lazy thunk OpenBox (addInt 40 1) or OpenBox (panic ...).
    (proj / 'lib' / 'OpenBox.hs').write_text(
        header
        + 'module OpenBox (OpenBox(..), makeEagerBox, readOpenBox, ignoreOpenBox) where\n'
        + 'import MLF.Primitive\n'
        + 'data OpenBox = OpenBox Int\n'
        + 'makeEagerBox :: Int -> OpenBox\n'
        + 'makeEagerBox x = seq x (OpenBox 1)\n'
        + 'readOpenBox :: OpenBox -> Int\n'
        + 'readOpenBox b = case b of { OpenBox v -> addInt v 1 }\n'
        + 'ignoreOpenBox :: OpenBox -> Int\n'
        + 'ignoreOpenBox b = case b of { OpenBox _ -> 99 }\n'
    )
    manifest_toml.write(proj / 'lib' / 'mlf.toml', {
        'format': 1,
        'name': 'openbox',
        'version': '0.1.0',
        'source-syntax': 'shared-haskell-v1',
        'library': {'modules': {'OpenBox': 'OpenBox.hs'}},
    })
    (proj / 'root' / 'Main.hs').write_text(
        header
        + 'module Main where\n'
        + 'import MLF.Primitive\n'
        + 'import OpenBox\n'
        + 'main :: IO ()\n'
        + 'main = ioBind (getArg 0) (\\arg ->\n'
        + '  let mode = readInt arg\n'
        + '      eager = readOpenBox (makeEagerBox 5)\n'
        + '      lazyVal = readOpenBox (OpenBox (addInt 40 1))\n'
        + '      ignored = ignoreOpenBox (OpenBox (panic "lazy-ignored"))\n'
        + '      forced = if eqInt mode 0 then addInt eager (addInt lazyVal ignored) else readOpenBox (OpenBox (panic "lazy-forced"))\n'
        + '   in printInt forced)\n'
    )
    manifest_toml.write(proj / 'root' / 'mlf.toml', {
        'format': 1,
        'name': 'openroot',
        'version': '0.1.0',
        'source-syntax': 'shared-haskell-v1',
        'dependencies': {'openbox': {'path': '../lib'}},
        'executables': {'app': {'main': 'Main.hs'}},
    })
    env = dict(os.environ, MLF_BUILD_RUNNER=str(runner))
    for lib_be, root_be in (('mlf-ncg', 'mlf-ncg'), ('mlf-ncg', 'llvm'), ('llvm', 'mlf-ncg')):
        tag = f'{lib_be}_to_{root_be}'
        bdir = proj / f'build-{tag}'
        cdir = proj / f'cache-{tag}'
        cmd = [
            str(mlfpkg),
            '--manifest', str(proj / 'root' / 'mlf.toml'),
            '--build-dir', str(bdir),
            '--cache-dir', str(cdir),
            '--compiler', str(compiler),
            '--clang', clang,
            '--runtime', str(runtime),
            f'--backend={root_be}',
            '--backend-crate', f'openbox/0.1.0/library={lib_be}',
            '--jobs', '1',
            'build', '--target', 'app', '--crate-layout', 'multi', '--schedule', 'split', '--link-mode', 'native',
        ]
        res = subprocess.run(cmd, cwd=proj, env=env, capture_output=True, timeout=180)
        if res.returncode != 0:
            raise ValueError((tag, 'build failed', res.returncode, res.stdout.decode(errors='replace'), res.stderr.decode(errors='replace')))
        app = bdir / 'bin' / ('app' + exe_suffix)
        r0 = subprocess.run([app, '0'], cwd=proj, capture_output=True, timeout=60,
                            env=dict(os.environ, MLF_NURSERY_MB='1', MLF_GC_VERIFY='2'))
        if r0.returncode != 0 or r0.stdout != b'143\n' or r0.stderr:
            raise ValueError((tag, 'mode 0', r0.returncode, r0.stdout, r0.stderr))
        r1 = subprocess.run([app, '1'], cwd=proj, capture_output=True, timeout=60,
                            env=dict(os.environ, MLF_NURSERY_MB='1', MLF_GC_VERIFY='2'))
        if r1.returncode == 0 or b'lazy-forced' not in r1.stderr:
            raise ValueError((tag, 'mode 1', r1.returncode, r1.stdout, r1.stderr))


def exercise(compiler, runtime, work):
    source = Path(__file__).resolve().with_name('Parts.hs')
    sys_name = platform.system()
    is_linux = sys_name == 'Linux'
    is_windows = sys_name == 'Windows'
    exe_suffix = '.exe' if is_windows else ''
    target_args = host_target_args()
    sym_prefix = '' if (is_linux or is_windows) else '_'
    nm = shutil.which('nm') or shutil.which('llvm-nm') or '/usr/bin/nm'
    clang = shutil.which('clang') or '/usr/bin/clang'
    cflags = shlex.split(subprocess.check_output(['pkg-config', '--cflags', 'gmp'], text=True))
    libs = shlex.split(subprocess.check_output(['pkg-config', '--libs', 'gmp'], text=True))
    extra_libs = ['-lm'] if is_linux else (['-lm', '-lshell32'] if is_windows else [])
    obj = work/'parts.o'
    exe = work/('parts' + exe_suffix)
    driver = [compiler, '--no-prelude']
    subprocess.run([*driver, '--emit-object', *target_args, '--object', obj, source], check=True, cwd=work,
                   env=dict(os.environ, PATH=str(work/'no-tools')))
    check_normal_equals_profile(driver, target_args, source, obj, work)
    marker = sym_prefix + 'mlf.parts.'
    check_private_parts_symbols(nm, obj, marker, is_linux or is_windows, 3)
    subprocess.run([clang, *cflags, obj, runtime, *libs, *extra_libs, '-o', exe], check=True, cwd=work)
    for x in (-10, -1, 0, 1, 9, 150000):
        answer = 2*x-9 if x < 0 else 3*x+16
        expected = f'{answer}\n{answer}\n'.encode()
        commands = [[exe, str(x)]]
        if x < 150000:
            commands.append([*driver, '--run', source, '--', str(x)])
        for command in commands:
            run = subprocess.run(command, cwd=work, capture_output=True, timeout=60,
                                 env=dict(os.environ, MLF_NURSERY_MB='1', MLF_GC_VERIFY='2'))
            if run.returncode or run.stdout != expected or (command[0] == exe and run.stderr):
                raise ValueError((x, command, run.returncode, run.stdout, run.stderr[-200:]))
    source = source.with_name('StaticResults.hs')
    obj = work / 'static-results.o'
    exe = work / ('static-results' + exe_suffix)
    subprocess.run([*driver, '--emit-object', *target_args, '--object', obj, source], check=True, cwd=work,
                   env=dict(os.environ, PATH=str(work/'no-tools')))
    check_normal_equals_profile(driver, target_args, source, obj, work)
    check_private_parts_symbols(nm, obj, marker, is_linux or is_windows, 1)
    subprocess.run([clang, *cflags, obj, runtime, *libs, *extra_libs, '-o', exe], check=True, cwd=work)
    for value in ('different', '', 'old'):
        expected = f'3\n{len(value)}\n{len(value)}\n'.encode()
        for command in ([exe, value], [*driver, '--run', source, '--', value]):
            run = subprocess.run(command, cwd=work, capture_output=True, timeout=60,
                                 env=dict(os.environ, MLF_NURSERY_MB='1', MLF_GC_VERIFY='2'))
            if run.returncode or run.stdout != expected or (command[0] == exe and run.stderr):
                raise ValueError((value, command, run.returncode, run.stdout, run.stderr[-200:]))

    ww_source = source.with_name('WorkerWrapper.hs')
    ww_obj = work / 'worker-wrapper.o'
    ww_exe = work / ('worker-wrapper' + exe_suffix)
    subprocess.run([*driver, '--emit-object', *target_args, '--object', ww_obj, ww_source], check=True, cwd=work,
                   env=dict(os.environ, PATH=str(work / 'no-tools')))
    check_normal_equals_profile(driver, target_args, ww_source, ww_obj, work)
    check_private_parts_symbols(nm, ww_obj, marker, is_linux or is_windows, 2)
    nm_lines = subprocess.check_output([nm, '-P', ww_obj], text=True).splitlines()
    ww_syms = {
        parts[0] for line in nm_lines
        for parts in [line.split()]
        if len(parts) >= 2 and parts[1] != 'U' and parts[0].endswith('.ww')
    }
    if len(ww_syms) < 3:
        raise ValueError(f'expected at least 3 .ww unboxed workers in {ww_obj}, got {sorted(ww_syms)}')
    st_syms = {
        parts[0] for line in nm_lines
        for parts in [line.split()]
        if len(parts) >= 2 and parts[1] != 'U' and (sym_prefix + 'mlf.st.worker.') in parts[0]
    }
    if len(st_syms) < 2:
        raise ValueError(f'expected varying-width mutual ST workers (>=2) in {ww_obj}, got {sorted(st_syms)}')
    defined_syms = {
        parts[0] for line in nm_lines
        for parts in [line.split()]
        if len(parts) >= 2 and parts[1] != 'U'
    }
    undef_syms = {
        parts[0] for line in nm_lines
        for parts in [line.split()]
        if len(parts) >= 2 and parts[1] == 'U'
    }
    if (sym_prefix + 'mlf_execute_st_lazy') not in undef_syms:
        raise ValueError(f'expected ST slow-path runtime call mlf_execute_st_lazy in {ww_obj}')
    for st_sym in sorted(st_syms):
        worker_sym = st_sym.replace('mlf.st.worker.', 'mlf.worker.', 1)
        if worker_sym not in defined_syms:
            raise ValueError(f'missing boxed slow-path fallback {worker_sym} for {st_sym} in {ww_obj}')
    subprocess.run([clang, *cflags, ww_obj, runtime, *libs, *extra_libs, '-o', ww_exe], check=True, cwd=work)
    gc_envs = [
        dict(os.environ, MLF_NURSERY='1', MLF_NURSERY_MB='1', MLF_GC_VERIFY='2'),
        dict(os.environ, MLF_NURSERY='0', MLF_GC_VERIFY='2'),
    ]
    for mode in range(30):
        if mode != 18:
            ref = subprocess.run([*driver, '--run', ww_source, '--', str(mode)],
                                 cwd=work, capture_output=True, timeout=60)
            exp_rc = ref.returncode
            exp_out = ref.stdout
            exp_err_line = ref.stderr.splitlines()[-1] if ref.stderr.splitlines() else b''
        else:
            # 25000 steps: acc=6250.0, x=1.0+12500.0=12501.0, y=2.0-6250.0=-6248.0,
            # last wideSum(1..6)=21 -> total = 12524.0 -> IEEE754 bits = 0x40C8760000000000 = 4668110756141596672
            exp_rc = 0
            exp_out = b'4668110756141596672\n'
            exp_err_line = b''
        for env in gc_envs:
            run = subprocess.run([ww_exe, str(mode)], cwd=work, capture_output=True, timeout=60, env=env)
            if bool(run.returncode) != bool(exp_rc) or run.stdout != exp_out:
                raise ValueError((mode, env.get('MLF_NURSERY'), exp_rc, run.returncode, exp_out, run.stdout, run.stderr[-200:]))
            if exp_rc != 0:
                if exp_err_line and exp_err_line not in run.stderr:
                    raise ValueError((mode, 'error mismatch', exp_err_line, run.stderr))
                if mode == 27 and (b'fp-first' not in run.stderr or b'fp-second' in run.stderr):
                    raise ValueError((mode, 'expected fp-first before fp-second', run.stderr))
                if mode == 24 and (b'rd-first' not in run.stderr or b'other-second' in run.stderr):
                    raise ValueError((mode, 'expected rd-first before other-second', run.stderr))
                if mode == 25 and b'other-second' not in run.stderr:
                    raise ValueError((mode, 'expected other-second panic', run.stderr))
            elif run.stderr:
                raise ValueError((mode, 'unexpected stderr', run.stderr))
    exercise_open_world_split(compiler, runtime, clang, work)
    print('Private results, worker/wrapper unboxing, strictness, open-world split, GC and static-handle scope passed')


if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('compiler', type=Path)
    parser.add_argument('runtime', type=Path)
    args = parser.parse_args()
    with tempfile.TemporaryDirectory(prefix='ncg-results-') as temp:
        exercise(args.compiler.resolve(), args.runtime.resolve(), Path(temp))
