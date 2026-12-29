#!/usr/bin/env python3
"""Fast GHC-hosted MLF language-feature smoke for PR CI.

Exercises all shipped pure language-feature examples (elaboration, independent
xMLF --check, LLVM IR emission, and clang -O2 object compilation), all shipped
IO/multi-module examples (interpreter --run + native LLVM execution parity),
and one compact end-to-end runtime feature matrix covering Rank-2/impredicative
polymorphism, recursive ADTs, contextual & multi-parameter typeclasses,
MonadState + do-notation, and deriving Eq on both interpreter and LLVM.
"""
import argparse
import hashlib
import json
import os
import subprocess
import sys
import time
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

PURE_EXAMPLES = [
    ("identity", "examples/identity.emlf"),
    ("choose-id", "examples/choose-id.emlf"),
    ("impredicative", "examples/impredicative.emlf"),
    ("self-application", "examples/self-application.emlf"),
    ("let-polymorphism", "examples/let-polymorphism.emlf"),
    ("partial-annotation", "examples/partial-annotation.emlf"),
    ("maybe", "examples/maybe.emlf"),
    ("polymorphic-data", "examples/polymorphic-data.emlf"),
    ("recursive-data", "examples/recursive-data.emlf"),
    ("contextual-instance", "examples/contextual-instance.emlf"),
    ("multiparameter", "examples/multiparameter.emlf"),
    ("monad-maybe", "examples/monad-maybe.emlf"),
    ("monad-state-do", "examples/monad-state-do.emlf"),
]

IO_EXAMPLES = [
    ("monad-io", "examples/monad-io.emlf", "", "Hello from Monad IO!\nHello from Monad IO!\n"),
    ("io-hello", "examples/io-hello.emlf", "MLF\n", "What is your name? Hello, MLF\n"),
    ("modules-main", "examples/modules/Main.emlf", "", "25\n"),
]

RUNTIME_MATRIX_SOURCE = """\
data List a = Nil | Cons a (List a) deriving (Eq)
data Box a = Box a
data Pair a b = Pair a b
data State s a = State (s -> Pair a s)
data IdentityT m a = IdentityT (m a)
data ReaderT r m a = ReaderT (r -> m a)
data StateT s m a = StateT (s -> m (Pair a s))

class MonadTrans t where
  lift :: Monad m => m a -> t m a

instance MonadTrans IdentityT where
  lift = IdentityT

instance MonadTrans (ReaderT r) where
  lift ma = ReaderT (\\_ -> ma)

instance MonadTrans (StateT s) where
  lift ma = StateT (\\s -> ma >>= (\\a -> return (Pair a s)))

liftPoly :: forall t m a. (MonadTrans t, Monad m) => m a -> t m a
liftPoly ma = lift ma

class Score a where
  score :: a -> Int

instance Score Int where
  score x = x

instance Score a => Score (List a) where
  score xs = case xs of
    Nil -> 0
    Cons x rest -> score x + score rest

class Convert a b where
  convert :: a -> b

instance Convert Int Bool where
  convert n = n == 42

instance Convert a b => Convert (Box a) (Box b) where
  convert boxed = case boxed of
    Box value -> Box (convert value)

class Monad m => MonadState s (m :: * -> *) where
  get :: m s
  put :: s -> m ()

returnState value = State (\\s -> Pair value s)
bindState action next = State (\\s ->
  case action of
    State run -> case run s of
      Pair value s1 -> case next value of
        State cont -> cont s1)

instance Functor (State s) where
  fmap f action = bindState action (\\x -> returnState (f x))

instance Applicative (State s) where
  pure = returnState
  (<*>) mf mx = bindState mf (\\f -> bindState mx (\\x -> returnState (f x)))

instance Monad (State s) where
  (>>=) = bindState

instance MonadState s (State s) where
  get = State (\\s -> Pair s s)
  put s = State (\\_ -> Pair () s)

runState (State run) initial = run initial

applyPoly :: (forall a. a -> a) -> Int
applyPoly f = if f True then f 42 else 0

stepState :: State Int Int
stepState = do
  n <- get
  put (n + 10)
  m <- get
  return (m + 3)

main = do
  let rank2 = applyPoly (\\x -> x)
      xs = Cons 10 (Cons 20 Nil)
      ys = Cons 10 (Cons 20 Nil)
      adtScore = score xs
      eqOk = if xs == ys then 1 else 0
      mpOk = case (convert (Box (Box 42)) :: Box (Box Bool)) of
        Box (Box b) -> if b then 1 else 0
      stVal = case runState stepState 5 of
        Pair v s -> v + s
  idVal <- case (liftPoly (return 11) :: IdentityT IO Int) of
    IdentityT io -> io
  rdVal <- case (liftPoly (return 19) :: ReaderT Int IO Int) of
    ReaderT run -> run 0
  stTVal <- case (liftPoly (return 23) :: StateT Int IO Int) of
    StateT run -> do
      p <- run 7
      case p of
        Pair v s -> return (v + s)
  printInt (rank2 + adtScore + eqOk + mpOk + stVal + idVal + rdVal + stTVal)
"""
# Expected: rank2(42) + adtScore(30) + eqOk(1) + mpOk(1) + stVal(33) + idVal(11) + rdVal(19) + stTVal(23+7=30) = 167
RUNTIME_MATRIX_EXPECTED = "167\n"


def emit_event(events_path, obj):
    if not events_path:
        return
    with open(events_path, "a", encoding="utf-8") as fh:
        fh.write(json.dumps(obj, sort_keys=True) + "\n")


def sha256_file(path):
    h = hashlib.sha256()
    with open(path, "rb") as fh:
        for chunk in iter(lambda: fh.read(65536), b""):
            h.update(chunk)
    return h.hexdigest()


def pkg_config_flags(flag):
    env = dict(os.environ)
    if sys.platform == "darwin":
        extra = []
        for formula in ("gmp",):
            res = subprocess.run(["brew", "--prefix", formula], capture_output=True, text=True)
            if res.returncode == 0 and res.stdout.strip():
                extra.append(os.path.join(res.stdout.strip(), "lib", "pkgconfig"))
        if extra:
            existing = env.get("PKG_CONFIG_PATH", "")
            env["PKG_CONFIG_PATH"] = ":".join(extra + ([existing] if existing else []))
    res = subprocess.run(["pkg-config", flag, "gmp"], capture_output=True, text=True, env=env)
    if res.returncode != 0:
        raise RuntimeError(f"pkg-config {flag} gmp failed: {res.stderr.strip()}")
    return res.stdout.split()


def run_cmd(argv, *, stdin_data=None, timeout=60, cwd=ROOT):
    return subprocess.run(
        argv,
        input=stdin_data,
        capture_output=True,
        text=True,
        timeout=timeout,
        cwd=cwd,
    )


def host_target_triple():
    res = run_cmd(["clang", "-dumpmachine"])
    triple = res.stdout.strip()
    if res.returncode != 0 or not triple:
        raise RuntimeError(f"clang -dumpmachine failed: {res.stderr.strip()}")
    return triple


def verify_pure_example(emlf, work, name, rel_path, backend="llvm", target_triple=None):
    src = ROOT / rel_path
    r_elab = run_cmd([emlf, str(src)])
    if r_elab.returncode != 0:
        raise RuntimeError(f"elaboration failed ({r_elab.returncode}): {r_elab.stderr.strip()}")
    xmlf = work / f"{name}.xmlf"
    xmlf.write_text(r_elab.stdout, encoding="utf-8")

    r_chk = run_cmd([emlf, "--check", str(xmlf)])
    if r_chk.returncode != 0 or not r_chk.stdout.strip():
        raise RuntimeError(f"--check failed ({r_chk.returncode}): {r_chk.stderr.strip()}")

    obj = work / f"{name}.o"
    if backend == "mlf-ncg":
        r_obj = run_cmd([emlf, "--xmlf-to-object", "--object", str(obj), "--target", target_triple, str(xmlf)])
        if r_obj.returncode != 0 or not obj.is_file() or obj.stat().st_size == 0:
            raise RuntimeError(f"--xmlf-to-object failed ({r_obj.returncode}): {r_obj.stderr.strip()}")
    else:
        r_ll = run_cmd([emlf, "--xmlf-to-llvm", str(xmlf)])
        if r_ll.returncode != 0 or not r_ll.stdout.strip():
            raise RuntimeError(f"--xmlf-to-llvm failed ({r_ll.returncode}): {r_ll.stderr.strip()}")
        ll = work / f"{name}.ll"
        ll.write_text(r_ll.stdout, encoding="utf-8")

        r_cc = run_cmd(["clang", "-O2", "-Wno-override-module", "-c", "-x", "ir", str(ll), "-o", str(obj)])
        if r_cc.returncode != 0:
            raise RuntimeError(f"clang -c failed ({r_cc.returncode}): {r_cc.stderr.strip()}")
    return r_chk.stdout.strip()


def verify_io_example(emlf, work, runtime_o, pkg_libs, name, src_path, stdin_data, expected, backend="llvm", target_triple=None):
    r_run = run_cmd([emlf, "--run", str(src_path)], stdin_data=stdin_data)
    if r_run.returncode != 0:
        raise RuntimeError(f"--run failed ({r_run.returncode}): {r_run.stderr.strip()}")
    if r_run.stdout != expected:
        raise RuntimeError(f"--run stdout mismatch: expected {expected!r}, got {r_run.stdout!r}")

    exe = work / f"{name}.native"
    if backend == "mlf-ncg":
        obj = work / f"{name}.o"
        r_obj = run_cmd([emlf, "--emit-object", "--object", str(obj), "--target", target_triple, str(src_path)])
        if r_obj.returncode != 0 or not obj.is_file() or obj.stat().st_size == 0:
            raise RuntimeError(f"--emit-object failed ({r_obj.returncode}): {r_obj.stderr.strip()}")
        r_link = run_cmd([
            "clang", "-O2",
            str(obj), str(runtime_o),
            *pkg_libs, "-lm", "-o", str(exe),
        ])
    else:
        r_ll = run_cmd([emlf, "--emit-llvm-gc", str(src_path)])
        if r_ll.returncode != 0 or not r_ll.stdout.strip():
            raise RuntimeError(f"--emit-llvm-gc failed ({r_ll.returncode}): {r_ll.stderr.strip()}")
        ll = work / f"{name}.ll"
        ll.write_text(r_ll.stdout, encoding="utf-8")

        r_link = run_cmd([
            "clang", "-O2", "-Wno-override-module",
            "-x", "ir", str(ll),
            "-x", "none", str(runtime_o),
            *pkg_libs, "-lm", "-o", str(exe),
        ])
    if r_link.returncode != 0:
        raise RuntimeError(f"clang link failed ({r_link.returncode}): {r_link.stderr.strip()}")

    r_nat = run_cmd([str(exe)], stdin_data=stdin_data)
    if r_nat.returncode != 0:
        raise RuntimeError(f"native binary failed ({r_nat.returncode}): {r_nat.stderr.strip()}")
    if r_nat.stdout != expected:
        raise RuntimeError(f"native stdout mismatch: expected {expected!r}, got {r_nat.stdout!r}")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("emlf", type=Path)
    parser.add_argument("output_dir", type=Path)
    parser.add_argument("--backend", choices=("llvm", "mlf-ncg"), default=None,
                        help="Native backend to exercise (default: MLF_BACKEND or llvm)")
    args = parser.parse_args()
    backend = args.backend if args.backend is not None else (os.environ.get("MLF_BACKEND") or "llvm")
    if backend not in ("llvm", "mlf-ncg"):
        print(f"Unsupported backend: {backend}", file=sys.stderr)
        return 2

    emlf_path = args.emlf.resolve()
    if not emlf_path.is_file() or not os.access(emlf_path, os.X_OK):
        print(f"Compiler is not executable: {emlf_path}", file=sys.stderr)
        return 2
    emlf = str(emlf_path)

    work = args.output_dir.resolve()
    work.mkdir(parents=True, exist_ok=True)
    receipt_path = work / "receipt.json"
    receipt_path.write_text('{"complete": false}\n', encoding="utf-8")

    events_path = os.environ.get("MLF_TEST_EVENTS", "")
    exact = os.environ.get("MLF_TEST_EXACT", "").strip()

    all_cases = (
        [f"fast-language-smoke/pure/{name}" for name, _ in PURE_EXAMPLES]
        + [f"fast-language-smoke/io/{name}" for name, _, _, _ in IO_EXAMPLES]
        + ["fast-language-smoke/runtime-feature-matrix"]
    )
    if exact and exact not in all_cases:
        print(f"Unknown exact case: {exact}", file=sys.stderr)
        return 2

    started = time.monotonic()
    target_triple = host_target_triple() if backend == "mlf-ncg" else None
    pkg_cflags = pkg_config_flags("--cflags")
    pkg_libs = pkg_config_flags("--libs")

    runtime_o = work / "runtime.o"
    need_runtime = (not exact) or not exact.startswith("fast-language-smoke/pure/")
    if need_runtime:
        runtime_flags = []
        if sys.platform.startswith("linux") and os.uname().machine.lower() in ("x86_64", "amd64", "aarch64", "arm64"):
            runtime_flags.append("-fno-omit-frame-pointer")
        r_rt = run_cmd([
            "clang", "-O2", "-std=c11", "-Wall", "-Wextra", "-Werror",
            *pkg_cflags, *runtime_flags, "-c", str(ROOT / "runtime/mlf_runtime.c"), "-o", str(runtime_o),
        ])
        if r_rt.returncode != 0:
            print(f"Failed to compile mlf_runtime.c: {r_rt.stderr}", file=sys.stderr)
            return 1

    results = {}
    failures = []

    def run_case(case_id, fn):
        if exact and exact != case_id:
            return
        emit_event(events_path, {"start": case_id})
        t0 = time.monotonic()
        try:
            detail = fn()
            elapsed = round(time.monotonic() - t0, 3)
            results[case_id] = {"status": "pass", "seconds": elapsed, "detail": detail or "ok"}
            emit_event(events_path, {"id": case_id, "status": "pass"})
            print(f"PASS {case_id} ({elapsed:.2f}s)")
        except Exception as exc:
            elapsed = round(time.monotonic() - t0, 3)
            msg = str(exc)
            results[case_id] = {"status": "fail", "seconds": elapsed, "detail": msg}
            failures.append((case_id, msg))
            emit_event(events_path, {"id": case_id, "status": "fail", "detail": msg})
            print(f"FAIL {case_id}: {msg}", file=sys.stderr)

    for name, rel_path in PURE_EXAMPLES:
        cid = f"fast-language-smoke/pure/{name}"
        run_case(cid, lambda n=name, p=rel_path: verify_pure_example(emlf, work, n, p, backend=backend, target_triple=target_triple))

    for name, rel_path, stdin_data, expected in IO_EXAMPLES:
        cid = f"fast-language-smoke/io/{name}"
        run_case(
            cid,
            lambda n=name, p=rel_path, inp=stdin_data, exp=expected: verify_io_example(
                emlf, work, runtime_o, pkg_libs, n, ROOT / p, inp, exp,
                backend=backend, target_triple=target_triple,
            ),
        )

    matrix_src = work / "runtime-feature-matrix.emlf"
    matrix_src.write_text(RUNTIME_MATRIX_SOURCE, encoding="utf-8")
    run_case(
        "fast-language-smoke/runtime-feature-matrix",
        lambda: verify_io_example(
            emlf, work, runtime_o, pkg_libs,
            "runtime-feature-matrix", matrix_src, "", RUNTIME_MATRIX_EXPECTED,
            backend=backend, target_triple=target_triple,
        ),
    )

    total_seconds = round(time.monotonic() - started, 3)
    receipt = {
        "complete": len(failures) == 0,
        "backend": backend,
        "compiler": emlf,
        "compiler_sha256": sha256_file(emlf_path),
        "runtime_sha256": sha256_file(ROOT / "runtime/mlf_runtime.c"),
        "cases": len(results),
        "passed": len(results) - len(failures),
        "failed": len(failures),
        "total_seconds": total_seconds,
        "results": results,
    }
    tmp = work / "receipt.json.tmp"
    tmp.write_text(json.dumps(receipt, indent=2, sort_keys=True) + "\n", encoding="utf-8")
    os.replace(tmp, receipt_path)

    if failures:
        print(f"Fast language smoke failed: {len(failures)}/{len(results)} cases failed.", file=sys.stderr)
        return 1
    print(f"Fast language smoke passed: {len(results)}/{len(results)} cases in {total_seconds:.2f}s.")
    return 0


if __name__ == "__main__":
    sys.exit(main())
