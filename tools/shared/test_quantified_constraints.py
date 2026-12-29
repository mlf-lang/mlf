"""Verify QuantifiedConstraints (class superclasses and outer SQualified signatures) across all 3 backends on a 2 MiB stack.

python3 -B tools/shared/test_quantified_constraints.py --build-receipt .mlf-build/shared-ghc/receipt.json

Pass --output DIR to write an authenticated O2 receipt for tools/testing/run.py.
"""
import argparse
import json
import os
from pathlib import Path
import resource
import shutil
import subprocess
import sys
import tempfile

from test_direct import authenticate_build, sha


ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "tools/testing"))
from receipt_selection import identity, select

PREFIX = "quantified-constraints/"
EXPECTED_CHECKS = [
    "interpreter",
    "xmlf-check-roundtrip",
    "xmlf-run-roundtrip",
    "build-llvm",
    "backend-llvm",
    "build-mlf-ncg",
    "backend-mlf-ncg",
]

LIB_SOURCE = r"""module QTrans
  ( Identity(..)
  , runIdentity
  , ReaderT(..)
  , runReaderT
  , IdentityT(..)
  , runIdentityT
  , StateT(..)
  , runStateT
  , MonadTrans(..)
  , MonadTransDict(..)
  , SubTrans(..)
  , AlwaysFunctor(..)
  , HiddenC(..)
  , HiddenD(..)
  , liftCallCCStyle
  , loopQTrans
  , useHiddenQuant
  ) where

data Identity a = Identity a
runIdentity (Identity x) = x

instance Functor Identity where
  fmap f (Identity x) = Identity (f x)

instance Applicative Identity where
  pure x = Identity x
  (<*>) (Identity f) (Identity x) = Identity (f x)

instance Monad Identity where
  (>>=) (Identity x) f = f x

data ReaderT r (m :: * -> *) a = ReaderT (r -> m a)
runReaderT (ReaderT f) r = f r

instance forall r (m :: * -> *). Functor m => Functor (ReaderT r m) where
  fmap f (ReaderT g) = ReaderT (\r -> fmap f (g r))

instance forall r (m :: * -> *). Applicative m => Applicative (ReaderT r m) where
  pure x = ReaderT (\_ -> pure x)
  (<*>) (ReaderT ff) (ReaderT fa) = ReaderT (\r -> ff r <*> fa r)

instance forall r (m :: * -> *). Monad m => Monad (ReaderT r m) where
  (>>=) (ReaderT ma) f = ReaderT (\r -> ma r >>= (\a -> runReaderT (f a) r))

data IdentityT (m :: * -> *) a = IdentityT (m a)
runIdentityT (IdentityT ma) = ma

instance forall (m :: * -> *). Functor m => Functor (IdentityT m) where
  fmap f (IdentityT ma) = IdentityT (fmap f ma)

instance forall (m :: * -> *). Applicative m => Applicative (IdentityT m) where
  pure x = IdentityT (pure x)
  (<*>) (IdentityT ff) (IdentityT fa) = IdentityT (ff <*> fa)

instance forall (m :: * -> *). Monad m => Monad (IdentityT m) where
  (>>=) (IdentityT ma) f = IdentityT (ma >>= (\a -> runIdentityT (f a)))

data StateT s (m :: * -> *) a = StateT (s -> m (a, s))
runStateT (StateT f) s = f s

instance forall s (m :: * -> *). Functor m => Functor (StateT s m) where
  fmap f (StateT g) = StateT (\s -> fmap (\p -> case p of { (a, s') -> (f a, s') }) (g s))

instance forall s (m :: * -> *). Monad m => Applicative (StateT s m) where
  pure x = StateT (\s -> pure (x, s))
  (<*>) (StateT ff) (StateT fa) =
    StateT (\s -> ff s >>= (\p -> case p of { (f, s1) -> fa s1 >>= (\q -> case q of { (a, s2) -> pure (f a, s2) }) }))

instance forall s (m :: * -> *). Monad m => Monad (StateT s m) where
  (>>=) (StateT ma) f = StateT (\s -> ma s >>= (\p -> case p of { (a, s1) -> runStateT (f a) s1 }))

class (forall m. Monad m => Monad (t m)) => MonadTrans (t :: (* -> *) -> * -> *) where
  lift :: forall (m :: * -> *) a. m a -> t m a

instance forall r. MonadTrans (ReaderT r) where
  lift ma = ReaderT (\_ -> ma)

instance MonadTrans IdentityT where
  lift ma = IdentityT ma

class (forall m. Monad m => Monad (t m)) => MonadTransDict (t :: (* -> *) -> * -> *) where
  transId :: forall (m :: * -> *) a. t m a -> t m a

instance forall r. MonadTransDict (ReaderT r) where
  transId x = x

instance forall s. MonadTransDict (StateT s) where
  transId x = x

class MonadTrans t => SubTrans (t :: (* -> *) -> * -> *) where
  subTag :: t Identity Int -> Int

instance forall r. SubTrans (ReaderT r) where
  subTag _ = 100

class (forall m. Functor (t m)) => AlwaysFunctor (t :: (* -> *) -> * -> *) where
  afTag :: t Identity Int -> Int

data ConstBox (m :: * -> *) a = ConstBox a
instance forall (m :: * -> *). Functor (ConstBox m) where
  fmap f (ConstBox a) = ConstBox (f a)
instance AlwaysFunctor ConstBox where
  afTag (ConstBox n) = n

class HiddenC (m :: * -> *) where
  hiddenCVal :: m Int -> Int

class HiddenD (m :: * -> *) where
  hiddenDVal :: m Int -> Int

instance HiddenC Identity where
  hiddenCVal (Identity n) = n + 1

instance forall (m :: * -> *). HiddenC m => HiddenD (ReaderT Int m) where
  hiddenDVal (ReaderT f) = hiddenCVal (f 10) + 5

liftCallCCStyle :: forall (t :: (* -> *) -> * -> *) (m :: * -> *).
  (forall m'. Monad m' => Monad (t m'), Monad m) =>
  t m Int -> t m Int
liftCallCCStyle tma = tma >>= (\x -> pure (x + 10))

-- Unsigned single-member self-recursive worker carrying a quantified constraint slot (R1 P1-1 regression).
loopQTrans b x = if b then liftCallCCStyle x else loopQTrans True x

useHiddenQuant :: forall (t :: (* -> *) -> * -> *) (m :: * -> *).
  (forall m'. HiddenC m' => HiddenD (t m'), HiddenC m) =>
  t m Int -> Int
useHiddenQuant x = hiddenDVal x
"""

MAIN_SOURCE = r"""module Main where

import QTrans (Identity(..), runIdentity, ReaderT(..), runReaderT, IdentityT(..), runIdentityT, StateT(..), runStateT, MonadTrans(..), MonadTransDict(..), SubTrans(..), liftCallCCStyle, loopQTrans, useHiddenQuant)

useTrans :: forall (t :: (* -> *) -> * -> *) (m :: * -> *). (MonadTrans t, Monad m) => m Int -> t m Int
useTrans mx =
  fmap (\x -> x + 1) (pure (\y -> y + 2) <*> (lift mx >>= (\z -> pure (z + 3))))

useTwoLayers :: forall (t :: (* -> *) -> * -> *) (u :: (* -> *) -> * -> *) (m :: * -> *).
  (MonadTrans t, MonadTrans u, Monad m) =>
  m Int -> t (u m) Int
useTwoLayers mx =
  lift (lift mx >>= (\a -> pure (a + 4))) >>= (\b -> pure (b * 2))

useSubTrans :: forall (t :: (* -> *) -> * -> *) (m :: * -> *). (SubTrans t, Monad m) => m Int -> t m Int
useSubTrans mx = fmap (\x -> x + 5) (lift mx)

forwardQuant :: forall (t :: (* -> *) -> * -> *) (m :: * -> *). (MonadTrans t, Monad m) => t m Int -> t m Int
forwardQuant = liftCallCCStyle

covariantFunctor :: forall (t :: (* -> *) -> * -> *) (m :: * -> *).
  (forall m'. Monad m' => Functor (t m'), Monad m) =>
  t m Int -> t m Int
covariantFunctor = fmap (\x -> x + 7)

forwardCovariant :: forall (t :: (* -> *) -> * -> *) (m :: * -> *). (MonadTrans t, Monad m) => t m Int -> t m Int
forwardCovariant = covariantFunctor

concreteCall :: ReaderT Int Identity Int -> ReaderT Int Identity Int
concreteCall = liftCallCCStyle

unsignedCall = liftCallCCStyle (ReaderT (\r -> Identity (r + 1)))

localForward :: forall (t :: (* -> *) -> * -> *) (m :: * -> *). (MonadTrans t, Monad m) => t m Int -> t m Int
localForward x =
  let go :: (forall n. Monad n => Monad (t n)) => t m Int -> t m Int
      go y = liftCallCCStyle y
  in go x

useStateDict :: forall (t :: (* -> *) -> * -> *) (m :: * -> *). (MonadTransDict t, Monad m) => t m Int -> t m Int
useStateDict tma = transId (tma >>= (\x -> pure (x + 8)))

-- Notice Main does NOT import HiddenC or HiddenD: exercises cross-crate activeInstanceMask preservation.
hiddenPruneCheck :: Int
hiddenPruneCheck = useHiddenQuant (ReaderT (\r -> Identity (r + 20)))

-- Cross-crate unsigned single-member self-recursive quantified worker call.
unsignedRecCross :: Int
unsignedRecCross = runIdentity (runReaderT (loopQTrans False (ReaderT (\r -> Identity (r + 6)))) 5)

main :: IO ()
main = do
  let r1 = runIdentity (runReaderT (useTrans (Identity 7)) 0)
  let r2 = runIdentity (runIdentityT (runReaderT (useTwoLayers (Identity 5)) 0))
  let r3 = runIdentity (runReaderT (useSubTrans (Identity 11)) 0)
  let r4 = runIdentity (runReaderT (forwardQuant (ReaderT (\r -> Identity (r + 2)))) 5)
  let r5 = runIdentity (runReaderT (forwardCovariant (ReaderT (\r -> Identity (r + 2)))) 5)
  let r6 = runIdentity (runReaderT (concreteCall (ReaderT (\r -> Identity (r + 3)))) 5)
  let r7 = runIdentity (runReaderT unsignedCall 5)
  let r8 = runIdentity (runReaderT (localForward (ReaderT (\r -> Identity (r + 4)))) 5)
  let r9 = hiddenPruneCheck
  let r10 = case runIdentity (runStateT (useStateDict (StateT (\s -> Identity (s + 2, s + 3)))) 10) of { (a, s) -> a + s }
  let r11 = unsignedRecCross
  printInt r1
  printInt r2
  printInt r3
  printInt r4
  printInt r5
  printInt r6
  printInt r7
  printInt r8
  printInt r9
  printInt r10
  printInt r11
"""

# r1  = 7 + 3 + 2 + 1 = 13
# r2  = (5 + 4) * 2 = 18
# r3  = 11 + 5 = 16
# r4  = (5 + 2) + 10 = 17
# r5  = (5 + 2) + 7 = 14
# r6  = (5 + 3) + 10 = 18
# r7  = (5 + 1) + 10 = 16
# r8  = (5 + 4) + 10 = 19
# r9  = ((10 + 20) + 1) + 5 = 36
# r10 = ((10 + 2) + 8) + (10 + 3) = 33
# r11 = (5 + 6) + 10 = 21
EXPECTED_OUTPUT = b"13\n18\n16\n17\n14\n18\n16\n19\n36\n33\n21\n"


def limit_stack():
    resource.setrlimit(resource.RLIMIT_CORE, (0, 0))
    resource.setrlimit(resource.RLIMIT_STACK, (2 << 20, 2 << 20))


def check(work, tools, selected, run):
    lib_dir = work / "qtrans"
    app_dir = work / "app"
    lib_dir.mkdir()
    app_dir.mkdir()
    (lib_dir / "QTrans.emlf").write_text(LIB_SOURCE)
    (app_dir / "Main.emlf").write_text(MAIN_SOURCE)
    (lib_dir / "mlf-package.json").write_text(
        json.dumps(
            {
                "format": 1,
                "name": "qtrans",
                "version": "0.1.0",
                "library": {"modules": {"QTrans": "QTrans.emlf"}},
            }
        )
        + "\n"
    )
    manifest = app_dir / "mlf-package.json"
    manifest.write_text(
        json.dumps(
            {
                "format": 1,
                "name": "quantified-constraints-parity",
                "version": "0.1.0",
                "dependencies": {"qtrans": {"path": "../qtrans"}},
                "executables": {
                    "probe": {
                        "main": "Main.emlf",
                        "profile": "compact-gc",
                    }
                },
            }
        )
        + "\n"
    )

    source = [tools / "emlf", "-i", lib_dir]
    main = app_dir / "Main.emlf"
    if selected in (None, "interpreter"):
        run("interpreter", [*source, "--run", main], expected=EXPECTED_OUTPUT)

    if selected in (None, "xmlf-check-roundtrip", "xmlf-run-roundtrip"):
        # Emission is a prerequisite, never an eighth passing case.
        lines = run("xmlf-emit", [*source, main], prerequisite=True).splitlines(keepends=True)
        if len(lines) < 2:
            raise ValueError("xmlf-emit produced no term")
        term = work / "probe.xmlf"
        term.write_bytes(b"".join(lines[1:]))
        if selected in (None, "xmlf-check-roundtrip"):
            run("xmlf-check-roundtrip", [tools / "emlf", "--check", term], expected=b"IO ()\n")
        if selected in (None, "xmlf-run-roundtrip"):
            run("xmlf-run-roundtrip", [tools / "emlf", "--run-xmlf", term], expected=EXPECTED_OUTPUT)

    need_native = any(
        selected in (None, f"build-{backend}", f"backend-{backend}")
        for backend in ("llvm", "mlf-ncg")
    )
    build_overrides = None
    if need_native:
        configured = os.environ.get("MLF_BUILD_RUNNER")
        runner = Path(configured).resolve() if configured else (tools / "mlf-build-runner")
        if not (runner.is_file() and os.access(runner, os.X_OK)):
            clang = shutil.which("clang")
            if not clang:
                raise RuntimeError("clang not found to compile runtime/mlf_build_runner.c")
            runner = work / "mlf-build-runner"
            run(
                "build-runner",
                [
                    clang,
                    "-O2",
                    "-std=c11",
                    "-Wall",
                    "-Wextra",
                    "-Werror",
                    ROOT / "runtime/mlf_build_runner.c",
                    "-o",
                    runner,
                ],
                timeout=180,
                executable=runner,
                prerequisite=True,
                stack_limit=False,
            )
        build_overrides = {"MLF_BUILD_RUNNER": str(runner)}

    for backend in ("llvm", "mlf-ncg"):
        build, execute = f"build-{backend}", f"backend-{backend}"
        if selected not in (None, build, execute):
            continue
        build_dir = work / f"build-{backend}"
        binary = build_dir / "bin/probe"
        run(
            build,
            [
                tools / "mlfpkg",
                "--offline",
                "--locked",
                "--manifest",
                manifest,
                f"--backend={backend}",
                "--compiler",
                tools / "emlf",
                "--runtime",
                ROOT / "runtime/mlf_runtime.c",
                "--cache-dir",
                work / f"cache-{backend}",
                "--build-dir",
                build_dir,
                "--jobs",
                "1",
                "build",
                "--target",
                "probe",
                "--crate-layout",
                "multi",
                "--link-mode",
                "native",
            ],
            overrides=build_overrides,
            timeout=300,
            executable=binary,
            prerequisite=selected == execute,
        )
        if selected in (None, execute):
            run(execute, [binary], expected=EXPECTED_OUTPUT,
                overrides={"MLF_GC_VERIFY": "2", "MLF_NURSERY_MB": "1"})


def verify_objects(directory, objects):
    if not objects:
        raise ValueError("producer omitted authenticated object/interface inventory")
    for name, expected in objects.items():
        path = (directory / name).resolve(strict=True)
        if not path.is_relative_to(directory) or sha(path) != expected:
            raise ValueError("producer object/interface changed: " + name)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--build-receipt", type=Path, required=True)
    parser.add_argument("--output", type=Path)
    args = parser.parse_args()
    receipt = args.build_receipt.resolve(strict=True)
    tools = receipt.parent / "bin"
    output = args.output.resolve() if args.output else None
    selected = select(PREFIX, EXPECTED_CHECKS)
    if output:
        if output.is_relative_to(receipt.parent) or receipt.parent.is_relative_to(output):
            parser.error("output must be separate from the read-only producer directory")
        output.mkdir(parents=True, exist_ok=False)
    record = {
        "format": 1, "complete": False, "full_native_unit": False,
        "mode": "authenticated-quantified-constraints", "stack_bytes": 2 << 20,
        "commands": [], "passing_inventory": [],
        "objects_verified_before": False, "objects_verified_after": False,
    }
    if selected:
        record.update(scope="focused", selected_ids=[identity(PREFIX, selected)])

    def save():
        if output:
            temporary = output / "receipt.json.new"
            temporary.write_text(json.dumps(record, indent=2) + "\n")
            temporary.replace(output / "receipt.json")

    def run(label, command, *, expected=None, overrides=None, timeout=180,
            executable=None, prerequisite=False, stack_limit=True):
        argv = list(map(str, command))
        entry = {"name": label, "argv": argv, "environment_overrides": overrides or {},
                 "timeout_seconds": timeout, "prerequisite": prerequisite}
        record["commands"].append(entry)
        save()
        result = subprocess.run(argv, cwd=work, timeout=timeout, capture_output=True,
                                env=dict(os.environ, **(overrides or {})),
                                preexec_fn=limit_stack if stack_limit else None)
        entry["returncode"] = result.returncode
        if output:
            for suffix, data in (("stdout", result.stdout), ("stderr", result.stderr)):
                log = output / f"{label}.{suffix}"
                log.write_bytes(data)
                entry[suffix + "_sha256"] = sha(log)
        if result.returncode or (expected is not None and result.stdout != expected):
            raise RuntimeError((label, result.returncode, result.stdout[:4096], result.stderr[:4096]))
        if executable is not None and (not executable.is_file() or not os.access(executable, os.X_OK)):
            raise ValueError(f"{label} produced no executable")
        if not prerequisite:
            record["passing_inventory"].append(label)
            detail = " (MLF_GC_VERIFY=2)" if (overrides and "MLF_GC_VERIFY" in overrides) else ""
            print(f"PASS {label}{detail} on 2 MiB")
        save()
        return result.stdout

    save()
    try:
        digest = sha(receipt)
        producer = authenticate_build(receipt, tools, ROOT)
        if output:
            if producer["optimization"] != "2":
                raise ValueError("quantified constraints gate requires an O2 producer")
            objects = producer.get("object_inputs", {})
            verify_objects(receipt.parent, objects)
            record.update(producer_receipt=str(receipt), producer_receipt_sha256=digest,
                          optimization=producer["optimization"], object_inputs=objects,
                          objects_verified_before=True)
            save()
        with tempfile.TemporaryDirectory() as tmp:
            work = Path(tmp).resolve()
            check(work, tools, selected, run)
        if record["passing_inventory"] != ([selected] if selected else EXPECTED_CHECKS):
            raise ValueError("quantified constraints inventory changed")
        if output:
            authenticate_build(receipt, tools, ROOT)
            if sha(receipt) != digest:
                raise ValueError("producer receipt changed during quantified constraints")
            verify_objects(receipt.parent, objects)
            record.update(objects_verified_after=True, complete=True)
    except BaseException as error:
        record["error"] = str(error)
        raise
    finally:
        save()


if __name__ == "__main__":
    main()
