"""Verify partial (->) type constructor and oversaturated higher-order type synonyms across all 3 backends on a 2 MiB stack.

python3 -B tools/shared/test_arrow_type_synonym.py --build-receipt .mlf-build/shared-ghc/receipt.json
"""
import argparse
import hashlib
import json
import os
from pathlib import Path
import resource
import subprocess
import sys
import tempfile

from test_direct import authenticate_build

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "tools/testing"))
from receipt_selection import identity, select

STAGES = ("interpreter", "xmlf-roundtrip", "backend-llvm", "backend-mlf-ncg")

LIB_SOURCE = r"""-- mlf:syntax mlf-haskell-v1
module Trans
  ( MonadReader(..)
  , Category(..)
  , Identity(..)
  , runIdentity
  , StateT(..)
  , runStateT
  , State
  , runState
  , CallCC
  , liftCallCC
  , liftCallCCState
  , ReaderFn
  , Arr
  , App
  ) where

class Monad m => MonadReader r (m :: * -> *) where
  ask :: m r
  local :: forall a. (r -> r) -> m a -> m a

instance Functor ((->) r) where
  fmap f g = \r -> f (g r)

instance Applicative ((->) r) where
  pure x = \_ -> x
  (<*>) mf mx = \r -> mf r (mx r)

instance Monad ((->) r) where
  (>>=) m k = \r -> k (m r) r

instance MonadReader r ((->) r) where
  ask = \r -> r
  local f m = \r -> m (f r)

class Category (cat :: * -> * -> *) where
  idCat :: forall a. cat a a
  compCat :: forall a b c. cat b c -> cat a b -> cat a c

instance Category (->) where
  idCat = \x -> x
  compCat f g = \x -> f (g x)

data Identity a = Identity a
runIdentity (Identity x) = x

data StateT s (m :: * -> *) a = StateT (s -> m (a, s))
runStateT (StateT f) s = f s

type State s = StateT s Identity
runState :: forall s a. State s a -> s -> (a, s)
runState st s = runIdentity (runStateT st s)

type CallCC m a b = ((a -> m b) -> m a) -> m a

liftCallCC :: forall (t :: (* -> *) -> * -> *) (m :: * -> *) a b.
  (forall x. m (t m x) -> t m x) ->
  (forall x. t m x -> m (t m x)) ->
  (forall x. m x -> t m x) ->
  (forall x. x -> t m x) ->
  CallCC m (t m a) b ->
  CallCC (t m) a b
liftCallCC wrap unwrap lift pureT cc f =
  wrap (cc (\c -> unwrap (f (\a -> lift (c (pureT a))))))

liftCallCCState :: forall (m :: * -> *) s a b. CallCC m (a, s) (b, s) -> CallCC (StateT s m) a b
liftCallCCState cc f =
  StateT (\s -> cc (\c -> runStateT (f (\a -> StateT (\s' -> c (a, s')))) s))

type ReaderFn r = (->) r
type Arr = (->)
type App f a = f a
"""

MAIN_SOURCE = r"""-- mlf:syntax mlf-haskell-v1
module Main where

import Trans

data Wrap (f :: * -> *) a = Wrap (f a)
data FnWrap r a = FnWrap (Wrap ((->) r) a)
data Machine s a = Machine (State s a)

readerProg :: forall (m :: * -> *). MonadReader Int m => m Int
readerProg = do
  a <- ask
  b <- local (\r -> r * 2) ask
  c <- fmap (\x -> x + 2) (pure 10)
  pure (a + b + c)

apProg :: Int -> Int
apProg = (fmap (\x y -> x + y) (\r -> r + 1)) <*> (\r -> r * 2)

catProg :: Int -> Int
catProg = compCat (\x -> x * 3) (compCat idCat (\x -> x + 2))

stateProg :: State Int Int
stateProg = StateT (\s -> Identity (s + 10, s * 3))

stateCCProg :: State Int Int
stateCCProg =
  liftCallCCState (\k -> k (\p -> Identity p)) (\exit ->
    StateT (\s -> runStateT (exit (s + 100)) (s + 5)))

useReaderFn :: ReaderFn Int Int -> Int -> Int
useReaderFn f r = f r

useArr :: Arr Int Int -> Int -> Int
useArr f r = f r

useApp :: App ((->) Int) Int -> Int -> Int
useApp f r = f r

main :: IO ()
main = do
  let r1 = readerProg 10
  let r2 = apProg 5
  let r3 = catProg 4
  let r4 = case Machine stateProg of { Machine st -> case runState st 4 of { (a, s) -> a + s } }
  let r5 = case runState stateCCProg 7 of { (a, s) -> a + s }
  let r6 = case FnWrap (Wrap (\r -> r + 7)) of { FnWrap (Wrap f) -> f 35 }
  let r7 = useReaderFn (\x -> x + 1) 10 + useArr (\x -> x + 2) 10 + useApp (\x -> x + 3) 10
  printInt r1
  printInt r2
  printInt r3
  printInt r4
  printInt r5
  printInt r6
  printInt r7
"""

EXPECTED_OUTPUT = b"42\n16\n18\n26\n119\n42\n36\n"


def limit_stack():
    resource.setrlimit(resource.RLIMIT_CORE, (0, 0))
    resource.setrlimit(resource.RLIMIT_STACK, (2 << 20, 2 << 20))


def check_run(cmd, cwd, expected, label, env=None):
    result = subprocess.run(
        cmd,
        cwd=cwd,
        timeout=180,
        capture_output=True,
        env=env,
        preexec_fn=limit_stack,
    )
    if result.returncode != 0 or result.stdout != expected:
        raise RuntimeError((label, result.returncode, result.stdout, result.stderr))
    print(f"PASS {label} on 2 MiB")


def check(work, tools, *, selected=None, on_stage=None):
    lib_dir = work / "trans"
    app_dir = work / "app"
    lib_dir.mkdir()
    app_dir.mkdir()
    (lib_dir / "Trans.emlf").write_text(LIB_SOURCE)
    (app_dir / "Main.emlf").write_text(MAIN_SOURCE)
    (lib_dir / "mlf-package.json").write_text(
        json.dumps(
            {
                "format": 1,
                "name": "trans",
                "version": "0.1.0",
                "library": {"modules": {"Trans": "Trans.emlf"}},
            }
        )
        + "\n"
    )
    manifest = app_dir / "mlf-package.json"
    manifest.write_text(
        json.dumps(
            {
                "format": 1,
                "name": "arrow-syn-parity",
                "version": "0.1.0",
                "dependencies": {"trans": {"path": "../trans"}},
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

    def want(stage):
        return selected is None or selected == stage

    def emit(stage, complete):
        if on_stage is not None:
            on_stage(stage, complete)

    # 1. Interpreter under 2 MiB stack
    if want("interpreter"):
        emit("interpreter", False)
        check_run(
            [tools / "emlf", "-i", str(lib_dir), "--run", str(app_dir / "Main.emlf")],
            work,
            EXPECTED_OUTPUT,
            "interpreter",
        )
        emit("interpreter", True)

    # 2. xMLF round-trip (--check and --run-xmlf) under 2 MiB stack
    if want("xmlf-roundtrip"):
        emit("xmlf-roundtrip", False)
        xmlf_emit = subprocess.run(
            [tools / "emlf", "-i", str(lib_dir), str(app_dir / "Main.emlf")],
            cwd=work,
            timeout=180,
            capture_output=True,
            preexec_fn=limit_stack,
        )
        if xmlf_emit.returncode != 0:
            raise RuntimeError(("xmlf-emit", xmlf_emit.returncode, xmlf_emit.stderr))
        lines = xmlf_emit.stdout.splitlines(keepends=True)
        if len(lines) < 2:
            raise RuntimeError(("xmlf-emit-short", xmlf_emit.stdout))
        xmlf_term = work / "probe.xmlf"
        xmlf_term.write_bytes(b"".join(lines[1:]))
        check_run(
            [tools / "emlf", "--check", str(xmlf_term)],
            work,
            b"IO ()\n",
            "xmlf-check-roundtrip",
        )
        check_run(
            [tools / "emlf", "--run-xmlf", str(xmlf_term)],
            work,
            EXPECTED_OUTPUT,
            "xmlf-run-roundtrip",
        )
        emit("xmlf-roundtrip", True)

    # 3. LLVM and mlf-ncg multi-crate builds (2 MiB stack) & execution (2 MiB stack + MLF_GC_VERIFY=2)
    run_env = dict(os.environ, MLF_GC_VERIFY="2", MLF_NURSERY_MB="1")
    for backend in ("llvm", "mlf-ncg"):
        stage = f"backend-{backend}"
        if not want(stage):
            continue
        emit(stage, False)
        build_dir = work / f"build-{backend}"
        cache_dir = work / f"cache-{backend}"
        subprocess.run(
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
                cache_dir,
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
            cwd=work,
            check=True,
            timeout=300,
            preexec_fn=limit_stack,
        )
        print(f"PASS build-{backend} on 2 MiB")
        check_run(
            [build_dir / "bin/probe"],
            work,
            EXPECTED_OUTPUT,
            f"backend-{backend} (MLF_GC_VERIFY=2)",
            env=run_env,
        )
        emit(stage, True)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--build-receipt", type=Path, required=True)
    parser.add_argument("--output", type=Path)
    args = parser.parse_args()
    selected = select("arrow-type-synonym/", STAGES)
    output = None
    record = None
    if args.output is not None:
        output = args.output.resolve()
        output.mkdir(parents=True, exist_ok=True)
        record = {
            "complete": False,
            "kind": "arrow-type-synonym-three-backend",
            "commands": [],
        }
        if selected:
            record.update(scope="focused", selected_ids=[identity("arrow-type-synonym/", selected)])

    def save():
        if output is None:
            return
        tmp = output / "receipt.json.tmp"
        tmp.write_text(json.dumps(record, indent=2) + "\n", encoding="utf-8")
        tmp.replace(output / "receipt.json")

    def on_stage(stage, complete):
        if record is None:
            return
        for row in record["commands"]:
            if row["label"] == stage:
                row["complete"] = complete
                save()
                return
        record["commands"].append({"label": stage, "complete": complete})
        save()

    save()
    try:
        receipt = args.build_receipt.resolve(strict=True)
        tools = receipt.parent / "bin"
        producer = authenticate_build(receipt, tools, ROOT)
        if record is not None:
            record.update(
                producer_receipt_sha256=hashlib.sha256(receipt.read_bytes()).hexdigest(),
                compiler=producer["outputs"]["emlf"],
                manager=producer["outputs"]["mlfpkg"],
            )
            save()
        with tempfile.TemporaryDirectory() as tmp:
            check(Path(tmp).resolve(), tools, selected=selected, on_stage=on_stage)
        if record is not None:
            record["complete"] = True
            save()
    except BaseException as error:
        if record is not None:
            record["error"] = f"{type(error).__name__}: {error}"
            save()
        raise


if __name__ == "__main__":
    main()
