"""Run unary and binary state continuations on a 2 MiB native stack.

python3 -B tools/shared/test_llvm_tail_apply.py --build-receipt .mlf-build/shared-ghc/receipt.json
"""
import argparse
import json
import os
from pathlib import Path
import resource
import subprocess
import tempfile

from test_direct import authenticate_build


ROOT = Path(__file__).resolve().parents[2]

# Capturing both action and k makes the binary case go through a curried
# closure, as in Fresh.freshBind. Force the counters at each step so the
# test measures continuation depth without building a lazy addition chain.
SOURCE = r"""-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Main where

import MLF.Primitive

data Either a b = Left a | Right b

data Action = Action (Int -> Int -> Either Int (Int, Int))

run (Action f) x y = f x y

bindAction action k =
  Action
    ( \x y -> case run action x y of
        Left err -> Left err
        Right (a, b) -> run (k a) a b
    )

advance = Action (\x y -> let z = x + 1 in seq z (Right (z, y)))

many action n =
  if n == 0
    then Action (\x y -> Right (x + y, y))
    else bindAction action (\x -> if x > 0 then many action (n - 1) else Action (\a b -> Left a))

data Unary = Unary (Int -> Int)

enter (Unary f) x = f x

step k = Unary (\x -> let z = x + 1 in seq z (enter (k z) z))

loop n = if n == 0 then Unary (\x -> x) else step (\x -> if x > 0 then loop (n - 1) else Unary (\y -> 0))

-- A continuation can also return to a known worker. Keep the bind
-- operation behind a dictionary projection, as in Bootstrap.Std.foldM.
data Bind = Bind (Either Int Int -> (Int -> Either Int Int) -> Either Int Int)

bindResult (Right x) k = k x
bindResult (Left x) k = Left x

foldStep dict f acc n =
  if n == 0
    then Right acc
    else (case dict of Bind k -> k) (f acc n) (\next -> foldStep dict f next (n - 1))

increment x n = let y = x + 1 in seq y (Right y)

main = do
  mode <- getLine
  if mode == "unary"
    then printInt (enter (loop 50000) 0)
    else if mode == "binary"
      then case run (many advance 50000) 0 17 of
        Left err -> printInt err
        Right (x, y) -> printInt x
      else do
        let dict = Bind (if mode == "reject" then (\x k -> Left 23) else bindResult)
        case foldStep dict increment 0 50000 of
          Left err -> printInt err
          Right n -> printInt n
"""


def limit_stack():
    resource.setrlimit(resource.RLIMIT_CORE, (0, 0))
    resource.setrlimit(resource.RLIMIT_STACK, (2 << 20, 2 << 20))


def check(work, tools):
    (work / 'Main.hs').write_text(SOURCE)
    manifest = work / 'mlf-package.json'
    manifest.write_text(json.dumps({
        'format': 1, 'name': 'tail-apply', 'version': '0.1.0',
        'executables': {'probe': {'main': 'Main.hs', 'profile': 'compact-gc',
                                  'source-syntax': 'shared-haskell-v1'}},
    }))
    subprocess.run([tools / 'mlfpkg', '--offline', '--locked', '--manifest', manifest,
                    '--backend=llvm', '--compiler', tools / 'emlf',
                    '--runtime', ROOT / 'runtime/mlf_runtime.c', '--cache-dir', work / 'cache',
                    '--build-dir', work / 'build', '--jobs', '1', 'build', '--target', 'probe',
                    '--crate-layout', 'multi', '--link-mode', 'native'],
                   cwd=work, check=True, timeout=300)
    for mode, expected in [('binary', b'50017\n'), ('unary', b'50000\n'),
                           ('fold', b'50000\n'), ('reject', b'23\n')]:
        result = subprocess.run([work / 'build/bin/probe'], cwd=work, timeout=60,
                                input=(mode + '\n').encode(), capture_output=True,
                                env=dict(os.environ, MLF_GC_VERIFY='2', MLF_NURSERY_MB='1'),
                                preexec_fn=limit_stack)
        if result.returncode or result.stdout != expected:
            raise RuntimeError((mode, result.returncode, result.stdout, result.stderr))
        print(f'PASS {mode} on 2 MiB')


if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--build-receipt', type=Path, required=True)
    receipt = parser.parse_args().build_receipt.resolve(strict=True)
    tools = receipt.parent / 'bin'
    authenticate_build(receipt, tools, ROOT)
    with tempfile.TemporaryDirectory() as tmp:
        check(Path(tmp).resolve(), tools)
