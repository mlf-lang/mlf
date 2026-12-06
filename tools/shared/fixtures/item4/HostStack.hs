{-# LANGUAGE NoImplicitPrelude, ScopedTypeVariables, FlexibleContexts #-}
module Main where
import qualified Prelude as P
import Prelude ((.), fromInteger)
import MLF.Primitive
import qualified MLF.Primitive as M
import qualified MLF.Host.Base as HB
import qualified MLF.Host.IO as HI
import qualified Control.Exception as E
import System.Environment (getArgs)
import Control.Monad (unless)

-- Regression guard: MLF.Primitive is imported unqualified above, so defining
-- and using these 8 internal call-stack names locally fails compilation with
-- an ambiguity error if MLF.Primitive ever re-exports any of them.
data MLFHasCallStack = NoLeakHasCallStack
data MLFCallStack = NoLeakCallStack
data MLFStackFrame = MLFStackFrame
data MLFStackEvidence = MLFStackEvidence

mlfEmptyCallStack :: ()
mlfEmptyCallStack = ()

mlfPushCallStack :: ()
mlfPushCallStack = ()

mlfPrettyCallStack :: ()
mlfPrettyCallStack = ()

mlfIOErrorWithStack :: ()
mlfIOErrorWithStack = ()

noPrimitiveLeakGuard :: (MLFHasCallStack, MLFCallStack, MLFStackFrame, MLFStackEvidence, (), (), (), ())
noPrimitiveLeakGuard =
 (NoLeakHasCallStack, NoLeakCallStack, MLFStackFrame, MLFStackEvidence,
  mlfEmptyCallStack, mlfPushCallStack, mlfPrettyCallStack, mlfIOErrorWithStack)

assert :: P.Bool -> IO ()
assert p = unless p (P.error "assertion failed")

t = M.textFromChars
frame n l = HB.MLFStackFrame (t n) (t "pkg") (t "Mod") (t "file.hs") l 2 (l + 2) 9
stack = HB.v_pushCallStack (frame "inner" 10) (HB.v_pushCallStack (frame "outer" 20) HB.v_emptyCallStack)
raise s = HI.v_ioErrorWithStack (M.userError s) stack

named :: M.HasCallStack => M.CallStack
named = M.callStack

main :: IO ()
main = do
 let _ = noPrimitiveLeakGuard
 args <- getArgs
 case args of
  ["direct"] -> raise "source"
  ["nested"] -> M.catchIOError (M.catchIOError (raise "a") (\_ -> raise "b")) (\_ -> raise "c")
  ["active"] -> M.catchIOError (raise "a") (\_ -> M.catchIOError (raise "b") (\_ -> raise "c"))
  ["public"] -> M.ioError (M.userError "public")
  _ -> do
   let unicode = HB.MLFStackFrame (t "函数λ😀") (t "包") (t "模") (t "源.hs") 7 8 9 10
   assert (HB.v_prettyCallStack (HB.v_pushCallStack unicode HB.v_emptyCallStack) P.== "CallStack (from HasCallStack):\n  函数λ😀, called at 源.hs:7:8 in 包:模")
   surrogate <- M.catchIOError (HI.v_ioErrorWithStack (M.userError [M.charFromCode 55296]) HB.v_emptyCallStack) (P.pure . M.ioeGetErrorString)
   assert (surrogate P.== [M.charFromCode 55296])
   assert (HB.v_prettyCallStack HB.v_emptyCallStack P.== "")
   assert (HB.v_prettyCallStack stack P.== "CallStack (from HasCallStack):\n  inner, called at file.hs:10:2 in pkg:Mod\n  outer, called at file.hs:20:2 in pkg:Mod")
   assert (P.take 5 (M.prettyCallStack named) P.== "CallS")
   let lazy = HB.v_pushCallStack (HB.MLFStackFrame P.undefined P.undefined P.undefined P.undefined P.undefined P.undefined P.undefined P.undefined) HB.v_emptyCallStack
   assert (P.take (P.length "CallStack (from HasCallStack):\n  ") (HB.v_prettyCallStack lazy) P.== "CallStack (from HasCallStack):\n  ")
   _ <- E.evaluate (HI.v_ioErrorWithStack P.undefined P.undefined :: IO ())
   _ <- M.catchIOError (HI.v_ioErrorWithStack (M.userError P.undefined) P.undefined) (\_ -> P.pure ())
   caught <- M.catchIOError (raise "caught") (P.pure . M.ioeGetErrorString)
   assert (caught P.== "caught")
   P.putStrLn "host stack assertions PASS"
