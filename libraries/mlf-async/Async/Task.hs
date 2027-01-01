-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Async.Task (Task, Fiber, Options (..), Outcome (..), CancelReason (..), AsyncError (..), defaultOptions, pure, map, bind, fail, capture, spawn, awaitOutcome, await, yield, sleep, withTimeout, cancel, cancelScope, all, collect, mapConcurrentlyN, race, select, runProcess, checkedProcess, withScope, run) where

import Async.Task.Internal (AsyncError (..), CancelReason (..), Fiber, Options (..), Outcome (..), Task, all, await, awaitOutcome, cancel, cancelScope, capture, checkedProcess, collect, defaultOptions, mapConcurrentlyN, race, run, runProcess, select, sleep, spawn, withScope, withTimeout, yield)
import qualified Async.Task.Internal as I
import MLF.Primitive hiding (bind, fail, pure, runProcess)

-- Keep the scheduler's IO do-notation independent of these public names.
-- Constructing or composing a Task is cold; run/spawn start its execution.
pure :: forall a. a -> Task a
pure = I.taskPure

map :: forall a b. (a -> b) -> Task a -> Task b
map = I.taskMap

bind :: forall a b. Task a -> (a -> Task b) -> Task b
bind = I.taskBind

fail :: forall a. AsyncError -> Task a
fail = I.taskFail
