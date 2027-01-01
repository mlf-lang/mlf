-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Async.Task.Internal (Task, Fiber, Options (..), Outcome (..), CancelReason (..), AsyncError (..), defaultOptions, taskPure, taskMap, taskBind, taskFail, capture, spawn, awaitOutcome, await, yield, sleep, withTimeout, cancel, cancelScope, all, collect, mapConcurrentlyN, race, select, runProcess, checkedProcess, withScope, run) where

import Async.Process (AsyncError (..))
import Async.Task.Core (CancelReason (..), Fiber, Options (..), Outcome (..), Task, all, await, awaitOutcome, cancel, cancelScope, capture, checkedProcess, collect, defaultOptions, mapConcurrentlyN, race, run, runProcess, select, sleep, spawn, taskBind, taskFail, taskMap, taskPure, withScope, withTimeout, yield)
import MLF.Primitive hiding (runProcess)

-- Keep the supported internal facade opaque; tests import Core deliberately.
