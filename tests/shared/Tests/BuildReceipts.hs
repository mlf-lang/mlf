-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Tests.BuildReceipts where

import qualified Bootstrap.Std as S
import Bootstrap.Types
import MLF.Primitive
import qualified Package.Json as J

-- These are the actual production operations, not copied source fragments.
appendSuiteBuildReceipt :: J.Json -> J.Json -> J.Json
appendSuiteBuildReceipt saved receipt =
  J.Array (S.snoc (J.values (J.getOr "suite_builds" (J.Array []) saved)) receipt)

preparedSuiteTargets :: J.Json -> [String] -> Bool
preparedSuiteTargets saved targets =
  S.all (\target -> J.has target (J.getObject "prepared_suite_targets" saved)) targets
