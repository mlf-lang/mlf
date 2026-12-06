-- mlf:syntax shared-haskell-v1
{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes,
             KindSignatures, FlexibleContexts, FlexibleInstances,
             MultiParamTypeClasses, OverloadedStrings #-}
module FinalSyntaxChecks (run) where {
  import MLF.Primitive;
  import Bootstrap.Types;
  import qualified Bootstrap.ArtifactStructure as Structure;
  import qualified Bootstrap.Bitstream as Wire;
  import qualified Bootstrap.Map as M;
  import qualified Bootstrap.SourceInference as Source;

  summedTerm first width = if width <= 1 then XIntTerm first else
    let { half = quotInt width 2 } in XApp
      (XApp (XPrimitive PAddInt []) (summedTerm first half))
      (summedTerm (first + half) (width - half));
  sumTerm term = case term of {
    XIntTerm value -> Right value;
    XApp (XApp (XPrimitive PAddInt []) left) right -> do {
      a <- sumTerm left; b <- sumTerm right; Right (a + b)
    };
    _ -> Left "unexpected finalized addition term"
  };
  run :: Int -> Either String ((,) Int String);
  run width = do {
    let { source = summedTerm 0 width; initial = Source.FinalSyntaxState M.empty M.empty 0 0 0 };
    graph <- Wire.planGraph Wire.defaultLimits [Structure.toXTerm source];
    case Wire.graphRoots graph of {
      [root] -> let {
        visit term = Source.finalSyntaxRun graph [Source.FinalVisit root (Source.FinalTerm term)] [] initial
      } in do {
        normalized <- visit source;
        if Source.finalSyntaxUnchanged root normalized then do {
          term <- Source.finalSyntaxTerm normalized;
          answer <- sumTerm term;
          case visit (XIntTerm 0) of {
            Left message -> Right ((,) answer message);
            Right _ -> Left "finalizer accepted a mismatched term and graph"
          }
        } else Left "finalizer changed the canonical root"
      };
      _ -> Left "expected one planned root"
    }
  }
}
