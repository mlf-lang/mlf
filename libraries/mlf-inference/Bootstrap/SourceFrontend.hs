-- mlf:syntax shared-haskell-v1
{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes,
             KindSignatures, FlexibleContexts, FlexibleInstances,
             MultiParamTypeClasses, OverloadedStrings #-}
module Bootstrap.SourceFrontend
  (standalone, lowerStandalone, lowerStandaloneWithProfile, finishWithSourceNames, phase, diagnostic, prettyPhase, prettyError, atPhase) where {
  import MLF.Primitive;
  import Bootstrap.Types;
  import qualified Bootstrap.Std as L;
  import qualified Bootstrap.Lexer as Lexer;
  import qualified Bootstrap.Set as Set;
  import qualified Bootstrap.Map as M;
  import qualified Bootstrap.Module as Modules;
  import qualified Bootstrap.Prelude as Prelude;
  import qualified Bootstrap.Standalone as Standalone;
  import qualified Bootstrap.Classes as Classes;
  import Bootstrap.CompilerCore (phase, diagnostic, prettyPhase, prettyError, atPhase);

  -- Source normalization and class lowering are shared frontend operations.
  -- They do not own inference: every public source/AST compiler is a crate
  -- request, while group and builtin kernels use CompilerCore directly.
  patternHasRecords :: SPattern -> Bool;
  patternHasRecords pattern = case pattern of {
    SRecordPattern _ _ -> True;
    SNestedPattern _ ps -> L.any patternHasRecords ps;
    SAsPattern _ inner -> patternHasRecords inner;
    SLazyPattern inner -> patternHasRecords inner;
    SInfixPatternChain first items -> patternHasRecords first || L.any (\((,) _ p) -> patternHasRecords p) items;
    _ -> False
  };
  stmtHasRecords :: SStatement -> Bool;
  stmtHasRecords stmt = case stmt of {
    SDoBind p e -> patternHasRecords p || exprHasRecords e;
    SDoLet _ _ e -> exprHasRecords e;
    SDoLetRec ds -> L.any (\((,,) _ _ e) -> exprHasRecords e) ds;
    SDoThen e -> exprHasRecords e
  };
  exprHasRecords :: SExpr -> Bool;
  exprHasRecords expr = case expr of {
    SRecordConstruct _ _ -> True;
    SRecordUpdate _ _ -> True;
    SLam _ _ b -> exprHasRecords b;
    SApp f a -> exprHasRecords f || exprHasRecords a;
    SLet _ a b -> exprHasRecords a || exprHasRecords b;
    SLetRec ds b -> L.any (\((,,) _ _ e) -> exprHasRecords e) ds || exprHasRecords b;
    SAnn e _ -> exprHasRecords e;
    SSignature e _ -> exprHasRecords e;
    SCase s arms -> exprHasRecords s || L.any (\(SAlternative p b) -> patternHasRecords p || exprHasRecords b) arms;
    SEquations rows -> L.any (\((,) ps b) -> L.any patternHasRecords ps || exprHasRecords b) rows;
    SDo stmts result -> L.any stmtHasRecords stmts || exprHasRecords result;
    SSharedBind p a b bind fail -> patternHasRecords p || exprHasRecords a || exprHasRecords b || exprHasRecords bind || exprHasRecords fail;
    SGuard c b f -> exprHasRecords c || exprHasRecords b || exprHasRecords f;
    SInfixChain first items -> exprHasRecords first || L.any (\((,) _ e) -> exprHasRecords e) items;
    SLeftSection e _ -> exprHasRecords e;
    SRightSection _ e -> exprHasRecords e;
    SUnaryNeg e -> exprHasRecords e;
    SFixityScope _ b -> exprHasRecords b;
    SSourceDefinition b -> exprHasRecords b;
    SCallSite _ _ b -> exprHasRecords b;
    _ -> False
  };
  standalone (SourceModule _ name _ imports _ classes instances values body syntax frontendDecls) =
    case name of {
      -- The module resolver gives exported values and methods artifact-safe
      -- identities. A script can own symbolic declarations just like a module.
      Nothing -> L.null imports && isEmptySourceFrontendDecls frontendDecls && L.not (Lexer.isMlfHaskellSyntax syntax &&
        (L.any (\v -> Lexer.mlfValueOperator (Modules.valueName v)) values ||
         L.any (\c -> L.any (\m -> Lexer.mlfValueOperator (L.fst m)) (Modules.classMethods c)) classes ||
         L.any (\((,,) _ _ e) -> exprHasRecords e) values ||
         L.any (\i -> L.any (\((,) _ e) -> exprHasRecords e) (Modules.instanceMethods i)) instances ||
         L.maybe False exprHasRecords body));
      Just _ -> False
    };
  lowerSourceProgram imports lower program = do {
    canonical <- Classes.canonicalSourceProgram imports program;
    lower canonical
  };
  finishWithSourceNames :: forall a. Map String String ->
    ((,) SProgram (Map String String) -> Either CompileError a) ->
    (,) SProgram (Map String String) -> Either CompileError a;
  finishWithSourceNames names finish lowered =
    let {
      classes = M.map (Modules.displayNames names) (L.snd lowered);
      display = Modules.displayNames (M.union compareString classes names)
    } in L.mapLeft (\(CompileError p message) -> CompileError p (display message)) (finish lowered);
  lowerStandalone :: PreludeMode -> SProgram -> Either CompileError
    ((,) (Maybe (Map String String)) ((,) SProgram (Map String String)));
  lowerStandalone = lowerStandaloneWithProfile LegacyEmlfV1;
  lowerStandaloneWithProfile syntax mode original = do {
    normalized <- atPhase ModuleResolution (Standalone.normalizeWithProfile syntax mode original);
    let {
      lower imports source = lowerSourceProgram imports (Classes.lowerClassesWithImports imports) source
    };
    case normalized of {
      Nothing -> case (if Lexer.isMlfHaskellSyntax syntax then (,) Set.empty original
                       else Prelude.withPrelude mode original) of {
        (,) imports source -> do {
          lowered <- atPhase Inference (lower imports source);
          Right ((,) Nothing lowered)
        }
      };
      Just ((,,) imports source names) -> do {
        lowered <- atPhase Inference (L.mapLeft (Modules.displayNames names) (lower imports source));
        Right ((,) (Just names) lowered)
      }
    }
  }
}
