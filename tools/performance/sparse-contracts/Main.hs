{-# LANGUAGE OverloadedStrings #-}
module Main where
import NamedQueryControls (checkBuiltinDictionary, checkRejections)
import Prelude
import Control.Exception (SomeException, evaluate, try, displayException)
import Control.Monad (forM_, unless, foldM)
import Data.IORef
import qualified Bootstrap.Dependency as Dependency
import qualified Bootstrap.CrateQuery as Q
import qualified NamedQueryModel as FQ
import qualified Bootstrap.SourceInference as S
import qualified Bootstrap.InferenceUnit as I
import qualified Bootstrap.Types as T
import qualified Bootstrap.Map as M
import qualified Bootstrap.IntSet as IS
import qualified Bootstrap.Set as Set
import qualified Bootstrap.Fresh as Fresh
import qualified Bootstrap.Classes as C
import qualified MLF.Primitive as P
import qualified MLF.Host.Base as B

mapOf = M.fromList P.compareString
contract ty classes flag = S.SourceContract ty classes flag
-- The fixtures specify the selected domain, flags and declaration order.
unsignedGroup name body selected =
  let original = [(name,T.Nothing,body)]
      bindings = [(key,ty) | (key,ty,_) <- selected]
      flags = [(key,flag) | (key,_,flag) <- selected]
      protected = any snd flags
  in S.PreparedGroup original original bindings M.empty [(name,[],protected)]
       (T.Just (S.RootAuthority name [] protected [] [])) flags

ordinaryGroup original lowered = S.PreparedGroup original lowered [] M.empty
  [(name,[],False) | (name,_,_) <- original] T.Nothing []

memberBytes (name,annotation,body) =
  FQ.node "member" [name,FQ.optional FQ.encodeAnnotation annotation,FQ.encodeExpression body]

observe text = do
  value <- try (evaluate (length (B.unpack text))) :: IO (Either SomeException Int)
  pure $ case value of Left e -> Left (displayException e); Right _ -> Right (B.unpack text)
expect label result = case result of
  T.Left err -> fail (label++": "++B.unpack err)
  T.Right x -> pure x
plan result = do
  result' <- expect "source plan" result
  case result' of T.Nothing -> fail "source plan unsupported"; T.Just x -> pure x
members body = [("root",T.Nothing,body)]
int = T.XCon "Int" []
boolean = T.XCon "Bool" []

main = do
  checkBuiltinDictionary
  rejected<-checkRejections FQ.encodeExpression (FQ.expressionKey FQ.inlineScopeKey)
    (FQ.canonicalExpression M.empty 0 M.empty 0)
    FQ.encodePattern (FQ.canonicalPattern M.empty M.empty 0)
  -- The named model rejects each expression at three entry points and each pattern at two.
  unless (rejected == 11 * 3 + 5 * 2) (fail ("incomplete named query rejection matrix: "++show rejected))
  n<-newIORef (0 :: Int)
  let check label ok = unless ok (fail label) >> modifyIORef' n (+1)
      env=mapOf [("z",contract int ["Eq"] False),("a",contract boolean ["Show","Eq"] True),
                 ("α😀\NULx",contract int [] False),("unused",contract int [] True)]
      -- (body, selected predecessor name/type/protection, first error with overloads)
      bodies=[(T.SIntLit 4,[],Nothing),(T.SVar "missing",[],Nothing),
              (T.SVar "z",[("z",int,False)],Just "unknown class: Eq"),
              (T.SApp (T.SVar "z") (T.SVar "a"),[("a",boolean,True),("z",int,False)],Just "unknown class: Eq"),
              (T.SApp (T.SVar "a") (T.SVar "a"),[("a",boolean,True)],Just "unknown class: Show"),
              (T.SVar "α😀\NULx",[("α😀\NULx",int,False)],Nothing),
              (T.SLam "a" T.Nothing (T.SVar "a"),[],Nothing)]
      enc=Q.list Q.encodeBinding
  forM_ [0,1,8,32,128] $ \size -> do
    let extra=mapOf [(B.literal ("key"++show k),contract int [] False) | k<-[1..size]]
        varied=M.union P.compareString env extra
    forM_ bodies $ \(body,selected,_) -> do
      let actual=S.selectedContractBindings (members body) varied
          expected=[(name,ty) | (name,ty,_) <- selected]
      check "selected bindings sorted, duplicate, missing and bound names"
        (enc actual==FQ.list FQ.encodeBinding expected)
  let ordered=S.selectedContractBindings (members (T.SApp (T.SVar "z") (T.SVar "a"))) env
  check "selected bindings exact ordinal order" (enc ordered==enc [("a",boolean),("z",int)])
  check "empty selected list" (null (S.selectedContractBindings (members (T.SVar "missing")) env))
  -- Unused values remain unforced in direct selection and complete owned keys.
  let bad=errorWithoutStackTrace "unused bottom"
      lazyEnv=mapOf [("a",contract boolean [] False),("unused",bad)]
      direct=S.selectedContractBindings (members (T.SVar "a")) lazyEnv
      synthetic=S.PreparedGroup (members (T.SVar "a")) (members (T.SVar "a")) [("a",boolean)]
        M.empty [("root",[],False)] T.Nothing [("a",False)]
      context=Q.encodeSourceDatatypes []
      modelKey group current=FQ.sourceQueryKeyWithContext "crate" "compiler" group current ""
      fullPool=Q.prepareSourceContractEncodings lazyEnv
      missingPool=Q.prepareSourceContractEncodings M.empty
      expectedKey=modelKey synthetic lazyEnv
  check "unused bottom direct selection" (enc direct==enc [("a",boolean)])
  check "unused bottom owned full key" (Q.sourceQueryKeyWithContractEncodings fullPool "crate" "compiler" synthetic lazyEnv context==expectedKey)
  check "missing cache falls back for full key" (Q.sourceQueryKeyWithContractEncodings missingPool "crate" "compiler" synthetic lazyEnv context==expectedKey)
  let noOverloads=mapOf [("z",contract int [] False),("a",contract boolean [] True),
                         ("α😀\NULx",contract int [] False)]
  forM_ [(True,env),(False,noOverloads)] $ \(hasOverloads,current) ->
    forM_ bodies $ \(body,selected,overloadError) -> do
      let scopes=mapOf [("root",IS.empty)]
      prepared<-plan (S.prepareSourcePlan M.empty [] [] [] scopes [] (members body))
      let outcome=S.prepareGroupSparse prepared current ["root"]
      case (if hasOverloads then overloadError else Nothing,outcome) of
        (Just msg,T.Left actual) -> check "sparse preparation first error" (actual==msg)
        (Just msg,T.Right _) -> fail ("sparse preparation accepted; expected "++B.unpack msg)
        (Nothing,T.Left msg) -> fail ("sparse preparation failed: "++B.unpack msg)
        (Nothing,T.Right actual) -> do
          let expected=unsignedGroup "root" body selected
              pool=Q.prepareSourceContractEncodings current
          check "actual prepared group full exact key"
            (Q.sourceQueryKeyWithContractEncodings pool "crate" "compiler" actual current context==modelKey expected current)
          check "actual prepared group exact selected bindings"
            (enc (S.groupBindings actual)==FQ.list FQ.encodeBinding (S.groupBindings expected))
  -- Model the driver's successful-finalization updates: both maps receive the
  -- same left-biased delta, including replacement under an existing name.
  let aInt=("a",contract int [] False)
      bInt=("b",contract int [] False)
      aBool=("a",contract boolean ["Show","Eq"] True)
      bBool=("b",contract boolean ["Eq"] True)
      trace=[([aInt],[aInt]),([bBool],[aInt,bBool]),
             ([aBool],[aBool,bBool]),([aInt,bInt],[aInt,bInt])]
      traceMembers=members (T.SApp (T.SVar "b") (T.SVar "a"))
      traceGroup bindings flags=S.PreparedGroup traceMembers traceMembers bindings M.empty
        [("root",[],False)] T.Nothing flags
  _<-foldM (\(current,cache) (updates,expected) -> do
    let delta=mapOf updates
        next=M.union P.compareString delta current
        nextCache=Q.extendSourceContractEncodings delta cache
        selected=S.selectedContractBindings traceMembers next
        group=traceGroup selected (S.parameterProtection next selected)
        actual=Q.sourceQueryKeyWithContractEncodings nextCache "crate" "compiler" group next context
        expectedBindings=[(name,ty) | (name,S.SourceContract ty _ _) <- expected]
        expectedFlags=[(name,flag) | (name,S.SourceContract _ _ flag) <- expected]
        reference=modelKey (traceGroup expectedBindings expectedFlags) (mapOf expected)
    check "synchronized contract delta exact key" (actual==reference)
    check "synchronized contract delta selected bindings" (enc selected==FQ.list FQ.encodeBinding expectedBindings)
    pure (next,nextCache)) (M.empty,Q.prepareSourceContractEncodings M.empty) trace
  -- An integer literal produces a single ordinary, unprotected Int contract.
  let scope=mapOf [("root",IS.empty)]; literal=members (T.SIntLit 4)
  np<-plan (S.prepareSourcePlan M.empty [] [] [] scope [] literal)
  ng<-expect "new finalized group" (S.prepareGroupSparse np M.empty ["root"])
  -- Preserve the malformed module fixture as a rejection, not a success oracle.
  invalid<-expect "compile invalid identity fixture" (I.compileLoweredGroup "root" [] [] (S.groupMembers ng))
  case S.finishGroup ng invalid of
    T.Left err -> check "invalid module identity rejected"
      (B.unpack err == "<module identity>:1:1: unexpected root; expected constructor name")
    T.Right _ -> fail "invalid module identity accepted"
  obj<-expect "compile group" (I.compileLoweredGroup "SparseContractControl" [] [] (S.groupMembers ng))
  nf<-expect "new finish" (S.finishGroup ng obj)
  let finalContracts=M.toList (S.finalGroupContracts nf)
  check "finalized exact contract bytes" (Q.list Q.encodeSourceContract finalContracts==
    FQ.list FQ.encodeSourceContract [("root",contract int [] False)])
  check "one successful finalized contract" (length finalContracts==1)
  -- Public interfaces keep structural partial-value order.
  let bad1=errorWithoutStackTrace "crate first"; bad2=errorWithoutStackTrace "compiler second"
      group=S.PreparedGroup literal literal [] M.empty [("root",[],False)] T.Nothing []
  a<-observe (Q.sourceQueryKeyWithContext bad1 bad2 group M.empty "context")
  b<-observe (FQ.sourceQueryKeyWithContext bad1 bad2 group M.empty "context")
  check "public first error unchanged" (a==Left "crate first" && a==b)
  let partial=mapOf [("a",contract (errorWithoutStackTrace "type first") [] False),
                     ("z",errorWithoutStackTrace "other contract")]
      publicGroup=S.PreparedGroup (members (T.SVar "a")) (members (T.SVar "a"))
        [("a",errorWithoutStackTrace "binding first")] M.empty [] T.Nothing []
  pa<-observe (Q.sourceQueryKeyWithContext "crate" "compiler" publicGroup partial "context")
  pb<-observe (FQ.sourceQueryKeyWithContext "crate" "compiler" publicGroup partial "context")
  check "public partial map demand unchanged" (pa==Left "binding first" && pa==pb)
  -- Retained public makePrepared observes partial input in the old order.
  let partialEnv=mapOf [("a",contract (errorWithoutStackTrace "selected type first") [] False),
                        ("unused",errorWithoutStackTrace "unused contract later")]
      makeNew=S.makePrepared (members (T.SVar "a")) (members (T.SVar "a")) M.empty [] T.Nothing partialEnv
  ma<-observe (Q.list Q.encodeBinding (S.groupBindings makeNew))
  check "public makePrepared partial value demand unchanged" (ma==Left "selected type first")
  let intType=T.SCon "Int" []
      intAnnotation=T.SAnnotation [] intType
      annotated name n=(name,T.Just intAnnotation,T.SIntLit n)
      checked name n=(name,T.Just intAnnotation,T.SChecked intType (T.SIntLit n))
      annotatedSources=[annotated "zeta" 1,annotated "alpha" 2]
      checkedSources=[checked "alpha" 2,checked "zeta" 1]
      recursiveSources=[("recZ",T.Nothing,T.SVar "recA"),("recA",T.Nothing,T.SVar "recZ")]
      orderedSources=annotatedSources ++ [("plain",T.Nothing,T.SVar "value")] ++ recursiveSources
      orderedScopes=mapOf [(name,IS.empty) | (name,_,_)<-orderedSources]
      classDecls=[T.SClassDecl "C" [("a",T.Star)] [] [("method",T.STVar "a")]]
      annotatedGroup=ordinaryGroup annotatedSources checkedSources
      plainGroup ty flag=unsignedGroup "plain" (T.SVar "value") [("value",ty,flag)]
      checkPrepared label current expected result = do
        actual<-expect label result
        check (label++" original exact order")
          (Q.list Q.encodeMember (S.groupOriginal actual)==FQ.list memberBytes (S.groupOriginal expected))
        check (label++" lowered members exact order")
          (Q.list Q.encodeMember (S.groupMembers actual)==FQ.list memberBytes (S.groupMembers expected))
        check (label++" complete prepared key")
          (Q.sourceQueryKeyWithContext "crate" "compiler" actual current context==modelKey expected current)
      checkRejected label message result = case result of
        T.Left actual -> check (label++" exact error") (actual==message)
        T.Right _ -> fail (label++": accepted; expected "++B.unpack message)
      compareViews label _ (S.FileSourceContext _ _ _) =
        fail (label ++ ": named fixture received a resolver declaration table")
      compareViews label current (S.OwnedSourceContext _ _ overloads protection _) = do
        check (label++" complete overload view")
          (M.toList overloads==[(k,(k,cs)) | (k,S.SourceContract _ cs _) <- M.toList current])
        check (label++" complete protection view")
          (M.toList protection==[(k,flag) | (k,S.SourceContract _ _ flag) <- M.toList current])
      mkNew sources scopes classes = do
        p<-plan (S.prepareSourcePlan M.empty [] classes [] scopes [] sources)
        expect "new protection" (S.initializeProtection p M.empty)
  indexedPlan<-mkNew orderedSources orderedScopes []
  let initial=mapOf [("value",contract int [] False)]
      indexedOwned=S.prepareOwnedSourceContext indexedPlan initial
      request=S.prepareGroupOwned indexedOwned indexedPlan initial
      ownership="source SCC ownership mismatch"
      predecessor="source SCC imports its own checked predecessor"
      mixed="mixed support/source SCC requires indexed planner ownership"
  compareViews "initial" initial indexedOwned
  checkPrepared "annotated source order" initial annotatedGroup (request ["alpha","zeta"])
  checkPrepared "unsigned source" initial (plainGroup int False) (request ["plain"])
  checkPrepared "recursive source" initial (ordinaryGroup recursiveSources (reverse recursiveSources)) (request ["recA","recZ"])
  checkRejected "missing name" ownership (request ["missing"])
  checkRejected "duplicate name" ownership (request ["zeta","zeta"])
  let self=mapOf [("zeta",contract int [] False)]
  checkRejected "self predecessor" predecessor (S.prepareGroupOwned indexedOwned indexedPlan self ["zeta"])
  -- C has one method. Its generated selector extracts the only field of Make_C.
  let supportSource=members (T.SIntLit 4); supportScopes=mapOf [("root",IS.empty)]
  supportPlan<-mkNew supportSource supportScopes classDecls
  let v=T.STVar "a"
      selectorType=T.SForall T.Flexible "a" T.SBottom (T.SArrow (T.SCon "Dict_C" [v]) v)
      extract=T.SCase (T.SVar "dictionary0")
        [T.SAlternative (T.SConstructorPattern "Make_C" [T.Just "methodValue1"]) (T.SVar "methodValue1")]
      selector=[("select_method",T.Just (T.SAnnotation [] selectorType),
                  T.SChecked selectorType (T.SLam "dictionary0" T.Nothing extract))]
      supportGroup=S.PreparedGroup selector selector [] (mapOf [("C","Dict_C")])
        [("select_method",[],False)] T.Nothing []
      supportNames=map (\(name,_,_)->name) (S.planSupports supportPlan)
      supportRequest current=S.prepareGroupOwned (S.prepareOwnedSourceContext supportPlan current) supportPlan current
      mixedNames=["select_method","root"]
  check "generated selector inventory" (supportNames==["select_method"])
  checkPrepared "generated support" M.empty supportGroup (supportRequest M.empty ["select_method"])
  checkRejected "mixed support/source" mixed (supportRequest M.empty mixedNames)
  checkRejected "mixed source/support reverse request" mixed (supportRequest M.empty (reverse mixedNames))
  let priorRoot=mapOf [("root",contract int [] False)]
  checkRejected "mixed with predecessor" predecessor (supportRequest priorRoot mixedNames)
  checkRejected "invalid ownership with predecessor and mixed members" ownership
    (supportRequest priorRoot ("missing":mixedNames))
  -- Views follow the exact left-biased contract delta, including replacement.
  -- The unsigned preparation actually references the changed contract.
  let changes=[(mapOf [("value",contract boolean [] True)],boolean,True),
               (mapOf [("other",contract int ["C"] True)],boolean,True),
               (mapOf [("value",contract int [] False),("other",contract boolean [] False)],int,False),
               (M.empty,int,False)]
  _<-foldM (\(current,owned) (delta,ty,flag) -> do
    let next=M.union P.compareString delta current
        nextOwned=S.extendOwnedSourceContext delta owned
        prepare=S.prepareGroupOwned nextOwned indexedPlan next
    compareViews "delta" next nextOwned
    checkPrepared "owned delta unsigned" next (plainGroup ty flag) (prepare ["plain"])
    checkPrepared "owned delta annotated" next annotatedGroup (prepare ["alpha","zeta"])
    pure (next,nextOwned)) (initial,indexedOwned) changes
  let bottomEnv=mapOf [("value",contract int [] False),("unused",errorWithoutStackTrace "owned unused bottom")]
      bottomOwned=S.prepareOwnedSourceContext indexedPlan bottomEnv
  checkPrepared "owned unused bottom" bottomEnv (plainGroup int False)
    (S.prepareGroupOwned bottomOwned indexedPlan bottomEnv ["plain"])
  -- The complete reservation includes visible targets, overloads and candidates.
  let setOf = Set.fromList P.compareString
      setList = Set.toList
      methodEnv=mapOf [("shadow",("oldTarget",[])),("left",("sharedTarget",[])),
                       ("right",("sharedTarget",[]))]
      overloadEnv=mapOf [("shadow",("shadow",[])),("wantedDictionary0",("wantedDictionary0",[]))]
      environment=M.union P.compareString overloadEnv methodEnv
      reservedKeys=setOf (M.keys overloadEnv)
      suffix=["candidateCollision","wantedDictionary1"]
      originalNames=M.keys environment ++ map fst (M.elems environment) ++ suffix
      ownedNames=C.sourceOwnedEnvironmentNames overloadEnv methodEnv environment suffix
      oldSet=setOf originalNames
      ownedSet=foldr (Set.insert P.compareString) reservedKeys ownedNames
  check "reservation set equals full environment, targets and candidates" (setList oldSet==setList ownedSet)
  check "shadowed method target excluded" (not (Set.member P.compareString "oldTarget" ownedSet))
  check "shared target retained after another target shadowed" (Set.member P.compareString "sharedTarget" ownedSet)
  check "unused imported collision reserved" (Set.member P.compareString "wantedDictionary0" ownedSet)
  check "candidate collision reserved" (Set.member P.compareString "candidateCollision" ownedSet)
  let shadowBottom=mapOf [("shadow",(errorWithoutStackTrace "shadowed target",[]))]
      shadowEnvironment=M.union P.compareString overloadEnv shadowBottom
      oldShadowSet=setOf (M.keys shadowEnvironment ++ map fst (M.elems shadowEnvironment))
      newShadowSet=foldr (Set.insert P.compareString) reservedKeys
        (C.sourceOwnedEnvironmentNames overloadEnv shadowBottom shadowEnvironment [])
  check "shadowed unused bottom remains unforced" (setList oldShadowSet==setList newShadowSet)
  let checkRoot label inventory body expectedBody expectedLabels expectedCandidates count used = do
        (result,next,finalUsed)<-expect label (Fresh.runFreshState
          (C.lowerUnsignedSourceRootProtectedOwned inventory overloadEnv protection "root" body) 0 reserved)
        case result of
          C.SourceRootLowering expr labels candidates protected ->
            check (label++" full root result") (Q.encodeExpression expr==FQ.encodeExpression expectedBody &&
              labels==expectedLabels && Q.list Q.encodeCandidate candidates==FQ.list FQ.encodeCandidate expectedCandidates &&
              not protected)
        check (label++" next fresh counter") (next==count)
        check (label++" complete used set") (setList finalUsed==setList (setOf used))
      checkGroup label group result specs count used = do
        ((body,actualSpecs),next,finalUsed)<-expect label (Fresh.runFreshState
          (C.lowerSourceGroupUnchangedOwned (S.planInventory indexedPlan) overloadEnv protection group) 7 reserved)
        check (label++" group body and contracts") (Q.encodeExpression body==FQ.encodeExpression result && actualSpecs==specs)
        check (label++" next fresh counter") (next==count)
        check (label++" complete used set") (setList finalUsed==setList (setOf used))
      collisions=setOf ["wantedDictionary1","candidateCollision"]
      protection=mapOf [("wantedDictionary0",True)]
      reserved=foldr (Set.insert P.compareString) collisions (M.keys overloadEnv)
      baseNames=["candidateCollision","shadow","wantedDictionary0","wantedDictionary1"]
      rootNames=["method","root","select_method"] ++ baseNames
      wanted="wantedDictionary6"
      wantedBody=T.SLam wanted T.Nothing (T.SApp (T.SVar "select_method") (T.SVar wanted))
      checkMethod label=checkRoot label (S.planInventory supportPlan) (T.SVar "method")
        wantedBody [(wanted,"C","Dict_C")] [] 7 (wanted:rootNames)
      candidate=(T.InstanceEvidence,"candidateCollision")
      candidateInventory=case S.planInventory supportPlan of
        C.ClassInventory ds denv infos _ candidates methods supports names externals ->
          C.ClassInventory ds denv infos (Dependency.NamedScopes (mapOf [("root",[candidate])]))
            candidates methods supports names externals
  checkMethod "fresh unsigned collision"
  checkRoot "fresh body and candidate collision" candidateInventory
    (T.SLam "candidateCollision" T.Nothing (T.SVar "candidateCollision"))
    (T.SLam "candidateCollision" T.Nothing (T.SVar "candidateCollision")) [] [candidate] 5 rootNames
  checkRejected "public missing scope" "source root has no authenticated definition scope" (Fresh.runFreshState
    (C.lowerUnsignedSourceRootProtected (S.planInventory supportPlan) overloadEnv protection
      "missingScope" (T.SIntLit 4)) 0 collisions)
  checkMethod "fresh unsigned reset"
  let unit=T.SConstructor "()"
      signedLet (name,_,rhs) = T.SLet name (T.SSignature rhs intAnnotation)
      specs group=[(name,[],False) | (name,_,_) <- group]
      recursiveBody=T.SLetRec [(name,T.InferRecursive,rhs) | (name,_,rhs)<-reverse recursiveSources] unit
  checkGroup "fresh annotated" annotatedSources (foldr signedLet unit checkedSources)
    (specs annotatedSources) 22 (["()","alpha","zeta"] ++ baseNames)
  checkGroup "fresh recursive" recursiveSources recursiveBody
    (specs recursiveSources) 17 (["()","recA","recZ"] ++ baseNames)
  let baseUsed=setOf ["()","alpha","plain","recA","recZ","value","zeta"]
      expectedUsed current=foldr (Set.insert P.compareString) baseUsed (M.keys current)
      checkUsed current owned=check "cached reservation exact current domain"
        (setList (S.ownedSourceUsed owned)==setList (expectedUsed current))
  checkUsed initial indexedOwned
  _<-foldM (\(current,owned) (delta,_,_) -> do
    let next=M.union P.compareString delta current
        nextOwned=S.extendOwnedSourceContext delta owned
    checkUsed next nextOwned
    pure (next,nextOwned)) (initial,indexedOwned) changes
  count<-readIORef n
  unless (count==163) (fail ("incomplete sparse control matrix: "++show count))
  putStrLn ("PASS sparse contract selection: "++show (count+rejected)++" checks")
  putStrLn ("owned successes: annotated=5 unsigned=6 recursive=1 support="++show (length supportNames)++"; owned input rejections=7")
  putStrLn ("sparse assertions="++show count++"; named query boundary rejections="++show rejected)
