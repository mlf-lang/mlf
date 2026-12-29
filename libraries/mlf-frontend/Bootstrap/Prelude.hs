-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.Prelude where

import qualified Bootstrap.Set as Set
import qualified Bootstrap.Std as L
import qualified Bootstrap.Surface as Surface
import Bootstrap.Types
import MLF.Primitive

-- The source prelude is elaborated and checked like user declarations.
withPrelude :: PreludeMode -> SProgram -> (Set String, SProgram)
withPrelude mode program =
  case mode of
    NoImplicitPrelude -> (Set.empty, program)
    ImplicitPrelude ->
      case programParts program of
        (datatypes, classes, instances, body) ->
          if L.any isMonadClass classes
            then (Set.empty, program)
            else
              let methods = Set.fromList compareString (L.concatMap classMethodNames classes)
               in let expressions = body : L.concatMap instanceBodies instances
                   in let names =
                            Set.difference
                              compareString
                              (Set.unions compareString (L.map freeNames expressions))
                              methods
                       in let needed =
                                ( L.not
                                    ( Set.null
                                        ( Set.intersection
                                            compareString
                                            names
                                            (Set.fromList compareString ["return", "bind"])
                                        )
                                    )
                                    || ( L.any exprMentionsMonad expressions
                                           || (L.any classMentionsMonad classes || L.any instanceMentionsMonad instances)
                                       )
                                )
                           in if needed
                                then
                                  ( Set.singleton "Monad",
                                    SClassProgram
                                      datatypes
                                      (monadClass : classes)
                                      (ioInstance : stInstance : instances)
                                      body
                                  )
                                else (Set.empty, program)

programParts :: SProgram -> ([DataDecl], [SClassDecl], [SInstanceDecl], SExpr)
programParts program =
  case program of
    SProgram datatypes body -> (datatypes, [], [], body)
    SClassProgram datatypes classes instances body -> (datatypes, classes, instances, body)

isMonadClass :: SClassDecl -> Bool
isMonadClass (SClassDecl name parameters superclasses methods) = eqString name "Monad"

classMethodNames :: SClassDecl -> [String]
classMethodNames (SClassDecl name parameters superclasses methods) = L.map L.fst methods

instanceBodies :: SInstanceDecl -> [SExpr]
instanceBodies (SInstanceDecl variables context name head methods) = L.map L.snd methods

monadClass :: SClassDecl
monadClass =
  let a = STVar "a"
   in let b = STVar "b"
       in let ma = STypeApp (STVar "m") a
           in let mb = STypeApp (STVar "m") b
               in SClassDecl
                    "Monad"
                    [("m", KArrow Star Star)]
                    []
                    [("return", forallType "a" (SArrow a ma)), ("bind", forallType "a" (forallType "b" (SArrow ma (SArrow (SArrow a mb) mb))))]

forallType :: String -> SType -> SType
forallType name body = SForall Flexible name SBottom body

ioInstance :: SInstanceDecl
ioInstance =
  SInstanceDecl
    []
    []
    "Monad"
    [SCon "IO" []]
    [("return", SPrimitive PIOReturn), ("bind", SPrimitive PIOBind)]

stInstance :: SInstanceDecl
stInstance =
  SInstanceDecl
    [("s", Star)]
    []
    "Monad"
    [SCon "ST" [STVar "s"]]
    [("return", SPrimitive PSTReturn), ("bind", SPrimitive PSTBind)]

freeNames :: SExpr -> Set String
freeNames expression =
  case expression of
    SSourceDefinition body -> freeNames body
    SCallSite _ _ body -> freeNames body
    SDeclScope ids body -> case (ids, body) of
      ([_], SLam _ _ inner) -> freeNames inner
      ([_], SLet _ value inner) -> Set.union compareString (freeNames value) (freeNames inner)
      (_, SLetRec definitions inner) ->
        if L.length ids == L.length definitions
          then Set.unions compareString (freeNames inner : L.map recursiveNames definitions)
          else freeNames body
      _ -> freeNames body
    SGivenScope _ body -> freeNames body
    SLocalLambda _ _ body -> freeNames body
    SLocalLet _ value body -> Set.union compareString (freeNames value) (freeNames body)
    SLocalRec definitions body ->
      Set.unions compareString (freeNames body : L.map (\(_, _, rhs) -> freeNames rhs) definitions)
    SSharedBind _ _ _ _ _ -> Set.fromList compareString (Surface.freeNames expression)
    SVar name -> Set.fromList compareString (Surface.freeNames expression)
    SLam name annotation body -> Set.delete compareString name (freeNames body)
    SBindDictionaries names body ->
      Set.difference compareString (freeNames body) (Set.fromList compareString names)
    SApp f a -> Set.union compareString (freeNames f) (freeNames a)
    SLet name value body ->
      Set.union compareString (freeNames value) (Set.delete compareString name (freeNames body))
    SAnn value annotation -> freeNames value
    SSignature value annotation -> freeNames value
    SCase value branches ->
      Set.union
        compareString
        (freeNames value)
        (Set.unions compareString (L.map alternativeNames branches))
    SDo statements result -> L.foldr statementNames (freeNames result) statements
    SEquations rows -> Set.fromList compareString (Surface.freeNames expression)
    SLetRec definitions body ->
      Set.difference
        compareString
        (Set.unions compareString (freeNames body : L.map recursiveNames definitions))
        (Set.fromList compareString (L.map recursiveName definitions))
    SChecked ty value -> freeNames value
    SInfixChain first items ->
      Set.unions
        compareString
        ( freeNames first
            : L.map
              ( \(SInfixItem op isCon _, rhs) ->
                  let r = freeNames rhs in if isCon then r else Set.insert compareString op r
              )
              items
        )
    SLeftSection e (SInfixItem op isCon _) ->
      let r = freeNames e in if isCon then r else Set.insert compareString op r
    SRightSection (SInfixItem op isCon _) e ->
      let r = freeNames e in if isCon then r else Set.insert compareString op r
    SUnaryNeg e -> freeNames e
    SRecordConstruct _ fields -> Set.unions compareString (L.map (\(_, e) -> freeNames e) fields)
    SRecordUpdate e fields ->
      Set.union compareString (freeNames e) (Set.unions compareString (L.map (\(_, v) -> freeNames v) fields))
    SGuard cond body fallback ->
      Set.union compareString (freeNames cond) (Set.union compareString (freeNames body) (freeNames fallback))
    SGuardFail -> Set.empty
    SFixityScope _ body -> freeNames body
    _ -> Set.empty

alternativeNames :: SAlternative -> Set String
alternativeNames (SAlternative pattern body) =
  Set.difference compareString (freeNames body) (patternNames pattern)

recursiveNames :: (String, RecursiveMode, SExpr) -> Set String
recursiveNames (name, mode, body) = freeNames body

recursiveName :: (String, RecursiveMode, SExpr) -> String
recursiveName (name, mode, body) = name

statementNames :: SStatement -> Set String -> Set String
statementNames statement rest =
  case statement of
    SDoBind pattern value ->
      Set.insert
        compareString
        "bind"
        ( Set.union
            compareString
            (freeNames value)
            (Set.difference compareString rest (patternNames pattern))
        )
    SDoThen value ->
      Set.insert compareString "bind" (Set.union compareString (freeNames value) rest)
    SDoLet name annotation value ->
      Set.union compareString (freeNames value) (Set.delete compareString name rest)
    SDoLetRec definitions ->
      Set.difference
        compareString
        (Set.unions compareString (rest : L.map recursiveNames definitions))
        (Set.fromList compareString (L.map recursiveName definitions))

patternNames :: SPattern -> Set String
patternNames pattern = Set.fromList compareString (Surface.lexicalPatternVariables pattern)

predicateMentionsMonad :: SPredicate -> Bool
predicateMentionsMonad pred = case pred of
  SPredicate name arguments ->
    (eqString name "Monad" || L.any typeMentionsMonad arguments)
  SQuantifiedPredicate _ ctx name arguments ->
    ( eqString name "Monad"
        || L.any predicateMentionsMonad ctx
        || L.any typeMentionsMonad arguments
    )

typeMentionsMonad :: SType -> Bool
typeMentionsMonad ty =
  case ty of
    SQualified predicates body ->
      (L.any predicateMentionsMonad predicates || typeMentionsMonad body)
    SForall flag name bound body -> (typeMentionsMonad bound || typeMentionsMonad body)
    SArrow a b -> (typeMentionsMonad a || typeMentionsMonad b)
    STypeApp f a -> (typeMentionsMonad f || typeMentionsMonad a)
    SCon name arguments -> L.any typeMentionsMonad arguments
    _ -> False

classMentionsMonad :: SClassDecl -> Bool
classMentionsMonad (SClassDecl name parameters superclasses methods) =
  ( L.any predicateMentionsMonad superclasses
      || L.any (\entry -> typeMentionsMonad (L.snd entry)) methods
  )

instanceMentionsMonad :: SInstanceDecl -> Bool
instanceMentionsMonad (SInstanceDecl variables context name head methods) =
  ( eqString name "Monad"
      || (L.any predicateMentionsMonad context || L.any typeMentionsMonad head)
  )

exprMentionsMonad :: SExpr -> Bool
exprMentionsMonad expression =
  case expression of
    SSourceDefinition body -> exprMentionsMonad body
    SCallSite _ _ body -> exprMentionsMonad body
    SDeclScope _ body -> exprMentionsMonad body
    SGivenScope _ body -> exprMentionsMonad body
    SSharedBind _ _ _ _ _ -> True
    SLam name annotation body ->
      (L.maybe False annotationMentionsMonad annotation || exprMentionsMonad body)
    SLocalLambda _ annotation body ->
      (L.maybe False annotationMentionsMonad annotation || exprMentionsMonad body)
    SBindDictionaries _ body -> exprMentionsMonad body
    SApp f a -> (exprMentionsMonad f || exprMentionsMonad a)
    SLet name value body -> (exprMentionsMonad value || exprMentionsMonad body)
    SLocalLet _ value body -> (exprMentionsMonad value || exprMentionsMonad body)
    SLocalRec definitions body ->
      (L.any (\(_, mode, rhs) -> recursiveModeMentionsMonad mode || exprMentionsMonad rhs) definitions || exprMentionsMonad body)
    SAnn value annotation -> (exprMentionsMonad value || annotationMentionsMonad annotation)
    SSignature value annotation -> (exprMentionsMonad value || annotationMentionsMonad annotation)
    SCase value branches -> (exprMentionsMonad value || L.any alternativeMentionsMonad branches)
    SDo statements result ->
      (L.any statementMentionsMonad statements || exprMentionsMonad result)
    SEquations rows -> L.any equationMentionsMonad rows
    SLetRec definitions body ->
      (L.any recursiveMentionsMonad definitions || exprMentionsMonad body)
    SChecked ty value -> (typeMentionsMonad ty || exprMentionsMonad value)
    SInfixChain first items -> (exprMentionsMonad first || L.any (\(_, rhs) -> exprMentionsMonad rhs) items)
    SLeftSection e _ -> exprMentionsMonad e
    SRightSection _ e -> exprMentionsMonad e
    SUnaryNeg e -> exprMentionsMonad e
    SRecordConstruct _ fields -> L.any (\(_, e) -> exprMentionsMonad e) fields
    SRecordUpdate e fields -> (exprMentionsMonad e || L.any (\(_, v) -> exprMentionsMonad v) fields)
    SGuard cond body fallback -> (exprMentionsMonad cond || (exprMentionsMonad body || exprMentionsMonad fallback))
    SGuardFail -> False
    SFixityScope _ body -> exprMentionsMonad body
    _ -> False

annotationMentionsMonad :: SAnnotation -> Bool
annotationMentionsMonad (SAnnotation variables ty) = typeMentionsMonad ty

alternativeMentionsMonad :: SAlternative -> Bool
alternativeMentionsMonad (SAlternative pattern body) =
  (patternMentionsMonad pattern || exprMentionsMonad body)

equationMentionsMonad :: ([SPattern], SExpr) -> Bool
equationMentionsMonad (patterns, body) =
  (L.any patternMentionsMonad patterns || exprMentionsMonad body)

recursiveModeMentionsMonad :: RecursiveMode -> Bool
recursiveModeMentionsMonad mode =
  case mode of
    InferRecursive -> False
    CheckRecursive annotation -> annotationMentionsMonad annotation

recursiveMentionsMonad :: (String, RecursiveMode, SExpr) -> Bool
recursiveMentionsMonad (name, mode, body) =
  (recursiveModeMentionsMonad mode || exprMentionsMonad body)

statementMentionsMonad :: SStatement -> Bool
statementMentionsMonad statement =
  case statement of
    SDoBind pattern value -> (patternMentionsMonad pattern || exprMentionsMonad value)
    SDoThen value -> exprMentionsMonad value
    SDoLet name annotation value ->
      (L.maybe False annotationMentionsMonad annotation || exprMentionsMonad value)
    SDoLetRec definitions -> L.any recursiveMentionsMonad definitions

patternMentionsMonad :: SPattern -> Bool
patternMentionsMonad pattern =
  case pattern of
    SAsPattern _ inner -> patternMentionsMonad inner
    SLazyPattern inner -> patternMentionsMonad inner
    SAnnotatedPattern name annotation -> annotationMentionsMonad annotation
    SLocalAnnotatedPattern _ annotation -> annotationMentionsMonad annotation
    SNestedPattern name patterns -> L.any patternMentionsMonad patterns
    SInfixPatternChain first rest -> (patternMentionsMonad first || L.any (\(_, p) -> patternMentionsMonad p) rest)
    SRecordPattern _ fields -> L.any (\(_, p) -> patternMentionsMonad p) fields
    _ -> False

-- Standard Haskell class identities are owned by the reserved shared facade.
-- Legacy Prelude.Monad remains an independent guest API.
hierarchyClasses :: [SClassDecl]
hierarchyClasses = [SClassDecl "Functor" [("f", KArrow Star Star)] ([]) [("fmap", forallType "a" (forallType "b" (SArrow (SArrow (STVar "a") (STVar "b")) (SArrow (STypeApp (STVar "f") (STVar "a")) (STypeApp (STVar "f") (STVar "b")))))), ("<$", forallType "a" (forallType "b" (SArrow (STVar "a") (SArrow (STypeApp (STVar "f") (STVar "b")) (STypeApp (STVar "f") (STVar "a"))))))], SClassDecl "Applicative" [("f", KArrow Star Star)] [SPredicate "Functor" [STVar "f"]] [("pure", forallType "a" (SArrow (STVar "a") (STypeApp (STVar "f") (STVar "a")))), ("<*>", forallType "a" (forallType "b" (SArrow (STypeApp (STVar "f") (SArrow (STVar "a") (STVar "b"))) (SArrow (STypeApp (STVar "f") (STVar "a")) (STypeApp (STVar "f") (STVar "b")))))), ("liftA2", forallType "a" (forallType "b" (forallType "c" (SArrow (SArrow (STVar "a") (SArrow (STVar "b") (STVar "c"))) (SArrow (STypeApp (STVar "f") (STVar "a")) (SArrow (STypeApp (STVar "f") (STVar "b")) (STypeApp (STVar "f") (STVar "c")))))))), ("*>", forallType "a" (forallType "b" (SArrow (STypeApp (STVar "f") (STVar "a")) (SArrow (STypeApp (STVar "f") (STVar "b")) (STypeApp (STVar "f") (STVar "b")))))), ("<*", forallType "a" (forallType "b" (SArrow (STypeApp (STVar "f") (STVar "a")) (SArrow (STypeApp (STVar "f") (STVar "b")) (STypeApp (STVar "f") (STVar "a"))))))], SClassDecl "Monad" [("f", KArrow Star Star)] [SPredicate "Applicative" [STVar "f"]] [(">>=", forallType "a" (forallType "b" (SArrow (STypeApp (STVar "f") (STVar "a")) (SArrow (SArrow (STVar "a") (STypeApp (STVar "f") (STVar "b"))) (STypeApp (STVar "f") (STVar "b")))))), (">>", forallType "a" (forallType "b" (SArrow (STypeApp (STVar "f") (STVar "a")) (SArrow (STypeApp (STVar "f") (STVar "b")) (STypeApp (STVar "f") (STVar "b")))))), ("return", forallType "a" (SArrow (STVar "a") (STypeApp (STVar "f") (STVar "a"))))]]

hierarchyInstances :: [SInstanceDecl]
hierarchyInstances = [SInstanceDecl ([]) [] "Functor" [SCon "IO" []] [("fmap", SLam "$f" Nothing (SLam "$xs" Nothing (SApp (SApp (SPrimitive PIOBind) (SVar "$xs")) (SLam "$x" Nothing (SApp (SPrimitive PIOReturn) (SApp (SVar "$f") (SVar "$x")))))))], SInstanceDecl ([]) [] "Applicative" [SCon "IO" []] [("pure", SPrimitive PIOReturn), ("<*>", SLam "$fs" Nothing (SLam "$xs" Nothing (SApp (SApp (SPrimitive PIOBind) (SVar "$fs")) (SLam "$f" Nothing (SApp (SApp (SPrimitive PIOBind) (SVar "$xs")) (SLam "$x" Nothing (SApp (SPrimitive PIOReturn) (SApp (SVar "$f") (SVar "$x")))))))))], SInstanceDecl ([]) [] "Monad" [SCon "IO" []] [(">>=", SPrimitive PIOBind)], SInstanceDecl [("s", Star)] [] "Functor" [SCon "ST" [STVar "s"]] [("fmap", SLam "$f" Nothing (SLam "$xs" Nothing (SApp (SApp (SPrimitive PSTBind) (SVar "$xs")) (SLam "$x" Nothing (SApp (SPrimitive PSTReturn) (SApp (SVar "$f") (SVar "$x")))))))], SInstanceDecl [("s", Star)] [] "Applicative" [SCon "ST" [STVar "s"]] [("pure", SPrimitive PSTReturn), ("<*>", SLam "$fs" Nothing (SLam "$xs" Nothing (SApp (SApp (SPrimitive PSTBind) (SVar "$fs")) (SLam "$f" Nothing (SApp (SApp (SPrimitive PSTBind) (SVar "$xs")) (SLam "$x" Nothing (SApp (SPrimitive PSTReturn) (SApp (SVar "$f") (SVar "$x")))))))))], SInstanceDecl [("s", Star)] [] "Monad" [SCon "ST" [STVar "s"]] [(">>=", SPrimitive PSTBind)]]

-- Standard class signatures retain [Char] at the conversion boundary;
-- the implementation's opaque String is an ordinary IsString instance.
charListType :: SType
charListType = SCon "[]" [SCon "Char" []]

trustedCharListType :: SType
trustedCharListType = SCon "[]" [SCon "$MLF.Primitive.Char" []]

orderingType :: SType
orderingType = SCon "$MLF.Primitive.Ordering" []

orderingData :: DataDecl
orderingData =
  DataDecl
    "Ordering"
    []
    [ConstructorDecl "LT" [], ConstructorDecl "EQ" [], ConstructorDecl "GT" []]

pLT :: SExpr
pLT = SConstructor "$MLF.Primitive.LT"

pEQ :: SExpr
pEQ = SConstructor "$MLF.Primitive.EQ"

pGT :: SExpr
pGT = SConstructor "$MLF.Primitive.GT"

patLT :: SPattern
patLT = SConstructorPattern "$MLF.Primitive.LT" []

patEQ :: SPattern
patEQ = SConstructorPattern "$MLF.Primitive.EQ" []

patGT :: SPattern
patGT = SConstructorPattern "$MLF.Primitive.GT" []

charLit :: Int -> SExpr
charLit code = SApp (SPrimitive PCharFromCode) (SIntLit code)

consChar :: Int -> SExpr -> SExpr
consChar code rest = SApp (SApp (SConstructor ":") (charLit code)) rest

prependChars :: String -> SExpr -> SExpr
prependChars text rest =
  if stringLength text == 0
    then rest
    else
      if stringLength text == 1
        then consChar (stringCodeAt text 0) rest
        else SApp (SApp appendCharsExpr (SApp (SPrimitive PTextToChars) (SStringLit text))) rest

appendCharsBody :: SExpr
appendCharsBody =
  SLam
    "$a"
    Nothing
    ( SLam
        "$b"
        Nothing
        ( SLetRec
            [ ( "$g",
                InferRecursive,
                SLam
                  "$x"
                  Nothing
                  ( SCase
                      (SVar "$x")
                      [ SAlternative (SConstructorPattern "[]" []) (SVar "$b"),
                        SAlternative
                          (SConstructorPattern ":" [Just "$c", Just "$r"])
                          (SApp (SApp (SConstructor ":") (SVar "$c")) (SApp (SVar "$g") (SVar "$r")))
                      ]
                  )
              )
            ]
            (SApp (SVar "$g") (SVar "$a"))
        )
    )

appendCharsExpr :: SExpr
appendCharsExpr = SVar "$MLF.Primitive.$showAppend"

equalityClass :: SClassDecl
equalityClass =
  SClassDecl
    "Eq"
    [("a", Star)]
    []
    [("==", SArrow (STVar "a") (SArrow (STVar "a") (SCon "Bool" []))), ("/=", SArrow (STVar "a") (SArrow (STVar "a") (SCon "Bool" [])))]

ordClass :: SClassDecl
ordClass =
  let a = STVar "a"
   in SClassDecl
        "Ord"
        [("a", Star)]
        [SPredicate "Eq" [a]]
        [("compare", SArrow a (SArrow a (SCon "Ordering" [])))]

showClass :: SClassDecl
showClass =
  let a = STVar "a"
      showS = SArrow charListType charListType
   in SClassDecl
        "Show"
        [("a", Star)]
        []
        [("showsPrec", SArrow (SCon "Int" []) (SArrow a showS)), ("show", SArrow a charListType), ("showList", SArrow (SCon "[]" [a]) showS)]

stringClass :: SClassDecl
stringClass =
  SClassDecl
    "IsString"
    [("a", Star)]
    []
    [("fromString", SArrow charListType (STVar "a"))]

managedStackType :: SType -> SType
managedStackType body = SQualified [SPredicate "HasCallStack" []] body

monadFailClass :: SClassDecl
monadFailClass =
  SClassDecl
    "MonadFail"
    [("m", KArrow Star Star)]
    [SPredicate "Monad" [STVar "m"]]
    [ ( "fail",
        forallType
          "a"
          ( managedStackType
              (SArrow charListType (STypeApp (STVar "m") (STVar "a")))
          )
      )
    ]

sharedClasses :: [SClassDecl]
sharedClasses =
  equalityClass : ordClass : showClass : stringClass : monadFailClass : hierarchyClasses

publicIOErrorType :: SType
publicIOErrorType =
  forallType
    "a"
    ( managedStackType
        (SArrow (SCon "IOError" []) (SCon "IO" [STVar "a"]))
    )

publicIOErrorBinding :: (String, Maybe SAnnotation, SExpr)
publicIOErrorBinding =
  ( "ioError",
    Just (SAnnotation [] publicIOErrorType),
    SLam
      "$error"
      Nothing
      (SApp (SApp (SPrimitive PIOErrorWithStack) (SVar "$error")) (SVar "$MLF.Stack.callStack"))
  )

internalFacadeValues :: [(String, Maybe SAnnotation, SExpr)]
internalFacadeValues =
  [ ("$showAppend", Just (SAnnotation [] (SArrow charListType (SArrow charListType charListType))), appendCharsBody),
    ( "$showListWith",
      Just
        ( SAnnotation
            []
            ( forallType
                "a"
                ( SArrow
                    (SArrow (SCon "Int" []) (SArrow (STVar "a") (SArrow charListType charListType)))
                    (SArrow (SCon "[]" [STVar "a"]) (SArrow charListType charListType))
                )
            )
        ),
      showListWithBody
    ),
    ("$showLitChar", Just (SAnnotation [] (SArrow (SCon "Bool" []) (SArrow (SCon "Char" []) (SArrow charListType charListType)))), showLitCharFunc),
    ("$showSigned", Just (SAnnotation [] (SArrow (SCon "Int" []) (SArrow (SCon "Bool" []) (SArrow charListType (SArrow charListType charListType))))), showSignedFunc),
    ("$showDouble", Just (SAnnotation [] (SArrow (SCon "Int" []) (SArrow (SCon "Double" []) (SArrow charListType charListType)))), showDoubleFunc),
    ("$collectionMap", Just (SAnnotation [] (forallType "a" (forallType "b" (SArrow (SArrow (STVar "a") (STVar "b")) (SArrow (SCon "[]" [STVar "a"]) (SCon "[]" [STVar "b"])))))), collectionListMapBody),
    ("$collectionBind", Just (SAnnotation [] (forallType "a" (forallType "b" (SArrow (SCon "[]" [STVar "a"]) (SArrow (SArrow (STVar "a") (SCon "[]" [STVar "b"])) (SCon "[]" [STVar "b"])))))), collectionListBindBody),
    ("$collectionEq", Just (SAnnotation [] (forallType "a" (SArrow (SArrow (STVar "a") (SArrow (STVar "a") (SCon "Bool" []))) (SArrow (SCon "[]" [STVar "a"]) (SArrow (SCon "[]" [STVar "a"]) (SCon "Bool" [])))))), collectionListEqualityBody)
  ]

stackFacadeValues :: [(String, Maybe SAnnotation, SExpr)]
stackFacadeValues =
  [ ("callStack", Just (SAnnotation [] (managedStackType (SCon "CallStack" []))), SVar "$MLF.Stack.callStack"),
    ( "prettyCallStack",
      Just
        ( SAnnotation
            []
            (SArrow (SCon "CallStack" []) charListType)
        ),
      SPrimitive PPrettyCallStack
    ),
    publicIOErrorBinding
  ]

ioFailInstance :: SInstanceDecl
ioFailInstance =
  simpleInstance
    "MonadFail"
    (SCon "IO" [])
    "fail"
    ( SLam
        "$message"
        Nothing
        ( SApp
            (SApp (SPrimitive PIOErrorWithStack) (SApp (SPrimitive PUserError) (SVar "$message")))
            (SVar "$MLF.Stack.callStack")
        )
    )

simpleInstance :: String -> SType -> String -> SExpr -> SInstanceDecl
simpleInstance klass ty method body =
  SInstanceDecl [] [] klass [ty] [(method, body)]

booleanEquality :: SExpr
booleanEquality =
  SLam
    "$a"
    Nothing
    ( SLam
        "$b"
        Nothing
        ( SCase
            (SVar "$a")
            [SAlternative (SBoolPattern True) (SVar "$b"), SAlternative (SBoolPattern False) (negated (SVar "$b"))]
        )
    )

negated :: SExpr -> SExpr
negated value = SApp (SApp (SApp (SPrimitive PIfThenElse) value) (SBoolLit False)) (SBoolLit True)

charEquality :: SExpr
charEquality =
  SLam
    "$a"
    Nothing
    ( SLam
        "$b"
        Nothing
        ( SApp
            (SApp (SPrimitive PEqInt) (SApp (SPrimitive PCharCode) (SVar "$a")))
            (SApp (SPrimitive PCharCode) (SVar "$b"))
        )
    )

orderingTagExpr :: SExpr
orderingTagExpr =
  SLam
    "$o"
    Nothing
    ( SCase
        (SVar "$o")
        [SAlternative patLT (SIntLit 0), SAlternative patEQ (SIntLit 1), SAlternative patGT (SIntLit 2)]
    )

orderingEquality :: SExpr
orderingEquality =
  SLam
    "$a"
    Nothing
    ( SLam
        "$b"
        Nothing
        ( SLet
            "$t"
            orderingTagExpr
            ( SApp
                (SApp (SPrimitive PEqInt) (SApp (SVar "$t") (SVar "$a")))
                (SApp (SVar "$t") (SVar "$b"))
            )
        )
    )

orderingCompare :: SExpr
orderingCompare =
  SLam
    "$a"
    Nothing
    ( SLam
        "$b"
        Nothing
        ( SApp
            ( SLam
                "$t"
                Nothing
                ( SApp
                    (SApp (SVar "$MLF.Primitive.compare") (SApp (SVar "$t") (SVar "$a")))
                    (SApp (SVar "$t") (SVar "$b"))
                )
            )
            orderingTagExpr
        )
    )

booleanCompare :: SExpr
booleanCompare =
  SLam
    "$a"
    Nothing
    ( SLam
        "$b"
        Nothing
        ( SCase
            (SVar "$a")
            [ SAlternative
                (SBoolPattern False)
                ( SCase
                    (SVar "$b")
                    [SAlternative (SBoolPattern False) pEQ, SAlternative (SBoolPattern True) pLT]
                ),
              SAlternative
                (SBoolPattern True)
                ( SCase
                    (SVar "$b")
                    [SAlternative (SBoolPattern False) pGT, SAlternative (SBoolPattern True) pEQ]
                )
            ]
        )
    )

unitCompare :: SExpr
unitCompare =
  SLam
    "$a"
    Nothing
    ( SLam
        "$b"
        Nothing
        ( SCase
            (SVar "$a")
            [ SAlternative
                (SConstructorPattern "()" [])
                ( SCase
                    (SVar "$b")
                    [SAlternative (SConstructorPattern "()" []) pEQ]
                )
            ]
        )
    )

compareFromLtEq :: SExpr -> SExpr -> SExpr
compareFromLtEq ltExpr eqExpr =
  SLam
    "$a"
    Nothing
    ( SLam
        "$b"
        Nothing
        ( SApp
            (SApp (SApp (SPrimitive PIfThenElse) (SApp (SApp ltExpr (SVar "$a")) (SVar "$b"))) pLT)
            (SApp (SApp (SApp (SPrimitive PIfThenElse) (SApp (SApp eqExpr (SVar "$a")) (SVar "$b"))) pEQ) pGT)
        )
    )

intOrdInstance :: SInstanceDecl
intOrdInstance =
  simpleInstance
    "Ord"
    (SCon "Int" [])
    "compare"
    (compareFromLtEq (SPrimitive PLtInt) (SPrimitive PEqInt))

doubleOrdInstance :: SInstanceDecl
doubleOrdInstance =
  simpleInstance
    "Ord"
    (SCon "Double" [])
    "compare"
    (compareFromLtEq (SPrimitive PLtDouble) (SPrimitive PEqDouble))

stringOrdInstance :: SInstanceDecl
stringOrdInstance =
  simpleInstance
    "Ord"
    (SCon "String" [])
    "compare"
    ( SLam
        "$a"
        Nothing
        ( SLam
            "$b"
            Nothing
            (SApp (SApp (SVar "$MLF.Primitive.compare") (SApp (SApp (SPrimitive PCompareString) (SVar "$a")) (SVar "$b"))) (SIntLit 0))
        )
    )

charOrdInstance :: SInstanceDecl
charOrdInstance =
  simpleInstance
    "Ord"
    (SCon "Char" [])
    "compare"
    ( SLam
        "$a"
        Nothing
        ( SLam
            "$b"
            Nothing
            ( SApp
                (SApp (SVar "$MLF.Primitive.compare") (SApp (SPrimitive PCharCode) (SVar "$a")))
                (SApp (SPrimitive PCharCode) (SVar "$b"))
            )
        )
    )

integerOrdInstance :: SInstanceDecl
integerOrdInstance =
  simpleInstance
    "Ord"
    (SCon "Integer" [])
    "compare"
    (compareFromLtEq (SPrimitive PLtInteger) (SPrimitive PEqInteger))

showSignedFunc :: SExpr
showSignedFunc =
  SLam
    "$d"
    Nothing
    ( SLam
        "$b"
        Nothing
        ( SLam
            "$c"
            Nothing
            ( SLam
                "$s"
                Nothing
                ( SApp
                    ( SApp
                        ( SApp
                            (SPrimitive PIfThenElse)
                            ( SApp
                                ( SApp
                                    (SApp (SPrimitive PIfThenElse) (SApp (SApp (SPrimitive PLtInt) (SIntLit 6)) (SVar "$d")))
                                    (SVar "$b")
                                )
                                (SBoolLit False)
                            )
                        )
                        (consChar 40 (SApp (SApp appendCharsExpr (SVar "$c")) (consChar 41 (SVar "$s"))))
                    )
                    (SApp (SApp appendCharsExpr (SVar "$c")) (SVar "$s"))
                )
            )
        )
    )

showSignedBody :: SExpr -> SExpr -> SExpr
showSignedBody isNeg charsExpr =
  SLam
    "$d"
    Nothing
    ( SLam
        "$n"
        Nothing
        ( SLam
            "$s"
            Nothing
            (SApp (SApp (SApp (SApp (SVar "$MLF.Primitive.$showSigned") (SVar "$d")) isNeg) charsExpr) (SVar "$s"))
        )
    )

intShowInstance :: SInstanceDecl
intShowInstance =
  simpleInstance
    "Show"
    (SCon "Int" [])
    "showsPrec"
    ( showSignedBody
        (SApp (SApp (SPrimitive PLtInt) (SVar "$n")) (SIntLit 0))
        (SApp (SPrimitive PTextToChars) (SApp (SPrimitive PShowInt) (SVar "$n")))
    )

integerShowInstance :: SInstanceDecl
integerShowInstance =
  simpleInstance
    "Show"
    (SCon "Integer" [])
    "showsPrec"
    ( showSignedBody
        (SApp (SApp (SPrimitive PLtInteger) (SVar "$n")) (SApp (SPrimitive PIntToInteger) (SIntLit 0)))
        (SApp (SPrimitive PTextToChars) (SApp (SPrimitive PShowInteger) (SVar "$n")))
    )

-- Exact shortest round-trip IEEE-754 binary64 decimal formatting matching
-- GHC's floatToDigits 10 + formatRealFloat FFGeneric Nothing.
-- Uses monomorphic lambda-lets (letM) to keep the serialized builtin XTerm compact.
showDoubleFunc :: SExpr
showDoubleFunc =
  let ifE c t e = SApp (SApp (SApp (SPrimitive PIfThenElse) c) t) e
      p1 p a = SApp (SPrimitive p) a
      p2 p a b = SApp (SApp (SPrimitive p) a) b
      app2 f a b = SApp (SApp f a) b
      app3 f a b c = SApp (SApp (SApp f a) b) c
      app4 f a b c d = SApp (SApp (SApp (SApp f a) b) c) d
      app5 f a b c d e = SApp (SApp (SApp (SApp (SApp f a) b) c) d) e
      letM n rhs body = SApp (SLam n Nothing body) rhs
      rec1 n body rest = SLetRec [(n, InferRecursive, body)] rest
      v = SVar
      i1 = v "$i1"
      i2 = v "$i2"
      i10 = v "$i10"
      wrap chars =
        app4
          (v "$MLF.Primitive.$showSigned")
          (v "$d")
          (v "$neg")
          (ifE (v "$neg") (consChar 45 chars) chars)
          (v "$s")
      powBody =
        SLam
          "$base"
          Nothing
          ( SLam
              "$n"
              Nothing
              ( ifE
                  (p2 PEqInt (v "$n") (SIntLit 0))
                  i1
                  ( letM
                      "$h"
                      (app2 (v "$pow") (v "$base") (p2 PQuotInt (v "$n") (SIntLit 2)))
                      ( letM
                          "$sq"
                          (p2 PMulInteger (v "$h") (v "$h"))
                          ( ifE
                              (p2 PEqInt (p2 PAndInt (v "$n") (SIntLit 1)) (SIntLit 0))
                              (v "$sq")
                              (p2 PMulInteger (v "$base") (v "$sq"))
                          )
                      )
                  )
              )
          )
      fixBody =
        SLam
          "$n"
          Nothing
          ( SLam
              "$cs"
              Nothing
              ( ifE
                  (p2 PEqInt (v "$n") (SIntLit 0))
                  ( consChar
                      46
                      ( SCase
                          (v "$cs")
                          [SAlternative (SConstructorPattern "[]" []) (consChar 48 (SConstructor "[]")), SAlternative (SDefaultPattern Nothing) (v "$cs")]
                      )
                  )
                  ( SCase
                      (v "$cs")
                      [ SAlternative
                          (SConstructorPattern "[]" [])
                          (consChar 48 (app2 (v "$fix") (p2 PSubInt (v "$n") (SIntLit 1)) (SConstructor "[]"))),
                        SAlternative
                          (SConstructorPattern ":" [Just "$c", Just "$r"])
                          ( SApp
                              (SApp (SConstructor ":") (v "$c"))
                              (app2 (v "$fix") (p2 PSubInt (v "$n") (SIntLit 1)) (v "$r"))
                          )
                      ]
                  )
              )
          )
      genBody =
        SLam
          "$r"
          Nothing
          ( SLam
              "$sv"
              Nothing
              ( SLam
                  "$mp"
                  Nothing
                  ( SLam
                      "$mm"
                      Nothing
                      ( letM
                          "$r10"
                          (p2 PMulInteger (v "$r") i10)
                          ( letM
                              "$dig"
                              (p1 PIntegerToInt (p2 PQuotInteger (v "$r10") (v "$sv")))
                              ( letM
                                  "$nr"
                                  (p2 PRemInteger (v "$r10") (v "$sv"))
                                  ( letM
                                      "$nmp"
                                      (p2 PMulInteger (v "$mp") i10)
                                      ( letM
                                          "$nmm"
                                          (p2 PMulInteger (v "$mm") i10)
                                          ( letM
                                              "$lo"
                                              (p2 PLtInteger (v "$nr") (v "$nmm"))
                                              ( letM
                                                  "$hi"
                                                  (p2 PLtInteger (v "$sv") (p2 PAddInteger (v "$nr") (v "$nmp")))
                                                  ( ifE
                                                      (ifE (v "$lo") (SBoolLit True) (v "$hi"))
                                                      ( SApp
                                                          ( SApp
                                                              (SConstructor ":")
                                                              ( p1
                                                                  PCharFromCode
                                                                  ( p2
                                                                      PAddInt
                                                                      (v "$dig")
                                                                      ( ifE
                                                                          (ifE (v "$hi") (ifE (v "$lo") (negated (p2 PLtInteger (p2 PMulInteger (v "$nr") i2) (v "$sv"))) (SBoolLit True)) (SBoolLit False))
                                                                          (SIntLit 49)
                                                                          (SIntLit 48)
                                                                      )
                                                                  )
                                                              )
                                                          )
                                                          (SConstructor "[]")
                                                      )
                                                      ( SApp
                                                          (SApp (SConstructor ":") (p1 PCharFromCode (p2 PAddInt (SIntLit 48) (v "$dig"))))
                                                          (app4 (v "$gen") (v "$nr") (v "$sv") (v "$nmp") (v "$nmm"))
                                                      )
                                                  )
                                              )
                                          )
                                      )
                                  )
                              )
                          )
                      )
                  )
              )
          )
      fmtExpr kExpr dsExpr =
        letM
          "$ds"
          dsExpr
          ( ifE
              (ifE (p2 PLtInt kExpr (SIntLit 0)) (SBoolLit True) (p2 PLtInt (SIntLit 7) kExpr))
              ( SCase
                  (v "$ds")
                  [ SAlternative (SConstructorPattern "[]" []) (SConstructor "[]"),
                    SAlternative
                      (SConstructorPattern ":" [Just "$c", Just "$r"])
                      ( letM
                          "$ex"
                          (consChar 101 (p1 PTextToChars (p1 PShowInt (p2 PSubInt kExpr (SIntLit 1)))))
                          ( SApp
                              (SApp (SConstructor ":") (v "$c"))
                              ( consChar
                                  46
                                  ( SCase
                                      (v "$r")
                                      [SAlternative (SConstructorPattern "[]" []) (consChar 48 (v "$ex")), SAlternative (SDefaultPattern Nothing) (app2 appendCharsExpr (v "$r") (v "$ex"))]
                                  )
                              )
                          )
                      )
                  ]
              )
              ( ifE
                  (p2 PEqInt kExpr (SIntLit 0))
                  (consChar 48 (consChar 46 (v "$ds")))
                  (app2 (v "$fix") kExpr (v "$ds"))
              )
          )
      adjBody =
        SLam
          "$k"
          Nothing
          ( SLam
              "$r"
              Nothing
              ( SLam
                  "$sv"
                  Nothing
                  ( SLam
                      "$mp"
                      Nothing
                      ( SLam
                          "$mm"
                          Nothing
                          ( ifE
                              (p2 PLtInteger (v "$sv") (p2 PAddInteger (v "$r") (v "$mp")))
                              ( app5
                                  (v "$adj")
                                  (p2 PAddInt (v "$k") (SIntLit 1))
                                  (v "$r")
                                  (p2 PMulInteger (v "$sv") i10)
                                  (v "$mp")
                                  (v "$mm")
                              )
                              ( letM
                                  "$r10"
                                  (p2 PMulInteger (v "$r") i10)
                                  ( letM
                                      "$mp10"
                                      (p2 PMulInteger (v "$mp") i10)
                                      ( ifE
                                          (p2 PLtInteger (v "$sv") (p2 PAddInteger (v "$r10") (v "$mp10")))
                                          (fmtExpr (v "$k") (app4 (v "$gen") (v "$r") (v "$sv") (v "$mp") (v "$mm")))
                                          ( app5
                                              (v "$adj")
                                              (p2 PSubInt (v "$k") (SIntLit 1))
                                              (v "$r10")
                                              (v "$sv")
                                              (v "$mp10")
                                              (p2 PMulInteger (v "$mm") i10)
                                          )
                                      )
                                  )
                              )
                          )
                      )
                  )
              )
          )
      finiteBody =
        letM
          "$i1"
          (p1 PIntToInteger (SIntLit 1))
          ( letM
              "$i2"
              (p1 PIntToInteger (SIntLit 2))
              ( letM
                  "$i10"
                  (p1 PIntToInteger (SIntLit 10))
                  ( letM
                      "$sub"
                      (p2 PEqInt (v "$exp") (SIntLit 0))
                      ( letM
                          "$m0"
                          (ifE (v "$sub") (v "$frac") (p2 POrInt (SIntLit 4503599627370496) (v "$frac")))
                          ( letM
                              "$e0"
                              (ifE (v "$sub") (SIntLit (0 - 1074)) (p2 PSubInt (v "$exp") (SIntLit 1075)))
                              ( letM
                                  "$sh"
                                  (ifE (ifE (p2 PLtInt (SIntLit 1) (v "$exp")) (p2 PEqInt (v "$frac") (SIntLit 0)) (SBoolLit False)) i2 i1)
                                  ( letM
                                      "$m2"
                                      (p2 PMulInteger (p2 PMulInteger (p1 PIntToInteger (v "$m0")) i2) (v "$sh"))
                                      ( rec1
                                          "$pow"
                                          powBody
                                          ( rec1
                                              "$fix"
                                              fixBody
                                              ( rec1
                                                  "$gen"
                                                  genBody
                                                  ( rec1
                                                      "$adj"
                                                      adjBody
                                                      ( wrap
                                                          ( ifE
                                                              (p2 PLtInt (v "$e0") (SIntLit 0))
                                                              ( app5
                                                                  (v "$adj")
                                                                  (SIntLit 0)
                                                                  (v "$m2")
                                                                  (p2 PMulInteger (p2 PMulInteger (app2 (v "$pow") i2 (p2 PSubInt (SIntLit 0) (v "$e0"))) i2) (v "$sh"))
                                                                  (v "$sh")
                                                                  i1
                                                              )
                                                              ( letM
                                                                  "$be"
                                                                  (app2 (v "$pow") i2 (v "$e0"))
                                                                  ( app5
                                                                      (v "$adj")
                                                                      (SIntLit 0)
                                                                      (p2 PMulInteger (v "$m2") (v "$be"))
                                                                      (p2 PMulInteger i2 (v "$sh"))
                                                                      (p2 PMulInteger (v "$be") (v "$sh"))
                                                                      (v "$be")
                                                                  )
                                                              )
                                                          )
                                                      )
                                                  )
                                              )
                                          )
                                      )
                                  )
                              )
                          )
                      )
                  )
              )
          )
   in SLam
        "$d"
        Nothing
        ( SLam
            "$x"
            Nothing
            ( SLam
                "$s"
                Nothing
                ( letM
                    "$b"
                    (p1 PDoubleToBits (v "$x"))
                    ( letM
                        "$neg"
                        (p2 PLtInt (v "$b") (SIntLit 0))
                        ( letM
                            "$exp"
                            (p2 PAndInt (p2 PUnsignedShiftRInt (v "$b") (SIntLit 52)) (SIntLit 2047))
                            ( letM
                                "$frac"
                                (p2 PAndInt (v "$b") (SIntLit 4503599627370495))
                                ( ifE
                                    (p2 PEqInt (v "$exp") (SIntLit 2047))
                                    ( ifE
                                        (p2 PEqInt (v "$frac") (SIntLit 0))
                                        (wrap (p1 PTextToChars (SStringLit "Infinity")))
                                        (app2 appendCharsExpr (p1 PTextToChars (SStringLit "NaN")) (v "$s"))
                                    )
                                    ( ifE
                                        (ifE (p2 PEqInt (v "$exp") (SIntLit 0)) (p2 PEqInt (v "$frac") (SIntLit 0)) (SBoolLit False))
                                        (wrap (p1 PTextToChars (SStringLit "0.0")))
                                        finiteBody
                                    )
                                )
                            )
                        )
                    )
                )
            )
        )

doubleShowInstance :: SInstanceDecl
doubleShowInstance =
  simpleInstance "Show" (SCon "Double" []) "showsPrec" (SVar "$MLF.Primitive.$showDouble")

boolShowInstance :: SInstanceDecl
boolShowInstance =
  simpleInstance
    "Show"
    (SCon "Bool" [])
    "showsPrec"
    ( SLam
        "$d"
        Nothing
        ( SLam
            "$b"
            Nothing
            ( SLam
                "$s"
                Nothing
                ( SCase
                    (SVar "$b")
                    [SAlternative (SBoolPattern True) (prependChars "True" (SVar "$s")), SAlternative (SBoolPattern False) (prependChars "False" (SVar "$s"))]
                )
            )
        )
    )

orderingShowInstance :: SInstanceDecl
orderingShowInstance =
  simpleInstance
    "Show"
    (SCon "Ordering" [])
    "showsPrec"
    ( SLam
        "$d"
        Nothing
        ( SLam
            "$o"
            Nothing
            ( SLam
                "$s"
                Nothing
                ( SCase
                    (SVar "$o")
                    [SAlternative patLT (prependChars "LT" (SVar "$s")), SAlternative patEQ (prependChars "EQ" (SVar "$s")), SAlternative patGT (prependChars "GT" (SVar "$s"))]
                )
            )
        )
    )

unitShowInstance :: SInstanceDecl
unitShowInstance =
  simpleInstance
    "Show"
    (SCon "()" [])
    "showsPrec"
    ( SLam
        "$d"
        Nothing
        ( SLam
            "$u"
            Nothing
            ( SLam
                "$s"
                Nothing
                ( SCase
                    (SVar "$u")
                    [SAlternative (SConstructorPattern "()" []) (prependChars "()" (SVar "$s"))]
                )
            )
        )
    )

asciiControlTable :: String
asciiControlTable =
  "NULSOHSTXETXEOTENQACKa  b  t  n  v  f  r  SO SI DLEDC1DC2DC3DC4NAKSYNETBCANEM SUBESCFS GS RS US "

showLitCharFunc :: SExpr
showLitCharFunc =
  let inStr = SVar "$b"
      charVar = SVar "$c"
      restVar = SVar "$s"
      codeVar = SVar "$k"
      tbl = SStringLit asciiControlTable
      codeAt expr = SApp (SPrimitive PCharFromCode) expr
      consCode expr tailExpr = SApp (SApp (SConstructor ":") (codeAt expr)) tailExpr
      ctrlExpr =
        SLet
          "$o"
          (SApp (SApp (SPrimitive PMulInt) codeVar) (SIntLit 3))
          ( SLet
              "$x"
              (SApp (SApp (SPrimitive PStringCodeAt) tbl) (SVar "$o"))
              ( SLet
                  "$y"
                  (SApp (SApp (SPrimitive PStringCodeAt) tbl) (SApp (SApp (SPrimitive PAddInt) (SVar "$o")) (SIntLit 1)))
                  ( SLet
                      "$z"
                      (SApp (SApp (SPrimitive PStringCodeAt) tbl) (SApp (SApp (SPrimitive PAddInt) (SVar "$o")) (SIntLit 2)))
                      ( consChar
                          92
                          ( consCode
                              (SVar "$x")
                              ( SApp
                                  ( SApp
                                      (SApp (SPrimitive PIfThenElse) (SApp (SApp (SPrimitive PEqInt) (SVar "$y")) (SIntLit 32)))
                                      restVar
                                  )
                                  ( consCode
                                      (SVar "$y")
                                      ( SApp
                                          ( SApp
                                              (SApp (SPrimitive PIfThenElse) (SApp (SApp (SPrimitive PEqInt) (SVar "$z")) (SIntLit 32)))
                                              restVar
                                          )
                                          (consCode (SVar "$z") restVar)
                                      )
                                  )
                              )
                          )
                      )
                  )
              )
          )
      quoteMatch =
        SApp
          ( SApp
              (SApp (SPrimitive PIfThenElse) inStr)
              (SApp (SApp (SPrimitive PEqInt) codeVar) (SIntLit 34))
          )
          (SApp (SApp (SPrimitive PEqInt) codeVar) (SIntLit 39))
   in SLam
        "$b"
        Nothing
        ( SLam
            "$c"
            Nothing
            ( SLam
                "$s"
                Nothing
                ( SLet
                    "$k"
                    (SApp (SPrimitive PCharCode) charVar)
                    ( SApp
                        ( SApp
                            (SApp (SPrimitive PIfThenElse) (SApp (SApp (SPrimitive PLtInt) codeVar) (SIntLit 32)))
                            ctrlExpr
                        )
                        ( SApp
                            ( SApp
                                (SApp (SPrimitive PIfThenElse) (SApp (SApp (SPrimitive PEqInt) codeVar) (SIntLit 92)))
                                (consChar 92 (consChar 92 restVar))
                            )
                            ( SApp
                                ( SApp
                                    (SApp (SPrimitive PIfThenElse) quoteMatch)
                                    (consChar 92 (SApp (SApp (SConstructor ":") charVar) restVar))
                                )
                                ( SApp
                                    ( SApp
                                        (SApp (SPrimitive PIfThenElse) (SApp (SApp (SPrimitive PLtInt) codeVar) (SIntLit 127)))
                                        (SApp (SApp (SConstructor ":") charVar) restVar)
                                    )
                                    ( SApp
                                        ( SApp
                                            (SApp (SPrimitive PIfThenElse) (SApp (SApp (SPrimitive PEqInt) codeVar) (SIntLit 127)))
                                            (prependChars "\\DEL" restVar)
                                        )
                                        (consChar 92 (SApp (SApp appendCharsExpr (SApp (SPrimitive PTextToChars) (SApp (SPrimitive PShowInt) codeVar))) restVar))
                                    )
                                )
                            )
                        )
                    )
                )
            )
        )

showLitCharBody :: Bool -> SExpr -> SExpr -> SExpr
showLitCharBody inString charVar restVar =
  SApp (SApp (SApp (SVar "$MLF.Primitive.$showLitChar") (SBoolLit inString)) charVar) restVar

showLitStringExpr :: SExpr
showLitStringExpr =
  SLam
    "$a"
    Nothing
    ( SLam
        "$s"
        Nothing
        ( consChar
            34
            ( SLetRec
                [ ( "$g",
                    InferRecursive,
                    SLam
                      "$x"
                      Nothing
                      ( SCase
                          (SVar "$x")
                          [ SAlternative (SConstructorPattern "[]" []) (consChar 34 (SVar "$s")),
                            SAlternative
                              (SConstructorPattern ":" [Just "$c", Just "$r"])
                              ( SLet
                                  "$m"
                                  (SApp (SVar "$g") (SVar "$r"))
                                  ( SLet
                                      "$t"
                                      ( SCase
                                          (SVar "$r")
                                          [ SAlternative
                                              (SConstructorPattern ":" [Just "$n", Nothing])
                                              ( SLet
                                                  "$p"
                                                  (SApp (SPrimitive PCharCode) (SVar "$c"))
                                                  ( SLet
                                                      "$q"
                                                      (SApp (SPrimitive PCharCode) (SVar "$n"))
                                                      ( SApp
                                                          ( SApp
                                                              ( SApp
                                                                  (SPrimitive PIfThenElse)
                                                                  ( SApp
                                                                      ( SApp
                                                                          (SApp (SPrimitive PIfThenElse) (SApp (SApp (SPrimitive PEqInt) (SVar "$p")) (SIntLit 14)))
                                                                          (SApp (SApp (SPrimitive PEqInt) (SVar "$q")) (SIntLit 72))
                                                                      )
                                                                      ( SApp
                                                                          ( SApp
                                                                              (SApp (SPrimitive PIfThenElse) (SApp (SApp (SPrimitive PLtInt) (SIntLit 127)) (SVar "$p")))
                                                                              ( SApp
                                                                                  ( SApp
                                                                                      (SApp (SPrimitive PIfThenElse) (negated (SApp (SApp (SPrimitive PLtInt) (SVar "$q")) (SIntLit 48))))
                                                                                      (SApp (SApp (SPrimitive PLtInt) (SVar "$q")) (SIntLit 58))
                                                                                  )
                                                                                  (SBoolLit False)
                                                                              )
                                                                          )
                                                                          (SBoolLit False)
                                                                      )
                                                                  )
                                                              )
                                                              (prependChars "\\&" (SVar "$m"))
                                                          )
                                                          (SVar "$m")
                                                      )
                                                  )
                                              ),
                                            SAlternative (SDefaultPattern Nothing) (SVar "$m")
                                          ]
                                      )
                                      (showLitCharBody True (SVar "$c") (SVar "$t"))
                                  )
                              )
                          ]
                      )
                  )
                ]
                (SApp (SVar "$g") (SVar "$a"))
            )
        )
    )

charShowInstance :: SInstanceDecl
charShowInstance =
  SInstanceDecl
    []
    []
    "Show"
    [SCon "Char" []]
    [ ( "showsPrec",
        SLam
          "$d"
          Nothing
          ( SLam
              "$c"
              Nothing
              ( SLam
                  "$s"
                  Nothing
                  (consChar 39 (showLitCharBody False (SVar "$c") (consChar 39 (SVar "$s"))))
              )
          )
      ),
      ("showList", showLitStringExpr)
    ]

stringShowInstance :: SInstanceDecl
stringShowInstance =
  simpleInstance
    "Show"
    (SCon "String" [])
    "showsPrec"
    ( SLam
        "$d"
        Nothing
        ( SLam
            "$a"
            Nothing
            (SApp (SVar "$MLF.Primitive.showList") (SApp (SPrimitive PTextToChars) (SVar "$a")))
        )
    )

sharedInstances :: [SInstanceDecl]
sharedInstances =
  L.append
    [simpleInstance "Eq" (SCon "Int" []) "==" (SPrimitive PEqInt), simpleInstance "Eq" (SCon "Double" []) "==" (SPrimitive PEqDouble), simpleInstance "Eq" (SCon "String" []) "==" (SPrimitive PEqString), simpleInstance "Eq" (SCon "Bool" []) "==" booleanEquality, simpleInstance "Eq" (SCon "Char" []) "==" charEquality, simpleInstance "Eq" (SCon "()" []) "==" collectionUnitEquality, simpleInstance "Eq" (SCon "Integer" []) "==" (SPrimitive PEqInteger), simpleInstance "Eq" (SCon "Ordering" []) "==" orderingEquality, intOrdInstance, doubleOrdInstance, stringOrdInstance, simpleInstance "Ord" (SCon "Bool" []) "compare" booleanCompare, charOrdInstance, simpleInstance "Ord" (SCon "()" []) "compare" unitCompare, integerOrdInstance, simpleInstance "Ord" (SCon "Ordering" []) "compare" orderingCompare, intShowInstance, doubleShowInstance, stringShowInstance, boolShowInstance, charShowInstance, unitShowInstance, integerShowInstance, orderingShowInstance, simpleInstance "IsString" (SCon "String" []) "fromString" (SPrimitive PTextFromChars), simpleInstance "IsString" charListType "fromString" (SLam "$chars" Nothing (SVar "$chars"))]
    (L.append canonicalCollectionInstances (ioFailInstance : hierarchyInstances))

standardMethodClass :: String -> String
standardMethodClass name =
  if L.elem eqString name ["==", "/="]
    then "Eq"
    else
      if eqString name "compare"
        then "Ord"
        else
          if L.elem eqString name ["showsPrec", "show", "showList"]
            then "Show"
            else
              if eqString name "fromString"
                then "IsString"
                else
                  if eqString name "fail"
                    then "MonadFail"
                    else
                      if L.elem eqString name ["fmap", "<$"]
                        then "Functor"
                        else
                          if L.elem eqString name ["pure", "<*>", "liftA2", "*>", "<*"]
                            then "Applicative"
                            else "Monad"

providedMethod name methods =
  case L.find (\entry -> eqString name (L.fst entry)) methods of
    Just entry -> L.snd entry
    Nothing -> SVar ("$missing builtin method " ++ name)

hasMethod name methods = L.any (\entry -> eqString name (L.fst entry)) methods

addDefault name body methods = if hasMethod name methods then methods else L.append methods [(name, body)]

showListWithBody :: SExpr
showListWithBody =
  SLam
    "$f"
    Nothing
    ( SLam
        "$a"
        Nothing
        ( SLam
            "$s"
            Nothing
            ( SCase
                (SVar "$a")
                [ SAlternative (SConstructorPattern "[]" []) (prependChars "[]" (SVar "$s")),
                  SAlternative
                    (SConstructorPattern ":" [Just "$x", Just "$t"])
                    ( consChar
                        91
                        ( SApp
                            (SApp (SApp (SVar "$f") (SIntLit 0)) (SVar "$x"))
                            ( SLetRec
                                [ ( "$g",
                                    InferRecursive,
                                    SLam
                                      "$y"
                                      Nothing
                                      ( SCase
                                          (SVar "$y")
                                          [ SAlternative (SConstructorPattern "[]" []) (consChar 93 (SVar "$s")),
                                            SAlternative
                                              (SConstructorPattern ":" [Just "$h", Just "$r"])
                                              ( consChar
                                                  44
                                                  ( SApp
                                                      (SApp (SApp (SVar "$f") (SIntLit 0)) (SVar "$h"))
                                                      (SApp (SVar "$g") (SVar "$r"))
                                                  )
                                              )
                                          ]
                                      )
                                  )
                                ]
                                (SApp (SVar "$g") (SVar "$t"))
                            )
                        )
                    )
                ]
            )
        )
    )

defaultShowListExpr :: SExpr -> SExpr
defaultShowListExpr showsPrecFn = SApp (SVar "$MLF.Primitive.$showListWith") showsPrecFn

standardDefaults :: String -> [(String, SExpr)] -> Either String [(String, SExpr)]
standardDefaults klass methods =
  if eqString klass "Eq"
    then
      if hasMethod "==" methods
        then
          Right
            ( addDefault
                "/="
                ( SLam
                    "$a"
                    Nothing
                    ( SLam
                        "$b"
                        Nothing
                        (negated (SApp (SApp (providedMethod "==" methods) (SVar "$a")) (SVar "$b")))
                    )
                )
                methods
            )
        else
          if hasMethod "/=" methods
            then
              Right
                ( addDefault
                    "=="
                    ( SLam
                        "$a"
                        Nothing
                        ( SLam
                            "$b"
                            Nothing
                            (negated (SApp (SApp (providedMethod "/=" methods) (SVar "$a")) (SVar "$b")))
                        )
                    )
                    methods
                )
            else Left "Eq instance requires == or /="
    else
      if eqString klass "Ord"
        then
          if hasMethod "compare" methods
            then Right methods
            else Left "Ord instance requires compare"
        else
          if eqString klass "Show"
            then
              if hasMethod "showsPrec" methods || hasMethod "show" methods
                then
                  let showsPrecDef =
                        SLam
                          "$d"
                          Nothing
                          ( SLam
                              "$v"
                              Nothing
                              ( SLam
                                  "$s"
                                  Nothing
                                  (SApp (SApp appendCharsExpr (SApp (SVar "$MLF.Primitive.show") (SVar "$v"))) (SVar "$s"))
                              )
                          )
                      showDef =
                        SLam
                          "$v"
                          Nothing
                          (SApp (SApp (SApp (SVar "$MLF.Primitive.showsPrec") (SIntLit 0)) (SVar "$v")) (SConstructor "[]"))
                      withBasic = addDefault "show" showDef (addDefault "showsPrec" showsPrecDef methods)
                   in Right (addDefault "showList" (defaultShowListExpr (SVar "$MLF.Primitive.showsPrec")) withBasic)
                else Left "Show instance requires showsPrec or show"
            else
              if eqString klass "MonadFail"
                then
                  if hasMethod "fail" methods
                    then Right methods
                    else Left "MonadFail instance requires fail"
                else
                  if eqString klass "IsString"
                    then
                      if hasMethod "fromString" methods
                        then Right methods
                        else Left "IsString instance requires fromString"
                    else
                      if eqString klass "Functor"
                        then
                          if hasMethod "fmap" methods
                            then Right (addDefault "<$" (SLam "$defaultX" Nothing (SApp (providedMethod "fmap" methods) (SLam "$defaultIgnored" Nothing (SVar "$defaultX")))) methods)
                            else Left "Functor instance requires fmap"
                        else
                          if eqString klass "Applicative"
                            then
                              if L.not (hasMethod "pure" methods)
                                then Left "Applicative instance requires pure"
                                else
                                  if L.not (hasMethod "<*>" methods || hasMethod "liftA2" methods)
                                    then Left "Applicative instance requires <*> or liftA2"
                                    else
                                      let ap = if hasMethod "<*>" methods then providedMethod "<*>" methods else SApp (providedMethod "liftA2" methods) (SLam "$defaultA" Nothing (SVar "$defaultA"))
                                          lift = if hasMethod "liftA2" methods then providedMethod "liftA2" methods else SLam "$defaultF" Nothing (SLam "$defaultX" Nothing (SApp (providedMethod "<*>" methods) (SApp (SApp (SVar "$MLF.Primitive.fmap") (SVar "$defaultF")) (SVar "$defaultX"))))
                                          complete = addDefault "<*>" ap (addDefault "liftA2" lift methods)
                                       in Right (addDefault "*>" (SLam "$defaultX" Nothing (SLam "$defaultY" Nothing (SApp (SApp (ap) (SApp (SApp (SVar "$MLF.Primitive.<$") (SLam "$defaultA" Nothing (SVar "$defaultA"))) (SVar "$defaultX"))) (SVar "$defaultY")))) (addDefault "<*" (SApp (lift) (SLam "$defaultA" Nothing (SLam "$defaultB" Nothing (SVar "$defaultA")))) complete))
                            else
                              if eqString klass "Monad"
                                then
                                  if hasMethod ">>=" methods
                                    then Right (addDefault "return" (SVar "$MLF.Primitive.pure") (addDefault ">>" (SLam "$defaultX" Nothing (SLam "$defaultY" Nothing (SApp (SApp (providedMethod ">>=" methods) (SVar "$defaultX")) (SLam "$defaultIgnored" Nothing (SVar "$defaultY"))))) methods))
                                    else Left "Monad instance requires >>= which defines standard do notation"
                                else Right methods

-- Canonical base list/tuple instances. Recursion has closed signatures;
-- element Eq/Ord is passed explicitly, avoiding recursive qualified bindings.
collectionListMapBody :: SExpr
collectionListMapBody = (SLetRec [("$collectionMap", CheckRecursive (SAnnotation [] (forallType "a" (forallType "b" (SArrow (SArrow (STVar "a") (STVar "b")) (SArrow (SCon "[]" [STVar "a"]) (SCon "[]" [STVar "b"])))))), SLam "$f" Nothing (SLam "$xs" Nothing (SCase (SVar "$xs") [SAlternative (SConstructorPattern "[]" []) (SConstructor "[]"), SAlternative (SConstructorPattern ":" [Just "$x", Just "$xt"]) (SApp (SApp (SConstructor ":") (SApp (SVar "$f") (SVar "$x"))) (SApp (SApp (SVar "$collectionMap") (SVar "$f")) (SVar "$xt")))])))] (SVar "$collectionMap"))

collectionListBindBody :: SExpr
collectionListBindBody = (SLetRec [("$collectionAppend", CheckRecursive (SAnnotation [] (forallType "a" (SArrow (SCon "[]" [STVar "a"]) (SArrow (SCon "[]" [STVar "a"]) (SCon "[]" [STVar "a"]))))), SLam "$xs" Nothing (SLam "$ys" Nothing (SCase (SVar "$xs") [SAlternative (SConstructorPattern "[]" []) (SVar "$ys"), SAlternative (SConstructorPattern ":" [Just "$x", Just "$xt"]) (SApp (SApp (SConstructor ":") (SVar "$x")) (SApp (SApp (SVar "$collectionAppend") (SVar "$xt")) (SVar "$ys")))]))), ("$collectionBind", CheckRecursive (SAnnotation [] (forallType "a" (forallType "b" (SArrow (SCon "[]" [STVar "a"]) (SArrow (SArrow (STVar "a") (SCon "[]" [STVar "b"])) (SCon "[]" [STVar "b"])))))), SLam "$xs" Nothing (SLam "$f" Nothing (SCase (SVar "$xs") [SAlternative (SConstructorPattern "[]" []) (SConstructor "[]"), SAlternative (SConstructorPattern ":" [Just "$x", Just "$xt"]) (SApp (SApp (SVar "$collectionAppend") (SApp (SVar "$f") (SVar "$x"))) (SApp (SApp (SVar "$collectionBind") (SVar "$xt")) (SVar "$f")))])))] (SVar "$collectionBind"))

collectionListEqualityBody :: SExpr
collectionListEqualityBody = (SLetRec [("$collectionEq", CheckRecursive (SAnnotation [] (forallType "a" (SArrow (SArrow (STVar "a") (SArrow (STVar "a") (SCon "Bool" []))) (SArrow (SCon "[]" [STVar "a"]) (SArrow (SCon "[]" [STVar "a"]) (SCon "Bool" [])))))), SLam "$eq" Nothing (SLam "$xs" Nothing (SLam "$ys" Nothing (SCase (SVar "$xs") [SAlternative (SConstructorPattern "[]" []) (SCase (SVar "$ys") [SAlternative (SConstructorPattern "[]" []) (SBoolLit True), SAlternative (SConstructorPattern ":" [Just "$y", Just "$yt"]) (SBoolLit False)]), SAlternative (SConstructorPattern ":" [Just "$x", Just "$xt"]) (SCase (SVar "$ys") [SAlternative (SConstructorPattern "[]" []) (SBoolLit False), SAlternative (SConstructorPattern ":" [Just "$y", Just "$yt"]) (SApp (SApp (SApp (SPrimitive PIfThenElse) (SApp (SApp (SVar "$eq") (SVar "$x")) (SVar "$y"))) (SApp (SApp (SApp (SVar "$collectionEq") (SVar "$eq")) (SVar "$xt")) (SVar "$yt"))) (SBoolLit False))])]))))] (SVar "$collectionEq"))

collectionListMap :: SExpr
collectionListMap = SVar "$MLF.Primitive.$collectionMap"

collectionListBind :: SExpr
collectionListBind = SVar "$MLF.Primitive.$collectionBind"

collectionListEquality :: SExpr
collectionListEquality = SApp (SVar "$MLF.Primitive.$collectionEq") (SVar "$MLF.Primitive.==")

collectionListCompare :: SExpr
collectionListCompare =
  SLam
    "$a"
    Nothing
    ( SLam
        "$b"
        Nothing
        ( SLet
            "$c"
            (SVar "$MLF.Primitive.compare")
            ( SLetRec
                [ ( "$g",
                    InferRecursive,
                    SLam
                      "$x"
                      Nothing
                      ( SLam
                          "$y"
                          Nothing
                          ( SCase
                              (SVar "$x")
                              [ SAlternative
                                  (SConstructorPattern "[]" [])
                                  ( SCase
                                      (SVar "$y")
                                      [SAlternative (SConstructorPattern "[]" []) pEQ, SAlternative (SDefaultPattern Nothing) pLT]
                                  ),
                                SAlternative
                                  (SConstructorPattern ":" [Just "$h", Just "$t"])
                                  ( SCase
                                      (SVar "$y")
                                      [ SAlternative (SConstructorPattern "[]" []) pGT,
                                        SAlternative
                                          (SConstructorPattern ":" [Just "$u", Just "$v"])
                                          ( SCase
                                              (SApp (SApp (SVar "$c") (SVar "$h")) (SVar "$u"))
                                              [SAlternative patEQ (SApp (SApp (SVar "$g") (SVar "$t")) (SVar "$v")), SAlternative (SDefaultPattern (Just "$o")) (SVar "$o")]
                                          )
                                      ]
                                  )
                              ]
                          )
                      )
                  )
                ]
                (SApp (SApp (SVar "$g") (SVar "$a")) (SVar "$b"))
            )
        )
    )

collectionUnitEquality :: SExpr
collectionUnitEquality = (SLam "$a" Nothing (SLam "$b" Nothing (SCase (SVar "$a") [SAlternative (SConstructorPattern "()" []) (SCase (SVar "$b") [SAlternative (SConstructorPattern "()" []) (SBoolLit True)])])))

collectionTupleInstance :: String -> [String] -> SInstanceDecl
collectionTupleInstance name variables =
  SInstanceDecl
    (L.map (\n -> (n, Star)) variables)
    (L.map (\n -> SPredicate "Eq" [STVar n]) variables)
    "Eq"
    [SCon name (L.map STVar variables)]
    [("==", collectionTupleEquality name variables)]

collectionTupleEquality :: String -> [String] -> SExpr
collectionTupleEquality name variables =
  SLam
    "$left"
    Nothing
    ( SLam
        "$right"
        Nothing
        ( SCase
            (SVar "$left")
            [ SAlternative
                (SConstructorPattern name (L.map (\n -> Just ("$x" ++ n)) variables))
                ( SCase
                    (SVar "$right")
                    [ SAlternative
                        (SConstructorPattern name (L.map (\n -> Just ("$y" ++ n)) variables))
                        ( L.foldr
                            ( \n -> \rest ->
                                SApp
                                  ( SApp
                                      ( SApp
                                          (SPrimitive PIfThenElse)
                                          (SApp (SApp (SVar "$MLF.Primitive.==") (SVar ("$x" ++ n))) (SVar ("$y" ++ n)))
                                      )
                                      rest
                                  )
                                  (SBoolLit False)
                            )
                            (SBoolLit True)
                            variables
                        )
                    ]
                )
            ]
        )
    )

collectionTupleOrdInstance :: String -> [String] -> SInstanceDecl
collectionTupleOrdInstance name variables =
  SInstanceDecl
    (L.map (\n -> (n, Star)) variables)
    (L.map (\n -> SPredicate "Ord" [STVar n]) variables)
    "Ord"
    [SCon name (L.map STVar variables)]
    [("compare", collectionTupleCompare name variables)]

collectionTupleCompare :: String -> [String] -> SExpr
collectionTupleCompare name variables =
  let compareVars vars =
        case vars of
          [] -> pEQ
          [n] -> SApp (SApp (SVar "$MLF.Primitive.compare") (SVar ("$x" ++ n))) (SVar ("$y" ++ n))
          n : rest ->
            SCase
              (SApp (SApp (SVar "$MLF.Primitive.compare") (SVar ("$x" ++ n))) (SVar ("$y" ++ n)))
              [SAlternative patEQ (compareVars rest), SAlternative (SDefaultPattern (Just "$o")) (SVar "$o")]
   in SLam
        "$l"
        Nothing
        ( SLam
            "$r"
            Nothing
            ( SCase
                (SVar "$l")
                [ SAlternative
                    (SConstructorPattern name (L.map (\n -> Just ("$x" ++ n)) variables))
                    ( SCase
                        (SVar "$r")
                        [ SAlternative
                            (SConstructorPattern name (L.map (\n -> Just ("$y" ++ n)) variables))
                            (compareVars variables)
                        ]
                    )
                ]
            )
        )

collectionTupleShowInstance :: String -> [String] -> SInstanceDecl
collectionTupleShowInstance name variables =
  SInstanceDecl
    (L.map (\n -> (n, Star)) variables)
    (L.map (\n -> SPredicate "Show" [STVar n]) variables)
    "Show"
    [SCon name (L.map STVar variables)]
    [("showsPrec", collectionTupleShow name variables)]

collectionTupleShow :: String -> [String] -> SExpr
collectionTupleShow name variables =
  let showVars vars =
        case vars of
          [] -> consChar 41 (SVar "$s")
          [n] -> SApp (SApp (SApp (SVar "$MLF.Primitive.showsPrec") (SIntLit 0)) (SVar ("$x" ++ n))) (consChar 41 (SVar "$s"))
          n : rest ->
            SApp
              (SApp (SApp (SVar "$MLF.Primitive.showsPrec") (SIntLit 0)) (SVar ("$x" ++ n)))
              (consChar 44 (showVars rest))
   in SLam
        "$d"
        Nothing
        ( SLam
            "$t"
            Nothing
            ( SLam
                "$s"
                Nothing
                ( SCase
                    (SVar "$t")
                    [ SAlternative
                        (SConstructorPattern name (L.map (\n -> Just ("$x" ++ n)) variables))
                        (consChar 40 (showVars variables))
                    ]
                )
            )
        )

collectionTupleInstances :: [SInstanceDecl]
collectionTupleInstances =
  L.append
    ( L.map
        ( \arity ->
            collectionTupleInstance
              ("(" ++ L.concatStrings (L.replicate (arity - 1) ",") ++ ")")
              (L.map (\i -> "a" ++ showInt i) (L.range 1 arity))
        )
        (L.range 2 15)
    )
    ( L.concatMap
        ( \arity ->
            let name = "(" ++ L.concatStrings (L.replicate (arity - 1) ",") ++ ")"
                vars = L.map (\i -> "a" ++ showInt i) (L.range 1 arity)
             in [collectionTupleOrdInstance name vars, collectionTupleShowInstance name vars]
        )
        (L.range 2 2)
    )

-- Base's partially-applied tuple Functor instances exist only at arities 2..7.
-- Prefix fields need no class constraints and remain lazy; the outer tuple is strict.
collectionTupleFunctorInstance :: Int -> SInstanceDecl
collectionTupleFunctorInstance arity =
  let name = "(" ++ L.concatStrings (L.replicate (arity - 1) ",") ++ ")"
   in let variables = L.map (\i -> "a" ++ showInt i) (L.range 1 (arity - 1))
       in SInstanceDecl
            (L.map (\n -> (n, Star)) variables)
            []
            "Functor"
            [SCon name (L.map STVar variables)]
            [ ( "fmap",
                SLam
                  "$function"
                  Nothing
                  ( SLam
                      "$tuple"
                      Nothing
                      ( SCase
                          (SVar "$tuple")
                          [ SAlternative
                              ( SConstructorPattern
                                  name
                                  (L.append (L.map (\n -> Just ("$" ++ n)) variables) [Just "$last"])
                              )
                              ( L.foldl
                                  SApp
                                  (SConstructor name)
                                  ( L.append
                                      (L.map (\n -> SVar ("$" ++ n)) variables)
                                      [SApp (SVar "$function") (SVar "$last")]
                                  )
                              )
                          ]
                      )
                  )
              )
            ]

collectionTupleFunctorInstances :: [SInstanceDecl]
collectionTupleFunctorInstances = L.map collectionTupleFunctorInstance (L.range 2 7)

canonicalCollectionInstances :: [SInstanceDecl]
canonicalCollectionInstances =
  L.append
    [SInstanceDecl [("a", Star)] [SPredicate "Eq" [STVar "a"]] "Eq" [SCon "[]" [STVar "a"]] [("==", collectionListEquality)], SInstanceDecl [("a", Star)] [SPredicate "Ord" [STVar "a"]] "Ord" [SCon "[]" [STVar "a"]] [("compare", collectionListCompare)], SInstanceDecl [("a", Star)] [SPredicate "Show" [STVar "a"]] "Show" [SCon "[]" [STVar "a"]] [("showsPrec", SLam "$d" Nothing (SVar "$MLF.Primitive.showList"))]]
    ( L.append
        collectionTupleInstances
        ( L.append
            collectionTupleFunctorInstances
            [SInstanceDecl [] [] "Functor" [SCon "[]" []] [("fmap", collectionListMap)], SInstanceDecl [] [] "Applicative" [SCon "[]" []] [("pure", SLam "$x" Nothing (SApp (SApp (SConstructor ":") (SVar "$x")) (SConstructor "[]"))), ("<*>", SLam "$fs" Nothing (SLam "$xs" Nothing (SApp (SApp collectionListBind (SVar "$fs")) (SLam "$f" Nothing (SApp (SApp collectionListMap (SVar "$f")) (SVar "$xs"))))))], SInstanceDecl [] [] "Monad" [SCon "[]" []] [(">>=", collectionListBind)], SInstanceDecl [] [] "MonadFail" [SCon "[]" []] [("fail", SLam "$ignored" Nothing (SConstructor "[]"))]]
        )
    )
