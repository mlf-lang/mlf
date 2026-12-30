-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.ArtifactStructure where

import qualified Bootstrap.Bitstream as W
import qualified Bootstrap.IndexVec as V
import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.IntSet as IS
import qualified Bootstrap.Map as M
import qualified Bootstrap.Module as Modules
import qualified Bootstrap.Separate as Separate
import qualified Bootstrap.Std as S
import qualified Bootstrap.Surface as Surface
import Bootstrap.Types
import qualified Bootstrap.X.Syntax as X
import MLF.Primitive

-- Closed, versioned structural schema over the shared binary symbol/node DAG.
-- Tags are explicit ABI numbers, never constructor ordinals. All lists retain
-- order and multiplicity. Names retain both identity and spelling hint; no
-- binder normalization, pretty-printer, parser or proof deserialization occurs.
-- Decode is raw syntax only. The integration admission boundary MUST perform
-- Checked.check and the existing Separate/query/source validation in its scope.
-- A shared structural node is data, not evidence checked in another binder.
-- Wire framing, canonical UTF-8, backwards references and resource limits are
-- enforced by Bitstream.decode/decodeGraph before typed shape decoding.

malformed :: forall a. String -> Either String a
malformed name = Left ("malformed binary artifact " ++ name)

toInt :: Int -> W.Value
toInt value = W.VInt value

fromInt :: W.Value -> Either String Int
fromInt value = case value of
  W.VInt number -> Right number
  _ -> malformed "Int"

toText :: String -> W.Value
toText value = W.VText value

fromText :: W.Value -> Either String String
fromText value = case value of
  W.VText text -> Right text
  _ -> malformed "String"

-- Float64 is encoded by its exact IEEE-754 bits, including NaN payloads and -0.
toDouble :: Double -> W.Value
toDouble value = W.VBits (doubleToBits value)

fromDouble :: W.Value -> Either String Double
fromDouble value = case value of
  W.VBits bits -> Right (doubleFromBits bits)
  _ -> malformed "Float64"

toBool :: Bool -> W.Value
toBool value = if value then W.VNode 7 [] else W.VNode 6 []

fromBool :: W.Value -> Either String Bool
fromBool value = case value of
  W.VNode tag [] ->
    if tag == 6
      then Right False
      else if tag == 7 then Right True else malformed "Bool tag"
  _ -> malformed "Bool"

toList :: forall a. (a -> W.Value) -> [a] -> W.Value
toList encode values = W.VNode 1 (S.map encode values)

fromList :: forall a. (W.Value -> Either String a) -> W.Value -> Either String [a]
fromList decode value = case value of
  W.VNode tag fields ->
    if tag == 1
      then fromListAt decode fields [] (W.maxEdges W.defaultLimits)
      else malformed "list tag"
  _ -> malformed "list"

fromListAt ::
  forall a.
  (W.Value -> Either String a) ->
  [W.Value] ->
  [a] ->
  Int ->
  Either String [a]
fromListAt decode values acc remaining = case values of
  [] -> Right (S.reverse acc)
  value : rest ->
    if remaining <= 0
      then Left "binary typed list count limit exceeded"
      else do
        result <- decode value
        fromListAt decode rest (result : acc) (remaining - 1)

toMaybe :: forall a. (a -> W.Value) -> Maybe a -> W.Value
toMaybe encode value = case value of
  Nothing -> W.VNode 4 []
  Just item -> W.VNode 5 [encode item]

fromMaybe :: forall a. (W.Value -> Either String a) -> W.Value -> Either String (Maybe a)
fromMaybe decode value = case value of
  W.VNode tag fields ->
    if tag == 4
      then case fields of
        [] -> Right Nothing
        _ -> malformed "Nothing arity"
      else
        if tag == 5
          then case fields of
            [item] -> S.mapEither Just (decode item)
            _ -> malformed "Just arity"
          else malformed "Maybe tag"
  _ -> malformed "Maybe"

toPair :: forall a b. (a -> W.Value) -> (b -> W.Value) -> (a, b) -> W.Value
toPair encodeA encodeB (a, b) = W.VNode 2 [encodeA a, encodeB b]

fromPair ::
  forall a b.
  (W.Value -> Either String a) ->
  (W.Value -> Either String b) ->
  W.Value ->
  Either String (a, b)
fromPair decodeA decodeB value = case value of
  W.VNode tag [a, b] ->
    if tag == 2
      then do
        resultA <- decodeA a
        resultB <- decodeB b
        Right (resultA, resultB)
      else malformed "pair tag"
  _ -> malformed "pair"

toTriple ::
  forall a b c.
  (a -> W.Value) ->
  (b -> W.Value) ->
  (c -> W.Value) ->
  (a, b, c) ->
  W.Value
toTriple encodeA encodeB encodeC (a, b, c) =
  W.VNode 3 [encodeA a, encodeB b, encodeC c]

fromTriple ::
  forall a b c.
  (W.Value -> Either String a) ->
  (W.Value -> Either String b) ->
  (W.Value -> Either String c) ->
  W.Value ->
  Either String (a, b, c)
fromTriple decodeA decodeB decodeC value = case value of
  W.VNode tag [a, b, c] ->
    if tag == 3
      then do
        resultA <- decodeA a
        resultB <- decodeB b
        resultC <- decodeC c
        Right (resultA, resultB, resultC)
      else malformed "triple tag"
  _ -> malformed "triple"

-- Neutral model avoids a dependency cycle with Bootstrap.CrateArtifact.
data CrateInterfaceFields
  = CrateInterfaceFields String [(String, String, String)] [String] [(String, [Modules.Entity])] [(String, [String])] [DataDecl] [SClassDecl] [(String, SInstanceDecl)] [DataDecl] [(String, XType)] String String [(String, Bool)] Modules.FrontendMetadata

-- Neutral model avoids a dependency cycle with Bootstrap.CrateArtifact.
-- Reserved mode bit: the wire codec can report either value; only False is admissible.
data CrateObjectFields
  = CrateObjectFields Bool CrateInterfaceFields [Separate.UnitObject]

toKind :: Kind -> W.Value
toKind value = case value of
  Star -> W.VNode 10 []
  KArrow x0 x1 -> W.VNode 11 [toKind x0, toKind x1]

fromKind :: W.Value -> Either String Kind
fromKind value = S.bindEither (decodeValue ShapeKind value) expectKind

toFlag :: Flag -> W.Value
toFlag value = case value of
  Flexible -> W.VNode 12 []
  Rigid -> W.VNode 13 []

fromFlag :: W.Value -> Either String Flag
fromFlag value = S.bindEither (decodeValue ShapeFlag value) expectFlag

toField :: Field -> W.Value
toField value = case value of
  Parameter x0 -> W.VNode 20 [toText x0]
  Function x0 x1 -> W.VNode 21 [toField x0, toField x1]
  Applied x0 x1 -> W.VNode 22 [toText x0, (toList toField) x1]
  Application x0 x1 -> W.VNode 23 [toField x0, toField x1]
  Quantified x0 x1 x2 -> W.VNode 24 [toText x0, toKind x1, toField x2]

fromField :: W.Value -> Either String Field
fromField value = S.bindEither (decodeValue ShapeField value) expectField

toConstructorDecl :: ConstructorDecl -> W.Value
toConstructorDecl value = case value of
  ConstructorDecl x0 x1 -> W.VNode 25 [toText x0, (toList toField) x1]

fromConstructorDecl :: W.Value -> Either String ConstructorDecl
fromConstructorDecl value = S.bindEither (decodeValue ShapeConstructorDecl value) expectConstructorDecl

toDataDecl :: DataDecl -> W.Value
toDataDecl value = case value of
  DataDecl x0 x1 x2 -> W.VNode 26 [toText x0, (toList toText) x1, (toList toConstructorDecl) x2]
  DataDeclK x0 x1 x2 -> W.VNode 27 [toText x0, (toList (toPair toText toKind)) x1, (toList toConstructorDecl) x2]

fromDataDecl :: W.Value -> Either String DataDecl
fromDataDecl value = S.bindEither (decodeValue ShapeDataDecl value) expectDataDecl

toXTyVar :: XTyVar -> W.Value
toXTyVar value = case value of
  XTyVar x0 -> W.VNode 30 [toInt x0]

fromXTyVar :: W.Value -> Either String XTyVar
fromXTyVar value = S.bindEither (decodeValue ShapeXTyVar value) expectXTyVar

toXName :: XName -> W.Value
toXName value = case value of
  XName x0 x1 -> W.VNode 31 [toInt x0, toText x1]

fromXName :: W.Value -> Either String XName
fromXName value = S.bindEither (decodeValue ShapeXName value) expectXName

toXType :: XType -> W.Value
toXType value = case value of
  XVar x0 -> W.VNode 40 [toXTyVar x0]
  XBot -> W.VNode 41 []
  XBotKind x0 -> W.VNode 42 [toKind x0]
  XArrow x0 x1 -> W.VNode 43 [toXType x0, toXType x1]
  XCon x0 x1 -> W.VNode 44 [toText x0, (toList toXType) x1]
  XApply x0 x1 -> W.VNode 45 [toXType x0, toXType x1]
  XForall x0 x1 x2 -> W.VNode 46 [toXTyVar x0, toXType x1, toXType x2]

fromXType :: W.Value -> Either String XType
fromXType value = S.bindEither (decodeValue ShapeXType value) expectXType

-- Open interfaces can store a run of independent argument binders and
-- bounded results as a flat array. Reference digests still use toXType.
toStoredXType ty =
  let same (XTyVar a) (XTyVar b) = a == b
      collect current reversed = case current of
        XForall a XBot (XForall r following (XArrow (XVar input) (XVar result))) ->
          if same a input && same r result
            then collect following (r : a : reversed)
            else (reversed, current)
        _ -> (reversed, current)
   in case collect ty [] of
        (rows@(_ : _ : _ : _), tail) ->
          let ids = S.map (\(XTyVar id) -> id) (S.reverse rows)
           in case packedIntegers ids of
                Just column -> W.VNode 99 [toText column, toXType tail]
                Nothing -> W.VNode 96 [toList toInt ids, toXType tail]
        _ -> toXType ty

-- Retain the work charge for each identity through its decimal bytes.
-- Keep short and unusually large columns on the ordinary list path.
packedColumn encode values =
  let size = S.length values
   in if size < 16 || size > 4096
        then Nothing
        else
          let text = Separate.pack (S.map encode values)
           in if stringUtf8Length text <= 65536 then Just text else Nothing

packedIntegers = packedColumn showInt

decodeColumn text = do
  S.ensure (stringUtf8Length text <= 65536) "packed syntax column byte limit exceeded"
  values <- Separate.unpack text
  S.ensure (S.length values <= 4096) "packed syntax column item limit exceeded"
  Right values

decodeIntegerColumn text =
  let decimal field =
        let size = stringLength field
            start = if size > 0 && stringCodeAt field 0 == 45 then 1 else 0
         in if size <= start || size > 20 || Separate.digitEnd field start /= size
              then malformed "packed syntax integer"
              else
                let n = readInt field
                 in if eqString field (showInt n)
                      then Right n
                      else malformed "packed syntax integer"
   in do
        values <- decodeColumn text
        S.mapM decimal values

toXComputation :: XComputation -> W.Value
toXComputation value = case value of
  XRefl -> W.VNode 50 []
  XBottom x0 -> W.VNode 51 [toXType x0]
  XHyp x0 -> W.VNode 52 [toXTyVar x0]
  XInner x0 -> W.VNode 53 [toXComputation x0]
  XOuter x0 x1 -> W.VNode 54 [toXTyVar x0, toXComputation x1]
  XElim -> W.VNode 55 []
  XIntro x0 -> W.VNode 56 [toXTyVar x0]
  XIntroKind x0 x1 -> W.VNode 57 [toXTyVar x0, toKind x1]
  XThen x0 x1 -> W.VNode 58 [toXComputation x0, toXComputation x1]

fromXComputation :: W.Value -> Either String XComputation
fromXComputation value = S.bindEither (decodeValue ShapeXComputation value) expectXComputation

-- Matches the generated XVarTerm/name and unapplied XPrimitive/code/list
-- encodings below. Writers still compare each tagged value before reuse.
termAtomShapes = W.WithProofCompositions (W.WithGroundProofTags (W.NamedAtomShapes 70 31 81 32 1 82) 58 53 51 44 55)

toXTerm :: XTerm -> W.Value
toXTerm value = case value of
  XVarTerm x0 -> W.VNode 70 [toXName x0]
  XAbs x0 x1 x2 -> W.VNode 71 [toXName x0, toXType x1, toXTerm x2]
  XApp x0 x1 -> W.VNode 72 [toXTerm x0, toXTerm x1]
  XTypeAbs x0 x1 x2 -> W.VNode 73 [toXTyVar x0, toXType x1, toXTerm x2]
  XTypeApp x0 x1 -> W.VNode 74 [toXTerm x0, toXComputation x1]
  XLet x0 x1 x2 -> W.VNode 75 [toXName x0, toXTerm x1, toXTerm x2]
  XLetRec x0 x1 -> W.VNode 76 [(toList (toTriple toXName toXType toXTerm)) x0, toXTerm x1]
  XIntTerm x0 -> W.VNode 77 [toInt x0]
  XDoubleTerm x0 -> W.VNode 78 [toDouble x0]
  XBoolTerm x0 -> W.VNode 79 [toBool x0]
  XStringTerm x0 -> W.VNode 80 [toText x0]
  XPrimitive x0 x1 -> W.VNode 81 [toPrimitive x0, (toList toXType) x1]
  XConstructor x0 x1 -> W.VNode 82 [toText x0, (toList toXType) x1]
  XCase x0 x1 x2 -> W.VNode 83 [toXTerm x0, toXType x1, (toList toXAlternative) x2]
  XWithData x0 x1 -> W.VNode 84 [(toList toDataDecl) x0, toXTerm x1]
  XProjection rows selected -> case projectionColumns rows of
    Just (hints, ids) -> case (packedColumn S.id hints, packedIntegers ids) of
      (Just labels, Just integers) -> W.VNode 98 [toText labels, toText integers, toXName selected]
      _ -> W.VNode 97 [toList toText hints, toList toInt ids, toXName selected]
    Nothing -> W.VNode 94 [toList (toTriple toXName toXTyVar (toMaybe toXTyVar)) rows, toXName selected]
  XInstantiationSpine head rows -> case instantiationColumns rows of
    Just fields -> W.VNode 93 (toXName head : fields)
    Nothing -> W.VNode 95 [toXName head, toList (toTriple toText toBool toXTerm) rows]

fromXTerm :: W.Value -> Either String XTerm
fromXTerm value = S.bindEither (decodeValue ShapeXTerm value) expectXTerm

-- An operand may share a small applicative head and supply its own final
-- integer argument. Intern the heads once, preserving the original order.
equalPackedHead :: Int -> XTerm -> XTerm -> Bool
equalPackedHead depth a b =
  if depth == 0
    then False
    else case (a, b) of
      (XVarTerm (XName i x), XVarTerm (XName j y)) -> i == j && eqString x y
      (XPrimitive p [], XPrimitive q []) -> primitiveCode p == primitiveCode q
      (XConstructor p [], XConstructor q []) -> eqString p q
      (XIntTerm i, XIntTerm j) -> i == j
      (XApp f x, XApp g y) -> equalPackedHead (depth - 1) f g && equalPackedHead (depth - 1) x y
      _ -> False

instantiationColumns rows =
  let collect pending heads count tags controls literals = case pending of
        [] -> do
          types <- packedColumn S.id (S.reverse tags)
          indices <- packedIntegers (S.reverse controls)
          let arguments = Separate.pack (S.map showInt (S.reverse literals))
          if stringUtf8Length arguments <= 65536
            then
              Just [toList (\(_, term) -> toXTerm term) (S.reverse heads), toText types, toText indices, toText arguments]
            else Nothing
        (tag, result, arg) : rest ->
          let parts = case arg of XApp fn (XIntTerm n) -> (fn, Just n); _ -> (arg, Nothing)
              head = S.fst parts
              literal = S.snd parts
              emit index known next =
                let base = 4 * index + (if result then 2 else 0)
                 in case literal of
                      Nothing -> collect rest known next (tag : tags) (base : controls) literals
                      Just n -> collect rest known next (tag : tags) ((base + 1) : controls) (n : literals)
           in case S.find (\(_, term) -> equalPackedHead 4 head term) heads of
                Just (index, _) -> emit index heads count
                Nothing ->
                  if count < 16 && equalPackedHead 4 head head
                    then
                      emit count ((count, head) : heads) (count + 1)
                    else Nothing
   in if S.length rows > 4096 then Nothing else collect rows [] 0 [] [] []

instantiationFromColumns heads types indices arguments =
  let terms = V.fromList heads
      invalid = malformed "packed instantiation columns"
      collect tags controls literals reversed = case (tags, controls) of
        ([], []) -> if S.null literals then Right (S.reverse reversed) else invalid
        (tag : more, code : following) ->
          let index = quotInt code 4; flags = remInt code 4
           in if code < 0 || index >= V.count terms
                then invalid
                else
                  let head = V.at terms (V.fromInt index)
                      append arg tail = collect more following tail ((tag, flags >= 2, arg) : reversed)
                   in if remInt flags 2 == 0
                        then append head literals
                        else case literals of
                          n : tail -> append (XApp head (XIntTerm n)) tail
                          _ -> invalid
        _ -> invalid
   in if S.length heads > 16 || S.not (S.all (\term -> equalPackedHead 4 term term) heads)
        then invalid
        else collect types indices arguments []

projectionColumns rows = case rows of
  [(XName name hint, XTyVar a, Nothing)] -> Just ([hint], [name, a])
  (XName name hint, XTyVar a, Just (XTyVar r)) : rest ->
    S.mapOptional
      (\(hints, ids) -> (hint : hints, name : a : r : ids))
      (projectionColumns rest)
  _ -> Nothing

projectionFromColumns hints ids =
  let collect names remaining reversed = case (names, remaining) of
        ([hint], [name, a]) -> Right (S.reverse ((XName name hint, XTyVar a, Nothing) : reversed))
        (hint : more@(_ : _), name : a : r : next) ->
          collect more next ((XName name hint, XTyVar a, Just (XTyVar r)) : reversed)
        _ -> malformed "packed projection columns"
   in collect hints ids []

toXPattern :: XPattern -> W.Value
toXPattern value = case value of
  XConstructorPattern x0 x1 -> W.VNode 90 [toText x0, (toList (toMaybe toXName)) x1]
  XDefaultPattern x0 -> W.VNode 91 [(toMaybe toXName) x0]

fromXPattern :: W.Value -> Either String XPattern
fromXPattern value = S.bindEither (decodeValue ShapeXPattern value) expectXPattern

toXAlternative :: XAlternative -> W.Value
toXAlternative value = case value of
  XAlternative x0 x1 -> W.VNode 92 [toXPattern x0, toXTerm x1]

fromXAlternative :: W.Value -> Either String XAlternative
fromXAlternative value = S.bindEither (decodeValue ShapeXAlternative value) expectXAlternative

toSType :: SType -> W.Value
toSType value = case value of
  STVar x0 -> W.VNode 100 [toText x0]
  SBottom -> W.VNode 101 []
  SBottomKind x0 -> W.VNode 102 [toKind x0]
  SArrow x0 x1 -> W.VNode 103 [toSType x0, toSType x1]
  SCon x0 x1 -> W.VNode 104 [toText x0, (toList toSType) x1]
  STypeApp x0 x1 -> W.VNode 105 [toSType x0, toSType x1]
  SForall x0 x1 x2 x3 -> W.VNode 106 [toFlag x0, toText x1, toSType x2, toSType x3]
  SQualified x0 x1 -> W.VNode 107 [(toList toSPredicate) x0, toSType x1]

fromSType :: W.Value -> Either String SType
fromSType value = S.bindEither (decodeValue ShapeSType value) expectSType

toSAnnotation :: SAnnotation -> W.Value
toSAnnotation value = case value of
  SAnnotation x0 x1 -> W.VNode 110 [(toList toText) x0, toSType x1]

fromSAnnotation :: W.Value -> Either String SAnnotation
fromSAnnotation value = S.bindEither (decodeValue ShapeSAnnotation value) expectSAnnotation

toRecursiveMode :: RecursiveMode -> W.Value
toRecursiveMode value = case value of
  InferRecursive -> W.VNode 111 []
  CheckRecursive x0 -> W.VNode 112 [toSAnnotation x0]

fromRecursiveMode :: W.Value -> Either String RecursiveMode
fromRecursiveMode value = S.bindEither (decodeValue ShapeRecursiveMode value) expectRecursiveMode

toSourceSpan :: SourceSpan -> W.Value
toSourceSpan value = case value of
  SourceSpan x0 x1 x2 x3 x4 x5 x6 -> W.VNode 113 [toText x0, toText x1, toText x2, toInt x3, toInt x4, toInt x5, toInt x6]

fromSourceSpan :: W.Value -> Either String SourceSpan
fromSourceSpan value = S.bindEither (decodeValue ShapeSourceSpan value) expectSourceSpan

toSourceString :: SourceString -> W.Value
toSourceString value = case value of
  ScalarString x0 -> W.VNode 114 [toText x0]
  CharString x0 -> W.VNode 115 [(toList toInt) x0]

fromSourceString :: W.Value -> Either String SourceString
fromSourceString value = S.bindEither (decodeValue ShapeSourceString value) expectSourceString

toEvidenceRole :: EvidenceRole -> W.Value
toEvidenceRole value = case value of
  GivenEvidence -> W.VNode 116 []
  SuperclassEvidence -> W.VNode 117 []
  InstanceEvidence -> W.VNode 118 []

fromEvidenceRole :: W.Value -> Either String EvidenceRole
fromEvidenceRole value = S.bindEither (decodeValue ShapeEvidenceRole value) expectEvidenceRole

toBinder :: Binder -> W.Value
toBinder value = case value of
  Binder x0 x1 -> W.VNode 250 [toInt (V.toInt x0), toText x1]

fromBinder :: W.Value -> Either String Binder
fromBinder value = S.bindEither (decodeValue ShapeBinder value) expectBinder

toTermRef :: TermRef -> W.Value
toTermRef value = case value of
  LexicalRef x0 -> W.VNode 251 [toText x0]
  LocalRef x0 -> W.VNode 252 [toBinder x0]
  DeclRef x0 x1 -> W.VNode 253 [toInt (V.toInt x0), toText x1]

fromTermRef :: W.Value -> Either String TermRef
fromTermRef value = S.bindEither (decodeValue ShapeTermRef value) expectTermRef

toScopeOwner :: ScopeOwner -> W.Value
toScopeOwner value = case value of
  ModuleScope x0 -> W.VNode 254 [toInt (V.toInt x0)]
  InstanceScope x0 -> W.VNode 255 [toInt (V.toInt x0)]
  GlobalScope -> W.VNode 256 []

fromScopeOwner :: W.Value -> Either String ScopeOwner
fromScopeOwner value = S.bindEither (decodeValue ShapeScopeOwner value) expectScopeOwner

toCandidateEnvironment :: CandidateEnvironment -> W.Value
toCandidateEnvironment value = case value of
  CandidateEnvironment x0 x1 -> W.VNode 257 [toScopeOwner x0, (toList (toPair toEvidenceRole toTermRef)) x1]

fromCandidateEnvironment :: W.Value -> Either String CandidateEnvironment
fromCandidateEnvironment value = S.bindEither (decodeValue ShapeCandidateEnvironment value) expectCandidateEnvironment

toSExpr :: SExpr -> W.Value
toSExpr value = case value of
  SVar x0 -> W.VNode 120 [toText x0]
  SConstructor x0 -> W.VNode 121 [toText x0]
  SLam x0 x1 x2 -> W.VNode 122 [toText x0, (toMaybe toSAnnotation) x1, toSExpr x2]
  SApp x0 x1 -> W.VNode 123 [toSExpr x0, toSExpr x1]
  SLet x0 x1 x2 -> W.VNode 124 [toText x0, toSExpr x1, toSExpr x2]
  SAnn x0 x1 -> W.VNode 125 [toSExpr x0, toSAnnotation x1]
  SSignature x0 x1 -> W.VNode 126 [toSExpr x0, toSAnnotation x1]
  SIntLit x0 -> W.VNode 127 [toInt x0]
  SDoubleLit x0 -> W.VNode 128 [toDouble x0]
  SBoolLit x0 -> W.VNode 129 [toBool x0]
  SStringLit x0 -> W.VNode 130 [toText x0]
  SPrimitive x0 -> W.VNode 131 [toPrimitive x0]
  SCase x0 x1 -> W.VNode 132 [toSExpr x0, (toList toSAlternative) x1]
  SDo x0 x1 -> W.VNode 133 [(toList toSStatement) x0, toSExpr x1]
  SEquations x0 -> W.VNode 134 [(toList (toPair (toList toSPattern) toSExpr)) x0]
  SLetRec x0 x1 -> W.VNode 135 [(toList (toTriple toText toRecursiveMode toSExpr)) x0, toSExpr x1]
  SWanted x0 x1 -> W.VNode 136 [toText x0, (toList (toPair toEvidenceRole toText)) x1]
  SChecked x0 x1 -> W.VNode 137 [toSType x0, toSExpr x1]
  SSourceDefinition x0 -> W.VNode 138 [toSExpr x0]
  SCallSite x0 x1 x2 -> W.VNode 139 [toText x0, toSourceSpan x1, toSExpr x2]
  SSharedBind x0 x1 x2 x3 x4 -> W.VNode 140 [toSPattern x0, toSExpr x1, toSExpr x2, toSExpr x3, toSExpr x4]
  SInfixChain x0 x1 -> W.VNode 141 [toSExpr x0, (toList (toPair toSInfixItem toSExpr)) x1]
  SLeftSection x0 x1 -> W.VNode 142 [toSExpr x0, toSInfixItem x1]
  SRightSection x0 x1 -> W.VNode 143 [toSInfixItem x0, toSExpr x1]
  SUnaryNeg x0 -> W.VNode 144 [toSExpr x0]
  SRecordConstruct x0 x1 -> W.VNode 145 [toText x0, (toList (toPair toText toSExpr)) x1]
  SRecordUpdate x0 x1 -> W.VNode 146 [toSExpr x0, (toList (toPair toText toSExpr)) x1]
  SGuard x0 x1 x2 -> W.VNode 147 [toSExpr x0, toSExpr x1, toSExpr x2]
  SGuardFail -> W.VNode 148 []
  SFixityScope x0 x1 -> W.VNode 149 [(toList toFixityDecl) x0, toSExpr x1]
  SLocalLambda x0 x1 x2 -> W.VNode 260 [toBinder x0, (toMaybe toSAnnotation) x1, toSExpr x2]
  SLocalLet x0 x1 x2 -> W.VNode 261 [toBinder x0, toSExpr x1, toSExpr x2]
  SLocalRec x0 x1 -> W.VNode 262 [(toList (toTriple toBinder toRecursiveMode toSExpr)) x0, toSExpr x1]
  SLocalUse x0 -> W.VNode 263 [toBinder x0]
  SGlobal x0 x1 -> W.VNode 264 [toInt (V.toInt x0), toText x1]
  SDeclScope x0 x1 -> W.VNode 265 [(toList toInt) (S.map V.toInt x0), toSExpr x1]
  SGivenScope x0 x1 -> W.VNode 266 [(toList toText) x0, toSExpr x1]
  SWantedScope x0 x1 -> W.VNode 267 [toText x0, toCandidateEnvironment x1]
  SWantedRefs x0 x1 -> W.VNode 268 [toText x0, (toList (toPair toEvidenceRole toTermRef)) x1]
  SBindDictionaries x0 x1 -> W.VNode 269 [(toList toText) x0, toSExpr x1]
  SApplyDictionaries x0 x1 -> W.VNode 270 [toTermRef x0, (toList toText) x1]

fromSExpr :: W.Value -> Either String SExpr
fromSExpr value = S.bindEither (decodeValue ShapeSExpr value) expectSExpr

toSPattern :: SPattern -> W.Value
toSPattern value = case value of
  SConstructorPattern x0 x1 -> W.VNode 150 [toText x0, (toList (toMaybe toText)) x1]
  SDefaultPattern x0 -> W.VNode 151 [(toMaybe toText) x0]
  SNestedPattern x0 x1 -> W.VNode 152 [toText x0, (toList toSPattern) x1]
  SAnnotatedPattern x0 x1 -> W.VNode 153 [toText x0, toSAnnotation x1]
  SIntPattern x0 -> W.VNode 154 [toInt x0]
  SStringPattern x0 -> W.VNode 155 [toText x0]
  SOverloadedStringPattern text equality conversion -> W.VNode 156 [toSourceString text, toText equality, toText conversion]
  SBoolPattern x0 -> W.VNode 157 [toBool x0]
  SAsPattern x0 x1 -> W.VNode 158 [toText x0, toSPattern x1]
  SLazyPattern x0 -> W.VNode 159 [toSPattern x0]
  SInfixPatternChain x0 x1 -> W.VNode 165 [toSPattern x0, (toList (toPair toText toSPattern)) x1]
  SRecordPattern x0 x1 -> W.VNode 166 [toText x0, (toList (toPair toText toSPattern)) x1]
  SLocalConstructorPattern x0 x1 -> W.VNode 271 [toText x0, (toList (toMaybe toBinder)) x1]
  SLocalVariablePattern x0 -> W.VNode 272 [toBinder x0]
  SLocalAnnotatedPattern x0 x1 -> W.VNode 273 [toBinder x0, toSAnnotation x1]
  SLocalAsPattern x0 x1 -> W.VNode 274 [toBinder x0, toSPattern x1]
  SIndexedStringPattern x0 x1 x2 -> W.VNode 275 [toSourceString x0, toTermRef x1, toTermRef x2]

fromSPattern :: W.Value -> Either String SPattern
fromSPattern value = S.bindEither (decodeValue ShapeSPattern value) expectSPattern

toSAlternative :: SAlternative -> W.Value
toSAlternative value = case value of
  SAlternative x0 x1 -> W.VNode 160 [toSPattern x0, toSExpr x1]

fromSAlternative :: W.Value -> Either String SAlternative
fromSAlternative value = S.bindEither (decodeValue ShapeSAlternative value) expectSAlternative

toSStatement :: SStatement -> W.Value
toSStatement value = case value of
  SDoBind x0 x1 -> W.VNode 161 [toSPattern x0, toSExpr x1]
  SDoThen x0 -> W.VNode 162 [toSExpr x0]
  SDoLet x0 x1 x2 -> W.VNode 163 [toText x0, (toMaybe toSAnnotation) x1, toSExpr x2]
  SDoLetRec x0 -> W.VNode 164 [(toList (toTriple toText toRecursiveMode toSExpr)) x0]

fromSStatement :: W.Value -> Either String SStatement
fromSStatement value = S.bindEither (decodeValue ShapeSStatement value) expectSStatement

toSPredicate :: SPredicate -> W.Value
toSPredicate value = case value of
  SPredicate x0 x1 -> W.VNode 170 [toText x0, (toList toSType) x1]
  SQuantifiedPredicate x0 x1 x2 x3 ->
    W.VNode
      174
      [ (toList (toPair toText (toMaybe toKind))) x0,
        (toList toSPredicate) x1,
        toText x2,
        (toList toSType) x3
      ]

fromSPredicate :: W.Value -> Either String SPredicate
fromSPredicate value = S.bindEither (decodeValue ShapeSPredicate value) expectSPredicate

toSClassDecl :: SClassDecl -> W.Value
toSClassDecl value = case value of
  SClassDecl x0 x1 x2 x3 -> W.VNode 171 [toText x0, (toList (toPair toText toKind)) x1, (toList toSPredicate) x2, (toList (toPair toText toSType)) x3]

fromSClassDecl :: W.Value -> Either String SClassDecl
fromSClassDecl value = S.bindEither (decodeValue ShapeSClassDecl value) expectSClassDecl

toSInstanceDecl :: SInstanceDecl -> W.Value
toSInstanceDecl value = case value of
  SInstanceDecl x0 x1 x2 x3 x4 -> W.VNode 172 [(toList (toPair toText toKind)) x0, (toList toSPredicate) x1, toText x2, (toList toSType) x3, (toList (toPair toText toSExpr)) x4]

fromSInstanceDecl :: W.Value -> Either String SInstanceDecl
fromSInstanceDecl value = S.bindEither (decodeValue ShapeSInstanceDecl value) expectSInstanceDecl

toRole :: Modules.Role -> W.Value
toRole value = case value of
  Modules.Value -> W.VNode 180 []
  Modules.Datatype -> W.VNode 181 []
  Modules.Class -> W.VNode 182 []
  Modules.Constructor x0 -> W.VNode 183 [toText x0]
  Modules.Method x0 -> W.VNode 184 [toText x0]
  Modules.BuiltinType -> W.VNode 185 []
  Modules.Primitive x0 -> W.VNode 186 [toPrimitive x0]
  Modules.Boolean x0 -> W.VNode 187 [toBool x0]
  Modules.ManagedConstraint -> W.VNode 188 []
  Modules.TypeSynonym -> W.VNode 190 []
  Modules.FieldSelector x0 -> W.VNode 191 [toText x0]

fromRole :: W.Value -> Either String Modules.Role
fromRole value = S.bindEither (decodeValue ShapeRole value) expectRole

toEntity :: Modules.Entity -> W.Value
toEntity value = case value of
  Modules.Entity x0 x1 x2 -> W.VNode 189 [toText x0, toText x1, toRole x2]

fromEntity :: W.Value -> Either String Modules.Entity
fromEntity value = S.bindEither (decodeValue ShapeEntity value) expectEntity

-- Tag 200 is permanently retired (former LegacyEmlfV1) and must never be reused.
toSourceSyntax :: SourceSyntax -> W.Value
toSourceSyntax value = case value of
  SharedHaskellV1 -> W.VNode 201 []
  MetadataSyntax -> W.VNode 202 []
  MlfHaskellV1 -> W.VNode 216 []

fromSourceSyntax :: W.Value -> Either String SourceSyntax
fromSourceSyntax value = S.bindEither (decodeValue ShapeSourceSyntax value) expectSourceSyntax

toSelection :: Selection -> W.Value
toSelection value = case value of
  Everything -> W.VNode 203 []
  Only x0 -> W.VNode 204 [(toList toExport) x0]
  Hiding x0 -> W.VNode 205 [(toList toExport) x0]

fromSelection :: W.Value -> Either String Selection
fromSelection value = S.bindEither (decodeValue ShapeSelection value) expectSelection

toExport :: Export -> W.Value
toExport value = case value of
  ExportValue x0 -> W.VNode 206 [toText x0]
  ExportType x0 x1 -> W.VNode 207 [toText x0, toMembers x1]
  ExportModule x0 -> W.VNode 208 [toText x0]

fromExport :: W.Value -> Either String Export
fromExport value = S.bindEither (decodeValue ShapeExport value) expectExport

toMembers :: Members -> W.Value
toMembers value = case value of
  Abstract -> W.VNode 209 []
  AllMembers -> W.VNode 210 []
  Members x0 -> W.VNode 211 [(toList toText) x0]

fromMembers :: W.Value -> Either String Members
fromMembers value = S.bindEither (decodeValue ShapeMembers value) expectMembers

toImport :: Import -> W.Value
toImport value = case value of
  Import x0 x1 x2 x3 -> W.VNode 212 [toText x0, toBool x1, (toMaybe toText) x2, toSelection x3]

fromImport :: W.Value -> Either String Import
fromImport value = S.bindEither (decodeValue ShapeImport value) expectImport

toFixity :: Fixity -> W.Value
toFixity value = case value of
  InfixLeft x0 -> W.VNode 221 [toInt x0]
  InfixRight x0 -> W.VNode 222 [toInt x0]
  InfixNone x0 -> W.VNode 223 [toInt x0]

fromFixity :: W.Value -> Either String Fixity
fromFixity value = S.bindEither (decodeValue ShapeFixity value) expectFixity

toTypeSynonymDecl :: TypeSynonymDecl -> W.Value
toTypeSynonymDecl value = case value of
  TypeSynonymDecl x0 x1 x2 -> W.VNode 224 [toText x0, (toList (toPair toText toKind)) x1, toSType x2]

fromTypeSynonymDecl :: W.Value -> Either String TypeSynonymDecl
fromTypeSynonymDecl value = S.bindEither (decodeValue ShapeTypeSynonymDecl value) expectTypeSynonymDecl

toSInfixItem :: SInfixItem -> W.Value
toSInfixItem value = case value of
  SInfixItem x0 x1 x2 -> W.VNode 225 [toText x0, toBool x1, (toMaybe toSourceSpan) x2]

fromSInfixItem :: W.Value -> Either String SInfixItem
fromSInfixItem value = S.bindEither (decodeValue ShapeSInfixItem value) expectSInfixItem

toFixityDecl :: FixityDecl -> W.Value
toFixityDecl value = case value of
  FixityDecl x0 x1 -> W.VNode 226 [toFixity x0, (toList toText) x1]

fromFixityDecl :: W.Value -> Either String FixityDecl
fromFixityDecl value = S.bindEither (decodeValue ShapeFixityDecl value) expectFixityDecl

toRecordFieldDecl :: RecordFieldDecl -> W.Value
toRecordFieldDecl value = case value of
  RecordFieldDecl x0 x1 x2 -> W.VNode 227 [toText x0, toText x1, (toList toText) x2]

fromRecordFieldDecl :: W.Value -> Either String RecordFieldDecl
fromRecordFieldDecl value = S.bindEither (decodeValue ShapeRecordFieldDecl value) expectRecordFieldDecl

toSourceFrontendDecls :: SourceFrontendDecls -> W.Value
toSourceFrontendDecls value = case value of
  SourceFrontendDecls x0 x1 x2 x3 x4 x5 x6 x7 -> W.VNode 228 [(toList toFixityDecl) x0, (toList toTypeSynonymDecl) x1, (toList (toPair toText toText)) x2, (toList (toPair toText (toList toBool))) x3, (toList toRecordFieldDecl) x4, (toList (toTriple toText toText toSExpr)) x5, (toList (toPair toText (toList (toPair (toList toInt) (toList toInt))))) x6, toBool x7]

fromSourceFrontendDecls :: W.Value -> Either String SourceFrontendDecls
fromSourceFrontendDecls value = S.bindEither (decodeValue ShapeSourceFrontendDecls value) expectSourceFrontendDecls

toFrontendMetadata :: Modules.FrontendMetadata -> W.Value
toFrontendMetadata value = case value of
  Modules.FrontendMetadata x0 x1 x2 x3 x4 x5 x6 -> W.VNode 220 [(toList (toPair toEntity toFixity)) x0, (toList toTypeSynonymDecl) x1, (toList (toTriple toText toText toText)) x2, (toList (toTriple toText toText (toList toText))) x3, (toList (toTriple toText toText toText)) x4, (toList (toTriple toText (toList toBool) toText)) x5, (toList (toPair toText (toList (toPair (toList toInt) (toList toInt))))) x6]

fromFrontendMetadata :: W.Value -> Either String Modules.FrontendMetadata
fromFrontendMetadata value = S.bindEither (decodeValue ShapeFrontendMetadata value) expectFrontendMetadata

toSourceModule :: SourceModule -> W.Value
toSourceModule value = case value of
  SourceModule x0 x1 x2 x3 x4 x5 x6 x7 x8 x9 x10 -> W.VNode 213 [toText x0, (toMaybe toText) x1, (toMaybe (toList toExport)) x2, (toList toImport) x3, (toList toDataDecl) x4, (toList toSClassDecl) x5, (toList toSInstanceDecl) x6, (toList (toTriple toText (toMaybe toSAnnotation) toSExpr)) x7, (toMaybe toSExpr) x8, toSourceSyntax x9, toSourceFrontendDecls x10]

fromSourceModule :: W.Value -> Either String SourceModule
fromSourceModule value = S.bindEither (decodeValue ShapeSourceModule value) expectSourceModule

toSProgram :: SProgram -> W.Value
toSProgram value = case value of
  SProgram x0 x1 -> W.VNode 214 [(toList toDataDecl) x0, toSExpr x1]
  SClassProgram x0 x1 x2 x3 -> W.VNode 215 [(toList toDataDecl) x0, (toList toSClassDecl) x1, (toList toSInstanceDecl) x2, toSExpr x3]

fromSProgram :: W.Value -> Either String SProgram
fromSProgram value = S.bindEither (decodeValue ShapeSProgram value) expectSProgram

toUnitInterface :: Separate.UnitInterface -> W.Value
toUnitInterface value = case value of
  Separate.UnitInterface x0 x1 x2 x3 x4 x5 x6 x7 -> W.VNode 240 [toText x0, (toList (toPair toText toText)) x1, (toList toEntity) x2, (toList toDataDecl) x3, (toList toSClassDecl) x4, (toList (toPair toText toInterfaceInstance)) x5, (toList (toPair toText toXType)) x6, toText x7]

fromUnitInterface :: W.Value -> Either String Separate.UnitInterface
fromUnitInterface value = S.bindEither (decodeValue ShapeUnitInterface value) expectUnitInterface

toCrateInterfaceFields :: CrateInterfaceFields -> W.Value
toCrateInterfaceFields = encodeCrateInterfaceFields toXType

toStoredCrateInterfaceFields = encodeCrateInterfaceFields toStoredXType

encodeCrateInterfaceFields encodeType value = case value of
  CrateInterfaceFields x0 x1 x2 x3 x4 x5 x6 x7 x8 x9 x10 x11 x12 x13 -> W.VNode 242 [toText x0, (toList (toTriple toText toText toText)) x1, (toList toText) x2, (toList (toPair toText (toList toEntity))) x3, (toList (toPair toText (toList toText))) x4, (toList toDataDecl) x5, (toList toSClassDecl) x6, (toList (toPair toText toInterfaceInstance)) x7, (toList toDataDecl) x8, (toList (toPair toText encodeType)) x9, toText x10, toText x11, (toList (toPair toText toBool)) x12, toFrontendMetadata x13]

-- Share the ordinary encoding's field values, but let metadata receipts
-- keep binding types in their compact typed form. Splitting at field 9 keeps
-- comparison in wire order; excluded instance bodies stay outside the key.
crateMetadataParts fields@(CrateInterfaceFields _ _ _ _ _ _ _ _ _ bindings _ _ _ _) =
  let value = toCrateInterfaceFields fields
   in case value of
        W.VNode _ [a, b, c, d, e, f, g, h, i, _, k, l, m, n] ->
          (value, [a, b, c, d, e, f, g, h, i], bindings, [k, l, m, n])
        _ -> panic "invalid internal crate interface encoding"

-- Exact equality of the structural encoding, including constructor tags,
-- list order/multiplicity and bound-variable IDs. This is not alpha equality.
sameEncodedXType a b = case (a, b) of
  (XVar (XTyVar x), XVar (XTyVar y)) -> x == y
  (XBot, XBot) -> True
  (XBotKind x, XBotKind y) -> S.eqKind x y
  (XArrow x y, XArrow u v) -> sameEncodedXType x u && sameEncodedXType y v
  (XCon x xs, XCon y ys) -> eqString x y && S.eqList sameEncodedXType xs ys
  (XApply x y, XApply u v) -> sameEncodedXType x u && sameEncodedXType y v
  (XForall (XTyVar x) a1 a2, XForall (XTyVar y) b1 b2) ->
    x == y && sameEncodedXType a1 b1 && sameEncodedXType a2 b2
  _ -> False

fromCrateInterfaceFields :: W.Value -> Either String CrateInterfaceFields
fromCrateInterfaceFields value = S.bindEither (decodeValue ShapeCrateInterfaceFields value) expectCrateInterfaceFields

toCrateObjectFields :: CrateObjectFields -> W.Value
toCrateObjectFields value = case value of
  CrateObjectFields x0 x1 x2 -> W.VNode 243 [toBool x0, toCrateInterfaceFields x1, (toList toRawUnitObject) x2]

fromCrateObjectFields :: W.Value -> Either String CrateObjectFields
fromCrateObjectFields value = S.bindEither (decodeValue ShapeCrateObjectFields value) expectCrateObjectFields

-- Frozen append-only primitive ABI. Unknown/future numbers are rejected;
-- declaration order and allPrimitives list position are not wire identities.
primitiveCode :: Primitive -> Int
primitiveCode primitive = case primitive of
  PIOReturn -> 0
  PIOBind -> 1
  PPutStr -> 2
  PPutStrLn -> 3
  PGetLine -> 4
  PPrintInt -> 5
  PConcatString -> 6
  PShowInt -> 7
  PAddInt -> 8
  PSubInt -> 9
  PEqInt -> 10
  PLtInt -> 11
  PEqString -> 12
  PIfThenElse -> 13
  PMulInt -> 14
  PQuotInt -> 15
  PRemInt -> 16
  PReadInt -> 17
  PAddDouble -> 18
  PSubDouble -> 19
  PMulDouble -> 20
  PDivDouble -> 21
  PSqrtDouble -> 22
  PEqDouble -> 23
  PLtDouble -> 24
  PIntToDouble -> 25
  PFormatDouble -> 26
  PNewIntArray -> 27
  PReadIntArray -> 28
  PWriteIntArray -> 29
  PLengthIntArray -> 30
  PNewDoubleArray -> 31
  PReadDoubleArray -> 32
  PWriteDoubleArray -> 33
  PLengthDoubleArray -> 34
  PNewByteArray -> 35
  PReadByteArray -> 36
  PWriteByteArray -> 37
  PLengthByteArray -> 38
  PByteArrayFromString -> 39
  PPutBytes -> 40
  PGetByteLine -> 41
  PNewIntTable -> 42
  PReadIntTable -> 43
  PWriteIntTable -> 44
  PAndInt -> 45
  PStringLength -> 46
  PStringCodeAt -> 47
  PStringSlice -> 48
  PStringFromCode -> 49
  PCompareString -> 50
  PReadDouble -> 51
  PDoubleToBits -> 52
  PDoubleFromBits -> 53
  PSeq -> 54
  PPanic -> 55
  PReadFile -> 56
  PWriteFile -> 57
  PFileExists -> 58
  PCanonicalPath -> 59
  PGetArgCount -> 60
  PGetArg -> 61
  PPutErr -> 62
  PExitWith -> 63
  PGetExecutablePath -> 64
  PGetContents -> 65
  PSTReturn -> 66
  PSTBind -> 67
  PRunST -> 68
  PNewSTArray -> 69
  PReadSTArray -> 70
  PWriteSTArray -> 71
  PLengthSTArray -> 72
  PGetEnv -> 73
  PSetEnv -> 74
  PUnsetEnv -> 75
  PRunProcess -> 76
  PListDirectory -> 77
  PDirectoryExists -> 78
  PFileDigest -> 79
  PAcquireFileLock -> 80
  PReleaseFileLock -> 81
  PProcessSupervisor -> 82
  PAsyncScopeNew -> 83
  PAsyncScopeClose -> 84
  PAsyncNewCompletion -> 85
  PAsyncResolveCompletion -> 86
  PAsyncReadCompletion -> 87
  PAsyncSubscribeCompletion -> 88
  PAsyncSubscriptionStatus -> 89
  PAsyncCancelSubscription -> 90
  PAsyncStep -> 91
  PAsyncEnqueue -> 92
  PAsyncDelay -> 93
  PAsyncWait -> 94
  PTextToChars -> 95
  PTextFromChars -> 96
  PCharCode -> 97
  PCharFromCode -> 98
  PUserError -> 99
  PIOError -> 100
  PCatchIOError -> 101
  PIOErrorString -> 102
  PEmptyCallStack -> 103
  PPushCallStack -> 104
  PPrettyCallStack -> 105
  PIOErrorWithStack -> 106
  PConcatStringList -> 107
  POrInt -> 108
  PXorInt -> 109
  PShiftLInt -> 110
  PShiftRInt -> 111
  PUnsignedShiftRInt -> 112
  PCountLeadingZerosInt -> 113
  PCountTrailingZerosInt -> 114
  PPopCountInt -> 115
  PIntToInteger -> 116
  PIntegerToInt -> 117
  PAddInteger -> 118
  PSubInteger -> 119
  PMulInteger -> 120
  PQuotInteger -> 121
  PRemInteger -> 122
  PEqInteger -> 123
  PLtInteger -> 124
  PShowInteger -> 125
  PReadInteger -> 126
  PIntegerToDouble -> 127
  PUnsignedLtInt -> 128
  PReadByteFileOrError -> 129
  PWriteByteFileOrError -> 130
  PByteArrayDigest -> 131
  PFreezeSTArray -> 132
  PSTToIO -> 133
  PByteArrayCRC32 -> 134
  PPackStringFields -> 135
  PStringUtf8Length -> 136
  PByteArrayEqual -> 137
  POpenByteReaderOrError -> 138
  PReadByteRangeOrError -> 139
  POpenByteWriterOrError -> 140
  PWriteByteSliceOrError -> 141
  PCloseByteHandleOrError -> 142
  PSha256StartOrError -> 143
  PSha256FeedOrError -> 144
  PSha256FeedByteBufOrError -> 145
  PSha256FinishOrError -> 146
  PSha256Abort -> 147
  PNewByteBufOrError -> 148
  PByteBufPutU8 -> 149
  PByteBufPutVarInt -> 150
  PByteBufPutUtf8 -> 151
  PByteBufPutSlice -> 152
  PByteBufLengthOrError -> 153
  PByteBufFinishOrError -> 154
  PByteBufAbort -> 155
  PWriteByteBufOrError -> 156
  PCopyByteArraySliceOrError -> 157
  PSinDouble -> 158
  PCosDouble -> 159
  PAtan2Double -> 160
  PExpDouble -> 161
  PGpuQuote -> 162
  PGpuDeviceNewOrError -> 163
  PGpuBufferOrError -> 164
  PGpuTextureOrError -> 165
  PGpuPipelineOrError -> 166
  PGpuSubmitGraphOrError -> 167
  PGpuReleaseOrError -> 168
  PDecodeImageRgbaOrError -> 169

primitiveFromCode :: Int -> Either String Primitive
primitiveFromCode code =
  if code == 0
    then Right PIOReturn
    else
      if code == 1
        then Right PIOBind
        else
          if code == 2
            then Right PPutStr
            else
              if code == 3
                then Right PPutStrLn
                else
                  if code == 4
                    then Right PGetLine
                    else
                      if code == 5
                        then Right PPrintInt
                        else
                          if code == 6
                            then Right PConcatString
                            else
                              if code == 7
                                then Right PShowInt
                                else
                                  if code == 8
                                    then Right PAddInt
                                    else
                                      if code == 9
                                        then Right PSubInt
                                        else
                                          if code == 10
                                            then Right PEqInt
                                            else
                                              if code == 11
                                                then Right PLtInt
                                                else
                                                  if code == 12
                                                    then Right PEqString
                                                    else
                                                      if code == 13
                                                        then Right PIfThenElse
                                                        else
                                                          if code == 14
                                                            then Right PMulInt
                                                            else
                                                              if code == 15
                                                                then Right PQuotInt
                                                                else
                                                                  if code == 16
                                                                    then Right PRemInt
                                                                    else
                                                                      if code == 17
                                                                        then Right PReadInt
                                                                        else
                                                                          if code == 18
                                                                            then Right PAddDouble
                                                                            else
                                                                              if code == 19
                                                                                then Right PSubDouble
                                                                                else
                                                                                  if code == 20
                                                                                    then Right PMulDouble
                                                                                    else
                                                                                      if code == 21
                                                                                        then Right PDivDouble
                                                                                        else
                                                                                          if code == 22
                                                                                            then Right PSqrtDouble
                                                                                            else
                                                                                              if code == 23
                                                                                                then Right PEqDouble
                                                                                                else
                                                                                                  if code == 24
                                                                                                    then Right PLtDouble
                                                                                                    else
                                                                                                      if code == 25
                                                                                                        then Right PIntToDouble
                                                                                                        else
                                                                                                          if code == 26
                                                                                                            then Right PFormatDouble
                                                                                                            else
                                                                                                              if code == 27
                                                                                                                then Right PNewIntArray
                                                                                                                else
                                                                                                                  if code == 28
                                                                                                                    then Right PReadIntArray
                                                                                                                    else
                                                                                                                      if code == 29
                                                                                                                        then Right PWriteIntArray
                                                                                                                        else
                                                                                                                          if code == 30
                                                                                                                            then Right PLengthIntArray
                                                                                                                            else
                                                                                                                              if code == 31
                                                                                                                                then Right PNewDoubleArray
                                                                                                                                else
                                                                                                                                  if code == 32
                                                                                                                                    then Right PReadDoubleArray
                                                                                                                                    else
                                                                                                                                      if code == 33
                                                                                                                                        then Right PWriteDoubleArray
                                                                                                                                        else
                                                                                                                                          if code == 34
                                                                                                                                            then Right PLengthDoubleArray
                                                                                                                                            else
                                                                                                                                              if code == 35
                                                                                                                                                then Right PNewByteArray
                                                                                                                                                else
                                                                                                                                                  if code == 36
                                                                                                                                                    then Right PReadByteArray
                                                                                                                                                    else
                                                                                                                                                      if code == 37
                                                                                                                                                        then Right PWriteByteArray
                                                                                                                                                        else
                                                                                                                                                          if code == 38
                                                                                                                                                            then Right PLengthByteArray
                                                                                                                                                            else
                                                                                                                                                              if code == 39
                                                                                                                                                                then Right PByteArrayFromString
                                                                                                                                                                else
                                                                                                                                                                  if code == 40
                                                                                                                                                                    then Right PPutBytes
                                                                                                                                                                    else
                                                                                                                                                                      if code == 41
                                                                                                                                                                        then Right PGetByteLine
                                                                                                                                                                        else
                                                                                                                                                                          if code == 42
                                                                                                                                                                            then Right PNewIntTable
                                                                                                                                                                            else
                                                                                                                                                                              if code == 43
                                                                                                                                                                                then Right PReadIntTable
                                                                                                                                                                                else
                                                                                                                                                                                  if code == 44
                                                                                                                                                                                    then Right PWriteIntTable
                                                                                                                                                                                    else
                                                                                                                                                                                      if code == 45
                                                                                                                                                                                        then Right PAndInt
                                                                                                                                                                                        else
                                                                                                                                                                                          if code == 46
                                                                                                                                                                                            then Right PStringLength
                                                                                                                                                                                            else
                                                                                                                                                                                              if code == 47
                                                                                                                                                                                                then Right PStringCodeAt
                                                                                                                                                                                                else
                                                                                                                                                                                                  if code == 48
                                                                                                                                                                                                    then Right PStringSlice
                                                                                                                                                                                                    else
                                                                                                                                                                                                      if code == 49
                                                                                                                                                                                                        then Right PStringFromCode
                                                                                                                                                                                                        else
                                                                                                                                                                                                          if code == 50
                                                                                                                                                                                                            then Right PCompareString
                                                                                                                                                                                                            else
                                                                                                                                                                                                              if code == 51
                                                                                                                                                                                                                then Right PReadDouble
                                                                                                                                                                                                                else
                                                                                                                                                                                                                  if code == 52
                                                                                                                                                                                                                    then Right PDoubleToBits
                                                                                                                                                                                                                    else
                                                                                                                                                                                                                      if code == 53
                                                                                                                                                                                                                        then Right PDoubleFromBits
                                                                                                                                                                                                                        else
                                                                                                                                                                                                                          if code == 54
                                                                                                                                                                                                                            then Right PSeq
                                                                                                                                                                                                                            else
                                                                                                                                                                                                                              if code == 55
                                                                                                                                                                                                                                then Right PPanic
                                                                                                                                                                                                                                else
                                                                                                                                                                                                                                  if code == 56
                                                                                                                                                                                                                                    then Right PReadFile
                                                                                                                                                                                                                                    else
                                                                                                                                                                                                                                      if code == 57
                                                                                                                                                                                                                                        then Right PWriteFile
                                                                                                                                                                                                                                        else
                                                                                                                                                                                                                                          if code == 58
                                                                                                                                                                                                                                            then Right PFileExists
                                                                                                                                                                                                                                            else
                                                                                                                                                                                                                                              if code == 59
                                                                                                                                                                                                                                                then Right PCanonicalPath
                                                                                                                                                                                                                                                else
                                                                                                                                                                                                                                                  if code == 60
                                                                                                                                                                                                                                                    then Right PGetArgCount
                                                                                                                                                                                                                                                    else
                                                                                                                                                                                                                                                      if code == 61
                                                                                                                                                                                                                                                        then Right PGetArg
                                                                                                                                                                                                                                                        else
                                                                                                                                                                                                                                                          if code == 62
                                                                                                                                                                                                                                                            then Right PPutErr
                                                                                                                                                                                                                                                            else
                                                                                                                                                                                                                                                              if code == 63
                                                                                                                                                                                                                                                                then Right PExitWith
                                                                                                                                                                                                                                                                else
                                                                                                                                                                                                                                                                  if code == 64
                                                                                                                                                                                                                                                                    then Right PGetExecutablePath
                                                                                                                                                                                                                                                                    else
                                                                                                                                                                                                                                                                      if code == 65
                                                                                                                                                                                                                                                                        then Right PGetContents
                                                                                                                                                                                                                                                                        else
                                                                                                                                                                                                                                                                          if code == 66
                                                                                                                                                                                                                                                                            then Right PSTReturn
                                                                                                                                                                                                                                                                            else
                                                                                                                                                                                                                                                                              if code == 67
                                                                                                                                                                                                                                                                                then Right PSTBind
                                                                                                                                                                                                                                                                                else
                                                                                                                                                                                                                                                                                  if code == 68
                                                                                                                                                                                                                                                                                    then Right PRunST
                                                                                                                                                                                                                                                                                    else
                                                                                                                                                                                                                                                                                      if code == 69
                                                                                                                                                                                                                                                                                        then Right PNewSTArray
                                                                                                                                                                                                                                                                                        else
                                                                                                                                                                                                                                                                                          if code == 70
                                                                                                                                                                                                                                                                                            then Right PReadSTArray
                                                                                                                                                                                                                                                                                            else
                                                                                                                                                                                                                                                                                              if code == 71
                                                                                                                                                                                                                                                                                                then Right PWriteSTArray
                                                                                                                                                                                                                                                                                                else
                                                                                                                                                                                                                                                                                                  if code == 72
                                                                                                                                                                                                                                                                                                    then Right PLengthSTArray
                                                                                                                                                                                                                                                                                                    else
                                                                                                                                                                                                                                                                                                      if code == 73
                                                                                                                                                                                                                                                                                                        then Right PGetEnv
                                                                                                                                                                                                                                                                                                        else
                                                                                                                                                                                                                                                                                                          if code == 74
                                                                                                                                                                                                                                                                                                            then Right PSetEnv
                                                                                                                                                                                                                                                                                                            else
                                                                                                                                                                                                                                                                                                              if code == 75
                                                                                                                                                                                                                                                                                                                then Right PUnsetEnv
                                                                                                                                                                                                                                                                                                                else
                                                                                                                                                                                                                                                                                                                  if code == 76
                                                                                                                                                                                                                                                                                                                    then Right PRunProcess
                                                                                                                                                                                                                                                                                                                    else
                                                                                                                                                                                                                                                                                                                      if code == 77
                                                                                                                                                                                                                                                                                                                        then Right PListDirectory
                                                                                                                                                                                                                                                                                                                        else
                                                                                                                                                                                                                                                                                                                          if code == 78
                                                                                                                                                                                                                                                                                                                            then Right PDirectoryExists
                                                                                                                                                                                                                                                                                                                            else
                                                                                                                                                                                                                                                                                                                              if code == 79
                                                                                                                                                                                                                                                                                                                                then Right PFileDigest
                                                                                                                                                                                                                                                                                                                                else
                                                                                                                                                                                                                                                                                                                                  if code == 80
                                                                                                                                                                                                                                                                                                                                    then Right PAcquireFileLock
                                                                                                                                                                                                                                                                                                                                    else
                                                                                                                                                                                                                                                                                                                                      if code == 81
                                                                                                                                                                                                                                                                                                                                        then Right PReleaseFileLock
                                                                                                                                                                                                                                                                                                                                        else
                                                                                                                                                                                                                                                                                                                                          if code == 82
                                                                                                                                                                                                                                                                                                                                            then Right PProcessSupervisor
                                                                                                                                                                                                                                                                                                                                            else
                                                                                                                                                                                                                                                                                                                                              if code == 83
                                                                                                                                                                                                                                                                                                                                                then Right PAsyncScopeNew
                                                                                                                                                                                                                                                                                                                                                else
                                                                                                                                                                                                                                                                                                                                                  if code == 84
                                                                                                                                                                                                                                                                                                                                                    then Right PAsyncScopeClose
                                                                                                                                                                                                                                                                                                                                                    else
                                                                                                                                                                                                                                                                                                                                                      if code == 85
                                                                                                                                                                                                                                                                                                                                                        then Right PAsyncNewCompletion
                                                                                                                                                                                                                                                                                                                                                        else
                                                                                                                                                                                                                                                                                                                                                          if code == 86
                                                                                                                                                                                                                                                                                                                                                            then Right PAsyncResolveCompletion
                                                                                                                                                                                                                                                                                                                                                            else
                                                                                                                                                                                                                                                                                                                                                              if code == 87
                                                                                                                                                                                                                                                                                                                                                                then Right PAsyncReadCompletion
                                                                                                                                                                                                                                                                                                                                                                else
                                                                                                                                                                                                                                                                                                                                                                  if code == 88
                                                                                                                                                                                                                                                                                                                                                                    then Right PAsyncSubscribeCompletion
                                                                                                                                                                                                                                                                                                                                                                    else
                                                                                                                                                                                                                                                                                                                                                                      if code == 89
                                                                                                                                                                                                                                                                                                                                                                        then Right PAsyncSubscriptionStatus
                                                                                                                                                                                                                                                                                                                                                                        else
                                                                                                                                                                                                                                                                                                                                                                          if code == 90
                                                                                                                                                                                                                                                                                                                                                                            then Right PAsyncCancelSubscription
                                                                                                                                                                                                                                                                                                                                                                            else
                                                                                                                                                                                                                                                                                                                                                                              if code == 91
                                                                                                                                                                                                                                                                                                                                                                                then Right PAsyncStep
                                                                                                                                                                                                                                                                                                                                                                                else
                                                                                                                                                                                                                                                                                                                                                                                  if code == 92
                                                                                                                                                                                                                                                                                                                                                                                    then Right PAsyncEnqueue
                                                                                                                                                                                                                                                                                                                                                                                    else
                                                                                                                                                                                                                                                                                                                                                                                      if code == 93
                                                                                                                                                                                                                                                                                                                                                                                        then Right PAsyncDelay
                                                                                                                                                                                                                                                                                                                                                                                        else
                                                                                                                                                                                                                                                                                                                                                                                          if code == 94
                                                                                                                                                                                                                                                                                                                                                                                            then Right PAsyncWait
                                                                                                                                                                                                                                                                                                                                                                                            else
                                                                                                                                                                                                                                                                                                                                                                                              if code == 95
                                                                                                                                                                                                                                                                                                                                                                                                then Right PTextToChars
                                                                                                                                                                                                                                                                                                                                                                                                else
                                                                                                                                                                                                                                                                                                                                                                                                  if code == 96
                                                                                                                                                                                                                                                                                                                                                                                                    then Right PTextFromChars
                                                                                                                                                                                                                                                                                                                                                                                                    else
                                                                                                                                                                                                                                                                                                                                                                                                      if code == 97
                                                                                                                                                                                                                                                                                                                                                                                                        then Right PCharCode
                                                                                                                                                                                                                                                                                                                                                                                                        else
                                                                                                                                                                                                                                                                                                                                                                                                          if code == 98
                                                                                                                                                                                                                                                                                                                                                                                                            then Right PCharFromCode
                                                                                                                                                                                                                                                                                                                                                                                                            else
                                                                                                                                                                                                                                                                                                                                                                                                              if code == 99
                                                                                                                                                                                                                                                                                                                                                                                                                then Right PUserError
                                                                                                                                                                                                                                                                                                                                                                                                                else
                                                                                                                                                                                                                                                                                                                                                                                                                  if code == 100
                                                                                                                                                                                                                                                                                                                                                                                                                    then Right PIOError
                                                                                                                                                                                                                                                                                                                                                                                                                    else
                                                                                                                                                                                                                                                                                                                                                                                                                      if code == 101
                                                                                                                                                                                                                                                                                                                                                                                                                        then Right PCatchIOError
                                                                                                                                                                                                                                                                                                                                                                                                                        else
                                                                                                                                                                                                                                                                                                                                                                                                                          if code == 102
                                                                                                                                                                                                                                                                                                                                                                                                                            then Right PIOErrorString
                                                                                                                                                                                                                                                                                                                                                                                                                            else
                                                                                                                                                                                                                                                                                                                                                                                                                              if code == 103
                                                                                                                                                                                                                                                                                                                                                                                                                                then Right PEmptyCallStack
                                                                                                                                                                                                                                                                                                                                                                                                                                else
                                                                                                                                                                                                                                                                                                                                                                                                                                  if code == 104
                                                                                                                                                                                                                                                                                                                                                                                                                                    then Right PPushCallStack
                                                                                                                                                                                                                                                                                                                                                                                                                                    else
                                                                                                                                                                                                                                                                                                                                                                                                                                      if code == 105
                                                                                                                                                                                                                                                                                                                                                                                                                                        then Right PPrettyCallStack
                                                                                                                                                                                                                                                                                                                                                                                                                                        else
                                                                                                                                                                                                                                                                                                                                                                                                                                          if code == 106
                                                                                                                                                                                                                                                                                                                                                                                                                                            then Right PIOErrorWithStack
                                                                                                                                                                                                                                                                                                                                                                                                                                            else
                                                                                                                                                                                                                                                                                                                                                                                                                                              if code == 107
                                                                                                                                                                                                                                                                                                                                                                                                                                                then Right PConcatStringList
                                                                                                                                                                                                                                                                                                                                                                                                                                                else
                                                                                                                                                                                                                                                                                                                                                                                                                                                  if code == 108
                                                                                                                                                                                                                                                                                                                                                                                                                                                    then Right POrInt
                                                                                                                                                                                                                                                                                                                                                                                                                                                    else
                                                                                                                                                                                                                                                                                                                                                                                                                                                      if code == 109
                                                                                                                                                                                                                                                                                                                                                                                                                                                        then Right PXorInt
                                                                                                                                                                                                                                                                                                                                                                                                                                                        else
                                                                                                                                                                                                                                                                                                                                                                                                                                                          if code == 110
                                                                                                                                                                                                                                                                                                                                                                                                                                                            then Right PShiftLInt
                                                                                                                                                                                                                                                                                                                                                                                                                                                            else
                                                                                                                                                                                                                                                                                                                                                                                                                                                              if code == 111
                                                                                                                                                                                                                                                                                                                                                                                                                                                                then Right PShiftRInt
                                                                                                                                                                                                                                                                                                                                                                                                                                                                else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                  if code == 112
                                                                                                                                                                                                                                                                                                                                                                                                                                                                    then Right PUnsignedShiftRInt
                                                                                                                                                                                                                                                                                                                                                                                                                                                                    else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                      if code == 113
                                                                                                                                                                                                                                                                                                                                                                                                                                                                        then Right PCountLeadingZerosInt
                                                                                                                                                                                                                                                                                                                                                                                                                                                                        else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                          if code == 114
                                                                                                                                                                                                                                                                                                                                                                                                                                                                            then Right PCountTrailingZerosInt
                                                                                                                                                                                                                                                                                                                                                                                                                                                                            else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                              if code == 115
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                then Right PPopCountInt
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  if code == 116
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    then Right PIntToInteger
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      if code == 117
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        then Right PIntegerToInt
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          if code == 118
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            then Right PAddInteger
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              if code == 119
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                then Right PSubInteger
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  if code == 120
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    then Right PMulInteger
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      if code == 121
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        then Right PQuotInteger
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          if code == 122
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            then Right PRemInteger
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              if code == 123
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                then Right PEqInteger
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  if code == 124
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    then Right PLtInteger
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      if code == 125
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        then Right PShowInteger
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          if code == 126
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            then Right PReadInteger
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              if code == 127
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                then Right PIntegerToDouble
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  if code == 128
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    then Right PUnsignedLtInt
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      if code == 129
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        then Right PReadByteFileOrError
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          if code == 130
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            then Right PWriteByteFileOrError
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              if code == 131
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                then Right PByteArrayDigest
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  if code == 132
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    then Right PFreezeSTArray
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      if code == 133
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        then Right PSTToIO
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          if code == 134
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            then Right PByteArrayCRC32
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              if code == 135
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                then Right PPackStringFields
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  if code == 136
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    then Right PStringUtf8Length
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      if code == 137
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        then Right PByteArrayEqual
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        else bytePrimitiveFromCode code

bytePrimitiveFromCode :: Int -> Either String Primitive
bytePrimitiveFromCode code = case code of
  138 -> Right POpenByteReaderOrError
  139 -> Right PReadByteRangeOrError
  140 -> Right POpenByteWriterOrError
  141 -> Right PWriteByteSliceOrError
  142 -> Right PCloseByteHandleOrError
  143 -> Right PSha256StartOrError
  144 -> Right PSha256FeedOrError
  145 -> Right PSha256FeedByteBufOrError
  146 -> Right PSha256FinishOrError
  147 -> Right PSha256Abort
  148 -> Right PNewByteBufOrError
  149 -> Right PByteBufPutU8
  150 -> Right PByteBufPutVarInt
  151 -> Right PByteBufPutUtf8
  152 -> Right PByteBufPutSlice
  153 -> Right PByteBufLengthOrError
  154 -> Right PByteBufFinishOrError
  155 -> Right PByteBufAbort
  156 -> Right PWriteByteBufOrError
  157 -> Right PCopyByteArraySliceOrError
  158 -> Right PSinDouble
  159 -> Right PCosDouble
  160 -> Right PAtan2Double
  161 -> Right PExpDouble
  162 -> Right PGpuQuote
  163 -> Right PGpuDeviceNewOrError
  164 -> Right PGpuBufferOrError
  165 -> Right PGpuTextureOrError
  166 -> Right PGpuPipelineOrError
  167 -> Right PGpuSubmitGraphOrError
  168 -> Right PGpuReleaseOrError
  169 -> Right PDecodeImageRgbaOrError
  _ -> malformed "primitive code"

toPrimitive :: Primitive -> W.Value
toPrimitive value = W.VNode 32 [toInt (primitiveCode value)]

fromPrimitive :: W.Value -> Either String Primitive
fromPrimitive value = case value of
  W.VNode tag [code] ->
    if tag == 32
      then do
        number <- fromInt code
        primitiveFromCode number
      else malformed "primitive tag"
  _ -> malformed "primitive"

-- Interface methods are intentionally not source implementations. The legacy
-- interface contract preserves method names and replaces every body using
-- Separate.stripInstance. A distinct tag stores exactly those names; no full
-- source body can be silently accepted as interface metadata. The independent
-- to/fromSInstanceDecl above is lossless and retains real source method bodies.
toInterfaceInstance :: SInstanceDecl -> W.Value
toInterfaceInstance value = case Separate.stripInstance value of
  SInstanceDecl variables context klass head methods ->
    let fields =
          [ (toList (toPair toText toKind)) variables,
            (toList toSPredicate) (Surface.realContext context),
            toText klass,
            (toList toSType) head,
            (toList toText) (S.map S.fst methods)
          ]
     in case Surface.viaType context of
          Nothing -> W.VNode 173 fields
          Just via -> W.VNode 175 (S.append fields [toSType via])

fromInterfaceInstance :: W.Value -> Either String SInstanceDecl
fromInterfaceInstance value = S.bindEither (decodeValue ShapeInterfaceInstance value) expectInterfaceInstance

-- CheckedUnitObject contributes only its raw term. There is no wire tag for
-- CheckedTerm and decoding cannot manufacture or reuse a checked receipt.
toRawUnitObject :: Separate.UnitObject -> W.Value
toRawUnitObject object =
  W.VNode
    241
    [toUnitInterface (Separate.objectInterface object), toXTerm (Separate.objectTerm object)]

fromRawUnitObject :: W.Value -> Either String Separate.UnitObject
fromRawUnitObject value = S.bindEither (decodeValue ShapeRawUnitObject value) expectRawUnitObject

-- A single shared root for datatype contexts, also composable with object and
-- interface roots so repeated declarations/types/symbols share actual nodes.
toDataContext :: [DataDecl] -> W.Value
toDataContext declarations = W.VNode 244 [(toList toDataDecl) declarations]

fromDataContext :: W.Value -> Either String [DataDecl]
fromDataContext value = S.bindEither (decodeValue ShapeDataContext value) expectDataContext

-- One explicit postorder machine handles Value trees and validated Graph IDs.
-- Close consumes completed typed children; extractors never call from<Type>.
-- Graph memo keys include the expected shape and node ID. The memo is local
-- to this one graph/read, and stores only raw syntax, never CheckedTerm proof.
-- Visit/width budgets match wire defaults; they are not an RSS guarantee.
data DecodeShape
  = ShapeInt
  | ShapeText
  | ShapeDouble
  | ShapeBool
  | ShapeKind
  | ShapeFlag
  | ShapeField
  | ShapeConstructorDecl
  | ShapeDataDecl
  | ShapeXTyVar
  | ShapeXName
  | ShapeXType
  | ShapeXComputation
  | ShapeXTerm
  | ShapeXPattern
  | ShapeXAlternative
  | ShapeSType
  | ShapeSAnnotation
  | ShapeRecursiveMode
  | ShapeSourceSpan
  | ShapeSourceString
  | ShapeEvidenceRole
  | ShapeSExpr
  | ShapeSPattern
  | ShapeSAlternative
  | ShapeSStatement
  | ShapeSPredicate
  | ShapeSClassDecl
  | ShapeSInstanceDecl
  | ShapeRole
  | ShapeEntity
  | ShapeSourceSyntax
  | ShapeSelection
  | ShapeExport
  | ShapeMembers
  | ShapeImport
  | ShapeSourceModule
  | ShapeSProgram
  | ShapeUnitInterface
  | ShapeCrateInterfaceFields
  | ShapeCrateObjectFields
  | ShapePrimitive
  | ShapeInterfaceInstance
  | ShapeRawUnitObject
  | ShapeDataContext
  | ShapeBinder
  | ShapeTermRef
  | ShapeScopeOwner
  | ShapeCandidateEnvironment
  | ShapeFrontendMetadata
  | ShapeFixity
  | ShapeTypeSynonymDecl
  | ShapeSInfixItem
  | ShapeFixityDecl
  | ShapeRecordFieldDecl
  | ShapeSourceFrontendDecls
  | ShapeList DecodeShape
  | ShapePair DecodeShape DecodeShape
  | ShapeTriple DecodeShape DecodeShape DecodeShape
  | ShapeMaybe DecodeShape

data Decoded
  = DecodedInt Int
  | DecodedText String
  | DecodedDouble Double
  | DecodedBool Bool
  | DecodedKind Kind
  | DecodedFlag Flag
  | DecodedField Field
  | DecodedConstructorDecl ConstructorDecl
  | DecodedDataDecl DataDecl
  | DecodedXTyVar XTyVar
  | DecodedXName XName
  | DecodedXType XType
  | DecodedXComputation XComputation
  | DecodedXTerm XTerm
  | DecodedXPattern XPattern
  | DecodedXAlternative XAlternative
  | DecodedSType SType
  | DecodedSAnnotation SAnnotation
  | DecodedRecursiveMode RecursiveMode
  | DecodedSourceSpan SourceSpan
  | DecodedSourceString SourceString
  | DecodedEvidenceRole EvidenceRole
  | DecodedSExpr SExpr
  | DecodedSPattern SPattern
  | DecodedSAlternative SAlternative
  | DecodedSStatement SStatement
  | DecodedSPredicate SPredicate
  | DecodedSClassDecl SClassDecl
  | DecodedSInstanceDecl SInstanceDecl
  | DecodedRole Modules.Role
  | DecodedEntity Modules.Entity
  | DecodedSourceSyntax SourceSyntax
  | DecodedSelection Selection
  | DecodedExport Export
  | DecodedMembers Members
  | DecodedImport Import
  | DecodedSourceModule SourceModule
  | DecodedSProgram SProgram
  | DecodedUnitInterface Separate.UnitInterface
  | DecodedCrateInterfaceFields CrateInterfaceFields
  | DecodedCrateObjectFields CrateObjectFields
  | DecodedPrimitive Primitive
  | DecodedInterfaceInstance SInstanceDecl
  | DecodedRawUnitObject Separate.UnitObject
  | DecodedDataContext [DataDecl]
  | DecodedBinder Binder
  | DecodedTermRef TermRef
  | DecodedScopeOwner ScopeOwner
  | DecodedCandidateEnvironment CandidateEnvironment
  | DecodedFrontendMetadata Modules.FrontendMetadata
  | DecodedFixity Fixity
  | DecodedTypeSynonymDecl TypeSynonymDecl
  | DecodedSInfixItem SInfixItem
  | DecodedFixityDecl FixityDecl
  | DecodedRecordFieldDecl RecordFieldDecl
  | DecodedSourceFrontendDecls SourceFrontendDecls
  | DecodedList [Decoded]
  | DecodedPair Decoded Decoded
  | DecodedTriple Decoded Decoded Decoded
  | DecodedNothing
  | DecodedJust Decoded

data DecodeInput = ValueInput W.Value | GraphInput W.Graph Int | StoredInput W.Graph (IntMap TermPattern) Int

data DecodeView = ViewPattern XTerm | ViewInt Int | ViewBits Int | ViewText String | ViewNode Int [DecodeInput]

data DecodeTask
  = DecodeOne DecodeShape DecodeInput
  | DecodeFields [(DecodeShape, DecodeInput)]
  | DecodeRepeated DecodeShape [DecodeInput]
  | DecodeClose Int Int
  | CloseXName
  | CloseXVar
  | CloseXApp
  | CloseXAbs
  | CloseXTypeApp
  | CloseXLet
  | CloseXThen
  | CloseXTypeAbs
  | DecodeRemember DecodeShape Int

shapeCode :: DecodeShape -> Int
shapeCode shape = case shape of
  ShapeInt -> 0
  ShapeText -> 1
  ShapeDouble -> 2
  ShapeBool -> 3
  ShapeKind -> 4
  ShapeFlag -> 5
  ShapeField -> 6
  ShapeConstructorDecl -> 7
  ShapeDataDecl -> 8
  ShapeXTyVar -> 9
  ShapeXName -> 10
  ShapeXType -> 11
  ShapeXComputation -> 12
  ShapeXTerm -> 13
  ShapeXPattern -> 14
  ShapeXAlternative -> 15
  ShapeSType -> 16
  ShapeSAnnotation -> 17
  ShapeRecursiveMode -> 18
  ShapeSourceSpan -> 19
  ShapeSourceString -> 20
  ShapeEvidenceRole -> 21
  ShapeSExpr -> 22
  ShapeSPattern -> 23
  ShapeSAlternative -> 24
  ShapeSStatement -> 25
  ShapeSPredicate -> 26
  ShapeSClassDecl -> 27
  ShapeSInstanceDecl -> 28
  ShapeRole -> 29
  ShapeEntity -> 30
  ShapeSourceSyntax -> 31
  ShapeSelection -> 32
  ShapeExport -> 33
  ShapeMembers -> 34
  ShapeImport -> 35
  ShapeSourceModule -> 36
  ShapeSProgram -> 37
  ShapeUnitInterface -> 38
  ShapeCrateInterfaceFields -> 39
  ShapeCrateObjectFields -> 40
  ShapePrimitive -> 41
  ShapeInterfaceInstance -> 42
  ShapeRawUnitObject -> 43
  ShapeDataContext -> 44
  ShapeBinder -> 45
  ShapeTermRef -> 46
  ShapeScopeOwner -> 47
  ShapeCandidateEnvironment -> 48
  ShapeFrontendMetadata -> 49
  ShapeFixity -> 50
  ShapeTypeSynonymDecl -> 51
  ShapeSInfixItem -> 52
  ShapeFixityDecl -> 53
  ShapeRecordFieldDecl -> 54
  ShapeSourceFrontendDecls -> 55
  ShapeList _ -> 1001
  ShapePair _ _ -> 1002
  ShapeTriple _ _ _ -> 1003
  ShapeMaybe _ -> 1004

-- Descriptor nesting is fixed by this schema, not by untrusted AST depth.
compareShape :: DecodeShape -> DecodeShape -> Int
compareShape a b =
  let order = S.compareInt (shapeCode a) (shapeCode b)
   in if order /= 0
        then order
        else case a of
          ShapeList x -> case b of ShapeList y -> compareShape x y; _ -> 0
          ShapeMaybe x -> case b of ShapeMaybe y -> compareShape x y; _ -> 0
          ShapePair a0 a1 -> case b of
            ShapePair b0 b1 ->
              let first = compareShape a0 b0
               in if first /= 0 then first else compareShape a1 b1
            _ -> 0
          ShapeTriple a0 a1 a2 -> case b of
            ShapeTriple b0 b1 b2 ->
              let first = compareShape a0 b0
               in if first /= 0
                    then first
                    else
                      let second = compareShape a1 b1
                       in if second /= 0 then second else compareShape a2 b2
            _ -> 0
          _ -> 0

compareDecodeKey :: (DecodeShape, Int) -> (DecodeShape, Int) -> Int
compareDecodeKey (a, i) (b, j) =
  let order = compareShape a b
   in if order == 0 then S.compareInt i j else order

valueInputs :: Int -> [W.Value] -> [DecodeInput] -> Either String [DecodeInput]
valueInputs remaining fields acc = case fields of
  [] -> Right (S.reverse acc)
  value : rest ->
    if remaining <= 0
      then Left "binary typed list count limit exceeded"
      else valueInputs (remaining - 1) rest (ValueInput value : acc)

graphInputs :: Int -> W.Graph -> [Int] -> [DecodeInput] -> Either String [DecodeInput]
graphInputs remaining graph fields acc = case fields of
  [] -> Right (S.reverse acc)
  index : rest ->
    if remaining <= 0
      then Left "binary typed list count limit exceeded"
      else graphInputs (remaining - 1) graph rest (GraphInput graph index : acc)

data PatternNode = PatternHole | PatternAtom XTerm | PatternJoin Int Int | PatternRepeat Int Int Int

data PatternRow = PatternRow PatternNode Int Int Int

data PatternRun = PatternRun Int Int Int

data TermPattern = TermPattern (IntMap PatternRow) Int [PatternRun] Int Int

patternNode = W.lookupGraphNode

patternInt graph index = do
  n <- patternNode graph index
  case n of { W.GInt value -> Right value; _ -> malformed "application pattern integer" }

patternList graph index cap = do
  n <- patternNode graph index
  case n of
    W.GNode 1 values -> do W.boundedLength cap values; Right values
    _ -> malformed "application pattern list"

-- The schema-10 atom preserves the variable identity, spelling hint and
-- the exact instantiation at a nullary constructor, including its evidence.
groundVariable i hint ty =
  XTypeApp
    (XVarTerm (XName i hint))
    (XThen (XInner (XBottom (XCon ty []))) XElim)

patternText graph index = do
  node <- patternNode graph index
  case node of { W.GText value -> Right value; _ -> malformed "application pattern text" }

patternPlan allowGround = patternPlanWith allowGround False

patternPlanWith allowGround spines graph indices = case indices of
  [table, stream, rootIndex] -> do
    entries <- patternList graph table 512
    root <- patternInt graph rootIndex
    let entryCount = S.length entries
    S.ensure (root > 0 && root == entryCount - 1) "invalid application pattern root"
    -- The physical graph already interns complete shallow keys. Reusing an
    -- entry ordinal in this table would give one term two template slots.
    S.ensure (IS.size (IS.fromList entries) == entryCount) "duplicate application pattern entry"
    let row ordinal prior index = do
          node <- patternNode graph index
          case node of
            W.GNode 87 [] ->
              if ordinal == 0
                then Right (PatternRow PatternHole 2 2 1)
                else malformed "duplicate application pattern hole"
            W.GNode 88 [l, r] -> do
              left <- patternInt graph l
              right <- patternInt graph r
              case (IM.lookup left prior, IM.lookup right prior) of
                (Just (PatternRow _ ld lw ln), Just (PatternRow _ rd rw rn)) ->
                  let dep = 1 + S.max ld rd; work = 1 + lw + rw; count = ln + rn
                   in if dep > (if spines then W.maxDepth W.defaultLimits else 130) || work > 4194304 || count > 1048576
                        then malformed "application pattern resource limit"
                        else seq dep (seq work (seq count (Right (PatternRow (PatternJoin left right) dep work count))))
                _ -> malformed "application pattern forward reference"
            W.GNode 88 [l, r, n] ->
              if S.not spines
                then malformed "application pattern atom"
                else do
                  left <- patternInt graph l
                  right <- patternInt graph r
                  amount <- patternInt graph n
                  case (IM.lookup left prior, IM.lookup right prior) of
                    (Just (PatternRow _ ld lw ln), Just (PatternRow _ rd rw rn)) -> do
                      S.ensure
                        ( amount
                            >= 2
                            && amount
                            <= W.maxDepth W.defaultLimits
                            - S.max ld rd
                            && amount
                            <= (4194304 - rw)
                            / (1 + lw)
                            && (ln == 0 || amount <= (1048576 - rn) / ln)
                        )
                        "application pattern resource limit"
                      let deep = amount + S.max ld rd; work = rw + amount * (1 + lw); holes = rn + amount * ln
                      seq deep (seq work (seq holes (Right (PatternRow (PatternRepeat left right amount) deep work holes))))
                    _ -> malformed "application pattern forward reference"
            W.GNode 82 [n, ts] ->
              if S.not spines || ordinal == 0
                then malformed "application pattern atom"
                else do
                  name <- patternText graph n
                  arguments <- patternNode graph ts
                  case arguments of
                    W.GNode 1 [] ->
                      let work = 3 + stringUtf8Length name
                       in if work > 4194304
                            then malformed "application pattern name too large"
                            else Right (PatternRow (PatternAtom (XConstructor name [])) 2 work 0)
                    _ -> malformed "application pattern constructor arguments"
            W.GNode 85 [n, h, t] ->
              if S.not allowGround || ordinal == 0
                then malformed "application pattern atom"
                else do
                  i <- patternInt graph n
                  hint <- patternText graph h
                  ty <- patternText graph t
                  let work = 12 + stringUtf8Length hint + stringUtf8Length ty
                  if work > 4194304
                    then malformed "application pattern instantiation too large"
                    else Right (PatternRow (PatternAtom (groundVariable i hint ty)) 6 work 0)
            W.GNode tag _ ->
              if ordinal == 0 || (tag /= 70 && tag /= 81)
                then malformed "application pattern atom"
                else do
                  term <- fromGraphXTerm graph index
                  case term of
                    XPrimitive _ [] -> Right (PatternRow (PatternAtom term) 3 4 0)
                    XVarTerm (XName _ hint) ->
                      let work = 4 + stringUtf8Length hint
                       in if work > 4194304
                            then malformed "application pattern name too large"
                            else Right (PatternRow (PatternAtom term) 3 work 0)
                    _ -> malformed "application pattern atom"
            _ -> malformed "application pattern entry"
        rows rest ordinal seen = case rest of
          [] -> Right seen
          x : tail -> do
            item <- row ordinal seen x
            let saved = IM.insert ordinal item seen in seq saved (rows tail (ordinal + 1) saved)
        runs fields remaining accum = case fields of
          [] -> if remaining == 0 then Right (S.reverse accum) else malformed "application pattern literal count"
          x : tail -> do
            node <- patternNode graph x
            case node of
              W.GInt start ->
                if remaining < 1
                  then malformed "application pattern extra literal"
                  else runs tail (remaining - 1) (PatternRun 1 start 0 : accum)
              W.GNode 89 [a, b, n] -> do
                start <- patternInt graph a
                step <- patternInt graph b
                count <- patternInt graph n
                S.ensure (count >= 3 && count <= remaining) "invalid application pattern run"
                runs tail (remaining - count) (PatternRun count start step : accum)
              _ -> malformed "application pattern literal"
    index <- rows entries 0 IM.empty
    let visit i next seen =
          if IS.member i seen
            then Right (next, seen)
            else do
              let pair left right = do
                    (n, visited) <- visit left next seen
                    visit right n visited
              children <- case IM.get i index of
                PatternRow (PatternJoin left right) _ _ _ -> pair left right
                PatternRow (PatternRepeat left right _) _ _ _ -> pair left right
                _ -> Right (next, seen)
              case children of
                (n, visited) -> do
                  S.ensure (i == n) "application pattern entries are not in first-use order"
                  Right (n + 1, IS.insert i visited)
    (reached, _) <- visit root 1 (IS.singleton 0)
    S.ensure (reached == entryCount) "unused application pattern entry"
    case IM.lookup root index of
      Just (PatternRow _ depth work count) -> do
        S.ensure (count >= 8) "application pattern without literal slots"
        fields <- patternList graph stream count
        literals <- runs fields count []
        Right (TermPattern index root literals depth work)
      _ -> malformed "application pattern root"
  _ -> malformed "application pattern fields"

restorePattern (TermPattern table root input _ _) =
  let term i runs = case IM.get i table of
        PatternRow PatternHole _ _ _ -> case runs of
          PatternRun count start step : tail ->
            let next = start + step in seq next (Right (XIntTerm start, if count == 1 then tail else PatternRun (count - 1) next step : tail))
          _ -> malformed "application pattern literal underflow"
        PatternRow (PatternAtom atom) _ _ _ -> Right (atom, runs)
        PatternRow (PatternJoin left right) _ _ _ -> do
          (f, rest) <- term left runs
          (arg, next) <- term right rest
          Right (XApp f arg, next)
        PatternRow (PatternRepeat left right amount) _ _ _ ->
          let collect n input heads =
                if n == 0
                  then do
                    (tail, remaining) <- term right input
                    Right (S.foldlStrict (\body head -> XApp head body) tail heads, remaining)
                  else do
                    (head, more) <- term left input
                    collect (n - 1) more (head : heads)
           in collect amount runs []
   in do
        (result, rest) <- term root input
        S.ensure (S.null rest) "trailing application pattern literals"
        Right result

-- Add each child occurrence, even when its ordinal was seen before.
-- Validate all expanded roots before constructing any term from a template.
admitPatterns = admitPatternsFor False

admitPatternsFor allowGround = admitPatternsWith allowGround False

admitPatternsWith allowGround spines graph aggregate =
  let limits = W.defaultLimits
      cap = W.maxExpandedWork limits
      addChildren ids seen deep work = case ids of
        [] -> Right (deep, work)
        i : tail -> case IM.lookup i seen of
          Just (d, w) ->
            if w > cap - work
              then malformed "expanded application work limit"
              else
                let next = work + w; dep = S.max deep (d + 1)
                 in seq dep (seq next (addChildren tail seen dep next))
          _ -> malformed "application pattern forward graph reference"
      roots ids seen remaining = case ids of
        [] -> Right (aggregate - remaining)
        i : rest -> case IM.lookup i seen of
          Just (_, w) ->
            if w > remaining
              then malformed "expanded application package work limit"
              else roots rest seen (remaining - w)
          _ -> malformed "application pattern root reference"
      scan i seen plans budget =
        if i == W.graphNodeCount graph
          then do
            used <- roots (W.graphRoots graph) seen aggregate
            Right (plans, used)
          else do
            node <- patternNode graph i
            let finish depth work next left =
                  if depth > W.maxDepth limits || work > cap
                    then malformed "expanded application resource limit"
                    else
                      let saved = IM.insert i (depth, work) seen
                       in seq saved (scan (i + 1) saved next left)
            case node of
              W.GNode 86 fields -> do
                plan <- patternPlanWith allowGround spines graph fields
                case plan of
                  TermPattern _ _ _ depth work ->
                    if work > budget
                      then malformed "application pattern allocation limit"
                      else finish depth work (IM.insert i plan plans) (budget - work)
              W.GNode _ children -> do (depth, work) <- addChildren children seen 1 1; finish depth work plans budget
              W.GText t -> finish 1 (stringUtf8Length t + 1) plans budget
              _ -> finish 1 1 plans budget
   in do
        physical <- W.graphResourceStats graph
        let remainingNodes = W.maxNodes limits - W.resourceNodes physical
            remainingEdges = (W.maxEdges limits - W.resourceEdges physical) / 2
            remainingBytes = (W.maxBytes limits - W.resourceBytes physical) / 32
            budget = S.min remainingNodes (S.min remainingEdges remainingBytes)
        scan 0 IM.empty IM.empty budget

storedFields remaining graph plans fields acc = case fields of
  [] -> Right (S.reverse acc)
  i : tail ->
    if remaining <= 0
      then malformed "application pattern field limit"
      else storedFields (remaining - 1) graph plans tail (StoredInput graph plans i : acc)

decodeStoredManyWith plans graph indices = decodeBatch (Just plans) ShapeXTerm graph indices

storedTerm = storedTermFor False

storedTermFor allowGround = storedTermWith allowGround False

storedTermWith allowGround spines graph index = do
  prepared <- admitPatternsWith allowGround spines graph (W.maxExpandedWork W.defaultLimits)
  results <- decodeStoredManyWith (S.fst prepared) graph [index]
  case results of { [answer] -> expectXTerm answer; _ -> malformed "application pattern root" }

inspectInput :: DecodeShape -> Int -> DecodeInput -> Either String DecodeView
inspectInput shape remaining input =
  let -- Only a list shape has variable arity. No closed constructor exceeds 14
      -- fields, so malformed wide fixed-arity nodes are rejected before copying.
      arityLimit = case shape of ShapeList _ -> W.maxEdges W.defaultLimits; _ -> 14
      width = S.min remaining arityLimit
   in case input of
        StoredInput graph plans index -> case (shape, IM.lookup index plans) of
          (ShapeXTerm, Just plan) -> S.mapEither ViewPattern (restorePattern plan)
          _ -> do
            node <- W.lookupGraphNode graph index
            case node of
              W.GInt n -> Right (ViewInt n)
              W.GBits bits -> Right (ViewBits bits)
              W.GText text -> Right (ViewText text)
              W.GNode tag fields -> S.mapEither (ViewNode tag) (storedFields width graph plans fields [])
        ValueInput value -> case value of
          W.VInt number -> Right (ViewInt number)
          W.VBits bits -> Right (ViewBits bits)
          W.VText text -> Right (ViewText text)
          W.VNode tag fields -> S.mapEither (ViewNode tag) (valueInputs width fields [])
        GraphInput graph index -> do
          node <- W.lookupGraphNode graph index
          case node of
            W.GInt number -> Right (ViewInt number)
            W.GBits bits -> Right (ViewBits bits)
            W.GText text -> Right (ViewText text)
            W.GNode tag fields -> S.mapEither (ViewNode tag) (graphInputs width graph fields [])

takeDecoded ::
  Int ->
  [Decoded] ->
  [Decoded] ->
  Either String ([Decoded], [Decoded])
takeDecoded count values acc =
  if count == 0
    then Right (acc, values)
    else case values of
      [] -> Left "binary typed decoder result stack underflow"
      value : rest -> takeDecoded (count - 1) rest (value : acc)

decodeValue :: DecodeShape -> W.Value -> Either String Decoded
decodeValue shape value = decodeInput shape (ValueInput value)

decodeGraphValue :: DecodeShape -> W.Graph -> Int -> Either String Decoded
decodeGraphValue shape graph index = decodeInput shape (GraphInput graph index)

-- One call owns one graph-local memo. No caller can carry it into
-- another graph, where node IDs would have different meanings.
decodeGraphMany ::
  DecodeShape ->
  W.Graph ->
  [Int] ->
  Either String [Decoded]
decodeGraphMany = decodeBatch Nothing

-- A package requests a forest from one immutable, already admitted graph.
-- Index its typed memo directly by the dense graph ordinal. Each cell still
-- distinguishes all expected shapes, including empty lists of many types.
-- Small requests keep the sparse memo to avoid clearing a graph-sized array.
data BatchNode = BatchNode

decodeBatch plans shape graph indices = do
  let budget = W.maxExpandedWork W.defaultLimits
      count = W.graphNodeCount graph
  inputs <- case plans of
    Nothing -> graphInputs budget graph indices []
    Just table -> storedFields budget graph table indices []
  let pending = [DecodeRepeated shape inputs]
      empty = NodeMemo IM.empty
      inRange index = index >= 0 && index < count
      walk ::
        forall s.
        V.FixedBuilder s BatchNode (Map DecodeShape Decoded) ->
        Int ->
        [DecodeTask] ->
        [Decoded] ->
        ST s (Either String [Decoded])
      walk slots remaining tasks values = case tasks of
        [] -> stReturn (Right values)
        task : rest ->
          let ordinary = case decodeTask remaining task rest values empty of
                Left message -> stReturn (Left message)
                Right (DecodeState next more stack _) -> walk slots next more stack
              -- A graph scalar already is its typed payload. Return it
              -- directly without storing a second copy in the shape memo.
              -- Malformed inputs keep the ordinary decoder's exact errors.
              scalar expected graph index =
                let done decoded =
                      let next = remaining - 1
                       in seq next (walk slots next rest (decoded : values))
                 in case W.lookupGraphNode graph index of
                      Right (W.GInt n) -> case expected of ShapeInt -> done (DecodedInt n); _ -> ordinary
                      Right (W.GText text) -> case expected of ShapeText -> done (DecodedText text); _ -> ordinary
                      Right (W.GBits bits) -> case expected of ShapeDouble -> done (DecodedDouble (doubleFromBits bits)); _ -> ordinary
                      _ -> ordinary
              resolve expected graph index =
                if remaining <= 0
                  then ordinary
                  else case expected of
                    ShapeText -> scalar expected graph index
                    ShapeInt -> scalar expected graph index
                    ShapeDouble -> scalar expected graph index
                    _ -> cached expected index
              cached expected index =
                if remaining <= 0 || S.not (inRange index)
                  then ordinary
                  else
                    stBind
                      (V.fixedGet slots (V.fromInt index))
                      ( \shapes -> case M.lookup compareShape expected shapes of
                          Nothing -> ordinary
                          Just result ->
                            let next = remaining - 1
                             in seq next (walk slots next rest (result : values))
                      )
           in case task of
                DecodeOne expected input -> case input of
                  GraphInput source index -> resolve expected source index
                  StoredInput source _ index -> resolve expected source index
                  ValueInput _ -> ordinary
                DecodeRemember expected index -> case values of
                  [] -> ordinary
                  result : _ ->
                    if S.not (inRange index)
                      then ordinary
                      else
                        let slot = V.fromInt index
                         in stBind
                              (V.fixedGet slots slot)
                              ( \shapes ->
                                  let saved = M.insert compareShape expected result shapes
                                   in seq saved (stBind (V.fixedSet slots slot saved) (\_ -> walk slots remaining rest values))
                              )
                _ -> ordinary
  results <-
    if count <= W.maxNodes W.defaultLimits && S.length (S.take 32 inputs) == 32
      then runST (stBind (V.fixedFilled count M.empty) (\slots -> walk slots budget pending []))
      else decodeWork budget pending [] empty
  Right (S.reverse results)

decodeInput :: DecodeShape -> DecodeInput -> Either String Decoded
decodeInput shape input = do
  results <-
    decodeWork
      (W.maxExpandedWork W.defaultLimits)
      [DecodeOne shape input]
      []
      (NodeMemo IM.empty)
  case results of
    [result] -> Right result
    _ -> Left "binary typed decoder result stack mismatch"

-- Node IDs are local to this admitted graph. Reusing an ID also requires
-- the exact recursively described shape; an empty list can have many types.
data DecodeMemo
  = NodeMemo (IntMap (Map DecodeShape Decoded))
  | OrderedMemo (Map (DecodeShape, Int) Decoded)

findDecoded shape index memo = case memo of
  OrderedMemo entries -> M.lookup compareDecodeKey (shape, index) entries
  NodeMemo nodes -> case IM.lookup index nodes of
    Nothing -> Nothing
    Just shapes -> M.lookup compareShape shape shapes

rememberDecoded shape index value memo = case memo of
  OrderedMemo entries ->
    let next = M.insert compareDecodeKey (shape, index) value entries
     in seq next (OrderedMemo next)
  NodeMemo nodes ->
    let update = \_ old -> M.insert compareShape shape value old
        next = IM.insertWith update index (M.singleton shape value) nodes
     in seq next (NodeMemo next)

decodeTasks ::
  Int ->
  [DecodeTask] ->
  [Decoded] ->
  Map (DecodeShape, Int) Decoded ->
  Either String [Decoded]
decodeTasks remaining tasks values memo = decodeWork remaining tasks values (OrderedMemo memo)

-- Every successful transition returns to one tail-recursive driver. A wide
-- graph can schedule many fields even when its checked nesting depth is small.
data DecodeState = DecodeState Int [DecodeTask] [Decoded] DecodeMemo

nextDecode :: Int -> [DecodeTask] -> [Decoded] -> DecodeMemo -> Either String DecodeState
nextDecode remaining tasks values memo = Right (DecodeState remaining tasks values memo)

decodeWork :: Int -> [DecodeTask] -> [Decoded] -> DecodeMemo -> Either String [Decoded]
decodeWork remaining tasks values memo = case tasks of
  [] -> Right values
  task : rest -> case decodeTask remaining task rest values memo of
    Left message -> Left message
    Right (DecodeState next more stack updated) -> decodeWork next more stack updated

decodeTask :: Int -> DecodeTask -> [DecodeTask] -> [Decoded] -> DecodeMemo -> Either String DecodeState
decodeTask remaining task rest values memo =
  case task of
    DecodeOne shape input ->
      if remaining <= 0
        then Left "binary typed expanded-work limit exceeded"
        else
          let next = remaining - 1
              use following = do
                view <- inspectInput shape next input
                decodeShapeUsing nextDecode next shape view following values memo
              cached index = case findDecoded shape index memo of
                Just result -> nextDecode next rest (result : values) memo
                Nothing -> use (DecodeRemember shape index : rest)
           in case input of
                GraphInput _ index -> cached index
                StoredInput _ _ index -> cached index
                _ -> use rest
    DecodeFields fields -> case fields of
      [] -> nextDecode remaining rest values memo
      (shape, input) : more ->
        nextDecode
          remaining
          (DecodeOne shape input : DecodeFields more : rest)
          values
          memo
    DecodeRepeated shape fields -> case fields of
      [] -> nextDecode remaining rest values memo
      input : more ->
        nextDecode
          remaining
          (DecodeOne shape input : DecodeRepeated shape more : rest)
          values
          memo
    -- Common fixed shapes can consume the typed stack in reverse field
    -- order. Children still run in source order and pay the same work.
    -- Keep the generic close for unexpected or incomplete task stacks.
    CloseXName -> case values of
      DecodedText b : DecodedInt a : previous -> nextDecode remaining rest (DecodedXName (XName a b) : previous) memo
      _ -> decodeTask remaining (DecodeClose 31 2) rest values memo
    CloseXVar -> case values of
      DecodedXName a : previous -> nextDecode remaining rest (DecodedXTerm (XVarTerm a) : previous) memo
      _ -> decodeTask remaining (DecodeClose 70 1) rest values memo
    CloseXApp -> case values of
      DecodedXTerm b : DecodedXTerm a : previous -> nextDecode remaining rest (DecodedXTerm (XApp a b) : previous) memo
      _ -> decodeTask remaining (DecodeClose 72 2) rest values memo
    CloseXAbs -> case values of
      DecodedXTerm c : DecodedXType b : DecodedXName a : previous -> nextDecode remaining rest (DecodedXTerm (XAbs a b c) : previous) memo
      _ -> decodeTask remaining (DecodeClose 71 3) rest values memo
    CloseXTypeApp -> case values of
      DecodedXComputation b : DecodedXTerm a : previous -> nextDecode remaining rest (DecodedXTerm (XTypeApp a b) : previous) memo
      _ -> decodeTask remaining (DecodeClose 74 2) rest values memo
    CloseXLet -> case values of
      DecodedXTerm c : DecodedXTerm b : DecodedXName a : previous -> nextDecode remaining rest (DecodedXTerm (XLet a b c) : previous) memo
      _ -> decodeTask remaining (DecodeClose 75 3) rest values memo
    CloseXThen -> case values of
      DecodedXComputation b : DecodedXComputation a : previous -> nextDecode remaining rest (DecodedXComputation (XThen a b) : previous) memo
      _ -> decodeTask remaining (DecodeClose 58 2) rest values memo
    CloseXTypeAbs -> case values of
      DecodedXTerm c : DecodedXType b : DecodedXTyVar a : previous -> nextDecode remaining rest (DecodedXTerm (XTypeAbs a b c) : previous) memo
      _ -> decodeTask remaining (DecodeClose 73 3) rest values memo
    DecodeClose tag count -> do
      split <- takeDecoded count values []
      case split of
        (children, previous) -> do
          result <- assembleDecoded tag children
          nextDecode remaining rest (result : previous) memo
    DecodeRemember shape index -> case values of
      [] -> Left "binary typed decoder memo stack underflow"
      result : _ ->
        let nextMemo = rememberDecoded shape index result memo
         in seq nextMemo (nextDecode remaining rest values nextMemo)

scheduleFields ::
  Int ->
  Int ->
  [(DecodeShape, DecodeInput)] ->
  [DecodeTask] ->
  [Decoded] ->
  Map (DecodeShape, Int) Decoded ->
  Either String [Decoded]
scheduleFields remaining tag fields rest values memo =
  scheduleWork remaining tag fields rest values (OrderedMemo memo)

scheduleWork = scheduleUsing decodeWork

-- Fixed constructors have at most fourteen fields. Build their tasks in
-- source order without dispatching a separate field-list task at each step.
scheduleUsing continue remaining tag fields rest values memo =
  let schedule count pending = case pending of
        [] -> DecodeClose tag count : rest
        (shape, input) : more ->
          let next = count + 1
           in seq next (DecodeOne shape input : schedule next more)
   in continue remaining (schedule 0 fields) values memo

expectInt :: Decoded -> Either String Int
expectInt value = case value of
  DecodedInt result -> Right result
  _ -> malformed "typed Int result"

fromGraphInt :: W.Graph -> Int -> Either String Int
fromGraphInt graph index = case W.lookupGraphNode graph index of
  Right (W.GInt value) -> Right value
  _ -> S.bindEither (decodeGraphValue ShapeInt graph index) expectInt

expectText :: Decoded -> Either String String
expectText value = case value of
  DecodedText result -> Right result
  _ -> malformed "typed Text result"

fromGraphText :: W.Graph -> Int -> Either String String
fromGraphText graph index = case W.lookupGraphNode graph index of
  Right (W.GText value) -> Right value
  _ -> S.bindEither (decodeGraphValue ShapeText graph index) expectText

expectDouble :: Decoded -> Either String Double
expectDouble value = case value of
  DecodedDouble result -> Right result
  _ -> malformed "typed Double result"

fromGraphDouble :: W.Graph -> Int -> Either String Double
fromGraphDouble graph index = S.bindEither (decodeGraphValue ShapeDouble graph index) expectDouble

expectBool :: Decoded -> Either String Bool
expectBool value = case value of
  DecodedBool result -> Right result
  _ -> malformed "typed Bool result"

fromGraphBool :: W.Graph -> Int -> Either String Bool
fromGraphBool graph index = S.bindEither (decodeGraphValue ShapeBool graph index) expectBool

expectKind :: Decoded -> Either String Kind
expectKind value = case value of
  DecodedKind result -> Right result
  _ -> malformed "typed Kind result"

fromGraphKind :: W.Graph -> Int -> Either String Kind
fromGraphKind graph index = S.bindEither (decodeGraphValue ShapeKind graph index) expectKind

expectFlag :: Decoded -> Either String Flag
expectFlag value = case value of
  DecodedFlag result -> Right result
  _ -> malformed "typed Flag result"

fromGraphFlag :: W.Graph -> Int -> Either String Flag
fromGraphFlag graph index = S.bindEither (decodeGraphValue ShapeFlag graph index) expectFlag

expectField :: Decoded -> Either String Field
expectField value = case value of
  DecodedField result -> Right result
  _ -> malformed "typed Field result"

fromGraphField :: W.Graph -> Int -> Either String Field
fromGraphField graph index = S.bindEither (decodeGraphValue ShapeField graph index) expectField

expectConstructorDecl :: Decoded -> Either String ConstructorDecl
expectConstructorDecl value = case value of
  DecodedConstructorDecl result -> Right result
  _ -> malformed "typed ConstructorDecl result"

fromGraphConstructorDecl :: W.Graph -> Int -> Either String ConstructorDecl
fromGraphConstructorDecl graph index = S.bindEither (decodeGraphValue ShapeConstructorDecl graph index) expectConstructorDecl

expectDataDecl :: Decoded -> Either String DataDecl
expectDataDecl value = case value of
  DecodedDataDecl result -> Right result
  _ -> malformed "typed DataDecl result"

fromGraphDataDecl :: W.Graph -> Int -> Either String DataDecl
fromGraphDataDecl graph index = S.bindEither (decodeGraphValue ShapeDataDecl graph index) expectDataDecl

expectXTyVar :: Decoded -> Either String XTyVar
expectXTyVar value = case value of
  DecodedXTyVar result -> Right result
  _ -> malformed "typed XTyVar result"

fromGraphXTyVar :: W.Graph -> Int -> Either String XTyVar
fromGraphXTyVar graph index = S.bindEither (decodeGraphValue ShapeXTyVar graph index) expectXTyVar

expectXName :: Decoded -> Either String XName
expectXName value = case value of
  DecodedXName result -> Right result
  _ -> malformed "typed XName result"

fromGraphXName :: W.Graph -> Int -> Either String XName
fromGraphXName graph index = case W.lookupGraphNode graph index of
  Right (W.GNode 31 [identity, hint]) -> do
    number <- fromGraphInt graph identity
    text <- fromGraphText graph hint
    Right (XName number text)
  _ -> S.bindEither (decodeGraphValue ShapeXName graph index) expectXName

expectXType :: Decoded -> Either String XType
expectXType value = case value of
  DecodedXType result -> Right result
  _ -> malformed "typed XType result"

fromGraphXType :: W.Graph -> Int -> Either String XType
fromGraphXType graph index = S.bindEither (decodeGraphValue ShapeXType graph index) expectXType

expectXComputation :: Decoded -> Either String XComputation
expectXComputation value = case value of
  DecodedXComputation result -> Right result
  _ -> malformed "typed XComputation result"

fromGraphXComputation :: W.Graph -> Int -> Either String XComputation
fromGraphXComputation graph index = S.bindEither (decodeGraphValue ShapeXComputation graph index) expectXComputation

expectXTerm :: Decoded -> Either String XTerm
expectXTerm value = case value of
  DecodedXTerm result -> Right result
  _ -> malformed "typed XTerm result"

fromGraphXTerm :: W.Graph -> Int -> Either String XTerm
fromGraphXTerm graph index = S.bindEither (decodeGraphValue ShapeXTerm graph index) expectXTerm

expectXPattern :: Decoded -> Either String XPattern
expectXPattern value = case value of
  DecodedXPattern result -> Right result
  _ -> malformed "typed XPattern result"

fromGraphXPattern :: W.Graph -> Int -> Either String XPattern
fromGraphXPattern graph index = S.bindEither (decodeGraphValue ShapeXPattern graph index) expectXPattern

expectXAlternative :: Decoded -> Either String XAlternative
expectXAlternative value = case value of
  DecodedXAlternative result -> Right result
  _ -> malformed "typed XAlternative result"

fromGraphXAlternative :: W.Graph -> Int -> Either String XAlternative
fromGraphXAlternative graph index = S.bindEither (decodeGraphValue ShapeXAlternative graph index) expectXAlternative

expectSType :: Decoded -> Either String SType
expectSType value = case value of
  DecodedSType result -> Right result
  _ -> malformed "typed SType result"

fromGraphSType :: W.Graph -> Int -> Either String SType
fromGraphSType graph index = S.bindEither (decodeGraphValue ShapeSType graph index) expectSType

expectSAnnotation :: Decoded -> Either String SAnnotation
expectSAnnotation value = case value of
  DecodedSAnnotation result -> Right result
  _ -> malformed "typed SAnnotation result"

fromGraphSAnnotation :: W.Graph -> Int -> Either String SAnnotation
fromGraphSAnnotation graph index = S.bindEither (decodeGraphValue ShapeSAnnotation graph index) expectSAnnotation

expectRecursiveMode :: Decoded -> Either String RecursiveMode
expectRecursiveMode value = case value of
  DecodedRecursiveMode result -> Right result
  _ -> malformed "typed RecursiveMode result"

fromGraphRecursiveMode :: W.Graph -> Int -> Either String RecursiveMode
fromGraphRecursiveMode graph index = S.bindEither (decodeGraphValue ShapeRecursiveMode graph index) expectRecursiveMode

expectSourceSpan :: Decoded -> Either String SourceSpan
expectSourceSpan value = case value of
  DecodedSourceSpan result -> Right result
  _ -> malformed "typed SourceSpan result"

fromGraphSourceSpan :: W.Graph -> Int -> Either String SourceSpan
fromGraphSourceSpan graph index = S.bindEither (decodeGraphValue ShapeSourceSpan graph index) expectSourceSpan

expectSourceString :: Decoded -> Either String SourceString
expectSourceString value = case value of
  DecodedSourceString result -> Right result
  _ -> malformed "typed SourceString result"

fromGraphSourceString :: W.Graph -> Int -> Either String SourceString
fromGraphSourceString graph index = S.bindEither (decodeGraphValue ShapeSourceString graph index) expectSourceString

expectEvidenceRole :: Decoded -> Either String EvidenceRole
expectEvidenceRole value = case value of
  DecodedEvidenceRole result -> Right result
  _ -> malformed "typed EvidenceRole result"

fromGraphEvidenceRole :: W.Graph -> Int -> Either String EvidenceRole
fromGraphEvidenceRole graph index = S.bindEither (decodeGraphValue ShapeEvidenceRole graph index) expectEvidenceRole

expectSExpr :: Decoded -> Either String SExpr
expectSExpr value = case value of
  DecodedSExpr result -> Right result
  _ -> malformed "typed SExpr result"

fromGraphSExpr :: W.Graph -> Int -> Either String SExpr
fromGraphSExpr graph index = S.bindEither (decodeGraphValue ShapeSExpr graph index) expectSExpr

expectSPattern :: Decoded -> Either String SPattern
expectSPattern value = case value of
  DecodedSPattern result -> Right result
  _ -> malformed "typed SPattern result"

fromGraphSPattern :: W.Graph -> Int -> Either String SPattern
fromGraphSPattern graph index = S.bindEither (decodeGraphValue ShapeSPattern graph index) expectSPattern

expectSAlternative :: Decoded -> Either String SAlternative
expectSAlternative value = case value of
  DecodedSAlternative result -> Right result
  _ -> malformed "typed SAlternative result"

fromGraphSAlternative :: W.Graph -> Int -> Either String SAlternative
fromGraphSAlternative graph index = S.bindEither (decodeGraphValue ShapeSAlternative graph index) expectSAlternative

expectSStatement :: Decoded -> Either String SStatement
expectSStatement value = case value of
  DecodedSStatement result -> Right result
  _ -> malformed "typed SStatement result"

fromGraphSStatement :: W.Graph -> Int -> Either String SStatement
fromGraphSStatement graph index = S.bindEither (decodeGraphValue ShapeSStatement graph index) expectSStatement

expectSPredicate :: Decoded -> Either String SPredicate
expectSPredicate value = case value of
  DecodedSPredicate result -> Right result
  _ -> malformed "typed SPredicate result"

fromGraphSPredicate :: W.Graph -> Int -> Either String SPredicate
fromGraphSPredicate graph index = S.bindEither (decodeGraphValue ShapeSPredicate graph index) expectSPredicate

expectSClassDecl :: Decoded -> Either String SClassDecl
expectSClassDecl value = case value of
  DecodedSClassDecl result -> Right result
  _ -> malformed "typed SClassDecl result"

fromGraphSClassDecl :: W.Graph -> Int -> Either String SClassDecl
fromGraphSClassDecl graph index = S.bindEither (decodeGraphValue ShapeSClassDecl graph index) expectSClassDecl

expectSInstanceDecl :: Decoded -> Either String SInstanceDecl
expectSInstanceDecl value = case value of
  DecodedSInstanceDecl result -> Right result
  _ -> malformed "typed SInstanceDecl result"

fromGraphSInstanceDecl :: W.Graph -> Int -> Either String SInstanceDecl
fromGraphSInstanceDecl graph index = S.bindEither (decodeGraphValue ShapeSInstanceDecl graph index) expectSInstanceDecl

expectRole :: Decoded -> Either String Modules.Role
expectRole value = case value of
  DecodedRole result -> Right result
  _ -> malformed "typed Role result"

fromGraphRole :: W.Graph -> Int -> Either String Modules.Role
fromGraphRole graph index = S.bindEither (decodeGraphValue ShapeRole graph index) expectRole

expectEntity :: Decoded -> Either String Modules.Entity
expectEntity value = case value of
  DecodedEntity result -> Right result
  _ -> malformed "typed Entity result"

fromGraphEntity :: W.Graph -> Int -> Either String Modules.Entity
fromGraphEntity graph index = S.bindEither (decodeGraphValue ShapeEntity graph index) expectEntity

expectSourceSyntax :: Decoded -> Either String SourceSyntax
expectSourceSyntax value = case value of
  DecodedSourceSyntax result -> Right result
  _ -> malformed "typed SourceSyntax result"

fromGraphSourceSyntax :: W.Graph -> Int -> Either String SourceSyntax
fromGraphSourceSyntax graph index = S.bindEither (decodeGraphValue ShapeSourceSyntax graph index) expectSourceSyntax

expectSelection :: Decoded -> Either String Selection
expectSelection value = case value of
  DecodedSelection result -> Right result
  _ -> malformed "typed Selection result"

fromGraphSelection :: W.Graph -> Int -> Either String Selection
fromGraphSelection graph index = S.bindEither (decodeGraphValue ShapeSelection graph index) expectSelection

expectExport :: Decoded -> Either String Export
expectExport value = case value of
  DecodedExport result -> Right result
  _ -> malformed "typed Export result"

fromGraphExport :: W.Graph -> Int -> Either String Export
fromGraphExport graph index = S.bindEither (decodeGraphValue ShapeExport graph index) expectExport

expectMembers :: Decoded -> Either String Members
expectMembers value = case value of
  DecodedMembers result -> Right result
  _ -> malformed "typed Members result"

fromGraphMembers :: W.Graph -> Int -> Either String Members
fromGraphMembers graph index = S.bindEither (decodeGraphValue ShapeMembers graph index) expectMembers

expectImport :: Decoded -> Either String Import
expectImport value = case value of
  DecodedImport result -> Right result
  _ -> malformed "typed Import result"

fromGraphImport :: W.Graph -> Int -> Either String Import
fromGraphImport graph index = S.bindEither (decodeGraphValue ShapeImport graph index) expectImport

expectSourceModule :: Decoded -> Either String SourceModule
expectSourceModule value = case value of
  DecodedSourceModule result -> Right result
  _ -> malformed "typed SourceModule result"

fromGraphSourceModule :: W.Graph -> Int -> Either String SourceModule
fromGraphSourceModule graph index = S.bindEither (decodeGraphValue ShapeSourceModule graph index) expectSourceModule

expectSProgram :: Decoded -> Either String SProgram
expectSProgram value = case value of
  DecodedSProgram result -> Right result
  _ -> malformed "typed SProgram result"

fromGraphSProgram :: W.Graph -> Int -> Either String SProgram
fromGraphSProgram graph index = S.bindEither (decodeGraphValue ShapeSProgram graph index) expectSProgram

expectUnitInterface :: Decoded -> Either String Separate.UnitInterface
expectUnitInterface value = case value of
  DecodedUnitInterface result -> Right result
  _ -> malformed "typed UnitInterface result"

fromGraphUnitInterface :: W.Graph -> Int -> Either String Separate.UnitInterface
fromGraphUnitInterface graph index = S.bindEither (decodeGraphValue ShapeUnitInterface graph index) expectUnitInterface

expectCrateInterfaceFields :: Decoded -> Either String CrateInterfaceFields
expectCrateInterfaceFields value = case value of
  DecodedCrateInterfaceFields result -> Right result
  _ -> malformed "typed CrateInterfaceFields result"

fromGraphCrateInterfaceFields :: W.Graph -> Int -> Either String CrateInterfaceFields
fromGraphCrateInterfaceFields graph index = S.bindEither (decodeGraphValue ShapeCrateInterfaceFields graph index) expectCrateInterfaceFields

expectCrateObjectFields :: Decoded -> Either String CrateObjectFields
expectCrateObjectFields value = case value of
  DecodedCrateObjectFields result -> Right result
  _ -> malformed "typed CrateObjectFields result"

fromGraphCrateObjectFields :: W.Graph -> Int -> Either String CrateObjectFields
fromGraphCrateObjectFields graph index = S.bindEither (decodeGraphValue ShapeCrateObjectFields graph index) expectCrateObjectFields

expectPrimitive :: Decoded -> Either String Primitive
expectPrimitive value = case value of
  DecodedPrimitive result -> Right result
  _ -> malformed "typed Primitive result"

fromGraphPrimitive :: W.Graph -> Int -> Either String Primitive
fromGraphPrimitive graph index = S.bindEither (decodeGraphValue ShapePrimitive graph index) expectPrimitive

expectInterfaceInstance :: Decoded -> Either String SInstanceDecl
expectInterfaceInstance value = case value of
  DecodedInterfaceInstance result -> Right result
  _ -> malformed "typed InterfaceInstance result"

fromGraphInterfaceInstance :: W.Graph -> Int -> Either String SInstanceDecl
fromGraphInterfaceInstance graph index = S.bindEither (decodeGraphValue ShapeInterfaceInstance graph index) expectInterfaceInstance

expectRawUnitObject :: Decoded -> Either String Separate.UnitObject
expectRawUnitObject value = case value of
  DecodedRawUnitObject result -> Right result
  _ -> malformed "typed RawUnitObject result"

fromGraphRawUnitObject :: W.Graph -> Int -> Either String Separate.UnitObject
fromGraphRawUnitObject graph index = S.bindEither (decodeGraphValue ShapeRawUnitObject graph index) expectRawUnitObject

expectDataContext :: Decoded -> Either String [DataDecl]
expectDataContext value = case value of
  DecodedDataContext result -> Right result
  _ -> malformed "typed DataContext result"

fromGraphDataContext :: W.Graph -> Int -> Either String [DataDecl]
fromGraphDataContext graph index = S.bindEither (decodeGraphValue ShapeDataContext graph index) expectDataContext

expectSlot :: forall d. Decoded -> Either String (V.Index d)
expectSlot value = do
  n <- expectInt value
  if n < 0 then malformed "negative index slot" else Right (V.fromInt n)

expectBinder :: Decoded -> Either String Binder
expectBinder value = case value of
  DecodedBinder result -> Right result
  _ -> malformed "typed Binder result"

fromGraphBinder :: W.Graph -> Int -> Either String Binder
fromGraphBinder graph index = S.bindEither (decodeGraphValue ShapeBinder graph index) expectBinder

expectTermRef :: Decoded -> Either String TermRef
expectTermRef value = case value of
  DecodedTermRef result -> Right result
  _ -> malformed "typed TermRef result"

fromGraphTermRef :: W.Graph -> Int -> Either String TermRef
fromGraphTermRef graph index = S.bindEither (decodeGraphValue ShapeTermRef graph index) expectTermRef

expectScopeOwner :: Decoded -> Either String ScopeOwner
expectScopeOwner value = case value of
  DecodedScopeOwner result -> Right result
  _ -> malformed "typed ScopeOwner result"

fromGraphScopeOwner :: W.Graph -> Int -> Either String ScopeOwner
fromGraphScopeOwner graph index = S.bindEither (decodeGraphValue ShapeScopeOwner graph index) expectScopeOwner

expectCandidateEnvironment :: Decoded -> Either String CandidateEnvironment
expectCandidateEnvironment value = case value of
  DecodedCandidateEnvironment result -> Right result
  _ -> malformed "typed CandidateEnvironment result"

fromGraphCandidateEnvironment :: W.Graph -> Int -> Either String CandidateEnvironment
fromGraphCandidateEnvironment graph index = S.bindEither (decodeGraphValue ShapeCandidateEnvironment graph index) expectCandidateEnvironment

expectFrontendMetadata :: Decoded -> Either String Modules.FrontendMetadata
expectFrontendMetadata value = case value of
  DecodedFrontendMetadata result -> Right result
  _ -> malformed "typed FrontendMetadata result"

fromGraphFrontendMetadata :: W.Graph -> Int -> Either String Modules.FrontendMetadata
fromGraphFrontendMetadata graph index = S.bindEither (decodeGraphValue ShapeFrontendMetadata graph index) expectFrontendMetadata

expectFixity :: Decoded -> Either String Fixity
expectFixity value = case value of
  DecodedFixity result -> Right result
  _ -> malformed "typed Fixity result"

fromGraphFixity :: W.Graph -> Int -> Either String Fixity
fromGraphFixity graph index = S.bindEither (decodeGraphValue ShapeFixity graph index) expectFixity

expectTypeSynonymDecl :: Decoded -> Either String TypeSynonymDecl
expectTypeSynonymDecl value = case value of
  DecodedTypeSynonymDecl result -> Right result
  _ -> malformed "typed TypeSynonymDecl result"

fromGraphTypeSynonymDecl :: W.Graph -> Int -> Either String TypeSynonymDecl
fromGraphTypeSynonymDecl graph index = S.bindEither (decodeGraphValue ShapeTypeSynonymDecl graph index) expectTypeSynonymDecl

expectSInfixItem :: Decoded -> Either String SInfixItem
expectSInfixItem value = case value of
  DecodedSInfixItem result -> Right result
  _ -> malformed "typed SInfixItem result"

fromGraphSInfixItem :: W.Graph -> Int -> Either String SInfixItem
fromGraphSInfixItem graph index = S.bindEither (decodeGraphValue ShapeSInfixItem graph index) expectSInfixItem

expectFixityDecl :: Decoded -> Either String FixityDecl
expectFixityDecl value = case value of
  DecodedFixityDecl result -> Right result
  _ -> malformed "typed FixityDecl result"

fromGraphFixityDecl :: W.Graph -> Int -> Either String FixityDecl
fromGraphFixityDecl graph index = S.bindEither (decodeGraphValue ShapeFixityDecl graph index) expectFixityDecl

expectRecordFieldDecl :: Decoded -> Either String RecordFieldDecl
expectRecordFieldDecl value = case value of
  DecodedRecordFieldDecl result -> Right result
  _ -> malformed "typed RecordFieldDecl result"

fromGraphRecordFieldDecl :: W.Graph -> Int -> Either String RecordFieldDecl
fromGraphRecordFieldDecl graph index = S.bindEither (decodeGraphValue ShapeRecordFieldDecl graph index) expectRecordFieldDecl

expectSourceFrontendDecls :: Decoded -> Either String SourceFrontendDecls
expectSourceFrontendDecls value = case value of
  DecodedSourceFrontendDecls result -> Right result
  _ -> malformed "typed SourceFrontendDecls result"

fromGraphSourceFrontendDecls :: W.Graph -> Int -> Either String SourceFrontendDecls
fromGraphSourceFrontendDecls graph index = S.bindEither (decodeGraphValue ShapeSourceFrontendDecls graph index) expectSourceFrontendDecls

expectList :: forall a. (Decoded -> Either String a) -> Decoded -> Either String [a]
expectList decode value = case value of
  DecodedList values -> expectListAt decode values []
  _ -> malformed "typed list result"

expectListAt :: forall a. (Decoded -> Either String a) -> [Decoded] -> [a] -> Either String [a]
expectListAt decode values acc = case values of
  [] -> Right (S.reverse acc)
  value : rest -> do
    result <- decode value
    expectListAt decode rest (result : acc)

expectMaybe :: forall a. (Decoded -> Either String a) -> Decoded -> Either String (Maybe a)
expectMaybe decode value = case value of
  DecodedNothing -> Right Nothing
  DecodedJust item -> S.mapEither Just (decode item)
  _ -> malformed "typed Maybe result"

expectPair ::
  forall a b.
  (Decoded -> Either String a) ->
  (Decoded -> Either String b) ->
  Decoded ->
  Either String (a, b)
expectPair decodeA decodeB value = case value of
  DecodedPair a b -> do
    resultA <- decodeA a
    resultB <- decodeB b
    Right (resultA, resultB)
  _ -> malformed "typed pair result"

expectTriple ::
  forall a b c.
  (Decoded -> Either String a) ->
  (Decoded -> Either String b) ->
  (Decoded -> Either String c) ->
  Decoded ->
  Either String (a, b, c)
expectTriple decodeA decodeB decodeC value = case value of
  DecodedTriple a b c -> do
    resultA <- decodeA a
    resultB <- decodeB b
    resultC <- decodeC c
    Right (resultA, resultB, resultC)
  _ -> malformed "typed triple result"

fromGraphTextList :: W.Graph -> Int -> Either String [String]
fromGraphTextList graph index =
  S.bindEither (decodeGraphValue (ShapeList ShapeText) graph index) (expectList expectText)

decodeOne ::
  Int ->
  DecodeShape ->
  DecodeView ->
  [DecodeTask] ->
  [Decoded] ->
  Map (DecodeShape, Int) Decoded ->
  Either String [Decoded]
decodeOne remaining shape value rest values memo =
  decodeShapeWork remaining shape value rest values (OrderedMemo memo)

decodeShapeWork :: Int -> DecodeShape -> DecodeView -> [DecodeTask] -> [Decoded] -> DecodeMemo -> Either String [Decoded]
decodeShapeWork = decodeShapeUsing decodeWork

decodeShapeUsing ::
  forall a.
  (Int -> [DecodeTask] -> [Decoded] -> DecodeMemo -> Either String a) ->
  Int ->
  DecodeShape ->
  DecodeView ->
  [DecodeTask] ->
  [Decoded] ->
  DecodeMemo ->
  Either String a
decodeShapeUsing decodeTasks remaining shape value rest values memo =
  let scheduleFields = scheduleUsing decodeTasks
   in case shape of
        ShapeInt -> case value of
          ViewInt number -> decodeTasks remaining rest (DecodedInt number : values) memo
          _ -> malformed "Int"
        ShapeText -> case value of
          ViewText text -> decodeTasks remaining rest (DecodedText text : values) memo
          _ -> malformed "String"
        ShapeDouble -> case value of
          ViewBits bits -> decodeTasks remaining rest (DecodedDouble (doubleFromBits bits) : values) memo
          _ -> malformed "Float64"
        ShapeBool -> case value of
          ViewNode tag [] ->
            if tag == 6
              then decodeTasks remaining rest (DecodedBool False : values) memo
              else
                if tag == 7
                  then decodeTasks remaining rest (DecodedBool True : values) memo
                  else malformed "Bool tag"
          _ -> malformed "Bool"
        ShapeList item -> case value of
          ViewNode tag fields ->
            if tag == 1
              then
                decodeTasks
                  remaining
                  (DecodeRepeated item fields : DecodeClose 1 (S.length fields) : rest)
                  values
                  memo
              else malformed "list tag"
          _ -> malformed "list"
        ShapePair a b -> case value of
          ViewNode tag [x, y] ->
            if tag == 2
              then
                scheduleFields remaining 2 [(a, x), (b, y)] rest values memo
              else malformed "pair tag"
          _ -> malformed "pair"
        ShapeTriple a b c -> case value of
          ViewNode tag [x, y, z] ->
            if tag == 3
              then
                scheduleFields remaining 3 [(a, x), (b, y), (c, z)] rest values memo
              else malformed "triple tag"
          _ -> malformed "triple"
        ShapeMaybe item -> case value of
          ViewNode tag fields ->
            if tag == 4
              then case fields of
                [] -> decodeTasks remaining rest (DecodedNothing : values) memo
                _ -> malformed "Nothing arity"
              else
                if tag == 5
                  then case fields of
                    [x] -> scheduleFields remaining 5 [(item, x)] rest values memo
                    _ -> malformed "Just arity"
                  else malformed "Maybe tag"
          _ -> malformed "Maybe"
        ShapeKind -> case value of
          ViewNode tag fields ->
            if tag == 10
              then case fields of
                [] ->
                  scheduleFields remaining 10 [] rest values memo
                _ -> malformed "Star arity"
              else
                if tag == 11
                  then case fields of
                    [x0, x1] ->
                      scheduleFields remaining 11 [(ShapeKind, x0), (ShapeKind, x1)] rest values memo
                    _ -> malformed "KArrow arity"
                  else malformed "Kind tag"
          _ -> malformed "Kind"
        ShapeFlag -> case value of
          ViewNode tag fields ->
            if tag == 12
              then case fields of
                [] ->
                  scheduleFields remaining 12 [] rest values memo
                _ -> malformed "Flexible arity"
              else
                if tag == 13
                  then case fields of
                    [] ->
                      scheduleFields remaining 13 [] rest values memo
                    _ -> malformed "Rigid arity"
                  else malformed "Flag tag"
          _ -> malformed "Flag"
        ShapeField -> case value of
          ViewNode tag fields ->
            if tag == 20
              then case fields of
                [x0] ->
                  scheduleFields remaining 20 [(ShapeText, x0)] rest values memo
                _ -> malformed "Parameter arity"
              else
                if tag == 21
                  then case fields of
                    [x0, x1] ->
                      scheduleFields remaining 21 [(ShapeField, x0), (ShapeField, x1)] rest values memo
                    _ -> malformed "Function arity"
                  else
                    if tag == 22
                      then case fields of
                        [x0, x1] ->
                          scheduleFields remaining 22 [(ShapeText, x0), (ShapeList ShapeField, x1)] rest values memo
                        _ -> malformed "Applied arity"
                      else
                        if tag == 23
                          then case fields of
                            [x0, x1] ->
                              scheduleFields remaining 23 [(ShapeField, x0), (ShapeField, x1)] rest values memo
                            _ -> malformed "Application arity"
                          else
                            if tag == 24
                              then case fields of
                                [x0, x1, x2] ->
                                  scheduleFields remaining 24 [(ShapeText, x0), (ShapeKind, x1), (ShapeField, x2)] rest values memo
                                _ -> malformed "Quantified arity"
                              else malformed "Field tag"
          _ -> malformed "Field"
        ShapeConstructorDecl -> case value of
          ViewNode tag fields ->
            if tag == 25
              then case fields of
                [x0, x1] ->
                  scheduleFields remaining 25 [(ShapeText, x0), (ShapeList ShapeField, x1)] rest values memo
                _ -> malformed "ConstructorDecl arity"
              else malformed "ConstructorDecl tag"
          _ -> malformed "ConstructorDecl"
        ShapeDataDecl -> case value of
          ViewNode tag fields ->
            if tag == 26
              then case fields of
                [x0, x1, x2] ->
                  scheduleFields remaining 26 [(ShapeText, x0), (ShapeList ShapeText, x1), (ShapeList ShapeConstructorDecl, x2)] rest values memo
                _ -> malformed "DataDecl arity"
              else
                if tag == 27
                  then case fields of
                    [x0, x1, x2] ->
                      scheduleFields remaining 27 [(ShapeText, x0), (ShapeList (ShapePair ShapeText ShapeKind), x1), (ShapeList ShapeConstructorDecl, x2)] rest values memo
                    _ -> malformed "DataDeclK arity"
                  else malformed "DataDecl tag"
          _ -> malformed "DataDecl"
        ShapeXTyVar -> case value of
          ViewNode tag fields ->
            if tag == 30
              then case fields of
                [x0] ->
                  scheduleFields remaining 30 [(ShapeInt, x0)] rest values memo
                _ -> malformed "XTyVar arity"
              else malformed "XTyVar tag"
          _ -> malformed "XTyVar"
        ShapeXName -> case value of
          ViewNode tag fields ->
            if tag == 31
              then case fields of
                [x0, x1] ->
                  decodeTasks remaining (DecodeOne ShapeInt x0 : DecodeOne ShapeText x1 : CloseXName : rest) values memo
                _ -> malformed "XName arity"
              else malformed "XName tag"
          _ -> malformed "XName"
        ShapeXType -> case value of
          ViewNode tag fields ->
            if tag == 40
              then case fields of
                [x0] ->
                  scheduleFields remaining 40 [(ShapeXTyVar, x0)] rest values memo
                _ -> malformed "XVar arity"
              else
                if tag == 41
                  then case fields of
                    [] ->
                      scheduleFields remaining 41 [] rest values memo
                    _ -> malformed "XBot arity"
                  else
                    if tag == 42
                      then case fields of
                        [x0] ->
                          scheduleFields remaining 42 [(ShapeKind, x0)] rest values memo
                        _ -> malformed "XBotKind arity"
                      else
                        if tag == 43
                          then case fields of
                            [x0, x1] ->
                              scheduleFields remaining 43 [(ShapeXType, x0), (ShapeXType, x1)] rest values memo
                            _ -> malformed "XArrow arity"
                          else
                            if tag == 44
                              then case fields of
                                [x0, x1] ->
                                  scheduleFields remaining 44 [(ShapeText, x0), (ShapeList ShapeXType, x1)] rest values memo
                                _ -> malformed "XCon arity"
                              else
                                if tag == 45
                                  then case fields of
                                    [x0, x1] ->
                                      scheduleFields remaining 45 [(ShapeXType, x0), (ShapeXType, x1)] rest values memo
                                    _ -> malformed "XApply arity"
                                  else
                                    if tag == 46
                                      then case fields of
                                        [x0, x1, x2] ->
                                          scheduleFields remaining 46 [(ShapeXTyVar, x0), (ShapeXType, x1), (ShapeXType, x2)] rest values memo
                                        _ -> malformed "XForall arity"
                                      else
                                        if tag == 96
                                          then case fields of
                                            [rows, tail] ->
                                              scheduleFields
                                                remaining
                                                96
                                                [(ShapeList ShapeInt, rows), (ShapeXType, tail)]
                                                rest
                                                values
                                                memo
                                            _ -> malformed "bounded arrow spine arity"
                                          else
                                            if tag == 99
                                              then case fields of
                                                [rows, tail] -> scheduleFields remaining 99 [(ShapeText, rows), (ShapeXType, tail)] rest values memo
                                                _ -> malformed "packed bounded arrow spine arity"
                                              else malformed "XType tag"
          _ -> malformed "XType"
        ShapeXComputation -> case value of
          ViewNode tag fields ->
            if tag == 50
              then case fields of
                [] ->
                  scheduleFields remaining 50 [] rest values memo
                _ -> malformed "XRefl arity"
              else
                if tag == 51
                  then case fields of
                    [x0] ->
                      scheduleFields remaining 51 [(ShapeXType, x0)] rest values memo
                    _ -> malformed "XBottom arity"
                  else
                    if tag == 52
                      then case fields of
                        [x0] ->
                          scheduleFields remaining 52 [(ShapeXTyVar, x0)] rest values memo
                        _ -> malformed "XHyp arity"
                      else
                        if tag == 53
                          then case fields of
                            [x0] ->
                              scheduleFields remaining 53 [(ShapeXComputation, x0)] rest values memo
                            _ -> malformed "XInner arity"
                          else
                            if tag == 54
                              then case fields of
                                [x0, x1] ->
                                  scheduleFields remaining 54 [(ShapeXTyVar, x0), (ShapeXComputation, x1)] rest values memo
                                _ -> malformed "XOuter arity"
                              else
                                if tag == 55
                                  then case fields of
                                    [] ->
                                      scheduleFields remaining 55 [] rest values memo
                                    _ -> malformed "XElim arity"
                                  else
                                    if tag == 56
                                      then case fields of
                                        [x0] ->
                                          scheduleFields remaining 56 [(ShapeXTyVar, x0)] rest values memo
                                        _ -> malformed "XIntro arity"
                                      else
                                        if tag == 57
                                          then case fields of
                                            [x0, x1] ->
                                              scheduleFields remaining 57 [(ShapeXTyVar, x0), (ShapeKind, x1)] rest values memo
                                            _ -> malformed "XIntroKind arity"
                                          else
                                            if tag == 58
                                              then case fields of
                                                [x0, x1] ->
                                                  decodeTasks remaining (DecodeOne ShapeXComputation x0 : DecodeOne ShapeXComputation x1 : CloseXThen : rest) values memo
                                                _ -> malformed "XThen arity"
                                              else malformed "XComputation tag"
          _ -> malformed "XComputation"
        ShapeXTerm -> case value of
          ViewPattern term -> decodeTasks remaining rest (DecodedXTerm term : values) memo
          ViewNode tag fields ->
            if tag == 70
              then case fields of
                [x0] ->
                  decodeTasks remaining (DecodeOne ShapeXName x0 : CloseXVar : rest) values memo
                _ -> malformed "XVarTerm arity"
              else
                if tag == 71
                  then case fields of
                    [x0, x1, x2] ->
                      decodeTasks remaining (DecodeOne ShapeXName x0 : DecodeOne ShapeXType x1 : DecodeOne ShapeXTerm x2 : CloseXAbs : rest) values memo
                    _ -> malformed "XAbs arity"
                  else
                    if tag == 72
                      then case fields of
                        [x0, x1] ->
                          decodeTasks remaining (DecodeOne ShapeXTerm x0 : DecodeOne ShapeXTerm x1 : CloseXApp : rest) values memo
                        _ -> malformed "XApp arity"
                      else
                        if tag == 73
                          then case fields of
                            [x0, x1, x2] ->
                              decodeTasks remaining (DecodeOne ShapeXTyVar x0 : DecodeOne ShapeXType x1 : DecodeOne ShapeXTerm x2 : CloseXTypeAbs : rest) values memo
                            _ -> malformed "XTypeAbs arity"
                          else
                            if tag == 74
                              then case fields of
                                [x0, x1] ->
                                  decodeTasks remaining (DecodeOne ShapeXTerm x0 : DecodeOne ShapeXComputation x1 : CloseXTypeApp : rest) values memo
                                _ -> malformed "XTypeApp arity"
                              else
                                if tag == 75
                                  then case fields of
                                    [x0, x1, x2] ->
                                      decodeTasks remaining (DecodeOne ShapeXName x0 : DecodeOne ShapeXTerm x1 : DecodeOne ShapeXTerm x2 : CloseXLet : rest) values memo
                                    _ -> malformed "XLet arity"
                                  else
                                    if tag == 76
                                      then case fields of
                                        [x0, x1] ->
                                          scheduleFields remaining 76 [(ShapeList (ShapeTriple ShapeXName ShapeXType ShapeXTerm), x0), (ShapeXTerm, x1)] rest values memo
                                        _ -> malformed "XLetRec arity"
                                      else
                                        if tag == 77
                                          then case fields of
                                            [x0] ->
                                              scheduleFields remaining 77 [(ShapeInt, x0)] rest values memo
                                            _ -> malformed "XIntTerm arity"
                                          else
                                            if tag == 78
                                              then case fields of
                                                [x0] ->
                                                  scheduleFields remaining 78 [(ShapeDouble, x0)] rest values memo
                                                _ -> malformed "XDoubleTerm arity"
                                              else
                                                if tag == 79
                                                  then case fields of
                                                    [x0] ->
                                                      scheduleFields remaining 79 [(ShapeBool, x0)] rest values memo
                                                    _ -> malformed "XBoolTerm arity"
                                                  else
                                                    if tag == 80
                                                      then case fields of
                                                        [x0] ->
                                                          scheduleFields remaining 80 [(ShapeText, x0)] rest values memo
                                                        _ -> malformed "XStringTerm arity"
                                                      else
                                                        if tag == 81
                                                          then case fields of
                                                            [x0, x1] ->
                                                              scheduleFields remaining 81 [(ShapePrimitive, x0), (ShapeList ShapeXType, x1)] rest values memo
                                                            _ -> malformed "XPrimitive arity"
                                                          else
                                                            if tag == 82
                                                              then case fields of
                                                                [x0, x1] ->
                                                                  scheduleFields remaining 82 [(ShapeText, x0), (ShapeList ShapeXType, x1)] rest values memo
                                                                _ -> malformed "XConstructor arity"
                                                              else
                                                                if tag == 83
                                                                  then case fields of
                                                                    [x0, x1, x2] ->
                                                                      scheduleFields remaining 83 [(ShapeXTerm, x0), (ShapeXType, x1), (ShapeList ShapeXAlternative, x2)] rest values memo
                                                                    _ -> malformed "XCase arity"
                                                                  else
                                                                    if tag == 84
                                                                      then case fields of
                                                                        [x0, x1] ->
                                                                          scheduleFields remaining 84 [(ShapeList ShapeDataDecl, x0), (ShapeXTerm, x1)] rest values memo
                                                                        _ -> malformed "XWithData arity"
                                                                      else
                                                                        if tag == 93
                                                                          then case fields of
                                                                            [name, table, types, indices, literals] ->
                                                                              scheduleFields
                                                                                remaining
                                                                                93
                                                                                [ (ShapeXName, name),
                                                                                  (ShapeList ShapeXTerm, table),
                                                                                  (ShapeText, types),
                                                                                  (ShapeText, indices),
                                                                                  (ShapeText, literals)
                                                                                ]
                                                                                rest
                                                                                values
                                                                                memo
                                                                            _ -> malformed "packed instantiation arity"
                                                                          else
                                                                            if tag == 94
                                                                              then case fields of
                                                                                [rows, selected] ->
                                                                                  scheduleFields
                                                                                    remaining
                                                                                    94
                                                                                    [ (ShapeList (ShapeTriple ShapeXName ShapeXTyVar (ShapeMaybe ShapeXTyVar)), rows),
                                                                                      (ShapeXName, selected)
                                                                                    ]
                                                                                    rest
                                                                                    values
                                                                                    memo
                                                                                _ -> malformed "XProjection arity"
                                                                              else
                                                                                if tag == 95
                                                                                  then case fields of
                                                                                    [head, rows] ->
                                                                                      scheduleFields
                                                                                        remaining
                                                                                        95
                                                                                        [(ShapeXName, head), (ShapeList (ShapeTriple ShapeText ShapeBool ShapeXTerm), rows)]
                                                                                        rest
                                                                                        values
                                                                                        memo
                                                                                    _ -> malformed "XInstantiationSpine arity"
                                                                                  else
                                                                                    if tag == 97
                                                                                      then case fields of
                                                                                        [hints, ids, selected] ->
                                                                                          scheduleFields
                                                                                            remaining
                                                                                            97
                                                                                            [(ShapeList ShapeText, hints), (ShapeList ShapeInt, ids), (ShapeXName, selected)]
                                                                                            rest
                                                                                            values
                                                                                            memo
                                                                                        _ -> malformed "packed projection arity"
                                                                                      else
                                                                                        if tag == 98
                                                                                          then case fields of
                                                                                            [hints, ids, selected] ->
                                                                                              scheduleFields
                                                                                                remaining
                                                                                                98
                                                                                                [(ShapeText, hints), (ShapeText, ids), (ShapeXName, selected)]
                                                                                                rest
                                                                                                values
                                                                                                memo
                                                                                            _ -> malformed "projection text columns arity"
                                                                                          else malformed "XTerm tag"
          _ -> malformed "XTerm"
        ShapeXPattern -> case value of
          ViewNode tag fields ->
            if tag == 90
              then case fields of
                [x0, x1] ->
                  scheduleFields remaining 90 [(ShapeText, x0), (ShapeList (ShapeMaybe ShapeXName), x1)] rest values memo
                _ -> malformed "XConstructorPattern arity"
              else
                if tag == 91
                  then case fields of
                    [x0] ->
                      scheduleFields remaining 91 [(ShapeMaybe ShapeXName, x0)] rest values memo
                    _ -> malformed "XDefaultPattern arity"
                  else malformed "XPattern tag"
          _ -> malformed "XPattern"
        ShapeXAlternative -> case value of
          ViewNode tag fields ->
            if tag == 92
              then case fields of
                [x0, x1] ->
                  scheduleFields remaining 92 [(ShapeXPattern, x0), (ShapeXTerm, x1)] rest values memo
                _ -> malformed "XAlternative arity"
              else malformed "XAlternative tag"
          _ -> malformed "XAlternative"
        ShapeSType -> case value of
          ViewNode tag fields ->
            if tag == 100
              then case fields of
                [x0] ->
                  scheduleFields remaining 100 [(ShapeText, x0)] rest values memo
                _ -> malformed "STVar arity"
              else
                if tag == 101
                  then case fields of
                    [] ->
                      scheduleFields remaining 101 [] rest values memo
                    _ -> malformed "SBottom arity"
                  else
                    if tag == 102
                      then case fields of
                        [x0] ->
                          scheduleFields remaining 102 [(ShapeKind, x0)] rest values memo
                        _ -> malformed "SBottomKind arity"
                      else
                        if tag == 103
                          then case fields of
                            [x0, x1] ->
                              scheduleFields remaining 103 [(ShapeSType, x0), (ShapeSType, x1)] rest values memo
                            _ -> malformed "SArrow arity"
                          else
                            if tag == 104
                              then case fields of
                                [x0, x1] ->
                                  scheduleFields remaining 104 [(ShapeText, x0), (ShapeList ShapeSType, x1)] rest values memo
                                _ -> malformed "SCon arity"
                              else
                                if tag == 105
                                  then case fields of
                                    [x0, x1] ->
                                      scheduleFields remaining 105 [(ShapeSType, x0), (ShapeSType, x1)] rest values memo
                                    _ -> malformed "STypeApp arity"
                                  else
                                    if tag == 106
                                      then case fields of
                                        [x0, x1, x2, x3] ->
                                          scheduleFields remaining 106 [(ShapeFlag, x0), (ShapeText, x1), (ShapeSType, x2), (ShapeSType, x3)] rest values memo
                                        _ -> malformed "SForall arity"
                                      else
                                        if tag == 107
                                          then case fields of
                                            [x0, x1] ->
                                              scheduleFields remaining 107 [(ShapeList ShapeSPredicate, x0), (ShapeSType, x1)] rest values memo
                                            _ -> malformed "SQualified arity"
                                          else malformed "SType tag"
          _ -> malformed "SType"
        ShapeSAnnotation -> case value of
          ViewNode tag fields ->
            if tag == 110
              then case fields of
                [x0, x1] ->
                  scheduleFields remaining 110 [(ShapeList ShapeText, x0), (ShapeSType, x1)] rest values memo
                _ -> malformed "SAnnotation arity"
              else malformed "SAnnotation tag"
          _ -> malformed "SAnnotation"
        ShapeRecursiveMode -> case value of
          ViewNode tag fields ->
            if tag == 111
              then case fields of
                [] ->
                  scheduleFields remaining 111 [] rest values memo
                _ -> malformed "InferRecursive arity"
              else
                if tag == 112
                  then case fields of
                    [x0] ->
                      scheduleFields remaining 112 [(ShapeSAnnotation, x0)] rest values memo
                    _ -> malformed "CheckRecursive arity"
                  else malformed "RecursiveMode tag"
          _ -> malformed "RecursiveMode"
        ShapeSourceSpan -> case value of
          ViewNode tag fields ->
            if tag == 113
              then case fields of
                [x0, x1, x2, x3, x4, x5, x6] ->
                  scheduleFields remaining 113 [(ShapeText, x0), (ShapeText, x1), (ShapeText, x2), (ShapeInt, x3), (ShapeInt, x4), (ShapeInt, x5), (ShapeInt, x6)] rest values memo
                _ -> malformed "SourceSpan arity"
              else malformed "SourceSpan tag"
          _ -> malformed "SourceSpan"
        ShapeSourceString -> case value of
          ViewNode tag fields ->
            if tag == 114
              then case fields of
                [x0] ->
                  scheduleFields remaining 114 [(ShapeText, x0)] rest values memo
                _ -> malformed "ScalarString arity"
              else
                if tag == 115
                  then case fields of
                    [x0] ->
                      scheduleFields remaining 115 [(ShapeList ShapeInt, x0)] rest values memo
                    _ -> malformed "CharString arity"
                  else malformed "SourceString tag"
          _ -> malformed "SourceString"
        ShapeEvidenceRole -> case value of
          ViewNode tag fields ->
            if tag == 116
              then case fields of
                [] ->
                  scheduleFields remaining 116 [] rest values memo
                _ -> malformed "GivenEvidence arity"
              else
                if tag == 117
                  then case fields of
                    [] ->
                      scheduleFields remaining 117 [] rest values memo
                    _ -> malformed "SuperclassEvidence arity"
                  else
                    if tag == 118
                      then case fields of
                        [] ->
                          scheduleFields remaining 118 [] rest values memo
                        _ -> malformed "InstanceEvidence arity"
                      else malformed "EvidenceRole tag"
          _ -> malformed "EvidenceRole"
        ShapeSExpr -> case value of
          ViewNode tag fields ->
            if tag == 120
              then case fields of
                [x0] ->
                  scheduleFields remaining 120 [(ShapeText, x0)] rest values memo
                _ -> malformed "SVar arity"
              else
                if tag == 121
                  then case fields of
                    [x0] ->
                      scheduleFields remaining 121 [(ShapeText, x0)] rest values memo
                    _ -> malformed "SConstructor arity"
                  else
                    if tag == 122
                      then case fields of
                        [x0, x1, x2] ->
                          scheduleFields remaining 122 [(ShapeText, x0), (ShapeMaybe ShapeSAnnotation, x1), (ShapeSExpr, x2)] rest values memo
                        _ -> malformed "SLam arity"
                      else
                        if tag == 123
                          then case fields of
                            [x0, x1] ->
                              scheduleFields remaining 123 [(ShapeSExpr, x0), (ShapeSExpr, x1)] rest values memo
                            _ -> malformed "SApp arity"
                          else
                            if tag == 124
                              then case fields of
                                [x0, x1, x2] ->
                                  scheduleFields remaining 124 [(ShapeText, x0), (ShapeSExpr, x1), (ShapeSExpr, x2)] rest values memo
                                _ -> malformed "SLet arity"
                              else
                                if tag == 125
                                  then case fields of
                                    [x0, x1] ->
                                      scheduleFields remaining 125 [(ShapeSExpr, x0), (ShapeSAnnotation, x1)] rest values memo
                                    _ -> malformed "SAnn arity"
                                  else
                                    if tag == 126
                                      then case fields of
                                        [x0, x1] ->
                                          scheduleFields remaining 126 [(ShapeSExpr, x0), (ShapeSAnnotation, x1)] rest values memo
                                        _ -> malformed "SSignature arity"
                                      else
                                        if tag == 127
                                          then case fields of
                                            [x0] ->
                                              scheduleFields remaining 127 [(ShapeInt, x0)] rest values memo
                                            _ -> malformed "SIntLit arity"
                                          else
                                            if tag == 128
                                              then case fields of
                                                [x0] ->
                                                  scheduleFields remaining 128 [(ShapeDouble, x0)] rest values memo
                                                _ -> malformed "SDoubleLit arity"
                                              else
                                                if tag == 129
                                                  then case fields of
                                                    [x0] ->
                                                      scheduleFields remaining 129 [(ShapeBool, x0)] rest values memo
                                                    _ -> malformed "SBoolLit arity"
                                                  else
                                                    if tag == 130
                                                      then case fields of
                                                        [x0] ->
                                                          scheduleFields remaining 130 [(ShapeText, x0)] rest values memo
                                                        _ -> malformed "SStringLit arity"
                                                      else
                                                        if tag == 131
                                                          then case fields of
                                                            [x0] ->
                                                              scheduleFields remaining 131 [(ShapePrimitive, x0)] rest values memo
                                                            _ -> malformed "SPrimitive arity"
                                                          else
                                                            if tag == 132
                                                              then case fields of
                                                                [x0, x1] ->
                                                                  scheduleFields remaining 132 [(ShapeSExpr, x0), (ShapeList ShapeSAlternative, x1)] rest values memo
                                                                _ -> malformed "SCase arity"
                                                              else
                                                                if tag == 133
                                                                  then case fields of
                                                                    [x0, x1] ->
                                                                      scheduleFields remaining 133 [(ShapeList ShapeSStatement, x0), (ShapeSExpr, x1)] rest values memo
                                                                    _ -> malformed "SDo arity"
                                                                  else
                                                                    if tag == 134
                                                                      then case fields of
                                                                        [x0] ->
                                                                          scheduleFields remaining 134 [(ShapeList (ShapePair (ShapeList ShapeSPattern) ShapeSExpr), x0)] rest values memo
                                                                        _ -> malformed "SEquations arity"
                                                                      else
                                                                        if tag == 135
                                                                          then case fields of
                                                                            [x0, x1] ->
                                                                              scheduleFields remaining 135 [(ShapeList (ShapeTriple ShapeText ShapeRecursiveMode ShapeSExpr), x0), (ShapeSExpr, x1)] rest values memo
                                                                            _ -> malformed "SLetRec arity"
                                                                          else
                                                                            if tag == 136
                                                                              then case fields of
                                                                                [x0, x1] ->
                                                                                  scheduleFields remaining 136 [(ShapeText, x0), (ShapeList (ShapePair ShapeEvidenceRole ShapeText), x1)] rest values memo
                                                                                _ -> malformed "SWanted arity"
                                                                              else
                                                                                if tag == 137
                                                                                  then case fields of
                                                                                    [x0, x1] ->
                                                                                      scheduleFields remaining 137 [(ShapeSType, x0), (ShapeSExpr, x1)] rest values memo
                                                                                    _ -> malformed "SChecked arity"
                                                                                  else
                                                                                    if tag == 138
                                                                                      then case fields of
                                                                                        [x0] ->
                                                                                          scheduleFields remaining 138 [(ShapeSExpr, x0)] rest values memo
                                                                                        _ -> malformed "SSourceDefinition arity"
                                                                                      else
                                                                                        if tag == 139
                                                                                          then case fields of
                                                                                            [x0, x1, x2] ->
                                                                                              scheduleFields remaining 139 [(ShapeText, x0), (ShapeSourceSpan, x1), (ShapeSExpr, x2)] rest values memo
                                                                                            _ -> malformed "SCallSite arity"
                                                                                          else
                                                                                            if tag == 140
                                                                                              then case fields of
                                                                                                [x0, x1, x2, x3, x4] ->
                                                                                                  scheduleFields remaining 140 [(ShapeSPattern, x0), (ShapeSExpr, x1), (ShapeSExpr, x2), (ShapeSExpr, x3), (ShapeSExpr, x4)] rest values memo
                                                                                                _ -> malformed "SSharedBind arity"
                                                                                              else
                                                                                                if tag == 141
                                                                                                  then case fields of
                                                                                                    [x0, x1] ->
                                                                                                      scheduleFields remaining 141 [(ShapeSExpr, x0), (ShapeList (ShapePair ShapeSInfixItem ShapeSExpr), x1)] rest values memo
                                                                                                    _ -> malformed "SInfixChain arity"
                                                                                                  else
                                                                                                    if tag == 142
                                                                                                      then case fields of
                                                                                                        [x0, x1] ->
                                                                                                          scheduleFields remaining 142 [(ShapeSExpr, x0), (ShapeSInfixItem, x1)] rest values memo
                                                                                                        _ -> malformed "SLeftSection arity"
                                                                                                      else
                                                                                                        if tag == 143
                                                                                                          then case fields of
                                                                                                            [x0, x1] ->
                                                                                                              scheduleFields remaining 143 [(ShapeSInfixItem, x0), (ShapeSExpr, x1)] rest values memo
                                                                                                            _ -> malformed "SRightSection arity"
                                                                                                          else
                                                                                                            if tag == 144
                                                                                                              then case fields of
                                                                                                                [x0] ->
                                                                                                                  scheduleFields remaining 144 [(ShapeSExpr, x0)] rest values memo
                                                                                                                _ -> malformed "SUnaryNeg arity"
                                                                                                              else
                                                                                                                if tag == 145
                                                                                                                  then case fields of
                                                                                                                    [x0, x1] ->
                                                                                                                      scheduleFields remaining 145 [(ShapeText, x0), (ShapeList (ShapePair ShapeText ShapeSExpr), x1)] rest values memo
                                                                                                                    _ -> malformed "SRecordConstruct arity"
                                                                                                                  else
                                                                                                                    if tag == 146
                                                                                                                      then case fields of
                                                                                                                        [x0, x1] ->
                                                                                                                          scheduleFields remaining 146 [(ShapeSExpr, x0), (ShapeList (ShapePair ShapeText ShapeSExpr), x1)] rest values memo
                                                                                                                        _ -> malformed "SRecordUpdate arity"
                                                                                                                      else
                                                                                                                        if tag == 147
                                                                                                                          then case fields of
                                                                                                                            [x0, x1, x2] ->
                                                                                                                              scheduleFields remaining 147 [(ShapeSExpr, x0), (ShapeSExpr, x1), (ShapeSExpr, x2)] rest values memo
                                                                                                                            _ -> malformed "SGuard arity"
                                                                                                                          else
                                                                                                                            if tag == 148
                                                                                                                              then case fields of
                                                                                                                                [] ->
                                                                                                                                  scheduleFields remaining 148 [] rest values memo
                                                                                                                                _ -> malformed "SGuardFail arity"
                                                                                                                              else
                                                                                                                                if tag == 149
                                                                                                                                  then case fields of
                                                                                                                                    [x0, x1] ->
                                                                                                                                      scheduleFields remaining 149 [(ShapeList ShapeFixityDecl, x0), (ShapeSExpr, x1)] rest values memo
                                                                                                                                    _ -> malformed "SFixityScope arity"
                                                                                                                                  else
                                                                                                                                    if tag == 260
                                                                                                                                      then case fields of
                                                                                                                                        [x0, x1, x2] ->
                                                                                                                                          scheduleFields remaining 260 [(ShapeBinder, x0), (ShapeMaybe ShapeSAnnotation, x1), (ShapeSExpr, x2)] rest values memo
                                                                                                                                        _ -> malformed "SLocalLambda arity"
                                                                                                                                      else
                                                                                                                                        if tag == 261
                                                                                                                                          then case fields of
                                                                                                                                            [x0, x1, x2] ->
                                                                                                                                              scheduleFields remaining 261 [(ShapeBinder, x0), (ShapeSExpr, x1), (ShapeSExpr, x2)] rest values memo
                                                                                                                                            _ -> malformed "SLocalLet arity"
                                                                                                                                          else
                                                                                                                                            if tag == 262
                                                                                                                                              then case fields of
                                                                                                                                                [x0, x1] ->
                                                                                                                                                  scheduleFields remaining 262 [(ShapeList (ShapeTriple ShapeBinder ShapeRecursiveMode ShapeSExpr), x0), (ShapeSExpr, x1)] rest values memo
                                                                                                                                                _ -> malformed "SLocalRec arity"
                                                                                                                                              else
                                                                                                                                                if tag == 263
                                                                                                                                                  then case fields of
                                                                                                                                                    [x0] ->
                                                                                                                                                      scheduleFields remaining 263 [(ShapeBinder, x0)] rest values memo
                                                                                                                                                    _ -> malformed "SLocalUse arity"
                                                                                                                                                  else
                                                                                                                                                    if tag == 264
                                                                                                                                                      then case fields of
                                                                                                                                                        [x0, x1] ->
                                                                                                                                                          scheduleFields remaining 264 [(ShapeInt, x0), (ShapeText, x1)] rest values memo
                                                                                                                                                        _ -> malformed "SGlobal arity"
                                                                                                                                                      else
                                                                                                                                                        if tag == 265
                                                                                                                                                          then case fields of
                                                                                                                                                            [x0, x1] ->
                                                                                                                                                              scheduleFields remaining 265 [(ShapeList ShapeInt, x0), (ShapeSExpr, x1)] rest values memo
                                                                                                                                                            _ -> malformed "SDeclScope arity"
                                                                                                                                                          else
                                                                                                                                                            if tag == 266
                                                                                                                                                              then case fields of
                                                                                                                                                                [x0, x1] ->
                                                                                                                                                                  scheduleFields remaining 266 [(ShapeList ShapeText, x0), (ShapeSExpr, x1)] rest values memo
                                                                                                                                                                _ -> malformed "SGivenScope arity"
                                                                                                                                                              else
                                                                                                                                                                if tag == 267
                                                                                                                                                                  then case fields of
                                                                                                                                                                    [x0, x1] ->
                                                                                                                                                                      scheduleFields remaining 267 [(ShapeText, x0), (ShapeCandidateEnvironment, x1)] rest values memo
                                                                                                                                                                    _ -> malformed "SWantedScope arity"
                                                                                                                                                                  else
                                                                                                                                                                    if tag == 268
                                                                                                                                                                      then case fields of
                                                                                                                                                                        [x0, x1] ->
                                                                                                                                                                          scheduleFields remaining 268 [(ShapeText, x0), (ShapeList (ShapePair ShapeEvidenceRole ShapeTermRef), x1)] rest values memo
                                                                                                                                                                        _ -> malformed "SWantedRefs arity"
                                                                                                                                                                      else
                                                                                                                                                                        if tag == 269
                                                                                                                                                                          then case fields of
                                                                                                                                                                            [x0, x1] ->
                                                                                                                                                                              scheduleFields remaining 269 [(ShapeList ShapeText, x0), (ShapeSExpr, x1)] rest values memo
                                                                                                                                                                            _ -> malformed "SBindDictionaries arity"
                                                                                                                                                                          else
                                                                                                                                                                            if tag == 270
                                                                                                                                                                              then case fields of
                                                                                                                                                                                [x0, x1] ->
                                                                                                                                                                                  scheduleFields remaining 270 [(ShapeTermRef, x0), (ShapeList ShapeText, x1)] rest values memo
                                                                                                                                                                                _ -> malformed "SApplyDictionaries arity"
                                                                                                                                                                              else malformed "SExpr tag"
          _ -> malformed "SExpr"
        ShapeSPattern -> case value of
          ViewNode tag fields ->
            if tag == 150
              then case fields of
                [x0, x1] ->
                  scheduleFields remaining 150 [(ShapeText, x0), (ShapeList (ShapeMaybe ShapeText), x1)] rest values memo
                _ -> malformed "SConstructorPattern arity"
              else
                if tag == 151
                  then case fields of
                    [x0] ->
                      scheduleFields remaining 151 [(ShapeMaybe ShapeText, x0)] rest values memo
                    _ -> malformed "SDefaultPattern arity"
                  else
                    if tag == 152
                      then case fields of
                        [x0, x1] ->
                          scheduleFields remaining 152 [(ShapeText, x0), (ShapeList ShapeSPattern, x1)] rest values memo
                        _ -> malformed "SNestedPattern arity"
                      else
                        if tag == 153
                          then case fields of
                            [x0, x1] ->
                              scheduleFields remaining 153 [(ShapeText, x0), (ShapeSAnnotation, x1)] rest values memo
                            _ -> malformed "SAnnotatedPattern arity"
                          else
                            if tag == 154
                              then case fields of
                                [x0] ->
                                  scheduleFields remaining 154 [(ShapeInt, x0)] rest values memo
                                _ -> malformed "SIntPattern arity"
                              else
                                if tag == 155
                                  then case fields of
                                    [x0] ->
                                      scheduleFields remaining 155 [(ShapeText, x0)] rest values memo
                                    _ -> malformed "SStringPattern arity"
                                  else
                                    if tag == 156
                                      then case fields of
                                        [x0, x1, x2] ->
                                          scheduleFields remaining 156 [(ShapeSourceString, x0), (ShapeText, x1), (ShapeText, x2)] rest values memo
                                        _ -> malformed "SOverloadedStringPattern arity"
                                      else
                                        if tag == 157
                                          then case fields of
                                            [x0] ->
                                              scheduleFields remaining 157 [(ShapeBool, x0)] rest values memo
                                            _ -> malformed "SBoolPattern arity"
                                          else
                                            if tag == 158
                                              then case fields of
                                                [x0, x1] ->
                                                  scheduleFields remaining 158 [(ShapeText, x0), (ShapeSPattern, x1)] rest values memo
                                                _ -> malformed "SAsPattern arity"
                                              else
                                                if tag == 159
                                                  then case fields of
                                                    [x0] ->
                                                      scheduleFields remaining 159 [(ShapeSPattern, x0)] rest values memo
                                                    _ -> malformed "SLazyPattern arity"
                                                  else
                                                    if tag == 165
                                                      then case fields of
                                                        [x0, x1] ->
                                                          scheduleFields remaining 165 [(ShapeSPattern, x0), (ShapeList (ShapePair ShapeText ShapeSPattern), x1)] rest values memo
                                                        _ -> malformed "SInfixPatternChain arity"
                                                      else
                                                        if tag == 166
                                                          then case fields of
                                                            [x0, x1] ->
                                                              scheduleFields remaining 166 [(ShapeText, x0), (ShapeList (ShapePair ShapeText ShapeSPattern), x1)] rest values memo
                                                            _ -> malformed "SRecordPattern arity"
                                                          else
                                                            if tag == 271
                                                              then case fields of
                                                                [x0, x1] ->
                                                                  scheduleFields remaining 271 [(ShapeText, x0), (ShapeList (ShapeMaybe ShapeBinder), x1)] rest values memo
                                                                _ -> malformed "SLocalConstructorPattern arity"
                                                              else
                                                                if tag == 272
                                                                  then case fields of
                                                                    [x0] ->
                                                                      scheduleFields remaining 272 [(ShapeBinder, x0)] rest values memo
                                                                    _ -> malformed "SLocalVariablePattern arity"
                                                                  else
                                                                    if tag == 273
                                                                      then case fields of
                                                                        [x0, x1] ->
                                                                          scheduleFields remaining 273 [(ShapeBinder, x0), (ShapeSAnnotation, x1)] rest values memo
                                                                        _ -> malformed "SLocalAnnotatedPattern arity"
                                                                      else
                                                                        if tag == 274
                                                                          then case fields of
                                                                            [x0, x1] ->
                                                                              scheduleFields remaining 274 [(ShapeBinder, x0), (ShapeSPattern, x1)] rest values memo
                                                                            _ -> malformed "SLocalAsPattern arity"
                                                                          else
                                                                            if tag == 275
                                                                              then case fields of
                                                                                [x0, x1, x2] ->
                                                                                  scheduleFields remaining 275 [(ShapeSourceString, x0), (ShapeTermRef, x1), (ShapeTermRef, x2)] rest values memo
                                                                                _ -> malformed "SIndexedStringPattern arity"
                                                                              else malformed "SPattern tag"
          _ -> malformed "SPattern"
        ShapeSAlternative -> case value of
          ViewNode tag fields ->
            if tag == 160
              then case fields of
                [x0, x1] ->
                  scheduleFields remaining 160 [(ShapeSPattern, x0), (ShapeSExpr, x1)] rest values memo
                _ -> malformed "SAlternative arity"
              else malformed "SAlternative tag"
          _ -> malformed "SAlternative"
        ShapeSStatement -> case value of
          ViewNode tag fields ->
            if tag == 161
              then case fields of
                [x0, x1] ->
                  scheduleFields remaining 161 [(ShapeSPattern, x0), (ShapeSExpr, x1)] rest values memo
                _ -> malformed "SDoBind arity"
              else
                if tag == 162
                  then case fields of
                    [x0] ->
                      scheduleFields remaining 162 [(ShapeSExpr, x0)] rest values memo
                    _ -> malformed "SDoThen arity"
                  else
                    if tag == 163
                      then case fields of
                        [x0, x1, x2] ->
                          scheduleFields remaining 163 [(ShapeText, x0), (ShapeMaybe ShapeSAnnotation, x1), (ShapeSExpr, x2)] rest values memo
                        _ -> malformed "SDoLet arity"
                      else
                        if tag == 164
                          then case fields of
                            [x0] ->
                              scheduleFields remaining 164 [(ShapeList (ShapeTriple ShapeText ShapeRecursiveMode ShapeSExpr), x0)] rest values memo
                            _ -> malformed "SDoLetRec arity"
                          else malformed "SStatement tag"
          _ -> malformed "SStatement"
        ShapeSPredicate -> case value of
          ViewNode tag fields ->
            if tag == 170
              then case fields of
                [x0, x1] ->
                  scheduleFields remaining 170 [(ShapeText, x0), (ShapeList ShapeSType, x1)] rest values memo
                _ -> malformed "SPredicate arity"
              else
                if tag == 174
                  then case fields of
                    [x0, x1, x2, x3] ->
                      scheduleFields
                        remaining
                        174
                        [ (ShapeList (ShapePair ShapeText (ShapeMaybe ShapeKind)), x0),
                          (ShapeList ShapeSPredicate, x1),
                          (ShapeText, x2),
                          (ShapeList ShapeSType, x3)
                        ]
                        rest
                        values
                        memo
                    _ -> malformed "SQuantifiedPredicate arity"
                  else malformed "SPredicate tag"
          _ -> malformed "SPredicate"
        ShapeSClassDecl -> case value of
          ViewNode tag fields ->
            if tag == 171
              then case fields of
                [x0, x1, x2, x3] ->
                  scheduleFields remaining 171 [(ShapeText, x0), (ShapeList (ShapePair ShapeText ShapeKind), x1), (ShapeList ShapeSPredicate, x2), (ShapeList (ShapePair ShapeText ShapeSType), x3)] rest values memo
                _ -> malformed "SClassDecl arity"
              else malformed "SClassDecl tag"
          _ -> malformed "SClassDecl"
        ShapeSInstanceDecl -> case value of
          ViewNode tag fields ->
            if tag == 172
              then case fields of
                [x0, x1, x2, x3, x4] ->
                  scheduleFields remaining 172 [(ShapeList (ShapePair ShapeText ShapeKind), x0), (ShapeList ShapeSPredicate, x1), (ShapeText, x2), (ShapeList ShapeSType, x3), (ShapeList (ShapePair ShapeText ShapeSExpr), x4)] rest values memo
                _ -> malformed "SInstanceDecl arity"
              else malformed "SInstanceDecl tag"
          _ -> malformed "SInstanceDecl"
        ShapeRole -> case value of
          ViewNode tag fields ->
            if tag == 180
              then case fields of
                [] ->
                  scheduleFields remaining 180 [] rest values memo
                _ -> malformed "Modules.Value arity"
              else
                if tag == 181
                  then case fields of
                    [] ->
                      scheduleFields remaining 181 [] rest values memo
                    _ -> malformed "Modules.Datatype arity"
                  else
                    if tag == 182
                      then case fields of
                        [] ->
                          scheduleFields remaining 182 [] rest values memo
                        _ -> malformed "Modules.Class arity"
                      else
                        if tag == 183
                          then case fields of
                            [x0] ->
                              scheduleFields remaining 183 [(ShapeText, x0)] rest values memo
                            _ -> malformed "Modules.Constructor arity"
                          else
                            if tag == 184
                              then case fields of
                                [x0] ->
                                  scheduleFields remaining 184 [(ShapeText, x0)] rest values memo
                                _ -> malformed "Modules.Method arity"
                              else
                                if tag == 185
                                  then case fields of
                                    [] ->
                                      scheduleFields remaining 185 [] rest values memo
                                    _ -> malformed "Modules.BuiltinType arity"
                                  else
                                    if tag == 186
                                      then case fields of
                                        [x0] ->
                                          scheduleFields remaining 186 [(ShapePrimitive, x0)] rest values memo
                                        _ -> malformed "Modules.Primitive arity"
                                      else
                                        if tag == 187
                                          then case fields of
                                            [x0] ->
                                              scheduleFields remaining 187 [(ShapeBool, x0)] rest values memo
                                            _ -> malformed "Modules.Boolean arity"
                                          else
                                            if tag == 188
                                              then case fields of
                                                [] ->
                                                  scheduleFields remaining 188 [] rest values memo
                                                _ -> malformed "Modules.ManagedConstraint arity"
                                              else
                                                if tag == 190
                                                  then case fields of
                                                    [] ->
                                                      scheduleFields remaining 190 [] rest values memo
                                                    _ -> malformed "Modules.TypeSynonym arity"
                                                  else
                                                    if tag == 191
                                                      then case fields of
                                                        [x0] ->
                                                          scheduleFields remaining 191 [(ShapeText, x0)] rest values memo
                                                        _ -> malformed "Modules.FieldSelector arity"
                                                      else malformed "Role tag"
          _ -> malformed "Role"
        ShapeEntity -> case value of
          ViewNode tag fields ->
            if tag == 189
              then case fields of
                [x0, x1, x2] ->
                  scheduleFields remaining 189 [(ShapeText, x0), (ShapeText, x1), (ShapeRole, x2)] rest values memo
                _ -> malformed "Modules.Entity arity"
              else malformed "Entity tag"
          _ -> malformed "Entity"
        ShapeSourceSyntax -> case value of
          ViewNode tag fields ->
            if tag == 200
              then Left "legacy-emlf-v1 artifacts are retired (reserved tag 200)"
              else
                if tag == 201
                  then case fields of
                    [] ->
                      scheduleFields remaining 201 [] rest values memo
                    _ -> malformed "SharedHaskellV1 arity"
                  else
                    if tag == 202
                      then case fields of
                        [] ->
                          scheduleFields remaining 202 [] rest values memo
                        _ -> malformed "MetadataSyntax arity"
                      else
                        if tag == 216
                          then case fields of
                            [] -> scheduleFields remaining 216 [] rest values memo
                            _ -> malformed "MlfHaskellV1 arity"
                          else malformed "SourceSyntax tag"
          _ -> malformed "SourceSyntax"
        ShapeSelection -> case value of
          ViewNode tag fields ->
            if tag == 203
              then case fields of
                [] ->
                  scheduleFields remaining 203 [] rest values memo
                _ -> malformed "Everything arity"
              else
                if tag == 204
                  then case fields of
                    [x0] ->
                      scheduleFields remaining 204 [(ShapeList ShapeExport, x0)] rest values memo
                    _ -> malformed "Only arity"
                  else
                    if tag == 205
                      then case fields of
                        [x0] ->
                          scheduleFields remaining 205 [(ShapeList ShapeExport, x0)] rest values memo
                        _ -> malformed "Hiding arity"
                      else malformed "Selection tag"
          _ -> malformed "Selection"
        ShapeExport -> case value of
          ViewNode tag fields ->
            if tag == 206
              then case fields of
                [x0] ->
                  scheduleFields remaining 206 [(ShapeText, x0)] rest values memo
                _ -> malformed "ExportValue arity"
              else
                if tag == 207
                  then case fields of
                    [x0, x1] ->
                      scheduleFields remaining 207 [(ShapeText, x0), (ShapeMembers, x1)] rest values memo
                    _ -> malformed "ExportType arity"
                  else
                    if tag == 208
                      then case fields of
                        [x0] ->
                          scheduleFields remaining 208 [(ShapeText, x0)] rest values memo
                        _ -> malformed "ExportModule arity"
                      else malformed "Export tag"
          _ -> malformed "Export"
        ShapeMembers -> case value of
          ViewNode tag fields ->
            if tag == 209
              then case fields of
                [] ->
                  scheduleFields remaining 209 [] rest values memo
                _ -> malformed "Abstract arity"
              else
                if tag == 210
                  then case fields of
                    [] ->
                      scheduleFields remaining 210 [] rest values memo
                    _ -> malformed "AllMembers arity"
                  else
                    if tag == 211
                      then case fields of
                        [x0] ->
                          scheduleFields remaining 211 [(ShapeList ShapeText, x0)] rest values memo
                        _ -> malformed "Members arity"
                      else malformed "Members tag"
          _ -> malformed "Members"
        ShapeImport -> case value of
          ViewNode tag fields ->
            if tag == 212
              then case fields of
                [x0, x1, x2, x3] ->
                  scheduleFields remaining 212 [(ShapeText, x0), (ShapeBool, x1), (ShapeMaybe ShapeText, x2), (ShapeSelection, x3)] rest values memo
                _ -> malformed "Import arity"
              else malformed "Import tag"
          _ -> malformed "Import"
        ShapeSourceModule -> case value of
          ViewNode tag fields ->
            if tag == 213
              then case fields of
                [x0, x1, x2, x3, x4, x5, x6, x7, x8, x9, x10] ->
                  scheduleFields remaining 213 [(ShapeText, x0), (ShapeMaybe ShapeText, x1), (ShapeMaybe (ShapeList ShapeExport), x2), (ShapeList ShapeImport, x3), (ShapeList ShapeDataDecl, x4), (ShapeList ShapeSClassDecl, x5), (ShapeList ShapeSInstanceDecl, x6), (ShapeList (ShapeTriple ShapeText (ShapeMaybe ShapeSAnnotation) ShapeSExpr), x7), (ShapeMaybe ShapeSExpr, x8), (ShapeSourceSyntax, x9), (ShapeSourceFrontendDecls, x10)] rest values memo
                _ -> malformed "SourceModule arity"
              else malformed "SourceModule tag"
          _ -> malformed "SourceModule"
        ShapeSProgram -> case value of
          ViewNode tag fields ->
            if tag == 214
              then case fields of
                [x0, x1] ->
                  scheduleFields remaining 214 [(ShapeList ShapeDataDecl, x0), (ShapeSExpr, x1)] rest values memo
                _ -> malformed "SProgram arity"
              else
                if tag == 215
                  then case fields of
                    [x0, x1, x2, x3] ->
                      scheduleFields remaining 215 [(ShapeList ShapeDataDecl, x0), (ShapeList ShapeSClassDecl, x1), (ShapeList ShapeSInstanceDecl, x2), (ShapeSExpr, x3)] rest values memo
                    _ -> malformed "SClassProgram arity"
                  else malformed "SProgram tag"
          _ -> malformed "SProgram"
        ShapeUnitInterface -> case value of
          ViewNode tag fields ->
            if tag == 240
              then case fields of
                [x0, x1, x2, x3, x4, x5, x6, x7] ->
                  scheduleFields remaining 240 [(ShapeText, x0), (ShapeList (ShapePair ShapeText ShapeText), x1), (ShapeList ShapeEntity, x2), (ShapeList ShapeDataDecl, x3), (ShapeList ShapeSClassDecl, x4), (ShapeList (ShapePair ShapeText ShapeInterfaceInstance), x5), (ShapeList (ShapePair ShapeText ShapeXType), x6), (ShapeText, x7)] rest values memo
                _ -> malformed "Separate.UnitInterface arity"
              else malformed "UnitInterface tag"
          _ -> malformed "UnitInterface"
        ShapeCrateInterfaceFields -> case value of
          ViewNode tag fields ->
            if tag == 242
              then case fields of
                [x0, x1, x2, x3, x4, x5, x6, x7, x8, x9, x10, x11, x12, x13] ->
                  scheduleFields remaining 242 [(ShapeText, x0), (ShapeList (ShapeTriple ShapeText ShapeText ShapeText), x1), (ShapeList ShapeText, x2), (ShapeList (ShapePair ShapeText (ShapeList ShapeEntity)), x3), (ShapeList (ShapePair ShapeText (ShapeList ShapeText)), x4), (ShapeList ShapeDataDecl, x5), (ShapeList ShapeSClassDecl, x6), (ShapeList (ShapePair ShapeText ShapeInterfaceInstance), x7), (ShapeList ShapeDataDecl, x8), (ShapeList (ShapePair ShapeText ShapeXType), x9), (ShapeText, x10), (ShapeText, x11), (ShapeList (ShapePair ShapeText ShapeBool), x12), (ShapeFrontendMetadata, x13)] rest values memo
                _ -> malformed "CrateInterfaceFields arity"
              else malformed "CrateInterfaceFields tag"
          _ -> malformed "CrateInterfaceFields"
        ShapeCrateObjectFields -> case value of
          ViewNode tag fields ->
            if tag == 243
              then case fields of
                [x0, x1, x2] ->
                  scheduleFields remaining 243 [(ShapeBool, x0), (ShapeCrateInterfaceFields, x1), (ShapeList ShapeRawUnitObject, x2)] rest values memo
                _ -> malformed "CrateObjectFields arity"
              else malformed "CrateObjectFields tag"
          _ -> malformed "CrateObjectFields"
        ShapePrimitive -> case value of
          ViewNode tag [x0] ->
            if tag == 32
              then
                scheduleFields remaining 32 [(ShapeInt, x0)] rest values memo
              else malformed "primitive tag"
          _ -> malformed "primitive"
        ShapeInterfaceInstance -> case value of
          ViewNode tag [x0, x1, x2, x3, x4] ->
            if tag == 173
              then
                scheduleFields remaining 173 [(ShapeList (ShapePair ShapeText ShapeKind), x0), (ShapeList ShapeSPredicate, x1), (ShapeText, x2), (ShapeList ShapeSType, x3), (ShapeList ShapeText, x4)] rest values memo
              else malformed "interface instance tag"
          ViewNode tag [x0, x1, x2, x3, x4, x5] ->
            if tag == 175
              then scheduleFields remaining 175 [(ShapeList (ShapePair ShapeText ShapeKind), x0), (ShapeList ShapeSPredicate, x1), (ShapeText, x2), (ShapeList ShapeSType, x3), (ShapeList ShapeText, x4), (ShapeSType, x5)] rest values memo
              else malformed "interface instance tag"
          _ -> malformed "interface instance"
        ShapeRawUnitObject -> case value of
          ViewNode tag [x0, x1] ->
            if tag == 241
              then
                scheduleFields remaining 241 [(ShapeUnitInterface, x0), (ShapeXTerm, x1)] rest values memo
              else malformed "raw unit object tag"
          _ -> malformed "raw unit object"
        ShapeDataContext -> case value of
          ViewNode tag [x0] ->
            if tag == 244
              then
                scheduleFields remaining 244 [(ShapeList ShapeDataDecl, x0)] rest values memo
              else malformed "datatype context tag"
          _ -> malformed "datatype context"
        ShapeBinder -> case value of
          ViewNode tag [x0, x1] ->
            if tag == 250
              then
                scheduleFields remaining 250 [(ShapeInt, x0), (ShapeText, x1)] rest values memo
              else malformed "Binder tag"
          _ -> malformed "Binder"
        ShapeTermRef -> case value of
          ViewNode tag fields ->
            if tag == 251
              then case fields of
                [x0] -> scheduleFields remaining 251 [(ShapeText, x0)] rest values memo
                _ -> malformed "LexicalRef arity"
              else
                if tag == 252
                  then case fields of
                    [x0] -> scheduleFields remaining 252 [(ShapeBinder, x0)] rest values memo
                    _ -> malformed "LocalRef arity"
                  else
                    if tag == 253
                      then case fields of
                        [x0, x1] -> scheduleFields remaining 253 [(ShapeInt, x0), (ShapeText, x1)] rest values memo
                        _ -> malformed "DeclRef arity"
                      else malformed "TermRef tag"
          _ -> malformed "TermRef"
        ShapeScopeOwner -> case value of
          ViewNode tag fields ->
            if tag == 254
              then case fields of
                [x0] -> scheduleFields remaining 254 [(ShapeInt, x0)] rest values memo
                _ -> malformed "ModuleScope arity"
              else
                if tag == 255
                  then case fields of
                    [x0] -> scheduleFields remaining 255 [(ShapeInt, x0)] rest values memo
                    _ -> malformed "InstanceScope arity"
                  else
                    if tag == 256
                      then case fields of
                        [] -> scheduleFields remaining 256 [] rest values memo
                        _ -> malformed "GlobalScope arity"
                      else malformed "ScopeOwner tag"
          _ -> malformed "ScopeOwner"
        ShapeCandidateEnvironment -> case value of
          ViewNode tag [x0, x1] ->
            if tag == 257
              then
                scheduleFields remaining 257 [(ShapeScopeOwner, x0), (ShapeList (ShapePair ShapeEvidenceRole ShapeTermRef), x1)] rest values memo
              else malformed "CandidateEnvironment tag"
          _ -> malformed "CandidateEnvironment"
        ShapeFrontendMetadata -> case value of
          ViewNode tag fields ->
            if tag == 220
              then case fields of
                [x0, x1, x2, x3, x4, x5, x6] ->
                  scheduleFields remaining 220 [(ShapeList (ShapePair ShapeEntity ShapeFixity), x0), (ShapeList ShapeTypeSynonymDecl, x1), (ShapeList (ShapeTriple ShapeText ShapeText ShapeText), x2), (ShapeList (ShapeTriple ShapeText ShapeText (ShapeList ShapeText)), x3), (ShapeList (ShapeTriple ShapeText ShapeText ShapeText), x4), (ShapeList (ShapeTriple ShapeText (ShapeList ShapeBool) ShapeText), x5), (ShapeList (ShapePair ShapeText (ShapeList (ShapePair (ShapeList ShapeInt) (ShapeList ShapeInt)))), x6)] rest values memo
                _ -> malformed "Modules.FrontendMetadata arity"
              else malformed "FrontendMetadata tag"
          _ -> malformed "FrontendMetadata"
        ShapeFixity -> case value of
          ViewNode tag fields ->
            if tag == 221
              then case fields of
                [x0] -> scheduleFields remaining 221 [(ShapeInt, x0)] rest values memo
                _ -> malformed "InfixLeft arity"
              else
                if tag == 222
                  then case fields of
                    [x0] -> scheduleFields remaining 222 [(ShapeInt, x0)] rest values memo
                    _ -> malformed "InfixRight arity"
                  else
                    if tag == 223
                      then case fields of
                        [x0] -> scheduleFields remaining 223 [(ShapeInt, x0)] rest values memo
                        _ -> malformed "InfixNone arity"
                      else malformed "Fixity tag"
          _ -> malformed "Fixity"
        ShapeTypeSynonymDecl -> case value of
          ViewNode tag fields ->
            if tag == 224
              then case fields of
                [x0, x1, x2] ->
                  scheduleFields remaining 224 [(ShapeText, x0), (ShapeList (ShapePair ShapeText ShapeKind), x1), (ShapeSType, x2)] rest values memo
                _ -> malformed "TypeSynonymDecl arity"
              else malformed "TypeSynonymDecl tag"
          _ -> malformed "TypeSynonymDecl"
        ShapeSInfixItem -> case value of
          ViewNode tag fields ->
            if tag == 225
              then case fields of
                [x0, x1, x2] ->
                  scheduleFields remaining 225 [(ShapeText, x0), (ShapeBool, x1), (ShapeMaybe ShapeSourceSpan, x2)] rest values memo
                _ -> malformed "SInfixItem arity"
              else malformed "SInfixItem tag"
          _ -> malformed "SInfixItem"
        ShapeFixityDecl -> case value of
          ViewNode tag fields ->
            if tag == 226
              then case fields of
                [x0, x1] ->
                  scheduleFields remaining 226 [(ShapeFixity, x0), (ShapeList ShapeText, x1)] rest values memo
                _ -> malformed "FixityDecl arity"
              else malformed "FixityDecl tag"
          _ -> malformed "FixityDecl"
        ShapeRecordFieldDecl -> case value of
          ViewNode tag fields ->
            if tag == 227
              then case fields of
                [x0, x1, x2] ->
                  scheduleFields remaining 227 [(ShapeText, x0), (ShapeText, x1), (ShapeList ShapeText, x2)] rest values memo
                _ -> malformed "RecordFieldDecl arity"
              else malformed "RecordFieldDecl tag"
          _ -> malformed "RecordFieldDecl"
        ShapeSourceFrontendDecls -> case value of
          ViewNode tag fields ->
            if tag == 228
              then case fields of
                [x0, x1, x2, x3, x4, x5, x6, x7] ->
                  scheduleFields remaining 228 [(ShapeList ShapeFixityDecl, x0), (ShapeList ShapeTypeSynonymDecl, x1), (ShapeList (ShapePair ShapeText ShapeText), x2), (ShapeList (ShapePair ShapeText (ShapeList ShapeBool)), x3), (ShapeList ShapeRecordFieldDecl, x4), (ShapeList (ShapeTriple ShapeText ShapeText ShapeSExpr), x5), (ShapeList (ShapePair ShapeText (ShapeList (ShapePair (ShapeList ShapeInt) (ShapeList ShapeInt)))), x6), (ShapeBool, x7)] rest values memo
                _ -> malformed "SourceFrontendDecls arity"
              else malformed "SourceFrontendDecls tag"
          _ -> malformed "SourceFrontendDecls"

assembleDecoded :: Int -> [Decoded] -> Either String Decoded
assembleDecoded tag fields =
  if tag == 1
    then Right (DecodedList fields)
    else
      if tag == 2
        then case fields of
          [a, b] -> Right (DecodedPair a b)
          _ -> malformed "typed pair assembly"
        else
          if tag == 3
            then case fields of
              [a, b, c] -> Right (DecodedTriple a b c)
              _ -> malformed "typed triple assembly"
            else
              if tag == 5
                then case fields of
                  [a] -> Right (DecodedJust a)
                  _ -> malformed "typed Just assembly"
                else
                  if tag == 10
                    then case fields of
                      [] -> Right (DecodedKind Star)
                      _ -> malformed "typed Star assembly"
                    else
                      if tag == 11
                        then case fields of
                          [x0, x1] -> do
                            y0 <- expectKind x0
                            y1 <- expectKind x1
                            Right (DecodedKind (KArrow y0 y1))
                          _ -> malformed "typed KArrow assembly"
                        else
                          if tag == 12
                            then case fields of
                              [] -> Right (DecodedFlag Flexible)
                              _ -> malformed "typed Flexible assembly"
                            else
                              if tag == 13
                                then case fields of
                                  [] -> Right (DecodedFlag Rigid)
                                  _ -> malformed "typed Rigid assembly"
                                else
                                  if tag == 20
                                    then case fields of
                                      [x0] -> do
                                        y0 <- expectText x0
                                        Right (DecodedField (Parameter y0))
                                      _ -> malformed "typed Parameter assembly"
                                    else
                                      if tag == 21
                                        then case fields of
                                          [x0, x1] -> do
                                            y0 <- expectField x0
                                            y1 <- expectField x1
                                            Right (DecodedField (Function y0 y1))
                                          _ -> malformed "typed Function assembly"
                                        else
                                          if tag == 22
                                            then case fields of
                                              [x0, x1] -> do
                                                y0 <- expectText x0
                                                y1 <- (expectList expectField) x1
                                                Right (DecodedField (Applied y0 y1))
                                              _ -> malformed "typed Applied assembly"
                                            else
                                              if tag == 23
                                                then case fields of
                                                  [x0, x1] -> do
                                                    y0 <- expectField x0
                                                    y1 <- expectField x1
                                                    Right (DecodedField (Application y0 y1))
                                                  _ -> malformed "typed Application assembly"
                                                else
                                                  if tag == 24
                                                    then case fields of
                                                      [x0, x1, x2] -> do
                                                        y0 <- expectText x0
                                                        y1 <- expectKind x1
                                                        y2 <- expectField x2
                                                        Right (DecodedField (Quantified y0 y1 y2))
                                                      _ -> malformed "typed Quantified assembly"
                                                    else
                                                      if tag == 25
                                                        then case fields of
                                                          [x0, x1] -> do
                                                            y0 <- expectText x0
                                                            y1 <- (expectList expectField) x1
                                                            Right (DecodedConstructorDecl (ConstructorDecl y0 y1))
                                                          _ -> malformed "typed ConstructorDecl assembly"
                                                        else
                                                          if tag == 26
                                                            then case fields of
                                                              [x0, x1, x2] -> do
                                                                y0 <- expectText x0
                                                                y1 <- (expectList expectText) x1
                                                                y2 <- (expectList expectConstructorDecl) x2
                                                                Right (DecodedDataDecl (DataDecl y0 y1 y2))
                                                              _ -> malformed "typed DataDecl assembly"
                                                            else
                                                              if tag == 27
                                                                then case fields of
                                                                  [x0, x1, x2] -> do
                                                                    y0 <- expectText x0
                                                                    y1 <- (expectList (expectPair expectText expectKind)) x1
                                                                    y2 <- (expectList expectConstructorDecl) x2
                                                                    Right (DecodedDataDecl (DataDeclK y0 y1 y2))
                                                                  _ -> malformed "typed DataDeclK assembly"
                                                                else
                                                                  if tag == 30
                                                                    then case fields of
                                                                      [x0] -> do
                                                                        y0 <- expectInt x0
                                                                        Right (DecodedXTyVar (XTyVar y0))
                                                                      _ -> malformed "typed XTyVar assembly"
                                                                    else
                                                                      if tag == 31
                                                                        then case fields of
                                                                          [x0, x1] -> do
                                                                            y0 <- expectInt x0
                                                                            y1 <- expectText x1
                                                                            Right (DecodedXName (XName y0 y1))
                                                                          _ -> malformed "typed XName assembly"
                                                                        else
                                                                          if tag == 40
                                                                            then case fields of
                                                                              [x0] -> do
                                                                                y0 <- expectXTyVar x0
                                                                                Right (DecodedXType (XVar y0))
                                                                              _ -> malformed "typed XVar assembly"
                                                                            else
                                                                              if tag == 41
                                                                                then case fields of
                                                                                  [] -> Right (DecodedXType XBot)
                                                                                  _ -> malformed "typed XBot assembly"
                                                                                else
                                                                                  if tag == 42
                                                                                    then case fields of
                                                                                      [x0] -> do
                                                                                        y0 <- expectKind x0
                                                                                        Right (DecodedXType (XBotKind y0))
                                                                                      _ -> malformed "typed XBotKind assembly"
                                                                                    else
                                                                                      if tag == 43
                                                                                        then case fields of
                                                                                          [x0, x1] -> do
                                                                                            y0 <- expectXType x0
                                                                                            y1 <- expectXType x1
                                                                                            Right (DecodedXType (XArrow y0 y1))
                                                                                          _ -> malformed "typed XArrow assembly"
                                                                                        else
                                                                                          if tag == 44
                                                                                            then case fields of
                                                                                              [x0, x1] -> do
                                                                                                y0 <- expectText x0
                                                                                                y1 <- (expectList expectXType) x1
                                                                                                Right (DecodedXType (XCon y0 y1))
                                                                                              _ -> malformed "typed XCon assembly"
                                                                                            else
                                                                                              if tag == 45
                                                                                                then case fields of
                                                                                                  [x0, x1] -> do
                                                                                                    y0 <- expectXType x0
                                                                                                    y1 <- expectXType x1
                                                                                                    Right (DecodedXType (XApply y0 y1))
                                                                                                  _ -> malformed "typed XApply assembly"
                                                                                                else
                                                                                                  if tag == 46
                                                                                                    then case fields of
                                                                                                      [x0, x1, x2] -> do
                                                                                                        y0 <- expectXTyVar x0
                                                                                                        y1 <- expectXType x1
                                                                                                        y2 <- expectXType x2
                                                                                                        Right (DecodedXType (XForall y0 y1 y2))
                                                                                                      _ -> malformed "typed XForall assembly"
                                                                                                    else
                                                                                                      if tag == 96 || tag == 99
                                                                                                        then case fields of
                                                                                                          [rows, tail] -> do
                                                                                                            ids <- if tag == 96 then expectList expectInt rows else expectText rows >>= decodeIntegerColumn
                                                                                                            base <- expectXType tail
                                                                                                            let build remaining = case remaining of
                                                                                                                  [] -> Right base
                                                                                                                  argument : result : rest -> do
                                                                                                                    following <- build rest
                                                                                                                    let a = XTyVar argument; r = XTyVar result
                                                                                                                    Right (XForall a XBot (XForall r following (XArrow (XVar a) (XVar r))))
                                                                                                                  _ -> malformed "bounded arrow spine pairs"
                                                                                                            S.mapEither DecodedXType (build ids)
                                                                                                          _ -> malformed "typed bounded arrow spine assembly"
                                                                                                        else
                                                                                                          if tag == 50
                                                                                                            then case fields of
                                                                                                              [] -> Right (DecodedXComputation XRefl)
                                                                                                              _ -> malformed "typed XRefl assembly"
                                                                                                            else
                                                                                                              if tag == 51
                                                                                                                then case fields of
                                                                                                                  [x0] -> do
                                                                                                                    y0 <- expectXType x0
                                                                                                                    Right (DecodedXComputation (XBottom y0))
                                                                                                                  _ -> malformed "typed XBottom assembly"
                                                                                                                else
                                                                                                                  if tag == 52
                                                                                                                    then case fields of
                                                                                                                      [x0] -> do
                                                                                                                        y0 <- expectXTyVar x0
                                                                                                                        Right (DecodedXComputation (XHyp y0))
                                                                                                                      _ -> malformed "typed XHyp assembly"
                                                                                                                    else
                                                                                                                      if tag == 53
                                                                                                                        then case fields of
                                                                                                                          [x0] -> do
                                                                                                                            y0 <- expectXComputation x0
                                                                                                                            Right (DecodedXComputation (XInner y0))
                                                                                                                          _ -> malformed "typed XInner assembly"
                                                                                                                        else
                                                                                                                          if tag == 54
                                                                                                                            then case fields of
                                                                                                                              [x0, x1] -> do
                                                                                                                                y0 <- expectXTyVar x0
                                                                                                                                y1 <- expectXComputation x1
                                                                                                                                Right (DecodedXComputation (XOuter y0 y1))
                                                                                                                              _ -> malformed "typed XOuter assembly"
                                                                                                                            else
                                                                                                                              if tag == 55
                                                                                                                                then case fields of
                                                                                                                                  [] -> Right (DecodedXComputation XElim)
                                                                                                                                  _ -> malformed "typed XElim assembly"
                                                                                                                                else
                                                                                                                                  if tag == 56
                                                                                                                                    then case fields of
                                                                                                                                      [x0] -> do
                                                                                                                                        y0 <- expectXTyVar x0
                                                                                                                                        Right (DecodedXComputation (XIntro y0))
                                                                                                                                      _ -> malformed "typed XIntro assembly"
                                                                                                                                    else
                                                                                                                                      if tag == 57
                                                                                                                                        then case fields of
                                                                                                                                          [x0, x1] -> do
                                                                                                                                            y0 <- expectXTyVar x0
                                                                                                                                            y1 <- expectKind x1
                                                                                                                                            Right (DecodedXComputation (XIntroKind y0 y1))
                                                                                                                                          _ -> malformed "typed XIntroKind assembly"
                                                                                                                                        else
                                                                                                                                          if tag == 58
                                                                                                                                            then case fields of
                                                                                                                                              [x0, x1] -> do
                                                                                                                                                y0 <- expectXComputation x0
                                                                                                                                                y1 <- expectXComputation x1
                                                                                                                                                Right (DecodedXComputation (XThen y0 y1))
                                                                                                                                              _ -> malformed "typed XThen assembly"
                                                                                                                                            else
                                                                                                                                              if tag == 70
                                                                                                                                                then case fields of
                                                                                                                                                  [x0] -> do
                                                                                                                                                    y0 <- expectXName x0
                                                                                                                                                    Right (DecodedXTerm (XVarTerm y0))
                                                                                                                                                  _ -> malformed "typed XVarTerm assembly"
                                                                                                                                                else
                                                                                                                                                  if tag == 71
                                                                                                                                                    then case fields of
                                                                                                                                                      [x0, x1, x2] -> do
                                                                                                                                                        y0 <- expectXName x0
                                                                                                                                                        y1 <- expectXType x1
                                                                                                                                                        y2 <- expectXTerm x2
                                                                                                                                                        Right (DecodedXTerm (XAbs y0 y1 y2))
                                                                                                                                                      _ -> malformed "typed XAbs assembly"
                                                                                                                                                    else
                                                                                                                                                      if tag == 72
                                                                                                                                                        then case fields of
                                                                                                                                                          [x0, x1] -> do
                                                                                                                                                            y0 <- expectXTerm x0
                                                                                                                                                            y1 <- expectXTerm x1
                                                                                                                                                            Right (DecodedXTerm (XApp y0 y1))
                                                                                                                                                          _ -> malformed "typed XApp assembly"
                                                                                                                                                        else
                                                                                                                                                          if tag == 73
                                                                                                                                                            then case fields of
                                                                                                                                                              [x0, x1, x2] -> do
                                                                                                                                                                y0 <- expectXTyVar x0
                                                                                                                                                                y1 <- expectXType x1
                                                                                                                                                                y2 <- expectXTerm x2
                                                                                                                                                                Right (DecodedXTerm (XTypeAbs y0 y1 y2))
                                                                                                                                                              _ -> malformed "typed XTypeAbs assembly"
                                                                                                                                                            else
                                                                                                                                                              if tag == 74
                                                                                                                                                                then case fields of
                                                                                                                                                                  [x0, x1] -> do
                                                                                                                                                                    y0 <- expectXTerm x0
                                                                                                                                                                    y1 <- expectXComputation x1
                                                                                                                                                                    Right (DecodedXTerm (XTypeApp y0 y1))
                                                                                                                                                                  _ -> malformed "typed XTypeApp assembly"
                                                                                                                                                                else
                                                                                                                                                                  if tag == 75
                                                                                                                                                                    then case fields of
                                                                                                                                                                      [x0, x1, x2] -> do
                                                                                                                                                                        y0 <- expectXName x0
                                                                                                                                                                        y1 <- expectXTerm x1
                                                                                                                                                                        y2 <- expectXTerm x2
                                                                                                                                                                        Right (DecodedXTerm (XLet y0 y1 y2))
                                                                                                                                                                      _ -> malformed "typed XLet assembly"
                                                                                                                                                                    else
                                                                                                                                                                      if tag == 76
                                                                                                                                                                        then case fields of
                                                                                                                                                                          [x0, x1] -> do
                                                                                                                                                                            y0 <- (expectList (expectTriple expectXName expectXType expectXTerm)) x0
                                                                                                                                                                            y1 <- expectXTerm x1
                                                                                                                                                                            Right (DecodedXTerm (XLetRec y0 y1))
                                                                                                                                                                          _ -> malformed "typed XLetRec assembly"
                                                                                                                                                                        else
                                                                                                                                                                          if tag == 77
                                                                                                                                                                            then case fields of
                                                                                                                                                                              [x0] -> do
                                                                                                                                                                                y0 <- expectInt x0
                                                                                                                                                                                Right (DecodedXTerm (XIntTerm y0))
                                                                                                                                                                              _ -> malformed "typed XIntTerm assembly"
                                                                                                                                                                            else
                                                                                                                                                                              if tag == 78
                                                                                                                                                                                then case fields of
                                                                                                                                                                                  [x0] -> do
                                                                                                                                                                                    y0 <- expectDouble x0
                                                                                                                                                                                    Right (DecodedXTerm (XDoubleTerm y0))
                                                                                                                                                                                  _ -> malformed "typed XDoubleTerm assembly"
                                                                                                                                                                                else
                                                                                                                                                                                  if tag == 79
                                                                                                                                                                                    then case fields of
                                                                                                                                                                                      [x0] -> do
                                                                                                                                                                                        y0 <- expectBool x0
                                                                                                                                                                                        Right (DecodedXTerm (XBoolTerm y0))
                                                                                                                                                                                      _ -> malformed "typed XBoolTerm assembly"
                                                                                                                                                                                    else
                                                                                                                                                                                      if tag == 80
                                                                                                                                                                                        then case fields of
                                                                                                                                                                                          [x0] -> do
                                                                                                                                                                                            y0 <- expectText x0
                                                                                                                                                                                            Right (DecodedXTerm (XStringTerm y0))
                                                                                                                                                                                          _ -> malformed "typed XStringTerm assembly"
                                                                                                                                                                                        else
                                                                                                                                                                                          if tag == 81
                                                                                                                                                                                            then case fields of
                                                                                                                                                                                              [x0, x1] -> do
                                                                                                                                                                                                y0 <- expectPrimitive x0
                                                                                                                                                                                                y1 <- (expectList expectXType) x1
                                                                                                                                                                                                Right (DecodedXTerm (XPrimitive y0 y1))
                                                                                                                                                                                              _ -> malformed "typed XPrimitive assembly"
                                                                                                                                                                                            else
                                                                                                                                                                                              if tag == 82
                                                                                                                                                                                                then case fields of
                                                                                                                                                                                                  [x0, x1] -> do
                                                                                                                                                                                                    y0 <- expectText x0
                                                                                                                                                                                                    y1 <- (expectList expectXType) x1
                                                                                                                                                                                                    Right (DecodedXTerm (XConstructor y0 y1))
                                                                                                                                                                                                  _ -> malformed "typed XConstructor assembly"
                                                                                                                                                                                                else
                                                                                                                                                                                                  if tag == 83
                                                                                                                                                                                                    then case fields of
                                                                                                                                                                                                      [x0, x1, x2] -> do
                                                                                                                                                                                                        y0 <- expectXTerm x0
                                                                                                                                                                                                        y1 <- expectXType x1
                                                                                                                                                                                                        y2 <- (expectList expectXAlternative) x2
                                                                                                                                                                                                        Right (DecodedXTerm (XCase y0 y1 y2))
                                                                                                                                                                                                      _ -> malformed "typed XCase assembly"
                                                                                                                                                                                                    else
                                                                                                                                                                                                      if tag == 84
                                                                                                                                                                                                        then case fields of
                                                                                                                                                                                                          [x0, x1] -> do
                                                                                                                                                                                                            y0 <- (expectList expectDataDecl) x0
                                                                                                                                                                                                            y1 <- expectXTerm x1
                                                                                                                                                                                                            Right (DecodedXTerm (XWithData y0 y1))
                                                                                                                                                                                                          _ -> malformed "typed XWithData assembly"
                                                                                                                                                                                                        else
                                                                                                                                                                                                          if tag == 93
                                                                                                                                                                                                            then case fields of
                                                                                                                                                                                                              [head, table, types, indices, literals] -> do
                                                                                                                                                                                                                name <- expectXName head
                                                                                                                                                                                                                heads <- expectList expectXTerm table
                                                                                                                                                                                                                tags <- expectText types >>= decodeColumn
                                                                                                                                                                                                                controls <- expectText indices >>= decodeIntegerColumn
                                                                                                                                                                                                                arguments <- expectText literals >>= decodeIntegerColumn
                                                                                                                                                                                                                S.mapEither
                                                                                                                                                                                                                  (\rows -> DecodedXTerm (XInstantiationSpine name rows))
                                                                                                                                                                                                                  (instantiationFromColumns heads tags controls arguments)
                                                                                                                                                                                                              _ -> malformed "typed packed instantiation assembly"
                                                                                                                                                                                                            else
                                                                                                                                                                                                              if tag == 94
                                                                                                                                                                                                                then case fields of
                                                                                                                                                                                                                  [rows, selected] -> do
                                                                                                                                                                                                                    binders <- expectList (expectTriple expectXName expectXTyVar (expectMaybe expectXTyVar)) rows
                                                                                                                                                                                                                    name <- expectXName selected
                                                                                                                                                                                                                    _ <- X.projectionParts binders name
                                                                                                                                                                                                                    Right (DecodedXTerm (XProjection binders name))
                                                                                                                                                                                                                  _ -> malformed "typed XProjection assembly"
                                                                                                                                                                                                                else
                                                                                                                                                                                                                  if tag == 95
                                                                                                                                                                                                                    then case fields of
                                                                                                                                                                                                                      [head, rows] -> do
                                                                                                                                                                                                                        name <- expectXName head
                                                                                                                                                                                                                        arguments <- expectList (expectTriple expectText expectBool expectXTerm) rows
                                                                                                                                                                                                                        S.ensure
                                                                                                                                                                                                                          (S.all (\(_, _, operand) -> X.plainSpineOperand operand) arguments)
                                                                                                                                                                                                                          "instantiation spine operand contains a proof"
                                                                                                                                                                                                                        Right (DecodedXTerm (XInstantiationSpine name arguments))
                                                                                                                                                                                                                      _ -> malformed "typed XInstantiationSpine assembly"
                                                                                                                                                                                                                    else
                                                                                                                                                                                                                      if tag == 97 || tag == 98
                                                                                                                                                                                                                        then case fields of
                                                                                                                                                                                                                          [hints, ids, selected] -> do
                                                                                                                                                                                                                            names <- if tag == 97 then expectList expectText hints else expectText hints >>= decodeColumn
                                                                                                                                                                                                                            integers <- if tag == 97 then expectList expectInt ids else expectText ids >>= decodeIntegerColumn
                                                                                                                                                                                                                            name <- expectXName selected
                                                                                                                                                                                                                            binders <- projectionFromColumns names integers
                                                                                                                                                                                                                            _ <- X.projectionParts binders name
                                                                                                                                                                                                                            Right (DecodedXTerm (XProjection binders name))
                                                                                                                                                                                                                          _ -> malformed "typed packed projection assembly"
                                                                                                                                                                                                                        else
                                                                                                                                                                                                                          if tag == 90
                                                                                                                                                                                                                            then case fields of
                                                                                                                                                                                                                              [x0, x1] -> do
                                                                                                                                                                                                                                y0 <- expectText x0
                                                                                                                                                                                                                                y1 <- (expectList (expectMaybe expectXName)) x1
                                                                                                                                                                                                                                Right (DecodedXPattern (XConstructorPattern y0 y1))
                                                                                                                                                                                                                              _ -> malformed "typed XConstructorPattern assembly"
                                                                                                                                                                                                                            else
                                                                                                                                                                                                                              if tag == 91
                                                                                                                                                                                                                                then case fields of
                                                                                                                                                                                                                                  [x0] -> do
                                                                                                                                                                                                                                    y0 <- (expectMaybe expectXName) x0
                                                                                                                                                                                                                                    Right (DecodedXPattern (XDefaultPattern y0))
                                                                                                                                                                                                                                  _ -> malformed "typed XDefaultPattern assembly"
                                                                                                                                                                                                                                else
                                                                                                                                                                                                                                  if tag == 92
                                                                                                                                                                                                                                    then case fields of
                                                                                                                                                                                                                                      [x0, x1] -> do
                                                                                                                                                                                                                                        y0 <- expectXPattern x0
                                                                                                                                                                                                                                        y1 <- expectXTerm x1
                                                                                                                                                                                                                                        Right (DecodedXAlternative (XAlternative y0 y1))
                                                                                                                                                                                                                                      _ -> malformed "typed XAlternative assembly"
                                                                                                                                                                                                                                    else
                                                                                                                                                                                                                                      if tag == 100
                                                                                                                                                                                                                                        then case fields of
                                                                                                                                                                                                                                          [x0] -> do
                                                                                                                                                                                                                                            y0 <- expectText x0
                                                                                                                                                                                                                                            Right (DecodedSType (STVar y0))
                                                                                                                                                                                                                                          _ -> malformed "typed STVar assembly"
                                                                                                                                                                                                                                        else
                                                                                                                                                                                                                                          if tag == 101
                                                                                                                                                                                                                                            then case fields of
                                                                                                                                                                                                                                              [] -> Right (DecodedSType SBottom)
                                                                                                                                                                                                                                              _ -> malformed "typed SBottom assembly"
                                                                                                                                                                                                                                            else
                                                                                                                                                                                                                                              if tag == 102
                                                                                                                                                                                                                                                then case fields of
                                                                                                                                                                                                                                                  [x0] -> do
                                                                                                                                                                                                                                                    y0 <- expectKind x0
                                                                                                                                                                                                                                                    Right (DecodedSType (SBottomKind y0))
                                                                                                                                                                                                                                                  _ -> malformed "typed SBottomKind assembly"
                                                                                                                                                                                                                                                else
                                                                                                                                                                                                                                                  if tag == 103
                                                                                                                                                                                                                                                    then case fields of
                                                                                                                                                                                                                                                      [x0, x1] -> do
                                                                                                                                                                                                                                                        y0 <- expectSType x0
                                                                                                                                                                                                                                                        y1 <- expectSType x1
                                                                                                                                                                                                                                                        Right (DecodedSType (SArrow y0 y1))
                                                                                                                                                                                                                                                      _ -> malformed "typed SArrow assembly"
                                                                                                                                                                                                                                                    else
                                                                                                                                                                                                                                                      if tag == 104
                                                                                                                                                                                                                                                        then case fields of
                                                                                                                                                                                                                                                          [x0, x1] -> do
                                                                                                                                                                                                                                                            y0 <- expectText x0
                                                                                                                                                                                                                                                            y1 <- (expectList expectSType) x1
                                                                                                                                                                                                                                                            Right (DecodedSType (SCon y0 y1))
                                                                                                                                                                                                                                                          _ -> malformed "typed SCon assembly"
                                                                                                                                                                                                                                                        else
                                                                                                                                                                                                                                                          if tag == 105
                                                                                                                                                                                                                                                            then case fields of
                                                                                                                                                                                                                                                              [x0, x1] -> do
                                                                                                                                                                                                                                                                y0 <- expectSType x0
                                                                                                                                                                                                                                                                y1 <- expectSType x1
                                                                                                                                                                                                                                                                Right (DecodedSType (STypeApp y0 y1))
                                                                                                                                                                                                                                                              _ -> malformed "typed STypeApp assembly"
                                                                                                                                                                                                                                                            else
                                                                                                                                                                                                                                                              if tag == 106
                                                                                                                                                                                                                                                                then case fields of
                                                                                                                                                                                                                                                                  [x0, x1, x2, x3] -> do
                                                                                                                                                                                                                                                                    y0 <- expectFlag x0
                                                                                                                                                                                                                                                                    y1 <- expectText x1
                                                                                                                                                                                                                                                                    y2 <- expectSType x2
                                                                                                                                                                                                                                                                    y3 <- expectSType x3
                                                                                                                                                                                                                                                                    Right (DecodedSType (SForall y0 y1 y2 y3))
                                                                                                                                                                                                                                                                  _ -> malformed "typed SForall assembly"
                                                                                                                                                                                                                                                                else
                                                                                                                                                                                                                                                                  if tag == 107
                                                                                                                                                                                                                                                                    then case fields of
                                                                                                                                                                                                                                                                      [x0, x1] -> do
                                                                                                                                                                                                                                                                        y0 <- (expectList expectSPredicate) x0
                                                                                                                                                                                                                                                                        y1 <- expectSType x1
                                                                                                                                                                                                                                                                        Right (DecodedSType (SQualified y0 y1))
                                                                                                                                                                                                                                                                      _ -> malformed "typed SQualified assembly"
                                                                                                                                                                                                                                                                    else
                                                                                                                                                                                                                                                                      if tag == 110
                                                                                                                                                                                                                                                                        then case fields of
                                                                                                                                                                                                                                                                          [x0, x1] -> do
                                                                                                                                                                                                                                                                            y0 <- (expectList expectText) x0
                                                                                                                                                                                                                                                                            y1 <- expectSType x1
                                                                                                                                                                                                                                                                            Right (DecodedSAnnotation (SAnnotation y0 y1))
                                                                                                                                                                                                                                                                          _ -> malformed "typed SAnnotation assembly"
                                                                                                                                                                                                                                                                        else
                                                                                                                                                                                                                                                                          if tag == 111
                                                                                                                                                                                                                                                                            then case fields of
                                                                                                                                                                                                                                                                              [] -> Right (DecodedRecursiveMode InferRecursive)
                                                                                                                                                                                                                                                                              _ -> malformed "typed InferRecursive assembly"
                                                                                                                                                                                                                                                                            else
                                                                                                                                                                                                                                                                              if tag == 112
                                                                                                                                                                                                                                                                                then case fields of
                                                                                                                                                                                                                                                                                  [x0] -> do
                                                                                                                                                                                                                                                                                    y0 <- expectSAnnotation x0
                                                                                                                                                                                                                                                                                    Right (DecodedRecursiveMode (CheckRecursive y0))
                                                                                                                                                                                                                                                                                  _ -> malformed "typed CheckRecursive assembly"
                                                                                                                                                                                                                                                                                else
                                                                                                                                                                                                                                                                                  if tag == 113
                                                                                                                                                                                                                                                                                    then case fields of
                                                                                                                                                                                                                                                                                      [x0, x1, x2, x3, x4, x5, x6] -> do
                                                                                                                                                                                                                                                                                        y0 <- expectText x0
                                                                                                                                                                                                                                                                                        y1 <- expectText x1
                                                                                                                                                                                                                                                                                        y2 <- expectText x2
                                                                                                                                                                                                                                                                                        y3 <- expectInt x3
                                                                                                                                                                                                                                                                                        y4 <- expectInt x4
                                                                                                                                                                                                                                                                                        y5 <- expectInt x5
                                                                                                                                                                                                                                                                                        y6 <- expectInt x6
                                                                                                                                                                                                                                                                                        Right (DecodedSourceSpan (SourceSpan y0 y1 y2 y3 y4 y5 y6))
                                                                                                                                                                                                                                                                                      _ -> malformed "typed SourceSpan assembly"
                                                                                                                                                                                                                                                                                    else
                                                                                                                                                                                                                                                                                      if tag == 114
                                                                                                                                                                                                                                                                                        then case fields of
                                                                                                                                                                                                                                                                                          [x0] -> do
                                                                                                                                                                                                                                                                                            y0 <- expectText x0
                                                                                                                                                                                                                                                                                            Right (DecodedSourceString (ScalarString y0))
                                                                                                                                                                                                                                                                                          _ -> malformed "typed ScalarString assembly"
                                                                                                                                                                                                                                                                                        else
                                                                                                                                                                                                                                                                                          if tag == 115
                                                                                                                                                                                                                                                                                            then case fields of
                                                                                                                                                                                                                                                                                              [x0] -> do
                                                                                                                                                                                                                                                                                                y0 <- (expectList expectInt) x0
                                                                                                                                                                                                                                                                                                Right (DecodedSourceString (CharString y0))
                                                                                                                                                                                                                                                                                              _ -> malformed "typed CharString assembly"
                                                                                                                                                                                                                                                                                            else
                                                                                                                                                                                                                                                                                              if tag == 116
                                                                                                                                                                                                                                                                                                then case fields of
                                                                                                                                                                                                                                                                                                  [] -> Right (DecodedEvidenceRole GivenEvidence)
                                                                                                                                                                                                                                                                                                  _ -> malformed "typed GivenEvidence assembly"
                                                                                                                                                                                                                                                                                                else
                                                                                                                                                                                                                                                                                                  if tag == 117
                                                                                                                                                                                                                                                                                                    then case fields of
                                                                                                                                                                                                                                                                                                      [] -> Right (DecodedEvidenceRole SuperclassEvidence)
                                                                                                                                                                                                                                                                                                      _ -> malformed "typed SuperclassEvidence assembly"
                                                                                                                                                                                                                                                                                                    else
                                                                                                                                                                                                                                                                                                      if tag == 118
                                                                                                                                                                                                                                                                                                        then case fields of
                                                                                                                                                                                                                                                                                                          [] -> Right (DecodedEvidenceRole InstanceEvidence)
                                                                                                                                                                                                                                                                                                          _ -> malformed "typed InstanceEvidence assembly"
                                                                                                                                                                                                                                                                                                        else
                                                                                                                                                                                                                                                                                                          if tag == 120
                                                                                                                                                                                                                                                                                                            then case fields of
                                                                                                                                                                                                                                                                                                              [x0] -> do
                                                                                                                                                                                                                                                                                                                y0 <- expectText x0
                                                                                                                                                                                                                                                                                                                Right (DecodedSExpr (SVar y0))
                                                                                                                                                                                                                                                                                                              _ -> malformed "typed SVar assembly"
                                                                                                                                                                                                                                                                                                            else
                                                                                                                                                                                                                                                                                                              if tag == 121
                                                                                                                                                                                                                                                                                                                then case fields of
                                                                                                                                                                                                                                                                                                                  [x0] -> do
                                                                                                                                                                                                                                                                                                                    y0 <- expectText x0
                                                                                                                                                                                                                                                                                                                    Right (DecodedSExpr (SConstructor y0))
                                                                                                                                                                                                                                                                                                                  _ -> malformed "typed SConstructor assembly"
                                                                                                                                                                                                                                                                                                                else
                                                                                                                                                                                                                                                                                                                  if tag == 122
                                                                                                                                                                                                                                                                                                                    then case fields of
                                                                                                                                                                                                                                                                                                                      [x0, x1, x2] -> do
                                                                                                                                                                                                                                                                                                                        y0 <- expectText x0
                                                                                                                                                                                                                                                                                                                        y1 <- (expectMaybe expectSAnnotation) x1
                                                                                                                                                                                                                                                                                                                        y2 <- expectSExpr x2
                                                                                                                                                                                                                                                                                                                        Right (DecodedSExpr (SLam y0 y1 y2))
                                                                                                                                                                                                                                                                                                                      _ -> malformed "typed SLam assembly"
                                                                                                                                                                                                                                                                                                                    else
                                                                                                                                                                                                                                                                                                                      if tag == 123
                                                                                                                                                                                                                                                                                                                        then case fields of
                                                                                                                                                                                                                                                                                                                          [x0, x1] -> do
                                                                                                                                                                                                                                                                                                                            y0 <- expectSExpr x0
                                                                                                                                                                                                                                                                                                                            y1 <- expectSExpr x1
                                                                                                                                                                                                                                                                                                                            Right (DecodedSExpr (SApp y0 y1))
                                                                                                                                                                                                                                                                                                                          _ -> malformed "typed SApp assembly"
                                                                                                                                                                                                                                                                                                                        else
                                                                                                                                                                                                                                                                                                                          if tag == 124
                                                                                                                                                                                                                                                                                                                            then case fields of
                                                                                                                                                                                                                                                                                                                              [x0, x1, x2] -> do
                                                                                                                                                                                                                                                                                                                                y0 <- expectText x0
                                                                                                                                                                                                                                                                                                                                y1 <- expectSExpr x1
                                                                                                                                                                                                                                                                                                                                y2 <- expectSExpr x2
                                                                                                                                                                                                                                                                                                                                Right (DecodedSExpr (SLet y0 y1 y2))
                                                                                                                                                                                                                                                                                                                              _ -> malformed "typed SLet assembly"
                                                                                                                                                                                                                                                                                                                            else
                                                                                                                                                                                                                                                                                                                              if tag == 125
                                                                                                                                                                                                                                                                                                                                then case fields of
                                                                                                                                                                                                                                                                                                                                  [x0, x1] -> do
                                                                                                                                                                                                                                                                                                                                    y0 <- expectSExpr x0
                                                                                                                                                                                                                                                                                                                                    y1 <- expectSAnnotation x1
                                                                                                                                                                                                                                                                                                                                    Right (DecodedSExpr (SAnn y0 y1))
                                                                                                                                                                                                                                                                                                                                  _ -> malformed "typed SAnn assembly"
                                                                                                                                                                                                                                                                                                                                else
                                                                                                                                                                                                                                                                                                                                  if tag == 126
                                                                                                                                                                                                                                                                                                                                    then case fields of
                                                                                                                                                                                                                                                                                                                                      [x0, x1] -> do
                                                                                                                                                                                                                                                                                                                                        y0 <- expectSExpr x0
                                                                                                                                                                                                                                                                                                                                        y1 <- expectSAnnotation x1
                                                                                                                                                                                                                                                                                                                                        Right (DecodedSExpr (SSignature y0 y1))
                                                                                                                                                                                                                                                                                                                                      _ -> malformed "typed SSignature assembly"
                                                                                                                                                                                                                                                                                                                                    else
                                                                                                                                                                                                                                                                                                                                      if tag == 127
                                                                                                                                                                                                                                                                                                                                        then case fields of
                                                                                                                                                                                                                                                                                                                                          [x0] -> do
                                                                                                                                                                                                                                                                                                                                            y0 <- expectInt x0
                                                                                                                                                                                                                                                                                                                                            Right (DecodedSExpr (SIntLit y0))
                                                                                                                                                                                                                                                                                                                                          _ -> malformed "typed SIntLit assembly"
                                                                                                                                                                                                                                                                                                                                        else
                                                                                                                                                                                                                                                                                                                                          if tag == 128
                                                                                                                                                                                                                                                                                                                                            then case fields of
                                                                                                                                                                                                                                                                                                                                              [x0] -> do
                                                                                                                                                                                                                                                                                                                                                y0 <- expectDouble x0
                                                                                                                                                                                                                                                                                                                                                Right (DecodedSExpr (SDoubleLit y0))
                                                                                                                                                                                                                                                                                                                                              _ -> malformed "typed SDoubleLit assembly"
                                                                                                                                                                                                                                                                                                                                            else
                                                                                                                                                                                                                                                                                                                                              if tag == 129
                                                                                                                                                                                                                                                                                                                                                then case fields of
                                                                                                                                                                                                                                                                                                                                                  [x0] -> do
                                                                                                                                                                                                                                                                                                                                                    y0 <- expectBool x0
                                                                                                                                                                                                                                                                                                                                                    Right (DecodedSExpr (SBoolLit y0))
                                                                                                                                                                                                                                                                                                                                                  _ -> malformed "typed SBoolLit assembly"
                                                                                                                                                                                                                                                                                                                                                else
                                                                                                                                                                                                                                                                                                                                                  if tag == 130
                                                                                                                                                                                                                                                                                                                                                    then case fields of
                                                                                                                                                                                                                                                                                                                                                      [x0] -> do
                                                                                                                                                                                                                                                                                                                                                        y0 <- expectText x0
                                                                                                                                                                                                                                                                                                                                                        Right (DecodedSExpr (SStringLit y0))
                                                                                                                                                                                                                                                                                                                                                      _ -> malformed "typed SStringLit assembly"
                                                                                                                                                                                                                                                                                                                                                    else
                                                                                                                                                                                                                                                                                                                                                      if tag == 131
                                                                                                                                                                                                                                                                                                                                                        then case fields of
                                                                                                                                                                                                                                                                                                                                                          [x0] -> do
                                                                                                                                                                                                                                                                                                                                                            y0 <- expectPrimitive x0
                                                                                                                                                                                                                                                                                                                                                            Right (DecodedSExpr (SPrimitive y0))
                                                                                                                                                                                                                                                                                                                                                          _ -> malformed "typed SPrimitive assembly"
                                                                                                                                                                                                                                                                                                                                                        else
                                                                                                                                                                                                                                                                                                                                                          if tag == 132
                                                                                                                                                                                                                                                                                                                                                            then case fields of
                                                                                                                                                                                                                                                                                                                                                              [x0, x1] -> do
                                                                                                                                                                                                                                                                                                                                                                y0 <- expectSExpr x0
                                                                                                                                                                                                                                                                                                                                                                y1 <- (expectList expectSAlternative) x1
                                                                                                                                                                                                                                                                                                                                                                Right (DecodedSExpr (SCase y0 y1))
                                                                                                                                                                                                                                                                                                                                                              _ -> malformed "typed SCase assembly"
                                                                                                                                                                                                                                                                                                                                                            else
                                                                                                                                                                                                                                                                                                                                                              if tag == 133
                                                                                                                                                                                                                                                                                                                                                                then case fields of
                                                                                                                                                                                                                                                                                                                                                                  [x0, x1] -> do
                                                                                                                                                                                                                                                                                                                                                                    y0 <- (expectList expectSStatement) x0
                                                                                                                                                                                                                                                                                                                                                                    y1 <- expectSExpr x1
                                                                                                                                                                                                                                                                                                                                                                    Right (DecodedSExpr (SDo y0 y1))
                                                                                                                                                                                                                                                                                                                                                                  _ -> malformed "typed SDo assembly"
                                                                                                                                                                                                                                                                                                                                                                else
                                                                                                                                                                                                                                                                                                                                                                  if tag == 134
                                                                                                                                                                                                                                                                                                                                                                    then case fields of
                                                                                                                                                                                                                                                                                                                                                                      [x0] -> do
                                                                                                                                                                                                                                                                                                                                                                        y0 <- (expectList (expectPair (expectList expectSPattern) expectSExpr)) x0
                                                                                                                                                                                                                                                                                                                                                                        Right (DecodedSExpr (SEquations y0))
                                                                                                                                                                                                                                                                                                                                                                      _ -> malformed "typed SEquations assembly"
                                                                                                                                                                                                                                                                                                                                                                    else
                                                                                                                                                                                                                                                                                                                                                                      if tag == 135
                                                                                                                                                                                                                                                                                                                                                                        then case fields of
                                                                                                                                                                                                                                                                                                                                                                          [x0, x1] -> do
                                                                                                                                                                                                                                                                                                                                                                            y0 <- (expectList (expectTriple expectText expectRecursiveMode expectSExpr)) x0
                                                                                                                                                                                                                                                                                                                                                                            y1 <- expectSExpr x1
                                                                                                                                                                                                                                                                                                                                                                            Right (DecodedSExpr (SLetRec y0 y1))
                                                                                                                                                                                                                                                                                                                                                                          _ -> malformed "typed SLetRec assembly"
                                                                                                                                                                                                                                                                                                                                                                        else
                                                                                                                                                                                                                                                                                                                                                                          if tag == 136
                                                                                                                                                                                                                                                                                                                                                                            then case fields of
                                                                                                                                                                                                                                                                                                                                                                              [x0, x1] -> do
                                                                                                                                                                                                                                                                                                                                                                                y0 <- expectText x0
                                                                                                                                                                                                                                                                                                                                                                                y1 <- (expectList (expectPair expectEvidenceRole expectText)) x1
                                                                                                                                                                                                                                                                                                                                                                                Right (DecodedSExpr (SWanted y0 y1))
                                                                                                                                                                                                                                                                                                                                                                              _ -> malformed "typed SWanted assembly"
                                                                                                                                                                                                                                                                                                                                                                            else
                                                                                                                                                                                                                                                                                                                                                                              if tag == 137
                                                                                                                                                                                                                                                                                                                                                                                then case fields of
                                                                                                                                                                                                                                                                                                                                                                                  [x0, x1] -> do
                                                                                                                                                                                                                                                                                                                                                                                    y0 <- expectSType x0
                                                                                                                                                                                                                                                                                                                                                                                    y1 <- expectSExpr x1
                                                                                                                                                                                                                                                                                                                                                                                    Right (DecodedSExpr (SChecked y0 y1))
                                                                                                                                                                                                                                                                                                                                                                                  _ -> malformed "typed SChecked assembly"
                                                                                                                                                                                                                                                                                                                                                                                else
                                                                                                                                                                                                                                                                                                                                                                                  if tag == 138
                                                                                                                                                                                                                                                                                                                                                                                    then case fields of
                                                                                                                                                                                                                                                                                                                                                                                      [x0] -> do
                                                                                                                                                                                                                                                                                                                                                                                        y0 <- expectSExpr x0
                                                                                                                                                                                                                                                                                                                                                                                        Right (DecodedSExpr (SSourceDefinition y0))
                                                                                                                                                                                                                                                                                                                                                                                      _ -> malformed "typed SSourceDefinition assembly"
                                                                                                                                                                                                                                                                                                                                                                                    else
                                                                                                                                                                                                                                                                                                                                                                                      if tag == 139
                                                                                                                                                                                                                                                                                                                                                                                        then case fields of
                                                                                                                                                                                                                                                                                                                                                                                          [x0, x1, x2] -> do
                                                                                                                                                                                                                                                                                                                                                                                            y0 <- expectText x0
                                                                                                                                                                                                                                                                                                                                                                                            y1 <- expectSourceSpan x1
                                                                                                                                                                                                                                                                                                                                                                                            y2 <- expectSExpr x2
                                                                                                                                                                                                                                                                                                                                                                                            Right (DecodedSExpr (SCallSite y0 y1 y2))
                                                                                                                                                                                                                                                                                                                                                                                          _ -> malformed "typed SCallSite assembly"
                                                                                                                                                                                                                                                                                                                                                                                        else
                                                                                                                                                                                                                                                                                                                                                                                          if tag == 140
                                                                                                                                                                                                                                                                                                                                                                                            then case fields of
                                                                                                                                                                                                                                                                                                                                                                                              [x0, x1, x2, x3, x4] -> do
                                                                                                                                                                                                                                                                                                                                                                                                y0 <- expectSPattern x0
                                                                                                                                                                                                                                                                                                                                                                                                y1 <- expectSExpr x1
                                                                                                                                                                                                                                                                                                                                                                                                y2 <- expectSExpr x2
                                                                                                                                                                                                                                                                                                                                                                                                y3 <- expectSExpr x3
                                                                                                                                                                                                                                                                                                                                                                                                y4 <- expectSExpr x4
                                                                                                                                                                                                                                                                                                                                                                                                Right (DecodedSExpr (SSharedBind y0 y1 y2 y3 y4))
                                                                                                                                                                                                                                                                                                                                                                                              _ -> malformed "typed SSharedBind assembly"
                                                                                                                                                                                                                                                                                                                                                                                            else
                                                                                                                                                                                                                                                                                                                                                                                              if tag == 141
                                                                                                                                                                                                                                                                                                                                                                                                then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                  [x0, x1] -> do
                                                                                                                                                                                                                                                                                                                                                                                                    y0 <- expectSExpr x0
                                                                                                                                                                                                                                                                                                                                                                                                    y1 <- (expectList (expectPair expectSInfixItem expectSExpr)) x1
                                                                                                                                                                                                                                                                                                                                                                                                    Right (DecodedSExpr (SInfixChain y0 y1))
                                                                                                                                                                                                                                                                                                                                                                                                  _ -> malformed "typed SInfixChain assembly"
                                                                                                                                                                                                                                                                                                                                                                                                else
                                                                                                                                                                                                                                                                                                                                                                                                  if tag == 142
                                                                                                                                                                                                                                                                                                                                                                                                    then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                      [x0, x1] -> do
                                                                                                                                                                                                                                                                                                                                                                                                        y0 <- expectSExpr x0
                                                                                                                                                                                                                                                                                                                                                                                                        y1 <- expectSInfixItem x1
                                                                                                                                                                                                                                                                                                                                                                                                        Right (DecodedSExpr (SLeftSection y0 y1))
                                                                                                                                                                                                                                                                                                                                                                                                      _ -> malformed "typed SLeftSection assembly"
                                                                                                                                                                                                                                                                                                                                                                                                    else
                                                                                                                                                                                                                                                                                                                                                                                                      if tag == 143
                                                                                                                                                                                                                                                                                                                                                                                                        then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                          [x0, x1] -> do
                                                                                                                                                                                                                                                                                                                                                                                                            y0 <- expectSInfixItem x0
                                                                                                                                                                                                                                                                                                                                                                                                            y1 <- expectSExpr x1
                                                                                                                                                                                                                                                                                                                                                                                                            Right (DecodedSExpr (SRightSection y0 y1))
                                                                                                                                                                                                                                                                                                                                                                                                          _ -> malformed "typed SRightSection assembly"
                                                                                                                                                                                                                                                                                                                                                                                                        else
                                                                                                                                                                                                                                                                                                                                                                                                          if tag == 144
                                                                                                                                                                                                                                                                                                                                                                                                            then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                              [x0] -> do
                                                                                                                                                                                                                                                                                                                                                                                                                y0 <- expectSExpr x0
                                                                                                                                                                                                                                                                                                                                                                                                                Right (DecodedSExpr (SUnaryNeg y0))
                                                                                                                                                                                                                                                                                                                                                                                                              _ -> malformed "typed SUnaryNeg assembly"
                                                                                                                                                                                                                                                                                                                                                                                                            else
                                                                                                                                                                                                                                                                                                                                                                                                              if tag == 145
                                                                                                                                                                                                                                                                                                                                                                                                                then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                  [x0, x1] -> do
                                                                                                                                                                                                                                                                                                                                                                                                                    y0 <- expectText x0
                                                                                                                                                                                                                                                                                                                                                                                                                    y1 <- (expectList (expectPair expectText expectSExpr)) x1
                                                                                                                                                                                                                                                                                                                                                                                                                    Right (DecodedSExpr (SRecordConstruct y0 y1))
                                                                                                                                                                                                                                                                                                                                                                                                                  _ -> malformed "typed SRecordConstruct assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                else
                                                                                                                                                                                                                                                                                                                                                                                                                  if tag == 146
                                                                                                                                                                                                                                                                                                                                                                                                                    then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                      [x0, x1] -> do
                                                                                                                                                                                                                                                                                                                                                                                                                        y0 <- expectSExpr x0
                                                                                                                                                                                                                                                                                                                                                                                                                        y1 <- (expectList (expectPair expectText expectSExpr)) x1
                                                                                                                                                                                                                                                                                                                                                                                                                        Right (DecodedSExpr (SRecordUpdate y0 y1))
                                                                                                                                                                                                                                                                                                                                                                                                                      _ -> malformed "typed SRecordUpdate assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                    else
                                                                                                                                                                                                                                                                                                                                                                                                                      if tag == 147
                                                                                                                                                                                                                                                                                                                                                                                                                        then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                          [x0, x1, x2] -> do
                                                                                                                                                                                                                                                                                                                                                                                                                            y0 <- expectSExpr x0
                                                                                                                                                                                                                                                                                                                                                                                                                            y1 <- expectSExpr x1
                                                                                                                                                                                                                                                                                                                                                                                                                            y2 <- expectSExpr x2
                                                                                                                                                                                                                                                                                                                                                                                                                            Right (DecodedSExpr (SGuard y0 y1 y2))
                                                                                                                                                                                                                                                                                                                                                                                                                          _ -> malformed "typed SGuard assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                        else
                                                                                                                                                                                                                                                                                                                                                                                                                          if tag == 148
                                                                                                                                                                                                                                                                                                                                                                                                                            then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                              [] -> Right (DecodedSExpr SGuardFail)
                                                                                                                                                                                                                                                                                                                                                                                                                              _ -> malformed "typed SGuardFail assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                            else
                                                                                                                                                                                                                                                                                                                                                                                                                              if tag == 149
                                                                                                                                                                                                                                                                                                                                                                                                                                then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                  [x0, x1] -> do
                                                                                                                                                                                                                                                                                                                                                                                                                                    y0 <- (expectList expectFixityDecl) x0
                                                                                                                                                                                                                                                                                                                                                                                                                                    y1 <- expectSExpr x1
                                                                                                                                                                                                                                                                                                                                                                                                                                    Right (DecodedSExpr (SFixityScope y0 y1))
                                                                                                                                                                                                                                                                                                                                                                                                                                  _ -> malformed "typed SFixityScope assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                else
                                                                                                                                                                                                                                                                                                                                                                                                                                  if tag == 150
                                                                                                                                                                                                                                                                                                                                                                                                                                    then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                      [x0, x1] -> do
                                                                                                                                                                                                                                                                                                                                                                                                                                        y0 <- expectText x0
                                                                                                                                                                                                                                                                                                                                                                                                                                        y1 <- (expectList (expectMaybe expectText)) x1
                                                                                                                                                                                                                                                                                                                                                                                                                                        Right (DecodedSPattern (SConstructorPattern y0 y1))
                                                                                                                                                                                                                                                                                                                                                                                                                                      _ -> malformed "typed SConstructorPattern assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                    else
                                                                                                                                                                                                                                                                                                                                                                                                                                      if tag == 151
                                                                                                                                                                                                                                                                                                                                                                                                                                        then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                          [x0] -> do
                                                                                                                                                                                                                                                                                                                                                                                                                                            y0 <- (expectMaybe expectText) x0
                                                                                                                                                                                                                                                                                                                                                                                                                                            Right (DecodedSPattern (SDefaultPattern y0))
                                                                                                                                                                                                                                                                                                                                                                                                                                          _ -> malformed "typed SDefaultPattern assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                        else
                                                                                                                                                                                                                                                                                                                                                                                                                                          if tag == 152
                                                                                                                                                                                                                                                                                                                                                                                                                                            then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                              [x0, x1] -> do
                                                                                                                                                                                                                                                                                                                                                                                                                                                y0 <- expectText x0
                                                                                                                                                                                                                                                                                                                                                                                                                                                y1 <- (expectList expectSPattern) x1
                                                                                                                                                                                                                                                                                                                                                                                                                                                Right (DecodedSPattern (SNestedPattern y0 y1))
                                                                                                                                                                                                                                                                                                                                                                                                                                              _ -> malformed "typed SNestedPattern assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                            else
                                                                                                                                                                                                                                                                                                                                                                                                                                              if tag == 153
                                                                                                                                                                                                                                                                                                                                                                                                                                                then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                  [x0, x1] -> do
                                                                                                                                                                                                                                                                                                                                                                                                                                                    y0 <- expectText x0
                                                                                                                                                                                                                                                                                                                                                                                                                                                    y1 <- expectSAnnotation x1
                                                                                                                                                                                                                                                                                                                                                                                                                                                    Right (DecodedSPattern (SAnnotatedPattern y0 y1))
                                                                                                                                                                                                                                                                                                                                                                                                                                                  _ -> malformed "typed SAnnotatedPattern assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                else
                                                                                                                                                                                                                                                                                                                                                                                                                                                  if tag == 154
                                                                                                                                                                                                                                                                                                                                                                                                                                                    then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                      [x0] -> do
                                                                                                                                                                                                                                                                                                                                                                                                                                                        y0 <- expectInt x0
                                                                                                                                                                                                                                                                                                                                                                                                                                                        Right (DecodedSPattern (SIntPattern y0))
                                                                                                                                                                                                                                                                                                                                                                                                                                                      _ -> malformed "typed SIntPattern assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                    else
                                                                                                                                                                                                                                                                                                                                                                                                                                                      if tag == 155
                                                                                                                                                                                                                                                                                                                                                                                                                                                        then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                          [x0] -> do
                                                                                                                                                                                                                                                                                                                                                                                                                                                            y0 <- expectText x0
                                                                                                                                                                                                                                                                                                                                                                                                                                                            Right (DecodedSPattern (SStringPattern y0))
                                                                                                                                                                                                                                                                                                                                                                                                                                                          _ -> malformed "typed SStringPattern assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                        else
                                                                                                                                                                                                                                                                                                                                                                                                                                                          if tag == 156
                                                                                                                                                                                                                                                                                                                                                                                                                                                            then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                              [x0, x1, x2] -> do
                                                                                                                                                                                                                                                                                                                                                                                                                                                                y0 <- expectSourceString x0
                                                                                                                                                                                                                                                                                                                                                                                                                                                                y1 <- expectText x1
                                                                                                                                                                                                                                                                                                                                                                                                                                                                y2 <- expectText x2
                                                                                                                                                                                                                                                                                                                                                                                                                                                                Right (DecodedSPattern (SOverloadedStringPattern y0 y1 y2))
                                                                                                                                                                                                                                                                                                                                                                                                                                                              _ -> malformed "typed SOverloadedStringPattern assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                            else
                                                                                                                                                                                                                                                                                                                                                                                                                                                              if tag == 157
                                                                                                                                                                                                                                                                                                                                                                                                                                                                then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                                  [x0] -> do
                                                                                                                                                                                                                                                                                                                                                                                                                                                                    y0 <- expectBool x0
                                                                                                                                                                                                                                                                                                                                                                                                                                                                    Right (DecodedSPattern (SBoolPattern y0))
                                                                                                                                                                                                                                                                                                                                                                                                                                                                  _ -> malformed "typed SBoolPattern assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                  if tag == 158
                                                                                                                                                                                                                                                                                                                                                                                                                                                                    then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                                      [x0, x1] -> do
                                                                                                                                                                                                                                                                                                                                                                                                                                                                        y0 <- expectText x0
                                                                                                                                                                                                                                                                                                                                                                                                                                                                        y1 <- expectSPattern x1
                                                                                                                                                                                                                                                                                                                                                                                                                                                                        Right (DecodedSPattern (SAsPattern y0 y1))
                                                                                                                                                                                                                                                                                                                                                                                                                                                                      _ -> malformed "typed SAsPattern assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                    else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                      if tag == 159
                                                                                                                                                                                                                                                                                                                                                                                                                                                                        then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                                          [x0] -> do
                                                                                                                                                                                                                                                                                                                                                                                                                                                                            y0 <- expectSPattern x0
                                                                                                                                                                                                                                                                                                                                                                                                                                                                            Right (DecodedSPattern (SLazyPattern y0))
                                                                                                                                                                                                                                                                                                                                                                                                                                                                          _ -> malformed "typed SLazyPattern assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                        else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                          if tag == 165
                                                                                                                                                                                                                                                                                                                                                                                                                                                                            then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                                              [x0, x1] -> do
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                y0 <- expectSPattern x0
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                y1 <- (expectList (expectPair expectText expectSPattern)) x1
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                Right (DecodedSPattern (SInfixPatternChain y0 y1))
                                                                                                                                                                                                                                                                                                                                                                                                                                                                              _ -> malformed "typed SInfixPatternChain assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                            else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                              if tag == 166
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  [x0, x1] -> do
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    y0 <- expectText x0
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    y1 <- (expectList (expectPair expectText expectSPattern)) x1
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    Right (DecodedSPattern (SRecordPattern y0 y1))
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  _ -> malformed "typed SRecordPattern assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  if tag == 160
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      [x0, x1] -> do
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        y0 <- expectSPattern x0
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        y1 <- expectSExpr x1
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        Right (DecodedSAlternative (SAlternative y0 y1))
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      _ -> malformed "typed SAlternative assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      if tag == 161
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          [x0, x1] -> do
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            y0 <- expectSPattern x0
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            y1 <- expectSExpr x1
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            Right (DecodedSStatement (SDoBind y0 y1))
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          _ -> malformed "typed SDoBind assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          if tag == 162
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              [x0] -> do
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                y0 <- expectSExpr x0
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                Right (DecodedSStatement (SDoThen y0))
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              _ -> malformed "typed SDoThen assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              if tag == 163
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  [x0, x1, x2] -> do
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    y0 <- expectText x0
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    y1 <- (expectMaybe expectSAnnotation) x1
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    y2 <- expectSExpr x2
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    Right (DecodedSStatement (SDoLet y0 y1 y2))
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  _ -> malformed "typed SDoLet assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  if tag == 164
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      [x0] -> do
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        y0 <- (expectList (expectTriple expectText expectRecursiveMode expectSExpr)) x0
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        Right (DecodedSStatement (SDoLetRec y0))
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      _ -> malformed "typed SDoLetRec assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      if tag == 170
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          [x0, x1] -> do
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            y0 <- expectText x0
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            y1 <- (expectList expectSType) x1
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            Right (DecodedSPredicate (SPredicate y0 y1))
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          _ -> malformed "typed SPredicate assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          if tag == 174
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              [x0, x1, x2, x3] -> do
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                y0 <- (expectList (expectPair expectText (expectMaybe expectKind))) x0
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                y1 <- (expectList expectSPredicate) x1
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                y2 <- expectText x2
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                y3 <- (expectList expectSType) x3
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                Right (DecodedSPredicate (SQuantifiedPredicate y0 y1 y2 y3))
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              _ -> malformed "typed SQuantifiedPredicate assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              if tag == 171
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  [x0, x1, x2, x3] -> do
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    y0 <- expectText x0
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    y1 <- (expectList (expectPair expectText expectKind)) x1
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    y2 <- (expectList expectSPredicate) x2
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    y3 <- (expectList (expectPair expectText expectSType)) x3
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    Right (DecodedSClassDecl (SClassDecl y0 y1 y2 y3))
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  _ -> malformed "typed SClassDecl assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  if tag == 172
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      [x0, x1, x2, x3, x4] -> do
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        y0 <- (expectList (expectPair expectText expectKind)) x0
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        y1 <- (expectList expectSPredicate) x1
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        y2 <- expectText x2
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        y3 <- (expectList expectSType) x3
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        y4 <- (expectList (expectPair expectText expectSExpr)) x4
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        Right (DecodedSInstanceDecl (SInstanceDecl y0 y1 y2 y3 y4))
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      _ -> malformed "typed SInstanceDecl assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      if tag == 180
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          [] -> Right (DecodedRole Modules.Value)
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          _ -> malformed "typed Modules.Value assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          if tag == 181
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              [] -> Right (DecodedRole Modules.Datatype)
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              _ -> malformed "typed Modules.Datatype assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              if tag == 182
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  [] -> Right (DecodedRole Modules.Class)
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  _ -> malformed "typed Modules.Class assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  if tag == 183
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      [x0] -> do
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        y0 <- expectText x0
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        Right (DecodedRole (Modules.Constructor y0))
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      _ -> malformed "typed Modules.Constructor assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      if tag == 184
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          [x0] -> do
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            y0 <- expectText x0
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            Right (DecodedRole (Modules.Method y0))
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          _ -> malformed "typed Modules.Method assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          if tag == 185
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              [] -> Right (DecodedRole Modules.BuiltinType)
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              _ -> malformed "typed Modules.BuiltinType assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              if tag == 186
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  [x0] -> do
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    y0 <- expectPrimitive x0
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    Right (DecodedRole (Modules.Primitive y0))
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  _ -> malformed "typed Modules.Primitive assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  if tag == 187
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      [x0] -> do
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        y0 <- expectBool x0
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        Right (DecodedRole (Modules.Boolean y0))
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      _ -> malformed "typed Modules.Boolean assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      if tag == 188
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          [] -> Right (DecodedRole Modules.ManagedConstraint)
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          _ -> malformed "typed Modules.ManagedConstraint assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          if tag == 190
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              [] -> Right (DecodedRole Modules.TypeSynonym)
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              _ -> malformed "typed Modules.TypeSynonym assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              if tag == 191
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  [x0] -> do
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    y0 <- expectText x0
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    Right (DecodedRole (Modules.FieldSelector y0))
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  _ -> malformed "typed Modules.FieldSelector assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  if tag == 189
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      [x0, x1, x2] -> do
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        y0 <- expectText x0
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        y1 <- expectText x1
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        y2 <- expectRole x2
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        Right (DecodedEntity (Modules.Entity y0 y1 y2))
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      _ -> malformed "typed Modules.Entity assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      if tag == 200
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        then Left "legacy-emlf-v1 artifacts are retired (reserved tag 200)"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          if tag == 201
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              [] -> Right (DecodedSourceSyntax SharedHaskellV1)
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              _ -> malformed "typed SharedHaskellV1 assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              if tag == 202
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  [] -> Right (DecodedSourceSyntax MetadataSyntax)
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  _ -> malformed "typed MetadataSyntax assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  if tag == 216
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      [] -> Right (DecodedSourceSyntax MlfHaskellV1)
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      _ -> malformed "typed MlfHaskellV1 assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      if tag == 203
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          [] -> Right (DecodedSelection Everything)
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          _ -> malformed "typed Everything assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          if tag == 204
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              [x0] -> do
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                y0 <- (expectList expectExport) x0
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                Right (DecodedSelection (Only y0))
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              _ -> malformed "typed Only assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              if tag == 205
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  [x0] -> do
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    y0 <- (expectList expectExport) x0
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    Right (DecodedSelection (Hiding y0))
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  _ -> malformed "typed Hiding assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  if tag == 206
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      [x0] -> do
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        y0 <- expectText x0
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        Right (DecodedExport (ExportValue y0))
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      _ -> malformed "typed ExportValue assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      if tag == 207
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          [x0, x1] -> do
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            y0 <- expectText x0
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            y1 <- expectMembers x1
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            Right (DecodedExport (ExportType y0 y1))
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          _ -> malformed "typed ExportType assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          if tag == 208
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              [x0] -> do
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                y0 <- expectText x0
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                Right (DecodedExport (ExportModule y0))
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              _ -> malformed "typed ExportModule assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              if tag == 209
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  [] -> Right (DecodedMembers Abstract)
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  _ -> malformed "typed Abstract assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  if tag == 210
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      [] -> Right (DecodedMembers AllMembers)
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      _ -> malformed "typed AllMembers assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      if tag == 211
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          [x0] -> do
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            y0 <- (expectList expectText) x0
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            Right (DecodedMembers (Members y0))
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          _ -> malformed "typed Members assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          if tag == 212
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              [x0, x1, x2, x3] -> do
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                y0 <- expectText x0
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                y1 <- expectBool x1
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                y2 <- (expectMaybe expectText) x2
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                y3 <- expectSelection x3
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                Right (DecodedImport (Import y0 y1 y2 y3))
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              _ -> malformed "typed Import assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              if tag == 213
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  [x0, x1, x2, x3, x4, x5, x6, x7, x8, x9, x10] -> do
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    y0 <- expectText x0
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    y1 <- (expectMaybe expectText) x1
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    y2 <- (expectMaybe (expectList expectExport)) x2
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    y3 <- (expectList expectImport) x3
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    y4 <- (expectList expectDataDecl) x4
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    y5 <- (expectList expectSClassDecl) x5
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    y6 <- (expectList expectSInstanceDecl) x6
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    y7 <- (expectList (expectTriple expectText (expectMaybe expectSAnnotation) expectSExpr)) x7
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    y8 <- (expectMaybe expectSExpr) x8
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    y9 <- expectSourceSyntax x9
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    y10 <- expectSourceFrontendDecls x10
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    Right (DecodedSourceModule (SourceModule y0 y1 y2 y3 y4 y5 y6 y7 y8 y9 y10))
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  _ -> malformed "typed SourceModule assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  if tag == 214
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      [x0, x1] -> do
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        y0 <- (expectList expectDataDecl) x0
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        y1 <- expectSExpr x1
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        Right (DecodedSProgram (SProgram y0 y1))
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      _ -> malformed "typed SProgram assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      if tag == 215
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          [x0, x1, x2, x3] -> do
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            y0 <- (expectList expectDataDecl) x0
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            y1 <- (expectList expectSClassDecl) x1
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            y2 <- (expectList expectSInstanceDecl) x2
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            y3 <- expectSExpr x3
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            Right (DecodedSProgram (SClassProgram y0 y1 y2 y3))
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          _ -> malformed "typed SClassProgram assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          if tag == 240
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              [x0, x1, x2, x3, x4, x5, x6, x7] -> do
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                y0 <- expectText x0
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                y1 <- (expectList (expectPair expectText expectText)) x1
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                y2 <- (expectList expectEntity) x2
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                y3 <- (expectList expectDataDecl) x3
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                y4 <- (expectList expectSClassDecl) x4
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                y5 <- (expectList (expectPair expectText expectInterfaceInstance)) x5
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                y6 <- (expectList (expectPair expectText expectXType)) x6
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                y7 <- expectText x7
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                Separate.admitInterfaceQuantifiedPredicates y4 []
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                Right (DecodedUnitInterface (Separate.UnitInterface y0 y1 y2 y3 y4 y5 y6 y7))
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              _ -> malformed "typed Separate.UnitInterface assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              if tag == 242
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  [x0, x1, x2, x3, x4, x5, x6, x7, x8, x9, x10, x11, x12, x13] -> do
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    y0 <- expectText x0
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    y1 <- (expectList (expectTriple expectText expectText expectText)) x1
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    y2 <- (expectList expectText) x2
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    y3 <- (expectList (expectPair expectText (expectList expectEntity))) x3
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    y4 <- (expectList (expectPair expectText (expectList expectText))) x4
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    y5 <- (expectList expectDataDecl) x5
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    y6 <- (expectList expectSClassDecl) x6
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    y7 <- (expectList (expectPair expectText expectInterfaceInstance)) x7
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    y8 <- (expectList expectDataDecl) x8
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    y9 <- (expectList (expectPair expectText expectXType)) x9
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    y10 <- expectText x10
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    y11 <- expectText x11
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    y12 <- (expectList (expectPair expectText expectBool)) x12
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    y13 <- expectFrontendMetadata x13
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    Separate.admitInterfaceQuantifiedPredicates y6 []
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    Right (DecodedCrateInterfaceFields (CrateInterfaceFields y0 y1 y2 y3 y4 y5 y6 y7 y8 y9 y10 y11 y12 y13))
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  _ -> malformed "typed CrateInterfaceFields assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  if tag == 243
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      [x0, x1, x2] -> do
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        y0 <- expectBool x0
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        y1 <- expectCrateInterfaceFields x1
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        y2 <- (expectList expectRawUnitObject) x2
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        Right (DecodedCrateObjectFields (CrateObjectFields y0 y1 y2))
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      _ -> malformed "typed CrateObjectFields assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      if tag == 32
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          [x0] -> do
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            y0 <- expectInt x0
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            result <- primitiveFromCode y0
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            Right (DecodedPrimitive result)
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          _ -> malformed "typed Primitive assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          if tag == 173 || tag == 175
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            then assembleInterfaceInstance tag fields
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              if tag == 241
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  [x0, x1] -> do
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    y0 <- expectUnitInterface x0
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    y1 <- expectXTerm x1
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    Right (DecodedRawUnitObject (Separate.UnitObject y0 y1))
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  _ -> malformed "typed Separate.UnitObject assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  if tag == 244
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      [x0] -> do
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        y0 <- (expectList expectDataDecl) x0
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        Right (DecodedDataContext (y0))
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      _ -> malformed "typed DataContext assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      if tag == 250
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          [x0, x1] -> do
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            y0 <- expectSlot x0
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            y1 <- expectText x1
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            Right (DecodedBinder (Binder y0 y1))
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          _ -> malformed "typed Binder assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          if tag == 251
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              [x0] -> do
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                y0 <- expectText x0
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                Right (DecodedTermRef (LexicalRef y0))
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              _ -> malformed "typed LexicalRef assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              if tag == 252
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  [x0] -> do
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    y0 <- expectBinder x0
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    Right (DecodedTermRef (LocalRef y0))
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  _ -> malformed "typed LocalRef assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  if tag == 253
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      [x0, x1] -> do
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        y0 <- expectSlot x0
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        y1 <- expectText x1
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        Right (DecodedTermRef (DeclRef y0 y1))
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      _ -> malformed "typed DeclRef assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      if tag == 254
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          [x0] -> do
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            y0 <- expectSlot x0
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            Right (DecodedScopeOwner (ModuleScope y0))
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          _ -> malformed "typed ModuleScope assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          if tag == 255
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              [x0] -> do
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                y0 <- expectSlot x0
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                Right (DecodedScopeOwner (InstanceScope y0))
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              _ -> malformed "typed InstanceScope assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              if tag == 256
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  [] -> Right (DecodedScopeOwner GlobalScope)
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  _ -> malformed "typed GlobalScope assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  if tag == 257
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      [x0, x1] -> do
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        y0 <- expectScopeOwner x0
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        y1 <- (expectList (expectPair expectEvidenceRole expectTermRef)) x1
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        Right (DecodedCandidateEnvironment (CandidateEnvironment y0 y1))
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      _ -> malformed "typed CandidateEnvironment assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      if tag == 220
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          [x0, x1, x2, x3, x4, x5, x6] -> do
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            y0 <- (expectList (expectPair expectEntity expectFixity)) x0
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            y1 <- (expectList expectTypeSynonymDecl) x1
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            y2 <- (expectList (expectTriple expectText expectText expectText)) x2
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            y3 <- (expectList (expectTriple expectText expectText (expectList expectText))) x3
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            y4 <- (expectList (expectTriple expectText expectText expectText)) x4
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            y5 <- (expectList (expectTriple expectText (expectList expectBool) expectText)) x5
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            y6 <- (expectList (expectPair expectText (expectList (expectPair (expectList expectInt) (expectList expectInt))))) x6
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            Right (DecodedFrontendMetadata (Modules.FrontendMetadata y0 y1 y2 y3 y4 y5 y6))
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          _ -> malformed "typed Modules.FrontendMetadata assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          if tag == 221
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              [x0] -> do y0 <- expectInt x0; Right (DecodedFixity (InfixLeft y0))
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              _ -> malformed "typed InfixLeft assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              if tag == 222
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  [x0] -> do y0 <- expectInt x0; Right (DecodedFixity (InfixRight y0))
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  _ -> malformed "typed InfixRight assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  if tag == 223
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      [x0] -> do y0 <- expectInt x0; Right (DecodedFixity (InfixNone y0))
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      _ -> malformed "typed InfixNone assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      if tag == 224
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          [x0, x1, x2] -> do
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            y0 <- expectText x0
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            y1 <- (expectList (expectPair expectText expectKind)) x1
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            y2 <- expectSType x2
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            Right (DecodedTypeSynonymDecl (TypeSynonymDecl y0 y1 y2))
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          _ -> malformed "typed TypeSynonymDecl assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          if tag == 225
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              [x0, x1, x2] -> do
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                y0 <- expectText x0
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                y1 <- expectBool x1
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                y2 <- (expectMaybe expectSourceSpan) x2
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                Right (DecodedSInfixItem (SInfixItem y0 y1 y2))
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              _ -> malformed "typed SInfixItem assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              if tag == 226
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  [x0, x1] -> do
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    y0 <- expectFixity x0
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    y1 <- (expectList expectText) x1
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    Right (DecodedFixityDecl (FixityDecl y0 y1))
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  _ -> malformed "typed FixityDecl assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  if tag == 227
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      [x0, x1, x2] -> do
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        y0 <- expectText x0
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        y1 <- expectText x1
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        y2 <- (expectList expectText) x2
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        Right (DecodedRecordFieldDecl (RecordFieldDecl y0 y1 y2))
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      _ -> malformed "typed RecordFieldDecl assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      if tag == 228
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          [x0, x1, x2, x3, x4, x5, x6, x7] -> do
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            y0 <- (expectList expectFixityDecl) x0
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            y1 <- (expectList expectTypeSynonymDecl) x1
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            y2 <- (expectList (expectPair expectText expectText)) x2
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            y3 <- (expectList (expectPair expectText (expectList expectBool))) x3
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            y4 <- (expectList expectRecordFieldDecl) x4
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            y5 <- (expectList (expectTriple expectText expectText expectSExpr)) x5
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            y6 <- (expectList (expectPair expectText (expectList (expectPair (expectList expectInt) (expectList expectInt))))) x6
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            y7 <- expectBool x7
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            Right (DecodedSourceFrontendDecls (SourceFrontendDecls y0 y1 y2 y3 y4 y5 y6 y7))
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          _ -> malformed "typed SourceFrontendDecls assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          if tag == 260
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              [x0, x1, x2] -> do
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                y0 <- expectBinder x0
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                y1 <- (expectMaybe expectSAnnotation) x1
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                y2 <- expectSExpr x2
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                Right (DecodedSExpr (SLocalLambda y0 y1 y2))
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              _ -> malformed "typed SLocalLambda assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              if tag == 261
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  [x0, x1, x2] -> do
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    y0 <- expectBinder x0
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    y1 <- expectSExpr x1
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    y2 <- expectSExpr x2
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    Right (DecodedSExpr (SLocalLet y0 y1 y2))
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  _ -> malformed "typed SLocalLet assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  if tag == 262
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      [x0, x1] -> do
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        y0 <- (expectList (expectTriple expectBinder expectRecursiveMode expectSExpr)) x0
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        y1 <- expectSExpr x1
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        Right (DecodedSExpr (SLocalRec y0 y1))
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      _ -> malformed "typed SLocalRec assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      if tag == 263
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          [x0] -> do
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            y0 <- expectBinder x0
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            Right (DecodedSExpr (SLocalUse y0))
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          _ -> malformed "typed SLocalUse assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          if tag == 264
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              [x0, x1] -> do
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                y0 <- expectSlot x0
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                y1 <- expectText x1
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                Right (DecodedSExpr (SGlobal y0 y1))
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              _ -> malformed "typed SGlobal assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              if tag == 265
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  [x0, x1] -> do
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    y0 <- (expectList expectSlot) x0
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    y1 <- expectSExpr x1
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    Right (DecodedSExpr (SDeclScope y0 y1))
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  _ -> malformed "typed SDeclScope assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  if tag == 266
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      [x0, x1] -> do
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        y0 <- (expectList expectText) x0
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        y1 <- expectSExpr x1
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        Right (DecodedSExpr (SGivenScope y0 y1))
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      _ -> malformed "typed SGivenScope assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      if tag == 267
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          [x0, x1] -> do
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            y0 <- expectText x0
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            y1 <- expectCandidateEnvironment x1
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            Right (DecodedSExpr (SWantedScope y0 y1))
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          _ -> malformed "typed SWantedScope assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          if tag == 268
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              [x0, x1] -> do
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                y0 <- expectText x0
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                y1 <- (expectList (expectPair expectEvidenceRole expectTermRef)) x1
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                Right (DecodedSExpr (SWantedRefs y0 y1))
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              _ -> malformed "typed SWantedRefs assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              if tag == 269
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  [x0, x1] -> do
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    y0 <- (expectList expectText) x0
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    y1 <- expectSExpr x1
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    Right (DecodedSExpr (SBindDictionaries y0 y1))
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  _ -> malformed "typed SBindDictionaries assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  if tag == 270
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      [x0, x1] -> do
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        y0 <- expectTermRef x0
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        y1 <- (expectList expectText) x1
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        Right (DecodedSExpr (SApplyDictionaries y0 y1))
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      _ -> malformed "typed SApplyDictionaries assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      if tag == 271
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          [x0, x1] -> do
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            y0 <- expectText x0
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            y1 <- (expectList (expectMaybe expectBinder)) x1
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            Right (DecodedSPattern (SLocalConstructorPattern y0 y1))
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          _ -> malformed "typed SLocalConstructorPattern assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          if tag == 272
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              [x0] -> do
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                y0 <- expectBinder x0
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                Right (DecodedSPattern (SLocalVariablePattern y0))
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              _ -> malformed "typed SLocalVariablePattern assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              if tag == 273
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  [x0, x1] -> do
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    y0 <- expectBinder x0
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    y1 <- expectSAnnotation x1
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    Right (DecodedSPattern (SLocalAnnotatedPattern y0 y1))
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  _ -> malformed "typed SLocalAnnotatedPattern assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  if tag == 274
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      [x0, x1] -> do
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        y0 <- expectBinder x0
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        y1 <- expectSPattern x1
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        Right (DecodedSPattern (SLocalAsPattern y0 y1))
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      _ -> malformed "typed SLocalAsPattern assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    else
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      if tag == 275
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        then case fields of
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          [x0, x1, x2] -> do
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            y0 <- expectSourceString x0
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            y1 <- expectTermRef x1
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            y2 <- expectTermRef x2
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            Right (DecodedSPattern (SIndexedStringPattern y0 y1 y2))
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          _ -> malformed "typed SIndexedStringPattern assembly"
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        else malformed "typed assembly tag"

-- Source instances (172) preserve predicates and method bodies verbatim.
-- Only the sixth field of an interface instance (175) may add an origin.
-- Check the real context before adding it so a forged prefix cannot pass.
assembleInterfaceInstance :: Int -> [Decoded] -> Either String Decoded
assembleInterfaceInstance tag fields =
  let build x0 x1 x2 x3 x4 prefix = do
        vars <- expectList (expectPair expectText expectKind) x0
        ctx <- expectList expectSPredicate x1
        cls <- expectText x2
        args <- expectList expectSType x3
        methods <- expectList expectText x4
        let inst = SInstanceDecl vars (S.append prefix ctx) cls args (interfaceMethods methods [])
        if S.isJust (Surface.viaType ctx)
          then malformed "reserved interface predicate"
          else do
            Separate.admitInterfaceQuantifiedPredicates [] [("", inst)]
            Right (DecodedInterfaceInstance inst)
   in case (tag, fields) of
        (173, [x0, x1, x2, x3, x4]) -> build x0 x1 x2 x3 x4 []
        (175, [x0, x1, x2, x3, x4, x5]) -> do
          via <- expectSType x5
          build x0 x1 x2 x3 x4 [Surface.viaOrigin via]
        _ -> malformed "typed InterfaceInstance assembly"

-- Exact body produced by Separate.stripInstance, without a non-tail map.
interfaceMethods :: [String] -> [(String, SExpr)] -> [(String, SExpr)]
interfaceMethods names acc = case names of
  [] -> S.reverse acc
  name : rest ->
    interfaceMethods
      rest
      ((name, SApp (SPrimitive PPanic) (SStringLit "interface method")) : acc)
