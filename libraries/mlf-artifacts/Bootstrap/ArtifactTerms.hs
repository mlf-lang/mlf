-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

-- XT v1 is a single open term. Structural decoding does not prove binding,
-- visibility, kinds or validity of evidence. Those need the owner's context.
module Bootstrap.ArtifactTerms (encode, decode) where

import qualified Bootstrap.ArtifactDeclarations as D
import qualified Bootstrap.ArtifactTypes as T
import qualified Bootstrap.BinaryCodec as W
import qualified Bootstrap.Primitive as P
import qualified Bootstrap.Std as S
import Bootstrap.Types
import MLF.Primitive

-- Structural words and slots are minimal ULEB. Identities and literal bits
-- are signed LE64. The first use of a local slot defines its numeric ID.
-- Hints are per occurrence. Even a shared ID can have different hints.
fixed = D.Codec T.putFixed T.getFixed
variable = D.via (\(XTyVar i) -> i) XTyVar fixed
local = D.via (\(XName i hint) -> (i,hint)) (\(i,hint) -> XName i hint)
          (D.pair (D.Codec T.putLocal T.getLocal) text)
flag :: D.Codec Bool
flag = D.Codec (\b -> T.putWord (if b then 1 else 0)) (\input -> do
  (n, next) <- T.getWord input
  W.checkRead (n <= 1) "term flag"
  W.returnRead (n == 1, next))

optional :: forall a. D.Codec a -> D.Codec (Maybe a)
optional item = D.Codec write read
  where
    write value out = case value of
      Nothing -> T.putWord 0 out
      Just x -> T.putWord 1 out >>= D.put item x
    read input = do
      (present, next) <- D.get flag input
      if present
        then do
          (x, final) <- D.get item next
          W.returnRead (Just x, final)
        else W.returnRead (Nothing, next)

-- Empty strings have exactly one encoding and occupy no symbol slot.
text :: D.Codec String
text = D.via (\s -> if eqString s "" then Nothing else Just s)
         (S.fromMaybe "") (optional D.name)
projection = D.pair (D.list (D.triple local variable (optional variable))) local
declarations = D.list D.declaration
rowInfo = D.pair text flag

patternCodec :: D.Codec XPattern
patternCodec = D.Codec write read
  where
    one = optional local
    fields = D.pair D.name (D.list one)
    write value out = case value of
      XConstructorPattern n xs -> T.putWord 90 out >>= D.put fields (n,xs)
      XDefaultPattern x -> T.putWord 91 out >>= D.put one x
    read input = do
      (tag, next) <- T.getWord input
      case tag of
        90 -> do
          ((n,xs), final) <- D.get fields next
          W.returnRead (XConstructorPattern n xs, final)
        91 -> do
          (x, final) <- D.get one next
          W.returnRead (XDefaultPattern x, final)
        _ -> W.failRead "term pattern"

-- One postorder program, terminated by zero. Stack operands are concrete
-- syntax. Intermediate rows can only be consumed by the matching parent.
data TermNode = K !Kind | Y !XType | E !XComputation | X !XTerm
          | Binding !(XName,XType,XTerm) | Alt !XAlternative | Row !(String,Bool,XTerm)
-- A frame represents work after a child. Siblings stored here are
-- intentionally lazy. Each list retains just its unexplored suffix.
data Task
  = End
  | Code !Int Task
  | Variable !Int XTyVar Task
  | Local !Int XName Task
  | ThenX XTerm Task
  | ThenY !Int XType Task
  | ThenKind Kind Task
  | ThenProof !Int XComputation Task
  | TermBody XTerm Task
  | Pattern XPattern Task
  | Declarations [DataDecl] Task
  | Types !Int !Int [XType] String Task
  | PrimArgs !Int [XType] Int Task
  | Bindings !Int [(XName,XType,XTerm)] Task
  | Alternatives !Int [XAlternative] Task
  | Rows !Int [(String,Bool,XTerm)] XName Task
  | RowEnd String Bool Task
  | TermBound XType Task

-- Only the driver enters declaration codecs. A pause retains the two
-- slot tables and the remaining allowance of this same XT payload.
data TermSection = TermBranch XPattern | TermLayouts [DataDecl] | TermFields [(XName,XTyVar,Maybe XTyVar)] XName
data TermExit = TermDone T.Direct | TermPause !Int Task T.Direct TermSection

putText :: String -> T.Direct -> IO T.Direct
putText value out =
  if T.stopped out then ioReturn out else
    if eqString value "" then T.directWord 0 out else do
      next <- T.directWord 1 out
      T.directName value next

putName :: XName -> T.Direct -> IO T.Direct
putName name out =
  if T.stopped out then ioReturn out else case name of
    XName i hint -> do
      next <- T.directLocal i out
      putText hint next

variableId :: XTyVar -> Int
variableId (XTyVar i) = i

putVar :: Int -> XTyVar -> T.Direct -> IO T.Direct
putVar tag v out = do
  next <- T.directWord tag out
  T.directFixed (variableId v) next

-- level is the depth of the completed child. A zero tag means
-- its payload has already been emitted. A real zero ends only the root.
advance :: Int -> Int -> Task -> T.Direct -> IO TermExit
advance level tag pending previous = do
  out <- if tag == 0 then ioReturn previous else T.directWord tag previous
  if T.stopped out then ioReturn (TermDone out) else case pending of
    End -> do
      final <- T.directWord 0 out
      ioReturn (TermDone final)
    Code n rest -> advance (level - 1) n rest out
    Variable n v rest -> do
      next <- putVar n v out
      advance (level - 1) 0 rest next
    Local n name rest -> do
      one <- T.directWord n out
      next <- putName name one
      advance (level - 1) 0 rest next
    ThenX b rest -> emitTerm level b (Code 72 rest) out
    ThenY n b rest -> emitType level b (Code n rest) out
    ThenKind b rest -> emitKind level b (Code 11 rest) out
    ThenProof n b rest -> emitProof level b (Code n rest) out
    TermBody b rest -> emitTerm level b rest out
    TermBound b rest -> emitType level b rest out
    RowEnd s b rest -> do
      one <- T.directWord 97 out
      two <- putText s one
      next <- T.directWord (if b then 1 else 0) two
      advance (level - 1) 0 rest next
    Pattern p rest -> do
      next <- T.directWord 92 out
      ioReturn (TermPause (level - 1) rest next (TermBranch p))
    Declarations ds rest -> do
      next <- T.directWord 84 out
      ioReturn (TermPause (level - 1) rest next (TermLayouts ds))
    Types n count xs name rest -> case xs of
      [] -> do
        one <- T.directWord n out
        two <- T.directWord count one
        next <- T.directName name two
        advance (level - 1) 0 rest next
      a:more -> emitType level a (Types n (count + 1) more name rest) out
    PrimArgs count xs op rest -> case xs of
      [] -> do
        one <- T.directWord 81 out
        two <- T.directWord count one
        next <- T.directWord op two
        advance (level - 1) 0 rest next
      a:more -> emitType level a (PrimArgs (count + 1) more op rest) out
    Bindings count bs rest -> case bs of
      [] -> do
        one <- T.directWord 76 out
        next <- T.directWord count one
        advance (level - 1) 0 rest next
      (n,a,b):more -> do
        next <- T.directDepth level out
        if T.stopped next then ioReturn (TermDone next) else emitType (level + 1) a (TermBody b (Local 96 n (Bindings (count + 1) more rest))) next
    Alternatives count alts rest -> case alts of
      [] -> do
        one <- T.directWord 83 out
        next <- T.directWord count one
        advance (level - 1) 0 rest next
      (XAlternative p term):more -> do
        next <- T.directDepth level out
        if T.stopped next then ioReturn (TermDone next) else emitTerm (level + 1) term (Pattern p (Alternatives (count + 1) more rest)) next
    Rows count rs name rest -> case rs of
      [] -> do
        one <- T.directWord 95 out
        two <- T.directWord count one
        next <- putName name two
        advance (level - 1) 0 rest next
      (s,b,term):more -> do
        next <- T.directDepth level out
        if T.stopped next then ioReturn (TermDone next) else emitTerm (level + 1) term (RowEnd s b (Rows (count + 1) more name rest)) next

emitKind :: Int -> Kind -> Task -> T.Direct -> IO TermExit
emitKind level k rest previous = do
  out <- if T.stopped previous then ioReturn previous else seq k (T.directDepth level previous)
  if T.stopped out then ioReturn (TermDone out) else case k of
    Star -> advance level 10 rest out
    KArrow a b -> emitKind (level + 1) a (ThenKind b rest) out

emitType :: Int -> XType -> Task -> T.Direct -> IO TermExit
emitType level ty rest previous = do
  out <- if T.stopped previous then ioReturn previous else seq ty (T.directDepth level previous)
  let d = level + 1
  if T.stopped out then ioReturn (TermDone out) else case ty of
    XVar i -> do
      next <- putVar 40 i out
      advance level 0 rest next
    XBot -> advance level 41 rest out
    XBotKind k -> emitKind d k (Code 42 rest) out
    XArrow a b -> emitType d a (ThenY 43 b rest) out
    XCon n xs -> advance d 0 (Types 44 0 xs n rest) out
    XApply a b -> emitType d a (ThenY 45 b rest) out
    XForall i a b -> emitType d a (TermBound b (Variable 46 i rest)) out

emitProof :: Int -> XComputation -> Task -> T.Direct -> IO TermExit
emitProof level proof rest previous = do
  out <- if T.stopped previous then ioReturn previous else seq proof (T.directDepth level previous)
  let d = level + 1
  if T.stopped out then ioReturn (TermDone out) else case proof of
    XRefl -> advance level 50 rest out
    XBottom a -> emitType d a (Code 51 rest) out
    XHyp i -> do
      next <- putVar 52 i out
      advance level 0 rest next
    XInner e -> emitProof d e (Code 53 rest) out
    XOuter i e -> emitProof d e (Variable 54 i rest) out
    XElim -> advance level 55 rest out
    XIntro i -> do
      next <- putVar 56 i out
      advance level 0 rest next
    XIntroKind i k -> emitKind d k (Variable 57 i rest) out
    XThen a b -> emitProof d a (ThenProof 58 b rest) out

emitTerm :: Int -> XTerm -> Task -> T.Direct -> IO TermExit
emitTerm level term rest previous = do
  out <- if T.stopped previous then ioReturn previous else seq term (T.directDepth level previous)
  let d = level + 1
  if T.stopped out then ioReturn (TermDone out) else case term of
    XVarTerm name -> do
      one <- T.directWord 70 out
      next <- putName name one
      advance level 0 rest next
    XAbs name a b -> emitType d a (TermBody b (Local 71 name rest)) out
    XApp a b -> emitTerm d a (ThenX b rest) out
    XTypeAbs i a b -> emitType d a (TermBody b (Variable 73 i rest)) out
    XTypeApp t e -> emitTerm d t (ThenProof 74 e rest) out
    XLet name a b -> emitTerm d a (TermBody b (Local 75 name rest)) out
    XLetRec bs t -> emitTerm d t (Bindings 0 bs rest) out
    XIntTerm n -> do
      one <- T.directWord 77 out
      next <- T.directFixed n one
      advance level 0 rest next
    XDoubleTerm n -> do
      one <- T.directWord 78 out
      next <- T.directFixed (doubleToBits n) one
      advance level 0 rest next
    XBoolTerm b -> do
      one <- T.directWord 79 out
      next <- T.directWord (if b then 1 else 0) one
      advance level 0 rest next
    XStringTerm s -> do
      one <- T.directWord 80 out
      next <- putText s one
      advance level 0 rest next
    XPrimitive p xs -> advance d 0 (PrimArgs 0 xs (P.primitiveCode p) rest) out
    XConstructor n xs -> advance d 0 (Types 82 0 xs n rest) out
    XCase t a alts -> emitTerm d t (TermBound a (Alternatives 0 alts rest)) out
    XWithData ds t -> emitTerm d t (Declarations ds rest) out
    XProjection ps name -> do
      next <- T.directWord 94 out
      ioReturn (TermPause level rest next (TermFields ps name))
    XInstantiationSpine name rs -> advance d 0 (Rows 0 rs name rest) out

drive :: TermExit -> IO T.Direct
drive (TermDone result) = ioReturn result
drive (TermPause level rest out item) = do
  let action = case item of
        TermBranch p -> D.put patternCodec p
        TermLayouts ds -> T.putNested level (D.put declarations ds)
        TermFields ps name -> D.put projection (ps,name)
  next <- T.directSection action out
  step <- advance level 0 rest next
  drive step

encode :: T.Budget -> XTerm -> IO (Either String (ByteArray,T.Budget))
encode budget root = T.runDirect budget (\out -> do
  x <- T.directWord 88 out
  t <- T.directWord 84 x
  v <- T.directWord 1 t
  first <- emitTerm 1 root End v
  drive first)

data Operand = Operand !Int !TermNode

asType :: TermNode -> Either String XType
asType (Y a) = Right a
asType _ = Left "term type"
asAlt :: TermNode -> Either String XAlternative
asAlt (Alt a) = Right a
asAlt _ = Left "term alternative"
asBinding :: TermNode -> Either String (XName,XType,XTerm)
asBinding (Binding b) = Right b
asBinding _ = Left "term binding"
asRow :: TermNode -> Either String (String,Bool,XTerm)
asRow (Row r) = Right r
asRow _ = Left "term row"

-- Pop in reverse order. Never allocate an array based on a claimed arity.
pop :: forall a. (TermNode -> Either String a) -> Int -> [Operand] -> [a] -> Int -> Either String ([a],Int,[Operand])
pop project count stack acc height =
  if count == 0
    then Right (acc,height,stack)
    else case stack of
      [] -> Left "term arity"
      Operand d node : rest -> case project node of
        Left message -> Left message
        Right value ->
          let more = value : acc
              h = S.max height d
           in seq more (seq h (pop project (count - 1) rest more h))

readNodes :: [Operand] -> T.Input -> W.Read (XTerm,T.Input)
readNodes stack input = do
  (tag, next) <- T.getWord input
  let push h node rest cursor = do
        T.inputDepth "term depth" (h + 1) cursor
        let top = Operand (h + 1) node
        seq top (readNodes (top : rest) cursor)
      field codec build h rest cursor = do
        (v, after) <- D.get codec cursor
        push h (build v) rest after
      leaf node = push 0 node stack next
      literal codec build = field codec build 0 stack next
      many project = do
        (count, cursor) <- T.getWord next
        (xs,h,rest) <- W.liftEither (pop project count stack [] 0)
        W.returnRead (xs,h,rest,cursor)
  case (tag,stack) of
    (0,[Operand _ (X root)]) -> W.returnRead (root,next)
    (0,_) -> W.failRead "term root"
    (10,_) -> leaf (K Star)
    (11,Operand j (K b) : Operand i (K a) : rest) -> push (S.max i j) (K (KArrow a b)) rest next
    (40,_) -> literal variable (\v -> Y (XVar v))
    (41,_) -> leaf (Y XBot)
    (42,Operand h (K k) : rest) -> push h (Y (XBotKind k)) rest next
    (43,Operand j (Y b) : Operand i (Y a) : rest) -> push (S.max i j) (Y (XArrow a b)) rest next
    (44,_) -> do
      (xs,h,rest,cursor) <- many asType
      field D.name (\n -> Y (XCon n xs)) h rest cursor
    (45,Operand j (Y b) : Operand i (Y a) : rest) -> push (S.max i j) (Y (XApply a b)) rest next
    (46,Operand j (Y b) : Operand i (Y a) : rest) ->
      field variable (\v -> Y (XForall v a b)) (S.max i j) rest next
    (50,_) -> leaf (E XRefl)
    (51,Operand h (Y a) : rest) -> push h (E (XBottom a)) rest next
    (52,_) -> literal variable (\v -> E (XHyp v))
    (53,Operand h (E e) : rest) -> push h (E (XInner e)) rest next
    (54,Operand h (E e) : rest) -> field variable (\v -> E (XOuter v e)) h rest next
    (55,_) -> leaf (E XElim)
    (56,_) -> literal variable (\v -> E (XIntro v))
    (57,Operand h (K k) : rest) -> field variable (\v -> E (XIntroKind v k)) h rest next
    (58,Operand j (E b) : Operand i (E a) : rest) -> push (S.max i j) (E (XThen a b)) rest next
    (70,_) -> literal local (\n -> X (XVarTerm n))
    (71,Operand j (X b) : Operand i (Y a) : rest) ->
      field local (\n -> X (XAbs n a b)) (S.max i j) rest next
    (72,Operand j (X b) : Operand i (X a) : rest) -> push (S.max i j) (X (XApp a b)) rest next
    (73,Operand j (X b) : Operand i (Y a) : rest) ->
      field variable (\v -> X (XTypeAbs v a b)) (S.max i j) rest next
    (74,Operand j (E b) : Operand i (X a) : rest) -> push (S.max i j) (X (XTypeApp a b)) rest next
    (75,Operand j (X b) : Operand i (X a) : rest) ->
      field local (\n -> X (XLet n a b)) (S.max i j) rest next
    (76,_) -> do
      (bs,h,left,cursor) <- many asBinding
      case left of
        Operand i (X x) : rest -> push (S.max i h) (X (XLetRec bs x)) rest cursor
        _ -> W.failRead "term let body"
    (77,_) -> literal fixed (\n -> X (XIntTerm n))
    (78,_) -> literal fixed (\n -> X (XDoubleTerm (doubleFromBits n)))
    (79,_) -> literal flag (\b -> X (XBoolTerm b))
    (80,_) -> literal text (\s -> X (XStringTerm s))
    (81,_) -> do
      (xs,h,rest,cursor) <- many asType
      (code,after) <- T.getWord cursor
      case S.find (\p -> P.primitiveCode p == code) P.allPrimitives of
        Nothing -> W.failRead "term primitive"
        Just p -> push h (X (XPrimitive p xs)) rest after
    (82,_) -> do
      (xs,h,rest,cursor) <- many asType
      field D.name (\n -> X (XConstructor n xs)) h rest cursor
    (83,_) -> do
      (alts,h,left,cursor) <- many asAlt
      case left of
        Operand j (Y a) : Operand i (X x) : rest ->
          push (S.max h (S.max i j)) (X (XCase x a alts)) rest cursor
        _ -> W.failRead "term case operands"
    (84,Operand h (X x) : rest) -> do
      (ds,d,after) <- T.getNested (D.get declarations) next
      push (S.max h d) (X (XWithData ds x)) rest after
    (92,Operand h (X x) : rest) -> field patternCodec (\p -> Alt (XAlternative p x)) h rest next
    (94,_) -> literal projection (\(ps,x) -> X (XProjection ps x))
    (95,_) -> do
      (rs,h,rest,cursor) <- many asRow
      field local (\x -> X (XInstantiationSpine x rs)) h rest cursor
    (96,Operand j (X b) : Operand i (Y a) : rest) ->
      field local (\n -> Binding (n,a,b)) (S.max i j) rest next
    (97,Operand h (X x) : rest) -> field rowInfo (\(s,b) -> Row (s,b,x)) h rest next
    _ -> W.failRead "term instruction or operands"

decode :: T.Budget -> ByteArray -> IO (Either String (XTerm,T.Budget))
decode budget bytes = T.readPayload budget bytes (\input -> do
  (x, a) <- T.getWord input
  (t, b) <- T.getWord a
  W.checkRead (x == 88 && t == 84) "term magic"
  (version, c) <- T.getWord b
  W.checkRead (version == 1) "term version"
  readNodes [] c)
