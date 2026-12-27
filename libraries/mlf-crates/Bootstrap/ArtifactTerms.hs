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
data Task = Visit !Int !TermNode | Send (T.Output -> IO T.Output) | More (() -> [Task])

word :: Int -> Task
word n = Send (T.putWord n)

-- Suspend the tail so a wide list costs just one pending frame. Variadic
-- instructions carry the child count immediately after the opcode.
series :: forall a. Int -> (a -> TermNode) -> Int -> Int -> [a] -> [Task] -> [Task]
series depth wrap tag count xs rest = case xs of
  [] -> word tag : word count : rest
  v : vs ->
    let n = count + 1
     in seq n [Visit depth (wrap v), More (\_ -> series depth wrap tag n vs rest)]

emit :: [Task] -> T.Output -> IO T.Output
emit tasks out = case tasks of
  [] -> T.putWord 0 out
  task : rest -> case task of
    More resume -> emit (resume ()) out
    Send write -> do
      next <- write out
      seq next (emit rest next)
    Visit level node -> do
      T.outputDepth "term depth" level out
      let d = level + 1
          child = Visit d
          leaf t = emit (word t : rest) out
          unary t x = emit (child x : word t : rest) out
          binary t a b = emit (child a : child b : word t : rest) out
          payload t write = word t : Send write : rest
          types tag xs lastField = emit (series d Y tag 0 xs (lastField : rest)) out
      case node of
        K Star -> leaf 10
        K (KArrow a b) -> binary 11 (K a) (K b)
        Y (XVar i) -> emit (payload 40 (D.put variable i)) out
        Y XBot -> leaf 41
        Y (XBotKind k) -> unary 42 (K k)
        Y (XArrow a b) -> binary 43 (Y a) (Y b)
        Y (XCon n xs) -> types 44 xs (Send (T.putSymbol n))
        Y (XApply a b) -> binary 45 (Y a) (Y b)
        Y (XForall i a b) -> emit (child (Y a) : child (Y b) : payload 46 (D.put variable i)) out
        E XRefl -> leaf 50
        E (XBottom a) -> unary 51 (Y a)
        E (XHyp i) -> emit (payload 52 (D.put variable i)) out
        E (XInner e) -> unary 53 (E e)
        E (XOuter i e) -> emit (child (E e) : payload 54 (D.put variable i)) out
        E XElim -> leaf 55
        E (XIntro i) -> emit (payload 56 (D.put variable i)) out
        E (XIntroKind i k) -> emit (child (K k) : payload 57 (D.put variable i)) out
        E (XThen a b) -> binary 58 (E a) (E b)
        X (XVarTerm x) -> emit (payload 70 (D.put local x)) out
        X (XAbs x a b) -> emit (child (Y a) : child (X b) : payload 71 (D.put local x)) out
        X (XApp a b) -> binary 72 (X a) (X b)
        X (XTypeAbs i a b) -> emit (child (Y a) : child (X b) : payload 73 (D.put variable i)) out
        X (XTypeApp x e) -> binary 74 (X x) (E e)
        X (XLet x a b) -> emit (child (X a) : child (X b) : payload 75 (D.put local x)) out
        X (XLetRec bs body) -> emit (child (X body) : series d Binding 76 0 bs rest) out
        X (XIntTerm n) -> emit (payload 77 (T.putFixed n)) out
        X (XDoubleTerm n) -> emit (payload 78 (T.putFixed (doubleToBits n))) out
        X (XBoolTerm b) -> emit (payload 79 (D.put flag b)) out
        X (XStringTerm s) -> emit (payload 80 (D.put text s)) out
        X (XPrimitive p xs) -> types 81 xs (word (P.primitiveCode p))
        X (XConstructor n xs) -> types 82 xs (Send (T.putSymbol n))
        X (XCase x a alts) ->
          emit (child (X x) : child (Y a) : series d Alt 83 0 alts rest) out
        X (XWithData ds x) ->
          emit (child (X x) : payload 84 (T.putNested level (D.put declarations ds))) out
        X (XProjection ps x) -> emit (payload 94 (D.put projection (ps,x))) out
        X (XInstantiationSpine x rs) -> emit (series d Row 95 0 rs (Send (D.put local x) : rest)) out
        Alt (XAlternative p x) -> emit (child (X x) : payload 92 (D.put patternCodec p)) out
        Binding (n,a,b) -> emit (child (Y a) : child (X b) : payload 96 (D.put local n)) out
        Row (s,b,x) -> emit (child (X x) : payload 97 (D.put rowInfo (s,b))) out

encode :: T.Budget -> XTerm -> IO (Either String (ByteArray,T.Budget))
encode budget root = T.writePayload budget (emit [word 88, word 84, word 1, Visit 1 (X root)])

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
