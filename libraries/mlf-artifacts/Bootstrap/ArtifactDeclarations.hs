-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

-- Structural declaration payloads. The checked owner still has to verify
-- scope, kinds, visibility and the correspondence with lowered layouts.
module Bootstrap.ArtifactDeclarations
  ( Declarations (..),
    InstanceHead (..),
    Codec (..),
    put,
    get,
    pair,
    triple,
    via,
    list,
    name,
    declaration,
    entity,
    entityFields,
    encode,
    measure,
    decode,
  )
where

import qualified Bootstrap.ArtifactTypes as T
import qualified Bootstrap.BinaryCodec as W
import qualified Bootstrap.Module as M
import qualified Bootstrap.Primitive as P
import qualified Bootstrap.Std as S
import qualified Bootstrap.Surface as Surface
import Bootstrap.Types
import MLF.Primitive

-- DC v2 stores source data, classes, named instance heads, lowered data,
-- then the seven frontend lists in field order. No method bodies or invented
-- placeholders. Source and layout may use the same name with different
-- fields. Lists retain order, including the order of instance methods.
data Declarations = Declarations [DataDecl] [SClassDecl] [InstanceHead] [DataDecl] M.FrontendMetadata

data InstanceHead = InstanceHead String [(String, Kind)] [SPredicate] String [SType] [String]

-- Each list starts with its minimal ULEB count. One local symbol table
-- spans all ten lists. Product codecs never build a generic wire tree.
data Codec a = Codec (a -> T.Output -> IO T.Output) (T.Input -> W.Read (a, T.Input))

put :: forall a. Codec a -> a -> T.Output -> IO T.Output
put (Codec write _) = write

get :: forall a. Codec a -> T.Input -> W.Read (a, T.Input)
get (Codec _ read) = read

bad :: forall a. String -> IO a
bad message = ioError (userError (textToChars message))

name :: Codec String
name = Codec T.putSymbol T.getSymbol

pair :: forall a b. Codec a -> Codec b -> Codec (a, b)
pair l r = Codec write read
  where
    write (a, b) out = do
      next <- put l a out
      put r b next
    read input = do
      (a, next) <- get l input
      (b, final) <- get r next
      W.returnRead ((a, b), final)

via :: forall a b. (a -> b) -> (b -> a) -> Codec b -> Codec a
via lower raise codec =
  Codec
    (\v -> put codec (lower v))
    ( \input -> do
        (v, next) <- get codec input
        W.returnRead (raise v, next)
    )

triple :: forall a b c. Codec a -> Codec b -> Codec c -> Codec (a, b, c)
triple l m r = via (\(a, b, c) -> (a, (b, c))) (\(a, (b, c)) -> (a, b, c)) (pair l (pair m r))

list :: forall a. Codec a -> Codec [a]
list item = Codec write read
  where
    write xs out = do
      count <- T.outputCount xs out
      next <- T.putWord count out
      send xs next
    send xs out = case xs of
      [] -> ioReturn out
      x : rest -> do
        next <- put item x out
        seq next (send rest next)
    read input = do
      (count, next) <- T.getWord input
      bits <- W.remainingBits
      W.checkRead (count <= quotInt bits 8) "declaration count"
      collect count [] next
    collect count acc input =
      if count == 0
        then W.returnRead (S.reverse acc, input)
        else do
          (x, next) <- get item input
          let more = x : acc
          seq more (collect (count - 1) more next)

-- Postorder terms end in zero. Only the recursive fields use a stack.
-- Variadic tags carry arity followed by name except for SQualified,
-- which puts its body below its predicates and has no name.
data Term = K !Kind | F !Field | S !SType | P !SPredicate

data Task
  = Visit !Int !Term
  | Tag !Int
  | Symbol String
  | Symbols [String]
  | Fields !Int String !Int [Field]
  | Args !Int !Int String !Int [SType]
  | Predicates !Int !Int [SPredicate]
  | QuantifiedKinds !Int [(String, Maybe Kind)] [SPredicate] String [SType] !Int [String]
  | QuantifiedPremises !Int !Int [String] [SPredicate] String [SType] !Int
  | QuantifiedArgs !Int !Int !Int [String] String [SType] !Int

emit :: [Task] -> T.Output -> IO T.Output
emit tasks out = case tasks of
  [] -> T.putWord 0 out
  step : rest -> case step of
    Tag n -> do
      next <- T.putWord n out
      emit rest next
    Symbol text -> do
      next <- T.putSymbol text out
      emit rest next
    Symbols names -> case names of
      [] -> emit rest out
      n : ns -> do
        next <- T.putSymbol n out
        emit (Symbols ns : rest) next
    Fields d n count fields -> case fields of
      [] -> emit (Tag 22 : Tag count : Symbol n : rest) out
      x : xs -> emit (Visit d (F x) : Fields d n (count + 1) xs : rest) out
    Args d tag n count types -> case types of
      [] -> emit (Tag tag : Tag count : Symbol n : rest) out
      x : xs -> emit (Visit d (S x) : Args d tag n (count + 1) xs : rest) out
    Predicates d count predicates -> case predicates of
      [] -> emit (Tag 107 : Tag count : rest) out
      x : xs -> emit (Visit d (P x) : Predicates d (count + 1) xs : rest) out
    QuantifiedKinds d vars ctx cls args count revNames -> case vars of
      [] -> emit (QuantifiedPremises d count (S.reverse revNames) ctx cls args 0 : rest) out
      (v, mk) : more -> case mk of
        Nothing -> bad "declaration unresolved quantified kind"
        Just k ->
          let n = count + 1
              names = v : revNames
           in seq n (seq names (emit (Visit d (K k) : QuantifiedKinds d more ctx cls args n names : rest) out))
    QuantifiedPremises d varCount names ctx cls args count -> case ctx of
      [] -> emit (QuantifiedArgs d varCount count names cls args 0 : rest) out
      p : more ->
        let n = count + 1
         in seq n (emit (Visit d (P p) : QuantifiedPremises d varCount names more cls args n : rest) out)
    QuantifiedArgs d varCount ctxCount names cls args count -> case args of
      [] -> emit (Tag 174 : Tag varCount : Tag ctxCount : Tag count : Symbol cls : Symbols names : rest) out
      t : more ->
        let n = count + 1
         in seq n (emit (Visit d (S t) : QuantifiedArgs d varCount ctxCount names cls more n : rest) out)
    Visit level value -> do
      T.outputDepth "declaration depth" level out
      let d = level + 1
          child = Visit d
          binary tag a b = emit (child a : child b : Tag tag : rest) out
          named tag n = emit (Tag tag : Symbol n : rest) out
      case value of
        K Star -> emit (Tag 10 : rest) out
        K (KArrow a b) -> binary 11 (K a) (K b)
        F (Parameter n) -> named 20 n
        F (Function a b) -> binary 21 (F a) (F b)
        F (Applied n xs) -> emit (Fields d n 0 xs : rest) out
        F (Application a b) -> binary 23 (F a) (F b)
        F (Quantified n k f) -> emit (child (K k) : child (F f) : Tag 24 : Symbol n : rest) out
        S (STVar n) -> named 100 n
        S SBottom -> emit (Tag 101 : rest) out
        S (SBottomKind k) -> emit (child (K k) : Tag 102 : rest) out
        S (SArrow a b) -> binary 103 (S a) (S b)
        S (SCon n xs) -> emit (Args d 104 n 0 xs : rest) out
        S (STypeApp a b) -> binary 105 (S a) (S b)
        S (SForall flag n a b) ->
          let tag = case flag of
                Flexible -> 106
                Rigid -> 108
           in emit (child (S a) : child (S b) : Tag tag : Symbol n : rest) out
        S (SQualified ps body) -> emit (child (S body) : Predicates d 0 ps : rest) out
        P p@(SPredicate n xs) -> case Surface.viaType [p] of
          Just ty -> if level == 1 then emit (child (S ty) : Tag 175 : rest) out else bad "nested declaration origin"
          Nothing -> if Surface.reservedInstanceOrigin n then bad "invalid declaration predicate" else emit (Args d 170 n 0 xs : rest) out
        P (SQuantifiedPredicate vars ctx cls args) ->
          if S.null vars || Surface.reservedInstanceOrigin cls
            then bad "declaration quantified variables"
            else emit (QuantifiedKinds d vars ctx cls args 0 [] : rest) out

data Operand = Operand !Int !Term

asKind :: Term -> Either String Kind
asKind (K k) = Right k
asKind _ = Left "declaration kind"

asField :: Term -> Either String Field
asField (F f) = Right f
asField _ = Left "declaration field"

asType :: Term -> Either String SType
asType (S t) = Right t
asType _ = Left "declaration type"

asPredicate :: Term -> Either String SPredicate
asPredicate (P p) = if S.isJust (Surface.viaType [p]) then Left "unexpected declaration origin" else Right p
asPredicate _ = Left "declaration predicate"

pop :: forall a. (Term -> Either String a) -> Int -> [Operand] -> [a] -> Int -> Either String ([a], Int, [Operand])
pop project count stack acc height =
  if count == 0
    then Right (acc, height, stack)
    else case stack of
      [] -> Left "declaration arity"
      Operand d x : rest -> case project x of
        Left message -> Left message
        Right value ->
          let more = value : acc
              h = S.max height d
           in seq more (seq h (pop project (count - 1) rest more h))

readTerm :: [Operand] -> T.Input -> W.Read (Term, T.Input)
readTerm stack input = do
  (tag, next) <- T.getWord input
  let push h value rest cursor = do
        T.inputDepth "declaration depth" (h + 1) cursor
        let top = Operand (h + 1) value
        seq top (readTerm (top : rest) cursor)
      named h build rest cursor = do
        (n, after) <- T.getSymbol cursor
        push h (build n) rest after
  case tag of
    0 -> case stack of
      [Operand height value] -> W.returnRead (value, T.recordHeight height next)
      _ -> W.failRead "declaration root"
    10 -> push 0 (K Star) stack next
    20 -> named 0 (\n -> F (Parameter n)) stack next
    100 -> named 0 (\n -> S (STVar n)) stack next
    101 -> push 0 (S SBottom) stack next
    102 -> case stack of
      Operand h (K k) : rest -> push h (S (SBottomKind k)) rest next
      _ -> W.failRead "declaration bottom kind"
    22 -> do
      (count, cursor) <- T.getWord next
      (xs, h, rest) <- W.liftEither (pop asField count stack [] 0)
      named h (\n -> F (Applied n xs)) rest cursor
    107 -> do
      (count, cursor) <- T.getWord next
      (ps, h, left) <- W.liftEither (pop asPredicate count stack [] 0)
      case left of
        Operand d (S body) : rest -> push (S.max h d) (S (SQualified ps body)) rest cursor
        _ -> W.failRead "declaration qualified body"
    -- A representation is a unary postfix term at a predicate root.
    -- It cannot be popped into a qualified type or a quantified premise.
    175 -> case stack of
      [Operand h (S ty)] -> push h (P (Surface.viaOrigin ty)) [] next
      _ -> W.failRead "invalid declaration origin"
    174 -> do
      (varCount, c1) <- T.getWord next
      W.checkRead (varCount > 0) "declaration quantified variables"
      bits <- W.remainingBits
      W.checkRead (varCount <= quotInt bits 8) "declaration quantified variables"
      (ctxCount, c2) <- T.getWord c1
      (argCount, c3) <- T.getWord c2
      (args, hArgs, stack1) <- W.liftEither (pop asType argCount stack [] 0)
      (ctx, hCtx, stack2) <- W.liftEither (pop asPredicate ctxCount stack1 [] 0)
      (kinds, hKinds, rest) <- W.liftEither (pop asKind varCount stack2 [] 0)
      (cls, c4) <- T.getSymbol c3
      W.checkRead (S.not (Surface.reservedInstanceOrigin cls)) "invalid quantified predicate"
      (vars, c5) <- readQuantifiedVars kinds [] c4
      let h = S.max hKinds (S.max hCtx hArgs)
      push h (P (SQuantifiedPredicate vars ctx cls args)) rest c5
    _ ->
      if tag == 104 || tag == 170
        then do
          (count, cursor) <- T.getWord next
          (xs, h, rest) <- W.liftEither (pop asType count stack [] 0)
          (n, after) <- T.getSymbol cursor
          W.checkRead (tag == 104 || S.not (Surface.reservedInstanceOrigin n)) "invalid declaration predicate"
          push h (if tag == 104 then S (SCon n xs) else P (SPredicate n xs)) rest after
        else case stack of
          Operand r b : Operand l a : rest ->
            let h = S.max l r
                finish x = push h x rest next
             in case (tag, a, b) of
                  (11, K x, K y) -> finish (K (KArrow x y))
                  (21, F x, F y) -> finish (F (Function x y))
                  (23, F x, F y) -> finish (F (Application x y))
                  (24, K x, F y) -> named h (\n -> F (Quantified n x y)) rest next
                  (103, S x, S y) -> finish (S (SArrow x y))
                  (105, S x, S y) -> finish (S (STypeApp x y))
                  (106, S x, S y) -> named h (\n -> S (SForall Flexible n x y)) rest next
                  (108, S x, S y) -> named h (\n -> S (SForall Rigid n x y)) rest next
                  _ -> W.failRead "declaration operands"
          _ -> W.failRead "declaration operands"

readQuantifiedVars :: [Kind] -> [(String, Maybe Kind)] -> T.Input -> W.Read ([(String, Maybe Kind)], T.Input)
readQuantifiedVars ks acc cursor = case ks of
  [] -> W.returnRead (S.reverse acc, cursor)
  k : moreKs -> do
    (v, after) <- T.getSymbol cursor
    let entry = (v, Just k)
        more = entry : acc
    seq entry (seq more (readQuantifiedVars moreKs more after))

term :: forall a. (a -> Term) -> (Term -> Either String a) -> Codec a
term inject project =
  Codec
    (\value -> emit [Visit 1 (inject value)])
    ( \input -> do
        (root, next) <- readTerm [] input
        value <- W.liftEither (project root)
        W.returnRead (value, next)
    )

params = list (pair name (term K asKind))

types = term S asType

-- DC v2 keeps all six instance fields. Only its context may start with
-- an origin. Class superclasses and all later predicates use tag 170/174.
predicates instanceContext = Codec write read
  where
    raw = list (term P (\t -> case t of P p -> Right p; _ -> Left "declaration predicate"))
    valid ps =
      let givens = if instanceContext && S.isJust (Surface.viaType ps) then S.drop 1 ps else ps
       in S.not (S.any (\p -> S.isJust (Surface.viaType [p])) givens)
    write ps out = if valid ps then put raw ps out else bad "misplaced declaration origin"
    read input = do
      (ps, after) <- get raw input
      W.checkRead (valid ps) "misplaced declaration origin"
      W.returnRead (ps, after)

constructors =
  list
    ( via
        (\(ConstructorDecl n xs) -> (n, xs))
        (\(n, xs) -> ConstructorDecl n xs)
        (pair name (list (term F asField)))
    )

declaration :: Codec DataDecl
declaration = Codec write read
  where
    plain = triple name (list name) constructors
    kinded = triple name params constructors
    write decl out = case decl of
      DataDecl n xs cs -> T.putWord 26 out >>= put plain (n, xs, cs)
      DataDeclK n xs cs -> T.putWord 27 out >>= put kinded (n, xs, cs)
    read input = do
      (tag, next) <- T.getWord input
      case tag of
        26 -> do
          ((n, xs, cs), after) <- get plain next
          W.returnRead (DataDecl n xs cs, after)
        27 -> do
          ((n, xs, cs), after) <- get kinded next
          W.returnRead (DataDeclK n xs cs, after)
        _ -> W.failRead "declaration data"

classDecl :: Codec SClassDecl
classDecl =
  via
    (\(SClassDecl n xs ps ms) -> (n, xs, (ps, ms)))
    (\(n, xs, (ps, ms)) -> SClassDecl n xs ps ms)
    (triple name params (pair (predicates False) (list (pair name types))))

instanceHead :: Codec InstanceHead
instanceHead =
  via
    (\(InstanceHead key xs ps n ts ms) -> ((key, xs, ps), (n, ts, ms)))
    (\((key, xs, ps), (n, ts, ms)) -> InstanceHead key xs ps n ts ms)
    (pair (triple name params (predicates True)) (triple name (list types) (list name)))

boolean :: Codec Bool
boolean =
  Codec
    (\b -> T.putWord (if b then 1 else 0))
    ( \input -> do
        (code, next) <- T.getWord input
        W.checkRead (code <= 1) "declaration boolean"
        W.returnRead (code == 1, next)
    )

-- Fixity words are precedence plus 0 (left), 10 (right) or 20 (none).
fixity :: Codec Fixity
fixity = Codec write read
  where
    write value out =
      let send base n = if n >= 0 && n <= 9 then T.putWord (base + n) out else bad "declaration fixity"
       in case value of
            InfixLeft n -> send 0 n
            InfixRight n -> send 10 n
            InfixNone n -> send 20 n
    read input = do
      (n, next) <- T.getWord input
      W.checkRead (n < 30) "declaration fixity"
      let build = if n < 10 then InfixLeft else if n < 20 then InfixRight else InfixNone
      W.returnRead (build (remInt n 10), next)

entityFields :: M.Entity -> T.Fields -> T.Fields
entityFields (M.Entity a b c) rest =
  T.LabelField a (T.LabelField b (roleFields c rest))

roleFields :: M.Role -> T.Fields -> T.Fields
roleFields value rest =
  let send tag = T.CodeField tag rest
      named tag n = T.CodeField tag (T.LabelField n rest)
   in case value of
        M.Value -> send 180
        M.Datatype -> send 181
        M.Class -> send 182
        M.Constructor n -> named 183 n
        M.Method n -> named 184 n
        M.BuiltinType -> send 185
        M.Primitive p -> T.CodeField 186 (send (P.primitiveCode p))
        M.Boolean b -> T.CodeField 187 (send (if b then 1 else 0))
        M.ManagedConstraint -> send 188
        M.TypeSynonym -> send 190
        M.FieldSelector n -> named 191 n

role :: Codec M.Role
role = Codec write read
  where
    write value = T.putFields (roleFields value T.EndFields)
    read input = do
      (tag, next) <- T.getWord input
      let simple value = W.returnRead (value, next)
          named build = do
            (n, after) <- T.getSymbol next
            W.returnRead (build n, after)
      case tag of
        180 -> simple M.Value
        181 -> simple M.Datatype
        182 -> simple M.Class
        183 -> named M.Constructor
        184 -> named M.Method
        185 -> simple M.BuiltinType
        186 -> do
          (code, after) <- T.getWord next
          case S.find (\p -> P.primitiveCode p == code) P.allPrimitives of
            Nothing -> W.failRead "declaration primitive"
            Just p -> W.returnRead (M.Primitive p, after)
        187 -> do
          (b, after) <- get boolean next
          W.returnRead (M.Boolean b, after)
        188 -> simple M.ManagedConstraint
        190 -> simple M.TypeSynonym
        191 -> named M.FieldSelector
        _ -> W.failRead "declaration role"

entity :: Codec M.Entity
entity = via (\(M.Entity a b c) -> (a, b, c)) (\(a, b, c) -> M.Entity a b c) (triple name name role)

metadata :: Codec M.FrontendMetadata
metadata =
  via
    (\(M.FrontendMetadata a b c d e f g) -> ((a, b, c), ((d, e, f), g)))
    (\((a, b, c), ((d, e, f), g)) -> M.FrontendMetadata a b c d e f g)
    ( pair
        (triple (list (pair entity fixity)) (list synonym) names)
        ( pair
            (triple (list (triple name name (list name))) names (list (triple name (list boolean) name)))
            (list (pair name (list (pair indices indices))))
        )
    )
  where
    indices = list (Codec T.putWord T.getWord)
    names = list (triple name name name)
    synonym =
      via
        (\(TypeSynonymDecl n xs t) -> (n, xs, t))
        (\(n, xs, t) -> TypeSynonymDecl n xs t)
        (triple name params types)

payload :: Codec Declarations
payload =
  via
    (\(Declarations a b c d e) -> ((a, b, c), (d, e)))
    (\((a, b, c), (d, e)) -> Declarations a b c d e)
    (pair (triple (list declaration) (list classDecl) (list instanceHead)) (pair (list declaration) metadata))

encode :: T.Budget -> Declarations -> IO (Either String (ByteArray, T.Budget))
encode budget value = T.writeLinear budget (writeDeclarations value)

measure budget value = T.measurePayload budget (writeDeclarations value)

writeDeclarations value out = do
  next <- T.putWord 68 out >>= T.putWord 67 >>= T.putWord 2
  put payload value next

decode :: T.Budget -> ByteArray -> IO (Either String (Declarations, T.Budget))
decode budget bytes =
  T.readPayload
    budget
    bytes
    ( \input -> do
        (a, first) <- T.getWord input
        (b, second) <- T.getWord first
        W.checkRead (a == 68 && b == 67) "declaration magic"
        (version, next) <- T.getWord second
        W.checkRead (version == 2) "declaration version"
        result@(Declarations _ classes _ _ meta, _) <- get payload next
        case M.validateClassFunDeps classes (M.frontendClassFunDeps meta) of
          Left message -> W.failRead message
          Right _ -> W.returnRead result
    )
