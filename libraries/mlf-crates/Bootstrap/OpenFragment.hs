-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.OpenFragment
  ( Environment,
    environment,
    environmentUsing,
    DeclarationInventory,
    declarationInventory,
    ParameterInventory,
    emptyParameterInventory,
    insertParameterInventory,
    parameterInventory,
    withParameterInventory,
    environmentFrom,
    environmentFromChecks,
    checkClosedIn,
    declarations,
    dataEnvironment,
    Fragment,
    check,
    fromChecked,
    parameters,
    body,
    bodyValue,
    storageValue,
    checkedStorageValue,
    bindings,
    usedParameters,
    context,
    fingerprint,
    normalize,
    withNameHints,
    encodeBody,
    encodeRaw,
    encodeCheckedRaw,
    rawReadsDigestKey,
    decodeTrusted,
    decodeTrustedIds,
    decodeTrustedIdsFrom,
    decodeTrustedIdsWithModeFrom,
    audit,
    closedTerm,
    fresh,
    linkBody,
    Package,
    makePackage,
    makeCheckedPackage,
    makeTransientPackage,
    readPackage,
    readPackageProfiled,
    packageFragments,
    packageBytes,
    packageBytesChecked,
    packageHash,
    packageMetadata,
    packageFamily,
    declarationValue,
    compatibilityIdentity,
    MetadataReceipt,
    makeMetadataReceipt,
    metadataReceiptHash,
    withMetadataReceipt,
    cachedMetadata,
    cachedMetadataReceipt,
    SyntaxMemo,
    emptySyntaxMemo,
    hashSyntaxBudget,
    hashSyntaxMemo,
  )
where

import qualified Bootstrap.ArtifactStorage as Storage
import qualified Bootstrap.ArtifactStructure as Structure
import qualified Bootstrap.Bitstream as W
import qualified Bootstrap.Data as D
import qualified Bootstrap.EvidenceBoundary as Boundary
import qualified Bootstrap.Host as Host
import qualified Bootstrap.IndexVec as V
import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.IntSet as IS
import qualified Bootstrap.Kind as K
import qualified Bootstrap.Map as M
import qualified Bootstrap.QuerySupport as Support
import qualified Bootstrap.Separate as Separate
import qualified Bootstrap.Set as S
import qualified Bootstrap.SourceEquality as E
import Bootstrap.Std
import Bootstrap.Types
import qualified Bootstrap.X.Check as Check
import qualified Bootstrap.X.Checked as Checked
import qualified Bootstrap.X.Pretty as Pretty
import qualified Bootstrap.X.Syntax as X
import qualified Bootstrap.X.Type as T
import MLF.Primitive

-- Environments and receipts are immutable. The constructor is private;
-- decoding below is the only trusted-disk admission, after a byte SHA match.
data Environment = Environment [DataDecl] DataEnv Checked.ContextPool Separate.FingerprintEncoding ParameterInventory

-- The checker retains its proof for this exact ordered environment. Its
-- lazy fingerprint summarizes the same declaration list independently.
environmentWithEncoding ds encoded =
  mapEither
    ( \(env, proof) ->
        Environment ds env proof encoded (ParameterInventory M.empty)
    )
    (Checked.singleContext ds)

environment ds =
  environmentWithEncoding
    ds
    ( Separate.encodingText
        (Separate.pack (map (compose D.prettyDeclaration canonicalDeclaration) ds))
    )

-- Selected declaration lists overlap across source groups. Frame each
-- immutable declaration once, then join those fields in the selected order.
-- The name is only a lookup key. A different declaration gets a fresh
-- encoding, and every new list still passes the full context checker.
data DeclarationInventory
  = DeclarationInventory (Map String (Checked.DeclarationCheck, Separate.FingerprintEncoding))

declarationEntry d = (Checked.declarationCheck d, framedDeclaration d)

declarationInventory ds =
  DeclarationInventory
    (M.fromList compareString (map (\d -> (D.datatypeName d, declarationEntry d)) ds))

selectedEnvironment values encoded = do
  let checks = map fst values
  (env, proof) <- Checked.selectedContext checks
  Right (Environment (map Checked.checkedDeclaration checks) env proof encoded (ParameterInventory M.empty))

-- The object index selects immutable checks by ordinal. Derive the
-- fingerprint from those same declarations and validate the selected
-- kinds together, even when other vectors use the same checks.
environmentFromChecks :: [Checked.DeclarationCheck] -> Either String Environment
environmentFromChecks checks =
  let entry c = (c, framedDeclaration (Checked.checkedDeclaration c))
   in environmentEntries (map entry checks)

environmentEntries values = selectedEnvironment values (Separate.encodingConcat (map snd values))

environmentFrom (DeclarationInventory table) ds =
  let select d = case M.lookup compareString (D.datatypeName d) table of
        Just item -> if E.eqDataDecl (Checked.checkedDeclaration (fst item)) d then item else declarationEntry d
        Nothing -> declarationEntry d
   in environmentEntries (map select ds)

-- An imported scheme can occur in many overlapping candidate scopes. Its
-- parameter record has one fragment-local field (the binder ID) and a suffix
-- determined only by the exact name and scheme. Retain that suffix lazily
-- for this compilation. A hit changes neither checking nor the parameter list.
data ParameterInventory
  = ParameterInventory (Map String (XType, Separate.FingerprintEncoding))

emptyParameterInventory :: ParameterInventory
emptyParameterInventory = ParameterInventory M.empty

insertParameterInventory :: String -> XType -> ParameterInventory -> ParameterInventory
insertParameterInventory hint ty (ParameterInventory table) =
  if M.member compareString hint table
    then ParameterInventory table
    else ParameterInventory (M.insert compareString hint (ty, parameterSuffix hint ty) table)

parameterInventory entries =
  ParameterInventory
    (M.fromList compareString (map (\(hint, ty) -> (hint, (ty, parameterSuffix hint ty))) entries))

withParameterInventory parameters (Environment ds env proof encoded _) =
  Environment ds env proof encoded parameters

-- Cached datatype identities admit equivalent source layouts. Only exact
-- syntax may reuse this validation, including constructor order and kinds.
environmentUsing current ds = case current of
  Just recorded -> if eqList E.eqDataDecl ds (declarations recorded) then Right recorded else environment ds
  Nothing -> environment ds

checkClosedIn (Environment _ _ proof _ _) = Checked.checkWithContexts proof

-- DataDecl and an all-Star DataDeclK denote the same declaration. Bound
-- parameter spellings and saturated application syntax are not identities.
canonicalField scope depth field = case field of
  Parameter name -> Parameter (M.findWithDefault compareString name name scope)
  Function a b -> Function (canonicalField scope depth a) (canonicalField scope depth b)
  Applied name arguments -> Applied name (map (canonicalField scope depth) arguments)
  Application a b ->
    let function = canonicalField scope depth a; argument = canonicalField scope depth b
     in case function of Applied name args -> Applied name (snoc args argument); _ -> Application function argument
  Quantified name kind body ->
    let fresh = "type:" ++ showInt depth
     in Quantified fresh kind (canonicalField (M.insert compareString name fresh scope) (depth + 1) body)

canonicalDeclaration declaration =
  let binders = D.datatypeBinders declaration
      normalized =
        map
          (\(index, (_, kind)) -> ("type:" ++ showInt index, kind))
          (zip (range 0 (length binders - 1)) binders)
      scope = M.fromList compareString (zip (map fst binders) (map fst normalized))
   in DataDeclK
        (D.datatypeName declaration)
        normalized
        ( map
            ( \(ConstructorDecl name fields) ->
                ConstructorDecl name (map (canonicalField scope (length binders)) fields)
            )
            (D.datatypeConstructors declaration)
        )

declarationValue declaration = Structure.toDataDecl (canonicalDeclaration declaration)

declarations (Environment ds _ _ _ _) = ds

dataEnvironment (Environment _ ds _ _ _) = ds

-- Derive the wire tree once from the exact immutable checked term. The
-- bytes for each envelope still go through their own ordinary writer.
-- The flag selects schema 10 only when a ground instantiation is present.
data StoredTerm = StoredTerm Bool W.Value

storedWire (StoredTerm _ value) = value

hasGroundRows (StoredTerm ground _) = ground

-- A compact view belongs to the exact bytes that passed the package's
-- expanded-work and first-use checks. Unpublished fragments retain their
-- ordinary linking behavior, including demand for individual fields.
data LinkView
  = LinkPattern Structure.TermPattern
  | LinkLambda LinkView
  | LinkLet (Maybe LinkView) (Maybe LinkView)
  | LinkPublishedRaw

data Fragment
  = Fragment
      Environment
      [(XName, XType)]
      XTerm
      [(XName, XType)]
      [XName]
      String
      (Maybe StoredTerm)
      (Maybe StoredTerm)
      (Maybe LinkView)

fragmentWith env ps term bs used saved =
  Fragment env ps term bs used saved (compactTerm term) (compactTermWith spinePattern term) Nothing

context (Fragment env _ _ _ _ _ _ _ _) = env

parameters (Fragment _ ps _ _ _ _ _ _ _) = ps

body (Fragment _ _ term _ _ _ _ _ _) = term

bodyValue fragment = Structure.toXTerm (body fragment)

fragmentStorage (Fragment _ _ _ _ _ _ stored _ _) = stored

fragmentLinkView (Fragment _ _ _ _ _ _ _ _ view) = view

fragmentSpineStorage (Fragment _ _ _ _ _ _ _ stored _) = stored

checkedStorageValue fragment = mapOptional snd (selectedStorage True fragment)

storageValue fragment = mapOptional storedWire (fragmentStorage fragment)

-- Rows retain variables, ground variable instantiations, primitives, literal
-- slots and applications of two earlier rows. Literal slots consume the
-- signed integer stream in source order, including repeated subtrees.
data PatternTable
  = PatternTable
      Int
      [W.Value]
      (IntMap Int)
      (Map (Int, String) Int)
      (IntMap Int)
      (Map (Int, (String, String)) Int)

data LiteralStream = LiteralStream Int Int Int Int Int [W.Value]

finishRun count first last step tail =
  if count == 0
    then tail
    else
      if count == 1
        then W.VInt first : tail
        else
          if count == 2
            then W.VInt last : W.VInt first : tail
            else W.VNode 89 [W.VInt first, W.VInt step, W.VInt count] : tail

addLiteral value (LiteralStream size count first last step tail) =
  let next = size + 1
      diff = value - last
      following = count + 1
   in seq
        next
        ( if count == 0
            then LiteralStream next 1 value value 0 tail
            else
              if count == 1 || diff == step
                then seq diff (seq following (LiteralStream next following first value diff tail))
                else LiteralStream next 1 value value 0 (finishRun count first last step tail)
        )

data PatternVisit = NoPattern | Visited Int Int PatternTable LiteralStream

-- The format limits nesting to 128. Thread each completed child directly
-- into its parent, preserving postorder numbering and the occurrence budget.
expressionPattern value =
  let visit depth fuel table@(PatternTable count entries pairs names primitives ground) stream term complete =
        if fuel < 0 || depth > 128
          then NoPattern
          else
            let remaining = fuel - 1
                finish i nextTable nextStream = if remaining < 0 then NoPattern else complete i remaining nextTable nextStream
                save node nextNames nextPrimitives nextGround =
                  if count >= 512
                    then NoPattern
                    else
                      let next = count + 1
                       in seq next (finish count (PatternTable next (node : entries) pairs nextNames nextPrimitives nextGround) stream)
                -- Successful atom lookups already have a postorder row. A miss
                -- returns to the ordinary first-use writer before inspecting its sibling.
                known atom = case atom of
                  XVarTerm (XName i hint) -> M.lookup (comparePair compareInt compareString) (i, hint) names
                  XTypeApp (XVarTerm (XName i hint)) (XThen (XInner (XBottom (XCon ty []))) XElim) ->
                    M.lookup (comparePair compareInt (comparePair compareString compareString)) (i, (hint, ty)) ground
                  XPrimitive p args -> case args of
                    [] -> IM.lookup (Structure.primitiveCode p) primitives
                    _ -> Nothing
                  _ -> Nothing
                joined l h rest current@(PatternTable size nodes apps ns ps gs) literals =
                  let key = l * 512 + h
                   in case IM.lookup key apps of
                        Just i -> complete i rest current literals
                        Nothing ->
                          if size >= 512
                            then NoPattern
                            else
                              let next = size + 1; row = W.VNode 88 [W.VInt l, W.VInt h]
                               in seq next (complete size rest (PatternTable next (row : nodes) (IM.insert key size apps) ns ps gs) literals)
                application left right =
                  let afterLeft l available leftTable leftStream =
                        visit (depth + 1) available leftTable leftStream right (joined l)
                      ordinary = visit (depth + 1) remaining table stream left afterLeft
                   in if depth >= 128 || remaining <= 0
                        then ordinary
                        else case known left of
                          Nothing -> ordinary
                          Just l -> afterLeft l (remaining - 1) table stream
             in case term of
                  XApp left right -> application left right
                  XIntTerm integer -> let next = addLiteral integer stream in seq next (finish 0 table next)
                  XVarTerm (XName i hint) ->
                    let key = (i, hint)
                     in case M.lookup (comparePair compareInt compareString) key names of
                          Just index -> finish index table stream
                          Nothing -> save (Structure.toXTerm term) (M.insert (comparePair compareInt compareString) key count names) primitives ground
                  XTypeApp (XVarTerm (XName i hint)) (XThen (XInner (XBottom (XCon ty []))) XElim) ->
                    let key = (i, (hint, ty))
                        order = comparePair compareInt (comparePair compareString compareString)
                     in case M.lookup order key ground of
                          Just index -> finish index table stream
                          Nothing -> save (W.VNode 85 [W.VInt i, W.VText hint, W.VText ty]) names primitives (M.insert order key count ground)
                  XPrimitive p args -> case args of
                    [] ->
                      let code = Structure.primitiveCode p
                       in case IM.lookup code primitives of
                            Just index -> finish index table stream
                            Nothing -> save (Structure.toXTerm term) names (IM.insert code count primitives) ground
                    _ -> NoPattern
                  _ -> NoPattern
      table = PatternTable 1 [W.VNode 87 []] IM.empty M.empty IM.empty M.empty
   in case visit 1 1048576 table (LiteralStream 0 0 0 0 0 []) value Visited of
        NoPattern -> Nothing
        Visited root fuel (PatternTable count entries _ _ _ ground) (LiteralStream size amount first last step tail) ->
          if size < 8 || 1048576 - fuel < count * 3
            then Nothing
            else
              Just
                ( StoredTerm
                    (not (M.null ground))
                    ( W.VNode
                        86
                        [W.VNode 1 (reverse entries), W.VNode 1 (reverse (finishRun amount first last step tail)), W.VInt root]
                    )
                )

-- A run represents f1 (f2 (... tail)). Heads have the same immutable
-- application skeleton. Each integer still consumes its own source slot.
data SpineRows = SpineRows Int [W.Value] (Map ((Int, Int), (Int, String)) Int) Bool

data SpineVisit = NoSpine | SpineVisited Int Int SpineRows LiteralStream

spinePattern term =
  let order = comparePair (comparePair compareInt compareInt) (comparePair compareInt compareString)
      row kind a b text wire repeated fuel (SpineRows count rows index strong) stream done =
        let key = ((kind, a), (b, text))
         in case M.lookup order key index of
              Just i -> done i fuel (SpineRows count rows index (strong || repeated)) stream
              Nothing ->
                if count >= 512
                  then NoSpine
                  else
                    let next = count + 1; updated = M.insert order key count index
                     in seq
                          next
                          ( seq
                              updated
                              ( done
                                  count
                                  fuel
                                  (SpineRows next (wire : rows) updated (strong || repeated))
                                  stream
                              )
                          )
      -- The first head has already been visited in source order and has at
      -- most 64 syntax nodes. A failed comparison discards its literal state.
      match first later literals = case first of
        XIntTerm _ -> case later of
          XIntTerm value -> let next = addLiteral value literals in seq next (Just next)
          _ -> Nothing
        XVarTerm (XName i hint) -> case later of
          XVarTerm (XName j text) -> if i == j && eqString hint text then Just literals else Nothing
          _ -> Nothing
        XConstructor name [] -> case later of
          XConstructor other [] -> if eqString name other then Just literals else Nothing
          _ -> Nothing
        XPrimitive p [] -> case later of
          XPrimitive other [] -> if Structure.primitiveCode p == Structure.primitiveCode other then Just literals else Nothing
          _ -> Nothing
        XApp f x -> case later of
          XApp g y -> case match f g literals of Just state -> match x y state; Nothing -> Nothing
          _ -> Nothing
        _ -> Nothing
      visit depth fuel table stream value done =
        if depth > 128 || fuel <= 0
          then NoSpine
          else
            let next = fuel - 1
                atom kind id text = row kind id 0 text (Structure.toXTerm value) False next table stream done
             in case value of
                  XIntTerm n -> let updated = addLiteral n stream in seq updated (done 0 next table updated)
                  XVarTerm (XName i hint) -> atom 0 i hint
                  XConstructor name [] -> atom 1 0 name
                  XPrimitive p [] -> atom 2 (Structure.primitiveCode p) ""
                  XApp f x ->
                    visit
                      (depth + 1)
                      next
                      table
                      stream
                      f
                      ( \left remaining after fields ->
                          let width = next - remaining
                              finish count tail available literals =
                                visit
                                  (depth + 1)
                                  available
                                  after
                                  literals
                                  tail
                                  ( \right rest rows slots ->
                                      let pair = left * 512 + right
                                          children = if count == 1 then [W.VInt left, W.VInt right] else [W.VInt left, W.VInt right, W.VInt count]
                                       in row 3 pair count "" (W.VNode 88 children) (count >= 8) rest rows slots done
                                  )
                              heads count tail available literals =
                                if width > 64
                                  then finish count tail available literals
                                  else case tail of
                                    XApp nextHead more ->
                                      if count >= W.maxDepth W.defaultLimits || available <= width
                                        then NoSpine
                                        else case match f nextHead literals of
                                          Nothing -> finish count tail available literals
                                          Just updated ->
                                            let total = count + 1; rest = available - width - 1
                                             in seq total (seq rest (heads total more rest updated))
                                    _ -> finish count tail available literals
                           in heads 1 x remaining fields
                      )
                  _ -> NoSpine
      collect = case visit
        1
        1048576
        (SpineRows 1 [W.VNode 87 []] M.empty False)
        (LiteralStream 0 0 0 0 0 [])
        term
        SpineVisited of
        SpineVisited root _ (SpineRows _ rows _ True) (LiteralStream size n first last step tail) ->
          if size < 8
            then Nothing
            else
              Just
                ( StoredTerm
                    False
                    ( W.VNode
                        86
                        [W.VNode 1 (reverse rows), W.VNode 1 (reverse (finishRun n first last step tail)), W.VInt root]
                    )
                )
        _ -> Nothing
   in case term of
        XApp _ (XApp _ (XApp _ (XApp _ _))) -> collect
        _ -> Nothing

compactNode tag fields =
  let replace rest = case rest of
        [] -> Nothing
        (raw, changed) : tail -> case changed of
          Nothing -> mapOptional (raw :) (replace tail)
          Just updated -> Just (storedWire updated : map (\(plain, option) -> fromMaybe plain (mapOptional storedWire option)) tail)
      ground = any (\field -> case snd field of Just value -> hasGroundRows value; Nothing -> False) fields
   in mapOptional (\children -> StoredTerm ground (W.VNode tag children)) (replace fields)

compactTerm = compactTermWith expressionPattern

compactTermWith applications term =
  let still value = (value, Nothing)
      child value = (Structure.toXTerm value, compactTermWith applications value)
      node = compactNode
      binding row@(name, ty, body) = (Structure.toTriple Structure.toXName Structure.toXType Structure.toXTerm row, node 3 [still (Structure.toXName name), still (Structure.toXType ty), child body])
      alternative row@(XAlternative pat body) = (Structure.toXAlternative row, node 92 [still (Structure.toXPattern pat), child body])
      list values = (W.VNode 1 (map fst values), node 1 values)
   in case term of
        XApp _ _ -> applications term
        XAbs n ty b -> node 71 [still (Structure.toXName n), still (Structure.toXType ty), child b]
        XTypeAbs v ty b -> node 73 [still (Structure.toXTyVar v), still (Structure.toXType ty), child b]
        XTypeApp f p -> node 74 [child f, still (Structure.toXComputation p)]
        XLet n rhs b -> node 75 [still (Structure.toXName n), child rhs, child b]
        XLetRec defs b -> node 76 [list (map binding defs), child b]
        XCase scrut ty alts -> node 83 [child scrut, still (Structure.toXType ty), list (map alternative alts)]
        XWithData ds b -> node 84 [still (Structure.toList Structure.toDataDecl ds), child b]
        _ -> Nothing

bindings (Fragment _ _ _ bs _ _ _ _ _) = bs

usedParameters (Fragment _ _ _ _ used _ _ _ _) = used

fingerprint (Fragment _ _ _ _ _ stamp _ _ _) = stamp

-- The fingerprint frames each field with its Unicode scalar length. Hash
-- successive pages of pretty-printer output while counting that length,
-- then prepend the length with the same polynomial composition as pack.
-- Match the first ground type application in an operator position. Its
-- variable spelling and proof must agree at every later occurrence. The
-- depth and name limits bound the single saved piece of printer output.
fingerprintApplicationChunks term =
  let ordinary = Pretty.termChunks 0 term []
      proofShape depth proof =
        if depth > 5
          then Nothing
          else case proof of
            XThen a b -> case proofShape (depth + 1) a of
              Nothing -> Nothing
              Just left -> case proofShape (depth + 1) b of
                Nothing -> Nothing
                Just right ->
                  Just
                    ( \value -> case value of
                        XThen x y -> left x && right y
                        _ -> False
                    )
            XInner (XBottom (XCon ty [])) ->
              if stringLength ty > 64
                then Nothing
                else
                  Just
                    ( \value -> case value of
                        XInner (XBottom (XCon name [])) -> eqString ty name
                        _ -> False
                    )
            XElim -> Just (\value -> case value of XElim -> True; _ -> False)
            _ -> Nothing
      -- The canonical printer reads the name hint before the binder ID and
      -- the operator before its argument. Keep that order even on a miss.
      select depth head =
        if depth > 8
          then ordinary
          else case head of
            XApp f _ -> select (depth + 1) f
            XTypeApp (XVarTerm (XName identity hint)) proof ->
              if stringLength hint > 512
                then ordinary
                else
                  seq
                    identity
                    ( case proofShape 0 proof of
                        Nothing -> ordinary
                        Just sameProof ->
                          let spelling = concatStringList (Pretty.termChunks 0 head [])
                              chunks prec node rest = case node of
                                XApp f a ->
                                  Pretty.parenthesized
                                    (prec > 1)
                                    (\tail -> chunks 1 f (" " : chunks 2 a tail))
                                    rest
                                XTypeApp (XVarTerm (XName i label)) other ->
                                  if eqString hint label && identity == i && sameProof other
                                    then spelling : rest
                                    else Pretty.termChunks prec node rest
                                _ -> Pretty.termChunks prec node rest
                           in chunks 0 term []
                    )
            _ -> ordinary
   in case term of XApp f _ -> select 1 f; _ -> ordinary

-- Preserve the expanded pretty term's fingerprint while sharing its type
-- suffix. Each projection binder prints the suffix in the same scope.
projectionEncoding rows selected = case find (\(n, _, _) -> X.equalName n selected) rows of
  Nothing -> termEncodingOrdinary (XProjection rows selected)
  Just (_, chosen, _) ->
    let text = Separate.encodingText
        prepend = Separate.encodingConcat
        answer = Pretty.variable chosen
        step (name, variable, result) (ty, body) =
          let a = Pretty.variable variable
              lambda = "\\(" ++ Pretty.name name ++ " : " ++ a ++ ") -> "
              generalize = "/\\(" ++ a ++ " >= bot) -> "
              prefix = "forall " ++ a ++ ". "
           in case result of
                Nothing -> (text (prefix ++ a ++ " -> " ++ answer), text (generalize ++ lambda ++ Pretty.name selected))
                Just bound ->
                  let r = Pretty.variable bound
                   in ( prepend [text (prefix ++ "forall (" ++ r ++ " >= "), ty, text ("). " ++ a ++ " -> " ++ r)],
                        prepend
                          [ text (generalize ++ "/\\(" ++ r ++ " >= "),
                            ty,
                            text (") -> " ++ lambda ++ "("),
                            body,
                            text (")[hyp(" ++ r ++ ")]")
                          ]
                      )
     in snd (foldr step (text "", text "") rows)

termEncoding term = case term of
  XProjection rows selected -> projectionEncoding rows selected
  XLet name rhs body ->
    stampThen
      (Separate.encodingText ("let " ++ Pretty.name name ++ " = "))
      ( stampThen
          (termEncoding rhs)
          (stampThen (Separate.encodingText " in ") (termEncoding body))
      )
  XAbs name ty body ->
    stampThen
      (Separate.encodingText ("\\(" ++ Pretty.name name ++ " : " ++ typeText ty ++ ") -> "))
      (termEncoding body)
  _ -> termEncodingOrdinary term

termEncodingOrdinary term =
  let -- Long repeated chunks, such as qualified names, have the same length
      -- and polynomial contribution at every occurrence. Bound the number
      -- and size of saved pieces within this term.
      flush page count a b = case page of
        [] -> (count, a, b)
        _ ->
          let text = concatStringList (reverse page)
              size = stringLength text
              total = count + size
           in case Separate.canonicalFingerprintText text 0 size a b of
                (x, y) -> seq total (seq x (seq y (total, x, y)))
      finish count a b =
        Separate.FingerprintEncoding
          count
          (Separate.fingerprintPower 65599 count 2147483647)
          (Separate.fingerprintPower 131 count 2147483629)
          a
          b
      cached piece size saved =
        if size < 32 || size > 4096
          then Nothing
          else case M.lookup compareString piece saved of
            Just encoded -> Just (saved, encoded)
            Nothing ->
              if M.size saved >= 32
                then Nothing
                else
                  let encoded = Separate.encodingText piece
                   in Just (M.insert compareString piece encoded saved, encoded)
      consume chunks page slots saved count a b = case chunks of
        [] -> case flush page count a b of (total, x, y) -> finish total x y
        piece : rest ->
          seq
            piece
            ( let size = stringLength piece
               in case cached piece size saved of
                    Nothing ->
                      let buffered = piece : page
                       in if slots == 1
                            then case flush buffered count a b of (total, x, y) -> consume rest [] 128 saved total x y
                            else consume rest buffered (slots - 1) saved count a b
                    Just (pool, encoded) -> case flush page count a b of
                      (start, x, y) -> case Separate.encodingState (x, y) encoded of
                        (u, v) ->
                          let total = start + size
                           in seq total (seq u (seq v (consume rest [] 128 pool total u v)))
            )
   in consume (fingerprintApplicationChunks term) [] 128 M.empty 0 0 0

-- Between two literal slots each scalar is fixed by the application table.
-- Summarize these strings once, including the parentheses on right children.
data StampText
  = StampText Separate.FingerprintEncoding
  | StampSlots Separate.FingerprintEncoding StampHoles Separate.FingerprintEncoding

data StampHoles = StampHole | StampJoin StampHoles Separate.FingerprintEncoding StampHoles

stampJoin left right = case (left, right) of
  (StampText a, StampText b) -> StampText (Separate.encodingAppend a b)
  (StampText a, StampSlots p xs q) -> StampSlots (Separate.encodingAppend a p) xs q
  (StampSlots p xs q, StampText b) -> StampSlots p xs (Separate.encodingAppend q b)
  (StampSlots p xs q, StampSlots s ys t) -> StampSlots p (StampJoin xs (Separate.encodingAppend q s) ys) t

stampSyntax value = StampText (Separate.encodingText value)

-- Consecutive heads share their fixed printer text. Doubling composes both
-- scalar hashes and keeps a balanced traversal for any integer slots.
repeatStamp count piece =
  if count <= 1
    then piece
    else
      let half = repeatStamp (quotInt count 2) piece
          twice = stampJoin half half
       in if andInt count 1 == 0 then twice else stampJoin twice piece

stampTable entries =
  let build index table rest = case rest of
        [] -> Just table
        entry : more ->
          let add plain arg = build (index + 1) (IM.insert index (plain, arg) table) more
              leaf text = let plan = stampSyntax text in add plan plan
              application l r count = case (IM.lookup l table, IM.lookup r table) of
                (Just (f, _), Just (_, a)) ->
                  let once = stampJoin f (stampJoin (stampSyntax " ") a)
                      -- f (f (... (f a))) has count-1 opening and closing parentheses.
                      plain =
                        if count == 1
                          then once
                          else
                            stampJoin
                              (repeatStamp (count - 1) (stampJoin f (stampSyntax " (")))
                              (stampJoin once (repeatStamp (count - 1) (stampSyntax ")")))
                      arg = stampJoin (stampSyntax "(") (stampJoin plain (stampSyntax ")"))
                   in add plain arg
                _ -> Nothing
           in case entry of
                W.VNode 87 [] -> let hole = StampSlots Separate.encodingEmpty StampHole Separate.encodingEmpty in add hole hole
                W.VNode 70 [W.VNode 31 [W.VInt i, W.VText hint]] -> leaf (Pretty.name (XName i hint))
                W.VNode 85 [W.VInt i, W.VText hint, W.VText ty] -> leaf (Pretty.prettyTerm (Structure.groundVariable i hint ty))
                W.VNode 81 [p, W.VNode 1 []] -> case Structure.fromPrimitive p of
                  Right primitive -> leaf (Pretty.prettyTerm (XPrimitive primitive []))
                  Left _ -> Nothing
                W.VNode 82 [W.VText name, W.VNode 1 []] -> leaf (Pretty.prettyTerm (XConstructor name []))
                W.VNode 88 [W.VInt l, W.VInt r] -> application l r 1
                W.VNode 88 [W.VInt l, W.VInt r, W.VInt count] ->
                  if count >= 2 && count <= W.maxDepth W.defaultLimits then application l r count else Nothing
                _ -> Nothing
   in build 0 IM.empty entries

stampLiterals runs =
  let more raw = case raw of
        [] -> []
        row : rest -> case row of
          W.VInt n -> n : more rest
          W.VNode 89 [W.VInt start, W.VInt step, W.VInt size] -> rangeRun start step size rest
          _ -> []
      rangeRun start step size rest = if size <= 0 then more rest else start : rangeRun (start + step) step (size - 1) rest
   in more runs

data StampState = StampState Int Int Int [Int]

stampFixed piece (StampState count a b literals) =
  let total = count + Separate.encodingLength piece
   in case Separate.encodingState (a, b) piece of (x, y) -> seq total (seq x (seq y (StampState total x y literals)))

-- A literal contributes its signed decimal spelling to both scalar hashes.
-- Keep the magnitude nonpositive so the minimum Int has a representation.
-- Two ASCII digits advance the same canonical residues as two scalar steps.
stampDigits width factorA factorB digitsA digitsB (StampState count a b rest) =
  let total = count + width
      x = (a * factorA + digitsA) % 2147483647
      y = (b * factorB + digitsB) % 2147483629
   in seq total (seq x (seq y (StampState total x y rest)))

stampPairCodes n =
  let tens = quotInt n 10; first = 48 + tens; last = 48 + n - tens * 10
   in (first * 65599 + last, first * 131 + last)

decimalStampPairs :: V.IndexVec Int (Int, Int)
decimalStampPairs = V.fromList (map stampPairCodes (range 0 99))

stampInteger value initial =
  let single code = stampDigits 1 65599 131 code code
      pair n current = case V.at decimalStampPairs (V.fromInt n) of
        (a, b) -> stampDigits 2 8261507 17161 a b current
      digits n current =
        if n > (0 - 10)
          then single (48 - n) current
          else
            let higher = quotInt n 100; low = higher * 100 - n
             in pair low (if higher == 0 then current else digits higher current)
   in if value < 0 then digits value (single 45 initial) else digits (0 - value) initial

stampHoles holes state = case holes of
  StampHole -> case state of
    StampState count a b (value : rest) ->
      let next = stampInteger value (StampState count a b rest)
       in seq next (Just next)
    _ -> Nothing
  StampJoin left piece right -> case stampHoles left state of
    Nothing -> Nothing
    Just next -> stampHoles right (stampFixed piece next)

patternEncoding entries runs root = case stampTable entries of
  Nothing -> Nothing
  Just table -> case IM.lookup root table of
    Just (StampSlots prefix holes suffix, _) -> case stampHoles
      holes
      (stampFixed prefix (StampState 0 0 0 (stampLiterals runs))) of
      Nothing -> Nothing
      Just next -> case stampFixed suffix next of
        StampState count a b [] ->
          Just
            ( Separate.FingerprintEncoding
                count
                (Separate.fingerprintPower 65599 count 2147483647)
                (Separate.fingerprintPower 131 count 2147483629)
                a
                b
            )
        _ -> Nothing
    _ -> Nothing

stampThen first next = case first of
  Separate.FingerprintEncoding n pa pb a b -> seq n (seq a (seq b (Separate.encodingAppend first next)))

-- The compact writer may inspect literal differences to select runs. Before
-- using that table for a fingerprint, force leaf spellings in the same order
-- as the logical pretty printer. A non-application leaf outside this grammar
-- returns directly to that printer, including its original demand order.
orderedPatternLeaves depth remaining term =
  if depth > 128 || remaining <= 0
    then 0
    else
      let next = remaining - 1
       in case term of
            XApp f a ->
              let fuel = orderedPatternLeaves (depth + 1) next f
               in if fuel <= 0 then 0 else orderedPatternLeaves (depth + 1) fuel a
            XIntTerm value -> seq value next
            XVarTerm (XName i hint) -> seq hint (seq i next)
            XTypeApp (XVarTerm (XName i hint)) proof ->
              seq
                hint
                ( seq
                    i
                    ( case proof of
                        XThen (XInner (XBottom (XCon ty arguments))) end -> case arguments of
                          [] -> seq ty (case end of XElim -> next; _ -> 0)
                          _ -> 0
                        _ -> 0
                    )
                )
            XPrimitive p args -> seq p (case args of [] -> next; _ -> 0)
            _ -> 0

-- Before the row builder inspects a later head, demand each supported
-- spelling in the order of the pretty printer. An unsupported leaf returns
-- directly to the printer with its original remaining demand.
orderedSpineLeaves fuel pending =
  if fuel <= 0
    then False
    else case pending of
      [] -> True
      term : rest ->
        let next = fuel - 1; more = orderedSpineLeaves next rest
         in case term of
              XApp f a -> orderedSpineLeaves next (f : a : rest)
              XIntTerm n -> seq n more
              XVarTerm (XName i hint) -> seq hint (seq i more)
              XPrimitive p args -> seq p (case args of [] -> more; _ -> False)
              XConstructor name args -> seq name (case args of [] -> more; _ -> False)
              _ -> False

data TermViews = TermViews (Maybe StoredTerm) (Maybe StoredTerm) Separate.FingerprintEncoding

ordinaryRows (TermViews rows _ _) = rows

spineRows (TermViews _ rows _) = rows

prettyStamp (TermViews _ _ stamp) = stamp

rowStamp fallback storage = case storage of
  Just (StoredTerm _ (W.VNode 86 [W.VNode 1 rows, W.VNode 1 runs, W.VInt root])) ->
    fromMaybe fallback (patternEncoding rows runs root)
  _ -> fallback

termViews term = case term of
  XLet name rhs body ->
    let left = termViews rhs
        right = termViews body
        stored select =
          compactNode
            75
            [ (Structure.toXName name, Nothing),
              (Structure.toXTerm rhs, select left),
              (Structure.toXTerm body, select right)
            ]
        summary =
          stampThen
            (Separate.encodingText ("let " ++ Pretty.name name ++ " = "))
            (stampThen (prettyStamp left) (stampThen (Separate.encodingText " in ") (prettyStamp right)))
     in TermViews (stored ordinaryRows) (stored spineRows) summary
  XAbs name ty body ->
    let nested = termViews body
        stored select =
          compactNode
            71
            [ (Structure.toXName name, Nothing),
              (Structure.toXType ty, Nothing),
              (Structure.toXTerm body, select nested)
            ]
        summary =
          stampThen
            (Separate.encodingText ("\\(" ++ Pretty.name name ++ " : " ++ typeText ty ++ ") -> "))
            (prettyStamp nested)
     in TermViews (stored ordinaryRows) (stored spineRows) summary
  XApp _ _ ->
    let ordinary = expressionPattern term
        spines = spinePattern term
        plain = termEncoding term
        summary =
          if orderedPatternLeaves 1 1048577 term > 0
            then rowStamp plain ordinary
            else if orderedSpineLeaves 1048577 [term] then rowStamp plain spines else plain
     in TermViews ordinary spines summary
  _ -> TermViews (compactTerm term) (compactTermWith spinePattern term) (termEncoding term)

checkedFragment env ps term bs used =
  let views = termViews term
      saved = stampEncoding env ps (prettyStamp views) bs
   in Fragment env ps term bs used saved (ordinaryRows views) (spineRows views) Nothing

stamp env ps term bs = stampEncoding env ps (termEncoding term) bs

declarationEncoding (Environment _ _ _ encoded _) = encoded

-- A row is a scalar-length-framed canonical declaration, exactly one field
-- of Separate.pack. Different inventories can share this field only when
-- they actually select the same admitted declaration from this package.
framedDeclaration declaration =
  Separate.encodingPack
    [Separate.encodingText (D.prettyDeclaration (canonicalDeclaration declaration))]

stampEncoding env@(Environment _ _ _ _ pool) ps summary bs =
  stampWithDeclarations pool (declarationEncoding env) ps summary bs

-- Join the existing canonical type chunks once. A nested bound can be a
-- large suffix, so rendering it with repeated concatenation copies it.
typeText ty = concatStringList (Pretty.typeChunks 0 ty [])

-- Alpha equivalence permits different application layouts. The printer
-- sees that distinction, so reuse requires identical syntax, including kinds.
sameParameterType left right = case (left, right) of
  (XVar a, XVar b) -> T.equalTyVar a b
  (XBot, XBot) -> True
  (XBotKind a, XBotKind b) -> K.eqKind a b
  (XCon a xs, XCon b ys) -> eqString a b && eqList sameParameterType xs ys
  (XArrow a b, XArrow c d) -> sameParameterType a c && sameParameterType b d
  (XApply a b, XApply c d) -> sameParameterType a c && sameParameterType b d
  (XForall a b c, XForall d e f) ->
    T.equalTyVar a d && sameParameterType b e && sameParameterType c f
  _ -> False

parameterSuffix hint ty =
  Separate.encodingText (Separate.pack [hint, typeText (Separate.normalType ty)])

parameterField table (name, ty) =
  let hint = X.nameHint name
      ordinary = parameterSuffix hint ty
      suffix = case M.lookup compareString hint table of
        Just (original, encoded) -> if sameParameterType ty original then encoded else ordinary
        Nothing -> ordinary
      first = Separate.pack [showInt (X.nameId name)]
      count = stringLength first + Separate.encodingLength suffix
   in Separate.encodingAppend (Separate.encodingText (showInt count ++ ":" ++ first)) suffix

parameterFields (ParameterInventory table) ps =
  if length ps < 8 || M.null table
    then Separate.encodingText (Separate.pack (map (\(n, ty) -> Separate.pack [showInt (X.nameId n), X.nameHint n, typeText (Separate.normalType ty)]) ps))
    else Separate.encodingConcat (map (parameterField table) ps)

stampWithDeclarations pool declared ps summary bs =
  Separate.encodingFingerprint
    ( Separate.encodingPack
        [ declared,
          parameterFields pool ps,
          summary,
          Separate.encodingText (Separate.pack (map (\(n, ty) -> Separate.pack [X.nameHint n, typeText (Separate.normalType ty)]) bs))
        ]
    )

-- The independent checker admits free term variables only from ps. Once
-- every parameter has appeared, the remaining term cannot add another use.
-- Keep the first occurrence itself, including its diagnostic name hint.
make env ps term bs =
  checkedFragment
    env
    ps
    term
    bs
    (take (length ps) (Boundary.nubNames (Boundary.freeNames term)))

-- Hints are labels, never binder identities. This transformation starts from
-- an opaque checked fragment and changes every occurrence consistently. It
-- preserves the environment, all IDs, types, evidence and free-use inventory;
-- callers cannot attach a different type or an unchecked term through it.
withNameHints hints fragment =
  let rename n = XName (X.nameId n) (M.findWithDefault compareInt (X.nameHint n) (X.nameId n) hints)
      ps = map (\(n, ty) -> (rename n, ty)) (parameters fragment)
      term = Separate.mapTerm rename (\v -> v) (body fragment)
      bs = map (\(n, ty) -> (rename n, ty)) (bindings fragment)
      env = context fragment
   in checkedFragment env ps term bs (map rename (usedParameters fragment))

check :: Environment -> [(XName, XType)] -> XTerm -> Either String Fragment
check env@(Environment _ ds _ _ _) ps term = do
  -- compareName and equalName both use the term identity alone. Reuse
  -- the scope for the duplicate check, before validating parameter types.
  let bindings = M.fromList X.compareName ps
  ensure (length ps == M.size bindings) "duplicate open-fragment parameter"
  let scope = XEnv M.empty bindings
  mapM_ (Check.termType ds M.empty) (map snd ps)
  answer <- Check.inferDeclarationSpine ds scope term
  owned <- snd answer
  Right (make env ps term owned)

fromChecked checked = do
  let source = Checked.term checked
      parts = case source of XWithData ds term -> (ds, term); term -> ([], term)
      split = Separate.splitParameters (snd parts)
  env <- environment (fst parts)
  owned <- Checked.declarationBindings checked
  Right (make env (fst split) (snd split) owned)

-- Closed projection only. Query IO and the open crate format use
-- body and explicit references directly, never this materialization.
closedTerm fragment =
  XWithData
    (declarations (context fragment))
    (foldr (\(n, ty) rest -> XAbs n ty rest) (body fragment) (parameters fragment))

normalize fragment term = check (context fragment) (parameters fragment) term

audit fragment = do
  checked <- check (context fragment) (parameters fragment) (body fragment)
  ensure (eqString (fingerprint checked) (fingerprint fragment)) "open fragment audit mismatch"
  Right checked

-- Injective alpha-renaming preserves this exact checked environment/body.
-- Imported identities participate even if the body never uses them.
-- Every non-hole row is reachable, and each variable row retains its
-- original name. Literals and applications introduce no other identities.
linkIdentities source view seen = case (source, view) of
  (_, Just (LinkPattern (Structure.TermPattern table _ _ _ _))) ->
    IM.foldl
      ( \ids row -> case row of
          Structure.PatternRow (Structure.PatternAtom term) _ _ _ -> Separate.termIdentities term ids
          _ -> ids
      )
      seen
      table
  (XLet name a b, Just (LinkLet left right)) ->
    linkIdentities b right (linkIdentities a left (IS.insert (X.nameId name) seen))
  (XAbs name ty b, Just (LinkLambda inner)) ->
    linkIdentities b (Just inner) (Separate.typeIdentities ty (IS.insert (X.nameId name) seen))
  _ -> Separate.termIdentities source seen

withFreshNames serial fragment action =
  let ids =
        IS.toList
          ( foldl
              (\seen p -> IS.insert (X.nameId (fst p)) seen)
              (linkIdentities (body fragment) (fragmentLinkView fragment) IS.empty)
              (parameters fragment)
          )
      replacements = IM.fromList (zip ids (range serial (advanceIdentity serial (length ids) - 1)))
      name = \(XName n hint) -> XName (IM.get n replacements) hint
      variable = \(XTyVar n) -> XTyVar (IM.get n replacements)
   in action (advanceIdentity serial (length ids)) name variable

freshExports name fragment = map (\(n, ty) -> (name n, Separate.normalType ty)) (bindings fragment)

fresh serial fragment =
  withFreshNames
    serial
    fragment
    ( \next name variable ->
        let ps = map (\(n, ty) -> (name n, ty)) (parameters fragment)
            term = Separate.mapTerm name variable (body fragment)
            bs = freshExports name fragment
            renamed = checkedFragment (context fragment) ps term bs (map name (usedParameters fragment))
         in (next, renamed)
    )

-- Parameters are keyed by their original fragment identities. All other
-- term and type identities receive the same injective renaming as fresh.
data LinkRow = LinkFixed XTerm | LinkHole | LinkFunction XTerm LinkRow | LinkChildren LinkRow LinkRow | LinkRepeated LinkRow LinkRow Int

mapLinkPattern name variable (Structure.TermPattern table root runs _ _) =
  let add prior i (Structure.PatternRow row _ _ _) =
        let value = case row of
              Structure.PatternHole -> LinkHole
              Structure.PatternAtom atom -> LinkFixed (Separate.mapTerm name variable atom)
              Structure.PatternRepeat lhs rhs count -> LinkRepeated (IM.get lhs prior) (IM.get rhs prior) count
              Structure.PatternJoin lhs rhs ->
                let a = IM.get lhs prior; b = IM.get rhs prior
                 in case a of
                      LinkFixed f -> case b of
                        LinkFixed x -> LinkFixed (XApp f x)
                        _ -> LinkFunction f b
                      _ -> LinkChildren a b
         in seq value (IM.insert i value prior)
      rows = IM.foldlWithKey add IM.empty table
      -- Keep the preceding literal's run count. Inspect it only at the next
      -- hole or at end of input, just as the tail of a consumed run is demanded.
      fill row previous start step runs done = case row of
        LinkFixed term -> done term previous start step runs
        LinkHole ->
          let take count value delta following =
                let next = value + delta
                 in seq next (done (XIntTerm value) count next delta following)
           in if previous == 1
                then case runs of
                  Structure.PatternRun count first delta : following -> take count first delta following
                  [] -> Nothing
                else take (previous - 1) start step runs
        LinkFunction f a ->
          fill
            a
            previous
            start
            step
            runs
            ( \right count next stride tail ->
                done (XApp f right) count next stride tail
            )
        LinkRepeated head tail amount ->
          let collect n heads old value stride remaining =
                if n == 0
                  then
                    fill
                      tail
                      old
                      value
                      stride
                      remaining
                      ( \last count next delta rest ->
                          done (foldlStrict (\body f -> XApp f body) last heads) count next delta rest
                      )
                  else
                    fill
                      head
                      old
                      value
                      stride
                      remaining
                      ( \f count next delta rest ->
                          collect (n - 1) (f : heads) count next delta rest
                      )
           in collect amount [] previous start step runs
        LinkChildren f a ->
          fill
            f
            previous
            start
            step
            runs
            ( \left rest value delta following -> case a of
                LinkFixed right -> done (XApp left right) rest value delta following
                _ ->
                  fill
                    a
                    rest
                    value
                    delta
                    following
                    ( \right count next stride tail ->
                        done (XApp left right) count next stride tail
                    )
            )
   in fill
        (IM.get root rows)
        1
        0
        0
        runs
        ( \term previous _ _ following ->
            if previous == 1 && null following then Just term else Nothing
        )

-- A successful raw package encoded this same checked term. Its writer
-- already traversed all constructor tags and list spines examined here,
-- including on cached ground-proof hits. These bounded trees contain no
-- type identities, so injective renumbering leaves them unchanged.
publishedProof variable source =
  let closed room proof = case proof of
        XThen a b -> case a of
          XInner (XBottom (XCon _ [])) -> case b of XElim -> True; _ -> False
          XThen _ _ -> room > 0 && closed (room - 1) a && closed (room - 1) b
          _ -> False
        _ -> False
   in if closed 3 source then source else Separate.mapComputation variable source

mapLinkedTerm name variable source view =
  let ordinary = Separate.mapTerm name variable source
      child = mapLinkedTerm name variable
   in case (source, view) of
        (_, Just LinkPublishedRaw) ->
          Separate.mapTermProof name variable (publishedProof variable) source
        (_, Just (LinkPattern plan)) -> fromMaybe ordinary (mapLinkPattern name variable plan)
        (XLet binder a b, Just (LinkLet left right)) ->
          XLet (name binder) (child a left) (child b right)
        (XAbs binder ty b, Just (LinkLambda inner)) ->
          XAbs (name binder) (Separate.mapType variable ty) (child b (Just inner))
        _ -> ordinary

linkBody serial imports fragment =
  withFreshNames
    serial
    fragment
    ( \next name variable ->
        let resolve n = M.findWithDefault X.compareName (name n) n imports
         in (next, freshExports name fragment, mapLinkedTerm resolve variable (body fragment) (fragmentLinkView fragment))
    )

-- The environment and external types are supplied from verified shared
-- dependency nodes. This record contains their local identities, not copies.
encodeBody stage name fragment = bodyRecord 400 stage name fragment (bodyValue fragment)

selectedStorage :: Bool -> Fragment -> Maybe (Int, W.Value)
selectedStorage spines fragment = case fragmentStorage fragment of
  Just stored -> Just (if hasGroundRows stored then 10 else 9, storedWire stored)
  Nothing ->
    if not spines
      then Nothing
      else
        mapOptional
          (\stored -> (11, storedWire stored))
          (fragmentSpineStorage fragment)

encodeRaw = encodeRawWith False

encodeCheckedRaw = encodeRawWith True

compactCheckedBody term = case term of
  XProjection _ _ -> True
  XInstantiationSpine _ _ -> True
  XAbs _ _ body -> compactCheckedBody body
  XLet _ value body -> compactCheckedBody value || compactCheckedBody body
  _ -> False

rawReadsDigestKey :: String
rawReadsDigestKey = Support.key "RawReadsDigest" ""

encodeRawWith spines references stage name fragment =
  let envelope record = W.VNode 425 [references, record]
      ordinary =
        if spines
          then bodyRecordCompactWithStamp 445 (fingerprint fragment) stage name fragment (bodyValue fragment)
          else encodeBody stage name fragment
      choose = case selectedStorage spines fragment of
        Nothing -> ordinary
        Just (version, term) ->
          let tag = if version == 11 then 442 else if version == 10 then 441 else 440
              record = bodyRecord tag stage name fragment term
           in case bindEither
                (W.planGraph (if spines then W.indexedTextLimits else W.defaultLimits) [envelope record])
                (\graph -> Structure.admitPatternsWith (version >= 10) (version == 11) graph (W.maxExpandedWork W.defaultLimits)) of
                Right _ -> record
                Left _ -> ordinary
   in -- The ordinary record writes its header and logical fingerprint before
      -- its term. Inspect literal runs only after those earlier fields succeed.
      if spines && eqString stage "raw" && compactCheckedBody (body fragment)
        then envelope (bodyRecordCompactWithStamp 444 "" stage name fragment (bodyValue fragment))
        else envelope (seq stage (seq name (seq (fingerprint fragment) choose)))

bodyRecord tag stage name fragment term =
  bodyRecordWithStamp tag (fingerprint fragment) stage name fragment term

bodyRecordWithStamp tag saved stage name fragment term =
  W.VNode
    tag
    [ W.VText stage,
      W.VText name,
      W.VText saved,
      Structure.toList
        (Structure.toPair Structure.toXName (\p -> W.VText p))
        (map (\(n, _) -> (n, X.nameHint n)) (parameters fragment)),
      term,
      Structure.toList (Structure.toPair Structure.toXName Structure.toStoredXType) (bindings fragment),
      Structure.toList Structure.toXName (usedParameters fragment)
    ]

bodyRecordCompactWithStamp tag saved stage name fragment term =
  W.VNode
    tag
    [ W.VText stage,
      W.VText name,
      W.VText saved,
      Structure.toList Structure.toXName (map fst (parameters fragment)),
      term,
      Structure.toList (Structure.toPair Structure.toXName Structure.toStoredXType) (bindings fragment),
      Structure.toList Structure.toXName (usedParameters fragment)
    ]

-- A reader cannot attach a claimed type to an AST. It must acquire the
-- immutable bytes whose SHA came from the trusted generation/object index.
-- The compatibility caller supplies stable names only. Number its whole
-- expected interface once. The query driver supplies its actual slots.
decodeTrusted path expected references stage name env parameters members =
  let start = length parameters
      slots = map V.fromInt (range 0 (start + length members - 1))
      ps = zipWith (\i (key, ty) -> (i, key, ty)) slots parameters
   in decodeTrustedIds path expected references stage name env ps (zip (drop start slots) members)

decodeTrustedIds ::
  String ->
  String ->
  [(String, String)] ->
  String ->
  String ->
  Environment ->
  [(V.Index Declaration, String, XType)] ->
  [(V.Index Declaration, String)] ->
  IO (Either String Fragment)
decodeTrustedIds path = decodeTrustedIdsFrom (Storage.readRaw path)

decodeTrustedIdsFrom ::
  IO (Either String ByteArray) ->
  String ->
  [(String, String)] ->
  String ->
  String ->
  Environment ->
  [(V.Index Declaration, String, XType)] ->
  [(V.Index Declaration, String)] ->
  IO (Either String Fragment)
decodeTrustedIdsFrom = decodeTrustedIdsWithModeFrom Nothing

decodeTrustedIdsWithModeFrom ::
  Maybe String ->
  IO (Either String ByteArray) ->
  String ->
  [(String, String)] ->
  String ->
  String ->
  Environment ->
  [(V.Index Declaration, String, XType)] ->
  [(V.Index Declaration, String)] ->
  IO (Either String Fragment)
decodeTrustedIdsWithModeFrom expectedDigest acquire expected references stage name env expectedParameters expectedMembers = do
  acquired <- acquire
  case acquired of
    Left message -> ioReturn (Left message)
    Right bytes -> do
      actual <- byteArrayDigest bytes
      if not (eqString actual expected)
        then ioReturn (Left "open fragment payload SHA mismatch")
        else do
          decoded <- W.decodeGraph W.indexedTextLimits 6 bytes
          ioReturn
            ( do
                graph <- decoded
                root <- case W.graphRoots graph of [r] -> Right r; _ -> Left "open fragment root count"
                envelope <- W.lookupGraphNode graph root
                record <- case envelope of
                  W.GNode 425 [rs, record] -> do
                    values <-
                      Structure.decodeGraphValue
                        (Structure.ShapeList (Structure.ShapePair Structure.ShapeText Structure.ShapeText))
                        graph
                        rs
                    saved <- Structure.expectList (Structure.expectPair Structure.expectText Structure.expectText) values
                    let matchesReferences = case saved of
                          [(k, d)] ->
                            if eqString k rawReadsDigestKey
                              then
                                Support.validHash d
                                  && case expectedDigest of
                                    Just want -> eqString d want
                                    Nothing -> False
                              else eqList (eqPair eqString eqString) saved references
                          _ ->
                            not (any (\(k, _) -> eqString k rawReadsDigestKey) saved)
                              && eqList (eqPair eqString eqString) saved references
                    ensure matchesReferences "open fragment environment version mismatch"
                    Right record
                  _ -> Left "open fragment environment record missing"
                value <- W.lookupGraphNode graph record
                case value of
                  W.GNode tag [s, n, h, ps, t, bs, uses] -> do
                    ensure
                      (tag == 400 || tag == 440 || tag == 441 || tag == 442 || tag == 443 || tag == 444 || tag == 445)
                      "unknown open fragment storage; rebuild cache"
                    savedStage <- textAt graph s
                    savedName <- textAt graph n
                    savedStamp <- textAt graph h
                    ensure (eqString savedStage stage && eqString savedName name) "open fragment stage/owner mismatch"
                    let ids =
                          append
                            (map (\(i, _, _) -> V.toInt i) expectedParameters)
                            (map (compose V.toInt fst) expectedMembers)
                    typed <-
                      if tag == 444 || tag == 445
                        then do
                          binders <- nameList graph ps
                          ensure (length binders == length expectedParameters) "open fragment dependency inventory mismatch"
                          ensure (IS.size (IS.fromList ids) == length ids) "duplicate open fragment declaration"
                          traverseEither
                            ( \(binder, (_, stable, ty)) -> do
                                ensure (eqString (X.nameHint binder) stable) "open fragment dependency inventory mismatch"
                                Right (binder, ty)
                            )
                            (zip binders expectedParameters)
                        else do
                          rawParameters <-
                            decodedList
                              (Structure.ShapePair Structure.ShapeXName Structure.ShapeText)
                              graph
                              ps
                          pairs <- traverseEither (Structure.expectPair Structure.expectXName Structure.expectText) rawParameters
                          ensure (length pairs == length expectedParameters) "open fragment dependency inventory mismatch"
                          ensure (IS.size (IS.fromList ids) == length ids) "duplicate open fragment declaration"
                          traverseEither
                            ( \((binder, key), (_, stable, ty)) -> do
                                ensure (eqString (X.nameHint binder) key) "open fragment parameter identity mismatch"
                                ensure (eqString key stable) "open fragment dependency inventory mismatch"
                                Right (binder, ty)
                            )
                            (zip pairs expectedParameters)
                    term <-
                      if tag == 400 || tag == 443 || tag == 444 || tag == 445
                        then Structure.fromGraphXTerm graph t
                        else Structure.storedTermWith (tag >= 441) (tag == 442) graph t
                    ensure
                      ((tag /= 443 && tag /= 444) || (eqString stage "raw" && eqString savedStamp "" && compactCheckedBody term))
                      "invalid compact checked query body"
                    ownedValues <-
                      decodedList
                        (Structure.ShapePair Structure.ShapeXName Structure.ShapeXType)
                        graph
                        bs
                    owned <- traverseEither (Structure.expectPair Structure.expectXName Structure.expectXType) ownedValues
                    ensure
                      ( eqList
                          eqString
                          (sortBy compareString (map (compose X.nameHint fst) owned))
                          (sortBy compareString (map snd expectedMembers))
                      )
                      "open fragment member inventory mismatch"
                    used <- nameList graph uses
                    validateBinders typed owned used
                    -- This raw record has the same SHA and dependency checks as
                    -- other query payloads. Derive its logical stamp lazily from
                    -- the reconstructed scope for publication or semantic audit.
                    let result =
                          if tag == 443 || tag == 444
                            then checkedFragment env typed term owned used
                            else fragmentWith env typed term owned used savedStamp
                    -- ICH verification is serialization/fingerprint verification,
                    -- independent of the explicit semantic-audit operation.
                    Right result
                  _ -> Left "unsupported open fragment record"
            )

-- XName IDs are fragment-local. A used reference must identify the same
-- binder and carry its recorded hint; the hint alone never binds an XName.
validateBinders parameters owned used =
  let ps = map fst parameters
      names = append ps (map fst owned)
      byId = IM.fromList (map (\n -> (X.nameId n, X.nameHint n)) ps)
      usedIds = IS.fromList (map X.nameId used)
      matches n = case IM.lookup (X.nameId n) byId of
        Just key -> eqString key (X.nameHint n)
        Nothing -> False
   in do
        ensure (length names == IS.size (IS.fromList (map X.nameId names))) "duplicate open fragment binder"
        ensure (length used == IS.size usedIds && all matches used) "open fragment free-reference inventory mismatch"

decodedList shape graph index = do
  decoded <- Structure.decodeGraphValue (Structure.ShapeList shape) graph index
  Structure.expectList (\value -> Right value) decoded

-- A flat list of scalar texts, text pairs or names has at most three
-- typed visits per item, even without sharing. Read each directly from
-- the admitted graph. Keep the general decoder for unusual widths and
-- malformed lists so its budget checks and failure order stay authoritative.
flatList graph index readItem ordinary =
  let limits = W.defaultLimits
      cap = min (W.maxEdges limits) ((W.maxExpandedWork limits - 1) / 3)
      collect remaining fields reversed = case fields of
        [] -> Right (reverse reversed)
        field : rest ->
          if remaining <= 0
            then ordinary
            else case readItem graph field of
              Left _ -> ordinary
              Right value ->
                let next = remaining - 1
                 in seq next (collect next rest (value : reversed))
   in case W.lookupGraphNode graph index of
        Right (W.GNode 1 fields) -> collect cap fields []
        _ -> ordinary

nameList graph index =
  flatList
    graph
    index
    Structure.fromGraphXName
    (bindEither (decodedList Structure.ShapeXName graph index) (traverseEither Structure.expectXName))

textList graph index =
  flatList
    graph
    index
    Structure.fromGraphText
    (bindEither (decodedList Structure.ShapeText graph index) (traverseEither Structure.expectText))

textAt graph index = do
  value <- W.lookupGraphNode graph index
  case value of { W.GText text -> Right text; _ -> Left "expected open fragment text" }

-- Only successful canonical schema-6 encoding can create this receipt.
-- Retain its generic metadata fields and compact binding types separately;
-- the expanded type encoding can be collected after hashing. Method bodies
-- are excluded by the ordinary interface encoder, not retained as syntax.
data MetadataReceipt = MetadataReceipt [W.Value] [(String, XType)] [W.Value] String

makeMetadataReceipt fields = case Structure.crateMetadataParts fields of
  (value, before, bindings, after) -> do
    hashed <- Storage.encodeHashed value
    ioReturn (mapEither (\(digest, _) -> MetadataReceipt before bindings after digest) hashed)

metadataReceiptHash (MetadataReceipt _ _ _ digest) = digest

data PackagePayload
  = PackedPackage ByteArray
  | TransientPackage

data Package = Package String [(String, Fragment)] PackagePayload String (Maybe MetadataReceipt)

packageMetadata (Package metadata _ _ _ _) = metadata

packageFragments (Package _ fragments _ _ _) = fragments

packageBytes (Package _ _ payload _ _) = case payload of
  PackedPackage bytes -> bytes
  TransientPackage -> panic "transient open package has no serialized bytes"

packageBytesChecked :: Package -> Either String ByteArray
packageBytesChecked (Package _ _ payload _ _) = case payload of
  PackedPackage bytes -> Right bytes
  TransientPackage -> Left "transient open package cannot be serialized to disk"

packageHash (Package _ _ _ digest _) = digest

makeTransientPackage :: [(String, Fragment)] -> Package
makeTransientPackage fragments =
  let st0 = Separate.hashFramedText "MLF-TRANSIENT-OPEN-1" Separate.hashInitial
      st1 =
        foldlStrict
          (\st (label, fragment) -> Separate.hashStringPair label (fingerprint fragment) st)
          st0
          fragments
      digest = Separate.hashFingerprintFinish st1
   in seq digest (Package "" fragments TransientPackage digest Nothing)

withMetadataReceipt receipt (Package metadata fragments payload digest _) = do
  manifest <- Separate.unpack metadata
  ensure
    ( case manifest of
        root : _ -> eqString root (metadataReceiptHash receipt)
        [] -> False
    )
    "open object metadata receipt mismatch"
  Right (Package metadata fragments payload digest (Just receipt))

cachedMetadata fields (Package _ _ _ _ receipt) = cachedMetadataReceipt fields receipt

cachedMetadataReceipt fields receipt = case receipt of
  Just (MetadataReceipt before bindings after digest) -> case Structure.crateMetadataParts fields of
    (_, before2, bindings2, after2) ->
      if eqList sameSyntax before before2
        && eqList (eqPair eqString Structure.sameEncodedXType) bindings bindings2
        && eqList sameSyntax after after2
        then Just digest
        else Nothing
  Nothing -> Nothing

packageFormat :: String
packageFormat = "MLF-OPEN-CRATE-1/checker-1"

-- packageFormat remains part of the existing semantic checker identity.
-- Storage framing has an independent version.
wireFormat8 :: String
wireFormat8 = "MLF-OPEN-CRATE-2/checker-1"

wireFormat9 :: String
wireFormat9 = "MLF-OPEN-CRATE-3/checker-1"

wireFormat10 :: String
wireFormat10 = "MLF-OPEN-CRATE-4/checker-1"

wireFormat11 :: String
wireFormat11 = "MLF-OPEN-CRATE-5/checker-1"

applicationFormat :: Int -> String
applicationFormat schema = if schema == 11 then wireFormat11 else if schema == 10 then wireFormat10 else if schema == 9 then wireFormat9 else wireFormat8

-- Spine-aware packages retain strings by symbol index. Earlier formats
-- charge expanded text in both the writer and the reader.
packageLimits :: Int -> W.Limits
packageLimits schema = if schema == 11 then W.indexedTextLimits else W.defaultLimits

-- Candidate engineering resource class; qualification is required.
packageWorkLimit :: Int
packageWorkLimit = Storage.maxBytes

-- The distinct binary schema is a committed dispatch, never a fallback to
-- an older parser after corruption of an open object.
packageSchema bytes = do
  size <- lengthByteArray bytes
  magic <- W.hasMagic bytes
  if not magic || size < 20
    then ioReturn 0
    else do
      a <- readByteArray bytes 16
      b <- readByteArray bytes 17
      c <- readByteArray bytes 18
      d <- readByteArray bytes 19
      ioReturn (if b == 0 && c == 0 && d == 0 then a else 0)

-- Route the retired schema here only to refuse it unambiguously, never
-- through closed-object decoding. No current package writer emits it.
packageFamily bytes = do
  schema <- packageSchema bytes
  ioReturn (schema == 7 || schema == 8 || schema == 9 || schema == 10 || schema == 11)

bindingReference (n, _) = Structure.toXName n

encodeFinal stored entry@(_, fragment) =
  encodeFinalWire
    (if stored then fromMaybe (bodyValue fragment) (storageValue fragment) else bodyValue fragment)
    entry

encodeFinalWire wire (name, fragment) =
  W.VNode
    401
    [ Structure.toText name,
      Structure.toText (fingerprint fragment),
      Structure.toList Structure.toText (map D.datatypeName (declarations (context fragment))),
      Structure.toList bindingReference (parameters fragment),
      wire,
      Structure.toList bindingReference (bindings fragment),
      Structure.toList Structure.toXName (usedParameters fragment)
    ]

hashSyntax value = do
  encoded <- Storage.encode 6 [value]
  case encoded of
    Left e -> ioReturn (Left e)
    Right bytes -> do
      digest <- byteArrayDigest bytes
      ioReturn (Right digest)

-- Formal artifacts are shared by emlf, package tools and library generators.
-- Their executable hashes differ even in one build. The artifact ABI/checker
-- version and actual builtin dictionary identify their shared interpretation;
-- local query caches separately bind the complete producer executable SHA.
-- Bump packageFormat whenever a checked-artifact invariant changes.
compatibilityIdentity =
  hashSyntax
    ( W.VNode
        431
        [ Structure.toText "MLF/shared-haskell-v1",
          Structure.toText packageFormat,
          Structure.toList Structure.toDataDecl D.builtinDeclarations
        ]
    )

-- The returned remainder is derived from the SAME plan that is encoded.
-- Single-reference limits remain defaultLimits; aggregate is remaining.
hashSyntaxBudget remaining value =
  catchIOError
    (hashSyntaxBudgetChecked remaining value)
    ( \error ->
        ioReturn
          ( Left
              ("binary encode IO failure: " ++ textFromChars (ioeGetErrorString error))
          )
    )

hashSyntaxBudgetChecked remaining value = do
  encoded <- W.encodeRootBoundedWithWork W.defaultLimits remaining 6 [value]
  case encoded of
    Left message -> ioReturn (Left message)
    Right (bytes, used) ->
      if used < 0 || used > remaining
        then ioReturn (Left "open crate reference-work accounting mismatch")
        else do
          digest <- byteArrayDigest bytes
          let next = remaining - used
          seq next (ioReturn (Right (digest, next)))

-- Retain bounded, fully validated syntax values within one package pass.
-- Equal references have identical canonical bytes, and still consume their
-- entire expanded work budget. Bucket lookup always checks full structural
-- equality, never a hash-only admission. No cache survives this call.
data SyntaxHash = SyntaxHash W.Value String !Int

data SyntaxMemo = SyntaxMemo !Int !(IntMap [SyntaxHash])

emptySyntaxMemo :: SyntaxMemo
emptySyntaxMemo = SyntaxMemo 0 IM.empty

syntaxMix :: Int -> Int -> Int
syntaxMix h w = andInt (xorInt (h * 1099511628211) w) 4611686018427387903

data SyntaxScalar
  = NoSyntaxScalar
  | OneSyntaxScalar Int
  | ManySyntaxScalars

boundedSyntaxSpine :: Int -> [W.Value] -> Bool
boundedSyntaxSpine limit values = case values of
  [] -> True
  _ : rest ->
    if limit <= 0
      then False
      else boundedSyntaxSpine (limit - 1) rest

-- Preserve Bitstream's exact evaluation order: first VInt and first VBits
-- stay lazy until a second scalar of the same kind appears (which forces
-- the deferred first scalar before the second) or until the whole tree has
-- passed every tag, spine, text and work check.
strictSyntaxKey ::
  Int ->
  Int ->
  Int ->
  Int ->
  SyntaxScalar ->
  SyntaxScalar ->
  W.Value ->
  Maybe (Int, Int, Int, SyntaxScalar, SyntaxScalar)
strictSyntaxKey depth nodeBudget workBudget acc dInt dBits value =
  if depth > 16 || nodeBudget <= 0 || workBudget <= 0
    then Nothing
    else case value of
      W.VInt n -> case dInt of
        NoSyntaxScalar ->
          let h = syntaxMix acc 1
           in seq h (Just (h, nodeBudget - 1, workBudget - 1, OneSyntaxScalar n, dBits))
        OneSyntaxScalar v0 ->
          seq
            v0
            ( let h = syntaxMix (syntaxMix (syntaxMix acc 1) v0) n
               in seq h (Just (h, nodeBudget - 1, workBudget - 1, ManySyntaxScalars, dBits))
            )
        ManySyntaxScalars ->
          let h = syntaxMix (syntaxMix acc 1) n
           in seq h (Just (h, nodeBudget - 1, workBudget - 1, ManySyntaxScalars, dBits))
      W.VBits b -> case dBits of
        NoSyntaxScalar ->
          let h = syntaxMix acc 2
           in seq h (Just (h, nodeBudget - 1, workBudget - 1, dInt, OneSyntaxScalar b))
        OneSyntaxScalar b0 ->
          seq
            b0
            ( let h = syntaxMix (syntaxMix (syntaxMix acc 2) b0) b
               in seq h (Just (h, nodeBudget - 1, workBudget - 1, dInt, ManySyntaxScalars))
            )
        ManySyntaxScalars ->
          let h = syntaxMix (syntaxMix acc 2) b
           in seq h (Just (h, nodeBudget - 1, workBudget - 1, dInt, ManySyntaxScalars))
      W.VText text ->
        let len = stringLength text
         in if len > 256
              then Nothing
              else
                let bytes = stringUtf8Length text
                 in if bytes > 1024 || bytes > workBudget - 1
                      then Nothing
                      else
                        let h0 = syntaxMix (syntaxMix acc 3) len
                            h1 = if len > 0 then syntaxMix h0 (stringCodeAt text 0) else h0
                            h2 = if len > 1 then syntaxMix h1 (stringCodeAt text (len - 1)) else h1
                         in seq h2 (Just (h2, nodeBudget - 1, workBudget - 1 - bytes, dInt, dBits))
      W.VNode tag children ->
        if tag < 0 || tag > 2147483647
          then Nothing
          else
            let childNodes = nodeBudget - 1
                childWork = workBudget - 1
                spineLimit = if childNodes < childWork then childNodes else childWork
             in if not (boundedSyntaxSpine spineLimit children)
                  then Nothing
                  else
                    let h0 = syntaxMix (syntaxMix acc 4) tag
                     in seq h0 (strictSyntaxChildren (depth + 1) childNodes childWork h0 dInt dBits children)

strictSyntaxChildren ::
  Int ->
  Int ->
  Int ->
  Int ->
  SyntaxScalar ->
  SyntaxScalar ->
  [W.Value] ->
  Maybe (Int, Int, Int, SyntaxScalar, SyntaxScalar)
strictSyntaxChildren depth nodeBudget workBudget acc dInt dBits values = case values of
  [] -> Just (acc, nodeBudget, workBudget, dInt, dBits)
  value : rest -> case strictSyntaxKey depth nodeBudget workBudget acc dInt dBits value of
    Nothing -> Nothing
    Just (nextAcc, nextNodes, nextWork, nextInt, nextBits) ->
      seq
        nextAcc
        ( seq
            nextNodes
            (seq nextWork (strictSyntaxChildren depth nextNodes nextWork nextAcc nextInt nextBits rest))
        )

strictSyntaxHash :: Int -> W.Value -> Maybe Int
strictSyntaxHash rootWork value =
  case strictSyntaxKey 1 128 rootWork 1469598103934665603 NoSyntaxScalar NoSyntaxScalar value of
    Nothing -> Nothing
    Just (h0, _, _, dInt, dBits) ->
      let h1 = case dInt of OneSyntaxScalar v0 -> seq v0 (syntaxMix h0 v0); _ -> h0
          h2 = case dBits of OneSyntaxScalar b0 -> seq b0 (syntaxMix h1 b0); _ -> h1
       in seq h1 (seq h2 (Just h2))

sameSyntax left right = case (left, right) of
  (W.VInt a, W.VInt b) -> a == b
  (W.VBits a, W.VBits b) -> a == b
  (W.VText a, W.VText b) -> eqString a b
  (W.VNode a xs, W.VNode b ys) -> a == b && eqList sameSyntax xs ys
  _ -> False

lookupSyntaxBucket :: W.Value -> [SyntaxHash] -> Maybe SyntaxHash
lookupSyntaxBucket value entries = case entries of
  [] -> Nothing
  entry@(SyntaxHash old _ _) : rest ->
    if sameSyntax old value then Just entry else lookupSyntaxBucket value rest

hashSyntaxMemo :: SyntaxMemo -> Int -> W.Value -> IO (Either String (String, Int, SyntaxMemo))
hashSyntaxMemo memo@(SyntaxMemo count table) remaining value =
  if remaining <= 0 || remaining > 2147483647
    then hashSyntaxUnmemoized memo remaining value
    else
      let maxWork = W.maxExpandedWork W.defaultLimits
          rootWork = if remaining < maxWork then remaining else maxWork
       in if count == 0
            then hashSyntaxFresh Nothing memo remaining value
            else case strictSyntaxHash rootWork value of
              Nothing -> hashSyntaxUnmemoized memo remaining value
              Just key ->
                let bucket = case IM.lookup key table of Just xs -> xs; Nothing -> []
                 in case lookupSyntaxBucket value bucket of
                      Just (SyntaxHash _ digest used) ->
                        if used <= remaining
                          then
                            let next = remaining - used
                             in seq next (ioReturn (Right (digest, next, memo)))
                          else hashSyntaxFresh (Just (key, bucket)) memo remaining value
                      Nothing -> hashSyntaxFresh (Just (key, bucket)) memo remaining value

hashSyntaxUnmemoized :: SyntaxMemo -> Int -> W.Value -> IO (Either String (String, Int, SyntaxMemo))
hashSyntaxUnmemoized memo remaining value = do
  hashed <- hashSyntaxBudget remaining value
  ioReturn (mapEither (\(digest, next) -> (digest, next, memo)) hashed)

hashSyntaxFresh :: Maybe (Int, [SyntaxHash]) -> SyntaxMemo -> Int -> W.Value -> IO (Either String (String, Int, SyntaxMemo))
hashSyntaxFresh known memo@(SyntaxMemo count table) remaining value = do
  hashed <- hashSyntaxBudget remaining value
  ioReturn
    ( mapEither
        ( \(digest, next) ->
            let used = remaining - next
                nextMemo =
                  if count >= 512
                    then memo
                    else case known of
                      Just (key, bucket) ->
                        if length bucket < 4
                          then
                            let entry = SyntaxHash value digest used
                                nextCount = count + 1
                                nextTable = IM.insert key (entry : bucket) table
                             in seq nextCount (seq nextTable (SyntaxMemo nextCount nextTable))
                          else memo
                      Nothing ->
                        let maxWork = W.maxExpandedWork W.defaultLimits
                            rootWork = if remaining < maxWork then remaining else maxWork
                         in case strictSyntaxHash rootWork value of
                              Nothing -> memo
                              Just key ->
                                let bucket = case IM.lookup key table of Just xs -> xs; Nothing -> []
                                 in if length bucket < 4
                                      then
                                        let entry = SyntaxHash value digest used
                                            nextCount = count + 1
                                            nextTable = IM.insert key (entry : bucket) table
                                         in seq nextCount (seq nextTable (SyntaxMemo nextCount nextTable))
                                      else memo
             in (digest, next, nextMemo)
        )
        hashed
    )

referenceHashesBudget encode entries remaining reversed =
  referenceHashesMemo emptySyntaxMemo encode entries remaining reversed

referenceHashesMemo previous encode entries remaining reversed =
  case entries of
    [] -> ioReturn (Right (reverse reversed, remaining))
    (key, value) : rest -> do
      hashed <- hashSyntaxMemo previous remaining (encode value)
      case hashed of
        Left message -> ioReturn (Left message)
        Right (digest, next, cached) ->
          seq
            next
            ( referenceHashesMemo
                cached
                encode
                rest
                next
                ((key, digest) : reversed)
            )

-- referenceList has already established strictly increasing names.
-- Check every digest and work charge in that order and retain the rows
-- for the slot table. No second name index is needed along the way.
validateReferencesBudget encode available references remaining =
  validateReferencesMemo emptySyntaxMemo encode available references remaining []

validateReferencesMemo previous encode available references remaining checked =
  case references of
    [] -> ioReturn (Right (reverse checked, remaining))
    (name, expected) : rest -> case M.lookup compareString name available of
      Nothing -> ioReturn (Left ("missing open crate reference: " ++ name))
      Just value -> do
        hashed <- hashSyntaxMemo previous remaining (encode value)
        case hashed of
          Left message -> ioReturn (Left message)
          Right (actual, next, cached) ->
            if not (eqString actual expected)
              then ioReturn (Left ("open crate dependency changed: " ++ name))
              else
                let following = (name, value) : checked
                 in seq next (seq following (validateReferencesMemo cached encode available rest next following))

-- Reading a recognized schema never retries a different parser.
-- Both selected readers authenticate the complete original byte snapshot.
readPackage = readPackageProfiled Nothing

readPackageProfiled profile bytes expected compiler metadata allBindings allDeclarations =
  Host.phaseIO
    profile
    "validate_ms"
    ( do
        schema <- packageSchema bytes
        if schema == 8 || schema == 9 || schema == 10 || schema == 11
          then readPackage8Profiled schema profile bytes expected compiler metadata allBindings allDeclarations
          else ioReturn (Left "unsupported open crate schema; rebuild object")
    )

-- Read the association from the authenticated header. The caller
-- derives the complete expected text from the supplied interfaces. Every
-- schema still requires an exact match before admitting fragment references.
data AssociatedHeader = AssociatedHeader W.Graph String Int Int Int [Int]

readAssociatedHeader schema compiler metadata decoded = do
  graph <- decoded
  (header, entries) <- case W.graphRoots graph of
    first : rest -> Right (first, rest)
    [] -> Left "open crate root count"
  node <- W.lookupGraphNode graph header
  case node of
    W.GNode tag [f, c, m, b, d, k] -> do
      ensure (tag == 432) "invalid open crate header"
      format <- textAt graph f
      identity <- textAt graph c
      ensure
        ( eqString format (applicationFormat schema)
            && eqString identity compiler
        )
        "open crate checker/compiler version mismatch; rebuild object"
      association <- textAt graph m
      ensure (eqString association metadata) "open crate interface mismatch; rebuild object"
      Right (AssociatedHeader graph association b d k entries)
    _ -> Left "invalid open crate header"

data PackageHeader8
  = PackageHeader8
      W.Graph
      String
      [(String, String)]
      [(String, String)]
      [Int]
      Int
      (Maybe (IntMap Structure.TermPattern))

readPackage8Profiled schema profile bytes expected compiler metadata allBindings allDeclarations = do
  auditSetting <- getEnv "MLF_QUERY_SEMANTIC_AUDIT"
  digest <- byteArrayDigest bytes
  if not (eqString digest expected)
    then ioReturn (Left "open crate SHA mismatch")
    else do
      decoded <-
        Host.phaseIO
          profile
          "wire_decode_ms"
          ( W.decodeGraphRootBounded
              (packageLimits schema)
              packageWorkLimit
              schema
              bytes
          )
      case do
        AssociatedHeader graph metadata b d k entries <- readAssociatedHeader schema compiler metadata decoded
        countNode <- W.lookupGraphNode graph k
        savedCount <- case countNode of
          W.GInt count -> Right count
          _ -> Left "invalid open crate fragment count"
        count <-
          W.boundedLength
            (W.maxEdges W.defaultLimits - 1)
            entries
        ensure
          (savedCount == count)
          "open crate fragment count mismatch"
        bindings <- referenceList graph b
        declarations <- referenceList graph d
        physical <- W.graphAdmittedWork graph
        ensure (physical >= 0 && physical <= packageWorkLimit) "open crate package-work accounting mismatch"
        (plans, available) <-
          if schema >= 9
            then do
              prepared <- Structure.admitPatternsWith (schema >= 10) (schema == 11) graph (packageWorkLimit - physical)
              Right (Just (fst prepared), packageWorkLimit - physical - snd prepared)
            else Right (Nothing, packageWorkLimit - physical)
        seq available (Right (PackageHeader8 graph metadata bindings declarations entries available plans)) of
        Left message -> ioReturn (Left message)
        Right (PackageHeader8 graph metadata references dataReferences entries remaining plans) -> do
          bs <-
            Host.phaseIO
              profile
              "reference_validate_ms"
              ( validateReferencesBudget
                  Structure.toXType
                  allBindings
                  references
                  remaining
              )
          case bs of
            Left message -> ioReturn (Left message)
            Right (rows, afterBindings) -> do
              ds <-
                Host.phaseIO
                  profile
                  "reference_validate_ms"
                  ( validateReferencesBudget
                      declarationValue
                      allDeclarations
                      dataReferences
                      afterBindings
                  )
              case ds of
                Left message -> ioReturn (Left message)
                Right (checkedDeclarations, _) -> do
                  -- Demand the admission result before the next phase starts.
                  let types = V.fromList (map snd rows)
                      fields = V.fromList (map (\(name, ty) -> namedBindingEncoding name ty) rows)
                      table = M.fromDistinctAscList (zip (map fst rows) (V.indices types))
                      declarationRow (name, d) = (name, declarationEntry d)
                      declarationsByName = M.fromDistinctAscList (map declarationRow checkedDeclarations)
                  headers <-
                    Host.phaseValue
                      profile
                      "validate_ms"
                      (Host.phaseEither (compose length fst))
                      ( prepareFinals8
                          graph
                          table
                          declarationsByName
                          IM.empty
                          S.empty
                          entries
                      )
                  case headers of
                    Left message -> ioReturn (Left message)
                    Right (prepared, referenced) -> do
                      -- A fresh graph-local typed memo, with the unchanged 64Mi bound.
                      decoded <-
                        Host.phaseValue
                          profile
                          "syntax_decode_ms"
                          (Host.phaseEither length)
                          ( do
                              let bodies = map finalBodyIndex8 prepared
                              values <- case plans of
                                Nothing -> Structure.decodeGraphMany Structure.ShapeXTerm graph bodies
                                Just table -> Structure.decodeStoredManyWith table graph bodies
                              traverseEither Structure.expectXTerm values
                          )
                      Host.phaseIO
                        profile
                        "fragment_validate_ms"
                        ( ioReturn
                            ( do
                                bodies <- decoded
                                fragments <- restoreFinals8 types fields prepared bodies
                                ensure (IS.size referenced == V.count types) "open crate binding reference inventory mismatch"
                                if eqString auditSetting "1"
                                  then mapM_ (compose audit snd) fragments
                                  else Right ()
                                let linked = case plans of
                                      Just table -> attachLinkViews graph table fragments
                                      Nothing -> fragments
                                Right (Package metadata linked (PackedPackage bytes) digest Nothing)
                            )
                        )

-- A decoded declaration inventory selects its checked environment. Its
-- canonical fingerprint field is identical in every fragment using it.
data PackageFinalFields8
  = PackageFinalFields8
      String
      String
      (Environment, Separate.FingerprintEncoding)
      [(XName, V.Index Declaration)]
      Int
      [(XName, V.Index Declaration)]
      [XName]

finalBodyIndex8 (PackageFinalFields8 _ _ _ _ index _ _) = index

-- Each fragment is admitted before the next one. Keep the completed
-- prefix reversed so a large package does not retain a chain of Either
-- continuations while waiting to construct its first output cell.
prepareFinals8 graph types declarations contexts seen entries =
  let collect current visited pending referenced acc = case pending of
        [] -> Right (reverse acc, referenced)
        index : rest -> case prepare current visited index of
          Left message -> Left message
          Right (next, params, owned, row@(PackageFinalFields8 name _ _ _ _ _ _)) ->
            let covered = IS.union referenced (IS.union params owned)
             in seq covered (collect next (S.insert compareString name visited) rest covered (row : acc))
      prepare current visited index = do
        value <- W.lookupGraphNode graph index
        case value of
          W.GNode 401 [n, h, ds, ps, t, bs, uses] -> do
            name <- textAt graph n
            savedStamp <- textAt graph h
            ensure
              (not (S.member compareString name visited))
              "duplicate open crate fragment"
            -- A graph-local node ID identifies the complete ordered list
            -- of declaration names. Admit the list on first use, then
            -- share its environment only within this graph and inventory.
            (admitted, next) <- case IM.lookup ds current of
              Just saved -> Right (saved, current)
              Nothing -> do
                names <- textList graph ds
                values <-
                  traverseEither
                    ( \key -> case M.lookup compareString key declarations of
                        Just declaration -> Right declaration
                        Nothing -> Left "open crate datatype reference out of scope"
                    )
                    names
                let encoded = Separate.encodingConcat (map snd values)
                env <- selectedEnvironment values encoded
                let saved = (env, encoded)
                Right (saved, IM.insert ds saved current)
            (params, paramSlots) <- finalBindings graph types ps
            (owned, ownedSlots) <- finalBindings graph types bs
            used <- nameList graph uses
            validateBinders params owned used
            Right (next, paramSlots, ownedSlots, PackageFinalFields8 name savedStamp admitted params t owned used)
          _ -> Left "invalid final open crate fragment"
   in collect contexts seen entries IS.empty []

-- finalBindings selected each actual type from the package's checked table
-- by the exact binder hint. Its two framed fields can be shared by all
-- fragments using that name. The local parameter identity is still framed
-- at every occurrence, and the complete ordered inventories are rehashed.
namedBindingEncoding name ty =
  Separate.encodingPack
    [ Separate.encodingText name,
      Separate.encodingText (typeText (Separate.normalType ty))
    ]

restoredStamp fields declared ps term bs =
  let named (_, i) = V.at fields i
      param row =
        Separate.encodingAppend
          (Separate.encodingPack [Separate.encodingText (showInt (X.nameId (fst row)))])
          (named row)
   in Separate.encodingFingerprint
        ( Separate.encodingPack
            [declared, Separate.encodingPack (map param ps), term, Separate.encodingPack (map named bs)]
        )

restoreFinals8 ::
  V.IndexVec Declaration XType ->
  V.IndexVec Declaration Separate.FingerprintEncoding ->
  [PackageFinalFields8] ->
  [XTerm] ->
  Either String [(String, Fragment)]
restoreFinals8 types fields prepared bodies =
  let typed (name, i) = (name, V.at types i)
      collect pending terms acc = case pending of
        [] -> case terms of
          [] -> Right (reverse acc)
          _ -> Left "open crate decoded body count mismatch"
        PackageFinalFields8 name savedStamp (env, declared) params _ owned used : rest ->
          case terms of
            [] -> Left "open crate decoded body count mismatch"
            source : more ->
              if eqString savedStamp (restoredStamp fields declared params (termEncoding source) owned)
                then
                  let row = (name, fragmentWith env (map typed params) source (map typed owned) used savedStamp)
                   in collect rest more (row : acc)
                else Left "open crate fragment fingerprint mismatch"
   in collect prepared bodies []

-- Keep the last lazy value, matching Map.fromList, for repeated references.
referenceTable :: forall a. [(String, a)] -> Map String a
referenceTable entries = M.fromList compareString entries

-- Keep the admitted plans on their own fragment only. The rest of the
-- decoded package graph can be released before linking.
packageLinkView graph plans index = case IM.lookup index plans of
  Just plan -> Just (LinkPattern plan)
  Nothing -> case W.lookupGraphNode graph index of
    Right (W.GNode 71 [_, _, child]) -> mapOptional LinkLambda (packageLinkView graph plans child)
    Right (W.GNode 75 [_, lhs, body]) ->
      let left = packageLinkView graph plans lhs; right = packageLinkView graph plans body
       in seq
            left
            ( seq
                right
                ( case (left, right) of
                    (Nothing, Nothing) -> Nothing
                    _ -> Just (LinkLet left right)
                )
            )
    _ -> Nothing

attachLinkViews graph plans fragments =
  let attach rows entries = case (rows, entries) of
        ((label, fragment) : rest, index : tail) ->
          let view = case W.lookupGraphNode graph index of
                Right (W.GNode 401 [_, _, _, _, t, _, _]) -> packageLinkView graph plans t
                _ -> Nothing
              withView = case fragment of
                Fragment env ps source bs used stamp stored spines _ ->
                  Fragment env ps source bs used stamp stored spines view
           in seq view ((label, withView) : attach rest tail)
        _ -> rows
   in case W.graphRoots graph of
        _ : entries -> attach fragments entries
        [] -> fragments

-- Keep the marker on a copy of the exact fragment whose raw final record
-- was written. Existing authenticated compact views remain usable.
publishedRawRow (label, fragment) =
  ( label,
    case fragment of
      Fragment env ps source bs used stamp stored spines view ->
        Fragment
          env
          ps
          source
          bs
          used
          stamp
          stored
          spines
          ( case view of
              Nothing -> Just LinkPublishedRaw
              Just _ -> view
          )
  )

-- Only the checked crate-session path speculates on new storage shapes.
-- General callers retain the original field and fragment evaluation order.
makePackage = makePackageWith False

makeCheckedPackage = makePackageWith True

makePackageWith spines compiler metadata fragments = do
  let ps =
        M.toList
          ( referenceTable
              ( concatMap
                  ( \(_, f) ->
                      map
                        (\(n, ty) -> (X.nameHint n, Separate.normalType ty))
                        (append (parameters f) (bindings f))
                  )
                  fragments
              )
          )
      ds =
        M.toList
          ( referenceTable
              ( concatMap
                  ( \(_, f) ->
                      map
                        (\d -> (D.datatypeName d, d))
                        (declarations (context f))
                  )
                  fragments
              )
          )
  case W.boundedLength (W.maxEdges W.defaultLimits - 1) fragments of
    Left message -> ioReturn (Left message)
    Right count -> do
      bh <- referenceHashesBudget Structure.toXType ps packageWorkLimit []
      case bh of
        Left message -> ioReturn (Left message)
        Right (b, afterBindings) -> do
          dh <- referenceHashesBudget declarationValue ds afterBindings []
          case dh of
            Left message -> ioReturn (Left message)
            Right (d, remaining) -> do
              let header format =
                    W.VNode
                      432
                      [ Structure.toText format,
                        Structure.toText compiler,
                        Structure.toText metadata,
                        Structure.toList
                          (Structure.toPair Structure.toText Structure.toText)
                          b,
                        Structure.toList
                          (Structure.toPair Structure.toText Structure.toText)
                          d,
                        W.VInt count
                      ]
                  plan entry = (entry, selectedStorage spines (snd entry))
                  plans = map plan fragments
                  final (entry, selected) = case selected of
                    Just (_, wire) -> encodeFinalWire wire entry
                    Nothing -> encodeFinal False entry
                  write schema format stored =
                    let project row = case row of
                          Nothing -> header format
                          Just item -> if stored then final item else encodeFinal False (fst item)
                     in W.encodeMappedRootsWithAtoms
                          project
                          Structure.termAtomShapes
                          (packageLimits schema)
                          remaining
                          schema
                          (Nothing : map Just plans)
                  -- Uncompressed fragments are still written as schema 8.
                  uncompressed = do
                    encoded <- write 8 wireFormat8 False
                    ioReturn (mapEither (\bytes -> (bytes, if spines then map publishedRawRow fragments else fragments)) encoded)
                  requiredSchema current entries = case entries of
                    [] -> current
                    (_, selected) : rest -> case selected of
                      Nothing -> requiredSchema current rest
                      Just (version, _) -> if version == (if spines then 11 else 10) then version else requiredSchema (max current version) rest
                  schema = requiredSchema 8 plans
              encoded <-
                if schema == 8
                  then uncompressed
                  else do
                    candidate <- write schema (applicationFormat schema) True
                    case candidate of
                      Left _ -> uncompressed
                      Right bytes -> do
                        decoded <- W.decodeGraphRootBounded (packageLimits schema) remaining schema bytes
                        case bindEither
                          decoded
                          ( \graph -> do
                              used <- W.graphAdmittedWork graph
                              (plans, _) <- Structure.admitPatternsWith (schema >= 10) (schema == 11) graph (remaining - used)
                              Right (attachLinkViews graph plans fragments)
                          ) of
                          Left _ -> uncompressed
                          Right rows -> ioReturn (Right (bytes, rows))
              case encoded of
                Left message -> ioReturn (Left message)
                Right (bytes, rows) -> do
                  digest <- byteArrayDigest bytes
                  ioReturn (Right (Package metadata rows (PackedPackage bytes) digest Nothing))

referenceList graph index = do
  let pair source field = do
        value <- W.lookupGraphNode source field
        case value of
          W.GNode 2 [a, b] -> do
            key <- textAt source a
            digest <- textAt source b
            Right (key, digest)
          _ -> Left "invalid reference pair"
      ordinary = do
        values <-
          Structure.decodeGraphValue
            (Structure.ShapeList (Structure.ShapePair Structure.ShapeText Structure.ShapeText))
            graph
            index
        Structure.expectList (Structure.expectPair Structure.expectText Structure.expectText) values
  rows <- flatList graph index pair ordinary
  ensure (ascending (map fst rows)) "duplicate or unordered open crate reference"
  Right rows

ascending names = case names of
  a : rest@(b : _) -> compareString a b < 0 && ascending rest
  _ -> True

-- The checked map gives each distinct name exactly one slot. Keep it
-- through validation so reference coverage, type and fingerprint all
-- use the same admission, without repeating name lookup in the next pass.
finalBindings :: W.Graph -> Map String (V.Index Declaration) -> Int -> Either String ([(XName, V.Index Declaration)], IntSet)
finalBindings graph slots index = do
  names <- nameList graph index
  aligned <-
    traverseEither
      ( \name -> case M.lookup compareString (X.nameHint name) slots of
          Just i -> Right (name, i)
          Nothing -> Left "open crate binding reference out of scope"
      )
      names
  let used = IS.fromList (map (compose V.toInt snd) aligned)
  ensure (IS.size used == length aligned) "duplicate open crate binding reference"
  Right (aligned, used)
