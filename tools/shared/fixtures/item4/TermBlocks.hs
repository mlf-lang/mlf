-- mlf:syntax shared-haskell-v1
{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes,
             KindSignatures, FlexibleContexts, FlexibleInstances,
             MultiParamTypeClasses, OverloadedStrings #-}
module Main where {
  import MLF.Primitive;
  import Bootstrap.Types;
  import qualified Bootstrap.Bitstream as W;
  import qualified Bootstrap.ArtifactTypes as T;
  import qualified Bootstrap.ArtifactDeclarations as D;
  import qualified Bootstrap.ArtifactTerms as XT;
  import qualified Bootstrap.Module as M;
  import qualified Bootstrap.Primitive as P;
  import qualified Bootstrap.Std as S;

  right :: forall a. Either String a -> IO a;
  right result = case result of { Left e -> panic e; Right a -> ioReturn a };
  require :: String -> Bool -> IO ();
  require message ok = if ok then ioReturn () else panic message;
  reject :: forall a. String -> Either String a -> IO ();
  reject reason result = case result of {
    Left e -> require e (eqString e reason); Right _ -> panic reason
  };
  budget = S.either panic S.id (T.start W.defaultLimits 268435456);
  lo :: Int; lo = (-9223372036854775808);
  hi :: Int; hi = 9223372036854775807;
  nanBits :: Int; nanBits = 9221120237041090561;
  label :: String; label = "δ" ++ stringFromCode 0 ++ "😀";

  sample :: XTerm;
  sample =
    let { x = XName (-7) "x"; y = XName hi ""; i = XTyVar 7; j = XTyVar (-9);
          k = KArrow Star Star;
          ty = XForall i (XBotKind k) (XArrow (XVar i) (XApply (XCon "D" [XBot,XVar j]) XBot));
          proof = XThen (XInner (XOuter j (XThen (XHyp i) XElim)))
                    (XThen (XIntroKind i k) (XThen (XBottom (XVar j)) (XThen XRefl (XIntro j))));
          body = XTypeAbs i XBot (XLet x (XIntTerm lo)
                   (XApp (XPrimitive PAddInt [XBot]) (XIntTerm hi)));
          spine = XInstantiationSpine y
            [(label,False,XDoubleTerm (doubleFromBits lo)),("",True,XDoubleTerm (doubleFromBits nanBits)),
             ("x",False,XStringTerm label),("",False,XStringTerm ""),("x",True,body)];
          selected = XProjection [(x,i,Nothing),(y,j,Just i)] (XName (-7) "other");
          dataBody = XWithData [DataDecl "D" [] [ConstructorDecl "C" []]] (XConstructor "C" [XVar j]) }
     in XLetRec [(x,ty,XTypeApp (XVarTerm y) proof),(y,XBot,XAbs x XBot (XBoolTerm True))]
          (XCase selected XBot [XAlternative (XConstructorPattern "C" [Nothing,Just x]) dataBody,
             XAlternative (XDefaultPattern (Just y)) spine]);

  -- Inspect syntax from a peer before any re-encoding. In particular, alpha
  -- equality and numeric floating-point equality would both be too weak.
  values :: XTerm -> Bool;
  values root = case root of {
    XLetRec [(XName a u,XForall (XTyVar i) (XBotKind (KArrow Star Star))
               (XArrow (XVar (XTyVar j)) (XApply (XCon d [XBot,XVar (XTyVar r)]) XBot)),
              XTypeApp (XVarTerm (XName b v)) proof),
             (XName c w,XBot,XAbs (XName f g) XBot (XBoolTerm True))]
      (XCase (XProjection [(XName m n,XTyVar o,Nothing),(XName p q,XTyVar s,Just (XTyVar t))]
              (XName h hint)) XBot
        [XAlternative (XConstructorPattern con [Nothing,Just (XName z zh)])
          (XWithData [DataDecl dd [] [ConstructorDecl cc []]] (XConstructor called [XVar (XTyVar arg)])),
         XAlternative (XDefaultPattern (Just (XName def dh))) spine]) ->
      a == (-7) && u == "x" && i == 7 && j == 7 && d == "D" && r == (-9) &&
      b == hi && v == "" && c == hi && w == "" && f == (-7) && g == "x" &&
      m == (-7) && n == "x" && o == 7 && p == hi && q == "" && s == (-9) && t == 7 &&
      h == (-7) && hint == "other" && con == "C" && z == (-7) && zh == "x" &&
      dd == "D" && cc == "C" && called == "C" && arg == (-9) && def == hi && dh == "" &&
      evidence proof && rows spine;
    _ -> False
  };
  evidence :: XComputation -> Bool;
  evidence proof = case proof of {
    XThen (XInner (XOuter (XTyVar a) (XThen (XHyp (XTyVar b)) XElim)))
      (XThen (XIntroKind (XTyVar c) (KArrow Star Star))
        (XThen (XBottom (XVar (XTyVar d))) (XThen XRefl (XIntro (XTyVar e))))) ->
      a == (-9) && b == 7 && c == 7 && d == (-9) && e == (-9);
    _ -> False
  };
  rows :: XTerm -> Bool;
  rows spine = case spine of {
    XInstantiationSpine (XName h hint)
      [(s,False,XDoubleTerm x),(t,True,XDoubleTerm y),(u,False,XStringTerm p),
       (v,False,XStringTerm q),(w,True,XTypeAbs (XTyVar i) XBot
         (XLet (XName a b) (XIntTerm first) (XApp (XPrimitive PAddInt [XBot]) (XIntTerm second))))] ->
      h == hi && hint == "" && s == label && t == "" && u == "x" && v == "" && w == "x" &&
      doubleToBits x == lo && doubleToBits y == nanBits && p == label && q == "" &&
      i == 7 && a == (-7) && b == "x" && first == lo && second == hi;
    _ -> False
  };

  longName :: String;
  longName = "0123456789abcdef0123456789abcdef";
  exhausted :: T.Budget -> T.Budget -> IO ();
  exhausted w r = do {
    (empty,_) <- T.encode budget [] >>= right;
    T.encode w [] >>= reject "type bytes";
    T.decode r empty >>= reject "type bytes"
  };
  afterDeclarations :: IO ();
  afterDeclarations = do {
    let { c = XCon longName [];
          dc = D.Declarations [DataDecl longName [] []] [] [] [] M.emptyFrontendMetadata };
    initial <- right (T.start (W.Limits 96 2 32 64 19 22 1 115) 214);
    (first,w) <- T.encode initial [c,c] >>= right;
    (_,r) <- T.decode initial first >>= right;
    (second,w2) <- D.encode w dc >>= right;
    (_,r2) <- D.decode r second >>= right;
    exhausted w2 r2
  };
  -- Each block costs 49 bytes, one name, eight words, nine edges,
  -- 40 expanded units and 90 package units including the root.
  twice :: W.Limits -> Int -> String -> IO ();
  twice limits package reason = do {
    let { x = XVarTerm (XName (-7) longName) };
    initial <- right (T.start limits package);
    (bytes,w) <- XT.encode initial x >>= right;
    (_,r) <- XT.decode initial bytes >>= right;
    written <- XT.encode w x;
    readBack <- XT.decode r bytes;
    if reason == "" then do {
      (again,w2) <- right written;
      (_,r2) <- right readBack;
      byteArrayEqual bytes again >>= require "slot reset";
      exhausted w2 r2
    } else do { reject reason written; reject reason readBack }
  };
  roundTrip :: XTerm -> IO ();
  roundTrip root = do {
    (bytes,_) <- XT.encode budget root >>= right;
    (parsed,_) <- XT.decode budget bytes >>= right;
    (again,_) <- XT.encode budget parsed >>= right;
    byteArrayEqual bytes again >>= require "round trip"
  };
  nested :: IO ();
  nested = do {
    let { start d = right (T.start (W.Limits 512 64 32 128 128 256 d 512) 1024);
          decl = DataDeclK "T" [("a",KArrow Star Star),("b",Star)] [];
          root = XApp (XWithData [decl] (XBoolTerm False)) (XBoolTerm True) };
    exact <- start 4;
    under <- start 3;
    (bytes,_) <- XT.encode exact root >>= right;
    _ <- XT.decode exact bytes >>= right;
    XT.encode under root >>= reject "declaration depth";
    XT.decode under bytes >>= reject "term depth"
  };
  primitives :: IO ();
  primitives = do {
    let { entry p = (XName (P.primitiveCode p) "",XBot,XPrimitive p []);
          check (XName i a,_,_) row = case row of {
            (XName j b,XBot,XPrimitive q []) -> i == j && a == b && i == P.primitiveCode q;
            _ -> False
          };
          bs = S.map entry P.allPrimitives };
    (bytes,_) <- XT.encode budget (XLetRec bs (XVarTerm (XName 157 "last"))) >>= right;
    (term,_) <- XT.decode budget bytes >>= right;
    require "primitive and multibyte local slots" (case term of {
      XLetRec rs (XVarTerm (XName i s)) ->
        i == 157 && s == "last" && S.length rs == 158 && S.eqList check bs rs;
      _ -> False
    })
  };
  limits :: IO ();
  limits = do {
    let { exact = W.Limits 98 2 32 64 16 18 1 80;
          depth = S.foldlStrict (\p _ -> XInner p) XElim (S.replicate 16382 ());
          f = XBoolTerm False; x = XName lo "x" };
    afterDeclarations;
    nested;
    primitives;
    twice exact 180 "";
    twice exact 179 "type package work";
    twice (W.Limits 97 2 32 64 16 18 1 80) 180 "type bytes";
    twice (W.Limits 98 1 32 64 16 18 1 80) 180 "type symbols";
    twice (W.Limits 98 2 32 63 16 18 1 80) 180 "type total symbol bytes";
    twice (W.Limits 98 2 32 64 15 18 1 80) 180 "type nodes";
    twice (W.Limits 98 2 32 64 16 17 1 80) 180 "type edges";
    twice (W.Limits 98 2 32 64 16 18 1 79) 180 "type work";
    roundTrip (XTypeApp f depth);
    XT.encode budget (XTypeApp f (XInner depth)) >>= reject "term depth";
    roundTrip (XInstantiationSpine x (S.replicate 8192 ("x",True,XVarTerm x)));
    roundTrip (XProjection (S.replicate 8192 (x,XTyVar 12,Nothing)) x);
    roundTrip (XLetRec [] (XCase f XBot []))
  };
  load :: String -> IO ByteArray;
  load path = do {
    (e,bytes) <- readByteFileOrError path 33554432;
    require e (e == "");
    ioReturn bytes
  };
  checkBad :: IO ();
  checkBad = do {
    path <- getLine;
    if path == "end" then ioReturn () else do {
      bytes <- load path;
      result <- XT.decode budget bytes;
      case result of { Left e -> putStrLn e; Right _ -> panic "accepted bad term" };
      checkBad
    }
  };
  main :: IO ();
  main = do {
    mode <- getLine;
    path <- getLine;
    if mode == "write" then do {
      (bytes,_) <- XT.encode budget sample >>= right;
      e <- writeByteFileOrError path bytes;
      require e (e == "");
      limits;
      putStrLn "PASS writer"
    } else do {
      bytes <- load path;
      (root,_) <- XT.decode budget bytes >>= right;
      require "term fields" (values root);
      checkBad;
      putStrLn "PASS reader"
    }
  }
}
