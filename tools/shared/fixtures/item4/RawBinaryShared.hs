-- mlf:syntax shared-haskell-v1
{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes,
             KindSignatures, FlexibleContexts, FlexibleInstances,
             MultiParamTypeClasses, OverloadedStrings, TupleSections #-}
module Main where {
  import MLF.Primitive;
  import Bootstrap.Types;
  import qualified Bootstrap.Bitstream as W;
  import qualified Bootstrap.ArtifactReader as Reader;
  import qualified Bootstrap.ArtifactTypes as Types;
  import qualified Bootstrap.ArtifactDeclarations as D;
  import qualified Bootstrap.Module as M;
  import qualified Bootstrap.SourceEquality as E;
  import qualified Bootstrap.ArtifactStructure as A;
  import qualified Bootstrap.ArtifactStorage as Storage;
  import qualified Bootstrap.Separate as Separate;
  import qualified Bootstrap.CrateArtifact as Crate;
  import qualified Bootstrap.OpenFragment as Open;
  import qualified Bootstrap.Std as Std;
  import qualified Bootstrap.X.Pretty as Pretty;
  require :: String -> Bool -> IO ();
  require label okay = if okay then return () else panic label;
  fill :: ByteArray -> Int -> IO ();
  fill bytes index = if index == 256 then return () else do {
    writeByteArray bytes index index; fill bytes (index + 1)
  };
  equalBytes :: ByteArray -> Int -> Int -> IO Bool;
  equalBytes bytes count index = if index == count then return True else do {
    value <- readByteArray bytes index;
    if value == index then equalBytes bytes count (index + 1) else return False
  };
  okayRead :: String -> Int -> Int -> IO ();
  okayRead path limit count = do {
    (message, bytes) <- readByteFileOrError path limit;
    size <- lengthByteArray bytes;
    exact <- if size == count then equalBytes bytes count 0 else return False;
    require "raw successful read preserves exact bytes" (message == "" && exact)
  };
  badRead :: String -> Int -> String -> IO ();
  badRead path limit expected = do {
    (message, bytes) <- readByteFileOrError path limit;
    size <- lengthByteArray bytes;
    require "raw failure returns diagnostic and no partial bytes" (message == expected && size == 0)
  };
  writeOkay :: String -> ByteArray -> IO ();
  writeOkay path bytes = do {
    message <- writeByteFileOrError path bytes;
    require "raw successful write" (message == "")
  };
  fillPattern :: ByteArray -> Int -> Int -> IO ();
  fillPattern bytes count index = if index == count then return () else do {
    writeByteArray bytes index (remInt index 256); fillPattern bytes count (index + 1)
  };
  digestBoundaries :: String -> [Int] -> IO ();
  digestBoundaries root sizes = case sizes of {
    [] -> return ();
    size : rest -> do {
      bytes <- newByteArray size 0;
      fillPattern bytes size 0;
      let { name = "sha-" ++ showInt size ++ ".bin" };
      writeOkay (root ++ "/" ++ name) bytes;
      fingerprint <- byteArrayDigest bytes;
      putStrLn ("DIGEST " ++ name ++ " " ++ fingerprint);
      digestBoundaries root rest
    }
  };
  printBlocks :: [Reader.Block] -> IO ();
  printBlocks blocks = case blocks of {
    [] -> return ();
    Reader.Block key offset size digest : rest -> do {
      keyHash <- byteArrayFromString key >>= byteArrayDigest;
      putStrLn ("BLOCK " ++ keyHash ++ " " ++ showInt offset ++ " " ++ showInt size ++ " " ++ digest);
      printBlocks rest
    }
  };
  number :: IO Int;
  number = do { line <- getLine; return (readInt line) };
  tryReader :: forall a. IO a -> IO (Either String a);
  tryReader action = catchIOError
    (do { value <- action; return (Right value) })
    (\err -> return (Left (textFromChars (ioeGetErrorString err))));
  -- Use the full snapshot as the oracle for the streaming pin and first
  -- diagnostic. Both use the tighter of the file and package byte limits.
  checkPin kind limits budget path = do {
    full <- tryReader (Reader.readImage kind limits budget path);
    streamed <- tryReader (Reader.readPinned kind limits budget path);
    case (full, streamed) of {
      (Left expected, Left actual) -> require "pinned image error" (expected == actual);
      (Right (image, _), Right (size, _, pin)) -> do {
        count <- lengthByteArray image;
        digest <- byteArrayDigest image;
        require "pinned image bytes" (size == count && pin == digest)
      };
      _ -> panic "pinned image disagrees with snapshot"
    }
  };
  -- Only requests cross stdin. The independent oracle checks the transcript.
  envelopes :: String -> IO ();
  envelopes root = do {
    name <- getLine;
    if name == "end" then return () else do {
      role <- number; width <- number; budget <- number;
      bytes <- number; symbols <- number; single <- number; total <- number;
      nodes <- number; edges <- number; depth <- number; work <- number;
      let { kind = if role == 1 then Reader.ObjectFile else Reader.InterfaceFile;
            limits = W.Limits bytes symbols single total nodes edges depth work };
      let { path = root ++ "/" ++ name };
      checkPin kind limits budget path;
      parsed <- Reader.readDirectory kind limits budget width path;
      case parsed of {
        Left message -> putStrLn (name ++ " error " ++ message);
        Right blocks -> do { putStrLn (name ++ " ok"); printBlocks blocks }
      };
      envelopes root
    }
  };
  rawMain :: IO ();
  rawMain = do {
    root <- getLine;
    sink <- getLine;
    inputs <- getLine;
    envelopes inputs;
    (block, _) <- Types.encode typeBudget typeRoots >>= right;
    writeOkay (root ++ "/closed.types") block;
    (dc, _) <- D.encode typeBudget declarations >>= right;
    writeOkay (root ++ "/decls.bin") dc;
    let { allPath = root ++ "/allbytes.bin" };
    let { emptyPath = root ++ "/empty.bin" };
    empty <- newByteArray 0 0;
    bytes <- newByteArray 256 0;
    fill bytes 0;
    writeOkay emptyPath empty;
    writeOkay allPath bytes;
    okayRead emptyPath 0 0;
    okayRead allPath 256 256;
    okayRead allPath 257 256;
    badRead allPath 0 "byte file exceeds limit";
    badRead allPath 255 "byte file exceeds limit";
    badRead (root ++ "/missing") 256 "IO error: byte file read failed";
    badRead allPath (-1) "invalid byte file limit";
    badRead allPath 9223372036854775807 "invalid byte file limit";
    badRead (allPath ++ stringFromCode 0 ++ "suffix") (-1) "file path contains NUL";
    invalid <- writeByteFileOrError (root ++ "/nul-created" ++ stringFromCode 0 ++ "suffix") bytes;
    require "raw NUL write rejected" (invalid == "file path contains NUL");
    parent <- writeByteFileOrError (root ++ "/missing-parent/file") bytes;
    require "raw missing parent write rejected" (parent == "IO error: byte file write failed");
    failed <- writeByteFileOrError root bytes;
    require "raw directory write rejected" (failed == "IO error: byte file write failed");
    digest0 <- byteArrayDigest empty;
    digest1 <- byteArrayDigest bytes;
    writeByteArray bytes 0 255;
    digest2 <- byteArrayDigest bytes;
    writeOkay (root ++ "/changed.bin") bytes;
    require "raw snapshot digest distinguishes mutation" (digest1 /= digest2);
    writeOkay allPath empty;
    retained <- byteArrayDigest bytes;
    require "raw digest does not reopen pathname" (retained == digest2);
    writeByteArray bytes 0 0;
    writeOkay allPath bytes;
    putStrLn ("DIGEST empty.bin " ++ digest0);
    putStrLn ("DIGEST allbytes.bin " ++ digest1);
    putStrLn ("DIGEST changed.bin " ++ digest2);
    digestBoundaries root [1,55,56,63,64,65,127,128,129,4095,4096,4097];
    short <- newByteArray 8192 255;
    failure <- writeByteFileOrError sink short;
    require "raw partial/close failure is not success" (failure == "IO error: byte file write failed");
    let { roots = [W.VInt (-9223372036854775808), W.VInt 9223372036854775807,
                 W.VBits (-9223372036854775808), W.VBits 9221120237041090561,
                 W.VText ("α😀" ++ stringFromCode 0),
                 W.VNode 31 [W.VInt (-7), W.VText "hint"],
                 W.VNode 31 [W.VInt (-7), W.VText "hint"]] };
    encoded <- W.encode W.defaultLimits 7 roots;
    case encoded of {
      Left message -> panic message;
      Right blob -> do {
        writeOkay (root ++ "/shared-wire.bin") blob;
        decoded <- W.decode W.defaultLimits 7 blob;
        case decoded of {
          Left message -> panic message;
          Right values -> do {
            reencoded <- W.encode W.defaultLimits 7 values;
            case reencoded of {
              Left message -> panic message;
              Right blob2 -> do {
                first <- byteArrayDigest blob; second <- byteArrayDigest blob2;
                require "native wire deterministic bytes" (first == second)
              }
            }
          }
        }
      }
    };
    putStrLn "PASS shared-raw-binary"
  };

  right :: forall a. Either String a -> IO a;
  right value = case value of { Left message -> panic message; Right result -> return result };
  typeBudget :: Types.Budget;
  typeBudget = Std.either panic (\b -> b) (Types.start W.defaultLimits 268435456);
  typeRoots :: [XType];
  typeRoots =
    let { a = XTyVar (-9223372036854775808); b = XTyVar 9223372036854775807;
          x = XTyVar (-7); leaf = XCon "Tree" [] } in
    [XForall a (XBotKind (KArrow Star Star))
      (XForall b XBot (XArrow (XApply (XVar a) (XVar b))
        (XCon ("P" ++ stringFromCode 0 ++ "δ😀") [XVar b, leaf]))),
     leaf, XForall x XBot (XForall x (XVar x) (XVar x))];
  sameTypes :: [XType] -> [XType] -> Bool;
  sameTypes = Std.eqList A.sameEncodedXType;
  expectType :: forall a. String -> Either String a -> IO ();
  expectType reason result = case result of {
    Left message -> require ("unexpected type error: " ++ message) (message == reason);
    Right _ -> require ("missing type error: " ++ reason) (reason == "")
  };
  -- Each block uses 45 bytes, one 32-byte name, two nodes, four edges,
  -- 66 expanded visits/bytes and 113 package units. The slot resets.
  twice :: [XType] -> W.Limits -> Int -> String -> IO ();
  twice roots limits package reason = do {
    initial <- right (Types.start limits package);
    (bytes, w) <- Types.encode initial roots >>= right;
    (decoded, r) <- Types.decode initial bytes >>= right;
    require "first type block" (sameTypes roots decoded);
    Types.encode w roots >>= expectType reason;
    Types.decode r bytes >>= expectType reason
  };
  roundTypes :: [XType] -> IO ();
  roundTypes roots = do {
    (bytes, _) <- Types.encode typeBudget roots >>= right;
    (restored, _) <- Types.decode typeBudget bytes >>= right;
    (again, _) <- Types.encode typeBudget restored >>= right;
    first <- byteArrayDigest bytes; second <- byteArrayDigest again;
    require "exact type block" (first == second)
  };
  badTypes :: IO ();
  badTypes = do {
    path <- getLine;
    if path == "end" then return () else do {
      bytes <- Storage.readRaw path >>= right;
      parsed <- Types.decode typeBudget bytes;
      case parsed of {
        Left message -> putStrLn message;
        Right _ -> panic "bad type accepted"
      };
      badTypes
    }
  };
  checkTypes :: IO ();
  checkTypes = do {
    seq (Types.encode typeBudget (XBot : panic "forced type roots before IO")) (ioReturn ());
    peer <- getLine;
    input <- Storage.readRaw peer >>= right;
    (decoded, _) <- Types.decode typeBudget input >>= right;
    require "peer closed type identities" (sameTypes typeRoots decoded);
    badTypes;
    let { c = XCon "0123456789abcdef0123456789abcdef" [];
          two = twice [c, c]; exact = W.Limits 90 2 32 64 4 8 1 132;
          i = XTyVar 8; deep = Std.foldlStrict (\acc _ -> XArrow acc XBot)
            XBot (Std.replicate 16383 ()) };
    -- Compare first errors across engines at the same entry point.
    both <- right (Types.start (W.Limits 90 2 32 64 2 8 1 132) 226);
    (arrow, _) <- Types.encode typeBudget [XArrow XBot XBot] >>= right;
    Types.encode both [XArrow XBot XBot] >>= expectType "type depth";
    Types.decode both arrow >>= expectType "type nodes";
    small <- right (Types.start (W.Limits 89 1 32 64 4 8 1 132) 226);
    (block, w) <- Types.encode small [c,c] >>= right;
    (_, r) <- Types.decode small block >>= right;
    Types.encode w [c,c] >>= expectType "type symbols";
    Types.decode r block >>= expectType "type bytes";
    two exact 226 "";
    two exact 225 "type package work";
    two (W.Limits 89 2 32 64 4 8 1 132) 226 "type bytes";
    two (W.Limits 90 1 32 64 4 8 1 132) 226 "type symbols";
    two (W.Limits 90 2 32 63 4 8 1 132) 226 "type total symbol bytes";
    two (W.Limits 90 2 32 64 3 8 1 132) 226 "type nodes";
    two (W.Limits 90 2 32 64 4 7 1 132) 226 "type edges";
    two (W.Limits 90 2 32 64 4 8 1 131) 226 "type work";
    narrow <- right (Types.start (W.Limits 90 2 31 64 4 8 1 132) 226);
    (one, _) <- Types.encode typeBudget [c] >>= right;
    Types.encode narrow [c] >>= expectType "type symbol bytes";
    Types.decode narrow one >>= expectType "type symbol bytes";
    expectType "invalid type limits" (Types.start W.defaultLimits 268435457);
    expectType "invalid type limits" (Types.start (W.Limits 90 2 32 64 4 8 16385 132) 226);
    Types.encode typeBudget [XForall i (XVar i) XBot] >>= expectType "free type variable";
    Types.encode typeBudget [XForall i XBot (XVar i), XVar i] >>= expectType "free type variable";
    Types.encode typeBudget [XArrow deep XBot] >>= expectType "type depth";
    roundTypes [];
    -- End a four-byte scalar exactly at each symbol boundary, before the next tag.
    let { symbol n = XCon (concatStringList (Std.replicate (n - 4) "Q") ++ "😀") [] };
    roundTypes [symbol 4095, symbol 4096, symbol 4097, XBot];
    roundTypes [XCon (concatStringList (Std.replicate 4095 "Q") ++ "😀") [], XBot];
    roundTypes [deep, XCon "Wide" (Std.replicate 8192 XBot)]
  };
  declarations :: D.Declarations;
  declarations =
    let { a = STVar "a"; z = STVar "z"; params = [("a", Star)];
          predicate = SPredicate "P" [a,SBottom];
          rightSide = STypeApp (SCon "D" [SBottom,z]) a;
          method = SForall Flexible "a" (SBottomKind Star)
            (SForall Rigid "z" SBottom (SQualified [predicate] (SArrow a rightSide)));
          field = Quantified "z" (KArrow Star Star) (Function (Parameter "a")
            (Application (Applied "D" [Parameter "z",Parameter "a"]) (Parameter "z")));
          fix role f = (M.Entity "Ω" "m" role, f);
          entries = [fix M.Value (InfixLeft 0),fix M.Datatype (InfixRight 9),
            fix M.Class (InfixNone 3),fix (M.Constructor "D") (InfixLeft 1),
            fix (M.Method "C") (InfixLeft 2),fix M.BuiltinType (InfixLeft 3),
            fix (M.Primitive PAddInt) (InfixLeft 4),fix (M.Boolean True) (InfixLeft 5),
            fix M.ManagedConstraint (InfixLeft 6),fix M.TypeSynonym (InfixLeft 7),
            fix (M.FieldSelector "D") (InfixLeft 8)];
          meta = M.FrontendMetadata entries [TypeSynonymDecl "T" params (SCon "D" [a])]
            [("D","Mk","w")] [("D","Mk",["n","m"])] [("C","m","n")]
            [("Mk",[True,False],"w")] [("C",[([],[0])])] } in
      D.Declarations [DataDecl "D" ["a"] [ConstructorDecl "Mk" [field]]]
        [SClassDecl "C" params [predicate] [("m",method)]]
        [D.InstanceHead "inst" params [predicate] "C" [SCon "D" [a]] ["m","n"]]
        [DataDeclK "D" params [ConstructorDecl "Mk" [Applied "D" []]]] meta;
  sameHead (D.InstanceHead a b c d e f) (D.InstanceHead g h i j k l) =
    a == g && Std.eqList (Std.eqPair eqString Std.eqKind) b h &&
    Std.eqList E.eqSPredicate c i && d == j && Std.eqList E.eqSType e k && Std.eqList eqString f l;
  sameDecls (D.Declarations a b c d e) (D.Declarations f g h i j) =
    Std.eqList E.eqDataDecl a f && Std.eqList E.eqSClassDecl b g && Std.eqList sameHead c h &&
      Std.eqList E.eqDataDecl d i && Crate.eqFrontendMetadata e j;
  badDecls :: IO ();
  badDecls = do {
    path <- getLine;
    if path == "end" then return () else do {
      bytes <- Storage.readRaw path >>= right;
      result <- D.decode typeBudget bytes;
      case result of { Left message -> putStrLn message; Right _ -> panic "bad declarations accepted" };
      badDecls
    }
  };
  -- TY costs 45 bytes + 66 work + 2 roots. DC v2 costs 51 bytes + 49 work
  -- + 1 root. Its 17 words and one fresh name consume 18 more edges.
  mixed :: W.Limits -> Int -> String -> IO ();
  mixed limits package reason = do {
    let { n = "0123456789abcdef0123456789abcdef"; c = XCon n [];
          dc = D.Declarations [DataDecl n [] []] [] [] [] M.emptyFrontendMetadata };
    initial <- right (Types.start limits package);
    (first, w) <- Types.encode initial [c,c] >>= right;
    (_, r) <- Types.decode initial first >>= right;
    (second, _) <- D.encode typeBudget dc >>= right;
    D.encode w dc >>= expectType reason;
    D.decode r second >>= expectType reason
  };
  roundDecls :: D.Declarations -> IO ();
  roundDecls value = do {
    (bytes, _) <- D.encode typeBudget value >>= right;
    (restored, _) <- D.decode typeBudget bytes >>= right;
    (again, _) <- D.encode typeBudget restored >>= right;
    first <- byteArrayDigest bytes; second <- byteArrayDigest again;
    require "exact declaration block" (first == second)
  };
  checkDeclarations :: IO ();
  checkDeclarations = do {
    peer <- getLine;
    input <- Storage.readRaw peer >>= right;
    (decoded, _) <- D.decode typeBudget input >>= right;
    require "declaration fields and order" (sameDecls declarations decoded);
    (written, _) <- D.encode typeBudget declarations >>= right;
    expected <- byteArrayDigest input; actual <- byteArrayDigest written;
    require "exact DC v2 writer bytes" (actual == expected);
    badDecls;
    let { exact = W.Limits 96 2 32 64 19 22 1 115;
          example k fs = D.Declarations [DataDeclK "T" [("a",k)] [ConstructorDecl "C" fs]]
            [] [] [] M.emptyFrontendMetadata;
          deep = Std.foldlStrict (\k _ -> KArrow k Star) Star (Std.replicate 16383 ()) };
    mixed exact 214 "";
    mixed exact 213 "type package work";
    mixed (W.Limits 95 2 32 64 19 22 1 115) 214 "type bytes";
    mixed (W.Limits 96 1 32 64 19 22 1 115) 214 "type symbols";
    mixed (W.Limits 96 2 32 63 19 22 1 115) 214 "type total symbol bytes";
    mixed (W.Limits 96 2 32 64 18 22 1 115) 214 "type nodes";
    mixed (W.Limits 96 2 32 64 19 21 1 115) 214 "type edges";
    mixed (W.Limits 96 2 32 64 19 22 1 114) 214 "type work";
    narrow <- right (Types.start (W.Limits 96 2 31 64 19 22 1 115) 214);
    let { roots = Std.replicate 2 (XCon "0123456789abcdef0123456789abcdef" []) };
    (one, _) <- Types.encode typeBudget roots >>= right;
    Types.encode narrow roots >>= expectType "type symbol bytes";
    Types.decode narrow one >>= expectType "type symbol bytes";
    expectType "invalid type limits" (Types.start (W.Limits 96 2 32 64 19 22 0 115) 214);
    let { empty = D.Declarations [] [] [] [] M.emptyFrontendMetadata };
    roundDecls empty;
    (encoded, _) <- D.encode typeBudget empty >>= right;
    zeros <- newByteArray 14 0;
    writeByteArray zeros 0 68; writeByteArray zeros 1 67; writeByteArray zeros 2 2;
    wanted <- byteArrayDigest zeros; got <- byteArrayDigest encoded;
    require "empty DC v2 has eleven lists" (wanted == got);
    roundDecls (example deep [Applied "T" (Std.replicate 8192 (Parameter "a"))]);
    roundDecls (example Star (Std.replicate 8192 (Parameter "a")));
    D.encode typeBudget (example (KArrow deep Star) []) >>= expectType "declaration depth";
    D.encode typeBudget (D.Declarations [] [] [] []
      (M.FrontendMetadata [(M.Entity "M" "x" M.Value,InfixRight 10)] [] [] [] [] [] []))
      >>= expectType "declaration fixity"
  };
  binaryGraph :: Int -> String -> IO W.Graph;
  binaryGraph schema path = Storage.read schema path >>= right;
  oneRoot :: W.Graph -> Int;
  oneRoot graph = case W.graphRoots graph of {
    [root] -> root; _ -> panic "exactly one typed root required"
  };
  rawUnit :: XTerm -> Separate.UnitObject;
  rawUnit term = Separate.UnitObject
    (Separate.UnitInterface "NativeAdmission" [] [] [] [] [] []
      (Separate.fingerprint (Pretty.prettyTerm term))) term;
  typedMain :: String -> IO ();
  typedMain root = do {
    -- A shallow graph with many distinct children must fit a native thread stack.
    let { fields = Std.map showInt (Std.range 0 8191);
          wide = root ++ "/typed-wide.bin" };
    Storage.write 7 wide [W.VNode 1 (Std.map W.VText fields)] >>= right;
    wideGraph <- binaryGraph 7 wide;
    decoded <- right (A.fromGraphTextList wideGraph (oneRoot wideGraph));
    require "wide typed list preserves every field in order" (Std.eqList eqString fields decoded);
    let { raw = rawUnit (XIntTerm 41) };
    Storage.write 7 (root ++ "/typed-raw.bin")
      [A.toKind (KArrow Star Star), A.toRawUnitObject raw] >>= right;
    graph <- binaryGraph 7 (root ++ "/typed-raw.bin");
    case W.graphRoots graph of {
      [kindID, rawID] -> do {
        kind <- right (A.fromGraphKind graph kindID);
        require "native typed Kind graph" (case kind of { KArrow Star Star -> True; _ -> False });
        restored <- right (A.fromGraphRawUnitObject graph rawID);
        require "typed decoder exposes raw syntax only" (case restored of {
          Separate.UnitObject _ (XIntTerm 41) -> True; _ -> False });
        checked <- right (Storage.checkUnit restored);
        require "production admission establishes evidence" (case checked of {
          Separate.CheckedUnitObject _ _ -> True; _ -> False })
      };
      _ -> panic "native typed graph root inventory"
    };
    let { malformed = rawUnit (XVarTerm (XName (-1) "x")) };
    Storage.write 7 (root ++ "/typed-bad.bin") [A.toRawUnitObject malformed] >>= right;
    badGraph <- binaryGraph 7 (root ++ "/typed-bad.bin");
    badRaw <- right (A.fromGraphRawUnitObject badGraph (oneRoot badGraph));
    case Storage.checkUnit badRaw of {
      Left message -> require "native exact production syntax refusal"
        (message == "binary artifact syntax admission: invalid term identity or hint");
      Right _ -> panic "native accepted invalid identity"
    };
    let { declarations = [DataDecl "NativeToken" [] [ConstructorDecl "NativeToken" []]] };
    right (Storage.admit [Storage.AdmitData True declarations]);
    Storage.write 1 (root ++ "/typed-context.bin") [A.toDataContext declarations] >>= right;
    contextGraph <- binaryGraph 1 (root ++ "/typed-context.bin");
    context <- right (A.fromGraphDataContext contextGraph (oneRoot contextGraph));
    require "native schema1 declarations retained" (case context of {
      [DataDecl name [] [ConstructorDecl constructor []]] ->
        name == "NativeToken" && constructor == "NativeToken";
      _ -> False
    });
    let {
      empty = W.VNode 1 [];
      names = W.VNode 1 [A.toXName (XName 9 "typed-batch")];
      emptyPair = W.VNode 2 [empty, empty];
      mixedPair = W.VNode 2 [names, names]
    };
    batchBytes <- W.encode W.defaultLimits 7
      [emptyPair, mixedPair, A.toXTerm (XIntTerm 41), A.toXTerm (XIntTerm 42)] >>= right;
    batchGraph <- W.decodeGraph W.defaultLimits 7 batchBytes >>= right;
    case W.graphRoots batchGraph of {
      [emptyID, mixedID, firstID, secondID] -> do {
        emptyBatch <- right (A.decodeGraphMany A.ShapeXTerm batchGraph []);
        require "typed batch accepts no roots" (Std.null emptyBatch);
        emptyResult <- right (A.decodeGraphMany
          (A.ShapePair (A.ShapeList A.ShapeText) (A.ShapeList A.ShapeXName))
          batchGraph [emptyID]);
        require "batch shared empty list retains recursive shape" (case emptyResult of {
          [A.DecodedPair (A.DecodedList []) (A.DecodedList [])] -> True; _ -> False
        });
        case A.decodeGraphMany
          (A.ShapePair (A.ShapeList A.ShapeXName) (A.ShapeList A.ShapeText))
          batchGraph [mixedID] of {
          Left _ -> return ();
          Right _ -> panic "batch reused one node under an incompatible recursive shape"
        };
        ordered <- right (A.decodeGraphMany A.ShapeXTerm batchGraph
          [firstID, secondID, firstID]);
        require "batch retains root order and repetitions" (case ordered of {
          [A.DecodedXTerm (XIntTerm 41), A.DecodedXTerm (XIntTerm 42),
           A.DecodedXTerm (XIntTerm 41)] -> True;
          _ -> False
        });
        otherBytes <- W.encode W.defaultLimits 7
          [emptyPair, mixedPair, A.toXTerm (XIntTerm 43), A.toXTerm (XIntTerm 44)] >>= right;
        otherGraph <- W.decodeGraph W.defaultLimits 7 otherBytes >>= right;
        case W.graphRoots otherGraph of {
          [_, _, otherID, _] -> do {
            require "cross-graph test reuses the same numeric node ID" (otherID == firstID);
            result <- right (A.decodeGraphMany A.ShapeXTerm otherGraph [otherID]);
            require "batch memo is graph-local" (case result of {
              [A.DecodedXTerm (XIntTerm 43)] -> True; _ -> False
            })
          };
          _ -> panic "cross-graph batch fixture roots"
        }
      };
      _ -> panic "typed batch fixture roots"
    };
    putStrLn "PASS shared-typed-graph-and-admission"
  };
  -- Compare every retained semantic field, not the storage-dependent object SHA.
  -- The task stack preserves deep syntax and IEEE bit patterns exactly.
  data SameSyntaxTask = SameSyntaxValue W.Value W.Value |
    SameSyntaxList [W.Value] [W.Value];
  sameSyntax :: [SameSyntaxTask] -> Bool;
  sameSyntax tasks = case tasks of {
    [] -> True;
    task : rest -> case task of {
      SameSyntaxList left right -> case left of {
        [] -> case right of { [] -> sameSyntax rest; _ -> False };
        a : more -> case right of {
          b : following -> sameSyntax
            (SameSyntaxValue a b : SameSyntaxList more following : rest);
          _ -> False
        }
      };
      SameSyntaxValue left right -> case left of {
        W.VInt a -> case right of { W.VInt b -> a == b && sameSyntax rest; _ -> False };
        W.VBits a -> case right of { W.VBits b -> a == b && sameSyntax rest; _ -> False };
        W.VText a -> case right of { W.VText b -> a == b && sameSyntax rest; _ -> False };
        W.VNode tag fields -> case right of {
          W.VNode other more -> tag == other &&
            sameSyntax (SameSyntaxList fields more : rest);
          _ -> False
        }
      }
    }
  };
  fragmentSyntax (name, fragment) = W.VNode 433
    [A.toText name, A.toText (Open.fingerprint fragment),
     A.toList Open.declarationValue (Open.declarations (Open.context fragment)),
     A.toList (A.toPair A.toXName (Std.compose A.toXType Separate.normalType))
       (Open.parameters fragment),
     A.toXTerm (Open.body fragment),
     A.toList (A.toPair A.toXName (Std.compose A.toXType Separate.normalType))
       (Open.bindings fragment),
     A.toList A.toXName (Open.usedParameters fragment)];
  sameFragments left right = sameSyntax
    [SameSyntaxList (Std.map fragmentSyntax left) (Std.map fragmentSyntax right)];
  sameOpenMeaning original package restored reread =
    Crate.encodeInterface (Crate.withObjectFingerprint original "open-object") ==
      Crate.encodeInterface (Crate.withObjectFingerprint restored "open-object") &&
    Open.packageMetadata package == Open.packageMetadata reread &&
    sameFragments (Open.packageFragments package) (Open.packageFragments reread);
  -- A scalar projection is a codec oracle, not an admitted disk input.
  scalarMain :: String -> String -> IO ();
  scalarMain input output = do {
    iface <- Crate.readInterface (input ++ ".mlfci") >>= right;
    object <- Crate.readObject (input ++ ".mlfco") iface >>= right;
    projected <- right (Crate.decodeInterface (Crate.encodeInterface iface));
    rebuilt <- right (Crate.decodeObject projected (Crate.encodeObject object));
    require "canonical scalar projection"
      (Crate.encodeInterface projected == Crate.encodeInterface iface &&
       Crate.encodeObject rebuilt == Crate.encodeObject object);
    -- These pure codec witnesses are not crate files. Python compares both
    -- against the separate Session seed, including the complete metadata.
    metaWitness <- byteArrayFromString (Crate.encodeInterface projected);
    bodyWitness <- byteArrayFromString (Crate.encodeObject rebuilt);
    writeOkay (output ++ ".interface.scalar") metaWitness;
    writeOkay (output ++ ".object.scalar") bodyWitness;
    Crate.writeObjectEither output rebuilt >>= right;
    reread <- Crate.readInterface (output ++ ".mlfci") >>= right;
    restored <- Crate.readObject (output ++ ".mlfco") reread >>= right;
    require "public re-emission preserves scalar projection"
      (Crate.encodeInterface iface == Crate.encodeInterface reread &&
       Crate.encodeObject object == Crate.encodeObject restored);
    putStrLn "PASS shared-public-binary-pair"
  };
  retiredMain :: String -> Bool -> IO ();
  retiredMain input textMetadata = do {
    loaded <- Crate.readInterface (input ++ ".mlfci");
    result <- case loaded of {
      Left message -> return (Left message);
      Right iface -> Crate.readObject (input ++ ".mlfco") iface
    };
    let { suffix = if textMetadata then ".mlfci" else ".mlfco" };
    case result of {
      Left message -> require "retired transport at expected reader"
        (message == input ++ suffix ++ ": binary magic mismatch");
      Right _ -> panic "retired text pair was admitted"
    };
    putStrLn "PASS shared-text-reject"
  };
  formalMain :: String -> String -> IO ();
  formalMain input output = do {
    iface <- Crate.readInterface (input ++ ".mlfci") >>= right;
    object <- Crate.readObject (input ++ ".mlfco") iface >>= right;
    Crate.writeObjectEither output object >>= right;
    reread <- Crate.readInterface (output ++ ".mlfci") >>= right;
    rebuilt <- Crate.readObject (output ++ ".mlfco") reread >>= right;
    require "public interface semantic identity" (Crate.encodeInterface iface == Crate.encodeInterface reread);
    require "public object semantic identity" (Crate.encodeObject object == Crate.encodeObject rebuilt);
    case object of {
      Crate.OpenCrateObject original package -> do {
        imported <- Crate.loadInterfaces (Std.map Crate.dependencyPath (Crate.crateDependencies original)) >>= right;
        audited <- right (Std.traverseEither (\(name, fragment) ->
          Std.mapEither (name,) (Open.audit fragment)) (Open.packageFragments package));
        require "retained checker preserves complete fragment semantics"
          (sameFragments (Open.packageFragments package) audited);
        case rebuilt of {
          Crate.OpenCrateObject _ transferred -> do {
            exact <- Storage.sameBytes (Open.packageBytes package) (Open.packageBytes transferred);
            require "open public transfer preserves original object bytes" exact
          };
          _ -> panic "open public transfer changed family"
        };
        checked <- Crate.makeOpenObject original (Std.map Std.snd imported) audited >>= right;
        Crate.writeObjectEither (output ++ "-audited") checked >>= right;
        checkedInterface <- Crate.readInterface (output ++ "-audited.mlfci") >>= right;
        checkedObject <- Crate.readObject (output ++ "-audited.mlfco") checkedInterface >>= right;
        case checkedObject of {
          Crate.OpenCrateObject restored rereadPackage -> do {
            oldSchema <- readByteArray (Open.packageBytes package) 16;
            newSchema <- readByteArray (Open.packageBytes rereadPackage) 16;
            require "fixture audit reselects uncompressed schema 8"
              ((oldSchema == 8 || oldSchema == 9) && newSchema == 8);
            require "retained checked rebuild preserves complete open semantics"
              (sameOpenMeaning original package restored rereadPackage);
            if oldSchema == 8 then do {
              exactObject <- Storage.sameBytes
                (Open.packageBytes package) (Open.packageBytes rereadPackage);
              originalMetadata <- Storage.readRaw (input ++ ".mlfci") >>= right;
              auditedMetadata <- Storage.readRaw (output ++ "-audited.mlfci") >>= right;
              exactMetadata <- Storage.sameBytes originalMetadata auditedMetadata;
              require "schema 8 retained audit rebuild exact pair bytes"
                (exactObject && exactMetadata)
            } else return ()
          };
          _ -> panic "retained audit rebuild changed open family"
        }
      };
      _ -> return ()
    };
    putStrLn "PASS shared-public-binary-pair"
  };
  rejectMain :: String -> String -> Bool -> IO ();
  rejectMain input expected auditing = do {
    iface <- Crate.readInterface (input ++ ".mlfci") >>= right;
    result <- Crate.readObject (input ++ ".mlfco") iface;
    let { observed = case result of {
      Left message -> if auditing then panic "audit negative failed ordinary admission" else Left message;
      Right object -> if auditing then case object of {
        Crate.OpenCrateObject _ package ->
          Std.mapLeft (\message -> input ++ ".mlfco: " ++ message)
            (Std.mapEither (\_ -> ()) (Std.traverseEither
              (\entry -> Open.audit (Std.snd entry)) (Open.packageFragments package)));
        _ -> Left "audit negative requires an open object"
      } else Right ()
    } };
    case observed of {
      Left message -> require "exact open rejection, no fallback"
        (message == input ++ ".mlfco: " ++ expected);
      Right _ -> panic "invalid open object accepted"
    };
    putStrLn "PASS shared-public-reject"
  };
  main :: IO ();
  main = do {
    mode <- getLine;
    if mode == "raw" then rawMain else if mode == "typed" then do {
      root <- getLine; checkTypes; checkDeclarations; typedMain root
    } else if mode == "scalar" then do {
      input <- getLine; output <- getLine; scalarMain input output
    } else if mode == "retired-interface" then do {
      input <- getLine; retiredMain input True
    } else if mode == "retired-object" then do {
      input <- getLine; retiredMain input False
    } else if mode == "formal" then do {
      input <- getLine; output <- getLine; formalMain input output
    } else if mode == "reject" then do {
      input <- getLine; expected <- getLine; rejectMain input expected False
    } else if mode == "audit-reject" then do {
      input <- getLine; expected <- getLine; rejectMain input expected True
    } else panic "unknown shared binary fixture mode"
  }
}
