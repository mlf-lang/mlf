-- This test driver is appended to a private build of CrateSession.
-- Use the real checked compiler and the production P -> Q brackets.
-- The tiny fixture uses one explicit, previously admitted builtin interface.
-- Its input key and report are deliberately local to this executable.
fixtureSnapshot paths compiler = do
  hashes <- mapM fileDigest paths
  Transaction.check (all QueryGraph.validHash hashes) "fixture input digest"
  ioReturn (Separate.pack (compiler : append paths hashes))

-- Probe before either lock. A caller can also retain this pin while
-- other processes replace the slot or change the canonical directory.
fixtureRun command file output directory requested = do
  found <- discoverAuthority
  case found of
    Nothing -> ioReturn (Right "disabled")
    Just store -> do
      Crate.SpecRead initial original <- Crate.readSpec file >>= AP.need
      let paths = file : append (map snd (Crate.specSources initial)) (Crate.specDependencies initial)
          acquire guard action = withOutputLock guard output paths (\prefix ->
            withGraphLock guard directory paths prefix (\q -> ioBind compilerImageDigest (action prefix q)))
          publish guard prefix q compiler = do
            local <- fixtureSnapshot paths compiler
            Crate.SpecRead decoded text <- Crate.readSpec file >>= AP.need
            Transaction.check (eqString text original) "changed fixture specification"
            (spec,sources,interfaces,_) <- Crate.loadDecodedSpec True Artifact.loadInterfaces decoded >>= AP.need
            Transaction.check (length interfaces == 1) "expected explicit builtin"
            updated <- AP.need (Crate.bindSourceEntry spec sources)
            prepared <- AP.need (Crate.prepareFileCrate preparedFileCrate updated interfaces sources)
            let current = do
                  snapshot <- fixtureSnapshot paths compiler
                  ioReturn (eqString local snapshot)
                commit object report graph _ _ = do
                  let identity = specIdentity updated
                      semantic = Artifact.semanticFingerprint (Artifact.objectInterface object)
                      status = Query.reportJSON identity semantic report
                      publication = SealedGeneration local (expected local) "A" object status graph status
                  published <- publishCheckedGeneration guard paths store prefix q current publication
                  ioReturn (mapEither (\pin -> "saved " ++ pin) published)
            checkCrateGroups Artifact.makeOpenObject QueryGraph.beginMemory compiler False updated (Artifact.contractRows interfaces) prepared commit
          expected local = Separate.pack [output,local,"test basis 1"]
          probe guard = do
            compiler <- compilerImageDigest
            key <- fixtureSnapshot paths compiler
            answer <- generationCandidate guard paths store output directory key
            case answer of
              Left message -> ioReturn (Right ("damaged " ++ message))
              Right Nothing -> ioReturn (Right "miss")
              Right (Just (pin,hint,_)) -> do
                Transaction.check (eqString hint "A") "test source hint"
                let wanted = if eqString requested "" then pin else requested
                fixtureCut "candidate"
                acquire guard (readBack guard wanted)
          readBack guard pin prefix q compiler = do
            local <- fixtureSnapshot paths compiler
            result <- verifyGeneration guard paths store prefix q local (expected local) pin
            case result of
              Left message -> ioReturn (Right ("damaged " ++ message))
              Right Nothing -> ioReturn (Right "miss")
              Right (Just (ci,co,row,report)) -> do
                fields <- AP.need (Separate.unpack row)
                actual <- byteArrayDigest ci
                case fields of
                  [name,_,_,path,_,digest,_] ->
                    Transaction.check (eqString name "fixture-a/0.1.0/library" && eqString path (prefix ++ ".mlfci")
                      && eqString digest actual) "wrong receipt"
                  _ -> Transaction.check False "wrong receipt shape"
                fixtureCut "verified"
                ((kept,_),(filled,_)) <- restoreGeneration guard paths store prefix q ci co report
                ioReturn (Right ("hit " ++ pin ++ " " ++ showInt kept ++ " " ++ showInt filled))
          run guard = case command of
            "save" -> acquire guard (publish guard)
            "open" -> probe guard
            _ -> ioReturn (Left "unknown generation operation")
      prepareOutputs Incremental [output] [] run

-- Synthetic schema 6 payloads exercise the two graph budgets. These
-- are not open objects and must never enter the publication driver.
fixtureGraphs folder = do
  let group = Separate.pack ["member"]
      infer = Separate.pack ["InferScc",group]
      evidence = Separate.pack ["Evidence",Separate.pack [group,"0","goal"]]
      encode n = do
        let symbol = W.VText (textFromChars (map (\_ -> 'a') (range 1 8192)))
        W.encode W.indexedTextLimits 6 [W.VNode 425 (map (\_ -> symbol) (range 1 n))] >>= AP.need
      pack keys digest reads pending = do
        let rows = M.fromList compareString (map (\key -> (key,QueryGraph.QueryNode key digest reads (Just digest))) keys)
            memory = QueryGraph.Session QueryGraph.MemoryStore "graph" "" M.empty rows pending
        sample <- byteArrayFromString "sample"
        Image.pack "example" sample sample "row" "groups" memory
      good keys raw = do
        digest <- byteArrayDigest raw
        pack keys digest [] (M.insert compareString digest raw M.empty)
      reject action = do
        answer <- AP.attempt action
        case answer of
          Left _ -> ioReturn ()
          Right _ -> Transaction.check False "invalid graph admitted"
  small <- encode 8191
  large <- encode 8192
  checkSmall <- W.decodeGraph W.defaultLimits 6 small >>= AP.need
  checkLarge <- W.decodeGraph W.indexedTextLimits 6 large >>= AP.need
  work <- AP.need (W.graphAdmittedWork checkSmall)
  indexed <- AP.need (W.graphAdmittedWork checkLarge)
  Transaction.check (work == 67108864 && indexed == 8193) "graph budget boundary"
  _ <- good [infer] large
  _ <- good [evidence] small
  reject (good [evidence] large)
  reject (good [infer,evidence] large)
  digest <- byteArrayDigest small
  let only = M.insert compareString digest small M.empty
      pending = M.insert compareString "unreachable" large only
  shared <- pack [infer,evidence] digest [] only
  withPending <- pack [infer,evidence] digest [] pending
  same <- Storage.sameBytes shared withPending
  Transaction.check same "included unreachable payload"
  Storage.writeRaw (folder ++ "/mixed.image") shared >>= AP.need
  Storage.writeRaw (folder ++ "/mixed.body") small >>= AP.need
  reject (pack [infer] digest [] M.empty)
  reject (pack [infer] digest [] (M.insert compareString digest large M.empty))
  reject (pack [infer] digest [(evidence,digest)] only)
  reject (pack [infer] digest [(infer,digest)] only)
  putStrLn "graph budgets, final nodes and closures"

main :: IO ()
main = do
  command <- getLine
  case command of
    "graphs" -> getLine >>= fixtureGraphs
    "recover" -> do
      output <- getLine
      withOutputLock noOutputs output [] (\_ -> ioReturn (Right "recovered")) >>= AP.need >>= putStrLn
    _ -> do
      file <- getLine
      output <- getLine
      directory <- getLine
      requested <- getLine
      fixtureRun command file output directory requested >>= AP.need >>= putStrLn
