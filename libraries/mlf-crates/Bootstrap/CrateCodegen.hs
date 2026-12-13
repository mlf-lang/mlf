-- mlf:syntax shared-haskell-v1
{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes,
             KindSignatures, FlexibleContexts, FlexibleInstances,
             MultiParamTypeClasses, OverloadedStrings #-}
module Bootstrap.CrateCodegen where {
  import MLF.Primitive;
  import Bootstrap.Types;
  import Bootstrap.Std;
  import qualified Bootstrap.LLVM as LLVM;
  import qualified Bootstrap.X.Checked as Checked;
  import qualified Bootstrap.CrateArtifact as Artifact;
  import qualified Bootstrap.CrateQuery as Query;
  import qualified Bootstrap.Separate as Separate;
  import qualified Bootstrap.Map as M;

  -- The producer checks its own implementation. Foreign factory arguments
  -- and their data layouts need only the authenticated dependency interfaces.
  loadNativeFile :: String -> IO (Either String ((,) ([] ((,) String Artifact.CrateInterface)) Artifact.CrateObject));
  loadNativeFile path = do {
    loaded <- Artifact.loadInterfaces [path];
    case loaded of {
      Left message -> ioReturn (Left message);
      Right rows -> case reverse rows of {
        [] -> ioReturn (Left "no root crate metadata");
        (:) root _ -> do {
          let { headers = map snd rows };
          result <- Artifact.readClosureObject Nothing M.empty headers root;
          ioReturn (mapEither ((,) rows) result)
        }
      }
    }
  };
  -- Both queries start from a checked linked program. The first erases types;
  -- the second observes the existing whole-program optimizer's result. No
  -- function-level optimization facts are replayed across unrelated programs.
  data CodegenResult = CodegenResult ([] String) Bool Bool String String String;
  codeChunks (CodegenResult chunks _ _ _ _ _) = chunks;
  inputReused (CodegenResult _ reused _ _ _ _) = reused;
  optimizedReused (CodegenResult _ _ reused _ _ _) = reused;
  inputDigest (CodegenResult _ _ _ digest _ _) = digest;
  optimizedDigest (CodegenResult _ _ _ _ digest _) = digest;
  compilerDigest (CodegenResult _ _ _ _ _ digest) = digest;
  validDigestFrom :: String -> Int -> Bool;
  validDigestFrom value index =
    if (index == stringLength value)
    then True
    else let {
           code = stringCodeAt value index
         } in
         ((((code >= 48) && (code <= 57)) || ((code >= 97) && (code <= 102))) &&
          validDigestFrom value (index + 1));
  validDigest value = ((stringLength value == 64) && validDigestFrom value 0);
  cacheFields :: String -> String -> String -> [] String;
  cacheFields key codeHash objectId =
    (:) "MLF-CODEGEN-CACHE-1" ((:) key ((:) codeHash ((:) objectId [])));
  encodeCached key codeHash objectId =
    let {
      fields = cacheFields key codeHash objectId
    } in
    Separate.pack (snoc fields (Separate.fingerprint (Separate.pack fields)));
  decodeCached key text =
    do {
      fields <- Separate.unpack text;
      let {
        matchValueShared1 = fields
      } in
      case matchValueShared1 of {
        (:) matchValueShared2 matchValueShared3 ->
          if MLF.Primitive.eqString matchValueShared2 "MLF-CODEGEN-CACHE-1"
          then case matchValueShared3 of {
                 (:) matchValueShared4 matchValueShared5 ->
                   case matchValueShared5 of {
                     (:) matchValueShared6 matchValueShared7 ->
                       case matchValueShared7 of {
                         (:) matchValueShared8 matchValueShared9 ->
                           case matchValueShared9 of {
                             (:) matchValueShared10 matchValueShared11 ->
                               case matchValueShared11 of {
                                 [] ->
                                   let {
                                     savedKey = matchValueShared4
                                   } in
                                   let {
                                     codeHash = matchValueShared6
                                   } in
                                   let {
                                     objectId = matchValueShared8
                                   } in
                                   let {
                                     checksum = matchValueShared10
                                   } in
                                   do {
                                     ensure (eqString key savedKey)
                                       "code generation cache key mismatch";
                                     ensure (validDigest codeHash && validDigest objectId)
                                       "invalid code generation cache digest";
                                     ensure
                                       (eqString checksum
                                          (Separate.fingerprint
                                             (Separate.pack
                                                (cacheFields savedKey codeHash objectId))))
                                       "code generation cache metadata checksum mismatch";
                                     ensure
                                       (eqString text (encodeCached savedKey codeHash objectId))
                                       "noncanonical code generation cache metadata";
                                     Right ((,) codeHash objectId)
                                   };
                                 _ -> Left "unsupported code generation cache metadata"
                               };
                             _ -> Left "unsupported code generation cache metadata"
                           };
                         _ -> Left "unsupported code generation cache metadata"
                       };
                     _ -> Left "unsupported code generation cache metadata"
                   };
                 _ -> Left "unsupported code generation cache metadata"
               }
          else Left "unsupported code generation cache metadata";
        _ -> Left "unsupported code generation cache metadata"
      }
    };
  readCached directory metadata key =
    do {
      input <- Separate.readStrict metadata;
      case bindEither input (decodeCached key) of {
        Left error -> ioReturn (Left error);
        Right ((,) expected objectId) ->
          do {
            let {
              path = (directory ++ ("/objects/" ++ (objectId ++ ".ll")))
            };
            present <- fileExists path;
            if not present
            then ioReturn (Left "missing cached LLVM output")
            else do {
                   actual <- fileDigest path;
                   if not (eqString expected actual)
                   then ioReturn (Left "cached LLVM output checksum mismatch")
                   else do {
                          code <- readFile path;
                          ioReturn (Right ((,,) ((:) code []) actual objectId))
                        }
                 }
          }
      }
    };
  digestKey directory key =
    do {
      writeFile (directory ++ "/query-key.new") key;
      fileDigest (directory ++ "/query-key.new")
    };
  saltedKey compiler key =
    Separate.pack ((:) "MLF-CODEGEN-QUERY-1" ((:) compiler ((:) key [])));
  reportJSON result =
    ("{\"format\":1,\"input_reused\":" ++
     (Query.boolean (inputReused result) ++
      (",\"optimized_reused\":" ++
       (Query.boolean (optimizedReused result) ++
        (",\"compiler\":" ++
         (Query.jsonString (compilerDigest result) ++
          (",\"input_key\":" ++
           (Query.jsonString (inputDigest result) ++
            (",\"optimized_key\":" ++ (Query.jsonString (optimizedDigest result) ++ "}\n"))))))))));
  saveReport :: String -> CodegenResult -> IO (Either String CodegenResult);
  saveReport path result =
    do {
      saved <- Query.writeCache path (reportJSON result);
      ioReturn (mapEither (\_ -> result) saved)
    };
  emitLocked directory compiler requireIO checked inputKey =
    do {
      let {
        input = saltedKey compiler inputKey
      };
      inputId <- digestKey directory input;
      let {
        inputPath = (directory ++ ("/inputs/" ++ (inputId ++ ".mlfcg")))
      };
      cached <- readCached directory inputPath input;
      case cached of {
        Right ((,,) chunks _ optimizedId) ->
          ioReturn (Right (CodegenResult chunks True False inputId optimizedId compiler));
        Left _ ->
          case LLVM.prepareChecked requireIO checked of {
            Left error -> ioReturn (Left error);
            Right prepared ->
              do {
                let {
                  optimized = saltedKey compiler (LLVM.preparedKey prepared)
                };
                optimizedId <- digestKey directory optimized;
                let {
                  optimizedPath = (directory ++ ("/prepared/" ++ (optimizedId ++ ".mlfcg")))
                };
                rawPrior <- readCached directory optimizedPath optimized;
                let {
                  prior =
                    bindEither rawPrior
                      (\((,,) chunks hash objectId) ->
                         do {
                           ensure (eqString objectId optimizedId)
                             "prepared code generation object identity mismatch";
                           Right ((,,) chunks hash objectId)
                         })
                };
                generated <-
                  case prior of {
                    Right ((,,) chunks hash objectId) ->
                      ioReturn (Right ((,,) True chunks hash));
                    Left _ ->
                      case LLVM.emitPreparedChunks prepared of {
                        Left error -> ioReturn (Left error);
                        Right chunks ->
                          do {
                            let {
                              output = (directory ++ ("/objects/" ++ (optimizedId ++ ".ll")));
                              text = concatStrings chunks
                            };
                            written <- Query.writeCache output text;
                            case written of {
                              Left error -> ioReturn (Left error);
                              Right _ ->
                                do {
                                  hash <- fileDigest output;
                                  saved <-
                                    Query.writeCache optimizedPath
                                      (encodeCached optimized hash optimizedId);
                                  ioReturn (mapEither (\_ -> (,,) False ((:) text []) hash) saved)
                                }
                            }
                          }
                      }
                  };
                case generated of {
                  Left error -> ioReturn (Left error);
                  Right ((,,) hit chunks hash) ->
                    do {
                      saved <- Query.writeCache inputPath (encodeCached input hash optimizedId);
                      case saved of {
                        Left error -> ioReturn (Left error);
                        Right _ ->
                          ioReturn
                            (Right (CodegenResult chunks False hit inputId optimizedId compiler))
                      }
                    }
                }
              }
          }
      }
    };
  emitChecked :: String -> Bool -> Checked.CheckedTerm -> IO (Either String CodegenResult);
  emitChecked directory requireIO checked =
    emitWithKey directory requireIO checked (LLVM.checkedInputKey requireIO checked);
  emitCrateChecked :: String -> Bool -> Checked.CheckedTerm -> IO (Either String CodegenResult);
  emitCrateChecked = emitCrateCheckedUsing (ioBind getExecutablePath fileDigest);
  emitCrateCheckedUsing compiler directory requireIO checked =
    emitWithKeyUsing compiler directory requireIO checked (LLVM.crateInputKey requireIO checked);
  emitWithKey :: String ->
                 Bool ->
                 Checked.CheckedTerm -> Either String String -> IO (Either String CodegenResult);
  emitWithKey = emitWithKeyUsing (ioBind getExecutablePath fileDigest);
  emitWithKeyUsing readCompiler directory requireIO checked key =
    case key of {
      Left error -> ioReturn (Left error);
      Right inputKey ->
        if (stringLength directory == 0)
        then ioReturn (Left "code generation cache directory is empty")
        else do {
               let {
                 cache = Query.cachePath directory
               };
               made <-
                 mapM Query.ensureDirectory
                   ((:) (cache ++ "/inputs")
                      ((:) (cache ++ "/prepared") ((:) (cache ++ "/objects") [])));
               if any isLeft made
               then ioReturn (Left "cannot create code generation query cache")
               else do {
                      compiler <- readCompiler;
                      lock <- acquireFileLock (cache ++ "/.lock");
                      result <- emitLocked cache compiler requireIO checked inputKey;
                      releaseFileLock lock;
                      ioReturn result
                    }
             }
    };
  emitCheckedChunks directory requireIO checked =
    do {
      result <- emitChecked directory requireIO checked;
      ioReturn (mapEither codeChunks result)
    };
  -- Reports are explicit invocation outputs. They are never mutable cache-wide
  -- state: callers can emit different targets concurrently without attribution
  -- races after the emission lock has been released.
  emitFileResult directory requireIO path =
    do {
      checked <- Artifact.linkCheckedFile path;
      case checked of {
        Left error -> ioReturn (Left error);
        Right term ->
          do {
            emitCrateChecked directory requireIO term
          }
      }
    };
  emitFile directory requireIO path =
    do {
      result <- emitFileResult directory requireIO path;
      ioReturn (mapEither codeChunks result)
    };
  emitFileReport directory requireIO path report =
    do {
      result <- emitFileResult directory requireIO path;
      case result of {
        Left error -> ioReturn (Left error);
        Right generated ->
          do {
            saved <- saveReport report generated;
            ioReturn (mapEither codeChunks saved)
          }
      }
    }
}
