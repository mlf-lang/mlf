-- mlf:syntax shared-haskell-v1
{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes,
             KindSignatures, FlexibleContexts, FlexibleInstances,
             MultiParamTypeClasses, OverloadedStrings #-}
module Main where {
  import MLF.Primitive;
  import Bootstrap.Types;
  import Bootstrap.Std;
  import qualified Bootstrap.CrateArtifact as Artifact;
  import qualified Bootstrap.PreparedLibraries as Prepared;
  import qualified Bootstrap.NativeCrate as Native;
  import qualified Bootstrap.NCG as NCG;
  import qualified Bootstrap.NCG.Target as Target;
  import qualified Bootstrap.Native.Prepare as Prepare;
  import qualified Package.Build as Build;
  import qualified MLF.CrateNativeCommand as Command;
  import qualified MLF.PreparedLibraryData as Data;
  import qualified Package.Json as J;
  fatal :: forall a. String -> IO a;
  fatal message = do { putErr (message ++ "\n"); exitWith 1; panic "exitWith returned" };
  require :: forall a. Either String a -> IO a;
  require result = case result of { Left message -> fatal message; Right value -> ioReturn value };
  emit :: Target.Target -> String -> [] Artifact.CrateObject -> (,) Int ((,) Prepared.LibraryObject Artifact.CrateObject) -> IO J.Json;
  emit target directory objects ((,) index ((,) recorded object)) = do {
    let {
          owner = Artifact.crateId (Artifact.objectInterface object);
          identity = Prepared.objectHash recorded;
          filename = "library-" ++ showInt index ++ ".o" };
    result <- Command.lowerLibraryObjectFor target (NCG.emitObjectFor target) identity (Native.prepareLibraryFromObjects identity objects object) >>= require;
    case result of {
      Left reason -> ioReturn (J.object [(,) "contract" (J.set "status" (J.str "unsupported")
        (J.set "reason" (J.str reason) (Command.nativeContractHeader owner identity))), (,) "object" J.Null]);
      Right ((,) bytes contract) -> do {
        Command.writeObject (directory ++ "/" ++ filename) bytes;
        ioReturn (J.object [(,) "contract" (Command.nativeContract contract), (,) "object" (J.str filename)])
      }
    }
  };
  main :: IO ();
  main = do {
    count <- getArgCount;
    target <- if count == 2
      then ioReturn Target.defaultTarget
      else if count == 4
        then do {
          flag <- getArg 2;
          triple <- getArg 3;
          if eqString flag "--target"
            then require (case Target.parseTriple triple of { Just selected -> Right selected; Nothing -> Left (Target.unsupportedTripleMessage triple) })
            else fatal "usage: GenerateNativeObject OUTPUT_DIRECTORY METADATA_OUTPUT [--target TRIPLE]"
        }
        else fatal "usage: GenerateNativeObject OUTPUT_DIRECTORY METADATA_OUTPUT [--target TRIPLE]";
    directory <- getArg 0;
    manifest <- getArg 1;
    raw <- require (case Data.libraries of { [value] -> Right value; _ -> Left "native installation requires one prepared source inventory" });
    objects <- Prepared.readLibraryObjects raw >>= require;
    let { recorded = zip (Prepared.libraryObjects raw) objects;
          providers = sortBy (\a b -> compareString
            (Artifact.crateId (Prepared.libraryInterface (fst a)))
            (Artifact.crateId (Prepared.libraryInterface (fst b))))
            (filter (\entry -> not (eqString Artifact.builtinCrateIdentity
              (Artifact.crateId (Prepared.libraryInterface (fst entry))))) recorded) };
    rows <- mapM (emit target directory objects) (zip (range 0 (length providers - 1)) providers);
    writeFile manifest (J.render (J.object [
      (,) "format" (J.str "MLF-NATIVE-INSTALLATION-1"),
      (,) "identity" (J.str (Prepared.inputIdentity raw)),
      (,) "export_abi" (J.str Native.nativeABI),
      (,) "runtime_abi" (J.str Prepare.runtimeAbi),
      (,) "backend" (J.str "mlf-ncg"),
      (,) "codegen" (Build.objectFormatFor target),
      (,) "providers" (J.array rows)]) ++ "\n")
  }
}
