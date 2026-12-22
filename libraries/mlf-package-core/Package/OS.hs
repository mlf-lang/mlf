-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Package.OS where

import qualified Bootstrap.Host as Host
import qualified Bootstrap.Std as S
import Bootstrap.Types
import MLF.Primitive

data CaughtError = FatalError String | RawIOError IOError

fatalPrefix :: String
fatalPrefix = "MLF_FATAL_ERROR:"

restoreCatchFatal :: String -> IO ()
restoreCatchFatal previous =
  if eqString previous ""
    then unsetEnv "MLF_INTERNAL_CATCH_FATAL"
    else setEnv "MLF_INTERNAL_CATCH_FATAL" previous

fatal :: forall a. String -> IO a
fatal message =
  do
    catching <- getEnv "MLF_INTERNAL_CATCH_FATAL"
    if eqString catching "1"
      then ioError (userError (textToChars (fatalPrefix ++ message)))
      else do
        putErr ("mlfpkg: " ++ (message ++ "\n"))
        exitWith 1

catchAnyFatal :: forall a. IO a -> IO (Either CaughtError a)
catchAnyFatal action =
  do
    previous <- getEnv "MLF_INTERNAL_CATCH_FATAL"
    setEnv "MLF_INTERNAL_CATCH_FATAL" "1"
    catchIOError
      ( do
          value <- action
          restoreCatchFatal previous
          ioReturn (Right value)
      )
      ( \error ->
          do
            restoreCatchFatal previous
            let message = textFromChars (ioeGetErrorString error)
            if starts fatalPrefix message
              then ioReturn (Left (FatalError (drop (stringLength fatalPrefix) message)))
              else ioReturn (Left (RawIOError error))
      )

require condition message = if condition then ioReturn () else fatal message

starts prefix text =
  ( (stringLength text >= stringLength prefix)
      && eqString (stringSlice text 0 (stringLength prefix)) prefix
  )

isNonLinuxOs :: String -> Bool
isNonLinuxOs segment =
  starts "windows" segment
    || starts "darwin" segment
    || starts "macos" segment
    || starts "freebsd" segment
    || starts "openbsd" segment
    || starts "netbsd" segment
    || starts "mingw" segment
    || starts "cygwin" segment
    || starts "solaris" segment
    || starts "ios" segment
    || starts "tvos" segment
    || starts "watchos" segment

nativeTargetFlags :: String -> [String]
nativeTargetFlags triple =
  case split 45 triple of
    [arch, second, third] ->
      if (eqString arch "x86_64" || eqString arch "amd64")
        && (starts "linux" second || (starts "linux" third && S.not (isNonLinuxOs second)))
        then ["-fno-plt", "-march=x86-64-v3"]
        else
          if (eqString arch "arm64" || eqString arch "aarch64")
            && eqString second "apple"
            && (starts "darwin" third || starts "macos" third)
            then ["-mno-outline"]
            else []
    arch : vendor : system : _ : _ ->
      if (eqString arch "x86_64" || eqString arch "amd64")
        && starts "linux" system
        then ["-fno-plt", "-march=x86-64-v3"]
        else
          if (eqString arch "arm64" || eqString arch "aarch64")
            && eqString vendor "apple"
            && (starts "darwin" system || starts "macos" system)
            then ["-mno-outline"]
            else []
    _ -> []

ends suffix text =
  ( (stringLength text >= stringLength suffix)
      && eqString
        (stringSlice text (stringLength text - stringLength suffix) (stringLength suffix))
        suffix
  )

drop n text = stringSlice text n (stringLength text - n)

char text i = stringSlice text i 1

split separator text = splitAt separator text 0 0

splitAt :: Int -> String -> Int -> Int -> [String]
splitAt separator text begin i =
  if (i == stringLength text)
    then [stringSlice text begin (i - begin)]
    else
      if (stringCodeAt text i == separator)
        then stringSlice text begin (i - begin) : splitAt separator text (i + 1) (i + 1)
        else splitAt separator text begin (i + 1)

nonempty xs = S.filter (\x -> (stringLength x > 0)) xs

words text = nonempty (split 32 (replace "\t" " " (replace "\n" " " (replace "\r" " " text))))

lines text = split 10 text

trim text = S.intercalate " " (words text)

replace old new text = replaceAt old new text 0

replaceAt :: String -> String -> String -> Int -> String
replaceAt old new text i =
  let end = stringLength text
      width = stringLength old
      suffix = if i == 0 then text else drop i text
      first = stringCodeAt old 0
      -- Keep complete unmatched runs. Only matches add chunks, so long literals
      -- do not build a chain of strict string appends or copy a suffix per scalar.
      scan begin at chunks =
        if at > end - width
          then case chunks of
            [] -> suffix
            _ -> S.concatStrings (S.reverse (stringSlice text begin (end - begin) : chunks))
          else
            if stringCodeAt text at
              == first
              && (width == 1 || eqString (stringSlice text at width) old)
              then
                let next = at + width
                    prior = if begin == at then chunks else stringSlice text begin (at - begin) : chunks
                 in scan next next (new : prior)
              else scan begin (at + 1) chunks
   in if i >= end
        then ""
        else
          if width == 0 || i < 0
            then suffix
            else scan i i []

isPosixAbsolute :: String -> Bool
isPosixAbsolute path = starts "/" path && S.not (Host.uncRoot path)

normalize path = if isPosixAbsolute path then path else replace "\\" "/" path

drivePath path = ((stringLength path >= 2) && eqString (char path 1) ":")

absolute path =
  ( starts "/" (normalize path)
      || (drivePath path && ((stringLength path >= 3) && eqString (char (normalize path) 2) "/"))
  )

join a b =
  if isPosixAbsolute a
    then
      if starts "/" b
        then b
        else
          if eqString b ""
            then a
            else if ends "/" a then a ++ b else (a ++ ("/" ++ b))
    else
      let left = normalize a
       in let right = normalize b
           in if absolute right then right else if eqString left "" then right else (left ++ ("/" ++ right))

parent path =
  let clean = normalize path
   in let pieces = split 47 clean
       in let front = S.take (S.length pieces - 1) pieces
           in let result = S.intercalate "/" front
               in if eqString result ""
                    then if starts "/" clean then "/" else "."
                    else if (drivePath result && (stringLength result == 2)) then (result ++ "/") else result

base path = S.last (split 47 (normalize path))

relative root path =
  if eqString root path
    then "."
    else
      let a = split 47 (normalize root)
       in let b = split 47 (normalize path)
           in relativeParts a b

relativeParts :: [String] -> [String] -> String
relativeParts a b =
  case a of
    [] -> S.intercalate "/" b
    x : xs ->
      case b of
        y : ys ->
          if eqString x y
            then relativeParts xs ys
            else S.intercalate "/" (S.append (S.map (\_ -> "..") a) b)
        [] -> S.intercalate "/" (S.map (\_ -> "..") a)

modulePath name = replace "." "/" name

nul = stringFromCode 0

pack fields = S.concatStrings (S.map (\x -> (x ++ nul)) fields)

unpack text =
  if eqString text "" then [] else S.take (S.length (split 0 text) - 1) (split 0 text)

arguments :: Int -> Int -> IO [String]
arguments i n =
  if (i >= n)
    then ioReturn []
    else do
      x <- getArg i
      xs <- arguments (i + 1) n
      ioReturn (x : xs)

allArguments =
  do
    n <- getArgCount
    arguments 0 n

isWindows = Host.isWindows

windowsHost = Host.windowsHost

nativePrefix =
  do
    selected <- getEnv "MLF_NATIVE_PREFIX"
    executable <- getExecutablePath
    ioReturn (if eqString selected "" then parent (parent executable) else normalize selected)

executable path =
  do
    windows <- isWindows
    ioReturn (if (windows && S.not (ends ".exe" path)) then (path ++ ".exe") else path)

hostArguments argv = Host.hostArguments argv

setupWindows =
  do
    windows <- isWindows
    if S.not windows
      then ioReturn ()
      else do
        host <- windowsHost
        setEnv "MLF_WINDOWS_HOST" host
        executable <- getExecutablePath
        prefix <- nativePrefix
        setEnv "MLF_NATIVE_PREFIX" prefix
        path <- getEnv "PATH"
        setEnv "PATH" (parent executable ++ (";" ++ (prefix ++ ("/bin;" ++ path))))
        pkg <- getEnv "PKG_CONFIG_PATH"
        setEnv
          "PKG_CONFIG_PATH"
          (prefix ++ ("/lib/pkgconfig" ++ (if eqString pkg "" then "" else (";" ++ pkg))))

-- Decorate execution only. The tool fingerprint and native request must
-- identify the same executable whose bytes the compiler admits.
timedArguments :: [String] -> IO [String]
timedArguments argv = case argv of
  [] -> ioReturn []
  program : _ -> do
    compiler <- getEnv "MLF_TIMING_COMPILER"
    if eqString compiler "" || S.not (eqString program compiler)
      then ioReturn argv
      else do
        driver <- getEnv "MLF_TIMING_DRIVER"
        directory <- getEnv "MLF_TIMING_DIR"
        if eqString driver "" || eqString directory ""
          then ioReturn argv
          else ioReturn (S.append [driver, directory, "mlf"] argv)

exec :: String -> [String] -> String -> String -> String -> Int -> IO Int
exec cwd argv input output errors timeout =
  do
    require ((timeout > 0) && (timeout <= 2147483647)) "invalid process timeout"
    require
      ( S.all
          (\x -> S.not (S.elem eqString nul (S.map (char x) (S.range 0 (stringLength x - 1)))))
          argv
      )
      "NUL in process argument"
    timed <- timedArguments argv
    command <- hostArguments timed
    previous <- getEnv "MLF_INTERNAL_CATCH_FATAL"
    if eqString previous "" then ioReturn () else unsetEnv "MLF_INTERNAL_CATCH_FATAL"
    supervised <- getEnv "MLF_RUNNER_TASK_SUPERVISED"
    if eqString supervised "" then ioReturn () else unsetEnv "MLF_RUNNER_TASK_SUPERVISED"
    let effectiveTimeout = if eqString supervised "1" then 2147483647 else timeout
        restoreEnv = do
          restoreCatchFatal previous
          if eqString supervised "" then ioReturn () else setEnv "MLF_RUNNER_TASK_SUPERVISED" supervised
    code <-
      catchIOError
        ( runProcess
            cwd
            (pack (showInt effectiveTimeout : input : output : errors : command))
        )
        ( \error ->
            do
              restoreEnv
              ioError error
        )
    restoreEnv
    ioReturn code

run cwd argv =
  do
    code <- exec cwd argv "" "" "" 1800
    require
      (code == 0)
      ("command failed (" ++ (showInt code ++ ("): " ++ S.intercalate " " argv)))

-- The caller owns scratch (privately or under its cache lock). Never reuse a
-- work directory after an interrupted owner: an old child may still write it.
-- Allocate on the destination filesystem so final publication is a rename.
temporaryDirectory :: String -> String -> IO String
temporaryDirectory scratch prefix =
  do
    require (S.not (eqString prefix "") && S.not (Host.hasNul prefix 0)) "invalid temporary directory prefix"
    reply <- processSupervisor (Host.packProcessFields ["MLF-PROCESS-1", "mkdtemp", prefix])
    if stringLength reply > 3 && eqString (stringSlice reply 0 2) "0\0" && eqString (stringSlice reply (stringLength reply - 1) 1) "\0"
      then do
        let path = normalize (stringSlice reply 2 (stringLength reply - 3))
        require
          (eqString (parent path) (parent prefix) && starts (base prefix) (base path))
          "invalid temporary directory"
        ioReturn path
      else
        if starts "1\0" reply
          then do
            let output = (scratch ++ "/query.out")
            let errors = (scratch ++ "/query.err")
            code <-
              exec "" ["mktemp", "-d", prefix ++ "XXXXXXXX"] "" output errors 1800
            if (code /= 0)
              then do
                message <- readFile errors
                fatal ("temporary directory allocation failed: " ++ message)
              else ioReturn ()
            temporary <- readFile output
            let line = S.head (lines temporary)
            let path =
                  normalize (if ends "\r" line then stringSlice line 0 (stringLength line - 1) else line)
            require
              (eqString (parent path) (parent prefix) && starts (base prefix) (base path))
              "invalid temporary directory"
            ioReturn path
          else fatal ("temporary directory allocation failed: " ++ prefix)

mkdir path =
  do
    present <- directoryExists path
    if present
      then ioReturn ()
      else do
        ok <- Host.mkdirNative [path]
        require ok ("command failed (mkdir -p): " ++ path)

copy source destination =
  do
    mkdir (parent destination)
    if eqString source "" || eqString destination "" || Host.hasNul source 0 || Host.hasNul destination 0
      then fatal ("command failed (copy): " ++ (source ++ (" -> " ++ destination)))
      else do
        reply <- processSupervisor (Host.packProcessFields ["MLF-PROCESS-1", "copy-file", source, destination])
        if eqString reply "0\0"
          then ioReturn ()
          else
            if starts "1\0" reply
              then run "" ["/bin/cp", "-p", source, destination]
              else fatal ("command failed (copy): " ++ (source ++ (" -> " ++ destination)))

move source destination =
  do
    status <- Host.renameNative source destination
    if eqString status ""
      then ioReturn ()
      else
        if eqString status "exdev"
          then do
            isDir <- directoryExists source
            if isDir
              then run "" ["/bin/mv", "-f", source, destination]
              else do
                copy source destination
                remove source
          else fatal ("command failed (rename): " ++ (source ++ (" -> " ++ destination)))

remove path =
  do
    require
      (absolute path && ((stringLength path > 5) && S.not (eqString (normalize path) "/tmp")))
      "unsafe artifact removal path"
    if Host.hasNul path 0
      then fatal ("unsafe artifact removal path: " ++ path)
      else do
        reply <- processSupervisor (Host.packProcessFields ["MLF-PROCESS-1", "remove-tree", path])
        if eqString reply "0\0"
          then ioReturn ()
          else
            if starts "1\0" reply
              then run "" ["/bin/rm", "-rf", path]
              else fatal ("command failed (remove): " ++ path)

writeAtomic path text =
  do
    mkdir (parent path)
    writeFile (path ++ ".new") text
    move (path ++ ".new") path

readOptional path =
  do
    present <- fileExists path
    if present then readFile path else ioReturn ""

envDefault name fallback =
  do
    value <- getEnv name
    ioReturn (if eqString value "" then fallback else value)

which command =
  do
    windows <- isWindows
    let clean = normalize command
    let explicit =
          ( S.any (\x -> eqString x "/") (S.map (char clean) (S.range 0 (stringLength clean - 1)))
              || drivePath clean
          )
    if explicit
      then resolveTool clean
      else do
        path <- getEnv "PATH"
        findTool command (split (if windows then 59 else 58) path)

resolveTool path =
  do
    present <- fileExists path
    if present
      then canonicalPath path
      else do
        windows <- isWindows
        let extension = (path ++ ".exe")
        found <- fileExists extension
        require (windows && found) ("executable not found: " ++ path)
        canonicalPath extension

findTool :: String -> [String] -> IO String
findTool command directories =
  case directories of
    [] -> fatal ("executable not found: " ++ command)
    directory : rest ->
      do
        let path = join (if eqString directory "" then "." else directory) command
        present <- fileExists path
        windows <- isWindows
        extra <- if windows then fileExists (path ++ ".exe") else ioReturn False
        if (present || extra) then resolveTool path else findTool command rest

entries path =
  do
    text <- listDirectory path
    ioReturn (S.sortBy compareString (unpack text))

files :: String -> IO [String]
files path =
  do
    isFile <- fileExists path
    if isFile
      then ioReturn [path]
      else do
        names <- entries path
        nested <- S.mapM (\name -> files (join path name)) names
        ioReturn (S.concat nested)
