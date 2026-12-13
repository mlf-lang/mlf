-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Test.Runner where

import qualified Bootstrap.Std as S
import Bootstrap.Types
import MLF.Primitive
import qualified Test.Assert as A
import qualified Test.Case as C
import qualified Test.CaseSelection as Selection
import qualified Test.Descriptor as D
import qualified Test.Outcome as Outcome
import qualified Test.Registry as Registry

data Selector = Filter String | Exact String | Tag String

data Options = Options Bool Bool String [Selector]

data Result = Result C.Case (Either A.Failure ())

usage :: String
usage =
  "test [--list] [--filter TEXT] [--exact ID] [--tag TAG] [--group NAME] [--level NAME] [--input NAME] [--oracle NAME] [--purpose NAME] [--category NAME] [--technique NAME] [--format text|json] [--report FILE]"

listing (Options value _ _ _) = value

json (Options _ value _ _) = value

report (Options _ _ path _) = path

selectors (Options _ _ _ values) = values

parse :: [String] -> Either String Options
parse args = parseWith (Options False False "" []) args

parseWith :: Options -> [String] -> Either String Options
parseWith (Options list machine path selected) args =
  let matchValueShared1 = args
   in case matchValueShared1 of
        [] -> Right (Options list machine path (S.reverse selected))
        matchValueShared2 : matchValueShared3 ->
          if MLF.Primitive.eqString matchValueShared2 "--list"
            then
              let rest = matchValueShared3
               in parseWith (Options True machine path selected) rest
            else
              if MLF.Primitive.eqString matchValueShared2 "--format"
                then case matchValueShared3 of
                  matchValueShared6 : matchValueShared7 ->
                    if MLF.Primitive.eqString matchValueShared6 "text"
                      then
                        let rest = matchValueShared7
                         in parseWith (Options list False path selected) rest
                      else
                        if MLF.Primitive.eqString matchValueShared6 "json"
                          then
                            let rest = matchValueShared7
                             in parseWith (Options list True path selected) rest
                          else
                            let rest = matchValueShared7
                             in let value = matchValueShared6
                                 in let flag = matchValueShared2
                                     in if (stringLength value == 0)
                                          then Left "empty test selector or format"
                                          else
                                            if eqString flag "--report"
                                              then parseWith (Options list machine value selected) rest
                                              else
                                                if eqString flag "--filter"
                                                  then
                                                    parseWith
                                                      ( Options
                                                          list
                                                          machine
                                                          path
                                                          (Filter value : selected)
                                                      )
                                                      rest
                                                  else
                                                    if eqString flag "--exact"
                                                      then
                                                        parseWith
                                                          ( Options
                                                              list
                                                              machine
                                                              path
                                                              (Exact value : selected)
                                                          )
                                                          rest
                                                      else
                                                        if eqString flag "--tag"
                                                          then
                                                            parseWith
                                                              ( Options
                                                                  list
                                                                  machine
                                                                  path
                                                                  (Tag value : selected)
                                                              )
                                                              rest
                                                          else
                                                            if eqString flag "--group"
                                                              then
                                                                parseWith
                                                                  ( Options
                                                                      list
                                                                      machine
                                                                      path
                                                                      (Tag ("group:" ++ value) : selected)
                                                                  )
                                                                  rest
                                                              else
                                                                if eqString flag "--level"
                                                                  then
                                                                    parseWith
                                                                      ( Options
                                                                          list
                                                                          machine
                                                                          path
                                                                          (Tag ("level:" ++ value) : selected)
                                                                      )
                                                                      rest
                                                                  else
                                                                    if eqString flag "--input"
                                                                      then
                                                                        parseWith
                                                                          ( Options
                                                                              list
                                                                              machine
                                                                              path
                                                                              ( Tag
                                                                                  ( "input:"
                                                                                      ++ value
                                                                                  )
                                                                                  : selected
                                                                              )
                                                                          )
                                                                          rest
                                                                      else
                                                                        if eqString flag "--oracle"
                                                                          then
                                                                            parseWith
                                                                              ( Options
                                                                                  list
                                                                                  machine
                                                                                  path
                                                                                  ( Tag
                                                                                      ( "oracle:"
                                                                                          ++ value
                                                                                      )
                                                                                      : selected
                                                                                  )
                                                                              )
                                                                              rest
                                                                          else
                                                                            if eqString
                                                                              flag
                                                                              "--purpose"
                                                                              then
                                                                                parseWith
                                                                                  ( Options
                                                                                      list
                                                                                      machine
                                                                                      path
                                                                                      ( Tag
                                                                                          ( "purpose:"
                                                                                              ++ value
                                                                                          )
                                                                                          : selected
                                                                                      )
                                                                                  )
                                                                                  rest
                                                                              else
                                                                                if eqString
                                                                                  flag
                                                                                  "--category"
                                                                                  then
                                                                                    parseWith
                                                                                      ( Options
                                                                                          list
                                                                                          machine
                                                                                          path
                                                                                          ( Tag
                                                                                              ( "category:"
                                                                                                  ++ value
                                                                                              )
                                                                                              : selected
                                                                                          )
                                                                                      )
                                                                                      rest
                                                                                  else
                                                                                    if eqString
                                                                                      flag
                                                                                      "--technique"
                                                                                      then
                                                                                        parseWith
                                                                                          ( Options
                                                                                              list
                                                                                              machine
                                                                                              path
                                                                                              ( Tag
                                                                                                  ( "technique:"
                                                                                                      ++ value
                                                                                                  )
                                                                                                  : selected
                                                                                              )
                                                                                          )
                                                                                          rest
                                                                                      else
                                                                                        Left
                                                                                          usage
                  _ -> Left usage
                else case matchValueShared3 of
                  matchValueShared4 : matchValueShared5 ->
                    let value = matchValueShared4
                     in let rest = matchValueShared5
                         in let flag = matchValueShared2
                             in if (stringLength value == 0)
                                  then Left "empty test selector or format"
                                  else
                                    if eqString flag "--report"
                                      then parseWith (Options list machine value selected) rest
                                      else
                                        if eqString flag "--filter"
                                          then
                                            parseWith
                                              (Options list machine path (Filter value : selected))
                                              rest
                                          else
                                            if eqString flag "--exact"
                                              then
                                                parseWith
                                                  ( Options
                                                      list
                                                      machine
                                                      path
                                                      (Exact value : selected)
                                                  )
                                                  rest
                                              else
                                                if eqString flag "--tag"
                                                  then
                                                    parseWith
                                                      ( Options
                                                          list
                                                          machine
                                                          path
                                                          (Tag value : selected)
                                                      )
                                                      rest
                                                  else
                                                    if eqString flag "--group"
                                                      then
                                                        parseWith
                                                          ( Options
                                                              list
                                                              machine
                                                              path
                                                              (Tag ("group:" ++ value) : selected)
                                                          )
                                                          rest
                                                      else
                                                        if eqString flag "--level"
                                                          then
                                                            parseWith
                                                              ( Options
                                                                  list
                                                                  machine
                                                                  path
                                                                  (Tag ("level:" ++ value) : selected)
                                                              )
                                                              rest
                                                          else
                                                            if eqString flag "--input"
                                                              then
                                                                parseWith
                                                                  ( Options
                                                                      list
                                                                      machine
                                                                      path
                                                                      (Tag ("input:" ++ value) : selected)
                                                                  )
                                                                  rest
                                                              else
                                                                if eqString flag "--oracle"
                                                                  then
                                                                    parseWith
                                                                      ( Options
                                                                          list
                                                                          machine
                                                                          path
                                                                          ( Tag
                                                                              ("oracle:" ++ value)
                                                                              : selected
                                                                          )
                                                                      )
                                                                      rest
                                                                  else
                                                                    if eqString flag "--purpose"
                                                                      then
                                                                        parseWith
                                                                          ( Options
                                                                              list
                                                                              machine
                                                                              path
                                                                              ( Tag
                                                                                  ( "purpose:"
                                                                                      ++ value
                                                                                  )
                                                                                  : selected
                                                                              )
                                                                          )
                                                                          rest
                                                                      else
                                                                        if eqString
                                                                          flag
                                                                          "--category"
                                                                          then
                                                                            parseWith
                                                                              ( Options
                                                                                  list
                                                                                  machine
                                                                                  path
                                                                                  ( Tag
                                                                                      ( "category:"
                                                                                          ++ value
                                                                                      )
                                                                                      : selected
                                                                                  )
                                                                              )
                                                                              rest
                                                                          else
                                                                            if eqString
                                                                              flag
                                                                              "--technique"
                                                                              then
                                                                                parseWith
                                                                                  ( Options
                                                                                      list
                                                                                      machine
                                                                                      path
                                                                                      ( Tag
                                                                                          ( "technique:"
                                                                                              ++ value
                                                                                          )
                                                                                          : selected
                                                                                      )
                                                                                  )
                                                                                  rest
                                                                              else Left usage
                  _ -> Left usage
        _ -> Left usage

contains :: String -> String -> Bool
contains needle text = containsAt needle text 0

containsAt :: String -> String -> Int -> Bool
containsAt needle text offset =
  if ((offset + stringLength needle) > stringLength text)
    then False
    else
      if eqString needle (stringSlice text offset (stringLength needle))
        then True
        else containsAt needle text (offset + 1)

matches selector entry =
  case selector of
    Filter text -> (contains text (C.id entry) || contains text (C.name entry))
    Exact identity -> eqString identity (C.id entry)
    Tag label -> S.elem eqString label (C.tags entry)

-- Share one identity contract with typed descriptors; preserve the v1 API.
validId = D.validId

validate :: [C.Case] -> Either String ()
validate cases = Registry.validate (S.map C.descriptor cases)

plan :: [String] -> [C.Case] -> Either String (Options, [C.Case])
plan args cases = do
  (options, selection) <- executionPlan args cases
  Right (options, Selection.cases selection)

executionPlan args cases = do
  options <- parse args
  selection <- Selection.matching (\entry -> S.all (\selector -> matches selector entry) (selectors options)) cases
  Right (options, selection)

typedOutcome :: Result -> Outcome.Outcome
typedOutcome (Result _ result) =
  case result of
    Right () -> Outcome.Pass
    Left failure -> Outcome.AssertionFailure (A.describe failure)

passed (Result _ outcome) =
  case outcome of
    Right _ -> True
    Left _ -> False

identity (Result entry _) = C.id entry

executeWith :: (Result -> IO ()) -> [C.Case] -> IO [Result]
executeWith observe cases =
  case cases of
    [] -> ioReturn []
    entry : rest ->
      do
        outcome <- A.run (C.action entry)
        let result = Result entry outcome
        observe result
        remaining <- executeWith observe rest
        ioReturn (result : remaining)

execute :: [C.Case] -> IO [Result]
execute = executeWith (\_ -> ioReturn ())

-- Only encoding is needed for the wire protocol. Preserve Unicode and escape
-- every JSON control character, including NUL; never mix test labels into JSON.
quote text =
  ( "\""
      ++ ( S.concatMapString
             ( \i ->
                 let code = stringCodeAt text i
                  in if (code == 34)
                       then "\\\""
                       else
                         if (code == 92)
                           then "\\\\"
                           else
                             if (code < 32)
                               then
                                 ( "\\u00"
                                     ++ ( stringSlice "0123456789abcdef" (quotInt code 16) 1
                                            ++ stringSlice "0123456789abcdef" (remInt code 16) 1
                                        )
                                 )
                               else stringSlice text i 1
             )
             (S.range 0 (stringLength text - 1))
             ++ "\""
         )
  )

strings values = ("[" ++ (S.intercalate "," (S.map quote values) ++ "]"))

descriptor entry =
  ( "\"id\":"
      ++ ( quote (C.id entry)
             ++ (",\"name\":" ++ (quote (C.name entry) ++ (",\"tags\":" ++ strings (C.tags entry))))
         )
  )

prefix event = ("{\"schema_version\":1,\"event\":" ++ quote event)

scope :: Int -> Int -> String
scope total selected = if (total == selected) then "full" else "partial"

selectionFields total selected =
  ( ",\"total\":"
      ++ ( showInt total
             ++ (",\"selected\":" ++ (showInt selected ++ (",\"scope\":" ++ quote (scope total selected))))
         )
  )

resultJson (Result entry outcome) =
  ( prefix "case"
      ++ ( ","
             ++ ( descriptor entry
                    ++ ( case outcome of
                           Right _ -> ",\"status\":\"passed\"}"
                           Left failure ->
                             ( ",\"status\":\"failed\",\"message\":"
                                 ++ ( quote (A.message failure)
                                        ++ ( ( case A.details failure of
                                                 Nothing -> ""
                                                 Just (expected, actual) ->
                                                   (",\"expected\":" ++ (quote expected ++ (",\"actual\":" ++ quote actual)))
                                             )
                                               ++ "}"
                                           )
                                    )
                             )
                       )
                )
         )
  )

resultText (Result entry outcome) =
  case outcome of
    Right _ -> ("PASS " ++ (C.id entry ++ ("  " ++ C.name entry)))
    Left failure ->
      ("FAIL " ++ (C.id entry ++ ("  " ++ (C.name entry ++ (": " ++ A.describe failure)))))

-- The count-only v1 helper remains readable for callers with no plan. It is
-- not an identity verifier. Actual execution uses summaryJsonFor below.
summaryJson total selected results =
  summaryJsonWith (countComplete total selected results) total selected results

countComplete total selected results =
  ( (total >= selected)
      && ( (selected > 0)
             && ((S.length results == selected) && Registry.unique (S.map identity results))
         )
  )

summaryJsonFor total selected results =
  let count = S.length selected
   in let exact =
            case Registry.exactInventory (S.map C.id selected) (S.map identity results) of
              Right () -> True
              Left _ -> False
       in summaryJsonWith (exact && countComplete total count results) total count results

summaryJsonWith complete total selected results =
  let successes = S.length (S.filter passed results)
   in ( prefix "summary"
          ++ ( selectionFields total selected
                 ++ ( ",\"complete\":"
                        ++ ( (if complete then "true" else "false")
                               ++ ( ",\"executed\":"
                                      ++ ( showInt (S.length results)
                                             ++ ( ",\"passed\":"
                                                    ++ ( showInt successes
                                                           ++ (",\"failed\":" ++ (showInt (S.length results - successes) ++ "}"))
                                                       )
                                                )
                                         )
                                  )
                           )
                    )
             )
      )

run :: [String] -> [C.Case] -> IO Int
run = runObserved (\_ -> ioReturn ())

runObserved :: (Result -> IO ()) -> [String] -> [C.Case] -> IO Int
runObserved observe args cases =
  case executionPlan args cases of
    Left error ->
      do
        putErr ("test: " ++ (error ++ "\n"))
        ioReturn 2
    Right (options, selected) -> runSelected observe options selected

runOptions :: Options -> [C.Case] -> [C.Case] -> IO Int
runOptions = runOptionsObserved (\_ -> ioReturn ())

-- Selection adapters pass a validated projection of the full inventory.
-- Replace a stale report before running and check exact result identities.
runOptionsObserved :: (Result -> IO ()) -> Options -> [C.Case] -> [C.Case] -> IO Int
runOptionsObserved = runOptionsObservedWith executeWith

-- A suite may share identical fixture outcomes while retaining every selected
-- identity. Selection validation, reporting and completion remain common.
runOptionsObservedWith ::
  ((Result -> IO ()) -> [C.Case] -> IO [Result]) ->
  (Result -> IO ()) ->
  Options ->
  [C.Case] ->
  [C.Case] ->
  IO Int
runOptionsObservedWith execute observe options cases selected = case Selection.project cases selected of
  Left message -> do putErr ("test: " ++ message ++ "\n"); ioReturn 2
  Right selection -> runSelectedWith execute observe options selection

runSelected :: (Result -> IO ()) -> Options -> Selection.CaseSelection -> IO Int
runSelected = runSelectedWith executeWith

runSelectedWith ::
  ((Result -> IO ()) -> [C.Case] -> IO [Result]) ->
  (Result -> IO ()) ->
  Options ->
  Selection.CaseSelection ->
  IO Int
runSelectedWith execute observe options selection =
  do
    let selected = Selection.cases selection
    let total = Selection.total selection
    let count = S.length selected
    if listing options
      then do
        let inventory =
              ( prefix "inventory"
                  ++ ( selectionFields total count
                         ++ ( ",\"cases\":["
                                ++ ( S.intercalate
                                       ","
                                       (S.map (\entry -> ("{" ++ (descriptor entry ++ "}"))) selected)
                                       ++ "]}"
                                   )
                            )
                     )
              )
        saveReport options (inventory ++ "\n")
        if json options
          then putStrLn inventory
          else S.mapM_ (\entry -> putStrLn (C.id entry ++ ("  " ++ C.name entry))) selected
        ioReturn 0
      else do
        let start =
              ( prefix "start"
                  ++ ( selectionFields total count
                         ++ (",\"ids\":" ++ (strings (S.map C.id selected) ++ "}"))
                     )
              )
        saveReport options (start ++ "\n")
        if json options then putStrLn start else ioReturn ()
        results <-
          execute
            ( \result -> do
                putStrLn (if json options then resultJson result else resultText result)
                observe result
            )
            selected
        let failures = S.length (S.filter (\result -> S.not (passed result)) results)
        let exact =
              case Registry.exactInventory
                (S.map C.id selected)
                (S.map identity results) of
                Right () -> True
                Left _ -> False
        let summary = summaryJsonFor total selected results
        saveReport
          options
          ( S.intercalate
              "\n"
              (start : S.append (S.map resultJson results) [summary])
              ++ "\n"
          )
        if json options
          then putStrLn summary
          else
            putStrLn
              ( showInt count
                  ++ ( " checks; "
                         ++ ( showInt failures
                                ++ (" failures (" ++ (scope total count ++ " inventory)"))
                            )
                     )
              )
        ioReturn (if (exact && (failures == 0)) then 0 else 1)

saveReport options text =
  if eqString (report options) "" then ioReturn () else writeFile (report options) text

arguments :: Int -> Int -> IO [String]
arguments index count =
  if (index >= count)
    then ioReturn []
    else do
      value <- getArg index
      rest <- arguments (index + 1) count
      ioReturn (value : rest)

main :: [C.Case] -> IO ()
main cases =
  do
    count <- getArgCount
    args <- arguments 0 count
    code <- run args cases
    if (code == 0) then ioReturn () else exitWith code
