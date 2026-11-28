-- SPDX-License-Identifier: MIT
module Wabbit.CLI.Failure
  ( renderFailure
  , renderFailureForArgs
  ) where

import Data.List (find, maximumBy, minimumBy, nub)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Ord (comparing)
import Data.Text (Text)
import qualified Data.Text as Text
import Wabbit.CLI.Completion (completionModel)
import Wabbit.CLI.Opts (commandParseNames, currentScopeGlobals, immediateSubcommands)
import Wabbit.CLI.Parser (commandPathForArgs)
import Wabbit.CLI.Types
import Wabbit.CLI.Usage (renderUsage, usageFor, usageForPath)

renderFailure :: Bool -> Command m a -> NonEmpty ParseIssue -> Text
renderFailure color root = renderFailureAt color root []

renderFailureForArgs :: Bool -> Command m a -> [Text] -> NonEmpty ParseIssue -> Text
renderFailureForArgs color root args = renderFailureAt color root (commandPathForArgs root args)

renderFailureAt :: Bool -> Command m a -> [Text] -> NonEmpty ParseIssue -> Text
renderFailureAt color root fallbackPath (first :| rest) = Text.intercalate "\n\n"
  ([styled color "1;36" "Usage:" <> " " <> usage]
    <> fmap renderGroup (groupIssues issues)
    <> [renderSuggestionSection suggestions | not (null suggestions)]
    <> [styled color "2" ("See `" <> helpCommand <> " --help` for more information.")])
 where
  issues = nub (first : rest)
  deepestPath = case [path | issue <- issues, Just path <- [issuePath issue]] of
    [] -> Just fallbackPath
    paths -> Just (maximumBy (comparing length) paths)
  resolved = deepestPath >>= resolveFailure root
  usage = case resolved of
    Just (SomeCommand cmd, inherited, canonicalPath) ->
      if length (immediateSubcommands (commandOptions cmd)) >= 5
        then Text.unwords canonicalPath <> " <COMMAND>"
        else maybe (Text.unwords canonicalPath) renderUsage
          (safeHead (usageForPath canonicalPath cmd inherited))
    Nothing -> maybe (commandName root) renderUsage (safeHead (usageFor root []))
  helpCommand = case resolved of
    Just (_, _, canonicalPath) -> Text.unwords canonicalPath
    Nothing -> commandName root
  renderGroup (title, grouped) = Text.intercalate "\n"
    (styled color "1;31" (title <> ":")
      : ["  " <> styled color "31" "-" <> " " <> issueMessage issue | issue <- grouped])
  suggestions = nub (concatMap (suggestionsFor root) issues)
  renderSuggestionSection values = Text.intercalate "\n"
    (styled color "1;33" "Suggestions:"
      : ["  " <> styled color "33" "-" <> " " <> value | value <- values])

groupIssues :: [ParseIssue] -> [(Text, [ParseIssue])]
groupIssues = foldl add []
 where
  add groups issue = case break ((== issueGroup issue) . fst) groups of
    (before, (title, values) : after) -> before <> [(title, values <> [issue])] <> after
    _ -> groups <> [(issueGroup issue, [issue])]

issueGroup :: ParseIssue -> Text
issueGroup issue = case issue of
  MissingOption {} -> "Missing input"
  MissingOptionValue {} -> "Missing input"
  MissingArgument {} -> "Missing input"
  MissingEnvironment {} -> "Missing input"
  MissingExclusiveInput {} -> "Missing input"
  NoMatchingInput -> "Missing input"
  InvalidValue {} -> "Invalid value"
  InvalidOptionValue {} -> "Invalid value"
  InvalidArgumentValue {} -> "Invalid value"
  InvalidEnvironmentValue {} -> "Invalid value"
  UnexpectedArgument {} -> "Unexpected input"
  UnexpectedOptionValue {} -> "Unexpected input"
  UnexpectedOption {} -> "Unexpected input"
  InvalidCompletionRequest {} -> "Unexpected input"
  UnknownOption {} -> "Unknown input"
  UnknownSubcommand {} -> "Unknown input"
  DuplicateOption {} -> "Conflicts"
  MutuallyExclusiveInputs {} -> "Conflicts"
  ValidationFailed {} -> "Validation"
  SchemaViolation {} -> "Validation"
  DeprecatedOption {} -> "Warnings"
  DeprecatedOptionAlias {} -> "Warnings"
  DeprecatedSubcommandAlias {} -> "Warnings"
  HelpRequested {} -> "Help"

issuePath :: ParseIssue -> Maybe [Text]
issuePath issue = case issue of
  InvalidOptionValue _ _ _ path -> Just path
  InvalidArgumentValue _ _ _ path -> Just path
  InvalidEnvironmentValue _ _ _ path -> Just path
  UnknownSubcommand _ _ _ path -> Just path
  HelpRequested path -> Just path
  _ -> Nothing

resolveFailure :: Command m a -> [Text]
  -> Maybe (SomeCommand m, [SomeOpts m], [Text])
resolveFailure root = go (SomeCommand root) [] [commandName root]
 where
  go current inherited canonicalPath [] = Just (current, inherited, canonicalPath)
  go (SomeCommand cmd) inherited canonicalPath (segment : remaining) = do
    SomeCommand child <- find matches (immediateSubcommands (commandOptions cmd))
    go (SomeCommand child) (inherited <> currentScopeGlobals (commandOptions cmd))
      (canonicalPath <> [commandName child]) remaining
   where
    matches (SomeCommand child) = segment `elem` commandParseNames child

suggestionsFor :: Command m a -> ParseIssue -> [Text]
suggestionsFor root issue = case issue of
  InvalidOptionValue alias _ input path -> case resolveCompletion path (completionModel root) of
    Nothing -> []
    Just scope -> renderCandidates alias input
      (nub [candidateValue candidate
        | option <- completionOptions scope
        , alias `elem` completionParseAliases option
        , Just (CompleteStatic candidates) <- [completionValueSpec option]
        , candidate <- candidates])
  InvalidArgumentValue metavar _ input path -> case resolveCompletion path (completionModel root) of
    Nothing -> []
    Just scope -> renderCandidates ("<" <> metavar <> ">") input
      (nub [candidateValue candidate
        | positional <- completionPositionals scope
        , completionPositionalMetavar positional == metavar
        , Just (CompleteStatic candidates) <- [completionPositionalSpec positional]
        , candidate <- candidates])
  _ -> []

resolveCompletion :: [Text] -> CompletionCommand m -> Maybe (CompletionCommand m)
resolveCompletion [] command = Just command
resolveCompletion (segment : rest) command = do
  child <- find (elem segment . completionParseNames) (completionSubcommands command)
  resolveCompletion rest child

renderCandidates :: Text -> Text -> [Text] -> [Text]
renderCandidates _ _ [] = []
renderCandidates subject input candidates = nearestLine
  <> ["Accepted values for " <> subject <> ": " <> Text.intercalate ", " candidates]
 where
  nearestLine = case nearest input candidates of
    Just value | value /= input -> ["Did you mean `" <> value <> "` for " <> subject <> "?"]
    _ -> []

nearest :: Text -> [Text] -> Maybe Text
nearest _ [] = Nothing
nearest actual candidates =
  let best = minimumBy (comparing (levenshtein actual)) candidates
  in if levenshtein actual best <= 2 then Just best else Nothing

levenshtein :: Text -> Text -> Int
levenshtein left right = last (foldl step [0 .. Text.length right] (Text.unpack left))
 where
  rightChars = Text.unpack right
  step [] _ = []
  step previous@(firstValue : following) char =
    scanl cell (firstValue + 1) (zip3 rightChars previous following)
   where
    cell west (rightChar, northwest, north) = minimum
      [west + 1, north + 1, northwest + if char == rightChar then 0 else 1]

styled :: Bool -> Text -> Text -> Text
styled False _ value = value
styled True code value = "\ESC[" <> code <> "m" <> value <> "\ESC[0m"

safeHead :: [a] -> Maybe a
safeHead (value : _) = Just value
safeHead [] = Nothing
