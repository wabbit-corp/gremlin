{-# LANGUAGE GADTs #-}

-- SPDX-License-Identifier: MIT
module Wabbit.CLI.Help
  ( parseOutcome
  , renderHelp
  , renderHelpAt
  ) where

import Data.List (find, nub)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import qualified Data.Text as Text
import Wabbit.CLI.Opts (commandParseNames, currentScopeGlobals, immediateSubcommands)
import Wabbit.CLI.Parser (parseCommand)
import Wabbit.CLI.Types
import Wabbit.CLI.Usage (renderUsage, usageForPath, usageFrom)

parseOutcome :: Monad m => ParseConfig m -> Command m a -> [Text] -> m (CommandParseOutcome a)
parseOutcome config cmd args = do
  result <- parseCommand config cmd args
  pure $ case result of
    Success value issues -> ParseOutcomeParsed value issues
    Failure issues
      | Just path <- requestedHelp issues -> ParseOutcomeHelp (either (const (renderHelp cmd)) id (renderHelpAt cmd path))
      | otherwise -> ParseOutcomeFailure issues

renderHelp :: Command m a -> Text
renderHelp cmd = renderHelpResolved [commandName cmd] cmd []

renderHelpAt :: Command m a -> [Text] -> Either ParseIssue Text
renderHelpAt root path = case resolve root [] [commandName root] path of
  Nothing -> Left (UnknownSubcommand (safeLast path)
    [commandName child | SomeCommand child <- immediateSubcommands (commandOptions root)] Nothing [])
  Just (SomeCommand cmd, inherited, canonicalPath) ->
    Right (renderHelpResolved canonicalPath cmd inherited)

data Entry = Entry Text Text
  deriving stock (Eq, Show)

data Entries = Entries
  { entryArguments :: [Entry]
  , entryOptions :: [Entry]
  , entryEnvironment :: [Entry]
  , entrySubcommands :: [Entry]
  , entryExclusive :: [Entry]
  }

instance Semigroup Entries where
  left <> right = Entries
    (nub (entryArguments left <> entryArguments right))
    (nub (entryOptions left <> entryOptions right))
    (nub (entryEnvironment left <> entryEnvironment right))
    (nub (entrySubcommands left <> entrySubcommands right))
    (nub (entryExclusive left <> entryExclusive right))

instance Monoid Entries where
  mempty = Entries [] [] [] [] []

renderHelpResolved :: [Text] -> Command m a -> [SomeOpts m] -> Text
renderHelpResolved canonicalPath cmd inherited =
  Text.intercalate "\n\n" (filter (not . Text.null) sections)
 where
  currentGlobals = foldMap collectSome (currentScopeGlobals (commandOptions cmd))
  local = collectEntries (commandOptions cmd) `minusEntries` currentGlobals
  globals = foldMap collectSome inherited <> currentGlobals
  collectSome (SomeOpts value) = collectEntries value
  builtIn = if commandHelpFlag cmd then [Entry "--help, -h" "Display this help text."] else []
  sections =
    [ commandHeader cmd
    , "Usage: " <> conciseUsage
    , renderSection "Arguments" (entryArguments local)
    , renderSection "Options" (entryOptions local <> builtIn)
    , renderSection "Global options" (entryOptions globals <> entryExclusive globals)
    , renderSection "Exclusive groups" (entryExclusive local)
    , renderSection "Environment" (entryEnvironment local)
    , renderSection "Subcommands" (entrySubcommands local)
    ]
  conciseUsage
    | length (immediateSubcommands (commandOptions cmd)) >= 5 =
        Text.unwords canonicalPath <> " <COMMAND>"
    | otherwise = maybe (Text.unwords canonicalPath) renderUsage
        (safeHead (usageForPath canonicalPath cmd inherited))

renderSection :: Text -> [Entry] -> Text
renderSection _ [] = ""
renderSection title entries = title <> ":\n" <> Text.intercalate "\n" (fmap render entries)
 where
  width = maximum (fmap (Text.length . entryLabel) entries)
  entryLabel (Entry label _) = label
  render (Entry label description) = "  " <> Text.justifyLeft width ' ' label <> "  " <> description

collectEntries :: Opts m a -> Entries
collectEntries parser = case parser of
  Pure _ -> mempty
  App f a -> collectEntries f <> collectEntries a
  Alt branches -> foldMap collectEntries branches
  Defaulted rendered value _ -> withDefault rendered (collectEntries value)
  AtMostOneOf choices -> exclusiveEntries False choices <> foldMap collectEntries choices
  OneOf choices -> exclusiveEntries True choices <> foldMap collectEntries choices
  Single value -> collectOpt value
  Repeated value -> markRepeated (collectEntries value)
  Subcommand cmd -> mempty { entrySubcommands = [Entry label description] }
   where
    label = commandName cmd
    description = commandHeader cmd <> subcommandAliasSuffix cmd
  Validate value _ -> collectEntries value
  HelpFlag value -> collectEntries value
  Global value -> collectEntries value
  Env name helpText metavar -> mempty { entryEnvironment = [Entry (name <> "=<" <> metavar <> ">") helpText] }

collectOpt :: Opt m a -> Entries
collectOpt value = case value of
  RegularOpt aliases metavar helpText visibility _ deprecation ->
    optionEntry visibility aliases (renderHelpAliases aliases (Just (metavar, False))) helpText deprecation
  OptionalValueOpt aliases metavar helpText visibility _ deprecation ->
    optionEntry visibility aliases (renderHelpAliases aliases (Just (metavar, True))) helpText deprecation
  FlagOpt aliases helpText visibility deprecation ->
    optionEntry visibility aliases (renderHelpAliases aliases Nothing) helpText deprecation
  ArgumentOpt metavar helpText visibility _
    | visibility == Hidden -> mempty
    | Just description <- helpText -> mempty { entryArguments = [Entry ("<" <> metavar <> ">") description] }
    | otherwise -> mempty

optionEntry :: Visibility -> [OptAlias] -> Text -> Text -> Maybe Deprecation -> Entries
optionEntry visibility aliases label description deprecation
  | visibility == Hidden = mempty
  | null visibleAliases = mempty
  | otherwise = mempty { entryOptions = [Entry label (description <> renderDeprecation deprecation)] }
 where
  visibleAliases = aliasesForHelp aliases

exclusiveEntries :: Bool -> [Opts m (Maybe a)] -> Entries
exclusiveEntries required choices = mempty
  { entryExclusive = [Entry label
      (if required then "Exactly one of these inputs is required." else "At most one of these inputs may be used.")]
  }
 where
  whole = if required then usageFrom (OneOf choices) else usageFrom (AtMostOneOf choices)
  label = maybe ("(" <> Text.intercalate " | " (fmap choiceLabel choices) <> ")") renderUsage (safeHead whole)

choiceLabel :: Opts m a -> Text
choiceLabel parser = case parser of
  Single opt -> case opt of
    RegularOpt aliases _ _ _ _ _ -> renderHelpAliases aliases Nothing
    OptionalValueOpt aliases _ _ _ _ _ -> renderHelpAliases aliases Nothing
    FlagOpt aliases _ _ _ -> renderHelpAliases aliases Nothing
    ArgumentOpt metavar _ _ _ -> "<" <> metavar <> ">"
  App f a -> Text.strip (choiceLabel f <> " " <> choiceLabel a)
  Validate value _ -> choiceLabel value
  Global value -> choiceLabel value
  Alt branches -> Text.intercalate " | " (fmap choiceLabel branches)
  Defaulted _ value _ -> choiceLabel value
  _ -> "input"

markRepeated :: Entries -> Entries
markRepeated entries = entries
  { entryArguments = fmap repeatedEntry (entryArguments entries)
  , entryOptions = fmap repeatedEntry (entryOptions entries)
  }
 where
  repeatedEntry (Entry label description) = Entry (label <> "...") description

renderHelpAliases :: [OptAlias] -> Maybe (Text, Bool) -> Text
renderHelpAliases aliases argumentValue = Text.intercalate ", " (fmap renderAlias (aliasesForHelp aliases))
 where
  renderAlias alias = showOptName (aliasName alias) <> case argumentValue of
    Nothing -> ""
    Just (metavar, False) -> " <" <> metavar <> ">"
    Just (metavar, True) -> " [<" <> metavar <> ">]"

aliasesForHelp :: [OptAlias] -> [OptAlias]
aliasesForHelp aliases = case filter preferred aliases of
  [] -> filter (not . aliasHidden) aliases
  values -> values
 where
  preferred alias = not (aliasHidden alias) && aliasDeprecated alias == Nothing

renderDeprecation :: Maybe Deprecation -> Text
renderDeprecation Nothing = ""
renderDeprecation (Just value) = " Deprecated." <> replacement <> detail
 where
  replacement = maybe "" (\name -> " Use " <> name <> " instead.") (deprecationReplacement value)
  detail = maybe "" (" " <>) (deprecationMessage value)

subcommandAliasSuffix :: Command m a -> Text
subcommandAliasSuffix cmd = case
  [commandAliasName alias | alias <- commandAliases cmd
  , not (commandAliasHidden alias), commandAliasDeprecated alias == Nothing] of
    [] -> ""
    aliases -> " (aliases: " <> Text.intercalate ", " aliases <> ")"

withDefault :: Text -> Entries -> Entries
withDefault rendered entries = entries
  { entryArguments = fmap suffix (entryArguments entries)
  , entryOptions = fmap suffix (entryOptions entries)
  , entryEnvironment = fmap suffix (entryEnvironment entries)
  }
 where
  suffix (Entry label description) = Entry label (description <> " (default: " <> rendered <> ")")

minusEntries :: Entries -> Entries -> Entries
minusEntries left right = Entries
  (filter (`notElem` entryArguments right) (entryArguments left))
  (filter (`notElem` entryOptions right) (entryOptions left))
  (filter (`notElem` entryEnvironment right) (entryEnvironment left))
  (filter (`notElem` entrySubcommands right) (entrySubcommands left))
  (filter (`notElem` entryExclusive right) (entryExclusive left))

resolve :: Command m a -> [SomeOpts m] -> [Text] -> [Text]
  -> Maybe (SomeCommand m, [SomeOpts m], [Text])
resolve cmd inherited canonicalPath [] = Just (SomeCommand cmd, inherited, canonicalPath)
resolve cmd inherited canonicalPath (name : rest) = do
  SomeCommand child <- find matches (immediateSubcommands (commandOptions cmd))
  resolve child (inherited <> currentScopeGlobals (commandOptions cmd))
    (canonicalPath <> [commandName child]) rest
 where
  matches (SomeCommand child) = name `elem` commandParseNames child

requestedHelp :: NonEmpty ParseIssue -> Maybe [Text]
requestedHelp (first :| rest) = case [path | HelpRequested path <- first : rest] of
  [] -> Nothing
  paths -> Just (foldl1 longer paths)
 where
  longer left right = if length right > length left then right else left

safeHead :: [a] -> Maybe a
safeHead (value : _) = Just value
safeHead [] = Nothing

safeLast :: [a] -> Maybe a
safeLast [] = Nothing
safeLast values = Just (last values)
