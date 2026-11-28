{-# LANGUAGE GADTs #-}

-- SPDX-License-Identifier: MIT
module Wabbit.CLI.Opts
  ( command
  , mapOpts
  , mapValidated
  , validate
  , orElse
  , withDefault
  , orNone
  , orEmpty
  , orFalse
  , orTrue
  , asHelpFlag
  , global
  , option
  , optionDefault
  , flagOption
  , flag
  , globalOption
  , globalFlag
  , globalFlagOption
  , argument
  , arguments
  , env
  , typedEnv
  , subcommand
  , subcommands
  , oneOf
  , atMostOneOf
  , repeated
  , repeatedBetween
  , negatableFlag
  , negatableFlagWith
  , negatableFlagDefault
  , countFlag
  , countFlagWith
  , zipOpts
  , mapN2
  , mapN3
  , mapN4
  , unit
  , never
  , help
  , validateCommand
  , immediateSubcommands
  , currentScopeGlobals
  , commandParseNames
  , commandDisplayNames
  ) where

import Data.Char (isSpace)
import Data.List (group, sort)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (catMaybes)
import Data.Text (Text)
import qualified Data.Text as Text
import Wabbit.CLI.Types

unit :: Opts m ()
unit = Pure ()

never :: Opts m a
never = Alt []

mapOpts :: (a -> b) -> Opts m a -> Opts m b
mapOpts f value = preserveGlobal value (App (Pure f))

mapValidated :: (a -> m (ParseResult b)) -> Opts m a -> Opts m b
mapValidated f value = preserveGlobal value (`Validate` f)

validate :: Applicative m => Text -> (a -> Bool) -> Opts m a -> Opts m a
validate message predicate = mapValidated $ \value -> pure $
  if predicate value then valid value else Failure (ValidationFailed message :| [])

orElse :: Opts m a -> Opts m a -> Opts m a
orElse (Alt []) right = right
orElse left (Alt []) = left
orElse (Alt left) (Alt right) = Alt (left <> right)
orElse (Alt left) right = Alt (left <> [right])
orElse left (Alt right) = Alt (left : right)
orElse left right = Alt [left, right]

withDefault :: Show a => Opts m a -> a -> Opts m a
withDefault parser fallback = preserveGlobal parser
  (\value -> Defaulted (renderDefault fallback) value fallback)

orNone :: Opts m a -> Opts m (Maybe a)
orNone parser = preserveGlobal parser (\value -> Defaulted "null" (fmap Just value) Nothing)

orEmpty :: Opts m a -> Opts m [a]
orEmpty parser = preserveGlobal parser (\value -> Defaulted "[]" (fmap (: []) value) [])

orFalse :: Opts m () -> Opts m Bool
orFalse parser = preserveGlobal parser (\value -> Defaulted "false" (fmap (const True) value) False)

orTrue :: Opts m () -> Opts m Bool
orTrue parser = preserveGlobal parser (\value -> Defaulted "true" (fmap (const False) value) True)

asHelpFlag :: Opts m () -> Opts m a
asHelpFlag = HelpFlag

global :: Opts m a -> Opts m a
global = Global

option
  :: Argument m a -> Maybe Text -> Text -> Maybe Char -> [OptAlias]
  -> Maybe Text -> Visibility -> Maybe Deprecation -> Opts m a
option argumentType long helpText short aliases metavar visibility deprecation =
  mapValidated (argumentParse argumentType) $
    Single (RegularOpt names (maybe (argumentDefaultMetavar argumentType) id metavar) helpText visibility
      (argumentCompletion argumentType) deprecation)
 where
  names = baseNames long short <> aliases

optionDefault
  :: Show a => Argument m a -> Maybe Text -> Text -> a -> Maybe Char -> [OptAlias]
  -> Maybe Text -> Visibility -> Maybe Deprecation -> Opts m a
optionDefault arg long helpText fallback short aliases metavar visibility deprecation =
  option arg long helpText short aliases metavar visibility deprecation `withDefault` fallback

flagOption
  :: Applicative m => Argument m a -> Maybe Text -> Text -> Maybe Char -> [OptAlias]
  -> Maybe Text -> Visibility -> Maybe Deprecation -> Opts m (OptionalArg a)
flagOption argumentType long helpText short aliases metavar visibility deprecation =
  mapValidated convert $
    Single (OptionalValueOpt names (maybe (argumentDefaultMetavar argumentType) id metavar) helpText
      visibility (argumentCompletion argumentType) deprecation)
 where
  names = baseNames long short <> aliases
  convert PresentNoArg = pure (valid PresentNoArg)
  convert (Present value) = fmap (fmap Present) (argumentParse argumentType value)

flag :: Maybe Text -> Text -> Maybe Char -> [OptAlias] -> Visibility -> Maybe Deprecation -> Opts m ()
flag long helpText short aliases visibility deprecation =
  Single (FlagOpt (baseNames long short <> aliases) helpText visibility deprecation)

globalOption
  :: Argument m a -> Maybe Text -> Text -> Maybe Char -> [OptAlias]
  -> Maybe Text -> Visibility -> Maybe Deprecation -> Opts m a
globalOption arg long helpText short aliases metavar visibility deprecation =
  global (option arg long helpText short aliases metavar visibility deprecation)

globalFlag :: Maybe Text -> Text -> Maybe Char -> [OptAlias] -> Visibility -> Maybe Deprecation -> Opts m ()
globalFlag long helpText short aliases visibility deprecation =
  global (flag long helpText short aliases visibility deprecation)

globalFlagOption
  :: Applicative m => Argument m a -> Maybe Text -> Text -> Maybe Char -> [OptAlias]
  -> Maybe Text -> Visibility -> Maybe Deprecation -> Opts m (OptionalArg a)
globalFlagOption arg long helpText short aliases metavar visibility deprecation =
  global (flagOption arg long helpText short aliases metavar visibility deprecation)

argument :: Argument m a -> Maybe Text -> Maybe Text -> Visibility -> Opts m a
argument argumentType metavar helpText visibility =
  mapValidated (argumentParse argumentType) $
    Single (ArgumentOpt (maybe (argumentDefaultMetavar argumentType) id metavar) helpText visibility
      (argumentCompletion argumentType))

arguments :: Applicative m => Text -> Maybe Text -> Visibility -> Opts m [Text]
arguments metavar helpText visibility = repeated (argument textArgument (Just metavar) helpText visibility)
 where
  textArgument = Argument "string" "string" Nothing (pure . valid)

env :: Text -> Text -> Text -> Opts m Text
env = Env

typedEnv :: Argument m a -> Text -> Text -> Maybe Text -> Opts m a
typedEnv argumentType name helpText metavar =
  mapValidated (argumentParse argumentType) $
    Env name helpText (maybe (argumentDefaultMetavar argumentType) id metavar)

subcommand :: Command m a -> Opts m a
subcommand = Subcommand

subcommands :: [Command m a] -> Opts m a
subcommands = Alt . fmap Subcommand

oneOf :: [Opts m (Maybe a)] -> Opts m a
oneOf = OneOf

atMostOneOf :: [Opts m (Maybe a)] -> Opts m (Maybe a)
atMostOneOf = AtMostOneOf

repeated :: Opts m a -> Opts m [a]
repeated parser = preserveGlobal parser Repeated

repeatedBetween :: Applicative m => Int -> Maybe Int -> Opts m a -> Either ParseIssue (Opts m [a])
repeatedBetween minimumCount maximumCount parser
  | minimumCount < 0 = Left (SchemaViolation "repeat minimum must be non-negative")
  | maybe False (< minimumCount) maximumCount = Left (SchemaViolation "repeat maximum must be at least minimum")
  | maximumCount == Just 0 = Right (Pure [])
  | otherwise = Right $ validate message accepted (repeated parser)
 where
  accepted values = length values >= minimumCount && maybe True (length values <=) maximumCount
  message = "Expected " <> case maximumCount of
    Nothing -> "at least " <> tshow minimumCount <> " values"
    Just high | high == minimumCount -> "exactly " <> tshow minimumCount <> " values"
    Just high -> "between " <> tshow minimumCount <> " and " <> tshow high <> " values"

negatableFlag :: Text -> Text -> Maybe Char -> Maybe Text -> Text -> Opts m (Maybe Bool)
negatableFlag long positiveHelp short negativeLong negativeHelp =
  negatableFlagWith long positiveHelp short negativeLong negativeHelp Normal

negatableFlagWith :: Text -> Text -> Maybe Char -> Maybe Text -> Text -> Visibility -> Opts m (Maybe Bool)
negatableFlagWith long positiveHelp short negativeLong negativeHelp visibility =
  atMostOneOf
    [ orNone (True <$ flag (Just long) positiveHelp short [] visibility Nothing)
    , orNone (False <$ flag (Just (maybe ("no-" <> long) id negativeLong)) negativeHelp Nothing [] visibility Nothing)
    ]

negatableFlagDefault :: Text -> Text -> Bool -> Maybe Char -> Maybe Text -> Text -> Opts m Bool
negatableFlagDefault long positiveHelp fallback short negativeLong negativeHelp =
  fmap (maybe fallback id) (negatableFlag long positiveHelp short negativeLong negativeHelp)

countFlag :: Text -> Text -> Maybe Char -> Opts m Int
countFlag long helpText short = length <$> Repeated (flag (Just long) helpText short [] Normal Nothing)

countFlagWith
  :: Applicative m
  => Maybe Text -> Text -> Maybe Char -> [OptAlias] -> Visibility -> Maybe Deprecation
  -> Int -> Maybe Int -> Either ParseIssue (Opts m Int)
countFlagWith long helpText short aliases visibility deprecation minimumCount maximumCount =
  fmap (fmap length) (repeatedBetween minimumCount maximumCount
    (flag long helpText short aliases visibility deprecation))

zipOpts :: Opts m a -> Opts m b -> Opts m (a, b)
zipOpts left right = (,) <$> left <*> right

mapN2 :: (a -> b -> c) -> Opts m a -> Opts m b -> Opts m c
mapN2 f a b = f <$> a <*> b

mapN3 :: (a -> b -> c -> d) -> Opts m a -> Opts m b -> Opts m c -> Opts m d
mapN3 f a b c = f <$> a <*> b <*> c

mapN4 :: (a -> b -> c -> d -> e) -> Opts m a -> Opts m b -> Opts m c -> Opts m d -> Opts m e
mapN4 f a b c d = f <$> a <*> b <*> c <*> d

help :: Opts m a
help = HelpFlag (flag (Just "help") "Display this help text." (Just 'h') [] HelpOnly Nothing)

command :: Text -> Text -> Opts m a -> [CommandAlias] -> Bool -> Either (NonEmpty ParseIssue) (Command m a)
command name header options aliases helpFlag =
  let value = Command name header options aliases helpFlag
  in case validateCommand value of [] -> Right value; first : rest -> Left (first :| rest)

validateCommand :: Command m a -> [ParseIssue]
validateCommand root = reservedCompletion root <> validateAt [] (SomeCommand root)
 where
  validateAt inheritedNames (SomeCommand cmd) =
    validateName (commandName cmd)
      <> concatMap (validateName . commandAliasName) (commandAliases cmd)
      <> validateOptionNames (commandOptions cmd)
      <> duplicateAliases cmd
      <> duplicateOptions inheritedNames cmd
      <> helpCollisions cmd
      <> inheritedHelpCollisions inheritedNames cmd
      <> exclusiveArity (commandOptions cmd)
      <> repeatProblems (commandOptions cmd)
      <> globalShapeProblems (commandOptions cmd)
      <> positionalBeforeSubcommand (commandOptions cmd)
      <> visibilityProblems False (commandOptions cmd)
      <> concatMap (validateAt (inheritedNames <> globalNames (commandOptions cmd)))
           (immediateSubcommands (commandOptions cmd))
  validateName name
    | Text.null name || Text.any isSpace name || Text.isPrefixOf "-" name = [SchemaViolation ("invalid command name: " <> name)]
    | otherwise = []
  duplicateAliases cmd = duplicates (commandParseNames cmd) ("duplicate subcommand alias in " <> commandName cmd <> ": ")
    <> duplicates (concatMap commandParseNamesFromSome (immediateSubcommands (commandOptions cmd)))
      ("duplicate subcommand name in " <> commandName cmd <> ": ")
  duplicateOptions inherited cmd =
    duplicates (inherited <> localNames (commandOptions cmd)) ("duplicate or inherited option alias in " <> commandName cmd <> ": ")
  helpCollisions cmd
    | commandHelpFlag cmd && any (`elem` [LongName "help", ShortName 'h']) (localNames (commandOptions cmd)) =
        [SchemaViolation ("built-in help option collision in " <> commandName cmd)]
    | otherwise = []
  inheritedHelpCollisions inherited cmd
    | commandHelpFlag cmd
    , any (`elem` [LongName "help", ShortName 'h']) inherited =
        [SchemaViolation ("inherited global option collides with built-in help in " <> commandName cmd)]
    | otherwise = []
  reservedCompletion cmd =
    [SchemaViolation "top-level subcommand name is reserved for completion: __complete"
    | any (elem "__complete" . commandParseNamesFromSome) (immediateSubcommands (commandOptions cmd))]
  commandParseNamesFromSome (SomeCommand value) = commandParseNames value
  duplicates :: (Ord t, Show t) => [t] -> Text -> [ParseIssue]
  duplicates values prefix = fmap (SchemaViolation . (prefix <>) . Text.pack . show) (dupes values)

visibilityProblems :: Bool -> Opts m a -> [ParseIssue]
visibilityProblems optional parser = case parser of
  Pure _ -> []
  App f a -> visibilityProblems optional f <> visibilityProblems optional a
  Alt branches -> concatMap (visibilityProblems (optional || any acceptsEmpty branches)) branches
  Defaulted _ value _ -> visibilityProblems True value
  AtMostOneOf choices -> concatMap (visibilityProblems True) choices
  OneOf choices -> concatMap (visibilityProblems True) choices
  Single opt -> case optVisibility opt of
    Normal -> []
    _ | optional -> []
    _ -> [SchemaViolation "hidden/help-only input must be optional or have a fallback"]
  Repeated value -> visibilityProblems True value
  Subcommand _ -> []
  Validate value _ -> visibilityProblems optional value
  HelpFlag _ -> []
  Global value -> visibilityProblems optional value
  Env {} -> []

acceptsEmpty :: Opts m a -> Bool
acceptsEmpty parser = case parser of
  Pure _ -> True
  App f a -> acceptsEmpty f && acceptsEmpty a
  Alt branches -> any acceptsEmpty branches
  Defaulted {} -> True
  AtMostOneOf _ -> True
  OneOf _ -> False
  Single _ -> False
  Repeated _ -> True
  Subcommand _ -> True
  Validate value _ -> acceptsEmpty value
  HelpFlag _ -> False
  Global value -> acceptsEmpty value
  Env {} -> True

validateOptionNames :: Opts m a -> [ParseIssue]
validateOptionNames parser = missingNames parser <> concatMap validateOptName (localNames parser)
 where
  missingNames :: Opts n b -> [ParseIssue]
  missingNames value = case value of
    Single (RegularOpt aliases _ _ _ _ _) -> missing aliases
    Single (OptionalValueOpt aliases _ _ _ _ _) -> missing aliases
    Single (FlagOpt aliases _ _ _) -> missing aliases
    Single ArgumentOpt {} -> []
    App f a -> missingNames f <> missingNames a
    Alt values -> concatMap missingNames values
    Defaulted _ nested _ -> missingNames nested
    AtMostOneOf values -> concatMap missingNames values
    OneOf values -> concatMap missingNames values
    Repeated nested -> missingNames nested
    Subcommand _ -> []
    Validate nested _ -> missingNames nested
    HelpFlag nested -> missingNames nested
    Global nested -> missingNames nested
    Pure _ -> []
    Env {} -> []
  missing aliases = [SchemaViolation "at least one option name must be provided" | null aliases]
  validateOptName (LongName name)
    | Text.null name || not (validLongStart (Text.head name)) || Text.any (not . validLongRest) name =
        [SchemaViolation ("invalid long option name: " <> name)]
    | otherwise = []
  validateOptName (ShortName name)
    | isSpace name || name == '-' = [SchemaViolation ("invalid short option name: " <> Text.singleton name)]
    | otherwise = []
  validateOptName (SingleDashName name)
    | Text.length name < 2 || not (validLongStart (Text.head name)) || Text.any (not . validLongRest) name =
        [SchemaViolation ("invalid single-dash option name: " <> name)]
    | otherwise = []
  validLongStart char = isAsciiAlphaNum char
  validLongRest char = isAsciiAlphaNum char || char == '_' || char == '-'
  isAsciiAlphaNum char = char >= 'A' && char <= 'Z' || char >= 'a' && char <= 'z' || char >= '0' && char <= '9'

exclusiveArity :: Opts m a -> [ParseIssue]
exclusiveArity parser = case parser of
  AtMostOneOf choices -> arity "atMostOneOf" choices <> concatMap exclusiveArity choices
  OneOf choices -> arity "oneOf" choices <> concatMap exclusiveArity choices
  App f a -> exclusiveArity f <> exclusiveArity a
  Alt values -> concatMap exclusiveArity values
  Defaulted _ value _ -> exclusiveArity value
  Repeated value -> exclusiveArity value
  Validate value _ -> exclusiveArity value
  HelpFlag value -> exclusiveArity value
  Global value -> exclusiveArity value
  _ -> []
 where
  arity label values = [SchemaViolation (label <> " requires at least two options") | length values < 2]

repeatProblems :: Opts m a -> [ParseIssue]
repeatProblems parser = case parser of
  Repeated value ->
    [SchemaViolation "cannot repeat a parser that never consumes input" | not (canConsume value)]
    <> [SchemaViolation "cannot repeat a parser that accepts empty input" | acceptsEmpty value]
    <> repeatProblems value
  App f a -> repeatProblems f <> repeatProblems a
  Alt values -> concatMap repeatProblems values
  Defaulted _ value _ -> repeatProblems value
  AtMostOneOf values -> concatMap repeatProblems values
  OneOf values -> concatMap repeatProblems values
  Validate value _ -> repeatProblems value
  HelpFlag value -> repeatProblems value
  Global value -> repeatProblems value
  _ -> []

canConsume :: Opts m a -> Bool
canConsume parser = case parser of
  Pure _ -> False
  App f a -> canConsume f || canConsume a
  Alt values -> any canConsume values
  Defaulted _ value _ -> canConsume value
  AtMostOneOf values -> any canConsume values
  OneOf values -> any canConsume values
  Single _ -> True
  Repeated _ -> True
  Subcommand _ -> True
  Validate value _ -> canConsume value
  HelpFlag value -> canConsume value
  Global value -> canConsume value
  Env {} -> False

globalShapeProblems :: Opts m a -> [ParseIssue]
globalShapeProblems parser = case parser of
  Global value ->
    [SchemaViolation "global options may only wrap named options and derived combinators"
    | not (validGlobal value)] <> globalShapeProblems value
  App f a -> globalShapeProblems f <> globalShapeProblems a
  Alt values -> concatMap globalShapeProblems values
  Defaulted _ value _ -> globalShapeProblems value
  AtMostOneOf values -> concatMap globalShapeProblems values
  OneOf values -> concatMap globalShapeProblems values
  Repeated value -> globalShapeProblems value
  Validate value _ -> globalShapeProblems value
  _ -> []

validGlobal :: Opts m a -> Bool
validGlobal parser = case parser of
  Pure _ -> True
  App f a -> validGlobal f && validGlobal a
  Alt values -> all validGlobal values
  Defaulted _ value _ -> validGlobal value
  AtMostOneOf values -> all validGlobal values
  OneOf values -> all validGlobal values
  Single ArgumentOpt {} -> False
  Single _ -> True
  Repeated value -> validGlobal value
  Subcommand _ -> False
  Validate value _ -> validGlobal value
  HelpFlag _ -> False
  Global value -> validGlobal value
  Env {} -> False

positionalBeforeSubcommand :: Opts m a -> [ParseIssue]
positionalBeforeSubcommand parser = case parser of
  App f a ->
    [SchemaViolation "positional arguments may not appear before subcommands in the same command scope"
    | containsArgument f && containsSubcommandHere a]
    <> positionalBeforeSubcommand f <> positionalBeforeSubcommand a
  Alt values -> concatMap positionalBeforeSubcommand values
  Defaulted _ value _ -> positionalBeforeSubcommand value
  AtMostOneOf values -> concatMap positionalBeforeSubcommand values
  OneOf values -> concatMap positionalBeforeSubcommand values
  Repeated value -> positionalBeforeSubcommand value
  Validate value _ -> positionalBeforeSubcommand value
  HelpFlag value -> positionalBeforeSubcommand value
  Global value -> positionalBeforeSubcommand value
  _ -> []

containsArgument :: Opts m a -> Bool
containsArgument parser = case parser of
  Single ArgumentOpt {} -> True
  App f a -> containsArgument f || containsArgument a
  Alt values -> any containsArgument values
  Defaulted _ value _ -> containsArgument value
  AtMostOneOf values -> any containsArgument values
  OneOf values -> any containsArgument values
  Repeated value -> containsArgument value
  Validate value _ -> containsArgument value
  HelpFlag value -> containsArgument value
  Global value -> containsArgument value
  _ -> False

containsSubcommandHere :: Opts m a -> Bool
containsSubcommandHere parser = case parser of
  Subcommand _ -> True
  App f a -> containsSubcommandHere f || containsSubcommandHere a
  Alt values -> any containsSubcommandHere values
  Defaulted _ value _ -> containsSubcommandHere value
  AtMostOneOf values -> any containsSubcommandHere values
  OneOf values -> any containsSubcommandHere values
  Repeated value -> containsSubcommandHere value
  Validate value _ -> containsSubcommandHere value
  HelpFlag value -> containsSubcommandHere value
  Global value -> containsSubcommandHere value
  _ -> False

immediateSubcommands :: Opts m a -> [SomeCommand m]
immediateSubcommands = go
 where
  go :: Opts m b -> [SomeCommand m]
  go parser = case parser of
    Pure _ -> []
    App f a -> go f <> go a
    Alt values -> concatMap go values
    Defaulted _ value _ -> go value
    AtMostOneOf values -> concatMap go values
    OneOf values -> concatMap go values
    Single _ -> []
    Repeated value -> go value
    Subcommand cmd -> [SomeCommand cmd]
    Validate value _ -> go value
    HelpFlag value -> go value
    Global value -> go value
    Env {} -> []

currentScopeGlobals :: Opts m a -> [SomeOpts m]
currentScopeGlobals parser
  | not (containsCurrentGlobal parser) = []
  | not (containsNonGlobalInput parser) = [SomeOpts parser]
  | otherwise = case parser of
      Pure _ -> []
      App f a -> currentScopeGlobals f <> currentScopeGlobals a
      Alt values -> concatMap currentScopeGlobals values
      Defaulted _ value _ -> currentScopeGlobals value
      AtMostOneOf values -> concatMap currentScopeGlobals values
      OneOf values -> concatMap currentScopeGlobals values
      Single _ -> []
      Repeated value -> currentScopeGlobals value
      Subcommand _ -> []
      Validate value _ -> currentScopeGlobals value
      HelpFlag _ -> []
      Global _ -> [SomeOpts parser]
      Env {} -> []

containsCurrentGlobal :: Opts m a -> Bool
containsCurrentGlobal parser = case parser of
  Global _ -> True
  App f a -> containsCurrentGlobal f || containsCurrentGlobal a
  Alt values -> any containsCurrentGlobal values
  Defaulted _ value _ -> containsCurrentGlobal value
  AtMostOneOf values -> any containsCurrentGlobal values
  OneOf values -> any containsCurrentGlobal values
  Repeated value -> containsCurrentGlobal value
  Subcommand _ -> True
  Validate value _ -> containsCurrentGlobal value
  _ -> False

containsNonGlobalInput :: Opts m a -> Bool
containsNonGlobalInput parser = case parser of
  Pure _ -> False
  App f a -> containsNonGlobalInput f || containsNonGlobalInput a
  Alt values -> any containsNonGlobalInput values
  Defaulted _ value _ -> containsNonGlobalInput value
  AtMostOneOf values -> any containsNonGlobalInput values
  OneOf values -> any containsNonGlobalInput values
  Single _ -> True
  Repeated value -> containsNonGlobalInput value
  Subcommand _ -> True
  Validate value _ -> containsNonGlobalInput value
  HelpFlag _ -> False
  Global _ -> False
  Env {} -> True

commandParseNames :: Command m a -> [Text]
commandParseNames cmd = commandName cmd : fmap commandAliasName (commandAliases cmd)

commandDisplayNames :: Command m a -> [Text]
commandDisplayNames cmd = commandName cmd :
  [ commandAliasName value | value <- commandAliases cmd
  , not (commandAliasHidden value), commandAliasDeprecated value == Nothing ]

baseNames :: Maybe Text -> Maybe Char -> [OptAlias]
baseNames long short = catMaybes [longName <$> long, shortName <$> short]
 where
  longName value = OptAlias (LongName value) False Nothing
  shortName value = OptAlias (ShortName value) False Nothing

preserveGlobal :: Opts m a -> (Opts m a -> Opts m b) -> Opts m b
preserveGlobal (Global value) f = Global (f value)
preserveGlobal value f = f value

optVisibility :: Opt m a -> Visibility
optVisibility value = case value of
  RegularOpt _ _ _ visibility _ _ -> visibility
  OptionalValueOpt _ _ _ visibility _ _ -> visibility
  FlagOpt _ _ visibility _ -> visibility
  ArgumentOpt _ _ visibility _ -> visibility

localNames :: Opts m a -> [OptName]
localNames parser = case parser of
  Pure _ -> []
  App f a -> localNames f <> localNames a
  Alt values -> concatMap localNames values
  Defaulted _ value _ -> localNames value
  AtMostOneOf values -> concatMap localNames values
  OneOf values -> concatMap localNames values
  Single value -> optNames value
  Repeated value -> localNames value
  Subcommand _ -> []
  Validate value _ -> localNames value
  HelpFlag value -> localNames value
  Global value -> localNames value
  Env {} -> []

globalNames :: Opts m a -> [OptName]
globalNames parser = case parser of
  Global value -> localNames value
  App f a -> globalNames f <> globalNames a
  Alt values -> concatMap globalNames values
  Defaulted _ value _ -> globalNames value
  AtMostOneOf values -> concatMap globalNames values
  OneOf values -> concatMap globalNames values
  Repeated value -> globalNames value
  Validate value _ -> globalNames value
  _ -> []

optNames :: Opt m a -> [OptName]
optNames value = case value of
  RegularOpt names _ _ _ _ _ -> fmap aliasName names
  OptionalValueOpt names _ _ _ _ _ -> fmap aliasName names
  FlagOpt names _ _ _ -> fmap aliasName names
  ArgumentOpt {} -> []

dupes :: Ord a => [a] -> [a]
dupes = foldr pick [] . filter ((> 1) . length) . group . sort
 where
  pick (value : _) rest = value : rest
  pick [] rest = rest

tshow :: Show a => a -> Text
tshow = Text.pack . show

renderDefault :: Show a => a -> Text
renderDefault value = case Text.pack (show value) of
  "True" -> "true"
  "False" -> "false"
  shown
    | Text.length shown >= 2
    , Text.head shown == '"'
    , Text.last shown == '"' -> Text.dropEnd 1 (Text.drop 1 shown)
    | otherwise -> shown
