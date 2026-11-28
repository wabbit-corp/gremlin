{-# LANGUAGE DeriveFunctor #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE RankNTypes #-}

-- SPDX-License-Identifier: MIT
module Wabbit.CLI.Types
  ( Validation (..)
  , valid
  , invalid
  , mapIssues
  , flatMapValidation
  , ParseIssue (..)
  , issueMessage
  , ParseResult
  , Visibility (..)
  , Deprecation (..)
  , OptName (..)
  , showOptName
  , OptAlias (..)
  , longAlias
  , shortAlias
  , singleDashAlias
  , longAliasWith
  , shortAliasWith
  , singleDashAliasWith
  , commandAlias
  , CommandAlias (..)
  , CompletionCandidate (..)
  , CompletionTarget (..)
  , CompletionContext (..)
  , CompletionSpec (..)
  , Argument (..)
  , OptionalArg (..)
  , Opt (..)
  , Opts (..)
  , Command (..)
  , SomeCommand (..)
  , SomeOpts (..)
  , CompletionArity (..)
  , CompletionShell (..)
  , CompletionRenderMode (..)
  , CompletionRequest (..)
  , CompletionArtifact (..)
  , CompletionExclusiveGroup (..)
  , CompletionOption (..)
  , CompletionPositional (..)
  , CompletionCommand (..)
  , ParseConfig (..)
  , defaultParseConfig
  , CommandParseOutcome (..)
  , CommandDispatch (..)
  , RunChannels (..)
  , Usage (..)
  , UsageExpr (..)
  , DeprecationSchema (..)
  , AliasSchema (..)
  , CommandAliasSchema (..)
  , OptionKind (..)
  , CompletionSchemaKind (..)
  , CompletionCandidateSchema (..)
  , CompletionSchema (..)
  , OptionSchema (..)
  , PositionalSchema (..)
  , EnvironmentSchema (..)
  , ExclusiveMemberSchema (..)
  , ExclusiveGroupSchema (..)
  , CommandSchema (..)
  ) where

import Control.Applicative (Alternative (..))
import Data.Aeson (ToJSON (..), object, (.=))
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text
import GHC.Generics (Generic)

-- | Validation retains non-fatal success issues (notably deprecations) and a
-- non-empty, structured failure.  Its applicative instance accumulates
-- independent failures; the command interpreter deliberately uses commitment
-- aware, fail-fast sequencing where shared argv consumption makes accumulation
-- dishonest.
data Validation e a
  = Failure (NonEmpty e)
  | Success a [e]
  deriving stock (Eq, Show, Functor)

instance Applicative (Validation e) where
  pure a = Success a []
  Success f e1 <*> Success a e2 = Success (f a) (e1 <> e2)
  Failure e1 <*> Failure e2 = Failure (e1 <> e2)
  Failure e <*> Success _ warnings = Failure (appendNE e warnings)
  Success _ warnings <*> Failure e = Failure (prependNE warnings e)

valid :: a -> Validation e a
valid a = Success a []

invalid :: NonEmpty e -> Validation e a
invalid = Failure

mapIssues :: (e -> f) -> Validation e a -> Validation f a
mapIssues f (Failure es) = Failure (fmap f es)
mapIssues f (Success a es) = Success a (fmap f es)

-- | Sequential validation is deliberately named instead of providing a Monad
-- instance: its short-circuiting composition is different from the lawful,
-- accumulating Applicative composition above.
flatMapValidation :: Validation e a -> (a -> Validation e b) -> Validation e b
flatMapValidation (Failure issues) _ = Failure issues
flatMapValidation (Success value warnings) next = case next value of
  Failure issues -> Failure (prependNE warnings issues)
  Success result moreWarnings -> Success result (warnings <> moreWarnings)

appendNE :: NonEmpty a -> [a] -> NonEmpty a
appendNE (first :| rest) suffix = first :| (rest <> suffix)

prependNE :: [a] -> NonEmpty a -> NonEmpty a
prependNE [] values = values
prependNE prefix (first :| rest) = case prefix <> (first : rest) of
  value : values -> value :| values
  [] -> first :| rest

data ParseIssue
  = NoMatchingInput
  | InvalidValue Text Text
  | InvalidOptionValue Text Text Text [Text]
  | InvalidArgumentValue Text Text Text [Text]
  | InvalidEnvironmentValue Text Text Text [Text]
  | ValidationFailed Text
  | MissingExclusiveInput [Text]
  | MutuallyExclusiveInputs [Text]
  | MissingOption Text
  | MissingOptionValue Text
  | UnexpectedOptionValue Text Text
  | MissingArgument Text
  | MissingEnvironment Text
  | UnexpectedArgument Text
  | UnexpectedOption Text
  | UnknownOption Text (Maybe Text)
  | DuplicateOption Text
  | DeprecatedOptionAlias Text (Maybe Text) (Maybe Text)
  | DeprecatedOption Text (Maybe Text) (Maybe Text)
  | UnknownSubcommand (Maybe Text) [Text] (Maybe Text) [Text]
  | DeprecatedSubcommandAlias Text (Maybe Text) (Maybe Text)
  | HelpRequested [Text]
  | InvalidCompletionRequest Text
  | SchemaViolation Text
  deriving stock (Eq, Ord, Show, Generic)

issueMessage :: ParseIssue -> Text
issueMessage issue = case issue of
  NoMatchingInput -> "No parser branch matched the supplied input"
  InvalidValue expected input -> "Invalid " <> expected <> ": " <> input
  InvalidOptionValue option expected input _ ->
    "Invalid value for " <> option <> ": expected " <> expected <> ", got " <> input
  InvalidArgumentValue metavar expected input _ ->
    "Invalid value for <" <> metavar <> ">: expected " <> expected <> ", got " <> input
  InvalidEnvironmentValue name expected input _ ->
    "Invalid value for environment " <> name <> ": expected " <> expected <> ", got " <> input
  ValidationFailed detail -> detail
  MissingExclusiveInput choices -> "One of these inputs is required: " <> comma choices
  MutuallyExclusiveInputs choices -> "Inputs are mutually exclusive: " <> comma choices
  MissingOption option -> "Missing required option: " <> option
  MissingOptionValue option -> "Missing value for option: " <> option
  UnexpectedOptionValue option value -> "Option does not take a value: " <> option <> "=" <> value
  MissingArgument metavar -> "Missing required argument: <" <> metavar <> ">"
  MissingEnvironment name -> "Missing required environment variable: " <> name
  UnexpectedArgument value -> "Unexpected argument: " <> value
  UnexpectedOption option -> "Unexpected option: " <> option
  UnknownOption option suggestion ->
    "Unknown option: " <> option <> maybe "" (". Did you mean: " <>) suggestion <> maybe "" (const "?") suggestion
  DuplicateOption option -> "Option may only be specified once: " <> option
  DeprecatedOptionAlias option replacement detail -> deprecated "Option alias" option replacement detail
  DeprecatedOption option replacement detail -> deprecated "Option" option replacement detail
  UnknownSubcommand actual expected suggestion _ ->
    maybe "Expected one of: " ("Unknown subcommand: " <>) actual
      <> maybe "" (const ". Expected one of: ") actual <> comma expected
      <> maybe "" (". Did you mean: " <>) suggestion <> maybe "" (const "?") suggestion
  DeprecatedSubcommandAlias name replacement detail -> deprecated "Subcommand alias" name replacement detail
  HelpRequested path -> if null path then "Help requested" else "Help requested for: " <> spaced path
  InvalidCompletionRequest detail -> "Invalid completion request: " <> detail
  SchemaViolation detail -> "Invalid command schema: " <> detail
 where
  comma = foldText ", "
  spaced = foldText " "
  deprecated kind token replacement detail = kind <> " is deprecated: " <> token
    <> maybe "" (". Use " <>) replacement <> maybe "" (const " instead.") replacement
    <> case (replacement, detail) of
      (_, Nothing) -> ""
      (Nothing, Just message) -> ". " <> message
      (Just _, Just message) -> " " <> message
  foldText _ [] = ""
  foldText separator (x : xs) = foldl (\a b -> a <> separator <> b) x xs

type ParseResult = Validation ParseIssue

data Visibility = Normal | HelpOnly | Hidden
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)
instance ToJSON Visibility

data Deprecation = Deprecation
  { deprecationMessage :: Maybe Text
  , deprecationReplacement :: Maybe Text
  }
  deriving stock (Eq, Ord, Show, Generic)

data OptName = LongName Text | ShortName Char | SingleDashName Text
  deriving stock (Eq, Ord, Show, Generic)

showOptName :: OptName -> Text
showOptName (LongName name) = "--" <> name
showOptName (ShortName name) = "-" <> Data.Text.singleton name
showOptName (SingleDashName name) = "-" <> name

data OptAlias = OptAlias
  { aliasName :: OptName
  , aliasHidden :: Bool
  , aliasDeprecated :: Maybe Deprecation
  }
  deriving stock (Eq, Ord, Show, Generic)

longAlias :: Text -> OptAlias
longAlias name = OptAlias (LongName name) False Nothing

shortAlias :: Char -> OptAlias
shortAlias name = OptAlias (ShortName name) False Nothing

-- | A multi-character option introduced by one dash, for established
-- compiler-driver spellings such as @-Wall@ and @-Wno-unused@. Unlike a short
-- cluster, the name is matched atomically.
singleDashAlias :: Text -> OptAlias
singleDashAlias name = OptAlias (SingleDashName name) False Nothing

longAliasWith :: Text -> Bool -> Maybe Deprecation -> OptAlias
longAliasWith name hidden deprecation = OptAlias (LongName name) hidden deprecation

shortAliasWith :: Char -> Bool -> Maybe Deprecation -> OptAlias
shortAliasWith name hidden deprecation = OptAlias (ShortName name) hidden deprecation

singleDashAliasWith :: Text -> Bool -> Maybe Deprecation -> OptAlias
singleDashAliasWith name hidden deprecation = OptAlias (SingleDashName name) hidden deprecation

data CommandAlias = CommandAlias
  { commandAliasName :: Text
  , commandAliasHidden :: Bool
  , commandAliasDeprecated :: Maybe Deprecation
  }
  deriving stock (Eq, Ord, Show, Generic)

commandAlias :: Text -> Bool -> Maybe Deprecation -> CommandAlias
commandAlias = CommandAlias

data CompletionCandidate = CompletionCandidate
  { candidateValue :: Text
  , candidateHelp :: Maybe Text
  , candidateKind :: Maybe Text
  , candidateMetadata :: Map.Map Text Text
  }
  deriving stock (Eq, Ord, Show, Generic)

data CompletionTarget
  = OptionValue Text
  | PositionalValue Int Text Bool
  deriving stock (Eq, Ord, Show, Generic)

data CompletionContext = CompletionContext
  { contextCommandPath :: [Text]
  , contextWords :: [Text]
  , contextCurrentIndex :: Int
  , contextCurrentWord :: Text
  , contextEnvironment :: Map.Map Text Text
  , contextTarget :: CompletionTarget
  }
  deriving stock (Eq, Show, Generic)

data CompletionSpec m
  = CompleteFiles
  | CompleteDirectories
  | CompleteStatic [CompletionCandidate]
  | CompleteDynamic Bool (CompletionContext -> m [CompletionCandidate])

data Argument m a = Argument
  { argumentExpected :: Text
  , argumentDefaultMetavar :: Text
  , argumentCompletion :: Maybe (CompletionSpec m)
  , argumentParse :: Text -> m (ParseResult a)
  }

data OptionalArg a = PresentNoArg | Present a
  deriving stock (Eq, Ord, Show, Functor)

data Opt m a where
  RegularOpt :: [OptAlias] -> Text -> Text -> Visibility -> Maybe (CompletionSpec m) -> Maybe Deprecation -> Opt m Text
  OptionalValueOpt :: [OptAlias] -> Text -> Text -> Visibility -> Maybe (CompletionSpec m) -> Maybe Deprecation -> Opt m (OptionalArg Text)
  FlagOpt :: [OptAlias] -> Text -> Visibility -> Maybe Deprecation -> Opt m ()
  ArgumentOpt :: Text -> Maybe Text -> Visibility -> Maybe (CompletionSpec m) -> Opt m Text

data Opts m a where
  Pure :: a -> Opts m a
  App :: Opts m (a -> b) -> Opts m a -> Opts m b
  Alt :: [Opts m a] -> Opts m a
  Defaulted :: Text -> Opts m a -> a -> Opts m a
  AtMostOneOf :: [Opts m (Maybe a)] -> Opts m (Maybe a)
  OneOf :: [Opts m (Maybe a)] -> Opts m a
  Single :: Opt m a -> Opts m a
  Repeated :: Opts m a -> Opts m [a]
  Subcommand :: Command m a -> Opts m a
  Validate :: Opts m a -> (a -> m (ParseResult b)) -> Opts m b
  HelpFlag :: Opts m () -> Opts m a
  Global :: Opts m a -> Opts m a
  Env :: Text -> Text -> Text -> Opts m Text

instance Functor (Opts m) where
  fmap f value = case value of
    Global nested -> Global (App (Pure f) nested)
    _ -> App (Pure f) value

instance Applicative (Opts m) where
  pure = Pure
  (<*>) = App

instance Alternative (Opts m) where
  empty = Alt []
  Alt [] <|> right = right
  left <|> Alt [] = left
  Alt left <|> Alt right = Alt (left <> right)
  Alt left <|> right = Alt (left <> [right])
  left <|> Alt right = Alt (left : right)
  left <|> right = Alt [left, right]
  many = Repeated
  some value = (:) <$> value <*> Repeated value

data Command m a = Command
  { commandName :: Text
  , commandHeader :: Text
  , commandOptions :: Opts m a
  , commandAliases :: [CommandAlias]
  , commandHelpFlag :: Bool
  }

data SomeCommand m where
  SomeCommand :: Command m a -> SomeCommand m

data SomeOpts m where
  SomeOpts :: Opts m a -> SomeOpts m

data CompletionArity = CompletionFlag | CompletionRequired | CompletionOptional
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)

data CompletionShell = Bash | Fish | Zsh
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)

data CompletionRenderMode = StaticCompletions | RuntimeCallbacks
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)

data CompletionRequest = CompletionRequest
  { completionWords :: [Text]
  , completionCurrentIndex :: Int
  }
  deriving stock (Eq, Ord, Show, Generic)

data CompletionArtifact = CompletionArtifact
  { artifactShell :: CompletionShell
  , artifactFileName :: FilePath
  , artifactContent :: Text
  , artifactSuggestedInstallPath :: FilePath
  }
  deriving stock (Eq, Show, Generic)

data CompletionExclusiveGroup = CompletionExclusiveGroup
  { completionExclusiveAliases :: [Text]
  , completionExclusiveRequired :: Bool
  }
  deriving stock (Eq, Ord, Show, Generic)

data CompletionOption m = CompletionOption
  { completionAliases :: [Text]
  , completionParseAliases :: [Text]
  , completionHelp :: Text
  , completionArity :: CompletionArity
  , completionValueSpec :: Maybe (CompletionSpec m)
  , completionExclusiveGroup :: Maybe Int
  , completionRepeated :: Bool
  , completionGlobal :: Bool
  }

data CompletionPositional m = CompletionPositional
  { completionPositionalMetavar :: Text
  , completionPositionalSpec :: Maybe (CompletionSpec m)
  , completionPositionalRepeated :: Bool
  }

data CompletionCommand m = CompletionCommand
  { completionCommandName :: Text
  , completionParseNames :: [Text]
  , completionNames :: [Text]
  , completionCommandHeader :: Text
  , completionOptions :: [CompletionOption m]
  , completionSubcommands :: [CompletionCommand m]
  , completionExclusiveGroups :: [CompletionExclusiveGroup]
  , completionPositionals :: [CompletionPositional m]
  }

data ParseConfig m = ParseConfig
  { parseEnvironment :: Map.Map Text Text }

defaultParseConfig :: Map.Map Text Text -> ParseConfig m
defaultParseConfig = ParseConfig

data CommandParseOutcome a
  = ParseOutcomeParsed a [ParseIssue]
  | ParseOutcomeHelp Text
  | ParseOutcomeFailure (NonEmpty ParseIssue)
  deriving stock (Eq, Show, Functor)

data CommandDispatch a
  = DispatchParsed a [ParseIssue]
  | DispatchHelp Text
  | DispatchCompletion Text
  | DispatchFailure (NonEmpty ParseIssue)
  deriving stock (Eq, Show, Functor)

data RunChannels m = RunChannels
  { writeStandardOutput :: Text -> m ()
  , writeStandardError :: Text -> m ()
  }

newtype Usage = Usage { usageExpr :: UsageExpr }
  deriving stock (Eq, Ord, Show, Generic)

data UsageExpr
  = UsageEmpty
  | UsageLiteral Text
  | UsageSequence [UsageExpr]
  | UsageAlternative [UsageExpr]
  | UsageOptional UsageExpr
  | UsageRepeated UsageExpr
  deriving stock (Eq, Ord, Show, Generic)

data DeprecationSchema = DeprecationSchema { schemaDeprecationMessage :: Maybe Text, schemaDeprecationReplacement :: Maybe Text }
  deriving stock (Eq, Show, Generic)
instance ToJSON DeprecationSchema where
  toJSON value = object ["message" .= schemaDeprecationMessage value, "replacement" .= schemaDeprecationReplacement value]

data AliasSchema = AliasSchema { schemaAliasToken :: Text, schemaAliasHidden :: Bool, schemaAliasDeprecation :: Maybe DeprecationSchema }
  deriving stock (Eq, Show, Generic)
instance ToJSON AliasSchema where
  toJSON value = object ["token" .= schemaAliasToken value, "hidden" .= schemaAliasHidden value, "deprecation" .= schemaAliasDeprecation value]

data CommandAliasSchema = CommandAliasSchema { schemaCommandAliasName :: Text, schemaCommandAliasHidden :: Bool, schemaCommandAliasDeprecation :: Maybe DeprecationSchema }
  deriving stock (Eq, Show, Generic)
instance ToJSON CommandAliasSchema where
  toJSON value = object ["name" .= schemaCommandAliasName value, "hidden" .= schemaCommandAliasHidden value, "deprecation" .= schemaCommandAliasDeprecation value]

data OptionKind = SchemaFlag | SchemaRequiredValue | SchemaOptionalValue | SchemaBuiltinHelp
  deriving stock (Eq, Show, Generic)
instance ToJSON OptionKind where
  toJSON value = toJSON (case value of
    SchemaFlag -> "FLAG"
    SchemaRequiredValue -> "REGULAR"
    SchemaOptionalValue -> "OPTIONAL_ARG"
    SchemaBuiltinHelp -> "BUILTIN_HELP" :: Text)

data CompletionSchemaKind = SchemaFiles | SchemaDirectories | SchemaStatic | SchemaDynamic
  deriving stock (Eq, Show, Generic)
instance ToJSON CompletionSchemaKind where
  toJSON value = toJSON (case value of
    SchemaFiles -> "FILES"
    SchemaDirectories -> "DIRECTORIES"
    SchemaStatic -> "STATIC"
    SchemaDynamic -> "DYNAMIC" :: Text)

data CompletionCandidateSchema = CompletionCandidateSchema Text (Maybe Text) (Maybe Text) (Map.Map Text Text)
  deriving stock (Eq, Show, Generic)
instance ToJSON CompletionCandidateSchema where
  toJSON (CompletionCandidateSchema value helpText kind metadata) = object
    ["value" .= value, "help" .= helpText, "kind" .= kind, "metadata" .= metadata]

data CompletionSchema = CompletionSchema CompletionSchemaKind [CompletionCandidateSchema] (Maybe Bool)
  deriving stock (Eq, Show, Generic)
instance ToJSON CompletionSchema where
  toJSON (CompletionSchema kind candidates filterPrefix) = object
    ["kind" .= kind, "candidates" .= candidates, "filterPrefix" .= filterPrefix]

data OptionSchema = OptionSchema
  { schemaOptionCanonical :: Text, schemaOptionKind :: OptionKind, schemaOptionHelp :: Text
  , schemaOptionMetavar :: Maybe Text, schemaOptionVisibility :: Visibility, schemaOptionGlobal :: Bool
  , schemaOptionRepeated :: Bool, schemaOptionAliases :: [AliasSchema], schemaOptionCompletion :: Maybe CompletionSchema
  , schemaOptionDeprecation :: Maybe DeprecationSchema, schemaOptionDefault :: Maybe Text
  } deriving stock (Eq, Show, Generic)
instance ToJSON OptionSchema where
  toJSON value = object
    [ "canonical" .= schemaOptionCanonical value, "kind" .= schemaOptionKind value
    , "help" .= schemaOptionHelp value, "metaVar" .= schemaOptionMetavar value
    , "visibility" .= visibilityText (schemaOptionVisibility value), "global" .= schemaOptionGlobal value
    , "repeated" .= schemaOptionRepeated value, "aliases" .= schemaOptionAliases value
    , "completion" .= schemaOptionCompletion value, "deprecation" .= schemaOptionDeprecation value
    , "default" .= schemaOptionDefault value ]

data PositionalSchema = PositionalSchema Text (Maybe Text) Visibility Bool (Maybe CompletionSchema)
  deriving stock (Eq, Show, Generic)
instance ToJSON PositionalSchema where
  toJSON (PositionalSchema metavar helpText visibility repeated completion) = object
    ["metaVar" .= metavar, "help" .= helpText, "visibility" .= visibilityText visibility
    , "repeated" .= repeated, "completion" .= completion]

data EnvironmentSchema = EnvironmentSchema Text Text Text Bool
  deriving stock (Eq, Show, Generic)
instance ToJSON EnvironmentSchema where
  toJSON (EnvironmentSchema name helpText metavar repeated) = object
    ["name" .= name, "help" .= helpText, "metaVar" .= metavar, "repeated" .= repeated]

data ExclusiveMemberSchema = ExclusiveMemberSchema Text
  deriving stock (Eq, Show, Generic)
instance ToJSON ExclusiveMemberSchema where
  toJSON (ExclusiveMemberSchema canonical) = object ["canonical" .= canonical]

data ExclusiveGroupSchema = ExclusiveGroupSchema Bool [ExclusiveMemberSchema]
  deriving stock (Eq, Show, Generic)
instance ToJSON ExclusiveGroupSchema where
  toJSON (ExclusiveGroupSchema required members) = object ["required" .= required, "members" .= members]

data CommandSchema = CommandSchema
  { schemaCommandName :: Text, schemaCommandHeader :: Text, schemaCommandAliases :: [CommandAliasSchema]
  , schemaCommandUsage :: [Text], schemaCommandHelpFlag :: Bool, schemaCommandOptions :: [OptionSchema]
  , schemaCommandGlobalOptions :: [OptionSchema], schemaCommandPositionals :: [PositionalSchema]
  , schemaCommandEnvironment :: [EnvironmentSchema], schemaCommandExclusiveGroups :: [ExclusiveGroupSchema]
  , schemaCommandSubcommands :: [CommandSchema]
  } deriving stock (Eq, Show, Generic)
instance ToJSON CommandSchema where
  toJSON value = object
    [ "name" .= schemaCommandName value, "header" .= schemaCommandHeader value
    , "aliases" .= schemaCommandAliases value, "usage" .= schemaCommandUsage value
    , "helpFlag" .= schemaCommandHelpFlag value, "options" .= schemaCommandOptions value
    , "globalOptions" .= schemaCommandGlobalOptions value, "positionals" .= schemaCommandPositionals value
    , "environment" .= schemaCommandEnvironment value, "exclusiveGroups" .= schemaCommandExclusiveGroups value
    , "subcommands" .= schemaCommandSubcommands value ]

visibilityText :: Visibility -> Text
visibilityText Normal = "Normal"
visibilityText HelpOnly = "HelpOnly"
visibilityText Hidden = "Hidden"
