{-# LANGUAGE GADTs #-}

-- SPDX-License-Identifier: MIT
module Wabbit.CLI.Schema
  ( commandSchema
  , schemaJson
  ) where

import Data.Aeson (encode)
import Data.Aeson.Encode.Pretty (encodePretty)
import qualified Data.ByteString.Lazy as LazyByteString
import Data.List (nubBy)
import Data.Text (Text)
import qualified Data.Text.Encoding as Text
import Wabbit.CLI.Opts (currentScopeGlobals, immediateSubcommands)
import Wabbit.CLI.Types
import Wabbit.CLI.Usage (renderUsage, usageForPath)

commandSchema :: Command m a -> CommandSchema
commandSchema cmd = buildSchema [] [commandName cmd] cmd

schemaJson :: Bool -> Command m a -> Text
schemaJson pretty cmd = Text.decodeUtf8 (LazyByteString.toStrict ((if pretty then encodePretty else encode) (commandSchema cmd)))

buildSchema :: [SomeOpts m] -> [Text] -> Command m a -> CommandSchema
buildSchema inherited canonicalPath cmd = CommandSchema
  { schemaCommandName = commandName cmd
  , schemaCommandHeader = commandHeader cmd
  , schemaCommandAliases = fmap commandAliasSchema (commandAliases cmd)
  , schemaCommandUsage = fmap renderUsage (usageForPath canonicalPath cmd inherited)
  , schemaCommandHelpFlag = commandHelpFlag cmd
  , schemaCommandOptions = unique (localOptions False (commandOptions cmd) <> builtinHelp)
  , schemaCommandGlobalOptions = unique (concatMap someOptions inherited <> globalOptions (commandOptions cmd))
  , schemaCommandPositionals = positionals False (commandOptions cmd)
  , schemaCommandEnvironment = environments False (commandOptions cmd)
  , schemaCommandExclusiveGroups = exclusiveGroups (commandOptions cmd)
  , schemaCommandSubcommands = [buildSchema
      (inherited <> currentScopeGlobals (commandOptions cmd))
      (canonicalPath <> [commandName child]) child
      | SomeCommand child <- immediateSubcommands (commandOptions cmd)]
  }
 where
  unique = nubBy (\a b -> schemaOptionCanonical a == schemaOptionCanonical b)
  someOptions (SomeOpts value) = allOptions False True value
  builtinHelp = [OptionSchema "--help" SchemaBuiltinHelp "Display this help text." Nothing HelpOnly False False
    [AliasSchema "--help" False Nothing, AliasSchema "-h" False Nothing] Nothing Nothing Nothing | commandHelpFlag cmd]

localOptions :: Bool -> Opts m a -> [OptionSchema]
localOptions repeated parser = case parser of
  Pure _ -> []
  App f a -> localOptions repeated f <> localOptions repeated a
  Alt values -> concatMap (localOptions repeated) values
  Defaulted rendered value _ -> attachDefault rendered (localOptions repeated value)
  AtMostOneOf values -> concatMap (localOptions repeated) values
  OneOf values -> concatMap (localOptions repeated) values
  Single value -> maybe [] (: []) (optionSchema repeated False value)
  Repeated value -> localOptions True value
  Subcommand _ -> []
  Validate value _ -> localOptions repeated value
  HelpFlag _ -> []
  Global _ -> []
  Env {} -> []

allOptions :: Bool -> Bool -> Opts m a -> [OptionSchema]
allOptions repeated globalValue parser = case parser of
  Pure _ -> []
  App f a -> allOptions repeated globalValue f <> allOptions repeated globalValue a
  Alt values -> concatMap (allOptions repeated globalValue) values
  Defaulted rendered value _ -> attachDefault rendered (allOptions repeated globalValue value)
  AtMostOneOf values -> concatMap (allOptions repeated globalValue) values
  OneOf values -> concatMap (allOptions repeated globalValue) values
  Single value -> maybe [] (: []) (optionSchema repeated globalValue value)
  Repeated value -> allOptions True globalValue value
  Subcommand _ -> []
  Validate value _ -> allOptions repeated globalValue value
  HelpFlag _ -> []
  Global value -> allOptions repeated True value
  Env {} -> []

globalOptions :: Opts m a -> [OptionSchema]
globalOptions parser = case parser of
  Global value -> allOptions False True value
  App f a -> globalOptions f <> globalOptions a
  Alt values -> concatMap globalOptions values
  Defaulted rendered value _ -> attachDefault rendered (globalOptions value)
  AtMostOneOf values -> concatMap globalOptions values
  OneOf values -> concatMap globalOptions values
  Repeated value -> fmap (\schema -> schema { schemaOptionRepeated = True }) (globalOptions value)
  Validate value _ -> globalOptions value
  _ -> []

optionSchema :: Bool -> Bool -> Opt m a -> Maybe OptionSchema
optionSchema repeated globalValue value = case value of
  RegularOpt aliases metavar helpText visibility completion deprecation ->
    Just (make aliases SchemaRequiredValue helpText (Just metavar) visibility completion deprecation)
  OptionalValueOpt aliases metavar helpText visibility completion deprecation ->
    Just (make aliases SchemaOptionalValue helpText (Just metavar) visibility completion deprecation)
  FlagOpt aliases helpText visibility deprecation ->
    Just (make aliases SchemaFlag helpText Nothing visibility Nothing deprecation)
  ArgumentOpt {} -> Nothing
 where
  make aliases kind helpText metavar visibility completion deprecation = OptionSchema
    (case aliases of first : _ -> showOptName (aliasName first); [] -> "<option>") kind helpText metavar
    visibility globalValue repeated (fmap aliasSchema aliases) (completionSchema <$> completion)
    (deprecationSchema <$> deprecation) Nothing

attachDefault :: Text -> [OptionSchema] -> [OptionSchema]
attachDefault rendered [value] = [value {schemaOptionDefault = Just rendered}]
attachDefault _ values = values

positionals :: Bool -> Opts m a -> [PositionalSchema]
positionals repeated parser = case parser of
  Pure _ -> []
  App f a -> positionals repeated f <> positionals repeated a
  Alt values -> sameShape (fmap (positionals repeated) (filterNotPure values))
  Defaulted _ value _ -> positionals repeated value
  AtMostOneOf values -> sameShape (fmap (positionals repeated) (filterNotPure values))
  OneOf values -> sameShape (fmap (positionals repeated) (filterNotPure values))
  Single (ArgumentOpt metavar helpText visibility completion) ->
    [PositionalSchema metavar helpText visibility repeated (completionSchema <$> completion)]
  Single _ -> []
  Repeated value -> positionals True value
  Subcommand _ -> []
  Validate value _ -> positionals repeated value
  HelpFlag _ -> []
  Global value -> positionals repeated value
  Env {} -> []
 where
  filterNotPure = filter (not . isPure)
  sameShape [] = []
  sameShape (first : rest) | all (== first) rest = first
  sameShape _ = []

isPure :: Opts m a -> Bool
isPure (Pure _) = True
isPure _ = False

environments :: Bool -> Opts m a -> [EnvironmentSchema]
environments repeated parser = case parser of
  Pure _ -> []
  App f a -> environments repeated f <> environments repeated a
  Alt values -> concatMap (environments repeated) values
  Defaulted _ value _ -> environments repeated value
  AtMostOneOf values -> concatMap (environments repeated) values
  OneOf values -> concatMap (environments repeated) values
  Single _ -> []
  Repeated value -> environments True value
  Subcommand _ -> []
  Validate value _ -> environments repeated value
  HelpFlag _ -> []
  Global value -> environments repeated value
  Env name helpText metavar -> [EnvironmentSchema name helpText metavar repeated]

exclusiveGroups :: Opts m a -> [ExclusiveGroupSchema]
exclusiveGroups parser = case parser of
  AtMostOneOf values -> ExclusiveGroupSchema False (uniqueMembers (concatMap exclusiveMembers values))
    : concatMap exclusiveGroups values
  OneOf values -> ExclusiveGroupSchema True (uniqueMembers (concatMap exclusiveMembers values))
    : concatMap exclusiveGroups values
  App f a -> exclusiveGroups f <> exclusiveGroups a
  Alt values -> concatMap exclusiveGroups values
  Defaulted _ value _ -> exclusiveGroups value
  Validate value _ -> exclusiveGroups value
  Global value -> exclusiveGroups value
  _ -> []
 where
  uniqueMembers = nubBy (\(ExclusiveMemberSchema a) (ExclusiveMemberSchema b) -> a == b)

exclusiveMembers :: Opts m a -> [ExclusiveMemberSchema]
exclusiveMembers parser = case parser of
  Pure _ -> []
  App f a -> exclusiveMembers f <> exclusiveMembers a
  Alt values -> concatMap exclusiveMembers values
  Defaulted _ value _ -> exclusiveMembers value
  AtMostOneOf values -> concatMap exclusiveMembers values
  OneOf values -> concatMap exclusiveMembers values
  Single value -> [ExclusiveMemberSchema (optCanonical value)]
  Repeated value -> fmap (\(ExclusiveMemberSchema member) -> ExclusiveMemberSchema (member <> "...")) (exclusiveMembers value)
  Subcommand cmd -> [ExclusiveMemberSchema (commandName cmd)]
  Validate value _ -> exclusiveMembers value
  HelpFlag _ -> []
  Global value -> exclusiveMembers value
  Env name _ metavar -> [ExclusiveMemberSchema (name <> "=<" <> metavar <> ">")]

optCanonical :: Opt m a -> Text
optCanonical value = case value of
  ArgumentOpt metavar _ _ _ -> "<" <> metavar <> ">"
  RegularOpt aliases _ _ _ _ _ -> firstName aliases
  OptionalValueOpt aliases _ _ _ _ _ -> firstName aliases
  FlagOpt aliases _ _ _ -> firstName aliases
 where
  firstName (first : _) = showOptName (aliasName first)
  firstName [] = "<option>"

completionSchema :: CompletionSpec m -> CompletionSchema
completionSchema value = case value of
  CompleteFiles -> CompletionSchema SchemaFiles [] Nothing
  CompleteDirectories -> CompletionSchema SchemaDirectories [] Nothing
  CompleteStatic candidates -> CompletionSchema SchemaStatic (fmap candidateSchema candidates) Nothing
  CompleteDynamic filterPrefix _ -> CompletionSchema SchemaDynamic [] (Just filterPrefix)

candidateSchema :: CompletionCandidate -> CompletionCandidateSchema
candidateSchema value = CompletionCandidateSchema (candidateValue value) (candidateHelp value)
  (candidateKind value) (candidateMetadata value)

deprecationSchema :: Deprecation -> DeprecationSchema
deprecationSchema value = DeprecationSchema (deprecationMessage value) (deprecationReplacement value)

aliasSchema :: OptAlias -> AliasSchema
aliasSchema value = AliasSchema (showOptName (aliasName value)) (aliasHidden value)
  (deprecationSchema <$> aliasDeprecated value)

commandAliasSchema :: CommandAlias -> CommandAliasSchema
commandAliasSchema value = CommandAliasSchema (commandAliasName value) (commandAliasHidden value)
  (deprecationSchema <$> commandAliasDeprecated value)
