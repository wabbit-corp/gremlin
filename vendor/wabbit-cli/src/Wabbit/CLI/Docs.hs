-- SPDX-License-Identifier: MIT
module Wabbit.CLI.Docs
  ( renderMarkdown
  , renderManPage
  , ManPageOptions (..)
  , defaultManPageOptions
  , renderManPageWith
  ) where

import Data.Char (toUpper)
import Data.List (find)
import Data.Text (Text)
import qualified Data.Text as Text
import Wabbit.CLI.Schema (commandSchema)
import Wabbit.CLI.Types

data ManPageOptions = ManPageOptions
  { manPageSection :: Int
  , manPageDate :: Text
  , manPageSource :: Text
  }
  deriving stock (Eq, Show)

defaultManPageOptions :: ManPageOptions
defaultManPageOptions = ManPageOptions 1 "" "wabbit-cli"

renderMarkdown :: [Text] -> Command m a -> Either ParseIssue Text
renderMarkdown path cmd = toMarkdown <$> resolve path (commandSchema cmd)

renderManPage :: [Text] -> Int -> Text -> Text -> Command m a -> Either ParseIssue Text
renderManPage path manualSection date source cmd = do
  schema <- resolve path (commandSchema cmd)
  pure (toMan manualSection date source schema)

renderManPageWith :: [Text] -> ManPageOptions -> Command m a -> Either ParseIssue Text
renderManPageWith path options = renderManPage path (manPageSection options)
  (manPageDate options) (manPageSource options)

resolve :: [Text] -> CommandSchema -> Either ParseIssue CommandSchema
resolve [] schema = Right schema
resolve (segment : rest) schema = case find matches (schemaCommandSubcommands schema) of
  Nothing -> Left (UnknownSubcommand (Just segment)
    (fmap schemaCommandName (schemaCommandSubcommands schema)) Nothing [])
  Just child -> resolve rest child
 where
  matches child = schemaCommandName child == segment || any ((== segment) . schemaCommandAliasName) (schemaCommandAliases child)

toMarkdown :: CommandSchema -> Text
toMarkdown schema = Text.intercalate "\n\n" (filter (not . Text.null)
  [ "# " <> markdownText (schemaCommandName schema)
  , markdownText (schemaCommandHeader schema)
  , aliasesMarkdown (schemaCommandAliases schema)
  , section "Usage" (Text.intercalate "\n" (fmap (\value -> fence "text" value) (schemaCommandUsage schema)))
  , itemsSection "Arguments" (fmap positionalMarkdown (schemaCommandPositionals schema))
  , itemsSection "Options" (fmap optionMarkdown (visibleOptions (schemaCommandOptions schema)))
  , itemsSection "Global Options" (fmap optionMarkdown (visibleOptions (schemaCommandGlobalOptions schema)))
  , itemsSection "Environment" (fmap environmentMarkdown (schemaCommandEnvironment schema))
  , exclusiveMarkdown (schemaCommandExclusiveGroups schema)
  , subcommandsMarkdown (schemaCommandSubcommands schema)
  , suggestionsMarkdown schema
  ])

aliasesMarkdown :: [CommandAliasSchema] -> Text
aliasesMarkdown values = itemsSection "Aliases"
  [ code (schemaCommandAliasName value) <> markdownDeprecationSuffix (schemaCommandAliasDeprecation value)
  | value <- values, not (schemaCommandAliasHidden value)]

positionalMarkdown :: PositionalSchema -> Text
positionalMarkdown (PositionalSchema metavar helpText _ repeated _) =
  code ("<" <> metavar <> ">" <> if repeated then "..." else "") <> ": "
    <> markdownText (maybe "Positional argument." id helpText)

optionMarkdown :: OptionSchema -> Text
optionMarkdown value = code (optionLabel value) <> ": " <> markdownText (schemaOptionHelp value)
  <> maybe "" (\fallback -> " Default: " <> code fallback <> ".") (schemaOptionDefault value)
  <> maybe "" ((" " <>) . markdownDeprecationSentence "Deprecated.") (schemaOptionDeprecation value)
  <> Text.concat [maybe "" ((" " <>) . markdownDeprecationSentence
        ("Alias " <> code (schemaAliasToken alias) <> " is deprecated.")) (schemaAliasDeprecation alias)
    | alias <- schemaOptionAliases value, not (schemaAliasHidden alias)]

environmentMarkdown :: EnvironmentSchema -> Text
environmentMarkdown (EnvironmentSchema name helpText metavar repeated) =
  code (name <> "=<" <> metavar <> ">" <> if repeated then "..." else "") <> ": " <> markdownText helpText

exclusiveMarkdown :: [ExclusiveGroupSchema] -> Text
exclusiveMarkdown values = itemsSection "Exclusive Groups"
  [ (if required then "Exactly one of: " else "At most one of: ")
      <> Text.intercalate ", " [code member | ExclusiveMemberSchema member <- members]
  | ExclusiveGroupSchema required members <- values]

subcommandsMarkdown :: [CommandSchema] -> Text
subcommandsMarkdown values = itemsSection "Subcommands"
  [ code (schemaCommandName value) <> aliasSuffix value <> ": " <> markdownText (schemaCommandHeader value)
  | value <- values]
 where
  aliasSuffix value = case [schemaCommandAliasName alias | alias <- schemaCommandAliases value
      , not (schemaCommandAliasHidden alias)] of
    [] -> ""
    aliases -> " (aliases: " <> Text.intercalate ", " (fmap code aliases) <> ")"

suggestionsMarkdown :: CommandSchema -> Text
suggestionsMarkdown schema = itemsSection "Value Suggestions"
  ( [ code (schemaOptionCanonical option) <> ": " <> Text.intercalate ", " (fmap (code . candidateValueSchema) candidates)
  | option <- schemaCommandOptions schema <> schemaCommandGlobalOptions schema
  , Just (CompletionSchema SchemaStatic candidates _) <- [schemaOptionCompletion option]
  , not (null candidates)]
  <> [code ("<" <> metavar <> ">#" <> tshow index) <> ": "
        <> Text.intercalate ", " (fmap (code . candidateValueSchema) candidates)
     | (index, PositionalSchema metavar _ _ _ completion) <- zip [(0 :: Int) ..] (schemaCommandPositionals schema)
     , Just (CompletionSchema SchemaStatic candidates _) <- [completion]
     , not (null candidates)] )
 where
  candidateValueSchema (CompletionCandidateSchema value _ _ _) = value

section :: Text -> Text -> Text
section _ "" = ""
section title body = "## " <> title <> "\n\n" <> body

itemsSection :: Text -> [Text] -> Text
itemsSection _ [] = ""
itemsSection title values = section title (Text.unlines (fmap ("- " <>) values) & Text.stripEnd)

visibleOptions :: [OptionSchema] -> [OptionSchema]
visibleOptions = filter ((/= Hidden) . schemaOptionVisibility)

optionLabel :: OptionSchema -> Text
optionLabel value = Text.intercalate ", "
  [ schemaAliasToken alias <> valueSuffix | alias <- displayAliases]
    <> if schemaOptionRepeated value then "..." else ""
 where
  displayAliases = filter (not . schemaAliasHidden) (schemaOptionAliases value)
  valueSuffix = case schemaOptionKind value of
    SchemaRequiredValue -> maybe "" (\meta -> " <" <> meta <> ">") (schemaOptionMetavar value)
    SchemaOptionalValue -> maybe "" (\meta -> "[=<" <> meta <> ">]") (schemaOptionMetavar value)
    _ -> ""

markdownDeprecationSuffix :: Maybe DeprecationSchema -> Text
markdownDeprecationSuffix Nothing = ""
markdownDeprecationSuffix (Just value) = " (" <> Text.intercalate "; " (filter (not . Text.null)
  [ "deprecated"
  , maybe "" (\replacement -> "use " <> code replacement <> " instead") (schemaDeprecationReplacement value)
  , maybe "" markdownText (schemaDeprecationMessage value)
  ]) <> ")"

markdownDeprecationSentence :: Text -> DeprecationSchema -> Text
markdownDeprecationSentence prefix value = sentence (prefix
  <> maybe "" (\replacement -> " Use " <> code replacement <> " instead.") (schemaDeprecationReplacement value))
  (fmap markdownText (schemaDeprecationMessage value))

markdownText :: Text -> Text
markdownText = Text.concatMap escape . singleLine
 where
  escape char | char `elem` ("\\`*_[]()#+!|>" :: String) = "\\" <> Text.singleton char
              | otherwise = Text.singleton char

code :: Text -> Text
code value = delimiter <> padding <> value <> padding <> delimiter
 where
  longest = longestBacktickRun value
  delimiter = Text.replicate (max 1 (longest + 1)) "`"
  padding = if "`" `Text.isPrefixOf` value || "`" `Text.isSuffixOf` value then " " else ""

fence :: Text -> Text -> Text
fence language value = delimiter <> language <> "\n" <> value <> "\n" <> delimiter
 where
  delimiter = Text.replicate (max 3 (longestBacktickRun value + 1)) "`"

toMan :: Int -> Text -> Text -> CommandSchema -> Text
toMan manualSection date source schema = Text.intercalate "\n" $
  [ ".TH " <> Text.map toUpper (schemaCommandName schema) <> " " <> tshow manualSection
      <> " " <> roffQuoted date <> " " <> roffQuoted source
  , ".SH NAME", roffText (schemaCommandName schema) <> " \\- " <> roffText (schemaCommandHeader schema)
  , ".SH SYNOPSIS"
  ] <> intersperseBreak (fmap roffText (schemaCommandUsage schema))
    <> [".SH DESCRIPTION", roffText (schemaCommandHeader schema)]
    <> manAliases (schemaCommandAliases schema)
    <> manOptions "ARGUMENTS" (fmap positionalMan (schemaCommandPositionals schema))
    <> manOptions "OPTIONS" (fmap optionMan (visibleOptions (schemaCommandOptions schema)))
    <> manOptions "GLOBAL OPTIONS" (fmap optionMan (visibleOptions (schemaCommandGlobalOptions schema)))
    <> manOptions "ENVIRONMENT" (fmap envMan (schemaCommandEnvironment schema))
    <> manExclusive (schemaCommandExclusiveGroups schema)
    <> manSubcommands (schemaCommandSubcommands schema)
    <> manSuggestions schema

manAliases :: [CommandAliasSchema] -> [Text]
manAliases aliases = case filter (not . schemaCommandAliasHidden) aliases of
  [] -> []
  visible -> ".SH ALIASES" : concat
    [[".TP", "\\fB" <> roffText (schemaCommandAliasName alias) <> "\\fR"
      , maybe "Command alias." (plainDeprecation "Deprecated alias.") (schemaCommandAliasDeprecation alias)]
    | alias <- visible]

manOptions :: Text -> [(Text, Text)] -> [Text]
manOptions _ [] = []
manOptions title values = (".SH " <> title) : concat [[".TP", "\\fB" <> roffText label <> "\\fR", roffText helpText] | (label, helpText) <- values]

positionalMan :: PositionalSchema -> (Text, Text)
positionalMan (PositionalSchema metavar helpText _ repeated _) =
  ("<" <> metavar <> ">" <> if repeated then "..." else "", maybe "Positional argument." id helpText)

optionMan :: OptionSchema -> (Text, Text)
optionMan value = (optionLabel value, Text.intercalate " " (filter (not . Text.null)
  ([schemaOptionHelp value]
  <> maybe [] (pure . plainDeprecation "Deprecated.") (schemaOptionDeprecation value)
  <> [plainDeprecation ("Alias `" <> schemaAliasToken alias <> "` is deprecated.") deprecation
     | alias <- schemaOptionAliases value, not (schemaAliasHidden alias)
     , Just deprecation <- [schemaAliasDeprecation alias]])))

envMan :: EnvironmentSchema -> (Text, Text)
envMan (EnvironmentSchema name helpText metavar repeated) =
  (name <> "=<" <> metavar <> ">" <> if repeated then "..." else "", helpText)

manSuggestions :: CommandSchema -> [Text]
manSuggestions schema = manOptions "VALUE SUGGESTIONS"
  ([(schemaOptionCanonical option, Text.intercalate ", " [value | CompletionCandidateSchema value _ _ _ <- candidates])
  | option <- schemaCommandOptions schema <> schemaCommandGlobalOptions schema
  , Just (CompletionSchema SchemaStatic candidates _) <- [schemaOptionCompletion option], not (null candidates)]
  <> [("<" <> metavar <> ">#" <> tshow index
      , Text.intercalate ", " [value | CompletionCandidateSchema value _ _ _ <- candidates])
     | (index, PositionalSchema metavar _ _ _ completion) <- zip [(0 :: Int) ..] (schemaCommandPositionals schema)
     , Just (CompletionSchema SchemaStatic candidates _) <- [completion]
     , not (null candidates)])

manExclusive :: [ExclusiveGroupSchema] -> [Text]
manExclusive values = manOptions "EXCLUSIVE GROUPS"
  [(if required then "Exactly one of" else "At most one of"
    , Text.intercalate ", " [member | ExclusiveMemberSchema member <- members])
  | ExclusiveGroupSchema required members <- values]

manSubcommands :: [CommandSchema] -> [Text]
manSubcommands values = manOptions "SUBCOMMANDS"
  [(schemaCommandName value, schemaCommandHeader value) | value <- values]

intersperseBreak :: [Text] -> [Text]
intersperseBreak [] = []
intersperseBreak (value : values) = value : concatMap (\next -> [".br", next]) values

longestBacktickRun :: Text -> Int
longestBacktickRun = snd . Text.foldl' step (0, 0)
 where
  step (current, longest) char
    | char == '`' = let next = current + 1 in (next, max longest next)
    | otherwise = (0, longest)

plainDeprecation :: Text -> DeprecationSchema -> Text
plainDeprecation prefix value = sentence (prefix
  <> maybe "" (\replacement -> " Use " <> replacement <> " instead.") (schemaDeprecationReplacement value))
  (schemaDeprecationMessage value)

sentence :: Text -> Maybe Text -> Text
sentence prefix Nothing = Text.strip prefix
sentence prefix (Just message) =
  let before = if "." `Text.isSuffixOf` prefix then prefix <> " " else prefix <> ". "
      after = if "." `Text.isSuffixOf` message then message else message <> "."
  in Text.strip (before <> after)

roffText :: Text -> Text
roffText value = escapeLine (Text.replace "-" "\\-" (Text.replace "\\" "\\\\" (singleLine value)))
 where
  escapeLine line | "." `Text.isPrefixOf` line || "'" `Text.isPrefixOf` line = "\\&" <> line
                  | otherwise = line

roffQuoted :: Text -> Text
roffQuoted value = "\"" <> Text.replace "\"" "\\\""
  (Text.replace "\\" "\\\\" (singleLine value)) <> "\""

singleLine :: Text -> Text
singleLine = Text.intercalate " " . fmap Text.strip . Text.splitOn "\n"
  . Text.replace "\r" "\n" . Text.replace "\r\n" "\n"

tshow :: Show a => a -> Text
tshow = Text.pack . show

(&) :: a -> (a -> b) -> b
value & f = f value
