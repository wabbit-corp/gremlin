module Gremlin.Config
  ( RepoConfig (..)
  , ConfigEntry (..)
  , defaultRepoConfig
  , allConfigKeys
  , currentKeyVersion
  , parseConfigCliValue
  , validateConfigEventValue
  , validateConfigCombination
  , applyConfigSetting
  , loadRepoConfig
  , loadSettingRevision
  , loadConfigEntries
  , resolveRelationKind
  , messageFormatText
  , parseMessageFormatText
  , onMutationText
  , parseOnMutationText
  , configKeyDefaultJson
  , configKeyEffectiveJson
  ) where

import Control.Monad (foldM, unless)
import Data.Aeson (Value (..))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Types as AesonTypes
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEncoding
import Gremlin.Database (Database, SqlValue (..), query)
import Gremlin.Event (decodeJsonStrict)
import Gremlin.Types
  ( HealthOnMutation (..)
  , MessageFormat (..)
  , RelationKind (..)
  )
import Text.Read (readMaybe)

data RepoConfig = RepoConfig
  { configMessageFormat :: !MessageFormat
  , configDecisionTag :: !(Maybe Text)
  , configUserWaitStatus :: !Text
  , configOnMutation :: !HealthOnMutation
  , configLeaseRefWarningThreshold :: !Int
  , configDependsOnAliases :: ![Text]
  , configBlocksAliases :: ![Text]
  , configDuplicateOfAliases :: ![Text]
  , configRelatedToAliases :: ![Text]
  , configReferencesAliases :: ![Text]
  , configReviewsEnabled :: !Bool
  }
  deriving stock (Eq, Show)

data ConfigEntry = ConfigEntry
  { configEntryKey :: !Text
  , configEntryVersion :: !Int
  , configEntryValue :: !Value
  , configEntryDefault :: !Value
  , configEntryOverridden :: !Bool
  , configEntryUpdatedAt :: !(Maybe Text)
  }
  deriving stock (Eq, Show)

defaultRepoConfig :: RepoConfig
defaultRepoConfig = RepoConfig
  { configMessageFormat = Human
  , configDecisionTag = Just "decision"
  , configUserWaitStatus = "blocked"
  , configOnMutation = HealthWarn
  , configLeaseRefWarningThreshold = 500
  , configDependsOnAliases = ["depends-on", "blocked-by", "depends_on", "blocked_by"]
  , configBlocksAliases = ["blocks"]
  , configDuplicateOfAliases = ["duplicate-of", "duplicate_of"]
  , configRelatedToAliases = ["related-to", "related_to"]
  , configReferencesAliases = ["references"]
  , configReviewsEnabled = False
  }

allConfigKeys :: [Text]
allConfigKeys =
  [ "output.message_format"
  , "health.decision_tag"
  , "health.user_wait_status"
  , "health.on_mutation"
  , "health.lease_ref_warning_threshold"
  , "relations.depends_on_aliases"
  , "relations.blocks_aliases"
  , "relations.duplicate_of_aliases"
  , "relations.related_to_aliases"
  , "relations.references_aliases"
  , "reviews.enabled"
  ]

currentKeyVersion :: Text -> Either Text Int
currentKeyVersion key
  | key `elem` allConfigKeys = Right 1
  | otherwise = Left ("unknown config key: " <> key)

messageFormatText :: MessageFormat -> Text
messageFormatText Human = "human"
messageFormatText Short = "short"
messageFormatText Json = "json"
messageFormatText JsonLines = "json-lines"

parseMessageFormatText :: Text -> Either Text MessageFormat
parseMessageFormatText raw = case Text.toLower (Text.strip raw) of
  "human" -> Right Human
  "short" -> Right Short
  "json" -> Right Json
  "json-lines" -> Right JsonLines
  _ -> Left "output.message_format must be human, short, json, or json-lines"

onMutationText :: HealthOnMutation -> Text
onMutationText HealthWarn = "warn"
onMutationText HealthOff = "off"
onMutationText HealthRefuse = "refuse"

parseOnMutationText :: Text -> Either Text HealthOnMutation
parseOnMutationText raw = case Text.toLower (Text.strip raw) of
  "warn" -> Right HealthWarn
  "off" -> Right HealthOff
  "refuse" -> Right HealthRefuse
  _ -> Left "health.on_mutation must be warn, off, or refuse"

parseConfigCliValue :: Text -> Text -> Either Text Value
parseConfigCliValue key raw = case key of
  "output.message_format" ->
    Aeson.toJSON . messageFormatText <$> parseMessageFormatText raw
  "health.decision_tag" ->
    let trimmed = Text.toLower (Text.strip raw)
    in if trimmed `elem` ["none", "null", ""]
         then Right Null
         else Right (String trimmed)
  "health.user_wait_status" ->
    validateUserWaitStatus (Text.toLower (Text.strip raw)) >>= Right . String
  "health.on_mutation" ->
    Aeson.toJSON . onMutationText <$> parseOnMutationText raw
  "health.lease_ref_warning_threshold" ->
    case readMaybe (Text.unpack (Text.strip raw)) :: Maybe Int of
      Just value | value >= 0 -> Right (Aeson.toJSON value)
      _ -> Left "health.lease_ref_warning_threshold must be a non-negative integer"
  "reviews.enabled" ->
    Aeson.toJSON <$> parseBoolCli raw
  aliasKey | aliasKey `elem` relationAliasKeys ->
    Aeson.toJSON <$> parseAliasListCli aliasKey raw
  _ -> Left ("unknown config key: " <> key)

parseAliasListCli :: Text -> Text -> Either Text [Text]
parseAliasListCli key raw = do
  let stripped = Text.strip raw
  items <- if "[" `Text.isPrefixOf` stripped
    then case decodeJsonStrict (TextEncoding.encodeUtf8 stripped) :: Either String [Text] of
      Right parsed -> Right parsed
      Left err -> Left (key <> " must be a JSON string array or comma-separated list: " <> Text.pack err)
    else Right (Text.splitOn "," stripped)
  validateAliasList key items

validateConfigEventValue :: Text -> Int -> Value -> Either Text Value
validateConfigEventValue key version value = case (key, version) of
  ("output.message_format", 1) -> do
    raw <- expectText key value
    fmt <- parseMessageFormatText raw
    Right (String (messageFormatText fmt))
  ("health.decision_tag", 1) -> case value of
    Null -> Right Null
    String raw ->
      let normalized = Text.toLower (Text.strip raw)
      in if Text.null normalized
           then Left "health.decision_tag must be a non-empty tag name or null"
           else Right (String normalized)
    _ -> Left "health.decision_tag must be a string or null"
  ("health.user_wait_status", 1) -> do
    raw <- expectText key value
    String <$> validateUserWaitStatus (Text.toLower (Text.strip raw))
  ("health.on_mutation", 1) -> do
    raw <- expectText key value
    mode <- parseOnMutationText raw
    Right (String (onMutationText mode))
  ("health.lease_ref_warning_threshold", 1) -> do
    number <- expectInt key value
    if number >= 0
      then Right (Aeson.toJSON number)
      else Left "health.lease_ref_warning_threshold must be a non-negative integer"
  ("reviews.enabled", 1) ->
    Aeson.toJSON <$> expectBool key value
  (aliasKey, 1) | aliasKey `elem` relationAliasKeys -> do
    items <- expectTextList aliasKey value
    Aeson.toJSON <$> validateAliasList aliasKey items
  _ -> Left ("config key '" <> key <> "' (version " <> Text.pack (show version) <>
    ") requires a newer version of Gremlin")

applyConfigSetting :: Text -> Int -> Value -> RepoConfig -> Either Text RepoConfig
applyConfigSetting key version value cfg = do
  normalized <- validateConfigEventValue key version value
  case (key, version) of
    ("output.message_format", 1) -> do
      raw <- expectText key normalized
      fmt <- parseMessageFormatText raw
      Right cfg {configMessageFormat = fmt}
    ("health.decision_tag", 1) -> case normalized of
      Null -> Right cfg {configDecisionTag = Nothing}
      String tag -> Right cfg {configDecisionTag = Just tag}
      _ -> Left "invalid health.decision_tag"
    ("health.user_wait_status", 1) -> do
      raw <- expectText key normalized
      Right cfg {configUserWaitStatus = raw}
    ("health.on_mutation", 1) -> do
      raw <- expectText key normalized
      mode <- parseOnMutationText raw
      Right cfg {configOnMutation = mode}
    ("health.lease_ref_warning_threshold", 1) -> do
      number <- expectInt key normalized
      Right cfg {configLeaseRefWarningThreshold = number}
    ("relations.depends_on_aliases", 1) -> do
      items <- expectTextList key normalized
      Right cfg {configDependsOnAliases = items}
    ("relations.blocks_aliases", 1) -> do
      items <- expectTextList key normalized
      Right cfg {configBlocksAliases = items}
    ("relations.duplicate_of_aliases", 1) -> do
      items <- expectTextList key normalized
      Right cfg {configDuplicateOfAliases = items}
    ("relations.related_to_aliases", 1) -> do
      items <- expectTextList key normalized
      Right cfg {configRelatedToAliases = items}
    ("relations.references_aliases", 1) -> do
      items <- expectTextList key normalized
      Right cfg {configReferencesAliases = items}
    ("reviews.enabled", 1) -> do
      enabled <- expectBool key normalized
      Right cfg {configReviewsEnabled = enabled}
    _ -> Left ("config key '" <> key <> "' (version " <> Text.pack (show version) <>
      ") requires a newer version of Gremlin")

validateConfigCombination :: RepoConfig -> Either Text ()
validateConfigCombination cfg = do
  let groups =
        [ ("relations.depends_on_aliases", configDependsOnAliases cfg)
        , ("relations.blocks_aliases", configBlocksAliases cfg)
        , ("relations.duplicate_of_aliases", configDuplicateOfAliases cfg)
        , ("relations.related_to_aliases", configRelatedToAliases cfg)
        , ("relations.references_aliases", configReferencesAliases cfg)
        ]
      checkGroup seen (groupName, aliases) = foldM (insertOne groupName) seen aliases
      insertOne groupName seen alias = case Map.lookup alias seen of
        Just prior -> Left ("invalid relation alias '" <> alias <> "': already assigned to " <>
          prior <> " (cannot also appear in " <> groupName <> ")")
        Nothing -> Right (Map.insert alias groupName seen)
  _ <- foldM checkGroup Map.empty groups
  Right ()

loadRepoConfig :: Database -> IO RepoConfig
loadRepoConfig database = do
  rows <- query database "SELECT key,key_version,value FROM settings ORDER BY key" []
  cfg <- foldM applyRow defaultRepoConfig rows
  either (ioError . userError . Text.unpack) (const (pure cfg)) (validateConfigCombination cfg)
 where
  applyRow cfg [SqlText key, SqlInteger version, SqlText encoded] = do
    val <- either (ioError . userError) pure
      (decodeJsonStrict (TextEncoding.encodeUtf8 encoded) :: Either String Value)
    either (ioError . userError . Text.unpack) pure
      (applyConfigSetting key (fromIntegral version) val cfg)
  applyRow _ _ = ioError (userError "invalid settings projection")

loadSettingRevision :: Database -> Text -> IO (Maybe Text)
loadSettingRevision database key = do
  rows <- query database "SELECT revision FROM settings WHERE key=?" [SqlText key]
  case rows of
    [] -> pure Nothing
    [[SqlText revision]] -> pure (Just revision)
    _ -> ioError (userError ("invalid settings projection for key: " <> Text.unpack key))

loadConfigEntries :: Database -> IO [ConfigEntry]
loadConfigEntries database = do
  cfg <- loadRepoConfig database
  rows <- query database "SELECT key,key_version,updated_at FROM settings" []
  let overrides = Map.fromList
        [(key, (fromIntegral version, updatedAt))
        | [SqlText key, SqlInteger version, SqlText updatedAt] <- rows
        ]
  pure
    [ ConfigEntry
        { configEntryKey = key
        , configEntryVersion = maybe 1 fst (Map.lookup key overrides)
        , configEntryValue = configKeyEffectiveJson cfg key
        , configEntryDefault = configKeyDefaultJson key
        , configEntryOverridden = Map.member key overrides
        , configEntryUpdatedAt = snd <$> Map.lookup key overrides
        }
    | key <- allConfigKeys
    ]

resolveRelationKind :: RepoConfig -> Text -> Either Text RelationKind
resolveRelationKind cfg raw =
  let token = Text.toLower (Text.strip raw)
  in if token `elem` configDependsOnAliases cfg then Right DependsOn
     else if token `elem` configBlocksAliases cfg then Right Blocks
     else if token `elem` configDuplicateOfAliases cfg then Right DuplicateOf
     else if token `elem` configRelatedToAliases cfg then Right RelatedTo
     else if token `elem` configReferencesAliases cfg then Right References
     else Left ("unsupported relation kind '" <> raw <> "'; accepted values: " <>
       Text.intercalate ", " (allConfiguredAliases cfg))

allConfiguredAliases :: RepoConfig -> [Text]
allConfiguredAliases cfg =
  configBlocksAliases cfg
    <> configDependsOnAliases cfg
    <> configDuplicateOfAliases cfg
    <> configRelatedToAliases cfg
    <> configReferencesAliases cfg

configKeyDefaultJson :: Text -> Value
configKeyDefaultJson = configKeyEffectiveJson defaultRepoConfig

configKeyEffectiveJson :: RepoConfig -> Text -> Value
configKeyEffectiveJson cfg = \case
  "output.message_format" -> Aeson.toJSON (messageFormatText (configMessageFormat cfg))
  "health.decision_tag" -> maybe Null String (configDecisionTag cfg)
  "health.user_wait_status" -> String (configUserWaitStatus cfg)
  "health.on_mutation" -> Aeson.toJSON (onMutationText (configOnMutation cfg))
  "health.lease_ref_warning_threshold" -> Aeson.toJSON (configLeaseRefWarningThreshold cfg)
  "relations.depends_on_aliases" -> Aeson.toJSON (configDependsOnAliases cfg)
  "relations.blocks_aliases" -> Aeson.toJSON (configBlocksAliases cfg)
  "relations.duplicate_of_aliases" -> Aeson.toJSON (configDuplicateOfAliases cfg)
  "relations.related_to_aliases" -> Aeson.toJSON (configRelatedToAliases cfg)
  "relations.references_aliases" -> Aeson.toJSON (configReferencesAliases cfg)
  "reviews.enabled" -> Aeson.toJSON (configReviewsEnabled cfg)
  _ -> Null

relationAliasKeys :: [Text]
relationAliasKeys =
  [ "relations.depends_on_aliases"
  , "relations.blocks_aliases"
  , "relations.duplicate_of_aliases"
  , "relations.related_to_aliases"
  , "relations.references_aliases"
  , "reviews.enabled"
  ]

validateUserWaitStatus :: Text -> Either Text Text
validateUserWaitStatus status
  | status `elem` ["blocked", "backlog", "ready", "in_progress"] = Right status
  | otherwise = Left "health.user_wait_status must be blocked, backlog, ready, or in_progress"

validateAliasList :: Text -> [Text] -> Either Text [Text]
validateAliasList key items = do
  let normalized = uniqueTexts (map (Text.toLower . Text.strip) items)
  unless (not (null normalized)) (Left (key <> " must contain at least one alias"))
  unless (all (not . Text.null) normalized) (Left (key <> " must not contain empty aliases"))
  unless (all (not . Text.any (== ' ')) normalized) (Left (key <> " aliases must not contain spaces"))
  Right normalized

uniqueTexts :: [Text] -> [Text]
uniqueTexts = go Set.empty
 where
  go _ [] = []
  go seen (x : xs)
    | x `Set.member` seen = go seen xs
    | otherwise = x : go (Set.insert x seen) xs

expectText :: Text -> Value -> Either Text Text
expectText _ (String value) = Right value
expectText key _ = Left (key <> " must be a string")

expectInt :: Text -> Value -> Either Text Int
expectInt key value = case AesonTypes.parseEither Aeson.parseJSON value of
  Right number -> Right number
  Left _ -> Left (key <> " must be an integer")

expectTextList :: Text -> Value -> Either Text [Text]
expectTextList key value = case AesonTypes.parseEither Aeson.parseJSON value of
  Right items -> Right items
  Left _ -> Left (key <> " must be an array of strings")

parseBoolCli :: Text -> Either Text Bool
parseBoolCli raw = case Text.toLower (Text.strip raw) of
  "true" -> Right True
  "1" -> Right True
  "yes" -> Right True
  "on" -> Right True
  "false" -> Right False
  "0" -> Right False
  "no" -> Right False
  "off" -> Right False
  _ -> Left "reviews.enabled must be true or false"

expectBool :: Text -> Value -> Either Text Bool
expectBool _ (Bool flag) = Right flag
expectBool key _ = Left (key <> " must be a boolean")
