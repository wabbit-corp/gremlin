module Gremlin.Config
  ( ConfigKey (..)
  , configKeyText
  , parseConfigKey
  , allConfigKeys
  , currentKeyVersion
  , RepoConfig
  , configMessageFormat
  , configDecisionTag
  , configUserWaitStatus
  , configOnMutation
  , configLeaseRefWarningThreshold
  , configRelationAliases
  , configAliasesFor
  , configReviewsEnabled
  , ConfigEntry (..)
  , defaultRepoConfig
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
import Data.List (find)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEncoding
import Gremlin.Database (Database, SqlValue (..), query)
import Gremlin.Event (decodeJsonStrict)
import Gremlin.Types
  ( ErrorCode (..)
  , HealthOnMutation (..)
  , IssueStatus (..)
  , MessageFormat (..)
  , RelationKind (..)
  , allRelationKinds
  , isUserWaitIssueStatus
  , issueStatusText
  , parseIssueStatus
  , throwGremlinError
  )
import Text.Read (readMaybe)

data ConfigKey
  = CfgMessageFormat
  | CfgDecisionTag
  | CfgUserWaitStatus
  | CfgOnMutation
  | CfgLeaseRefWarningThreshold
  | CfgRelationAliases !RelationKind
  | CfgReviewsEnabled
  deriving stock (Eq, Ord, Show)

allConfigKeys :: [ConfigKey]
allConfigKeys =
  [ CfgMessageFormat
  , CfgDecisionTag
  , CfgUserWaitStatus
  , CfgOnMutation
  , CfgLeaseRefWarningThreshold
  , CfgRelationAliases DependsOn
  , CfgRelationAliases Blocks
  , CfgRelationAliases DuplicateOf
  , CfgRelationAliases RelatedTo
  , CfgRelationAliases References
  , CfgReviewsEnabled
  ]

configKeyText :: ConfigKey -> Text
configKeyText = \case
  CfgMessageFormat -> "output.message_format"
  CfgDecisionTag -> "health.decision_tag"
  CfgUserWaitStatus -> "health.user_wait_status"
  CfgOnMutation -> "health.on_mutation"
  CfgLeaseRefWarningThreshold -> "health.lease_ref_warning_threshold"
  CfgRelationAliases DependsOn -> "relations.depends_on_aliases"
  CfgRelationAliases Blocks -> "relations.blocks_aliases"
  CfgRelationAliases DuplicateOf -> "relations.duplicate_of_aliases"
  CfgRelationAliases RelatedTo -> "relations.related_to_aliases"
  CfgRelationAliases References -> "relations.references_aliases"
  CfgReviewsEnabled -> "reviews.enabled"

parseConfigKey :: Text -> Either Text ConfigKey
parseConfigKey raw = case raw of
  "output.message_format" -> Right CfgMessageFormat
  "health.decision_tag" -> Right CfgDecisionTag
  "health.user_wait_status" -> Right CfgUserWaitStatus
  "health.on_mutation" -> Right CfgOnMutation
  "health.lease_ref_warning_threshold" -> Right CfgLeaseRefWarningThreshold
  "relations.depends_on_aliases" -> Right (CfgRelationAliases DependsOn)
  "relations.blocks_aliases" -> Right (CfgRelationAliases Blocks)
  "relations.duplicate_of_aliases" -> Right (CfgRelationAliases DuplicateOf)
  "relations.related_to_aliases" -> Right (CfgRelationAliases RelatedTo)
  "relations.references_aliases" -> Right (CfgRelationAliases References)
  "reviews.enabled" -> Right CfgReviewsEnabled
  _ -> Left ("unknown config key: " <> raw)

currentKeyVersion :: ConfigKey -> Int
currentKeyVersion = \case
  CfgMessageFormat -> 1
  CfgDecisionTag -> 1
  CfgUserWaitStatus -> 1
  CfgOnMutation -> 1
  CfgLeaseRefWarningThreshold -> 1
  CfgRelationAliases _ -> 1
  CfgReviewsEnabled -> 1

data RepoConfig = RepoConfig
  { configMessageFormat :: !MessageFormat
  , configDecisionTag :: !(Maybe Text)
  , configUserWaitStatus :: !IssueStatus
  , configOnMutation :: !HealthOnMutation
  , configLeaseRefWarningThreshold :: !Int
  , configRelationAliases :: !(Map RelationKind [Text])
  , configReviewsEnabled :: !Bool
  }
  deriving stock (Eq, Show)

configAliasesFor :: RepoConfig -> RelationKind -> [Text]
configAliasesFor cfg kind = Map.findWithDefault [] kind (configRelationAliases cfg)

data ConfigEntry = ConfigEntry
  { configEntryKey :: !ConfigKey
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
  , configUserWaitStatus = StatusBlocked
  , configOnMutation = HealthWarn
  , configLeaseRefWarningThreshold = 500
  , configRelationAliases = Map.fromList
      [ (DependsOn, ["depends-on", "blocked-by", "depends_on", "blocked_by"])
      , (Blocks, ["blocks"])
      , (DuplicateOf, ["duplicate-of", "duplicate_of"])
      , (RelatedTo, ["related-to", "related_to"])
      , (References, ["references"])
      ]
  , configReviewsEnabled = False
  }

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

parseConfigCliValue :: ConfigKey -> Text -> Either Text Value
parseConfigCliValue key raw = case key of
  CfgMessageFormat ->
    Aeson.toJSON . messageFormatText <$> parseMessageFormatText raw
  CfgDecisionTag ->
    let trimmed = Text.toLower (Text.strip raw)
    in if trimmed `elem` ["none", "null", ""]
         then Right Null
         else Right (String trimmed)
  CfgUserWaitStatus ->
    String . issueStatusText <$> validateUserWaitStatus (Text.toLower (Text.strip raw))
  CfgOnMutation ->
    Aeson.toJSON . onMutationText <$> parseOnMutationText raw
  CfgLeaseRefWarningThreshold ->
    case readMaybe (Text.unpack (Text.strip raw)) :: Maybe Int of
      Just value | value >= 0 -> Right (Aeson.toJSON value)
      _ -> Left "health.lease_ref_warning_threshold must be a non-negative integer"
  CfgRelationAliases _ ->
    Aeson.toJSON <$> parseAliasListCli (configKeyText key) raw
  CfgReviewsEnabled ->
    Aeson.toJSON <$> parseBoolCli raw

parseAliasListCli :: Text -> Text -> Either Text [Text]
parseAliasListCli keyName raw = do
  let stripped = Text.strip raw
  items <- if "[" `Text.isPrefixOf` stripped
    then case decodeJsonStrict (TextEncoding.encodeUtf8 stripped) :: Either String [Text] of
      Right parsed -> Right parsed
      Left err -> Left (keyName <> " must be a JSON string array or comma-separated list: " <> Text.pack err)
    else Right (Text.splitOn "," stripped)
  validateAliasList keyName items

validateConfigEventValue :: ConfigKey -> Int -> Value -> Either Text Value
validateConfigEventValue key version value
  | version /= currentKeyVersion key =
      Left ("config key '" <> configKeyText key <> "' (version " <> Text.pack (show version) <>
        ") requires a newer version of Gremlin")
  | otherwise = case key of
      CfgMessageFormat -> do
        raw <- expectText keyName value
        fmt <- parseMessageFormatText raw
        Right (String (messageFormatText fmt))
      CfgDecisionTag -> case value of
        Null -> Right Null
        String raw ->
          let normalized = Text.toLower (Text.strip raw)
          in if Text.null normalized
               then Left "health.decision_tag must be a non-empty tag name or null"
               else Right (String normalized)
        _ -> Left "health.decision_tag must be a string or null"
      CfgUserWaitStatus -> do
        raw <- expectText keyName value
        String . issueStatusText <$> validateUserWaitStatus (Text.toLower (Text.strip raw))
      CfgOnMutation -> do
        raw <- expectText keyName value
        mode <- parseOnMutationText raw
        Right (String (onMutationText mode))
      CfgLeaseRefWarningThreshold -> do
        number <- expectInt keyName value
        if number >= 0
          then Right (Aeson.toJSON number)
          else Left "health.lease_ref_warning_threshold must be a non-negative integer"
      CfgRelationAliases _ -> do
        items <- expectTextList keyName value
        Aeson.toJSON <$> validateAliasList keyName items
      CfgReviewsEnabled ->
        Aeson.toJSON <$> expectBool keyName value
 where
  keyName = configKeyText key

applyConfigSetting :: ConfigKey -> Int -> Value -> RepoConfig -> Either Text RepoConfig
applyConfigSetting key version value cfg = do
  normalized <- validateConfigEventValue key version value
  case key of
    CfgMessageFormat -> do
      raw <- expectText keyName normalized
      fmt <- parseMessageFormatText raw
      Right cfg {configMessageFormat = fmt}
    CfgDecisionTag -> case normalized of
      Null -> Right cfg {configDecisionTag = Nothing}
      String tag -> Right cfg {configDecisionTag = Just tag}
      _ -> Left "invalid health.decision_tag"
    CfgUserWaitStatus -> do
      raw <- expectText keyName normalized
      status <- validateUserWaitStatus raw
      Right cfg {configUserWaitStatus = status}
    CfgOnMutation -> do
      raw <- expectText keyName normalized
      mode <- parseOnMutationText raw
      Right cfg {configOnMutation = mode}
    CfgLeaseRefWarningThreshold -> do
      number <- expectInt keyName normalized
      Right cfg {configLeaseRefWarningThreshold = number}
    CfgRelationAliases kind -> do
      items <- expectTextList keyName normalized
      Right cfg {configRelationAliases = Map.insert kind items (configRelationAliases cfg)}
    CfgReviewsEnabled -> do
      enabled <- expectBool keyName normalized
      Right cfg {configReviewsEnabled = enabled}
 where
  keyName = configKeyText key

validateConfigCombination :: RepoConfig -> Either Text ()
validateConfigCombination cfg = do
  let groups =
        [ (configKeyText (CfgRelationAliases kind), configAliasesFor cfg kind)
        | kind <- allRelationKinds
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
  either (throwGremlinError ErrValidation) (const (pure cfg)) (validateConfigCombination cfg)
 where
  applyRow cfg [SqlText rawKey, SqlInteger version, SqlText encoded] = do
    key <- either (throwGremlinError ErrValidation) pure (parseConfigKey rawKey)
    val <- either (throwGremlinError ErrValidation . Text.pack) pure
      (decodeJsonStrict (TextEncoding.encodeUtf8 encoded) :: Either String Value)
    either (throwGremlinError ErrValidation) pure
      (applyConfigSetting key (fromIntegral version) val cfg)
  applyRow _ _ = throwGremlinError ErrInternal "invalid settings projection"

loadSettingRevision :: Database -> ConfigKey -> IO (Maybe Text)
loadSettingRevision database key = do
  rows <- query database "SELECT revision FROM settings WHERE key=?" [SqlText (configKeyText key)]
  case rows of
    [] -> pure Nothing
    [[SqlText revision]] -> pure (Just revision)
    _ -> throwGremlinError ErrInternal ("invalid settings projection for key: " <> configKeyText key)

loadConfigEntries :: Database -> IO [ConfigEntry]
loadConfigEntries database = do
  cfg <- loadRepoConfig database
  rows <- query database "SELECT key,key_version,updated_at FROM settings" []
  parsed <- traverse parseRow rows
  let overrides = Map.fromList parsed
  pure
    [ ConfigEntry
        { configEntryKey = key
        , configEntryVersion = maybe (currentKeyVersion key) fst (Map.lookup key overrides)
        , configEntryValue = configKeyEffectiveJson cfg key
        , configEntryDefault = configKeyDefaultJson key
        , configEntryOverridden = Map.member key overrides
        , configEntryUpdatedAt = snd <$> Map.lookup key overrides
        }
    | key <- allConfigKeys
    ]
 where
  parseRow [SqlText rawKey, SqlInteger version, SqlText updatedAt] = do
    key <- either (throwGremlinError ErrValidation) pure (parseConfigKey rawKey)
    pure (key, (fromIntegral version, updatedAt))
  parseRow _ = throwGremlinError ErrInternal "invalid settings projection"

resolveRelationKind :: RepoConfig -> Text -> Either Text RelationKind
resolveRelationKind cfg raw =
  let token = Text.toLower (Text.strip raw)
  in case find (\kind -> token `elem` configAliasesFor cfg kind) allRelationKinds of
       Just kind -> Right kind
       Nothing -> Left ("unsupported relation kind '" <> raw <> "'; accepted values: " <>
         Text.intercalate ", " (allConfiguredAliases cfg))

allConfiguredAliases :: RepoConfig -> [Text]
allConfiguredAliases cfg =
  concatMap (configAliasesFor cfg) [Blocks, DependsOn, DuplicateOf, RelatedTo, References]

configKeyDefaultJson :: ConfigKey -> Value
configKeyDefaultJson = configKeyEffectiveJson defaultRepoConfig

configKeyEffectiveJson :: RepoConfig -> ConfigKey -> Value
configKeyEffectiveJson cfg = \case
  CfgMessageFormat -> Aeson.toJSON (messageFormatText (configMessageFormat cfg))
  CfgDecisionTag -> maybe Null String (configDecisionTag cfg)
  CfgUserWaitStatus -> String (issueStatusText (configUserWaitStatus cfg))
  CfgOnMutation -> Aeson.toJSON (onMutationText (configOnMutation cfg))
  CfgLeaseRefWarningThreshold -> Aeson.toJSON (configLeaseRefWarningThreshold cfg)
  CfgRelationAliases kind -> Aeson.toJSON (configAliasesFor cfg kind)
  CfgReviewsEnabled -> Aeson.toJSON (configReviewsEnabled cfg)

validateUserWaitStatus :: Text -> Either Text IssueStatus
validateUserWaitStatus raw = case parseIssueStatus raw of
  Just status | isUserWaitIssueStatus status -> Right status
  _ -> Left "health.user_wait_status must be blocked, backlog, ready, or in_progress"

validateAliasList :: Text -> [Text] -> Either Text [Text]
validateAliasList keyName items = do
  let normalized = uniqueTexts (map (Text.toLower . Text.strip) items)
  unless (not (null normalized)) (Left (keyName <> " must contain at least one alias"))
  unless (all (not . Text.null) normalized) (Left (keyName <> " must not contain empty aliases"))
  unless (all (not . Text.any (== ' ')) normalized) (Left (keyName <> " aliases must not contain spaces"))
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
expectText keyName _ = Left (keyName <> " must be a string")

expectInt :: Text -> Value -> Either Text Int
expectInt keyName value = case AesonTypes.parseEither Aeson.parseJSON value of
  Right number -> Right number
  Left _ -> Left (keyName <> " must be an integer")

expectTextList :: Text -> Value -> Either Text [Text]
expectTextList keyName value = case AesonTypes.parseEither Aeson.parseJSON value of
  Right items -> Right items
  Left _ -> Left (keyName <> " must be an array of strings")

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
expectBool keyName _ = Left (keyName <> " must be a boolean")
