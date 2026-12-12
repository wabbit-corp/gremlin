{-# LANGUAGE CPP #-}

module Gremlin.Conversations.Types
  ( ConversationSource (..)
  , allConversationSources
  , conversationSourceText
  , parseConversationSource
  , conversationSourceLabel
  , ConversationConfig (..)
  , defaultConversationConfig
  , ConversationSourcePaths (..)
  , ConversationMention (..)
  , ConversationTurn (..)
  , ConversationLink (..)
  , ConversationDetail (..)
  , ConversationSummary (..)
  , ConversationIndexStats (..)
  , emptyConversationIndexStats
  , ConversationListFilter (..)
  , noConversationListFilter
  , PeekTurnResult (..)
  , ScanMode (..)
  , LineMentionAcc (..)
  , ClaudeMetaAcc (..)
  , emptyClaudeMetaAcc
  , ClassifiedUserMsg (..)
  , TurnBuilder (..)
  , emptyTurnBuilder
  , conversationConfigPath
  , conversationConfigPathWithEnv
  , conversationsIndexPath
  , conversationsIndexPathWithEnv
  , defaultConversationSourcePaths
  , defaultConversationSourcePathsWithEnv
  , tryLoadConversationConfig
  , tryLoadConversationConfigWithEnv
  , loadConversationConfig
  , loadConversationConfigWithEnv
  , saveConversationConfig
  , saveConversationConfigWithEnv
  , isRepoConversationsEnabled
  , enabledConversationSources
  , isSafeSingleSegment
  , isConfinedUnder
  , lookupStr
  , lookupTextValue
  , flattenJsonText
  , lookupTimestampField
  , epochToIso
  , formatUtcIso
  , normalizeRole
  , cleanTitle
  , snippetAroundToken
  , compactSnippet
  , normalizeGitUrl
  , takeFileNameOnly
  , decodeLenient
  , nonEmptyText
  , nonEmptySqlText
  , sqlInt
  , sqlMaybeInt
  , orElseMaybe
  ) where

import Control.Exception (bracket)
import Data.Aeson (FromJSON (..), ToJSON (..), Value (..), eitherDecodeStrict', encode, object,
  withObject, (.=))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import Data.Int (Int64)
import Data.Maybe (catMaybes, fromMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.Encoding.Error as TextError
import Data.Time (UTCTime, defaultTimeLocale, formatTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import qualified Data.Vector as Vector
import Gremlin.Database (SqlValue (..))
import Gremlin.HostEnv (HostEnv (..), defaultHostEnv)
import System.Directory
  ( canonicalizePath
  , createDirectoryIfMissing
  , pathIsSymbolicLink
  , removeFile
  , renameFile
  )
import System.FilePath ((</>), normalise, splitDirectories, takeDirectory, takeFileName)
import System.IO (hClose, hPutStrLn, openBinaryTempFile, stderr)
import System.IO.Error (isDoesNotExistError, tryIOError)

-- | Closed enumeration of supported local coding-agent conversation sources.
data ConversationSource
  = SourceAntigravity
  | SourceCodex
  | SourceClaude
  | SourceT3
  deriving stock (Eq, Ord, Enum, Bounded, Show)

allConversationSources :: [ConversationSource]
allConversationSources = [minBound .. maxBound]

conversationSourceText :: ConversationSource -> Text
conversationSourceText = \case
  SourceAntigravity -> "antigravity"
  SourceCodex -> "codex"
  SourceClaude -> "claude"
  SourceT3 -> "t3"

parseConversationSource :: Text -> Maybe ConversationSource
parseConversationSource raw = case Text.toLower (Text.strip raw) of
  "antigravity" -> Just SourceAntigravity
  "codex" -> Just SourceCodex
  "claude" -> Just SourceClaude
  "t3" -> Just SourceT3
  _ -> Nothing

conversationSourceLabel :: ConversationSource -> Text
conversationSourceLabel = \case
  SourceAntigravity -> "Antigravity"
  SourceCodex -> "Codex"
  SourceClaude -> "Claude"
  SourceT3 -> "T3 Code"

data ConversationConfig = ConversationConfig
  { convEnabled :: !Bool
  , convAntigravity :: !Bool
  , convCodex :: !Bool
  , convClaude :: !Bool
  , convT3 :: !Bool
  , convDisabledRepos :: ![Text]
  }
  deriving stock (Eq, Show)

defaultConversationConfig :: ConversationConfig
defaultConversationConfig = ConversationConfig
  { convEnabled = True
  , convAntigravity = True
  , convCodex = True
  , convClaude = True
  , convT3 = True
  , convDisabledRepos = []
  }

instance ToJSON ConversationConfig where
  toJSON ConversationConfig {..} = object
    [ "conversations_enabled" .= convEnabled
    , "sources" .= object
        [ "antigravity" .= convAntigravity
        , "codex" .= convCodex
        , "claude" .= convClaude
        , "t3" .= convT3
        ]
    , "disabled_repos" .= convDisabledRepos
    ]

instance FromJSON ConversationConfig where
  parseJSON = withObject "serve config" $ \obj -> do
    sources <- setting obj "sources" KeyMap.empty
    ConversationConfig
      <$> setting obj "conversations_enabled" True
      <*> setting sources "antigravity" True
      <*> setting sources "codex" True
      <*> setting sources "claude" True
      <*> setting sources "t3" True
      <*> setting obj "disabled_repos" []
   where
    setting obj key fallback = maybe (pure fallback) parseJSON (KeyMap.lookup key obj)

data ConversationSourcePaths = ConversationSourcePaths
  { pathsIndexDb :: !FilePath
  , pathsCodexDir :: !FilePath
  , pathsClaudeDir :: !FilePath
  , pathsAntigravityDir :: !FilePath
  , pathsT3Dir :: !FilePath
  , pathsPaceDelayMicros :: !Int
  }
  deriving stock (Eq, Show)

data ConversationMention = ConversationMention
  { cmSource :: !Text
  , cmConvId :: !Text
  , cmTitle :: !Text
  , cmStatus :: !Text
  , cmArchived :: !Bool
  , cmPinned :: !Bool
  , cmCreatedAt :: !(Maybe Text)
  , cmLastMessagedAt :: !(Maybe Text)
  , cmLastOpenedAt :: !(Maybe Text)
  , cmGitBranch :: !(Maybe Text)
  , cmModel :: !(Maybe Text)
  , cmSubagentCount :: !Int
  , cmSubagents :: ![ConversationLink]
  , cmMatchConvId :: !Text
  , cmMatchTitle :: !Text
  , cmMentionCount :: !Int
  , cmFirstRole :: !(Maybe Text)
  , cmFirstByteOffset :: !(Maybe Int64)
  , cmFirstByteLen :: !(Maybe Int)
  , cmSnippet :: !Text
  , cmDeepLink :: !(Maybe Text)
  , cmAppLinks :: ![(Text, Text)]
  , cmResumeCommand :: !(Maybe Text)
  }
  deriving stock (Eq, Show)

data ConversationTurn = ConversationTurn
  { ctIndex :: !Int
  , ctTriggerKind :: !Text
  , ctTriggerMeta :: !(Maybe Text)
  , ctUserPrompt :: !(Maybe Text)
  , ctUserAt :: !(Maybe Text)
  , ctThoughts :: ![Text]
  , ctToolCalls :: ![(Text, Text)]
  , ctAssistantAnswer :: !(Maybe Text)
  , ctAssistantAt :: !(Maybe Text)
  , ctMatchesTarget :: !Bool
  , ctLaunched :: ![Text]
  }
  deriving stock (Eq, Show)

data ConversationLink = ConversationLink
  { clConvId :: !Text
  , clTitle :: !Text
  , clStatus :: !Text
  , clLastMessagedAt :: !(Maybe Text)
  }
  deriving stock (Eq, Show)

data ConversationDetail = ConversationDetail
  { cdSource :: !Text
  , cdConvId :: !Text
  , cdTitle :: !Text
  , cdStatus :: !Text
  , cdArchived :: !Bool
  , cdPinned :: !Bool
  , cdCreatedAt :: !(Maybe Text)
  , cdLastMessagedAt :: !(Maybe Text)
  , cdLastOpenedAt :: !(Maybe Text)
  , cdGitBranch :: !(Maybe Text)
  , cdModel :: !(Maybe Text)
  , cdDeepLink :: !(Maybe Text)
  , cdAppLinks :: ![(Text, Text)]
  , cdResumeCommand :: !(Maybe Text)
  , cdTurns :: ![ConversationTurn]
  , cdMatchedTurnIndices :: ![Int]
  , cdWindowClippedBefore :: !Bool
  , cdWindowClippedAfter :: !Bool
  , cdIsSubagent :: !Bool
  , cdLineage :: ![ConversationLink]
  , cdChildren :: ![ConversationLink]
  , cdLaunchFocus :: !(Maybe Text)
  }
  deriving stock (Eq, Show)

data ConversationSummary = ConversationSummary
  { csSource :: !Text
  , csConvId :: !Text
  , csTitle :: !Text
  , csStatus :: !Text
  , csArchived :: !Bool
  , csPinned :: !Bool
  , csCreatedAt :: !(Maybe Text)
  , csLastMessagedAt :: !(Maybe Text)
  , csGitBranch :: !(Maybe Text)
  , csModel :: !(Maybe Text)
  , csMentionCount :: !Int
  , csSubagentCount :: !Int
  , csAppLinks :: ![(Text, Text)]
  , csResumeCommand :: !(Maybe Text)
  }
  deriving stock (Eq, Show)

data ConversationIndexStats = ConversationIndexStats
  { cisTotalConversations :: !Int
  , cisRunningConversations :: !Int
  , cisPinnedConversations :: !Int
  , cisMentionedConversations :: !Int
  , cisTotalMentions :: !Int
  , cisBySource :: ![(Text, Int)]
  }
  deriving stock (Eq, Show)

emptyConversationIndexStats :: ConversationIndexStats
emptyConversationIndexStats = ConversationIndexStats 0 0 0 0 0 []

data ConversationListFilter = ConversationListFilter
  { clfSource :: !(Maybe Text)
  , clfFilter :: !(Maybe Text)
  , clfQuery :: !(Maybe Text)
  }
  deriving stock (Eq, Show)

noConversationListFilter :: ConversationListFilter
noConversationListFilter = ConversationListFilter Nothing Nothing Nothing

data PeekTurnResult = PeekTurnResult
  { peekSource :: !Text
  , peekConvId :: !Text
  , peekTitle :: !Text
  , peekRole :: !Text
  , peekTimestamp :: !(Maybe Text)
  , peekRecordId :: !(Maybe Text)
  , peekContent :: !Text
  , peekHealed :: !Bool
  }
  deriving stock (Eq, Show)

-- | Whether a JSONL scan appended from an existing watermark offset or
-- performed a full re-scan from byte 0 (preventing incremental counter
-- double-counting on reset).
data ScanMode
  = ScanAppended
  | ScanFullReset
  deriving stock (Eq, Show)

data LineMentionAcc = LineMentionAcc
  { lmaFirstOffset :: !Int64
  , lmaFirstLen :: !Int
  , lmaFirstHash :: !BS.ByteString
  , lmaFirstRecId :: !(Maybe Text)
  , lmaFirstRole :: !Text
  , lmaFirstAt :: !(Maybe Text)
  , lmaLastAt :: !(Maybe Text)
  , lmaCount :: !Int
  , lmaSnippet :: !Text
  }

data ClaudeMetaAcc = ClaudeMetaAcc
  { cmaSessionId :: !(Maybe Text)
  , cmaCustomTitle :: !(Maybe Text)
  , cmaAgentName :: !(Maybe Text)
  , cmaFirstPrompt :: !(Maybe Text)
  , cmaLastPrompt :: !(Maybe Text)
  , cmaCreatedAt :: !(Maybe Text)
  , cmaLastMessagedAt :: !(Maybe Text)
  , cmaBranch :: !(Maybe Text)
  , cmaCwd :: !(Maybe Text)
  , cmaModel :: !(Maybe Text)
  , cmaIsSidechain :: !Bool
  , cmaParentSessionId :: !(Maybe Text)
  , cmaTurnCount :: !Int
  }

emptyClaudeMetaAcc :: ClaudeMetaAcc
emptyClaudeMetaAcc =
  ClaudeMetaAcc Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing False Nothing 0

data ClassifiedUserMsg
  = UserPrompt !Text
  | UserCommand !Text
  | UserTaskNotification !(Maybe Text) !Text !(Maybe Text)
  | UserTraceEvent !Text !Text
  | UserHarnessSkip
  deriving stock (Eq, Show)

data TurnBuilder = TurnBuilder
  { tbTriggerKind :: !Text
  , tbTriggerMeta :: !(Maybe Text)
  , tbUserPrompt :: !(Maybe Text)
  , tbUserAt :: !(Maybe Text)
  , tbThoughts :: ![Text]
  , tbTools :: ![(Text, Text)]
  , tbAssistantParts :: ![Text]
  , tbAssistantAt :: !(Maybe Text)
  , tbMatched :: !Bool
  , tbLaunched :: ![Text]
  }

emptyTurnBuilder :: TurnBuilder
emptyTurnBuilder = TurnBuilder "user" Nothing Nothing Nothing [] [] [] Nothing False []

conversationConfigPath :: IO FilePath
conversationConfigPath = conversationConfigPathWithEnv defaultHostEnv

conversationConfigPathWithEnv :: HostEnv -> IO FilePath
conversationConfigPathWithEnv hostEnv =
  (\h -> h </> ".gremlin" </> "serve.json") <$> hostHomeDir hostEnv

conversationsIndexPath :: IO FilePath
conversationsIndexPath = conversationsIndexPathWithEnv defaultHostEnv

conversationsIndexPathWithEnv :: HostEnv -> IO FilePath
conversationsIndexPathWithEnv hostEnv =
  (\h -> h </> ".gremlin" </> "conversations-index.sqlite3") <$> hostHomeDir hostEnv

defaultConversationSourcePaths :: IO ConversationSourcePaths
defaultConversationSourcePaths = defaultConversationSourcePathsWithEnv defaultHostEnv

defaultConversationSourcePathsWithEnv :: HostEnv -> IO ConversationSourcePaths
defaultConversationSourcePathsWithEnv hostEnv = do
  home <- hostHomeDir hostEnv
  idxPath <- conversationsIndexPathWithEnv hostEnv
  pure ConversationSourcePaths
    { pathsIndexDb = idxPath
    , pathsCodexDir = home </> ".codex"
    , pathsClaudeDir = home </> ".claude"
    , pathsAntigravityDir = home </> ".gemini" </> "antigravity"
    , pathsT3Dir = home </> ".t3"
    , pathsPaceDelayMicros = 12000
    }

-- | Honest config loader that distinguishes missing config (defaults) from
-- unreadable or malformed @serve.json@ files.
tryLoadConversationConfig :: IO (Either Text ConversationConfig)
tryLoadConversationConfig = tryLoadConversationConfigWithEnv defaultHostEnv

tryLoadConversationConfigWithEnv :: HostEnv -> IO (Either Text ConversationConfig)
tryLoadConversationConfigWithEnv hostEnv = do
  path <- conversationConfigPathWithEnv hostEnv
  res <- tryIOError (BS.readFile path)
  pure $ case res of
    Right bytes -> case eitherDecodeStrict' bytes of
      Right cfg -> Right cfg
      Left parseErr -> Left ("Malformed " <> Text.pack path <> ": " <> Text.pack parseErr)
    Left err | isDoesNotExistError err -> Right defaultConversationConfig
    Left err -> Left ("Unable to read " <> Text.pack path <> ": " <> Text.pack (show err))

loadConversationConfig :: IO ConversationConfig
loadConversationConfig = loadConversationConfigWithEnv defaultHostEnv

loadConversationConfigWithEnv :: HostEnv -> IO ConversationConfig
loadConversationConfigWithEnv hostEnv = do
  res <- tryLoadConversationConfigWithEnv hostEnv
  case res of
    Right cfg -> pure cfg
    Left err -> do
      hPutStrLn stderr ("gremlin: " <> Text.unpack err <> " (conversation indexing paused until fixed)")
      pure defaultConversationConfig {convEnabled = False}

saveConversationConfig :: ConversationConfig -> IO ()
saveConversationConfig = saveConversationConfigWithEnv defaultHostEnv

saveConversationConfigWithEnv :: HostEnv -> ConversationConfig -> IO ()
saveConversationConfigWithEnv hostEnv cfg = do
  path <- conversationConfigPathWithEnv hostEnv
  createDirectoryIfMissing True (takeDirectory path)
  bracket (openBinaryTempFile (takeDirectory path) "serve.json.tmp") cleanup $ \(temporary, handle) -> do
    LBS.hPut handle (encode cfg <> "\n")
    hClose handle
    renameFile temporary path
 where
  cleanup (temporary, handle) = do
    _ <- tryIOError (hClose handle)
    _ <- tryIOError (removeFile temporary)
    pure ()

isRepoConversationsEnabled :: ConversationConfig -> Text -> Bool
isRepoConversationsEnabled cfg repoId =
  convEnabled cfg && repoId `notElem` convDisabledRepos cfg

enabledConversationSources :: ConversationConfig -> Text -> [Text]
enabledConversationSources cfg repoId =
  [ conversationSourceText src
  | isRepoConversationsEnabled cfg repoId
  , (src, True) <-
      [ (SourceAntigravity, convAntigravity cfg)
      , (SourceCodex, convCodex cfg)
      , (SourceClaude, convClaude cfg)
      , (SourceT3, convT3 cfg)
      ]
  ]

-- | True iff @seg@ is a single safe path component (no slashes, NUL, or @.@/@..@).
isSafeSingleSegment :: Text -> Bool
isSafeSingleSegment seg =
  not (Text.null seg)
    && seg /= "."
    && seg /= ".."
    && not (Text.any (\c -> c == '/' || c == '\\' || c == '\0') seg)

-- | Verify that @targetPath@ resolves (following symlinks) inside @rootDir@ on
-- a strict path-component boundary. Fails closed ('False') on missing/unreadable paths.
isConfinedUnder :: FilePath -> FilePath -> IO Bool
isConfinedUnder rootDir targetPath = do
  res <- tryIOError $ do
    canonRoot <- canonicalizePath rootDir
    canonTarget <- canonicalizePath targetPath
    let rootParts = splitDirectories (normalise canonRoot)
        targetParts = splitDirectories (normalise canonTarget)
        withinRoot = not (null rootParts) && rootParts == take (length rootParts) targetParts
    if not withinRoot
      then pure False
      else do
        -- Also reject any symlink strictly inside rootDir (guards Windows where
        -- canonicalizePath may not dereference NTFS symbolic links).
        let relParts = drop (length rootParts) targetParts
            components = drop 1 (scanl (</>) canonRoot relParts)
        not . or <$> mapM pathIsSymbolicLink components
  pure (either (const False) id res)

lookupStr :: Key.Key -> KeyMap.KeyMap Value -> Maybe Text
lookupStr k obj = case KeyMap.lookup k obj of
  Just (String t) -> nonEmptyText t
  _ -> Nothing

lookupTextValue :: Key.Key -> KeyMap.KeyMap Value -> Maybe Text
lookupTextValue k obj = KeyMap.lookup k obj >>= flattenJsonText

flattenJsonText :: Value -> Maybe Text
flattenJsonText (String t) = nonEmptyText t
flattenJsonText (Array arr) =
  let items = catMaybes (map flattenJsonText (Vector.toList arr))
  in if null items then Nothing else Just (Text.intercalate "\n" items)
flattenJsonText (Object o) =
  let direct = catMaybes
        [ lookupStr "text" o
        , lookupStr "input_text" o
        , lookupStr "output_text" o
        , lookupStr "content" o
        , lookupStr "command" o
        ]
  in if null direct then Nothing else Just (Text.intercalate "\n" direct)
flattenJsonText _ = Nothing

lookupTimestampField :: Key.Key -> KeyMap.KeyMap Value -> Maybe Text
lookupTimestampField k obj = case KeyMap.lookup k obj of
  Just (String t) -> nonEmptyText t
  Just (Number n) ->
    let v = round n :: Int64
    in if v > 1000000000000
         then Just (formatUtcIso (posixSecondsToUTCTime (fromIntegral v / 1000)))
         else if v > 1000000000
           then Just (formatUtcIso (posixSecondsToUTCTime (fromIntegral v)))
           else Nothing
  _ -> Nothing

epochToIso :: SqlValue -> SqlValue -> Maybe Text
epochToIso (SqlInteger ms) _ | ms > 0 =
  Just (formatUtcIso (posixSecondsToUTCTime (fromIntegral ms / 1000)))
epochToIso _ (SqlInteger sec) | sec > 0 =
  Just (formatUtcIso (posixSecondsToUTCTime (fromIntegral sec)))
epochToIso _ _ = Nothing

formatUtcIso :: UTCTime -> Text
formatUtcIso = Text.pack . formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ"

normalizeRole :: Text -> Text
normalizeRole raw = case Text.toLower (Text.strip raw) of
  "user" -> "user"
  "human" -> "user"
  "assistant" -> "assistant"
  "model" -> "assistant"
  "tool" -> "tool"
  _ -> "assistant"

cleanTitle :: Text -> Text -> Text
cleanTitle raw fallback =
  let compact = Text.unwords (Text.words raw)
  in if Text.null compact
       then fallback
       else if Text.length compact <= 120 then compact else Text.take 117 compact <> "…"

snippetAroundToken :: Text -> Text -> Text
snippetAroundToken token bodyTxt =
  let compact = Text.unwords (Text.words bodyTxt)
  in if Text.length compact <= 180
       then compact
       else
         let (before, after) = Text.breakOn token compact
         in if Text.null after
              then Text.take 177 compact <> "…"
              else
                let left = Text.takeEnd 65 before
                    right = Text.take 110 after
                    prefixEllipsis = if Text.length before > 65 then "…" else ""
                    suffixEllipsis = if Text.length after > 110 then "…" else ""
                in prefixEllipsis <> left <> right <> suffixEllipsis

compactSnippet :: Text -> Text
compactSnippet raw =
  let compact = Text.unwords (Text.words raw)
  in if Text.length compact <= 180 then compact else Text.take 177 compact <> "…"

normalizeGitUrl :: Text -> Text
normalizeGitUrl raw =
  let s0 = Text.toLower (Text.strip raw)
      s1 = fromMaybe s0 (Text.stripSuffix ".git" s0)
      s2 = case Text.stripPrefix "git@" s1 of
        Just rest -> Text.replace ":" "/" rest
        Nothing -> fromMaybe (fromMaybe s1 (Text.stripPrefix "https://" s1)) (Text.stripPrefix "ssh://git@" s1)
  in Text.dropWhileEnd (== '/') s2

takeFileNameOnly :: FilePath -> FilePath
takeFileNameOnly = takeFileName

decodeLenient :: BS.ByteString -> Text
decodeLenient = Text.decodeUtf8With TextError.lenientDecode

nonEmptyText :: Text -> Maybe Text
nonEmptyText t = if Text.null (Text.strip t) then Nothing else Just t

nonEmptySqlText :: SqlValue -> Maybe Text
nonEmptySqlText (SqlText t) = nonEmptyText t
nonEmptySqlText _ = Nothing

sqlInt :: SqlValue -> Int64
sqlInt (SqlInteger n) = n
sqlInt _ = 0

sqlMaybeInt :: SqlValue -> Maybe Int64
sqlMaybeInt (SqlInteger n) = Just n
sqlMaybeInt _ = Nothing

orElseMaybe :: Maybe a -> Maybe a -> Maybe a
orElseMaybe (Just a) _ = Just a
orElseMaybe Nothing b = b
