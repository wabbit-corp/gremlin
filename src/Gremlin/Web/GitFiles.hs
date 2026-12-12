module Gremlin.Web.GitFiles
  ( webLockTimeoutSeconds
  , VerifiedLiveState (..)
  , WatchedRepo (..)
  , WatchedRepoView (..)
  , watchedRepoView
  , withLiveState
  , withLiveStateDatabase
  , FormFailure (..)
  , DocFormFailure (..)
  , SecretFormFailure (..)
  , GitCommitListItem (..)
  , repoHasCommits
  , listRepoCommits
  , LinkedWorktree (..)
  , GitFileHistory (..)
  , GitRefKind (..)
  , ResolvedGitFileRef (..)
  , tryGitOrIO
  , tryDomain
  , parseWebTags
  , validActionId
  , repositoryMarkdownFiles
  , readRepositoryMarkdown
  , readRepositoryMarkdownInRoot
  , safeRepositoryMarkdownPath
  , safeRepositoryMarkdownPathInRoot
  , listLinkedWorktrees
  , listLocalBranches
  , findPathInLocalBranches
  , findPathInGitHistory
  , gitObjectIsBlob
  , validateGitFileRef
  , readGitMarkdownBlob
  , imageExtensionMime
  , validRepositoryImagePath
  , safeRepositoryImagePath
  , sniffImageExtension
  , computeRelativePortablePath
  , repositoryName
  , summarize
  , statusLabel
  , statusClass
  , statusRank
  , timeElement
  , displayTimestamp
  , displayDate
  , timestampFormat
  , formatUtc
  , pathParts
  , lastPathPart
  , securityHeaders
  , eventStreamHeaders
  , html
  , plain
  , javascript
  , jsonResponse
  , font
  , png
  ) where

import Control.Applicative ((<|>))
import Control.Concurrent (MVar, modifyMVar)
import Control.Exception (Handler (..), IOException, catches)
import Control.Monad (filterM)
import Data.Aeson (Value, encode)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BSBuilder
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as LBS
import Data.Char (isAlphaNum, isSpace)
import Data.IORef (IORef)
import Data.List (find, nub, sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, listToMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Data.Time (UTCTime, ZonedTime, defaultTimeLocale, formatTime, zonedTimeToUTC)
import Data.Time.Format.ISO8601 (iso8601ParseM)
import Gremlin.Anchor (rollbackAnchorRevision, validateAnchor)
import Gremlin.Commands (HealthRefused (..))
import Gremlin.Crypto (CryptoError (..))
import Gremlin.Database (Database, DatabaseError (..), withDatabase)
import Gremlin.Health (HealthFinding (..), findingCode)
import Gremlin.Identity (Identity)
import Gremlin.Lease (LeaseCache, LiveLease, activeLeasesCached)
import Gremlin.PathSafety (isRepoMarkdownPath, safeRepoMarkdown, safeRepoMarkdownInRoot)
import Gremlin.Projection (ensureProjection)
import Gremlin.Projection.Schema (initializeSchema)
import Gremlin.Repository (Repository (..), gitBytes, gitText, gitTextInput, isInternalEventCommit, listRefTips)
import Gremlin.Trust
  ( TrustContext
  , deriveDatabaseKey
  , loadTrust
  , trustContextState
  , trustStateVisibility
  , trustVerificationView
  )
import Gremlin.Types (GremlinError (..), VisibilityMode (..), errorCodeHttpStatus)
import Gremlin.Watch (RepositoryWatch, cachedMarkdownInventory)
import Gremlin.Web.Html (Html, attr, el, renderHtmlUtf8, text, title_)
import Gremlin.Web.Markdown
  ( CommitSummary (..)
  , isLowerHexChar
  , resolveCommitSummaries
  , tshow
  )
import Network.HTTP.Types
import Network.Wai (Response, responseBuilder)
import System.Directory (canonicalizePath, doesDirectoryExist, doesFileExist, pathIsSymbolicLink)
import System.FileLock (SharedExclusive (Shared), withFileLock)
import System.FilePath ((</>), isAbsolute, makeRelative, takeExtension, takeFileName)
import System.IO (IOMode (ReadMode), hFileSize, withBinaryFile)
import System.IO.Error (tryIOError)
import Text.Read (readMaybe)

webLockTimeoutSeconds :: Int
webLockTimeoutSeconds = 10

data VerifiedLiveState = VerifiedLiveState
  { verifiedRefs :: ![(Text, Text)]
  , verifiedValidationRevision :: !Text
  , verifiedContext :: !TrustContext
  }


data FormFailure = FormFailure
  { failureAction :: !Text
  , failureActionId :: !Text
  , failureBody :: !Text
  , failureTitle :: !(Maybe Text)
  , failureStatus :: !(Maybe Text)
  , failureTags :: !(Maybe Text)
  , failureDependsOn :: !(Maybe Text)
  , failureMessage :: !Text
  }

data DocFormFailure = DocFormFailure
  { docFailurePath :: !Text
  , docFailureTitle :: !Text
  , docFailureTags :: !Text
  , docFailureContent :: !Text
  , docFailureMessage :: !Text
  }

data SecretFormFailure = SecretFormFailure
  { secretFailureName :: !Text
  , secretFailureDescription :: !Text
  , secretFailureMessage :: !Text
  }

data GitCommitListItem = GitCommitListItem
  { gciFullSha :: !Text
  , gciAuthor :: !Text
  , gciDate :: !Text
  , gciSubject :: !Text
  }
  deriving stock (Eq, Show)


data WatchedRepo = WatchedRepo
  { watchedId :: !Text
  , watchedRepository :: !Repository
  , watchedIdentity :: !Identity
  , watchedVerifiedState :: !(MVar VerifiedLiveState)
  , watchedLeaseCache :: !LeaseCache
  , watchedFiles :: !RepositoryWatch
  , watchedFileIndex :: !(MVar (Maybe (Integer, UTCTime)))
  , watchedConvRefresh :: !(MVar (Maybe UTCTime))
  , watchedIndexRevision :: !(IORef Integer)
  }


-- | Least-privilege read-only view of a watched repository passed to HTML page
-- renderers. Carries no signing 'Identity'.
data WatchedRepoView = WatchedRepoView
  { watchedViewId :: !Text
  , watchedViewRepository :: !Repository
  }

watchedRepoView :: WatchedRepo -> WatchedRepoView
watchedRepoView w = WatchedRepoView
  { watchedViewId = watchedId w
  , watchedViewRepository = watchedRepository w
  }

withLiveState :: WatchedRepo -> (TrustContext -> [(Text, Text)] -> Database -> [LiveLease] -> [Text] -> IO a) -> IO a
withLiveState watched action = do
  let repo = watchedRepository watched
      identity = watchedIdentity watched
  withFileLock (repositoryCommonGitDir repo </> "gremlin" </> "writer.lock") Shared $ \_ -> do
    refs <- listRefTips repo "refs/gremlin/"
    context <- modifyMVar (watchedVerifiedState watched) $ \cached -> do
      if verifiedRefs cached == refs
        then do
          validationKey <- rollbackAnchorRevision repo (verifiedContext cached)
          if validationKey == verifiedValidationRevision cached
            then pure (cached, verifiedContext cached)
            else do
              validateAnchor repo (verifiedContext cached)
              validatedKey <- rollbackAnchorRevision repo (verifiedContext cached)
              let updated = cached {verifiedValidationRevision = validatedKey}
              pure (updated, verifiedContext updated)
        else do
          loaded <- loadTrust repo identity
          validateAnchor repo loaded
          validationKey <- rollbackAnchorRevision repo loaded
          let updated = VerifiedLiveState refs validationKey loaded
          pure (updated, loaded)
    withLiveStateDatabase repo context $ \_ database -> do
      leases <- activeLeasesCached (watchedLeaseCache watched) repo (trustVerificationView context)
      markdown <- cachedMarkdownInventory (watchedFiles watched) (repositoryMarkdownFiles repo)
      action context refs database leases markdown

withLiveStateDatabase :: Repository -> TrustContext ->
  (TrustContext -> Database -> IO a) -> IO a
withLiveStateDatabase repo context action = do
  key <- case trustStateVisibility (trustContextState context) of
    Private -> Just <$> deriveDatabaseKey context
    Public -> pure Nothing
  withFileLock (repositoryCommonGitDir repo </> "gremlin" </> "cache.lock") Shared $ \_ ->
    withDatabase (repositoryRuntimeDir repo </> "db.sqlite3") key $ \database -> do
      initializeSchema database
      _ <- ensureProjection repo context database
      action context database

parseWebTags :: Text -> [Text]
parseWebTags raw =
  nub (filter (not . Text.null) (map (Text.toLower . Text.strip) (Text.split (\c -> c == ',' || isSpace c) raw)))


imageExtensionMime :: Text -> Maybe BS.ByteString
imageExtensionMime ext = case Text.toLower ext of
  ".png" -> Just "image/png"
  ".jpg" -> Just "image/jpeg"
  ".jpeg" -> Just "image/jpeg"
  ".gif" -> Just "image/gif"
  ".webp" -> Just "image/webp"
  ".avif" -> Just "image/avif"
  _ -> Nothing

validRepositoryImagePath :: Text -> Bool
validRepositoryImagePath path =
  let parts = Text.splitOn "/" path
      ext = Text.pack (takeExtension (Text.unpack path))
  in not (Text.null path) && not (isAbsolute (Text.unpack path)) &&
    all (\part -> not (Text.null part) && part /= "." && part /= "..") parts &&
    ".git" `notElem` parts && ".gremlin" `notElem` parts &&
    isJust (imageExtensionMime ext)

safeRepositoryImagePath :: Repository -> Text -> IO Bool
safeRepositoryImagePath repo path
  | not (validRepositoryImagePath path) = pure False
  | otherwise = do
      let rootDir = repositoryRoot repo
          candidate = rootDir </> Text.unpack path
      exists <- doesFileExist candidate
      if not exists then pure False else do
        let components = drop 1 (scanl (</>) rootDir (map Text.unpack (Text.splitOn "/" path)))
        symbolic <- or <$> mapM pathIsSymbolicLink components
        root <- canonicalizePath rootDir
        resolved <- canonicalizePath candidate
        let relative = Text.replace "\\" "/" (Text.pack (makeRelative root resolved))
            parts = Text.splitOn "/" relative
        pure (not symbolic && not (isAbsolute (Text.unpack relative)) &&
          not (".." `elem` parts) && ".git" `notElem` parts && ".gremlin" `notElem` parts)


sniffImageExtension :: BS.ByteString -> Maybe Text
sniffImageExtension bytes
  | BS.pack [0x89, 0x50, 0x4e, 0x47, 0x0d, 0x0a, 0x1a, 0x0a] `BS.isPrefixOf` bytes = Just ".png"
  | BS.pack [0xff, 0xd8, 0xff] `BS.isPrefixOf` bytes = Just ".jpg"
  | "GIF87a" `BS.isPrefixOf` bytes || "GIF89a" `BS.isPrefixOf` bytes = Just ".gif"
  | BS.length bytes >= 12 && "RIFF" `BS.isPrefixOf` bytes && BS.take 4 (BS.drop 8 bytes) == "WEBP" = Just ".webp"
  | otherwise = Nothing

computeRelativePortablePath :: Text -> Text -> Text
computeRelativePortablePath fromDocPath toRepoPath =
  let fromParts = case reverse (Text.splitOn "/" fromDocPath) of
        [] -> []
        (_ : revDir) -> reverse revDir
      toParts = Text.splitOn "/" toRepoPath
      stripShared (x : xs) (y : ys) | x == y = stripShared xs ys
      stripShared xs ys = (xs, ys)
      (remFrom, remTo) = stripShared fromParts toParts
      ups = replicate (length remFrom) ".."
  in Text.intercalate "/" (ups <> remTo)


tryGitOrIO :: IO a -> IO (Either Text a)
tryGitOrIO action =
  (Right <$> action) `catches`
    [ Handler (\(err :: GremlinError) -> pure (Left (gremlinErrorMessage err)))
    , Handler (\(problem :: IOException) -> pure (Left (Text.pack (show problem))))
    ]

tryDomain :: IO a -> IO (Either (Status, Text) a)
tryDomain action =
  (Right <$> action) `catches`
    [ Handler (\(HealthRefused findings) ->
        let summary = Text.intercalate "; " (map (\f -> findingCode f <> ": " <> findingMessage f) findings)
        in pure (Left (status422, "Blocked by repository health check: " <> summary)))
    , Handler (\(err :: GremlinError) ->
        pure (Left (httpStatusFor (errorCodeHttpStatus (gremlinErrorCode err)), gremlinErrorMessage err)))
    , Handler (\(err :: DatabaseError) -> case err of
        DatabaseBusy msg -> pure (Left (status503, msg))
        DatabaseAuthFailed msg -> pure (Left (status403, msg))
        DatabaseFault _ msg -> pure (Left (status500, msg)))
    , Handler (\(err :: CryptoError) ->
        pure (Left (status500, cryptoErrorMessage err)))
    , Handler (\(problem :: IOException) ->
        pure (Left (status500, Text.pack (show problem))))
    ]
 where
  httpStatusFor code = case code of
    400 -> status400
    403 -> status403
    404 -> status404
    409 -> status409
    422 -> status422
    503 -> status503
    _ -> status500


repositoryMarkdownFiles :: Repository -> IO [Text]
repositoryMarkdownFiles repo = do
  res <- tryGitOrIO (gitBytes repo ["ls-files", "--cached", "--others", "--exclude-standard", "-z"])
  case res of
    Left _ -> pure []
    Right output ->
      let paths = [p | raw <- BS.split 0 output, not (BS.null raw), Right p <- [Text.decodeUtf8' raw]]
      in filterM available (filter isRepoMarkdownPath paths)
 where
  available path = safeRepositoryMarkdownPath repo path

data LinkedWorktree = LinkedWorktree
  { worktreeKey :: !Text
  , worktreeRoot :: !FilePath
  , worktreeLabel :: !Text
  , worktreeBranch :: !(Maybe Text)
  }
  deriving stock (Eq, Show)

data GitFileHistory
  = HistoryRenamed !Text !Text !Text !Text -- commitSha, date, subject, newPath
  | HistoryDeleted !Text !Text !Text !Text -- deleteSha, parentSha, date, subject
  | HistoryRevision !Text !Text !Text      -- commitSha, date, subject
  deriving stock (Eq, Show)

readRepositoryMarkdown :: Repository -> Text -> IO (Either Text Text)
readRepositoryMarkdown repo = readRepositoryMarkdownInRoot (repositoryRoot repo)

readRepositoryMarkdownInRoot :: FilePath -> Text -> IO (Either Text Text)
readRepositoryMarkdownInRoot rootDir path = do
  let fullPath = rootDir </> Text.unpack path
  safe <- safeRepositoryMarkdownPathInRoot rootDir path
  if not safe then pure (Left "Repository Markdown path escapes the repository.") else do
    result <- tryIOError $ withBinaryFile fullPath ReadMode $ \handle -> do
      size <- hFileSize handle
      if size > maxMarkdownBytes
        then pure (Left "Repository Markdown files larger than 2 MiB are not rendered.")
        else do
          bytes <- BS.hGet handle (fromIntegral size)
          pure $ either (const (Left "Repository Markdown must be UTF-8.")) Right (Text.decodeUtf8' bytes)
    pure (either (Left . Text.pack . show) id result)
 where
  maxMarkdownBytes = 2 * 1024 * 1024

safeRepositoryMarkdownPath :: Repository -> Text -> IO Bool
safeRepositoryMarkdownPath = safeRepoMarkdown

safeRepositoryMarkdownPathInRoot :: FilePath -> Text -> IO Bool
safeRepositoryMarkdownPathInRoot = safeRepoMarkdownInRoot

listLinkedWorktrees :: Repository -> IO [LinkedWorktree]
listLinkedWorktrees repo = do
  res <- tryGitOrIO (gitText repo ["worktree", "list", "--porcelain"])
  case res of
    Left _ -> pure []
    Right output -> do
      currentRoot <- canonicalizePath (repositoryRoot repo)
      let blocks = parseWorktreeBlocks (Text.lines output)
      valid <- fmap concat $ mapM (\(wtPath, wtBranch, isBare, isPrunable) -> do
        if isBare || isPrunable
          then pure []
          else do
            exists <- doesDirectoryExist wtPath
            if not exists then pure [] else do
              canon <- canonicalizePath wtPath
              if canon == currentRoot then pure [] else pure [(canon, wtBranch)]
        ) blocks
      let sorted = take 32 (sortOn fst valid)
      pure
        [ LinkedWorktree
            { worktreeKey = tshow idx <> "-" <> sanitizeKey (Text.pack (takeFileName wtRoot))
            , worktreeRoot = wtRoot
            , worktreeLabel = Text.pack (takeFileName wtRoot)
            , worktreeBranch = wtBranch
            }
        | (idx, (wtRoot, wtBranch)) <- zip [1 :: Int ..] sorted
        ]
 where
  sanitizeKey = Text.filter (\c -> isAlphaNum c || c == '-' || c == '_' || c == '.')
  parseWorktreeBlocks [] = []
  parseWorktreeBlocks ls =
    let (block, rest) = break (Text.null . Text.strip) ls
        after = dropWhile (Text.null . Text.strip) rest
    in maybe id (:) (parseBlock block) (parseWorktreeBlocks after)
  parseBlock ls = do
    pathLine <- find ("worktree " `Text.isPrefixOf`) ls
    let wtPath = Text.unpack (Text.drop 9 pathLine)
        wtBranch = do
          branchLine <- find ("branch " `Text.isPrefixOf`) ls
          let rawRef = Text.drop 7 branchLine
          pure (fromMaybe rawRef (Text.stripPrefix "refs/heads/" rawRef))
        isBare = any (== "bare") ls
        isPrunable = any ("prunable" `Text.isPrefixOf`) ls
    pure (wtPath, wtBranch, isBare, isPrunable)

listLocalBranches :: Repository -> IO [(Text, Text)]
listLocalBranches repo = do
  res <- tryGitOrIO (gitText repo ["for-each-ref", "--sort=-committerdate", "--format=%(refname:short)%09%(objectname)", "refs/heads/"])
  pure $ case res of
    Left _ -> []
    Right out ->
      [ (branch, sha)
      | line <- take 200 (Text.lines out)
      , [branch, sha] <- [Text.splitOn "\t" line]
      , not (Text.null branch)
      ]

repoHasCommits :: Repository -> IO Bool
repoHasCommits repo = do
  res <- tryGitOrIO (gitText repo ["rev-parse", "--verify", "--quiet", "HEAD"])
  pure (either (const False) (not . Text.null . Text.strip) res)

listRepoCommits :: Repository -> Maybe Text -> Int -> IO [GitCommitListItem]
listRepoCommits repo maybeBranch limit = do
  let refArg = case maybeBranch of
        Just branch | not (Text.null branch) -> ["refs/heads/" <> Text.unpack branch]
        _ -> ["HEAD"]
      fetchLimit = max 1 (min 500 (limit * 2))
  res <- tryGitOrIO $ gitText repo
    (["log", "-n", show fetchLimit, "--format=%H%x09%an%x09%ae%x09%aI%x09%s"] <> refArg)
  pure $ case res of
    Left _ -> []
    Right out ->
      take limit
        [ GitCommitListItem sha author date subject
        | line <- Text.lines out
        , [sha, author, email, date, subject] <- [Text.splitOn "\t" line]
        , Text.length sha == 40
        , not (isInternalEventCommit email subject)
        ]

findPathInLocalBranches :: Repository -> Text -> IO [(Text, Text)]
findPathInLocalBranches repo normPath = do
  branches <- listLocalBranches repo
  curBranchRes <- tryGitOrIO (Text.strip <$> gitText repo ["symbolic-ref", "--short", "HEAD"])
  let curBranch = either (const Nothing) (\b -> if Text.null b then Nothing else Just b) curBranchRes
      otherBranches = filter (\(b, _) -> Just b /= curBranch) branches
  if null otherBranches
    then pure []
    else do
      let specs = ["refs/heads/" <> b <> ":" <> normPath | (b, _) <- otherBranches]
      checkRes <- tryGitOrIO (gitTextInput repo ["cat-file", "--batch-check"] (Text.encodeUtf8 (Text.unlines specs)))
      pure $ case checkRes of
        Left _ -> []
        Right out ->
          [ branchEntry
          | (branchEntry, line) <- zip otherBranches (Text.lines out)
          , _ : "blob" : _ <- [Text.words line]
          ]

findPathInGitHistory :: Repository -> Text -> IO (Maybe GitFileHistory)
findPathInGitHistory repo normPath = do
  logRes <- tryGitOrIO (gitText repo ["log", "-n", "1", "--format=%H%x09%P%x09%aI%x09%s", "--", Text.unpack normPath])
  case logRes of
    Left _ -> pure Nothing
    Right out -> case Text.lines out of
      (line : _) -> case Text.splitOn "\t" line of
        [sha, parentsText, date, subject] | Text.length sha == 40 -> do
          statusRes <- tryGitOrIO (gitText repo ["show", "--name-status", "--find-renames", "--format=", Text.unpack sha])
          let statusLines = either (const []) Text.lines statusRes
              renameTarget = listToMaybe
                [ newP
                | sl <- statusLines
                , (code : oldP : newP : _) <- [Text.splitOn "\t" sl]
                , "R" `Text.isPrefixOf` code
                , oldP == normPath
                ]
              wasDeleted = any (\sl -> case Text.splitOn "\t" sl of
                ("D" : oldP : _) -> oldP == normPath
                _ -> False) statusLines
          case renameTarget of
            Just newPath | isRepoMarkdownPath newPath ->
              pure (Just (HistoryRenamed sha date subject newPath))
            _ | wasDeleted -> case Text.words parentsText of
                (parentSha : _) -> do
                  hasBlob <- gitObjectIsBlob repo (parentSha <> ":" <> normPath)
                  pure (if hasBlob then Just (HistoryDeleted sha parentSha date subject) else Nothing)
                [] -> pure Nothing
            _ -> do
              hasBlob <- gitObjectIsBlob repo (sha <> ":" <> normPath)
              pure (if hasBlob then Just (HistoryRevision sha date subject) else Nothing)
        _ -> pure Nothing
      [] -> pure Nothing

gitObjectIsBlob :: Repository -> Text -> IO Bool
gitObjectIsBlob repo spec = do
  res <- tryGitOrIO (Text.strip <$> gitText repo ["cat-file", "-t", Text.unpack spec])
  pure (res == Right "blob")

data GitRefKind
  = GitRefLocalBranch !Text
  | GitRefCommit
  deriving stock (Eq, Show)

data ResolvedGitFileRef = ResolvedGitFileRef
  { rgfSpec :: !Text
  , rgfKind :: !GitRefKind
  , rgfSha :: !Text
  }
  deriving stock (Eq, Show)

validateGitFileRef :: Repository -> Text -> IO (Maybe ResolvedGitFileRef)
validateGitFileRef repo rawRef
  | Text.null rawRef || "-" `Text.isPrefixOf` rawRef || Text.any isSpace rawRef ||
    "refs/gremlin/" `Text.isPrefixOf` rawRef || ".." `Text.isInfixOf` rawRef || "@{" `Text.isInfixOf` rawRef =
      pure Nothing
  | otherwise = do
      branches <- listLocalBranches repo
      case lookup rawRef branches of
        Just sha -> pure (Just (ResolvedGitFileRef ("refs/heads/" <> rawRef) (GitRefLocalBranch rawRef) sha))
        Nothing ->
          let lower = Text.toLower rawRef
          in if Text.length lower >= 7 && Text.length lower <= 40 && Text.all isLowerHexChar lower
               then do
                 summaries <- resolveCommitSummaries repo [lower]
                 case Map.lookup lower summaries of
                   Just CommitSummary {..} ->
                     pure (Just (ResolvedGitFileRef commitFullSha GitRefCommit commitFullSha))
                   Nothing -> pure Nothing
               else pure Nothing

readGitMarkdownBlob :: Repository -> Text -> Text -> IO (Either Text Text)
readGitMarkdownBlob repo refSpec normPath = do
  let spec = Text.unpack (refSpec <> ":" <> normPath)
  sizeRes <- tryGitOrIO (Text.strip <$> gitText repo ["cat-file", "-s", spec])
  case sizeRes of
    Left _ -> pure (Left "File does not exist at this Git revision.")
    Right sizeText -> case readMaybe (Text.unpack sizeText) :: Maybe Integer of
      Nothing -> pure (Left "Could not read Git blob size.")
      Just size | size > maxMarkdownBytes ->
        pure (Left "Repository Markdown files larger than 2 MiB are not rendered.")
      Just _ -> do
        bytesRes <- tryGitOrIO (gitBytes repo ["cat-file", "blob", spec])
        pure $ case bytesRes of
          Left _ -> Left "Could not read file from Git."
          Right bytes -> either (const (Left "Repository Markdown must be UTF-8.")) Right (Text.decodeUtf8' bytes)
 where
  maxMarkdownBytes = 2 * 1024 * 1024


repositoryName :: Repository -> Text
repositoryName = Text.pack . takeFileName . repositoryRoot


summarize :: Text -> Text
summarize compact =
  let prefix = Text.take 220 compact
      wholeWords = Text.stripEnd (Text.dropWhileEnd (/= ' ') prefix)
      clipped = if Text.null wholeWords then prefix else wholeWords
  in if Text.length compact > 220 then clipped <> "…" else compact


validActionId :: Text -> Bool
validActionId value = Text.length value == 22 && Text.all (\character ->
  character `elem` ['a' .. 'z'] || character `elem` ['A' .. 'Z'] ||
  character `elem` ['0' .. '9'] || character == '-' || character == '_') value


statusLabel :: Text -> Text
statusLabel status = case status of
  "backlog" -> "Backlog"
  "ready" -> "Ready"
  "in_progress" -> "In progress"
  "blocked" -> "Blocked"
  "done" -> "Done"
  "cancelled" -> "Cancelled"
  _ -> Text.replace "_" " " status

statusRank :: Text -> Int
statusRank status = fromMaybe 6 (lookup status (zip ["in_progress", "blocked", "ready", "backlog", "done", "cancelled"] [0 ..]))

timeElement :: (Text -> Text) -> Text -> Html
timeElement display raw =
  el "time" [attr "datetime" raw, title_ raw] (text (display raw))

parseIsoUtc :: Text -> Maybe UTCTime
parseIsoUtc raw =
  let s = Text.unpack raw
  in (iso8601ParseM s :: Maybe UTCTime) <|> (zonedTimeToUTC <$> (iso8601ParseM s :: Maybe ZonedTime))

displayTimestamp :: Text -> Text
displayTimestamp raw = maybe raw (formatUtc timestampFormat) (parseIsoUtc raw)

displayDate :: Text -> Text
displayDate raw = maybe (Text.take 10 raw) (formatUtc "%-d %b %Y") (parseIsoUtc raw)

timestampFormat :: String
timestampFormat = "%-d %b %Y, %H:%M UTC"

formatUtc :: String -> UTCTime -> Text
formatUtc format = Text.pack . formatTime defaultTimeLocale format


pathParts :: Text -> [Text]
pathParts path = filter (not . Text.null) (Text.splitOn "/" withoutScheme)
 where
  withoutScheme = fromMaybe path (Text.stripPrefix "gremlin:/" path)

lastPathPart :: Text -> Text
lastPathPart path = case reverse (pathParts path) of
  value : _ -> value
  [] -> path


statusClass :: Text -> Text
statusClass status = case status of
  "backlog" -> "backlog"
  "ready" -> "ready"
  "in_progress" -> "in-progress"
  "blocked" -> "blocked"
  "done" -> "done"
  "cancelled" -> "cancelled"
  _ -> "unknown"

securityHeaders :: ResponseHeaders
securityHeaders =
  [ ("Content-Security-Policy", "default-src 'none'; style-src 'self' 'unsafe-inline'; script-src 'self'; connect-src 'self'; font-src 'self'; img-src 'self' data:; base-uri 'none'; form-action 'self'; frame-ancestors 'none'")
  , ("X-Content-Type-Options", "nosniff")
  -- no-referrer also makes Chrome send Origin: null on native form POSTs.
  -- Retain same-origin provenance while still hiding referrers off-origin.
  , ("Referrer-Policy", "same-origin")
  , ("Cache-Control", "no-store")
  ]

eventStreamHeaders :: ResponseHeaders
eventStreamHeaders =
  [ (hContentType, "text/event-stream; charset=utf-8")
  , (hCacheControl, "no-store")
  , ("X-Accel-Buffering", "no")
  , ("X-Content-Type-Options", "nosniff")
  ]

html :: Status -> Html -> Response
html status body = responseBuilder status ((hContentType, "text/html; charset=utf-8") : securityHeaders)
  (BSBuilder.byteString (renderHtmlUtf8 body))

plain :: Status -> BS.ByteString -> Response
plain status body = responseBuilder status ((hContentType, "text/plain; charset=utf-8") : securityHeaders)
  (BSBuilder.byteString body)

javascript :: Status -> Text -> Response
javascript status body = responseBuilder status ((hContentType, "text/javascript; charset=utf-8") : securityHeaders)
  (BSBuilder.byteString (Text.encodeUtf8 body))

jsonResponse :: Status -> Value -> Response
jsonResponse status body = responseBuilder status
  ((hContentType, "application/json; charset=utf-8") :
   (hContentLength, BS8.pack (show (BS.length payload))) : securityHeaders)
  (BSBuilder.byteString payload)
 where
  payload = LBS.toStrict (encode body)

font :: BS.ByteString -> Response
font body = responseBuilder status200
  [(hContentType, "font/woff2"), (hCacheControl, "public, max-age=3600"),
   ("X-Content-Type-Options", "nosniff")]
  (BSBuilder.byteString body)

png :: BS.ByteString -> Response
png body = responseBuilder status200
  [(hContentType, "image/png"), (hCacheControl, "public, max-age=3600"),
   ("X-Content-Type-Options", "nosniff")]
  (BSBuilder.byteString body)

