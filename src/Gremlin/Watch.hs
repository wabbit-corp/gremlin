module Gremlin.Watch
  ( RepositoryWatch
  , newRepositoryWatch
  , watchGeneration
  , watchNativeActive
  , invalidateRepositoryWatch
  , clearMarkdownInventory
  , cachedMarkdownInventory
  , cachedMarkdownInventoryWithTtl
  , startRepositoryWatch
  ) where

import Control.Concurrent (MVar, modifyMVar, modifyMVar_, newMVar)
import Control.Exception (catch, finally, onException, throwIO)
import Control.Monad (when)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.List (stripPrefix)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (NominalDiffTime, UTCTime, diffUTCTime, getCurrentTime)
import GHC.IO.Exception (IOErrorType (InvalidArgument))
import Gremlin.Repository (Repository (..))
import System.Directory (canonicalizePath)
import System.FilePath ((</>), dropTrailingPathSeparator, makeRelative, splitDirectories, takeExtension, takeFileName)
import qualified System.FSNotify as FS
import System.IO.Error (ioeGetErrorType, isDoesNotExistError)

-- All state is process-local; no repository or database format changes.
-- When no native fsnotify watcher is attached (startup failure, polling
-- fallback, or stopped), cached inventory entries expire after a short TTL
-- rather than staying stale indefinitely.
data RepositoryWatch = RepositoryWatch
  !(IORef Integer)
  !(IORef Bool)
  !(MVar (Maybe (UTCTime, [Text])))
  deriving stock (Eq)

defaultFallbackInventoryTtl :: NominalDiffTime
defaultFallbackInventoryTtl = 2

newRepositoryWatch :: IO RepositoryWatch
newRepositoryWatch = RepositoryWatch <$> newIORef 0 <*> newIORef False <*> newMVar Nothing

watchGeneration :: RepositoryWatch -> IO Integer
watchGeneration (RepositoryWatch generation _ _) = readIORef generation

watchNativeActive :: RepositoryWatch -> IO Bool
watchNativeActive (RepositoryWatch _ native _) = readIORef native

clearMarkdownInventory :: RepositoryWatch -> IO ()
clearMarkdownInventory (RepositoryWatch _ _ inventory) =
  modifyMVar_ inventory (const (pure Nothing))

invalidateRepositoryWatch :: RepositoryWatch -> Bool -> IO ()
invalidateRepositoryWatch watch@(RepositoryWatch generation _ _) inventoryChanged = do
  when inventoryChanged (clearMarkdownInventory watch)
  atomicModifyIORef' generation (\value -> (value + 1, ()))

cachedMarkdownInventory :: RepositoryWatch -> IO [Text] -> IO [Text]
cachedMarkdownInventory = cachedMarkdownInventoryWithTtl defaultFallbackInventoryTtl

cachedMarkdownInventoryWithTtl :: NominalDiffTime -> RepositoryWatch -> IO [Text] -> IO [Text]
cachedMarkdownInventoryWithTtl fallbackTtl (RepositoryWatch _ native inventory) fetch =
  modifyMVar inventory $ \cached -> do
    isNative <- readIORef native
    now <- getCurrentTime
    case cached of
      Just (cachedAt, paths)
        | isNative || (fallbackTtl > 0 && diffUTCTime now cachedAt < fallbackTtl) ->
            pure (cached, paths)
      _ -> do
        paths <- fetch
        pure (Just (now, paths), paths)

startRepositoryWatch :: FS.WatchManager -> Repository -> RepositoryWatch -> IO (IO ())
startRepositoryWatch manager repo watch@(RepositoryWatch _ native _) = do
  root <- canonicalizePath (repositoryRoot repo)
  common <- canonicalizePath (repositoryCommonGitDir repo)
  gitDir <- canonicalizePath (repositoryGitDir repo)
  let gitIndexParts = relativeSubpathParts common (gitDir </> "index")
  stopFiles <- FS.watchTree manager root (relevantFile root) fileChanged
  stopGit <- FS.watchTree manager common (relevantGit common gitIndexParts) (gitChanged common gitIndexParts)
    `onException` safeStop stopFiles
  -- A linked worktree's gitDir is usually inside common (e.g. common/worktrees/<name>),
  -- already covered by stopGit above. Only add a separate watcher if gitDir lives
  -- outside common, avoiding duplicate inotify watch descriptors on Linux.
  stopIndex <- (case gitIndexParts of
    Just _ -> pure (pure ())
    Nothing ->
      FS.watchDir manager gitDir (\event -> takeFileName (FS.eventPath event) == "index")
        (\_ -> invalidateRepositoryWatch watch True))
    `onException` (safeStop stopFiles `finally` safeStop stopGit)
  clearMarkdownInventory watch
  writeIORef native True
  pure ((writeIORef native False >> clearMarkdownInventory watch)
    `finally` safeStop stopFiles `finally` safeStop stopGit `finally` safeStop stopIndex)
 where
  relevantFile root event =
    let parts = pathSegments (makeRelative root (FS.eventPath event))
        extension = Text.toLower (Text.pack (takeExtension (FS.eventPath event)))
    in ".git" `notElem` parts && ".gremlin" `notElem` parts &&
      (FS.eventIsDirectory event == FS.IsDirectory ||
       takeFileName (FS.eventPath event) == ".gitignore" ||
       extension `elem` [".md", ".markdown", ".mdown", ".mkd"])
  -- Some native backends report file creation/deletion as Modified rather
  -- than Added/Removed. Refresh the inventory on every relevant file event;
  -- it is still reused between changes rather than scanned on idle ticks.
  fileChanged _ = invalidateRepositoryWatch watch True
  gitParts common event = pathSegments (makeRelative common (FS.eventPath event))
  relevantGit common gitIndexParts event =
    let parts = gitParts common event
    in Just parts == gitIndexParts || case parts of
      "refs" : "gremlin" : _ -> True
      ["packed-refs"] -> True
      ["index"] -> True
      ["info", "exclude"] -> True
      _ -> False
  gitChanged common gitIndexParts event =
    let parts = gitParts common event
    in invalidateRepositoryWatch watch
      (Just parts == gitIndexParts || parts `elem` [["index"], ["info", "exclude"]])
  relativeSubpathParts base target =
    stripPrefix (pathSegments base) (pathSegments target)
  pathSegments = filter (not . null) . map dropTrailingPathSeparator . splitDirectories
  -- On Linux (inotify), the kernel auto-removes watches for deleted directories
  -- and shares watch descriptors across overlapping trees; removing an already
  -- invalidated watch throws InvalidArgument or DoesNotExist.
  safeStop action = action `catch` \err ->
    if isDoesNotExistError err || ioeGetErrorType err == InvalidArgument
      then pure ()
      else throwIO err
