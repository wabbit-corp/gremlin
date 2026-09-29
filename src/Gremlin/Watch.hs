module Gremlin.Watch
  ( RepositoryWatch
  , newRepositoryWatch
  , watchGeneration
  , invalidateRepositoryWatch
  , clearMarkdownInventory
  , cachedMarkdownInventory
  , startRepositoryWatch
  ) where

import Control.Concurrent (MVar, modifyMVar, modifyMVar_, newMVar)
import Control.Exception (onException)
import Control.Monad (when)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.Text (Text)
import qualified Data.Text as Text
import Gremlin.Repository (Repository (..))
import System.Directory (canonicalizePath)
import System.FilePath (makeRelative, splitDirectories, takeExtension, takeFileName)
import qualified System.FSNotify as FS

-- All state is process-local; no repository or database format changes.
data RepositoryWatch = RepositoryWatch !(IORef Integer) !(MVar (Maybe [Text]))
  deriving stock (Eq)

newRepositoryWatch :: IO RepositoryWatch
newRepositoryWatch = RepositoryWatch <$> newIORef 0 <*> newMVar Nothing

watchGeneration :: RepositoryWatch -> IO Integer
watchGeneration (RepositoryWatch generation _) = readIORef generation

clearMarkdownInventory :: RepositoryWatch -> IO ()
clearMarkdownInventory (RepositoryWatch _ inventory) =
  modifyMVar_ inventory (const (pure Nothing))

invalidateRepositoryWatch :: RepositoryWatch -> Bool -> IO ()
invalidateRepositoryWatch watch@(RepositoryWatch generation _) inventoryChanged = do
  when inventoryChanged (clearMarkdownInventory watch)
  atomicModifyIORef' generation (\value -> (value + 1, ()))

cachedMarkdownInventory :: RepositoryWatch -> IO [Text] -> IO [Text]
cachedMarkdownInventory (RepositoryWatch _ inventory) fetch =
  modifyMVar inventory $ \cached -> case cached of
    Just paths -> pure (cached, paths)
    Nothing -> do
      paths <- fetch
      pure (Just paths, paths)

startRepositoryWatch :: FS.WatchManager -> Repository -> RepositoryWatch -> IO (IO ())
startRepositoryWatch manager repo watch = do
  root <- canonicalizePath (repositoryRoot repo)
  common <- canonicalizePath (repositoryCommonGitDir repo)
  gitDir <- canonicalizePath (repositoryGitDir repo)
  stopFiles <- FS.watchTree manager root (relevantFile root) fileChanged
  stopGit <- FS.watchTree manager common (relevantGit common) (gitChanged common)
    `onException` stopFiles
  -- A linked worktree has its own index outside both its checkout and the
  -- common Git directory's root-level index.
  stopIndex <- (if gitDir == common then pure (pure ()) else
    FS.watchDir manager gitDir (\event -> takeFileName (FS.eventPath event) == "index")
      (\_ -> invalidateRepositoryWatch watch True))
    `onException` (stopFiles >> stopGit)
  pure (stopFiles >> stopGit >> stopIndex)
 where
  relevantFile root event =
    let parts = splitDirectories (makeRelative root (FS.eventPath event))
        extension = Text.toLower (Text.pack (takeExtension (FS.eventPath event)))
    in ".git" `notElem` parts && ".gremlin" `notElem` parts &&
      (FS.eventIsDirectory event == FS.IsDirectory ||
       takeFileName (FS.eventPath event) == ".gitignore" ||
       extension `elem` [".md", ".markdown", ".mdown", ".mkd"])
  -- Some native backends report file creation/deletion as Modified rather
  -- than Added/Removed. Refresh the inventory on every relevant file event;
  -- it is still reused between changes rather than scanned on idle ticks.
  fileChanged _ = invalidateRepositoryWatch watch True
  gitParts common event = splitDirectories (makeRelative common (FS.eventPath event))
  relevantGit common event = case gitParts common event of
    "refs" : "gremlin" : _ -> True
    ["packed-refs"] -> True
    ["index"] -> True
    ["info", "exclude"] -> True
    _ -> False
  gitChanged common event = invalidateRepositoryWatch watch
    (gitParts common event `elem` [["index"], ["info", "exclude"]])
