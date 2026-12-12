module Gremlin.PathSafety
  ( portableAbsolutePath
  , normalizePortableRelPath
  , isRepoMarkdownPath
  , safeRepoFile
  , safeRepoFileInRoot
  , safeRepoMarkdown
  , safeRepoMarkdownInRoot
  , ensureSafeSubdirectory
  , validateRepoSourcePath
  ) where

import Control.Monad (foldM)
import Data.Text (Text)
import qualified Data.Text as Text
import Gremlin.Repository (Repository (repositoryRoot))
import System.Directory
  ( canonicalizePath
  , createDirectoryIfMissing
  , doesFileExist
  , doesPathExist
  , pathIsSymbolicLink
  )
import System.FilePath ((</>), isAbsolute, makeRelative, takeExtension)
import qualified System.FilePath.Posix as PosixPath
import qualified System.FilePath.Windows as WindowsPath
import System.IO.Error (tryIOError)

-- | True if the path is absolute on either POSIX or Windows (including drive
-- letters and UNC paths).
portableAbsolutePath :: Text -> Bool
portableAbsolutePath value =
  let stripped = Text.strip value
      raw = Text.unpack stripped
  in PosixPath.isAbsolute raw || WindowsPath.isAbsolute raw

-- | Validate and normalize a portable repository-relative path using @/@
-- separators. Rejects empty paths, absolute paths (POSIX or Windows), NUL
-- bytes, @.@, @..@, empty segments, @.git@, and @.gremlin@.
normalizePortableRelPath :: Text -> Maybe Text
normalizePortableRelPath raw =
  let unified = Text.replace "\\" "/" raw
      parts = Text.splitOn "/" unified
  in if Text.null unified
        || Text.any (== '\NUL') unified
        || portableAbsolutePath raw
        || any isForbiddenSegment parts
       then Nothing
       else Just unified
 where
  isForbiddenSegment segment =
    Text.null segment
      || segment == "."
      || segment == ".."
      || segment == ".git"
      || segment == ".gremlin"

-- | True if a path is a clean repository-relative Markdown path outside @.git@
-- and @.gremlin@.
isRepoMarkdownPath :: Text -> Bool
isRepoMarkdownPath path = case normalizePortableRelPath path of
  Nothing -> False
  Just normalized ->
    let extension = Text.toLower (Text.pack (takeExtension (Text.unpack normalized)))
    in extension `elem` [".md", ".markdown", ".mdown", ".mkd"]

-- | Verify that @path@ refers to an existing regular file strictly inside
-- @repositoryRoot repo@ with no symbolic links along any path component and no
-- access into @.git@ or @.gremlin@.
safeRepoFile :: Repository -> Text -> IO Bool
safeRepoFile repo = safeRepoFileInRoot (repositoryRoot repo)

safeRepoFileInRoot :: FilePath -> Text -> IO Bool
safeRepoFileInRoot rootDir path = case normalizePortableRelPath path of
  Nothing -> pure False
  Just normalized -> do
    let parts = Text.splitOn "/" normalized
        candidate = rootDir </> Text.unpack normalized
    exists <- doesFileExist candidate
    if not exists
      then pure False
      else do
        res <- tryIOError $ do
          let components = drop 1 (scanl (</>) rootDir (map Text.unpack parts))
          symbolic <- or <$> mapM pathIsSymbolicLink components
          root <- canonicalizePath rootDir
          resolved <- canonicalizePath candidate
          let relative = Text.replace "\\" "/" (Text.pack (makeRelative root resolved))
              relParts = Text.splitOn "/" relative
          pure $
            not symbolic
              && not (portableAbsolutePath relative)
              && not (isAbsolute (Text.unpack relative))
              && not (".." `elem` relParts)
              && ".git" `notElem` relParts
              && ".gremlin" `notElem` relParts
        pure (either (const False) id res)

safeRepoMarkdown :: Repository -> Text -> IO Bool
safeRepoMarkdown repo = safeRepoMarkdownInRoot (repositoryRoot repo)

safeRepoMarkdownInRoot :: FilePath -> Text -> IO Bool
safeRepoMarkdownInRoot rootDir path
  | not (isRepoMarkdownPath path) = pure False
  | otherwise = safeRepoFileInRoot rootDir path

-- | Safely ensure a chain of subdirectories exists under @rootDir@, checking
-- every segment with 'doesPathExist' + 'pathIsSymbolicLink' so dangling
-- symlinks (where 'doesDirectoryExist' returns 'False') are rejected before
-- directory creation or writes.
ensureSafeSubdirectory :: FilePath -> [FilePath] -> IO (Either Text FilePath)
ensureSafeSubdirectory rootDir segments = do
  checked <- foldM checkSegment (Right rootDir) segments
  case checked of
    Left err -> pure (Left err)
    Right targetDir -> do
      createDirectoryIfMissing True targetDir
      root <- canonicalizePath rootDir
      resolved <- canonicalizePath targetDir
      let relative = Text.replace "\\" "/" (Text.pack (makeRelative root resolved))
          relParts = Text.splitOn "/" relative
      if portableAbsolutePath relative || isAbsolute (Text.unpack relative) || ".." `elem` relParts
        then pure (Left "Refusing to write through a symbolic link outside the repository.")
        else pure (Right targetDir)
 where
  checkSegment (Left err) _ = pure (Left err)
  checkSegment (Right dir) seg = do
    let segText = Text.pack seg
    if Text.null segText || segText `elem` [".", "..", ".git", ".gremlin"] || Text.any (`elem` ['/', '\\', '\NUL']) segText
      then pure (Left "Invalid target directory segment.")
      else do
        let next = dir </> seg
        exists <- doesPathExist next
        isSym <- if exists
          then pathIsSymbolicLink next
          else either (const False) id <$> tryIOError (pathIsSymbolicLink next)
        if isSym
          then pure (Left "Refusing to write through a symbolic link.")
          else pure (Right next)

-- | Validate a repository-relative source path (for source anchors). Succeeds
-- for non-existent paths (an absent file satisfies an @absent@ anchor), but if
-- the path exists verifies that no path component is a symlink escaping the
-- repository root.
validateRepoSourcePath :: Repository -> Text -> IO (Either Text FilePath)
validateRepoSourcePath repo rawPath = case normalizePortableRelPath rawPath of
  Nothing -> pure (Left ("unsafe source-anchor path: " <> rawPath))
  Just normalized -> do
    let parts = Text.splitOn "/" normalized
        rootDir = repositoryRoot repo
        absolute = rootDir </> Text.unpack normalized
    exists <- doesPathExist absolute
    if not exists
      then pure (Right absolute)
      else do
        res <- tryIOError $ do
          let components = drop 1 (scanl (</>) rootDir (map Text.unpack parts))
          symbolic <- or <$> mapM pathIsSymbolicLink components
          root <- canonicalizePath rootDir
          resolved <- canonicalizePath absolute
          let relative = Text.replace "\\" "/" (Text.pack (makeRelative root resolved))
              relParts = Text.splitOn "/" relative
              escapes =
                symbolic
                  || portableAbsolutePath relative
                  || isAbsolute (Text.unpack relative)
                  || ".." `elem` relParts
                  || ".git" `elem` relParts
                  || ".gremlin" `elem` relParts
          pure escapes
        case res of
          Left _ -> pure (Left ("unable to inspect source-anchor path: " <> rawPath))
          Right True -> pure (Left ("source anchor escapes the repository through a symlink: " <> rawPath))
          Right False -> pure (Right absolute)
