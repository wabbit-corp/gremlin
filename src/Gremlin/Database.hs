{-# LANGUAGE ForeignFunctionInterface #-}

module Gremlin.Database
  ( Database
  , SqlValue (..)
  , withDatabase
  , withReadOnlyDatabase
  , execute
  , query
  , initializeSchema
  , projectionSchemaId
  , clearProjection
  ) where

import Control.Exception (bracket, onException)
import Control.Monad (forM, forM_, unless, when)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Unsafe as BSU
import Data.Int (Int64)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.Encoding.Error as TextError
import Foreign.C.String (CString, withCString)
import Foreign.C.Types (CInt (..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Ptr (Ptr, castPtr, intPtrToPtr, nullPtr)
import Foreign.Storable (peek)
import System.IO.Error (tryIOError)

data CDatabase
data CStatement

newtype Database = Database (Ptr CDatabase)

data SqlValue
  = SqlNull
  | SqlInteger !Int64
  | SqlText !Text
  | SqlBlob !BS.ByteString
  deriving stock (Eq, Show)

foreign import ccall unsafe "sqlite3_open_v2"
  c_open :: CString -> Ptr (Ptr CDatabase) -> CInt -> CString -> IO CInt

foreign import ccall safe "sqlite3_close_v2"
  c_close :: Ptr CDatabase -> IO CInt

foreign import ccall unsafe "sqlite3_errmsg"
  c_errmsg :: Ptr CDatabase -> IO CString

-- Preparing/stepping can run SQLCipher's KDF or wait for a SQLite lock. Release
-- the Haskell capability so one connection cannot stall unrelated requests.
foreign import ccall safe "sqlite3_prepare_v2"
  c_prepare :: Ptr CDatabase -> CString -> CInt -> Ptr (Ptr CStatement) -> Ptr CString -> IO CInt

foreign import ccall safe "sqlite3_step"
  c_step :: Ptr CStatement -> IO CInt

foreign import ccall unsafe "sqlite3_finalize"
  c_finalize :: Ptr CStatement -> IO CInt

foreign import ccall unsafe "sqlite3_bind_null"
  c_bindNull :: Ptr CStatement -> CInt -> IO CInt

foreign import ccall unsafe "sqlite3_bind_int64"
  c_bindInt64 :: Ptr CStatement -> CInt -> Int64 -> IO CInt

foreign import ccall unsafe "sqlite3_bind_text"
  c_bindText :: Ptr CStatement -> CInt -> Ptr a -> CInt -> Ptr () -> IO CInt

foreign import ccall unsafe "sqlite3_bind_blob"
  c_bindBlob :: Ptr CStatement -> CInt -> Ptr a -> CInt -> Ptr () -> IO CInt

foreign import ccall unsafe "sqlite3_column_count"
  c_columnCount :: Ptr CStatement -> IO CInt

foreign import ccall unsafe "sqlite3_column_type"
  c_columnType :: Ptr CStatement -> CInt -> IO CInt

foreign import ccall unsafe "sqlite3_column_int64"
  c_columnInt64 :: Ptr CStatement -> CInt -> IO Int64

foreign import ccall unsafe "sqlite3_column_text"
  c_columnText :: Ptr CStatement -> CInt -> IO (Ptr a)

foreign import ccall unsafe "sqlite3_column_blob"
  c_columnBlob :: Ptr CStatement -> CInt -> IO (Ptr a)

foreign import ccall unsafe "sqlite3_column_bytes"
  c_columnBytes :: Ptr CStatement -> CInt -> IO CInt

foreign import ccall unsafe "sqlite3_key_v2"
  c_key :: Ptr CDatabase -> CString -> Ptr a -> CInt -> IO CInt

withDatabase :: FilePath -> Maybe BS.ByteString -> (Database -> IO a) -> IO a
withDatabase path key action = bracket open close $ \database -> do
  forM_ key (setKey database)
  initializeConnection database
  action database
 where
  open = BS.useAsCString (Text.encodeUtf8 (Text.pack path)) $ \pathPtr -> alloca $ \databasePtr -> do
    status <- c_open pathPtr databasePtr (2 + 4 + 65536) nullPtr
    pointer <- peek databasePtr
    if status == 0 then pure (Database pointer) else do
      message <- if pointer == nullPtr then pure "unable to open database" else databaseError pointer
      when (pointer /= nullPtr) (c_close pointer >> pure ())
      ioError (userError message)
  close (Database pointer) = do
    status <- c_close pointer
    unless (status == 0) (databaseError pointer >>= ioError . userError)

-- Strictly read-only SQLite connection for inspecting external tool databases
-- without creating WAL/SHM files or acquiring write locks.
-- Falls back to SQLite URI immutable=1 if a WAL-mode database lacks a -shm file.
withReadOnlyDatabase :: FilePath -> (Database -> IO a) -> IO a
withReadOnlyDatabase path action = bracket openRo close action
 where
  openRo = do
    normal <- tryIOError $ do
      db <- openWith path (1 + 65536)
      (do
        execute db "PRAGMA query_only = ON" []
        execute db "PRAGMA busy_timeout = 500" []
        _ <- query db "SELECT 1 FROM sqlite_master LIMIT 1" []
        pure db) `onException` close db
    case normal of
      Right db -> pure db
      Left _ -> do
        let uriPath = "file:" <> encodeUriPath (Text.pack path) <> "?mode=ro&immutable=1"
        db <- openWith (Text.unpack uriPath) (1 + 64 + 65536)
        (do
          execute db "PRAGMA query_only = ON" []
          execute db "PRAGMA busy_timeout = 500" []
          pure db) `onException` close db
  -- SQLITE_OPEN_READONLY (1) | SQLITE_OPEN_URI (64) | SQLITE_OPEN_FULLMUTEX (65536)
  openWith target flags = BS.useAsCString (Text.encodeUtf8 (Text.pack target)) $ \pathPtr -> alloca $ \databasePtr -> do
    status <- c_open pathPtr databasePtr flags nullPtr
    pointer <- peek databasePtr
    if status == 0 then pure (Database pointer) else do
      message <- if pointer == nullPtr then pure "unable to open database read-only" else databaseError pointer
      when (pointer /= nullPtr) (c_close pointer >> pure ())
      ioError (userError message)
  close (Database pointer) = do
    status <- c_close pointer
    unless (status == 0) (databaseError pointer >>= ioError . userError)
  encodeUriPath = Text.replace "#" "%23" . Text.replace "?" "%3F" . Text.replace "%" "%25"

setKey :: Database -> BS.ByteString -> IO ()
setKey (Database database) key = withCString "main" $ \schema ->
  BSU.unsafeUseAsCStringLen key $ \(keyPtr, keyLength) -> do
    status <- c_key database schema (castPtr keyPtr) (fromIntegral keyLength)
    checkDatabase database status

initializeConnection :: Database -> IO ()
initializeConnection database = do
  execute database "PRAGMA foreign_keys = ON" []
  execute database "PRAGMA busy_timeout = 30000" []
  execute database "PRAGMA journal_mode = WAL" []
  execute database "PRAGMA synchronous = FULL" []
  execute database "PRAGMA temp_store = MEMORY" []
  -- This schema read authenticates a keyed SQLCipher database immediately.
  _ <- query database "SELECT count(*) FROM sqlite_master" []
  pure ()

execute :: Database -> Text -> [SqlValue] -> IO ()
execute database sql parameters = withStatement database sql $ \statement -> do
  bindAll database statement parameters
  stepUntilDone database statement

query :: Database -> Text -> [SqlValue] -> IO [[SqlValue]]
query database sql parameters = withStatement database sql $ \statement -> do
  bindAll database statement parameters
  let loop rows = c_step statement >>= \case
        100 -> readRow statement >>= \row -> loop (row : rows)
        101 -> pure (reverse rows)
        status -> statementError database status
  loop []

withStatement :: Database -> Text -> (Ptr CStatement -> IO a) -> IO a
withStatement (Database database) sql action =
  BS.useAsCString (Text.encodeUtf8 sql) $ \sqlPtr -> alloca $ \statementPtr -> do
    status <- c_prepare database sqlPtr (-1) statementPtr nullPtr
    checkDatabase database status
    statement <- peek statementPtr
    action statement `onException` (c_finalize statement >> pure ()) <* do
      finalStatus <- c_finalize statement
      unless (finalStatus == 0) (checkDatabase database finalStatus)

bindAll :: Database -> Ptr CStatement -> [SqlValue] -> IO ()
bindAll (Database database) statement parameters =
  forM_ (zip [1 ..] parameters) $ \(index, value) -> do
    status <- case value of
      SqlNull -> c_bindNull statement index
      SqlInteger number -> c_bindInt64 statement index number
      SqlText textValue -> bindBytes index c_bindText (Text.encodeUtf8 textValue)
      SqlBlob bytes -> bindBytes index c_bindBlob bytes
    checkDatabase database status
   where
    -- SQLite interprets a null pointer as SQL NULL even when the supplied
    -- length is zero.  bytestring may use nullPtr for an empty ByteString, so
    -- lend SQLite a real one-byte allocation while still binding length zero.
    bindBytes index binder bytes
      | BS.null bytes = BSU.unsafeUseAsCStringLen (BS.singleton 0) $ \(pointer, _) ->
          binder statement index (castPtr pointer) 0 sqliteTransient
      | otherwise = BSU.unsafeUseAsCStringLen bytes $ \(pointer, size) ->
          binder statement index (castPtr pointer) (fromIntegral size) sqliteTransient

stepUntilDone :: Database -> Ptr CStatement -> IO ()
stepUntilDone database statement = c_step statement >>= \case
  100 -> stepUntilDone database statement
  101 -> pure ()
  status -> statementError database status

readRow :: Ptr CStatement -> IO [SqlValue]
readRow statement = do
  count <- c_columnCount statement
  forM [0 .. count - 1] $ \index -> c_columnType statement index >>= \case
    1 -> SqlInteger <$> c_columnInt64 statement index
    3 -> do
      pointer <- c_columnText statement index
      size <- c_columnBytes statement index
      SqlText . Text.decodeUtf8 <$> BS.packCStringLen (castPtr pointer, fromIntegral size)
    4 -> do
      pointer <- c_columnBlob statement index
      size <- c_columnBytes statement index
      SqlBlob <$> BS.packCStringLen (castPtr pointer, fromIntegral size)
    _ -> pure SqlNull

initializeSchema :: Database -> IO ()
initializeSchema database = do
  forM_ schemaStatements $ \statement -> execute database statement []
  execute database
    "INSERT OR IGNORE INTO metadata(key,value) VALUES ('projection_schema',?)"
    [SqlText projectionSchemaId]

projectionSchemaId :: Text
projectionSchemaId = "gremlin-projection-v7"

clearProjection :: Database -> IO ()
clearProjection database = forM_ clearStatements (\statement -> execute database statement [])

schemaStatements :: [Text]
schemaStatements =
  [ "CREATE TABLE IF NOT EXISTS metadata (key TEXT PRIMARY KEY, value TEXT NOT NULL)"
  , "CREATE TABLE IF NOT EXISTS settings (key TEXT PRIMARY KEY, key_version INTEGER NOT NULL, value TEXT NOT NULL, revision TEXT NOT NULL, updated_at TEXT NOT NULL)"
  , "CREATE TABLE IF NOT EXISTS applied_events (event_id TEXT PRIMARY KEY, actor TEXT NOT NULL, agent_id TEXT, trust_id TEXT NOT NULL)"
  , "CREATE TABLE IF NOT EXISTS issues (id TEXT PRIMARY KEY, title TEXT NOT NULL, body TEXT NOT NULL, status TEXT NOT NULL, priority TEXT, revision TEXT NOT NULL, created_at TEXT NOT NULL, updated_at TEXT NOT NULL, creation_branch TEXT, creation_commit TEXT, creation_dirty INTEGER, archived_at TEXT, removed_at TEXT, removal_reason TEXT, removal_actor TEXT, removal_agent_id TEXT)"
  , "CREATE TABLE IF NOT EXISTS issue_comments (id TEXT PRIMARY KEY, issue_id TEXT NOT NULL REFERENCES issues(id), body TEXT NOT NULL, actor TEXT NOT NULL, agent_id TEXT, created_at TEXT NOT NULL)"
  , "CREATE TABLE IF NOT EXISTS issue_tags (issue_id TEXT NOT NULL REFERENCES issues(id), tag TEXT NOT NULL, PRIMARY KEY(issue_id, tag))"
  , "CREATE TABLE IF NOT EXISTS issue_relations (source_id TEXT NOT NULL REFERENCES issues(id), kind TEXT NOT NULL, target_id TEXT NOT NULL, PRIMARY KEY(source_id, kind, target_id))"
  , "CREATE TABLE IF NOT EXISTS issue_anchors (issue_id TEXT NOT NULL REFERENCES issues(id), path TEXT NOT NULL, snippet TEXT NOT NULL, predicate TEXT NOT NULL, PRIMARY KEY(issue_id,path,snippet))"
  , "CREATE TABLE IF NOT EXISTS issue_claims (issue_id TEXT NOT NULL, fingerprint TEXT NOT NULL, agent_id TEXT NOT NULL, expires_at TEXT NOT NULL, state TEXT NOT NULL, PRIMARY KEY(issue_id, fingerprint, agent_id))"
  , "CREATE TABLE IF NOT EXISTS issue_resolutions (event_id TEXT PRIMARY KEY, issue_id TEXT NOT NULL REFERENCES issues(id), actor TEXT NOT NULL, agent_id TEXT, forced INTEGER NOT NULL, reason TEXT, failed_anchors TEXT NOT NULL, created_at TEXT NOT NULL)"
  , "CREATE TABLE IF NOT EXISTS documents (id TEXT PRIMARY KEY, path TEXT NOT NULL UNIQUE, title TEXT, content TEXT NOT NULL, revision TEXT NOT NULL, updated_at TEXT NOT NULL)"
  , "CREATE TABLE IF NOT EXISTS document_tags (document_id TEXT NOT NULL REFERENCES documents(id), tag TEXT NOT NULL, PRIMARY KEY(document_id, tag))"
  , "CREATE TABLE IF NOT EXISTS margin_reviews (id TEXT PRIMARY KEY, target_kind TEXT NOT NULL, target_id TEXT NOT NULL, quote TEXT NOT NULL, prefix TEXT NOT NULL, suffix TEXT NOT NULL, body TEXT NOT NULL, actor TEXT NOT NULL, agent_id TEXT, status TEXT NOT NULL, resolution_note TEXT, revision TEXT NOT NULL, created_at TEXT NOT NULL, updated_at TEXT NOT NULL, resolved_at TEXT, resolved_by TEXT)"
  , "CREATE TABLE IF NOT EXISTS margin_review_replies (id TEXT PRIMARY KEY, review_id TEXT NOT NULL REFERENCES margin_reviews(id), body TEXT NOT NULL, actor TEXT NOT NULL, agent_id TEXT, created_at TEXT NOT NULL)"
  , "CREATE TABLE IF NOT EXISTS secrets (name TEXT PRIMARY KEY, description TEXT, epoch INTEGER NOT NULL, nonce BLOB NOT NULL, ciphertext BLOB NOT NULL, revision TEXT NOT NULL)"
  , "CREATE TABLE IF NOT EXISTS references_index (source_type TEXT NOT NULL, source_id TEXT NOT NULL, kind TEXT NOT NULL, target TEXT NOT NULL, PRIMARY KEY(source_type, source_id, kind, target))"
  , "CREATE TABLE IF NOT EXISTS conflicts (event_id TEXT PRIMARY KEY, entity_type TEXT NOT NULL, entity_id TEXT NOT NULL, operation TEXT NOT NULL, expected_revision TEXT, actual_revision TEXT, detail TEXT NOT NULL)"
  , "CREATE VIRTUAL TABLE IF NOT EXISTS search_index USING fts5(entity_type UNINDEXED, entity_id UNINDEXED, title, body)"
  , "CREATE INDEX IF NOT EXISTS idx_issue_relations_target ON issue_relations(target_id, kind)"
  , "CREATE INDEX IF NOT EXISTS idx_issue_tags_tag ON issue_tags(tag)"
  , "CREATE INDEX IF NOT EXISTS idx_margin_reviews_target ON margin_reviews(target_kind, target_id, status)"
  , "CREATE INDEX IF NOT EXISTS idx_margin_review_replies_review ON margin_review_replies(review_id, created_at)"
  ]

clearStatements :: [Text]
clearStatements =
  [ "DELETE FROM search_index"
  , "DELETE FROM references_index"
  , "DELETE FROM conflicts"
  , "DELETE FROM margin_review_replies"
  , "DELETE FROM margin_reviews"
  , "DELETE FROM document_tags"
  , "DELETE FROM documents"
  , "DELETE FROM issue_claims"
  , "DELETE FROM issue_resolutions"
  , "DELETE FROM issue_relations"
  , "DELETE FROM issue_anchors"
  , "DELETE FROM issue_tags"
  , "DELETE FROM issue_comments"
  , "DELETE FROM issues"
  , "DELETE FROM secrets"
  , "DELETE FROM settings"
  , "DELETE FROM applied_events"
  , "DELETE FROM metadata"
  ]

statementError :: Database -> CInt -> IO a
statementError (Database database) status = do
  message <- databaseError database
  ioError (userError (message <> " (SQLite status " <> show status <> ")"))

checkDatabase :: Ptr CDatabase -> CInt -> IO ()
checkDatabase database status = unless (status == 0) $ databaseError database >>= ioError . userError

databaseError :: Ptr CDatabase -> IO String
databaseError database = Text.unpack . Text.decodeUtf8With TextError.lenientDecode <$>
  (c_errmsg database >>= BS.packCString)

sqliteTransient :: Ptr ()
sqliteTransient = intPtrToPtr (-1)
