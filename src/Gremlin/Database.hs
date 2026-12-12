{-# LANGUAGE ForeignFunctionInterface #-}

module Gremlin.Database
  ( Database
  , DatabaseError (..)
  , databaseErrorMessage
  , tryDatabaseOrIO
  , SqlValue (..)
  , withDatabase
  , withReadOnlyDatabase
  , execute
  , query
  ) where

import Control.Exception (Exception, Handler (..), IOException, bracket, catches, onException, throwIO, try)
import Control.Monad (forM, forM_, unless, when)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Unsafe as BSU
import Data.Int (Int64)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.Encoding.Error as TextError
import Foreign.C.String (CString, withCString)
import Foreign.C.Types (CDouble (..), CInt (..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Ptr (Ptr, castPtr, intPtrToPtr, nullPtr)
import Foreign.Storable (peek)

data CDatabase
data CStatement

newtype Database = Database (Ptr CDatabase)

data SqlValue
  = SqlNull
  | SqlInteger !Int64
  | SqlReal !Double
  | SqlText !Text
  | SqlBlob !BS.ByteString
  deriving stock (Eq, Show)

data DatabaseError
  = DatabaseBusy !Text
  | DatabaseAuthFailed !Text
  | DatabaseFault !Int !Text
  deriving stock (Eq, Show)

instance Exception DatabaseError

databaseErrorMessage :: DatabaseError -> Text
databaseErrorMessage = \case
  DatabaseBusy msg -> msg
  DatabaseAuthFailed msg -> msg
  DatabaseFault _ msg -> msg

tryDatabaseOrIO :: IO a -> IO (Either Text a)
tryDatabaseOrIO action =
  (Right <$> action) `catches`
    [ Handler (\(err :: DatabaseError) -> pure (Left (databaseErrorMessage err)))
    , Handler (\(err :: IOException) -> pure (Left (Text.pack (show err))))
    ]

classifyDatabaseError :: CInt -> String -> DatabaseError
classifyDatabaseError status rawMsg =
  let baseCode = (fromIntegral status :: Int) `mod` 256
      msg = Text.pack (rawMsg <> " (SQLite status " <> show status <> ")")
  in case baseCode of
       5 -> DatabaseBusy msg
       6 -> DatabaseBusy msg
       26 -> DatabaseAuthFailed msg
       _ -> DatabaseFault (fromIntegral status) msg

data SqliteOpenError = SqliteOpenError !CInt !String
  deriving stock (Eq, Show)

instance Exception SqliteOpenError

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

foreign import ccall unsafe "sqlite3_bind_double"
  c_bindDouble :: Ptr CStatement -> CInt -> CDouble -> IO CInt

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

foreign import ccall unsafe "sqlite3_column_double"
  c_columnDouble :: Ptr CStatement -> CInt -> IO CDouble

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
      throwIO (classifyDatabaseError status message)
  close (Database pointer) = do
    status <- c_close pointer
    unless (status == 0) (databaseError pointer >>= throwIO . classifyDatabaseError status)

-- Strictly read-only SQLite connection for inspecting external tool databases
-- without creating WAL/SHM files or acquiring write locks.
-- Falls back to SQLite URI immutable=1 ONLY when a read-only WAL database
-- cannot create its -shm file (SQLITE_READONLY=8, SQLITE_IOERR=10, SQLITE_CANTOPEN=14);
-- never masks SQLITE_BUSY (5), SQLITE_LOCKED (6), or SQLITE_CORRUPT (11).
withReadOnlyDatabase :: FilePath -> (Database -> IO a) -> IO a
withReadOnlyDatabase path action = bracket openRo close action
 where
  openRo = do
    normal <- try $ do
      db <- openWith path (1 + 65536)
      (do
        executeWithCode db "PRAGMA query_only = ON" []
        executeWithCode db "PRAGMA busy_timeout = 500" []
        _ <- queryWithCode db "SELECT 1 FROM sqlite_master LIMIT 1" []
        pure db) `onException` close db
    case normal of
      Right db -> pure db
      Left (SqliteOpenError code message)
        | canUseImmutableFallback code -> do
            let uriPath = "file:" <> encodeUriPath (Text.pack path) <> "?mode=ro&immutable=1"
            db <- openWith (Text.unpack uriPath) (1 + 64 + 65536)
            (do
              execute db "PRAGMA query_only = ON" []
              execute db "PRAGMA busy_timeout = 500" []
              pure db) `onException` close db
        | otherwise -> throwIO (classifyDatabaseError code message)
  canUseImmutableFallback code =
    let baseCode = code `mod` 256
    in baseCode == 8 || baseCode == 10 || baseCode == 14
  -- SQLITE_OPEN_READONLY (1) | SQLITE_OPEN_URI (64) | SQLITE_OPEN_FULLMUTEX (65536)
  openWith target flags = BS.useAsCString (Text.encodeUtf8 (Text.pack target)) $ \pathPtr -> alloca $ \databasePtr -> do
    status <- c_open pathPtr databasePtr flags nullPtr
    pointer <- peek databasePtr
    if status == 0 then pure (Database pointer) else do
      message <- if pointer == nullPtr then pure "unable to open database read-only" else databaseError pointer
      when (pointer /= nullPtr) (c_close pointer >> pure ())
      throwIO (SqliteOpenError status message)
  close (Database pointer) = do
    status <- c_close pointer
    unless (status == 0) (databaseError pointer >>= throwIO . classifyDatabaseError status)
  encodeUriPath = Text.replace "#" "%23" . Text.replace "?" "%3F" . Text.replace "%" "%25"
  executeWithCode database sql params = withStatementCode database sql $ \stmt -> do
    bindAll database stmt params
    stepUntilDoneCode database stmt
  queryWithCode database@(Database db) sql params = withStatementCode database sql $ \stmt -> do
    bindAll database stmt params
    let loop rows = c_step stmt >>= \case
          100 -> readRow stmt >>= \row -> loop (row : rows)
          101 -> pure (reverse rows)
          status -> databaseError db >>= \msg -> throwIO (SqliteOpenError status msg)
    loop []
  withStatementCode (Database db) sql body =
    BS.useAsCString (Text.encodeUtf8 sql) $ \sqlPtr -> alloca $ \stmtPtr -> do
      status <- c_prepare db sqlPtr (-1) stmtPtr nullPtr
      unless (status == 0) $ databaseError db >>= \msg -> throwIO (SqliteOpenError status msg)
      stmt <- peek stmtPtr
      body stmt `onException` (c_finalize stmt >> pure ()) <* do
        finalStatus <- c_finalize stmt
        unless (finalStatus == 0) $ databaseError db >>= \msg -> throwIO (SqliteOpenError finalStatus msg)
  stepUntilDoneCode (Database db) stmt = c_step stmt >>= \case
    100 -> stepUntilDoneCode (Database db) stmt
    101 -> pure ()
    status -> databaseError db >>= \msg -> throwIO (SqliteOpenError status msg)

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
      SqlReal number -> c_bindDouble statement index (CDouble number)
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
    2 -> do
      CDouble val <- c_columnDouble statement index
      pure (SqlReal val)
    3 -> do
      pointer <- c_columnText statement index
      size <- c_columnBytes statement index
      SqlText . Text.decodeUtf8 <$> BS.packCStringLen (castPtr pointer, fromIntegral size)
    4 -> do
      pointer <- c_columnBlob statement index
      size <- c_columnBytes statement index
      SqlBlob <$> BS.packCStringLen (castPtr pointer, fromIntegral size)
    5 -> pure SqlNull
    other -> throwIO (DatabaseFault (fromIntegral other) ("unsupported SQLite column type tag: " <> Text.pack (show other)))

statementError :: Database -> CInt -> IO a
statementError (Database database) status = do
  message <- databaseError database
  throwIO (classifyDatabaseError status message)

checkDatabase :: Ptr CDatabase -> CInt -> IO ()
checkDatabase database status = unless (status == 0) $
  databaseError database >>= throwIO . classifyDatabaseError status

databaseError :: Ptr CDatabase -> IO String
databaseError database = Text.unpack . Text.decodeUtf8With TextError.lenientDecode <$>
  (c_errmsg database >>= BS.packCString)

sqliteTransient :: Ptr ()
sqliteTransient = intPtrToPtr (-1)
