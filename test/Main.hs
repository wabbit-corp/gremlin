module Main (main) where

import Control.Exception (SomeException, bracket, catch, displayException, try)
import Control.Monad (unless)
import Data.Aeson (object, (.=))
import qualified Data.Map.Strict as Map
import qualified Data.Text as Text
import Gremlin.Crypto
import Gremlin.Database
import Gremlin.Identity
import Gremlin.Projection
import Gremlin.Repository
import Gremlin.Trust
import Gremlin.Types (VisibilityMode (Private))
import Gremlin.Web (renderMarkdown)
import System.Directory
import System.Exit (exitFailure)
import System.FilePath ((</>))
import System.Process (callProcess)

main :: IO ()
main = do
  results <- traverse runTest
    [ ("authenticated encryption", testAead)
    , ("OpenSSH identity conversion", testIdentity)
    , ("private repository replay and trust", testRepository)
    , ("safe Markdown rendering", testMarkdown)
    ]
  unless (and results) exitFailure

runTest :: (String, IO ()) -> IO Bool
runTest (name, action) =
  (action >> putStrLn ("PASS  " <> name) >> pure True) `catch` \(failure :: SomeException) -> do
    putStrLn ("FAIL  " <> name <> ": " <> displayException failure)
    pure False

testAead :: IO ()
testAead = do
  key <- randomBytes 32
  nonce <- randomBytes 24
  ciphertext <- aeadEncrypt key nonce "context" "payload"
  opened <- aeadDecrypt key nonce "context" ciphertext
  assertEqual "AEAD round trip" (Just "payload") opened
  rejected <- aeadDecrypt key nonce "wrong context" ciphertext
  assertEqual "AEAD associated-data rejection" Nothing rejected
  emptyCiphertext <- aeadEncrypt key nonce "empty" ""
  empty <- aeadDecrypt key nonce "empty" emptyCiphertext
  assertEqual "empty AEAD plaintext" (Just "") empty

testIdentity :: IO ()
testIdentity = withScratch "identity" $ \directory -> do
  let path = directory </> "id"
  generateIdentity path
  identity <- loadIdentity path
  signature <- signDetached (identitySecretKey identity) "signed message"
  valid <- verifyDetached (publicIdentityKey (identityPublic identity)) "signed message" signature
  assert "Ed25519 signature" valid
  curvePublic <- ed25519PublicToX25519 (publicIdentityKey (identityPublic identity))
  curveSecret <- ed25519SecretToX25519 (identitySecretKey identity)
  envelope <- sealTo curvePublic "repository secret"
  opened <- openSeal curvePublic curveSecret envelope
  assertEqual "sealed-box round trip" (Just "repository secret") opened

testMarkdown :: IO ()
testMarkdown = do
  let rendered = renderMarkdown (Text.unlines
        [ "# Project brief"
        , ""
        , "Use **care** with `<script>alert(1)</script>` and [docs](https://example.test)."
        , ""
        , "- first"
        , "- [source](src/Main.hs)"
        , ""
        , "```haskell"
        , "main = putStrLn \"hello\""
        , "```"
        ])
  assert "Markdown heading" ("<h1>Project brief</h1>" `Text.isInfixOf` rendered)
  assert "Markdown code escapes HTML"
    ("&lt;script&gt;alert(1)&lt;/script&gt;" `Text.isInfixOf` rendered)
  assert "Markdown never emits user HTML" (not ("<script>alert(1)</script>" `Text.isInfixOf` rendered))
  assert "Markdown external link" ("href='https://example.test'" `Text.isInfixOf` rendered)
  assert "Markdown source link is inert" ("<code>src/Main.hs</code>" `Text.isInfixOf` rendered)
  assert "Markdown fenced code" ("data-language='haskell'" `Text.isInfixOf` rendered)

testRepository :: IO ()
testRepository = withScratch "repository" $ \directory -> do
  callProcess "git" ["-C", directory, "init", "-q"]
  let firstKey = directory </> "first"
      secondKey = directory </> "second"
  generateIdentity firstKey
  generateIdentity secondKey
  first <- loadIdentity firstKey
  second <- loadIdentity secondKey
  repo0 <- discoverRepository (Just directory)
  ensureRuntimeLayout repo0
  replica <- newEntityId
  repo <- ensureReplica repo0 replica
  context0 <- initializeTrust repo first Private False
  issueId <- newEntityId
  _ <- appendPayload repo first context0 (object
    [ "operation" .= ("issue.add" :: Text.Text)
    , "id" .= issueId
    , "title" .= ("Test issue" :: Text.Text)
    , "body" .= ("Secret search canary: purple-marmot" :: Text.Text)
    , "tags" .= (["test"] :: [Text.Text])
    , "anchors" .= ([] :: [Text.Text])
    , "created_at" .= ("2026-01-01T00:00:00Z" :: Text.Text)
    ])
  assertProjection repo context0 issueId
  context1 <- trustIdentity repo first context0 (identityPublic second) Nothing
  loadedBySecond <- loadTrust repo second
  assertEqual "new member sees current trust head"
    (trustStateId (trustContextState context1))
    (trustStateId (trustContextState loadedBySecond))
  assertProjection repo loadedBySecond issueId
  rotated <- rotateTrust repo first context1
  loadedAfterRotate <- loadTrust repo second
  assertEqual "rotation advances epoch" 1 (trustStateEpoch (trustContextState rotated))
  assertEqual "member decrypts rotated bundle" (Map.keys (trustContextEpochSecrets rotated))
    (Map.keys (trustContextEpochSecrets loadedAfterRotate))
  _ <- revokeIdentity repo first rotated (publicIdentityFingerprint (identityPublic second))
  final <- loadTrust repo first
  assertProjection repo final issueId
  lateId <- newEntityId
  _ <- appendPayload repo second loadedAfterRotate (object
    [ "operation" .= ("issue.add" :: Text.Text)
    , "id" .= lateId
    , "title" .= ("Late revoked write" :: Text.Text)
    , "body" .= ("must be rejected" :: Text.Text)
    , "tags" .= ([] :: [Text.Text])
    , "anchors" .= ([] :: [Text.Text])
    , "created_at" .= ("2026-01-01T00:00:01Z" :: Text.Text)
    ])
  assertThrows "post-revocation event" (assertProjection repo final issueId)
  exclude <- readFile (repositoryCommonGitDir repo </> "info" </> "exclude")
  assert "runtime directory is locally excluded" (".gremlin/" `elem` lines exclude)

assertProjection :: Repository -> TrustContext -> Text.Text -> IO ()
assertProjection repo context issueId = do
  key <- deriveDatabaseKey context
  let epoch = trustStateEpoch (trustContextState context)
      path = repositoryRuntimeDir repo </> ("test-" <> show epoch <> ".sqlite3")
  withDatabase path (Just key) $ \database -> do
    initializeSchema database
    count <- rebuildProjection repo context database
    assert "event replay count" (count >= 1)
    rows <- query database "SELECT title FROM issues WHERE id=?" [SqlText issueId]
    assertEqual "issue projection" [[SqlText "Test issue"]] rows
    revision <- query database "SELECT value FROM metadata WHERE key='projection_revision'" []
    case revision of
      [[SqlText value]] -> assert "projection revision marker" (not (Text.null value))
      _ -> ioError (userError ("unexpected projection revision: " <> show revision))

withScratch :: String -> (FilePath -> IO a) -> IO a
withScratch label = bracket create removePathForcibly
 where
  create = do
    temporary <- getTemporaryDirectory
    suffix <- Text.unpack <$> newEntityId
    let directory = temporary </> ("gremlin-test-" <> label <> "-" <> suffix)
    createDirectory directory
    pure directory

generateIdentity :: FilePath -> IO ()
generateIdentity path = callProcess "ssh-keygen"
  ["-q", "-t", "ed25519", "-N", "", "-C", "gremlin test", "-f", path]

assert :: String -> Bool -> IO ()
assert label condition = unless condition (ioError (userError (label <> " failed")))

assertEqual :: (Eq a, Show a) => String -> a -> a -> IO ()
assertEqual label expected actual = unless (expected == actual) $
  ioError (userError (label <> ": expected " <> show expected <> ", got " <> show actual))

assertThrows :: String -> IO a -> IO ()
assertThrows label action = do
  result <- try action
  case result of
    Left (_ :: SomeException) -> pure ()
    Right _ -> ioError (userError (label <> ": expected failure"))
