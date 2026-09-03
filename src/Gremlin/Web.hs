module Gremlin.Web
  ( serveGremlin
  ) where

import Control.Concurrent (threadDelay)
import Control.Monad (when)
import Data.Bits ((.|.), xor)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as Builder
import qualified Data.ByteString.Char8 as BS8
import Data.List (find)
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Gremlin.Crypto (randomBytes)
import Gremlin.Database
import Gremlin.Identity (encodeBase64Url)
import Gremlin.Repository (Repository (..))
import Network.HTTP.Types
import Network.Wai
import Network.Wai.Handler.Warp
import System.Info (os)
import System.Process (callProcess)

serveGremlin :: Repository -> Database -> Int -> Bool -> Bool -> IO ()
serveGremlin repo database requestedPort noOpen writeEnabled = do
  when writeEnabled $ ioError (userError
    "the browser UI is read-only in this release; omit --write")
  token <- encodeBase64Url <$> randomBytes 32
  exchanged <- newIORef False
  if requestedPort == 0
    then do
      (port, socket) <- openFreePort
      announce port token
      runSettingsSocket (serverSettings port) socket (application repo database token exchanged)
    else do
      announce requestedPort token
      runSettings (serverSettings requestedPort) (application repo database token exchanged)
 where
  serverSettings port = setHost "127.0.0.1" (setPort port defaultSettings)
  announce port token = do
    let url = "http://127.0.0.1:" <> show port <> "/auth?token=" <> Text.unpack token
    putStrLn ("Gremlin is serving " <> repositoryRoot repo <> " at " <> url)
    if noOpen then pure () else openBrowser url

application :: Repository -> Database -> Text -> IORef Bool -> Application
application repo database token exchanged request respond
  | not (validHost request) = respond (plain status400 "Invalid Host header.")
  | rawPathInfo request == "/auth" = case lookup "token" (queryString request) of
      Just (Just candidate) | constantTimeEquals (Text.encodeUtf8 token) candidate -> do
        accepted <- atomicModifyIORef' exchanged (\used -> (True, not used))
        if accepted then respond $ responseLBS status303
          [(hLocation, "/"), (hSetCookie, cookie token)] ""
        else respond (plain status403 "Browser token has already been exchanged.")
      _ -> respond (plain status403 "Invalid or expired browser token.")
  | not (authenticated token request) = respond (plain status401 "Authenticate using the URL printed by gremlin serve.")
  | requestMethod request /= methodGet = respond (plain status405 "Read-only server.")
  | rawPathInfo request == "/events" = liveEvents database request >>= respond
  | rawPathInfo request == "/live.js" = respond liveScript
  | rawPathInfo request == "/" = dashboard repo database >>= respond
  | "/issue/" `BS.isPrefixOf` rawPathInfo request = issuePage database (Text.decodeUtf8 (BS.drop 7 (rawPathInfo request))) >>= respond
  | otherwise = respond (plain status404 "Not found.")

dashboard :: Repository -> Database -> IO Response
dashboard repo database = do
  revision <- databaseRevision database
  issues <- query database "SELECT id,title,status,updated_at FROM issues ORDER BY updated_at DESC,id LIMIT 200" []
  documents <- query database "SELECT id,path,COALESCE(title,''),updated_at FROM documents ORDER BY path LIMIT 200" []
  secrets <- query database "SELECT name,COALESCE(description,''),epoch FROM secrets ORDER BY name LIMIT 200" []
  pure (html status200 (page revision "Gremlin" $
    "<header><h1>Gremlin</h1><p>" <> escape (Text.pack (repositoryRoot repo)) <> "</p></header>" <>
    "<main><section><h2>Issues</h2>" <> issueTable issues <> "</section>" <>
    "<section><h2>Documents</h2>" <> documentTable documents <> "</section>" <>
    "<section><h2>Secret metadata</h2><p>Values are never exposed by the browser.</p>" <>
    secretTable secrets <> "</section></main>"))

issuePage :: Database -> Text -> IO Response
issuePage database identifier = do
  revision <- databaseRevision database
  rows <- query database "SELECT id,title,body,status,created_at,updated_at FROM issues WHERE id=?" [SqlText identifier]
  pure $ case rows of
    [[SqlText issueId, SqlText title, SqlText body, SqlText status, SqlText created, SqlText updated]] ->
      html status200 (page revision title ("<header><a href='/'>← All records</a><h1>" <> escape title <>
        "</h1><p><span class='status'>" <> escape status <> "</span> <code>" <> escape issueId <>
        "</code></p></header><main><article><pre>" <> escape body <> "</pre></article>" <>
        "<p class='muted'>Created " <> escape created <> "; updated " <> escape updated <> ".</p></main>"))
    _ -> plain status404 "Unknown issue."

issueTable :: [[SqlValue]] -> Text
issueTable [] = "<p class='empty'>No issues.</p>"
issueTable rows = "<table><thead><tr><th>Issue</th><th>Status</th><th>Updated</th></tr></thead><tbody>" <>
  foldMap row rows <> "</tbody></table>"
 where
  row [SqlText identifier, SqlText title, SqlText status, SqlText updated] =
    "<tr><td><a href='/issue/" <> escape identifier <> "'>" <> escape title <> "</a><br><code>" <>
    escape identifier <> "</code></td><td>" <> escape status <> "</td><td>" <> escape updated <> "</td></tr>"
  row _ = ""

documentTable :: [[SqlValue]] -> Text
documentTable [] = "<p class='empty'>No documents.</p>"
documentTable rows = "<table><thead><tr><th>Path</th><th>Title</th><th>Updated</th></tr></thead><tbody>" <>
  foldMap row rows <> "</tbody></table>"
 where
  row [_, SqlText path, SqlText title, SqlText updated] = "<tr><td><code>" <> escape path <>
    "</code></td><td>" <> escape title <> "</td><td>" <> escape updated <> "</td></tr>"
  row _ = ""

secretTable :: [[SqlValue]] -> Text
secretTable [] = "<p class='empty'>No secrets.</p>"
secretTable rows = "<table><thead><tr><th>Name</th><th>Description</th><th>Epoch</th></tr></thead><tbody>" <>
  foldMap row rows <> "</tbody></table>"
 where
  row [SqlText name, SqlText description, SqlInteger epoch] = "<tr><td><code>" <> escape name <>
    "</code></td><td>" <> escape description <> "</td><td>" <> Text.pack (show epoch) <> "</td></tr>"
  row _ = ""

page :: Text -> Text -> Text -> Text
page revision title body = "<!doctype html><html lang='en'><head><meta charset='utf-8'>" <>
  "<meta name='viewport' content='width=device-width,initial-scale=1'><title>" <> escape title <>
  "</title><style>" <> styles <> "</style><script src='/live.js' data-revision='" <>
  escape revision <> "' defer></script></head><body>" <> body <> "</body></html>"

databaseRevision :: Database -> IO Text
databaseRevision database = query database
  "SELECT value FROM metadata WHERE key='projection_revision'" [] >>= \case
    [[SqlText revision]] -> pure revision
    _ -> ioError (userError "Gremlin projection has no revision marker")

liveEvents :: Database -> Request -> IO Response
liveEvents database request = do
  current <- databaseRevision database
  let since = fromMaybe current (requestedRevision request)
  pure $ responseStream status200 eventStreamHeaders $ \write flush -> do
    _ <- write (Builder.byteString ": connected\n\n")
    _ <- flush
    if current /= since then notify write flush current else waitForChange write flush current (0 :: Int)
 where
  waitForChange write flush previous ticks = do
    threadDelay 250000
    current <- databaseRevision database
    if current /= previous
      then notify write flush current
      else if ticks >= 59
        then do
          _ <- write (Builder.byteString ": keepalive\n\n")
          _ <- flush
          waitForChange write flush previous 0
        else waitForChange write flush previous (ticks + 1)
  notify write flush revision = do
    _ <- write (Builder.byteString "event: change\ndata: " <>
      Builder.byteString (Text.encodeUtf8 revision) <> Builder.byteString "\n\n")
    _ <- flush
    pure ()

requestedRevision :: Request -> Maybe Text
requestedRevision request = do
  encoded <- lookup "since" (queryString request)
  bytes <- encoded
  either (const Nothing) Just (Text.decodeUtf8' bytes)

liveScript :: Response
liveScript = javascript status200
  "(()=>{const node=document.querySelector('script[data-revision]');if(!node)return;const source=new EventSource('/events?since='+encodeURIComponent(node.dataset.revision));source.addEventListener('change',()=>{source.close();window.location.reload();});})();"

styles :: Text
styles = "body{font:15px system-ui,sans-serif;max-width:1100px;margin:0 auto;padding:2rem;color:#26251f;background:#f7f5ed}header{margin-bottom:2rem}h1{font-size:2rem;margin:.4rem 0}h2{margin-top:2.2rem}section,article{background:#fff;border:1px solid #ddd8c8;border-radius:10px;padding:1rem 1.2rem;margin:1rem 0}table{width:100%;border-collapse:collapse}th,td{text-align:left;padding:.65rem;border-bottom:1px solid #eee9dc;vertical-align:top}a{color:#215c45}code{font-size:.85em}.status{background:#e2eee6;border-radius:1rem;padding:.2rem .55rem}pre{font:14px ui-monospace,monospace;white-space:pre-wrap;line-height:1.55}.muted,.empty{color:#706d62}"

escape :: Text -> Text
escape = Text.concatMap $ \case
  '&' -> "&amp;"
  '<' -> "&lt;"
  '>' -> "&gt;"
  '\"' -> "&quot;"
  '\'' -> "&#39;"
  character -> Text.singleton character

validHost :: Request -> Bool
validHost request = case requestHeaderHost request of
  Nothing -> False
  Just host -> any (`BS8.isPrefixOf` host) ["127.0.0.1:", "localhost:", "[::1]:"] ||
    host `elem` ["127.0.0.1", "localhost", "[::1]"]

authenticated :: Text -> Request -> Bool
authenticated token request = maybe False (constantTimeEquals (Text.encodeUtf8 token)) tokenCookie
 where
  tokenCookie = do
    header <- lookup hCookie (requestHeaders request)
    value <- find ("gremlin_token=" `BS.isPrefixOf`) (map stripSpace (BS8.split ';' header))
    pure (BS.drop (BS.length "gremlin_token=") value)
  stripSpace = BS8.dropWhile (== ' ')

constantTimeEquals :: BS.ByteString -> BS.ByteString -> Bool
constantTimeEquals expected actual = BS.length expected == BS.length actual &&
  foldl' (.|.) 0 (BS.zipWith xor expected actual) == 0

cookie :: Text -> BS.ByteString
cookie token = "gremlin_token=" <> Text.encodeUtf8 token <> "; HttpOnly; SameSite=Strict; Path=/"

securityHeaders :: ResponseHeaders
securityHeaders =
  [ ("Content-Security-Policy", "default-src 'none'; style-src 'unsafe-inline'; script-src 'self'; connect-src 'self'; base-uri 'none'; form-action 'none'; frame-ancestors 'none'")
  , ("X-Content-Type-Options", "nosniff")
  , ("Referrer-Policy", "no-referrer")
  , ("Cache-Control", "no-store")
  ]

eventStreamHeaders :: ResponseHeaders
eventStreamHeaders =
  [ (hContentType, "text/event-stream; charset=utf-8")
  , (hCacheControl, "no-store")
  , ("X-Accel-Buffering", "no")
  , ("X-Content-Type-Options", "nosniff")
  ]

html :: Status -> Text -> Response
html status body = responseBuilder status ((hContentType, "text/html; charset=utf-8") : securityHeaders)
  (Builder.byteString (Text.encodeUtf8 body))

plain :: Status -> BS.ByteString -> Response
plain status body = responseBuilder status ((hContentType, "text/plain; charset=utf-8") : securityHeaders)
  (Builder.byteString body)

javascript :: Status -> Text -> Response
javascript status body = responseBuilder status ((hContentType, "text/javascript; charset=utf-8") : securityHeaders)
  (Builder.byteString (Text.encodeUtf8 body))

openBrowser :: String -> IO ()
openBrowser url = case os of
  "darwin" -> callProcess "open" [url]
  "linux" -> callProcess "xdg-open" [url]
  "mingw32" -> callProcess "cmd" ["/c", "start", "", url]
  _ -> pure ()
