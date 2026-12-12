module Gremlin.Web.Routes
  ( StaticAsset (..)
  , ControlRoute (..)
  , TopRoute (..)
  , RepoRoute (..)
  , parseTopRoute
  , parseRepoRoute
  , readBoundedRequestBody
  , decodeBoundedJsonLimit
  , decodeBoundedFormLimit
  , validOrigin
  , verifyCsrf
  , formField
  , queryText
  ) where

import Data.Aeson (FromJSON, eitherDecodeStrict')
import Data.Bits ((.|.), xor)
import qualified Data.ByteString as BS
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Network.HTTP.Types
  ( Method
  , Query
  , Status
  , hOrigin
  , methodGet
  , methodPost
  , parseQuery
  , status400
  , status413
  )
import Network.Wai
  ( Request
  , getRequestBodyChunk
  , queryString
  , requestHeaderHost
  , requestHeaders
  )

data StaticAsset
  = AssetLiveJs
  | AssetThemeJs
  | AssetEditorJs
  | AssetEditorCss
  | AssetMermaidJs
  | AssetKatexFont !Text
  | AssetGremlinIcon
  | AssetPagellaRegular
  | AssetPagellaBold
  | AssetPagellaItalic
  deriving stock (Eq, Show)

data ControlRoute
  = ControlChallenge
  | ControlStatus
  | ControlAdd
  | ControlRemove
  | ControlStop
  | ControlUnknown
  deriving stock (Eq, Show)

data TopRoute
  = TopControl !ControlRoute
  | TopAuth
  | TopSelect
  | TopEvents
  | TopStatic !StaticAsset
  | TopRepo
  deriving stock (Eq, Show)

data RepoRoute
  = PostCreateIssue
  | PostIssueAction !Text
  | PostRepoIndexing
  | PostRepoReindex
  | PostCreateDoc
  | PostSecretSet
  | PostSecretRemove
  | PostApiSecretReveal
  | PostApiDocSave !Text
  | PostApiFileSave
  | PostApiFileUploadImage
  | PostApiCreateIssue
  | PostApiLinkUnlinked
  | PostApiReviewOpen
  | PostApiReviewReply !Text
  | PostApiReviewResolve !Text
  | PostApiReviewReopen !Text
  | PostApiIssueBodySave !Text
  | GetDashboard
  | GetNewIssue
  | GetNewDoc
  | GetDecisions
  | GetHealth
  | GetRepo
  | GetSecrets
  | GetCommits
  | GetConversations
  | GetDocs
  | GetFile
  | GetApiPreview
  | GetApiSearch
  | GetApiReviewsList
  | GetApiDocHistory !Text
  | GetApiDoc !Text
  | GetApiFileHistory
  | GetApiFileRevision
  | GetApiFileAsset
  | GetApiFile
  | GetApiIssueHistory !Text
  | GetApiIssue !Text
  | GetConversation !Text
  | GetIssue !Text
  | GetDoc !Text
  | GetCommit !Text
  | MethodNotAllowed
  | NotFound
  deriving stock (Eq, Show)

-- | Parse top-level daemon routes structurally from WAI's decoded UTF-8
-- 'pathInfo' segments rather than raw byte slicing.
parseTopRoute :: Method -> [Text] -> TopRoute
parseTopRoute method segs = case segs of
  ["control", "challenge"] | method == methodGet -> TopControl ControlChallenge
  ["control", "status"] | method == methodGet -> TopControl ControlStatus
  ["control", "add"] | method == methodPost -> TopControl ControlAdd
  ["control", "remove"] | method == methodPost -> TopControl ControlRemove
  ["control", "stop"] | method == methodPost -> TopControl ControlStop
  ("control" : _) -> TopControl ControlUnknown
  ["auth"] -> TopAuth
  ["select"] | method == methodGet -> TopSelect
  ["events"] | method == methodGet -> TopEvents
  ["live.js"] -> TopStatic AssetLiveJs
  ["theme.js"] -> TopStatic AssetThemeJs
  ["assets", "editor.js"] -> TopStatic AssetEditorJs
  ["assets", "editor.css"] -> TopStatic AssetEditorCss
  ["assets", "mermaid.js"] -> TopStatic AssetMermaidJs
  ["assets", "fonts", "katex", fontName] -> TopStatic (AssetKatexFont fontName)
  ["assets", "gremlin-icon.png"] -> TopStatic AssetGremlinIcon
  ["assets", "pagella-regular.woff2"] -> TopStatic AssetPagellaRegular
  ["assets", "pagella-bold.woff2"] -> TopStatic AssetPagellaBold
  ["assets", "pagella-italic.woff2"] -> TopStatic AssetPagellaItalic
  _ -> TopRepo

-- | Parse repository-scoped routes structurally from decoded UTF-8 'pathInfo'
-- segments (handling percent-encoding and preventing partial UTF-8 crashes or
-- negative byte slices on short paths like @/api/reviews/reply@).
parseRepoRoute :: Method -> [Text] -> RepoRoute
parseRepoRoute method segs
  | method == methodPost = case segs of
      ["issues"] -> PostCreateIssue
      ["issue", iid] | not (Text.null iid) -> PostIssueAction iid
      ["repo", "indexing"] -> PostRepoIndexing
      ["repo", "reindex"] -> PostRepoReindex
      ["docs"] -> PostCreateDoc
      ["secrets"] -> PostSecretSet
      ["secrets", "remove"] -> PostSecretRemove
      ["api", "secret", "reveal"] -> PostApiSecretReveal
      ["api", "doc", did] | not (Text.null did) -> PostApiDocSave did
      ["api", "file"] -> PostApiFileSave
      ["api", "file", "upload-image"] -> PostApiFileUploadImage
      ["api", "issues"] -> PostApiCreateIssue
      ["api", "unlinked", "link"] -> PostApiLinkUnlinked
      ["api", "reviews"] -> PostApiReviewOpen
      ["api", "reviews", rid, "reply"] | not (Text.null rid) -> PostApiReviewReply rid
      ["api", "reviews", rid, "resolve"] | not (Text.null rid) -> PostApiReviewResolve rid
      ["api", "reviews", rid, "reopen"] | not (Text.null rid) -> PostApiReviewReopen rid
      ["api", "issue", iid, "body"] | not (Text.null iid) -> PostApiIssueBodySave iid
      _ -> MethodNotAllowed
  | method == methodGet = case segs of
      [] -> GetDashboard
      [""] -> GetDashboard
      ["new"] -> GetNewIssue
      ["docs", "new"] -> GetNewDoc
      ["decisions"] -> GetDecisions
      ["health"] -> GetHealth
      ["repo"] -> GetRepo
      ["settings"] -> GetRepo
      ["secrets"] -> GetSecrets
      ["commits"] -> GetCommits
      ["conversations"] -> GetConversations
      ["docs"] -> GetDocs
      ["file"] -> GetFile
      ["api", "preview"] -> GetApiPreview
      ["api", "search"] -> GetApiSearch
      ["api", "reviews"] -> GetApiReviewsList
      ["api", "doc", did, "history"] | not (Text.null did) -> GetApiDocHistory did
      ["api", "doc", did] | not (Text.null did) -> GetApiDoc did
      ["api", "file", "history"] -> GetApiFileHistory
      ["api", "file", "revision"] -> GetApiFileRevision
      ["api", "file", "asset"] -> GetApiFileAsset
      ["api", "file"] -> GetApiFile
      ["api", "issue", iid, "history"] | not (Text.null iid) -> GetApiIssueHistory iid
      ["api", "issue", iid] | not (Text.null iid) -> GetApiIssue iid
      ("conversation" : rest) | not (null rest) -> GetConversation (Text.intercalate "/" rest)
      ["issue", iid] | not (Text.null iid) -> GetIssue iid
      ["doc", did] | not (Text.null did) -> GetDoc did
      ["commit", sha] | not (Text.null sha) -> GetCommit sha
      _ -> NotFound
  | otherwise = MethodNotAllowed

-- | Stream request body chunks up to @maxBytes@. Immediately aborts with
-- @413 Payload Too Large@ as soon as cumulative bytes exceed @maxBytes@,
-- preventing unbounded memory buffering on oversized requests.
readBoundedRequestBody :: Int -> Request -> IO (Either Status BS.ByteString)
readBoundedRequestBody maxBytes request = go 0 []
 where
  go total chunks = do
    chunk <- getRequestBodyChunk request
    if BS.null chunk
      then pure (Right (BS.concat (reverse chunks)))
      else
        let nextTotal = total + BS.length chunk
        in if nextTotal > maxBytes
             then pure (Left status413)
             else go nextTotal (chunk : chunks)

decodeBoundedJsonLimit :: FromJSON a => Int -> Request -> IO (Either (Status, Text) a)
decodeBoundedJsonLimit maxBytes request = do
  bodyRes <- readBoundedRequestBody maxBytes request
  pure $ case bodyRes of
    Left st -> Left (st, "Request payload exceeds the size limit.")
    Right raw -> case eitherDecodeStrict' raw of
      Left err -> Left (status400, "Invalid JSON payload: " <> Text.pack err)
      Right val -> Right val

decodeBoundedFormLimit :: Int -> Request -> IO (Either Status Query)
decodeBoundedFormLimit maxBytes request = do
  bodyRes <- readBoundedRequestBody maxBytes request
  pure (parseQuery <$> bodyRes)

validOrigin :: Request -> Bool
validOrigin request = case (lookup hOrigin (requestHeaders request), requestHeaderHost request) of
  (Just origin, Just host) -> origin == "http://" <> host
  _ -> False

verifyCsrf :: Text -> Maybe Text -> Bool
verifyCsrf expected = maybe False (ctEq (Text.encodeUtf8 expected) . Text.encodeUtf8)
 where
  ctEq a b = BS.length a == BS.length b && foldl' (.|.) 0 (BS.zipWith xor a b) == 0

formField :: BS.ByteString -> Query -> Maybe Text
formField name values = do
  bytes <- joinMaybe (lookup name values)
  either (const Nothing) Just (Text.decodeUtf8' bytes)
 where
  joinMaybe (Just (Just value)) = Just value
  joinMaybe _ = Nothing

queryText :: BS.ByteString -> Request -> Maybe Text
queryText name request = do
  bytes <- joinMaybe (lookup name (queryString request))
  either (const Nothing) Just (Text.decodeUtf8' bytes)
 where
  joinMaybe (Just (Just value)) = Just value
  joinMaybe _ = Nothing
