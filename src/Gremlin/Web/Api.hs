module Gremlin.Web.Api
  ( IssueBacklinkOrigin (..)
  , issueBacklinkOriginText
  , issueBacklinkHref
  , issueBacklinkWherePhrase
  , BacklinkItem (..)
  , findBacklinks
  , extractMentionSnippet
  , queryUnlinkedMentions
  , loadMarginReviewsJson
  , createIssueWebMutation
  , createDocumentWebMutation
  , setSecretWebMutation
  , removeSecretWebMutation
  , revealSecretApi
  , issueWebMutation
  , getDocumentApi
  , saveDocumentApi
  , getFileApi
  , saveFileApi
  , getIssueApi
  , saveIssueBodyApi
  , linkUnlinkedMentionApi
  , listMarginReviewsApi
  , openMarginReviewApi
  , replyMarginReviewApi
  , resolveMarginReviewApi
  , reopenMarginReviewApi
  , createIssueApi
  , getDocHistoryApi
  , getIssueHistoryApi
  , getFileHistoryApi
  , getFileRevisionApi
  , getFileAssetApi
  , uploadFileImageApi
  , previewEndpoint
  , searchEndpoint
  , searchWorkspaceResults
  ) where

import Control.Exception (IOException, try)
import Control.Monad (mfilter, void)
import Data.Aeson (FromJSON (..), Value, object, withObject, (.:), (.:?), (.=))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Base64 as Base64
import qualified Data.ByteString.Builder as BSBuilder
import Data.Char (isAlphaNum, isHexDigit, isSpace)
import Data.List (nub, sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, listToMaybe)
import Data.Ord (Down (..))
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Gremlin.Commands
  ( IssueAction (..)
  , ReviewTargetInput (..)
  , SaveDocOutcome (..)
  , SaveIssueBodyOutcome (..)
  , cmdCreateDoc
  , cmdCreateIssue
  , cmdIssueAction
  , cmdLinkUnlinkedMention
  , cmdOpenReview
  , cmdReopenReview
  , cmdReplyReview
  , cmdResolveReview
  , cmdRemoveSecret
  , cmdSaveDoc
  , cmdSaveIssueBody
  , cmdSetSecret
  )
import Gremlin.Config (configReviewsEnabled, loadRepoConfig)
import Gremlin.Crypto
  ( AssociatedData (..)
  , aeadDecrypt
  , mkAeadNonce
  , randomBytes
  , sha256
  )
import Gremlin.Database (Database)
import Gremlin.Event
  ( DocAddPayload (..)
  , EventOp (..)
  , EventPayload (..)
  , IssueAddPayload (..)
  , IssueEditPayload (..)
  , dataEventActor
  , dataEventId
  , dataEventPayload
  )
import Gremlin.Identity (decodeBase64Url, encodeBase64Url)
import Gremlin.Lease (LiveLease, liveLeaseAgentId, liveLeaseIssue)
import Gremlin.PathSafety (ensureSafeSubdirectory, isRepoMarkdownPath)
import Gremlin.Projection (loadVerifiedEvents, newEntityId)
import Gremlin.Query
  ( WebBacklinkCandidates (..)
  , WebBacklinkCommentRow (..)
  , WebBacklinkCreationRow (..)
  , WebBacklinkDocRow (..)
  , WebBacklinkIssueRow (..)
  , WebBacklinkRefDocRow (..)
  , WebDocRecord (..)
  , WebDocSummary (..)
  , WebIssueApiRecord (..)
  , WebIssuePreview (..)
  , WebIssuePreviewActive (..)
  , WebSearchIssueRow (..)
  , WebSearchTagHit (..)
  , WebSecretCipher (..)
  , WebTagPreview (..)
  , loadMarginReviews
  , loadWebBacklinkCandidates
  , loadWebDocById
  , loadWebDocByPath
  , loadWebDocsForUnlinked
  , loadWebIssueApiRecord
  , loadWebIssuePreview
  , loadWebIssueTagsLimited
  , loadWebIssuesForUnlinked
  , loadWebRecentDocs
  , loadWebRecentIssues
  , loadWebSearchDocCandidates
  , loadWebSearchIssueCandidates
  , loadWebSearchTags
  , loadWebSecretCipher
  , loadWebTagPreview
  , marginReviewToJson
  )
import Gremlin.Repository (Repository (..), gitText, isInternalEventCommit)
import Gremlin.Trust (TrustContext, deriveSecretKey, trustContextState, trustStateRepository)
import Gremlin.Types (ErrorCode (ErrTrust), ReviewTargetKind (..), parseReviewTargetKind, throwGremlinError)
import Gremlin.Watch (invalidateRepositoryWatch)
import Gremlin.Web.Daemon (constantTimeEquals)
import Gremlin.Web.GitFiles
import Gremlin.Web.Markdown
  ( CommitSummary (..)
  , isLowerHexChar
  , isWordBoundaryChar
  , markdownPlainText
  , normalizePortablePath
  , orElse
  , resolveCommitSummaries
  , stripDuplicateLeadingHeading
  , tshow
  , urlComponent
  )
import Gremlin.Web.Routes
  ( decodeBoundedFormLimit
  , decodeBoundedJsonLimit
  , formField
  , verifyCsrf
  )
import Network.HTTP.Types
import Network.Wai (Request, Response, responseBuilder)
import System.Directory (removeFile, renameFile)
import System.FileLock (SharedExclusive (Exclusive), withFileLock)
import System.FilePath ((</>), takeDirectory, takeExtension, takeFileName)
import System.IO (IOMode (ReadMode), hFileSize, withBinaryFile)

data DocSaveRequest = DocSaveRequest
  { docSaveCsrf :: !Text
  , docSaveContent :: !Text
  , docSaveBaseRevision :: !Text
  }

instance FromJSON DocSaveRequest where
  parseJSON = withObject "DocSaveRequest" $ \obj ->
    DocSaveRequest
      <$> obj .: "csrf"
      <*> obj .: "content"
      <*> obj .: "base_revision"

data FileSaveRequest = FileSaveRequest
  { fileSaveCsrf :: !Text
  , fileSavePath :: !Text
  , fileSaveContent :: !Text
  , fileSaveBaseSha256 :: !Text
  }

instance FromJSON FileSaveRequest where
  parseJSON = withObject "FileSaveRequest" $ \obj ->
    FileSaveRequest
      <$> obj .: "csrf"
      <*> obj .: "path"
      <*> obj .: "content"
      <*> obj .: "base_sha256"

data IssueBodySaveRequest = IssueBodySaveRequest
  { issueBodySaveCsrf :: !Text
  , issueBodySaveTitle :: !(Maybe Text)
  , issueBodySaveBody :: !Text
  , issueBodySaveBaseRevision :: !Text
  }

instance FromJSON IssueBodySaveRequest where
  parseJSON = withObject "IssueBodySaveRequest" $ \obj ->
    IssueBodySaveRequest
      <$> obj .: "csrf"
      <*> obj .:? "title"
      <*> obj .: "body"
      <*> obj .: "base_revision"

data UnlinkedLinkRequest = UnlinkedLinkRequest
  { unlinkedLinkCsrf :: !Text
  , unlinkedLinkSourceKind :: !Text
  , unlinkedLinkSourceId :: !Text
  , unlinkedLinkMatchTerm :: !Text
  , unlinkedLinkTargetRef :: !Text
  }

instance FromJSON UnlinkedLinkRequest where
  parseJSON = withObject "UnlinkedLinkRequest" $ \obj ->
    UnlinkedLinkRequest
      <$> obj .: "csrf"
      <*> obj .: "source_kind"
      <*> obj .: "source_id"
      <*> obj .: "match_term"
      <*> obj .: "target_ref"

data ReviewOpenRequest = ReviewOpenRequest
  { reviewOpenCsrf :: !Text
  , reviewOpenTargetKind :: !Text
  , reviewOpenTargetId :: !Text
  , reviewOpenQuote :: !Text
  , reviewOpenPrefix :: !(Maybe Text)
  , reviewOpenSuffix :: !(Maybe Text)
  , reviewOpenBody :: !Text
  }

instance FromJSON ReviewOpenRequest where
  parseJSON = withObject "ReviewOpenRequest" $ \obj ->
    ReviewOpenRequest
      <$> obj .: "csrf"
      <*> obj .: "target_kind"
      <*> obj .: "target_id"
      <*> obj .: "quote"
      <*> obj .:? "prefix"
      <*> obj .:? "suffix"
      <*> obj .: "body"

data ReviewReplyRequest = ReviewReplyRequest
  { reviewReplyCsrf :: !Text
  , reviewReplyBody :: !Text
  }

instance FromJSON ReviewReplyRequest where
  parseJSON = withObject "ReviewReplyRequest" $ \obj ->
    ReviewReplyRequest
      <$> obj .: "csrf"
      <*> obj .: "body"

data ReviewResolveRequest = ReviewResolveRequest
  { reviewResolveCsrf :: !Text
  , reviewResolveNote :: !(Maybe Text)
  }

instance FromJSON ReviewResolveRequest where
  parseJSON = withObject "ReviewResolveRequest" $ \obj ->
    ReviewResolveRequest
      <$> obj .: "csrf"
      <*> obj .:? "resolution_note"

data ReviewReopenRequest = ReviewReopenRequest
  { reviewReopenCsrf :: !Text
  }

instance FromJSON ReviewReopenRequest where
  parseJSON = withObject "ReviewReopenRequest" $ \obj ->
    ReviewReopenRequest <$> obj .: "csrf"

data IssueCreateApiRequest = IssueCreateApiRequest
  { issueCreateCsrf :: !Text
  , issueCreateTitle :: !Text
  , issueCreateBody :: !Text
  , issueCreateStatus :: !(Maybe Text)
  , issueCreateTags :: !(Maybe Text)
  }

instance FromJSON IssueCreateApiRequest where
  parseJSON = withObject "IssueCreateApiRequest" $ \obj ->
    IssueCreateApiRequest
      <$> obj .: "csrf"
      <*> obj .: "title"
      <*> obj .: "body"
      <*> obj .:? "status"
      <*> obj .:? "tags"

data ImageUploadRequest = ImageUploadRequest
  { imageUploadCsrf :: !Text
  , imageUploadDocPath :: !Text
  , imageUploadFilename :: !(Maybe Text)
  , imageUploadDataBase64 :: !Text
  }

instance FromJSON ImageUploadRequest where
  parseJSON = withObject "ImageUploadRequest" $ \obj ->
    ImageUploadRequest
      <$> obj .: "csrf"
      <*> obj .: "doc_path"
      <*> obj .:? "filename"
      <*> obj .: "data_base64"


data SecretRevealRequest = SecretRevealRequest
  { secretRevealCsrf :: !Text
  , secretRevealName :: !Text
  }

instance FromJSON SecretRevealRequest where
  parseJSON = withObject "SecretRevealRequest" $ \obj ->
    SecretRevealRequest
      <$> obj .: "csrf"
      <*> obj .: "name"

createIssueWebMutation :: WatchedRepo -> Text -> Request ->
  IO (Either (Status, FormFailure) Text)
createIssueWebMutation selected csrfToken request = do
  formRes <- decodeBoundedFormLimit 65536 request
  case formRes of
    Left st -> pure (Left (st, FormFailure
      { failureAction = "create"
      , failureActionId = ""
      , failureBody = ""
      , failureTitle = Nothing
      , failureStatus = Nothing
      , failureTags = Nothing
      , failureDependsOn = Nothing
      , failureMessage = "Issue submissions are limited to 64 KiB."
      }))
    Right fields -> do
      let issueTitle = Text.strip (fromMaybe "" (formField "title" fields))
          issueBody = Text.strip (fromMaybe "" (formField "body" fields))
          rawStatus = Text.strip (fromMaybe "ready" (formField "status" fields))
          rawTags = Text.strip (fromMaybe "" (formField "tags" fields))
          rawDependsOn = Text.strip (fromMaybe "" (formField "depends_on" fields))
          suppliedCsrf = formField "csrf" fields
          failure status message = pure (Left (status, FormFailure
            { failureAction = "create"
            , failureActionId = ""
            , failureBody = issueBody
            , failureTitle = Just issueTitle
            , failureStatus = Just rawStatus
            , failureTags = Just rawTags
            , failureDependsOn = Just rawDependsOn
            , failureMessage = message
            }))
      if not (verifyCsrf csrfToken suppliedCsrf)
        then failure status403 "This form was out of date. Your text is kept below; submit it again."
        else do
          let mDep = if Text.null rawDependsOn then Nothing else Just rawDependsOn
          applied <- tryDomain (cmdCreateIssue webLockTimeoutSeconds (watchedRepository selected)
            (watchedIdentity selected) Nothing issueTitle issueBody rawStatus (parseWebTags rawTags) mDep False)
          case applied of
            Left (st, errMsg) -> failure st errMsg
            Right (identifier, _) -> pure (Right identifier)

setSecretWebMutation :: WatchedRepo -> Text -> Request -> IO (Either (Status, SecretFormFailure) Text)
setSecretWebMutation selected csrfToken request = do
  formRes <- decodeBoundedFormLimit (256 * 1024) request
  case formRes of
    Left st -> pure (Left (st, SecretFormFailure "" "" "Secret values are limited to 256 KiB."))
    Right fields -> do
      let secretName = Text.strip (fromMaybe "" (formField "name" fields))
          secretDesc = Text.strip (fromMaybe "" (formField "description" fields))
          secretVal = fromMaybe "" (formField "value" fields)
          suppliedCsrf = formField "csrf" fields
          failure status msg = pure (Left (status, SecretFormFailure secretName secretDesc msg))
      if not (verifyCsrf csrfToken suppliedCsrf)
        then failure status403 "This form was out of date. Reload and try again."
        else do
          let mDesc = if Text.null secretDesc then Nothing else Just secretDesc
          applied <- tryDomain (cmdSetSecret webLockTimeoutSeconds (watchedRepository selected)
            (watchedIdentity selected) Nothing secretName mDesc (Text.encodeUtf8 secretVal))
          case applied of
            Left (st, errMsg) -> failure st errMsg
            Right _ -> pure (Right secretName)

removeSecretWebMutation :: WatchedRepo -> Text -> Request -> IO (Either (Status, SecretFormFailure) Text)
removeSecretWebMutation selected csrfToken request = do
  formRes <- decodeBoundedFormLimit 16384 request
  case formRes of
    Left st -> pure (Left (st, SecretFormFailure "" "" "Form payload too large."))
    Right fields -> do
      let secretName = Text.strip (fromMaybe "" (formField "name" fields))
          suppliedCsrf = formField "csrf" fields
          failure status msg = pure (Left (status, SecretFormFailure secretName "" msg))
      if not (verifyCsrf csrfToken suppliedCsrf)
        then failure status403 "This form was out of date. Reload and try again."
        else do
          applied <- tryDomain (cmdRemoveSecret webLockTimeoutSeconds (watchedRepository selected)
            (watchedIdentity selected) Nothing secretName)
          case applied of
            Left (st, errMsg) -> failure st errMsg
            Right () -> pure (Right secretName)

revealSecretApi :: TrustContext -> Database -> Text -> Request -> IO Response
revealSecretApi context database csrfToken request = do
  decoded <- decodeBoundedJsonLimit 16384 request
  case decoded of
    Left (st, msg) -> pure (jsonResponse st (object ["error" .= msg]))
    Right SecretRevealRequest {..}
      | not (verifyCsrf csrfToken (Just secretRevealCsrf)) ->
          pure (jsonResponse status403 (object ["error" .= ("Out-of-date CSRF token; reload and try again." :: Text)]))
      | otherwise -> do
          let name = Text.strip secretRevealName
          maybeCipher <- loadWebSecretCipher database name
          case maybeCipher of
            Nothing -> pure (jsonResponse status404 (object ["error" .= ("Unknown secret: " <> name)]))
            Just WebSecretCipher {..} -> do
              decrypted <- tryDomain $ do
                nonce <- either (throwGremlinError ErrTrust . ("Invalid secret nonce: " <>) . Text.pack) pure (decodeBase64Url wscNonce >>= mkAeadNonce)
                cipherBytes <- either (throwGremlinError ErrTrust . ("Invalid secret ciphertext: " <>) . Text.pack) pure (decodeBase64Url wscCiphertext)
                key <- deriveSecretKey context wscEpoch
                let associated = AssociatedData (Text.encodeUtf8 (trustStateRepository (trustContextState context) <> "\NUL" <> wscName))
                maybePlain <- aeadDecrypt key nonce associated cipherBytes
                case maybePlain of
                  Nothing -> throwGremlinError ErrTrust "Secret authentication failed."
                  Just plainBytes -> pure plainBytes
              case decrypted of
                Left (st, errMsg) -> pure (jsonResponse st (object ["error" .= errMsg]))
                Right plainBytes -> case Text.decodeUtf8' plainBytes of
                  Right plainText -> pure $ jsonResponse status200 (object
                    [ "name" .= wscName
                    , "value" .= plainText
                    , "epoch" .= wscEpoch
                    , "encoding" .= ("utf-8" :: Text)
                    ])
                  Left _ -> pure $ jsonResponse status200 (object
                    [ "name" .= wscName
                    , "value" .= encodeBase64Url plainBytes
                    , "epoch" .= wscEpoch
                    , "encoding" .= ("base64url" :: Text)
                    ])

createDocumentWebMutation :: WatchedRepo -> Text -> Request ->
  IO (Either (Status, DocFormFailure) Text)
createDocumentWebMutation selected csrfToken request = do
  formRes <- decodeBoundedFormLimit (2 * 1024 * 1024) request
  case formRes of
    Left st -> pure (Left (st, DocFormFailure
      { docFailurePath = ""
      , docFailureTitle = ""
      , docFailureTags = ""
      , docFailureContent = ""
      , docFailureMessage = "Document submissions are limited to 2 MiB."
      }))
    Right fields -> do
      let rawPath = Text.strip (fromMaybe "" (formField "path" fields))
          rawTitle = Text.strip (fromMaybe "" (formField "title" fields))
          rawTags = Text.strip (fromMaybe "" (formField "tags" fields))
          rawContent = fromMaybe "" (formField "content" fields)
          suppliedCsrf = formField "csrf" fields
          failure status message = pure (Left (status, DocFormFailure
            { docFailurePath = rawPath
            , docFailureTitle = rawTitle
            , docFailureTags = rawTags
            , docFailureContent = rawContent
            , docFailureMessage = message
            }))
      if not (verifyCsrf csrfToken suppliedCsrf)
        then failure status403 "This form was out of date. Your text is kept below; submit it again."
        else do
          let titleVal = if Text.null rawTitle then Nothing else Just rawTitle
          applied <- tryDomain (cmdCreateDoc webLockTimeoutSeconds (watchedRepository selected)
            (watchedIdentity selected) Nothing rawPath titleVal rawContent (parseWebTags rawTags))
          case applied of
            Left (st, errMsg) -> failure st errMsg
            Right identifier -> pure (Right identifier)

getDocumentApi :: Database -> Text -> IO Response
getDocumentApi database identifier = do
  maybeDoc <- loadWebDocById database identifier
  pure $ case maybeDoc of
    Just WebDocRecord {..} ->
      jsonResponse status200 $ object
        [ "id" .= wdId
        , "path" .= wdPath
        , "title" .= wdTitle
        , "content" .= wdContent
        , "revision" .= wdRevision
        , "updated_at" .= wdUpdatedAt
        ]
    Nothing -> jsonResponse status404 (object ["error" .= ("Document not found." :: Text)])

saveDocumentApi :: WatchedRepo -> Text -> Text -> Request -> IO Response
saveDocumentApi selected csrfToken identifier request = do
  decoded <- decodeBoundedJsonLimit (2 * 1024 * 1024) request
  case decoded of
    Left (status, err) -> pure (jsonResponse status (object ["error" .= err]))
    Right DocSaveRequest {..}
      | not (constantTimeEquals (Text.encodeUtf8 csrfToken) (Text.encodeUtf8 docSaveCsrf)) ->
          pure (jsonResponse status403 (object ["error" .= ("Out-of-date session token; reload and try again." :: Text)]))
      | otherwise -> do
          applied <- tryDomain (cmdSaveDoc webLockTimeoutSeconds (watchedRepository selected)
            (watchedIdentity selected) identifier docSaveBaseRevision docSaveContent)
          pure $ case applied of
            Right (DocSaved newRev newUpdated) ->
              jsonResponse status200 (object
                [ "ok" .= True
                , "revision" .= newRev
                , "updated_at" .= newUpdated
                ])
            Right (DocSaveConflict currentRevision currentContent currentUpdated) ->
              jsonResponse status409 (object
                [ "conflict" .= True
                , "current_revision" .= currentRevision
                , "current_content" .= currentContent
                , "updated_at" .= currentUpdated
                ])
            Left (st, errMsg) ->
              jsonResponse st (object ["error" .= errMsg])

getFileApi :: Repository -> Maybe Text -> IO Response
getFileApi repo requestedPath = case requestedPath >>= normalizePortablePath of
  Nothing -> pure (jsonResponse status400 (object ["error" .= ("Missing or invalid file path." :: Text)]))
  Just path -> do
    allowed <- safeRepositoryMarkdownPath repo path
    if not allowed
      then pure (jsonResponse status404 (object ["error" .= ("Repository Markdown file not found or not editable." :: Text)]))
      else do
        result <- readRepositoryMarkdown repo path
        case result of
          Left err -> pure (jsonResponse status422 (object ["error" .= err]))
          Right content -> do
            digest <- encodeBase64Url <$> sha256 (Text.encodeUtf8 content)
            pure (jsonResponse status200 (object
              [ "path" .= path
              , "content" .= content
              , "sha256" .= digest
              , "editable" .= True
              ]))

saveFileApi :: WatchedRepo -> Text -> Request -> IO Response
saveFileApi selected csrfToken request = do
  decoded <- decodeBoundedJsonLimit (2 * 1024 * 1024) request
  case decoded of
    Left (status, err) -> pure (jsonResponse status (object ["error" .= err]))
    Right FileSaveRequest {..}
      | not (constantTimeEquals (Text.encodeUtf8 csrfToken) (Text.encodeUtf8 fileSaveCsrf)) ->
          pure (jsonResponse status403 (object ["error" .= ("Out-of-date session token; reload and try again." :: Text)]))
      | otherwise -> case normalizePortablePath fileSavePath of
          Nothing -> pure (jsonResponse status400 (object ["error" .= ("Invalid repository file path." :: Text)]))
          Just path -> do
            let repo = watchedRepository selected
            allowed <- safeRepositoryMarkdownPath repo path
            if not allowed
              then pure (jsonResponse status403 (object ["error" .= ("Only existing safe repository Markdown files can be edited." :: Text)]))
              else do
                let target = repositoryRoot repo </> Text.unpack path
                    nextBytes = Text.encodeUtf8 fileSaveContent
                if BS.length nextBytes > 2 * 1024 * 1024
                  then pure (jsonResponse status413 (object ["error" .= ("Markdown files larger than 2 MiB cannot be saved from the browser." :: Text)]))
                  else withFileLock (repositoryCommonGitDir repo </> "gremlin" </> "writer.lock") Exclusive $ \_ -> do
                    stillAllowed <- safeRepositoryMarkdownPath repo path
                    if not stillAllowed
                      then pure (jsonResponse status403 (object ["error" .= ("File is no longer a safe repository Markdown path." :: Text)]))
                      else do
                        diskResult <- try (BS.readFile target) :: IO (Either IOException BS.ByteString)
                        case diskResult of
                          Left _ -> pure (jsonResponse status404 (object ["error" .= ("File no longer exists on disk." :: Text)]))
                          Right currentBytes -> do
                            currentDigest <- encodeBase64Url <$> sha256 currentBytes
                            if currentDigest /= fileSaveBaseSha256
                              then pure (jsonResponse status409 (object
                                [ "conflict" .= True
                                , "current_sha256" .= currentDigest
                                , "current_content" .= either (const ("" :: Text)) id (Text.decodeUtf8' currentBytes)
                                ]))
                              else do
                                suffix <- encodeBase64Url <$> randomBytes 12
                                let tmpPath = takeDirectory target </> (".gremlin-edit-" <> Text.unpack suffix <> ".tmp")
                                written <- try (BS.writeFile tmpPath nextBytes >> renameFile tmpPath target) :: IO (Either IOException ())
                                case written of
                                  Left problem -> do
                                    void (try (removeFile tmpPath) :: IO (Either IOException ()))
                                    pure (jsonResponse status500 (object
                                      [ "error" .= Text.pack (show problem) ]))
                                  Right () -> do
                                    nextDigest <- encodeBase64Url <$> sha256 nextBytes
                                    pure (jsonResponse status200 (object
                                      [ "ok" .= True
                                      , "path" .= path
                                      , "sha256" .= nextDigest
                                      ]))

getIssueApi :: Database -> Text -> IO Response
getIssueApi database identifier = do
  maybeIssue <- loadWebIssueApiRecord database identifier
  pure $ case maybeIssue of
    Just WebIssueApiRecord {..} ->
      jsonResponse status200 $ object
        [ "id" .= wiapId
        , "title" .= wiapTitle
        , "body" .= wiapBody
        , "revision" .= wiapRevision
        , "status" .= wiapStatus
        , "archived" .= wiapArchived
        , "removed" .= wiapRemoved
        , "updated_at" .= wiapUpdatedAt
        ]
    Nothing -> jsonResponse status404 (object ["error" .= ("Issue not found." :: Text)])

saveIssueBodyApi :: WatchedRepo -> Text -> Text -> Request -> IO Response
saveIssueBodyApi selected csrfToken identifier request = do
  decoded <- decodeBoundedJsonLimit (256 * 1024) request
  case decoded of
    Left (status, err) -> pure (jsonResponse status (object ["error" .= err]))
    Right IssueBodySaveRequest {..}
      | not (constantTimeEquals (Text.encodeUtf8 csrfToken) (Text.encodeUtf8 issueBodySaveCsrf)) ->
          pure (jsonResponse status403 (object ["error" .= ("Out-of-date session token; reload and try again." :: Text)]))
      | otherwise -> do
          applied <- tryDomain (cmdSaveIssueBody webLockTimeoutSeconds (watchedRepository selected)
            (watchedIdentity selected) identifier issueBodySaveBaseRevision issueBodySaveTitle issueBodySaveBody)
          pure $ case applied of
            Right (IssueBodySaved newTitle newRev newUpdated) ->
              jsonResponse status200 (object
                [ "ok" .= True
                , "title" .= newTitle
                , "revision" .= newRev
                , "updated_at" .= newUpdated
                ])
            Right (IssueBodyConflict currentTitle currentBody currentRevision currentUpdated) ->
              jsonResponse status409 (object
                [ "conflict" .= True
                , "current_revision" .= currentRevision
                , "current_title" .= currentTitle
                , "current_body" .= currentBody
                , "updated_at" .= currentUpdated
                ])
            Left (st, errMsg) ->
              jsonResponse st (object ["error" .= errMsg])

linkUnlinkedMentionApi :: WatchedRepo -> Text -> Request -> IO Response
linkUnlinkedMentionApi selected csrfToken request = do
  decoded <- decodeBoundedJsonLimit (64 * 1024) request
  case decoded of
    Left (status, err) -> pure (jsonResponse status (object ["error" .= err]))
    Right UnlinkedLinkRequest {..}
      | not (constantTimeEquals (Text.encodeUtf8 csrfToken) (Text.encodeUtf8 unlinkedLinkCsrf)) ->
          pure (jsonResponse status403 (object ["error" .= ("Out-of-date session token; reload and try again." :: Text)]))
      | not (isSafeUnlinkedTargetRef unlinkedLinkTargetRef) ->
          pure (jsonResponse status400 (object ["error" .= ("Invalid link destination." :: Text)]))
      | Text.length (Text.strip unlinkedLinkMatchTerm) < 3 ->
          pure (jsonResponse status400 (object ["error" .= ("Match term is too short to link." :: Text)]))
      | otherwise -> do
          applied <- tryDomain (cmdLinkUnlinkedMention webLockTimeoutSeconds (watchedRepository selected)
            (watchedIdentity selected) unlinkedLinkSourceKind unlinkedLinkSourceId
            (replaceFirstUnlinkedTerm unlinkedLinkMatchTerm unlinkedLinkTargetRef))
          pure $ case applied of
            Right () -> jsonResponse status200 (object ["ok" .= True, "linked" .= True])
            Left (st, errMsg) -> jsonResponse st (object ["error" .= errMsg])

isSafeUnlinkedTargetRef :: Text -> Bool
isSafeUnlinkedTargetRef raw =
  let ref = Text.strip raw
  in not (Text.null ref)
     && not (Text.any (\c -> c == '\n' || c == '\r' || c == ')' || c == ']' || c == '<' || c == '>') ref)
     && ( "gremlin:/" `Text.isPrefixOf` ref
          || "/issue/" `Text.isPrefixOf` ref
          || "/doc/" `Text.isPrefixOf` ref
          || (isJust (normalizePortablePath ref) && isRepoMarkdownPath ref)
        )

loadMarginReviewsJson :: Database -> ReviewTargetKind -> Text -> IO [Value]
loadMarginReviewsJson database targetKind targetId =
  map marginReviewToJson <$> loadMarginReviews database (Just (targetKind, targetId)) Nothing True

listMarginReviewsApi :: Database -> Maybe Text -> Maybe Text -> IO Response
listMarginReviewsApi database maybeKind maybeId = do
  cfg <- loadRepoConfig database
  if not (configReviewsEnabled cfg)
    then pure (jsonResponse status403 (object
      [ "error" .= ("Margin reviews are disabled for this repository." :: Text)
      , "enabled" .= False
      ]))
    else case (maybeKind >>= parseReviewTargetKind, maybeId) of
      (Just tkind, Just tid) | not (Text.null tid) -> do
        items <- loadMarginReviewsJson database tkind tid
        pure (jsonResponse status200 (object ["enabled" .= True, "reviews" .= items]))
      _ -> pure (jsonResponse status400 (object ["error" .= ("Expected target_kind (doc|issue|file) and target_id." :: Text)]))

openMarginReviewApi :: WatchedRepo -> Text -> Request -> IO Response
openMarginReviewApi selected csrfToken request = do
  decoded <- decodeBoundedJsonLimit (128 * 1024) request
  case decoded of
    Left (status, err) -> pure (jsonResponse status (object ["error" .= err]))
    Right ReviewOpenRequest {..}
      | not (constantTimeEquals (Text.encodeUtf8 csrfToken) (Text.encodeUtf8 reviewOpenCsrf)) ->
          pure (jsonResponse status403 (object ["error" .= ("Out-of-date session token; reload and try again." :: Text)]))
      | otherwise -> case parseReviewTargetKind reviewOpenTargetKind of
          Nothing ->
            pure (jsonResponse status400 (object ["error" .= ("target_kind must be doc, issue, or file." :: Text)]))
          Just tkind -> do
            let cleanQuote = Text.take 600 reviewOpenQuote
                cleanPrefix = Text.takeEnd 120 (fromMaybe "" reviewOpenPrefix)
                cleanSuffix = Text.take 120 (fromMaybe "" reviewOpenSuffix)
            applied <- tryDomain (cmdOpenReview webLockTimeoutSeconds (watchedRepository selected)
              (watchedIdentity selected) Nothing (ReviewTargetExplicit tkind reviewOpenTargetId)
              cleanQuote cleanPrefix cleanSuffix reviewOpenBody)
            case applied of
              Right (rid, resolvedKind, resolvedId) -> do
                items <- withLiveState selected $ \_ _ database _ _ ->
                  loadMarginReviewsJson database resolvedKind resolvedId
                pure (jsonResponse status200 (object
                  [ "ok" .= True
                  , "id" .= rid
                  , "short_id" .= Text.take 8 rid
                  , "reviews" .= items
                  ]))
              Left (st, errMsg) ->
                pure (jsonResponse st (object ["error" .= errMsg]))

replyMarginReviewApi :: WatchedRepo -> Text -> Text -> Request -> IO Response
replyMarginReviewApi selected csrfToken reviewId request = do
  decoded <- decodeBoundedJsonLimit (64 * 1024) request
  case decoded of
    Left (status, err) -> pure (jsonResponse status (object ["error" .= err]))
    Right ReviewReplyRequest {..}
      | not (constantTimeEquals (Text.encodeUtf8 csrfToken) (Text.encodeUtf8 reviewReplyCsrf)) ->
          pure (jsonResponse status403 (object ["error" .= ("Out-of-date session token; reload and try again." :: Text)]))
      | otherwise -> do
          applied <- tryDomain (cmdReplyReview webLockTimeoutSeconds (watchedRepository selected)
            (watchedIdentity selected) Nothing reviewId reviewReplyBody)
          case applied of
            Right (replyId, _, tkind, tid) -> do
              items <- withLiveState selected $ \_ _ database _ _ ->
                loadMarginReviewsJson database tkind tid
              pure (jsonResponse status200 (object ["ok" .= True, "id" .= replyId, "reviews" .= items]))
            Left (st, errMsg) ->
              pure (jsonResponse st (object ["error" .= errMsg]))

resolveMarginReviewApi :: WatchedRepo -> Text -> Text -> Request -> IO Response
resolveMarginReviewApi selected csrfToken reviewId request = do
  decoded <- decodeBoundedJsonLimit (32 * 1024) request
  case decoded of
    Left (status, err) -> pure (jsonResponse status (object ["error" .= err]))
    Right ReviewResolveRequest {..}
      | not (constantTimeEquals (Text.encodeUtf8 csrfToken) (Text.encodeUtf8 reviewResolveCsrf)) ->
          pure (jsonResponse status403 (object ["error" .= ("Out-of-date session token; reload and try again." :: Text)]))
      | otherwise -> do
          applied <- tryDomain (cmdResolveReview webLockTimeoutSeconds (watchedRepository selected)
            (watchedIdentity selected) Nothing reviewId reviewResolveNote)
          case applied of
            Right (_, tkind, tid) -> do
              items <- withLiveState selected $ \_ _ database _ _ ->
                loadMarginReviewsJson database tkind tid
              pure (jsonResponse status200 (object ["ok" .= True, "status" .= ("resolved" :: Text), "reviews" .= items]))
            Left (st, errMsg) ->
              pure (jsonResponse st (object ["error" .= errMsg]))

reopenMarginReviewApi :: WatchedRepo -> Text -> Text -> Request -> IO Response
reopenMarginReviewApi selected csrfToken reviewId request = do
  decoded <- decodeBoundedJsonLimit (16 * 1024) request
  case decoded of
    Left (status, err) -> pure (jsonResponse status (object ["error" .= err]))
    Right ReviewReopenRequest {..}
      | not (constantTimeEquals (Text.encodeUtf8 csrfToken) (Text.encodeUtf8 reviewReopenCsrf)) ->
          pure (jsonResponse status403 (object ["error" .= ("Out-of-date session token; reload and try again." :: Text)]))
      | otherwise -> do
          applied <- tryDomain (cmdReopenReview webLockTimeoutSeconds (watchedRepository selected)
            (watchedIdentity selected) Nothing reviewId)
          case applied of
            Right (_, tkind, tid) -> do
              items <- withLiveState selected $ \_ _ database _ _ ->
                loadMarginReviewsJson database tkind tid
              pure (jsonResponse status200 (object ["ok" .= True, "status" .= ("open" :: Text), "reviews" .= items]))
            Left (st, errMsg) ->
              pure (jsonResponse st (object ["error" .= errMsg]))

createIssueApi :: WatchedRepo -> Text -> Text -> Request -> IO Response
createIssueApi selected csrfToken repositoryId request = do
  decoded <- decodeBoundedJsonLimit (128 * 1024) request
  case decoded of
    Left (status, err) -> pure (jsonResponse status (object ["error" .= err]))
    Right IssueCreateApiRequest {..}
      | not (constantTimeEquals (Text.encodeUtf8 csrfToken) (Text.encodeUtf8 issueCreateCsrf)) ->
          pure (jsonResponse status403 (object ["error" .= ("Out-of-date session token; reload and try again." :: Text)]))
      | otherwise -> do
          let issueTitle = Text.strip issueCreateTitle
              issueBody = Text.strip issueCreateBody
              rawStatus = Text.strip (fromMaybe "backlog" issueCreateStatus)
              tags = parseWebTags (fromMaybe "" issueCreateTags)
          applied <- tryDomain (cmdCreateIssue webLockTimeoutSeconds (watchedRepository selected)
            (watchedIdentity selected) Nothing issueTitle issueBody rawStatus tags Nothing False)
          pure $ case applied of
            Left (st, errMsg) ->
              jsonResponse st (object ["error" .= errMsg])
            Right (identifier, _) ->
              jsonResponse status200 (object
                [ "ok" .= True
                , "id" .= identifier
                , "short_id" .= Text.take 8 identifier
                , "title" .= issueTitle
                , "status" .= rawStatus
                , "href" .= ("/issue/" <> identifier <> "?repo=" <> urlComponent repositoryId)
                ])

getDocHistoryApi :: Repository -> TrustContext -> Text -> IO Response
getDocHistoryApi repo context identifier = do
  eventsResult <- tryDomain (loadVerifiedEvents repo context)
  case eventsResult of
    Left (_, errMsg) ->
      pure (jsonResponse status500 (object ["error" .= errMsg]))
    Right events -> do
      let revisions = reverse $ concatMap extractDocEvent events
      pure (jsonResponse status200 (object
        [ "kind" .= ("doc" :: Text)
        , "id" .= identifier
        , "revisions" .= revisions
        ]))
 where
  extractDocEvent ev =
    let EventPayload {..} = dataEventPayload ev
        actorLabel = case eventPayloadAgentId of
          Just a | not (Text.null a) -> a
          _ -> Text.take 12 (dataEventActor ev)
        mkRev op ts content =
          [ object
              [ "revision" .= dataEventId ev
              , "short_id" .= Text.take 8 (dataEventId ev)
              , "operation" .= (op :: Text)
              , "timestamp" .= ts
              , "actor" .= actorLabel
              , "agent_id" .= eventPayloadAgentId
              , "content" .= content
              ]
          ]
    in case eventPayloadOp of
         OpDocAdd DocAddPayload {..} | daId == identifier ->
           mkRev "doc.add" daUpdatedAt daContent
         OpDocEdit docId content _ updatedAt | docId == identifier ->
           mkRev "doc.edit" updatedAt content
         _ -> []

getIssueHistoryApi :: Repository -> TrustContext -> Text -> IO Response
getIssueHistoryApi repo context identifier = do
  eventsResult <- tryDomain (loadVerifiedEvents repo context)
  case eventsResult of
    Left (_, errMsg) ->
      pure (jsonResponse status500 (object ["error" .= errMsg]))
    Right events -> do
      let revisions = reverse $ concatMap extractIssueEvent events
      pure (jsonResponse status200 (object
        [ "kind" .= ("issue" :: Text)
        , "id" .= identifier
        , "revisions" .= revisions
        ]))
 where
  extractIssueEvent ev =
    let EventPayload {..} = dataEventPayload ev
        actorLabel = case eventPayloadAgentId of
          Just a | not (Text.null a) -> a
          _ -> Text.take 12 (dataEventActor ev)
        mkRev op ts title content =
          [ object
              [ "revision" .= dataEventId ev
              , "short_id" .= Text.take 8 (dataEventId ev)
              , "operation" .= (op :: Text)
              , "timestamp" .= ts
              , "actor" .= actorLabel
              , "agent_id" .= eventPayloadAgentId
              , "title" .= title
              , "content" .= content
              ]
          ]
        extractOp = \case
          OpIssueAdd IssueAddPayload {..} | iaId == identifier ->
            mkRev "issue.add" iaCreatedAt (Just iaTitle) iaBody
          OpIssueEdit IssueEditPayload {..} | ieId == identifier, Just content <- ieBody ->
            mkRev "issue.edit" ieUpdatedAt ieTitle content
          OpIssueBatch ops -> concatMap extractOp ops
          _ -> []
    in extractOp eventPayloadOp

getFileHistoryApi :: Repository -> Maybe Text -> IO Response
getFileHistoryApi repo requestedPath = case requestedPath >>= normalizePortablePath of
  Nothing -> pure (jsonResponse status400 (object ["error" .= ("Missing or invalid file path." :: Text)]))
  Just path
    | not (isRepoMarkdownPath path) ->
        pure (jsonResponse status400 (object ["error" .= ("Only repository Markdown files support revision history." :: Text)]))
    | otherwise -> do
        logRes <- tryGitOrIO (gitText repo ["log", "-n", "30", "--format=%H\x1f%aI\x1f%an\x1f%s", "--", Text.unpack path])
        let revisions = case logRes of
              Left _ -> []
              Right out -> concatMap parseLogLine (Text.lines out)
        pure (jsonResponse status200 (object
          [ "kind" .= ("file" :: Text)
          , "path" .= path
          , "revisions" .= revisions
          ]))
 where
  parseLogLine line = case Text.splitOn "\x1f" line of
    [sha, isoDate, author, subject] | not (Text.null sha) ->
      [object
        [ "revision" .= sha
        , "short_id" .= Text.take 8 sha
        , "operation" .= ("git.commit" :: Text)
        , "timestamp" .= isoDate
        , "actor" .= author
        , "summary" .= subject
        ]]
    _ -> []

getFileRevisionApi :: Repository -> Maybe Text -> Maybe Text -> IO Response
getFileRevisionApi repo requestedPath requestedSha =
  case (requestedPath >>= normalizePortablePath, Text.strip <$> requestedSha) of
    (Just path, Just sha)
      | isRepoMarkdownPath path
      , Text.length sha >= 7 && Text.length sha <= 40 && Text.all isLowerHexChar sha -> do
          res <- readGitMarkdownBlob repo sha path
          case res of
            Right content -> pure (jsonResponse status200 (object
              [ "path" .= path
              , "revision" .= sha
              , "content" .= content
              ]))
            Left err -> pure (jsonResponse status404 (object ["error" .= err]))
    _ -> pure (jsonResponse status400 (object ["error" .= ("Invalid file path or commit SHA." :: Text)]))


getFileAssetApi :: Repository -> Maybe Text -> IO Response
getFileAssetApi repo requestedPath = case requestedPath >>= normalizePortablePath of
  Nothing -> pure (plain status400 "Invalid asset path.")
  Just path -> do
    allowed <- safeRepositoryImagePath repo path
    if not allowed
      then pure (plain status404 "Image asset not found.")
      else case imageExtensionMime (Text.pack (takeExtension (Text.unpack path))) of
        Nothing -> pure (plain status404 "Unsupported image asset.")
        Just mime -> do
          let target = repositoryRoot repo </> Text.unpack path
          readRes <- try (withBinaryFile target ReadMode $ \handle -> do
            size <- hFileSize handle
            if size > 10 * 1024 * 1024
              then pure (Left ("Image exceeds 10 MiB limit." :: Text))
              else Right <$> BS.hGet handle (fromIntegral size)) :: IO (Either IOException (Either Text BS.ByteString))
          pure $ case readRes of
            Left _ -> plain status404 "Image asset could not be read."
            Right (Left msg) -> plain status400 (Text.encodeUtf8 msg)
            Right (Right bytes) -> responseBuilder status200
              [ (hContentType, mime)
              , (hCacheControl, "private, max-age=300")
              , ("X-Content-Type-Options", "nosniff")
              ] (BSBuilder.byteString bytes)


uploadFileImageApi :: WatchedRepo -> Text -> Text -> Request -> IO Response
uploadFileImageApi selected csrfToken repositoryId request = do
  decoded <- decodeBoundedJsonLimit (7 * 1024 * 1024) request
  case decoded of
    Left (status, err) -> pure (jsonResponse status (object ["error" .= err]))
    Right ImageUploadRequest {..}
      | not (constantTimeEquals (Text.encodeUtf8 csrfToken) (Text.encodeUtf8 imageUploadCsrf)) ->
          pure (jsonResponse status403 (object ["error" .= ("Out-of-date session token; reload and try again." :: Text)]))
      | otherwise -> case normalizePortablePath imageUploadDocPath of
          Nothing -> pure (jsonResponse status400 (object ["error" .= ("Invalid target document path." :: Text)]))
          Just docPath -> do
            let repo = watchedRepository selected
            allowedDoc <- safeRepositoryMarkdownPath repo docPath
            if not allowedDoc
              then pure (jsonResponse status403 (object ["error" .= ("Image uploads are only supported for writable repository Markdown files." :: Text)]))
              else do
                let rawB64 = case Text.breakOn ";base64," imageUploadDataBase64 of
                      (_, rest) | not (Text.null rest) -> Text.drop 8 rest
                      _ -> imageUploadDataBase64
                    cleanedB64 = Text.filter (not . isSpace) rawB64
                case Base64.decode (Text.encodeUtf8 cleanedB64) of
                  Left _ -> pure (jsonResponse status400 (object ["error" .= ("Invalid Base64 image payload." :: Text)]))
                  Right rawBytes
                    | BS.length rawBytes > 5 * 1024 * 1024 ->
                        pure (jsonResponse status413 (object ["error" .= ("Images are limited to 5 MiB." :: Text)]))
                    | otherwise -> case sniffImageExtension rawBytes of
                        Nothing ->
                          pure (jsonResponse status422 (object ["error" .= ("Unsupported image format; use PNG, JPEG, GIF, or WebP." :: Text)]))
                        Just ext -> withFileLock (repositoryCommonGitDir repo </> "gremlin" </> "writer.lock") Exclusive $ \_ -> do
                          ensureSafeSubdirectory (repositoryRoot repo) ["assets", "images"] >>= \case
                            Left dirErr -> pure (jsonResponse status403 (object ["error" .= dirErr]))
                            Right imagesDir -> do
                              randId <- Text.take 8 <$> newEntityId
                              let rawName = fromMaybe "image" imageUploadFilename
                                  baseName = Text.pack (takeFileName (Text.unpack rawName))
                                  stemRaw = fst (Text.breakOnEnd "." baseName)
                                  stemNoDot = if Text.null stemRaw then baseName else Text.dropEnd 1 stemRaw
                                  cleanStem = Text.take 32 (Text.filter (\c -> isAlphaNum c || c == '-' || c == '_') stemNoDot)
                                  finalStem = if Text.null cleanStem then "image" else cleanStem
                                  fileName = finalStem <> "-" <> randId <> ext
                                  repoRelPath = "assets/images/" <> fileName
                                  target = imagesDir </> Text.unpack fileName
                                  tmpPath = imagesDir </> (".gremlin-img-" <> Text.unpack randId <> ".tmp")
                              written <- try (BS.writeFile tmpPath rawBytes >> renameFile tmpPath target) :: IO (Either IOException ())
                              case written of
                                Left problem -> do
                                  void (try (removeFile tmpPath) :: IO (Either IOException ()))
                                  pure (jsonResponse status500 (object
                                    [ "error" .= Text.pack (show problem) ]))
                                Right () -> do
                                  let relMdPath = computeRelativePortablePath docPath repoRelPath
                                      previewUrl = "/api/file/asset?path=" <> urlComponent repoRelPath <> "&repo=" <> urlComponent repositoryId
                                  pure (jsonResponse status200 (object
                                    [ "ok" .= True
                                    , "repo_path" .= repoRelPath
                                    , "relative_path" .= relMdPath
                                    , "preview_url" .= previewUrl
                                    ]))


unlinkedStopTerms :: Set.Set Text
unlinkedStopTerms = Set.fromList
  [ "readme", "readme.md", "index", "index.md", "notes", "notes.md"
  , "docs", "todo", "todo.md", "changelog", "changelog.md"
  , "license", "license.md", "document", "issue", "design", "spec"
  ]

stripMarkdownExt :: Text -> Text
stripMarkdownExt name
  | ".markdown" `Text.isSuffixOf` Text.toLower name = Text.dropEnd 9 name
  | ".md" `Text.isSuffixOf` Text.toLower name = Text.dropEnd 3 name
  | otherwise = name

unlinkedCandidateTerms :: Text -> Text -> Maybe Text -> [Text]
unlinkedCandidateTerms targetKind title maybePath =
  let minLen = if targetKind == "issue" then 6 else 4
      rawList =
        [ Text.strip title ] <>
        case maybePath of
          Nothing -> []
          Just p ->
            let base = lastPathPart p
                stem = stripMarkdownExt base
            in [base, stem]
      cleaned = nub $ filter (\t -> Text.length t >= minLen && not (Set.member (Text.toLower t) unlinkedStopTerms)) rawList
  in sortOn (Down . Text.length) cleaned

isUnlinkedBoundary :: Maybe Char -> Bool
isUnlinkedBoundary Nothing = True
isUnlinkedBoundary (Just c) = not (isAlphaNum c)

-- Scans a single Markdown prose line, yielding (charOffset, plainSegment) chunks
-- that are NOT inside inline code, inline math, Markdown links, or bare URLs.
plainProseSegments :: Text -> [(Int, Text)]
plainProseSegments line = go 0 0 (Text.length line) []
 where
  go segStart idx total acc
    | idx >= total = finish segStart total acc
    | otherwise =
        let rest = Text.drop idx line
        in case Text.uncons rest of
          Nothing -> finish segStart total acc
          Just (c, _)
            | c == '`' ->
                let ticks = Text.length (Text.takeWhile (== '`') rest)
                    afterOpen = Text.drop ticks rest
                    needle = Text.replicate ticks "`"
                    (inside, afterClose) = Text.breakOn needle afterOpen
                    nextIdx = if Text.null afterClose then total else idx + ticks + Text.length inside + ticks
                in go nextIdx nextIdx total (appendSeg segStart idx acc)
            | c == '[' ->
                case skipMarkdownLink rest of
                  Just consumed -> go (idx + consumed) (idx + consumed) total (appendSeg segStart idx acc)
                  Nothing -> go segStart (idx + 1) total acc
            | c == '$' && not ("$$" `Text.isPrefixOf` rest) ->
                let afterOpen = Text.drop 1 rest
                    (inside, afterClose) = Text.breakOn "$" afterOpen
                in if not (Text.null inside) && not (Text.null afterClose)
                    then let nextIdx = idx + 1 + Text.length inside + 1
                         in go nextIdx nextIdx total (appendSeg segStart idx acc)
                    else go segStart (idx + 1) total acc
            | "http://" `Text.isPrefixOf` rest || "https://" `Text.isPrefixOf` rest || "gremlin:/" `Text.isPrefixOf` rest ->
                let urlLen = Text.length (Text.takeWhile (not . isSpace) rest)
                    nextIdx = idx + max 1 urlLen
                in go nextIdx nextIdx total (appendSeg segStart idx acc)
            | otherwise -> go segStart (idx + 1) total acc
  appendSeg s e acc
    | e > s = (s, Text.take (e - s) (Text.drop s line)) : acc
    | otherwise = acc
  finish s e acc = reverse (appendSeg s e acc)

skipMarkdownLink :: Text -> Maybe Int
skipMarkdownLink rest =
  let afterBracket = Text.drop 1 rest
      (label, afterLabel) = Text.breakOn "](" afterBracket
  in if Text.null afterLabel
      then Nothing
      else
        let afterMid = Text.drop 2 afterLabel
            (dest, afterDest) = Text.breakOn ")" afterMid
        in if Text.null afterDest
            then Nothing
            else Just (1 + Text.length label + 2 + Text.length dest + 1)

findTermInLine :: Text -> Text -> Maybe (Int, Text)
findTermInLine needle line
  | Text.null needle = Nothing
  | otherwise =
      let lowerNeedle = Text.toLower needle
          needleLen = Text.length needle
          searchSeg (segOffset, segText) =
            let lowerSeg = Text.toLower segText
                loop pos =
                  let sub = Text.drop pos lowerSeg
                      (before, rest) = Text.breakOn lowerNeedle sub
                  in if Text.null rest
                      then Nothing
                      else
                        let rel = pos + Text.length before
                            absPos = segOffset + rel
                            prevCh = if absPos > 0 then Just (Text.index line (absPos - 1)) else Nothing
                            afterIdx = absPos + needleLen
                            nextCh = if afterIdx < Text.length line then Just (Text.index line afterIdx) else Nothing
                        in if isUnlinkedBoundary prevCh && isUnlinkedBoundary nextCh
                            then Just (absPos, Text.take needleLen (Text.drop absPos line))
                            else loop (rel + 1)
            in loop 0
      in listToMaybe [hit | seg <- plainProseSegments line, Just hit <- [searchSeg seg]]

findUnlinkedTermInMarkdown :: [Text] -> Text -> Maybe (Int, Int, Text, Text, Text, Text)
findUnlinkedTermInMarkdown terms content =
  let ls = Text.splitOn "\n" content
      hasFm = case ls of
        (firstLine : _) -> Text.strip firstLine == "---"
        _ -> False
      scan _ _ _ [] = Nothing
      scan ln inFm fence (line : rest)
        | inFm =
            let st = Text.strip line
                stillFm = not (ln > 0 && (st == "---" || st == "..."))
            in scan (ln + 1) stillFm fence rest
        | Just (fChar, fLen) <- fence =
            let trimmed = Text.dropWhile (== ' ') line
                fenceRun = Text.takeWhile (== fChar) trimmed
                closes = Text.length fenceRun >= fLen && Text.null (Text.strip (Text.drop (Text.length fenceRun) trimmed))
            in scan (ln + 1) False (if closes then Nothing else fence) rest
        | otherwise =
            let trimmed = Text.dropWhile (== ' ') line
            in if "```" `Text.isPrefixOf` trimmed || "~~~" `Text.isPrefixOf` trimmed
                then
                  let fChar = fromMaybe '`' (fst <$> Text.uncons trimmed)
                      fLen = Text.length (Text.takeWhile (== fChar) trimmed)
                  in scan (ln + 1) False (Just (fChar, fLen)) rest
                else
                  case listToMaybe [(term, col, matched) | term <- terms, Just (col, matched) <- [findTermInLine term line]] of
                    Just (term, col, matched) ->
                      let rawBefore = Text.take col line
                          rawAfter = Text.drop (col + Text.length matched) line
                          snBefore = if Text.length rawBefore > 38 then "…" <> Text.takeEnd 36 rawBefore else rawBefore
                          snAfter = if Text.length rawAfter > 46 then Text.take 44 rawAfter <> "…" else rawAfter
                      in Just (ln, col, term, snBefore, matched, snAfter)
                    Nothing -> scan (ln + 1) False Nothing rest
  in scan 0 hasFm Nothing ls

replaceFirstUnlinkedTerm :: Text -> Text -> Text -> Maybe Text
replaceFirstUnlinkedTerm matchTerm targetRef content =
  case findUnlinkedTermInMarkdown [matchTerm] content of
    Nothing -> Nothing
    Just (lineIdx, col, _, _, matched, _) ->
      let ls = Text.splitOn "\n" content
          updated =
            [ if idx == lineIdx
                then
                  let prefix = Text.take col line
                      suffix = Text.drop (col + Text.length matched) line
                  in prefix <> "[" <> matched <> "](" <> targetRef <> ")" <> suffix
                else line
            | (idx, line) <- zip [0 ..] ls
            ]
      in Just (Text.intercalate "\n" updated)

queryUnlinkedMentions :: Database -> Text -> (Text, Text, Text, Maybe Text, Text) -> Set.Set Text -> IO [Value]
queryUnlinkedMentions database repositoryId (targetKind, targetId, targetTitle, targetPath, targetLinkRef) alreadyLinked = do
  let terms = unlinkedCandidateTerms targetKind targetTitle targetPath
      repoQuery = "?repo=" <> urlComponent repositoryId
      shortId = Text.toLower (Text.take 8 targetId)
      alreadyExplicit txt =
        let low = Text.toLower txt
        in (Text.length targetId >= 8 && shortId `Text.isInfixOf` low)
           || targetLinkRef `Text.isInfixOf` txt
           || maybe False (`Text.isInfixOf` txt) targetPath
  if null terms
    then pure []
    else do
      docRows <- loadWebDocsForUnlinked database 120
      issueRows <- loadWebIssuesForUnlinked database 120
      let docHits =
            [ object
                [ "sourceKind" .= ("doc" :: Text)
                , "sourceId" .= wdId
                , "label" .= lastPathPart wdPath
                , "title" .= (if Text.null wdTitle then lastPathPart wdPath else wdTitle)
                , "href" .= ("/doc/" <> urlComponent wdId <> repoQuery)
                , "matchTerm" .= matchTerm
                , "snippetBefore" .= snBefore
                , "snippetMatch" .= snMatch
                , "snippetAfter" .= snAfter
                , "targetLinkRef" .= targetLinkRef
                ]
            | WebDocRecord {..} <- docRows
            , wdId /= targetId
            , not (Set.member wdId alreadyLinked)
            , not (alreadyExplicit wdContent)
            , Just (_, _, matchTerm, snBefore, snMatch, snAfter) <- [findUnlinkedTermInMarkdown terms wdContent]
            ]
          issueHits =
            [ object
                [ "sourceKind" .= ("issue" :: Text)
                , "sourceId" .= iid
                , "label" .= Text.take 8 iid
                , "title" .= ititle
                , "href" .= ("/issue/" <> urlComponent iid <> repoQuery)
                , "matchTerm" .= matchTerm
                , "snippetBefore" .= snBefore
                , "snippetMatch" .= snMatch
                , "snippetAfter" .= snAfter
                , "targetLinkRef" .= targetLinkRef
                ]
            | (iid, ititle, ibody) <- issueRows
            , iid /= targetId
            , not (Set.member iid alreadyLinked)
            , not (alreadyExplicit ibody)
            , Just (_, _, matchTerm, snBefore, snMatch, snAfter) <- [findUnlinkedTermInMarkdown terms ibody]
            ]
      pure (take 8 (docHits <> issueHits))

issueWebMutation :: WatchedRepo -> Text -> Text -> Request ->
  IO (Either (Status, FormFailure) (Text, Maybe Text))
issueWebMutation selected csrfToken identifier request = do
  formRes <- decodeBoundedFormLimit 65536 request
  case formRes of
    Left st -> pure (Left (st, FormFailure
      { failureAction = "comment"
      , failureActionId = ""
      , failureBody = ""
      , failureTitle = Nothing
      , failureStatus = Nothing
      , failureTags = Nothing
      , failureDependsOn = Nothing
      , failureMessage = "Responses are limited to 64 KiB."
      }))
    Right fields -> do
      let commentBody = Text.strip (fromMaybe "" (formField "body" fields))
          rawAction = formField "action" fields
          markReady = formField "mark_ready" fields == Just "1"
          action = case rawAction of
            Just "comment" | markReady -> Just "answer"
            other -> other
          actionId = Text.strip (fromMaybe "" (formField "action_id" fields))
          suppliedCsrf = formField "csrf" fields
          returnTo = mfilter (`elem` ["/decisions"]) (Text.strip <$> formField "return_to" fields)
          failure status message = pure (Left (status, FormFailure
            { failureAction = fromMaybe "comment" action
            , failureActionId = actionId
            , failureBody = commentBody
            , failureTitle = formField "title" fields
            , failureStatus = formField "status" fields
            , failureTags = formField "tags" fields
            , failureDependsOn = Nothing
            , failureMessage = message
            }))
          outdated = "This page was out of date. Your text is kept below; submit it again."
          runAction cmdAct = do
            applied <- tryDomain (cmdIssueAction webLockTimeoutSeconds
              (watchedRepository selected) (watchedIdentity selected) identifier cmdAct)
            case applied of
              Right () -> do
                case cmdAct of
                  ActReleaseClaim _ -> invalidateRepositoryWatch (watchedFiles selected) False
                  _ -> pure ()
                pure (Right (identifier, returnTo))
              Left (st, errMsg) -> failure st errMsg
      if not (verifyCsrf csrfToken suppliedCsrf)
        then failure status403 outdated
        else case action of
          Just "release_claim" ->
            runAction (ActReleaseClaim (fromMaybe "" (formField "agent_id" fields)))
          Just "unarchive" ->
            runAction ActUnarchive
          Just "comment" ->
            if not (validActionId actionId)
              then failure status400 outdated
              else runAction (ActComment actionId commentBody)
          Just "reject" ->
            if not (validActionId actionId)
              then failure status400 outdated
              else runAction (ActReject actionId commentBody)
          Just "answer" ->
            if not (validActionId actionId)
              then failure status400 outdated
              else runAction (ActAnswer actionId commentBody)
          Just "status" ->
            runAction (ActSetStatus (Text.strip (fromMaybe "" (formField "status" fields))))
          Just "edit" ->
            runAction (ActEdit (fromMaybe "" (formField "title" fields)) (fromMaybe "" (formField "body" fields)))
          Just "resolve" ->
            let forceResolve = formField "force" fields == Just "1"
                reason = mfilter (not . Text.null) (Text.strip <$> formField "reason" fields)
            in runAction (ActResolve forceResolve reason)
          Just "reopen" ->
            runAction ActReopen
          Just "archive" ->
            runAction ActArchive
          Just "tag_add" ->
            runAction (ActTagAdd (parseWebTags (fromMaybe "" (formField "tags" fields))))
          Just "tag_remove" ->
            runAction (ActTagRemove (parseWebTags (fromMaybe "" (formField "tag" fields))))
          Just "link_add" ->
            runAction (ActLinkAdd (fromMaybe "depends-on" (formField "kind" fields))
              (fromMaybe "" (formField "target" fields)))
          Just "link_remove" ->
            runAction (ActLinkRemove (fromMaybe "" (formField "kind" fields))
              (fromMaybe "" (formField "target" fields))
              (Text.strip (fromMaybe "out" (formField "direction" fields))))
          _ -> failure status400 "This form was not recognized. Your text is kept below."


previewEndpoint :: Repository -> Database -> [LiveLease] -> [Text] -> Maybe Text -> Maybe Text -> IO Response
previewEndpoint repo database leases markdown maybeKind maybeId = case (maybeKind, mfilter (not . Text.null) (Text.strip <$> maybeId)) of
  (Just "issue", Just ident) -> do
    maybePreview <- loadWebIssuePreview database ident
    pure $ case maybePreview of
      Just (WebIssuePreviewLive WebIssuePreviewActive {..}) ->
        let issueClaims = [liveLeaseAgentId l | l <- leases, liveLeaseIssue l == wipaId]
            excerpt = summarize (markdownPlainText wipaBody)
        in jsonResponse status200 $ object
          [ "kind" .= ("issue" :: Text)
          , "id" .= wipaId
          , "short_id" .= Text.take 8 wipaId
          , "title" .= wipaTitle
          , "status" .= wipaStatus
          , "status_label" .= statusLabel wipaStatus
          , "status_class" .= statusClass wipaStatus
          , "archived" .= wipaArchived
          , "tags" .= wipaTags
          , "claims" .= issueClaims
          , "excerpt" .= excerpt
          , "updated_at" .= displayTimestamp wipaUpdatedAt
          ]
      Just (WebIssuePreviewGone iid removedAt) ->
        jsonResponse status200 $ object
          [ "kind" .= ("issue" :: Text)
          , "id" .= iid
          , "short_id" .= Text.take 8 iid
          , "title" .= ("Removed issue" :: Text)
          , "status" .= ("cancelled" :: Text)
          , "status_label" .= ("Removed" :: Text)
          , "status_class" .= ("cancelled" :: Text)
          , "archived" .= False
          , "tags" .= ([] :: [Text])
          , "claims" .= ([] :: [Text])
          , "excerpt" .= ("Removed " <> displayTimestamp removedAt)
          , "updated_at" .= displayTimestamp removedAt
          ]
      Nothing -> jsonResponse status404 (object ["error" .= ("not_found" :: Text)])

  (Just "doc", Just ident) -> do
    maybeDoc <- loadWebDocById database ident
    pure $ case maybeDoc of
      Just WebDocRecord {..} ->
        let displayTitle = if Text.null wdTitle then lastPathPart wdPath else wdTitle
            excerpt = summarize (markdownPlainText (stripDuplicateLeadingHeading displayTitle wdContent))
        in jsonResponse status200 $ object
          [ "kind" .= ("doc" :: Text)
          , "id" .= wdId
          , "short_id" .= Text.take 8 wdId
          , "title" .= displayTitle
          , "path" .= wdPath
          , "excerpt" .= excerpt
          , "updated_at" .= displayTimestamp wdUpdatedAt
          ]
      Nothing -> jsonResponse status404 (object ["error" .= ("not_found" :: Text)])

  (Just "commit", Just rawSha) -> do
    let sha = Text.toLower rawSha
    if Text.length sha < 7 || Text.length sha > 40 || not (Text.all isHexDigit sha)
      then pure (jsonResponse status404 (object ["error" .= ("not_found" :: Text)]))
      else do
        metaRes <- tryGitOrIO $ gitText repo
          ["show", "-s", "--format=%H%n%an%n%ae%n%aI%n%s%n%b", Text.unpack sha]
        case metaRes of
          Right out -> case Text.lines out of
            (fullSha : authorName : authorEmail : authorDate : subject : bodyLines)
              | not (isInternalEventCommit authorEmail subject) -> do
                  let bodyText = Text.strip (Text.unlines bodyLines)
                      excerpt = if Text.null bodyText then "" else summarize (markdownPlainText bodyText)
                  pure $ jsonResponse status200 $ object
                    [ "kind" .= ("commit" :: Text)
                    , "id" .= fullSha
                    , "short_id" .= Text.take 8 fullSha
                    , "title" .= subject
                    , "author" .= authorName
                    , "date" .= displayTimestamp authorDate
                    , "excerpt" .= excerpt
                    ]
            _ -> pure (jsonResponse status404 (object ["error" .= ("not_found" :: Text)]))
          Left _ -> pure (jsonResponse status404 (object ["error" .= ("not_found" :: Text)]))

  (Just "file", Just rawPath) -> case normalizePortablePath rawPath of
    Just normPath | isRepoMarkdownPath normPath -> do
      let tracked = normPath `elem` markdown
      onDisk <- if tracked then pure True else safeRepositoryMarkdownPath repo normPath
      if onDisk
        then do
          res <- readRepositoryMarkdown repo normPath
          case res of
            Right content -> do
              let displayTitle = lastPathPart normPath
                  excerpt = summarize (markdownPlainText (stripDuplicateLeadingHeading displayTitle content))
              pure $ jsonResponse status200 $ object
                [ "kind" .= ("file" :: Text)
                , "id" .= normPath
                , "title" .= displayTitle
                , "path" .= normPath
                , "gitignored" .= (not tracked)
                , "missing" .= False
                , "excerpt" .= excerpt
                ]
            Left msg ->
              pure $ jsonResponse status200 $ object
                [ "kind" .= ("file" :: Text)
                , "id" .= normPath
                , "title" .= lastPathPart normPath
                , "path" .= normPath
                , "gitignored" .= (not tracked)
                , "missing" .= True
                , "excerpt" .= msg
                ]
        else do
          maybeDoc <- loadWebDocByPath database ("gremlin:/" <> normPath)
          pure $ case maybeDoc of
            Just WebDocRecord {..} ->
              let displayTitle = if Text.null wdTitle then lastPathPart wdPath else wdTitle
                  excerpt = summarize (markdownPlainText (stripDuplicateLeadingHeading displayTitle wdContent))
              in jsonResponse status200 $ object
                [ "kind" .= ("doc" :: Text)
                , "id" .= wdId
                , "short_id" .= Text.take 8 wdId
                , "title" .= displayTitle
                , "path" .= wdPath
                , "excerpt" .= excerpt
                , "updated_at" .= displayTimestamp wdUpdatedAt
                ]
            Nothing -> jsonResponse status200 $ object
              [ "kind" .= ("file" :: Text)
              , "id" .= normPath
              , "title" .= lastPathPart normPath
              , "path" .= normPath
              , "gitignored" .= False
              , "missing" .= True
              , "excerpt" .= ("Not in current checkout — click to check other branches, Git history, or sibling worktrees." :: Text)
              ]
    _ -> pure (jsonResponse status404 (object ["error" .= ("not_found" :: Text)]))

  (Just "tag", Just tagName) -> do
    WebTagPreview {..} <- loadWebTagPreview database tagName
    let issuesJson =
          [ object
              [ "id" .= iid
              , "short_id" .= Text.take 8 iid
              , "title" .= title
              , "status" .= st
              , "status_label" .= statusLabel st
              , "status_class" .= statusClass st
              ]
          | (iid, title, st) <- wtpSampleIssues
          ]
    pure $ jsonResponse status200 $ object
      [ "kind" .= ("tag" :: Text)
      , "id" .= tagName
      , "title" .= tagName
      , "open_count" .= wtpOpenCount
      , "total_count" .= wtpTotalCount
      , "issues" .= issuesJson
      ]

  _ -> pure (jsonResponse status400 (object ["error" .= ("invalid_preview_request" :: Text)]))

data IssueBacklinkOrigin = IssueBacklinkOrigin
  { originInDescription :: !Bool
  , originCommentCount :: !Int
  , originCreationCommit :: !Bool
  }
  deriving stock (Eq, Show)

issueBacklinkOriginText :: IssueBacklinkOrigin -> Text
issueBacklinkOriginText IssueBacklinkOrigin {..} =
  Text.intercalate " & " $
    [ "description" | originInDescription ] <>
    [ if originCommentCount == 1 then "comment" else tshow originCommentCount <> " comments" | originCommentCount > 0 ] <>
    [ "creation commit" | originCreationCommit ]

issueBacklinkHref :: Text -> IssueBacklinkOrigin -> Text
issueBacklinkHref blIssueId IssueBacklinkOrigin {..} =
  if originCommentCount > 0 && not originInDescription
    then "/issue/" <> urlComponent blIssueId <> "#comments"
    else "/issue/" <> urlComponent blIssueId

issueBacklinkWherePhrase :: IssueBacklinkOrigin -> Text
issueBacklinkWherePhrase origin@IssueBacklinkOrigin {..}
  | originCreationCommit && not originInDescription && originCommentCount == 0 = "created at commit"
  | otherwise = "in " <> issueBacklinkOriginText origin

data BacklinkItem
  = IssueBacklink !Text !Text !Text !Bool !IssueBacklinkOrigin !Text !Text
  | DocBacklink !Text !Text !Text !Text !Text !Text
  deriving stock (Eq, Show)

findBacklinks :: Database -> Text -> Text -> Maybe Text -> IO [BacklinkItem]
findBacklinks database targetKind targetId maybeDocPath = do
  let lowerTarget = Text.toLower targetId
      minHexLen = if targetKind == "commit" then 7 else 8
      maxHexLen = if targetKind == "commit" then 40 else 32
      shortId = Text.take minHexLen lowerTarget
      hasShortId = Text.length shortId == minHexLen && Text.all isLowerHexChar shortId
      bareDocPath = maybeDocPath >>= \p ->
        let stripped = fromMaybe p (Text.stripPrefix "gremlin:/" p)
        in if Text.null stripped then Nothing else Just stripped
      escapeFts s = "\"" <> Text.replace "\"" "\"\"" s <> "\""
      ftsTerms =
        [ escapeFts shortId <> "*" | hasShortId ] <>
        [ escapeFts bp | Just bp <- [bareDocPath] ]
      ftsQuery = Text.intercalate " OR " ftsTerms
  if null ftsTerms
    then pure []
    else do
      WebBacklinkCandidates {..} <- loadWebBacklinkCandidates database targetKind targetId maybeDocPath bareDocPath shortId ftsQuery
      let bodyHits = Map.fromList
            [ (wbiId, (wbiTitle, wbiStatus, wbiArchived, True, 0 :: Int, False, snippet, wbiUpdatedAt))
            | WebBacklinkIssueRow {..} <- wbkIssues
            , Just snippet <- [extractMentionSnippet minHexLen maxHexLen lowerTarget maybeDocPath wbiBody]
            ]
          mergeComment acc WebBacklinkCommentRow {..} =
            case extractMentionSnippet minHexLen maxHexLen lowerTarget maybeDocPath wbcmBody of
              Nothing -> acc
              Just snippet ->
                let combine (t, s, a, hasB, cCnt, hasC, existingSnip, prevTime) =
                      let bestSnip = if Text.null existingSnip then snippet else existingSnip
                          bestTime = max prevTime wbcmCreatedAt
                      in (t, s, a, hasB, cCnt + 1, hasC, bestSnip, bestTime)
                    initial = (wbcmTitle, wbcmStatus, wbcmArchived, False, 1, False, snippet, wbcmCreatedAt)
                in Map.insertWith (\_ old -> combine old) wbcmIssueId initial acc
          mergeCreation acc WebBacklinkCreationRow {..} =
            let combine (t, s, a, hasB, cCnt, _, existingSnip, prevTime) =
                  (t, s, a, hasB, cCnt, True, existingSnip, max prevTime wbcUpdatedAt)
                initial = (wbcTitle, wbcStatus, wbcArchived, False, 0, True, "", wbcUpdatedAt)
            in Map.insertWith (\_ old -> combine old) wbcId initial acc
          mergedIssues = foldl' mergeCreation (foldl' mergeComment bodyHits wbkComments) wbkCreation
          issueBacklinks =
            [ IssueBacklink iid title st archived (IssueBacklinkOrigin hasB cCnt hasC) snip upd
            | (iid, (title, st, archived, hasB, cCnt, hasC, snip, upd)) <- Map.toList mergedIssues
            ]

          docHits0 = Map.fromList
            [ (wbdId, DocBacklink wbdId wbdPath (if Text.null wbdTitle then lastPathPart wbdPath else wbdTitle) "document" snippet wbdUpdatedAt)
            | WebBacklinkDocRow {..} <- wbkDocs
            , Just snippet <- [extractMentionSnippet minHexLen maxHexLen lowerTarget maybeDocPath wbdContent]
            ]
          addRefDoc acc WebBacklinkRefDocRow {..} =
            Map.insertWith (\_ existing -> existing) wbrId
              (DocBacklink wbrId wbrPath (if Text.null wbrTitle then lastPathPart wbrPath else wbrTitle) ("linked (" <> wbrKind <> ")") "" wbrUpdatedAt)
              acc
          docBacklinks = Map.elems (foldl' addRefDoc docHits0 wbkRefDocs)

      let issueRank (IssueBacklink _ _ st arch _ _ upd) =
            let activeBucket :: Int
                activeBucket = if arch then 2 else if st `elem` ["done", "cancelled"] then 1 else 0
            in (0 :: Int, activeBucket, Down upd)
          issueRank (DocBacklink _ _ _ _ _ upd) = (1 :: Int, 0 :: Int, Down upd)
      pure (take 30 (sortOn issueRank (issueBacklinks <> docBacklinks)))

extractMentionSnippet :: Int -> Int -> Text -> Maybe Text -> Text -> Maybe Text
extractMentionSnippet minHexLen maxHexLen lowerTarget maybeDocPath rawText =
  case docPathMatch `orElse` hexIdMatch of
    Just idx -> Just (snippetAround rawText idx)
    Nothing -> Nothing
 where
  docPathMatch = case maybeDocPath of
    Nothing -> Nothing
    Just docPath ->
      let bare = fromMaybe docPath (Text.stripPrefix "gremlin:/" docPath)
      in findPathOccurrence docPath rawText `orElse`
         (if Text.null bare then Nothing else findPathOccurrence bare rawText)
  findPathOccurrence needle haystack = go 0 haystack
   where
    nLen = Text.length needle
    go offset remaining
      | Text.null remaining = Nothing
      | otherwise = case Text.breakOn needle remaining of
          (before, match)
            | Text.null match -> Nothing
            | otherwise ->
                let pos = offset + Text.length before
                    after = Text.drop nLen match
                    prevOk = case Text.unsnoc (Text.take pos haystack) of
                      Nothing -> True
                      Just (_, c) -> not (isPathChar c)
                    nextOk = case Text.uncons after of
                      Nothing -> True
                      Just (c, _) -> not (isPathChar c)
                in if prevOk && nextOk
                     then Just pos
                     else go (pos + 1) (Text.drop 1 match)
    isPathChar c = isAlphaNum c || c `elem` ("_/-." :: String)
  hexIdMatch
    | Text.length lowerTarget < minHexLen = Nothing
    | otherwise = go 0 rawText
   where
    shortPrefix = Text.take minHexLen lowerTarget
    go offset remaining
      | Text.null remaining = Nothing
      | otherwise = case Text.breakOn shortPrefix remaining of
          (before, match)
            | Text.null match -> Nothing
            | otherwise ->
                let pos = offset + Text.length before
                    prevOk = case Text.unsnoc (Text.take pos rawText) of
                      Nothing -> True
                      Just (_, c) -> not (isWordBoundaryChar c)
                    (hexRun, afterHex) = Text.span isLowerHexChar match
                    nextOk = case Text.uncons afterHex of
                      Nothing -> True
                      Just (c, _) -> not (isWordBoundaryChar c)
                    len = Text.length hexRun
                in if prevOk && nextOk && len >= minHexLen && len <= maxHexLen && hexRun `Text.isPrefixOf` lowerTarget
                     then Just pos
                     else go (pos + 1) (Text.drop 1 match)
  snippetAround text pos =
    let start = max 0 (pos - 55)
        window = Text.take 165 (Text.drop start text)
        cleaned = Text.unwords (Text.words (markdownPlainText window))
        prefix = if start > 0 then "…" else ""
        suffix = if start + 165 < Text.length text then "…" else ""
    in prefix <> cleaned <> suffix


searchEndpoint :: Repository -> Database -> [Text] -> Maybe Text -> IO Response
searchEndpoint repo database markdown maybeQ = do
  let q = Text.strip (fromMaybe "" maybeQ)
  results <- searchWorkspaceResults repo database markdown q
  pure $ jsonResponse status200 $ object
    [ "query" .= q
    , "results" .= results
    ]

searchWorkspaceResults :: Repository -> Database -> [Text] -> Text -> IO [Value]
searchWorkspaceResults repo database markdown rawQuery = do
  let q = Text.strip rawQuery
      qLower = Text.toLower q
      terms = filter (not . Text.null) (Text.words q)
  if Text.null q
    then do
      recentIssues <- loadWebRecentIssues database 5
      recentDocs <- loadWebRecentDocs database 4
      let issueResults =
            [ object
                [ "kind" .= ("issue" :: Text)
                , "id" .= iid
                , "short_id" .= Text.take 8 iid
                , "title" .= title
                , "subtitle" .= statusLabel st
                , "status_label" .= statusLabel st
                , "status_class" .= statusClass st
                , "href" .= ("/issue/" <> urlComponent iid)
                ]
            | (iid, title, st) <- recentIssues
            ]
          docResults =
            [ object
                [ "kind" .= ("doc" :: Text)
                , "id" .= wdsId
                , "short_id" .= Text.take 8 wdsId
                , "title" .= (if Text.null wdsTitle then lastPathPart wdsPath else wdsTitle)
                , "subtitle" .= wdsPath
                , "href" .= ("/doc/" <> urlComponent wdsId)
                ]
            | WebDocSummary {..} <- recentDocs
            ]
          fileResults =
            [ object
                [ "kind" .= ("file" :: Text)
                , "id" .= path
                , "title" .= lastPathPart path
                , "subtitle" .= path
                , "href" .= ("/file?path=" <> urlComponent path)
                ]
            | path <- take 4 markdown
            ]
      pure (issueResults <> docResults <> fileResults)
    else do
      -- 1. Commit hit (when query is a single 7-40 lower-hex token)
      commitResults <-
        if length terms == 1 && Text.length qLower >= 7 && Text.length qLower <= 40 && Text.all isLowerHexChar qLower
          then do
            summaries <- resolveCommitSummaries repo [qLower]
            pure $ case Map.lookup qLower summaries of
              Just CommitSummary {..} ->
                [ object
                    [ "kind" .= ("commit" :: Text)
                    , "id" .= commitFullSha
                    , "short_id" .= Text.take 8 commitFullSha
                    , "title" .= commitSubject
                    , "subtitle" .= ("Git commit " <> Text.take 12 commitFullSha)
                    , "href" .= ("/commit/" <> urlComponent commitFullSha)
                    ]
                ]
              Nothing -> []
          else pure []

      let ftsQuery = Text.intercalate " AND "
            [ "\"" <> Text.replace "\"" "\"\"" t <> "\"*" | t <- take 8 terms ]
          likePat = "%" <> escapeLike qLower <> "%"
          prefixPat = escapeLike qLower <> "%"

      -- 2. Issues (ID prefix + FTS5 + title substring)
      (idIssueRows, likeIssueRows, ftsIssueRows) <-
        loadWebSearchIssueCandidates database prefixPat likePat ftsQuery

      let dedupIssues = Map.elems $ Map.fromListWith (\_ old -> old)
            [ (wsiId row, (rankBoost, row))
            | (rankBoost, row) <-
                [(0 :: Int, r) | r <- idIssueRows] <>
                [(1 :: Int, r) | r <- likeIssueRows] <>
                [(2 :: Int, r) | r <- ftsIssueRows]
            ]
          sortedIssues = take 8 $ sortOn (\(_, WebSearchIssueRow {..}) ->
            let activeBucket :: Int
                activeBucket = if wsiArchived then 2 else if wsiStatus `elem` ["done", "cancelled"] then 1 else 0
            in (activeBucket, Down wsiUpdatedAt)) $ sortOn fst dedupIssues

      -- Fetch tags for the top matched issues
      issueTagPairs <- mapM (\(_, row) -> do
        ts <- loadWebIssueTagsLimited database (wsiId row) 4
        pure (wsiId row, ts)) sortedIssues
      let issueTagMap = Map.fromList issueTagPairs
          issueResults =
            [ object
                [ "kind" .= ("issue" :: Text)
                , "id" .= wsiId
                , "short_id" .= Text.take 8 wsiId
                , "title" .= wsiTitle
                , "subtitle" .=
                    let ts = Map.findWithDefault [] wsiId issueTagMap
                        tagPart = if null ts then "" else " · " <> Text.intercalate " " (map ("#" <>) ts)
                        archPart = if wsiArchived then " · Archived" else ""
                    in statusLabel wsiStatus <> archPart <> tagPart
                , "status_label" .= statusLabel wsiStatus
                , "status_class" .= statusClass wsiStatus
                , "href" .= ("/issue/" <> urlComponent wsiId)
                ]
            | (_, WebSearchIssueRow {..}) <- sortedIssues
            ]

      -- 3. Gremlin Docs (ID prefix + path/title substring + FTS5)
      (likeDocRows, ftsDocRows) <- loadWebSearchDocCandidates database prefixPat likePat ftsQuery
      let dedupDocs = take 6 $ Map.elems $ Map.fromListWith (\_ old -> old)
            [ (wdsId, (wdsId, wdsPath, if Text.null wdsTitle then lastPathPart wdsPath else wdsTitle))
            | WebDocSummary {..} <- likeDocRows <> ftsDocRows
            ]
          docResults =
            [ object
                [ "kind" .= ("doc" :: Text)
                , "id" .= did
                , "short_id" .= Text.take 8 did
                , "title" .= title
                , "subtitle" .= path
                , "href" .= ("/doc/" <> urlComponent did)
                ]
            | (did, path, title) <- dedupDocs
            ]

      -- 4. Repository Markdown files (in-memory multi-term match, basename hits ranked first)
      let foldedTerms = map Text.toCaseFold terms
          matchingFiles =
            [ (baseScore, path)
            | path <- markdown
            , let foldedPath = Text.toCaseFold path
                  foldedBase = Text.toCaseFold (lastPathPart path)
            , all (`Text.isInfixOf` foldedPath) foldedTerms
            , let baseScore :: Int
                  baseScore = if all (`Text.isInfixOf` foldedBase) foldedTerms then 0 else 1
            ]
          fileResults =
            [ object
                [ "kind" .= ("file" :: Text)
                , "id" .= path
                , "title" .= lastPathPart path
                , "subtitle" .= path
                , "href" .= ("/file?path=" <> urlComponent path)
                ]
            | (_, path) <- take 6 (sortOn fst matchingFiles)
            ]

      -- 5. Tags
      let tagQuery = fromMaybe qLower (Text.stripPrefix "#" qLower)
          tagLike = "%" <> escapeLike tagQuery <> "%"
      tagHits <- if Text.null tagQuery then pure [] else loadWebSearchTags database tagLike tagQuery
      let tagResults =
            [ object
                [ "kind" .= ("tag" :: Text)
                , "id" .= wstTag
                , "title" .= ("#" <> wstTag)
                , "subtitle" .= (tshow wstOpenCount <> " open" <> if wstTotalCount > wstOpenCount then " · " <> tshow wstTotalCount <> " total" else "")
                , "href" .= ("/?tag=" <> urlComponent wstTag)
                ]
            | WebSearchTagHit {..} <- tagHits
            ]

      pure (commitResults <> issueResults <> docResults <> fileResults <> tagResults)
 where
  escapeLike = Text.replace "_" "\\_" . Text.replace "%" "\\%" . Text.replace "\\" "\\\\"

