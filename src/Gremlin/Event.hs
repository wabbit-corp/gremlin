module Gremlin.Event
  ( SignedDocument (..)
  , DataEvent (..)
  , encodeSignedDocument
  , decodeSignedDocument
  , signDocument
  , verifyDocument
  , signedDocumentId
  , createDataEvent
  , openDataEvent
  , canonicalJson
  ) where

import Control.Monad (unless)
import Data.Aeson (FromJSON (..), ToJSON (..), Value (..), object, withObject, (.:), (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.Aeson.Types as AesonTypes
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as Builder
import qualified Data.ByteString.Lazy as LBS
import Data.List (sortOn)
import Data.Scientific (FPFormat (Generic), formatScientific, floatingOrInteger)
import Data.Text (Text)
import qualified Data.Text as Text
import Gremlin.Crypto (aeadDecrypt, aeadEncrypt, randomBytes, sha256, signDetached, verifyDetached)
import Gremlin.Identity
  ( Identity (..)
  , PublicIdentity (..)
  , decodeBase64Url
  , encodeBase64Url
  )
import Gremlin.Types (VisibilityMode (..))

data SignedDocument = SignedDocument
  { signedDocumentValue :: !Value
  , signedDocumentSignature :: !Text
  }
  deriving stock (Eq, Show)

instance ToJSON SignedDocument where
  toJSON SignedDocument {..} = object
    [ "signed" .= signedDocumentValue
    , "signature" .= signedDocumentSignature
    ]

instance FromJSON SignedDocument where
  parseJSON = withObject "signed document" $ \objectValue -> SignedDocument
    <$> objectValue .: "signed"
    <*> objectValue .: "signature"

data DataEvent = DataEvent
  { dataEventId :: !Text
  , dataEventRepository :: !Text
  , dataEventParents :: ![Text]
  , dataEventTrust :: !Text
  , dataEventActor :: !Text
  , dataEventEpoch :: !Int
  , dataEventPayload :: !Value
  }
  deriving stock (Eq, Show)

encodeSignedDocument :: SignedDocument -> BS.ByteString
encodeSignedDocument = LBS.toStrict . Aeson.encode

decodeSignedDocument :: BS.ByteString -> Either String SignedDocument
decodeSignedDocument = Aeson.eitherDecodeStrict'

signDocument :: Identity -> BS.ByteString -> Value -> IO SignedDocument
signDocument identity domain signedValue = do
  signature <- signDetached (identitySecretKey identity) (domain <> canonicalJson signedValue)
  pure SignedDocument
    { signedDocumentValue = signedValue
    , signedDocumentSignature = encodeBase64Url signature
    }

verifyDocument :: PublicIdentity -> BS.ByteString -> SignedDocument -> IO Bool
verifyDocument publicIdentity domain SignedDocument {..} =
  case decodeBase64Url signedDocumentSignature of
    Left _ -> pure False
    Right signature -> verifyDetached
      (publicIdentityKey publicIdentity)
      (domain <> canonicalJson signedDocumentValue)
      signature

signedDocumentId :: SignedDocument -> IO Text
signedDocumentId SignedDocument {..} = encodeBase64Url <$> sha256 (canonicalJson signedDocumentValue)

createDataEvent
  :: Identity
  -> Text
  -> VisibilityMode
  -> Maybe BS.ByteString
  -> [Text]
  -> Text
  -> Int
  -> Value
  -> IO SignedDocument
createDataEvent identity repository visibility encryptionKey parents trustHead epoch payload = do
  payloadValue <- case visibility of
    Public -> pure (object ["mode" .= ("public" :: Text), "value" .= payload])
    Private -> do
      key <- maybe (ioError (userError "private event requires an encryption key")) pure encryptionKey
      nonce <- randomBytes 24
      let nonceText = encodeBase64Url nonce
          associated = eventAssociatedData repository parents trustHead
            (publicIdentityFingerprint (identityPublic identity)) epoch nonceText
      ciphertext <- aeadEncrypt key nonce associated (LBS.toStrict (Aeson.encode payload))
      pure (object
        [ "mode" .= ("xchacha20-poly1305-ietf" :: Text)
        , "nonce" .= nonceText
        , "ciphertext" .= encodeBase64Url ciphertext
        ])
  signDocument identity "gremlin/data-event/v1\NUL" (object
    [ "format" .= (1 :: Int)
    , "repository" .= repository
    , "parents" .= parents
    , "trust" .= trustHead
    , "actor" .= publicIdentityFingerprint (identityPublic identity)
    , "epoch" .= epoch
    , "payload" .= payloadValue
    ])

openDataEvent
  :: (Text -> Maybe PublicIdentity)
  -> (Int -> Maybe BS.ByteString)
  -> SignedDocument
  -> IO (Either String DataEvent)
openDataEvent findActor findEpoch document@SignedDocument {signedDocumentValue = value} =
  case AesonTypes.parseEither parseHeader value of
    Left message -> pure (Left message)
    Right (repository, parents, trustHead, actor, epoch, payloadWire) -> case findActor actor of
      Nothing -> pure (Left ("unknown event actor: " <> Text.unpack actor))
      Just publicIdentity -> do
        verified <- verifyDocument publicIdentity "gremlin/data-event/v1\NUL" document
        if not verified then pure (Left "invalid data-event signature") else do
          opened <- case payloadWire of
            Left plaintext -> pure (Right plaintext)
            Right (nonceText, cipherText) -> case (decodeBase64Url nonceText, decodeBase64Url cipherText) of
              (Right nonce, Right ciphertext) -> case findEpoch epoch of
                Nothing -> pure (Left ("missing epoch key: " <> show epoch))
                Just key -> do
                  let associated = eventAssociatedData repository parents trustHead actor epoch nonceText
                  plaintext <- aeadDecrypt key nonce associated ciphertext
                  pure $ maybe (Left "event payload authentication failed") Aeson.eitherDecodeStrict' plaintext
              (Left message, _) -> pure (Left message)
              (_, Left message) -> pure (Left message)
          case opened of
            Left message -> pure (Left message)
            Right payload -> do
              eventId <- signedDocumentId document
              pure (Right DataEvent
                { dataEventId = eventId
                , dataEventRepository = repository
                , dataEventParents = parents
                , dataEventTrust = trustHead
                , dataEventActor = actor
                , dataEventEpoch = epoch
                , dataEventPayload = payload
                })
 where
  parseHeader = withObject "data event" $ \eventObject -> do
    format <- eventObject .: "format"
    unless (format == (1 :: Int)) (fail "unsupported data-event format")
    (,,,,,) <$> eventObject .: "repository"
      <*> eventObject .: "parents"
      <*> eventObject .: "trust"
      <*> eventObject .: "actor"
      <*> eventObject .: "epoch"
      <*> (eventObject .: "payload" >>= withObject "event payload" (\payloadObject -> do
      mode <- payloadObject .: "mode"
      case (mode :: Text) of
        "public" -> Left <$> payloadObject .: "value"
        "xchacha20-poly1305-ietf" -> do
          nonceText <- payloadObject .: "nonce"
          cipherText <- payloadObject .: "ciphertext"
          pure (Right (nonceText, cipherText))
        _ -> fail "unsupported data-event payload mode"))

eventAssociatedData :: Text -> [Text] -> Text -> Text -> Int -> Text -> BS.ByteString
eventAssociatedData repository parents trustHead actor epoch nonce = canonicalJson (object
  [ "format" .= (1 :: Int)
  , "repository" .= repository
  , "parents" .= parents
  , "trust" .= trustHead
  , "actor" .= actor
  , "epoch" .= epoch
  , "nonce" .= nonce
  ])

canonicalJson :: Value -> BS.ByteString
canonicalJson = LBS.toStrict . Builder.toLazyByteString . go
 where
  go Null = "null"
  go (Bool True) = "true"
  go (Bool False) = "false"
  go (String value) = Builder.lazyByteString (Aeson.encode value)
  go (Number value) = Builder.string8 $ case floatingOrInteger value :: Either Double Integer of
    Right integer -> show integer
    Left _ -> formatScientific Generic Nothing value
  go (Array values) = "[" <> comma (fmap go (toList values)) <> "]"
  go (Object values) = "{" <> comma
    [ go (String (Key.toText key)) <> ":" <> go item
    | (key, item) <- sortOn (Key.toText . fst) (KeyMap.toList values)
    ] <> "}"
  comma [] = mempty
  comma (first : rest) = first <> foldMap ("," <>) rest
  toList = foldr (:) []
