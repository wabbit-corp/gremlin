module Gremlin.Event
  ( SignedDocument
  , signedDocumentValue
  , signedDocumentSignature
  , DataEvent
  , dataEventId
  , dataEventRepository
  , dataEventParents
  , dataEventTrust
  , dataEventActor
  , dataEventEpoch
  , dataEventPayload
  , SigningDomain (..)
  , EventVisibility (..)
  , encodeSignedDocument
  , decodeSignedDocument
  , decodeJsonStrict
  , rejectUnknownFields
  , signDocument
  , verifyDocument
  , signedDocumentId
  , createDataEvent
  , openDataEvent
  , canonicalJson
  ) where

import Control.Monad (unless)
import Data.Aeson (FromJSON (..), Object, ToJSON (..), Value (..), object, withObject, (.:), (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.Aeson.Types as AesonTypes
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as Builder
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as LBS
import Data.List (sortOn)
import Data.Scientific (Scientific, fromFloatDigits, toRealFloat)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEncoding
import qualified Data.Double.Conversion.ByteString as DoubleConversion
import Gremlin.Crypto
  ( AeadKey
  , AssociatedData (..)
  , aeadDecrypt
  , aeadEncrypt
  , aeadNonceBytes
  , ed25519SignatureBytes
  , generateAeadNonce
  , mkAeadNonce
  , mkEd25519Signature
  , sha256
  , signDetached
  , verifyDetached
  )
import Gremlin.Identity
  ( Identity
  , PublicIdentity
  , decodeBase64Url
  , encodeBase64Url
  , identityPublic
  , identitySecretKey
  , publicIdentityFingerprint
  , publicIdentityKey
  )
import Gremlin.Types (VisibilityMode (..))

data SigningDomain
  = DomainTrustEvent
  | DomainDataEvent
  | DomainLease
  deriving stock (Eq, Ord, Show, Enum, Bounded)

signingDomainBytes :: SigningDomain -> BS.ByteString
signingDomainBytes = \case
  DomainTrustEvent -> "gremlin/trust-event/v2"
  DomainDataEvent -> "gremlin/data-event/v2"
  DomainLease -> "gremlin/lease/v2"

data EventVisibility
  = PublicEvent
  | PrivateEvent !AeadKey
  deriving stock (Eq, Show)

data SignedDocument = SignedDocument
  { signedDocumentValue :: !Value
  , signedDocumentSignature :: !Text
  }
  deriving stock (Eq, Show)

instance ToJSON SignedDocument where
  toJSON SignedDocument {..} = object
    [ "format" .= (1 :: Int)
    , "signed" .= signedDocumentValue
    , "signature" .= signedDocumentSignature
    , "canonicalization" .= ("rfc8785" :: Text)
    , "signature_suite" .= ("ed25519-v1" :: Text)
    ]

instance FromJSON SignedDocument where
  parseJSON = withObject "signed document" $ \objectValue -> do
    rejectUnknownFields "signed document"
      ["format", "signed", "signature", "canonicalization", "signature_suite"] objectValue
    format <- objectValue .: "format"
    unless (format == (1 :: Int)) (fail "unsupported signed-document format")
    scheme <- objectValue .: "canonicalization"
    unless (scheme == ("rfc8785" :: Text)) (fail "unsupported signed-document canonicalization")
    signatureSuite <- objectValue .: "signature_suite"
    unless (signatureSuite == ("ed25519-v1" :: Text)) (fail "unsupported signature suite")
    SignedDocument <$> objectValue .: "signed" <*> objectValue .: "signature"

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
decodeSignedDocument = decodeJsonStrict

decodeJsonStrict :: FromJSON a => BS.ByteString -> Either String a
decodeJsonStrict bytes = do
  rejectDuplicateObjectKeys bytes
  value <- Aeson.eitherDecodeStrict' bytes
  normalized <- normalizeJcsValue value
  case Aeson.fromJSON normalized of
    Aeson.Error message -> Left message
    Aeson.Success result -> Right result

rejectUnknownFields :: String -> [Text] -> Object -> AesonTypes.Parser ()
rejectUnknownFields label allowed value = do
  let unknown = filter (`notElem` allowed) (map Key.toText (KeyMap.keys value))
  unless (null unknown) $ fail
    (label <> " contains unknown fields: " <> Text.unpack (Text.intercalate ", " unknown))

-- RFC 8785 interprets every JSON number as an IEEE-754 binary64 value.  Aeson
-- otherwise retains the exact decimal Scientific value, which would let two
-- different application integers share one canonical signing transcript.
normalizeJcsValue :: Value -> Either String Value
normalizeJcsValue value = case value of
  Number number ->
    let floating = toRealFloat number :: Double
    in if isNaN floating || isInfinite floating
      then Left "JSON number is outside the finite IEEE-754 range required by RFC 8785"
      else Right (Number (fromFloatDigits floating))
  Array values -> Array <$> traverse normalizeJcsValue values
  Object values -> Object <$> traverse normalizeJcsValue values
  _ -> Right value

signDocument :: Identity -> SigningDomain -> Value -> IO SignedDocument
signDocument identity domain signedValue = do
  signature <- signDetached (identitySecretKey identity) (signatureTranscript domain signedValue)
  pure SignedDocument
    { signedDocumentValue = signedValue
    , signedDocumentSignature = encodeBase64Url (ed25519SignatureBytes signature)
    }

verifyDocument :: PublicIdentity -> SigningDomain -> SignedDocument -> IO Bool
verifyDocument publicIdentity domain SignedDocument {..} =
  case decodeBase64Url signedDocumentSignature >>= mkEd25519Signature of
    Left _ -> pure False
    Right signature -> verifyDetached
      (publicIdentityKey publicIdentity)
      (signatureTranscript domain signedDocumentValue)
      signature

signedDocumentId :: SignedDocument -> IO Text
signedDocumentId document = do
  digest <- encodeBase64Url <$> sha256
    ("gremlin/signed-document-id/sha256/v1\NUL" <> documentCanonicalJson document)
  pure ("sha256:" <> digest)

createDataEvent
  :: Identity
  -> Text
  -> EventVisibility
  -> [Text]
  -> Text
  -> Int
  -> Value
  -> IO SignedDocument
createDataEvent identity repository visibility parents trustHead epoch payload = do
  payloadValue <- case visibility of
    PublicEvent -> pure (object ["mode" .= ("public" :: Text), "value" .= payload])
    PrivateEvent key -> do
      nonce <- generateAeadNonce
      let nonceText = encodeBase64Url (aeadNonceBytes nonce)
          associated = eventAssociatedData repository parents trustHead
            (publicIdentityFingerprint (identityPublic identity)) epoch nonceText
      ciphertext <- aeadEncrypt key nonce (AssociatedData associated) (LBS.toStrict (Aeson.encode payload))
      pure (object
        [ "mode" .= ("xchacha20-poly1305-ietf" :: Text)
        , "nonce" .= nonceText
        , "ciphertext" .= encodeBase64Url ciphertext
        ])
  signDocument identity DomainDataEvent (object
    [ "format" .= (2 :: Int)
    , "repository" .= repository
    , "parents" .= parents
    , "trust" .= trustHead
    , "actor" .= publicIdentityFingerprint (identityPublic identity)
    , "epoch" .= epoch
    , "payload" .= payloadValue
    ])

openDataEvent
  :: VisibilityMode
  -> (Text -> Maybe PublicIdentity)
  -> (Int -> Maybe AeadKey)
  -> SignedDocument
  -> IO (Either String DataEvent)
openDataEvent expectedVisibility findActor findEpoch document@SignedDocument {signedDocumentValue = value} =
  case AesonTypes.parseEither parseHeader value of
    Left message -> pure (Left message)
    Right (repository, parents, trustHead, actor, epoch, payloadWire) -> case findActor actor of
      Nothing -> pure (Left ("unknown event actor: " <> Text.unpack actor))
      Just publicIdentity -> do
        verified <- verifyDocument publicIdentity DomainDataEvent document
        if not verified then pure (Left "invalid data-event signature") else do
          opened <- case (expectedVisibility, payloadWire) of
            (Public, Left plaintext) -> pure (Right plaintext)
            (Public, Right _) ->
              pure (Left "encrypted data event is not allowed in a public repository")
            (Private, Left _) ->
              pure (Left "plaintext data event is not allowed in a private repository")
            (Private, Right (nonceText, cipherText)) ->
              case (decodeBase64Url nonceText >>= mkAeadNonce, decodeBase64Url cipherText) of
                (Right nonce, Right ciphertext) -> case findEpoch epoch of
                  Nothing -> pure (Left ("missing epoch key: " <> show epoch))
                  Just key -> do
                    let associated = eventAssociatedData repository parents trustHead actor epoch nonceText
                    plaintext <- aeadDecrypt key nonce (AssociatedData associated) ciphertext
                    pure $ maybe (Left "event payload authentication failed") decodeJsonStrict plaintext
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
    rejectUnknownFields "data event"
      ["format", "repository", "parents", "trust", "actor", "epoch", "payload"] eventObject
    format <- eventObject .: "format"
    unless (format == (2 :: Int)) (fail "unsupported data-event format")
    (,,,,,) <$> eventObject .: "repository"
      <*> eventObject .: "parents"
      <*> eventObject .: "trust"
      <*> eventObject .: "actor"
      <*> eventObject .: "epoch"
      <*> (eventObject .: "payload" >>= withObject "event payload" (\payloadObject -> do
      mode <- payloadObject .: "mode"
      case (mode :: Text) of
        "public" -> do
          rejectUnknownFields "public event payload" ["mode", "value"] payloadObject
          Left <$> payloadObject .: "value"
        "xchacha20-poly1305-ietf" -> do
          rejectUnknownFields "encrypted event payload" ["mode", "nonce", "ciphertext"] payloadObject
          nonceText <- payloadObject .: "nonce"
          cipherText <- payloadObject .: "ciphertext"
          pure (Right (nonceText, cipherText))
        _ -> fail "unsupported data-event payload mode"))

eventAssociatedData :: Text -> [Text] -> Text -> Text -> Int -> Text -> BS.ByteString
eventAssociatedData repository parents trustHead actor epoch nonce = canonicalJson (object
  [ "format" .= (2 :: Int)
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
  go (Number value) = Builder.string8 (canonicalNumber value)
  go (Array values) = "[" <> comma (fmap go (toList values)) <> "]"
  go (Object values) = "{" <> comma
    [ go (String (Key.toText key)) <> ":" <> go item
    | (key, item) <- sortOn (TextEncoding.encodeUtf16BE . Key.toText . fst) (KeyMap.toList values)
    ] <> "}"
  comma [] = mempty
  comma (first : rest) = first <> foldMap ("," <>) rest
  toList = foldr (:) []

documentCanonicalJson :: SignedDocument -> BS.ByteString
documentCanonicalJson = canonicalJson . signedDocumentValue

signatureTranscript :: SigningDomain -> Value -> BS.ByteString
signatureTranscript domain value =
  "gremlin/signed-document/v1\NULrfc8785\NULed25519-v1\NUL"
    <> signingDomainBytes domain <> "\NUL" <> canonicalJson value

canonicalNumber :: Scientific -> String
canonicalNumber value
  | isNaN number || isInfinite number = error "non-finite JSON number"
  | otherwise = normalizePositiveExponent (BS8.unpack (DoubleConversion.toShortest number))
 where
  number = toRealFloat value :: Double
  normalizePositiveExponent rendered = case break (== 'e') rendered of
    (_, []) -> rendered
    (mantissa, _ : exponentValue) -> case exponentValue of
      sign : _ | sign `elem` ("+-" :: String) -> rendered
      _ -> mantissa <> "e+" <> exponentValue

-- Aeson intentionally accepts duplicate object keys.  Signed input must not:
-- different JSON implementations otherwise can verify one meaning and use
-- another.  This small structural pass decodes every key before comparing it.
rejectDuplicateObjectKeys :: BS.ByteString -> Either String ()
rejectDuplicateObjectKeys bytes = do
  end <- valueAt (spaceAt 0)
  unlessEither (spaceAt end == BS.length bytes) "trailing JSON input"
 where
  lengthBytes = BS.length bytes
  byteAt index = if index < lengthBytes then Just (BS.index bytes index) else Nothing
  spaceAt index = case byteAt index of
    Just byte | byte `elem` [9, 10, 13, 32] -> spaceAt (index + 1)
    _ -> index
  valueAt index = case byteAt index of
    Just 123 -> objectAt (index + 1) Set.empty
    Just 91 -> arrayAt (index + 1)
    Just 34 -> stringEnd index
    Just _ -> primitiveEnd index
    Nothing -> Left "unexpected end of JSON input"
  objectAt rawIndex seen = case byteAt (spaceAt rawIndex) of
    Just 125 -> Right (spaceAt rawIndex + 1)
    Just 34 -> do
      keyEnd <- stringEnd (spaceAt rawIndex)
      key <- Aeson.eitherDecodeStrict' (BS.take (keyEnd - spaceAt rawIndex)
        (BS.drop (spaceAt rawIndex) bytes))
      unlessEither (not (Set.member (key :: Text) seen)) ("duplicate JSON object key: " <> Text.unpack key)
      let colon = spaceAt keyEnd
      unlessEither (byteAt colon == Just 58) "expected ':' after JSON object key"
      next <- valueAt (spaceAt (colon + 1))
      case byteAt (spaceAt next) of
        Just 44 -> objectAt (spaceAt next + 1) (Set.insert key seen)
        Just 125 -> Right (spaceAt next + 1)
        _ -> Left "expected ',' or '}' in JSON object"
    _ -> Left "expected a JSON object key"
  arrayAt rawIndex = case byteAt (spaceAt rawIndex) of
    Just 93 -> Right (spaceAt rawIndex + 1)
    _ -> do
      next <- valueAt (spaceAt rawIndex)
      case byteAt (spaceAt next) of
        Just 44 -> arrayAt (spaceAt next + 1)
        Just 93 -> Right (spaceAt next + 1)
        _ -> Left "expected ',' or ']' in JSON array"
  stringEnd start = go (start + 1) False
   where
    go index escaped = case byteAt index of
      Nothing -> Left "unterminated JSON string"
      Just byte
        | escaped -> go (index + 1) False
        | byte == 92 -> go (index + 1) True
        | byte == 34 -> Right (index + 1)
        | byte < 32 -> Left "unescaped control character in JSON string"
        | otherwise -> go (index + 1) False
  primitiveEnd index = case byteAt index of
    Nothing -> Right index
    Just byte | byte `elem` [9, 10, 13, 32, 44, 93, 125] -> Right index
    _ -> primitiveEnd (index + 1)
  unlessEither True _ = Right ()
  unlessEither False message = Left message
