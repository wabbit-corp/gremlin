module Gremlin.JCS
  ( canonicalJson
  , canonicalNumber
  , decodeJsonStrict
  , normalizeJcsValue
  , rejectDuplicateObjectKeys
  , rejectUnknownFields
  ) where

import Control.Monad (unless)
import Data.Aeson (FromJSON, Object, Value (..))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.Aeson.Types as AesonTypes
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as Builder
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Double.Conversion.ByteString as DoubleConversion
import Data.List (sortOn)
import Data.Scientific (Scientific, fromFloatDigits, toRealFloat)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEncoding

-- | Strictly decode JSON bytes according to RFC 8785: rejects duplicate object
-- keys, trailing bytes, non-finite IEEE-754 numbers, and normalizes numeric
-- literals to IEEE-754 binary64 before decoding into @a@.
decodeJsonStrict :: FromJSON a => BS.ByteString -> Either String a
decodeJsonStrict bytes = do
  rejectDuplicateObjectKeys bytes
  value <- Aeson.eitherDecodeStrict' bytes
  normalized <- normalizeJcsValue value
  case Aeson.fromJSON normalized of
    Aeson.Error message -> Left message
    Aeson.Success result -> Right result

-- | Fail an Aeson 'AesonTypes.Parser' if an object contains any key outside the
-- given allowlist.
rejectUnknownFields :: String -> [Text] -> Object -> AesonTypes.Parser ()
rejectUnknownFields label allowed value = do
  let unknown = filter (`notElem` allowed) (map Key.toText (KeyMap.keys value))
  unless (null unknown) $ fail
    (label <> " contains unknown fields: " <> Text.unpack (Text.intercalate ", " unknown))

-- | RFC 8785 interprets every JSON number as an IEEE-754 binary64 value. Aeson
-- otherwise retains the exact decimal 'Scientific' value, which would let two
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

-- | Serialize a JSON 'Value' into canonical RFC 8785 (JCS) UTF-8 bytes with
-- UTF-16BE key sorting and ES6/IEEE-754 shortest numeric rendering.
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

-- | Format a finite JSON number per RFC 8785 §3.2.2.3.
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

-- | Pre-parse structural scan rejecting duplicate object keys, trailing input,
-- and unescaped control characters inside strings.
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
