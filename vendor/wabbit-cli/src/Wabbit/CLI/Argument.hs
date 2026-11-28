{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- SPDX-License-Identifier: MIT
module Wabbit.CLI.Argument
  ( FileSystem (..)
  , realFileSystem
  , pureArgument
  , validatedArgument
  , mapArgument
  , choiceArgument
  , choiceArgumentIgnoreCase
  , enumArgument
  , intRangeArgument
  , stringArgument
  , nonEmptyStringArgument
  , byteArgument
  , shortArgument
  , intArgument
  , longArgument
  , floatArgument
  , doubleArgument
  , integerArgument
  , scientificArgument
  , booleanArgument
  , uriArgument
  , uuidArgument
  , pathArgument
  , filePathArgument
  , directoryPathArgument
  , existingFileArgument
  , existingDirectoryArgument
  , readableFileArgument
  , writableDirectoryArgument
  , creatableFileArgument
  ) where

import Control.Applicative ((<|>))
import Control.Exception (IOException, try)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Data.Char (isAlpha, isAlphaNum, isSpace, toLower)
import Data.Int (Int16, Int64, Int8)
import Data.List (find)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as Map
import Data.Scientific (Scientific)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified System.Directory as Directory
import System.FilePath (isValid, takeDirectory)
import Wabbit.CLI.Types

-- | Explicit filesystem capability used by validation arguments.  The parser
-- remains deterministic when supplied a snapshot/mock implementation, while
-- 'realFileSystem' is the ordinary IO interpreter.
data FileSystem m = FileSystem
  { fsExists :: FilePath -> m Bool
  , fsIsRegularFile :: FilePath -> m Bool
  , fsIsDirectory :: FilePath -> m Bool
  , fsIsReadable :: FilePath -> m Bool
  , fsIsWritable :: FilePath -> m Bool
  }

realFileSystem :: MonadIO m => FileSystem m
realFileSystem = FileSystem
  { fsExists = liftIO . Directory.doesPathExist
  , fsIsRegularFile = liftIO . Directory.doesFileExist
  , fsIsDirectory = liftIO . Directory.doesDirectoryExist
  , fsIsReadable = liftIO . readable
  , fsIsWritable = liftIO . writable
  }
 where
  readable path = do
    result <- try (Directory.getPermissions path)
    pure (either permissionFailure Directory.readable result)
  writable path = do
    result <- try (Directory.getPermissions path)
    pure (either permissionFailure Directory.writable result)
  permissionFailure :: IOException -> Bool
  permissionFailure _ = False

pureArgument :: Applicative m => Text -> (Text -> Maybe a) -> Argument m a
pureArgument expected parser = validatedArgument expected $ \input ->
  pure $ maybe (Failure (InvalidValue expected input :| [])) valid (parser input)

validatedArgument :: Text -> (Text -> m (ParseResult a)) -> Argument m a
validatedArgument expected parser = Argument expected expected Nothing parser

mapArgument :: Functor m => (a -> b) -> Argument m a -> Argument m b
mapArgument f argument = argument
  { argumentParse = fmap (fmap f) . argumentParse argument
  }

choiceArgument :: Applicative m => Text -> [(Text, a)] -> Argument m a
choiceArgument expected choices = Argument
  { argumentExpected = expected
  , argumentDefaultMetavar = expected
  , argumentCompletion = Just (CompleteStatic (fmap candidate choices))
  , argumentParse = \input -> pure $ case lookup input choices of
      Just value -> valid value
      Nothing -> Failure (InvalidValue expected input :| [])
  }
 where
  candidate (value, _) = CompletionCandidate value Nothing Nothing Map.empty

choiceArgumentIgnoreCase :: Applicative m => Text -> [(Text, a)] -> Either Text (Argument m a)
choiceArgumentIgnoreCase expected choices
  | Just duplicate <- duplicateFolded (fmap fst choices) = Left ("Case-insensitive choice values must be unique: " <> duplicate)
  | otherwise = Right Argument
      { argumentExpected = expected
      , argumentDefaultMetavar = expected
      , argumentCompletion = Just (CompleteStatic (fmap candidate choices))
      , argumentParse = \input -> pure $ case find ((== folded input) . folded . fst) choices of
          Just (_, value) -> valid value
          Nothing -> Failure (InvalidValue expected input :| [])
      }
 where
  folded = Text.map toLower
  candidate (value, _) = CompletionCandidate value Nothing Nothing (Map.singleton "match" (folded value))
  duplicateFolded [] = Nothing
  duplicateFolded (x : xs)
    | any ((== folded x) . folded) xs = Just x
    | otherwise = duplicateFolded xs

intRangeArgument :: Applicative m => Int -> Int -> Argument m Int
intRangeArgument lower upper = Argument
  { argumentExpected = expected
  , argumentDefaultMetavar = "int"
  , argumentCompletion = Nothing
  , argumentParse = \input -> pure $ case readText input of
      Just value | value >= lower && value <= upper -> valid value
      _ -> Failure (InvalidValue expected input :| [])
  }
 where
  expected = "int(" <> tshow lower <> ".." <> tshow upper <> ")"

stringArgument :: Applicative m => Argument m Text
stringArgument = Argument "string" "string" Nothing (pure . valid)

nonEmptyStringArgument :: Applicative m => Argument m Text
nonEmptyStringArgument = Argument "string" "string" Nothing $ \input -> pure $
  if Text.all isSpace input
    then Failure (ValidationFailed "Value must not be blank" :| [])
    else valid input

byteArgument :: Applicative m => Argument m Int8
byteArgument = boundedIntegerArgument "byte"

shortArgument :: Applicative m => Argument m Int16
shortArgument = boundedIntegerArgument "short"

intArgument :: Applicative m => Argument m Int
intArgument = pureArgument "int" $ \input -> do
  value <- readText input :: Maybe Integer
  if value >= -2_147_483_648 && value <= 2_147_483_647 then Just (fromInteger value) else Nothing

longArgument :: Applicative m => Argument m Int64
longArgument = boundedIntegerArgument "long"

floatArgument :: Applicative m => Argument m Float
floatArgument = pureArgument "float" (fmap realToFrac . readFloating)

doubleArgument :: Applicative m => Argument m Double
doubleArgument = pureArgument "double" readFloating

integerArgument :: Applicative m => Argument m Integer
integerArgument = pureArgument "bigInteger" readIntegerText

scientificArgument :: Applicative m => Argument m Scientific
scientificArgument = pureArgument "bigDecimal" readStrictNumber

booleanArgument :: Applicative m => Argument m Bool
booleanArgument = pureArgument "boolean" $ \input -> case Text.toLower input of
  "true" -> Just True
  "false" -> Just False
  _ -> Nothing

-- | Absolute URI parser matching the upstream boundary: a syntactically valid
-- scheme and a non-empty scheme-specific part.  The validated textual form is
-- preserved instead of committing callers to a particular URI package.
uriArgument :: Applicative m => Argument m Text
uriArgument = pureArgument "uri" $ \input -> do
  let (scheme, rest) = Text.breakOn ":" input
  if validScheme scheme && Text.length rest > 1 && validUriText input
    then Just input
    else Nothing
 where
  validScheme scheme = case Text.uncons scheme of
    Just (first, more) -> isAlpha first && Text.all (\c -> isAlphaNum c || c `elem` ("+-." :: String)) more
    Nothing -> False
  validUriText value = not (Text.any illegal value) && validPercent value && validBrackets value
  illegal char = isSpace char || char < ' ' || char `elem` ("<>\"{}|^`" :: String)
  validPercent value = case Text.breakOn "%" value of
    (_, suffix) | Text.null suffix -> True
    (_, suffix) -> case Text.unpack (Text.drop 1 suffix) of
      first : second : _ | isHex first && isHex second -> validPercent (Text.drop 3 suffix)
      _ -> False
  validBrackets value = go False (Text.unpack value)
   where
    go open [] = not open
    go False ('[' : chars) = go True chars
    go True (']' : chars) = go False chars
    go True ('[' : _) = False
    go False (']' : _) = False
    go open (_ : chars) = go open chars
  isHex char = char `elem` ("0123456789abcdefABCDEF" :: String)

uuidArgument :: Applicative m => Argument m Text
uuidArgument = pureArgument "uuid" $ \input ->
  let groups = Text.splitOn "-" input
      expectedLengths = [8, 4, 4, 4, 12]
  in if length groups == 5 && and (zipWith validGroup expectedLengths groups)
       then Just (Text.intercalate "-" (zipWith pad expectedLengths groups))
       else Nothing
 where
  isHex c = c `elem` ("0123456789abcdefABCDEF" :: String)
  validGroup width group = not (Text.null group) && Text.length group <= width && Text.all isHex group
  pad width = Text.toLower . Text.justifyRight width '0'

pathArgument :: Applicative m => Argument m FilePath
pathArgument = lexicalPath "path" CompleteFiles

filePathArgument :: Applicative m => Argument m FilePath
filePathArgument = lexicalPath "file path" CompleteFiles

directoryPathArgument :: Applicative m => Argument m FilePath
directoryPathArgument = lexicalPath "directory path" CompleteDirectories

existingFileArgument :: Monad m => FileSystem m -> Argument m FilePath
existingFileArgument fs = checkedPath "file" CompleteFiles (fsIsRegularFile fs)

existingDirectoryArgument :: Monad m => FileSystem m -> Argument m FilePath
existingDirectoryArgument fs = checkedPath "directory" CompleteDirectories (fsIsDirectory fs)

readableFileArgument :: Monad m => FileSystem m -> Argument m FilePath
readableFileArgument fs = checkedPath "readable file" CompleteFiles $ \path ->
  fsIsRegularFile fs path >>= \regular -> if regular then fsIsReadable fs path else pure False

writableDirectoryArgument :: Monad m => FileSystem m -> Argument m FilePath
writableDirectoryArgument fs = checkedPath "writable directory" CompleteDirectories $ \path ->
  fsIsDirectory fs path >>= \directory -> if directory then fsIsWritable fs path else pure False

creatableFileArgument :: Monad m => FileSystem m -> Argument m FilePath
creatableFileArgument fs = checkedPath "creatable file" CompleteFiles $ \path -> do
  exists <- fsExists fs path
  if exists
    then fsIsRegularFile fs path >>= \regular -> if regular then fsIsWritable fs path else pure False
    else let parent = case takeDirectory path of "" -> "."; value -> value
         in fsIsDirectory fs parent >>= \directory -> if directory then fsIsWritable fs parent else pure False

boundedIntegerArgument :: forall m a. (Applicative m, Integral a, Bounded a) => Text -> Argument m a
boundedIntegerArgument expected = pureArgument expected $ \input -> do
  value <- readIntegerText input
  if value >= toInteger (minBound :: a) && value <= toInteger (maxBound :: a)
    then Just (fromInteger value)
    else Nothing

readIntegerText :: Text -> Maybe Integer
readIntegerText input
  | Text.strip input /= input = Nothing
  | otherwise = case Text.uncons input of
      Just ('+', digits) -> decimal digits
      Just ('-', digits) -> negate <$> decimal digits
      _ -> decimal input
 where
  decimal digits
    | Text.null digits || not (Text.all (\char -> char >= '0' && char <= '9') digits) = Nothing
    | otherwise = Just (Text.foldl'
        (\value char -> value * 10 + toInteger (fromEnum char - fromEnum '0')) 0 digits)

readStrictNumber :: Read a => Text -> Maybe a
readStrictNumber input
  | Text.strip input /= input = Nothing
  | Just ('+', rest) <- Text.uncons input = readText rest
  | otherwise = readText input

readFloating :: Text -> Maybe Double
readFloating input = case withoutSuffix of
  "NaN" -> Just (0 / 0)
  "Infinity" -> Just (1 / 0)
  "+Infinity" -> Just (1 / 0)
  "-Infinity" -> Just (-1 / 0)
  value
    | Just parsed <- readHexFloating value -> Just parsed
    | Just ('+', rest) <- Text.uncons value -> readText rest
    | otherwise -> readText value
 where
  stripped = Text.strip input
  withoutSuffix = case Text.unsnoc stripped of
    Just (body, suffix) | suffix `elem` ("fFdD" :: String) -> body
    _ -> stripped

readHexFloating :: Text -> Maybe Double
readHexFloating input = do
  let (sign, unsigned) = case Text.uncons input of
        Just ('-', rest) -> (-1 :: Int, rest)
        Just ('+', rest) -> (1, rest)
        _ -> (1, input)
  body <- Text.stripPrefix "0x" unsigned <|> Text.stripPrefix "0X" unsigned
  let (mantissaText, exponentWithP) = Text.break (\char -> char == 'p' || char == 'P') body
  exponentText <- Text.stripPrefix "p" exponentWithP <|> Text.stripPrefix "P" exponentWithP
  exponentValue <- fromInteger <$> readIntegerText exponentText
  mantissa <- hexMantissa mantissaText
  pure (fromIntegral sign * mantissa * (2 ** fromIntegral (exponentValue :: Int)))
 where
  hexMantissa :: Text -> Maybe Double
  hexMantissa value = case Text.splitOn "." value of
    [whole] -> fromInteger <$> hexInteger whole
    [whole, fraction] -> do
      wholeValue <- if Text.null whole then Just 0 else hexInteger whole
      fractionValue <- if Text.null fraction then Just 0 else hexInteger fraction
      if Text.null whole && Text.null fraction then Nothing else
        Just (fromInteger wholeValue + fromInteger fractionValue / ((16 :: Double) ^ Text.length fraction))
    _ -> Nothing
  hexInteger digits
    | Text.null digits = Nothing
    | otherwise = Text.foldl' step (Just 0) digits
  step Nothing _ = Nothing
  step (Just value) char = (value * 16 +) <$> hexValue char
  hexValue char
    | char >= '0' && char <= '9' = Just (toInteger (fromEnum char - fromEnum '0'))
    | lower >= 'a' && lower <= 'f' = Just (toInteger (10 + fromEnum lower - fromEnum 'a'))
    | otherwise = Nothing
   where lower = toLower char

readText :: Read a => Text -> Maybe a
readText input
  | Text.strip input /= input = Nothing
  | otherwise = case reads (Text.unpack input) of
  [(value, "")] -> Just value
  _ -> Nothing

enumArgument
  :: (Applicative m, Bounded a, Enum a)
  => Text -> (a -> Text) -> Bool -> Either Text (Argument m a)
enumArgument expected render ignoreCase =
  let values = [minBound .. maxBound]
      choices = fmap (\value -> (if ignoreCase then Text.toLower (render value) else render value, value)) values
  in if ignoreCase then choiceArgumentIgnoreCase expected choices else Right (choiceArgument expected choices)

lexicalPath :: Applicative m => Text -> CompletionSpec m -> Argument m FilePath
lexicalPath expected completion = Argument expected expected (Just completion) $ \input ->
  pure $ if not (Text.null input || isValid (Text.unpack input))
    then Failure (InvalidValue expected input :| [])
    else valid (Text.unpack input)

checkedPath :: Monad m => Text -> CompletionSpec m -> (FilePath -> m Bool) -> Argument m FilePath
checkedPath expected completion predicate = Argument expected expected (Just completion) $ \input ->
  if not (Text.null input || isValid (Text.unpack input))
    then pure (Failure (InvalidValue expected input :| []))
    else do
      accepted <- predicate (Text.unpack input)
      pure $ if accepted then valid (Text.unpack input) else Failure (InvalidValue expected input :| [])

tshow :: Show a => a -> Text
tshow = Text.pack . show
