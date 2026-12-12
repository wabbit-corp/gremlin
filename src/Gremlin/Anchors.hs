module Gremlin.Anchors
  ( AnchorPredicate (..)
  , anchorPredicateText
  , parseAnchorPredicate
  , SourceAnchor (..)
  , AnchorCheckResult (..)
  , extractIssueAnchors
  , sourceAnchorToJson
  , issueAnchorsJson
  , stripAnchorLineSuffix
  , validateSourceReference
  , checkSourceAnchor
  , failingAnchorPaths
  ) where

import Control.Applicative ((<|>))
import Data.Aeson (Value, object, (.=))
import qualified Data.ByteString as BS
import Data.Char (isDigit)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEncoding
import Gremlin.PathSafety (validateRepoSourcePath)
import Gremlin.Repository (Repository)
import Gremlin.Types (ErrorCode (ErrValidation), throwGremlinError)
import System.Directory (doesFileExist)
import System.IO.Error (tryIOError)

data AnchorPredicate = AnchorAbsent
  deriving stock (Eq, Ord, Show)

anchorPredicateText :: AnchorPredicate -> Text
anchorPredicateText AnchorAbsent = "absent"

parseAnchorPredicate :: Text -> Maybe AnchorPredicate
parseAnchorPredicate "absent" = Just AnchorAbsent
parseAnchorPredicate _ = Nothing

data SourceAnchor = SourceAnchor
  { sourceAnchorPath :: !Text
  , sourceAnchorSnippet :: !Text
  , sourceAnchorPredicate :: !AnchorPredicate
  }
  deriving stock (Eq, Show)

-- | Result of evaluating a single source anchor against the working tree.
-- Fails closed via 'AnchorInvalid' so unsafe paths, symlink escapes, or
-- unreadable files can never masquerade as satisfied (@AnchorSatisfied@).
data AnchorCheckResult
  = AnchorSatisfied
  | AnchorStillPresent
  | AnchorInvalid !Text
  deriving stock (Eq, Show)

extractIssueAnchors :: Text -> [SourceAnchor]
extractIssueAnchors body =
  [ SourceAnchor path snippet AnchorAbsent
  | (path, snippet) <- if null paragraphPairs then wholeBodyPair else paragraphPairs
  ]
 where
  paragraphPairs =
    [ (path, snippet)
    | paragraph <- Text.splitOn "\n\n" body
    , Just path <- [markdownTarget paragraph]
    , Just snippet <- [passageSnippet paragraph]
    ]
  wholeBodyPair = case (markdownTarget body, passageSnippet body) of
    (Just path, Just snippet) -> [(path, snippet)]
    _ -> []
  markdownTarget paragraph = do
    let (_, afterOpen) = Text.breakOn "](" paragraph
    if Text.null afterOpen
      then Nothing
      else do
        let target = Text.takeWhile (/= ')') (Text.drop 2 afterOpen)
        if Text.null target || any (`Text.isPrefixOf` target) ["http://", "https://", "gremlin:/"]
          then Nothing
          else Just target
  passageSnippet paragraph = smartQuote <|> asciiQuote
   where
    smartQuote = between "Passage: “" "”" paragraph
    asciiQuote = between "Passage: \"" "\"" paragraph
  between begin end textValue =
    let (_, found) = Text.breakOn begin textValue
        remainder = Text.drop (Text.length begin) found
        (result, closing) = Text.breakOn end remainder
    in if Text.null found || Text.null result || Text.null closing
         then Nothing
         else Just result

sourceAnchorToJson :: SourceAnchor -> Value
sourceAnchorToJson SourceAnchor {..} = object
  [ "path" .= sourceAnchorPath
  , "snippet" .= sourceAnchorSnippet
  , "predicate" .= anchorPredicateText sourceAnchorPredicate
  ]

issueAnchorsJson :: Text -> [Value]
issueAnchorsJson = map sourceAnchorToJson . extractIssueAnchors

-- | Strip trailing @#fragment@ and @:line@ or @:start-end@ line suffixes from
-- a source-anchor reference.
stripAnchorLineSuffix :: Text -> Text
stripAnchorLineSuffix = stripLine . Text.takeWhile (/= '#')
 where
  stripLine value = case Text.breakOnEnd ":" value of
    (prefix, suffix)
      | not (Text.null prefix) && validLineSuffix suffix -> Text.dropEnd 1 prefix
    _ -> value
  validLineSuffix suffix = case Text.splitOn "-" suffix of
    [line] -> digits line
    [firstLine, lastLine] -> digits firstLine && digits lastLine
    _ -> False
  digits value = not (Text.null value) && Text.all isDigit value

validateSourceReference :: Repository -> Text -> IO ()
validateSourceReference repo reference = do
  let path = stripAnchorLineSuffix reference
  validateRepoSourcePath repo path >>= \case
    Right _ -> pure ()
    Left err -> throwGremlinError ErrValidation (err <> " (" <> reference <> ")")

checkSourceAnchor :: Repository -> Text -> Text -> IO AnchorCheckResult
checkSourceAnchor repo referencedPath snippet = do
  let path = stripAnchorLineSuffix referencedPath
  validateRepoSourcePath repo path >>= \case
    Left err -> pure (AnchorInvalid err)
    Right absolute -> do
      exists <- doesFileExist absolute
      if not exists
        then pure AnchorSatisfied
        else do
          readRes <- tryIOError (BS.readFile absolute)
          case readRes of
            Left _ -> pure (AnchorInvalid ("unable to read source anchor file: " <> referencedPath))
            Right bytes -> case TextEncoding.decodeUtf8' bytes of
              Left _ -> pure (AnchorInvalid ("source anchor file is not valid UTF-8: " <> referencedPath))
              Right content ->
                pure (if snippet `Text.isInfixOf` content then AnchorStillPresent else AnchorSatisfied)

-- | Evaluate a list of @(referencedPath, snippet)@ pairs for @absent@ anchors.
-- Fails closed by throwing 'GremlinError' on 'AnchorInvalid', and returns all
-- anchor references whose snippet is still present in the working tree.
failingAnchorPaths :: Repository -> [(Text, Text)] -> IO [Text]
failingAnchorPaths repo = fmap concat . traverse checkOne
 where
  checkOne (referencedPath, snippet) =
    checkSourceAnchor repo referencedPath snippet >>= \case
      AnchorSatisfied -> pure []
      AnchorStillPresent -> pure [referencedPath]
      AnchorInvalid err -> throwGremlinError ErrValidation err
