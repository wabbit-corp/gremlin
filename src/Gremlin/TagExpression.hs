module Gremlin.TagExpression
  ( TagExpression (..)
  , TagFilter (..)
  , TagParseError (..)
  , renderTagParseError
  , parseTagExpression
  , combinedTagExpression
  , matchesTagExpression
  ) where

import Data.Char (isSpace, toLower)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text

data TagExpression
  = TagName !Text
  | TagAnd !TagExpression !TagExpression
  | TagOr !TagExpression !TagExpression
  deriving stock (Eq, Show)

data TagFilter = TagFilter ![Text] !(Maybe TagExpression)
  deriving stock (Eq, Show)

data TagParseError
  = EmptyTagExpression
  | EmptyQuotedTagName
  | UnterminatedQuotedTagName
  | MissingClosingParen
  | ExpectedTagOrOpenParen
  | UnexpectedToken !Text !Text
  deriving stock (Eq, Show)

renderTagParseError :: TagParseError -> Text
renderTagParseError = \case
  EmptyTagExpression -> "the expression must contain a tag"
  EmptyQuotedTagName -> "quoted tag names must not be empty"
  UnterminatedQuotedTagName -> "unterminated quoted tag name"
  MissingClosingParen -> "missing closing parenthesis"
  ExpectedTagOrOpenParen -> "expected a tag name or parenthesized expression"
  UnexpectedToken actual expected -> "unexpected " <> actual <> "; expected " <> expected

data Token = Name !Text | And | Or | Open | Close
  deriving stock (Eq, Show)

parseTagExpression :: Text -> Either TagParseError TagExpression
parseTagExpression input = do
  tokens <- tokenize (Text.unpack (Text.strip input))
  case tokens of
    [] -> Left EmptyTagExpression
    _ -> do
      (expression, remaining) <- parseOr tokens
      case remaining of
        [] -> Right expression
        token : _ -> Left (UnexpectedToken (describe token) "AND, OR, or the end of the expression")

combinedTagExpression :: TagFilter -> Maybe TagExpression
combinedTagExpression (TagFilter required expression) = foldr add expression normalized
 where
  normalized = unique (filter (not . Text.null) (map normalizeTag required))
  add tag Nothing = Just (TagName tag)
  add tag (Just rest) = Just (TagAnd (TagName tag) rest)
  unique [] = []
  unique (value : rest) = value : unique (filter (/= value) rest)

matchesTagExpression :: Set.Set Text -> TagExpression -> Bool
matchesTagExpression tags = go
 where
  normalized = Set.map normalizeTag tags
  go (TagName name) = Set.member (normalizeTag name) normalized
  go (TagAnd left right) = go left && go right
  go (TagOr left right) = go left || go right

normalizeTag :: Text -> Text
normalizeTag = Text.toLower . Text.strip

tokenize :: String -> Either TagParseError [Token]
tokenize = go
 where
  go [] = Right []
  go (character : rest)
    | isSpace character = go rest
    | character == '(' = (Open :) <$> go rest
    | character == ')' = (Close :) <$> go rest
    | character == '\'' || character == '"' = do
        (value, remaining) <- quoted character [] rest
        if null value
          then Left EmptyQuotedTagName
          else (Name (normalizeTag (Text.pack value)) :) <$> go remaining
    | otherwise = do
        let (value, remaining) = span (\item -> not (isSpace item) && item `notElem` ['(', ')']) (character : rest)
            lowered = map toLower value
            token = case lowered of
              "and" -> And
              "or" -> Or
              _ -> Name (normalizeTag (Text.pack value))
        (token :) <$> go remaining

  quoted _ _ [] = Left UnterminatedQuotedTagName
  quoted quote accumulated ('\\' : escaped : rest) = quoted quote (escaped : accumulated) rest
  quoted quote accumulated (character : rest)
    | character == quote = Right (reverse accumulated, rest)
    | otherwise = quoted quote (character : accumulated) rest

parseOr :: [Token] -> Either TagParseError (TagExpression, [Token])
parseOr tokens = do
  (first, remaining) <- parseAnd tokens
  continue first remaining
 where
  continue left (Or : rest) = do
    (right, remaining) <- parseAnd rest
    continue (TagOr left right) remaining
  continue left rest = Right (left, rest)

parseAnd :: [Token] -> Either TagParseError (TagExpression, [Token])
parseAnd tokens = do
  (first, remaining) <- parseTerm tokens
  continue first remaining
 where
  continue left (And : rest) = do
    (right, remaining) <- parseTerm rest
    continue (TagAnd left right) remaining
  continue left rest = Right (left, rest)

parseTerm :: [Token] -> Either TagParseError (TagExpression, [Token])
parseTerm (Name name : rest) = Right (TagName name, rest)
parseTerm (Open : rest) = do
  (expression, remaining) <- parseOr rest
  case remaining of
    Close : suffix -> Right (expression, suffix)
    _ -> Left MissingClosingParen
parseTerm [] = Left ExpectedTagOrOpenParen
parseTerm (token : _) = Left (UnexpectedToken (describe token) "a tag name or opening parenthesis")

describe :: Token -> Text
describe (Name name) = "tag " <> name
describe And = "AND"
describe Or = "OR"
describe Open = "opening parenthesis"
describe Close = "closing parenthesis"
