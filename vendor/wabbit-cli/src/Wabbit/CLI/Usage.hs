{-# LANGUAGE GADTs #-}

-- SPDX-License-Identifier: MIT
module Wabbit.CLI.Usage
  ( usageFrom
  , usageFor
  , usageForPath
  , commandUsage
  , renderUsage
  ) where

import Data.List (partition, sortOn)
import Data.Text (Text)
import qualified Data.Text as Text
import Wabbit.CLI.Types

-- | Derive the (zero or one) visible usage alternatives for an option algebra.
-- Hidden inputs and impossible parsers deliberately do not manufacture blank
-- usage entries.
usageFrom :: Opts m a -> [Usage]
usageFrom parser = stateUsages (usageState parser)

commandUsage :: Command m a -> [Usage]
commandUsage cmd = usageFor cmd []

usageFor :: Command m a -> [SomeOpts m] -> [Usage]
usageFor cmd inherited = stateUsages commandState
 where
  combined = foldl' (flip combineUsageProduct) (usageState (commandOptions cmd))
    [usageState value | SomeOpts value <- inherited]
  commandState = case combined of
    UsageHidden -> UsageVisible (UsageLiteral (commandName cmd))
    UsageImpossible -> UsageImpossible
    UsageVisible expression -> UsageVisible
      (sequenceExpr (UsageLiteral (commandName cmd)) expression)

-- | Derive usage at a fully resolved canonical command path. The final path
-- segment is supplied by the command itself; preceding segments are prepended
-- to each ordinary command usage alternative.
usageForPath :: [Text] -> Command m a -> [SomeOpts m] -> [Usage]
usageForPath path cmd inherited = fmap prependAncestors (usageFor cmd inherited)
 where
  canonicalPath = case path of
    [] -> [commandName cmd]
    segments -> init segments <> [commandName cmd]
  ancestors = init canonicalPath
  prependAncestors usage@(Usage expression) = case ancestors of
    [] -> usage
    _ -> Usage (sequenceExpr (UsageLiteral (Text.unwords ancestors)) expression)

renderUsage :: Usage -> Text
renderUsage = renderExpr . usageExpr

data UsageState
  = UsageHidden
  | UsageImpossible
  | UsageVisible UsageExpr
  deriving stock (Eq, Show)

stateUsages :: UsageState -> [Usage]
stateUsages state = case state of
  UsageHidden -> []
  UsageImpossible -> []
  UsageVisible UsageEmpty -> []
  UsageVisible expression -> [Usage expression]

usageState :: Opts m a -> UsageState
usageState parser = case parser of
  Pure _ -> UsageVisible UsageEmpty
  App f a -> combineUsageProduct (usageState f) (usageState a)
  Alt branches -> combineUsageAlternatives (fmap usageState branches)
  Defaulted _ value _ -> combineUsageAlternatives
    [usageState value, UsageVisible UsageEmpty]
  AtMostOneOf choices -> exclusiveUsageState True choices
  OneOf choices -> exclusiveUsageState False choices
  Single value -> optUsageState value
  Repeated value -> case usageState value of
    UsageHidden -> UsageHidden
    UsageImpossible -> UsageImpossible
    UsageVisible expression -> UsageVisible (UsageRepeated expression)
  Subcommand cmd -> commandUsageState cmd
  Validate value _ -> usageState value
  HelpFlag _ -> UsageHidden
  Global value -> usageState value
  Env {} -> UsageHidden

commandUsageState :: Command m a -> UsageState
commandUsageState cmd = case usageState (commandOptions cmd) of
  UsageHidden -> UsageVisible (UsageLiteral (commandName cmd))
  UsageImpossible -> UsageImpossible
  UsageVisible expression -> UsageVisible
    (sequenceExpr (UsageLiteral (commandName cmd)) expression)

optUsageState :: Opt m a -> UsageState
optUsageState value = case value of
  RegularOpt aliases metavar _ visibility _ _ -> visible visibility
    (renderAliases False (Just (metavar, False)) aliases)
  OptionalValueOpt aliases metavar _ visibility _ _ -> visible visibility
    (renderAliases False (Just (metavar, True)) aliases)
  FlagOpt aliases _ visibility _ -> visible visibility
    (renderAliases True Nothing aliases)
  ArgumentOpt metavar _ visibility _ -> visible visibility ("<" <> metavar <> ">")
 where
  visible Normal rendered = UsageVisible (UsageLiteral rendered)
  visible _ _ = UsageHidden

combineUsageProduct :: UsageState -> UsageState -> UsageState
combineUsageProduct left right = case (left, right) of
  (UsageImpossible, _) -> UsageImpossible
  (_, UsageImpossible) -> UsageImpossible
  (UsageHidden, UsageHidden) -> UsageHidden
  (UsageHidden, value) -> collapseVisible value
  (value, UsageHidden) -> collapseVisible value
  (UsageVisible a, UsageVisible b) -> UsageVisible (sequenceExpr a b)

combineUsageAlternatives :: [UsageState] -> UsageState
combineUsageAlternatives alternatives = case visible of
  [] | UsageHidden `elem` alternatives -> UsageHidden
     | otherwise -> UsageImpossible
  _ | null nonEmpty -> UsageVisible UsageEmpty
    | hasEmpty -> UsageVisible (UsageOptional (alternativeExpr nonEmpty))
    | otherwise -> UsageVisible (alternativeExpr nonEmpty)
 where
  visible = [expression | UsageVisible expression <- alternatives]
  (empty, nonEmpty) = partition (== UsageEmpty) visible
  hasEmpty = not (null empty)

exclusiveUsageState :: Bool -> [Opts m (Maybe a)] -> UsageState
exclusiveUsageState optional choices = case visible of
  [] | UsageHidden `elem` states -> UsageHidden
     | otherwise -> UsageImpossible
  _ | optional -> UsageVisible (UsageOptional (alternativeExpr visible))
    | otherwise -> UsageVisible (alternativeExpr visible)
 where
  states = fmap exclusiveChoiceUsageState choices
  visible = [expression | UsageVisible expression <- states]

exclusiveChoiceUsageState :: Opts m a -> UsageState
exclusiveChoiceUsageState parser = case parser of
  Validate value _ -> exclusiveChoiceUsageState value
  AtMostOneOf choices -> exclusiveUsageState True choices
  OneOf choices -> exclusiveUsageState False choices
  Alt branches -> case filter (not . isPure) branches of
    [branch] | length branches == 2 -> exclusiveChoiceUsageState branch
    _ -> usageState parser
  Defaulted _ value _ -> exclusiveChoiceUsageState value
  _ -> usageState parser
 where
  isPure (Pure _) = True
  isPure _ = False

collapseVisible :: UsageState -> UsageState
collapseVisible state = case state of
  UsageVisible UsageEmpty -> UsageHidden
  _ -> state

renderAliases :: Bool -> Maybe (Text, Bool) -> [OptAlias] -> Text
renderAliases preferShortFirst argument aliases = case parts of
  [] -> ""
  [part] -> part
  _ -> "(" <> Text.intercalate " | " parts <> ")"
 where
  displayAliases = case filter displayPreferred aliases of
    [] -> filter (not . aliasHidden) aliases
    preferred -> preferred
  ordered = if preferShortFirst
    then sortOn aliasOrder displayAliases
    else displayAliases
  parts = fmap renderAlias ordered
  displayPreferred alias = not (aliasHidden alias) && aliasDeprecated alias == Nothing
  aliasOrder alias = case aliasName alias of
    ShortName _ -> (0 :: Int)
    SingleDashName _ -> 1
    LongName _ -> 2
  renderAlias alias = showOptName (aliasName alias) <> case argument of
    Nothing -> ""
    Just (metavar, False) -> " <" <> metavar <> ">"
    Just (metavar, True) -> " [<" <> metavar <> ">]"

sequenceExpr :: UsageExpr -> UsageExpr -> UsageExpr
sequenceExpr left right = case (left, right) of
  (UsageEmpty, value) -> value
  (value, UsageEmpty) -> value
  (UsageSequence a, UsageSequence b) -> UsageSequence (a <> b)
  (UsageSequence a, value) -> UsageSequence (a <> [value])
  (value, UsageSequence b) -> UsageSequence (value : b)
  (a, b) -> UsageSequence [a, b]

alternativeExpr :: [UsageExpr] -> UsageExpr
alternativeExpr values = case values of
  [] -> UsageEmpty
  [value] -> value
  many
    | all isAlternative many -> UsageAlternative
        (concatMap unwrapAlternative many)
    | otherwise -> UsageAlternative many
 where
  isAlternative UsageAlternative {} = True
  isAlternative _ = False
  unwrapAlternative (UsageAlternative nested) = nested
  unwrapAlternative value = [value]

renderExpr :: UsageExpr -> Text
renderExpr expression = case expression of
  UsageEmpty -> ""
  UsageLiteral value -> value
  UsageSequence values -> Text.intercalate " "
    (filter (not . Text.null) (fmap renderExpr values))
  UsageAlternative values -> "(" <> Text.intercalate " | " (fmap renderExpr values) <> ")"
  UsageOptional value -> "[" <> renderExpr value <> "]"
  UsageRepeated value -> renderRepeated value
 where
  renderRepeated value = case value of
    UsageEmpty -> ""
    UsageLiteral {} -> renderExpr value <> "..."
    UsageAlternative {} -> renderExpr value <> "..."
    UsageOptional {} -> renderExpr value <> "..."
    UsageSequence {} -> "(" <> renderExpr value <> ")..."
    UsageRepeated {} -> "(" <> renderExpr value <> ")..."
