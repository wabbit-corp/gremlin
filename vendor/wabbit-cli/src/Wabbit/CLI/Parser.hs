{-# LANGUAGE GADTs #-}

-- SPDX-License-Identifier: MIT
module Wabbit.CLI.Parser
  ( parseOpts
  , parseCommand
  , commandPathForArgs
  ) where

import Data.List (findIndex, minimumBy)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as Map
import Data.Ord (comparing)
import Data.Text (Text)
import qualified Data.Text as Text
import Wabbit.CLI.Opts (commandDisplayNames, commandParseNames, immediateSubcommands, validateCommand)
import Wabbit.CLI.Types

data InputWord
  = InputNamed OptName (Maybe Text) [ParseIssue]
  | InputPositional Text
  deriving stock (Eq, Show)

data MatchContext = MatchedOption Text | MatchedArgument Text | MatchedEnvironment Text
  deriving stock (Eq, Show)

data ParseState = ParseState
  { stateWords :: [InputWord]
  , stateEnvironment :: Map.Map Text Text
  , stateCommandPath :: [Text]
  , stateLimitNamedToPrefix :: Bool
  , stateAllowDuplicates :: Bool
  , stateLastMatch :: Maybe MatchContext
  , stateKnownOptions :: [KnownOption]
  , stateGlobalOptions :: [KnownOption]
  }
  deriving stock (Eq, Show)

data Step a
  = StepSuccess a ParseState [ParseIssue] Bool
  | StepNoMatch [ParseIssue] Bool
  | StepError (NonEmpty ParseIssue)

data KnownOption = KnownOption [OptAlias] CompletionArity (Maybe Deprecation)
  deriving stock (Eq, Show)

parseOpts :: Monad m => ParseConfig m -> Opts m a -> [Text] -> m (ParseResult a)
parseOpts config parser args = case tokenizeOpts parser args of
  Left issues -> pure (Failure issues)
  Right input -> do
    step <- interpret parser (initialState config [] input (knownOptions parser) (knownGlobals parser))
    pure (finalize step)

parseCommand :: Monad m => ParseConfig m -> Command m a -> [Text] -> m (ParseResult a)
parseCommand config cmd args = case validateCommand cmd of
  first : rest -> pure (Failure (first :| rest))
  [] -> case tokenizeCommand cmd args of
    Left issues -> pure (Failure issues)
    Right input -> do
      step <- interpretCommand cmd (initialState config [] input
        (knownOptions (commandOptions cmd)) (knownGlobals (commandOptions cmd)))
      pure (finalize step)

initialState :: ParseConfig m -> [Text] -> [InputWord] -> [KnownOption] -> [KnownOption] -> ParseState
initialState config path input known globals = ParseState
  { stateWords = input
  , stateEnvironment = parseEnvironment config
  , stateCommandPath = path
  , stateLimitNamedToPrefix = False
  , stateAllowDuplicates = False
  , stateLastMatch = Nothing
  , stateKnownOptions = known
  , stateGlobalOptions = globals
  }

interpretCommand :: Monad m => Command m a -> ParseState -> m (Step a)
interpretCommand cmd state = interpret (commandOptions cmd) state

takeActivePrefix :: [InputWord] -> [InputWord]
takeActivePrefix = takeWhile isNamed

interpret :: Monad m => Opts m a -> ParseState -> m (Step a)
interpret parser originalState = case parser of
  Pure value -> pure (StepSuccess value state [] False)
  App function value -> interpretApp function value state
  Alt branches -> interpretAlt branches state
  Defaulted _ value fallback -> do
    result <- interpret value state
    pure $ case result of
      StepNoMatch _ False -> StepSuccess fallback state [] False
      other -> other
  AtMostOneOf choices -> interpretExclusive False choices state
  OneOf choices -> interpretOneOf choices state
  Single value -> interpretOpt value state
  Repeated value -> interpretRepeated value state
  Subcommand cmd -> interpretSubcommand cmd state
  Validate value validator -> do
    parsed <- interpret value state
    case parsed of
      StepSuccess result next issues committed -> do
        checked <- validator result
        pure $ case checked of
          Failure failures -> StepError (prepend issues (fmap (contextualize value next) failures))
          Success checkedValue moreIssues -> StepSuccess checkedValue next
            (issues <> fmap (contextualize value next) moreIssues) committed
      StepNoMatch issues committed -> pure (StepNoMatch issues committed)
      StepError issues -> pure (StepError issues)
  HelpFlag value -> do
    result <- interpret value state
    pure $ case result of
      StepSuccess _ _ _ _ -> StepError (HelpRequested (stateCommandPath state) :| [])
      StepNoMatch _ _ -> StepNoMatch [] False
      StepError issues -> StepError issues
  Global value -> interpret value state { stateLimitNamedToPrefix = False }
  Env name _ _ -> case Map.lookup name (stateEnvironment state) of
    Nothing -> pure (StepNoMatch [MissingEnvironment name] False)
    Just value -> pure (StepSuccess value state { stateLastMatch = Just (MatchedEnvironment name) } [] True)
 where
  state = if containsSubcommand parser
    then originalState { stateLimitNamedToPrefix = True }
    else originalState

interpretApp :: Monad m => Opts m (a -> b) -> Opts m a -> ParseState -> m (Step b)
interpretApp function value state = do
  left <- interpret function state
  case left of
    StepError issues -> pure (StepError issues)
    StepNoMatch issues committed -> pure (StepNoMatch issues committed)
    StepSuccess f next leftIssues leftCommitted -> do
      right <- interpret value next
      pure $ case right of
        StepError issues -> StepError issues
        StepNoMatch issues committed -> StepNoMatch (leftIssues <> issues) (leftCommitted || committed)
        StepSuccess a final rightIssues rightCommitted ->
          StepSuccess (f a) final (leftIssues <> rightIssues) (leftCommitted || rightCommitted)

interpretAlt :: Monad m => [Opts m a] -> ParseState -> m (Step a)
interpretAlt branches state = go [] branches
 where
  go issues [] = pure (StepNoMatch (aggregateAlternativeIssues branches issues) False)
  go issues (branch : rest) = do
    result <- interpret branch state
    case result of
      StepSuccess {} -> pure result
      StepError {} -> pure result
      StepNoMatch more True -> pure (StepNoMatch more True)
      StepNoMatch more False -> go (issues <> more) rest

aggregateAlternativeIssues :: [Opts m a] -> [ParseIssue] -> [ParseIssue]
aggregateAlternativeIssues alternatives issues
  | all isSubcommand alternatives
  , actuals <- foldl addMaybe [] [actual | UnknownSubcommand actual _ _ _ <- issues]
  , paths <- foldl addPath [] [path | UnknownSubcommand _ _ _ path <- issues]
  , length actuals <= 1
  , length paths <= 1
  , all isUnknownSubcommand issues =
      let actual = case actuals of value : _ -> value; [] -> Nothing
          path = case paths of value : _ -> value; [] -> []
          expected = foldl addText [] (concatMap displayNames alternatives)
      in [UnknownSubcommand actual expected (actual >>= (`nearest` expected)) path]
  | otherwise = issues
 where
  isSubcommand Subcommand {} = True
  isSubcommand _ = False
  isUnknownSubcommand UnknownSubcommand {} = True
  isUnknownSubcommand _ = False
  displayNames (Subcommand cmd) = commandDisplayNames cmd
  displayNames _ = []
  addMaybe values value | value `elem` values = values
                        | otherwise = values <> [value]
  addPath values value | value `elem` values = values
                       | otherwise = values <> [value]
  addText values value | value `elem` values = values
                       | otherwise = values <> [value]

interpretExclusive :: Monad m => Bool -> [Opts m (Maybe a)] -> ParseState -> m (Step (Maybe a))
interpretExclusive required choices state = do
  resultsOrError <- interpretChoices [] [] choices
  case resultsOrError of
    Left issue -> pure (StepError issue)
    Right (results, committedIssues)
      | not (null committedIssues) -> pure (StepError (nonEmptyOr NoMatchingInput committedIssues))
      | otherwise -> case [result | result@(StepSuccess (Just _) _ _ _) <- results] of
        [] | required -> pure (StepError (MissingExclusiveInput (fmap exclusiveLabel choices) :| []))
           | otherwise -> pure (StepSuccess Nothing state [] False)
        [StepSuccess selected next issues committed] -> pure (StepSuccess selected next issues committed)
        _selected -> pure (StepError (MutuallyExclusiveInputs
          [exclusiveLabel choice | (choice, StepSuccess (Just _) _ _ _) <- zip choices results] :| []))
 where
  interpretChoices results committedIssues [] = pure (Right (reverse results, committedIssues))
  interpretChoices results committedIssues (choice : rest) = do
    result <- interpret choice state
    case result of
      StepError issues -> pure (Left issues)
      StepNoMatch issues True -> interpretChoices (result : results) (committedIssues <> issues) rest
      _ -> interpretChoices (result : results) committedIssues rest

interpretOneOf :: Monad m => [Opts m (Maybe a)] -> ParseState -> m (Step a)
interpretOneOf choices state = do
  result <- interpretExclusive True choices state
  pure $ case result of
    StepSuccess (Just value) next issues committed -> StepSuccess value next issues committed
    StepSuccess Nothing _ _ _ -> StepError (MissingExclusiveInput (fmap exclusiveLabel choices) :| [])
    StepNoMatch issues committed -> StepNoMatch issues committed
    StepError issues -> StepError issues

interpretRepeated :: Monad m => Opts m a -> ParseState -> m (Step [a])
interpretRepeated parser initial = go [] [] initial False
 where
  flags = repeatedFlagBranches parser
  go values issues state committed = do
    let item = maybe parser (nextRepeatedFlag state parser) flags
    next <- interpret item state { stateAllowDuplicates = True }
    case next of
      StepError failures -> pure (StepError (prepend issues failures))
      StepNoMatch failures True -> pure (StepError (nonEmptyOr NoMatchingInput (issues <> failures)))
      StepNoMatch _ False -> pure (StepSuccess (reverse values) state issues committed)
      StepSuccess value newState newIssues newCommitted
        | stateWords newState == stateWords state ->
            pure (StepError (ValidationFailed "Repeated parser must consume input" :| []))
        | otherwise -> go (value : values) (issues <> newIssues) newState (committed || newCommitted)

-- | A repeated choice between independent flags consumes them in argv
-- order, so each occurrence can override the preceding one.
repeatedFlagBranches :: Opts m a -> Maybe [(Opts m a, [OptAlias])]
repeatedFlagBranches (Alt branches) =
  traverse (\branch -> (,) branch <$> flagAliases branch) branches
repeatedFlagBranches _ = Nothing

flagAliases :: Opts m a -> Maybe [OptAlias]
flagAliases (App (Pure _) value) = flagAliases value
flagAliases (Single (FlagOpt aliases _ _ _)) = Just aliases
flagAliases _ = Nothing

nextRepeatedFlag :: ParseState -> Opts m a -> [(Opts m a, [OptAlias])] -> Opts m a
nextRepeatedFlag state fallback branches =
  case [ (occurrenceIndex match, branch)
       | (branch, aliases) <- branches
       , Just match <- [findOccurrence CompletionFlag aliases state]
       ] of
    [] -> fallback
    matching -> snd (minimumBy (comparing fst) matching)

interpretSubcommand :: Monad m => Command m a -> ParseState -> m (Step a)
interpretSubcommand cmd state = case firstPositional (stateWords state) of
  Nothing -> pure (StepNoMatch
    [UnknownSubcommand Nothing (commandDisplayNames cmd) Nothing (stateCommandPath state)] False)
  Just (index, actual)
    | actual `elem` commandParseNames cmd -> do
        let aliasIssue = deprecatedCommandAlias actual cmd
            prefix = take index (stateWords state)
            next = state
              { stateWords = drop (index + 1) (stateWords state)
              , stateCommandPath = stateCommandPath state <> [commandName cmd]
              , stateLimitNamedToPrefix = False
              , stateKnownOptions = mergeKnown (stateGlobalOptions state) (knownOptions (commandOptions cmd))
              , stateGlobalOptions = mergeKnown (stateGlobalOptions state) (knownGlobals (commandOptions cmd))
              }
        parsed <- interpretCommand cmd next
        pure (restorePrefix prefix state aliasIssue parsed)
    | otherwise -> pure (StepNoMatch
        [UnknownSubcommand (Just actual) (commandDisplayNames cmd) Nothing (stateCommandPath state)] False)

interpretOpt :: Monad m => Opt m a -> ParseState -> m (Step a)
interpretOpt value state = case value of
  ArgumentOpt metavar _ _ _ -> pure $ case firstPositional (stateWords state) of
    Nothing -> StepNoMatch [MissingArgument metavar] False
    Just (index, raw) -> StepSuccess raw
      state { stateWords = removeAt index (stateWords state), stateLastMatch = Just (MatchedArgument metavar) }
      [] True
  FlagOpt aliases _ _ deprecation -> pure $ parseFlag aliases deprecation state
  RegularOpt aliases _ _ _ _ deprecation -> pure $ parseRegular aliases deprecation state
  OptionalValueOpt aliases _ _ _ _ deprecation -> pure $ parseOptional aliases deprecation state

parseFlag :: [OptAlias] -> Maybe Deprecation -> ParseState -> Step ()
parseFlag aliases deprecation state = case findOccurrence CompletionFlag aliases state of
  Nothing -> StepNoMatch [MissingOption (canonical aliases)] False
  Just occurrence
    | Just duplicate <- duplicateToken CompletionFlag aliases occurrence state
    , not (stateAllowDuplicates state) -> StepError (DuplicateOption duplicate :| [])
    | otherwise -> StepSuccess () (consumeOccurrence occurrence state)
        (deprecationIssues aliases deprecation occurrence) True

parseRegular :: [OptAlias] -> Maybe Deprecation -> ParseState -> Step Text
parseRegular aliases deprecation state = case findOccurrence CompletionRequired aliases state of
  Nothing -> StepNoMatch [MissingOption (canonical aliases)] False
  Just occurrence
    | Just duplicate <- duplicateToken CompletionRequired aliases occurrence state
    , not (stateAllowDuplicates state) -> StepError (DuplicateOption duplicate :| [])
    | Just attached <- occurrenceAttached occurrence -> success attached (consumeOccurrence occurrence state)
    | otherwise -> StepError (MissingOptionValue (occurrenceToken occurrence) :| [])
   where
    success value next = StepSuccess value next { stateLastMatch = Just (MatchedOption (occurrenceToken occurrence)) }
      (deprecationIssues aliases deprecation occurrence) True

parseOptional :: [OptAlias] -> Maybe Deprecation -> ParseState -> Step (OptionalArg Text)
parseOptional aliases deprecation state = case findOccurrence CompletionOptional aliases state of
  Nothing -> StepNoMatch [MissingOption (canonical aliases)] False
  Just occurrence
    | Just duplicate <- duplicateToken CompletionOptional aliases occurrence state
    , not (stateAllowDuplicates state) -> StepError (DuplicateOption duplicate :| [])
    | otherwise ->
        let rawValue = case occurrenceAttached occurrence of
              Just attached -> Present attached
              Nothing -> PresentNoArg
            consumed = consumeOccurrence occurrence state
            next = consumed { stateLastMatch = Just (MatchedOption (occurrenceToken occurrence)) }
        in StepSuccess rawValue next (deprecationIssues aliases deprecation occurrence) True

data Occurrence = Occurrence
  { occurrenceIndex :: Int
  , occurrenceToken :: Text
  , occurrenceAttached :: Maybe Text
  , occurrenceIssues :: [ParseIssue]
  }

findOccurrence :: CompletionArity -> [OptAlias] -> ParseState -> Maybe Occurrence
findOccurrence _ aliases state = firstJust $ zipWith match [0 ..] searchable
 where
  searchable = if stateLimitNamedToPrefix state then takeActivePrefix (stateWords state) else stateWords state
  match index word = case word of
    InputPositional _ -> Nothing
    InputNamed name value issues -> case [alias | alias <- aliases, aliasName alias == name] of
      _alias : _ -> Just (Occurrence index (showOptName name) value issues)
      [] -> Nothing

consumeOccurrence :: Occurrence -> ParseState -> ParseState
consumeOccurrence occurrence state = state
  { stateWords = removeAt (occurrenceIndex occurrence) (stateWords state) }

duplicateToken :: CompletionArity -> [OptAlias] -> Occurrence -> ParseState -> Maybe Text
duplicateToken arity aliases occurrence state = occurrenceToken
  <$> findOccurrence arity aliases (consumeOccurrence occurrence state)

deprecationIssues :: [OptAlias] -> Maybe Deprecation -> Occurrence -> [ParseIssue]
deprecationIssues _ _ = occurrenceIssues

deprecatedCommandAlias :: Text -> Command m a -> [ParseIssue]
deprecatedCommandAlias actual cmd = case [value | value <- commandAliases cmd, commandAliasName value == actual] of
  value : _ -> case commandAliasDeprecated value of
    Just deprecation -> [DeprecatedSubcommandAlias actual
      (Just (maybe (commandName cmd) id (deprecationReplacement deprecation))) (deprecationMessage deprecation)]
    Nothing -> []
  [] -> []

finalize :: Step a -> ParseResult a
finalize result = case result of
  StepError issues -> Failure issues
  StepNoMatch issues _ -> Failure (nonEmptyOr NoMatchingInput issues)
  StepSuccess value state issues _ -> case stateWords state of
    [] -> Success value issues
    leftovers -> Failure (nonEmptyOr NoMatchingInput (issues <> concatMap remainingIssues leftovers))

remainingIssues :: InputWord -> [ParseIssue]
remainingIssues word = case word of
  InputNamed name _ issues -> issues <> [UnexpectedOption (showOptName name)]
  InputPositional value -> [UnexpectedArgument value]

firstPositional :: [InputWord] -> Maybe (Int, Text)
firstPositional inputWords = do
  index <- findIndex (not . isNamed) inputWords
  value <- atMay inputWords index
  case value of
    InputPositional raw -> pure (index, raw)
    InputNamed {} -> Nothing

isNamed :: InputWord -> Bool
isNamed InputNamed {} = True
isNamed InputPositional {} = False

contextualize :: Opts m a -> ParseState -> ParseIssue -> ParseIssue
contextualize source state issue = case issue of
  InvalidValue expected input -> case source of
    Single (RegularOpt aliases _ _ _ _ _) -> InvalidOptionValue
      (matchedOption aliases) expected input path
    Single (OptionalValueOpt aliases _ _ _ _ _) -> InvalidOptionValue
      (matchedOption aliases) expected input path
    Single (ArgumentOpt metavar _ _ _) -> InvalidArgumentValue
      (case stateLastMatch state of Just (MatchedArgument actual) -> actual; _ -> metavar)
      expected input path
    Env name _ _ -> InvalidEnvironmentValue
      (case stateLastMatch state of Just (MatchedEnvironment actual) -> actual; _ -> name)
      expected input path
    Validate nested _ -> contextualize nested state issue
    _ -> issue
  _ -> issue
 where
  path = stateCommandPath state
  matchedOption aliases = case stateLastMatch state of
    Just (MatchedOption actual) -> actual
    _ -> canonical aliases

exclusiveLabel :: Opts m a -> Text
exclusiveLabel parser = case uniqueText (exclusiveTokens parser) of
  [] -> "<value>"
  [value] -> value
  values -> "(" <> Text.intercalate " " values <> ")"

exclusiveTokens :: Opts m a -> [Text]
exclusiveTokens parser = case parser of
  Pure _ -> []
  App f a -> exclusiveTokens f <> exclusiveTokens a
  Alt branches -> case filter (not . pureParser) branches of
    [branch] | length branches == 2 -> exclusiveTokens branch
    _ -> concatMap exclusiveTokens branches
  Defaulted _ value _ -> exclusiveTokens value
  AtMostOneOf choices -> concatMap exclusiveTokens choices
  OneOf choices -> concatMap exclusiveTokens choices
  Single value -> [optLabel value]
  Repeated value -> fmap (<> "...") (exclusiveTokens value)
  Subcommand cmd -> [commandName cmd]
  Validate value _ -> exclusiveTokens value
  HelpFlag value -> exclusiveTokens value
  Global value -> exclusiveTokens value
  Env name _ metavar -> [name <> "=<" <> metavar <> ">"]
 where
  pureParser Pure {} = True
  pureParser _ = False

uniqueText :: [Text] -> [Text]
uniqueText = foldl add []
 where
  add values value | value `elem` values = values
                   | otherwise = values <> [value]

optLabel :: Opt m a -> Text
optLabel value = case value of
  RegularOpt aliases metavar _ _ _ _ -> canonical aliases <> " <" <> metavar <> ">"
  OptionalValueOpt aliases metavar _ _ _ _ -> canonical aliases <> " [<" <> metavar <> ">]"
  FlagOpt aliases _ _ _ -> canonical aliases
  ArgumentOpt metavar _ _ _ -> "<" <> metavar <> ">"

canonical :: [OptAlias] -> Text
canonical [] = "<option>"
canonical (alias : _) = showOptName (aliasName alias)

nearest :: Text -> [Text] -> Maybe Text
nearest _ [] = Nothing
nearest actual candidates =
  let prefixes = filter (actual `Text.isPrefixOf`) candidates
      meaningfulPrefixes = if Text.length actual >= 4 then prefixes else []
      pool = if null meaningfulPrefixes then candidates else meaningfulPrefixes
      best = minimumBy (comparing (levenshtein actual)) pool
      distance = levenshtein actual best
  in if distance <= 2 || not (null meaningfulPrefixes) then Just best else Nothing

levenshtein :: Text -> Text -> Int
levenshtein left right = last (foldl step [0 .. Text.length right] (Text.unpack left))
 where
  rightChars = Text.unpack right
  step [] _ = []
  step previous@(first : following) char =
    scanl cell (first + 1) (zip3 rightChars previous following)
   where
    cell west (rightChar, northwest, north) = minimum [west + 1, north + 1, northwest + if char == rightChar then 0 else 1]

prepend :: [a] -> NonEmpty a -> NonEmpty a
prepend [] issues = issues
prepend prefix issues = case prefix <> toListNE issues of
  first : rest -> first :| rest
  [] -> issues

nonEmptyOr :: a -> [a] -> NonEmpty a
nonEmptyOr fallback [] = fallback :| []
nonEmptyOr _ (first : rest) = first :| rest

toListNE :: NonEmpty a -> [a]
toListNE (first :| rest) = first : rest

firstJust :: [Maybe a] -> Maybe a
firstJust [] = Nothing
firstJust (Just value : _) = Just value
firstJust (Nothing : rest) = firstJust rest

removeAt :: Int -> [a] -> [a]
removeAt index values = take index values <> drop (index + 1) values

atMay :: [a] -> Int -> Maybe a
atMay values index
  | index < 0 = Nothing
  | otherwise = case drop index values of value : _ -> Just value; [] -> Nothing

restorePrefix :: [InputWord] -> ParseState -> [ParseIssue] -> Step a -> Step a
restorePrefix prefix parent issues result = case result of
  StepSuccess value child more _ -> StepSuccess value parent
    { stateWords = prefix <> stateWords child
    , stateLastMatch = stateLastMatch child
    }
    (issues <> more) True
  StepNoMatch more _ -> StepNoMatch (issues <> more) True
  StepError failures -> StepError (prepend issues failures)

containsSubcommand :: Opts m a -> Bool
containsSubcommand parser = case parser of
  Pure _ -> False
  App f a -> containsSubcommand f || containsSubcommand a
  Alt values -> any containsSubcommand values
  Defaulted _ value _ -> containsSubcommand value
  AtMostOneOf values -> any containsSubcommand values
  OneOf values -> any containsSubcommand values
  Single _ -> False
  Repeated value -> containsSubcommand value
  Subcommand _ -> True
  Validate value _ -> containsSubcommand value
  HelpFlag value -> containsSubcommand value
  Global value -> containsSubcommand value
  Env {} -> False

knownOptions :: Opts m a -> [KnownOption]
knownOptions parser = case parser of
  Pure _ -> []
  App f a -> knownOptions f <> knownOptions a
  Alt values -> concatMap knownOptions values
  Defaulted _ value _ -> knownOptions value
  AtMostOneOf values -> concatMap knownOptions values
  OneOf values -> concatMap knownOptions values
  Single value -> case value of
    RegularOpt aliases _ _ _ _ deprecation -> [KnownOption aliases CompletionRequired deprecation]
    OptionalValueOpt aliases _ _ _ _ deprecation -> [KnownOption aliases CompletionOptional deprecation]
    FlagOpt aliases _ _ deprecation -> [KnownOption aliases CompletionFlag deprecation]
    ArgumentOpt {} -> []
  Repeated value -> knownOptions value
  Subcommand _ -> []
  Validate value _ -> knownOptions value
  HelpFlag value -> knownOptions value
  Global value -> knownOptions value
  Env {} -> []

knownGlobals :: Opts m a -> [KnownOption]
knownGlobals parser = case parser of
  Global value -> knownOptions value
  App f a -> knownGlobals f <> knownGlobals a
  Alt values -> concatMap knownGlobals values
  Defaulted _ value _ -> knownGlobals value
  AtMostOneOf values -> concatMap knownGlobals values
  OneOf values -> concatMap knownGlobals values
  Repeated value -> knownGlobals value
  Validate value _ -> knownGlobals value
  _ -> []

mergeKnown :: [KnownOption] -> [KnownOption] -> [KnownOption]
mergeKnown left right = foldl add left right
 where
  add values candidate
    | any (same candidate) values = values
    | otherwise = values <> [candidate]
  same (KnownOption aliases arity _) (KnownOption otherAliases otherArity _) =
    arity == otherArity && fmap aliasName aliases == fmap aliasName otherAliases

matchesKnown :: KnownOption -> Text -> Bool
matchesKnown (KnownOption aliases _ _) raw = any matchesAlias aliases
 where
  matchesAlias alias = case aliasName alias of
    LongName name -> raw == "--" <> name || ("--" <> name <> "=") `Text.isPrefixOf` raw
    ShortName name -> case Text.uncons raw of
      Just ('-', rest) -> not (Text.isPrefixOf "-" rest) && name `Text.elem` rest
      _ -> False
    SingleDashName name -> raw == "-" <> name || ("-" <> name <> "=") `Text.isPrefixOf` raw

data LexicalScope m = LexicalScope
  { lexicalKnown :: [KnownOption]
  , lexicalGlobals :: [KnownOption]
  , lexicalInherited :: [KnownOption]
  , lexicalChildren :: [SomeCommand m]
  , lexicalHelp :: Bool
  , lexicalPath :: [Text]
  }

tokenizeOpts :: Opts m a -> [Text] -> Either (NonEmpty ParseIssue) [InputWord]
tokenizeOpts parser = tokenizeScope LexicalScope
  { lexicalKnown = knownOptions parser
  , lexicalGlobals = knownGlobals parser
  , lexicalInherited = []
  , lexicalChildren = immediateSubcommands parser
  , lexicalHelp = False
  , lexicalPath = []
  }

tokenizeCommand :: Command m a -> [Text] -> Either (NonEmpty ParseIssue) [InputWord]
tokenizeCommand cmd = tokenizeScope (scopeForCommand [] [] cmd)

-- Use the tokenizer's option arities and aliases when locating a command;
-- option values and arguments after -- must never be mistaken for subcommands.
commandPathForArgs :: Command m a -> [Text] -> [Text]
commandPathForArgs cmd = fst . tokenizeScopeWithPath (scopeForCommand [] [] cmd)

scopeForCommand :: [KnownOption] -> [Text] -> Command m a -> LexicalScope m
scopeForCommand inherited path cmd = LexicalScope
  { lexicalKnown = knownOptions (commandOptions cmd)
  , lexicalGlobals = knownGlobals (commandOptions cmd)
  , lexicalInherited = inherited
  , lexicalChildren = immediateSubcommands (commandOptions cmd)
  , lexicalHelp = commandHelpFlag cmd
  , lexicalPath = path
  }

tokenizeScope :: LexicalScope m -> [Text] -> Either (NonEmpty ParseIssue) [InputWord]
tokenizeScope initial = snd . tokenizeScopeWithPath initial

tokenizeScopeWithPath :: LexicalScope m -> [Text]
  -> ([Text], Either (NonEmpty ParseIssue) [InputWord])
tokenizeScopeWithPath initial = go initial []
 where
  go scope output [] = (lexicalPath scope, Right output)
  go scope output ("--" : rest) = (lexicalPath scope, Right (output <> fmap InputPositional rest))
  go scope output input@(token : rest)
    | isLongToken token = case tokenizeLong scope input of
        Left issues -> (lexicalPath scope, Left issues)
        Right (item, remaining) -> go scope (output <> [item]) remaining
    | isSingleDashNamedToken scope token = case tokenizeSingleDash scope input of
        Left issues -> (lexicalPath scope, Left issues)
        Right (item, remaining) -> go scope (output <> [item]) remaining
    | isShortToken token = case tokenizeShort scope input of
        Left issues -> (lexicalPath scope, Left issues)
        Right (items, remaining) -> go scope (output <> items) remaining
    | otherwise =
        let output' = output <> [InputPositional token]
        in case matchingChild token (lexicalChildren scope) of
          Nothing -> go scope output' rest
          Just (SomeCommand child) ->
            let inherited = mergeKnown (lexicalInherited scope) (lexicalGlobals scope)
                path = lexicalPath scope <> [commandName child]
            in go (scopeForCommand inherited path child) output' rest

scopeCatalog :: LexicalScope m -> [KnownOption]
scopeCatalog scope = mergeKnown (lexicalInherited scope)
  (mergeKnown (lexicalKnown scope) builtin)
 where
  builtin
    | lexicalHelp scope = [KnownOption [longAlias "help", shortAlias 'h'] CompletionFlag Nothing]
    | otherwise = []

matchingChild :: Text -> [SomeCommand m] -> Maybe (SomeCommand m)
matchingChild _ [] = Nothing
matchingChild token (candidate@(SomeCommand child) : rest)
  | token `elem` commandParseNames child = Just candidate
  | otherwise = matchingChild token rest

tokenizeLong
  :: LexicalScope m
  -> [Text]
  -> Either (NonEmpty ParseIssue) (InputWord, [Text])
tokenizeLong scope input = case input of
  [] -> Left (SchemaViolation "internal tokenizer received no long option" :| [])
  token : rest ->
    let body = Text.drop 2 token
        (rawName, rawAttached) = Text.breakOn "=" body
        attached = if Text.null rawAttached then Nothing else Just (Text.drop 1 rawAttached)
        name = LongName rawName
        catalog = scopeCatalog scope
    in if lexicalHelp scope && name == LongName "help" && attached == Nothing
      then Left (HelpRequested (lexicalPath scope) :| [])
      else case lookupKnown name catalog of
        Nothing -> Left (UnknownOption (showOptName name)
          (nearest (showOptName name) (longTokens catalog)) :| [])
        Just spec -> do
          ensureHelpPriority scope spec attached rest
          consumeToken catalog spec name attached rest

tokenizeSingleDash
  :: LexicalScope m
  -> [Text]
  -> Either (NonEmpty ParseIssue) (InputWord, [Text])
tokenizeSingleDash scope input = case input of
  [] -> Left (SchemaViolation "internal tokenizer received no single-dash option" :| [])
  token : rest ->
    let body = Text.drop 1 token
        (rawName, rawAttached) = Text.breakOn "=" body
        attached = if Text.null rawAttached then Nothing else Just (Text.drop 1 rawAttached)
        name = SingleDashName rawName
        catalog = scopeCatalog scope
    in case lookupKnown name catalog of
      Nothing -> Left (UnknownOption (showOptName name)
        (nearest (showOptName name) (singleDashTokens catalog)) :| [])
      Just spec -> do
        ensureHelpPriority scope spec attached rest
        consumeToken catalog spec name attached rest

tokenizeShort
  :: LexicalScope m
  -> [Text]
  -> Either (NonEmpty ParseIssue) ([InputWord], [Text])
tokenizeShort scope input = case input of
  [] -> Left (SchemaViolation "internal tokenizer received no short option" :| [])
  token : rest -> loop [] (Text.unpack (Text.drop 1 token)) rest
 where
  catalog = scopeCatalog scope
  loop output [] remaining = Right (output, remaining)
  loop output (name : suffix) remaining
    | lexicalHelp scope && name == 'h' = Left (HelpRequested (lexicalPath scope) :| [])
    | otherwise = case lookupKnown (ShortName name) catalog of
        Nothing -> Left (UnknownOption (showOptName (ShortName name))
          (nearest (showOptName (ShortName name)) (shortTokens catalog)) :| [])
        Just spec -> case knownArity spec of
          CompletionFlag -> do
            (item, sameRemaining) <- consumeToken catalog spec (ShortName name) Nothing remaining
            loop (output <> [item]) suffix sameRemaining
          arity ->
            let attached = if null suffix then Nothing else Just (Text.pack suffix)
            in do
              ensureHelpPriority scope spec attached remaining
              (item, finalRemaining) <- consumeToken catalog spec (ShortName name) attached remaining
              case arity of
                CompletionRequired -> Right (output <> [item], finalRemaining)
                CompletionOptional -> Right (output <> [item], finalRemaining)

consumeToken
  :: [KnownOption]
  -> KnownOption
  -> OptName
  -> Maybe Text
  -> [Text]
  -> Either (NonEmpty ParseIssue) (InputWord, [Text])
consumeToken catalog spec name attached remaining = case knownArity spec of
  CompletionFlag -> case attached of
    Just value -> Left (UnexpectedOptionValue (showOptName name) value :| [])
    Nothing -> Right (named Nothing, remaining)
  CompletionRequired -> case attached of
    Just value -> Right (named (Just value), remaining)
    Nothing -> case remaining of
      [] -> Left (MissingOptionValue (showOptName name) :| [])
      value : rest
        | looksRecognized catalog value -> Left (MissingOptionValue (showOptName name) :| [])
        | otherwise -> Right (named (Just value), rest)
  CompletionOptional -> case attached of
    Just value -> Right (named (Just value), remaining)
    Nothing -> case remaining of
      value : rest | not (looksRecognized catalog value) -> Right (named (Just value), rest)
      _ -> Right (named Nothing, remaining)
 where
  named value = InputNamed name value (knownIssues spec name)

ensureHelpPriority
  :: LexicalScope m
  -> KnownOption
  -> Maybe Text
  -> [Text]
  -> Either (NonEmpty ParseIssue) ()
ensureHelpPriority scope spec attached remaining
  | lexicalHelp scope
  , knownArity spec /= CompletionFlag
  , attached == Nothing
  , token : _ <- remaining
  , token == "--help" || token == "-h" = Left (HelpRequested (lexicalPath scope) :| [])
  | otherwise = Right ()

knownArity :: KnownOption -> CompletionArity
knownArity (KnownOption _ arity _) = arity

lookupKnown :: OptName -> [KnownOption] -> Maybe KnownOption
lookupKnown _ [] = Nothing
lookupKnown name (candidate@(KnownOption aliases _ _) : rest)
  | any ((== name) . aliasName) aliases = Just candidate
  | otherwise = lookupKnown name rest

knownIssues :: KnownOption -> OptName -> [ParseIssue]
knownIssues (KnownOption aliases _ whole) actual = aliasIssues <> wholeIssues
 where
  token = showOptName actual
  aliasIssues = case [value | alias <- aliases, aliasName alias == actual
      , Just value <- [aliasDeprecated alias]] of
    value : _ -> [DeprecatedOptionAlias token
      (deprecationReplacement value) (deprecationMessage value)]
    [] -> []
  wholeIssues = case whole of
    Just value -> [DeprecatedOption token
      (deprecationReplacement value) (deprecationMessage value)]
    Nothing -> []

looksRecognized :: [KnownOption] -> Text -> Bool
looksRecognized _ "--" = True
looksRecognized catalog token
  | "--" `Text.isPrefixOf` token = any (`matchesKnown` token) catalog
  | any (`matchesKnown` token) (singleDashKnown catalog) = True
  | Just ('-', rest) <- Text.uncons token
  , not (Text.isPrefixOf "-" rest)
  , Just (name, _) <- Text.uncons rest = lookupKnown (ShortName name) catalog /= Nothing
  | otherwise = False

longTokens :: [KnownOption] -> [Text]
longTokens catalog = [showOptName (aliasName alias)
  | KnownOption aliases _ _ <- catalog
  , alias <- aliases
  , case aliasName alias of LongName _ -> True; ShortName _ -> False; SingleDashName _ -> False]

shortTokens :: [KnownOption] -> [Text]
shortTokens catalog = [showOptName (aliasName alias)
  | KnownOption aliases _ _ <- catalog
  , alias <- aliases
  , case aliasName alias of ShortName _ -> True; LongName _ -> False; SingleDashName _ -> False]

singleDashTokens :: [KnownOption] -> [Text]
singleDashTokens catalog = [showOptName (aliasName alias)
  | KnownOption aliases _ _ <- catalog
  , alias <- aliases
  , case aliasName alias of SingleDashName _ -> True; LongName _ -> False; ShortName _ -> False]

singleDashKnown :: [KnownOption] -> [KnownOption]
singleDashKnown = filter $ \(KnownOption aliases _ _) ->
  any (\alias -> case aliasName alias of SingleDashName _ -> True; _ -> False) aliases

isSingleDashNamedToken :: LexicalScope m -> Text -> Bool
isSingleDashNamedToken scope token =
  any (`matchesKnown` token) (singleDashKnown (scopeCatalog scope))

isLongToken :: Text -> Bool
isLongToken token = "--" `Text.isPrefixOf` token && Text.length token > 2

isShortToken :: Text -> Bool
isShortToken token = "-" `Text.isPrefixOf` token
  && not ("--" `Text.isPrefixOf` token)
  && Text.length token > 1
