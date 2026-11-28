-- SPDX-License-Identifier: MIT
module Wabbit.CLI.Runner
  ( dispatch
  , runCommand
  ) where

import Data.Text (Text)
import Wabbit.CLI.Completion (CompletionRuntime, completionResponse, parseCompletionRequest)
import Wabbit.CLI.Failure (renderFailureForArgs)
import Wabbit.CLI.Help (parseOutcome)
import Wabbit.CLI.Types

dispatch
  :: Monad m
  => CompletionRuntime m -> ParseConfig m -> Command m a -> [Text] -> m (CommandDispatch a)
dispatch completionRuntime parseConfig cmd args = case parseCompletionRequest args of
  Just request -> DispatchCompletion <$> completionResponse completionRuntime cmd request
  Nothing -> do
    outcome <- parseOutcome parseConfig cmd args
    pure $ case outcome of
      ParseOutcomeParsed value issues -> DispatchParsed value issues
      ParseOutcomeHelp text -> DispatchHelp text
      ParseOutcomeFailure issues -> DispatchFailure issues

runCommand
  :: Monad m
  => CompletionRuntime m
  -> ParseConfig m
  -> RunChannels m
  -> Command m a
  -> [Text]
  -> (a -> [ParseIssue] -> m Int)
  -> m Int
runCommand completionRuntime parseConfig channels cmd args onParsed = do
  result <- dispatch completionRuntime parseConfig cmd args
  case result of
    DispatchParsed value issues -> onParsed value issues
    DispatchHelp text -> writeStandardOutput channels text >> pure 0
    DispatchCompletion text -> writeStandardOutput channels text >> pure 0
    DispatchFailure issues -> writeStandardError channels (renderFailureForArgs False cmd args issues) >> pure 2
