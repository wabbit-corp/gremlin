module Main (main) where

import Data.Aeson (encode, object, (.=))
import qualified Data.ByteString.Lazy as LBS
import qualified Data.List.NonEmpty as NonEmpty
import qualified Data.Map.Strict as Map
import qualified Data.Text as Text
import qualified Data.Text.IO as Text
import GHC.IO.Encoding (setLocaleEncoding, utf8)
import System.Environment (getArgs, getEnvironment)
import System.Exit (ExitCode (..), exitWith)
import System.IO (hSetEncoding, stderr, stdin, stdout)
import Wabbit.CLI
import Gremlin.App (runGremlin)
import Gremlin.CLI (gremlinCommand, gremlinUsageHints)

main :: IO ()
main = do
  setLocaleEncoding utf8
  hSetEncoding stdin utf8
  hSetEncoding stdout utf8
  hSetEncoding stderr utf8
  commandLine <- fmap Text.pack <$> getArgs
  environment <- Map.fromList . fmap (\(name, value) -> (Text.pack name, Text.pack value)) <$> getEnvironment
  outcome <- dispatch (realCompletionRuntime environment) (defaultParseConfig environment)
    gremlinCommand commandLine
  code <- case outcome of
    DispatchParsed request _issues -> runGremlin request
    DispatchHelp helpText -> Text.putStrLn helpText >> pure 0
    DispatchCompletion completion -> Text.putStr completion >> pure 0
    DispatchFailure issues -> do
      let hints = gremlinUsageHints commandLine (NonEmpty.toList issues)
      if requestsJson commandLine
        then LBS.hPutStr stderr (encode (object
          [ "code" .= ("usage_error" :: Text.Text)
          , "message" .= ("Command-line input is invalid." :: Text.Text)
          , "hint" .= Text.intercalate " " (hints <>
              ["Run `gremlin " <> Text.unwords (commandPathForArgs gremlinCommand commandLine <> ["--help"]) <> "` for usage."])
          , "details" .= map issueMessage (NonEmpty.toList issues)
          ])) >> Text.hPutStrLn stderr ""
        else Text.hPutStrLn stderr (Text.intercalate "\n\n"
          (renderFailureForArgs False gremlinCommand commandLine issues : hints))
      pure 2
  exitWith (if code == 0 then ExitSuccess else ExitFailure code)

requestsJson :: [Text.Text] -> Bool
requestsJson = go
 where
  go ("--message-format" : value : rest) = value `elem` ["json", "json-lines"] || go rest
  go ("--" : _) = False
  go (token : rest) = token `elem`
    ["--json", "--message-format=json", "--message-format=json-lines"] || go rest
  go [] = False
