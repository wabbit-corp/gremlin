module Main (main) where

import qualified Data.Map.Strict as Map
import qualified Data.Text as Text
import qualified Data.Text.IO as Text
import System.Environment (getArgs, getEnvironment)
import System.Exit (ExitCode (..), exitWith)
import System.IO (stderr)
import Wabbit.CLI
import Gremlin.App (runGremlin)
import Gremlin.CLI (gremlinCommand)
import Gremlin.Identity (ensureDefaultIdentity)

main :: IO ()
main = do
  _ <- ensureDefaultIdentity
  commandLine <- fmap Text.pack <$> getArgs
  environment <- Map.fromList . fmap (\(name, value) -> (Text.pack name, Text.pack value)) <$> getEnvironment
  let channels = RunChannels Text.putStrLn (Text.hPutStrLn stderr)
  code <- runCommand (realCompletionRuntime environment) (defaultParseConfig environment)
    channels gremlinCommand commandLine (\request _issues -> runGremlin request)
  exitWith (if code == 0 then ExitSuccess else ExitFailure code)
