-- SPDX-License-Identifier: MIT
module Main (main) where

import Control.Applicative ((<|>))
import Control.Monad (when)
import Data.Functor.Identity (Identity (..))
import Data.Int (Int16, Int64, Int8)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.IO as TextIO
import GHC.IO.Encoding (setLocaleEncoding, utf8)
import System.Directory (getTemporaryDirectory, removeFile)
import System.Exit (ExitCode (..), exitFailure)
import System.FilePath ((</>))
import System.Info (os)
import System.IO (hClose, hSetEncoding, openTempFile)
import qualified System.IO as IO
import System.Process (readProcessWithExitCode)
import Wabbit.CLI

main :: IO ()
main = do
  setLocaleEncoding utf8
  hSetEncoding IO.stdin utf8
  hSetEncoding IO.stdout utf8
  hSetEncoding IO.stderr utf8
  usageTests
  argumentTests
  parserTests
  repeatedFlagOrderTest
  validationTests
  helpTests
  docsTests
  failureTests
  completionTests
  runnerTests
  schemaTests
  messageTests
  putStrLn "wabbit-cli conformance tests passed"

assertEqual :: (Eq a, Show a) => String -> a -> a -> IO ()
assertEqual label expected actual
  | expected == actual = pure ()
  | otherwise = do
      putStrLn (label <> "\nexpected: " <> show expected <> "\n but got: " <> show actual)
      exitFailure

assertTrue :: String -> Bool -> IO ()
assertTrue label value = assertEqual label True value

type TestM = Identity

data Color = Red | Blue
  deriving stock (Eq, Show, Enum, Bounded)

stringArg :: Argument TestM Text
stringArg = stringArgument

plainFlag :: Text -> Maybe Char -> Opts TestM ()
plainFlag name short = flag (Just name) name short [] Normal Nothing

positional :: Text -> Opts TestM Text
positional name = argument stringArg (Just name) Nothing Normal

rendered :: Opts TestM a -> [Text]
rendered = fmap renderUsage . usageFrom

argumentTests :: IO ()
argumentTests = do
  assertEqual "string accepts empty" (Success "" []) (arg stringArgument "")
  assertEqual "non-empty rejects blank"
    (Failure (ValidationFailed "Value must not be blank" :| []))
    (arg nonEmptyStringArgument " \t")
  assertEqual "byte lower" (Success (-128 :: Int8) []) (arg byteArgument "-128")
  assertEqual "byte upper" (Success (127 :: Int8) []) (arg byteArgument "+127")
  assertInvalid "byte overflow" (arg byteArgument "128")
  assertEqual "short boundary" (Success (32767 :: Int16) []) (arg shortArgument "32767")
  assertInvalid "short overflow" (arg shortArgument "32768")
  assertEqual "int boundary" (Success (2147483647 :: Int) []) (arg intArgument "2147483647")
  assertInvalid "int overflow" (arg intArgument "2147483648")
  assertEqual "long boundary" (Success (9223372036854775807 :: Int64) [])
    (arg longArgument "9223372036854775807")
  assertInvalid "long overflow" (arg longArgument "9223372036854775808")
  assertEqual "big integer" (Success (123456789012345678901234567890 :: Integer) [])
    (arg integerArgument "123456789012345678901234567890")
  assertInvalid "integer whitespace" (arg integerArgument " 1")
  assertEqual "double leading plus" (Success (1 :: Double) []) (arg doubleArgument "+1")
  assertEqual "double trims whitespace" (Success (1 :: Double) []) (arg doubleArgument " 1 ")
  assertEqual "double suffix" (Success (1 :: Double) []) (arg doubleArgument "1f")
  assertEqual "double hex" (Success (3 :: Double) []) (arg doubleArgument "0x1.8p1")
  assertTrue "double NaN" $ case arg doubleArgument "NaN" of
    Success value [] -> isNaN value
    _ -> False
  assertTrue "double Infinity" $ case arg doubleArgument "Infinity" of
    Success value [] -> isInfinite value && value > 0
    _ -> False
  assertEqual "boolean insensitive" (Success True []) (arg booleanArgument "TrUe")
  assertInvalid "boolean numeric rejected" (arg booleanArgument "1")
  assertEqual "absolute opaque URI" (Success "mailto:user@example.com" [])
    (arg uriArgument "mailto:user@example.com")
  assertEqual "absolute hierarchical URI" (Success "https://example.com/a%20b" [])
    (arg uriArgument "https://example.com/a%20b")
  assertInvalid "relative URI rejected" (arg uriArgument "relative/path")
  assertInvalid "malformed URI percent rejected" (arg uriArgument "http://host/%ZZ")
  assertInvalid "malformed URI bracket rejected" (arg uriArgument "http://[host/path")
  assertEqual "UUID canonical" (Success "550e8400-e29b-41d4-a716-446655440000" [])
    (arg uuidArgument "550E8400-E29B-41D4-A716-446655440000")
  assertEqual "UUID Java short groups canonicalize"
    (Success "00000001-0001-0001-0001-000000000001" [])
    (arg uuidArgument "1-1-1-1-1")
  assertInvalid "UUID malformed" (arg uuidArgument "not-a-uuid")
  assertEqual "empty lexical path mirrors Paths.get" (Success "" []) (arg pathArgument "")
  assertInvalid "NUL lexical path rejected" (arg pathArgument "a\0b")
  assertEqual "choice parser" (Success (1 :: Int) [])
    (arg (choiceArgument "mode" [("fast", 1), ("safe", 2)]) "fast")
  assertInvalid "choice invalid" (arg (choiceArgument "mode" [("fast", 1 :: Int)]) "slow")
  assertTrue "case-insensitive choice ambiguity" $ case
    (choiceArgumentIgnoreCase "mode" [("fast", ()), ("FAST", ())] :: Either Text (Argument TestM ())) of
      Left _ -> True
      Right _ -> False
  case enumArgument "color" (Text.toLower . Text.pack . show) True of
    Left problem -> assertEqual "enum constructs" Nothing (Just problem)
    Right parser -> assertEqual "enum parses case-insensitively" (Success Blue []) (arg parser "BLUE")
  case (enumArgument "color" (Text.pack . show) True :: Either Text (Argument TestM Color)) of
    Left problem -> assertEqual "enum lowercase completion builds" Nothing (Just problem)
    Right parser -> assertEqual "case-insensitive enum emits lowercase candidates"
      ["red", "blue"] (case argumentCompletion parser of
        Just (CompleteStatic candidates) -> fmap candidateValue candidates
        _ -> [])
  let noSecondCheck = FileSystem
        { fsExists = const (pure False)
        , fsIsRegularFile = const (pure False)
        , fsIsDirectory = const (pure False)
        , fsIsReadable = const (error "readability must short-circuit")
        , fsIsWritable = const (error "writability must short-circuit")
        }
  assertInvalid "readable file short-circuits capability checks"
    (arg (readableFileArgument noSecondCheck) "missing")
  assertInvalid "creatable file short-circuits missing parent permissions"
    (arg (creatableFileArgument noSecondCheck) "nested/file")
  temporary <- getTemporaryDirectory
  (existingPath, handle) <- openTempFile temporary "wabbit-cli-argument"
  hClose handle
  assertEqual "existing file capability interpreter" (Success existingPath [])
    =<< argumentParse (existingFileArgument realFileSystem) (Text.pack existingPath)
  assertEqual "readable file capability interpreter" (Success existingPath [])
    =<< argumentParse (readableFileArgument realFileSystem) (Text.pack existingPath)
  assertEqual "existing directory capability interpreter" (Success temporary [])
    =<< argumentParse (existingDirectoryArgument realFileSystem) (Text.pack temporary)
  assertEqual "writable directory capability interpreter" (Success temporary [])
    =<< argumentParse (writableDirectoryArgument realFileSystem) (Text.pack temporary)
  removeFile existingPath
  assertEqual "creatable file accepts absent path under writable parent" (Success existingPath [])
    =<< argumentParse (creatableFileArgument realFileSystem) (Text.pack existingPath)
  assertTrue "path and directory arguments advertise completion" $
    hasFiles (argumentCompletion (pathArgument :: Argument TestM FilePath))
      && hasDirectories (argumentCompletion (directoryPathArgument :: Argument TestM FilePath))
 where
  arg :: Argument TestM a -> Text -> ParseResult a
  arg parser = runIdentity . argumentParse parser
  assertInvalid label result = assertTrue label $ case result of Failure _ -> True; Success _ _ -> False
  hasFiles (Just CompleteFiles) = True
  hasFiles _ = False
  hasDirectories (Just CompleteDirectories) = True
  hasDirectories _ = False

usageTests :: IO ()
usageTests = do
  assertEqual "partial visibility" ["<path>"] $ rendered
    (zipOpts (flag (Just "internal") "Internal" Nothing [] HelpOnly Nothing) (positional "path"))
  assertEqual "hidden option" [] $ rendered
    (flag (Just "internal") "Internal" Nothing [] Hidden Nothing :: Opts TestM ())
  assertEqual "hidden argument" [] $ rendered
    (argument stringArg (Just "path") Nothing Hidden)
  assertEqual "mapped optional flag" ["[(-a | --a)]"] $ rendered
    (fmap (maybe False (const True)) (orNone (plainFlag "a" (Just 'a'))))
  assertEqual "argument usage" ["<path>"] $ rendered (positional "path")
  assertEqual "required option aliases" ["(--count <int> | -c <int>)"] $ rendered
    (option intArgument (Just "count") "Count" (Just 'c') [] Nothing Normal Nothing :: Opts TestM Int)
  assertEqual "combined usage" ["(-v | --verbose) <path>"] $ rendered
    (zipOpts (plainFlag "verbose" (Just 'v')) (positional "path"))
  assertEqual "optional option" ["[--count <int>]"] $ rendered
    (orNone (option intArgument (Just "count") "Count" Nothing [] Nothing Normal Nothing :: Opts TestM Int))
  assertEqual "optional positional" ["[<path>]"] $ rendered (orNone (positional "path"))
  assertEqual "optional composite" ["[(-v | --verbose) <path>]"] $ rendered
    (orNone (zipOpts (plainFlag "verbose" (Just 'v')) (positional "path")))
  assertEqual "optional inside product" ["[(-a | --a)] <x>"] $ rendered
    (zipOpts (orNone (plainFlag "a" (Just 'a'))) (positional "x"))
  assertEqual "repeated product" ["((-a | --a) <x>)..."] $ rendered
    (repeated (zipOpts (plainFlag "a" (Just 'a')) (positional "x")))
  assertEqual "repeated alternative" ["((-a | --a) | (-b | --b))..."] $ rendered
    (repeated (plainFlag "a" (Just 'a') <|> plainFlag "b" (Just 'b')))
  let json = orNone (("json" :: Text) <$ plainFlag "json" Nothing)
      csv = orNone (("csv" :: Text) <$ plainFlag "csv" Nothing)
  assertEqual "oneOf" ["(--json | --csv)"] $ rendered (oneOf [json, csv])
  assertEqual "atMostOneOf" ["[(--json | --csv)]"] $ rendered (atMostOneOf [json, csv])
  assertEqual "negatable" ["[(--color | --no-color)]"] $ rendered
    (negatableFlag "color" "Enable" Nothing Nothing "Disable" :: Opts TestM (Maybe Bool))
  let child = mustCommand "sync" "Sync" (positional "path") [] False
  assertEqual "subcommand" ["sync <path>"] $ rendered (subcommand child)
  assertEqual "unit usage" [] $ rendered (unit :: Opts TestM ())
  assertEqual "env usage" [] $ rendered (env "TOKEN" "Auth" "token" :: Opts TestM Text)
  let rootGlobal = global (plainFlag "root" Nothing)
      parentGlobal = global (plainFlag "parent" Nothing)
      leaf = mustCommand "leaf" "Leaf" (plainFlag "local" Nothing) [] False
      parent = mustCommand "parent" "Parent" (zipOpts parentGlobal (subcommand leaf)) [] False
      root = mustCommand "root" "Root" (zipOpts rootGlobal (subcommand parent)) [] False
  case renderHelpAt root ["parent", "leaf"] of
    Left issue -> assertEqual "nested global usage resolved" Nothing (Just issue)
    Right helpText -> assertTrue "nested globals prepend in nearest-first order"
      ("Usage: root parent leaf --parent --root --local" `Text.isInfixOf` helpText)

repeatedFlagOrderTest :: IO ()
repeatedFlagOrderTest = do
  let colorFlags = repeated $
        ("red" <$ plainFlag "red" Nothing) `orElse` ("blue" <$ plainFlag "blue" Nothing)
  assertEqual "repeated flag choices follow argv order" (Success ["blue", "red", "blue" :: Text] []) $
    runIdentity (parseOpts (defaultParseConfig Map.empty) colorFlags ["--blue", "--red", "--blue"])

parserTests :: IO ()
parserTests = do
  let wall = flag Nothing "Enable all warnings" Nothing [singleDashAlias "Wall"] Normal Nothing
  assertEqual "single-dash compiler option is atomic" (Success () []) $
    parse wall ["-Wall"]
  assertEqual "clustered count flag" (Success 3 []) $ parse
    (countFlag "verbose" "Verbose" (Just 'v')) ["-vvv"]
  let output = option stringArg (Just "output") "Output" (Just 'o') [] Nothing Normal Nothing
      verbose = plainFlag "verbose" (Just 'v')
  assertEqual "cluster required suffix independent of applicative order"
    (Failure (MissingOption "--verbose" :| []))
    (parse (zipOpts verbose output) ["-ov"])
  assertEqual "required option does not consume recognized option"
    (Failure (MissingOptionValue "--output" :| []))
    (parse output ["--output", "--output"])
  assertEqual "required value recognizes only first short-cluster character"
    (Failure (MissingOption "--verbose" :| []))
    (parse (zipOpts output verbose) ["--output", "-xv"])
  let mode = flagOption stringArg (Just "mode") "Mode" Nothing [] Nothing Normal Nothing
  assertEqual "optional argument consumes following ordinary token"
    (Success (Present "fast") []) (parse mode ["--mode", "fast"])
  assertEqual "optional argument consumes unknown dash value"
    (Success (Present "-1") []) (parse mode ["--mode", "-1"])
  assertEqual "optional argument stops at recognized option"
    (Success (PresentNoArg, ()) []) (parse (zipOpts mode verbose) ["--mode", "--verbose"])
  assertEqual "unknown option suggestion"
    (Failure (UnknownOption "--verbse" (Just "--verbose") :| []))
    (parse verbose ["--verbse"])
  assertEqual "negative positional requires terminator"
    (Failure (UnknownOption "-1" Nothing :| [])) (parse (positional "n") ["-1"])
  assertEqual "terminator admits negative positional"
    (Success "-1" []) (parse (positional "n") ["--", "-1"])
  assertEqual "duplicate reports second mixed alias"
    (Failure (DuplicateOption "-o" :| [])) (parse output ["--output", "a", "-o", "b"])
  assertEqual "duplicate reports second mixed alias reverse"
    (Failure (DuplicateOption "--output" :| [])) (parse output ["-o", "a", "--output", "b"])
  let child = mustCommand "child" "Child" (positional "needed") [] True
      root = mustCommand "tool" "Tool" (zipOpts output (subcommand child)) [] True
  assertEqual "deep child help bypasses parent required option"
    (Failure (HelpRequested ["child"] :| [])) (parseCmd root ["child", "--help"])
  assertEqual "subcommand-shaped option value does not change help scope"
    (Failure (HelpRequested [] :| [])) (parseCmd root ["--output", "child", "--help"])
  assertEqual "terminator prevents help recognition"
    (Failure (MissingOption "--output" :| [])) (parseCmd root ["--", "--help"])
  let childVerbose = mustCommand "child" "Child" (orFalse verbose) [] False
      localRoot = mustCommand "tool" "Tool" (zipOpts (orFalse verbose) (subcommand childVerbose)) [] False
  assertEqual "parent local cannot consume child option"
    (Success (False, True) []) (parseCmd localRoot ["child", "--verbose"])
  let globalVerbose = global (orFalse verbose)
      childEmpty = mustCommand "child" "Child" unit [] False
      globalRoot = mustCommand "tool" "Tool" (zipOpts globalVerbose (subcommand childEmpty)) [] False
  assertEqual "global may occur after child"
    (Success (True, ()) []) (parseCmd globalRoot ["child", "--verbose"])
  let agentId = global (orNone (option stringArg (Just "agent-id") "Agent" Nothing [] Nothing Normal Nothing))
      agentRoot = mustCommand "tool" "Tool" (zipOpts agentId (subcommand childEmpty)) [] False
  assertEqual "unknown option suggests an inherited global by meaningful prefix"
    (Failure (UnknownOption "--agent" (Just "--agent-id") :| []))
    (parseCmd agentRoot ["child", "--agent", "worker"])
  assertEqual "raw non-consuming repetition fails safely at runtime"
    (Failure (ValidationFailed "Repeated parser must consume input" :| []))
    (parse (Repeated (Pure ("x" :: Text))) [])
  assertEqual "standalone help absent is nonempty no-match"
    (Failure (NoMatchingInput :| []) :: Validation ParseIssue ())
    (parse (asHelpFlag (plainFlag "help" Nothing)) [])
  assertEqual "command parses argv without command name" (Success "src.txt" [])
    (parseCmd (mustCommand "sync" "Sync" (positional "path") [] True) ["src.txt"])
  assertEqual "root help on required command" (Failure (HelpRequested [] :| []))
    (parseCmd (mustCommand "sync" "Sync" (positional "path") [] True) ["--help"])
  assertEqual "unit help" (Failure (HelpRequested [] :| []))
    (parseCmd (mustCommand "sync" "Sync" unit [] True) ["--help"])
  assertEqual "defaulted command help" (Failure (HelpRequested [] :| []))
    (parseCmd (mustCommand "sync" "Sync" (orFalse verbose) [] True) ["--help"])
  assertEqual "required option followed by help" (Failure (HelpRequested [] :| []))
    (parseCmd (mustCommand "tool" "Tool" output [] True) ["--output", "--help"])
  assertEqual "optional option followed by help" (Failure (HelpRequested [] :| []))
    (parseCmd (mustCommand "tool" "Tool" (orNone mode) [] True) ["--mode", "--help"])
  assertEqual "short help inside known cluster" (Failure (HelpRequested [] :| []))
    (parseCmd (mustCommand "tool" "Tool" (orFalse verbose) [] True) ["-vh"])
  assertEqual "attached help-like value is ordinary invalid value"
    (Failure (InvalidOptionValue "--count" "int" "--help" [] :| []))
    (parseCmd (mustCommand "tool" "Tool"
      (option intArgument (Just "count") "Count" Nothing [] Nothing Normal Nothing) [] True)
      ["--count=--help"])
  assertEqual "flag attached value rejected"
    (Failure (UnexpectedOptionValue "--verbose" "true" :| []))
    (parse verbose ["--verbose=true"])
  assertEqual "unknown option suggests builtin help"
    (Failure (UnknownOption "--hlep" (Just "--help") :| []))
    (parseCmd (mustCommand "tool" "Tool" unit [] True) ["--hlep"])
  assertEqual "default does not swallow invalid input"
    (Failure (InvalidOptionValue "--count" "int" "nope" [] :| []))
    (parse (withDefault (option intArgument (Just "count") "Count" Nothing [] Nothing Normal Nothing) 0)
      ["--count", "nope"])
  let count = option intArgument (Just "count") "Count" Nothing [] Nothing Normal Nothing
  assertEqual "repeated stops before positional" (Success ([1,2], "file.txt") [])
    (parse (zipOpts (repeated count) (positional "path"))
      ["--count", "1", "--count", "2", "file.txt"])
  assertEqual "repeated propagates committed parse errors"
    (Failure (InvalidOptionValue "--count" "int" "nope" [] :| []))
    (parse (repeated count) ["--count", "1", "--count", "nope"])
  assertEqual "parser fails fast for independent missing inputs"
    (Failure (MissingOption "--count" :| []))
    (parse (zipOpts count (positional "path")) [])
  assertEqual "environment reads explicit snapshot" (Success "secret" [])
    (parseWith (Map.singleton "TOKEN" "secret") (env "TOKEN" "Auth" "token") [])
  assertEqual "environment default applies only when absent" (Success "fallback" [])
    (parseWith Map.empty (withDefault (env "TOKEN" "Auth" "token") ("fallback" :: Text)) [])
  assertEqual "typed environment parses via Argument" (Success (7 :: Int) [])
    (parseWith (Map.singleton "COUNT" "7")
      (typedEnv intArgument "COUNT" "Count" Nothing) [])
  assertEqual "typed environment invalid value is not defaulted"
    (Failure (InvalidEnvironmentValue "COUNT" "int" "nope" [] :| []))
    (parseWith (Map.singleton "COUNT" "nope")
      (withDefault (typedEnv intArgument "COUNT" "Count" Nothing) 0) [])
  assertEqual "present environment commits optional composite"
    (Failure (MissingArgument "path" :| []))
    (parseWith (Map.singleton "TOKEN" "secret")
      (orNone (zipOpts (env "TOKEN" "Auth" "token") (positional "path"))) [])
  let dispatchChild = mustCommand "sync" "Sync" (positional "path") [] False
  assertEqual "standalone subcommand dispatch" (Success "src.txt" [])
    (parse (subcommand dispatchChild) ["sync", "src.txt"])
  assertEqual "subcommand must be first remaining positional"
    (Failure (UnknownSubcommand (Just "foo") ["sync"] Nothing [] :| []))
    (parse (subcommand dispatchChild) ["foo", "sync"])
  let deprecatedOutput = option stringArg (Just "output") "Output" Nothing
        [longAliasWith "out" False (Just (Deprecation Nothing (Just "--output")))]
        Nothing Normal Nothing
  assertEqual "deprecated option alias parses with warning"
    (Success "file.txt" [DeprecatedOptionAlias "--out" (Just "--output") Nothing])
    (parse deprecatedOutput ["--out", "file.txt"])
  let wholeDeprecated = option stringArg (Just "output") "Output" Nothing [] Nothing Normal
        (Just (Deprecation Nothing (Just "--destination")))
  assertEqual "deprecated whole option parses with warning"
    (Success "file.txt" [DeprecatedOption "--output" (Just "--destination") Nothing])
    (parse wholeDeprecated ["--output", "file.txt"])
  let deprecatedChild = mustCommand "sync" "Sync" unit
        [commandAlias "s" False (Just (Deprecation Nothing (Just "sync")))] False
  assertEqual "deprecated subcommand alias parses with warning"
    (Success () [DeprecatedSubcommandAlias "s" (Just "sync") Nothing])
    (parseCmd (mustCommand "tool" "Tool" (subcommand deprecatedChild) [] False) ["s"])
  let failingDeprecatedChild = mustCommand "sync" "Sync"
        (argument intArgument (Just "count") Nothing Normal)
        [commandAlias "s" False (Just (Deprecation Nothing (Just "sync")))] False
  assertEqual "deprecated subcommand warning survives nested failure"
    (Failure (DeprecatedSubcommandAlias "s" (Just "sync") Nothing
      :| [InvalidArgumentValue "count" "int" "nope" ["sync"]]))
    (parseCmd (mustCommand "tool" "Tool" (subcommand failingDeprecatedChild) [] False) ["s", "nope"])
  let syncAlias = mustCommand "sync" "Sync" unit [commandAlias "s" False Nothing] False
      pushAlias = mustCommand "push" "Push" unit [commandAlias "p" False Nothing] False
  assertEqual "unknown subcommand aggregates visible aliases"
    (Failure (UnknownSubcommand (Just "sunc") ["sync","s","push","p"] (Just "sync") [] :| []))
    (parseCmd (mustCommand "tool" "Tool" (subcommands [syncAlias,pushAlias]) [] False) ["sunc"])
  let childCount = mustCommand "sync" "Sync" count [] False
  assertEqual "child local option before command rejected in parent scope"
    (Failure (UnknownOption "--count" Nothing :| []))
    (parse (subcommand childCount) ["--count", "1", "sync"])
  assertEqual "partial composite does not backtrack to default"
    (Failure (MissingArgument "path" :| []))
    (parse (orNone (zipOpts verbose (positional "path"))) ["--verbose"])
  let requiredSync = mustCommand "sync" "Sync" (() <$ positional "path") [] False
      emptyPush = mustCommand "push" "Push" unit [] False
  assertEqual "committed child failure does not leak sibling diagnostics"
    (Failure (MissingArgument "path" :| []))
    (parse (subcommands [requiredSync, emptyPush]) ["sync"])
  assertEqual "global parses before child" (Success (True, ()) [])
    (parseCmd globalRoot ["--verbose", "child"])
  let syncUnit = mustCommand "sync" "Sync" unit [] False
      pushUnit = mustCommand "push" "Push" unit [] False
      subRoot = mustCommand "tool" "Tool" (subcommands [syncUnit,pushUnit]) [] False
  assertEqual "missing subcommand aggregates once"
    (Failure (UnknownSubcommand Nothing ["sync","push"] Nothing [] :| []))
    (parseCmd subRoot [])
  assertEqual "unknown subcommand carries suggestion"
    (Failure (UnknownSubcommand (Just "sunc") ["sync","push"] (Just "sync") [] :| []))
    (parseCmd subRoot ["sunc"])
  let syncHelp = mustCommand "sync" "Sync" unit [] True
      requiredEnvRoot = mustCommand "tool" "Tool"
        (zipOpts (env "TOKEN" "Auth" "token") (subcommand syncHelp)) [] True
  assertEqual "child help bypasses required parent environment"
    (Failure (HelpRequested ["sync"] :| []))
    (parseCmd requiredEnvRoot ["sync", "--help"])
  assertEqual "multi-digit negative positional is tokenized by first short"
    (Failure (UnknownOption "-1" Nothing :| []))
    (parse (argument intArgument (Just "count") Nothing Normal) ["-12"])
  assertEqual "required option consumes negative numeric value" (Success (-1 :: Int) [])
    (parse count ["--count", "-1"])
  assertEqual "invalid short option value names actual alias"
    (Failure (InvalidOptionValue "-c" "int" "nope" [] :| []))
    (parse (option intArgument (Just "count") "Count" (Just 'c') [] Nothing Normal Nothing)
      ["-c", "nope"])
  let warningArgument = Argument "x" "x" Nothing
        (\value -> pure (Success value [ValidationFailed "warn"]))
      warningParser = argument warningArgument (Just "x") Nothing Normal
  assertEqual "validation failure preserves inner success issues"
    (Failure (ValidationFailed "warn" :| [ValidationFailed "bad"]))
    (parse (validate "bad" (const False) warningParser) ["a"])
  assertTrue "parseOutcome preserves success issues" $ case
    runIdentity (parseOutcome (defaultParseConfig Map.empty)
      (mustCommand "tool" "Tool" warningParser [] False) ["a"]) of
      ParseOutcomeParsed "a" [ValidationFailed "warn"] -> True
      _ -> False
  let leftover = unit <|> flag (Just "new") "New" Nothing
        [longAliasWith "old" False (Just (Deprecation Nothing (Just "--new")))] Normal Nothing
  assertEqual "leftover named input preserves lexical diagnostics"
    (Failure (DeprecatedOptionAlias "--old" (Just "--new") Nothing
      :| [UnexpectedOption "--old"]))
    (parse leftover ["--old"])
  assertEqual "arguments captures post-terminator passthrough"
    (Success ["echo","hello","world"] [])
    (parse (arguments "arg" Nothing Normal) ["--","echo","hello","world"])
  let amend = option booleanArgument (Just "amend") "Amend" Nothing [] Nothing Normal Nothing
      commit = mustCommand "commit" "Commit" amend [] False
  assertEqual "nested invalid option retains command path"
    (Failure (InvalidOptionValue "--amend" "boolean" "foo" ["commit"] :| []))
    (parseCmd (mustCommand "git" "Git" (subcommand commit) [] False) ["commit","--amend=foo"])
 where
  parse parser args = runIdentity (parseOpts (defaultParseConfig Map.empty) parser args)
  parseWith environment parser args = runIdentity
    (parseOpts (defaultParseConfig environment) parser args)
  parseCmd cmd args = runIdentity (parseCommand (defaultParseConfig Map.empty) cmd args)

validationTests :: IO ()
validationTests = do
  let warningA = DeprecatedOption "--a" Nothing Nothing
      warningB = DeprecatedOption "--b" Nothing Nothing
      failureA = ValidationFailed "a"
      leftFailure = Failure (failureA :| []) :: Validation ParseIssue (Int -> Int)
  assertEqual "validation retains right warnings on mixed failure"
    (Failure (failureA :| [warningB])) (leftFailure <*> Success 1 [warningB])
  assertEqual "validation retains left warnings on mixed failure"
    (Failure (warningA :| [failureA]))
    (Success id [warningA] <*> (Failure (failureA :| []) :: Validation ParseIssue Int))
  assertEqual "validation applicative identity"
    (Success (4 :: Int) [warningA]) (pure id <*> Success (4 :: Int) [warningA])
  let invalidNames = flag Nothing "bad" Nothing [] Normal Nothing :: Opts TestM ()
      invalidCommand = Command "tool" "Tool" invalidNames [] False
  assertTrue "empty option names rejected at schema boundary" (not (null (validateCommand invalidCommand)))
  let one = oneOf [orNone (plainFlag "a" Nothing)] :: Opts TestM ()
  assertTrue "oneOf requires two branches"
    (not (null (validateCommand (Command "tool" "Tool" one [] False))))
  let invalidLong = flag (Just "bad name") "Bad" Nothing [] Normal Nothing :: Opts TestM ()
  assertTrue "invalid long spelling rejected"
    (not (null (validateCommand (Command "tool" "Tool" invalidLong [] False))))
  let duplicateAliases = zipOpts (plainFlag "same" Nothing) (plainFlag "same" Nothing)
  assertTrue "duplicate same-scope option rejected"
    (not (null (validateCommand (Command "tool" "Tool" duplicateAliases [] False))))
  let duplicateChild = mustCommand "child" "Child" unit [] False
      duplicateChildren = Alt [Subcommand duplicateChild, Subcommand duplicateChild]
  assertTrue "duplicate sibling subcommand rejected"
    (not (null (validateCommand (Command "tool" "Tool" duplicateChildren [] False))))
  let reserved = mustCommand "__complete" "Reserved" unit [] False
  assertTrue "top-level completion subcommand reserved"
    (not (null (validateCommand (Command "tool" "Tool" (subcommand reserved) [] False))))
  let collidingChild = mustCommand "child" "Child" (plainFlag "verbose" Nothing) [] False
      inheritedCollision = Command "tool" "Tool"
        (zipOpts (global (plainFlag "verbose" Nothing)) (subcommand collidingChild)) [] False
  assertTrue "child cannot redefine inherited global"
    (not (null (validateCommand inheritedCollision)))
  let helpGlobal = global (plainFlag "help" (Just 'h'))
      childWithHelp = mustCommand "child" "Child" unit [] True
  assertTrue "inherited global colliding with child builtin help rejected"
    (not (null (validateCommand (Command "tool" "Tool" (zipOpts helpGlobal (subcommand childWithHelp)) [] False))))
  let positionalBefore = zipOpts (positional "path") (subcommand duplicateChild)
  assertTrue "positional before subcommand rejected"
    (not (null (validateCommand (Command "tool" "Tool" positionalBefore [] False))))
  let hiddenRequired = argument stringArg (Just "secret") Nothing Hidden
  assertTrue "required hidden input rejected without fallback"
    (not (null (validateCommand (Command "tool" "Tool" hiddenRequired [] False))))
  let number value = Pure value :: Opts TestM Int
      ten = (,,,,,,,,,) <$> number 1 <*> number 2 <*> number 3 <*> number 4 <*> number 5
        <*> number 6 <*> number 7 <*> number 8 <*> number 9 <*> number 10
  assertEqual "Applicative composition has no arity ceiling"
    (Success (1,2,3,4,5,6,7,8,9,10) [])
    (runIdentity (parseOpts (defaultParseConfig Map.empty) ten []))

helpTests :: IO ()
helpTests = do
  let count = optionDefault intArgument (Just "count") "Number of files" (3 :: Int)
        (Just 'c') [] Nothing Normal Nothing
      token = withDefault (env "TOKEN" "Auth token" "token" :: Opts TestM Text) "fallback"
      path = argument stringArg (Just "path") (Just "Path to sync") Normal
      cmd = mustCommand "sync" "Sync files" ((,,) <$> count <*> token <*> path) [] True
      output = renderHelp cmd
  assertTrue "help aligns and renders numeric defaults"
    ("--count <int>, -c <int>  Number of files (default: 3)" `Text.isInfixOf` output)
  assertTrue "help renders environment fallback"
    ("TOKEN=<token>  Auth token (default: fallback)" `Text.isInfixOf` output)
  assertTrue "help renders built-in aliases in upstream order"
    ("--help, -h" `Text.isInfixOf` output)
  let optionalTag = orNone
        (option stringArg (Just "tag") "Tag" Nothing [] Nothing Normal Nothing)
      defaultCmd = mustCommand "tool" "Tool" optionalTag [] False
  assertTrue "orNone renders explicit null default"
    ("Tag (default: null)" `Text.isInfixOf` renderHelp defaultCmd)
  let helpOnly = orFalse (flag (Just "internal") "Internal" Nothing [] HelpOnly Nothing)
      hidden = orFalse (flag (Just "secret") "Secret" Nothing [] Hidden Nothing)
      visibilityCmd = mustCommand "tool" "Tool" (zipOpts helpOnly hidden) [] False
      visibilityHelp = renderHelp visibilityCmd
  assertTrue "help-only visible in help" ("--internal" `Text.isInfixOf` visibilityHelp)
  assertTrue "hidden absent from help" (not ("--secret" `Text.isInfixOf` visibilityHelp))
  let json = orNone (("json" :: Text) <$ plainFlag "json" Nothing)
      csv = orNone (("csv" :: Text) <$ plainFlag "csv" Nothing)
      exclusiveCmd = mustCommand "tool" "Tool" (oneOf [json, csv]) [] False
      exclusiveHelp = renderHelp exclusiveCmd
  assertTrue "exclusive section exact label" ("(--json | --csv)" `Text.isInfixOf` exclusiveHelp)
  assertTrue "exclusive section exact description"
    ("Exactly one of these inputs is required." `Text.isInfixOf` exclusiveHelp)
  let deprecatedAlias = OptAlias (LongName "out") False
        (Just (Deprecation Nothing (Just "--output")))
      deprecated = option stringArg (Just "output") "Output path" Nothing
        [OptAlias (ShortName 'o') True Nothing, deprecatedAlias] Nothing Normal
        (Just (Deprecation Nothing (Just "--destination")))
      deprecatedHelp = renderHelp (mustCommand "tool" "Tool" deprecated [] False)
  assertTrue "help hides hidden and deprecated aliases" (not ("--out <" `Text.isInfixOf` deprecatedHelp))
  assertTrue "help annotates whole-option deprecation"
    ("Deprecated. Use --destination instead." `Text.isInfixOf` deprecatedHelp)
  assertEqual "unknown help path is structured"
    (Left (UnknownSubcommand (Just "missing") [] Nothing []))
    (renderHelpAt (mustCommand "tool" "Tool" unit [] False) ["missing"])
  let aliasedChild = mustCommand "sync" "Sync files"
        (argument stringArg (Just "path") (Just "Path to sync") Normal)
        [commandAlias "s" False Nothing] True
      aliasedRoot = mustCommand "tool" "Tool" (subcommand aliasedChild) [] True
  assertTrue "nested help resolves command aliases" $ case renderHelpAt aliasedRoot ["s"] of
    Right text -> "Usage: tool sync <path>" `Text.isInfixOf` text
      && "Path to sync" `Text.isInfixOf` text
    Left _ -> False
  assertTrue "parseOutcome renders deepest subcommand help" $ case
    runIdentity (parseOutcome (defaultParseConfig Map.empty) aliasedRoot ["sync", "--help"]) of
      ParseOutcomeHelp text -> "Usage: tool sync <path>" `Text.isInfixOf` text
        && "Sync files" `Text.isInfixOf` text && "Path to sync" `Text.isInfixOf` text
      _ -> False
  let warnedChild = mustCommand "sync" "Sync" unit
        [commandAlias "s" False (Just (Deprecation (Just "Use sync instead") Nothing))] True
      warnedRoot = mustCommand "tool" "Tool" (subcommand warnedChild) [] True
  assertTrue "parseOutcome help wins over deprecation warning" $ case
    runIdentity (parseOutcome (defaultParseConfig Map.empty) warnedRoot ["s", "--help"]) of
      ParseOutcomeHelp text -> "Usage: tool sync" `Text.isInfixOf` text
      _ -> False
  let add = mustCommand "add" "Add remote" (positional "url")
        [commandAlias "a" False Nothing] True
      remote = mustCommand "remote" "Manage remotes" (subcommand add)
        [commandAlias "r" False Nothing] True
      nestedRoot = mustCommand "tool" "Tool" (subcommand remote) [] True
  assertTrue "deep nested help uses canonical full path after alias lookup" $
    case renderHelpAt nestedRoot ["r", "a"] of
      Right text -> "Usage: tool remote add <url>" `Text.isInfixOf` text
      Left _ -> False
  assertTrue "deep parseOutcome help uses canonical full path for aliases" $ case
    runIdentity (parseOutcome (defaultParseConfig Map.empty) nestedRoot ["r", "a", "--help"]) of
      ParseOutcomeHelp text -> "Usage: tool remote add <url>" `Text.isInfixOf` text
      _ -> False
  let repeatedHelp = renderHelp (mustCommand "sync" "Sync"
        (zipOpts
          (repeated (option stringArg (Just "tag") "Tag" Nothing [] Nothing Normal Nothing))
          (repeated (positional "path"))) [] True)
  assertTrue "help marks repeated named and positional inputs"
    (all (`Text.isInfixOf` repeatedHelp) ["--tag <string>...", "<path>...", "--help, -h"])
  let defaultModel = completionModel defaultCmd
  assertEqual "Defaulted traverses completion model" ["--tag"]
    (concatMap completionAliases (completionOptions defaultModel))
  assertEqual "Defaulted traverses schema" 1 (length (schemaCommandOptions (commandSchema defaultCmd)))
  assertEqual "Defaulted exposes its machine-readable default" [Just "null"]
    (map schemaOptionDefault (schemaCommandOptions (commandSchema defaultCmd)))

docsTests :: IO ()
docsTests = do
  let outputOption = option stringArg (Just "output") "Output *path*" Nothing [] Nothing Normal Nothing
      child = mustCommand "push" "Push files" unit [] False
      cmd = mustCommand "tool" "Tool header" (zipOpts outputOption (subcommand child)) [] False
  case renderMarkdown [] cmd of
    Left issue -> assertEqual "markdown renders" Nothing (Just issue)
    Right markdown -> do
      assertTrue "markdown uses minimal code delimiter" ("`--output <string>`" `Text.isInfixOf` markdown)
      assertTrue "markdown escapes prose metacharacters" ("Output \\*path\\*" `Text.isInfixOf` markdown)
      assertTrue "markdown contains subcommands" ("## Subcommands" `Text.isInfixOf` markdown)
  case renderManPageWith [] defaultManPageOptions cmd of
    Left issue -> assertEqual "man renders" Nothing (Just issue)
    Right manPage -> do
      assertTrue "man deterministic default header" (".TH TOOL 1 \"\" \"wabbit-cli\"" `Text.isPrefixOf` manPage)
      assertTrue "man contains subcommand section" (".SH SUBCOMMANDS" `Text.isInfixOf` manPage)
  let hostile = mustCommand "tool" ".SH INJECT\n'also" unit [] False
  case renderManPageWith [] defaultManPageOptions hostile of
    Left issue -> assertEqual "hostile man renders" Nothing (Just issue)
    Right manPage -> assertTrue "roff line injection escaped"
      (not ("\n.SH INJECT" `Text.isInfixOf` manPage) && not ("\n'also" `Text.isInfixOf` manPage))
  let documentedOutput = option stringArg (Just "output") "Output path" Nothing
        [ shortAliasWith 'o' True Nothing
        , longAliasWith "out" False (Just (Deprecation Nothing (Just "--output")))
        ] Nothing Normal (Just (Deprecation Nothing (Just "--destination")))
      documented = mustCommand "sync" "Sync files" documentedOutput
        [ commandAlias "s" False Nothing
        , commandAlias "old-sync" False (Just (Deprecation Nothing (Just "sync")))
        ] False
  case renderMarkdown [] documented of
    Left issue -> assertEqual "documented deprecations render" Nothing (Just issue)
    Right markdown -> do
      assertTrue "docs label hides hidden alias but includes deprecated alias"
        ("`--output <string>, --out <string>`" `Text.isInfixOf` markdown
          && not ("-o <string>" `Text.isInfixOf` markdown))
      assertTrue "docs whole-option deprecation sentence"
        ("Deprecated. Use `--destination` instead." `Text.isInfixOf` markdown)
      assertTrue "docs alias deprecation sentence"
        ("Alias `--out` is deprecated. Use `--output` instead." `Text.isInfixOf` markdown)
      assertTrue "docs command alias suffix"
        ("`old-sync` (deprecated; use `sync` instead)" `Text.isInfixOf` markdown)
  case renderManPageWith [] defaultManPageOptions documented of
    Left issue -> assertEqual "documented man deprecations render" Nothing (Just issue)
    Right manPage -> do
      assertTrue "man ordinary alias is not deprecated"
        ("\\fBs\\fR\nCommand alias." `Text.isInfixOf` manPage)
      assertTrue "man deprecated alias annotated"
        ("\\fBold\\-sync\\fR\nDeprecated alias. Use sync instead." `Text.isInfixOf` manPage)
      assertTrue "man option alias deprecation annotated"
        ("Alias `\\-\\-out` is deprecated. Use \\-\\-output instead." `Text.isInfixOf` manPage)
  let markdownHostile = mustCommand "tool"
        "# injected\r\n- list item with `code` and [link](bad)"
        (option (choiceArgument "mode" [("`fast`", ()), ("[safe](bad)", ())] :: Argument TestM ())
          (Just "mode") "Mode uses [links](bad) and `ticks`" Nothing [] Nothing Normal Nothing)
        [commandAlias "old-tool" False
          (Just (Deprecation (Just "Use [safe](bad) and not ```fences```") (Just "tool")))] False
  case renderMarkdown [] markdownHostile of
    Left issue -> assertEqual "hostile markdown renders" Nothing (Just issue)
    Right markdown -> do
      assertTrue "markdown normalizes and escapes prose"
        ("\\# injected - list item with \\`code\\` and \\[link\\]\\(bad\\)" `Text.isInfixOf` markdown)
      assertTrue "markdown alias deprecation exact punctuation"
        ("deprecated; use `tool` instead; Use \\[safe\\]\\(bad\\) and not \\`\\`\\`fences\\`\\`\\`"
          `Text.isInfixOf` markdown)
      assertTrue "markdown code delimiter expands around backticks" ("`` `fast` ``" `Text.isInfixOf` markdown)
      assertTrue "markdown literal candidate link is code" ("`[safe](bad)`" `Text.isInfixOf` markdown)
  let globalDocs = mustCommand "tool" "Tool"
        (zipOpts (global (orFalse (plainFlag "verbose" (Just 'v')))) documentedOutput) [] False
  case renderMarkdown [] globalDocs of
    Left issue -> assertEqual "global docs render" Nothing (Just issue)
    Right markdown -> do
      let optionSection = Text.takeWhile (/= '#') (Text.drop (Text.length "## Options")
            (snd (Text.breakOn "## Options" markdown)))
      assertTrue "docs separate globals from locals"
        ("--output" `Text.isInfixOf` optionSection && not ("--verbose" `Text.isInfixOf` optionSection)
          && "## Global Options" `Text.isInfixOf` markdown)
  let repeatedDocs = mustCommand "tool" "Tool"
        (repeated (positional "path" <|> positional "path")) [] False
  case renderMarkdown [] repeatedDocs of
    Left issue -> assertEqual "repeated docs render" Nothing (Just issue)
    Right markdown -> assertTrue "docs mark repeated alternative positional"
      ("`<path>...`" `Text.isInfixOf` markdown)

failureTests :: IO ()
failureTests = do
  let modeArg = choiceArgument "mode" [("fast", ()), ("safe", ())] :: Argument TestM ()
      mode = option modeArg (Just "mode") "Mode" Nothing [] Nothing Normal Nothing
      cmd = mustCommand "tool" "Tool" mode [] False
      basic = renderFailure False cmd (MissingOption "--mode" :| [MissingArgument "path"])
  assertTrue "failure begins with usage" ("Usage: tool --mode <mode>" `Text.isPrefixOf` basic)
  assertTrue "failure groups missing issues" ("Missing input:" `Text.isInfixOf` basic)
  assertTrue "failure exact help hint" ("See `tool --help` for more information." `Text.isSuffixOf` basic)
  let invalidIssue = InvalidOptionValue "--mode" "mode" "fost" []
      suggested = renderFailure False cmd (invalidIssue :| [])
  assertTrue "failure suggests nearest accepted value"
    ("Did you mean `fast` for --mode?" `Text.isInfixOf` suggested)
  assertTrue "failure lists accepted values"
    ("Accepted values for --mode: fast, safe" `Text.isInfixOf` suggested)
  assertTrue "failure ANSI mode" ("\ESC[" `Text.isInfixOf` renderFailure True cmd (invalidIssue :| []))
  let urlArg = choiceArgument "url" [("ssh", ()), ("https", ())] :: Argument TestM ()
      add = mustCommand "add" "Add" (option urlArg (Just "url") "URL" Nothing [] Nothing Normal Nothing)
        [commandAlias "a" False Nothing] False
      remote = mustCommand "remote" "Remote" (subcommand add)
        [commandAlias "r" False Nothing] False
      root = mustCommand "tool" "Tool" (subcommand remote) [] False
      nested = renderFailure False root
        (InvalidOptionValue "--url" "url" "htps" ["r", "a"] :| [])
  assertTrue "failure uses canonical full path after alias lookup"
    ("Usage: tool remote add --url <url>" `Text.isPrefixOf` nested)
  assertTrue "failure points to canonical nested help"
    ("See `tool remote add --help` for more information." `Text.isSuffixOf` nested)
  assertTrue "failure suggestions resolve aliased command paths"
    ("Did you mean `https` for --url?" `Text.isInfixOf` nested)
  let parsedNested = case runIdentity
        (parseCommand (defaultParseConfig Map.empty) root ["r", "a", "--url"]) of
          Failure issues -> renderFailure False root issues
          Success _ _ -> ""
  assertTrue "parsed alias failure uses canonical full path"
    ("Usage: tool remote add --url <url>" `Text.isPrefixOf` parsedNested)
  let aliasedMode = option modeArg (Just "mode") "Mode" Nothing
        [ longAliasWith "old-mode" False (Just (Deprecation Nothing (Just "--mode")))
        , shortAliasWith 'm' True Nothing
        ] Nothing Normal Nothing
      aliasCommand = mustCommand "tool" "Tool" aliasedMode [] False
      renderParsedFailure args = case runIdentity
        (parseCommand (defaultParseConfig Map.empty) aliasCommand args) of
          Failure issues -> renderFailure False aliasCommand issues
          Success _ _ -> ""
  assertTrue "failure suggestions resolve deprecated parse alias"
    (all (`Text.isInfixOf` renderParsedFailure ["--old-mode", "fost"])
      ["Invalid value for --old-mode", "Did you mean `fast` for --old-mode?",
       "Accepted values for --old-mode: fast, safe"])
  assertTrue "failure suggestions resolve hidden parse alias"
    (all (`Text.isInfixOf` renderParsedFailure ["-m", "fost"])
      ["Invalid value for -m", "Did you mean `fast` for -m?",
       "Accepted values for -m: fast, safe"])
  let syncMode = mustCommand "sync" "Sync"
        (option modeArg (Just "mode") "Mode" Nothing [] Nothing Normal Nothing) [] False
      pushMode = mustCommand "push" "Push"
        (option (choiceArgument "mode" [("json", ()), ("text", ())])
          (Just "mode") "Mode" Nothing [] Nothing Normal Nothing) [] False
      scoped = mustCommand "tool" "Tool" (subcommands [syncMode, pushMode]) [] False
      scopedFailure = case runIdentity (parseCommand (defaultParseConfig Map.empty) scoped
        ["sync", "--mode", "fost"]) of
          Failure issues -> renderFailure False scoped issues
          Success _ _ -> ""
  assertTrue "failure scopes option suggestions to active child"
    ("fast, safe" `Text.isInfixOf` scopedFailure && not ("json, text" `Text.isInfixOf` scopedFailure))
  let syncPos = mustCommand "sync" "Sync"
        (argument modeArg (Just "mode") Nothing Normal) [] False
      pushPos = mustCommand "push" "Push"
        (argument (choiceArgument "mode" [("json", ()), ("text", ())])
          (Just "mode") Nothing Normal) [] False
      scopedPos = mustCommand "tool" "Tool" (subcommands [syncPos, pushPos]) [] False
      positionalFailure = case runIdentity (parseCommand (defaultParseConfig Map.empty) scopedPos
        ["sync", "fost"]) of
          Failure issues -> renderFailure False scopedPos issues
          Success _ _ -> ""
  assertTrue "failure scopes positional suggestions to active child"
    ("fast, safe" `Text.isInfixOf` positionalFailure && not ("json, text" `Text.isInfixOf` positionalFailure))
  let issueAdd = mustCommand "add" "Add" unit [] False
      issueList = mustCommand "list" "List" unit [] False
      issue = mustCommand "issue" "Issues" (subcommands [issueAdd, issueList]) [] False
      nestedCommands = mustCommand "tool" "Tool" (subcommand issue) [] False
      missingNested = case runIdentity (parseCommand (defaultParseConfig Map.empty) nestedCommands
        ["issue"]) of
          Failure issues -> renderFailure False nestedCommands issues
          Success _ _ -> ""
  assertTrue "missing nested command renders focused usage"
    ("Usage: tool issue (add | list)" `Text.isPrefixOf` missingNested)
  assertTrue "missing nested command points to focused help"
    ("See `tool issue --help` for more information." `Text.isSuffixOf` missingNested)
  let lexicalFailure args = case runIdentity
        (parseCommand (defaultParseConfig Map.empty) root args) of
          Failure issues -> renderFailureForArgs False root args issues
          Success _ _ -> ""
  assertTrue "unknown nested option has focused canonical usage"
    ("Usage: tool remote add --url <url>" `Text.isPrefixOf`
      lexicalFailure ["r", "a", "--unknown"])
  assertTrue "unknown nested option has focused help"
    ("See `tool remote add --help` for more information." `Text.isSuffixOf`
      lexicalFailure ["r", "a", "--unknown"])
  let scopedGlobal = mustCommand "tool" "Tool"
        (globalOption stringArg (Just "label") "Label" (Just 'l') [] Nothing Normal Nothing
          *> subcommand remote) [] False
  assertEqual "command locator consumes long option values" ["remote", "add"]
    (commandPathForArgs scopedGlobal ["--label", "remote", "r", "a", "--unknown"])
  assertEqual "command locator consumes attached short values" []
    (commandPathForArgs scopedGlobal ["-lremote", "--unknown"])
  assertEqual "command locator stops at double dash" []
    (commandPathForArgs scopedGlobal ["--", "remote", "add"])
  assertEqual "command locator retains path at lexical failure" ["remote"]
    (commandPathForArgs scopedGlobal ["r", "--unknown", "add"])
  let many = mustCommand "tool" "Tool"
        (subcommands [mustCommand name name unit [] False | name <- ["a", "b", "c", "d", "e"]]) [] False
  assertTrue "large command groups have concise error usage"
    ("Usage: tool <COMMAND>" `Text.isPrefixOf`
      renderFailureForArgs False many ["--unknown"] (UnknownOption "--unknown" Nothing :| []))

completionTests :: IO ()
completionTests = do
  assertEqual "malformed completion request is ordinary input" Nothing
    (parseCompletionRequest ["__complete", "x", "--"])
  assertEqual "completion request protocol"
    (Just (CompletionRequest ["tool", "--v"] 1))
    (parseCompletionRequest ["__complete", "1", "--", "tool", "--v"])
  assertEqual "completion filename confinement" ".._evil_name"
    (completionFileName Bash "../evil\nname")
  assertEqual "Windows backslash completion prefix"
    (FileCompletionPrefix "C:\\Users\\" "C:\\Users" "wa")
    (splitFileCompletionPrefix "C:\\Users\\wa")
  assertEqual "Windows drive-root completion prefix"
    (FileCompletionPrefix "C:\\" "C:\\" "Us")
    (splitFileCompletionPrefix "C:\\Us")
  assertEqual "absolute Unix completion prefix"
    (FileCompletionPrefix "/" "/" "usr")
    (splitFileCompletionPrefix "/usr")
  let values = choiceArgument "mode" [("fast", ()), ("safe", ())]
      mode = option values (Just "mode") "Mode" (Just 'm')
        [longAliasWith "old-mode" False (Just (Deprecation Nothing (Just "--mode")))]
        Nothing Normal Nothing
      verbose = orFalse (plainFlag "verbose" (Just 'v'))
      commandWithMode = mustCommand "tool" "Tool" (zipOpts mode verbose) [] True
      runtime = noFileCompletion Map.empty
      completeValues cmd requestWords index = fmap candidateValue
        (runIdentity (complete runtime cmd (CompletionRequest requestWords index)))
  assertEqual "complete required option value" ["fast"]
    (completeValues commandWithMode ["tool", "--mode", "f"] 2)
  assertEqual "complete parser-style words" ["fast"]
    (completeValues commandWithMode ["--mode", "f"] 1)
  assertEqual "complete attached long value" ["fast"]
    (completeValues commandWithMode ["tool", "--mode=fa"] 1)
  assertEqual "complete attached short value" ["fast"]
    (completeValues commandWithMode ["tool", "-mfa"] 1)
  assertEqual "complete option prefix" ["--verbose"]
    (completeValues commandWithMode ["tool", "--v"] 1)
  assertEqual "complete hidden deprecated parse alias" ["fast"]
    (completeValues commandWithMode ["tool", "--old-mode", "f"] 2)
  assertTrue "deprecated parse alias is not suggested"
    ("--old-mode" `notElem` completeValues commandWithMode ["tool", "--"] 1)
  let positionalValues = choiceArgument "path" [("-dash.txt", ()), ("plain.txt", ())]
      positionalCommand = mustCommand "tool" "Tool"
        (argument positionalValues (Just "path") Nothing Normal) [] False
  assertEqual "double dash switches to positional completion" ["-dash.txt"]
    (completeValues positionalCommand ["tool", "--", "-"] 2)
  assertTrue "used attached option is not resuggested"
    ("--mode" `notElem` completeValues commandWithMode ["tool", "--mode=fast", "--"] 2)
  let optionalMode = orNone (flagOption values (Just "mode") "Mode" Nothing [] Nothing Normal Nothing)
      optionalCommand = mustCommand "tool" "Tool" (zipOpts optionalMode verbose) [] False
  assertEqual "optional option completes a following value" ["fast"]
    (completeValues optionalCommand ["tool", "--mode", "f"] 2)
  assertTrue "optional option stops before recognized option"
    ("--mode" `notElem` completeValues optionalCommand ["tool", "--mode", "--verbose", "--"] 3)
  let sync = mustCommand "sync" "Sync"
        (option values (Just "mode") "Mode" Nothing [] Nothing Normal Nothing) [] False
      nested = mustCommand "tool" "Tool" (subcommand sync) [] False
  assertEqual "nested parser-style completion" ["fast"]
    (completeValues nested ["sync", "--mode", "f"] 2)
  let output = orNone (("output" :: Text) <$ option stringArg (Just "output") "Output"
        Nothing [] Nothing Normal Nothing)
      stdout = orNone (("stdout" :: Text) <$ plainFlag "stdout" Nothing)
      exclusiveCommand = mustCommand "tool" "Tool" (atMostOneOf [output, stdout]) [] False
  assertTrue "attached value suppresses exclusive sibling"
    ("--stdout" `notElem` completeValues exclusiveCommand ["tool", "--output=file", "--"] 2)
  let childExclusive = mustCommand "child" "Child" unit [] False
      globalExclusive = global (atMostOneOf [output, stdout])
      inheritedExclusive = mustCommand "tool" "Tool" (zipOpts globalExclusive (subcommand childExclusive)) [] False
  assertTrue "inherited global exclusive sibling suppressed"
    ("--stdout" `notElem` completeValues inheritedExclusive ["tool", "--output=file", "child", "--"] 3)
  let caseValues = choiceArgumentIgnoreCase "color" [("Red", ()), ("Green", ())]
  case caseValues of
    Left issue -> assertEqual "case-insensitive completion argument builds" Nothing (Just issue)
    Right parser -> do
      let caseCommand = mustCommand "tool" "Tool"
            (option parser (Just "color") "Color" Nothing [] Nothing Normal Nothing) [] False
      assertEqual "metadata match keys are case insensitive" ["Red"]
        (completeValues caseCommand ["tool", "--color", "r"] 2)
  let dynamicArgument = Argument "mode" "mode"
        (Just (CompleteDynamic True (\context -> pure
          [ CompletionCandidate "fast" (Just (Text.pack (show (contextTarget context)))) Nothing
              (Map.singleton "match" "fast")
          , CompletionCandidate "safe" Nothing Nothing Map.empty
          ]))) (pure . valid)
      dynamicCommand = mustCommand "tool" "Tool"
        (option dynamicArgument (Just "mode") "Mode" (Just 'm') [] Nothing Normal Nothing) [] False
      dynamicCandidates requestWords index = runIdentity
        (complete runtime dynamicCommand (CompletionRequest requestWords index))
  assertEqual "dynamic completion filters by prefix and preserves actual alias"
    [CompletionCandidate "fast" (Just "OptionValue \"-m\"") Nothing (Map.singleton "match" "fast")]
    (dynamicCandidates ["tool", "-m", "f"] 2)
  assertEqual "dynamic attached completion receives value prefix"
    [CompletionCandidate "fast" (Just "OptionValue \"-m\"") Nothing (Map.singleton "match" "fast")]
    (dynamicCandidates ["tool", "-mfa"] 1)
  let describedArgument = Argument "mode" "mode" (Just (CompleteDynamic False (const (pure
        [ CompletionCandidate "fast\tmode" (Just "Fast\nmode") (Just "preset\tkind") Map.empty
        , CompletionCandidate "safe\\mode" Nothing Nothing Map.empty
        ])))) (pure . valid)
      described = mustCommand "tool" "Tool"
        (option describedArgument (Just "mode") "Mode" Nothing [] Nothing Normal Nothing) [] False
  assertEqual "completion protocol escaping and descriptions"
    "fast\\tmode\tFast\\nmode [preset\\tkind]\nsafe\\\\mode"
    (runIdentity (completionResponse runtime described (CompletionRequest ["tool", "--mode", ""] 2)))
  let writer = CompletionWriter (const (pure (Right ()))) (\_ _ -> pure (Right ()))
      safeArtifact = CompletionArtifact Bash "tool" "script" "unused"
      hostileArtifact = CompletionArtifact Bash "../escape" "script" "unused"
  assertEqual "writeCompletion returns confined target" (Right ("/tmp/completions" </> "tool"))
    (runIdentity (writeCompletion writer "/tmp/completions" safeArtifact))
  assertTrue "writeCompletion rejects hostile artifact name" $ case
    runIdentity (writeCompletion writer "/tmp/completions" hostileArtifact) of
      Left (SchemaViolation _) -> True
      _ -> False
  assertTrue "artifact renderer rejects control characters" $ case
    completionArtifact Bash StaticCompletions "bad\nname" commandWithMode of
      Left (SchemaViolation _) -> True
      _ -> False
  case renderBashCompletion StaticCompletions "tool" commandWithMode of
    Left issue -> assertEqual "bash script renders" Nothing (Just issue)
    Right script -> when (os /= "mingw32") $ do
      rootCandidates <- runBash script ["tool", ""]
      assertTrue "bash executable root option candidates"
        (all (`elem` rootCandidates) ["--mode", "-m", "--verbose", "--help"])
      valueCandidates <- runBash script ["tool", "--mode", "f"]
      assertEqual "bash executable static value candidates" ["fast"] valueCandidates
      attachedCandidates <- runBash script ["tool", "--mode=fa"]
      assertEqual "bash executable attached values" ["--mode=fast"] attachedCandidates
  let compilerFlags = mustCommand "tool" "Tool"
        (flag Nothing "All warnings" Nothing [singleDashAlias "Wall"] Normal Nothing) [] True
  case renderBashCompletion StaticCompletions "tool" compilerFlags of
    Left issue -> assertEqual "bash compiler-style option renders" Nothing (Just issue)
    Right script -> when (os /= "mingw32") $ do
      candidates <- runBash script ["tool", "-Wall", ""]
      assertTrue "bash recognizes atomic single-dash option as consumed" ("-Wall" `notElem` candidates)
  case renderFishCompletion StaticCompletions "tool" compilerFlags of
    Left issue -> assertEqual "fish compiler-style option renders" Nothing (Just issue)
    Right script -> assertTrue "fish uses old-style option syntax for atomic single-dash option"
      ("-o Wall" `Text.isInfixOf` script)
  case renderBashCompletion StaticCompletions "tool" inheritedExclusive of
    Left issue -> assertEqual "bash inherited exclusive renders" Nothing (Just issue)
    Right script -> when (os /= "mingw32") $ do
      candidates <- runBash script ["tool", "--output=file", "child", ""]
      assertTrue "bash inherited exclusive sibling suppressed" ("--stdout" `notElem` candidates)
  case renderBashCompletion StaticCompletions "tool" nested of
    Left issue -> assertEqual "bash nested renders" Nothing (Just issue)
    Right script -> when (os /= "mingw32") $ do
      candidates <- runBash script ["tool", "sync", ""]
      assertTrue "bash executable nested scope"
        ("--mode" `elem` candidates && "sync" `notElem` candidates)
  case renderZshCompletion StaticCompletions "tool" commandWithMode of
    Left issue -> assertEqual "zsh script renders" Nothing (Just issue)
    Right script -> when (os /= "mingw32") $ do
      rootCandidates <- runZsh script ["tool", ""]
      assertTrue "zsh executable root option candidates"
        (all (`elem` rootCandidates) ["--mode", "-m", "--verbose", "--help"])
      valueCandidates <- runZsh script ["tool", "--mode", "f"]
      assertEqual "zsh executable static value candidates" ["fast"] valueCandidates
  case renderFishCompletion StaticCompletions "tool" nested of
    Left issue -> assertEqual "fish script renders" Nothing (Just issue)
    Right script -> do
      assertTrue "fish nested scope function" ("__fish_tool_scope_sync" `Text.isInfixOf` script)
      assertTrue "fish required option line"
        ("complete -c 'tool' -n '__fish_tool_scope_sync' -l mode -d 'Mode' -r" `Text.isInfixOf` script)

runnerTests :: IO ()
runnerTests = do
  let runtime = noFileCompletion Map.empty
      config = defaultParseConfig Map.empty
      mode = option (choiceArgument "mode" [("fast", ()), ("safe", ())])
        (Just "mode") "Mode" Nothing [] Nothing Normal Nothing
      cmd = mustCommand "tool" "Tool" mode [] True
  assertEqual "dispatch completion precedes parsing"
    (DispatchCompletion "fast\nsafe")
    (runIdentity (dispatch runtime config cmd ["__complete", "2", "--", "tool", "--mode", ""]))
  assertEqual "dispatch malformed completion is normal parse failure"
    (DispatchFailure (UnexpectedArgument "__complete" :| [UnexpectedArgument "2"]))
    (runIdentity (dispatch runtime config (mustCommand "tool" "Tool" unit [] False) ["__complete", "2"]))
  let channels = RunChannels (const (pure ())) (const (pure ()))
  assertEqual "run help returns zero" 0
    (runIdentity (runCommand runtime config channels cmd ["--help"] (\_ _ -> pure 7)))
  assertEqual "run parse failure returns two" 2
    (runIdentity (runCommand runtime config channels cmd ["--mode", "nope"] (\_ _ -> pure 0)))
  let warningArgument = Argument "token" "token" Nothing
        (\value -> pure (Success value [ValidationFailed "warn"]))
      warningCommand = mustCommand "tool" "Tool"
        (argument warningArgument (Just "token") Nothing Normal) [] False
  assertEqual "run passes parsed value and issues to handler" 9
    (runIdentity (runCommand runtime config channels warningCommand ["tok_123"]
      (\value issues -> pure (if value == "tok_123" && issues == [ValidationFailed "warn"] then 9 else 1))))

schemaTests :: IO ()
schemaTests = do
  let verbose = global (orFalse (plainFlag "verbose" (Just 'v')))
      json = orNone (("json" :: Text) <$ plainFlag "json" Nothing)
      csv = orNone (("csv" :: Text) <$ plainFlag "csv" Nothing)
      output = option stringArg (Just "output") "Output path" Nothing
        [longAliasWith "out" False (Just (Deprecation Nothing (Just "--output")))]
        Nothing Normal Nothing
      source = argument filePathArgument (Just "source") (Just "Source file") Normal
      syncOptions = (,,,) <$> verbose <*> oneOf [json, csv] <*> output <*> source
      sync = mustCommand "sync" "Sync files" syncOptions
        [ commandAlias "s" False Nothing
        , commandAlias "old-sync" False (Just (Deprecation Nothing (Just "sync")))
        ] True
      tool = mustCommand "tool" "Tool" (subcommand sync) [] True
      schema = commandSchema tool
      syncSchema = case schemaCommandSubcommands schema of
        value : _ -> value
        [] -> error "expected sync schema"
  assertEqual "schema root name" "tool" (schemaCommandName schema)
  assertEqual "schema nested aliases" ["s", "old-sync"]
    (fmap schemaCommandAliasName (schemaCommandAliases syncSchema))
  assertTrue "schema includes built-in help"
    (any ((== SchemaBuiltinHelp) . schemaOptionKind) (schemaCommandOptions syncSchema))
  assertTrue "schema separates current globals"
    (any ((== "--verbose") . schemaOptionCanonical) (schemaCommandGlobalOptions syncSchema)
      && all ((/= "--verbose") . schemaOptionCanonical) (schemaCommandOptions syncSchema))
  assertEqual "schema exclusive members" [ExclusiveMemberSchema "--json", ExclusiveMemberSchema "--csv"]
    (case schemaCommandExclusiveGroups syncSchema of
      ExclusiveGroupSchema True members : _ -> members
      _ -> [])
  assertTrue "schema positional completion metadata" $ case schemaCommandPositionals syncSchema of
    PositionalSchema "source" (Just "Source file") Normal False (Just (CompletionSchema SchemaFiles [] Nothing)) : _ -> True
    _ -> False
  let nestedGlobal = mustCommand "tool" "Tool"
        (zipOpts
          (global (orFalse (plainFlag "verbose" (Just 'v'))))
          (subcommand (mustCommand "sync" "Sync" unit [] False)))
        [] False
  assertEqual "schema inherited default usage" ["tool sync [(-v | --verbose)]"]
    (case schemaCommandSubcommands (commandSchema nestedGlobal) of
      child : _ -> schemaCommandUsage child
      [] -> [])
  let add = mustCommand "add" "Add remote" (positional "url")
        [commandAlias "a" False Nothing] False
      remote = mustCommand "remote" "Manage remotes" (subcommand add)
        [commandAlias "r" False Nothing] False
      nested = mustCommand "tool" "Tool" (subcommand remote) [] False
      nestedUsage = case schemaCommandSubcommands (commandSchema nested) of
        remoteSchema : _ -> case schemaCommandSubcommands remoteSchema of
          addSchema : _ -> schemaCommandUsage addSchema
          [] -> []
        [] -> []
  assertEqual "schema deep usage contains canonical full path"
    ["tool remote add <url>"] nestedUsage
  assertTrue "serialized schema contains canonical full usage path"
    ("tool remote add <url>" `Text.isInfixOf` schemaJson False nested)
  case renderMarkdown ["r", "a"] nested of
    Left issue -> assertEqual "schema-backed docs resolve aliases" Nothing (Just issue)
    Right markdown -> assertTrue "schema-backed docs use canonical full path after alias lookup"
      ("tool remote add <url>" `Text.isInfixOf` markdown)
  let repeatedPath = repeated
        (positional "path" <|> positional "path")
      repeatedSchema = commandSchema (mustCommand "tool" "Tool" repeatedPath [] False)
  assertTrue "schema collapses repeated alternative positionals" $ case schemaCommandPositionals repeatedSchema of
    [PositionalSchema "path" _ _ True _] -> True
    _ -> False
  let jsonText = schemaJson False (mustCommand "tool" "Tool"
        (option stringArg (Just "output") "Output" Nothing
          [ shortAliasWith 'o' True Nothing
          , longAliasWith "out" False (Just (Deprecation Nothing (Just "--output")))
          ] Nothing Normal (Just (Deprecation Nothing (Just "--destination")))) [] False)
  assertTrue "schema JSON stable option kind and aliases"
    (all (`Text.isInfixOf` jsonText)
      ["\"name\":\"tool\"", "\"kind\":\"REGULAR\"", "\"token\":\"-o\"",
       "\"replacement\":\"--destination\""])

messageTests :: IO ()
messageTests = do
  assertEqual "deprecated detail punctuation"
    "Option is deprecated: --old. detail"
    (issueMessage (DeprecatedOption "--old" Nothing (Just "detail")))
  assertEqual "deprecated replacement punctuation"
    "Option alias is deprecated: -o. Use --output instead. detail"
    (issueMessage (DeprecatedOptionAlias "-o" (Just "--output") (Just "detail")))

runBash :: Text -> [Text] -> IO [Text]
runBash script requestWords = do
  temporary <- getTemporaryDirectory
  (path, handle) <- openTempFile temporary "wabbit-cli-completion.bash"
  hClose handle
  TextIO.writeFile path script
  let serialized = Text.unwords (fmap shellSingleQuote requestWords)
      program = case requestWords of first : _ -> first; [] -> "tool"
      functionName = "_" <> Text.map (\char -> if alphaNumeric char then char else '_')
        program <> "_completion"
      harness = Text.unpack (Text.unlines
        [ "source " <> shellSingleQuote (Text.pack path)
        , "COMP_WORDS=(" <> serialized <> ")"
        , "COMP_CWORD=" <> Text.pack (show (length requestWords - 1))
        , "COMPREPLY=()"
        , functionName
        , "printf '%s\\n' \"${COMPREPLY[@]}\""
        ])
  (exitCode, output, err) <- readProcessWithExitCode "bash" ["-c", harness] ""
  removeFile path
  case exitCode of
    ExitSuccess -> pure (filter (not . Text.null) (Text.lines (Text.pack output)))
    ExitFailure _ -> assertEqual ("bash completion execution: " <> err) ExitSuccess exitCode >> pure []
 where
  shellSingleQuote value = "'" <> Text.replace "'" "'\\''" value <> "'"
  alphaNumeric char = (char >= 'a' && char <= 'z') || (char >= 'A' && char <= 'Z')
    || (char >= '0' && char <= '9') || char == '_'

runZsh :: Text -> [Text] -> IO [Text]
runZsh script requestWords = do
  temporary <- getTemporaryDirectory
  (path, handle) <- openTempFile temporary "wabbit-cli-completion.zsh"
  hClose handle
  TextIO.writeFile path script
  let serialized = Text.unwords (fmap shellSingleQuote requestWords)
      program = case requestWords of first : _ -> first; [] -> "tool"
      functionName = "_" <> Text.map (\char -> if alphaNumeric char then char else '_') program
      harness = Text.unpack (Text.unlines
        [ "compadd() { while [[ $# -gt 0 && \"$1\" != -- ]]; do shift; done; [[ \"$1\" == -- ]] && shift; printf '%s\\n' \"$@\"; }"
        , "source " <> shellSingleQuote (Text.pack path)
        , "words=(" <> serialized <> ")"
        , "CURRENT=" <> Text.pack (show (length requestWords))
        , functionName
        ])
  (exitCode, output, err) <- readProcessWithExitCode "zsh" ["-c", harness] ""
  removeFile path
  case exitCode of
    ExitSuccess -> pure (filter (not . Text.null) (Text.lines (Text.pack output)))
    ExitFailure _ -> assertEqual ("zsh completion execution: " <> err) ExitSuccess exitCode >> pure []
 where
  shellSingleQuote value = "'" <> Text.replace "'" "'\\''" value <> "'"
  alphaNumeric char = (char >= 'a' && char <= 'z') || (char >= 'A' && char <= 'Z')
    || (char >= '0' && char <= '9') || char == '_'

mustCommand :: Text -> Text -> Opts m a -> [CommandAlias] -> Bool -> Command m a
mustCommand name header options aliases helpFlag = case command name header options aliases helpFlag of
  Right value -> value
  Left issues -> error (show issues)
