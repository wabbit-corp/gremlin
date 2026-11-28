{-# LANGUAGE GADTs #-}

-- SPDX-License-Identifier: MIT
module Wabbit.CLI.Completion
  ( CompletionRuntime (..)
  , CompletionWriter (..)
  , FileCompletionPrefix (..)
  , noFileCompletion
  , realCompletionRuntime
  , realCompletionWriter
  , completionModel
  , parseCompletionRequest
  , complete
  , completionResponse
  , completionArtifact
  , completionArtifacts
  , completionFileName
  , suggestedInstallPath
  , writeCompletion
  , splitFileCompletionPrefix
  , renderBashCompletion
  , renderFishCompletion
  , renderZshCompletion
  ) where

import Control.Applicative ((<|>))
import Control.Exception (IOException, try)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Data.Char (isAlphaNum)
import Data.List (find, nubBy, sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (isNothing)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.IO as TextIO
import qualified System.Directory as Directory
import System.FilePath ((</>), takeFileName)
import Wabbit.CLI.Opts (commandDisplayNames, commandParseNames, currentScopeGlobals, immediateSubcommands)
import Wabbit.CLI.Types

data CompletionRuntime m = CompletionRuntime
  { completionEnvironment :: Map.Map Text Text
  , completeFiles :: Bool -> Text -> m [CompletionCandidate]
  }

-- | Narrow filesystem authority for installing a generated completion artifact.
-- The pure renderer never writes implicitly; callers choose the target directory
-- and interpreter explicitly.
data CompletionWriter m = CompletionWriter
  { createCompletionDirectory :: FilePath -> m (Either Text ())
  , writeCompletionText :: FilePath -> Text -> m (Either Text ())
  }

data FileCompletionPrefix = FileCompletionPrefix
  { fileCompletionParentPrefix :: Text
  , fileCompletionDirectoryText :: Text
  , fileCompletionNamePrefix :: Text
  }
  deriving stock (Eq, Show)

noFileCompletion :: Applicative m => Map.Map Text Text -> CompletionRuntime m
noFileCompletion environment = CompletionRuntime environment (\_ _ -> pure [])

realCompletionRuntime :: MonadIO m => Map.Map Text Text -> CompletionRuntime m
realCompletionRuntime environment = CompletionRuntime environment $ \directoriesOnly prefix -> liftIO $ do
  attempted <- try (completePath directoriesOnly prefix)
  pure (handleAttempt attempted)
 where
  handleAttempt :: Either IOException [CompletionCandidate] -> [CompletionCandidate]
  handleAttempt (Left _) = []
  handleAttempt (Right values) = values
  completePath directoriesOnly prefix = do
    let parts = splitFileCompletionPrefix prefix
        directory = Text.unpack (fileCompletionDirectoryText parts)
        namePrefix = Text.unpack (fileCompletionNamePrefix parts)
        outputPrefix = Text.unpack (fileCompletionParentPrefix parts)
    exists <- Directory.doesDirectoryExist directory
    if not exists then pure [] else do
      names <- Directory.listDirectory directory
      sortOn candidateValue . concat <$> traverse
        (candidate directoriesOnly directory outputPrefix namePrefix) names
  candidate directoriesOnly directory outputPrefix namePrefix name
    | not (namePrefix `prefixOf` name) = pure []
    | otherwise = do
        isDirectory <- Directory.doesDirectoryExist (directory </> name)
        pure [CompletionCandidate (Text.pack (outputPrefix <> name))
          Nothing (Just (if isDirectory then "directory" else "file")) Map.empty
          | not directoriesOnly || isDirectory]
  prefixOf prefix value = take (length prefix) value == prefix

splitFileCompletionPrefix :: Text -> FileCompletionPrefix
splitFileCompletionPrefix value = case lastSeparator value of
  Nothing -> FileCompletionPrefix "" "." value
  Just index ->
    let parent = Text.take (index + 1) value
        name = Text.drop (index + 1) value
        withoutSeparator = Text.dropEnd 1 parent
        directory
          | parent == "/" || parent == "\\" = parent
          | Text.length parent == 3 && Text.take 1 (Text.drop 1 parent) == ":" = parent
          | Text.null withoutSeparator = "."
          | otherwise = withoutSeparator
    in FileCompletionPrefix parent directory name
 where
  lastSeparator input = snd (Text.foldl' step (0, Nothing) input)
  step (index, latest) char =
    (index + 1, if char == '/' || char == '\\' then Just index else latest)

realCompletionWriter :: MonadIO m => CompletionWriter m
realCompletionWriter = CompletionWriter
  { createCompletionDirectory = \directory -> liftIO (attempt (Directory.createDirectoryIfMissing True directory))
  , writeCompletionText = \path content -> liftIO (attempt (TextIO.writeFile path content))
  }
 where
  attempt :: IO () -> IO (Either Text ())
  attempt action = do
    result <- try action
    pure (either (Left . ioFailure) Right result)
  ioFailure :: IOException -> Text
  ioFailure = Text.pack . show

completionModel :: Command m a -> CompletionCommand m
completionModel cmd = buildModel [] [] cmd

buildModel :: [CompletionOption m] -> [CompletionExclusiveGroup] -> Command m a -> CompletionCommand m
buildModel inherited inheritedGroups cmd = CompletionCommand
  { completionCommandName = commandName cmd
  , completionParseNames = commandParseNames cmd
  , completionNames = commandDisplayNames cmd
  , completionCommandHeader = commandHeader cmd
  , completionOptions = assignGroups groups (dedupeOptions (inherited <> collectOptions False False Nothing (commandOptions cmd) <> builtIn))
  , completionSubcommands = [buildModel childInherited childGroups child
      | SomeCommand child <- immediateSubcommands (commandOptions cmd)]
  , completionExclusiveGroups = groups
  , completionPositionals = collectPositionals False (commandOptions cmd)
  }
 where
  groups = inheritedGroups <> collectExclusive (commandOptions cmd)
  childInherited = dedupeOptions (inherited <> collectGlobals (commandOptions cmd))
  childGroups = inheritedGroups <> concat
    [collectExclusive value | SomeOpts value <- currentScopeGlobals (commandOptions cmd)]
  builtIn = [CompletionOption ["--help", "-h"] ["--help", "-h"] "Display this help text."
    CompletionFlag Nothing Nothing False False | commandHelpFlag cmd]

collectOptions :: Bool -> Bool -> Maybe Int -> Opts m a -> [CompletionOption m]
collectOptions repeated inherited group parser = case parser of
  Pure _ -> []
  App f a -> collectOptions repeated inherited group f <> collectOptions repeated inherited group a
  Alt values -> concatMap (collectOptions repeated inherited group) values
  Defaulted _ value _ -> collectOptions repeated inherited group value
  AtMostOneOf values -> concat (zipWith (\index value -> collectOptions repeated inherited (Just index) value) [0 ..] values)
  OneOf values -> concat (zipWith (\index value -> collectOptions repeated inherited (Just index) value) [0 ..] values)
  Single value -> maybe [] (: []) (completionOption repeated inherited group value)
  Repeated value -> collectOptions True inherited group value
  Subcommand _ -> []
  Validate value _ -> collectOptions repeated inherited group value
  HelpFlag value -> collectOptions repeated inherited group value
  Global value -> collectOptions repeated True group value
  Env {} -> []

collectGlobals :: Opts m a -> [CompletionOption m]
collectGlobals parser = concat
  [collectOptions False True Nothing value | SomeOpts value <- currentScopeGlobals parser]

completionOption :: Bool -> Bool -> Maybe Int -> Opt m a -> Maybe (CompletionOption m)
completionOption repeated inherited group value = case value of
  RegularOpt aliases _ helpText visibility completion deprecation -> named visibility deprecation aliases helpText CompletionRequired completion
  OptionalValueOpt aliases _ helpText visibility completion deprecation -> named visibility deprecation aliases helpText CompletionOptional completion
  FlagOpt aliases helpText visibility deprecation -> named visibility deprecation aliases helpText CompletionFlag Nothing
  ArgumentOpt {} -> Nothing
 where
  named visibility _deprecation aliases helpText arity completion =
    let parseAliases = fmap (showOptName . aliasName) aliases
        preferred = [alias | alias <- aliases, not (aliasHidden alias), aliasDeprecated alias == Nothing]
        fallback = [alias | alias <- aliases, not (aliasHidden alias)]
        displayed = if null preferred then fallback else preferred
        visible = [showOptName (aliasName alias) | alias <- displayed
          , visibility /= Hidden]
    in if null parseAliases || null visible then Nothing else Just (CompletionOption visible parseAliases helpText arity completion group repeated inherited)

collectPositionals :: Bool -> Opts m a -> [CompletionPositional m]
collectPositionals repeated parser = case parser of
  Pure _ -> []
  App f a -> collectPositionals repeated f <> collectPositionals repeated a
  Alt values -> collapsePositionals (fmap (collectPositionals repeated) (filterNotPure values))
  Defaulted _ value _ -> collectPositionals repeated value
  AtMostOneOf values -> collapsePositionals (fmap (collectPositionals repeated) (filterNotPure values))
  OneOf values -> collapsePositionals (fmap (collectPositionals repeated) (filterNotPure values))
  Single (ArgumentOpt metavar _ visibility completion)
    | visibility /= Hidden -> [CompletionPositional metavar completion repeated]
  Single _ -> []
  Repeated value -> collectPositionals True value
  Subcommand _ -> []
  Validate value _ -> collectPositionals repeated value
  HelpFlag _ -> []
  Global _ -> []
  Env {} -> []

collectExclusive :: Opts m a -> [CompletionExclusiveGroup]
collectExclusive parser = case parser of
  AtMostOneOf values -> maybeGroup False values <> concatMap collectExclusive values
  OneOf values -> maybeGroup True values <> concatMap collectExclusive values
  App f a -> collectExclusive f <> collectExclusive a
  Alt values -> concatMap collectExclusive values
  Defaulted _ value _ -> collectExclusive value
  Repeated value -> collectExclusive value
  Validate value _ -> collectExclusive value
  Global value -> collectExclusive value
  _ -> []
 where
  optionAliases value = concat [exclusiveAliases opt | SomeOpt opt <- leaves value]
  leaves = someLeaves
  maybeGroup required values = case uniqueText (concatMap optionAliases values) of
    aliases | length aliases >= 2 -> [CompletionExclusiveGroup aliases required]
    _ -> []

data SomeOpt m where
  SomeOpt :: Opt m a -> SomeOpt m

someLeaves :: Opts m a -> [SomeOpt m]
someLeaves parser = case parser of
  Single value -> [SomeOpt value]
  App f a -> someLeaves f <> someLeaves a
  Alt values -> concatMap someLeaves values
  Defaulted _ value _ -> someLeaves value
  Validate value _ -> someLeaves value
  Global value -> someLeaves value
  Repeated value -> someLeaves value
  _ -> []

exclusiveAliases :: Opt m a -> [Text]
exclusiveAliases value = case value of
  RegularOpt aliases _ _ visibility _ deprecation -> visible visibility deprecation aliases
  OptionalValueOpt aliases _ _ visibility _ deprecation -> visible visibility deprecation aliases
  FlagOpt aliases _ visibility deprecation -> visible visibility deprecation aliases
  ArgumentOpt {} -> []
 where
  visible visibility deprecation aliases
    | visibility == Hidden || deprecation /= Nothing = []
    | otherwise = fmap (showOptName . aliasName) (visibleAliases aliases)

parseCompletionRequest :: [Text] -> Maybe CompletionRequest
parseCompletionRequest args = case args of
  "__complete" : indexText : rest -> case reads (Text.unpack indexText) of
    [(index, "")] | index >= 0 -> case break (== "--") rest of
      (_, []) -> Nothing
      (_, _ : requestWords) -> Just (CompletionRequest requestWords index)
    _ -> Nothing
  _ -> Nothing

complete :: Monad m => CompletionRuntime m -> Command m a -> CompletionRequest -> m [CompletionCandidate]
complete runtime root request = do
  let model = completionModel root
      normalized = normalizeRequest model request
      current = atDefault "" (completionWords normalized) (completionCurrentIndex normalized)
      prior = take (completionCurrentIndex normalized) (completionWords normalized)
      resolved = resolveWords model prior current
  case resolvedExpected resolved of
    Just (option, alias) -> candidatesFor runtime (completionValueSpec option) current
      (CompletionContext (resolvedPath resolved) (completionWords normalized) (completionCurrentIndex normalized)
        current (completionEnvironment runtime) (OptionValue alias))
    Nothing
      | Just (option, alias, True) <- optionUsage (resolvedCommand resolved) current
      , completionArity option /= CompletionFlag ->
          let prefix = attachedPrefix option current
          in candidatesFor runtime (completionValueSpec option) prefix
            (CompletionContext (resolvedPath resolved) (completionWords normalized) (completionCurrentIndex normalized)
              prefix (completionEnvironment runtime) (OptionValue alias))
      | not (resolvedTerminated resolved), "-" `Text.isPrefixOf` current ->
          pure (optionCandidates resolved current)
      | otherwise -> case positionalAt (resolvedPositional resolved) (completionPositionals (resolvedCommand resolved)) of
          Nothing -> pure (subcommandCandidates resolved current)
          Just positional -> candidatesFor runtime (completionPositionalSpec positional) current
            (CompletionContext (resolvedPath resolved) (completionWords normalized) (completionCurrentIndex normalized)
              current (completionEnvironment runtime)
              (PositionalValue (resolvedPositional resolved) (completionPositionalMetavar positional)
                (completionPositionalRepeated positional)))

data Resolved m = Resolved
  { resolvedCommand :: CompletionCommand m
  , resolvedPath :: [Text]
  , resolvedExpected :: Maybe (CompletionOption m, Text)
  , resolvedPositional :: Int
  , resolvedUsed :: [Text]
  , resolvedTerminated :: Bool
  }

resolveWords :: CompletionCommand m -> [Text] -> Text -> Resolved m
resolveWords root prior current = go (Resolved root [] Nothing 0 [] False) prior
 where
  go state [] = state
  go state (word : rest)
    | Just _ <- resolvedExpected state = go state { resolvedExpected = Nothing } rest
    | word == "--" = go state { resolvedTerminated = True } rest
    | not (resolvedTerminated state)
    , Just (option, alias, attached) <- optionUsage (resolvedCommand state) word =
        let expect = if not attached && consumesFollowing state option rest then Just (option, alias) else Nothing
            used = resolvedUsed state <> [alias]
        in go state { resolvedExpected = expect, resolvedUsed = used } rest
    | not (resolvedTerminated state)
    , Just child <- find (elem word . completionParseNames) (completionSubcommands (resolvedCommand state)) =
        go state { resolvedCommand = child, resolvedPath = resolvedPath state <> [completionCommandName child]
                 , resolvedExpected = Nothing, resolvedPositional = 0, resolvedUsed = usedGlobals state } rest
    | otherwise = go state { resolvedPositional = resolvedPositional state + 1 } rest
  consumesFollowing state option rest = case completionArity option of
    CompletionRequired -> nextWord rest /= "--"
    CompletionOptional -> let next = nextWord rest
      in next /= "--" && isNothing (optionUsage (resolvedCommand state) next)
    CompletionFlag -> False
  nextWord [] = current
  nextWord (next : _) = next
  usedGlobals state = [word | word <- resolvedUsed state, any (isUsedGlobal word) (completionOptions (resolvedCommand state))]
  isUsedGlobal word option = completionGlobal option && word `elem` completionParseAliases option

optionUsage :: CompletionCommand m -> Text -> Maybe (CompletionOption m, Text, Bool)
optionUsage cmd word = firstJust (fmap matchOption (completionOptions cmd))
 where
  matchOption option
    | Just alias <- find (== word) (completionParseAliases option) = Just (option, alias, False)
    | Just alias <- find (\value -> (value <> "=") `Text.isPrefixOf` word) (completionParseAliases option) = Just (option, alias, True)
    | Just alias <- find (shortAttached word) (completionParseAliases option) = Just (option, alias, True)
    | otherwise = Nothing

optionCandidates :: Resolved m -> Text -> [CompletionCandidate]
optionCandidates state prefix =
  sortCandidates [ CompletionCandidate alias (Just (completionHelp option)) (Just "option") Map.empty
  | option <- completionOptions (resolvedCommand state)
  , completionRepeated option || not (any (`elem` resolvedUsed state) (completionParseAliases option))
  , not (exclusiveBlocked state option)
  , alias <- completionAliases option
  , prefix `Text.isPrefixOf` alias
  ]

exclusiveBlocked :: Resolved m -> CompletionOption m -> Bool
exclusiveBlocked state option = case completionExclusiveGroup option of
  Nothing -> False
  Just group -> any usedInGroup (resolvedUsed state)
   where
    usedInGroup used = any (\other -> completionExclusiveGroup other == Just group && used `elem` completionParseAliases other)
      (completionOptions (resolvedCommand state))

subcommandCandidates :: Resolved m -> Text -> [CompletionCandidate]
subcommandCandidates state prefix =
  sortCandidates [ CompletionCandidate name (Just (completionCommandHeader child)) (Just "command") Map.empty
  | child <- completionSubcommands (resolvedCommand state)
  , name <- completionNames child
  , prefix `Text.isPrefixOf` name
  ]

sortCandidates :: [CompletionCandidate] -> [CompletionCandidate]
sortCandidates = sortOn candidateValue . nubBy (\left right -> candidateValue left == candidateValue right)

candidatesFor :: Monad m => CompletionRuntime m -> Maybe (CompletionSpec m) -> Text -> CompletionContext -> m [CompletionCandidate]
candidatesFor _ Nothing _ _ = pure []
candidatesFor runtime (Just CompleteFiles) prefix _ = completeFiles runtime False prefix
candidatesFor runtime (Just CompleteDirectories) prefix _ = completeFiles runtime True prefix
candidatesFor _ (Just (CompleteStatic candidates)) prefix _ = pure (filter (matches prefix) candidates)
candidatesFor _ (Just (CompleteDynamic filterPrefix callback)) prefix context = do
  candidates <- callback context
  pure (if filterPrefix then filter (matches prefix) candidates else candidates)

matches :: Text -> CompletionCandidate -> Bool
matches prefix candidate = prefix `Text.isPrefixOf` candidateValue candidate
  || maybe False (Text.toLower prefix `Text.isPrefixOf`) (Map.lookup "match" (candidateMetadata candidate))

completionResponse :: Monad m => CompletionRuntime m -> Command m a -> CompletionRequest -> m Text
completionResponse runtime cmd request = do
  candidates <- complete runtime cmd request
  pure (Text.intercalate "\n" (fmap protocolLine candidates))

protocolLine :: CompletionCandidate -> Text
protocolLine value = case displayDescription value of
  Nothing -> escapeProtocol (candidateValue value)
  Just description -> escapeProtocol (candidateValue value) <> "\t" <> escapeProtocol description

displayDescription :: CompletionCandidate -> Maybe Text
displayDescription value = case (candidateHelp value, candidateKind value) of
  (Just helpText, Just kind) -> Just (helpText <> " [" <> kind <> "]")
  (Just helpText, Nothing) -> Just helpText
  (Nothing, Just kind) -> Just kind
  (Nothing, Nothing) -> Nothing

escapeProtocol :: Text -> Text
escapeProtocol = Text.concatMap $ \char -> case char of
  '\\' -> "\\\\"; '\t' -> "\\t"; '\n' -> "\\n"; '\r' -> "\\r"; _ -> Text.singleton char

completionArtifact :: CompletionShell -> CompletionRenderMode -> Text -> Command m a -> Either ParseIssue CompletionArtifact
completionArtifact shell mode programName cmd = do
  validateProgramName programName
  content <- case shell of
    Bash -> renderBashCompletion mode programName cmd
    Fish -> renderFishCompletion mode programName cmd
    Zsh -> renderZshCompletion mode programName cmd
  pure (CompletionArtifact shell (completionFileName shell programName) content (suggestedInstallPath shell programName))

completionArtifacts :: CompletionRenderMode -> Text -> Command m a -> Either ParseIssue [CompletionArtifact]
completionArtifacts mode program cmd = traverse (\shell -> completionArtifact shell mode program cmd) [Bash, Fish, Zsh]

completionFileName :: CompletionShell -> Text -> FilePath
completionFileName shell program = case shell of
  Bash -> Text.unpack safe
  Fish -> Text.unpack safe <> ".fish"
  Zsh -> "_" <> Text.unpack safe
 where
  safe = safeFileStem program

suggestedInstallPath :: CompletionShell -> Text -> FilePath
suggestedInstallPath shell program = case shell of
  Bash -> "~/.local/share/bash-completion/completions" </> completionFileName shell program
  Fish -> "~/.config/fish/completions" </> completionFileName shell program
  Zsh -> "~/.local/share/zsh/site-functions" </> completionFileName shell program

writeCompletion
  :: Monad m
  => CompletionWriter m -> FilePath -> CompletionArtifact -> m (Either ParseIssue FilePath)
writeCompletion writer directory artifact
  | not (safeArtifactName name) =
      pure (Left (SchemaViolation "completion artifact file name must be one safe path segment"))
  | otherwise = do
      created <- createCompletionDirectory writer directory
      case created of
        Left detail -> pure (Left (ValidationFailed ("Unable to create completion directory: " <> detail)))
        Right () -> do
          written <- writeCompletionText writer target (artifactContent artifact)
          pure $ case written of
            Left detail -> Left (ValidationFailed ("Unable to write completion artifact: " <> detail))
            Right () -> Right target
 where
  name = artifactFileName artifact
  target = directory </> name
  safeArtifactName value = not (null value) && value /= "." && value /= ".."
    && takeFileName value == value
    && not (any (`elem` ("/\\\0\n\r" :: String)) value)

renderBashCompletion :: CompletionRenderMode -> Text -> Command m a -> Either ParseIssue Text
renderBashCompletion mode program cmd = do
  validateProgramName program
  let model = completionModel cmd
      base = "_" <> sanitize program <> "_completion"
      meta = base <> "_meta"
      optionKeyFn = base <> "_option_key"
      nextScope = base <> "_next_scope"
      arity = base <> "_arity"
      valueMode = base <> "_value_mode"
      values = base <> "_values"
      group = base <> "_group"
      repeated = base <> "_repeated"
      global = base <> "_global"
      positionalMode = base <> "_positional_mode"
      positionalValues = base <> "_positional_values"
      emit = base <> "_emit"
      runtime = base <> "_runtime"
      scopes = completionScopes model
      script = Text.unlines $
        [ "# bash completion for " <> sanitizeComment program
        , base <> "() {"
        , "  local cur=\"${COMP_WORDS[COMP_CWORD]}\" scope=root option_terminated=0 expected=\"\""
        , "  local positional_index=0 i word next key option_arity attached next_key candidate candidate_key candidate_group candidate_repeated candidate_kind chosen selected_group"
        , "  local -a used=() inherited_used=()"
        , "  for ((i=1; i<COMP_CWORD; i++)); do"
        , "    word=\"${COMP_WORDS[i]}\"; next=\"${COMP_WORDS[i+1]}\""
        , "    if [[ -n \"$expected\" ]]; then expected=\"\"; continue; fi"
        , "    if [[ \"$word\" == -- ]]; then option_terminated=1; expected=\"\"; continue; fi"
        , "    if (( option_terminated )); then positional_index=$((positional_index + 1)); continue; fi"
        , "    local child_scope; child_scope=\"$(" <> nextScope <> " \"$scope\" \"$word\")\""
        , "    if [[ -n \"$child_scope\" ]]; then scope=\"$child_scope\"; positional_index=0; used=(\"${inherited_used[@]}\"); continue; fi"
        , "    key=\"$(" <> optionKeyFn <> " \"$scope\" \"$word\")\""
        , "    if [[ -n \"$key\" ]]; then"
        , "      used+=(\"$key\")"
        , "      if [[ \"$(" <> global <> " \"$scope\" \"$key\")\" == 1 ]]; then inherited_used+=(\"$key\"); fi"
        , "      option_arity=\"$(" <> arity <> " \"$scope\" \"$key\")\""
        , "      attached=0; [[ \"$word\" != \"$key\" && \"$word\" == \"$key\"* ]] && attached=1"
        , "      if [[ \"$option_arity\" == required && $attached == 0 && \"$next\" != -- ]]; then expected=\"$key\"; fi"
        , "      if [[ \"$option_arity\" == optional && $attached == 0 && \"$next\" != -- ]]; then"
        , "        next_key=\"$(" <> optionKeyFn <> " \"$scope\" \"$next\")\"; [[ -z \"$next_key\" ]] && expected=\"$key\""
        , "      fi"
        , "      continue"
        , "    fi"
        , "    [[ \"$word\" != -* ]] && positional_index=$((positional_index + 1))"
        , "  done"
        , "  if [[ -n \"$expected\" ]]; then " <> emit <> " \"$scope\" \"$expected\" \"$cur\" \"\"; return 0; fi"
        , "  key=\"$(" <> optionKeyFn <> " \"$scope\" \"$cur\")\""
        , "  if [[ -n \"$key\" && \"$cur\" != \"$key\" && \"$(" <> arity <> " \"$scope\" \"$key\")\" != flag ]]; then"
        , "    local value_prefix prepend; if [[ \"$cur\" == --*=* ]]; then value_prefix=\"${cur#*=}\"; prepend=\"$key=\"; else value_prefix=\"${cur:${#key}}\"; prepend=\"$key\"; fi"
        , "    " <> emit <> " \"$scope\" \"$key\" \"$value_prefix\" \"$prepend\"; return 0"
        , "  fi"
        , "  if (( option_terminated )) || [[ \"$cur\" != -* ]]; then"
        , "    local p_mode; p_mode=\"$(" <> positionalMode <> " \"$scope\" \"$positional_index\")\""
        , "    if [[ \"$p_mode\" != none ]]; then " <> emit <> " \"$scope\" \"@$positional_index\" \"$cur\" \"\"; return 0; fi"
        , "  fi"
        , "  COMPREPLY=()"
        , "  while IFS=$'\\t' read -r candidate candidate_key candidate_group candidate_repeated candidate_kind; do"
        , "    [[ -z \"$candidate\" ]] && continue"
        , "    candidate=\"$(printf '%b' \"$candidate\")\""
        , "    [[ \"$candidate\" != \"$cur\"* ]] && continue"
        , "    if [[ -n \"$candidate_key\" && \"$candidate_repeated\" != 1 ]]; then"
        , "      local already=0; for chosen in \"${used[@]}\"; do [[ \"$chosen\" == \"$candidate_key\" ]] && already=1; done; (( already )) && continue"
        , "    fi"
        , "    if [[ -n \"$candidate_group\" && \"$candidate_group\" != - ]]; then"
        , "      local blocked=0; for chosen in \"${used[@]}\"; do selected_group=\"$(" <> group <> " \"$scope\" \"$chosen\")\"; [[ \"$selected_group\" == \"$candidate_group\" ]] && blocked=1; done; (( blocked )) && continue"
        , "    fi"
        , "    COMPREPLY+=(\"$candidate\")"
        , "  done < <(" <> meta <> " \"$scope\")"
        , "}"
        , emit <> "() {"
        , "  local scope=\"$1\" key=\"$2\" prefix=\"$3\" prepend=\"$4\" mode candidate_encoded match_encoded candidate match prefix_folded match_folded"
        , "  mode=\"$(" <> valueMode <> " \"$scope\" \"$key\")\"; COMPREPLY=()"
        , "  case \"$mode\" in"
        , "    static) while IFS=$'\\t' read -r candidate_encoded match_encoded; do candidate=\"$(printf '%b' \"$candidate_encoded\")\"; match=\"$(printf '%b' \"$match_encoded\")\"; prefix_folded=\"$(printf '%s' \"$prefix\" | tr '[:upper:]' '[:lower:]')\"; match_folded=\"$(printf '%s' \"$match\" | tr '[:upper:]' '[:lower:]')\"; if [[ \"$candidate\" == \"$prefix\"* || \"$match_folded\" == \"$prefix_folded\"* ]]; then COMPREPLY+=(\"$prepend$candidate\"); fi; done < <(" <> values <> " \"$scope\" \"$key\");;"
        , "    files) while IFS= read -r candidate; do COMPREPLY+=(\"$prepend$candidate\"); done < <(compgen -f -- \"$prefix\");;"
        , "    directories) while IFS= read -r candidate; do COMPREPLY+=(\"$prepend$candidate\"); done < <(compgen -d -- \"$prefix\");;"
        ] <> (if mode == RuntimeCallbacks then
          [ "    dynamic) while IFS=$'\\t' read -r candidate_encoded _; do candidate=\"$(printf '%b' \"$candidate_encoded\")\"; COMPREPLY+=(\"$prepend$candidate\"); done < <(" <> runtime <> ");;" ] else []) <>
        [ "  esac"
        , "}"
        , runtime <> "() {"
        , "  " <> bashQuote program <> " __complete \"$COMP_CWORD\" -- \"${COMP_WORDS[@]}\""
        , "}"
        , meta <> "() { case \"$1\" in"
        ] <> concatMap renderBashMetaScope scopes <>
        [ "esac; }"
        , optionKeyFn <> "() { local scope=\"$1\" word=\"$2\" token; case \"$scope|$word\" in"
        ] <> renderBashExactOptionKeyCases scopes <>
        [ "esac; if [[ \"$word\" == --*=* ]]; then token=\"${word%%=*}\"; elif [[ \"$word\" == -??* && \"$word\" != --* ]]; then token=\"${word:0:2}\"; else token=\"$word\"; fi; case \"$scope|$token\" in"
        ] <> renderBashOptionKeyCases scopes <>
        [ "esac; }"
        , nextScope <> "() { case \"$1|$2\" in"
        ] <> renderBashNextScopeCases scopes <>
        [ "esac; }"
        , arity <> "() { case \"$1|$2\" in"
        ] <> renderBashOptionPropertyScopes completionArityText scopes <>
        [ "esac; }"
        , valueMode <> "() { if [[ \"$2\" == @* ]]; then " <> positionalMode <> " \"$1\" \"${2#@}\"; else case \"$1|$2\" in"
        ] <> renderBashOptionPropertyScopes (completionModeText . completionValueSpec) scopes <>
        [ "esac; fi; }"
        , values <> "() { if [[ \"$2\" == @* ]]; then " <> positionalValues <> " \"$1\" \"${2#@}\"; else case \"$1|$2\" in"
        ] <> renderBashValueScopes scopes <>
        [ "esac; fi; }"
        , group <> "() { case \"$1|$2\" in"
        ] <> renderBashOptionPropertyScopes (maybe "" (Text.pack . show) . completionExclusiveGroup) scopes <>
        [ "esac; }"
        , repeated <> "() { case \"$1|$2\" in"
        ] <> renderBashOptionPropertyScopes (boolText . completionRepeated) scopes <>
        [ "esac; }"
        , global <> "() { case \"$1|$2\" in"
        ] <> renderBashOptionPropertyScopes (boolText . completionGlobal) scopes <>
        [ "esac; }"
        , positionalMode <> "() { case \"$1|$2\" in"
        ] <> renderBashPositionalPropertyScopes (completionModeText . completionPositionalSpec) scopes <>
        [ "*) printf '%s' none;; esac; }"
        , positionalValues <> "() { case \"$1|$2\" in"
        ] <> renderBashPositionalValueScopes scopes <>
        [ "esac; }"
        , "complete -F " <> base <> " " <> bashQuote program
        ]
  pure script

renderFishCompletion :: CompletionRenderMode -> Text -> Command m a -> Either ParseIssue Text
renderFishCompletion mode program cmd = do
  validateProgramName program
  let model = completionModel cmd
      base = "__fish_" <> sanitize program
      scopes = completionScopes model
      optionValueCandidates = base <> "_option_value_candidates"
      runtimeCandidates = base <> "_runtime_candidates"
      helpers =
        [ "# fish completion for " <> sanitizeComment program
        , "function " <> base <> "_consumes_value"
        , "    return 1"
        , "end"
        , "function " <> base <> "_required_value_for"
        , "    return 1"
        , "end"
        , "function " <> base <> "_positional_index"
        , "    echo 0"
        , "end"
        , "function " <> base <> "_file_candidates"
        , "    set -l prefix (commandline -ct)"
        , "    for candidate in \"$prefix\"*"
        , "        if test -e \"$candidate\""
        , "            echo \"$candidate\""
        , "        end"
        , "    end"
        , "end"
        , "function " <> base <> "_directory_candidates"
        , "    set -l prefix (commandline -ct)"
        , "    for candidate in \"$prefix\"*/"
        , "        if test -d \"$candidate\""
        , "            echo \"$candidate\""
        , "        end"
        , "    end"
        , "end"
        , "function " <> optionValueCandidates
        , "    switch \"$argv[1]|$argv[2]\""
        ] <> concatMap (renderFishValueCases base) scopes <>
        [ "    end"
        , "end"
        ] <> if mode == RuntimeCallbacks then
          [ "function " <> runtimeCandidates
          , "    set -l words (commandline -cp)"
          , "    " <> fishQuote program <> " __complete (math (count $words) - 1) -- $words"
          , "end"
          ] else []
      scopeFunctions = concatMap (renderFishScopeFunction base) scopes
      linesOut = concatMap (renderFishScopeLines base program optionValueCandidates) scopes
  pure (Text.unlines (helpers <> scopeFunctions <> linesOut))

renderZshCompletion :: CompletionRenderMode -> Text -> Command m a -> Either ParseIssue Text
renderZshCompletion mode program cmd = do
  validateProgramName program
  bash <- renderBashCompletion mode program cmd
  let function = "_" <> sanitize program
      runner = bash <> Text.unlines
        [ "COMP_WORDS=(\"$@\")"
        , "COMP_CWORD=$(($# - 1))"
        , "COMPREPLY=()"
        , "_" <> sanitize program <> "_completion"
        , "printf '%s\\n' \"${COMPREPLY[@]}\""
        ]
      descriptions = uniqueText
        [description | (_, scope) <- completionScopes (completionModel cmd)
        , option <- completionOptions scope
        , Just (CompleteStatic candidates) <- [completionValueSpec option]
        , candidate <- candidates
        , Just description <- [displayDescription candidate]]
  pure (Text.unlines
    ([ "#compdef " <> sanitizeComment program
     , function <> "() {"
     , "  local runner=" <> zshQuote runner
     , "  local output"
     , "  output=\"$(bash -c \"$runner\" -- \"${words[@]}\")\""
     , "  local -a candidates"
     , "  candidates=(\"${(@f)output}\")"
     , "  compadd -- \"${candidates[@]}\""
     , "}"
     , "# _describe values (descriptions are retained in the generated model)"
     ] <> fmap (\description -> "# " <> sanitizeComment description) descriptions))

type CompletionScope m = (Text, CompletionCommand m)

completionScopes :: CompletionCommand m -> [CompletionScope m]
completionScopes = go "root"
 where
  go key model = (key, model) : concat
    [go (if key == "root" then completionCommandName child else key <> "/" <> completionCommandName child) child
    | child <- completionSubcommands model]

renderBashMetaScope :: CompletionScope m -> [Text]
renderBashMetaScope (scope, model) =
  [bashSingleQuote scope <> ") printf '%s\\n' "
    <> Text.unwords (fmap (bashSingleQuote . metaRecord) records) <> ";;"
  | not (null records)]
 where
  records = sortOn metaRecordCandidate
    ([ BashMeta alias (optionKey option) (maybe "" (Text.pack . show) (completionExclusiveGroup option))
        (boolText (completionRepeated option)) "option"
     | option <- completionOptions model, alias <- completionAliases option]
    <> [BashMeta name "" "" "0" "command"
       | child <- completionSubcommands model, name <- completionNames child])

data BashMeta = BashMeta Text Text Text Text Text

metaRecordCandidate :: BashMeta -> Text
metaRecordCandidate (BashMeta candidate _ _ _ _) = candidate

metaRecord :: BashMeta -> Text
metaRecord (BashMeta candidate key group repeated kind) =
  Text.intercalate "\t" [escapeProtocol candidate, key, if Text.null group then "-" else group, repeated, kind]

optionKey :: CompletionOption m -> Text
optionKey option = case completionParseAliases option of
  key : _ -> key
  [] -> ""

renderBashOptionKeyCases :: [CompletionScope m] -> [Text]
renderBashOptionKeyCases scopes =
  [ bashCase (scope <> "|" <> alias) (optionKey option)
  | (scope, model) <- scopes
  , option <- completionOptions model
  , alias <- completionParseAliases option
  ]

renderBashExactOptionKeyCases :: [CompletionScope m] -> [Text]
renderBashExactOptionKeyCases scopes =
  [ bashSingleQuote (scope <> "|" <> alias) <> ") printf '%s' "
      <> bashSingleQuote (optionKey option) <> "; return;;"
  | (scope, model) <- scopes
  , option <- completionOptions model
  , alias <- completionParseAliases option
  ]

renderBashNextScopeCases :: [CompletionScope m] -> [Text]
renderBashNextScopeCases scopes =
  [ bashCase (scope <> "|" <> parseName) childScope
  | (scope, model) <- scopes
  , child <- completionSubcommands model
  , parseName <- completionParseNames child
  , let childScope = if scope == "root" then completionCommandName child
          else scope <> "/" <> completionCommandName child
  ]

renderBashOptionPropertyScopes
  :: (CompletionOption m -> Text) -> [CompletionScope m] -> [Text]
renderBashOptionPropertyScopes property scopes =
  [ bashCase (scope <> "|" <> optionKey option) (property option)
  | (scope, model) <- scopes
  , option <- completionOptions model
  ]

renderBashPositionalPropertyScopes
  :: (CompletionPositional m -> Text) -> [CompletionScope m] -> [Text]
renderBashPositionalPropertyScopes property scopes =
  [ bashCase (scope <> "|" <> Text.pack (show index)) (property positional)
  | (scope, model) <- scopes
  , (index, positional) <- zip [(0 :: Int) ..] (completionPositionals model)
  ]

renderBashValueScopes :: [CompletionScope m] -> [Text]
renderBashValueScopes scopes =
  [ bashValuesCase (scope <> "|" <> optionKey option) spec
  | (scope, model) <- scopes
  , option <- completionOptions model
  , Just spec <- [completionValueSpec option]
  ]

renderBashPositionalValueScopes :: [CompletionScope m] -> [Text]
renderBashPositionalValueScopes scopes =
  [ bashValuesCase (scope <> "|" <> Text.pack (show index)) spec
  | (scope, model) <- scopes
  , (index, positional) <- zip [(0 :: Int) ..] (completionPositionals model)
  , Just spec <- [completionPositionalSpec positional]
  ]

bashValuesCase :: Text -> CompletionSpec m -> Text
bashValuesCase key (CompleteStatic candidates) = bashSingleQuote key <> ") printf '%s\\n' "
  <> Text.unwords (fmap (bashSingleQuote . candidateRecord) candidates) <> ";;"
bashValuesCase key _ = bashSingleQuote key <> ") :;;"

candidateRecord :: CompletionCandidate -> Text
candidateRecord candidate = Text.intercalate "\t"
  [ escapeProtocol (candidateValue candidate)
  , escapeProtocol (maybe (candidateValue candidate) id (Map.lookup "match" (candidateMetadata candidate)))
  ]

bashCase :: Text -> Text -> Text
bashCase key value = bashSingleQuote key <> ") printf '%s' " <> bashSingleQuote value <> ";;"

bashSingleQuote :: Text -> Text
bashSingleQuote value = "'" <> Text.replace "'" "'\\''" value <> "'"

completionArityText :: CompletionOption m -> Text
completionArityText option = case completionArity option of
  CompletionFlag -> "flag"
  CompletionRequired -> "required"
  CompletionOptional -> "optional"

completionModeText :: Maybe (CompletionSpec m) -> Text
completionModeText Nothing = "none"
completionModeText (Just CompleteFiles) = "files"
completionModeText (Just CompleteDirectories) = "directories"
completionModeText (Just (CompleteStatic _)) = "static"
completionModeText (Just (CompleteDynamic _ _)) = "dynamic"

boolText :: Bool -> Text
boolText True = "1"
boolText False = "0"

sanitizeComment :: Text -> Text
sanitizeComment = Text.map (\char -> if char < ' ' || char == '\DEL' then ' ' else char)

renderFishValueCases :: Text -> CompletionScope m -> [Text]
renderFishValueCases base (scope, model) = concat
  [ renderCase (scope <> "|" <> optionKey option) spec
  | option <- completionOptions model
  , Just spec <- [completionValueSpec option]
  ]
 where
  renderCase key spec = ["        case " <> fishQuote key] <> case spec of
    CompleteStatic candidates ->
      ["            echo " <> fishQuote (protocolLine candidate) | candidate <- candidates]
    CompleteFiles -> ["            " <> base <> "_file_candidates"]
    CompleteDirectories -> ["            " <> base <> "_directory_candidates"]
    CompleteDynamic _ _ -> []

renderFishScopeFunction :: Text -> CompletionScope m -> [Text]
renderFishScopeFunction base (scope, _) =
  [ "function " <> fishScopeName base scope
  , "    return 0"
  , "end"
  ]

fishScopeName :: Text -> Text -> Text
fishScopeName base scope = base <> "_scope_" <> sanitize scope

renderFishScopeLines :: Text -> Text -> Text -> CompletionScope m -> [Text]
renderFishScopeLines base program optionValueCandidates (scope, model) =
  fmap renderOption (completionOptions model) <> fmap renderChild (completionSubcommands model)
 where
  condition = fishScopeName base scope
  renderOption option = Text.intercalate " " (filter (not . Text.null)
    [ "complete -c " <> fishQuote program
    , "-n " <> fishQuote condition
    , Text.unwords ["-l " <> Text.drop 2 alias | alias <- completionAliases option, "--" `Text.isPrefixOf` alias]
    , Text.unwords ["-s " <> Text.drop 1 alias | alias <- completionAliases option
        , Text.length alias == 2, "-" `Text.isPrefixOf` alias]
    , Text.unwords ["-o " <> Text.drop 1 alias | alias <- completionAliases option
        , Text.length alias > 2, "-" `Text.isPrefixOf` alias, not ("--" `Text.isPrefixOf` alias)]
    , "-d " <> fishQuote (completionHelp option)
    , if completionArity option == CompletionRequired then "-r" else ""
    , if completionArity option == CompletionOptional && not (isNothing (completionValueSpec option))
        then "-a '(" <> optionValueCandidates <> " " <> fishQuote scope <> " " <> fishQuote (optionKey option) <> ")'"
        else ""
    ])
  renderChild child = "complete -c " <> fishQuote program <> " -f -n " <> fishQuote condition
    <> " -a " <> fishQuote (Text.unwords (completionNames child))
    <> " -d " <> fishQuote (completionCommandHeader child)

validateProgramName :: Text -> Either ParseIssue ()
validateProgramName value
  | Text.null value = Left (SchemaViolation "completion program name must not be empty")
  | Text.any (`elem` ("\n\r\0" :: String)) value = Left (SchemaViolation "completion program name contains an unsafe control character")
  | otherwise = Right ()

normalizeRequest :: CompletionCommand m -> CompletionRequest -> CompletionRequest
normalizeRequest cmd request
  | completionCurrentIndex request > 0
  , first : rest <- completionWords request
  , first `elem` completionParseNames cmd = request { completionWords = rest, completionCurrentIndex = completionCurrentIndex request - 1 }
  | otherwise = request

positionalAt :: Int -> [CompletionPositional m] -> Maybe (CompletionPositional m)
positionalAt index values = case drop index values of
  value : _ -> Just value
  [] -> case reverse values of value : _ | completionPositionalRepeated value -> Just value; _ -> Nothing

dedupeOptions :: [CompletionOption m] -> [CompletionOption m]
dedupeOptions = nubBy (\a b -> completionParseAliases a == completionParseAliases b)

firstJust :: [Maybe a] -> Maybe a
firstJust = foldr (<|>) Nothing

atDefault :: a -> [a] -> Int -> a
atDefault fallback values index = case drop index values of value : _ -> value; [] -> fallback

sanitize :: Text -> Text
sanitize = Text.map (\char -> if isAlphaNum char then char else '_')

bashQuote, zshQuote, fishQuote :: Text -> Text
bashQuote = doubleQuote
zshQuote = doubleQuote
fishQuote value = "'" <> Text.replace "'" "'\\''" value <> "'"

doubleQuote :: Text -> Text
doubleQuote value = "\"" <> Text.concatMap escape value <> "\""
 where
  escape char | char `elem` ("\\\"$`" :: String) = "\\" <> Text.singleton char
              | otherwise = Text.singleton char

assignGroups :: [CompletionExclusiveGroup] -> [CompletionOption m] -> [CompletionOption m]
assignGroups groups = fmap assign
 where
  assign option = option { completionExclusiveGroup = firstGroup 0 option groups }
  firstGroup _ _ [] = Nothing
  firstGroup index option (group : rest)
    | any (`elem` completionExclusiveAliases group) (completionAliases option) = Just index
    | otherwise = firstGroup (index + 1) option rest

visibleAliases :: [OptAlias] -> [OptAlias]
visibleAliases aliases =
  let preferred = [alias | alias <- aliases, not (aliasHidden alias), aliasDeprecated alias == Nothing]
      fallback = [alias | alias <- aliases, not (aliasHidden alias)]
  in if null preferred then fallback else preferred

collapsePositionals :: [[CompletionPositional m]] -> [CompletionPositional m]
collapsePositionals [] = []
collapsePositionals (first : rest)
  | all (samePositionals first) rest = first
  | otherwise = []

samePositionals :: [CompletionPositional m] -> [CompletionPositional m] -> Bool
samePositionals left right = fmap positionalKey left == fmap positionalKey right
 where
  positionalKey value = (completionPositionalMetavar value, completionPositionalRepeated value,
    completionSpecKey (completionPositionalSpec value))

completionSpecKey :: Maybe (CompletionSpec m) -> (Int, [Text], Maybe Bool)
completionSpecKey Nothing = (0, [], Nothing)
completionSpecKey (Just CompleteFiles) = (1, [], Nothing)
completionSpecKey (Just CompleteDirectories) = (2, [], Nothing)
completionSpecKey (Just (CompleteStatic candidates)) = (3, fmap candidateValue candidates, Nothing)
completionSpecKey (Just (CompleteDynamic filterPrefix _)) = (4, [], Just filterPrefix)

filterNotPure :: [Opts m a] -> [Opts m a]
filterNotPure = filter (not . isPure)
 where
  isPure (Pure _) = True
  isPure _ = False

uniqueText :: [Text] -> [Text]
uniqueText = foldl (\values value -> if value `elem` values then values else values <> [value]) []

shortAttached :: Text -> Text -> Bool
shortAttached raw alias = Text.length alias == 2 && "-" `Text.isPrefixOf` alias
  && alias `Text.isPrefixOf` raw && Text.length raw > 2 && not ("--" `Text.isPrefixOf` raw)

attachedPrefix :: CompletionOption m -> Text -> Text
attachedPrefix option raw = case find (\alias -> (alias <> "=") `Text.isPrefixOf` raw) (completionParseAliases option) of
  Just alias -> Text.drop (Text.length alias + 1) raw
  Nothing -> case find (shortAttached raw) (completionParseAliases option) of
    Just alias -> Text.drop (Text.length alias) raw
    Nothing -> ""

safeFileStem :: Text -> Text
safeFileStem value =
  let mapped = Text.strip (Text.map safeChar value)
  in if Text.null mapped || mapped == "." || mapped == ".." then "_" else mapped
 where
  safeChar char
    | char == '/' || char == '\\' || char < ' ' || char == '\DEL' = '_'
    | otherwise = char
