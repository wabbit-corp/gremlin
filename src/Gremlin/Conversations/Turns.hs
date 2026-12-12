{-# LANGUAGE BangPatterns #-}

module Gremlin.Conversations.Turns
  ( maxJsonlLineBytes
  , parseCodexJsonlMeta
  , parseClaudeJsonlLine
  , updateClaudeMeta
  , unwrapAntigravityUserRequest
  , parseAntigravityJsonlLine
  , loadT3ThreadMessages
  , loadT3StructuredTurns
  , parseStructuredTurns
  , classifyUserMessage
  , extractXmlTag
  , extractAllXmlTags
  , stripXmlBlock
  , unwrapXmlTag
  , extractVisibleText
  , extractGremlinPathNeedles
  ) where

import qualified Data.Aeson.KeyMap as KeyMap
import Data.Aeson (Value (..), eitherDecodeStrict', encode)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import Data.Int (Int64)
import Data.List (mapAccumL, nub)
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing, mapMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Vector as Vector
import Gremlin.Conversations.Types
import Gremlin.Database (Database, SqlValue (..), query, tryDatabaseOrIO, withReadOnlyDatabase)
import System.Directory (getFileSize)
import System.IO (IOMode (ReadMode), SeekMode (AbsoluteSeek), hSeek, withBinaryFile)
import System.IO.Error (tryIOError)

maxJsonlLineBytes :: Int
maxJsonlLineBytes = 4 * 1024 * 1024

-- ============================================================================
-- Per-tool JSONL line parsers
-- ============================================================================

parseCodexJsonlMeta :: BS.ByteString -> (Text, Maybe Text, Maybe Text, Text)
parseCodexJsonlMeta rawBytes = case eitherDecodeStrict' rawBytes of
  Right (Object obj) ->
    let recType = fromMaybe "" (lookupStr "type" obj)
        ts = lookupStr "timestamp" obj
        ordTxt = case KeyMap.lookup "ordinal" obj of
          Just (Number n) -> Just (Text.pack (show (round n :: Integer)))
          _ -> Nothing
        (role, bodyTxt) = case KeyMap.lookup "payload" obj of
          Just (Object pObj) ->
            let pType = fromMaybe recType (lookupStr "type" pObj)
            in if pType == "reasoning" || pType == "token_count"
                 then ("thought", "")
                 else
                   let r = case lookupStr "role" pObj of
                         Just roleStr -> normalizeRole roleStr
                         Nothing
                           | "tool" `Text.isInfixOf` pType || "call" `Text.isInfixOf` pType -> "tool"
                           | pType == "user_message" -> "user"
                           | otherwise -> "assistant"
                       rawTxt = extractVisibleText pObj
                   in if r == "user"
                        then case classifyUserMessage rawTxt of
                          UserHarnessSkip -> ("system", "")
                          UserTaskNotification _ summary _ -> ("tool", summary)
                          UserTraceEvent _ body -> ("tool", body)
                          UserCommand cmd -> ("user", cmd)
                          UserPrompt clean -> ("user", clean)
                        else (r, rawTxt)
          _ -> ("assistant", "")
    in (role, ts, ordTxt, bodyTxt)
  _ -> ("assistant", Nothing, Nothing, "")

parseClaudeJsonlLine :: BS.ByteString -> (Text, Maybe Text, Maybe Text, Text)
parseClaudeJsonlLine rawBytes = case eitherDecodeStrict' rawBytes of
  Right (Object obj) ->
    let recType = fromMaybe "" (lookupStr "type" obj)
        ts = lookupStr "timestamp" obj
        recId = lookupStr "uuid" obj `orElseMaybe` lookupStr "messageId" obj
        isMeta = KeyMap.lookup "isMeta" obj == Just (Bool True)
    in if (recType /= "user" && recType /= "assistant") || isMeta
         then ("system", ts, recId, "")
         else
           let (role, bodyTxt) = case KeyMap.lookup "message" obj of
                 Just (Object mObj) ->
                   let isToolResultOnly = hasOnlyToolResults mObj
                       vis = extractVisibleText mObj
                   in if isToolResultOnly
                        then ("tool", vis)
                        else if recType == "user"
                          then case classifyUserMessage vis of
                            UserHarnessSkip -> ("system", "")
                            UserTaskNotification _ summary _ -> ("tool", summary)
                            UserTraceEvent _ body -> ("tool", body)
                            UserCommand cmd -> ("user", cmd)
                            UserPrompt clean -> ("user", clean)
                          else ("assistant", vis)
                 _ -> (if recType == "user" then "user" else "assistant", "")
           in (role, ts, recId, bodyTxt)
  _ -> ("assistant", Nothing, Nothing, "")

-- | Update Claude session metadata across every user/assistant/title record so
-- @last_messaged_at@ and @gitBranch@ stay current across long sessions.
updateClaudeMeta :: ClaudeMetaAcc -> BS.ByteString -> ClaudeMetaAcc
updateClaudeMeta !acc rawBytes
  | not shouldParse =
      if isUserLine || isAssistantLine
        then acc {cmaTurnCount = cmaTurnCount acc + 1}
        else acc
  | otherwise = case eitherDecodeStrict' rawBytes of
      Right (Object obj) ->
        let recType = fromMaybe "" (lookupStr "type" obj)
            ts = lookupStr "timestamp" obj
            newCustomTitle = if recType == "custom-title" then lookupStr "customTitle" obj else Nothing
            newAgentName = if recType == "agent-name" then lookupStr "agentName" obj else Nothing
            newLastPrompt = if recType == "last-prompt" then lookupStr "lastPrompt" obj else Nothing
            isMeta = KeyMap.lookup "isMeta" obj == Just (Bool True)
            firstPrompt = if isJust (cmaFirstPrompt acc) || recType /= "user" || isMeta
              then cmaFirstPrompt acc
              else case KeyMap.lookup "message" obj of
                Just (Object mObj) ->
                  case classifyUserMessage (extractVisibleText mObj) of
                    UserPrompt clean ->
                      let candidate = cleanTitle clean ""
                      in if Text.null candidate then Nothing else Just candidate
                    UserCommand cmd ->
                      let candidate = cleanTitle cmd ""
                      in if Text.null candidate then Nothing else Just candidate
                    _ -> Nothing
                _ -> Nothing
            isMsg = recType == "user" || recType == "assistant"
            msgModel = case KeyMap.lookup "message" obj of
              Just (Object mObj) -> lookupStr "model" mObj
              _ -> Nothing
            isSide = case KeyMap.lookup "isSidechain" obj of
              Just (Bool True) -> True
              _ -> False
            sid = lookupStr "sessionId" obj
            parentSid = if isSide then sid else Nothing
        in acc
            { cmaSessionId = cmaSessionId acc `orElseMaybe` sid
            , cmaCustomTitle = newCustomTitle `orElseMaybe` cmaCustomTitle acc
            , cmaAgentName = newAgentName `orElseMaybe` cmaAgentName acc
            , cmaFirstPrompt = firstPrompt
            , cmaLastPrompt = newLastPrompt `orElseMaybe` cmaLastPrompt acc
            , cmaCreatedAt = cmaCreatedAt acc `orElseMaybe` ts
            , cmaLastMessagedAt = if isMsg then ts `orElseMaybe` cmaLastMessagedAt acc else cmaLastMessagedAt acc
            , cmaBranch = lookupStr "gitBranch" obj `orElseMaybe` cmaBranch acc
            , cmaCwd = lookupStr "cwd" obj `orElseMaybe` cmaCwd acc
            , cmaModel = msgModel `orElseMaybe` cmaModel acc
            , cmaIsSidechain = cmaIsSidechain acc || isSide
            , cmaParentSessionId = cmaParentSessionId acc `orElseMaybe` parentSid
            , cmaTurnCount = cmaTurnCount acc + if isMsg then 1 else 0
            }
      _ -> acc
 where
  isTitleMeta = BS.length rawBytes < 65536 && any (`BS.isInfixOf` rawBytes)
    [ "\"type\":\"custom-title\"", "\"type\": \"custom-title\""
    , "\"type\":\"agent-name\"", "\"type\": \"agent-name\""
    , "\"type\":\"last-prompt\"", "\"type\": \"last-prompt\""
    ]
  isUserLine = BS.isInfixOf "\"type\":\"user\"" rawBytes || BS.isInfixOf "\"type\": \"user\"" rawBytes
  isAssistantLine = BS.isInfixOf "\"type\":\"assistant\"" rawBytes || BS.isInfixOf "\"type\": \"assistant\"" rawBytes
  isSideLine = not (cmaIsSidechain acc) &&
    (BS.isInfixOf "\"isSidechain\":true" rawBytes || BS.isInfixOf "\"isSidechain\": true" rawBytes)
  -- Always parse user/assistant lines (bounded to 512 KiB for safety) so
  -- last_messaged_at and gitBranch never freeze after the opening turns.
  shouldParse =
    isTitleMeta
      || isSideLine
      || ((isUserLine || isAssistantLine) && BS.length rawBytes <= 512 * 1024)

unwrapAntigravityUserRequest :: Text -> Text
unwrapAntigravityUserRequest raw =
  case extractXmlTag "USER_REQUEST" raw of
    Just inner -> Text.strip inner
    Nothing ->
      let stripped = stripXmlBlock "CONTEXT_SUMMARY"
            (stripXmlBlock "ADDITIONAL_METADATA"
              (stripXmlBlock "SYSTEM_MESSAGE" raw))
      in Text.strip stripped

-- | Parse one Antigravity @transcript.jsonl@ record. Combines visible
-- assistant @content@ AND @tool_calls@ (when both exist) so mentions inside
-- tool calls are never dropped. Never indexes @thinking@.
parseAntigravityJsonlLine :: BS.ByteString -> (Text, Maybe Text, Maybe Text, Text)
parseAntigravityJsonlLine rawBytes = case eitherDecodeStrict' rawBytes of
  Right (Object obj) ->
    let recType = fromMaybe "" (lookupStr "type" obj)
        ts = lookupStr "created_at" obj
        stepTxt = case KeyMap.lookup "step_index" obj of
          Just (Number n) -> Just (Text.pack (show (round n :: Integer)))
          _ -> Nothing
    in case recType of
         "USER_INPUT" ->
           let raw = fromMaybe "" (lookupStr "content" obj)
               clean = unwrapAntigravityUserRequest raw
           in if Text.null clean then ("system", ts, stepTxt, "") else ("user", ts, stepTxt, clean)
         "PLANNER_RESPONSE" ->
           let ans = fromMaybe "" (lookupStr "content" obj)
               tcTxt = case KeyMap.lookup "tool_calls" obj of
                 Just (Array arr) | Vector.null arr -> ""
                 Just Null -> ""
                 Just v -> decodeLenient (LBS.toStrict (encode v))
                 Nothing -> ""
           in case (Text.null ans, Text.null tcTxt) of
                (False, True) -> ("assistant", ts, stepTxt, ans)
                (False, False) -> ("assistant", ts, stepTxt, ans <> "\n" <> tcTxt)
                (True, False) -> ("tool", ts, stepTxt, tcTxt)
                (True, True) -> ("thought", ts, stepTxt, "")
         "GENERIC" ->
           let out = fromMaybe "" (lookupStr "content" obj)
           in if Text.null out then ("system", ts, stepTxt, "") else ("tool", ts, stepTxt, out)
         _ -> ("system", ts, stepTxt, "")
  _ -> ("system", Nothing, Nothing, "")

-- ============================================================================
-- T3 SQLite message loading (explicit error propagation; never wipe on fault)
-- ============================================================================

loadT3ThreadMessages :: Database -> Bool -> Text -> IO (Either Text [(Text, Text, Maybe Text, Text)])
loadT3ThreadMessages t3Db preferV2 tid = do
  tblRes <- tryDatabaseOrIO (query t3Db "SELECT name FROM sqlite_master WHERE type='table'" [])
  case tblRes of
    Left err -> pure (Left err)
    Right tblRows -> do
      let tables = Set.fromList [n | [SqlText n] <- tblRows]
          hasV2 = preferV2 && Set.member "orchestration_v2_projection_messages" tables
          hasV1 = Set.member "projection_thread_messages" tables
      v2Res <- if hasV2
        then tryDatabaseOrIO $ query t3Db
          ("SELECT message_id,role,created_at,payload_json,COALESCE(search_text,'') " <>
           "FROM orchestration_v2_projection_messages WHERE thread_id=? ORDER BY created_at ASC, message_id ASC")
          [SqlText tid]
        else pure (Right [])
      case v2Res of
        Left err -> pure (Left err)
        Right v2Rows
          | not (null v2Rows) -> pure (Right (mapMaybe parseV2Msg v2Rows))
          | not hasV1 -> pure (Right [])
          | otherwise -> do
              v1Res <- tryDatabaseOrIO $ query t3Db
                ("SELECT message_id,role,created_at,text " <>
                 "FROM projection_thread_messages WHERE thread_id=? ORDER BY created_at ASC, message_id ASC")
                [SqlText tid]
              pure $ case v1Res of
                Left err -> Left err
                Right v1Rows -> Right
                  [ (mid, normalizeRole role, nonEmptyText crAt, txt)
                  | [SqlText mid, SqlText role, SqlText crAt, SqlText txt] <- v1Rows
                  , not (Text.null (Text.strip txt))
                  ]
 where
  parseV2Msg [SqlText mid, SqlText role, SqlText crAt, SqlText payloadJson, SqlText searchTxt] =
    let mTxt = case eitherDecodeStrict' (Text.encodeUtf8 payloadJson) of
          Right (Object o) -> lookupStr "text" o `orElseMaybe` nonEmptyText (extractVisibleText o)
          _ -> Nothing
        bodyTxt = fromMaybe searchTxt mTxt
    in if Text.null (Text.strip bodyTxt) then Nothing else Just (mid, normalizeRole role, nonEmptyText crAt, bodyTxt)
  parseV2Msg _ = Nothing

loadT3StructuredTurns :: FilePath -> Text -> Maybe (Text, Text) -> [Text] -> IO [ConversationTurn]
loadT3StructuredTurns t3DbPath tid maybeTarget extraNeedles = do
  res <- tryDatabaseOrIO $ withReadOnlyDatabase t3DbPath $ \t3Db ->
    loadT3ThreadMessages t3Db True tid
  pure $ case res of
    Right (Right msgs) ->
      let targetNeedles = buildTargetNeedles maybeTarget extraNeedles
          matches txt =
            let lo = Text.toLower txt
            in any (`Text.isInfixOf` lo) targetNeedles
          step (done, cur) (_, role, ts, body)
            | role == "user" =
                let done' = if hasTurnContent cur then cur : done else done
                    fresh = emptyTurnBuilder
                      { tbTriggerKind = "user"
                      , tbUserPrompt = Just body
                      , tbUserAt = ts
                      , tbMatched = matches body
                      }
                in (done', fresh)
            | role == "assistant" =
                let cur' = cur
                      { tbAssistantParts = body : tbAssistantParts cur
                      , tbAssistantAt = ts `orElseMaybe` tbAssistantAt cur
                      , tbMatched = tbMatched cur || matches body
                      }
                in (done, cur')
            | otherwise =
                let cur' = cur
                      { tbTools = (role, truncateToolText body) : tbTools cur
                      , tbMatched = tbMatched cur || matches body
                      }
                in (done, cur')
          (doneRev, lastCur) = foldl' step ([], emptyTurnBuilder) msgs
          builders = reverse (if hasTurnContent lastCur then lastCur : doneRev else doneRev)
      in [finalizeTurn idx tb | (idx, tb) <- zip [1 :: Int ..] builders]
    _ -> []

-- ============================================================================
-- XML prompt classification (strictly balanced tags; never truncates prose)
-- ============================================================================

classifyUserMessage :: Text -> ClassifiedUserMsg
classifyUserMessage raw =
  let stripped0 = stripXmlBlock "system-reminder" (stripXmlBlock "local-command-caveat" raw)
      stripped = Text.strip (unwrapXmlTag "pasted_content" stripped0)
  in if Text.null stripped
       then UserHarnessSkip
       else if "<environment_context>" `Text.isPrefixOf` stripped
            || "# AGENTS.md instructions" `Text.isPrefixOf` stripped
            || "<INSTRUCTIONS>" `Text.isPrefixOf` stripped
            || "<permissions instructions>" `Text.isPrefixOf` stripped
         then UserHarnessSkip
       else if isJust (extractXmlTag "task-notification" stripped)
         then decodeTaskNotification stripped
       else if "<subagent_notification>" `Text.isPrefixOf` stripped
         then
           let inner = fromMaybe stripped (extractXmlTag "subagent_notification" stripped)
           in UserTaskNotification (Just "subagent") (Text.strip inner) Nothing
       else if "<turn_aborted>" `Text.isPrefixOf` stripped
         then
           let inner = fromMaybe "Turn aborted" (extractXmlTag "turn_aborted" stripped)
           in UserTraceEvent "turn-aborted" (Text.strip inner)
       else if "<local-command-stdout>" `Text.isPrefixOf` stripped
         then case extractXmlTag "local-command-stdout" stripped of
           Just inner | not (Text.null (Text.strip inner)) -> UserTraceEvent "local-command" (Text.strip inner)
           _ -> UserHarnessSkip
       else if ("<command-name>" `Text.isPrefixOf` stripped || "<command-message>" `Text.isPrefixOf` stripped)
            && (isJust (extractXmlTag "command-name" stripped) || isJust (extractXmlTag "command-message" stripped))
         then
           let cmdName = fromMaybe "" (extractXmlTag "command-name" stripped `orElseMaybe`
                 fmap ("/" <>) (extractXmlTag "command-message" stripped))
               cmdArgs = fromMaybe "" (extractXmlTag "command-args" stripped)
               combined = Text.strip (cmdName <> if Text.null (Text.strip cmdArgs) then "" else " " <> Text.strip cmdArgs)
           in if Text.null combined then UserHarnessSkip else UserCommand combined
       else UserPrompt stripped

decodeTaskNotification :: Text -> ClassifiedUserMsg
decodeTaskNotification txt =
  let blocks = extractAllXmlTags "task-notification" txt
      outside = Text.strip (stripXmlBlock "task-notification" txt)
      renderBlock blk =
        let mStatus = Text.strip <$> extractXmlTag "status" blk
            mTaskId = Text.strip <$> extractXmlTag "task-id" blk
            mSummary = Text.strip <$> extractXmlTag "summary" blk
            mResult = Text.strip <$> extractXmlTag "result" blk
            metaParts = catMaybes
              [ mStatus
              , fmap ("task " <>) mTaskId
              ]
            metaTxt = if null metaParts then Nothing else Just (Text.intercalate " · " metaParts)
            summary = fromMaybe (fromMaybe "Background task update" mResult) mSummary
            extraDetail = case mResult of
              Just r | not (Text.null r) && Just r /= mSummary -> Just (truncateToolText r)
              _ -> Nothing
        in (metaTxt, summary, extraDetail)
  in case map renderBlock blocks of
       [(mMeta, summary, mDetail)] ->
         let body = if Text.null outside then summary else summary <> "\n\n" <> outside
         in UserTaskNotification mMeta body mDetail
       manyBlocks@(_:_) ->
         let summaries = [maybe "" (\m -> "[" <> m <> "] ") mMeta <> s | (mMeta, s, _) <- manyBlocks]
             body = Text.intercalate "\n" summaries <> if Text.null outside then "" else "\n\n" <> outside
             metaTxt = Just (Text.pack (show (length manyBlocks)) <> " tasks")
         in UserTaskNotification metaTxt body Nothing
       [] -> UserTaskNotification Nothing txt Nothing

extractXmlTag :: Text -> Text -> Maybe Text
extractXmlTag tag hay =
  let openTok = "<" <> tag <> ">"
      closeTok = "</" <> tag <> ">"
      (_, afterOpen) = Text.breakOn openTok hay
  in if Text.null afterOpen
       then Nothing
       else
         let innerAndRest = Text.drop (Text.length openTok) afterOpen
             (inner, rest) = Text.breakOn closeTok innerAndRest
         in if Text.null rest then Nothing else Just inner

extractAllXmlTags :: Text -> Text -> [Text]
extractAllXmlTags tag = go
 where
  openTok = "<" <> tag <> ">"
  closeTok = "</" <> tag <> ">"
  go s =
    let (_, afterOpen) = Text.breakOn openTok s
    in if Text.null afterOpen
         then []
         else
           let innerAndRest = Text.drop (Text.length openTok) afterOpen
               (inner, rest) = Text.breakOn closeTok innerAndRest
           in if Text.null rest
                then []
                else inner : go (Text.drop (Text.length closeTok) rest)

-- | Strip balanced @<tag ...>...</tag>@ blocks. Leaves unclosed tags intact so
-- user prose or code mentioning @<system-reminder>@ is never truncated.
stripXmlBlock :: Text -> Text -> Text
stripXmlBlock tag = go
 where
  openPrefix = "<" <> tag
  closeTok = "</" <> tag <> ">"
  go s =
    let (before, after) = Text.breakOn openPrefix s
    in if Text.null after
         then s
         else
           let afterPrefix = Text.drop (Text.length openPrefix) after
               validOpen = case Text.uncons afterPrefix of
                 Just (c, _) -> c == '>' || c == ' ' || c == '\t' || c == '\n' || c == '\r'
                 Nothing -> False
           in if not validOpen
                then before <> openPrefix <> go afterPrefix
                else
                  let (_, afterClose) = Text.breakOn closeTok afterPrefix
                  in if Text.null afterClose
                       then before <> openPrefix <> go afterPrefix
                       else before <> go (Text.drop (Text.length closeTok) afterClose)

unwrapXmlTag :: Text -> Text -> Text
unwrapXmlTag tag = go
 where
  openPrefix = "<" <> tag
  closeTok = "</" <> tag <> ">"
  go s =
    let (before, after) = Text.breakOn openPrefix s
    in if Text.null after
         then s
         else
           let (_, gtRest) = Text.breakOn ">" after
           in if Text.null gtRest
                then s
                else
                  let innerAndRest = Text.drop 1 gtRest
                      (inner, afterClose) = Text.breakOn closeTok innerAndRest
                  in if Text.null afterClose
                       then s
                       else before <> inner <> go (Text.drop (Text.length closeTok) afterClose)

-- ============================================================================
-- Structured Turn Viewer (JSONL)
-- ============================================================================

hasTurnContent :: TurnBuilder -> Bool
hasTurnContent tb =
  isJust (tbUserPrompt tb) || not (null (tbAssistantParts tb)) ||
  not (null (tbThoughts tb)) || not (null (tbTools tb))

finalizeTurn :: Int -> TurnBuilder -> ConversationTurn
finalizeTurn idx tb =
  let ansParts = reverse (tbAssistantParts tb)
      answer = case filter (not . Text.null) ansParts of
        [] -> Nothing
        parts -> Just (Text.intercalate "\n\n" parts)
  in ConversationTurn
      { ctIndex = idx
      , ctTriggerKind = tbTriggerKind tb
      , ctTriggerMeta = tbTriggerMeta tb
      , ctUserPrompt = tbUserPrompt tb
      , ctUserAt = tbUserAt tb
      , ctThoughts = reverse (tbThoughts tb)
      , ctToolCalls = reverse (tbTools tb)
      , ctAssistantAnswer = answer
      , ctAssistantAt = tbAssistantAt tb
      , ctMatchesTarget = tbMatched tb
      , ctLaunched = reverse (tbLaunched tb)
      }

firstLaunchesOnly :: [ConversationTurn] -> [ConversationTurn]
firstLaunchesOnly = snd . mapAccumL step Set.empty
 where
  step seen turn =
    let fresh = nub (filter (`Set.notMember` seen) (ctLaunched turn))
    in (foldr Set.insert seen fresh, turn {ctLaunched = fresh})

-- | Extract @gremlin:/...@ virtual doc paths from a mention snippet so turn
-- highlighting matches documents referenced by virtual path as well as by ID.
extractGremlinPathNeedles :: Text -> [Text]
extractGremlinPathNeedles = nub . go
 where
  go txt = case Text.breakOn "gremlin:/" txt of
    (_, rest) | Text.null rest -> []
    (_, rest) ->
      let (rawTok, afterTok) = Text.span (\c -> not (c `elem` (" \t\r\n<>\"'()[]{}`" :: String))) rest
          cleaned = Text.dropWhileEnd (`elem` (".,;:!?" :: String)) (fst (Text.breakOn "#" rawTok))
          more = go afterTok
      in if Text.length cleaned > 9 then Text.toLower cleaned : more else more

buildTargetNeedles :: Maybe (Text, Text) -> [Text] -> [Text]
buildTargetNeedles maybeTarget extraNeedles =
  let base = case maybeTarget of
        Nothing -> []
        Just (tType, tId) ->
          let lower = Text.toLower tId
              minL = if tType == "commit" then 7 else 8
          in if "gremlin:/" `Text.isPrefixOf` lower
               then [lower]
               else [Text.take minL lower | Text.length lower >= minL]
  in nub (base <> map Text.toLower extraNeedles)

parseStructuredTurns
  :: Text -> FilePath -> Maybe Int64 -> Maybe (Text, Text) -> [Text] -> [(Text, BS.ByteString)] -> Bool
  -> IO ([ConversationTurn], Bool, Bool)
parseStructuredTurns source fpath targetOff maybeTarget extraNeedles launchNeedles showAll = do
  sizeRes <- tryIOError (fromIntegral <$> getFileSize fpath :: IO Int64)
  let fileSize = either (const 0) id sizeRes
      largeFile = not showAll && fileSize > 4 * 1024 * 1024
  case (largeFile, targetOff) of
    (True, Just off) -> do
      let winRadius = 2 * 1024 * 1024 :: Int64
          winStart = max 0 (off - winRadius)
          winEnd = min fileSize (off + winRadius)
      turns <- scanRange winStart (Just winEnd)
      if any ctMatchesTarget turns
        then pure (turns, winStart > 0, winEnd < fileSize)
        else do
          fullTurns <- scanRange 0 Nothing
          pure (fullTurns, False, False)
    (True, Nothing) | isNothing maybeTarget -> do
      let tailWin = 2 * 1024 * 1024 :: Int64
          winStart = max 0 (fileSize - tailWin)
      turns <- scanRange winStart Nothing
      if not (null turns)
        then pure (turns, winStart > 0, False)
        else do
          let wideStart = max 0 (fileSize - 8 * 1024 * 1024)
          wideTurns <- if wideStart < winStart then scanRange wideStart Nothing else pure []
          if not (null wideTurns)
            then pure (wideTurns, wideStart > 0, False)
            else do
              fullTurns <- scanRange 0 Nothing
              pure (fullTurns, False, False)
    _ -> do
      fullTurns <- scanRange 0 Nothing
      pure (fullTurns, False, False)
 where
  chunkSize = 65536
  targetNeedles = buildTargetNeedles maybeTarget extraNeedles

  textMentionsTarget txt =
    let lowerTxt = Text.toLower txt
    in any (`Text.isInfixOf` lowerTxt) targetNeedles

  scanRange startOff maybeEndOff = do
    res <- tryIOError $ withBinaryFile fpath ReadMode $ \handle -> do
      if startOff > 0
        then do
          hSeek handle AbsoluteSeek (fromIntegral startOff)
          skipPartialLine handle startOff maybeEndOff
        else streamTurnLoop handle 0 maybeEndOff BS.empty [] emptyTurnBuilder
    pure $ case res of
      Left _ -> []
      Right builders -> firstLaunchesOnly
        [ finalizeTurn idx tb
        | (idx, tb) <- zip [1 :: Int ..] builders
        ]

  skipPartialLine handle !off maybeEnd = do
    chunk <- BS.hGet handle chunkSize
    if BS.null chunk
      then pure []
      else case BS.elemIndex 10 chunk of
        Nothing ->
          let !nextOff = off + fromIntegral (BS.length chunk)
          in case maybeEnd of
               Just endOff | nextOff >= endOff -> pure []
               _ -> skipPartialLine handle nextOff maybeEnd
        Just nlIdx ->
          let afterNl = BS.drop (nlIdx + 1) chunk
              !nextOff = off + fromIntegral (nlIdx + 1)
          in drain handle nextOff maybeEnd afterNl [] emptyTurnBuilder

  streamTurnLoop handle !lineOff maybeEnd !pending !done !cur = do
    let pastEnd = case maybeEnd of
          Just endOff -> lineOff >= endOff
          Nothing -> False
    if pastEnd
      then pure (reverse (if hasTurnContent cur then cur : done else done))
      else do
        chunk <- BS.hGet handle chunkSize
        if BS.null chunk
          then do
            let (!done', !cur') = if BS.null pending
                  then (done, cur)
                  else applyLine lineOff (stripCR pending) done cur
                finalList = if hasTurnContent cur' then cur' : done' else done'
            pure (reverse finalList)
          else
            let combined = if BS.null pending then chunk else pending <> chunk
            in if BS.length combined > maxJsonlLineBytes && not (BS.elem 10 combined)
                 then skipOversized handle (lineOff + fromIntegral (BS.length combined)) maybeEnd done cur
                 else drain handle lineOff maybeEnd combined done cur

  skipOversized handle !off maybeEnd !done !cur = do
    chunk <- BS.hGet handle chunkSize
    if BS.null chunk
      then pure (reverse (if hasTurnContent cur then cur : done else done))
      else case BS.elemIndex 10 chunk of
        Nothing -> skipOversized handle (off + fromIntegral (BS.length chunk)) maybeEnd done cur
        Just nlIdx -> drain handle (off + fromIntegral (nlIdx + 1)) maybeEnd (BS.drop (nlIdx + 1) chunk) done cur

  drain handle !lineOff maybeEnd !buf !done !cur =
    case BS.elemIndex 10 buf of
      Nothing -> streamTurnLoop handle lineOff maybeEnd buf done cur
      Just nlIdx ->
        let rawLine = stripCR (BS.take nlIdx buf)
            afterNl = BS.drop (nlIdx + 1) buf
            !nextOff = lineOff + fromIntegral (nlIdx + 1)
            (!done', !cur') = applyLine lineOff rawLine done cur
        in case maybeEnd of
             Just endOff | nextOff >= endOff ->
               pure (reverse (if hasTurnContent cur' then cur' : done' else done'))
             _ -> drain handle nextOff maybeEnd afterNl done' cur'

  stripCR bs = case BS.unsnoc bs of
    Just (prefix, 13) -> prefix
    _ -> bs

  -- Fast raw-byte pre-filter skips non-turn JSONL lines without JSON parsing.
  -- Top-level @isMeta@ is checked strictly post-parse in @applyClaudeTurnLine@
  -- so assistant turns discussing @"isMeta":true@ inside tool payloads are kept.
  mightBeTurnLine rawLine
    | source == "claude" =
        BS.isInfixOf "\"type\":\"user\"" rawLine || BS.isInfixOf "\"type\": \"user\"" rawLine ||
        BS.isInfixOf "\"type\":\"assistant\"" rawLine || BS.isInfixOf "\"type\": \"assistant\"" rawLine
    | source == "codex" =
        BS.isInfixOf "\"type\":\"response_item\"" rawLine || BS.isInfixOf "\"type\": \"response_item\"" rawLine ||
        BS.isInfixOf "\"type\":\"event_msg\"" rawLine || BS.isInfixOf "\"type\": \"event_msg\"" rawLine
    | source == "antigravity" =
        BS.isInfixOf "\"type\":\"USER_INPUT\"" rawLine || BS.isInfixOf "\"type\": \"USER_INPUT\"" rawLine ||
        BS.isInfixOf "\"type\":\"PLANNER_RESPONSE\"" rawLine || BS.isInfixOf "\"type\": \"PLANNER_RESPONSE\"" rawLine ||
        BS.isInfixOf "\"type\":\"GENERIC\"" rawLine || BS.isInfixOf "\"type\": \"GENERIC\"" rawLine
    | otherwise = True

  launchLineHints
    | source == "claude" = ["agentId"]
    | source == "codex" = ["agent_thread_id", "spawn"]
    | source == "antigravity" = ["invoke_subagent", "conversationId"]
    | otherwise = []

  launchedOnLine rawLine
    | null launchNeedles || not (any (`BS.isInfixOf` rawLine) launchLineHints) = []
    | otherwise = [cid | (cid, needle) <- launchNeedles, needle `BS.isInfixOf` rawLine]

  applyLine !lineOff rawLine !done !cur
    | BS.null rawLine = (done, cur)
    | otherwise =
        let offHit = targetOff == Just lineOff
            (!done', !cur') =
              if not (mightBeTurnLine rawLine) then (done, cur)
              else case source of
                "claude" -> applyClaudeTurnLine offHit rawLine done cur
                "codex" -> applyCodexTurnLine offHit rawLine done cur
                "antigravity" -> applyAntigravityTurnLine offHit rawLine done cur
                _ -> (done, cur)
            launched = launchedOnLine rawLine
        in if not offHit && null launched
             then (done', cur')
             else
               (done', cur' {tbMatched = tbMatched cur' || offHit, tbLaunched = reverse launched <> tbLaunched cur'})

  applyUserInput offHit ts rawUserText tools done cur =
    let rawHit = offHit || textMentionsTarget rawUserText || any (\(_, out) -> textMentionsTarget out) tools
    in if Text.null rawUserText
         then
           let cur' = cur
                 { tbTools = reverse tools <> tbTools cur
                 , tbMatched = tbMatched cur || rawHit
                 }
           in (done, cur')
         else case classifyUserMessage rawUserText of
           UserHarnessSkip ->
             let cur' = if null tools then cur
                        else cur {tbTools = reverse tools <> tbTools cur, tbMatched = tbMatched cur || rawHit}
             in (done, cur')
           UserTraceEvent lbl body ->
             let cur' = cur
                   { tbTools = (lbl, truncateToolText body) : reverse tools <> tbTools cur
                   , tbMatched = tbMatched cur || rawHit
                   }
             in (done, cur')
           UserTaskNotification mMeta summary mDetail ->
             let extraTools = maybe [] (\d -> [("task-result", d)]) mDetail <> reverse tools
             in if null (tbAssistantParts cur) && hasTurnContent cur
                  then
                    let noteLabel = maybe "task-notification" ("task-notification · " <>) mMeta
                        cur' = cur
                          { tbTools = (noteLabel, summary) : extraTools <> tbTools cur
                          , tbMatched = tbMatched cur || rawHit
                          }
                    in (done, cur')
                  else
                    let done' = if hasTurnContent cur then cur : done else done
                        fresh = emptyTurnBuilder
                          { tbTriggerKind = "task-notification"
                          , tbTriggerMeta = mMeta
                          , tbUserPrompt = Just summary
                          , tbUserAt = ts
                          , tbTools = extraTools
                          , tbMatched = rawHit
                          }
                    in (done', fresh)
           UserCommand cmdTxt ->
             let done' = if hasTurnContent cur then cur : done else done
                 fresh = emptyTurnBuilder
                   { tbTriggerKind = "command"
                   , tbUserPrompt = Just cmdTxt
                   , tbUserAt = ts
                   , tbTools = reverse tools
                   , tbMatched = rawHit
                   }
             in (done', fresh)
           UserPrompt cleanTxt ->
             let done' = if hasTurnContent cur then cur : done else done
                 fresh = emptyTurnBuilder
                   { tbTriggerKind = "user"
                   , tbUserPrompt = Just cleanTxt
                   , tbUserAt = ts
                   , tbTools = reverse tools
                   , tbMatched = rawHit
                   }
             in (done', fresh)

  applyClaudeTurnLine offHit rawLine done cur = case eitherDecodeStrict' rawLine of
    Right (Object obj) ->
      let recType = fromMaybe "" (lookupStr "type" obj)
          ts = lookupStr "timestamp" obj
          isMeta = KeyMap.lookup "isMeta" obj == Just (Bool True)
      in case recType of
           "user" | isMeta -> (done, cur)
           "user" -> case KeyMap.lookup "message" obj of
             Just (Object mObj) ->
               let (texts, _, tools) = splitClaudeMessageBlocks mObj
                   userText = Text.strip (Text.intercalate "\n\n" texts)
               in applyUserInput offHit ts userText tools done cur
             _ -> (done, cur)
           "assistant" -> case KeyMap.lookup "message" obj of
             Just (Object mObj) ->
               let (texts, thoughts, tools) = splitClaudeMessageBlocks mObj
                   ansText = Text.strip (Text.intercalate "\n\n" texts)
                   hit = offHit || textMentionsTarget ansText || any (\(_, out) -> textMentionsTarget out) tools
                   cur' = cur
                     { tbThoughts = reverse thoughts <> tbThoughts cur
                     , tbTools = reverse tools <> tbTools cur
                     , tbAssistantParts = if Text.null ansText then tbAssistantParts cur else ansText : tbAssistantParts cur
                     , tbAssistantAt = ts `orElseMaybe` tbAssistantAt cur
                     , tbMatched = tbMatched cur || hit
                     }
               in (done, cur')
             _ -> (done, cur)
           _ -> (done, cur)
    _ -> (done, cur)

  applyCodexTurnLine offHit rawLine done cur = case eitherDecodeStrict' rawLine of
    Right (Object obj) ->
      let ts = lookupStr "timestamp" obj
      in case KeyMap.lookup "payload" obj of
           Just (Object pObj) ->
             let pType = fromMaybe "" (lookupStr "type" pObj)
                 role = fromMaybe "" (lookupStr "role" pObj)
             in case pType of
                  "reasoning" ->
                    let summaryTxt = extractReasoningSummary pObj
                        cur' = if Text.null summaryTxt then cur
                               else cur {tbThoughts = summaryTxt : tbThoughts cur}
                    in (done, cur')
                  "message" | role == "user" ->
                    applyUserInput offHit ts (Text.strip (extractVisibleText pObj)) [] done cur
                  "message" | role == "assistant" ->
                    let ansText = Text.strip (extractVisibleText pObj)
                        hit = offHit || textMentionsTarget ansText
                        cur' = if Text.null ansText then cur
                               else cur
                                 { tbAssistantParts = ansText : tbAssistantParts cur
                                 , tbAssistantAt = ts `orElseMaybe` tbAssistantAt cur
                                 , tbMatched = tbMatched cur || hit
                                 }
                    in (done, cur')
                  "user_message" ->
                    applyUserInput offHit ts (Text.strip (extractVisibleText pObj)) [] done cur
                  _ | "call" `Text.isInfixOf` pType || "tool" `Text.isInfixOf` pType ->
                    let toolName = fromMaybe pType (lookupStr "name" pObj)
                        toolBody = truncateToolText (extractVisibleText pObj)
                        hit = offHit || textMentionsTarget toolBody
                        cur' = if Text.null toolBody then cur
                               else cur
                                 { tbTools = (toolName, toolBody) : tbTools cur
                                 , tbMatched = tbMatched cur || hit
                                 }
                    in (done, cur')
                  _ -> (done, cur)
           _ -> (done, cur)
    _ -> (done, cur)

  applyAntigravityTurnLine offHit rawLine done cur = case eitherDecodeStrict' rawLine of
    Right (Object obj) ->
      let recType = fromMaybe "" (lookupStr "type" obj)
          ts = lookupStr "created_at" obj
      in case recType of
           "USER_INPUT" ->
             let raw = fromMaybe "" (lookupStr "content" obj)
             in case extractXmlTag "USER_REQUEST" raw of
                  Just inner ->
                    let clean = Text.strip inner
                    in if Text.null clean then (done, cur)
                       else
                         let done' = if hasTurnContent cur then cur : done else done
                             fresh = emptyTurnBuilder
                               { tbTriggerKind = "user"
                               , tbUserPrompt = Just clean
                               , tbUserAt = ts
                               , tbMatched = offHit || textMentionsTarget clean
                               }
                         in (done', fresh)
                  Nothing ->
                    case extractXmlTag "SYSTEM_MESSAGE" raw of
                      Just sysInner ->
                        let summary = cleanTitle sysInner "System notification"
                        in if null (tbAssistantParts cur) && hasTurnContent cur
                             then (done, cur {tbTools = ("system-message", truncateToolText sysInner) : tbTools cur, tbMatched = tbMatched cur || offHit})
                             else
                               let done' = if hasTurnContent cur then cur : done else done
                                   fresh = emptyTurnBuilder
                                     { tbTriggerKind = "task-notification"
                                     , tbTriggerMeta = Just "system"
                                     , tbUserPrompt = Just summary
                                     , tbUserAt = ts
                                     , tbMatched = offHit || textMentionsTarget summary
                                     }
                               in (done', fresh)
                      Nothing ->
                        let clean = unwrapAntigravityUserRequest raw
                        in if Text.null clean then (done, cur)
                           else applyUserInput offHit ts clean [] done cur
           "PLANNER_RESPONSE" ->
             let mThought = lookupStr "thinking" obj
                 mAns = lookupStr "content" obj
                 toolList = case KeyMap.lookup "tool_calls" obj of
                   Just (Array arr) -> mapMaybe parseAgToolCall (Vector.toList arr)
                   _ -> []
                 hit = offHit || maybe False textMentionsTarget mAns || any (\(_, b) -> textMentionsTarget b) toolList
                 cur' = cur
                   { tbThoughts = maybe (tbThoughts cur) (\th -> truncateToolText th : tbThoughts cur) mThought
                   , tbTools = reverse toolList <> tbTools cur
                   , tbAssistantParts = maybe (tbAssistantParts cur) (: tbAssistantParts cur) mAns
                   , tbAssistantAt = if isJust mAns then ts `orElseMaybe` tbAssistantAt cur else tbAssistantAt cur
                   , tbMatched = tbMatched cur || hit
                   }
             in (done, cur')
           "GENERIC" ->
             case lookupStr "content" obj of
               Just out ->
                 let body = truncateToolText out
                     hit = offHit || textMentionsTarget out
                 in (done, cur {tbTools = ("tool_output", body) : tbTools cur, tbMatched = tbMatched cur || hit})
               Nothing -> (done, cur)
           _ -> (done, cur)
    _ -> (done, cur)

  parseAgToolCall (Object o) =
    let nm = fromMaybe "tool" (lookupStr "name" o `orElseMaybe` lookupStr "tool" o)
        args = case KeyMap.lookup "arguments" o `orElseMaybe` KeyMap.lookup "args" o `orElseMaybe` KeyMap.lookup "input" o of
          Just (String s) -> truncateToolText s
          Just v -> truncateToolText (decodeLenient (LBS.toStrict (encode v)))
          Nothing -> ""
    in Just (nm, args)
  parseAgToolCall _ = Nothing

splitClaudeMessageBlocks :: KeyMap.KeyMap Value -> ([Text], [Text], [(Text, Text)])
splitClaudeMessageBlocks mObj = case KeyMap.lookup "content" mObj of
  Just (String t) ->
    let s = Text.strip t
    in if Text.null s then ([], [], []) else ([s], [], [])
  Just (Array arr) -> foldl' step ([], [], []) (Vector.toList arr)
  _ -> ([], [], [])
 where
  step (ts, ths, tls) (Object bObj) = case lookupStr "type" bObj of
    Just "text" -> case lookupStr "text" bObj of
      Just t -> (ts <> [t], ths, tls)
      Nothing -> (ts, ths, tls)
    Just "thinking" -> case lookupStr "thinking" bObj `orElseMaybe` lookupStr "text" bObj of
      Just t -> (ts, ths <> [truncateToolText t], tls)
      Nothing -> (ts, ths, tls)
    Just "tool_use" ->
      let nm = fromMaybe "tool_use" (lookupStr "name" bObj)
          inp = case KeyMap.lookup "input" bObj of
            Just v -> truncateToolText (decodeLenient (LBS.toStrict (encode v)))
            Nothing -> ""
      in (ts, ths, tls <> [(nm, inp)])
    Just "tool_result" ->
      let out = truncateToolText (fromMaybe "" (lookupTextValue "content" bObj))
      in (ts, ths, tls <> [("tool_result", out)])
    _ -> (ts, ths, tls)
  step acc _ = acc

extractReasoningSummary :: KeyMap.KeyMap Value -> Text
extractReasoningSummary pObj =
  truncateToolText (fromMaybe "" (lookupTextValue "summary" pObj `orElseMaybe` lookupTextValue "text" pObj))

truncateToolText :: Text -> Text
truncateToolText raw =
  let s = Text.strip raw
  in if Text.length s <= 1800 then s else Text.take 1797 s <> "…"

hasOnlyToolResults :: KeyMap.KeyMap Value -> Bool
hasOnlyToolResults mObj = case KeyMap.lookup "content" mObj of
  Just (Array arr) ->
    let items = Vector.toList arr
    in not (null items) && all isToolResultBlock items
  _ -> False
 where
  isToolResultBlock (Object o) = lookupStr "type" o == Just "tool_result"
  isToolResultBlock _ = False

-- | Extract visible text from a message/payload, explicitly excluding
-- @thinking@ and @reasoning@ blocks.
extractVisibleText :: KeyMap.KeyMap Value -> Text
extractVisibleText obj =
  let parts = catMaybes
        [ KeyMap.lookup "content" obj >>= flattenVisibleValue
        , lookupStr "text" obj
        , lookupStr "output" obj
        , lookupStr "input" obj
        , lookupStr "arguments" obj
        ]
  in Text.intercalate "\n" (filter (not . Text.null) parts)

flattenVisibleValue :: Value -> Maybe Text
flattenVisibleValue (String t) = nonEmptyText t
flattenVisibleValue (Array arr) =
  let items = catMaybes (map flattenVisibleValue (Vector.toList arr))
  in if null items then Nothing else Just (Text.intercalate "\n" items)
flattenVisibleValue (Object o) = case lookupStr "type" o of
  Just "thinking" -> Nothing
  Just "reasoning" -> Nothing
  Just "redacted_thinking" -> Nothing
  _ ->
    let direct = catMaybes
          [ lookupStr "text" o
          , lookupStr "input_text" o
          , lookupStr "output_text" o
          , KeyMap.lookup "content" o >>= flattenVisibleValue
          , lookupStr "command" o
          ]
    in if null direct then Nothing else Just (Text.intercalate "\n" direct)
flattenVisibleValue _ = Nothing
