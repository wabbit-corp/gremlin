module Gremlin.TUI
  ( TuiQuery (..), TuiIssue (..), TuiResult (..), TuiDetail (..), TuiBackend (..)
  , runTui, requireTerminal, readTuiIssues, readTuiDetail, initialQuery
  ) where

import Brick hiding (style)
import Brick.BChan (newBChan, writeBChan)
import Brick.Widgets.Border (borderWithLabel, hBorder, vBorder)
import Brick.Widgets.Border.Style (unicode)
import Brick.Widgets.Center (centerLayer)
import qualified Brick.Widgets.Edit as E
import qualified Brick.Widgets.List as L
import Control.Concurrent (MVar, forkIO, killThread, newEmptyMVar, takeMVar, tryPutMVar, tryTakeMVar, threadDelay)
import Control.Applicative ((<|>))
import Control.Exception (IOException, bracket, displayException, try)
import Control.Monad (forever, unless, void, when)
import Control.Monad.IO.Class (liftIO)
import Data.List (findIndex)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Vector as Vec
import qualified Graphics.Vty as V
import qualified Graphics.Vty.CrossPlatform as V
import Gremlin.Database
import Gremlin.TagExpression (TagExpression (..), TagFilter, combinedTagExpression, parseTagExpression)
import Gremlin.TUI.Markdown (Block, Span (..), Style (..), parseMarkdown, safeText, terminalLines)
import Gremlin.Types (ArchiveSelection (..))
import Lens.Micro (Lens', lens)
import System.Environment (lookupEnv)
import System.IO (hIsTerminalDevice, stdin, stdout)

data TuiQuery = TuiQuery
  { tuiSearch :: !Text, tuiTags :: !Text, tuiStatus :: !(Maybe Text), tuiArchives :: !ArchiveSelection }
  deriving stock (Eq, Show)
data TuiIssue = TuiIssue
  { tuiId :: !Text, tuiTitle :: !Text, tuiIssueStatus :: !Text, tuiUpdated :: !Text, tuiIssueTags :: ![Text] }
  deriving stock (Eq, Show)
data TuiResult = TuiResult {tuiIssues :: ![TuiIssue], tuiCount :: !Int}
  deriving stock (Eq, Show)
data TuiDetail = TuiDetail {detailIssue :: !TuiIssue, detailBlocks :: ![Block]}
  deriving stock (Eq, Show)
data TuiBackend = TuiBackend
  { backendIssues :: TuiQuery -> IO TuiResult
  , backendDetail :: Text -> IO (Maybe TuiDetail)
  , backendRevision :: IO [(Text, Text)]
  }

initialQuery :: Text -> TagFilter -> Maybe Text -> ArchiveSelection -> TuiQuery
initialQuery search tags status archives = TuiQuery search (maybe "" expressionText (combinedTagExpression tags))
  (case (status, archives) of (Nothing, ExcludeArchived) -> Just "open"; _ -> status) archives
 where
  expressionText (TagName name) = "\"" <> T.replace "\"" "\\\"" (T.replace "\\" "\\\\" name) <> "\""
  expressionText (TagAnd left right) = "(" <> expressionText left <> " AND " <> expressionText right <> ")"
  expressionText (TagOr left right) = "(" <> expressionText left <> " OR " <> expressionText right <> ")"

requireTerminal :: IO ()
requireTerminal = do
  input <- hIsTerminalDevice stdin
  output <- hIsTerminalDevice stdout
  terminal <- lookupEnv "TERM"
  unless (input && output && terminal /= Just "dumb") $
    ioError (userError "gremlin tui requires an interactive terminal; use `gremlin issue list` or `gremlin issue grep` in scripts")

-- These run only inside the application's ordinary validated context. Never
-- retain a database handle or a shared writer lock while awaiting input.
readTuiIssues :: Database -> TuiQuery -> IO TuiResult
readTuiIssues database TuiQuery {..} = do
  tags <- if T.null (T.strip tuiTags) then pure Nothing else
    either (ioError . userError . T.unpack) (pure . Just) (parseTagExpression tuiTags)
  let tagPredicate Nothing = ("1=1", [])
      tagPredicate (Just expression) = compile expression
      compile (TagName tag) =
        ("EXISTS (SELECT 1 FROM issue_tags t WHERE t.issue_id=i.id AND t.tag=?)", [SqlText tag])
      compile (TagAnd left right) = combine " AND " left right
      compile (TagOr left right) = combine " OR " left right
      combine operator left right =
        let (l, lp) = compile left; (r, rp) = compile right
        in ("(" <> l <> operator <> r <> ")", lp <> rp)
      (tagSql, tagParameters) = tagPredicate tags
      archiveSql = case tuiArchives of
        ExcludeArchived -> " AND i.archived_at IS NULL"
        IncludeArchived -> ""
        OnlyArchived -> " AND i.archived_at IS NOT NULL"
      (statusSql, statusParameters) = case tuiStatus of
        Nothing -> ("", [])
        Just "open" -> (" AND i.status IN ('backlog','ready','in_progress','blocked')", [])
        Just status -> (" AND i.status=?", [SqlText status])
      -- Literal substring words: partial titles, IDs, paths and punctuation
      -- work without requiring users to learn FTS syntax. Bind every operand.
      terms = T.words (T.toCaseFold (T.strip tuiSearch))
      searchSql = T.concat (map (const
        (" AND (instr(lower(i.id || ' ' || i.title || ' ' || i.body),?)>0 OR " <>
         "EXISTS (SELECT 1 FROM issue_tags s WHERE s.issue_id=i.id AND instr(lower(s.tag),?)>0))")) terms)
      scope = " FROM issues i WHERE i.removed_at IS NULL AND " <> tagSql <> archiveSql <> statusSql <> searchSql
      parameters = tagParameters <> statusParameters <> concatMap (\term -> [SqlText term, SqlText term]) terms
  counts <- query database ("SELECT COUNT(*)" <> scope) parameters
  rows <- query database
    ("SELECT i.id,i.title,i.status,i.updated_at" <> scope <>
     " ORDER BY CASE i.status WHEN 'in_progress' THEN 0 WHEN 'blocked' THEN 1 WHEN 'ready' THEN 2 WHEN 'backlog' THEN 3 ELSE 4 END,i.updated_at DESC,i.id LIMIT 500") parameters
  let ids = [identifier | [SqlText identifier, _, _, _] <- rows]
  tagRows <- if null ids then pure [] else query database
    ("SELECT issue_id,tag FROM issue_tags WHERE issue_id IN (" <> T.intercalate "," (map (const "?") ids) <> ") ORDER BY tag") (map SqlText ids)
  let byIssue = Map.fromListWith (<>) [(identifier, [tag]) | [SqlText identifier, SqlText tag] <- tagRows]
      issues = [TuiIssue identifier title status updated (Map.findWithDefault [] identifier byIssue)
               | [SqlText identifier, SqlText title, SqlText status, SqlText updated] <- rows]
  pure (TuiResult issues (case counts of [[SqlInteger count]] -> fromIntegral count; _ -> 0))

readTuiDetail :: Database -> Text -> IO (Maybe TuiDetail)
readTuiDetail database identifier = do
  rows <- query database
    "SELECT title,body,status,updated_at,creation_branch,creation_commit,creation_dirty FROM issues WHERE id=? AND removed_at IS NULL"
    [SqlText identifier]
  tags <- query database "SELECT tag FROM issue_tags WHERE issue_id=? ORDER BY tag" [SqlText identifier]
  comments <- query database "SELECT body,actor,agent_id,created_at FROM issue_comments WHERE issue_id=? ORDER BY created_at,id" [SqlText identifier]
  relations <- query database "SELECT kind,target_id FROM issue_relations WHERE source_id=? ORDER BY kind,target_id" [SqlText identifier]
  pure $ case rows of
    [[SqlText title, SqlText body, SqlText status, SqlText updated, branch, commit, dirty]] ->
      let tagNames = [tag | [SqlText tag] <- tags]
          context = T.intercalate " · " [value | SqlText value <- [branch, commit]] <>
            (if dirty == SqlInteger 1 then " · work in progress" else "")
          relationText = ["- " <> kind <> " → " <> target | [SqlText kind, SqlText target] <- relations]
          commentText [SqlText content, SqlText actor, agent, SqlText created] =
            ["", "### " <> (case agent of SqlText name -> name; _ -> actor) <> " · " <> created, "", content]
          commentText _ = []
          markdown = T.intercalate "\n" $
            [body] <> (if T.null context then [] else ["", "---", "## Source state", context]) <>
            (if null relations then [] else ["", "## Relations"] <> relationText) <>
            (if null comments then [] else ["", "---", "## Comments"] <> concatMap commentText comments)
      in Just (TuiDetail (TuiIssue identifier title status updated tagNames) (parseMarkdown markdown))
    _ -> Nothing

data Name = Results | Reader | Search | Tags deriving stock (Eq, Ord, Show)
data Focus = ListFocus | ReaderFocus | SearchFocus | TagsFocus deriving stock (Eq)
data Job = Find !Int !TuiQuery | Read !Int !Text
data Update = Found !Int !(Either Text TuiResult) | ReadDone !Int !Text !(Either Text (Maybe TuiDetail)) | Tick
data State = State
  { items :: !(L.List Name TuiIssue), detail :: !(Maybe TuiDetail), count :: !Int
  , searchEditor :: !(E.Editor Text Name), tagsEditor :: !(E.Editor Text Name)
  , filters :: !TuiQuery, generation :: !Int, focus :: !Focus, fullReader :: !Bool
  , help :: !Bool, busy :: !Bool, errorText :: !(Maybe Text), repoLabel :: !Text
  , revision :: ![(Text, Text)], jobs :: !(MVar Job)
  }

itemsL :: Lens' State (L.List Name TuiIssue)
itemsL = lens items (\state value -> state {items = value})
searchL, tagsL :: Lens' State (E.Editor Text Name)
searchL = lens searchEditor (\state value -> state {searchEditor = value})
tagsL = lens tagsEditor (\state value -> state {tagsEditor = value})
selectedId :: State -> Maybe Text
selectedId = fmap (tuiId . snd) . L.listSelectedElement . items

runTui :: Text -> TuiQuery -> TuiBackend -> IO ()
runTui label queryValue backend = do
  requireTerminal
  -- Fail with normal Gremlin diagnostics before switching terminal modes.
  initial <- backendIssues backend queryValue
  tips <- backendRevision backend
  channel <- newBChan 32
  queue <- newEmptyMVar
  let initialItems = L.list Results (Vec.fromList (tuiIssues initial)) 3
      state = State initialItems Nothing (tuiCount initial)
        (E.editorText Search (Just 1) (tuiSearch queryValue)) (E.editorText Tags (Just 1) (tuiTags queryValue))
        queryValue 0 ListFocus False False False Nothing (safeText label) tips queue
      application = App draw (\s locations -> if focus s `elem` [SearchFocus, TagsFocus]
        then showFirstCursor s locations else Nothing) (handle backend) (loadSelection) (const palette)
      worker = forever $ do
        job <- takeMVar queue
        case job of
          Find serial query' -> attempt (backendIssues backend query') >>= writeBChan channel . Found serial
          Read serial identifier -> attempt (backendDetail backend identifier) >>= writeBChan channel . ReadDone serial identifier
      ticker = forever (threadDelay 2000000 >> writeBChan channel Tick)
  bracket (forkIO worker) killThread $ \_ -> bracket (forkIO ticker) killThread $ \_ -> do
    let build = V.mkVty V.defaultConfig
    terminal <- build
    void (customMain terminal build (Just channel) application state)
 where
  attempt :: forall a. IO a -> IO (Either Text a)
  attempt action = either (Left . safeText . T.pack . displayException) Right <$> (try action :: IO (Either IOException a))

enqueue :: Job -> EventM Name State ()
enqueue job = do
  queue <- gets jobs
  liftIO $ void (tryTakeMVar queue) >> void (tryPutMVar queue job)

loadSelection :: EventM Name State ()
loadSelection = do
  state <- get
  case selectedId state of
    Nothing -> modify (\s -> s {detail = Nothing})
    Just identifier -> enqueue (Read (generation state) identifier)

reload :: EventM Name State ()
reload = do
  state <- get
  let queryValue = (filters state) {tuiSearch = T.intercalate " " (E.getEditContents (searchEditor state)),
                                  tuiTags = T.intercalate " " (E.getEditContents (tagsEditor state))}
      serial = generation state + 1
  case if T.null (T.strip (tuiTags queryValue)) then Right Nothing else Just <$> parseTagExpression (tuiTags queryValue) of
    Left message -> modify (\s -> s {errorText = Just message, busy = False, generation = serial})
    Right _ -> do
      put state {filters = queryValue, generation = serial, busy = True, errorText = Nothing}
      enqueue (Find serial queryValue)

handle :: TuiBackend -> BrickEvent Name Update -> EventM Name State ()
handle backend event = do
  state <- get
  case event of
    AppEvent (Found serial result) | serial == generation state -> case result of
      Left message -> modify (\s -> s {errorText = Just message, busy = False})
      Right TuiResult {..} -> do
        let position = selectedId state >>= \identifier -> findIndex ((== identifier) . tuiId) tuiIssues
            next = L.listReplace (Vec.fromList tuiIssues) (position <|> Just 0) (items state)
        put state {items = next, count = tuiCount, busy = False, errorText = Nothing}
        when (selectedId state /= selectedId (state {items = next})) $
          modify (\s -> s {detail = Nothing}) >> vScrollToBeginning (viewportScroll Reader)
        loadSelection
    AppEvent (ReadDone serial identifier result) | serial == generation state && Just identifier == selectedId state ->
      case result of
        Left message -> modify (\s -> s {errorText = Just message})
        Right value -> modify (\s -> s {detail = value})
    AppEvent Tick | not (busy state) && focus state `notElem` [SearchFocus, TagsFocus] -> do
      current <- liftIO (try (backendRevision backend) :: IO (Either IOException [(Text, Text)]))
      case current of
        Left _ -> pure ()
        Right tips | tips /= revision state -> modify (\s -> s {revision = tips}) >> reload
        _ -> pure ()
    -- Stale worker replies and idle ticks are not editor input. In particular,
    -- never restart a search in response to its own superseded result.
    AppEvent _ -> pure ()
    VtyEvent (V.EvKey (V.KChar 'c') [V.MCtrl]) -> halt
    VtyEvent (V.EvKey V.KEsc []) | help state -> modify (\s -> s {help = False})
    VtyEvent (V.EvKey _ _) | help state -> modify (\s -> s {help = False})
    VtyEvent (V.EvKey V.KEsc []) | focus state `elem` [SearchFocus, TagsFocus] -> do
      modify (\s -> s {focus = ListFocus, searchEditor = E.editorText Search (Just 1) (tuiSearch (filters s)),
                                      tagsEditor = E.editorText Tags (Just 1) (tuiTags (filters s))})
      reload
    VtyEvent (V.EvKey V.KEnter []) | focus state `elem` [SearchFocus, TagsFocus] -> modify (\s -> s {focus = ListFocus}) >> reload
    _ | focus state == SearchFocus -> zoom searchL (E.handleEditorEvent event) >> reload
      | focus state == TagsFocus -> zoom tagsL (E.handleEditorEvent event) >> reload
    VtyEvent (V.EvKey (V.KChar 'q') []) -> halt
    VtyEvent (V.EvKey (V.KChar '?') []) -> modify (\s -> s {help = True})
    VtyEvent (V.EvKey (V.KChar '/') []) -> modify (\s -> s {focus = SearchFocus})
    VtyEvent (V.EvKey (V.KChar 't') []) -> modify (\s -> s {focus = TagsFocus})
    VtyEvent (V.EvKey (V.KChar 'r') []) -> reload
    VtyEvent (V.EvKey (V.KChar 's') []) -> do
      let states = [Just "open", Nothing, Just "backlog", Just "ready", Just "in_progress", Just "blocked", Just "done", Just "cancelled"]
          next = case dropWhile (/= tuiStatus (filters state)) (states <> take 1 states) of _ : value : _ -> value; _ -> Nothing
      modify (\s -> s {filters = (filters s) {tuiStatus = next}})
      reload
    VtyEvent (V.EvKey (V.KChar 'a') []) -> do
      let next = case tuiArchives (filters state) of ExcludeArchived -> IncludeArchived; IncludeArchived -> OnlyArchived; OnlyArchived -> ExcludeArchived
      modify (\s -> s {filters = (filters s) {tuiArchives = next, tuiStatus = Nothing}})
      reload
    VtyEvent (V.EvKey (V.KChar '\t') []) -> modify (\s -> s
      {focus = if focus s == ReaderFocus then ListFocus else ReaderFocus, fullReader = False})
    VtyEvent (V.EvKey V.KEnter []) -> modify (\s -> s {fullReader = not (fullReader s), focus = ReaderFocus})
    VtyEvent (V.EvKey V.KEsc []) -> modify (\s -> s {fullReader = False, focus = ListFocus})
    VtyEvent keyEvent -> case focus state of
      ReaderFocus -> readerKey keyEvent
      _ | busy state -> pure ()
        | otherwise -> do
            let mapped = case keyEvent of V.EvKey (V.KChar 'j') [] -> V.EvKey V.KDown []; V.EvKey (V.KChar 'k') [] -> V.EvKey V.KUp []; _ -> keyEvent
            zoom itemsL (L.handleListEvent mapped)
            after <- get
            when (selectedId state /= selectedId after) $ do
              modify (\s -> s {detail = Nothing})
              vScrollToBeginning (viewportScroll Reader)
              loadSelection
    _ -> pure ()

readerKey :: V.Event -> EventM Name State ()
readerKey = \case
  V.EvKey V.KDown [] -> by 1
  V.EvKey (V.KChar 'j') [] -> by 1
  V.EvKey V.KUp [] -> by (-1)
  V.EvKey (V.KChar 'k') [] -> by (-1)
  V.EvKey V.KPageDown [] -> vScrollPage scroll Down
  V.EvKey (V.KChar ' ') [] -> vScrollPage scroll Down
  V.EvKey V.KPageUp [] -> vScrollPage scroll Up
  V.EvKey V.KHome [] -> vScrollToBeginning scroll
  V.EvKey V.KEnd [] -> vScrollToEnd scroll
  _ -> pure ()
 where scroll = viewportScroll Reader; by = vScrollBy scroll

draw :: State -> [Widget Name]
draw state = [centerLayer (hLimit 72 (borderWithLabel (txt " Keys ") (padAll 1 (vBox (map txt helpLines))))) | help state] <> [base]
 where
  base = withBorderStyle unicode $ vBox
    [ withAttr (attrName "gold") (padLeftRight 1 (txt ("GREMLIN  /  " <> repoLabel state)))
    , hBorder
    , hBox [withAttr (attrName "teal") (txt " / "), E.renderEditor (txt . safeText . T.intercalate " ") (focus state == SearchFocus) (searchEditor state)]
    , hBox [withAttr (attrName "teal") (txt " t "), E.renderEditor (txt . safeText . T.intercalate " ") (focus state == TagsFocus) (tagsEditor state)]
    , padLeftRight 1 $ withAttr (attrName "muted") $ txt $
        "State: " <> safeText (fromMaybe "all" (tuiStatus (filters state))) <> "  ·  " <>
        (case tuiArchives (filters state) of ExcludeArchived -> "current"; IncludeArchived -> "including archive"; OnlyArchived -> "archive only") <>
        "  ·  " <> T.pack (show (Vec.length (L.listElements (items state)))) <> "/" <> T.pack (show (count state)) <> " issues" <>
        (if busy state then "  ·  searching…" else "")
    , hBorder
    , Widget Greedy Greedy $ do
        context <- getContext
        let small = availWidth context < 88
            body | fullReader state || (small && focus state == ReaderFocus) = reader
                 | small = listing
                 | otherwise = hBox [hLimitPercent 38 listing, vBorder, reader]
        render body
    , hBorder
    , withAttr (attrName "muted") $ txt " / search  t tags  s state  a archive  Tab pane  Enter expand  ? help  q quit "
    , maybe emptyWidget (withAttr (attrName "error") . txtWrap . safeText) (errorText state)
    ]
  listing = borderWithLabel (txt " Issues ") $
    if Vec.null (L.listElements (items state)) then padAll 1 (txtWrap "No matching issues. Try another search or press s/a to change filters.")
    else L.renderList drawIssue (focus state == ListFocus) (items state)
  drawIssue _ issue = padLeftRight 1 $ vBox
    [ txt (T.unwords (T.words (safeText (tuiTitle issue))))
    , withAttr (statusAttr (tuiIssueStatus issue)) $ txt (safeText (tuiIssueStatus issue <> "  " <> T.take 8 (tuiId issue)))
    , withAttr (attrName "muted") $ txt (safeText (T.intercalate " · " (tuiIssueTags issue))) ]
  reader = borderWithLabel (txt " Read · Tab to focus ") $ viewport Reader Vertical $ padAll 1 $
    case detail state of
      Nothing -> txtWrap (if selectedId state == Nothing then "Select an issue to read it." else "Loading issue…")
      Just TuiDetail {..} -> vBox
        [ withAttr (attrName "gold") (txtWrap (safeText (tuiTitle detailIssue)))
        , withAttr (statusAttr (tuiIssueStatus detailIssue)) (txt (safeText (tuiIssueStatus detailIssue <> "  " <> tuiId detailIssue)))
        , withAttr (attrName "muted") (txtWrap (safeText (T.intercalate " · " (tuiIssueTags detailIssue))))
        , txt ""
        , markdownWidget detailBlocks ]

markdownWidget :: [Block] -> Widget Name
markdownWidget blocks = Widget Greedy Fixed $ do
  context <- getContext
  render $ vBox [if null line then txt " " else hBox [withAttr (styleAttr style) (txt value) | Span style value <- line]
                | line <- terminalLines (availWidth context) blocks]

styleAttr :: Style -> AttrName
styleAttr style = attrName $ case style of
  Heading -> "gold"; Strong -> "strong"; Emphasis -> "teal"; Code -> "code"; Link -> "teal"; Muted -> "muted"; Plain -> "body"
statusAttr :: Text -> AttrName
statusAttr status = attrName $ case status of
  "ready" -> "teal"; "done" -> "teal"; "in_progress" -> "gold"; "blocked" -> "error"; "cancelled" -> "error"; _ -> "muted"

palette :: AttrMap
palette = attrMap (V.defAttr `V.withForeColor` V.rgbColor (227 :: Int) 228 224 `V.withBackColor` charcoal)
  [ (attrName "gold", V.defAttr `V.withForeColor` V.rgbColor (220 :: Int) 183 92 `V.withStyle` V.bold)
  , (attrName "teal", V.defAttr `V.withForeColor` V.rgbColor (88 :: Int) 190 162)
  , (attrName "error", V.defAttr `V.withForeColor` V.rgbColor (224 :: Int) 97 87)
  , (attrName "muted", V.defAttr `V.withForeColor` V.rgbColor (145 :: Int) 153 158)
  , (attrName "strong", V.defAttr `V.withStyle` V.bold)
  , (attrName "code", V.defAttr `V.withForeColor` V.rgbColor (218 :: Int) 195 150)
  , (L.listSelectedAttr, V.defAttr `V.withBackColor` V.rgbColor (45 :: Int) 62 62 `V.withStyle` V.bold)
  , (L.listSelectedFocusedAttr, V.defAttr `V.withBackColor` V.rgbColor (45 :: Int) 62 62 `V.withStyle` V.bold)
  , (E.editFocusedAttr, V.defAttr `V.withBackColor` V.rgbColor (35 :: Int) 43 47)
  ]
 where charcoal = V.rgbColor (21 :: Int) 24 27

helpLines :: [Text]
helpLines =
  [ "/        Search as you type (title, text, ID and tags)"
  , "t        Boolean tag filter: bug AND (ui OR renderer)"
  , "s        Cycle workflow state (open includes backlog)"
  , "a        Cycle current / include archive / archive only"
  , "↑↓ j/k   Move selection or scroll the focused reader"
  , "Tab      Switch list / reader; Enter toggles full reader"
  , "PgUp/Dn  Scroll a page; Home/End go to start/end"
  , "Esc      Leave search / return to split view"
  , "r        Refresh; local changes also refresh automatically"
  , "q Ctrl-C Quit and restore the terminal"
  , ""
  , "Read-only. Secrets are never loaded. No remote sync."
  , "Up to 500 matches; narrow the search for larger queues."
  ]
