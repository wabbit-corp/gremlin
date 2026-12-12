module Gremlin.TUI
  ( TuiQuery (..), TuiIssue (..), TuiResult (..), TuiDetail (..), TuiBackend (..)
  , runTui, requireTerminal, readTuiIssues, readTuiDetail, initialQuery, setTuiTags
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
import Control.Exception (Handler (..), IOException, bracket, catches, displayException)
import Control.Monad (forever, unless, void, when)
import Control.Monad.IO.Class (liftIO)
import Data.List (findIndex)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Vector as Vec
import qualified Graphics.Vty as V
import qualified Graphics.Vty.CrossPlatform as V
import Gremlin.Crypto (CryptoError (..))
import Gremlin.Database (DatabaseError, databaseErrorMessage)
import Gremlin.Query
  ( TuiDetail (..)
  , TuiIssue (..)
  , TuiQuery (..)
  , TuiResult (..)
  , initialTuiQuery
  , readTuiDetail
  , readTuiIssues
  , setTuiTags
  )
import Gremlin.TagExpression (TagFilter)
import Gremlin.TUI.Markdown (Block, Span (..), Style (..), safeText, terminalLines)
import Gremlin.Types (ArchiveSelection (..), ErrorCode (..), GremlinError (..), throwGremlinError)
import Lens.Micro (Lens', lens)
import System.Environment (lookupEnv)
import System.IO (hIsTerminalDevice, stdin, stdout)

data TuiBackend = TuiBackend
  { backendIssues :: TuiQuery -> IO TuiResult
  , backendDetail :: Text -> IO (Maybe TuiDetail)
  , backendRevision :: IO [(Text, Text)]
  }

initialQuery :: Text -> TagFilter -> Maybe Text -> ArchiveSelection -> TuiQuery
initialQuery = initialTuiQuery

requireTerminal :: IO ()
requireTerminal = do
  input <- hIsTerminalDevice stdin
  output <- hIsTerminalDevice stdout
  terminal <- lookupEnv "TERM"
  unless (input && output && terminal /= Just "dumb") $
    throwGremlinError ErrValidation "gremlin tui requires an interactive terminal; use `gremlin issue list` or `gremlin issue grep` in scripts"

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
  attempt action =
    (Right <$> action) `catches`
      [ Handler (\(err :: GremlinError) -> pure (Left (safeText (gremlinErrorMessage err))))
      , Handler (\(err :: DatabaseError) -> pure (Left (safeText (databaseErrorMessage err))))
      , Handler (\(err :: CryptoError) -> pure (Left (safeText (cryptoErrorMessage err))))
      , Handler (\(err :: IOException) -> pure (Left (safeText (T.pack (displayException err)))))
      ]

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
  let searchText = T.intercalate " " (E.getEditContents (searchEditor state))
      rawTags = T.intercalate " " (E.getEditContents (tagsEditor state))
      serial = generation state + 1
  case setTuiTags rawTags ((filters state) {tuiSearch = searchText}) of
    Left message -> modify (\s -> s {errorText = Just message, busy = False, generation = serial})
    Right queryValue -> do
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
      current <- liftIO $ (Right <$> backendRevision backend) `catches`
        [ Handler (\(_ :: GremlinError) -> pure (Left ()))
        , Handler (\(_ :: DatabaseError) -> pure (Left ()))
        , Handler (\(_ :: IOException) -> pure (Left ()))
        ]
      case current of
        Left () -> pure ()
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
