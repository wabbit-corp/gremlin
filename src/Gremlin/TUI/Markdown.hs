-- A terminal renderer: no HTML, terminal escapes, or external pager process.
-- Renders directly from the shared pure Markdown AST in 'Gremlin.Markdown'.
module Gremlin.TUI.Markdown
  ( Style (..)
  , Span (..)
  , Block
  , parseMarkdown
  , terminalLines
  , safeText
  ) where

import Data.Char (isControl)
import Data.List (transpose)
import Data.Text (Text)
import qualified Data.Text as T
import Gremlin.Markdown
  ( MdBlock (..)
  , MdInline (..)
  , MdListItem (..)
  , MdListKind (..)
  , parseMarkdownDocument
  )
import qualified Graphics.Vty as V

data Style = Plain | Heading | Strong | Emphasis | Code | Link | Muted
  deriving stock (Eq, Show)

data Span = Span !Style !Text
  deriving stock (Eq, Show)

type Block = MdBlock

-- Treat even signed repository text as untrusted terminal input. In particular,
-- OSC/CSI escapes and bidi overrides must never reach the terminal driver.
safeText :: Text -> Text
safeText = T.concatMap clean
 where
  clean '\t' = "    "
  clean '\n' = "\n"
  clean '\r' = ""
  clean c | isControl c || c `elem` ['\x202a'..'\x202e'] || c `elem` ['\x2066'..'\x2069'] = ""
          | otherwise = T.singleton c

parseMarkdown :: Text -> [Block]
parseMarkdown = parseMarkdownDocument . safeText

inlinesToSpans :: Style -> [MdInline] -> [Span]
inlinesToSpans baseStyle = concatMap go
 where
  go = \case
    MdText value -> [Span baseStyle value]
    MdSoftBreak -> [Span baseStyle " "]
    MdHardBreak -> [Span baseStyle " "]
    MdCode value -> [Span Code value]
    MdStrong inner -> inlinesToSpans Strong inner
    MdEmphasis inner -> inlinesToSpans Emphasis inner
    MdStrike inner -> inlinesToSpans Muted inner
    MdLink _ labelInlines target ->
      inlinesToSpans Link labelInlines <> [Span Muted (" (" <> target <> ")")]
    MdImage alt target ->
      let label = if T.null (T.strip alt) then "image" else alt
      in [Span Link label, Span Muted (" (" <> target <> ")")]
    MdAutoLink target -> [Span Link target]

splitInlineLines :: [MdInline] -> [[MdInline]]
splitInlineLines = go []
 where
  go current [] = [reverse current]
  go current (MdSoftBreak : rest) = reverse current : go [] rest
  go current (MdHardBreak : rest) = reverse current : go [] rest
  go current (item : rest) = go (item : current) rest

width :: Text -> Int
width = V.safeWcswidth . T.unpack

-- Wrap styled spans by terminal cells (not bytes/code points); retain styles
-- across wrapped lines and prefer word boundaries where possible.
wrap :: Int -> [Span] -> [[Span]]
wrap available spans = finish (foldl add ([], [], 0) tokens)
 where
  limit = max 1 available
  tokens = concatMap (\(Span style value) -> map (Span style) (T.groupBy (\a b -> (a == ' ') == (b == ' ')) value)) spans
  add state (Span style value) = place state style value (width value)
  place state _ value _ | T.null value = state
  place (done, current, used) style value measured
    | used > 0 && used + measured > limit && T.all (== ' ') value = (reverse current : done, [], 0)
    | used > 0 && used + measured > limit && measured <= limit = place (reverse current : done, [], 0) style value measured
    | otherwise =
        let (prefix, suffix) = fit (limit - used) value
        in if T.null prefix then place (reverse current : done, [], 0) style value measured
           else let next = (done, Span style prefix : current, used + width prefix)
                in if T.null suffix then next else place (reverse (Span style prefix : current) : done, [], 0) style suffix (measured - width prefix)
  fit room value = T.splitAt (count 0 0 (T.unpack value)) value
   where
    count n _ [] = n
    count n used (c : rest)
      | used + width (T.singleton c) <= room = count (n + 1) (used + width (T.singleton c)) rest
      | n == 0 && room == limit = 1
      | otherwise = n
  finish (done, current, _) = reverse (if null current && not (null done) then done else reverse current : done)

terminalLines :: Int -> [Block] -> [[Span]]
terminalLines columns = concatMap render
 where
  room = max 4 columns
  render = \case
    MdThematicBreak -> [[Span Muted (T.replicate room "─")]]
    MdHeading _ _ inlines ->
      wrap room (inlinesToSpans Heading inlines) <> [[]]
    MdParagraph inlines ->
      concatMap (wrap room . inlinesToSpans Plain) (splitInlineLines inlines) <> [[]]
    MdCodeBlock maybeLang linesOfCode ->
      let header = case maybeLang of
            Just lang | not (T.null lang) -> "┌─ " <> lang
            _ -> "┌─ code"
      in [[Span Muted header]] <>
         concatMap (\line -> prefixed "│ " [Span Code line]) linesOfCode <>
         [[Span Muted "└─"], []]
    MdBlockquote inner ->
      let innerLines = terminalLines (max 4 (room - 2)) inner
      in map (\line -> Span Muted "│ " : map (\(Span _ v) -> Span Emphasis v) line) innerLines
    MdCallout _ _ titleText inner ->
      let innerLines = terminalLines (max 4 (room - 2)) inner
      in [Span Muted "│ ", Span Strong titleText]
           : map (Span Muted "│ " :) innerLines
    MdList kind items ->
      concat (zipWith (renderItem kind) [0 :: Int ..] items) <> [[]]
    MdTable _ headerCells bodyRows ->
      renderTable (headerCells : bodyRows) <> [[]]

  renderItem kind idx item =
    let marker = case kind of
          MdUnorderedList -> case item of
            MdListInline (Just True) _ -> "☑ "
            MdListInline (Just False) _ -> "☐ "
            _ -> "• "
          MdOrderedList start -> T.pack (show (start + idx)) <> ". "
    in case item of
      MdListInline _ inlines ->
        concatMap (prefixed marker . inlinesToSpans Plain) (splitInlineLines inlines)
      MdListBlocks inner ->
        case terminalLines (max 4 (room - width marker)) inner of
          [] -> [[Span Muted marker]]
          first : rest ->
            (Span Muted marker : first)
              : map (Span Muted (T.replicate (width marker) " ") :) rest

  prefixed prefix spans
    | width prefix > room `div` 2 = wrap room [Span Muted prefix] <> wrap room spans
    | otherwise = case wrap (room - min (room - 1) (width prefix)) spans of
        [] -> [[Span Muted prefix]]
        first : rest -> (Span Muted prefix : first) : map (Span Muted (T.replicate (width prefix) " ") :) rest

  renderTable [] = []
  renderTable rows@(header : _) =
    let count = maximum (map length rows)
        cellRoom = (room - count - 1) `div` max 1 count - 2
        normalize row = take count (row <> repeat [])
        rowLines isHeader row =
          let values = map (wrap (max 1 cellRoom) . inlinesToSpans Plain) (normalize row)
              height = maximum (1 : map length values)
              padded = map (\value -> take height (value <> repeat [])) values
          in map (\line -> [Span Muted "│ "] <> concat
                [ (if isHeader then map (\(Span _ value) -> Span Strong value) content else content) <>
                  [Span Muted (T.replicate (max 0 (cellRoom - sum [width value | Span _ value <- content])) " " <> " │ ")]
                | content <- line]) (transpose padded)
        rule = [Span Muted ("├" <> T.intercalate "┼" (replicate count (T.replicate (max 1 cellRoom + 2) "─")) <> "┤")]
    in if cellRoom < 5
       then concatMap (\row -> concat [prefixed (T.concat [v | Span _ v <- inlinesToSpans Plain label] <> ": ") (inlinesToSpans Plain value)
             | (label, value) <- zip header row] <> [[]]) (drop 1 rows)
       else concat [rowLines (index == (0 :: Int)) row <> [rule | index == 0] | (index, row) <- zip [0..] rows]
