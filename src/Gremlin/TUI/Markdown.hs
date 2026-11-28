-- A terminal renderer: no HTML, terminal escapes, or external pager process.
module Gremlin.TUI.Markdown
  ( Style (..), Span (..), Block (..), parseMarkdown, terminalLines, safeText
  ) where

import Data.Char (isAlphaNum, isControl, isDigit)
import Data.List (transpose)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Graphics.Vty as V

data Style = Plain | Heading | Strong | Emphasis | Code | Link | Muted
  deriving stock (Eq, Show)
data Span = Span !Style !Text deriving stock (Eq, Show)
data Block = Prose !Text | Title !Text | Literal ![Text] | Quote !Text
  | Item !Text !Text | Rule | Table ![[Text]] | Blank
  deriving stock (Eq, Show)

-- Treat even signed repository text as untrusted terminal input. In particular,
-- OSC/CSI escapes and bidi overrides must never reach the terminal driver.
safeText :: Text -> Text
safeText = T.concatMap clean
 where
  clean '\t' = "    "
  clean '\n' = "\n"
  clean '\r' = ""
  clean c | isControl c || c `elem` ['\x202a'..'\x202e'] || c `elem` ['\x2066'..'\x2069'] = "�"
          | otherwise = T.singleton c

parseMarkdown :: Text -> [Block]
parseMarkdown = go . T.lines . safeText
 where
  go [] = []
  go (line : rest)
    | Just (marker, count) <- fence line =
        let (body, suffix) = break (closes marker count) rest
        in Literal body : go (drop 1 suffix)
    | T.null (T.strip line) = Blank : go rest
    | separator line = Rule : go rest
    | Just title <- heading line = Title title : go rest
    | next : remaining <- rest, tableSeparator next, "|" `T.isInfixOf` line =
        let (rows, suffix) = span (\row -> "|" `T.isInfixOf` row && not (T.null (T.strip row))) remaining
        in Table (map cells (line : rows)) : go suffix
    | Just body <- T.stripPrefix "> " (T.stripStart line) = Quote body : go rest
    | Just (bullet, body) <- listItem line = Item bullet body : go rest
    | otherwise = Prose line : go rest
  closes marker count line =
    let stripped = T.strip line; (run, suffix) = T.span (== marker) stripped
    in T.length run >= count && T.null suffix
  fence line = case T.uncons (T.stripStart line) of
    Just (c, _) | c `elem` ['`', '~'] ->
      let count = T.length (T.takeWhile (== c) (T.stripStart line))
      in if count >= 3 then Just (c, count) else Nothing
    _ -> Nothing
  heading line = let (marks, rest) = T.span (== '#') (T.stripStart line)
    in if not (T.null marks) && T.length marks <= 6 && " " `T.isPrefixOf` rest
      then Just (T.strip (T.dropWhileEnd (== '#') (T.strip rest))) else Nothing
  separator line = let compact = T.filter (/= ' ') (T.strip line)
    in T.length compact >= 3 && any (\c -> T.all (== c) compact) ['-', '*', '_']
  listItem line =
    let stripped = T.stripStart line
        indent = T.take (T.length line - T.length stripped) line
        task body = case T.take 4 body of
          "[ ] " -> ("☐ ", T.drop 4 body)
          "[x] " -> ("☑ ", T.drop 4 body)
          "[X] " -> ("☑ ", T.drop 4 body)
          _ -> ("• ", body)
    in case T.uncons stripped of
      Just (c, rest) | c `elem` ['-', '*', '+'], Just body <- T.stripPrefix " " rest ->
        let (bullet, content) = task body in Just (indent <> bullet, content)
      _ -> let (number, suffix) = T.span isDigit stripped
           in case T.uncons suffix of
             Just (c, rest) | not (T.null number), c `elem` ['.', ')'], Just body <- T.stripPrefix " " rest ->
               Just (indent <> number <> T.singleton c <> " ", body)
             _ -> Nothing

cells :: Text -> [Text]
cells = map T.strip . split . T.dropAround (== '|') . T.strip
 where
  split input = go False [] [] (T.unpack input)
  go _ current result [] = reverse (T.pack (reverse current) : result)
  go code current result ('\\' : '|' : rest) = go code ('|' : current) result rest
  go code current result ('`' : rest) = go (not code) ('`' : current) result rest
  go False current result ('|' : rest) = go False [] (T.pack (reverse current) : result) rest
  go code current result (c : rest) = go code (c : current) result rest

tableSeparator :: Text -> Bool
tableSeparator line = "|" `T.isInfixOf` line && all valid (cells line)
 where valid cell = T.length (T.filter (== '-') cell) >= 3 && T.all (`elem` ("-: " :: String)) cell

inline :: Text -> [Span]
inline = go Plain False
 where
  go _ _ input | T.null input = []
  go style _ input
    | Just rest <- T.stripPrefix "\\" input, Just (c, suffix) <- T.uncons rest =
        Span style (T.singleton c) : go style (isAlphaNum c) suffix
  go style preceded input
    | Just rest <- T.stripPrefix "[" input,
      (label, target) <- T.breakOn "](" rest, not (T.null target),
      (url, closing) <- T.breakOn ")" (T.drop 2 target), not (T.null closing) =
        Span Link label : Span Muted (" (" <> url <> ")") : go style False (T.drop 1 closing)
    | Just (delimiter, nextStyle) <- firstMarker input,
      not (preceded && "_" `T.isPrefixOf` delimiter) =
        let rest = T.drop (T.length delimiter) input
            (body, suffix) = T.breakOn delimiter rest
        in if T.null suffix then [Span style input]
           else Span nextStyle body : go style False (T.drop (T.length delimiter) suffix)
    | otherwise =
        let (plain, suffix) = T.span (`notElem` ("\\[`*_" :: String)) input
        in if T.null plain then Span style (T.take 1 input) : go style (preceded || "_" `T.isPrefixOf` input) (T.drop 1 input)
           else Span style plain : go style (maybe False (isAlphaNum . snd) (T.unsnoc plain)) suffix
  firstMarker input = pick [("**", Strong), ("__", Strong), ("`", Code), ("*", Emphasis), ("_", Emphasis)]
   where
    pick [] = Nothing
    pick ((marker, style) : rest) = if marker `T.isPrefixOf` input then Just (marker, style) else pick rest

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
  render Blank = [[]]
  render Rule = [[Span Muted (T.replicate room "─")]]
  render (Title title) = wrap room [Span Heading title] <> [[]]
  render (Prose text) = wrap room (inline text)
  render (Quote text) = prefixed "│ " (map (\(Span _ value) -> Span Emphasis value) (inline text))
  render (Item prefix text) = prefixed prefix (inline text)
  render (Literal linesOfCode) = [[Span Muted "┌─ code"]] <>
    concatMap (\line -> prefixed "│ " [Span Code line]) linesOfCode <> [[Span Muted "└─"]]
  render (Table rows) = renderTable rows
  prefixed prefix spans
    | width prefix > room `div` 2 = wrap room [Span Muted prefix] <> wrap room spans
    | otherwise = case wrap (room - min (room - 1) (width prefix)) spans of
        [] -> [[Span Muted prefix]]
        first : rest -> (Span Muted prefix : first) : map (Span Muted (T.replicate (width prefix) " ") :) rest
  renderTable [] = []
  renderTable rows@(header : _) =
    let count = maximum (map length rows)
        cellRoom = (room - count - 1) `div` max 1 count - 2
        normalize row = take count (row <> repeat "")
        rowLines isHeader row =
          let values = map (wrap (max 1 cellRoom) . inline) (normalize row)
              height = maximum (1 : map length values)
              padded = map (\value -> take height (value <> repeat [])) values
          in map (\line -> [Span Muted "│ "] <> concat
                [ (if isHeader then map (\(Span _ value) -> Span Strong value) content else content) <>
                  [Span Muted (T.replicate (max 0 (cellRoom - sum [width value | Span _ value <- content])) " " <> " │ ")]
                | content <- line]) (transpose padded)
        rule = [Span Muted ("├" <> T.intercalate "┼" (replicate count (T.replicate (max 1 cellRoom + 2) "─")) <> "┤")]
    in if cellRoom < 5
       then concatMap (\row -> concat [prefixed (label <> ": ") (inline value)
             | (label, value) <- zip header row] <> [[]]) (drop 1 rows)
       else concat [rowLines (index == (0 :: Int)) row <> [rule | index == 0] | (index, row) <- zip [0..] rows]
