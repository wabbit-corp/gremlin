-- | Shared pure Markdown AST and single-pass block/inline parser used by both
-- the Web HTML renderer ('Gremlin.Web.Markdown'), the terminal TUI renderer
-- ('Gremlin.TUI.Markdown'), plain-text search/preview extraction, and heading
-- outline extraction.
module Gremlin.Markdown
  ( MdBlock (..)
  , MdInline (..)
  , MdListKind (..)
  , MdListItem (..)
  , MdCalloutKind (..)
  , MdTableAlign (..)
  , parseMarkdownDocument
  , parseMarkdownInline
  , parseMarkdownInlineWith
  , markdownDocumentPlainText
  , markdownBlockPlainText
  , markdownInlinesPlainText
  , extractDocumentHeadings
  , stripDuplicateLeadingHeading
  , headingIdentifier
  , isExternalLink
  , isWordBoundaryChar
  , isLowerHexChar
  ) where

import Data.Char (isAlphaNum, isDigit, isSpace)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Lazy as LazyText
import qualified Data.Text.Lazy.Builder as Builder

data MdTableAlign
  = MdAlignDefault
  | MdAlignLeft
  | MdAlignCenter
  | MdAlignRight
  deriving stock (Eq, Show)

data MdListKind
  = MdUnorderedList
  | MdOrderedList !Int
  deriving stock (Eq, Show)

data MdCalloutKind
  = CalloutNote
  | CalloutTip
  | CalloutWarning
  | CalloutImportant
  | CalloutCaution
  deriving stock (Eq, Show)

data MdListItem
  = MdListInline !(Maybe Bool) ![MdInline]
  | MdListBlocks ![MdBlock]
  deriving stock (Eq, Show)

data MdBlock
  = MdHeading !Int !Text ![MdInline]
  | MdParagraph ![MdInline]
  | MdCodeBlock !(Maybe Text) ![Text]
  | MdBlockquote ![MdBlock]
  | MdCallout !MdCalloutKind !(Maybe Bool) !Text ![MdBlock]
  | MdList !MdListKind ![MdListItem]
  | MdThematicBreak
  | MdTable ![MdTableAlign] ![[MdInline]] ![[[MdInline]]]
  deriving stock (Eq, Show)

data MdInline
  = MdText !Text
  | MdSoftBreak
  | MdHardBreak
  | MdCode !Text
  | MdStrong ![MdInline]
  | MdEmphasis ![MdInline]
  | MdStrike ![MdInline]
  | MdLink !Text ![MdInline] !Text
  | MdImage !Text !Text
  | MdAutoLink !Text
  deriving stock (Eq, Show)

data MarkdownFence = MarkdownFence !Char !Int !Text

data ListKindTag = TagUnordered | TagOrdered
  deriving stock (Eq)

data MarkdownListMarker = MarkdownListMarker
  { listKind :: !ListKindTag
  , listIndent :: !Int
  , listContentIndent :: !Int
  , listStart :: !Int
  , listBody :: !Text
  }

-- | Parse Markdown text into the shared block AST.
parseMarkdownDocument :: Text -> [MdBlock]
parseMarkdownDocument = parseBlocks . Text.lines

parseBlocks :: [Text] -> [MdBlock]
parseBlocks [] = []
parseBlocks (line : rest)
  | Text.null (Text.strip line) = parseBlocks rest
  | Just fence <- markdownFence line =
      let (codeLines, remaining) = break (closesFence fence) rest
          afterFence = case remaining of [] -> []; _ : more -> more
          MarkdownFence _ _ info = fence
          language = Text.takeWhile (not . isSpace) (Text.strip info)
          maybeLang = if Text.null language then Nothing else Just language
      in MdCodeBlock maybeLang codeLines : parseBlocks afterFence
  | Just (level, heading) <- markdownHeading line =
      MdHeading level heading (parseMarkdownInline heading) : parseBlocks rest
  | next : more <- rest
  , not (startsBlock line)
  , Just level <- markdownSetext next =
      let heading = Text.strip line
      in MdHeading level heading (parseMarkdownInline heading) : parseBlocks more
  | delimiter : more <- rest
  , Just headings <- markdownTableRow line
  , Just alignments <- markdownTableDelimiter delimiter
  , length headings == length alignments =
      let (bodyLines, remaining) = span (maybe False (const True) . markdownTableRow) more
          bodyRows = [cells | Just cells <- map markdownTableRow bodyLines]
          parseCell cell = parseMarkdownInlineWith (Text.isInfixOf "](" cell) True cell
      in MdTable alignments (map parseCell headings) (map (map parseCell) bodyRows) : parseBlocks remaining
  | isRule line = MdThematicBreak : parseBlocks rest
  | isBlockquote line =
      let (quoted, remaining) = span isBlockquote (line : rest)
      in parseBlockquoteOrCallout (map unquoteLine quoted) : parseBlocks remaining
  | Just marker <- markdownListMarker line
  , listIndent marker <= 3 =
      let (items, remaining) = collectListItems marker rest
          kind = case listKind marker of
            TagUnordered -> MdUnorderedList
            TagOrdered -> MdOrderedList (listStart marker)
      in MdList kind (map parseListItem items) : parseBlocks remaining
  | isIndentedCode line =
      let (codeLines, remaining) = span
            (\candidate -> Text.null (Text.strip candidate) || isIndentedCode candidate)
            (line : rest)
      in MdCodeBlock Nothing (map dropCodeIndent codeLines) : parseBlocks remaining
  | otherwise =
      let (paragraph, remaining) = span (not . startsBlock) (line : rest)
      in MdParagraph (parseMarkdownInline (paragraphText paragraph)) : parseBlocks remaining

parseBlockquoteOrCallout :: [Text] -> MdBlock
parseBlockquoteOrCallout innerLines = case innerLines of
  (firstLine : bodyLines)
    | Just (kind, foldState, titleText) <- parseCalloutHeader firstLine ->
        MdCallout kind foldState titleText (if null bodyLines then [] else parseBlocks bodyLines)
  _ -> MdBlockquote (parseBlocks innerLines)

parseCalloutHeader :: Text -> Maybe (MdCalloutKind, Maybe Bool, Text)
parseCalloutHeader raw =
  let trimmed = Text.strip raw
  in case Text.stripPrefix "[!" trimmed of
    Nothing -> Nothing
    Just afterOpen -> case Text.breakOn "]" afterOpen of
      (rawKind, rest)
        | not (Text.null rest) ->
            let kindKey = Text.toLower (Text.strip rawKind)
                afterClose = Text.drop 1 rest
                (foldState, afterFold) = case Text.uncons afterClose of
                  Just ('+', r) -> (Just True, r)
                  Just ('-', r) -> (Just False, r)
                  _ -> (Nothing, afterClose)
                customTitle = Text.strip afterFold
                withDefault label = if Text.null customTitle then label else customTitle
            in case kindKey of
              "note" -> Just (CalloutNote, foldState, withDefault "Note")
              "tip" -> Just (CalloutTip, foldState, withDefault "Tip")
              "warning" -> Just (CalloutWarning, foldState, withDefault "Warning")
              "important" -> Just (CalloutImportant, foldState, withDefault "Important")
              "caution" -> Just (CalloutCaution, foldState, withDefault "Caution")
              _ -> Nothing
      _ -> Nothing

parseListItem :: [Text] -> MdListItem
parseListItem rawLines = case dropTrailingBlank rawLines of
  [one] -> case Text.stripPrefix "[ ] " one of
    Just body -> MdListInline (Just False) (parseMarkdownInline body)
    Nothing -> case Text.stripPrefix "[x] " (Text.toLower one) of
      Just lowerBody ->
        let originalBody = Text.drop (Text.length one - Text.length lowerBody) one
        in MdListInline (Just True) (parseMarkdownInline originalBody)
      Nothing -> MdListInline Nothing (parseMarkdownInline one)
  manyLines -> MdListBlocks (parseBlocks manyLines)

-- | Parse inline Markdown into a structured inline AST.
parseMarkdownInline :: Text -> [MdInline]
parseMarkdownInline = parseMarkdownInlineWith True True

-- | Parse inline Markdown with explicit fast-path flags for link and autolink
-- scanning (keeping unmatched '[' or '<' runs strictly linear).
parseMarkdownInlineWith :: Bool -> Bool -> Text -> [MdInline]
parseMarkdownInlineWith linksInit autolinksInit = coalesceText . go linksInit autolinksInit
 where
  go _ _ value | Text.null value = []
  go linksPossible autolinksPossible value
    | Just rest <- Text.stripPrefix "\\" value = case Text.uncons rest of
        Just ('\n', after) -> MdHardBreak : go linksPossible autolinksPossible after
        Just (character, after) | character `elem` markdownEscapes ->
          MdText (Text.singleton character) : go linksPossible autolinksPossible after
        _ -> MdText "\\" : go linksPossible autolinksPossible rest
    | Just (ticks, rest) <- takeDelimiterRun '`' value =
        case findClosingRun '`' (Text.length ticks) rest of
          Just (inside, after) ->
            MdCode (normalizeCodeSpan inside) : go linksPossible autolinksPossible after
          Nothing -> MdText ticks : go linksPossible autolinksPossible rest
    | Just rest <- Text.stripPrefix "**" value =
        parseDelimited linksPossible autolinksPossible "**" MdStrong rest
    | Just rest <- Text.stripPrefix "~~" value =
        parseDelimited linksPossible autolinksPossible "~~" MdStrike rest
    | Just rest <- Text.stripPrefix "*" value =
        parseDelimited linksPossible autolinksPossible "*" MdEmphasis rest
    | linksPossible, Just rest <- Text.stripPrefix "![" value =
        case parseMarkdownLink rest of
          Just (label, target, after) ->
            MdImage label target : go (Text.isInfixOf "](" after) autolinksPossible after
          Nothing -> MdText "![" : go False autolinksPossible rest
    | linksPossible, Just rest <- Text.stripPrefix "[" value =
        case parseMarkdownLink rest of
          Just (label, target, after) ->
            let labelInlines = parseMarkdownInlineWith (Text.isInfixOf "](" label) False label
            in MdLink label labelInlines target : go (Text.isInfixOf "](" after) autolinksPossible after
          Nothing -> MdText "[" : go False autolinksPossible rest
    | autolinksPossible, Just rest <- Text.stripPrefix "<" value
    , isExternalLink rest = case Text.breakOn ">" rest of
        (target, after) | not (Text.null after) ->
          MdAutoLink target : go linksPossible autolinksPossible (Text.drop 1 after)
        _ -> MdText "<" : go linksPossible False rest
    | Just rest <- Text.stripPrefix "\n" value =
        MdSoftBreak : go linksPossible autolinksPossible rest
    | otherwise =
        let specials = if linksPossible then "\\`*~![<\n" else "\\`*~<\n"
            (plainText, remainder) = Text.span (`notElem` (specials :: String)) value
        in if Text.null plainText
             then MdText (Text.take 1 value) : go linksPossible autolinksPossible (Text.drop 1 value)
             else MdText plainText : go linksPossible autolinksPossible remainder

  parseDelimited linksPossible autolinksPossible delimiter wrap rest =
    case breakOnUnescaped delimiter rest of
      Just (inside, after) ->
        wrap (parseMarkdownInlineWith (Text.isInfixOf "](" inside) autolinksPossible inside)
          : go linksPossible autolinksPossible after
      Nothing -> MdText delimiter : go linksPossible autolinksPossible rest

  markdownEscapes = "\\`*{}[]()#+-.!_>~|" :: String

coalesceText :: [MdInline] -> [MdInline]
coalesceText [] = []
coalesceText (MdText first : rest) =
  let (more, remaining) = spanText rest
  in MdText (if null more then first else Text.concat (first : more)) : coalesceText remaining
 where
  spanText (MdText t : xs) = let (ts, ys) = spanText xs in (t : ts, ys)
  spanText xs = ([], xs)
coalesceText (item : rest) = item : coalesceText rest

-- | Extract compact plain text directly from the parsed AST.
markdownDocumentPlainText :: [MdBlock] -> Text
markdownDocumentPlainText =
  Text.unwords . Text.words . LazyText.toStrict . Builder.toLazyText . foldMap plainBlock

markdownBlockPlainText :: MdBlock -> Text
markdownBlockPlainText block = markdownDocumentPlainText [block]

markdownInlinesPlainText :: [MdInline] -> Text
markdownInlinesPlainText =
  LazyText.toStrict . Builder.toLazyText . foldMap plainInline

plainBlock :: MdBlock -> Builder.Builder
plainBlock = \case
  MdHeading _ _ inlines -> foldMap plainInline inlines <> Builder.fromText " "
  MdParagraph inlines -> foldMap plainInline inlines <> Builder.fromText " "
  MdCodeBlock _ codeLines ->
    Builder.fromText (Text.intercalate " " codeLines) <> Builder.fromText " "
  MdBlockquote inner -> foldMap plainBlock inner <> Builder.fromText " "
  MdCallout _ _ titleText inner ->
    Builder.fromText titleText <> Builder.fromText " " <> foldMap plainBlock inner <> Builder.fromText " "
  MdList _ items -> foldMap plainItem items
  MdThematicBreak -> mempty
  MdTable _ headers rows ->
    foldMap (\cell -> foldMap plainInline cell <> Builder.fromText " ") headers
      <> foldMap (foldMap (\cell -> foldMap plainInline cell <> Builder.fromText " ")) rows
 where
  plainItem (MdListInline _ inlines) = foldMap plainInline inlines <> Builder.fromText " "
  plainItem (MdListBlocks blocks) = foldMap plainBlock blocks <> Builder.fromText " "

plainInline :: MdInline -> Builder.Builder
plainInline = \case
  MdText txt -> Builder.fromText txt
  MdSoftBreak -> Builder.fromText " "
  MdHardBreak -> Builder.fromText " "
  MdCode txt -> Builder.fromText txt
  MdStrong inner -> foldMap plainInline inner
  MdEmphasis inner -> foldMap plainInline inner
  MdStrike inner -> foldMap plainInline inner
  MdLink _ labelInlines _ -> foldMap plainInline labelInlines
  MdImage alt _ -> if Text.null (Text.strip alt) then mempty else Builder.fromText alt
  MdAutoLink target -> Builder.fromText target

-- | Extract document headings (level, raw text, slug) from the parsed AST.
extractDocumentHeadings :: Int -> [MdBlock] -> [(Int, Text, Text)]
extractDocumentHeadings offset = concatMap go
 where
  go (MdHeading lvl raw _) = [(min 6 (lvl + offset), raw, headingIdentifier raw)]
  go _ = []

-- | Remove a leading H1/setext heading when it duplicates the page title.
stripDuplicateLeadingHeading :: Text -> Text -> Text
stripDuplicateLeadingHeading pageTitle content =
  let strippedTitle = Text.toCaseFold (Text.strip pageTitle)
      dropLeadingBlank = dropWhile (Text.null . Text.strip)
  in case dropLeadingBlank (Text.lines content) of
       (first : rest)
         | Just (_, heading) <- markdownHeading first
         , Text.toCaseFold (Text.strip heading) == strippedTitle ->
             Text.unlines (dropLeadingBlank rest)
       (first : second : rest)
         | not (startsBlock first)
         , Just _ <- markdownSetext second
         , Text.toCaseFold (Text.strip first) == strippedTitle ->
             Text.unlines (dropLeadingBlank rest)
       _ -> content

headingIdentifier :: Text -> Text
headingIdentifier heading =
  let step (pendingDash, reversed) character
        | isAlphaNum character =
            (False, character : if pendingDash && not (null reversed) then '-' : reversed else reversed)
        | isSpace character || character == '-' = (not (null reversed), reversed)
        | otherwise = (pendingDash, reversed)
      (_, reversedIdentifier) = Text.foldl' step (False, []) (Text.toCaseFold heading)
      identifier = Text.pack (reverse reversedIdentifier)
  in if Text.null identifier then "section" else identifier

isExternalLink :: Text -> Bool
isExternalLink target = any (`Text.isPrefixOf` foldedPrefix)
  ["https://", "http://"]
 where
  foldedPrefix = Text.toCaseFold (Text.take 8 target)

isWordBoundaryChar :: Char -> Bool
isWordBoundaryChar c = isAlphaNum c || c == '_'

isLowerHexChar :: Char -> Bool
isLowerHexChar c = isDigit c || (c >= 'a' && c <= 'f')

-- ---------------------------------------------------------------------------
-- Internal block & inline scanner helpers
-- ---------------------------------------------------------------------------

paragraphText :: [Text] -> Text
paragraphText lines' = Text.intercalate "\n" (zipWith paragraphLine [1 :: Int ..] lines')
 where
  count = length lines'
  paragraphLine index line
    | index < count && "  " `Text.isSuffixOf` line = Text.strip line <> "\\"
    | otherwise = Text.strip line

markdownTableDelimiter :: Text -> Maybe [MdTableAlign]
markdownTableDelimiter line = do
  cells <- markdownTableRow line
  traverse tableAlignment cells

tableAlignment :: Text -> Maybe MdTableAlign
tableAlignment cell =
  let stripped = Text.strip cell
      left = ":" `Text.isPrefixOf` stripped
      right = ":" `Text.isSuffixOf` stripped
      withoutLeft = if left then Text.drop 1 stripped else stripped
      hyphens = if right then Text.dropEnd 1 withoutLeft else withoutLeft
  in if Text.length hyphens >= 3 && Text.all (== '-') hyphens
      then Just $ case (left, right) of
        (True, True) -> MdAlignCenter
        (True, False) -> MdAlignLeft
        (False, True) -> MdAlignRight
        (False, False) -> MdAlignDefault
      else Nothing

markdownTableRow :: Text -> Maybe [Text]
markdownTableRow raw =
  let (foundPipe, rawCells) = splitCells False [] [] 0 (Text.unpack (Text.strip raw))
      cells = trimOuterCells (map (Text.strip . Text.pack . reverse) (reverse rawCells))
  in if foundPipe && not (null cells) then Just cells else Nothing
 where
  splitCells found completed current _ [] = (found, current : completed)
  splitCells found completed current codeTicks ('\\' : character : remaining) =
    splitCells found completed (character : '\\' : current) codeTicks remaining
  splitCells found completed current codeTicks ('`' : remaining) =
    let (moreTicks, afterTicks) = span (== '`') remaining
        count = 1 + length moreTicks
        nextCodeTicks
          | codeTicks == 0 = count
          | codeTicks == count = 0
          | otherwise = codeTicks
    in splitCells found completed (replicate count '`' <> current) nextCodeTicks afterTicks
  splitCells _ completed current 0 ('|' : remaining) =
    splitCells True (current : completed) [] 0 remaining
  splitCells found completed current codeTicks (character : remaining) =
    splitCells found completed (character : current) codeTicks remaining
  trimOuterCells cells =
    let withoutLeading = case cells of
          first : remaining | Text.null first -> remaining
          _ -> cells
    in case reverse withoutLeading of
        lastCell : remaining | Text.null lastCell -> reverse remaining
        _ -> withoutLeading

markdownFence :: Text -> Maybe MarkdownFence
markdownFence line = case Text.uncons stripped of
  Just (marker, _) | indent <= 3 && marker `elem` ['`', '~'] ->
    let marks = Text.takeWhile (== marker) stripped
        count = Text.length marks
        info = Text.drop count stripped
    in if count >= 3 && (marker /= '`' || not (Text.any (== '`') info))
        then Just (MarkdownFence marker count info) else Nothing
  _ -> Nothing
 where
  indent = leadingSpaces line
  stripped = Text.drop indent line

closesFence :: MarkdownFence -> Text -> Bool
closesFence (MarkdownFence marker count _) line =
  let indent = leadingSpaces line
      stripped = Text.drop indent line
      marks = Text.takeWhile (== marker) stripped
  in indent <= 3 && Text.length marks >= count &&
    Text.all isSpace (Text.drop (Text.length marks) stripped)

markdownHeading :: Text -> Maybe (Int, Text)
markdownHeading line =
  let indent = leadingSpaces line
      stripped = Text.drop indent line
      marks = Text.takeWhile (== '#') stripped
      remainder = Text.drop (Text.length marks) stripped
      level = Text.length marks
      heading = trimClosingHeadingMarks (Text.strip remainder)
  in if indent <= 3 && level >= 1 && level <= 6 &&
      (Text.null remainder || maybe False isSpace (fst <$> Text.uncons remainder))
      then Just (level, heading) else Nothing

trimClosingHeadingMarks :: Text -> Text
trimClosingHeadingMarks value =
  let stripped = Text.stripEnd value
      withoutMarks = Text.dropWhileEnd (== '#') stripped
  in if Text.length withoutMarks < Text.length stripped &&
      maybe False isSpace (snd <$> Text.unsnoc withoutMarks)
      then Text.stripEnd withoutMarks else stripped

markdownSetext :: Text -> Maybe Int
markdownSetext line =
  let stripped = Text.strip line
  in if not (Text.null stripped) && Text.all (== '=') stripped then Just 1
     else if Text.length stripped >= 2 && Text.all (== '-') stripped then Just 2
     else Nothing

startsBlock :: Text -> Bool
startsBlock line = Text.null (Text.strip line) ||
  maybe False (const True) (markdownFence line) ||
  maybe False (const True) (markdownHeading line) || isRule line || isBullet line ||
  isOrdered line || isBlockquote line || isIndentedCode line

isRule :: Text -> Bool
isRule line =
  let compact = Text.filter (/= ' ') (Text.strip line)
  in Text.length compact >= 3 && any (\c -> Text.all (== c) compact) ['-', '*', '_']

isBullet :: Text -> Bool
isBullet line = maybe False ((== TagUnordered) . listKind) (markdownListMarker line)

isOrdered :: Text -> Bool
isOrdered line = maybe False ((== TagOrdered) . listKind) (markdownListMarker line)

markdownListMarker :: Text -> Maybe MarkdownListMarker
markdownListMarker line =
  let indent = leadingSpaces line
      stripped = Text.drop indent line
      markerBody kind markerWidth start body = Just MarkdownListMarker
        { listKind = kind
        , listIndent = indent
        , listContentIndent = indent + markerWidth
        , listStart = start
        , listBody = Text.dropWhile isSpace body
        }
  in case Text.uncons stripped of
      Just (marker, afterMarker) | marker `elem` ['-', '*', '+'] &&
        (Text.null afterMarker || maybe False isSpace (fst <$> Text.uncons afterMarker)) ->
          markerBody TagUnordered 2 1 afterMarker
      _ ->
        let digits = Text.takeWhile isDigit stripped
            suffix = Text.drop (Text.length digits) stripped
        in case Text.uncons suffix of
            Just (delimiter, afterDelimiter)
              | not (Text.null digits)
              , Text.length digits <= 9
              , delimiter `elem` ['.', ')']
              , Text.null afterDelimiter || maybe False isSpace (fst <$> Text.uncons afterDelimiter)
              -> markerBody TagOrdered (Text.length digits + 2)
                   (read (Text.unpack digits)) afterDelimiter
            _ -> Nothing

collectListItems :: MarkdownListMarker -> [Text] -> ([[Text]], [Text])
collectListItems first = go [listBody first] (listContentIndent first) []
 where
  kind = listKind first
  baseIndent = listIndent first
  go current _ completed [] = (reverse (reverse current : completed), [])
  go current contentIndent completed remaining@(line : rest) =
    case markdownListMarker line of
      Just marker | listIndent marker == baseIndent && listKind marker == kind ->
        go [listBody marker] (listContentIndent marker) (reverse current : completed) rest
      Just marker | listIndent marker <= baseIndent ->
        (reverse (reverse current : completed), remaining)
      _ | Text.null (Text.strip line) -> go ("" : current) contentIndent completed rest
        | leadingSpaces line >= contentIndent ->
            go (Text.drop contentIndent line : current) contentIndent completed rest
        | otherwise -> (reverse (reverse current : completed), remaining)

dropTrailingBlank :: [Text] -> [Text]
dropTrailingBlank = reverse . dropWhile (Text.null . Text.strip) . reverse

isBlockquote :: Text -> Bool
isBlockquote line = leadingSpaces line <= 3 &&
  ">" `Text.isPrefixOf` Text.drop (leadingSpaces line) line

unquoteLine :: Text -> Text
unquoteLine line =
  let afterMarker = Text.drop 1 (Text.drop (leadingSpaces line) line)
  in fromMaybe afterMarker (Text.stripPrefix " " afterMarker)

isIndentedCode :: Text -> Bool
isIndentedCode line = Text.isPrefixOf "    " line || Text.isPrefixOf "\t" line

dropCodeIndent :: Text -> Text
dropCodeIndent line = fromMaybe (Text.drop 4 line) (Text.stripPrefix "\t" line)

leadingSpaces :: Text -> Int
leadingSpaces = Text.length . Text.takeWhile (== ' ')

takeDelimiterRun :: Char -> Text -> Maybe (Text, Text)
takeDelimiterRun marker value =
  let delimiter = Text.takeWhile (== marker) value
  in if Text.null delimiter then Nothing else
    Just (delimiter, Text.drop (Text.length delimiter) value)

findClosingRun :: Char -> Int -> Text -> Maybe (Text, Text)
findClosingRun marker expected = go []
 where
  go chunks value =
    let (plainChunk, atMarker) = Text.break (== marker) value
    in if Text.null atMarker then Nothing else
      let markerRun = Text.takeWhile (== marker) atMarker
          after = Text.drop (Text.length markerRun) atMarker
      in if Text.length markerRun == expected
          then Just (Text.concat (reverse (plainChunk : chunks)), after)
          else go (markerRun : plainChunk : chunks) after

breakOnUnescaped :: Text -> Text -> Maybe (Text, Text)
breakOnUnescaped delimiter = go []
 where
  go chunks value =
    let (before, match) = Text.breakOn delimiter value
    in if Text.null match then Nothing
       else if odd (Text.length (Text.takeWhileEnd (== '\\') before))
        then go (delimiter : before : chunks) (Text.drop (Text.length delimiter) match)
        else Just (Text.concat (reverse (before : chunks)),
          Text.drop (Text.length delimiter) match)

normalizeCodeSpan :: Text -> Text
normalizeCodeSpan value =
  let oneLine = Text.map (\character -> if character == '\n' then ' ' else character) value
  in if Text.length oneLine >= 2 && Text.head oneLine == ' ' && Text.last oneLine == ' ' &&
      Text.any (/= ' ') oneLine then Text.dropEnd 1 (Text.drop 1 oneLine) else oneLine

parseMarkdownLink :: Text -> Maybe (Text, Text, Text)
parseMarkdownLink value = do
  (label, afterLabel) <- breakOnUnescaped "](" value
  (rawTarget, after) <- takeBalancedTarget afterLabel
  destination <- markdownDestination rawTarget
  pure (label, destination, after)

takeBalancedTarget :: Text -> Maybe (Text, Text)
takeBalancedTarget = go (1 :: Int) []
 where
  go _ _ value | Text.null value = Nothing
  go depth chunks value =
    let (ordinary, special) = Text.break (`elem` ("\\()" :: String)) value
        nextChunks = if Text.null ordinary then chunks else ordinary : chunks
    in case Text.uncons special of
    Just ('\\', afterSlash) -> case Text.uncons afterSlash of
      Just (escapedCharacter, after) ->
        go depth (Text.singleton escapedCharacter : nextChunks) after
      Nothing -> Nothing
    Just ('(', after) -> go (depth + 1) ("(" : nextChunks) after
    Just (')', after) | depth == 1 -> Just (Text.concat (reverse nextChunks), after)
    Just (')', after) -> go (depth - 1) (")" : nextChunks) after
    Just (character, after) -> go depth (Text.singleton character : nextChunks) after
    Nothing -> Nothing

markdownDestination :: Text -> Maybe Text
markdownDestination raw =
  let stripped = Text.strip raw
  in case Text.stripPrefix "<" stripped of
      Just angle -> case Text.breakOn ">" angle of
        (destination, suffix) | not (Text.null suffix) &&
          Text.all isSpace (Text.drop 1 suffix) -> Just destination
        _ -> Nothing
      Nothing ->
        let destination = Text.takeWhile (not . isSpace) stripped
        in if Text.null destination then Nothing else Just destination
