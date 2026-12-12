module Gremlin.Web.Markdown
  ( RefTarget (..)
  , CommitSummary (..)
  , MarkdownLinkResolver (..)
  , defaultMarkdownLink
  , renderMarkdown
  , renderMarkdownWith
  , renderMarkdownWithOffset
  , renderPlainWithAutolinks
  , renderCodeSpan
  , markdownPlainText
  , stripDuplicateLeadingHeading
  , extractMarkdownHeadings
  , extractMarkdownCandidates
  , extractHexCandidates
  , resolveCommitSummaries
  , resolveMarkdownPath
  , normalizePortablePath
  , splitLinkFragment
  , fragmentHref
  , isMarkdownPath
  , isExternalLink
  , isWordBoundaryChar
  , isLowerHexChar
  , lookupRefTarget
  , escape
  , urlComponent
  , tshow
  , textBuilder
  , escapedBuilder
  , orElse
  ) where

import Control.Exception (Handler (..), IOException, catches)
import Data.Char (isAlphaNum, isDigit, isHexDigit, isSpace)
import Data.List (nub)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.Lazy as LazyText
import qualified Data.Text.Lazy.Builder as Builder
import Gremlin.PathSafety (isRepoMarkdownPath)
import Gremlin.Repository (Repository, gitText, gitTextInput, isInternalEventCommit)
import Gremlin.Types (GremlinError)
import Network.HTTP.Types (urlEncode)
import System.FilePath (takeExtension)

data RefTarget
  = IssueRef !Text !Text
  | DocRef !Text !Text !Text
  deriving stock (Eq, Show)

data CommitSummary = CommitSummary
  { commitFullSha :: !Text
  , commitSubject :: !Text
  }
  deriving stock (Eq, Show)

data MarkdownLinkResolver = MarkdownLinkResolver
  { mdLink :: !(Text -> Maybe Text)
  , mdMissingFileLink :: !(Text -> Maybe (Text, Text))
  , mdImageSrc :: !(Text -> Maybe Text)
  , mdRefPrefixes :: !(Map.Map Text RefTarget)
  , mdDocPaths :: !(Map.Map Text (Text, Text))
  , mdRepoMarkdown :: !(Set.Set Text)
  , mdCommits :: !(Map.Map Text CommitSummary)
  , mdAutolinks :: !Bool
  }

data MarkdownFence = MarkdownFence !Char !Int !Text

data MarkdownListKind = UnorderedList | OrderedList
  deriving stock (Eq)

data MarkdownListMarker = MarkdownListMarker
  { listKind :: !MarkdownListKind
  , listIndent :: !Int
  , listContentIndent :: !Int
  , listStart :: !Int
  , listBody :: !Text
  }

data TableAlignment = AlignDefault | AlignLeft | AlignCenter | AlignRight

escape :: Text -> Text
escape = Text.concatMap $ \case
  '&' -> "&amp;"
  '<' -> "&lt;"
  '>' -> "&gt;"
  '\"' -> "&quot;"
  '\'' -> "&#39;"
  character -> Text.singleton character

urlComponent :: Text -> Text
urlComponent = Text.decodeUtf8 . urlEncode True . Text.encodeUtf8

tshow :: Show a => a -> Text
tshow = Text.pack . show

textBuilder :: Text -> Builder.Builder
textBuilder = Builder.fromText

escapedBuilder :: Text -> Builder.Builder
escapedBuilder = Builder.fromText . escape

orElse :: Maybe a -> Maybe a -> Maybe a
orElse left@(Just _) _ = left
orElse Nothing right = right

renderMarkdown :: Text -> Text
renderMarkdown = renderMarkdownWith defaultMarkdownLink

renderMarkdownWith :: MarkdownLinkResolver -> Text -> Text
renderMarkdownWith = renderMarkdownWithOffset 0

renderMarkdownWithOffset :: Int -> MarkdownLinkResolver -> Text -> Text
renderMarkdownWithOffset headingOffset resolve input = LazyText.toStrict . Builder.toLazyText $
  renderBlocks headingOffset resolve (Text.lines input)

-- | Extract compact plain text directly from Markdown structure without
-- rendering HTML and stripping tags back out.
markdownPlainText :: Text -> Text
markdownPlainText input =
  Text.unwords . Text.words . LazyText.toStrict . Builder.toLazyText $
    plainBlocks (Text.lines input)
 where
  plainBlocks [] = mempty
  plainBlocks (line : rest)
    | Text.null (Text.strip line) = plainBlocks rest
    | Just fence <- markdownFence line =
        let (codeLines, remaining) = break (closesFence fence) rest
            afterFence = case remaining of [] -> []; _ : more -> more
        in textBuilder (Text.intercalate " " codeLines) <> textBuilder " " <> plainBlocks afterFence
    | Just (_, heading) <- markdownHeading line =
        plainInline True heading <> textBuilder " " <> plainBlocks rest
    | next : more <- rest
    , not (startsBlock line)
    , Just _ <- markdownSetext next =
        plainInline True (Text.strip line) <> textBuilder " " <> plainBlocks more
    | delimiter : more <- rest
    , Just headings <- markdownTableRow line
    , Just alignments <- markdownTableDelimiter delimiter
    , length headings == length alignments =
        let (bodyLines, remaining) = span (maybe False (const True) . markdownTableRow) more
            bodyRows = [cells | Just cells <- map markdownTableRow bodyLines]
            cellText cell = plainInline (Text.isInfixOf "](" cell) cell <> textBuilder " "
        in foldMap cellText headings <> foldMap (foldMap cellText) bodyRows <> plainBlocks remaining
    | isRule line = plainBlocks rest
    | isBlockquote line =
        let (quoted, remaining) = span isBlockquote (line : rest)
            inner = map unquoteLine quoted
            cleaned = case inner of
              (firstLine : bodyLines)
                | Just (_, _, _, _, titleText) <- parseCalloutHeader firstLine ->
                    titleText : bodyLines
              _ -> inner
        in plainBlocks cleaned <> textBuilder " " <> plainBlocks remaining
    | Just marker <- markdownListMarker line
    , listIndent marker <= 3 =
        let (items, remaining) = collectListItems marker rest
            plainItem rawLines = case dropTrailingBlank rawLines of
              [one] -> plainInline True (stripTaskPrefix one) <> textBuilder " "
              manyLines -> plainBlocks manyLines <> textBuilder " "
        in foldMap plainItem items <> plainBlocks remaining
    | isIndentedCode line =
        let (codeLines, remaining) = span
              (\candidate -> Text.null (Text.strip candidate) || isIndentedCode candidate)
              (line : rest)
        in textBuilder (Text.intercalate " " (map dropCodeIndent codeLines)) <> textBuilder " " <> plainBlocks remaining
    | otherwise =
        let (paragraph, remaining) = span (not . startsBlock) (line : rest)
        in plainInline True (paragraphText paragraph) <> textBuilder " " <> plainBlocks remaining

  stripTaskPrefix line = case Text.stripPrefix "[ ] " line of
    Just body -> body
    Nothing -> case Text.stripPrefix "[x] " (Text.toLower line) of
      Just lowerBody -> Text.drop (Text.length line - Text.length lowerBody) line
      Nothing -> line

  plainInline _ value | Text.null value = mempty
  plainInline linksPossible value
    | Just rest <- Text.stripPrefix "\\" value = case Text.uncons rest of
        Just ('\n', after) -> textBuilder " " <> plainInline linksPossible after
        Just (character, after) | character `elem` markdownEscapes ->
          textBuilder (Text.singleton character) <> plainInline linksPossible after
        _ -> textBuilder "\\" <> plainInline linksPossible rest
    | Just (ticks, rest) <- takeDelimiterRun '`' value =
        case findClosingRun '`' (Text.length ticks) rest of
          Just (inside, after) ->
            textBuilder (normalizeCodeSpan inside) <> plainInline linksPossible after
          Nothing -> textBuilder ticks <> plainInline linksPossible rest
    | Just rest <- Text.stripPrefix "**" value = plainDelimited linksPossible "**" rest
    | Just rest <- Text.stripPrefix "~~" value = plainDelimited linksPossible "~~" rest
    | Just rest <- Text.stripPrefix "*" value = plainDelimited linksPossible "*" rest
    | linksPossible, Just rest <- Text.stripPrefix "![" value =
        case parseMarkdownLink rest of
          Just (label, _, after) ->
            (if Text.null (Text.strip label) then mempty else plainInline False label) <>
            plainInline (Text.isInfixOf "](" after) after
          Nothing -> textBuilder "![" <> plainInline False rest
    | linksPossible, Just rest <- Text.stripPrefix "[" value =
        case parseMarkdownLink rest of
          Just (label, _, after) ->
            plainInline (Text.isInfixOf "](" label) label <>
            plainInline (Text.isInfixOf "](" after) after
          Nothing -> textBuilder "[" <> plainInline False rest
    | Just rest <- Text.stripPrefix "<" value, isExternalLink rest =
        case Text.breakOn ">" rest of
          (target, after) | not (Text.null after) ->
            textBuilder target <> plainInline linksPossible (Text.drop 1 after)
          _ -> textBuilder "<" <> plainInline linksPossible rest
    | Just rest <- Text.stripPrefix "\n" value =
        textBuilder " " <> plainInline linksPossible rest
    | otherwise =
        let specials = if linksPossible then "\\`*~![<\n" else "\\`*~<\n"
            (chunk, remainder) = Text.span (`notElem` (specials :: String)) value
        in if Text.null chunk
             then textBuilder (Text.take 1 value) <> plainInline linksPossible (Text.drop 1 value)
             else textBuilder chunk <> plainInline linksPossible remainder

  plainDelimited linksPossible delimiter rest = case breakOnUnescaped delimiter rest of
    Just (inside, after) ->
      plainInline (Text.isInfixOf "](" inside) inside <> plainInline linksPossible after
    Nothing -> textBuilder delimiter <> plainInline linksPossible rest

  markdownEscapes = "\\`*{}[]()#+-.!_>~|" :: String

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

extractMarkdownHeadings :: Int -> Text -> [(Int, Text, Text)]
extractMarkdownHeadings offset input = go False (Text.lines input)
 where
  go _ [] = []
  go inFence (line : rest)
    | isJust (markdownFence line) = go (not inFence) rest
    | inFence = go True rest
    | Just (lvl, heading) <- markdownHeading line =
        let finalLvl = min 6 (lvl + offset)
        in (finalLvl, heading, headingIdentifier heading) : go False rest
    | next : more <- rest
    , not (startsBlock line)
    , Just lvl <- markdownSetext next =
        let heading = Text.strip line
            finalLvl = min 6 (lvl + offset)
        in (finalLvl, heading, headingIdentifier heading) : go False more
    | otherwise = go False rest

renderBlocks :: Int -> MarkdownLinkResolver -> [Text] -> Builder.Builder
renderBlocks _ _ [] = mempty
renderBlocks offset resolve (line : rest)
  | Text.null (Text.strip line) = renderBlocks offset resolve rest
  | Just fence <- markdownFence line =
      let (codeLines, remaining) = break (closesFence fence) rest
          afterFence = case remaining of [] -> []; _ : more -> more
          MarkdownFence _ _ info = fence
          language = Text.takeWhile (not . isSpace) (Text.strip info)
          languageAttr = if Text.null language then mempty else
            textBuilder " data-language='" <> escapedBuilder language <> textBuilder "'"
      in textBuilder "<pre><code" <> languageAttr <> textBuilder ">" <>
         escapedBuilder (Text.intercalate "\n" codeLines) <>
         textBuilder "</code></pre>" <> renderBlocks offset resolve afterFence
  | Just (level, heading) <- markdownHeading line =
      headingBuilder resolve (min 6 (level + offset)) heading <> renderBlocks offset resolve rest
  | next : more <- rest
  , not (startsBlock line)
  , Just level <- markdownSetext next =
      headingBuilder resolve (min 6 (level + offset)) (Text.strip line) <> renderBlocks offset resolve more
  | delimiter : more <- rest
  , Just headings <- markdownTableRow line
  , Just alignments <- markdownTableDelimiter delimiter
  , length headings == length alignments =
      let (bodyLines, remaining) = span (maybe False (const True) . markdownTableRow) more
          bodyRows = [cells | Just cells <- map markdownTableRow bodyLines]
      in renderTable resolve headings alignments bodyRows <> renderBlocks offset resolve remaining
  | isRule line = textBuilder "<hr>" <> renderBlocks offset resolve rest
  | isBlockquote line =
      let (quoted, remaining) = span isBlockquote (line : rest)
      in renderBlockquoteOrCallout offset resolve (map unquoteLine quoted) <>
         renderBlocks offset resolve remaining
  | Just marker <- markdownListMarker line
  , listIndent marker <= 3 =
      let (items, remaining) = collectListItems marker rest
      in renderList offset resolve marker items <> renderBlocks offset resolve remaining
  | isIndentedCode line =
      let (codeLines, remaining) = span
            (\candidate -> Text.null (Text.strip candidate) || isIndentedCode candidate)
            (line : rest)
      in textBuilder "<pre><code>" <>
         escapedBuilder (Text.intercalate "\n" (map dropCodeIndent codeLines)) <>
         textBuilder "</code></pre>" <> renderBlocks offset resolve remaining
  | otherwise =
      let (paragraph, remaining) = span (not . startsBlock) (line : rest)
      in textBuilder "<p>" <> renderInlineBuilder resolve True (paragraphText paragraph) <>
         textBuilder "</p>" <> renderBlocks offset resolve remaining

headingBuilder :: MarkdownLinkResolver -> Int -> Text -> Builder.Builder
headingBuilder resolve level heading =
  let tag = tshow level
      identifier = headingIdentifier heading
  in textBuilder "<h" <> textBuilder tag <> textBuilder " id='" <>
     escapedBuilder identifier <> textBuilder "'>" <>
     renderInlineBuilder resolve True heading <> textBuilder "</h" <> textBuilder tag <>
     textBuilder ">"

parseCalloutHeader :: Text -> Maybe (Text, Text, Text, Maybe Bool, Text)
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
            in case kindKey of
              "note" -> Just ("note", "Note", "ⓘ", foldState, if Text.null customTitle then "Note" else customTitle)
              "tip" -> Just ("tip", "Tip", "✦", foldState, if Text.null customTitle then "Tip" else customTitle)
              "warning" -> Just ("warning", "Warning", "▲", foldState, if Text.null customTitle then "Warning" else customTitle)
              "important" -> Just ("important", "Important", "◆", foldState, if Text.null customTitle then "Important" else customTitle)
              "caution" -> Just ("caution", "Caution", "⊘", foldState, if Text.null customTitle then "Caution" else customTitle)
              _ -> Nothing
      _ -> Nothing

renderBlockquoteOrCallout :: Int -> MarkdownLinkResolver -> [Text] -> Builder.Builder
renderBlockquoteOrCallout offset resolve innerLines = case innerLines of
  (firstLine : bodyLines)
    | Just (kindClass, _, icon, foldState, titleText) <- parseCalloutHeader firstLine ->
        let bodyHtml = if null bodyLines then mempty else renderBlocks offset resolve bodyLines
            titleHtml = "<span class='callout-icon' aria-hidden='true'>" <> icon <> "</span><span>" <>
              escape titleText <> "</span>"
        in case foldState of
          Just isOpen ->
            textBuilder ("<details class='callout callout-" <> kindClass <> "'" <> (if isOpen then " open" else "") <>
              "><summary class='callout-title'>" <> titleHtml <> "</summary><div class='callout-body'>") <>
            bodyHtml <> textBuilder "</div></details>"
          Nothing ->
            textBuilder ("<aside class='callout callout-" <> kindClass <> "'><p class='callout-title'>" <>
              titleHtml <> "</p><div class='callout-body'>") <>
            bodyHtml <> textBuilder "</div></aside>"
  _ ->
    textBuilder "<blockquote>" <> renderBlocks offset resolve innerLines <> textBuilder "</blockquote>"

paragraphText :: [Text] -> Text
paragraphText lines' = Text.intercalate "\n" (zipWith paragraphLine [1 :: Int ..] lines')
 where
  count = length lines'
  paragraphLine index line
    | index < count && "  " `Text.isSuffixOf` line = Text.strip line <> "\\"
    | otherwise = Text.strip line

markdownTableDelimiter :: Text -> Maybe [TableAlignment]
markdownTableDelimiter line = do
  cells <- markdownTableRow line
  traverse tableAlignment cells

tableAlignment :: Text -> Maybe TableAlignment
tableAlignment cell =
  let stripped = Text.strip cell
      left = ":" `Text.isPrefixOf` stripped
      right = ":" `Text.isSuffixOf` stripped
      withoutLeft = if left then Text.drop 1 stripped else stripped
      hyphens = if right then Text.dropEnd 1 withoutLeft else withoutLeft
  in if Text.length hyphens >= 3 && Text.all (== '-') hyphens
      then Just $ case (left, right) of
        (True, True) -> AlignCenter
        (True, False) -> AlignLeft
        (False, True) -> AlignRight
        (False, False) -> AlignDefault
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

renderTable :: MarkdownLinkResolver -> [Text] -> [TableAlignment] -> [[Text]] -> Builder.Builder
renderTable resolve headings alignments rows =
  textBuilder "<div class='table-scroll'><table><thead><tr>" <>
  foldMap (uncurry (renderTableCell resolve "th")) (zip alignments headings) <>
  textBuilder "</tr></thead>" <>
  (if null rows then mempty else textBuilder "<tbody>" <>
    foldMap renderRow rows <> textBuilder "</tbody>") <>
  textBuilder "</table></div>"
 where
  columnCount = length headings
  renderRow cells = textBuilder "<tr>" <>
    foldMap (uncurry (renderTableCell resolve "td"))
      (zip alignments (take columnCount (cells <> repeat ""))) <>
    textBuilder "</tr>"

renderTableCell :: MarkdownLinkResolver -> Text -> TableAlignment -> Text -> Builder.Builder
renderTableCell resolve element alignment content =
  textBuilder "<" <> textBuilder element <> alignmentClass alignment <> textBuilder ">" <>
  renderInlineBuilder resolve (Text.isInfixOf "](" content) content <>
  textBuilder "</" <> textBuilder element <> textBuilder ">"

alignmentClass :: TableAlignment -> Builder.Builder
alignmentClass alignment = case alignment of
  AlignDefault -> mempty
  AlignLeft -> textBuilder " class='align-left'"
  AlignCenter -> textBuilder " class='align-center'"
  AlignRight -> textBuilder " class='align-right'"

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
isRule line = Text.strip line `elem` ["---", "***", "___"]

isBullet :: Text -> Bool
isBullet line = maybe False ((== UnorderedList) . listKind) (markdownListMarker line)

isOrdered :: Text -> Bool
isOrdered line = maybe False ((== OrderedList) . listKind) (markdownListMarker line)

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
          markerBody UnorderedList 2 1 afterMarker
      _ ->
        let digits = Text.takeWhile isDigit stripped
            suffix = Text.drop (Text.length digits) stripped
        in case Text.uncons suffix of
            Just (delimiter, afterDelimiter)
              | not (Text.null digits)
              , Text.length digits <= 9
              , delimiter `elem` ['.', ')']
              , Text.null afterDelimiter || maybe False isSpace (fst <$> Text.uncons afterDelimiter)
              -> markerBody OrderedList (Text.length digits + 2)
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

renderList :: Int -> MarkdownLinkResolver -> MarkdownListMarker -> [[Text]] -> Builder.Builder
renderList offset resolve marker items =
  let (opening, closing) = case listKind marker of
        UnorderedList -> (textBuilder "<ul>", textBuilder "</ul>")
        OrderedList ->
          let startAttr = if listStart marker == 1 then mempty else
                textBuilder " start='" <> textBuilder (tshow (listStart marker)) <> textBuilder "'"
          in (textBuilder "<ol" <> startAttr <> textBuilder ">", textBuilder "</ol>")
  in opening <> foldMap (renderListItem offset resolve) items <> closing

renderListItem :: Int -> MarkdownLinkResolver -> [Text] -> Builder.Builder
renderListItem offset resolve rawLines =
  let lines' = dropTrailingBlank rawLines
      contents = case lines' of
        [one] -> renderTaskOrInline resolve one
        _ -> renderBlocks offset resolve lines'
  in textBuilder "<li>" <> contents <> textBuilder "</li>"

renderTaskOrInline :: MarkdownLinkResolver -> Text -> Builder.Builder
renderTaskOrInline resolve line = case Text.stripPrefix "[ ] " line of
  Just body -> checkboxBuilder False <> renderInlineBuilder resolve True body
  Nothing -> case Text.stripPrefix "[x] " (Text.toLower line) of
    Just lowerBody ->
      let originalBody = Text.drop (Text.length line - Text.length lowerBody) line
      in checkboxBuilder True <> renderInlineBuilder resolve True originalBody
    Nothing -> renderInlineBuilder resolve True line
 where
  checkboxBuilder checked = textBuilder (if checked
    then "<input type='checkbox' disabled checked> "
    else "<input type='checkbox' disabled> ")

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

renderInlineBuilder :: MarkdownLinkResolver -> Bool -> Text -> Builder.Builder
renderInlineBuilder resolve linksPossible = renderInlineWith resolve linksPossible True

renderInlineWith :: MarkdownLinkResolver -> Bool -> Bool -> Text -> Builder.Builder
renderInlineWith _ _ _ value | Text.null value = mempty
renderInlineWith resolve linksPossible autolinksPossible value
  | Just rest <- Text.stripPrefix "\\" value = case Text.uncons rest of
      Just ('\n', after) -> textBuilder "<br>\n" <> continue linksPossible autolinksPossible after
      Just (character, after) | character `elem` markdownEscapes ->
        escapedBuilder (Text.singleton character) <>
        continue linksPossible autolinksPossible after
      _ -> escapedBuilder "\\" <> continue linksPossible autolinksPossible rest
  | Just (ticks, rest) <- takeDelimiterRun '`' value =
      case findClosingRun '`' (Text.length ticks) rest of
        Just (inside, after) ->
          renderCodeSpan resolve (normalizeCodeSpan inside) <>
          continue linksPossible autolinksPossible after
        Nothing -> escapedBuilder ticks <> continue linksPossible autolinksPossible rest
  | Just rest <- Text.stripPrefix "**" value =
      renderDelimited resolve linksPossible autolinksPossible "**" "strong" rest
  | Just rest <- Text.stripPrefix "~~" value =
      renderDelimited resolve linksPossible autolinksPossible "~~" "del" rest
  | Just rest <- Text.stripPrefix "*" value =
      renderDelimited resolve linksPossible autolinksPossible "*" "em" rest
  | linksPossible, Just rest <- Text.stripPrefix "![" value =
      case parseMarkdownLink rest of
        Just (label, target, after) -> renderImage resolve label target <>
          continue (Text.isInfixOf "](" after) autolinksPossible after
        Nothing -> escapedBuilder "![" <> continue False autolinksPossible rest
  | linksPossible, Just rest <- Text.stripPrefix "[" value =
      case parseMarkdownLink rest of
        Just (label, target, after) -> renderLink resolve label target <>
          continue (Text.isInfixOf "](" after) autolinksPossible after
        Nothing -> escapedBuilder "[" <> continue False autolinksPossible rest
  | autolinksPossible, Just rest <- Text.stripPrefix "<" value
  , isExternalLink rest = case Text.breakOn ">" rest of
      (target, after) | not (Text.null after) ->
        externalLink target (escapedBuilder target) <>
        continue linksPossible autolinksPossible (Text.drop 1 after)
      _ -> escapedBuilder "<" <> continue linksPossible False rest
  | Just rest <- Text.stripPrefix "\n" value =
      textBuilder "\n" <> continue linksPossible autolinksPossible rest
  | otherwise =
      let specials = if linksPossible then "\\`*~![<\n" else "\\`*~<\n"
          (plainText, remainder) = Text.span (`notElem` (specials :: String)) value
      in if Text.null plainText
          then escapedBuilder (Text.take 1 value) <>
            continue linksPossible autolinksPossible (Text.drop 1 value)
          else renderPlainWithAutolinks resolve plainText <>
            continue linksPossible autolinksPossible remainder
 where
  continue = renderInlineWith resolve
  markdownEscapes = "\\`*{}[]()#+-.!_>~|" :: String

isWordBoundaryChar :: Char -> Bool
isWordBoundaryChar c = isAlphaNum c || c == '_'

isLowerHexChar :: Char -> Bool
isLowerHexChar c = isDigit c || (c >= 'a' && c <= 'f')

lookupRefTarget :: Map.Map Text RefTarget -> Text -> Maybe RefTarget
lookupRefTarget prefixes hexRun
  | len < 8 || len > 32 = Nothing
  | otherwise = case Map.lookup (Text.take 8 hexRun) prefixes of
      Just target@(IssueRef fullId _) | hexRun `Text.isPrefixOf` fullId -> Just target
      Just target@(DocRef fullId _ _) | hexRun `Text.isPrefixOf` fullId -> Just target
      _ -> Nothing
 where
  len = Text.length hexRun

renderRefAnchor :: RefTarget -> Text -> Builder.Builder
renderRefAnchor (IssueRef fullId issueTitle) label =
  textBuilder "<a class='issue-ref-link' href='/issue/" <> escapedBuilder fullId <>
  textBuilder "' title='Issue: " <> escapedBuilder issueTitle <>
  textBuilder "'><code>" <> escapedBuilder label <> textBuilder "</code></a>"
renderRefAnchor (DocRef fullId docTitle docPath) label =
  textBuilder "<a class='doc-ref-link' href='/doc/" <> escapedBuilder (urlComponent fullId) <>
  textBuilder "' title='Document: " <> escapedBuilder docTitle <>
  textBuilder " (" <> escapedBuilder docPath <> textBuilder ")'><code>" <>
  escapedBuilder label <> textBuilder "</code></a>"

renderDocPathAnchor :: Text -> Text -> Text -> Text -> Builder.Builder
renderDocPathAnchor docId docTitle suffix label =
  textBuilder "<a class='doc-ref-link' href='/doc/" <> escapedBuilder (urlComponent docId) <>
  escapedBuilder suffix <> textBuilder "' title='Document: " <> escapedBuilder docTitle <>
  textBuilder "'><code>" <> escapedBuilder label <> textBuilder "</code></a>"

renderRepoFileAnchor :: Text -> Text -> Text -> Builder.Builder
renderRepoFileAnchor normPath suffix label =
  textBuilder "<a class='doc-ref-link' href='/file?path=" <> escapedBuilder (urlComponent normPath) <>
  escapedBuilder suffix <> textBuilder "' title='Repository file: " <> escapedBuilder normPath <>
  textBuilder "'><code>" <> escapedBuilder label <> textBuilder "</code></a>"

renderCommitAnchor :: CommitSummary -> Text -> Builder.Builder
renderCommitAnchor CommitSummary {..} label =
  textBuilder "<a class='commit-ref-link' href='/commit/" <> escapedBuilder commitFullSha <>
  textBuilder "' title='Commit: " <> escapedBuilder commitSubject <>
  textBuilder "'><code>" <> escapedBuilder label <> textBuilder "</code></a>"

renderCodeSpan :: MarkdownLinkResolver -> Text -> Builder.Builder
renderCodeSpan resolve code
  | not (mdAutolinks resolve) || Text.null trimmed || Text.any isSpace trimmed = plainCode
  | "gremlin:/" `Text.isPrefixOf` trimmed =
      let (rawPath, frag) = splitLinkFragment trimmed
      in case resolveMarkdownPath Nothing rawPath >>= (`Map.lookup` mdDocPaths resolve) of
        Just (docId, docTitle) -> renderDocPathAnchor docId docTitle (fragmentHref frag) code
        Nothing -> plainCode
  | Just hexPart <- Text.stripPrefix "gremlin:" trimmed
  , Text.all isLowerHexChar hexPart
  , Just target <- lookupRefTarget (mdRefPrefixes resolve) hexPart =
      renderRefAnchor target code
  | Text.all isLowerHexChar trimmed
  , Just target <- lookupRefTarget (mdRefPrefixes resolve) trimmed =
      renderRefAnchor target code
  | Text.all isLowerHexChar trimmed
  , Text.length trimmed >= 7 && Text.length trimmed <= 40
  , Just commitInfo <- Map.lookup trimmed (mdCommits resolve) =
      renderCommitAnchor commitInfo code
  | let (rawPath, frag) = splitLinkFragment trimmed
  , isMarkdownPath rawPath
  , Just normPath <- normalizePortablePath rawPath =
      if Set.member normPath (mdRepoMarkdown resolve)
        then renderRepoFileAnchor normPath (fragmentHref frag) code
        else case Map.lookup ("gremlin:/" <> normPath) (mdDocPaths resolve) of
          Just (docId, docTitle) -> renderDocPathAnchor docId docTitle (fragmentHref frag) code
          Nothing -> plainCode
  | otherwise = plainCode
 where
  trimmed = Text.strip code
  plainCode = textBuilder "<code>" <> escapedBuilder code <> textBuilder "</code>"

renderPlainWithAutolinks :: MarkdownLinkResolver -> Text -> Builder.Builder
renderPlainWithAutolinks resolve input
  | not (mdAutolinks resolve) = escapedBuilder input
  | otherwise = go True input
 where
  go _ text | Text.null text = mempty
  go atBoundary text
    | atBoundary, Just (anchor, rest) <- matchBareUrl text =
        anchor <> go False rest
    | atBoundary, Just (anchor, rest) <- matchBareGremlinDoc resolve text =
        anchor <> go False rest
    | atBoundary, Just (anchor, rest) <- matchBareGremlinHash resolve text =
        anchor <> go False rest
    | atBoundary, Just (anchor, rest) <- matchBareHexRef resolve text =
        anchor <> go False rest
    | atBoundary, Just (anchor, rest) <- matchBareRepoMarkdown resolve text =
        anchor <> go False rest
    | otherwise = case Text.uncons text of
        Nothing -> mempty
        Just (c, _)
          | isWordBoundaryChar c ->
              let (wordRun, rest) = Text.span isWordBoundaryChar text
              in escapedBuilder wordRun <> go False rest
          | otherwise ->
              let (nonWordRun, rest) = Text.span (not . isWordBoundaryChar) text
              in escapedBuilder nonWordRun <> go True rest

matchBareUrl :: Text -> Maybe (Builder.Builder, Text)
matchBareUrl text
  | isExternalLink text =
      let (raw, rest) = Text.span isUrlTokenChar text
          (url, trailing) = trimUrlSuffix raw
          afterScheme = case Text.breakOn "://" url of
            (_, s) | Text.length s > 3 -> Text.drop 3 s
            _ -> ""
      in if not (Text.null afterScheme) && Text.any isAlphaNum (Text.takeWhile (/= '/') afterScheme)
           then Just (externalLink url (escapedBuilder url), trailing <> rest)
           else Nothing
  | otherwise = Nothing
 where
  isUrlTokenChar c = not (isSpace c) && c `notElem` ("<>\"'" :: String)

matchBareGremlinDoc :: MarkdownLinkResolver -> Text -> Maybe (Builder.Builder, Text)
matchBareGremlinDoc resolve text
  | "gremlin:/" `Text.isPrefixOf` text =
      let (raw, rest) = Text.span (\c -> not (isSpace c) && c `notElem` ("<>\"'" :: String)) text
          (candidate, trailing) = trimUrlSuffix raw
          (rawPath, frag) = splitLinkFragment candidate
      in case resolveMarkdownPath Nothing rawPath >>= (`Map.lookup` mdDocPaths resolve) of
           Just (docId, docTitle) ->
             Just (renderDocPathAnchor docId docTitle (fragmentHref frag) candidate, trailing <> rest)
           Nothing -> Nothing
  | otherwise = Nothing

matchBareGremlinHash :: MarkdownLinkResolver -> Text -> Maybe (Builder.Builder, Text)
matchBareGremlinHash resolve text
  | Just afterScheme <- Text.stripPrefix "gremlin:" text
  , not ("/" `Text.isPrefixOf` afterScheme) =
      let (hexRun, afterHex) = Text.span isLowerHexChar afterScheme
          nextBoundary = maybe True (not . isWordBoundaryChar . fst) (Text.uncons afterHex)
      in if nextBoundary
           then case lookupRefTarget (mdRefPrefixes resolve) hexRun of
             Just target -> Just (renderRefAnchor target ("gremlin:" <> hexRun), afterHex)
             Nothing -> Nothing
           else Nothing
  | otherwise = Nothing

matchBareHexRef :: MarkdownLinkResolver -> Text -> Maybe (Builder.Builder, Text)
matchBareHexRef resolve text = case Text.uncons text of
  Just (c, _) | isLowerHexChar c ->
    let (hexRun, afterHex) = Text.span isLowerHexChar text
        nextBoundary = maybe True (not . isWordBoundaryChar . fst) (Text.uncons afterHex)
        len = Text.length hexRun
    in if not nextBoundary || len < 7 || len > 40
         then Nothing
         else case lookupRefTarget (mdRefPrefixes resolve) hexRun of
           Just target -> Just (renderRefAnchor target hexRun, afterHex)
           Nothing -> case Map.lookup hexRun (mdCommits resolve) of
             Just commitInfo -> Just (renderCommitAnchor commitInfo hexRun, afterHex)
             Nothing -> Nothing
  _ -> Nothing

matchBareRepoMarkdown :: MarkdownLinkResolver -> Text -> Maybe (Builder.Builder, Text)
matchBareRepoMarkdown resolve text
  | Set.null (mdRepoMarkdown resolve) && Map.null (mdDocPaths resolve) = Nothing
  | otherwise =
      let (raw, rest) = Text.span (\c -> not (isSpace c) && c `notElem` ("<>\"'()[]{}" :: String)) text
          (candidate, trailing) = trimUrlSuffix raw
          (rawPath, frag) = splitLinkFragment candidate
      in if isMarkdownPath rawPath
           then case normalizePortablePath rawPath of
             Just normPath | Set.member normPath (mdRepoMarkdown resolve) ->
               Just (renderRepoFileAnchor normPath (fragmentHref frag) candidate, trailing <> rest)
             Just normPath | Just (docId, docTitle) <- Map.lookup ("gremlin:/" <> normPath) (mdDocPaths resolve) ->
               Just (renderDocPathAnchor docId docTitle (fragmentHref frag) candidate, trailing <> rest)
             _ -> Nothing
           else Nothing

trimUrlSuffix :: Text -> (Text, Text)
trimUrlSuffix raw = go raw ""
 where
  go current trailing = case Text.unsnoc current of
    Nothing -> (current, trailing)
    Just (prefix, c)
      | c `elem` (".,;:!?" :: String) -> go prefix (Text.cons c trailing)
      | c == ')' && countChar ')' prefix >= countChar '(' prefix -> go prefix (Text.cons c trailing)
      | c == ']' && countChar ']' prefix >= countChar '[' prefix -> go prefix (Text.cons c trailing)
      | c == '}' && countChar '}' prefix >= countChar '{' prefix -> go prefix (Text.cons c trailing)
      | otherwise -> (current, trailing)
  countChar ch = Text.length . Text.filter (== ch)

renderDelimited :: MarkdownLinkResolver -> Bool -> Bool -> Text -> Text -> Text -> Builder.Builder
renderDelimited resolve linksPossible autolinksPossible delimiter element rest =
  case breakOnUnescaped delimiter rest of
    Just (inside, after) -> textBuilder "<" <> textBuilder element <> textBuilder ">" <>
      renderInlineWith resolve (Text.isInfixOf "](" inside) autolinksPossible inside <>
      textBuilder "</" <> textBuilder element <> textBuilder ">" <>
      renderInlineWith resolve linksPossible autolinksPossible after
    Nothing -> escapedBuilder delimiter <> renderInlineWith resolve linksPossible autolinksPossible rest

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

renderLink :: MarkdownLinkResolver -> Text -> Text -> Builder.Builder
renderLink resolve label target
  | isExternalLink target = externalLink target labelHtml
  | Just href <- mdLink resolve target = textBuilder "<a href='" <> escapedBuilder href <>
      textBuilder "'>" <> labelHtml <> textBuilder "</a>"
  | Just (href, _) <- mdMissingFileLink resolve target =
      textBuilder "<a class='missing-file-link' href='" <> escapedBuilder href <>
      textBuilder "' title='Not in current checkout — click to search branches, history, or worktrees'>" <>
      labelHtml <> textBuilder "</a>"
  | otherwise = textBuilder "<span class='source-link'>" <> labelHtml <>
      (if Text.strip label == target then mempty else
        textBuilder " <code>" <> escapedBuilder target <> textBuilder "</code>") <>
      textBuilder "</span>"
 where
  labelResolve = resolve
    { mdMissingFileLink = const Nothing
    , mdRefPrefixes = Map.empty
    , mdDocPaths = Map.empty
    , mdRepoMarkdown = Set.empty
    , mdCommits = Map.empty
    , mdAutolinks = False
    }
  labelHtml = renderInlineBuilder labelResolve (Text.isInfixOf "](" label) label

renderImage :: MarkdownLinkResolver -> Text -> Text -> Builder.Builder
renderImage resolve label target
  | supportedDataImage target = textBuilder "<img src='" <> escapedBuilder target <>
      textBuilder "' alt='" <> escapedBuilder label <>
      textBuilder "' loading='lazy' decoding='async'>"
  | Just assetUrl <- mdImageSrc resolve target = textBuilder "<img src='" <> escapedBuilder assetUrl <>
      textBuilder "' alt='" <> escapedBuilder label <>
      textBuilder "' loading='lazy' decoding='async'>"
  | isExternalLink target = textBuilder "<span class='image-reference'>Image: " <>
      externalLink target (escapedBuilder displayLabel) <> textBuilder "</span>"
  | Just href <- mdLink resolve target = textBuilder "<span class='image-reference'>Image: " <>
      textBuilder "<a href='" <> escapedBuilder href <> textBuilder "'>" <>
      escapedBuilder displayLabel <> textBuilder "</a></span>"
  | otherwise = textBuilder "<span class='image-reference'>Image: " <>
      escapedBuilder displayLabel <> textBuilder "</span>"
 where
  displayLabel = if Text.null (Text.strip label) then "image" else Text.strip label

supportedDataImage :: Text -> Bool
supportedDataImage target = Text.length target <= 4 * 1024 * 1024 &&
  any (`Text.isPrefixOf` foldedPrefix)
    [ "data:image/png;base64,"
    , "data:image/jpeg;base64,"
    , "data:image/gif;base64,"
    , "data:image/webp;base64,"
    , "data:image/avif;base64,"
    ]
 where
  foldedPrefix = Text.toCaseFold (Text.take 32 target)

externalLink :: Text -> Builder.Builder -> Builder.Builder
externalLink target labelHtml = textBuilder "<a href='" <> escapedBuilder target <>
  textBuilder "' rel='noreferrer' target='_blank'>" <> labelHtml <> textBuilder "</a>"

isExternalLink :: Text -> Bool
isExternalLink target = any (`Text.isPrefixOf` foldedPrefix)
  ["https://", "http://"]
 where
  foldedPrefix = Text.toCaseFold (Text.take 8 target)

defaultMarkdownLink :: MarkdownLinkResolver
defaultMarkdownLink = MarkdownLinkResolver defaultLink (const Nothing) (const Nothing) Map.empty Map.empty Set.empty Map.empty True

defaultLink :: Text -> Maybe Text
defaultLink target =
  let (rawPath, fragment) = splitLinkFragment target
  in if Text.null rawPath
      then if Text.null fragment then Nothing else Just (fragmentHref fragment)
      else case normalizePortablePath rawPath of
        Just path | isMarkdownPath path -> Just
          ("/file?path=" <> urlComponent path <> fragmentHref fragment)
        _ -> Nothing

extractMarkdownCandidates :: Text -> [Text]
extractMarkdownCandidates text =
  [ norm
  | rawTok <- Text.words text
  , piece <- splitDelims rawTok
  , let (candidate, _) = trimUrlSuffix (stripWrappers piece)
        (rawPath, _) = splitLinkFragment candidate
  , not ("gremlin:/" `Text.isPrefixOf` rawPath)
  , not (isExternalLink rawPath)
  , isMarkdownPath rawPath
  , Just norm <- [normalizePortablePath rawPath]
  , isRepoMarkdownPath norm
  ]
 where
  splitDelims tok = Text.split (\c -> c `elem` ("()[]<>\"'`,;" :: String)) tok
  stripWrappers = Text.dropWhile (`elem` ("`\"'(<[{" :: String)) .
    Text.dropWhileEnd (`elem` ("`\"')>]}.,;:!?" :: String))

extractHexCandidates :: Text -> [Text]
extractHexCandidates = go True
 where
  go _ text | Text.null text = []
  go atBoundary text =
    let (nonHex, rest) = Text.span (not . isLowerHexChar) text
    in if Text.null rest
         then []
         else
           let prevBoundary = if Text.null nonHex then atBoundary
                 else maybe True (not . isWordBoundaryChar . snd) (Text.unsnoc nonHex)
               (hexRun, afterHex) = Text.span isLowerHexChar rest
               nextBoundary = maybe True (not . isWordBoundaryChar . fst) (Text.uncons afterHex)
               len = Text.length hexRun
           in if prevBoundary && nextBoundary && len >= 7 && len <= 40
                then hexRun : go False afterHex
                else go False afterHex

tryGitText :: IO a -> IO (Either Text a)
tryGitText action =
  (Right <$> action) `catches`
    [ Handler (\(err :: GremlinError) -> pure (Left (Text.pack (show err))))
    , Handler (\(err :: IOException) -> pure (Left (Text.pack (show err))))
    ]

resolveCommitSummaries :: Repository -> [Text] -> IO (Map.Map Text CommitSummary)
resolveCommitSummaries _ [] = pure Map.empty
resolveCommitSummaries repo candidates = do
  let validCandidates = filter (\t -> Text.length t >= 7 && Text.length t <= 40 && Text.all isLowerHexChar t) candidates
  if null validCandidates
    then pure Map.empty
    else do
      checkResult <- tryGitText $
        gitTextInput repo ["cat-file", "--batch-check"] (Text.encodeUtf8 (Text.unlines validCandidates))
      case checkResult of
        Left _ -> pure Map.empty
        Right output -> do
          let verified =
                [ (cand, sha)
                | (cand, line) <- zip validCandidates (Text.lines output)
                , sha : "commit" : _ <- [Text.words line]
                , Text.length sha == 40 && Text.all isHexDigit sha
                ]
              uniqueShas = nub (map snd verified)
          if null uniqueShas
            then pure Map.empty
            else do
              metaResult <- tryGitText $
                gitText repo (["show", "-s", "--format=%H%x09%ae%x09%s"] <> map Text.unpack uniqueShas)
              case metaResult of
                Left _ -> pure Map.empty
                Right metaOutput -> do
                  let bySha = Map.fromList
                        [ (sha, CommitSummary sha subject)
                        | line <- Text.lines metaOutput
                        , [sha, email, subject] <- [Text.splitOn "\t" line]
                        , not (isInternalEventCommit email subject)
                        ]
                  pure $ Map.fromList
                    [ (cand, summary)
                    | (cand, sha) <- verified
                    , Just summary <- [Map.lookup sha bySha]
                    ]

resolveMarkdownPath :: Maybe Text -> Text -> Maybe Text
resolveMarkdownPath _ rawPath | "gremlin:/" `Text.isPrefixOf` rawPath = do
  path <- normalizePortablePath (Text.drop 9 rawPath)
  pure ("gremlin:/" <> path)
resolveMarkdownPath basePath rawPath = do
  let baseDirectory = case basePath of
        Nothing -> ""
        Just base -> Text.intercalate "/" (dropLast (Text.splitOn "/" base))
      namespaced = maybe False ("gremlin:/" `Text.isPrefixOf`) basePath
      baseWithoutScheme = fromMaybe baseDirectory (Text.stripPrefix "gremlin:/" baseDirectory)
      combined = if Text.null baseWithoutScheme then rawPath else baseWithoutScheme <> "/" <> rawPath
  path <- normalizePortablePath combined
  pure (if namespaced then "gremlin:/" <> path else path)
 where
  dropLast [] = []
  dropLast values = init values

normalizePortablePath :: Text -> Maybe Text
normalizePortablePath path
  | Text.null path = Nothing
  | "/" `Text.isPrefixOf` path || "\\" `Text.isPrefixOf` path = Nothing
  | Text.any (== '\\') path = Nothing
  | isWindowsDrive path = Nothing
  | otherwise = Text.intercalate "/" . reverse <$> foldParts [] (Text.splitOn "/" path)
 where
  foldParts parts [] = Just parts
  foldParts parts (part : remaining)
    | Text.null part || part == "." = foldParts parts remaining
    | part == ".." = case parts of
        [] -> Nothing
        _ : parent -> foldParts parent remaining
    | otherwise = foldParts (part : parts) remaining
  isWindowsDrive value = case Text.unpack (Text.take 2 value) of
    [letter, ':'] -> isAlphaNum letter
    _ -> False

splitLinkFragment :: Text -> (Text, Text)
splitLinkFragment target = case Text.breakOn "#" target of
  (path, fragment) -> (path, Text.drop 1 fragment)

fragmentHref :: Text -> Text
fragmentHref fragment = if Text.null fragment then "" else "#" <> urlComponent fragment

isMarkdownPath :: Text -> Bool
isMarkdownPath path = Text.toLower (Text.pack (takeExtension (Text.unpack path)))
  `elem` [".md", ".markdown", ".mdown", ".mkd"]
