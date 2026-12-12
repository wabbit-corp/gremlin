-- | Web HTML renderer and Gremlin reference autolinker built on the shared
-- pure Markdown AST in 'Gremlin.Markdown'.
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
import Data.Char (isAlphaNum, isHexDigit, isSpace)
import Data.List (nub)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.Lazy as LazyText
import qualified Data.Text.Lazy.Builder as Builder
import Gremlin.Markdown
  ( MdBlock (..)
  , MdCalloutKind (..)
  , MdInline (..)
  , MdListItem (..)
  , MdListKind (..)
  , MdTableAlign (..)
  , extractDocumentHeadings
  , headingIdentifier
  , isExternalLink
  , isLowerHexChar
  , isWordBoundaryChar
  , markdownDocumentPlainText
  , parseMarkdownDocument
  , stripDuplicateLeadingHeading
  )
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
renderMarkdownWithOffset headingOffset resolve input =
  LazyText.toStrict . Builder.toLazyText $
    foldMap (renderBlock headingOffset resolve) (parseMarkdownDocument input)

-- | Extract compact plain text directly from the shared Markdown AST.
markdownPlainText :: Text -> Text
markdownPlainText = markdownDocumentPlainText . parseMarkdownDocument

extractMarkdownHeadings :: Int -> Text -> [(Int, Text, Text)]
extractMarkdownHeadings offset = extractDocumentHeadings offset . parseMarkdownDocument

renderBlock :: Int -> MarkdownLinkResolver -> MdBlock -> Builder.Builder
renderBlock offset resolve = \case
  MdCodeBlock maybeLang codeLines ->
    let languageAttr = case maybeLang of
          Just language | not (Text.null language) ->
            textBuilder " data-language='" <> escapedBuilder language <> textBuilder "'"
          _ -> mempty
    in textBuilder "<pre><code" <> languageAttr <> textBuilder ">" <>
       escapedBuilder (Text.intercalate "\n" codeLines) <>
       textBuilder "</code></pre>"
  MdHeading level rawText inlines ->
    let finalLevel = min 6 (level + offset)
        tag = tshow finalLevel
        identifier = headingIdentifier rawText
    in textBuilder "<h" <> textBuilder tag <> textBuilder " id='" <>
       escapedBuilder identifier <> textBuilder "'>" <>
       renderInlines resolve inlines <> textBuilder "</h" <> textBuilder tag <>
       textBuilder ">"
  MdTable alignments headings rows ->
    renderTable resolve headings alignments rows
  MdThematicBreak -> textBuilder "<hr>"
  MdBlockquote inner ->
    textBuilder "<blockquote>" <> foldMap (renderBlock offset resolve) inner <> textBuilder "</blockquote>"
  MdCallout kind foldState titleText inner ->
    let (kindClass, icon) = calloutMeta kind
        bodyHtml = foldMap (renderBlock offset resolve) inner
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
  MdList kind items ->
    let (opening, closing) = case kind of
          MdUnorderedList -> (textBuilder "<ul>", textBuilder "</ul>")
          MdOrderedList start ->
            let startAttr = if start == 1 then mempty else
                  textBuilder " start='" <> textBuilder (tshow start) <> textBuilder "'"
            in (textBuilder "<ol" <> startAttr <> textBuilder ">", textBuilder "</ol>")
    in opening <> foldMap (renderListItem offset resolve) items <> closing
  MdParagraph inlines ->
    textBuilder "<p>" <> renderInlines resolve inlines <> textBuilder "</p>"

calloutMeta :: MdCalloutKind -> (Text, Text)
calloutMeta = \case
  CalloutNote -> ("note", "ⓘ")
  CalloutTip -> ("tip", "✦")
  CalloutWarning -> ("warning", "▲")
  CalloutImportant -> ("important", "◆")
  CalloutCaution -> ("caution", "⊘")

renderListItem :: Int -> MarkdownLinkResolver -> MdListItem -> Builder.Builder
renderListItem offset resolve = \case
  MdListInline checkbox inlines ->
    let prefix = case checkbox of
          Just True -> textBuilder "<input type='checkbox' disabled checked> "
          Just False -> textBuilder "<input type='checkbox' disabled> "
          Nothing -> mempty
    in textBuilder "<li>" <> prefix <> renderInlines resolve inlines <> textBuilder "</li>"
  MdListBlocks blocks ->
    textBuilder "<li>" <> foldMap (renderBlock offset resolve) blocks <> textBuilder "</li>"

renderTable :: MarkdownLinkResolver -> [[MdInline]] -> [MdTableAlign] -> [[[MdInline]]] -> Builder.Builder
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
      (zip alignments (take columnCount (cells <> repeat []))) <>
    textBuilder "</tr>"

renderTableCell :: MarkdownLinkResolver -> Text -> MdTableAlign -> [MdInline] -> Builder.Builder
renderTableCell resolve element alignment content =
  textBuilder "<" <> textBuilder element <> alignmentClass alignment <> textBuilder ">" <>
  renderInlines resolve content <>
  textBuilder "</" <> textBuilder element <> textBuilder ">"

alignmentClass :: MdTableAlign -> Builder.Builder
alignmentClass = \case
  MdAlignDefault -> mempty
  MdAlignLeft -> textBuilder " class='align-left'"
  MdAlignCenter -> textBuilder " class='align-center'"
  MdAlignRight -> textBuilder " class='align-right'"

renderInlines :: MarkdownLinkResolver -> [MdInline] -> Builder.Builder
renderInlines resolve = foldMap (renderInline resolve)

renderInline :: MarkdownLinkResolver -> MdInline -> Builder.Builder
renderInline resolve = \case
  MdText value -> renderPlainWithAutolinks resolve value
  MdSoftBreak -> textBuilder "\n"
  MdHardBreak -> textBuilder "<br>\n"
  MdCode code -> renderCodeSpan resolve code
  MdStrong inner -> textBuilder "<strong>" <> renderInlines resolve inner <> textBuilder "</strong>"
  MdEmphasis inner -> textBuilder "<em>" <> renderInlines resolve inner <> textBuilder "</em>"
  MdStrike inner -> textBuilder "<del>" <> renderInlines resolve inner <> textBuilder "</del>"
  MdLink rawLabel labelInlines target -> renderLink resolve rawLabel labelInlines target
  MdImage alt target -> renderImage resolve alt target
  MdAutoLink target -> externalLink target (escapedBuilder target)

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

renderLink :: MarkdownLinkResolver -> Text -> [MdInline] -> Text -> Builder.Builder
renderLink resolve rawLabel labelInlines target
  | isExternalLink target = externalLink target labelHtml
  | Just href <- mdLink resolve target = textBuilder "<a href='" <> escapedBuilder href <>
      textBuilder "'>" <> labelHtml <> textBuilder "</a>"
  | Just (href, _) <- mdMissingFileLink resolve target =
      textBuilder "<a class='missing-file-link' href='" <> escapedBuilder href <>
      textBuilder "' title='Not in current checkout — click to search branches, history, or worktrees'>" <>
      labelHtml <> textBuilder "</a>"
  | otherwise = textBuilder "<span class='source-link'>" <> labelHtml <>
      (if Text.strip rawLabel == target then mempty else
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
  labelHtml = renderInlines labelResolve labelInlines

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
