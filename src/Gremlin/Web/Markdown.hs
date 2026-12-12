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
  , renderMarkdownHtml
  , renderMarkdownHtmlWith
  , renderMarkdownHtmlWithOffset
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
  , urlComponent
  , tshow
  , orElse
  ) where

import Control.Exception (Handler (..), IOException, catches)
import Control.Monad (mfilter)
import Data.Char (isAlphaNum, isHexDigit, isSpace)
import Data.List (nub)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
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
import Gremlin.Web.Html
  ( Attr
  , Html
  , aria_
  , attr
  , boolAttr
  , class_
  , el
  , href_
  , id_
  , optAttr
  , rel_
  , renderHtml
  , src_
  , target_
  , text
  , title_
  , type_
  , voidEl
  , whenAttr
  , whenHtml
  )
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

urlComponent :: Text -> Text
urlComponent = Text.decodeUtf8 . urlEncode True . Text.encodeUtf8

tshow :: Show a => a -> Text
tshow = Text.pack . show

orElse :: Maybe a -> Maybe a -> Maybe a
orElse left@(Just _) _ = left
orElse Nothing right = right

renderMarkdown :: Text -> Text
renderMarkdown = renderHtml . renderMarkdownHtml

renderMarkdownWith :: MarkdownLinkResolver -> Text -> Text
renderMarkdownWith resolve = renderHtml . renderMarkdownHtmlWith resolve

renderMarkdownWithOffset :: Int -> MarkdownLinkResolver -> Text -> Text
renderMarkdownWithOffset headingOffset resolve =
  renderHtml . renderMarkdownHtmlWithOffset headingOffset resolve

renderMarkdownHtml :: Text -> Html
renderMarkdownHtml = renderMarkdownHtmlWith defaultMarkdownLink

renderMarkdownHtmlWith :: MarkdownLinkResolver -> Text -> Html
renderMarkdownHtmlWith = renderMarkdownHtmlWithOffset 0

renderMarkdownHtmlWithOffset :: Int -> MarkdownLinkResolver -> Text -> Html
renderMarkdownHtmlWithOffset headingOffset resolve input =
  foldMap (renderBlock headingOffset resolve) (parseMarkdownDocument input)

-- | Extract compact plain text directly from the shared Markdown AST.
markdownPlainText :: Text -> Text
markdownPlainText = markdownDocumentPlainText . parseMarkdownDocument

extractMarkdownHeadings :: Int -> Text -> [(Int, Text, Text)]
extractMarkdownHeadings offset = extractDocumentHeadings offset . parseMarkdownDocument

renderBlock :: Int -> MarkdownLinkResolver -> MdBlock -> Html
renderBlock offset resolve = \case
  MdCodeBlock maybeLang codeLines ->
    el "pre" [] $
      el "code" (optAttr "data-language" (mfilter (not . Text.null) maybeLang)) $
        text (Text.intercalate "\n" codeLines)
  MdHeading level rawText inlines ->
    let finalLevel = min 6 (level + offset)
        identifier = headingIdentifier rawText
    in el ("h" <> tshow finalLevel) [id_ identifier] (renderInlines resolve inlines)
  MdTable alignments headings rows ->
    renderTable resolve headings alignments rows
  MdThematicBreak -> voidEl "hr" []
  MdBlockquote inner ->
    el "blockquote" [] (foldMap (renderBlock offset resolve) inner)
  MdCallout kind foldState titleText inner ->
    let (kindClass, icon) = calloutMeta kind
        bodyHtml = foldMap (renderBlock offset resolve) inner
        titleHtml =
          el "span" [class_ "callout-icon", aria_ "hidden" "true"] (text icon) <>
          el "span" [] (text titleText)
    in case foldState of
      Just isOpen ->
        el "details" [class_ ("callout callout-" <> kindClass), boolAttr "open" isOpen] $
          el "summary" [class_ "callout-title"] titleHtml <>
          el "div" [class_ "callout-body"] bodyHtml
      Nothing ->
        el "aside" [class_ ("callout callout-" <> kindClass)] $
          el "p" [class_ "callout-title"] titleHtml <>
          el "div" [class_ "callout-body"] bodyHtml
  MdList MdUnorderedList items ->
    el "ul" [] (foldMap (renderListItem offset resolve) items)
  MdList (MdOrderedList start) items ->
    el "ol" (whenAttr (start /= 1) (attr "start" (tshow start)))
      (foldMap (renderListItem offset resolve) items)
  MdParagraph inlines ->
    el "p" [] (renderInlines resolve inlines)

calloutMeta :: MdCalloutKind -> (Text, Text)
calloutMeta = \case
  CalloutNote -> ("note", "ⓘ")
  CalloutTip -> ("tip", "✦")
  CalloutWarning -> ("warning", "▲")
  CalloutImportant -> ("important", "◆")
  CalloutCaution -> ("caution", "⊘")

renderListItem :: Int -> MarkdownLinkResolver -> MdListItem -> Html
renderListItem offset resolve = \case
  MdListInline checkbox inlines ->
    let prefix = case checkbox of
          Just True -> voidEl "input" [type_ "checkbox", boolAttr "disabled" True, boolAttr "checked" True] <> text " "
          Just False -> voidEl "input" [type_ "checkbox", boolAttr "disabled" True] <> text " "
          Nothing -> mempty
    in el "li" [] (prefix <> renderInlines resolve inlines)
  MdListBlocks blocks ->
    el "li" [] (foldMap (renderBlock offset resolve) blocks)

renderTable :: MarkdownLinkResolver -> [[MdInline]] -> [MdTableAlign] -> [[[MdInline]]] -> Html
renderTable resolve headings alignments rows =
  el "div" [class_ "table-scroll"] $
    el "table" [] $
      el "thead" [] (el "tr" [] (foldMap (uncurry (renderTableCell resolve "th")) (zip alignments headings))) <>
      whenHtml (not (null rows)) (el "tbody" [] (foldMap renderRow rows))
 where
  columnCount = length headings
  renderRow cells =
    el "tr" [] $
      foldMap (uncurry (renderTableCell resolve "td"))
        (zip alignments (take columnCount (cells <> repeat [])))

renderTableCell :: MarkdownLinkResolver -> Text -> MdTableAlign -> [MdInline] -> Html
renderTableCell resolve element alignment content =
  el element (alignmentAttr alignment) (renderInlines resolve content)

alignmentAttr :: MdTableAlign -> [Attr]
alignmentAttr = \case
  MdAlignDefault -> []
  MdAlignLeft -> [class_ "align-left"]
  MdAlignCenter -> [class_ "align-center"]
  MdAlignRight -> [class_ "align-right"]

renderInlines :: MarkdownLinkResolver -> [MdInline] -> Html
renderInlines resolve = foldMap (renderInline resolve)

renderInline :: MarkdownLinkResolver -> MdInline -> Html
renderInline resolve = \case
  MdText value -> renderPlainWithAutolinks resolve value
  MdSoftBreak -> text "\n"
  MdHardBreak -> voidEl "br" [] <> text "\n"
  MdCode code -> renderCodeSpan resolve code
  MdStrong inner -> el "strong" [] (renderInlines resolve inner)
  MdEmphasis inner -> el "em" [] (renderInlines resolve inner)
  MdStrike inner -> el "del" [] (renderInlines resolve inner)
  MdLink rawLabel labelInlines target -> renderLink resolve rawLabel labelInlines target
  MdImage alt target -> renderImage resolve alt target
  MdAutoLink target -> externalLink target (text target)

lookupRefTarget :: Map.Map Text RefTarget -> Text -> Maybe RefTarget
lookupRefTarget prefixes hexRun
  | len < 8 || len > 32 = Nothing
  | otherwise = case Map.lookup (Text.take 8 hexRun) prefixes of
      Just target@(IssueRef fullId _) | hexRun `Text.isPrefixOf` fullId -> Just target
      Just target@(DocRef fullId _ _) | hexRun `Text.isPrefixOf` fullId -> Just target
      _ -> Nothing
 where
  len = Text.length hexRun

renderRefAnchor :: RefTarget -> Text -> Html
renderRefAnchor (IssueRef fullId issueTitle) label =
  el "a" [class_ "issue-ref-link", href_ ("/issue/" <> fullId), title_ ("Issue: " <> issueTitle)] $
    el "code" [] (text label)
renderRefAnchor (DocRef fullId docTitle docPath) label =
  el "a" [class_ "doc-ref-link", href_ ("/doc/" <> urlComponent fullId), title_ ("Document: " <> docTitle <> " (" <> docPath <> ")")] $
    el "code" [] (text label)

renderDocPathAnchor :: Text -> Text -> Text -> Text -> Html
renderDocPathAnchor docId docTitle suffix label =
  el "a" [class_ "doc-ref-link", href_ ("/doc/" <> urlComponent docId <> suffix), title_ ("Document: " <> docTitle)] $
    el "code" [] (text label)

renderRepoFileAnchor :: Text -> Text -> Text -> Html
renderRepoFileAnchor normPath suffix label =
  el "a" [class_ "doc-ref-link", href_ ("/file?path=" <> urlComponent normPath <> suffix), title_ ("Repository file: " <> normPath)] $
    el "code" [] (text label)

renderCommitAnchor :: CommitSummary -> Text -> Html
renderCommitAnchor CommitSummary {..} label =
  el "a" [class_ "commit-ref-link", href_ ("/commit/" <> commitFullSha), title_ ("Commit: " <> commitSubject)] $
    el "code" [] (text label)

renderCodeSpan :: MarkdownLinkResolver -> Text -> Html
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
  plainCode = el "code" [] (text code)

renderPlainWithAutolinks :: MarkdownLinkResolver -> Text -> Html
renderPlainWithAutolinks resolve input
  | not (mdAutolinks resolve) = text input
  | otherwise = go True input
 where
  go _ value | Text.null value = mempty
  go atBoundary value
    | atBoundary, Just (anchor, rest) <- matchBareUrl value =
        anchor <> go False rest
    | atBoundary, Just (anchor, rest) <- matchBareGremlinDoc resolve value =
        anchor <> go False rest
    | atBoundary, Just (anchor, rest) <- matchBareGremlinHash resolve value =
        anchor <> go False rest
    | atBoundary, Just (anchor, rest) <- matchBareHexRef resolve value =
        anchor <> go False rest
    | atBoundary, Just (anchor, rest) <- matchBareRepoMarkdown resolve value =
        anchor <> go False rest
    | otherwise = case Text.uncons value of
        Nothing -> mempty
        Just (c, _)
          | isWordBoundaryChar c ->
              let (wordRun, rest) = Text.span isWordBoundaryChar value
              in text wordRun <> go False rest
          | otherwise ->
              let (nonWordRun, rest) = Text.span (not . isWordBoundaryChar) value
              in text nonWordRun <> go True rest

matchBareUrl :: Text -> Maybe (Html, Text)
matchBareUrl value
  | isExternalLink value =
      let (raw, rest) = Text.span isUrlTokenChar value
          (url, trailing) = trimUrlSuffix raw
          afterScheme = case Text.breakOn "://" url of
            (_, s) | Text.length s > 3 -> Text.drop 3 s
            _ -> ""
      in if not (Text.null afterScheme) && Text.any isAlphaNum (Text.takeWhile (/= '/') afterScheme)
           then Just (externalLink url (text url), trailing <> rest)
           else Nothing
  | otherwise = Nothing
 where
  isUrlTokenChar c = not (isSpace c) && c `notElem` ("<>\"'" :: String)

matchBareGremlinDoc :: MarkdownLinkResolver -> Text -> Maybe (Html, Text)
matchBareGremlinDoc resolve value
  | "gremlin:/" `Text.isPrefixOf` value =
      let (raw, rest) = Text.span (\c -> not (isSpace c) && c `notElem` ("<>\"'" :: String)) value
          (candidate, trailing) = trimUrlSuffix raw
          (rawPath, frag) = splitLinkFragment candidate
      in case resolveMarkdownPath Nothing rawPath >>= (`Map.lookup` mdDocPaths resolve) of
           Just (docId, docTitle) ->
             Just (renderDocPathAnchor docId docTitle (fragmentHref frag) candidate, trailing <> rest)
           Nothing -> Nothing
  | otherwise = Nothing

matchBareGremlinHash :: MarkdownLinkResolver -> Text -> Maybe (Html, Text)
matchBareGremlinHash resolve value
  | Just afterScheme <- Text.stripPrefix "gremlin:" value
  , not ("/" `Text.isPrefixOf` afterScheme) =
      let (hexRun, afterHex) = Text.span isLowerHexChar afterScheme
          nextBoundary = maybe True (not . isWordBoundaryChar . fst) (Text.uncons afterHex)
      in if nextBoundary
           then case lookupRefTarget (mdRefPrefixes resolve) hexRun of
             Just target -> Just (renderRefAnchor target ("gremlin:" <> hexRun), afterHex)
             Nothing -> Nothing
           else Nothing
  | otherwise = Nothing

matchBareHexRef :: MarkdownLinkResolver -> Text -> Maybe (Html, Text)
matchBareHexRef resolve value = case Text.uncons value of
  Just (c, _) | isLowerHexChar c ->
    let (hexRun, afterHex) = Text.span isLowerHexChar value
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

matchBareRepoMarkdown :: MarkdownLinkResolver -> Text -> Maybe (Html, Text)
matchBareRepoMarkdown resolve value
  | Set.null (mdRepoMarkdown resolve) && Map.null (mdDocPaths resolve) = Nothing
  | otherwise =
      let (raw, rest) = Text.span (\c -> not (isSpace c) && c `notElem` ("<>\"'()[]{}" :: String)) value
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

renderLink :: MarkdownLinkResolver -> Text -> [MdInline] -> Text -> Html
renderLink resolve rawLabel labelInlines target
  | isExternalLink target = externalLink target labelHtml
  | Just href <- mdLink resolve target = el "a" [href_ href] labelHtml
  | Just (href, _) <- mdMissingFileLink resolve target =
      el "a"
        [ class_ "missing-file-link"
        , href_ href
        , title_ "Not in current checkout — click to search branches, history, or worktrees"
        ]
        labelHtml
  | otherwise =
      el "span" [class_ "source-link"] $
        labelHtml <>
        whenHtml (Text.strip rawLabel /= target) (text " " <> el "code" [] (text target))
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

renderImage :: MarkdownLinkResolver -> Text -> Text -> Html
renderImage resolve label target
  | supportedDataImage target =
      voidEl "img" [src_ target, attr "alt" label, attr "loading" "lazy", attr "decoding" "async"]
  | Just assetUrl <- mdImageSrc resolve target =
      voidEl "img" [src_ assetUrl, attr "alt" label, attr "loading" "lazy", attr "decoding" "async"]
  | isExternalLink target =
      el "span" [class_ "image-reference"] (text "Image: " <> externalLink target (text displayLabel))
  | Just href <- mdLink resolve target =
      el "span" [class_ "image-reference"] (text "Image: " <> el "a" [href_ href] (text displayLabel))
  | otherwise =
      el "span" [class_ "image-reference"] (text ("Image: " <> displayLabel))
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

externalLink :: Text -> Html -> Html
externalLink target labelHtml =
  el "a" [href_ target, rel_ "noreferrer", target_ "_blank"] labelHtml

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
extractMarkdownCandidates input =
  [ norm
  | rawTok <- Text.words input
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
  go _ value | Text.null value = []
  go atBoundary value =
    let (nonHex, rest) = Text.span (not . isLowerHexChar) value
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
