-- | Minimal zero-dependency typed HTML builder.
--
-- The 'Html' and 'Attr' constructors are intentionally unexported so all
-- dynamic text and attribute values are escaped by construction. Only explicit
-- 'rawHtml' calls bypass escaping for trusted static markup (e.g. embedded CSS
-- or pre-escaped JSON payloads inside @<script>@ tags).
module Gremlin.Web.Html
  ( Html
  , Attr
  , doctype
  , text
  , ttext
  , rawHtml
  , el
  , voidEl
  , attr
  , boolAttr
  , optAttr
  , whenAttr
  , class_
  , id_
  , href_
  , src_
  , type_
  , name_
  , value_
  , title_
  , role_
  , rel_
  , target_
  , action_
  , method_
  , for_
  , placeholder_
  , aria_
  , data_
  , whenHtml
  , maybeHtml
  , forHtml
  , intercalateHtml
  , escapeHtml
  , renderHtml
  , renderHtmlLazy
  , renderHtmlUtf8
  ) where

import qualified Data.ByteString as BS
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.Lazy as LazyText
import qualified Data.Text.Lazy.Builder as Builder

newtype Html = Html Builder.Builder
  deriving newtype (Semigroup, Monoid)

data Attr
  = Attr !Text !Text
  | BoolAttr !Text !Bool

doctype :: Html
doctype = Html (Builder.fromText "<!doctype html>")

text :: Text -> Html
text = Html . Builder.fromText . escapeHtml

ttext :: Show a => a -> Html
ttext = text . Text.pack . show

rawHtml :: Text -> Html
rawHtml = Html . Builder.fromText

el :: Text -> [Attr] -> Html -> Html
el tag attrs (Html body) = Html $
  Builder.singleton '<' <> Builder.fromText tag <> foldMap renderAttr attrs <>
  Builder.singleton '>' <> body <>
  Builder.fromText "</" <> Builder.fromText tag <> Builder.singleton '>'

voidEl :: Text -> [Attr] -> Html
voidEl tag attrs = Html $
  Builder.singleton '<' <> Builder.fromText tag <> foldMap renderAttr attrs <>
  Builder.singleton '>'

attr :: Text -> Text -> Attr
attr = Attr

boolAttr :: Text -> Bool -> Attr
boolAttr = BoolAttr

optAttr :: Text -> Maybe Text -> [Attr]
optAttr _ Nothing = []
optAttr key (Just val) = [Attr key val]

whenAttr :: Bool -> Attr -> [Attr]
whenAttr True a = [a]
whenAttr False _ = []

class_, id_, href_, src_, type_, name_, value_, title_, role_, rel_, target_, action_, method_, for_, placeholder_ :: Text -> Attr
class_ = Attr "class"
id_ = Attr "id"
href_ = Attr "href"
src_ = Attr "src"
type_ = Attr "type"
name_ = Attr "name"
value_ = Attr "value"
title_ = Attr "title"
role_ = Attr "role"
rel_ = Attr "rel"
target_ = Attr "target"
action_ = Attr "action"
method_ = Attr "method"
for_ = Attr "for"
placeholder_ = Attr "placeholder"

aria_, data_ :: Text -> Text -> Attr
aria_ suffix = Attr ("aria-" <> suffix)
data_ suffix = Attr ("data-" <> suffix)

whenHtml :: Bool -> Html -> Html
whenHtml True h = h
whenHtml False _ = mempty

maybeHtml :: Maybe a -> (a -> Html) -> Html
maybeHtml Nothing _ = mempty
maybeHtml (Just a) f = f a

forHtml :: Foldable t => t a -> (a -> Html) -> Html
forHtml xs f = foldMap f xs

intercalateHtml :: Html -> [Html] -> Html
intercalateHtml _ [] = mempty
intercalateHtml _ [x] = x
intercalateHtml sep (x : xs) = x <> foldMap (sep <>) xs

escapeHtml :: Text -> Text
escapeHtml = Text.concatMap $ \case
  '&' -> "&amp;"
  '<' -> "&lt;"
  '>' -> "&gt;"
  '\"' -> "&quot;"
  '\'' -> "&#39;"
  character -> Text.singleton character

renderAttr :: Attr -> Builder.Builder
renderAttr (Attr key val) =
  Builder.singleton ' ' <> Builder.fromText key <> Builder.fromText "='" <>
  Builder.fromText (escapeHtml val) <> Builder.singleton '\''
renderAttr (BoolAttr key True) =
  Builder.singleton ' ' <> Builder.fromText key
renderAttr (BoolAttr _ False) = mempty

renderHtml :: Html -> Text
renderHtml = LazyText.toStrict . renderHtmlLazy

renderHtmlLazy :: Html -> LazyText.Text
renderHtmlLazy (Html builder) = Builder.toLazyText builder

renderHtmlUtf8 :: Html -> BS.ByteString
renderHtmlUtf8 = Text.encodeUtf8 . renderHtml
