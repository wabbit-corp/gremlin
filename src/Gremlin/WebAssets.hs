{-# LANGUAGE TemplateHaskell #-}

module Gremlin.WebAssets
  ( appStylesheet
  , editorJavascript
  , editorStylesheet
  , gremlinIcon
  , katexFonts
  , liveJavascript
  , mermaidJavascriptGzip
  , pagellaBold
  , pagellaItalic
  , pagellaRegular
  , themeJavascript
  ) where

import qualified Data.ByteString as BS
import Data.FileEmbed (embedDir, embedFile)

appStylesheet :: BS.ByteString
appStylesheet = $(embedFile "assets/app.css")

gremlinIcon :: BS.ByteString
gremlinIcon = $(embedFile "assets/gremlin-icon.png")

liveJavascript :: BS.ByteString
liveJavascript = $(embedFile "assets/live.js")

themeJavascript :: BS.ByteString
themeJavascript = $(embedFile "assets/theme.js")

editorJavascript :: BS.ByteString
editorJavascript = $(embedFile "assets/editor.js")

editorStylesheet :: BS.ByteString
editorStylesheet = $(embedFile "assets/editor.css")

mermaidJavascriptGzip :: BS.ByteString
mermaidJavascriptGzip = $(embedFile "assets/mermaid.js.gz")

pagellaRegular :: BS.ByteString
pagellaRegular = $(embedFile "assets/fonts/texgyrepagella-regular.woff2")

pagellaBold :: BS.ByteString
pagellaBold = $(embedFile "assets/fonts/texgyrepagella-bold.woff2")

pagellaItalic :: BS.ByteString
pagellaItalic = $(embedFile "assets/fonts/texgyrepagella-italic.woff2")

katexFonts :: [(FilePath, BS.ByteString)]
katexFonts = $(embedDir "assets/fonts/katex")
