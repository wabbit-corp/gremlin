{-# LANGUAGE TemplateHaskell #-}

module Gremlin.WebAssets
  ( gremlinIcon
  , liveJavascript
  , pagellaBold
  , pagellaItalic
  , pagellaRegular
  , themeJavascript
  ) where

import qualified Data.ByteString as BS
import Data.FileEmbed (embedFile)

gremlinIcon :: BS.ByteString
gremlinIcon = $(embedFile "assets/gremlin-icon.png")

liveJavascript :: BS.ByteString
liveJavascript = $(embedFile "assets/live.js")

themeJavascript :: BS.ByteString
themeJavascript = $(embedFile "assets/theme.js")

pagellaRegular :: BS.ByteString
pagellaRegular = $(embedFile "assets/fonts/texgyrepagella-regular.woff2")

pagellaBold :: BS.ByteString
pagellaBold = $(embedFile "assets/fonts/texgyrepagella-bold.woff2")

pagellaItalic :: BS.ByteString
pagellaItalic = $(embedFile "assets/fonts/texgyrepagella-italic.woff2")
