{-# LANGUAGE TemplateHaskell #-}

module Gremlin.WebAssets
  ( gremlinIcon
  , pagellaBold
  , pagellaItalic
  , pagellaRegular
  ) where

import qualified Data.ByteString as BS
import Data.FileEmbed (embedFile)

gremlinIcon :: BS.ByteString
gremlinIcon = $(embedFile "assets/gremlin-icon.png")

pagellaRegular :: BS.ByteString
pagellaRegular = $(embedFile "assets/fonts/texgyrepagella-regular.woff2")

pagellaBold :: BS.ByteString
pagellaBold = $(embedFile "assets/fonts/texgyrepagella-bold.woff2")

pagellaItalic :: BS.ByteString
pagellaItalic = $(embedFile "assets/fonts/texgyrepagella-italic.woff2")
