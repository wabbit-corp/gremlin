{-# LANGUAGE TemplateHaskell #-}

module Gremlin.WebAssets
  ( pagellaBold
  , pagellaItalic
  , pagellaRegular
  ) where

import qualified Data.ByteString as BS
import Data.FileEmbed (embedFile)

pagellaRegular :: BS.ByteString
pagellaRegular = $(embedFile "assets/fonts/texgyrepagella-regular.woff2")

pagellaBold :: BS.ByteString
pagellaBold = $(embedFile "assets/fonts/texgyrepagella-bold.woff2")

pagellaItalic :: BS.ByteString
pagellaItalic = $(embedFile "assets/fonts/texgyrepagella-italic.woff2")
