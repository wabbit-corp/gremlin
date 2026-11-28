{-# LANGUAGE OverloadedStrings #-}

-- SPDX-License-Identifier: MIT
module Main (main) where

import Data.Functor.Identity (runIdentity)
import qualified Data.Map.Strict as Map
import Wabbit.CLI

main :: IO ()
main = do
  let options = (,) <$> orFalse (flag (Just "verbose") "Verbose" (Just 'v') [] Normal Nothing)
        <*> argument nonEmptyStringArgument (Just "path") (Just "Path to process") Normal
      tool = either (error . show) id (command "tool" "Example tool" options [] True)
  print (runIdentity (parseCommand (defaultParseConfig Map.empty) tool ["-v", "input.txt"]))
