{-# LANGUAGE CPP #-}

module Gremlin.HostEnv
  ( HostEnv (..)
  , defaultHostEnv
  , gremlinHomeDirectory
  ) where

import qualified Data.ByteString as BS
import Data.Time (UTCTime, getCurrentTime)
import Gremlin.Crypto (randomBytes)
import System.Directory (getHomeDirectory)
#ifdef mingw32_HOST_OS
import Data.Maybe (catMaybes)
import System.Environment (lookupEnv)
#endif

-- | Explicit host capabilities (home directory, wall clock, and CSPRNG
-- entropy) injected from the process boundary so domain operations and tests
-- never rely on ambient process state or @setEnv@.
data HostEnv = HostEnv
  { hostHomeDir :: !(IO FilePath)
  , hostNow :: !(IO UTCTime)
  , hostRandomBytes :: !(Int -> IO BS.ByteString)
  }

defaultHostEnv :: HostEnv
defaultHostEnv = HostEnv
  { hostHomeDir = gremlinHomeDirectory
  , hostNow = getCurrentTime
  , hostRandomBytes = randomBytes
  }

gremlinHomeDirectory :: IO FilePath
#ifdef mingw32_HOST_OS
gremlinHomeDirectory = do
  userProfile <- lookupEnv "USERPROFILE"
  homeEnv <- lookupEnv "HOME"
  case filter (not . null) (catMaybes [userProfile, homeEnv]) of
    override : _ -> pure override
    [] -> getHomeDirectory
#else
gremlinHomeDirectory = getHomeDirectory
#endif
