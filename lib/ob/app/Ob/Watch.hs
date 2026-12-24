-- | @ob watch@: continuous type-error feedback from ghcid, over the session @ob repl@ starts. No server, no cross
-- builds.
module Ob.Watch
  ( Config (..)
  , run
  ) where

import Ob.Cabal
import Ob.Process
import System.Process

data Config = Config
  { targets :: [String]
  -- ^ The app's three libraries if none.
  , args :: [String]
  -- ^ For ghcid.
  }
  deriving (Show)

run :: Config -> IO a
run c = do
  setCrossCabalArgs
  exec . proc "ghcid" $ ["-c", unwords $ "cabal" : replArgs c.targets] <> c.args
