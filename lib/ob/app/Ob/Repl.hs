-- | @ob repl@: a GHCi session over the app, with optimisation off and cross builds skipped.
module Ob.Repl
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
  -- ^ For @cabal repl@, after its own.
  }
  deriving (Show)

run :: Config -> IO a
run c = do
  setCrossCabalArgs
  exec . proc "cabal" $ replArgs c.targets <> c.args
