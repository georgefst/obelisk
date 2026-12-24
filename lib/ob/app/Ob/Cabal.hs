-- | How @ob@ runs cabal over the app while developing it.
module Ob.Cabal
  ( devOptions
  , setCrossCabalArgs
  , replArgs
  ) where

import System.Environment

-- | Optimisation off, overriding any the project asks for, for faster rebuilds.
devOptions :: [String]
devOptions = "-O0" : devGhcOptions

devGhcOptions :: [String]
devGhcOptions =
  map
    ("--ghc-options=" <>)
    [ "-O0"
    , "-fno-specialise"
    , "-fno-expose-all-unfoldings"
    , "-fno-specialise-aggressively"
    , "-fno-late-specialise"
    , "-fno-cross-module-specialise"
    ]

-- | Pass 'devOptions' on to the frontend's cross build, which the backend's and frontend's @Setup.hs@ run with a cabal
-- of their own (see "Obelisk.Setup.Utils").
setCrossCabalArgs :: IO ()
setCrossCabalArgs = setEnv "OBELISK_CROSS_CABAL_ARGS" $ unwords devOptions

-- | Cabal's arguments for a GHCi session over the given targets, by default all three of the app's libraries, without
-- cross builds.
replArgs :: [String] -> [String]
replArgs targets =
  ["repl"]
    <> (if null targets then ["lib:backend", "lib:common", "lib:frontend"] else targets)
    <> ["-O0", "-f", "native"]
    <> devGhcOptions
