-- | Running a command against the wasm cross toolchain.
--
-- This wraps nix-haskell's per-target wrapper, which puts the unprefixed cross tools (ghc, ghc-pkg, cabal, ...) on
-- PATH. The wrapper is named after the compiler's target prefix, which depends on where the compiler came from, so we
-- take the first one on PATH, in the same order as @wasmTargetPrefixes@ in "Obelisk.Setup.Frontend.Wasm":
--
--   * @wasm32-unknown-wasip1@: haskell.nix's own compiler
--   * @wasm32-unknown-wasi@: the nixpkgs driver's compiler
--   * @wasm32-wasi@: a ghc-wasm-meta bindist
--
-- On top of that it adds two things:
--
--   * A stub @liblibdl.so@ on @LD_LIBRARY_PATH@. GHC's wasm dyld asks the host for @liblibdl.so@ while loading a @.so@;
--     @$OBELISK_WASM_LIBDL_DIR@ is exported by obelisk's dev shell so there is something to find.
--
--     On the current toolchain this earns its keep less than it looks. The lookup failing is only a
--     @-Wmissed-extra-shared-lib@ warning and the session works either way -- tested by unsetting the variable -- and
--     the stub does not even parse ("unknown subsection type 5" in dyld.mjs), so it changes what the warning says
--     rather than silencing it. Kept because older toolchains did fail the load; a candidate for deletion once nothing
--     needs it.
--
--   * @--builddir=dist-wasm@ for @cabal@, unless the caller passed one. This matters as soon as you want a wasm session
--     and a native session at the same time: @dist-newstyle/cache@ (@plan.json@ and friends) is shared across
--     compilers rather than split per platform, so two @cabal@s starting at once race to rewrite each other's plan.
--     Native cabal keeps the default @dist-newstyle@; the wasm side gets @dist-wasm@, which is where
--     "Obelisk.Setup.Frontend.Wasm" already puts its cross build.
module Ob.Wasm
  ( process
  , NoToolchain (..)
  ) where

import Control.Exception
import Control.Monad
import Data.List
import Data.Maybe
import System.Directory
import System.Environment
import System.Process

-- | A command, with its arguments, to run against the toolchain.
process :: [String] -> IO CreateProcess
process cmd = do
  wrapper <- maybe (throwIO NoToolchain) pure . listToMaybe =<< filterM (fmap isJust . findExecutable) targetPrefixes
  builddir <- fromMaybe "dist-wasm" . nonEmpty <$> lookupEnv "OB_WASM_BUILDDIR"
  libdl <- nonEmpty <$> lookupEnv "OBELISK_WASM_LIBDL_DIR"
  environment <- getEnvironment
  let args = case cmd of
        -- After the subcommand, so that `cabal --builddir=... build` stays valid.
        "cabal" : sub : rest
          | not $ any (\a -> a == "--builddir" || "--builddir=" `isPrefixOf` a) cmd ->
              "cabal" : sub : ("--builddir=" <> builddir) : rest
        _ -> cmd
      libraryPath = "LD_LIBRARY_PATH"
      childEnv = case libdl of
        Nothing -> environment
        Just dir ->
          (libraryPath, dir <> foldMap (':' :) (nonEmpty $ lookup libraryPath environment))
            : filter ((/= libraryPath) . fst) environment
  pure (proc wrapper args) {env = Just childEnv}
  where
    nonEmpty = mfilter (not . null)

data NoToolchain = NoToolchain
  deriving (Show)

instance Exception NoToolchain where
  displayException NoToolchain =
    "no wasm32 toolchain wrapper on PATH (looked for "
      <> intercalate ", " targetPrefixes
      <> "; is wasi32 in the project's shell.crossPlatforms?)"

targetPrefixes :: [String]
targetPrefixes = ["wasm32-unknown-wasip1", "wasm32-unknown-wasi", "wasm32-wasi"]
