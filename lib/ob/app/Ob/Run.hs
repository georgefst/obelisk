-- | @ob run@: a development server, rebuilding and restarting the backend when sources change, or when Enter is
-- pressed.
module Ob.Run
  ( Config (..)
  , run
  ) where

import Control.Concurrent.Async
import Control.Concurrent.MVar
import Control.Exception
import Control.Monad
import Data.Foldable
import Ob.Cabal
import System.FSNotify
import System.FilePath
import System.IO
import System.IO.Error
import System.Process

data Config = Config
  { args :: [String]
  -- ^ For @cabal run@, after its own.
  }
  deriving (Show)

run :: Config -> IO a
run c = do
  setCrossCabalArgs
  -- Enter-to-restart needs a controlling terminal: without one (CI, editor tasks, headless shells) there's nothing to
  -- wait for.
  tty <- either (\(_ :: IOException) -> Nothing) Just <$> try (openFile "/dev/tty" ReadMode)
  forever do
    withBackend c.args $ maybe sourcesChange (race_ sourcesChange . enter) tty
    putStrLn "Restarting..."

-- | Run the backend while running the given action.
withBackend :: [String] -> IO a -> IO a
withBackend args act =
  bracket
    (createProcess . proc "cabal" $ ["run", "backend:exe:backend"] <> devOptions <> args)
    (\(_, _, _, p) -> terminateProcess p *> waitForProcess p)
    (const act)

-- | Wait for a source file to change.
sourcesChange :: IO ()
sourcesChange = withManager \m -> do
  changed <- newEmptyMVar
  for_ ["backend", "common", "frontend"] \d ->
    watchTree m d relevant . const . void $ tryPutMVar changed ()
  takeMVar changed
  where
    relevant e =
      takeExtension e.eventPath `elem` [".hs", ".cabal", ".project"] && case e of
        Added {}; Modified {}; Removed {} -> True
        _ -> False

-- | Wait for a line from the terminal, or for it to be closed.
enter :: Handle -> IO ()
enter h = catchJust (guard . isEOFError) (void $ hGetLine h) pure
