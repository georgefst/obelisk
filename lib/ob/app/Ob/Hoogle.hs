-- | @ob hoogle@: a local Hoogle documentation server, which the dev shell stops when it exits (see @nix/module.nix@).
module Ob.Hoogle
  ( Action (..)
  , run
  ) where

import Control.Exception
import Control.Monad
import Data.Foldable
import Data.Maybe
import System.Directory
import System.Environment
import System.FilePath
import System.IO
import System.Posix.Signals
import System.Posix.Types
import System.Process
import Text.Read

data Action
  = Start Int
  | Stop
  | Restart Int
  deriving (Show)

run :: Action -> IO ()
run a = do
  -- Where the dev shell looks for it.
  pidFile <- (</> "ob-hoogle.pid") . fromMaybe "/tmp" . mfilter (not . null) <$> lookupEnv "TMPDIR"
  case a of
    Start port -> start pidFile port
    Stop -> stop pidFile
    Restart port -> stop pidFile *> start pidFile port

start :: FilePath -> Int -> IO ()
start pidFile port = do
  pid <- readPid pidFile
  alive <- maybe (pure False) running pid
  case pid of
    Just p | alive -> putStrLn $ "Hoogle server is already running (PID: " <> show p <> ")."
    _ -> do
      removePathForcibly pidFile
      started <- withFile "/dev/null" ReadWriteMode \devNull -> do
        (_, _, _, p) <-
          createProcess
            (proc "hoogle" ["server", "--local", "--port", show port])
              { std_in = UseHandle devNull
              , std_out = UseHandle devNull
              , std_err = UseHandle devNull
              , -- It outlives us, so it's not ours to interrupt.
                create_group = True
              }
        getPid p
      let shownPid = foldMap show started
      writeFile pidFile $ shownPid <> "\n"
      putStrLn $ "Hoogle server started on http://localhost:" <> show port <> " (PID: " <> shownPid <> ")"
  where
    running pid = either (\(_ :: IOException) -> False) (const True) <$> try (signalProcess nullSignal pid)

stop :: FilePath -> IO ()
stop pidFile =
  doesFileExist pidFile >>= \case
    True -> do
      traverse_ (\pid -> try @IOException $ signalProcess sigTERM pid) =<< readPid pidFile
      removePathForcibly pidFile
      putStrLn "Hoogle server stopped."
    False -> putStrLn "Hoogle server is not running."

readPid :: FilePath -> IO (Maybe CPid)
readPid pidFile =
  doesFileExist pidFile >>= \case
    True -> readMaybe <$> readFile' pidFile
    False -> pure Nothing
