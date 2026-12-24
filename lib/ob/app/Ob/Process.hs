-- | Running other programs, much as a shell script does.
module Ob.Process
  ( exec
  , call
  , capture
  , succeeds
  ) where

import Data.List
import System.Exit
import System.IO
import System.Posix.Process (executeFile)
import System.Process

-- | Replace this process with another, as a shell script's @exec@ does, searching @PATH@ for it. Of the
-- 'CreateProcess', only the command and environment apply.
exec :: CreateProcess -> IO a
exec p = do
  -- What's buffered would be lost.
  hFlush stdout
  hFlush stderr
  case p.cmdspec of
    RawCommand c args -> executeFile c True args p.env
    ShellCommand s -> executeFile "/bin/sh" False ["-c", s] p.env

-- | Run a process to completion, and if it fails, exit with its exit code, as a shell script under @set -e@ does.
call :: CreateProcess -> IO ()
call p = exitOnFailure =<< withCreateProcess p {delegate_ctlc = True} \_ _ _ -> waitForProcess

-- | As 'call', returning the process's standard output, without its trailing newlines, as a shell's @$(…)@ does.
capture :: CreateProcess -> IO String
capture p = withCreateProcess p {std_out = CreatePipe, delegate_ctlc = True} \_ out _ h -> do
  o <- maybe (pure "") hGetContents' out
  exitOnFailure =<< waitForProcess h
  pure $ dropWhileEnd (== '\n') o

-- | Run a process to completion, hiding its standard error, as a shell's @2>/dev/null@ does, and say whether it
-- succeeded.
succeeds :: CreateProcess -> IO Bool
succeeds p = withFile "/dev/null" WriteMode \devNull ->
  (== ExitSuccess) <$> withCreateProcess p {std_err = UseHandle devNull, delegate_ctlc = True} \_ _ _ -> waitForProcess

exitOnFailure :: ExitCode -> IO ()
exitOnFailure = \case
  ExitSuccess -> pure ()
  c -> exitWith c
