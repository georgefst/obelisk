-- | @ob deploy@: build a NixOS system closure and switch a remote host to it.
--
-- This is a minimal NixOS deploy helper. It builds the target host's @system.build.toplevel@, copies the closure to the
-- host, and atomically activates it (system profile + @switch-to-configuration switch@).
--
-- Not handled (intentionally, for now):
--
--   * deploy staging directories (no on-disk deploy tree is created/managed)
--   * ssh key generation / known-hosts management (use your ssh config)
--   * config file rsync to the host
--   * host redirection / multi-host fan-out
--   * the macOS Docker VM remote builder for cross/native builds
--   * reboot detection for kernel/initrd changes (always a plain @switch@, never @boot@; reboot manually if the kernel
--     or initrd changed)
module Ob.Deploy
  ( Config (..)
  , run
  ) where

import Control.Monad
import Ob.Process
import System.Exit
import System.Process

data Config = Config
  { nixosConfig :: String
  , host :: String
  -- ^ As @user\@host@.
  }
  deriving (Show)

run :: Config -> IO ()
run c = do
  putStrLn $ "Building system closure for " <> c.nixosConfig <> "..."
  result <-
    capture
      -- A '#' makes it a flake reference.
      if '#' `elem` c.nixosConfig
        then proc "nix" ["build", "--no-link", "--print-out-paths", c.nixosConfig <> ".config.system.build.toplevel"]
        else proc "nix-build" ["--no-out-link", "-A", "config.system.build.toplevel", c.nixosConfig]
  when (null result) $ die "ob deploy: build produced no output path."
  putStrLn $ "Built " <> result

  -- Reusing the binary cache where possible.
  putStrLn $ "Copying closure to " <> c.host <> "..."
  call $ proc "nix-copy-closure" ["--to", "--use-substitutes", c.host, result]

  -- Update the system profile first, then switch. This order matches master so the new generation is recorded even if
  -- activation is interrupted.
  putStrLn $ "Activating " <> result <> " on " <> c.host <> "..."
  call $
    proc
      "ssh"
      [ c.host
      , "nix-env -p /nix/var/nix/profiles/system --set '"
          <> result
          <> "' && '"
          <> result
          <> "'/bin/switch-to-configuration switch"
      ]

  putStrLn $ "Deployed " <> result <> " to " <> c.host <> "."
