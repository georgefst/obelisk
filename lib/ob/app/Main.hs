{-# LANGUAGE ApplicativeDo #-}

module Main (main) where

import Control.Monad
import Data.Foldable
import Data.Functor
import Data.Maybe
import Network.Socket (PortNumber)
import Ob.Deploy qualified as Deploy
import Ob.Dev (Config (..))
import Ob.Dev.TUI qualified as TUI
import Ob.Dev.Web qualified as Web
import Ob.Hoogle qualified as Hoogle
import Ob.Init qualified as Init
import Ob.Repl qualified as Repl
import Ob.Run qualified as Run
import Ob.Watch qualified as Watch
import Options.Applicative
import Options.Applicative.Help.Pretty (pretty, vsep)
import System.Environment
import System.Exit
import System.IO

data Opts = Opts
  { cmd :: Rest -> Either String Cmd
  , backendPort :: Maybe PortNumber
  , frontendPort :: Maybe PortNumber
  }

data Cmd
  = TUI
  | Web Web.Config
  | Run Run.Config
  | Repl Repl.Config
  | Watch Watch.Config
  | Hoogle Hoogle.Action
  | Deploy Deploy.Config
  | Init Init.Config
  deriving (Show)

-- | What follows the first @--@, if there is one. "Options.Applicative" would take it for positional arguments like any
-- others, so it never sees it: see 'main'.
--
-- This only exists to copy the scripts' @[TARGETS...] [-- ARGS...]@ interfaces exactly, which optparse-applicative
-- can't express: it consumes the @--@, so @ob repl a -- b@ and @ob repl a b@ parse the same. Once @repl@ and @watch@
-- no longer need to match their scripts, drop it: @run@ can take positional arguments and pass them to @cabal run@
-- after a @--@, and the others can take extra arguments as a repeatable option (e.g. @--cabal-arg@).
type Rest = Maybe [String]

parser :: Parser Opts
parser = do
  backendPort <-
    optional . option auto $
      mconcat
        [ long "backend-port"
        , metavar "PORT"
        , help "Where the backend serves the app (default: any free port, kept from one reload to the next)"
        ]
  frontendPort <-
    optional . option auto $
      mconcat
        [ long "frontend-port"
        , metavar "PORT"
        , help "Where the frontend's GHCi session serves the page that boots it (default: any free port)"
        ]
  cmd <-
    fmap (fromMaybe $ noRest TUI) . optional . hsubparser . foldMap (\(n, i, p) -> command n $ info p i) $
      [
        ( "web"
        , progDesc "Experimental web alternative to TUI"
        , do
            port <-
              optional . option auto $
                mconcat
                  [ long "port"
                  , metavar "PORT"
                  , help "Where to serve the page (default: any free port)"
                  ]
            assets <-
              strOption $
                mconcat
                  [ long "assets"
                  , metavar "DIR"
                  , value "dist-wasm/ob-web-frontend.jsexe"
                  , showDefault
                  , help "Where to build the page's frontend"
                  ]
            pure $ noRest $ Web Web.Config {..}
        )
      ,
        ( "run"
        , progDesc "Development server that rebuilds and restarts the backend on source changes"
            <> footer
              "Runs 'cabal run backend:exe:backend' with optimizations disabled, and restarts it whenever .hs, \
              \.cabal, or .project files change in backend/, common/, or frontend/, or Enter is pressed."
        , do
            restArgs "ARGS" "Passed on, after a --, to cabal run, and from there to the backend"
            pure \rest -> Right $ Run Run.Config {args = foldMap ("--" :) rest}
        )
      ,
        ( "repl"
        , progDesc "GHCi REPL with optimizations disabled and cross builds skipped"
        , do
            targets <- many $ strArgument (metavar "TARGET" <> help "Default: lib:backend lib:common lib:frontend")
            restArgs "CABAL_ARGS" "Passed on to cabal repl"
            pure \rest -> Right $ Repl Repl.Config {args = fold rest, ..}
        )
      ,
        ( "watch"
        , progDesc "Continuous type-error feedback via ghcid, over the session that repl starts: no server, no cross builds"
        , do
            targets <- many $ strArgument (metavar "TARGET" <> help "Default: lib:backend lib:common lib:frontend")
            restArgs "GHCID_ARGS" "Passed on to ghcid"
            pure \rest -> Right $ Watch Watch.Config {args = fold rest, ..}
        )
      ,
        ( "hoogle"
        , progDesc "Manage a local Hoogle documentation server, stopped when the nix shell exits"
        , fmap (noRest . Hoogle) $
            hsubparser
              ( mconcat
                  [ command "start" . info (Hoogle.Start <$> hooglePort) $ progDesc "Start the server (default)"
                  , command "stop" . info (pure Hoogle.Stop) $ progDesc "Stop the running server"
                  , command "restart" . info (Hoogle.Restart <$> hooglePort) $ progDesc "Restart the server"
                  ]
              )
              <|> Hoogle.Start
              <$> hooglePort
        )
      ,
        ( "deploy"
        , progDesc "Build a NixOS configuration's system closure, copy it to a host, and switch the host to it"
            <> footerLines
              [ "Activates the closure on the host with:"
              , "  nix-env -p /nix/var/nix/profiles/system --set <result>"
              , "  <result>/bin/switch-to-configuration switch"
              , ""
              , "NIXOS_CONFIG may be either:"
              , "  * a flake reference to a nixosConfiguration, e.g."
              , "      .#nixosConfigurations.myhost"
              , "    (ob deploy appends '.config.system.build.toplevel'); or"
              , "  * a path to a plain nix file that evaluates to an attrset with"
              , "    'config.system.build.toplevel' (e.g. the result of"
              , "    nixpkgs.lib.nixosSystem { ... }), built with 'nix-build -A'."
              , ""
              , "The referenced NixOS configuration should import obelisk's"
              , "serverModule (nix/server.nix) and set services.obelisk, with"
              , "services.obelisk.exe pointing at a serverExe build."
              , ""
              , "Activation is always 'switch' (never 'boot'): if the deploy changed"
              , "the kernel or initrd you must reboot the host yourself."
              , ""
              , "OCI alternative: instead of a NixOS host you can build a"
              , "containerImage and load it into a container runtime, e.g."
              , "  nix-build -A haskell-nix.containerImage.wasm"
              , "  podman load < result   # or: docker load < result"
              ]
        , do
            nixosConfig <- strArgument $ metavar "NIXOS_CONFIG"
            host <- strArgument $ metavar "USER@HOST"
            pure $ noRest $ Deploy Deploy.Config {..}
        )
      ,
        ( "init"
        , progDesc "Scaffold a new obelisk project from the skeleton template"
            <> footerLines
              [ "Copies the obelisk skeleton template into PROJECT_DIR, then:"
              , "  * sets the project name in project.nix;"
              , "  * wires obelisk in at deps/obelisk: a shallow git submodule pinned"
              , "    to the obelisk revision scaffolded from (when known, e.g. under"
              , "    'nix run ...#init'), else a symlink to the local obelisk source;"
              , "  * runs 'git init' and creates an initial commit."
              , ""
              , "The skeleton is read from $OBELISK_SKELETON (exported by the obelisk"
              , "nix-shell and by the flake app), and --link points deps/obelisk at"
              , "$OBELISK_SRC (default: the skeleton's parent directory). A pinned"
              , "scaffold clones obelisk at scaffold time: the pinned revision must"
              , "exist in that repository."
              ]
        , do
            dir <- strArgument $ metavar "PROJECT_DIR"
            name <-
              optional . strOption $
                long "name" <> metavar "NAME" <> help "Project name (default: the basename of PROJECT_DIR)"
            link <-
              switch $
                long "link"
                  <> help
                    "Always point obelisk at the local source (use when scaffolding from unpushed local commits; \
                    \the project then builds only on this machine)"
            rev <-
              optional . strOption $
                long "rev"
                  <> metavar "REV"
                  <> help "Obelisk revision to pin the submodule to (default: $OBELISK_PIN_REV, when set)"
            from <-
              optional . strOption $
                long "from"
                  <> metavar "OWNER/REPO"
                  <> help
                    "Repository to add the submodule from; a full git URL also works \
                    \(default: $OBELISK_PIN_FROM, when set, else obsidiansystems/obelisk)"
            pure $ noRest $ Init Init.Config {..}
        )
      ]
  pure Opts {..}
  where
    noRest c = maybe (Right c) . const $ Left "unexpected --"
    footerLines :: [String] -> InfoMod a
    footerLines = footerDoc . Just . vsep . map pretty
    -- Says in help that the command takes these after @--@ (see 'Rest'). They never get here, so what does is an error.
    restArgs m h =
      void . optional . argument (readerError @() $ "expected -- before " <> m) $
        metavar ("-- " <> m <> "...") <> help h
    hooglePort = argument auto $ metavar "PORT" <> value 8080 <> showDefault

main :: IO ()
main = do
  -- In order with the output of the processes we run.
  hSetBuffering stdout LineBuffering
  (args, rest) <-
    getArgs <&> break (== "--") <&> \case
      (before, _ : after) -> (before, Just after)
      (before, []) -> (before, Nothing)
  Opts {..} <-
    handleParseResult
      . execParserPure (prefs $ helpShowGlobals <> subparserInline) (info (parser <**> helper) $ fullDesc <> progDesc "Run and manage an Obelisk app")
      $ args
  let cfg = Config {..}
  either (die . ("ob: " <>)) pure (cmd rest) >>= \case
    TUI -> TUI.run cfg
    Web wc -> Web.run cfg wc
    Run c -> Run.run c
    Repl c -> Repl.run c
    Watch c -> Watch.run c
    Hoogle c -> Hoogle.run c
    Deploy c -> Deploy.run c
    Init c -> Init.run c
