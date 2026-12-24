{-# LANGUAGE TemplateHaskell #-}

-- | A web UI for "Ob.Dev": an Obelisk backend, running the sessions, serving the page in "Ob.Web.Frontend", and
-- talking to it over a websocket (see "Ob.Web.Protocol").
module Ob.Dev.Web (Config (..), run) where

import Control.Concurrent
import Control.Concurrent.Async
import Control.Concurrent.STM
import Control.Exception
import Control.Monad
import Control.Monad.IO.Class
import Data.Aeson qualified as Aeson
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as Char8
import Data.FileEmbed (embedFile, makeRelativeToProject)
import Data.Foldable
import Data.Functor
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Maybe
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text qualified as T
import Network.Socket (socketPort)
import Network.WebSockets qualified as WS
import Network.WebSockets.Snap (runWebSocketsSnap)
import Ob.Dev hiding (Config)
import Ob.Dev qualified as Core
import Ob.Files
import Ob.Process
import Ob.Wasm qualified as Wasm
import Ob.Web.Frontend (frontend)
import Ob.Web.Protocol qualified as P
import Ob.Web.Route
import Obelisk.Backend hiding (Backend)
import Obelisk.Backend qualified as Obelisk
import Obelisk.Route
import Reflex
import Reflex.Host.Headless (runHeadlessApp)
import Reflex.Process.GHCi
import Snap.Core (Snap, setResponseCode, modifyResponse)
import Snap.Http.Server (httpServe)
import Snap.Http.Server.Config qualified as Snap
import System.Directory
import System.Environment
import System.Exit
import System.FilePath
import System.IO
import System.Posix.Signals (Handler (Catch), installHandler, sigINT)
import System.Process (proc)
import Web.Browser (openBrowser)

data Config = Config
  { port :: Maybe Int
  -- ^ For the page.
  , assets :: FilePath
  -- ^ Where to assemble the compiled frontend: @frontend.wasm@, its @all.js@ shim and the rest.
  }
  deriving (Show)

run :: Core.Config -> Config -> IO ()
run cfg wc = do
  buildFrontend wc.assets
  cwd <- getCurrentDirectory
  state <- newTVarIO $ P.applyUpdate (P.Update_Directory $ T.pack cwd) P.initialState
  updates <- newBroadcastTChanIO
  requests <- newEmptyMVar
  let publish u = atomically $ modifyTVar' state (P.applyUpdate u) *> writeTChan updates u
  withProcessGroups \groups -> withAsync (serve wc state updates requests) \_ -> do
    runHeadlessApp do
      (requested, request) <- newTriggerEvent
      liftIO do
        putMVar requests request
        -- As the quit button: the first asks the sessions to exit, a second kills them.
        void $ installHandler sigINT (Catch $ request P.Request_Quit) Nothing
      d <-
        dev
          groups
          cfg
          Input
            { reload = fforMaybe requested \case P.Request_Reload -> Just (); _ -> Nothing
            , quit = fforMaybe requested \case P.Request_Quit -> Just (); _ -> Nothing
            , evaluate = fforMaybe requested \case P.Request_Evaluate e -> Just e; _ -> Nothing
            }
      pb <- getPostBuild
      let publishing = performEvent_ . fmap (liftIO . publish)
      publishing $ P.Update_Status P.Frontend . status <$> values pb d.frontend.status
      publishing $ P.Update_Status P.Backend . status <$> values pb d.backend.status
      publishing $ P.Update_Diagnostics . diagnostics <$> values pb d.diagnostics
      publishing $ P.Update_Quitting <$> values pb d.quitting
      publishing $ P.Update_Evaluations <$> changes pb (fmap evaluation <$> d.evaluations)
      publishing $ P.Update_Transcript P.Frontend <$> changes pb (fmap block <$> d.frontend.transcript)
      publishing $ P.Update_Transcript P.Backend <$> changes pb (fmap block <$> d.backend.transcript)
      pure d.done
    publish P.Update_Done
    -- For the connections to send it.
    threadDelay 200_000

-- | Build the page's frontend for wasm, and assemble it in the given directory as 'serve' serves it, much as
-- "Obelisk.Setup.Frontend.Wasm" does an app's frontend, which it can't do for ours, as it hard-codes the package names.
buildFrontend :: FilePath -> IO ()
buildFrontend out = do
  let cabal c = Wasm.process ["cabal", c, "--builddir=dist-wasm", "exe:ob-web-frontend"]
  call =<< cabal "build"
  bin <- capture =<< cabal "list-bin"
  createDirectoryIfMissing True out
  copy bin $ out </> "frontend.wasm"
  libdir <- capture =<< Wasm.process ["ghc", "--print-libdir"]
  call $ proc "node" [libdir </> "post-link.mjs", "-i", bin, "-o", out </> "ghc_wasm_jsffi.js"]
  BS.writeFile (out </> "all.js") shim
  wasiShim <- (</> "dist") <$> getEnv "OBELISK_WASI_SHIM"
  js <- filter ((== ".js") . takeExtension) <$> listDirectory wasiShim
  for_ js \f -> copy (wasiShim </> f) $ out </> if f == "index.js" then "wasi-shim.js" else f
  where
    -- Writable, so the next build can replace them, though they come from the nix store.
    copy from to = copyFile from to *> makeWritable to

-- | The script that loads the frontend, shared with "Obelisk.Setup.Frontend.Wasm" and the nix build of an app's.
shim :: ByteString
shim = $(makeRelativeToProject "../setup/data/shim.js" >>= embedFile)

-- | A value, as of the given event and every change.
values :: Reflex t => Event t () -> Dynamic t a -> Event t a
values pb dyn = leftmost [updated dyn, tag (current dyn) pb]

-- | Changes to a map, as from an empty one at the given event.
changes :: (Reflex t, Ord k, Eq a) => Event t () -> Dynamic t (Map k a) -> Event t (Map k (Maybe a))
changes pb dyn = leftmost [attachWith P.diffMap (current dyn) (updated dyn), fmap Just <$> tag (current dyn) pb]

-- | The page, and the websocket.
serve :: Config -> TVar P.State -> TChan P.Update -> MVar (P.Request -> IO ()) -> IO ()
serve wc state updates requests =
  runBackendWith
    BackendConfig
      { _backendConfig_runSnap = httpServe snapConfig
      , -- None of its own besides the frontend, whose assets are as assembled rather than processed: naming a processed
        -- directory that doesn't exist makes 'serveAsset' fall back to them.
        _backendConfig_staticAssets = unprocessed
      , _backendConfig_frontendGhcjsAssets = unprocessed
      , _backendConfig_ghcjsWidgets = defaultGhcjsWidgets
      }
    Obelisk.Backend
      { _backend_routeEncoder = fullRouteEncoder
      , _backend_run = \run' -> run' \case
          BackendRoute_Missing :/ () -> modifyResponse $ setResponseCode 404
          BackendRoute_WebSocket :/ () -> runWebSocketsSnap $ connection state updates requests
      }
    frontend
  where
    unprocessed = StaticAssets (wc.assets <.> "assets") wc.assets
    snapConfig :: Snap.Config Snap ()
    snapConfig =
      Snap.setPort (fromMaybe 0 wc.port)
        -- The page can run any code, so it's for this machine alone.
        . Snap.setBind "127.0.0.1"
        . Snap.setAccessLog Snap.ConfigNoLog
        . Snap.setErrorLog (Snap.ConfigIoLog $ Char8.hPutStrLn stderr)
        . Snap.setVerbose False
        . Snap.setStartupHook started
        $ Snap.defaultConfig
    started info = do
      ports <- traverse socketPort $ Snap.getStartupSockets info
      for_ (take 1 ports) \p -> do
        let url = "http://127.0.0.1:" <> show p
        putStrLn $ "ob: " <> url
        void $ openBrowser url

-- | Sends the state, then each update to it, and passes on what's asked for, until the page goes.
connection :: TVar P.State -> TChan P.Update -> MVar (P.Request -> IO ()) -> WS.ServerApp
connection state updates requests pending = handle (\(_ :: WS.ConnectionException) -> pure ()) do
  conn <- WS.acceptRequest pending
  request <- readMVar requests
  (s, mine) <- atomically $ (,) <$> readTVar state <*> dupTChan updates
  let send = WS.sendTextData conn . Aeson.encode
  WS.withPingThread conn 30 (pure ()) $
    race_
      (traverse_ send (P.snapshot s) *> forever (send =<< atomically (readTChan mine)))
      (forever $ traverse_ request . Aeson.decode @P.Request =<< WS.receiveData conn)

-- * Conversions to the protocol's mirrors of the types

status :: Status -> P.Status
status = \case
  Waiting r -> P.Waiting case r of
    WaitingBackendStart -> P.WaitingBackendStart
    WaitingBrowserBootGHCI -> P.WaitingBrowserBootGHCI
    WaitingOpenBrowserFailed u -> P.WaitingOpenBrowserFailed u
    WaitingFrontendAddress -> P.WaitingFrontendAddress
  Starting l -> P.Starting l
  Loading p -> P.Loading $ (\q -> P.Progress (_progress_index q) (_progress_total q)) <$> p
  Failed -> P.Failed
  Running -> P.Running
  Ready u -> P.Ready u
  Crashed e -> P.Crashed e
  Exited c -> P.Exited case c of
    ExitSuccess -> 0
    ExitFailure n -> n

component :: Component -> P.Component
component = \case
  Frontend -> P.Frontend
  Backend -> P.Backend

diagnostics :: Map Diagnostic (Set Component) -> [(P.Diagnostic, Set P.Component)]
diagnostics ds = [(diagnostic d, Set.map component cs) | (d, cs) <- Map.toList ds]

diagnostic :: Diagnostic -> P.Diagnostic
diagnostic d =
  P.Diagnostic
    ( case _diagnostic_severity d of
        Severity_Error -> P.Severity_Error
        Severity_Warning -> P.Severity_Warning
    )
    ((\s -> P.Span (_span_file s) (position $ _span_start s) (position $ _span_end s)) <$> _diagnostic_span d)
    (_diagnostic_code d)
    (_diagnostic_message d)
    (_diagnostic_hints d)
    (_diagnostic_flags d)
  where
    position p = P.Position (_position_line p) (_position_column p)

stream :: Stream -> P.Stream
stream = \case
  Stream_Stdout -> P.Stdout
  Stream_Stderr -> P.Stderr

block :: Block -> P.Block
block b = P.Block b.command ((\(s, l) -> (stream s, l)) <$> b.recent) b.dropped

evaluation :: Evaluation -> P.Evaluation
evaluation e =
  P.Evaluation
    e.expression
    ( e.outputLines <&> \case
        EvaluationOutput s l -> P.EvaluationOutput (stream s) l
        EvaluationDiagnostic d -> P.EvaluationDiagnostic $ diagnostic d
    )
    e.finished
