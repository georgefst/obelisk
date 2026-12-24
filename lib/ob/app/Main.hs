{-# LANGUAGE ApplicativeDo #-}

module Main (main) where

import Data.Maybe
import Network.Socket (PortNumber)
import Ob.Dev (Config (..))
import Ob.Dev.TUI qualified as TUI
import Ob.Dev.Web qualified as Web
import Options.Applicative

data Opts = Opts
  { cmd :: Cmd
  , backendPort :: Maybe PortNumber
  , frontendPort :: Maybe PortNumber
  }
  deriving (Show)

data Cmd
  = TUI
  | Web Web.Config
  deriving (Show)

parser :: Parser Opts
parser = do
  backendPort <-
    optional . option auto $
      mconcat
        [ long "backend-port"
        , metavar "PORT"
        ]
  frontendPort <-
    optional . option auto $
      mconcat
        [ long "frontend-port"
        , metavar "PORT"
        ]
  cmd <-
    fmap (fromMaybe TUI) . optional . hsubparser . foldMap (\(n, d, p) -> command n $ info p $ progDesc d) $
      [
        ( "web"
        , "Experimental web alternative to TUI"
        , do
            port <-
              optional . option auto $
                mconcat
                  [ long "port"
                  , metavar "PORT"
                  ]
            assets <-
              strOption $
                mconcat
                  [ long "assets"
                  , metavar "DIR"
                  , value "dist-wasm/ob-web-frontend.jsexe"
                  , showDefault
                  , help "The page's compiled frontend, as deps/obelisk/lib/ob/web/build-frontend assembles it"
                  ]
            pure $ Web Web.Config {..}
        )
      ]
  pure Opts {..}

main :: IO ()
main = do
  Opts {..} <-
    customExecParser (prefs $ helpShowGlobals <> subparserInline) . info (parser <**> helper) $
      fullDesc <> progDesc "Run and manage an Obelisk app"
  let cfg = Config {..}
  case cmd of
    TUI -> TUI.run cfg
    Web wc -> Web.run cfg wc
