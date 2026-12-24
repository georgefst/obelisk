-- | @ob init@: scaffold a new obelisk project from the skeleton template.
--
-- Copies obelisk's @skeleton/@ into a new directory, renames the project, wires obelisk in under @deps/@, and creates an
-- initial git commit.
--
-- Obelisk wiring: when a revision is known (@--rev@, or @OBELISK_PIN_REV@, which the
-- @nix run "git+https://github.com/obsidiansystems/obelisk?submodules=1"#init@ app sets to the revision it was fetched
-- at), obelisk is added as a shallow git submodule at @deps/obelisk@, checked out at that revision and initialised
-- recursively (obelisk keeps its own dependencies as submodules), so the project is portable. Otherwise (or with
-- @--link@) @deps/obelisk@ is a symlink to the local obelisk source, which builds only on this machine.
module Ob.Init
  ( Config (..)
  , run
  ) where

import Control.Exception
import Control.Monad
import Data.Foldable
import Data.List
import Data.Maybe
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as T
import Ob.Files
import Ob.Process
import System.Directory
import System.Environment
import System.Exit
import System.FilePath
import System.IO.Error
import System.Process

data Config = Config
  { dir :: FilePath
  , name :: Maybe String
  -- ^ Default: the basename of 'dir'.
  , link :: Bool
  -- ^ Always point obelisk at the local source.
  , rev :: Maybe String
  -- ^ Obelisk revision to pin the submodule to. Default: @$OBELISK_PIN_REV@, if set.
  , from :: Maybe String
  -- ^ The repository to add the submodule from, as @OWNER/REPO@ on GitHub, or a git URL. Default:
  -- @$OBELISK_PIN_FROM@, if set, else @obsidiansystems/obelisk@.
  }
  deriving (Show)

run :: Config -> IO ()
run c = do
  exists <- doesPathExist c.dir
  when exists . failure $ "target '" <> c.dir <> "' already exists."

  skeleton <- fromMaybe "" <$> lookupEnv "OBELISK_SKELETON"
  when (null skeleton) . die $
    "ob init: $OBELISK_SKELETON is not set.\nRun ob init from inside the obelisk nix-shell."
  skeletonExists <- doesDirectoryExist skeleton
  unless skeletonExists . failure $ "skeleton directory '" <> skeleton <> "' does not exist."

  rev <- orEnv c.rev "OBELISK_PIN_REV"
  -- A fork's own `#init` app sets OBELISK_PIN_FROM: the flake cannot tell which repository it was fetched from, and
  -- the pinned revision only exists there.
  from <- fromMaybe "obsidiansystems/obelisk" <$> orEnv c.from "OBELISK_PIN_FROM"
  let name = fromMaybe (takeFileName $ dropTrailingPathSeparator c.dir) $ nonEmpty c.name
  -- Where --link points deps/obelisk. The nix shell exports it, because the skeleton it exports is a store copy of
  -- skeleton/ on its own; otherwise the obelisk source is the parent of the skeleton directory.
  obeliskSrc <- fromMaybe (takeDirectory $ dropTrailingPathSeparator skeleton) <$> orEnv Nothing "OBELISK_SRC"

  putStrLn $ "Scaffolding '" <> name <> "' in '" <> c.dir <> "'..."

  -- Leaving out build artifacts that come with the skeleton when it's from a dirty obelisk working tree rather than a
  -- clean store copy (e.g. nix `result` symlinks left by `nix-build skeleton`).
  createDirectory c.dir
  entries <- filter (not . artifact) <$> listDirectory skeleton
  for_ entries \e -> copyTree (skeleton </> e) (c.dir </> e)

  editFile (c.dir </> "project.nix") $
    T.replace "name = \"obelisk-skeleton\";" ("name = \"" <> T.pack name <> "\";")

  -- The skeleton's own deps/obelisk symlink is relative to the obelisk repo and would dangle in the new location.
  let obelisk = c.dir </> "deps" </> "obelisk"
  catchJust (guard . isDoesNotExistError) (removeFile obelisk) pure

  -- The submodule is added into the project repository, so create it first.
  call $ git c.dir ["init", "-q"]

  case rev of
    Just r | not c.link -> do
      -- Preferred: obelisk as a git submodule pinned to the revision this scaffold came from, so the project builds
      -- anywhere.
      let url = if "://" `isInfixOf` from || scpLike from then from else "https://github.com/" <> from <> ".git"
      putStrLn $ "Adding obelisk as a shallow git submodule from " <> url <> " at " <> take 12 r <> "..."
      call $ git c.dir ["submodule", "add", "-q", "--depth", "1", "--", url, "deps/obelisk"]
      call $ git c.dir ["config", "-f", ".gitmodules", "submodule.deps/obelisk.shallow", "true"]
      checkedOut <- succeeds $ git obelisk ["checkout", "-q", "--detach", r]
      unless checkedOut do
        fetched <- succeeds $ git obelisk ["fetch", "-q", "--depth", "1", "origin", r]
        unless fetched . failure $ "revision " <> r <> " not found in " <> url <> "."
        call $ git obelisk ["checkout", "-q", "--detach", "FETCH_HEAD"]
      -- obelisk keeps its own dependencies as submodules; pull those in too.
      call $ git obelisk ["submodule", "update", "--init", "--recursive", "-q"]
    _ -> do
      -- Fallback (--link, or no revision known): point at the local obelisk source, which resolves only on this
      -- machine. flake.nix has to name that source directly: its "path:./deps/obelisk" input would resolve through the
      -- symlink to an absolute path, which pure evaluation rejects.
      createFileLink obeliskSrc obelisk
      editFile (c.dir </> "flake.nix") . pointFlakeAt $ T.pack obeliskSrc
      unless c.link do
        putStrLn "Note: no obelisk revision known ($OBELISK_PIN_REV unset, no --rev);"
        putStrLn $ "symlinked deps/obelisk to " <> obeliskSrc <> ", which resolves only on this machine."

  -- Record the scaffold as the initial commit.
  call $ git c.dir ["add", "-A"]
  call $ git c.dir ["commit", "-q", "-m", "Initial commit (scaffolded by ob init)"]

  putStrLn $ "Created obelisk project '" <> name <> "' in '" <> c.dir <> "'."
  where
    failure = die . ("ob init: " <>)
    nonEmpty = mfilter (not . null)
    orEnv o var = maybe (nonEmpty <$> lookupEnv var) (pure . nonEmpty . Just) o
    git d args = proc "git" $ "-C" : d : args
    artifact e =
      e `elem` ["result", "dist-newstyle", "dist-wasm", "dist-js", "ghcid-output.txt"]
        || any (`isPrefixOf` e) ["result-", ".ghc.environment."]
    -- As in an scp-like git URL: user@host:path
    scpLike s = case break (== '@') s of
      (_, _ : rest) -> ':' `elem` rest
      _ -> False

editFile :: FilePath -> (Text -> Text) -> IO ()
editFile f edit = T.writeFile f . edit =<< T.readFile f

-- | Point flake.nix's obelisk input at the given source, as @sed 's|obelisk.url = ".*";|obelisk.url = "path:SRC";|'@
-- does.
pointFlakeAt :: Text -> Text -> Text
pointFlakeAt src = T.intercalate "\n" . map line . T.splitOn "\n"
  where
    line l
      | (before, match) <- T.breakOn prefix l
      , not $ T.null match
      , (value, after) <- T.breakOnEnd "\";" $ T.drop (T.length prefix) match
      , not $ T.null value =
          before <> prefix <> "path:" <> src <> "\";" <> after
      | otherwise = l
    prefix = "obelisk.url = \""
