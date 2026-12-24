-- | Copying files out of the nix store.
module Ob.Files
  ( copyTree
  , makeWritable
  ) where

import Data.Foldable
import System.Directory
import System.FilePath

-- | Copy a file or directory, recursively, keeping symlinks as they are, as @cp -a@ does, but making everything
-- writable by its owner, as the source, in the nix store, isn't.
copyTree :: FilePath -> FilePath -> IO ()
copyTree from to = do
  link <- pathIsSymbolicLink from
  dir <- doesDirectoryExist from
  if
    | link -> flip createFileLink to =<< getSymbolicLinkTarget from
    | dir -> do
        createDirectory to
        copyPermissions from to
        makeWritable to
        traverse_ (\e -> copyTree (from </> e) (to </> e)) =<< listDirectory from
    | otherwise -> do
        copyFileWithMetadata from to
        makeWritable to

makeWritable :: FilePath -> IO ()
makeWritable p = setPermissions p . setOwnerWritable True =<< getPermissions p
