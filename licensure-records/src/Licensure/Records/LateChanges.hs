{-# LANGUAGE OverloadedStrings #-}

-- | What nixpkgs edits in what a package installs after building it, as its
-- fixup phase rewrites the interpreter a script names, or a hook substitutes
-- paths into one: the scripts it installs that name paths in the Nix store.
-- That counts too a script the build itself generates with such paths
-- substituted in, which over-counts, on the side of owing more.
-- [ref:Changes]
module Licensure.Records.LateChanges
  ( InstalledFile (..),
    lateChanges,
    readInstalledFiles,
  )
where

import Control.Monad (forM)
import qualified Data.ByteString as SB
import Data.Maybe (catMaybes)
import Data.Text (Text)
import qualified Data.Text as Text
import Licensure.Records
import Licensure.Records.Diff
import Licensure.Records.FileName
import Licensure.Records.Store
import Path
import Path.IO (doesDirExist, executable, getPermissions, isSymlink, listDirRecur)
import System.IO (IOMode (ReadMode), withBinaryFile)

-- | An executable file that a package installs.
data InstalledFile = InstalledFile
  { -- | Where it is, as the output that holds it and the path inside that,
    -- such as $out/bin/hello.
    installedFilePath :: !Text,
    installedFileContents :: !SB.ByteString
  }
  deriving (Show)

-- | The record of what was edited after the build in what a package installs,
-- given its store directory: every script that names a path in it, with a
-- diff of each that adds it as it is installed, because what it was before
-- it was edited is not kept.
-- The hashes of the store paths in those diffs are replaced by e's, as the
-- records of the changes before the build replace them.
lateChanges :: StoreDir -> [InstalledFile] -> (Record, [SB.ByteString])
lateChanges storeDir files =
  let edited = [file | file <- files, "#!" `SB.isPrefixOf` installedFileContents file, storeDirPrefix storeDir `SB.isInfixOf` installedFileContents file]
      paths = map installedFilePath edited
   in ( Record
          { recordPatches = Just [],
            recordFiles = paths,
            recordEditedFiles = Just paths
          },
        map (addedDiff storeDir) edited
      )

-- | A unified diff that adds a file as it is.
addedDiff :: StoreDir -> InstalledFile -> SB.ByteString
addedDiff storeDir file =
  wholeDiff
    DiffSide
      { diffSideLabel = "/dev/null",
        diffSideLines = noLines
      }
    DiffSide
      { diffSideLabel = Text.concat ["b/", installedFilePath file],
        diffSideLines = diffLines (withoutStoreHashes storeDir (installedFileContents file))
      }

-- | The scripts an output installs: the output itself where it is a single
-- file, and else every executable file in it but links.
-- Of an executable that is no script, only the first two bytes are read, and
-- nothing of a file that is not executable, so that a package that installs
-- large libraries is not read whole.
readInstalledFiles :: Text -> Path Abs File -> IO [InstalledFile]
readInstalledFiles outputName output = do
  asDir <- parseAbsDir (fromAbsFile output)
  -- [allow:HsFileExistenceToctou] An output is a directory or a single file,
  -- which nothing changes once it is built, and is walked only where it is a
  -- directory.
  isDir <- doesDirExist asDir
  if isDir
    then do
      (_, installed) <- listDirRecur asDir
      fmap catMaybes $ forM installed $ \file -> do
        script <- readScript file
        forM script $ \contents -> do
          relative <- stripProperPrefix asDir file >>= rawFilePath . fromRelFile >>= nameOf
          pure
            InstalledFile
              { installedFilePath = Text.concat ["$", outputName, "/", relative],
                installedFileContents = contents
              }
    else do
      script <- readScript output
      pure
        [ InstalledFile
            { installedFilePath = Text.concat ["$", outputName],
              installedFileContents = contents
            }
        | Just contents <- [script]
        ]

-- | The contents of a file, if it is a script: executable, not a link, and
-- starting with #!.
readScript :: Path Abs File -> IO (Maybe SB.ByteString)
readScript file = do
  isLink <- isSymlink file
  isExecutable <- if isLink then pure False else executable <$> getPermissions file
  start <- if isExecutable then withBinaryFile (fromAbsFile file) ReadMode (`SB.hGet` 2) else pure ""
  if start == "#!"
    then Just <$> SB.readFile (fromAbsFile file)
    else pure Nothing
