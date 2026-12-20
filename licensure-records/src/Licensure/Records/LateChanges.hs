{-# LANGUAGE OverloadedStrings #-}

-- | What nixpkgs edits in a package's installed files after building it, such
-- as the fixup phase rewriting a script's interpreter or a hook substituting
-- store paths: every installed script that names a path in the Nix store.
-- This also counts scripts the build itself generates with store paths in
-- them, which over-counts on the side of owing more.
-- [ref:Changes]
module Licensure.Records.LateChanges
  ( InstalledFile (..),
    InstalledPath (..),
    renderInstalledPath,
    lateChanges,
    readInstalledFiles,
  )
where

import Control.Monad (forM)
import qualified Data.ByteString as SB
import Data.List (sort)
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
import qualified System.Posix.Files.ByteString as Files

-- | An executable file that a package installs.
data InstalledFile = InstalledFile
  { -- | Where it is, as the output that holds it and the path inside that,
    -- such as $out/bin/hello.
    installedFilePath :: !InstalledPath,
    installedFileContents :: !SB.ByteString
  }

-- | Where a file a package installs is: the name of the output that holds it,
-- and its path inside that output, unless the output is the file.
data InstalledPath = InstalledPath
  { installedPathOutput :: !Text,
    installedPathFile :: !(Maybe Text)
  }

-- | As a record of changes names it, such as $out/bin/hello.
renderInstalledPath :: InstalledPath -> Text
renderInstalledPath installed = case installedPathFile installed of
  Nothing -> Text.concat ["$", installedPathOutput installed]
  Just path -> Text.concat ["$", installedPathOutput installed, "/", path]

-- | The record of what was edited after the build in what a package installs,
-- given its store directory: every script that names a path in it, with a
-- diff of each that adds it as it is installed, because what it was before
-- it was edited is not kept.
-- The hashes of the store paths in those diffs are replaced by e's, as the
-- records of the changes before the build replace them.
lateChanges :: StoreDir -> [InstalledFile] -> IO (Record, [SB.ByteString])
lateChanges storeDir files = do
  let edited = [file | file <- files, "#!" `SB.isPrefixOf` installedFileContents file, storeDirPrefix storeDir `SB.isInfixOf` installedFileContents file]
  changes <- forM edited $ \file -> do
    let path = renderInstalledPath (installedFilePath file)
    diff <- addedDiff path (installedFileContents file)
    pure
      ( ChangedFile
          { changedFilePath = path,
            changedFileContents = case shownIn diff of
              ShownBinary -> ContentsChangeIncomparable
              ShownLines -> ContentsChangeDiffed
              ShownNothing -> ContentsChangeDiffed,
            changedFileMode = ModeChangeNone
          },
        withoutStoreHashes storeDir diff
      )
  let paths = map (changedFilePath . fst) changes
  pure
    ( Record
        { recordPatches = Just [],
          recordFiles = map fst changes,
          recordEditedFiles = Just paths,
          recordSourceSubdir = Nothing
        },
      map snd changes
    )

-- | The diff that adds an installed script with the given contents, as git
-- writes it, at the path a record of changes names it by.
addedDiff :: Text -> SB.ByteString -> IO SB.ByteString
addedDiff path contents =
  gitDiff
    path
    Nothing
    ( Just $ \destination -> do
        SB.writeFile (fromAbsFile destination) contents
        rawFilePath (fromAbsFile destination) >>= (`Files.setFileMode` 0o755)
    )

-- | The scripts an output installs, in it or as it where it is a single file:
-- each executable file that is not a link and starts with #!, in the order
-- of their paths, so that the record of them is the same for every build of
-- the same outputs, whatever order the file system lists them in.
-- Only the first two bytes of any other executable are read, and nothing of a
-- file that is not executable, so large libraries are not read whole.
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
      fmap catMaybes $ forM (sort installed) $ \file -> do
        script <- readScript file
        forM script $ \contents -> do
          relative <- stripProperPrefix asDir file >>= rawFilePath . fromRelFile >>= nameOf
          pure
            InstalledFile
              { installedFilePath =
                  InstalledPath
                    { installedPathOutput = outputName,
                      installedPathFile = Just relative
                    },
                installedFileContents = contents
              }
    else do
      script <- readScript output
      pure
        [ InstalledFile
            { installedFilePath =
                InstalledPath
                  { installedPathOutput = outputName,
                    installedPathFile = Nothing
                  },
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
