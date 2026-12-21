{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

-- | How a source is unpacked for both stages to read, one source at a time,
-- so that every call over a source shares what is unpacked of it.
-- A Haskell package is unpacked whole, because what it compiles is found
-- throughout its source.
-- Other parts are unpacked only at the top, where license files are, with
-- what links there lead to, because some sources are large; a zip file, and a
-- tarball whose top alone tar cannot unpack, are unpacked whole regardless.
-- The second stage also unpacks the files that fulfilments name inside a
-- source.
module Licensure.Store.Unpack
  ( Extent (..),
    Archive (..),
    archiveOf,
    readArchive,
    unpackSource,
    linkSources,
    extractNamedFiles,
    memberPatterns,
    namedFiles,
  )
where

import Control.Exception (IOException, try)
import Control.Monad (forM, forM_, void, when)
import qualified Data.ByteString as SB
import qualified Data.ByteString.Lazy as LB
import Data.Maybe (catMaybes, mapMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import qualified Data.Text as Text
import Licensure.Store.Link (forgivingUnresolved)
import Licensure.Store.SourcePath (SourcePath (..), resolveInclude)
import Licensure.Store.StorePath (StorePath (..))
import Path
import Path.IO (canonicalizePath, doesFileExist, ensureDir, getSymlinkTarget, listDir, listDirRecur, removeDirRecur)
import System.Exit (ExitCode (..))
import System.IO (IOMode (ReadMode), withBinaryFile)
import System.Process.Typed (nullStream, proc, runProcess, runProcess_, setStdin)

-- | How much of a source is unpacked.
data Extent
  = ExtentWhole
  | -- | The files at the top of it alone.
    ExtentTop
  deriving (Show, Eq)

-- | How a source that is a file is unpacked: a zip file with unzip, and
-- anything else with tar.
data Archive = ArchiveZip | ArchiveTar
  deriving (Show, Eq)

-- | How a source that is a file is unpacked, by how it starts, because a zip
-- file can be named otherwise, such as a Python wheel or a Java archive.
archiveOf :: SB.ByteString -> Archive
archiveOf start =
  if "PK\3\4" `SB.isPrefixOf` start
    then ArchiveZip
    else ArchiveTar

-- | How a source that is a file is unpacked, by how it starts.
readArchive :: StorePath -> IO Archive
readArchive source =
  archiveOf <$> withBinaryFile (Text.unpack (unStorePath source)) ReadMode (`SB.hGet` 4)

-- | Unpacks a source into the directory given: a directory by copying it, a
-- zip file with unzip, and anything else with tar, or, where tar cannot
-- unpack it, as a file of its own, such as a script that is all of a
-- package's source.
-- [check:ref SourcesLayout] licensure reads a source unpacked from an
-- archive as the one directory it holds, if it holds one.
-- Mutation is off here, because the tests cannot tell apart some of what it
-- asks of tar and cp: tar's --exclude matches wildcards without --wildcards,
-- cp's -L and --no-preserve=mode change nothing for a tarball that is no
-- link and may be written, each test unpacks into a directory that is empty
-- already, and the one tarball the tests unpack whole unpacks the same from
-- its top alone.
{-# ANN unpackSource ("DisableMutations" :: String) #-}
unpackSource :: Path Abs Dir -> Extent -> StorePath -> IO ()
unpackSource dest extent source = do
  let path = Text.unpack (unStorePath source)
  ensureDir dest
  sourceListing source >>= \case
    Just (dir, files) -> case extent of
      ExtentWhole -> copyFollowingLinks Set.empty dir dest
      -- Only the files at the top, not directories.
      ExtentTop -> forM_ files (copyReadable dest)
    Nothing ->
      readArchive source >>= \case
        -- Of a member a zip file holds twice the last is kept, because
        -- unzip asks which to keep otherwise.
        ArchiveZip -> unzipOrFail ["-q", "-o", path, "-d", toFilePath dest]
        ArchiveTar -> do
          let untar :: [String] -> IO ExitCode
              untar options = runProcess (proc "tar" (["-xf", path, "-C", toFilePath dest] ++ options))
          -- What tar unpacked before it failed is removed first, so that the
          -- directory holds nothing but what the source is unpacked as.
          let unpackWholeOrCopy :: IO ()
              unpackWholeOrCopy = do
                emptyDir dest
                untar [] >>= \case
                  ExitSuccess -> pure ()
                  ExitFailure _ -> do
                    emptyDir dest
                    runProcess_ (proc "cp" ["-L", "--no-preserve=mode", path, toFilePath dest])
          case extent of
            ExtentWhole -> unpackWholeOrCopy
            -- A tarball can name its members from ./, which is not a level
            -- of its own.
            ExtentTop ->
              untar ["--wildcards", "--exclude=[!.]*/*/*", "--exclude=./*/*/*"] >>= \case
                ExitSuccess -> extractLinkTargets source dest
                -- tar fails on a hard link to a member it left out, such as
                -- a COPYING at the top that is the same file as one in doc/,
                -- and such a tarball is unpacked whole instead.
                ExitFailure _ -> unpackWholeOrCopy

-- | Copies a directory with what links in it lead to, but not a link into a
-- directory it is in, which leads back to where it came from, as cp -L fails
-- on such a link.
copyFollowingLinks :: Set (Path Abs Dir) -> Path Abs Dir -> Path Abs Dir -> IO ()
copyFollowingLinks ancestors from to = do
  real <- canonicalizePath from
  when (not (Set.member real ancestors)) $ do
    ensureDir to
    (dirs, files) <- listDir from
    forM_ dirs $ \dir -> copyFollowingLinks (Set.insert real ancestors) dir (to </> dirname dir)
    forM_ files (copyReadable to)

-- | Copies a file, or what a link leads to, into a directory, but not a link
-- to nothing, nor one that loops, which cannot be read.
-- The copy gets the mode a new file gets, as the store makes no file
-- writable.
copyReadable :: Path Abs Dir -> Path Abs File -> IO ()
copyReadable dir file = do
  contents <- forgivingUnresolved (LB.readFile (fromAbsFile file))
  forM_ contents (LB.writeFile (fromAbsFile (dir </> filename file)))

-- | Runs unzip, failing as it fails, but not on what it only warns of, such as
-- a member named with backslashes or from the root, which it unpacks all the
-- same.
unzipOrFail :: [String] -> IO ()
unzipOrFail arguments =
  runUnzip arguments >>= \case
    ExitSuccess -> pure ()
    -- What unzip exits with when it only warns.
    ExitFailure 1 -> pure ()
    ExitFailure code -> ioError (userError (unwords ["licensure-store: unzip failed with exit code", show @Int code, "on", unwords arguments]))

-- The options unzip is given keep it from asking anything, so no test can
-- tell whether it may read.
-- Its stdin is closed all the same, so that should it ask regardless, it
-- reads the end of it, which it takes to mean no, rather than wait.
{-# ANN runUnzip ("DisableMutation: ElideCall" :: String) #-}
runUnzip :: [String] -> IO ExitCode
runUnzip arguments = runProcess (setStdin nullStream (proc "unzip" arguments))

-- | The directory a source is and the files at its top, or nothing for a
-- source that is a file.
-- Listing it tells the two apart, as listing a file fails.
-- A source that cannot be listed because it is not there or may not be read
-- fails the same way when it is read as a file, so any failure to list it
-- will do.
sourceListing :: StorePath -> IO (Maybe (Path Abs Dir, [Path Abs File]))
sourceListing source = case parseAbsDir (Text.unpack (unStorePath source)) of
  Nothing -> pure Nothing
  Just dir -> do
    try @IOException (listDir dir) >>= \case
      Left _ -> pure Nothing
      Right (_, files) -> pure (Just (dir, files))

-- | Removes everything in a directory, even what cannot be written, which a
-- tarball can hold.
emptyDir :: Path Abs Dir -> IO ()
emptyDir dir = do
  runProcess_ (proc "chmod" ["-R", "u+w", toFilePath dir])
  removeDirRecur dir
  ensureDir dir

-- | Extracts from a tarball, into where part of it was unpacked, what the
-- links unpacked lead to inside it, and what links among those lead to in
-- turn, so that a file at the top that links below it, such as a COPYRIGHT
-- that links into doc/, can be read.
-- A link that leads out of the tarball, or to nothing in it, stays as it is.
extractLinkTargets :: StorePath -> Path Abs Dir -> IO ()
extractLinkTargets source dest =
  let missingTargets :: IO (Set (Path Rel File))
      missingTargets = do
        (_, files) <- listDirRecur dest
        targets <- forM files $ \file -> do
          -- [allow:HsFileExistenceToctou] Nothing else writes to this
          -- directory while it is filled.
          -- A file listed that is not there is a link to nothing.
          leadsSomewhere <- doesFileExist file
          if leadsSomewhere
            then pure Nothing
            else do
              target <- getSymlinkTarget file
              let dir = if parent file == dest then parseRelDir "." else stripProperPrefix dest (parent file)
              pure (dir >>= \linkDir -> resolveInclude linkDir target)
        pure (Set.fromList (catMaybes targets))
      -- What was missing before the last extraction, which ends the walk
      -- where that extracted nothing.
      go :: Set (Path Rel File) -> IO ()
      go before = do
        missing <- missingTargets
        if missing == before
          then pure ()
          else do
            -- Ignore the exit code: tar fails on a member that is not there,
            -- and a link to it then stays as it is.
            -- A member is named either way a tarball can name it, with ./ or
            -- without, and without what is under it, should it be a
            -- directory.
            void (runProcess (proc "tar" (["-xf", Text.unpack (unStorePath source), "-C", toFilePath dest, "--skip-old-files", "--no-recursion"] ++ concat [[toFilePath member, concat ["./", toFilePath member]] | member <- Set.toList missing])))
            go missing
   in go Set.empty

-- | Recreates what the first stage unpacked of a source as symbolic links
-- inside writable directories, so that more files can be unpacked beside
-- them without writing into what the first stage unpacked.
linkSources :: Path Abs Dir -> Path Abs Dir -> IO ()
linkSources unpackedDir outDir = do
  runProcess_ (proc "cp" ["-as", concat [fromAbsDir unpackedDir, "."], toFilePath outDir])
  runProcess_ (proc "chmod" ["-R", "u+w", toFilePath outDir])

-- | Unpacks the files of a source that fulfilments name into the directory
-- given, beside what is unpacked of it there already, leaving out what is not
-- there, which licensure reports.
-- Mutation is off here, because its tests unpack only from archives that
-- hold no more than what is named, and none from a source that is a
-- directory.
{-# ANN extractNamedFiles ("DisableMutations" :: String) #-}
extractNamedFiles :: Path Abs Dir -> StorePath -> [SourcePath] -> IO ()
extractNamedFiles dest source named = do
  let path = Text.unpack (unStorePath source)
  let files = namedFiles named
  ensureDir dest
  sourceListing source >>= \case
    Just (dir, _) -> forM_ files $ \file -> do
      let from = dir </> file
      let to = dest </> file
      -- [allow:HsFileExistenceToctou] Nothing changes the store, nor this
      -- directory while it is filled, and a file not there is left out.
      exists <- doesFileExist from
      -- [allow:HsFileExistenceToctou] What is unpacked already is kept.
      already <- doesFileExist to
      when (exists && not already) $ do
        ensureDir (parent to)
        runProcess_ (proc "cp" ["-L", toFilePath from, toFilePath to])
    Nothing -> do
      -- Ignore the exit code: tar and unzip fail on a named file that is
      -- missing, and licensure reports that file later.
      archive <- readArchive source
      void $ case archive of
        -- What is unpacked already is kept, as it is for a directory, so
        -- of a member a zip file holds twice the first is kept.
        ArchiveZip -> runUnzip (["-q", "-n", path] ++ concatMap memberPatterns files ++ ["-d", toFilePath dest])
        ArchiveTar -> runProcess (proc "tar" (["-xf", path, "-C", toFilePath dest, "--skip-old-files", "--wildcards"] ++ concatMap memberPatterns files))

-- | The patterns, for tar and unzip, of the members of an archive that a file
-- inside a source can be: at the top of it, or under the one directory the
-- archive holds everything in.
-- A pattern matches under deeper directories too, which unpacks more than
-- is named, beside what is.
memberPatterns :: Path Rel File -> [String]
memberPatterns file = [toFilePath file, concat ["*/", toFilePath file]]

-- | What a fulfilment names that is a file inside a source, not a directory.
namedFiles :: [SourcePath] -> [Path Rel File]
namedFiles = mapMaybe (parseRelFile . Text.unpack . unSourcePath)
