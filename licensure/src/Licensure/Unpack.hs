{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Which sources of the packages found are unpacked, and how much, for both
-- stages to read.
-- A Haskell package is unpacked whole, because what it compiles is found
-- throughout its source.
-- Other parts are unpacked only at the top, where license files are, with
-- what links there lead to, because some sources are large; a zip file, and a
-- tarball whose top alone tar cannot unpack, are unpacked whole regardless.
-- The second stage also unpacks the files that fulfilments name inside a
-- source.
module Licensure.Unpack
  ( Unpacking (..),
    sourcesToUnpack,
    Archive (..),
    archiveOf,
    readArchive,
    Extraction (..),
    unpackSources,
    linkSources,
    extractNamedFiles,
    memberPatterns,
    namedFiles,
  )
where

import Autodocodec
import Control.Monad (filterM, forM, forM_, void, when)
import qualified Data.ByteString as SB
import Data.Maybe (catMaybes, mapMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import qualified Data.Text as Text
import Data.Validity (Validity)
import Data.Validity.Text ()
import GHC.Generics (Generic)
import Licensure.Cabal (resolveInclude)
import Licensure.Manifest
import Licensure.Name (PackageKey, PartName)
import Licensure.SourcePath (SourcePath (..))
import Path
import Path.IO (doesDirExist, doesFileExist, ensureDir, getSymlinkTarget, listDir, listDirRecur, removeDirRecur)
import System.Exit (ExitCode (..))
import System.IO (IOMode (ReadMode), withBinaryFile)
import System.Process.Typed (proc, runProcess, runProcess_)

-- | Which sources are unpacked, and how much of each.
data Unpacking = Unpacking
  { unpackingWhole :: !(Set StorePath),
    -- | Sources of which only the top-level files are unpacked; none of these
    -- is unpacked whole.
    unpackingTop :: !(Set StorePath)
  }
  deriving (Show, Eq)

-- | How much of a source is unpacked.
data Depth
  = DepthWhole
  | -- | The files at the top of it alone.
    DepthTop

-- | The source of every Haskell package, to unpack whole, and of every other
-- package that can be a part, to unpack at its top.
-- A package can be a part when it was found as code, is in the runtime
-- closure, or an override says it is used.
sourcesToUnpack :: Set PackageKey -> Set StorePath -> Set PartName -> [Package] -> Unpacking
sourcesToUnpack codeKeys closure used packages =
  let isPart :: Package -> Bool
      isPart package =
        Set.member (packageKey package) codeKeys
          || any ((`Set.member` closure) . outputPath) (packageOutputs package)
          || Set.member (packageName package) used
      whole = Set.fromList [source | package <- packages, packageKind package == PackageKindHaskell, Just source <- [packageSource package]]
   in Unpacking
        { unpackingWhole = whole,
          unpackingTop = Set.difference (Set.fromList [source | package <- packages, isPart package, Just source <- [packageSource package]]) whole
        }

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

-- | Unpacks each source into a directory of its own, named for its store
-- path: a directory by copying it, a zip file with unzip, and anything else
-- with tar, or, where tar cannot unpack it, as a file of its own, such as a
-- script that is all of a package's source.
-- It runs unzip, which the test suite does not have, so the checks of nix/e2e
-- cover it; which archive a source is, is readArchive.
{-# ANN unpackSources ("DisableMutations" :: String) #-}
unpackSources :: Path Abs Dir -> Unpacking -> IO ()
unpackSources outDir unpacking =
  forM_ ([(source, DepthWhole) | source <- Set.toList (unpackingWhole unpacking)] ++ [(source, DepthTop) | source <- Set.toList (unpackingTop unpacking)]) $ \(source, depth) -> do
    let path = Text.unpack (unStorePath source)
    dest <- (outDir </>) <$> parseRelDir (Text.unpack (Text.takeWhileEnd (/= '/') (unStorePath source)))
    ensureDir dest
    isDirectory <- maybe (pure False) doesDirExist (parseAbsDir path)
    if isDirectory
      then case depth of
        DepthWhole -> runProcess_ (proc "cp" ["-rL", "--no-preserve=mode", concat [path, "/."], toFilePath dest])
        DepthTop -> do
          dir <- parseAbsDir path
          (_, listed) <- listDir dir
          -- Only the files at the top: not directories, and not links to
          -- nothing.
          files <- filterM doesFileExist listed
          forM_ files $ \file -> runProcess_ (proc "cp" ["-L", "--no-preserve=mode", toFilePath file, toFilePath dest])
      else
        readArchive source >>= \case
          ArchiveZip -> runProcess_ (proc "unzip" ["-q", path, "-d", toFilePath dest])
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
            case depth of
              DepthWhole -> unpackWholeOrCopy
              -- A tarball can name its members from ./, which is not a level
              -- of its own.
              DepthTop ->
                untar ["--wildcards", "--exclude=[!.]*/*/*", "--exclude=./*/*/*"] >>= \case
                  ExitSuccess -> extractLinkTargets source dest
                  -- tar fails on a hard link to a member it left out, such as
                  -- a COPYING at the top that is the same file as one in doc/,
                  -- and such a tarball is unpacked whole instead.
                  ExitFailure _ -> unpackWholeOrCopy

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

-- | Recreates the sources the first stage unpacked as symbolic links inside
-- writable directories, so that more files can be unpacked beside them.
linkSources :: Path Abs Dir -> Path Abs Dir -> IO ()
linkSources sourcesDir outDir = do
  runProcess_ (proc "cp" ["-as", concat [fromAbsDir sourcesDir, "."], toFilePath outDir])
  runProcess_ (proc "chmod" ["-R", "u+w", toFilePath outDir])

-- | Files inside a source that a fulfilment names, to unpack as well.
data Extraction = Extraction
  { extractionSource :: !StorePath,
    extractionFiles :: ![SourcePath]
  }
  deriving (Show, Eq, Generic)

instance Validity Extraction

-- [check:tag ExtractionFormat] nix/fulfil.nix writes this with
-- builtins.toJSON, so the two must stay in step.
instance HasCodec Extraction where
  codec = extractionCodec

-- [check:ref ExtractionFormat]
-- [check:ref ExtractionJson]
{-# ANN extractionCodec ("DisableMutations" :: String) #-}
extractionCodec :: JSONCodec Extraction
extractionCodec =
  object "Extraction" $
    Extraction
      <$> requiredField "src" "The source to unpack them from" .= extractionSource
      <*> requiredField "files" "The files to unpack, by their path inside its root" .= extractionFiles

-- | Unpacks the files that fulfilments name into the directory of each
-- source, beside what is unpacked of it already, leaving out what is not
-- there, which licensure reports.
-- It runs unzip, which the test suite does not have, so the checks of nix/e2e
-- cover it; which archive a source is, is readArchive.
{-# ANN extractNamedFiles ("DisableMutations" :: String) #-}
extractNamedFiles :: Path Abs Dir -> [Extraction] -> IO ()
extractNamedFiles outDir extractions =
  forM_ extractions $ \extraction -> do
    let source = extractionSource extraction
    let path = Text.unpack (unStorePath source)
    let files = namedFiles (extractionFiles extraction)
    dest <- (outDir </>) <$> parseRelDir (Text.unpack (Text.takeWhileEnd (/= '/') (unStorePath source)))
    ensureDir dest
    let sourceDir = parseAbsDir path
    isDirectory <- maybe (pure False) doesDirExist sourceDir
    case (isDirectory, sourceDir) of
      (True, Just dir) -> forM_ files $ \file -> do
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
      _ -> do
        -- Ignore the exit code: tar and unzip fail on a named file that is
        -- missing, and licensure reports that file later.
        archive <- readArchive source
        void $ case archive of
          ArchiveZip -> runProcess (proc "unzip" (["-q", "-n", path] ++ concatMap memberPatterns files ++ ["-d", toFilePath dest]))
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
