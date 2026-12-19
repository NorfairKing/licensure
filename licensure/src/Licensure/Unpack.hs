{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Which sources of the packages found are unpacked, and how far, for both
-- stages to read: whole for a Haskell package, because what it compiles is
-- found throughout its source, and only the files at the top for the rest,
-- because that is where license files are, and some sources are large.
-- And the files below the top that fulfilments name, which are unpacked as
-- well for the second stage.
module Licensure.Unpack
  ( Unpacking (..),
    sourcesToUnpack,
    Extraction (..),
    unpackSources,
    linkSources,
    extractNamedFiles,
    namedFiles,
  )
where

import Autodocodec
import Control.Monad (filterM, forM_, void, when)
import Data.Maybe (mapMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Validity (Validity)
import Data.Validity.Text ()
import GHC.Generics (Generic)
import Licensure.Manifest
import Path
import Path.IO (doesDirExist, doesFileExist, ensureDir, listDir)
import System.Exit (ExitCode (..))
import System.Process.Typed (proc, runProcess, runProcess_)

-- | Which sources are unpacked, and how much of each.
data Unpacking = Unpacking
  { unpackingWhole :: !(Set StorePath),
    -- | Those of which the files at the top alone are, of the rest.
    unpackingTop :: !(Set StorePath)
  }
  deriving (Show, Eq)

-- | How much of a source is unpacked.
data Depth
  = DepthWhole
  | -- | The files at the top of it alone.
    DepthTop

-- | The sources of the packages that can be parts, each with how much of it
-- is unpacked: what can be linked against, what is in the runtime closure,
-- and what an override says is used, given the keys of the packages found as
-- code, the store paths of the runtime closure, and the names an override
-- says are used.
sourcesToUnpack :: Set Text -> Set StorePath -> Set Text -> [Package] -> Unpacking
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

-- | Unpacks each source into a directory of its own, named for its store
-- path: a directory by copying it, a zip file with unzip, and anything else
-- with tar, or, where tar cannot read it, as a file of its own, such as a
-- script that is all of a package's source.
-- It is to be run in the store, which only the checks of nix/e2e have, and
-- which they cover; what it unpacks is chosen by sourcesToUnpack.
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
          -- A link to nothing is no file of the source.
          files <- filterM doesFileExist listed
          forM_ files $ \file -> runProcess_ (proc "cp" ["-L", "--no-preserve=mode", toFilePath file, toFilePath dest])
      else
        if ".zip" `Text.isSuffixOf` unStorePath source
          then runProcess_ (proc "unzip" ["-q", path, "-d", toFilePath dest])
          else do
            unpacked <- case depth of
              DepthWhole -> runProcess (proc "tar" ["-xf", path, "-C", toFilePath dest])
              -- A tarball can name its members from ./, which is no level of its own.
              DepthTop -> runProcess (proc "tar" ["-xf", path, "-C", toFilePath dest, "--wildcards", "--exclude=[!.]*/*/*", "--exclude=./*/*/*"])
            case unpacked of
              ExitSuccess -> pure ()
              ExitFailure _ -> runProcess_ (proc "cp" ["-L", "--no-preserve=mode", path, toFilePath dest])

-- | Lays out the sources the first stage unpacked again, as links to them in
-- directories that can be written to, to unpack more beside them.
-- It is to be run in the store, which only the checks of nix/e2e have, and
-- which they cover.
{-# ANN linkSources ("DisableMutations" :: String) #-}
linkSources :: Path Abs Dir -> Path Abs Dir -> IO ()
linkSources sourcesDir outDir = do
  ensureDir outDir
  runProcess_ (proc "cp" ["-as", concat [fromAbsDir sourcesDir, "."], toFilePath outDir])
  runProcess_ (proc "chmod" ["-R", "u+w", toFilePath outDir])

-- | Files below the top of a source that a fulfilment names, to unpack as
-- well.
data Extraction = Extraction
  { extractionSource :: !StorePath,
    extractionFiles :: ![Text]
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
-- It is to be run in the store, which only the checks of nix/e2e have, and
-- which they cover.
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
        -- A file that is not there is left out here and reported by
        -- licensure, so neither fails where it is not.
        void $
          if ".zip" `Text.isSuffixOf` unStorePath source
            then runProcess (proc "unzip" (["-q", "-n", path] ++ map toFilePath files ++ ["-d", toFilePath dest]))
            else runProcess (proc "tar" (["-xf", path, "-C", toFilePath dest, "--skip-old-files", "--wildcards"] ++ map (\file -> concat ["*/", toFilePath file]) files))

-- | What a fulfilment names that is a file below the root of a source: not a
-- directory, nor a path that leaves it.
namedFiles :: [Text] -> [Path Rel File]
namedFiles = mapMaybe (parseRelFile . Text.unpack)
