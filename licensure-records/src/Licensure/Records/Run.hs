{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TypeApplications #-}

module Licensure.Records.Run
  ( runLicensureRecords,
    RecordsFailure (..),
    runLate,
    runPrepare,
    runPristine,
    runFingerprint,
    runPatched,
    runBoot,
    cabalFilesUnder,
  )
where

import Autodocodec (eitherDecodeJSONViaCodec, encodeJSONViaCodec)
import Control.Exception (handle, throwIO)
import Control.Monad (filterM, forM, forM_, when)
import qualified Data.Aeson as JSON
import qualified Data.ByteString as SB
import qualified Data.ByteString.Lazy as LB
import Data.List (dropWhileEnd, isPrefixOf)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TE
import GHC.IO.Encoding (mkTextEncoding, setFileSystemEncoding, setForeignEncoding, setLocaleEncoding, utf8)
import Licensure.Records (Record (..), readRecord, writeRecord)
import Licensure.Records.Boot
import Licensure.Records.CargoSources
import Licensure.Records.Failure
import Licensure.Records.FileName
import Licensure.Records.Fingerprint
import Licensure.Records.LateChanges
import Licensure.Records.OptParse
import Licensure.Records.Patched
import Licensure.Records.SourceRoot
import Licensure.Records.Store
import Path
import Path.IO (WalkAction (..), copyFile, doesDirExist, ensureDir, forgivingAbsence, getPermissions, ignoringAbsence, isSymlink, listDir, removeDirRecur, removeFile, setOwnerWritable, setPermissions, walkDir)
import System.Exit (die)
import System.Process.Typed (proc, readProcessStdout_, runProcess_, setWorkingDir)

-- It reads the command line, so the test suite cannot run it; the checks of
-- nix/e2e run it, in builds without a locale.
{-# ANN runLicensureRecords ("DisableMutations" :: String) #-}
runLicensureRecords :: IO ()
runLicensureRecords = do
  -- A build runs without a locale, in which file names, and the arguments of
  -- the programs it runs, would be ASCII alone.
  mkTextEncoding "UTF-8//ROUNDTRIP" >>= setFileSystemEncoding
  mkTextEncoding "UTF-8//ROUNDTRIP" >>= setForeignEncoding
  setLocaleEncoding utf8
  handle (\(RecordsFailure message) -> die message) $
    getInstructions >>= \case
      InstructionsLate settings -> runLate settings
      InstructionsPatched settings -> runPatched settings
      InstructionsCargoSources settings -> runCargoSources settings
      InstructionsBoot settings -> runBoot settings
      InstructionsFingerprint settings -> runFingerprint settings
      InstructionsPrepare settings -> runPrepare settings
      InstructionsPristine settings -> runPristine settings

-- | Writes the record of what nixpkgs edited after building a package in what
-- it installs: changes.json, and the diff of the n-th file it lists in
-- diffs/n.
runLate :: LateSettings -> IO ()
runLate settings = do
  -- [check:ref ChangesRecordFormat]
  outputLines <- map Text.unpack . Text.lines <$> readUtf8File (lateSettingsOutputsFile settings)
  files <- fmap concat $ forM outputLines $ \outputLine ->
    case break (== '\t') outputLine of
      (outputName, '\t' : outputPath) -> parseAbsFile outputPath >>= readInstalledFiles (Text.pack outputName)
      _ -> throwIO (RecordsFailure (unwords ["Not an output name, a tab and a store path:", outputLine]))
  (record, diffs) <- lateChanges (storeDirOf (lateSettingsStoreDir settings)) files
  writeRecord (lateSettingsOutDir settings) record diffs

-- | Makes the directories that unpacking alone runs in, in place of the top of
-- the build, and takes for the outputs of the build, so that it leaves the
-- source in none of the build's own, as a hook before unpacking may unpack
-- it into an output.
runPrepare :: PrepareSettings -> IO ()
runPrepare settings =
  mapM_ ensureDir (prepareSettingsPristineTop settings : prepareSettingsOutputDirs settings)

-- | Notes the top of the build, as it is before the build unpacks anything,
-- and the top of the source that unpacking alone leaves in a build directory
-- of its own, which is wherever its hooks before unpacking take it, with the
-- name stdenv gives its source root, and fingerprints the source from that
-- top.
runPristine :: PristineSettings -> IO ()
runPristine settings = do
  let workDir = pristineSettingsWorkDir settings
  let rootName = pristineSettingsSourceRootName settings
  let top = sourceTop rootName rootName (pristineSettingsSourceRoot settings)
  noteBuildTop workDir (pristineSettingsBuildTop settings)
  notePristineRoot workDir top
  notePristineRootName workDir rootName
  writeFingerprints workDir top "unpacked"

-- | Fingerprints the source of the build from its top.
runFingerprint :: FingerprintSettings -> IO ()
runFingerprint settings = do
  let workDir = fingerprintSettingsWorkDir settings
  pristineRootName <- pristineRootNameIn workDir
  writeFingerprints workDir (sourceTop pristineRootName (fingerprintSettingsSourceRootName settings) (fingerprintSettingsSourceRoot settings)) (fingerprintSettingsName settings)

-- | The fingerprints of a source, from its top, of what unpacking and later
-- phases left in it.
fingerprintsOf :: Path Abs Dir -> Path Abs Dir -> IO (Map Text Fingerprint)
fingerprintsOf workDir top = do
  sourcePath <- rawFilePath (dropWhileEnd (== '/') (fromAbsDir top))
  tops <- sourceTopsIn workDir sourcePath
  fingerprintTree LinksKept sourcePath tops

writeFingerprints :: Path Abs Dir -> Path Abs Dir -> Text -> IO ()
writeFingerprints workDir top fingerprintsName = do
  fingerprints <- fingerprintsOf workDir top
  file <- (workDir </>) <$> parseRelFile (Text.unpack (Text.concat [fingerprintsName, ".json"]))
  LB.writeFile (fromAbsFile file) (encodeJSONViaCodec fingerprints)

-- | Writes the record of how the patch phase changed a package's source:
-- changes.json, and the diff of the n-th file it lists in diffs/n,
-- with the hashes of the store paths in it replaced.
-- It compares the whole of the source, from its top, as unpacking alone left
-- it and after the patch phase, because the build can edit files outside the
-- directory it builds, and names each file by its path from that top.
runPatched :: PatchedSettings -> IO ()
runPatched settings = do
  -- [check:ref ChangesRecordFormat]
  let workDir = patchedSettingsWorkDir settings
  let rootName = patchedSettingsSourceRootName settings
  pristineRootName <- pristineRootNameIn workDir
  pristineTop <- pristineRootIn workDir
  let top = sourceTop pristineRootName rootName (patchedSettingsSourceRoot settings)
  let fingerprintsIn :: Text -> IO (Map Text Fingerprint)
      fingerprintsIn fingerprintsName = do
        file <- (workDir </>) <$> parseRelFile (Text.unpack (Text.concat [fingerprintsName, ".json"]))
        decoded <- eitherDecodeJSONViaCodec <$> LB.readFile (fromAbsFile file)
        case decoded of
          Left err -> throwIO (RecordsFailure (unwords ["Could not read the fingerprints in", fromAbsFile file, err]))
          Right fingerprints -> pure fingerprints
  unpacked <- fingerprintsIn "unpacked"
  patched <- fingerprintsOf workDir top
  -- Either is missing where the patch phase of the package runs no hooks.
  before <- forgivingAbsence (fingerprintsIn "before-patches")
  after <- forgivingAbsence (fingerprintsIn "after-patches")
  let found =
        patchedFiles
          Fingerprinted
            { fingerprintedUnpacked = unpacked,
              fingerprintedPatched = patched,
              fingerprintedAroundPatches = do
                beforePatches <- before
                afterPatches <- after
                pure
                  AroundPatches
                    { aroundPatchesBefore = beforePatches,
                      aroundPatchesAfter = afterPatches
                    }
            }
  let storeDir = storeDirOf (patchedSettingsStoreDir settings)
  changes <- forM (patchedFilesChanged found) $ \file -> do
    let path = Text.unpack file
    changedFileOf
      storeDir
      file
      (concat [fromAbsDir pristineTop, path] <$ Map.lookup file unpacked)
      (concat [fromAbsDir top, path] <$ Map.lookup file patched)
  let record =
        Record
          { recordPatches = Just (patchedSettingsPatches settings),
            recordFiles = map fst changes,
            recordEditedFiles = patchedFilesEdited found,
            recordSourceSubdir = sourceSubdir pristineRootName rootName
          }
  writeRecord (patchedSettingsOutDir settings) record (map snd changes)
  -- What the build left in an output other than the record's is no part of
  -- the record, such as all of the Linux kernel's source, which nixpkgs
  -- unpacks into its dev output, so it is removed once the record is written.
  forM_ (filter (/= patchedSettingsOutDir settings) (patchedSettingsOutputDirs settings)) $ \dir -> do
    -- An output the build left nothing in has nothing to remove.
    ignoringAbsence $ do
      -- Unpacking can leave directories that cannot be written, whose
      -- contents cannot be removed until they can.
      -- A link to a directory is not followed, as what it points to is not
      -- the output's to change.
      walkDir
        ( \sub subdirs _ -> do
            permissions <- getPermissions sub
            setPermissions sub (setOwnerWritable True permissions)
            WalkExclude <$> filterM isSymlink subdirs
        )
        dir
      removeDirRecur dir
    ensureDir dir

-- | Writes what cargo metadata says of the crates of a Rust package, as its
-- build builds them, with the store path of the source of each as src, and
-- the records of how the build changed the copies of them that it compiles.
-- It runs cargo, which the test suite does not have; the checks of nix/e2e
-- run it, and what it makes of what cargo says is tested through
-- withCrateSources.
{-# ANN runCargoSources ("DisableMutations" :: String) #-}
runCargoSources :: CargoSourcesSettings -> IO ()
runCargoSources settings = do
  let flags =
        cargoFeatureFlags
          CargoFeatures
            { cargoFeaturesBuildFeatures = cargoSourcesSettingsBuildFeatures settings,
              cargoFeaturesDefaultFeatures = cargoSourcesSettingsDefaultFeatures settings,
              cargoFeaturesExtraArgs = cargoSourcesSettingsExtraArgs settings,
              cargoFeaturesBuildFlags = cargoSourcesSettingsBuildFlags settings
            }
  output <- readProcessStdout_ (maybe id (setWorkingDir . Text.unpack) (cargoSourcesSettingsSubdir settings) (proc "cargo" (concat [["metadata", "--format-version", "1", "--offline", "--filter-platform", Text.unpack (cargoSourcesSettingsTarget settings)], map Text.unpack flags])))
  case JSON.eitherDecode output of
    Left err -> throwIO (RecordsFailure (unwords ["cargo metadata wrote what is not valid JSON:", err]))
    Right metadata -> do
      let outDir = cargoSourcesSettingsOutDir settings
      ensureDir outDir
      withSources <-
        withCrateSources
          CargoLayout
            { cargoLayoutStoreDir = defaultStoreDir,
              cargoLayoutBuildTop = cargoSourcesSettingsBuildTop settings,
              cargoLayoutCargoDeps = cargoSourcesSettingsCargoDeps settings
            }
          (outDir </> [reldir|crates|])
          metadata
      JSON.encodeFile (fromAbsFile (outDir </> [relfile|metadata.json|])) withSources

-- | Lays out the boot libraries of a GHC: its package database, the source of
-- each boot library, where its cabal file is, and the record of how the
-- build of the GHC changes that, from all of the GHC's records.
-- GHC's own license covers the boot libraries without one of their own, such
-- as its runtime system.
runBoot :: BootSettings -> IO ()
runBoot settings = do
  -- [check:ref ChangesRecordFormat]
  let source = Text.unpack (bootSettingsSource settings)
  let ghcName = stripHash (dirText (bootSettingsGhcDir settings))
  root <- do
    asDir <- parseAbsDir source
    -- [allow:HsFileExistenceToctou] GHC's source is a directory or a tarball
    -- in the store, which nothing changes, and is unpacked only where it is
    -- not a directory.
    isDirectory <- doesDirExist asDir
    if isDirectory
      then pure asDir
      else do
        let unpacked = bootSettingsWorkDir settings </> [reldir|unpacked|]
        ensureDir unpacked
        runProcess_ (proc "tar" ["-xf", source, "-C", toFilePath unpacked])
        (dirs, _) <- listDir unpacked
        case dirs of
          [only] -> pure only
          _ -> throwIO (RecordsFailure (unwords ["The source of", Text.unpack ghcName, "should unpack to one directory, but unpacks to", show @Int (length dirs)]))
  let outDir = bootSettingsOutDir settings
  ensureDir (outDir </> [reldir|package.conf.d|])
  ensureDir (outDir </> [reldir|sources|])
  (libDirs, _) <- listDir (bootSettingsGhcDir settings </> [reldir|lib|])
  confs <- fmap concat $ forM [dir | dir <- libDirs, "ghc-" `isPrefixOf` toFilePath (dirname dir)] $ \dir -> do
    (_, files) <- listDir (dir </> [reldir|lib/package.conf.d|])
    pure [file | file <- files, fileExtension file == Just ".conf"]
  recordDirs <- mapM (parseAbsDir . Text.unpack) . filter (not . Text.null) . Text.lines =<< readUtf8File (bootSettingsRecordsFile settings)
  records <- mapM readRecord recordDirs
  cabalFiles <- cabalFilesUnder root
  forM_ confs $ \conf -> do
    copyFile conf (outDir </> [reldir|package.conf.d|] </> filename conf)
    confContents <- TE.decodeUtf8Lenient <$> SB.readFile (fromAbsFile conf)
    let confLines = Text.lines confContents
    name <- case confUnitName confContents of
      Just found -> pure found
      Nothing -> throwIO (RecordsFailure (unwords ["The file", fromAbsFile conf, "of the package database of", Text.unpack ghcName, "names no unit."]))
    -- A unit without Haskell libraries, such as system-cxx-std-lib, holds no
    -- code, and only stands for what it links against.
    when (any ("hs-libraries:" `Text.isPrefixOf`) confLines) $ do
      let names = [Text.concat [name, ".cabal"], Text.concat [name, ".cabal.in"]]
      case [file | file <- cabalFiles, Text.pack (toFilePath (filename file)) `elem` names] of
        [cabalFile] -> do
          dest <- ((outDir </> [reldir|sources|]) </>) <$> parseRelDir (Text.unpack name)
          runProcess_ (proc "cp" ["-r", "--no-preserve=mode", toFilePath (parent cabalFile), toFilePath dest])
          when (fileExtension cabalFile == Just ".in") $ do
            template <- TE.decodeUtf8Lenient <$> SB.readFile (fromAbsFile cabalFile)
            copied <- (dest </>) <$> parseRelFile (Text.unpack (Text.concat [name, ".cabal.in"]))
            removeFile copied
            generated <- (dest </>) <$> parseRelFile (Text.unpack (Text.concat [name, ".cabal"]))
            SB.writeFile (fromAbsFile generated) (TE.encodeUtf8 (fromCabalTemplate template))
          (_, destFiles) <- listDir dest
          when (not $ any (isLicenseFileName . Text.pack . toFilePath . filename) destFiles) $
            copyFile (root </> [relfile|LICENSE|]) (dest </> [relfile|LICENSE|])
          when (not $ null records) $ do
            let dir = maybe "." dirText (stripProperPrefix root (parent cabalFile))
            let (record, diffs) = bootRecord dir records
            changesDir <- ((outDir </> [reldir|changes|]) </>) <$> parseRelDir (Text.unpack name)
            writeRecord changesDir record diffs
        found ->
          throwIO (RecordsFailure (unwords ["The boot library", Text.unpack name, "of", Text.unpack ghcName, "should have one cabal file in GHC's source, but has", concat [show @Int (length found), ":"], unwords (map fromAbsFile found)]))

-- | Every cabal file and cabal file template of GHC's source, but for those of
-- its tests, benchmarks, build system, linters and CI, without following
-- symbolic links.
cabalFilesUnder :: Path Abs Dir -> IO [Path Abs File]
cabalFilesUnder root =
  let pruned :: Path Abs Dir -> Bool
      pruned dir =
        let name = dirText (dirname dir)
         in "testsuite" `Text.isSuffixOf` name
              || "tests" `Text.isSuffixOf` name
              || (parent dir == root && name `elem` ["nofib", "hadrian", "linters", ".gitlab"])
      go :: Path Abs Dir -> IO [Path Abs File]
      go dir = do
        (dirs, files) <- listDir dir
        walked <- forM [sub | sub <- dirs, not (pruned sub)] $ \sub -> do
          isLink <- isSymlink sub
          if isLink then pure [] else go sub
        pure (concat (filter (\file -> any (`Text.isSuffixOf` Text.pack (toFilePath (filename file))) [".cabal", ".cabal.in"]) files : walked))
   in go root

-- | The text of a file that licensure's Nix code wrote, which is UTF-8
-- whatever the locale.
readUtf8File :: Path Abs File -> IO Text
readUtf8File file = do
  contents <- SB.readFile (fromAbsFile file)
  case TE.decodeUtf8' contents of
    Left _ -> throwIO (RecordsFailure (unwords [fromAbsFile file, "is not UTF-8."]))
    Right text -> pure text
