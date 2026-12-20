{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Licensure.Records.Run
  ( runLicensureRecords,
    RecordsFailure (..),
    runLate,
    runPristine,
    runFingerprint,
    runPatched,
    runBoot,
    cabalFilesUnder,
  )
where

import Control.Exception (Exception, handle, throwIO)
import Control.Monad (forM, forM_, when)
import qualified Data.Aeson as JSON
import qualified Data.ByteString as SB
import qualified Data.ByteString.Lazy as LB
import Data.List (dropWhileEnd, isPrefixOf)
import Data.Map.Strict (Map)
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TE
import GHC.IO.Encoding (mkTextEncoding, setFileSystemEncoding, setForeignEncoding, setLocaleEncoding, utf8)
import Licensure.Records (Record (..), readRecord, writeRecord)
import Licensure.Records.Boot
import Licensure.Records.CargoSources
import Licensure.Records.FileName
import Licensure.Records.Fingerprint
import Licensure.Records.LateChanges
import Licensure.Records.OptParse
import Licensure.Records.Patched
import Licensure.Records.SourceRoot
import Licensure.Records.Store
import Path
import Path.IO (copyFile, doesDirExist, ensureDir, forgivingAbsence, isSymlink, listDir, removeFile)
import System.Exit (ExitCode (..), die)
import qualified System.Posix.Files as Files
import System.Process.Typed (proc, readProcess, readProcessStdout_, runProcess_, setWorkingDir)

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
      InstructionsPristine settings -> runPristine settings

-- | Why licensure-records cannot write what it was asked to.
newtype RecordsFailure = RecordsFailure String
  deriving (Show, Eq)

instance Exception RecordsFailure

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
  let (record, diffs) = lateChanges (storeDirOf (lateSettingsStoreDir settings)) files
  writeRecord (lateSettingsOutDir settings) record diffs

-- | Notes the top of the build, as it is before the build unpacks anything,
-- and the source root that unpacking alone leaves in a build directory of its
-- own, which is wherever its hooks before unpacking take it, with the name
-- stdenv gives it, and fingerprints that source root.
runPristine :: PristineSettings -> IO ()
runPristine settings = do
  let workDir = pristineSettingsWorkDir settings
  let sourceRoot = pristineSettingsSourceRoot settings
  noteBuildTop workDir (pristineSettingsBuildTop settings)
  notePristineRoot workDir sourceRoot
  notePristineRootName workDir (pristineSettingsSourceRootName settings)
  writeFingerprints workDir sourceRoot "unpacked"

-- | Fingerprints the source root of the build.
runFingerprint :: FingerprintSettings -> IO ()
runFingerprint settings =
  writeFingerprints (fingerprintSettingsWorkDir settings) (fingerprintSettingsSourceRoot settings) (fingerprintSettingsName settings)

-- | The fingerprints of a source root, of what unpacking and later phases
-- left in it.
fingerprintsOf :: Path Abs Dir -> Path Abs Dir -> IO (Map Text Text)
fingerprintsOf workDir sourceRoot = do
  sourcePath <- rawFilePath (dropWhileEnd (== '/') (fromAbsDir sourceRoot))
  tops <- sourceTopsIn workDir sourcePath
  fingerprintTree sourcePath tops

writeFingerprints :: Path Abs Dir -> Path Abs Dir -> Text -> IO ()
writeFingerprints workDir sourceRoot fingerprintsName = do
  fingerprints <- fingerprintsOf workDir sourceRoot
  file <- (workDir </>) <$> parseRelFile (Text.unpack (Text.concat [fingerprintsName, ".json"]))
  JSON.encodeFile (fromAbsFile file) fingerprints

-- | Writes the record of how the patch phase changed a package's source:
-- changes.json, and the unified diff of the n-th file it lists in diffs/n,
-- with the hashes of the store paths in it replaced.
runPatched :: PatchedSettings -> IO ()
runPatched settings = do
  -- [check:ref ChangesRecordFormat]
  let workDir = patchedSettingsWorkDir settings
  let rootDir = patchedSettingsSourceRoot settings
  let rootName = patchedSettingsSourceRootName settings
  pristineRootName <- pristineRootNameIn workDir
  let change = rootChange pristineRootName rootName
  -- Where a hook after unpacking moved the source root into a directory of
  -- the source, that directory as unpacking alone left it is what the build
  -- changed.
  pristineRootDir <- do
    pristineRoot <- pristineRootIn workDir
    case change of
      RootChangeInside dir -> (pristineRoot </>) <$> parseRelDir (Text.unpack dir)
      RootChangeSame -> pure pristineRoot
      RootChangeElsewhere -> pure pristineRoot
  mapM_ ensureDir (patchedSettingsOutputDirs settings)
  let fingerprintsIn :: Text -> IO (Map Text Text)
      fingerprintsIn fingerprintsName = do
        file <- (workDir </>) <$> parseRelFile (Text.unpack (Text.concat [fingerprintsName, ".json"]))
        decoded <- JSON.eitherDecodeFileStrict (fromAbsFile file)
        case decoded of
          Left err -> throwIO (RecordsFailure (unwords ["Could not read the fingerprints in", fromAbsFile file, err]))
          Right fingerprints -> pure fingerprints
  unpackedRoot <- fingerprintsIn "unpacked"
  let unpacked = case change of
        RootChangeInside dir -> insideDirectory dir unpackedRoot
        RootChangeSame -> unpackedRoot
        RootChangeElsewhere -> unpackedRoot
  patched <- fingerprintsOf workDir rootDir
  -- Either is missing where the patch phase of the package runs no hooks.
  before <- forgivingAbsence (fingerprintsIn "before-patches")
  after <- forgivingAbsence (fingerprintsIn "after-patches")
  let changedFiles =
        patchedRecord
          (patchedSettingsPatches settings)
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
  let record = changedFiles {recordSourceSubdir = sourceSubdir pristineRootName rootName}
  let storeDir = storeDirOf (patchedSettingsStoreDir settings)
  diffs <- forM (recordFiles record) $ \file -> do
    let path = Text.unpack file
    let pristinePath = concat [fromAbsDir pristineRootDir, path]
    let patchedPath = concat [fromAbsDir rootDir, path]
    pristineLink <- linkTarget pristinePath
    patchedLink <- linkTarget patchedPath
    diff <-
      if isJust pristineLink || isJust patchedLink
        then replacedDiff file <$> describePath pristinePath pristineLink <*> describePath patchedPath patchedLink
        else diffFiles path pristinePath patchedPath
    pure (withoutStoreHashes storeDir diff)
  writeRecord (patchedSettingsOutDir settings) record diffs

-- Mutation is off because this runs diff, which the test suite does not, and
-- the checks of nix/e2e do.
{-# ANN diffFiles ("DisableMutations" :: String) #-}

-- | What diff makes of a file before and after the patch phase.
diffFiles :: String -> String -> String -> IO SB.ByteString
diffFiles path pristinePath patchedPath = do
  (exitCode, out, err) <-
    readProcess
      ( proc
          "diff"
          [ "-uN",
            "--no-dereference",
            "--label",
            concat ["a/", path],
            "--label",
            concat ["b/", path],
            pristinePath,
            patchedPath
          ]
      )
  case exitCode of
    ExitFailure status | status > 1 -> throwIO (RecordsFailure (unwords ["licensure-records: diff could not compare", path, "before and after the patch phase:", show err]))
    _ -> do
      pristine <- forgivingAbsence (Files.getSymbolicLinkStatus pristinePath)
      patched <- forgivingAbsence (Files.getSymbolicLinkStatus patchedPath)
      -- diff compares contents alone, so the mode of a file, which the patch
      -- phase may change with or without its contents, is written as git
      -- writes it ahead of what diff prints.
      let modeChange = case (pristine, patched) of
            (Just before, Just after) | executableOf before /= executableOf after -> modeChangeDiff (Text.pack path) (executableOf before) (executableOf after)
            _ -> SB.empty
      -- With -N, diff treats a missing file as empty, so it prints nothing for
      -- an empty file the patch phase creates or removes.
      pure $ case (LB.null out, pristine, patched) of
        (True, Just _, Nothing) -> emptyFileDiff (Text.pack path) EmptyFileChangeRemoved
        (True, Nothing, _) -> emptyFileDiff (Text.pack path) EmptyFileChangeCreated
        _ -> SB.concat [modeChange, LB.toStrict out]

-- | Writes what cargo metadata says of the crates of a Rust package, as its
-- build builds them, with the store path of the source of each as src.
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
              cargoFeaturesNoDefaultFeatures = cargoSourcesSettingsNoDefaultFeatures settings,
              cargoFeaturesExtraArgs = cargoSourcesSettingsExtraArgs settings,
              cargoFeaturesBuildFlags = cargoSourcesSettingsBuildFlags settings
            }
  output <- readProcessStdout_ (maybe id (setWorkingDir . Text.unpack) (cargoSourcesSettingsSubdir settings) (proc "cargo" (concat [["metadata", "--format-version", "1", "--offline", "--filter-platform", Text.unpack (cargoSourcesSettingsTarget settings)], map Text.unpack flags])))
  case JSON.eitherDecode output of
    Left err -> throwIO (RecordsFailure (unwords ["cargo metadata wrote what is not valid JSON:", err]))
    Right metadata -> do
      withSources <-
        withCrateSources
          CargoLayout
            { cargoLayoutStoreDir = defaultStoreDir,
              cargoLayoutBuildTop = cargoSourcesSettingsBuildTop settings,
              cargoLayoutCargoDeps = cargoSourcesSettingsCargoDeps settings,
              cargoLayoutCargoVendorDir = cargoSourcesSettingsCargoVendorDir settings
            }
          metadata
      JSON.encodeFile (fromAbsFile (cargoSourcesSettingsOutFile settings)) withSources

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
          _ -> throwIO (RecordsFailure (unwords ["The source of", Text.unpack ghcName, "should unpack to one directory, but unpacks to", show (length dirs)]))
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
          throwIO (RecordsFailure (unwords ["The boot library", Text.unpack name, "of", Text.unpack ghcName, "should have one cabal file in GHC's source, but has", concat [show (length found), ":"], unwords (map fromAbsFile found)]))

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
