{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Licensure.Records.Run (runLicensureRecords) where

import Autodocodec (eitherDecodeJSONViaCodec, encodeJSONViaCodec)
import Control.Monad (forM, forM_, when)
import qualified Data.Aeson as JSON
import qualified Data.ByteString as SB
import qualified Data.ByteString.Lazy as LB
import Data.List (isPrefixOf, sortOn)
import Data.Map.Strict (Map)
import Data.Maybe (catMaybes)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TE
import Licensure.Records (Record (..), withoutStoreHashes)
import Licensure.Records.Boot
import Licensure.Records.CargoSources
import Licensure.Records.Fingerprint
import Licensure.Records.LateChanges
import Licensure.Records.OptParse
import Licensure.Records.Patched
import Path
import Path.IO (copyFile, doesDirExist, ensureDir, executable, forgivingAbsence, getPermissions, isSymlink, listDir, listDirRecur, removeFile)
import System.Exit (ExitCode (..), die)
import System.Process.Typed (proc, readProcess, readProcessStdout_, runProcess_)

runLicensureRecords :: IO ()
runLicensureRecords =
  getInstructions >>= \case
    InstructionsLate settings -> runLate settings
    InstructionsPatched settings -> runPatched settings
    InstructionsCargoSources settings -> runCargoSources settings
    InstructionsBoot settings -> runBoot settings
    InstructionsFingerprint settings -> runFingerprint settings

-- | Writes the record of what nixpkgs edited after building a package in what
-- it installs: changes.json, and the diff of the n-th file it lists in
-- diffs/n.
-- [check:ref ChangesRecordFormat]
runLate :: LateSettings -> IO ()
runLate settings = do
  outputLines <- lines <$> readFile (fromAbsFile (lateSettingsOutputsFile settings))
  files <- fmap concat $ forM outputLines $ \outputLine ->
    case break (== '\t') outputLine of
      (outputName, '\t' : outputPath) -> do
        root <- parseAbsDir outputPath
        (_, installed) <- listDirRecur root
        fmap catMaybes $ forM installed $ \file -> do
          isLink <- isSymlink file
          isExecutable <- executable <$> getPermissions file
          if isLink || not isExecutable
            then pure Nothing
            else do
              contents <- SB.readFile (fromAbsFile file)
              relative <- stripProperPrefix root file
              pure (Just (InstalledFile (Text.pack (concat ["$", outputName, "/", fromRelFile relative])) contents))
      _ -> die (unwords ["Not an output name, a tab and a store path:", outputLine])
  let (record, diffs) = lateChanges (Text.dropWhileEnd (== '/') (Text.pack (fromAbsDir (lateSettingsStoreDir settings)))) files
  let outDir = lateSettingsOutDir settings
  let diffsDir = outDir </> [reldir|diffs|]
  ensureDir diffsDir
  LB.writeFile (fromAbsFile (outDir </> [relfile|changes.json|])) (encodeJSONViaCodec record)
  forM_ (zip [0 :: Int ..] diffs) $ \(index, diff) ->
    SB.writeFile (fromAbsDir diffsDir ++ show index) diff

-- | Writes the record of how the patch phase changed a package's source:
-- changes.json, and the unified diff of the n-th file it lists in diffs/n,
-- with the hashes of the store paths in it replaced.
-- [check:ref ChangesRecordFormat]
runPatched :: PatchedSettings -> IO ()
runPatched settings = do
  let fingerprintsIn :: Path Abs File -> IO (Map Text Text)
      fingerprintsIn file = do
        decoded <- JSON.eitherDecodeFileStrict (fromAbsFile file)
        either (\err -> die (unwords ["Could not read the fingerprints in", fromAbsFile file, err])) pure decoded
  unpacked <- fingerprintsIn (patchedSettingsUnpackedFile settings)
  patched <- fingerprintsIn (patchedSettingsPatchedFile settings)
  -- Either is missing where the patch phase of the package runs no hooks.
  before <- forgivingAbsence (fingerprintsIn (patchedSettingsBeforePatchesFile settings))
  after <- forgivingAbsence (fingerprintsIn (patchedSettingsAfterPatchesFile settings))
  patches <- filter (not . Text.null) . Text.lines . TE.decodeUtf8Lenient <$> SB.readFile (fromAbsFile (patchedSettingsPatchesFile settings))
  let record =
        patchedRecord
          patches
          Fingerprinted
            { fingerprintedUnpacked = unpacked,
              fingerprintedPatched = patched,
              fingerprintedAroundPatches = (,) <$> before <*> after
            }
  let outDir = patchedSettingsOutDir settings
  let diffsDir = outDir </> [reldir|diffs|]
  ensureDir diffsDir
  LB.writeFile (fromAbsFile (outDir </> [relfile|changes.json|])) (encodeJSONViaCodec record)
  let storePrefix = TE.encodeUtf8 (Text.concat [Text.dropWhileEnd (== '/') (Text.pack (fromAbsDir (patchedSettingsStoreDir settings))), "/"])
  forM_ (zip [0 :: Int ..] (recordFiles record)) $ \(index, file) -> do
    let path = Text.unpack file
    (exitCode, out, _) <-
      readProcess
        ( proc
            "diff"
            [ "-uN",
              "--no-dereference",
              "--label",
              concat ["a/", path],
              "--label",
              concat ["b/", path],
              concat [fromAbsDir (patchedSettingsPristineDir settings), path],
              concat [fromAbsDir (patchedSettingsRootDir settings), path]
            ]
        )
    let diff = case exitCode of
          ExitFailure status | status > 1 -> TE.encodeUtf8 (Text.pack (unwords ["Files", concat ["a/", path], "and", concat ["b/", path], "differ\n"]))
          _ -> LB.toStrict out
    SB.writeFile (fromAbsDir diffsDir ++ show index) (withoutStoreHashes storePrefix diff)

-- | Writes what cargo metadata says of the crates of a Rust package, as its
-- build builds them, with the store path of the source of each as src.
runCargoSources :: CargoSourcesSettings -> IO ()
runCargoSources settings = do
  let flags =
        cargoFeatureFlags
          CargoFeatures
            { cargoFeaturesBuildFeatures = cargoSourcesSettingsBuildFeatures settings,
              cargoFeaturesNoDefaultFeatures = cargoSourcesSettingsNoDefaultFeatures settings,
              cargoFeaturesExtraArgs = cargoSourcesSettingsExtraArgs settings
            }
  output <- readProcessStdout_ (proc "cargo" (["metadata", "--format-version", "1", "--offline", "--filter-platform", Text.unpack (cargoSourcesSettingsTarget settings)] ++ map Text.unpack flags))
  case JSON.eitherDecode output of
    Left err -> die (unwords ["cargo metadata wrote what is no JSON:", err])
    Right metadata -> do
      withSources <-
        withCrateSources
          CargoLayout
            { cargoLayoutBuildTop = cargoSourcesSettingsBuildTop settings,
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
-- [check:ref ChangesRecordFormat]
runBoot :: BootSettings -> IO ()
runBoot settings = do
  let source = Text.unpack (bootSettingsSource settings)
  let ghcName = Text.drop 33 (Text.dropWhileEnd (== '/') (Text.takeWhileEnd (/= '/') (Text.dropWhileEnd (== '/') (Text.pack (fromAbsDir (bootSettingsGhcDir settings))))))
  root <- do
    isDirectory <- maybe (pure False) doesDirExist (parseAbsDir source)
    case (isDirectory, parseAbsDir source) of
      (True, Just dir) -> pure dir
      _ -> do
        let unpacked = bootSettingsWorkDir settings </> [reldir|unpacked|]
        ensureDir unpacked
        runProcess_ (proc "tar" ["-xf", source, "-C", toFilePath unpacked])
        (dirs, _) <- listDir unpacked
        case dirs of
          [only] -> pure only
          _ -> die (unwords ["The source of", Text.unpack ghcName, "should unpack to one directory, but unpacks to", show (length dirs)])
  let outDir = bootSettingsOutDir settings
  ensureDir (outDir </> [reldir|package.conf.d|])
  ensureDir (outDir </> [reldir|sources|])
  (libDirs, _) <- listDir (bootSettingsGhcDir settings </> [reldir|lib|])
  confs <- fmap concat $ forM [dir | dir <- libDirs, "ghc-" `isPrefixOf` toFilePath (dirname dir)] $ \dir -> do
    (_, files) <- listDir (dir </> [reldir|lib/package.conf.d|])
    pure (sortOn filename [file | file <- files, fileExtension file == Just ".conf"])
  recordDirs <- mapM parseAbsDir . filter (not . null) . lines =<< readFile (fromAbsFile (bootSettingsRecordsFile settings))
  records <- forM recordDirs $ \dir -> do
    decoded <- eitherDecodeJSONViaCodec <$> LB.readFile (fromAbsFile (dir </> [relfile|changes.json|]))
    case decoded of
      Left err -> die (unwords ["Could not read the record of changes in", fromAbsDir dir, err])
      Right record -> do
        diffs <- forM (zipWith const [0 :: Int ..] (recordFiles record)) $ \index ->
          SB.readFile (concat [fromAbsDir (dir </> [reldir|diffs|]), show index])
        pure (record, diffs)
  cabalFiles <- cabalFilesUnder root
  forM_ confs $ \conf -> do
    copyFile conf (outDir </> [reldir|package.conf.d|] </> filename conf)
    confLines <- Text.lines . TE.decodeUtf8Lenient <$> SB.readFile (fromAbsFile conf)
    let name = Text.strip (Text.concat [rest | line <- take 1 [line | line <- confLines, "name:" `Text.isPrefixOf` line], Just rest <- [Text.stripPrefix "name:" line]])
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
            let dir = maybe "." (Text.dropWhileEnd (== '/') . Text.pack . toFilePath) (stripProperPrefix root (parent cabalFile))
            let (record, diffs) = bootRecord dir records
            changesDir <- ((outDir </> [reldir|changes|]) </>) <$> parseRelDir (Text.unpack name)
            ensureDir (changesDir </> [reldir|diffs|])
            LB.writeFile (fromAbsFile (changesDir </> [relfile|changes.json|])) (encodeJSONViaCodec record)
            forM_ (zip [0 :: Int ..] diffs) $ \(index, diff) ->
              SB.writeFile (concat [fromAbsDir (changesDir </> [reldir|diffs|]), show index]) diff
        found ->
          die (unwords ["The boot library", Text.unpack name, "of", Text.unpack ghcName, "should have one cabal file in GHC's source, but has", concat [show (length found), ":"], unwords (map fromAbsFile found)])

-- | Every cabal file and cabal file template of GHC's source, but for those of
-- its tests, its benchmarks and its own build, without following symbolic
-- links.
cabalFilesUnder :: Path Abs Dir -> IO [Path Abs File]
cabalFilesUnder root =
  let pruned :: Path Abs Dir -> Bool
      pruned dir =
        let name = Text.dropWhileEnd (== '/') (Text.pack (toFilePath (dirname dir)))
         in "testsuite" `Text.isSuffixOf` name
              || "tests" `Text.isSuffixOf` name
              || (parent dir == root && name `elem` ["nofib", "hadrian", "linters", ".gitlab"])
      go :: Path Abs Dir -> IO [Path Abs File]
      go dir = do
        (dirs, files) <- listDir dir
        walked <- forM [sub | sub <- dirs, not (pruned sub)] $ \sub -> do
          isLink <- isSymlink sub
          if isLink then pure [] else go sub
        pure (filter (\file -> any (`Text.isSuffixOf` Text.pack (toFilePath (filename file))) [".cabal", ".cabal.in"]) files ++ concat walked)
   in go root

-- | Writes the fingerprints of every file of a source root.
runFingerprint :: FingerprintSettings -> IO ()
runFingerprint settings = do
  tops <- traverse (entriesOf . TE.encodeUtf8) (fingerprintSettingsTopsFrom settings)
  fingerprints <- fingerprintTree (TE.encodeUtf8 (fingerprintSettingsDir settings)) tops
  JSON.encodeFile (fromAbsFile (fingerprintSettingsOutFile settings)) fingerprints
