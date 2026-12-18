{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Licensure.Records.Run (runLicensureRecords) where

import Autodocodec (eitherDecodeJSONViaCodec, encodeJSONViaCodec)
import Control.Exception (try)
import Control.Monad (forM, forM_, when)
import qualified Data.Aeson as JSON
import qualified Data.ByteString as SB
import qualified Data.ByteString.Lazy as LB
import Data.List (isPrefixOf, sortOn)
import Data.Map.Strict (Map)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TE
import GHC.IO.Encoding (mkTextEncoding, setFileSystemEncoding, setForeignEncoding, setLocaleEncoding, utf8)
import Licensure.Records (Record (..), withoutStoreHashes)
import Licensure.Records.Boot
import Licensure.Records.CargoSources
import Licensure.Records.Fingerprint
import Licensure.Records.LateChanges
import Licensure.Records.OptParse
import Licensure.Records.Patched
import Path
import Path.IO (copyFile, doesDirExist, ensureDir, forgivingAbsence, isSymlink, listDir, removeFile)
import System.Exit (ExitCode (..), die)
import System.IO.Error (isDoesNotExistError)
import qualified System.Posix.Files as Files
import System.Process.Typed (proc, readProcess, readProcessStdout_, runProcess_, setWorkingDir)

runLicensureRecords :: IO ()
runLicensureRecords = do
  -- A build runs without a locale, in which file names, and the arguments of
  -- the programs it runs, would be ASCII alone.
  mkTextEncoding "UTF-8//ROUNDTRIP" >>= setFileSystemEncoding
  mkTextEncoding "UTF-8//ROUNDTRIP" >>= setForeignEncoding
  setLocaleEncoding utf8
  getInstructions >>= \case
    InstructionsLate settings -> runLate settings
    InstructionsPatched settings -> runPatched settings
    InstructionsCargoSources settings -> runCargoSources settings
    InstructionsBoot settings -> runBoot settings
    InstructionsFingerprint settings -> runFingerprint settings
    InstructionsPristine settings -> runPristine settings

-- | Writes the record of what nixpkgs edited after building a package in what
-- it installs: changes.json, and the diff of the n-th file it lists in
-- diffs/n.
-- [check:ref ChangesRecordFormat]
runLate :: LateSettings -> IO ()
runLate settings = do
  outputLines <- lines <$> readFile (fromAbsFile (lateSettingsOutputsFile settings))
  files <- fmap concat $ forM outputLines $ \outputLine ->
    case break (== '\t') outputLine of
      (outputName, '\t' : outputPath) -> parseAbsFile outputPath >>= readInstalledFiles (Text.pack outputName)
      _ -> die (unwords ["Not an output name, a tab and a store path:", outputLine])
  let (record, diffs) = lateChanges (Text.dropWhileEnd (== '/') (Text.pack (fromAbsDir (lateSettingsStoreDir settings)))) files
  let outDir = lateSettingsOutDir settings
  let diffsDir = outDir </> [reldir|diffs|]
  ensureDir diffsDir
  LB.writeFile (fromAbsFile (outDir </> [relfile|changes.json|])) (encodeJSONViaCodec record)
  forM_ (zip [0 :: Int ..] diffs) $ \(index, diff) ->
    SB.writeFile (fromAbsDir diffsDir ++ show index) diff

-- | Notes the source root that unpacking alone leaves, which is wherever its
-- hooks before unpacking take it, and fingerprints it.
runPristine :: PristineSettings -> IO ()
runPristine settings = do
  let workDir = pristineSettingsWorkDir settings
  let sourceRoot = pristineSettingsSourceRoot settings
  SB.writeFile (fromAbsFile (workDir </> [relfile|pristine-root|])) (TE.encodeUtf8 (Text.pack (fromAbsDir sourceRoot)))
  writeFingerprints workDir sourceRoot "unpacked"

-- | Fingerprints the source root of the build.
runFingerprint :: FingerprintSettings -> IO ()
runFingerprint settings =
  writeFingerprints (fingerprintSettingsWorkDir settings) (fingerprintSettingsSourceRoot settings) (fingerprintSettingsName settings)

-- | The source root that unpacking alone leaves, as runPristine noted it.
pristineRootIn :: Path Abs Dir -> IO (Path Abs Dir)
pristineRootIn workDir = do
  noted <- SB.readFile (fromAbsFile (workDir </> [relfile|pristine-root|]))
  parseAbsDir (Text.unpack (TE.decodeUtf8Lenient noted))

-- | The fingerprints of a source root.
-- Only what unpacking leaves is fingerprinted: where unpacking leaves its
-- files in the build directory itself, rather than in a directory of their
-- own, the files of the build, and those of the work directory in it, are
-- left out.
fingerprintsOf :: Path Abs Dir -> Path Abs Dir -> IO (Map Text Text)
fingerprintsOf workDir sourceRoot = do
  pristineRoot <- pristineRootIn workDir
  let pristineDir = workDir </> [reldir|pristine|]
  let sourcePath = TE.encodeUtf8 (Text.dropWhileEnd (== '/') (Text.pack (fromAbsDir sourceRoot)))
  if pristineRoot == pristineDir
    then do
      tops <- entriesOf (TE.encodeUtf8 (Text.pack (fromAbsDir pristineDir)))
      fingerprintTree sourcePath (Just tops)
    else fingerprintTree sourcePath Nothing

writeFingerprints :: Path Abs Dir -> Path Abs Dir -> Text -> IO ()
writeFingerprints workDir sourceRoot fingerprintsName = do
  fingerprints <- fingerprintsOf workDir sourceRoot
  file <- (workDir </>) <$> parseRelFile (Text.unpack (Text.concat [fingerprintsName, ".json"]))
  JSON.encodeFile (fromAbsFile file) fingerprints

-- | Writes the record of how the patch phase changed a package's source:
-- changes.json, and the unified diff of the n-th file it lists in diffs/n,
-- with the hashes of the store paths in it replaced.
-- [check:ref ChangesRecordFormat]
runPatched :: PatchedSettings -> IO ()
runPatched settings = do
  let workDir = patchedSettingsWorkDir settings
  let rootDir = patchedSettingsSourceRoot settings
  pristineRootDir <- pristineRootIn workDir
  mapM_ ensureDir (patchedSettingsOutputDirs settings)
  let fingerprintsIn :: Text -> IO (Map Text Text)
      fingerprintsIn fingerprintsName = do
        file <- (workDir </>) <$> parseRelFile (Text.unpack (Text.concat [fingerprintsName, ".json"]))
        decoded <- JSON.eitherDecodeFileStrict (fromAbsFile file)
        case decoded of
          Left err -> die (unwords ["Could not read the fingerprints in", fromAbsFile file, err])
          Right fingerprints -> pure fingerprints
  unpacked <- fingerprintsIn "unpacked"
  patched <- fingerprintsOf workDir rootDir
  -- Either is missing where the patch phase of the package runs no hooks.
  before <- forgivingAbsence (fingerprintsIn "before-patches")
  after <- forgivingAbsence (fingerprintsIn "after-patches")
  let record =
        patchedRecord
          (patchedSettingsPatches settings)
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
    let pristinePath = concat [fromAbsDir pristineRootDir, path]
    let patchedPath = concat [fromAbsDir rootDir, path]
    pristineLink <- linkTarget pristinePath
    patchedLink <- linkTarget patchedPath
    diff <- case (pristineLink, patchedLink) of
      (Nothing, Nothing) -> diffFiles path pristinePath patchedPath
      _ -> replacedDiff file <$> describe pristinePath pristineLink <*> describe patchedPath patchedLink
    SB.writeFile (fromAbsDir diffsDir ++ show index) (withoutStoreHashes storePrefix diff)

-- | What diff makes of a file before and after the patch phase.
{-# ANN diffFiles ("DisableMutations" :: String) #-}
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
    ExitFailure status | status > 1 -> die (unwords ["licensure-records: diff could not compare", path, "before and after the patch phase:", show err])
    -- diff takes a file that is not there for an empty one, so it shows
    -- nothing of one the build creates or removes empty.
    _ | LB.null out -> do
      pristine <- try (Files.getSymbolicLinkStatus pristinePath)
      emptyFileDiff (Text.pack path) <$> case pristine of
        Right _ -> pure EmptyFileChangeRemoved
        Left statErr
          | isDoesNotExistError statErr -> pure EmptyFileChangeCreated
          | otherwise -> ioError statErr
    _ -> pure (LB.toStrict out)

-- | Where a path is a symbolic link to, if it is one.
{-# ANN linkTarget ("DisableMutations" :: String) #-}
linkTarget :: String -> IO (Maybe SB.ByteString)
linkTarget path = do
  status <- try (Files.getSymbolicLinkStatus path)
  case status of
    Right found | Files.isSymbolicLink found -> Just . TE.encodeUtf8 . Text.pack <$> Files.readSymbolicLink path
    Right _ -> pure Nothing
    Left err
      | isDoesNotExistError err -> pure Nothing
      | otherwise -> ioError err

-- | The lines of a path, as a diff of it shows them: a symbolic link by where
-- it is to, a file by its lines, and nothing by none.
{-# ANN describe ("DisableMutations" :: String) #-}
describe :: String -> Maybe SB.ByteString -> IO [SB.ByteString]
describe path = \case
  Just target -> pure [SB.concat ["symbolic link to ", target]]
  Nothing -> do
    contents <- try (SB.readFile path)
    case contents of
      Right found -> pure (SB.split 10 (fromMaybe found (SB.stripSuffix "\n" found)))
      Left err
        | isDoesNotExistError err -> pure []
        | otherwise -> ioError err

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
  output <- readProcessStdout_ (maybe id (setWorkingDir . Text.unpack) (cargoSourcesSettingsSubdir settings) (proc "cargo" (["metadata", "--format-version", "1", "--offline", "--filter-platform", Text.unpack (cargoSourcesSettingsTarget settings)] ++ map Text.unpack flags)))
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
    confContents <- TE.decodeUtf8Lenient <$> SB.readFile (fromAbsFile conf)
    let confLines = Text.lines confContents
    name <- case confUnitName confContents of
      Just found -> pure found
      Nothing -> die (unwords ["The file", fromAbsFile conf, "of the package database of", Text.unpack ghcName, "names no unit."])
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
