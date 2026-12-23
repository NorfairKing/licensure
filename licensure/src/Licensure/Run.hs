{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TypeApplications #-}

-- | Reads its instructions from the command line and what each stage needs
-- from the disk, and exits with what it found.
-- What each instruction decides lives in pure functions such as
-- 'obligationsOf' and 'fulfil', which are tested on their own; the gathering
-- is tested over real directories.
module Licensure.Run
  ( runLicensure,
    runObligations,
    tracedStorePaths,
    writeObligations,
    readBoot,
    runGenerated,
    runNotice,
    runFulfil,
    LicensureFailure (..),
    renderLicensureFailure,
    ClosureProblem (..),
    unneededExtraRoots,
    obligationsOutcome,
    closureProblems,
    renderClosureProblem,
    StoreScan (..),
    gatherOweInputs,
    withSourceSubdirs,
    gatherFulfilInputs,
    sourceEntryName,
    readFileIfExists,
    readStorePaths,
    readJSONFile,
  )
where

import Autodocodec
import Control.Exception (Exception, handle, throwIO, try)
import Control.Monad (filterM, forM, (>=>))
import qualified Data.ByteString as SB
import qualified Data.ByteString.Lazy as LB
import Data.Either (partitionEithers)
import Data.List (sortOn)
import qualified Data.List as List
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, fromMaybe, isNothing, listToMaybe, mapMaybe, maybeToList)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TE
import GHC.IO.Encoding (mkTextEncoding, setFileSystemEncoding, setForeignEncoding, setLocaleEncoding, utf8)
import GHC.IO.Exception (IOErrorType (InappropriateType))
import Licensure
import Licensure.Cabal
import Licensure.Cargo
import Licensure.Changes
import Licensure.Derivation (Derivation (..), derivationFrom, generatedOutputs, isGenerated, parseTerm)
import Licensure.Fulfil
import Licensure.Fulfilments
import Licensure.Ghc
import Licensure.Loader (LoadProblem, renderLoadProblem)
import Licensure.Manifest
import Licensure.Notice (NoticeProblem, noticeOfLicense, renderNoticeProblem)
import Licensure.Obligations
import Licensure.OptParse
import Licensure.Origin (Fetchers (..), originWithin)
import Licensure.Owe
import Licensure.Scan
import Licensure.SourcePath
import Licensure.Store.Scan (StaticArchiveScan (..), StorePathScan (..), staticArchiveScanFile, storePathScanFile)
import Licensure.Store.SourcePath (resolveInclude)
import Path
import Path.IO (doesDirExist, listDir, listDirRecur)
import System.Exit (die)
import System.IO (hSetEncoding, stderr, stdout)
import System.IO.Error (ioeGetErrorType, isDoesNotExistError)

-- | A build has no locale, so what licensure reads, writes and reports, all of
-- which can hold what is not ASCII, is UTF-8 whatever the locale says.
-- It reads the command line, so the test suite cannot run it; nix/e2e's
-- non-ascii-problem runs it in a build without a locale instead.
{-# ANN runLicensure ("DisableMutations" :: String) #-}
runLicensure :: IO ()
runLicensure = do
  -- //ROUNDTRIP keeps file names and arguments that are not UTF-8 intact
  -- rather than failing on them.
  mkTextEncoding "UTF-8//ROUNDTRIP" >>= setFileSystemEncoding
  mkTextEncoding "UTF-8//ROUNDTRIP" >>= setForeignEncoding
  setLocaleEncoding utf8
  hSetEncoding stdout utf8
  hSetEncoding stderr utf8
  handle (die . renderLicensureFailure) $
    getInstructions >>= \case
      InstructionsObligations settings -> runObligations settings
      InstructionsFulfil settings -> runFulfil settings
      InstructionsGenerated settings -> runGenerated settings
      InstructionsNotice settings -> runNotice settings

-- | Why licensure stops: the problems a stage found, or what it could not
-- read.
-- It is rendered for the person who ran it only when licensure stops, and
-- printed as is, without a backtrace.
data LicensureFailure
  = -- | What the first stage found wrong with the runtime closure, and what
    -- it found owed that cannot be, which are reported together.
    LicensureFailureObligations ![ClosureProblem] ![OweProblem]
  | LicensureFailureFulfil ![FulfilProblem]
  | -- | What was to be read, the file, and what aeson said about it.
    LicensureFailureUnparseable !String !(Path Abs File) !String
  | LicensureFailureNotADirectory !StorePath
  | LicensureFailureNotAFile !StorePath
  | LicensureFailureNotADerivation !StorePath
  | LicensureFailureNotUtf8 !(Path Abs File)
  | LicensureFailureUnreadableUnit !(Path Abs File) !UnitError
  | -- | A license of which SPDX lists no text or no template.
    LicensureFailureNoSpdxLicense !Text
  | LicensureFailureNotice !Text !NoticeProblem
  deriving (Show, Eq)

instance Exception LicensureFailure

renderLicensureFailure :: LicensureFailure -> String
renderLicensureFailure = \case
  LicensureFailureObligations closure owed -> unlines (map renderClosureProblem closure ++ map renderOweProblem owed)
  LicensureFailureFulfil problems -> unlines (map renderFulfilProblem problems)
  LicensureFailureUnparseable what file err -> unwords ["Could not parse the", what, "in", concat [fromAbsFile file, ":"], err]
  LicensureFailureNotADirectory path -> unwords ["Not a directory:", Text.unpack (unStorePath path)]
  LicensureFailureNotAFile path -> unwords ["Not a file:", Text.unpack (unStorePath path)]
  LicensureFailureNotADerivation path -> unwords [Text.unpack (unStorePath path), "is not a derivation licensure can read."]
  LicensureFailureNotUtf8 file -> unwords [fromAbsFile file, "is not UTF-8."]
  LicensureFailureUnreadableUnit file (UnitErrorUnparseable errors) -> unwords ["Could not read the unit in", concat [fromAbsFile file, ":"], unlines (NE.toList errors)]
  LicensureFailureNoSpdxLicense license -> unwords ["SPDX lists no text and template of the license", concat [Text.unpack license, ","], "so no notice can be made of them; give the part's notice as notice.text instead."]
  LicensureFailureNotice license problem -> unwords ["No notice can be made of the SPDX text of", concat [Text.unpack license, ":"], renderNoticeProblem problem, "Give the part's notice as notice.text instead."]

-- | What the first stage finds wrong with the runtime closure, as the dynamic
-- loader sees it, before it works out what is owed.
data ClosureProblem
  = ClosureProblemLoad !LoadProblem
  | -- | A library the system is said to provide, by soname, that nothing
    -- needs from it.
    ClosureProblemSystemLibraryUnneeded !Text
  | -- | A package an act names in its extraRoots, by key, no output of which
    -- is in its runtime closure.
    ClosureProblemExtraRootUnneeded !ActName !PackageKey
  deriving (Show, Eq)

-- | What is wrong with the runtime closure that a scan of it found: what the
-- dynamic loader cannot load, and the libraries the manifest says the system
-- provides that nothing needs.
closureProblems :: Manifest -> ClosureScan -> [ClosureProblem]
closureProblems manifest closureScan =
  map ClosureProblemLoad (closureScanProblems closureScan)
    ++ [ ClosureProblemSystemLibraryUnneeded name
       | name <- Map.keys (manifestSystemLibraries manifest),
         not (Set.member name (closureScanUsedSystemLibraries closureScan))
       ]

renderClosureProblem :: ClosureProblem -> String
renderClosureProblem = \case
  ClosureProblemLoad problem -> renderLoadProblem problem
  ClosureProblemSystemLibraryUnneeded name -> concat ["systemLibraries.\"", Text.unpack name, "\": nothing needs it from outside the search path of the dynamic loader any more, so it can go."]
  ClosureProblemExtraRootUnneeded act key -> concat ["acts.", Text.unpack (unActName act), ".extraRoots: no output of ", Text.unpack (unPackageKey key), " is in the runtime closure of the act any more, so it changes nothing for the act and can go."]

-- | The packages an act names in its extraRoots, no output of which is in its
-- runtime closure, given the packages found, so that an extra root that
-- changes nothing for the act is reported.
-- One that is no package found has no outputs.
unneededExtraRoots :: [Package] -> ActName -> Act -> [StorePath] -> [ClosureProblem]
unneededExtraRoots packages name act closure =
  let inClosure = Set.fromList closure
      outputsOf = Map.fromList [(packageKey package, map outputPath (packageOutputs package)) | package <- packages]
   in [ ClosureProblemExtraRootUnneeded name key
      | key <- actExtraRoots act,
        not (any (`Set.member` inClosure) (Map.findWithDefault [] key outputsOf))
      ]

-- | The obligations, or, where the first stage found anything wrong with the
-- runtime closure or with what is owed, every problem of both, so that one
-- does not hide the other.
obligationsOutcome :: [ClosureProblem] -> Either [OweProblem] Obligations -> Either LicensureFailure Obligations
obligationsOutcome closure owed = case (closure, owed) of
  ([], Right obligations) -> Right obligations
  (_ : _, Right _) -> Left (LicensureFailureObligations closure [])
  (_, Left problems) -> Left (LicensureFailureObligations closure problems)

-- It scans the store with readelf, which only the checks of nix/e2e have,
-- and which they cover; what it decides is tested through tracedStorePaths,
-- closureProblems and writeObligations.
{-# ANN runObligations ("DisableMutations" :: String) #-}
runObligations :: ObligationsSettings -> IO ()
runObligations settings = do
  manifest <- readJSONFile "manifest" (obligationsSettingsManifestFile settings)
  closure <- readStorePaths (obligationsSettingsClosureFile settings)
  scanDirs <- readStorePaths (obligationsSettingsScansFile settings) >>= mapM storePathDir
  staticArchives <- forM scanDirs $ \dir -> readJSONFile "scan of a static archive" (dir </> staticArchiveScanFile)
  let inClosure = Set.fromList closure
  -- Only the scans of the runtime closure are read, as reading them is most
  -- of what the stage spends on them.
  scans <- fmap catMaybes $ forM (zip scanDirs staticArchives) $ \(dir, static) ->
    if Set.member (staticArchiveScanStorePath static) inClosure
      then Just <$> readJSONFile "scan of a store path" (dir </> storePathScanFile)
      else pure Nothing
  closureScan <-
    scanStore
      ScanInputs
        { scanInputsClosure = closure,
          scanInputsTraced = tracedStorePaths manifest,
          scanInputsScans = Map.fromList [(storePathScanStorePath scan, scan) | scan <- scans],
          scanInputsStaticArchives = Map.fromList [(staticArchiveScanStorePath static, staticArchiveScanHeld static) | static <- staticArchives],
          scanInputsPackageOutputs = [outputPath output | package <- manifestPackages manifest, output <- packageOutputs package],
          scanInputsSystemLibraries = Map.keysSet (manifestSystemLibraries manifest)
        }
  defaults <-
    writeObligations
      (closureProblems manifest closureScan)
      manifest
      (obligationsSettingsSourcesDir settings)
      (obligationsSettingsOutFile settings)
      closure
      StoreScan
        { storeScanLoads = closureScanLoads closureScan,
          storeScanShared = closureScanShared closureScan,
          storeScanStatic = closureScanStatic closureScan,
          storeScanObject = closureScanObject closureScan,
          storeScanScripts = closureScanScripts closureScan
        }
  -- Each default relied on is said as it runs, so that it is seen, and only
  -- said, as it is what the user chose.
  SB.hPutStr stderr (TE.encodeUtf8 (Text.pack (unlines (defaultWarnings defaults))))

-- | The store paths for whose programs and libraries everything the dynamic
-- loader loads must be found: our files, and the outputs of what is ours and
-- of what an act gives.
tracedStorePaths :: Manifest -> Set StorePath
tracedStorePaths manifest =
  Set.fromList
    ( manifestOurPaths manifest
        ++ [ outputPath output
           | package <- manifestPackages manifest,
             packageDistributed package == DistributionGiven || packageOurs package == OwnershipOurs,
             output <- packageOutputs package
           ]
    )

-- | Writes what is owed, given the problems of the runtime closure found
-- already, the manifest, the runtime closure and what its files are, or
-- fails on those problems together with every other it finds.
-- It gives back each obligation only a default of the policy meets, which it
-- writes too.
writeObligations :: [ClosureProblem] -> Manifest -> Path Abs Dir -> Path Abs File -> [StorePath] -> StoreScan -> IO [MetByDefault]
writeObligations foundProblems readManifest sourcesDir outFile closure scan = do
  metadatas <- forM (manifestCargoMetadata readManifest) $ \cargo -> do
    file <- storePathFile (cargoMetadataFile cargo)
    (,) (cargoMetadataKey cargo) <$> readJSONFile "cargo metadata" file
  boots <- mapM (readBoot (manifestPackages readManifest)) (manifestGhcs readManifest)
  cabalUnits <- readCabalUnits readManifest
  databaseUnits <- readDatabaseUnits readManifest
  found <- forM metadatas $ \(key, metadata) -> do
    -- A crate that only build scripts depend on can only be compiled in
    -- through the foreign files a build script compiles, so only one that
    -- holds some, or whose source cannot be looked in, can be.
    ofBuildScripts <- filterM (mayHoldForeignFiles sourcesDir) (buildScriptCrates metadata)
    pure
      ( key,
        Crates
          { cratesCompiled = compiledCrates metadata,
            cratesOfBuildScripts = ofBuildScripts
          }
      )
  -- A Rust package with a crate licensure cannot compare is reported, rather
  -- than any of its crates.
  let (uncompared, crates) = partitionEithers [maybe (Left key) (Right . (,) key) (comparedCrates ofKey) | (key, ofKey) <- found]
  withSubdirs <- withSourceSubdirs (manifestPackages readManifest)
  -- What each Haskell package depends on directly, as its library's package
  -- database says and, for one that is distributed or ours, as Cabal says
  -- any of its components does.
  let directUnits = Map.unionsWith Set.union [cabalUnits, Map.map (Set.fromList . concatMap unitDepends) databaseUnits]
  let bootUnitIds = Set.fromList [unitId unit | boot <- boots, unit <- bootUnits boot]
  let manifest = readManifest {manifestPackages = withBootLibraries boots directUnits (withLinkedUnits bootUnitIds databaseUnits cabalUnits (withCrates crates withSubdirs))}
  let buildScripts =
        Set.fromList
          [ source
          | (_, ofKey) <- crates,
            crate <- filter (any ("custom-build" `elem`) . metadataPackageTargetKinds) (cratesCompiled ofKey) ++ cratesOfBuildScripts ofKey,
            Just source <- [metadataPackageSource crate]
          ]
  inputs <- gatherOweInputs manifest buildScripts (Set.fromList uncompared) sourcesDir closure scan
  ofActs <- forM (Map.toList (manifestActs manifest)) $ \(name, act) -> do
    closureOfAct <- storePathFile (actClosure act) >>= readStorePaths
    generated <- concat <$> mapM (storePathFile >=> readStorePaths) (actGenerated act)
    pure (actView manifest inputs (storeScanLoads scan) name act closureOfAct generated, unneededExtraRoots (manifestPackages manifest) name act closureOfAct)
  case obligationsOutcome (foundProblems ++ concatMap snd ofActs) (obligationsOf (map fst ofActs)) of
    Left failure -> throwIO failure
    Right obligations -> do
      let defaults = defaultsOf (manifestPolicy manifest) obligations
      LB.writeFile (fromAbsFile outFile) (encodeJSONViaCodec (Written obligations defaults))
      pure defaults

-- | Writes the store paths it is told NixOS made, and then what NixOS made of
-- its modules among the derivations given, and what they are made of.
runGenerated :: GeneratedSettings -> IO ()
runGenerated settings = do
  made <- readStorePaths (generatedSettingsMadeFile settings)
  roots <- readStorePaths (generatedSettingsDerivationsFile settings)
  derivations <- derivationsWalkedFrom roots
  SB.writeFile (fromAbsFile (generatedSettingsOutFile settings)) (TE.encodeUtf8 (Text.pack (unlines (map (Text.unpack . unStorePath) (made ++ generatedOutputs derivations roots)))))

-- | The derivations given, with the derivations each is built with, and so on
-- into the inputs of those that are made of modules.
-- It remembers what it has read and walked only so as not to read or walk it
-- again, which no test can tell apart from doing so, so mutation is off for
-- it; which of what it reads NixOS made is generatedOutputs.
{-# ANN derivationsWalkedFrom ("DisableMutations" :: String) #-}
derivationsWalkedFrom :: [StorePath] -> IO (Map StorePath Derivation)
derivationsWalkedFrom roots = do
  let readDerivation :: StorePath -> IO Derivation
      readDerivation path = do
        text <- TE.decodeUtf8Lenient <$> SB.readFile (Text.unpack (unStorePath path))
        maybe (throwIO (LicensureFailureNotADerivation path)) pure (parseTerm text >>= derivationFrom)
  -- Read each derivation given together with the derivations it is built
  -- with, because telling whether it is made of modules needs those.
  -- Walk on into the inputs only of those that are made of modules.
  let readAll :: Set StorePath -> Map StorePath Derivation -> [StorePath] -> IO (Map StorePath Derivation)
      readAll walked found = \case
        [] -> pure found
        path : rest
          | Set.member path walked -> readAll walked found rest
          | otherwise -> do
              derivation <- maybe (readDerivation path) pure (Map.lookup path found)
              inputs <- forM (filter (`Map.notMember` found) (derivationInputs derivation)) $ \input -> (,) input <$> readDerivation input
              let withInputs = Map.insert path derivation (Map.union found (Map.fromList inputs))
              readAll (Set.insert path walked) withInputs (if isGenerated withInputs derivation then derivationInputs derivation ++ rest else rest)
  readAll Set.empty Map.empty roots

-- | Writes the notice of a part whose source holds none, of the SPDX text of
-- its license with its copyright.
runNotice :: NoticeSettings -> IO ()
runNotice settings = do
  let license = noticeSettingsLicense settings
  let readSpdx :: Path Abs Dir -> String -> IO (Maybe Text)
      readSpdx dir extension = case parseRelFile (concat [Text.unpack license, extension]) of
        Nothing -> pure Nothing
        Just file -> fmap TE.decodeUtf8Lenient <$> readFileIfExists (dir </> file)
  template <- readSpdx (noticeSettingsTemplateDir settings) ".template.txt"
  text <- readSpdx (noticeSettingsTextDir settings) ".txt"
  copyright <- TE.decodeUtf8Lenient <$> SB.readFile (fromAbsFile (noticeSettingsCopyrightFile settings))
  case (template, text) of
    (Just spdxTemplate, Just spdxText) -> case noticeOfLicense license spdxTemplate spdxText copyright of
      Left problem -> throwIO (LicensureFailureNotice license problem)
      Right notice -> SB.writeFile (fromAbsFile (noticeSettingsOutFile settings)) (TE.encodeUtf8 notice)
    _ -> throwIO (LicensureFailureNoSpdxLicense license)

runFulfil :: FulfilSettings -> IO ()
runFulfil settings = do
  obligations <- readJSONFile "obligations" (fulfilSettingsObligationsFile settings)
  fulfilments <- readJSONFile "fulfilments" (fulfilSettingsFulfilmentsFile settings)
  inputs <- gatherFulfilInputs obligations fulfilments (fulfilSettingsSourcesDir settings)
  case fulfil obligations fulfilments inputs of
    Left problems -> throwIO (LicensureFailureFulfil problems)
    Right licenses -> LB.writeFile (fromAbsFile (fulfilSettingsOutFile settings)) (encodeJSONViaCodec licenses)

readJSONFile :: (HasCodec a) => String -> Path Abs File -> IO a
readJSONFile what file = do
  contents <- LB.readFile (fromAbsFile file)
  case eitherDecodeJSONViaCodec contents of
    Left err -> throwIO (LicensureFailureUnparseable what file err)
    Right value -> pure value

storePathDir :: StorePath -> IO (Path Abs Dir)
storePathDir path = case parseAbsDir (Text.unpack (unStorePath path)) of
  Nothing -> throwIO (LicensureFailureNotADirectory path)
  Just dir -> pure dir

storePathFile :: StorePath -> IO (Path Abs File)
storePathFile path = case parseAbsFile (Text.unpack (unStorePath path)) of
  Nothing -> throwIO (LicensureFailureNotAFile path)
  Just file -> pure file

readStorePaths :: Path Abs File -> IO [StorePath]
readStorePaths file = map StorePath . Text.lines <$> readUtf8File file

-- | The text of a file that licensure's Nix code wrote, which is UTF-8
-- whatever the locale.
readUtf8File :: Path Abs File -> IO Text
readUtf8File file = do
  contents <- SB.readFile (fromAbsFile file)
  case TE.decodeUtf8' contents of
    Left _ -> throwIO (LicensureFailureNotUtf8 file)
    Right text -> pure text

-- | What licensure knows of the boot libraries of a GHC: from its package
-- database, the sources and records of changes its build lays out, and the
-- outputs of what it hands on to what it builds.
readBoot :: [Package] -> Ghc -> IO Boot
readBoot packages ghc = do
  boot <- storePathDir (ghcBoot ghc)
  units <- readUnits (boot </> [reldir|package.conf.d|])
  let sourcesDir = boot </> [reldir|sources|]
  (sources, _) <- listDirIfThere sourcesDir
  let changesDir = boot </> [reldir|changes|]
  (changes, _) <- listDirIfThere changesDir
  let byKey = Map.fromList [(packageKey package, package) | package <- packages]
  libraries <- forM (ghcHandsOn ghc) $ \key -> do
    names <- forM (maybe [] packageOutputs (Map.lookup key byKey)) $ \output -> do
      dir <- storePathDir (outputPath output)
      let libDir = dir </> [reldir|lib|]
      mapMaybe (linkerName . Text.pack . toFilePath . filename) . snd <$> listDirIfThere libDir
    pure [(name, key) | name <- concat names]
  pure
    Boot
      { bootGhc = ghcKey ghc,
        bootSources = ghcSources ghc,
        bootUnits = units,
        bootSourceOf = byDirName sources,
        bootChanges = byDirName changes,
        bootLibraryPackages = Map.fromList (concat libraries),
        bootDefinedBy = ghcDefinedBy ghc
      }

-- | Directories by their names, as store paths.
byDirName :: [Path Abs Dir] -> Map PartName StorePath
byDirName dirs = Map.fromList [(PartName (Text.dropWhileEnd (== '/') (Text.pack (toFilePath (dirname dir)))), StorePath (Text.dropWhileEnd (== '/') (Text.pack (fromAbsDir dir)))) | dir <- dirs]

-- | The units of a package database.
readUnits :: Path Abs Dir -> IO [Unit]
readUnits dir = do
  (_, files) <- listDirIfThere dir
  forM [file | file <- files, fileExtension file == Just ".conf"] $ \file -> do
    contents <- SB.readFile (fromAbsFile file)
    case parseUnit contents of
      Left err -> throwIO (LicensureFailureUnreadableUnit file err)
      Right unit -> pure unit

-- | The units that the components of each Haskell package that is
-- distributed or ours depend on, as Cabal says, but its own.
readCabalUnits :: Manifest -> IO (Map PackageKey (Set UnitId))
readCabalUnits manifest =
  fmap Map.fromList $ forM (manifestHaskellUnits manifest) $ \units -> do
    file <- storePathFile (haskellUnitsFile units)
    ids <- map UnitId . Text.lines <$> readUtf8File file
    pure (haskellUnitsKey units, Set.fromList ids)

-- | The units of the package databases of each Haskell package, which only
-- one with a library has.
readDatabaseUnits :: Manifest -> IO (Map PackageKey [Unit])
readDatabaseUnits manifest =
  fmap Map.fromList $ forM [package | package <- manifestPackages manifest, packageKind package == PackageKindHaskell] $ \package -> do
    units <- fmap concat $ forM (packageOutputs package) $ \output -> do
      dir <- storePathDir (outputPath output)
      let ghcDir = dir </> [reldir|lib|]
      (ghcDirs, _) <- listDirIfThere ghcDir
      concat <$> mapM (\versionDir -> readUnits (versionDir </> [reldir|lib/package.conf.d|])) ghcDirs
    pure (packageKey package, units)

-- | What a scan of the store found the files of the runtime closure to be.
data StoreScan = StoreScan
  { storeScanLoads :: !(Map StorePath (Set StorePath)),
    storeScanShared :: !(Set StorePath),
    storeScanStatic :: !(Set StorePath),
    storeScanObject :: !(Set StorePath),
    storeScanScripts :: !(Set StorePath)
  }

-- | What the first stage reads from unpacked sources: what each Haskell or
-- boot package compiles besides Haskell, as the directory of its source that
-- its build builds says, the foreign files of each crate whose files a build
-- script can compile in, the names of the files at the root of every source,
-- and which files each record of changes lists, with the Rust packages
-- given whose crates licensure could not compare.
gatherOweInputs :: Manifest -> Set StorePath -> Set PackageKey -> Path Abs Dir -> [StorePath] -> StoreScan -> IO OweInputs
gatherOweInputs manifest buildScripts cratesUncompared sourcesDir closure scan = do
  let sourcesOf :: PackageKind -> Set StorePath
      sourcesOf kind = Set.fromList [source | package <- manifestPackages manifest, packageKind package == kind, Just source <- [packageSource package]]
  let inClosure = Set.fromList closure
  -- The programs of a package are shipped where it is distributed or in the
  -- runtime closure, and only its libraries can be compiled in otherwise.
  let shipsPrograms :: Package -> Bool
      shipsPrograms package = packageDistributed package == DistributionGiven || any ((`Set.member` inClosure) . outputPath) (packageOutputs package)
  let programSources = Set.fromList [built | package <- manifestPackages manifest, shipsPrograms package, Just built <- [packageBuiltSource package]]
  let componentsOf :: StorePath -> Components
      componentsOf built =
        if Set.member built programSources
          then ComponentsLibrariesAndExecutables
          else ComponentsLibraries
  -- Packages built from the same source can build different directories of
  -- it, each with a cabal file of its own.
  let haskellBuilt =
        Map.fromList
          [ (built, (source, packageSourceSubdir package))
          | package <- manifestPackages manifest,
            packageKind package `elem` [PackageKindHaskell, PackageKindBoot],
            Just source <- [packageSource package],
            Just built <- [packageBuiltSource package]
          ]
  haskellSources <- fmap catMaybes $ forM (Map.toList haskellBuilt) $ \(built, (source, subdir)) -> do
    mSourceRoot <- sourceRoot sourcesDir source
    let mRoot = do
          root <- mSourceRoot
          case subdir of
            Nothing -> Just root
            Just dir -> (root </>) <$> parseRelDir (Text.unpack dir)
    forM mRoot $ \root -> (,) built <$> readForeignSource (componentsOf built) root
  crateSources <- fmap catMaybes $ forM (Set.toList (Set.union (sourcesOf PackageKindCrate) (sourcesOf PackageKindBuildCrate))) $ \source -> do
    mRoot <- sourceRoot sourcesDir source
    forM mRoot $ \root ->
      (,) source
        <$> if Set.member source buildScripts
          then ForeignSourceFiles <$> allForeignFiles root
          else pure (ForeignSourceFiles [])
  let allSources = Set.fromList [source | package <- manifestPackages manifest, Just source <- [packageSource package]]
  rootFiles <- fmap catMaybes $ forM (Set.toList allSources) $ \source -> do
    mRoot <- sourceRoot sourcesDir source
    forM mRoot $ \root -> do
      (_, files) <- listDir root
      pure (source, List.sort (map (Text.pack . toFilePath . filename) files))
  changed <- fmap catMaybes $ forM (Set.toList (Set.fromList (concatMap packageChanges (manifestPackages manifest)))) $ \record -> do
    changes <- readChangesRecord record
    pure (if null (changesRecordFiles changes) then Nothing else Just (record, map changedFilePath (changesRecordFiles changes)))
  pure
    OweInputs
      { oweInputsClosure = closure,
        -- Each act's view fills this in from what it traces.
        oweInputsLinked = Set.empty,
        oweInputsShared = storeScanShared scan,
        oweInputsStatic = storeScanStatic scan,
        oweInputsObject = storeScanObject scan,
        oweInputsScripts = storeScanScripts scan,
        oweInputsForeignSources = Map.fromList (haskellSources ++ crateSources),
        oweInputsRootFiles = Map.fromList rootFiles,
        oweInputsChanged = Map.fromList changed,
        oweInputsCratesUncompared = cratesUncompared
      }

-- | The packages, each with the directory inside its source that its build
-- builds, where the records of how its source is changed name one.
withSourceSubdirs :: [Package] -> IO [Package]
withSourceSubdirs packages =
  forM packages $ \package -> do
    records <- mapM readChangesRecord (packageChanges package)
    pure package {packageSourceSubdir = listToMaybe (mapMaybe changesRecordSourceSubdir records)}

-- | What a record of how stdenv changes the source of a package says.
readChangesRecord :: StorePath -> IO ChangesRecord
readChangesRecord record = do
  dir <- storePathDir record
  readJSONFile "record of changes" (dir </> [relfile|changes.json|])

-- | A record of how stdenv changes the source of a package, with the diff of
-- each file it lists.
readRecordedChanges :: StorePath -> IO RecordedChanges
readRecordedChanges record = do
  dir <- storePathDir record
  changes <- readChangesRecord record
  diffs <- forM (zipWith const [0 :: Int ..] (changesRecordFiles changes)) $ \index ->
    SB.readFile (fromAbsDir (dir </> [reldir|diffs|]) ++ show @Int index)
  pure
    RecordedChanges
      { recordedChangesRecord = changes,
        recordedChangesDiffs = diffs
      }

-- | Whether a crate's source holds a file of a kind that is compiled or
-- included, taking one whose source cannot be looked in to hold some, so that
-- what licensure cannot see is asked about rather than left out.
mayHoldForeignFiles :: Path Abs Dir -> MetadataPackage -> IO Bool
mayHoldForeignFiles sourcesDir crate = case metadataPackageSource crate of
  Nothing -> pure True
  Just source -> sourceRoot sourcesDir source >>= maybe (pure True) (fmap (not . null) . allForeignFiles)

-- | Every file under a root of a kind that is compiled or included.
allForeignFiles :: Path Abs Dir -> IO [SourcePath]
allForeignFiles root = do
  (_, files) <- listDirRecur root
  pure (Set.toAscList (Set.fromList [SourcePath (Text.pack (fromRelFile relFile)) | file <- files, isForeign file, Just relFile <- [stripProperPrefix root file]]))

-- | The foreign files of the Haskell package whose source is at the given
-- root, from its one cabal file: what it compiles, every file of a kind C
-- includes next to those or under its include directories, the headers it
-- names, and what those include by a quoted path.
-- Files next to a source count because a source includes the headers beside
-- it without any include directory.
readForeignSource :: Components -> Path Abs Dir -> IO ForeignSource
readForeignSource components root = do
  (_, rootFiles) <- listDir root
  case sortOn filename [file | file <- rootFiles, fileExtension file == Just ".cabal"] of
    [] -> pure ForeignSourceNoCabalFile
    [cabalFile] -> do
      contents <- SB.readFile (fromAbsFile cabalFile)
      case cabalForeign components contents of
        Nothing -> pure ForeignSourceUnparseableCabalFile
        Just foreignCode -> ForeignSourceFiles <$> foreignFiles root foreignCode
    several -> pure (ForeignSourceSeveralCabalFiles [Text.pack (toFilePath (filename file)) | file <- several])

-- | How deep into a directory its foreign files are looked for: everything
-- under it, as for an include directory, or only what is beside a source in
-- it.
data Depth = DepthUnder | DepthBeside

foreignFiles :: Path Abs Dir -> CabalForeign -> IO [SourcePath]
foreignFiles root foreignCode = do
  let filesIn :: Depth -> Path Rel Dir -> IO [Path Rel File]
      filesIn depth dir = do
        let absDir = root </> dir
        listed <- whereThere $ case depth of
          DepthUnder -> listDirRecur absDir
          DepthBeside -> listDir absDir
        pure [relFile | Just (_, files) <- [listed], file <- files, isForeign file, Just relFile <- [stripProperPrefix root file]]
  let sources = cabalForeignSources foreignCode
  beside <- concat <$> mapM (filesIn DepthBeside . parent) sources
  underIncludeDirs <- concat <$> mapM (filesIn DepthUnder) (cabalForeignIncludeDirs foreignCode)
  let kept = map (\file -> (file, WhenMissingKept)) (concat [sources, beside, underIncludeDirs])
  let headers = map (\file -> (file, WhenMissingLeftOut)) (cabalForeignHeaders foreignCode)
  found <- includedClosure root (kept ++ headers)
  pure (map (SourcePath . Text.pack . fromRelFile) (Set.toAscList found))

-- | What becomes of a foreign file that is not there.
-- One the cabal file says is compiled is kept, so that extracting it later
-- reports it missing.
-- A header the cabal file names, or a file another includes, is left out,
-- because a compiler can find it in an include directory instead.
data WhenMissing = WhenMissingKept | WhenMissingLeftOut

-- | The given files of a source and every file they include, transitively,
-- by a quoted path relative to the including file, which is where a C
-- compiler looks first.
-- Any kind of file is followed.
-- Whether a file is there is known by reading it, so that nothing can remove
-- it between a check and the read.
includedClosure :: Path Abs Dir -> [(Path Rel File, WhenMissing)] -> IO (Set (Path Rel File))
includedClosure root =
  let go :: Set (Path Rel File) -> [(Path Rel File, WhenMissing)] -> IO (Set (Path Rel File))
      go seen = \case
        [] -> pure seen
        (file, whenMissing) : rest
          | Set.member file seen -> go seen rest
          | otherwise ->
              readFileIfExists (root </> file) >>= \case
                Just contents -> do
                  let included = mapMaybe (resolveInclude (parent file)) (quotedIncludes contents)
                  go (Set.insert file seen) (map (\include -> (include, WhenMissingLeftOut)) included ++ rest)
                Nothing -> case whenMissing of
                  WhenMissingKept -> go (Set.insert file seen) rest
                  WhenMissingLeftOut -> go seen rest
   in go Set.empty

-- | Whether a file is of a kind that foreign code is compiled from or
-- includes: C and C++ with their headers and the templates those include,
-- Objective-C, CUDA, Fortran, assembly, Cmm, and what C includes besides.
isForeign :: Path Abs File -> Bool
isForeign file =
  maybe
    False
    ( `elem`
        concat
          [ [".c", ".h", ".cc", ".cpp", ".cxx", ".C", ".c++", ".hh", ".hpp", ".hxx", ".h++"],
            [".inl", ".ipp", ".tcc", ".tpp"],
            [".m", ".mm"],
            [".cu", ".cuh"],
            [".f", ".F", ".for", ".f90", ".F90", ".f95", ".f03", ".f08"],
            [".S", ".s", ".sx", ".asm"],
            [".cmm", ".inc", ".def"]
          ]
    )
    (fileExtension file)

-- | What the second stage reads from the disk for the fulfilments in effect:
-- the license files at the root of every part's source and the files there
-- that those fulfilments name or exclude, the files below the root that they
-- name, the standard texts and notices given outright that they name, and
-- the records of changes the parts list.
gatherFulfilInputs :: Obligations -> Fulfilments -> Path Abs Dir -> IO FulfilInputs
gatherFulfilInputs obligations fulfilments sourcesDir = do
  -- A part whose acts say differently how what it owes is met is refused
  -- before anything read for it is looked at.
  let fulfilmentOf :: OwedPart -> Fulfilment
      fulfilmentOf part = case fulfilmentFor fulfilments part of
        Left _ -> emptyFulfilment
        Right (fulfilment, _) -> fulfilment
  let inEffect = map fulfilmentOf (unObligations obligations)
  let namedFilesOf :: OwedPart -> [Path Rel File]
      namedFilesOf part =
        let fulfilment = fulfilmentOf part
         in concat
              [ [file | Just files <- [fulfilmentLicenseFiles fulfilment], path <- map unSourcePath files, isBelowRoot path, Just file <- [parseRelFile (Text.unpack path)]],
                concat
                  [ vendoredFulfilmentLicenseFiles vendored ++ vendoredFulfilmentNoticeFiles vendored
                  | vendored <- Map.elems (fulfilmentVendored fulfilment)
                  ]
              ]
  -- The files that a fulfilment names, of any name, of which those at the
  -- root are read here; a path below the root is the name of no file there.
  let rootNamesOf :: OwedPart -> Set Text
      rootNamesOf part =
        let fulfilment = fulfilmentOf part
         in Set.fromList (map unSourcePath (concat (maybeToList (fulfilmentLicenseFiles fulfilment)) ++ fulfilmentExcludedLicenseFiles fulfilment))
  let sourcesByPath = Map.fromListWith (<>) [(source, (namedFilesOf part, rootNamesOf part)) | part <- unObligations obligations, Just source <- [owedPartSource part]]
  sources <- fmap catMaybes $ forM (Map.toList sourcesByPath) $ \(source, (fulfilmentFiles, rootNames)) -> do
    mRoot <- sourceRoot sourcesDir source
    forM mRoot $ \root -> do
      -- Only these are read, because a root file can be large, such as a
      -- package that tar cannot unpack, which is kept whole.
      rootFiles <- readRootFiles (\name -> isLicenseFile name || Set.member name rootNames) root
      namedContents <- forM fulfilmentFiles $ \file -> fmap ((,) file) <$> readFileIfExists (root </> file)
      pure
        ( source,
          SourceFiles
            { sourceFilesAtRoot = rootFiles,
              sourceFilesNamed = Map.fromList (catMaybes namedContents)
            }
        )
  let spdxLicenses = Set.fromList [license | fulfilment <- inEffect, vendored <- Map.elems (fulfilmentVendored fulfilment), license <- vendoredFulfilmentSpdxTexts vendored]
  spdxTexts <- forM (Set.toList spdxLicenses) $ \license ->
    case parseRelFile (concat [Text.unpack (renderLicenseName license), ".txt"]) of
      Nothing -> pure Nothing
      Just file -> fmap ((,) license) <$> readFileIfExists (fulfilmentsSpdxDir fulfilments </> file)
  let givenFiles =
        [file | fulfilment <- inEffect, Just file <- [fulfilmentText fulfilment]]
          ++ [file | fulfilment <- inEffect, vendored <- Map.elems (fulfilmentVendored fulfilment), file <- vendoredFulfilmentTexts vendored]
  texts <- forM givenFiles $ \file ->
    case parseAbsFile (Text.unpack (unStorePath file)) of
      Nothing -> pure Nothing
      Just path -> fmap ((,) file) <$> readFileIfExists path
  changes <- forM (Set.toList (Set.fromList (concatMap owedPartChanges (unObligations obligations)))) $ \record -> (,) record <$> readRecordedChanges record
  let everyFulfilment = concatMap Map.elems (fulfilmentsParts fulfilments : fulfilmentsKnown fulfilments : Map.elems (fulfilmentsActs fulfilments))
  let givenSources = [source | fulfilment <- everyFulfilment, Just given <- [fulfilmentSources fulfilment], source <- concat (sourcesFulfilmentPaths given)]
  let fetchers =
        Fetchers
          { fetchersMirrors = fulfilmentsMirrors fulfilments,
            fetchersPatchNormalisation = fulfilmentsPatchNormalisation fulfilments
          }
  origins <- originsWithin fetchers (concatMap owedPartSources (unObligations obligations) ++ givenSources)
  pure
    FulfilInputs
      { fulfilInputsSources = Map.fromList sources,
        fulfilInputsSpdxTexts = Map.fromList (catMaybes spdxTexts),
        fulfilInputsTexts = Map.fromList (catMaybes texts),
        fulfilInputsChanges = Map.fromList changes,
        fulfilInputsOrigins = origins
      }

-- | Where each of the sources given that is the output of a derivation, or a
-- directory of one, and that nothing else says where to fetch from, can be
-- fetched from, given how nixpkgs fetches, by what the .drv file of that
-- derivation says, by the store path of the source.
originsWithin :: Fetchers -> [StoreSource] -> IO (Map StorePath SourceOrigin)
originsWithin fetchers sources = do
  let withins = Map.fromList [(storeSourcePath source, within) | source <- sources, isNothing (storeSourceOrigin source), Just within <- [storeSourceWithin source]]
  terms <- forM (Set.toList (Set.fromList (map withinDerivation (Map.elems withins)))) $ \path -> do
    text <- TE.decodeUtf8Lenient <$> SB.readFile (Text.unpack (unStorePath path))
    maybe (throwIO (LicensureFailureNotADerivation path)) (pure . (,) path) (parseTerm text)
  let termsByPath = Map.fromList terms
  pure (Map.mapMaybeWithKey (\source within -> Map.lookup (withinDerivation within) termsByPath >>= originWithin fetchers source within) withins)

-- | Where a source was unpacked, if it was: what the entry named for its store
-- path leads to, or, for a source unpacked from an archive, the one directory
-- in it, which is what a source tarball holds; or else the source itself, if
-- it is a directory.
-- A source that is a directory is copied as it is, so the one directory it
-- holds is a directory of the source, not its root.
-- [check:tag SourcesLayout] nix/obligations.nix and nix/fulfil.nix lay out
-- the directory of sources this reads, each as a link to a store path of its
-- own, named as sourceEntryName names it, so what reads it must follow links
-- and write nothing there.
sourceRoot :: Path Abs Dir -> StorePath -> IO (Maybe (Path Abs Dir))
sourceRoot sourcesDir source = do
  storeDirectory <- case parseAbsDir (Text.unpack (unStorePath source)) of
    Nothing -> pure Nothing
    Just dir -> do
      -- [allow:HsFileExistenceToctou] A source in the store is a directory or
      -- a file such as a tarball, which nothing removes.
      isDirectory <- doesDirExist dir
      pure (if isDirectory then Just dir else Nothing)
  case parseRelDir (Text.unpack (sourceEntryName source)) of
    Nothing -> pure Nothing
    Just name -> do
      let dir = sourcesDir </> name
      listed <- whereThere (listDir dir)
      case (listed, storeDirectory) of
        (Just ([only], []), Nothing) -> pure (Just only)
        (Just _, _) -> pure (Just dir)
        -- A source that is a directory of the store, such as a vendored
        -- crate, needs no unpacking, so it is read where it is.
        (Nothing, _) -> pure storeDirectory

-- | The name of the entry of a source in the directory of sources: its path
-- from the store directory, or the whole path of one elsewhere, with each
-- slash escaped, and each percent sign to keep that unambiguous.
-- A source can be a directory inside a store path, as many are, so two of
-- them can share their last component and must not share their entry.
-- [check:ref SourcesLayout] nix/derivations.nix names each entry the same.
sourceEntryName :: StorePath -> Text
sourceEntryName source =
  let path = unStorePath source
   in Text.concatMap
        ( \case
            '%' -> "%25"
            '/' -> "%2F"
            c -> Text.singleton c
        )
        (fromMaybe path (Text.stripPrefix "/nix/store/" path))

-- | The files at the root of a source whose names are wanted, with their
-- contents, by name.
-- A link to nothing, such as one that leads out of the source, is left out.
readRootFiles :: (Text -> Bool) -> Path Abs Dir -> IO (Map Text SB.ByteString)
readRootFiles wanted root = do
  (_, files) <- listDir root
  fmap (Map.fromList . catMaybes) $
    forM [file | file <- files, wanted (Text.pack (toFilePath (filename file)))] $ \file ->
      fmap ((,) (Text.pack (toFilePath (filename file)))) <$> readFileIfExists file

readFileIfExists :: Path Abs File -> IO (Maybe SB.ByteString)
readFileIfExists file = whereThere (SB.readFile (fromAbsFile file))

-- | What a directory holds, or nothing where there is no directory.
listDirIfThere :: Path Abs Dir -> IO ([Path Abs Dir], [Path Abs File])
listDirIfThere dir = fromMaybe ([], []) <$> whereThere (listDir dir)

-- | What an action on a path gives, or nothing where nothing of the type it
-- expects is there: nothing at all, or a file where it expects a directory,
-- or the other way around.
whereThere :: IO a -> IO (Maybe a)
whereThere action = do
  result <- try action
  case result of
    Right found -> pure (Just found)
    Left err
      | isDoesNotExistError err || ioeGetErrorType err == InappropriateType -> pure Nothing
      | otherwise -> ioError err
