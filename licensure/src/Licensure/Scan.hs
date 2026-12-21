{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | What the files of the runtime closure are: which hold object code, scripts
-- or shared libraries, and what the dynamic loader loads into the programs
-- and libraries of what is distributed and of what is ours.
-- It also finds which package outputs hold static archives.
-- licensure-store scans each package output beforehand, and the first stage
-- scans only the rest of the runtime closure itself.
module Licensure.Scan
  ( ScanInputs (..),
    ClosureScan (..),
    scanStore,
    unscannedStorePaths,
    isObjectCode,
    isSharedLibrary,
    storePathOf,
    storeOf,
  )
where

import Control.Monad (filterM)
import Data.List (stripPrefix)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Licensure.Loader
import Licensure.Store.Scan
import Licensure.Store.StorePath
import Path

data ScanInputs = ScanInputs
  { scanInputsClosure :: ![StorePath],
    -- | The store paths of what is distributed and of what is ours, for whose
    -- programs and libraries everything the dynamic loader loads must be
    -- found.
    scanInputsTraced :: !(Set StorePath),
    -- | The scans of what store paths hold made beforehand, of every output
    -- of every package found that can be a part, by store path; only those
    -- of the runtime closure are needed.
    scanInputsScans :: !(Map StorePath StorePathScan),
    -- | Whether each of those outputs holds a static archive, as scanned
    -- beforehand, by store path.
    scanInputsStaticArchives :: !(Map StorePath StaticArchive),
    -- | Every output of every package found, to look in for static archives.
    scanInputsPackageOutputs :: ![StorePath],
    -- | The libraries the system it runs on provides, by soname.
    scanInputsSystemLibraries :: !(Set Text)
  }

data ClosureScan = ClosureScan
  { -- | What the dynamic loader loads into each store path traced, as store
    -- paths.
    closureScanLoads :: !(Map StorePath (Set StorePath)),
    -- | The store paths of the runtime closure that hold a shared library.
    closureScanShared :: !(Set StorePath),
    -- | The outputs of the packages found that hold a static archive.
    closureScanStatic :: !(Set StorePath),
    -- | The store paths of the runtime closure that hold object code or
    -- bytecode.
    closureScanObject :: !(Set StorePath),
    -- | The store paths of the runtime closure that hold scripts.
    closureScanScripts :: !(Set StorePath),
    -- | The system libraries that something distributed or ours needs.
    closureScanUsedSystemLibraries :: !(Set Text),
    closureScanProblems :: ![LoadProblem]
  }

-- It reads what readelf says of every program and shared library, which only
-- the checks of nix/e2e have, and which they cover; what it hands on is
-- checked in Licensure.Loader, which store paths it scans itself in
-- unscannedStorePaths, and which files are which kind in scanFiles.
{-# ANN scanStore ("DisableMutations" :: String) #-}
scanStore :: ScanInputs -> IO ClosureScan
scanStore inputs = do
  let scans = scanInputsScans inputs
  let closure = scanInputsClosure inputs
  let scanned = Map.restrictKeys scans (Set.fromList closure)
  let scannedKinds = Map.fromList [(scannedFileFile file, scannedFileKind file) | scan <- Map.elems scanned, file <- storePathScanFiles scan]
  (ownFiles, ownObjects) <- scanFiles scannedKinds (unscannedStorePaths scans closure)
  let filesOf :: Map StorePath [ScannedFile]
      filesOf = Map.union (Map.map storePathScanFiles scanned) (Map.fromList ownFiles)
  let reached :: [(StorePath, ScannedFile)]
      reached = [(storePath, file) | storePath <- closure, file <- Map.findWithDefault [] storePath filesOf]
  let objects = Map.unions (ownObjects : map storePathScanObjects (Map.elems scanned))
  let holdsStatic :: StorePath -> IO Bool
      holdsStatic output = maybe (holdsStaticArchive output) (pure . holdsAnArchive) (Map.lookup output (scanInputsStaticArchives inputs))
  staticPaths <- filterM holdsStatic (scanInputsPackageOutputs inputs)
  let holding :: (ScannedFile -> Bool) -> Set StorePath
      holding predicate = Set.fromList [storePath | (storePath, file) <- reached, predicate file]
  let loaderInputs =
        LoaderInputs
          { loaderInputsFiles = Map.fromList [(scannedFilePath file, scannedFileFile file) | (_, file) <- reached],
            loaderInputsObjects = objects,
            loaderInputsSystemLibraries = scanInputsSystemLibraries inputs
          }
  let rootsOf :: StorePath -> [Path Abs File]
      rootsOf storePath = Set.toList (Set.fromList [scannedFileFile file | (from, file) <- reached, from == storePath, scannedFileKind file == KindLoadableElf])
  let traced = [(storePath, traceLoads loaderInputs (rootsOf storePath)) | storePath <- closure, Set.member storePath (scanInputsTraced inputs)]
  -- The stores come from the runtime closure rather than being assumed, so a
  -- store in a non-default location works too.
  let stores :: Set Text
      stores = Set.fromList (map storeOf closure)
  let storePathsOf :: Loaded -> Set StorePath
      storePathsOf = Set.fromList . mapMaybe (storePathOf stores) . Set.toList . loadedFiles
  pure
    ClosureScan
      { closureScanLoads = Map.fromList [(storePath, storePathsOf loaded) | (storePath, loaded) <- traced],
        closureScanShared = holding (isSharedLibrary . scannedFilePath),
        closureScanStatic = Set.fromList staticPaths,
        closureScanObject = holding (isObjectCode . scannedFileKind),
        closureScanScripts = holding ((== KindScript) . scannedFileKind),
        closureScanUsedSystemLibraries = Set.unions (map (loadedSystemLibraries . snd) traced),
        closureScanProblems = concatMap (loadedProblems . snd) traced
      }

-- | The store paths of a runtime closure that no scan made beforehand covers,
-- which the first stage scans itself.
unscannedStorePaths :: Map StorePath a -> [StorePath] -> [StorePath]
unscannedStorePaths scans = filter (`Map.notMember` scans)

-- | The store path a file is in, given the directories of the stores, each
-- ending in a slash.
storePathOf :: Set Text -> Path Abs File -> Maybe StorePath
storePathOf stores file =
  listToMaybe
    [ StorePath (Text.pack (concat [store, takeWhile (/= '/') rest]))
    | store <- map Text.unpack (Set.toList stores),
      Just rest <- [stripPrefix store (toFilePath file)]
    ]

-- | The directory of the store a store path is in, ending in a slash.
storeOf :: StorePath -> Text
storeOf = Text.dropWhileEnd (/= '/') . unStorePath

isSharedLibrary :: Path Abs File -> Bool
isSharedLibrary path =
  let name = Text.pack (toFilePath (filename path))
   in ".so" `Text.isSuffixOf` name || ".so." `Text.isInfixOf` name

-- | Whether a kind of file is object code: machine code or bytecode, which a
-- compiler made.
isObjectCode :: Kind -> Bool
isObjectCode = \case
  KindLoadableElf -> True
  KindOtherElf -> True
  KindStaticArchive -> True
  KindBytecode -> True
  KindScript -> False
  KindOther -> False
