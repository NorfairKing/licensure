{-# LANGUAGE OverloadedStrings #-}

-- | What the files of the runtime closure are: which hold object code, scripts
-- or shared libraries, and what the dynamic loader loads into the programs
-- and libraries of what is distributed and of what is ours.
-- It also finds which package outputs hold static archives.
module Licensure.Scan
  ( ScanInputs (..),
    ClosureScan (..),
    scanStore,
    Kind (..),
    kindOf,
    FileMode (..),
    isSharedLibrary,
    storePathOf,
    storeOf,
    elfObjectFrom,
    filesOfStorePath,
  )
where

import Control.Monad (filterM, forM)
import qualified Data.ByteString as SB
import qualified Data.ByteString.Lazy as LB
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TE
import Licensure.Loader
import Licensure.Manifest (StorePath (..))
import Path
import Path.IO (canonicalizePath, doesDirExist, executable, forgivingAbsence, getPermissions, listDir)
import System.Exit (ExitCode (..))
import System.IO (IOMode (ReadMode), withBinaryFile)
import System.Process.Typed (proc, readProcess)

data ScanInputs = ScanInputs
  { scanInputsClosure :: ![StorePath],
    -- | The store paths of what is distributed and of what is ours, for whose
    -- programs and libraries everything the dynamic loader loads must be
    -- found.
    scanInputsTraced :: !(Set StorePath),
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

-- | A file of the runtime closure, as reached from its store path, and the
-- file it is.
data Reached = Reached
  { reachedStorePath :: !StorePath,
    reachedPath :: !(Path Abs File),
    reachedFile :: !(Path Abs File)
  }

data Kind
  = -- | A program or shared library, which the dynamic loader can load.
    KindLoadableElf
  | KindOtherElf
  | KindBytecode
  | KindScript
  | KindOther
  deriving (Show, Eq)

-- | Whether a file's mode lets it be run, which a script needs to be one.
data FileMode = FileModeExecutable | FileModeNotExecutable

-- It reads the store, which only the checks of nix/e2e have, and which
-- they cover; what it hands on is checked in Licensure.Loader.
{-# ANN scanStore ("DisableMutations" :: String) #-}
scanStore :: ScanInputs -> IO ClosureScan
scanStore inputs = do
  found <- fmap concat $ forM (scanInputsClosure inputs) $ \storePath ->
    map (\(path, file) -> Reached storePath path file) <$> filesOfStorePath storePath
  kinds <- fmap (Map.mapMaybe id . Map.fromList) $ forM (Set.toList (Set.fromList (map reachedFile found))) $ \file ->
    (,) file <$> forgivingAbsence (readKind file)
  -- A link to nothing is not a file of the runtime closure.
  let reached = [it | it <- found, Map.member (reachedFile it) kinds]
  let kindAt :: Path Abs File -> Kind
      kindAt file = Map.findWithDefault KindOther file kinds
  objects <- fmap Map.fromList $ forM [file | (file, KindLoadableElf) <- Map.toList kinds] $ \file ->
    (,) file <$> readElfObject file
  staticPaths <- filterM holdsStaticArchive (scanInputsPackageOutputs inputs)
  let holding :: (Reached -> Bool) -> Set StorePath
      holding predicate = Set.fromList [reachedStorePath it | it <- reached, predicate it]
  let loaderInputs =
        LoaderInputs
          { loaderInputsFiles = Map.fromList [(reachedPath it, reachedFile it) | it <- reached],
            loaderInputsObjects = objects,
            loaderInputsSystemLibraries = scanInputsSystemLibraries inputs
          }
  let rootsOf :: StorePath -> [Path Abs File]
      rootsOf storePath = Set.toList (Set.fromList [reachedFile it | it <- reached, reachedStorePath it == storePath, kindAt (reachedFile it) == KindLoadableElf])
  let traced = [(storePath, traceLoads loaderInputs (rootsOf storePath)) | storePath <- scanInputsClosure inputs, Set.member storePath (scanInputsTraced inputs)]
  -- The stores come from the runtime closure rather than being assumed, so a
  -- store in a non-default location works too.
  let stores :: Set Text
      stores = Set.fromList (map storeOf (scanInputsClosure inputs))
  let storePathsOf :: Loaded -> Set StorePath
      storePathsOf = Set.fromList . mapMaybe (storePathOf stores) . Set.toList . loadedFiles
  pure
    ClosureScan
      { closureScanLoads = Map.fromList [(storePath, storePathsOf loaded) | (storePath, loaded) <- traced],
        closureScanShared = holding (isSharedLibrary . reachedPath),
        closureScanStatic = Set.fromList staticPaths,
        closureScanObject = holding (\it -> kindAt (reachedFile it) `elem` [KindLoadableElf, KindOtherElf, KindBytecode]),
        closureScanScripts = holding (\it -> kindAt (reachedFile it) == KindScript),
        closureScanUsedSystemLibraries = Set.unions (map (loadedSystemLibraries . snd) traced),
        closureScanProblems = concatMap (loadedProblems . snd) traced
      }

-- | The store path a file is in, given the directories of the stores, each
-- ending in a slash.
storePathOf :: Set Text -> Path Abs File -> Maybe StorePath
storePathOf stores file =
  let path = Text.pack (toFilePath file)
   in listToMaybe
        [ StorePath (Text.concat [store, Text.takeWhile (/= '/') rest])
        | store <- Set.toList stores,
          Just rest <- [Text.stripPrefix store path]
        ]

-- | The directory of the store a store path is in, ending in a slash.
storeOf :: StorePath -> Text
storeOf = Text.dropWhileEnd (/= '/') . unStorePath

isSharedLibrary :: Path Abs File -> Bool
isSharedLibrary path =
  let name = Text.pack (toFilePath (filename path))
   in ".so" `Text.isSuffixOf` name || ".so." `Text.isInfixOf` name

-- | Every file a store path holds, or is, as reached and as the file it is.
-- Symbolic links are followed only within the store the path is in.
filesOfStorePath :: StorePath -> IO [(Path Abs File, Path Abs File)]
filesOfStorePath storePath = do
  let path = Text.unpack (unStorePath storePath)
  case parseAbsDir path of
    Nothing -> pure []
    Just dir -> do
      -- [allow:HsFileExistenceToctou] A store path is a directory or a file,
      -- which nothing changes while it is read, and is walked only where it
      -- is a directory.
      isDirectory <- doesDirExist dir
      if isDirectory
        then do
          store <- canonicalizePath (parent dir)
          filesUnder store Set.empty dir
        else case parseAbsFile path of
          Nothing -> pure []
          Just file -> (\real -> [(file, real)]) <$> canonicalizePath file

-- It reads the store, which the checks of nix/e2e cover on real store
-- paths, and mutation testing does not run those.
{-# ANN filesUnder ("DisableMutations" :: String) #-}

-- | Every file under a directory, following symbolic links within a store, as
-- reached and as the file it is.
-- A link to a directory it is already in is not followed, as find -L does
-- not, because that leads back to where it came from.
filesUnder :: Path Abs Dir -> Set (Path Abs Dir) -> Path Abs Dir -> IO [(Path Abs File, Path Abs File)]
filesUnder store ancestors dir = do
  real <- canonicalizePath dir
  if Set.member real ancestors || not (isProperPrefixOf store real)
    then pure []
    else do
      (dirs, files) <- listDir dir
      inDirs <- concat <$> forM dirs (filesUnder store (Set.insert real ancestors))
      reached <- forM files $ \file -> (,) file <$> canonicalizePath file
      pure (filter (isProperPrefixOf store . snd) reached ++ inDirs)

-- It reads the store, which the checks of nix/e2e cover on real store
-- paths, and mutation testing does not run those.
{-# ANN readKind ("DisableMutations" :: String) #-}
readKind :: Path Abs File -> IO Kind
readKind file = do
  start <- withBinaryFile (toFilePath file) ReadMode (`SB.hGet` 18)
  permissions <- getPermissions file
  pure (kindOf file (if executable permissions then FileModeExecutable else FileModeNotExecutable) start)

-- [check:ref GoldenKinds]
{-# ANN kindOf ("DisableMutations" :: String) #-}

-- | What kind of file a file is, by its name, whether it is executable, and
-- the start of it: the ELF header up to its type, or a script's #!.
kindOf :: Path Abs File -> FileMode -> SB.ByteString -> Kind
kindOf file mode start
  | "\DELELF" `SB.isPrefixOf` start = case SB.unpack (SB.drop 16 start) of
      [2, 0] -> KindLoadableElf
      [3, 0] -> KindLoadableElf
      _ -> KindOtherElf
  | fileExtension file `elem` map Just [".jar", ".class", ".pyc", ".pyo", ".wasm", ".beam", ".elc"] = KindBytecode
  | FileModeExecutable <- mode, "#!" `SB.isPrefixOf` start = KindScript
  | otherwise = KindOther

-- It reads the store, which the checks of nix/e2e cover on real store
-- paths, and mutation testing does not run those.
{-# ANN holdsStaticArchive ("DisableMutations" :: String) #-}

-- | Whether a store path holds a static archive, within the store it is in,
-- looked for only until one is found.
holdsStaticArchive :: StorePath -> IO Bool
holdsStaticArchive storePath =
  case parseAbsDir (Text.unpack (unStorePath storePath)) of
    Nothing -> pure False
    Just dir -> do
      -- [allow:HsFileExistenceToctou] A store path is a directory or a file,
      -- which nothing changes while it is read.
      isDirectory <- doesDirExist dir
      if isDirectory
        then do
          store <- canonicalizePath (parent dir)
          anyArchiveUnder store Set.empty dir
        else pure False

-- It reads the store, which the checks of nix/e2e cover on real store
-- paths, and mutation testing does not run those.
{-# ANN anyArchiveUnder ("DisableMutations" :: String) #-}
anyArchiveUnder :: Path Abs Dir -> Set (Path Abs Dir) -> Path Abs Dir -> IO Bool
anyArchiveUnder store ancestors dir = do
  real <- canonicalizePath dir
  if Set.member real ancestors || not (isProperPrefixOf store real)
    then pure False
    else do
      (dirs, files) <- listDir dir
      if any ((== Just ".a") . fileExtension) files
        then pure True
        else
          -- Looked for one directory at a time, so that it stops at the first.
          foldr (\under rest -> anyArchiveUnder store (Set.insert real ancestors) under >>= \found -> if found then pure True else rest) (pure False) dirs

-- It reads the store, which the checks of nix/e2e cover on real store
-- paths, and mutation testing does not run those.
{-# ANN readElfObject ("DisableMutations" :: String) #-}

-- | What readelf says the dynamic loader reads of an ELF file.
readElfObject :: Path Abs File -> IO (Either ElfReadError ElfObject)
readElfObject file = do
  (dynamicExit, dynamicOut, dynamicErr) <- readProcess (proc "readelf" ["--wide", "--dynamic", toFilePath file])
  (headersExit, headersOut, headersErr) <- readProcess (proc "readelf" ["--wide", "--file-header", "--program-headers", toFilePath file])
  let decoded :: LB.ByteString -> Text
      decoded = TE.decodeUtf8Lenient . LB.toStrict
  pure $ case (dynamicExit, headersExit) of
    (ExitSuccess, ExitSuccess) -> Right (elfObjectFrom (decoded dynamicOut) (decoded headersOut))
    (ExitSuccess, _) -> Left (ElfReadErrorProgramHeaders (decoded headersErr))
    _ -> Left (ElfReadErrorDynamicSection (decoded dynamicErr))

-- | What the dynamic loader reads of an ELF file, from what readelf --wide
-- says of its dynamic section, and of its file header and program headers.
elfObjectFrom :: Text -> Text -> ElfObject
elfObjectFrom dynamic headers =
  let bracketed :: Text -> [Text]
      bracketed tag = [Text.takeWhile (/= ']') (Text.drop 1 rest) | line <- Text.lines dynamic, tag `Text.isInfixOf` line, let rest = Text.dropWhile (/= '[') line, not (Text.null rest)]
      headerField :: Text -> Text
      headerField name = Text.concat (take 1 [Text.strip rest | line <- Text.lines headers, Just rest <- [Text.stripPrefix (Text.concat [name, ":"]) (Text.stripStart line)]])
   in ElfObject
        { elfObjectTarget =
            ElfTarget
              { elfTargetClass = parseElfClass (headerField "Class"),
                elfTargetMachine = ElfMachine (headerField "Machine")
              },
          elfObjectNeeded = bracketed "(NEEDED)",
          elfObjectRunpath = Text.concat (bracketed "(RUNPATH)"),
          elfObjectRpath = Text.concat (bracketed "(RPATH)"),
          elfObjectSoname = case bracketed "(SONAME)" of
            [] -> Nothing
            soname : _ -> Just soname,
          elfObjectInterpreter = case [Text.takeWhile (/= ']') rest | line <- Text.lines headers, Just rest <- [Text.stripPrefix "[Requesting program interpreter: " (Text.stripStart line)]] of
            [] -> Nothing
            interpreter : _ -> Just interpreter
        }
