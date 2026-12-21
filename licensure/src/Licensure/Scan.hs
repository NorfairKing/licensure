{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | What the files of the runtime closure are: which hold object code, scripts
-- or shared libraries, and what the dynamic loader loads into the programs
-- and libraries of what is distributed and of what is ours.
-- It also finds which package outputs hold static archives.
-- What a store path holds depends on that store path alone, so each package
-- output is scanned by a derivation of its own, which every run shares, and
-- the first stage scans only the rest of the runtime closure itself.
module Licensure.Scan
  ( ScanInputs (..),
    ClosureScan (..),
    scanStore,
    unscannedStorePaths,
    StorePathScan (..),
    ScannedFile (..),
    StaticArchiveScan (..),
    StaticArchive (..),
    scanStorePath,
    scanStaticArchive,
    scanFiles,
    readElfObject,
    Kind (..),
    kindOf,
    FileMode (..),
    readKind,
    isObjectCode,
    holdsStaticArchive,
    isSharedLibrary,
    storePathOf,
    storeOf,
    elfObjectFrom,
    filesOfStorePath,
  )
where

import Autodocodec
import Control.Monad (filterM, forM)
import qualified Data.ByteString as SB
import qualified Data.ByteString.Lazy as LB
import Data.List (sortOn, stripPrefix)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TE
import Data.Validity
import Data.Validity.Containers ()
import Data.Validity.Path ()
import GHC.Generics (Generic)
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

-- | What the first stage needs of what a store path holds.
data StorePathScan = StorePathScan
  { storePathScanStorePath :: !StorePath,
    -- | Every file it holds, or is, but for links to nothing.
    storePathScanFiles :: ![ScannedFile],
    -- | What the dynamic loader reads of each of its files that it can load,
    -- by the file it is, or why that could not be read.
    storePathScanObjects :: !(Map (Path Abs File) (Either ElfReadError ElfObject))
  }
  deriving (Show, Eq, Generic)

instance Validity StorePathScan

instance HasCodec StorePathScan where
  codec = storePathScanCodec

-- [check:ref GoldenStorePathScan]
{-# ANN storePathScanCodec ("DisableMutations" :: String) #-}
storePathScanCodec :: JSONCodec StorePathScan
storePathScanCodec =
  object "StorePathScan" $
    StorePathScan
      <$> requiredField "storePath" "The store path scanned" .= storePathScanStorePath
      <*> requiredFieldWith "files" (listCodec scannedFileCodec) "Every file it holds, or is, but for links to nothing" .= storePathScanFiles
      <*> requiredFieldWith "objects" (dimapCodec Map.fromList Map.toList (listCodec scannedObjectCodec)) "What the dynamic loader reads of each of its files that it can load" .= storePathScanObjects

-- | A file of a store path, as reached from it, which can be through
-- symbolic links into other store paths.
data ScannedFile = ScannedFile
  { scannedFilePath :: !(Path Abs File),
    -- | The file it is.
    scannedFileFile :: !(Path Abs File),
    scannedFileKind :: !Kind
  }
  deriving (Show, Eq, Generic)

instance Validity ScannedFile

-- [check:ref GoldenStorePathScan]
{-# ANN scannedFileCodec ("DisableMutations" :: String) #-}
scannedFileCodec :: JSONCodec ScannedFile
scannedFileCodec =
  object "ScannedFile" $
    ScannedFile
      <$> requiredFieldWith "path" absFileCodec "Its path, as reached from the store path" .= scannedFilePath
      <*> requiredFieldWith "file" absFileCodec "The file it is" .= scannedFileFile
      <*> requiredFieldWith "kind" kindCodec "What kind of file it is" .= scannedFileKind

-- [check:ref GoldenStorePathScan]
{-# ANN scannedObjectCodec ("DisableMutations" :: String) #-}
scannedObjectCodec :: JSONCodec (Path Abs File, Either ElfReadError ElfObject)
scannedObjectCodec =
  object "ScannedObject" $
    (,)
      <$> requiredFieldWith "file" absFileCodec "The file it is" .= fst
      <*> requiredFieldWith "elf" (disjointEitherCodec elfReadErrorCodec elfObjectCodec) "What the dynamic loader reads of it, or why that could not be read" .= snd

-- [check:ref GoldenStorePathScan]
{-# ANN elfObjectCodec ("DisableMutations" :: String) #-}
elfObjectCodec :: JSONCodec ElfObject
elfObjectCodec =
  object "ElfObject" $
    ElfObject
      <$> requiredFieldWith "target" elfTargetCodec "What it is built for" .= elfObjectTarget
      <*> requiredField "needed" "The libraries it needs, as its DT_NEEDED name them" .= elfObjectNeeded
      <*> requiredField "runpath" "Its DT_RUNPATH, as written" .= elfObjectRunpath
      <*> requiredField "rpath" "Its DT_RPATH, as written" .= elfObjectRpath
      <*> optionalFieldOrNull "soname" "Its DT_SONAME" .= elfObjectSoname
      <*> optionalFieldOrNull "interpreter" "Its program interpreter" .= elfObjectInterpreter

-- [check:ref GoldenStorePathScan]
{-# ANN elfTargetCodec ("DisableMutations" :: String) #-}
elfTargetCodec :: JSONCodec ElfTarget
elfTargetCodec =
  object "ElfTarget" $
    ElfTarget
      <$> requiredFieldWith "class" (dimapCodec parseElfClass renderElfClass codec) "Its class, as readelf writes it" .= elfTargetClass
      <*> requiredFieldWith "machine" (dimapCodec ElfMachine unElfMachine codec) "Its machine, as readelf names it" .= elfTargetMachine

-- [check:ref GoldenStorePathScan]
{-# ANN elfReadErrorCodec ("DisableMutations" :: String) #-}
elfReadErrorCodec :: JSONCodec ElfReadError
elfReadErrorCodec =
  dimapCodec
    ( \case
        Left message -> ElfReadErrorDynamicSection message
        Right message -> ElfReadErrorProgramHeaders message
    )
    ( \case
        ElfReadErrorDynamicSection message -> Left message
        ElfReadErrorProgramHeaders message -> Right message
    )
    ( disjointEitherCodec
        (object "DynamicSectionError" (requiredField "dynamicSection" "What readelf said, failing on its dynamic section"))
        (object "ProgramHeadersError" (requiredField "programHeaders" "What readelf said, failing on its file header or program headers"))
    )

-- [check:ref GoldenStorePathScan]
{-# ANN absFileCodec ("DisableMutations" :: String) #-}
absFileCodec :: JSONCodec (Path Abs File)
absFileCodec = bimapCodec (\path -> maybe (Left (unwords ["Not an absolute path to a file:", path])) Right (parseAbsFile path)) fromAbsFile codec

-- | Whether a store path holds a static archive, which the first stage needs
-- of every package output, whether in the runtime closure or not, so it is
-- kept apart from the much larger scan of its files.
data StaticArchiveScan = StaticArchiveScan
  { staticArchiveScanStorePath :: !StorePath,
    staticArchiveScanHeld :: !StaticArchive
  }
  deriving (Show, Eq, Generic)

instance Validity StaticArchiveScan

instance HasCodec StaticArchiveScan where
  codec = staticArchiveScanCodec

-- [check:ref GoldenStorePathScan]
{-# ANN staticArchiveScanCodec ("DisableMutations" :: String) #-}
staticArchiveScanCodec :: JSONCodec StaticArchiveScan
staticArchiveScanCodec =
  object "StaticArchiveScan" $
    StaticArchiveScan
      <$> requiredField "storePath" "The store path scanned" .= staticArchiveScanStorePath
      <*> requiredFieldWith "staticArchive" (dimapCodec (\case True -> StaticArchiveHeld; False -> StaticArchiveNone) holdsAnArchive codec) "Whether it holds a static archive" .= staticArchiveScanHeld

data StaticArchive
  = StaticArchiveHeld
  | StaticArchiveNone
  deriving (Show, Eq, Generic)

instance Validity StaticArchive

holdsAnArchive :: StaticArchive -> Bool
holdsAnArchive = \case
  StaticArchiveHeld -> True
  StaticArchiveNone -> False

data Kind
  = -- | A program or shared library, which the dynamic loader can load.
    KindLoadableElf
  | KindOtherElf
  | -- | A static archive, such as a Rust library, which holds object files.
    KindStaticArchive
  | KindBytecode
  | KindScript
  | KindOther
  deriving (Show, Eq, Generic)

instance Validity Kind

-- [check:ref GoldenStorePathScan]
{-# ANN kindCodec ("DisableMutations" :: String) #-}
kindCodec :: JSONCodec Kind
kindCodec =
  stringConstCodec
    ( (KindLoadableElf, "loadable-elf")
        :| [ (KindOtherElf, "other-elf"),
             (KindStaticArchive, "static-archive"),
             (KindBytecode, "bytecode"),
             (KindScript, "script"),
             (KindOther, "other")
           ]
    )

-- | Whether a file's mode lets it be run, which a script needs to be one.
data FileMode = FileModeExecutable | FileModeNotExecutable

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

-- | What the first stage needs of the files a store path holds, sorted so
-- that a scan of the same store path is the same.
scanStorePath :: StorePath -> IO StorePathScan
scanStorePath storePath = do
  (files, objects) <- scanFiles Map.empty [storePath]
  pure
    StorePathScan
      { storePathScanStorePath = storePath,
        storePathScanFiles = sortOn scannedFilePath (concatMap snd files),
        storePathScanObjects = objects
      }

scanStaticArchive :: StorePath -> IO StaticArchiveScan
scanStaticArchive storePath = do
  static <- holdsStaticArchive storePath
  pure
    StaticArchiveScan
      { staticArchiveScanStorePath = storePath,
        staticArchiveScanHeld = if static then StaticArchiveHeld else StaticArchiveNone
      }

-- | The files of each store path given with their kinds, and what the dynamic
-- loader reads of those it can load, given the kinds of files known already,
-- which are not read again, and what is read only of those.
-- Each file is read once, however many store paths reach it.
scanFiles :: Map (Path Abs File) Kind -> [StorePath] -> IO ([(StorePath, [ScannedFile])], Map (Path Abs File) (Either ElfReadError ElfObject))
scanFiles known storePaths = do
  found <- forM storePaths $ \storePath -> (,) storePath <$> filesOfStorePath storePath
  let unknown = Set.toList (Set.fromList [file | (_, files) <- found, (_, file) <- files, not (Map.member file known)])
  readKinds <- fmap (Map.mapMaybe id . Map.fromList) $ forM unknown $ \file ->
    (,) file <$> forgivingAbsence (readKind file)
  let kinds = Map.union known readKinds
  objects <- fmap Map.fromList $ forM [file | (file, KindLoadableElf) <- Map.toList readKinds] $ \file ->
    (,) file <$> readElfObject file
  -- A link to nothing is not a file of the store path.
  pure ([(storePath, [ScannedFile path file kind | (path, file) <- files, Just kind <- [Map.lookup file kinds]]) | (storePath, files) <- found], objects)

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

readKind :: Path Abs File -> IO Kind
readKind file = do
  start <- withBinaryFile (toFilePath file) ReadMode (`SB.hGet` 18)
  permissions <- getPermissions file
  pure (kindOf file (if executable permissions then FileModeExecutable else FileModeNotExecutable) start)

-- | What kind of file a file is, by its name, whether it is executable, and
-- the start of it: the ELF header up to its type, an archive's magic, or a
-- script's #!.
kindOf :: Path Abs File -> FileMode -> SB.ByteString -> Kind
kindOf file mode start
  | "\DELELF" `SB.isPrefixOf` start = case SB.unpack (SB.drop 16 start) of
      [2, 0] -> KindLoadableElf
      [3, 0] -> KindLoadableElf
      _ -> KindOtherElf
  | "!<arch>\n" `SB.isPrefixOf` start = KindStaticArchive
  | fileExtension file `elem` map Just [".jar", ".class", ".pyc", ".pyo", ".wasm", ".beam", ".elc"] = KindBytecode
  | FileModeExecutable <- mode, "#!" `SB.isPrefixOf` start = KindScript
  | otherwise = KindOther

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

-- | Whether a store path holds a static archive, C's or Rust's, within the
-- store it is in, looked for only until one is found.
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

anyArchiveUnder :: Path Abs Dir -> Set (Path Abs Dir) -> Path Abs Dir -> IO Bool
anyArchiveUnder store ancestors dir = do
  real <- canonicalizePath dir
  if Set.member real ancestors || not (isProperPrefixOf store real)
    then pure False
    else do
      (dirs, files) <- listDir dir
      if any ((`elem` [Just ".a", Just ".rlib"]) . fileExtension) files
        then pure True
        else
          -- Looked for one directory at a time, so that it stops at the first.
          foldr (\under rest -> anyArchiveUnder store (Set.insert real ancestors) under >>= \found -> if found then pure True else rest) (pure False) dirs

-- It runs readelf on real ELF files, which only the checks of nix/e2e give
-- it; what it makes of what readelf says is elfObjectFrom.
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
      headerField :: String -> Text
      headerField name = Text.concat (take 1 [Text.strip rest | line <- Text.lines headers, Just rest <- [Text.stripPrefix (Text.pack (concat [name, ":"])) (Text.stripStart line)]])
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
