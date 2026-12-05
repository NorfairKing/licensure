{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Reads its instructions from the command line and what each stage needs
-- from the disk, and exits with what it found.
-- What each stage decides is 'obligationsOf' and 'fulfil', which are tested
-- on their own; the gathering is tested over real directories.
module Licensure.Run
  ( runLicensure,
    runObligations,
    runFulfil,
    LicensureFailure (..),
    gatherOweInputs,
    gatherFulfilInputs,
  )
where

import Autodocodec
import Control.Exception (Exception, handle, throwIO)
import Control.Monad (forM)
import qualified Data.ByteString as SB
import qualified Data.ByteString.Lazy as LB
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import GHC.IO.Encoding (setLocaleEncoding, utf8)
import Licensure
import Licensure.Cabal
import Licensure.Cargo
import Licensure.Fulfil
import Licensure.Fulfilments
import Licensure.Manifest
import Licensure.Obligations
import Licensure.OptParse
import Licensure.Owe
import Path
import Path.IO (doesDirExist, doesFileExist, listDir, listDirRecur)
import System.Exit (die)
import System.IO (hSetEncoding, stderr, stdout)

-- | A build has no locale, so what licensure reads, writes and reports, all of
-- which can hold what is not ASCII, is UTF-8 whatever the locale says.
-- It reads the command line, so the test suite cannot run it; nix/e2e's
-- non-ascii-problem runs it in a build without a locale instead.
{-# ANN runLicensure ("DisableMutations" :: String) #-}
runLicensure :: IO ()
runLicensure = do
  setLocaleEncoding utf8
  hSetEncoding stdout utf8
  hSetEncoding stderr utf8
  handle (\(LicensureFailure message) -> die message) $
    getInstructions >>= \case
      InstructionsObligations settings -> runObligations settings
      InstructionsFulfil settings -> runFulfil settings

-- | Why licensure stops, as it tells the person who ran it, which it prints
-- before it exits with failure, without a backtrace.
newtype LicensureFailure = LicensureFailure String
  deriving (Show, Eq)

instance Exception LicensureFailure

runObligations :: ObligationsSettings -> IO ()
runObligations settings = do
  readManifest <- readJSONFile "manifest" (obligationsSettingsManifestFile settings)
  metadatas <- forM (manifestCargoMetadata readManifest) $ \cargo -> do
    file <- storePathFile (cargoMetadataFile cargo)
    (,) (cargoMetadataKey cargo) <$> readJSONFile "cargo metadata" file
  let manifest = readManifest {manifestPackages = withCrates metadatas (manifestPackages readManifest)}
  let buildScripts =
        Set.fromList
          [ source
          | (_, metadata) <- metadatas,
            crate <- compiledCrates metadata,
            any ("custom-build" `elem`) (metadataPackageTargetKinds crate),
            Just source <- [metadataPackageSource crate]
          ]
  closure <- readStorePaths (obligationsSettingsClosureFile settings)
  linked <- Set.fromList <$> readStorePaths (obligationsSettingsLinkedFile settings)
  shared <- Set.fromList <$> readStorePaths (obligationsSettingsSharedFile settings)
  static <- Set.fromList <$> readStorePaths (obligationsSettingsStaticFile settings)
  inputs <- gatherOweInputs manifest buildScripts (obligationsSettingsSourcesDir settings) closure linked shared static
  case obligationsOf manifest {manifestPackages = resolveGraph (Set.fromList closure) (manifestPackages manifest)} inputs of
    Left problems -> throwIO (LicensureFailure (unlines (map renderOweProblem problems)))
    Right obligations -> LB.writeFile (fromAbsFile (obligationsSettingsOutFile settings)) (encodeJSONViaCodec obligations)

runFulfil :: FulfilSettings -> IO ()
runFulfil settings = do
  obligations <- readJSONFile "obligations" (fulfilSettingsObligationsFile settings)
  fulfilments <- readJSONFile "fulfilments" (fulfilSettingsFulfilmentsFile settings)
  inputs <- gatherFulfilInputs obligations fulfilments (fulfilSettingsSourcesDir settings)
  case fulfil obligations fulfilments inputs of
    Left problems -> throwIO (LicensureFailure (unlines (map renderFulfilProblem problems)))
    Right licenses -> LB.writeFile (fromAbsFile (fulfilSettingsOutFile settings)) (encodeJSONViaCodec licenses)

readJSONFile :: (HasCodec a) => String -> Path Abs File -> IO a
readJSONFile what file = do
  contents <- LB.readFile (fromAbsFile file)
  case eitherDecodeJSONViaCodec contents of
    Left err -> throwIO (LicensureFailure (unwords ["Could not parse the", what, "in", concat [fromAbsFile file, ":"], err]))
    Right value -> pure value

storePathFile :: StorePath -> IO (Path Abs File)
storePathFile path = case parseAbsFile (Text.unpack (unStorePath path)) of
  Nothing -> throwIO (LicensureFailure (unwords ["Not a file:", Text.unpack (unStorePath path)]))
  Just file -> pure file

readStorePaths :: Path Abs File -> IO [StorePath]
readStorePaths file = map (StorePath . Text.pack) . lines <$> readFile (fromAbsFile file)

-- | What the source of every Haskell library that was unpacked says it
-- compiles besides Haskell, the foreign files of every crate with a build
-- script, given the sources of those, and the names of the files at the root
-- of every source.
gatherOweInputs :: Manifest -> Set StorePath -> Path Abs Dir -> [StorePath] -> Set StorePath -> Set StorePath -> Set StorePath -> IO OweInputs
gatherOweInputs manifest buildScripts sourcesDir closure linked shared static = do
  let sourcesOf :: PackageKind -> Set StorePath
      sourcesOf kind = Set.fromList [source | package <- manifestPackages manifest, packageKind package == kind, Just source <- [packageSource package]]
  haskellSources <- fmap catMaybes $ forM (Set.toList (sourcesOf PackageKindHaskell)) $ \source -> do
    mRoot <- sourceRoot sourcesDir source
    forM mRoot $ \root -> (,) source <$> readForeignSource root
  crateSources <- fmap catMaybes $ forM (Set.toList (sourcesOf PackageKindCrate)) $ \source -> do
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
      pure (source, sortOn id (map (Text.pack . toFilePath . filename) files))
  pure
    OweInputs
      { oweInputsClosure = closure,
        oweInputsLinked = linked,
        oweInputsShared = shared,
        oweInputsStatic = static,
        oweInputsForeignSources = Map.fromList (haskellSources ++ crateSources),
        oweInputsRootFiles = Map.fromList rootFiles
      }

-- | Every file under a root of a kind that is compiled or included.
allForeignFiles :: Path Abs Dir -> IO [Text]
allForeignFiles root = do
  (_, files) <- listDirRecur root
  pure (Set.toAscList (Set.fromList [Text.pack (fromRelFile relFile) | file <- files, isForeign file, Just relFile <- [stripProperPrefix root file]]))

-- | The foreign files of the Haskell library whose source is at the given
-- root, from its one cabal file: what it compiles, every file of a kind C
-- includes beside those and under its include directories, and the headers
-- it names.
-- Beside them as well, because a source includes the headers next to it
-- without any include directory.
readForeignSource :: Path Abs Dir -> IO ForeignSource
readForeignSource root = do
  (_, rootFiles) <- listDir root
  case sortOn filename [file | file <- rootFiles, fileExtension file == Just ".cabal"] of
    [] -> pure ForeignSourceNoCabalFile
    [cabalFile] -> do
      contents <- SB.readFile (fromAbsFile cabalFile)
      case cabalForeign contents of
        Nothing -> pure ForeignSourceUnparseableCabalFile
        Just foreignCode -> ForeignSourceFiles <$> foreignFiles root foreignCode
    several -> pure (ForeignSourceSeveralCabalFiles [Text.pack (toFilePath (filename file)) | file <- several])

foreignFiles :: Path Abs Dir -> CabalForeign -> IO [Text]
foreignFiles root foreignCode = do
  let filesIn :: Bool -> Path Rel Dir -> IO [Path Rel File]
      filesIn recursive dir = do
        let absDir = root </> dir
        exists <- doesDirExist absDir
        if not exists
          then pure []
          else do
            (_, files) <- if recursive then listDirRecur absDir else listDir absDir
            pure [relFile | file <- files, isForeign file, Just relFile <- [stripProperPrefix root file]]
  let existing :: Path Rel File -> IO [Path Rel File]
      existing file = do
        exists <- doesFileExist (root </> file)
        pure [file | exists]
  let sources = cabalForeignSources foreignCode
  beside <- concat <$> mapM (filesIn False . parent) sources
  underIncludeDirs <- concat <$> mapM (filesIn True) (cabalForeignIncludeDirs foreignCode)
  headers <- concat <$> mapM existing (cabalForeignHeaders foreignCode)
  pure (map (Text.pack . fromRelFile) (Set.toAscList (Set.fromList (concat [sources, beside, underIncludeDirs, headers]))))

-- | Whether a file is of a kind that foreign code is compiled from or
-- includes.
isForeign :: Path Abs File -> Bool
isForeign file = maybe False (`elem` [".c", ".h", ".cc", ".cpp", ".cxx", ".hh", ".hpp", ".hxx", ".S", ".s", ".asm", ".cmm", ".inc", ".def"]) (fileExtension file)

-- | The root files of the source of every part, the files the fulfilments of
-- the code it vendors name, the standard texts those ask for, and the
-- notices given outright, all for the fulfilments of the parts there are.
gatherFulfilInputs :: Obligations -> Fulfilments -> Path Abs Dir -> IO FulfilInputs
gatherFulfilInputs obligations fulfilments sourcesDir = do
  let fulfilmentOf :: Text -> Fulfilment
      fulfilmentOf = fst . fulfilmentFor fulfilments
  let inEffect = map (fulfilmentOf . owedPartName) (unObligations obligations)
  let namedFilesOf :: Text -> [Path Rel File]
      namedFilesOf name =
        concat
          [ vendoredFulfilmentLicenseFiles vendored ++ vendoredFulfilmentNoticeFiles vendored
          | vendored <- Map.elems (fulfilmentVendored (fulfilmentOf name))
          ]
  let sourcesByPath = Map.fromListWith (++) [(source, namedFilesOf (owedPartName part)) | part <- unObligations obligations, Just source <- [owedPartSource part]]
  sources <- fmap catMaybes $ forM (Map.toList sourcesByPath) $ \(source, namedFiles) -> do
    mRoot <- sourceRoot sourcesDir source
    forM mRoot $ \root -> do
      rootFiles <- readRootFiles root
      namedContents <- forM namedFiles $ \file -> fmap ((,) file) <$> readFileIfExists (root </> file)
      pure
        ( source,
          Source
            { sourceRootFiles = rootFiles,
              sourceNamedFiles = Map.fromList (catMaybes namedContents)
            }
        )
  let spdxLicenses = Set.fromList [license | fulfilment <- inEffect, vendored <- Map.elems (fulfilmentVendored fulfilment), license <- vendoredFulfilmentSpdxTexts vendored]
  spdxTexts <- forM (Set.toList spdxLicenses) $ \license ->
    case parseRelFile (concat [Text.unpack (renderLicense license), ".txt"]) of
      Nothing -> pure Nothing
      Just file -> fmap ((,) license) <$> readFileIfExists (fulfilmentsSpdxDir fulfilments </> file)
  texts <- forM [file | fulfilment <- inEffect, Just file <- [fulfilmentText fulfilment]] $ \file ->
    case parseAbsFile (Text.unpack (unStorePath file)) of
      Nothing -> pure Nothing
      Just path -> fmap ((,) file) <$> readFileIfExists path
  pure
    FulfilInputs
      { fulfilInputsSources = Map.fromList sources,
        fulfilInputsSpdxTexts = Map.fromList (catMaybes spdxTexts),
        fulfilInputsTexts = Map.fromList (catMaybes texts)
      }

-- | Where a source was unpacked, if it was: the directory named for its store
-- path, or the one directory in it, which is what a source tarball holds;
-- or else the source itself, if it is a directory.
sourceRoot :: Path Abs Dir -> StorePath -> IO (Maybe (Path Abs Dir))
sourceRoot sourcesDir source =
  case parseRelDir (Text.unpack (Text.takeWhileEnd (/= '/') (unStorePath source))) of
    Nothing -> pure Nothing
    Just name -> do
      let dir = sourcesDir </> name
      exists <- doesDirExist dir
      if exists
        then do
          (dirs, files) <- listDir dir
          pure $ Just $ case (dirs, files) of
            ([only], []) -> only
            _ -> dir
        else storeDirectory
  where
    -- A source that is a directory of the store, such as a vendored crate,
    -- needs no unpacking, so it is read where it is.
    storeDirectory :: IO (Maybe (Path Abs Dir))
    storeDirectory = case parseAbsDir (Text.unpack (unStorePath source)) of
      Nothing -> pure Nothing
      Just dir -> do
        exists <- doesDirExist dir
        pure (if exists then Just dir else Nothing)

-- | By name, rather than in whatever order the file system lists them.
readRootFiles :: Path Abs Dir -> IO [(Text, SB.ByteString)]
readRootFiles root = do
  (_, files) <- listDir root
  forM (sortOn filename files) $ \file ->
    (,) (Text.pack (toFilePath (filename file))) <$> SB.readFile (fromAbsFile file)

readFileIfExists :: Path Abs File -> IO (Maybe SB.ByteString)
readFileIfExists file = do
  exists <- doesFileExist file
  if exists
    then Just <$> SB.readFile (fromAbsFile file)
    else pure Nothing
