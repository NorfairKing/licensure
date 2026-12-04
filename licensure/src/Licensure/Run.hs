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
import Control.Exception (Exception (..), throwIO)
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
import Licensure
import Licensure.Cabal
import Licensure.Fulfil
import Licensure.Fulfilments
import Licensure.Manifest
import Licensure.Obligations
import Licensure.OptParse
import Licensure.Owe
import Path
import Path.IO (doesDirExist, doesFileExist, listDir, listDirRecur)
import qualified System.FilePath as FilePath

runLicensure :: IO ()
runLicensure =
  getInstructions >>= \case
    InstructionsObligations settings -> runObligations settings
    InstructionsFulfil settings -> runFulfil settings

-- | Why licensure stops, as it tells the person who ran it, which the
-- top-level handler shows with 'displayException'.
newtype LicensureFailure = LicensureFailure String
  deriving (Show, Eq)

instance Exception LicensureFailure where
  displayException (LicensureFailure message) = message

runObligations :: ObligationsSettings -> IO ()
runObligations settings = do
  manifest <- readJSONFile "manifest" (obligationsSettingsManifestFile settings)
  closure <- readStorePaths (obligationsSettingsClosureFile settings)
  linked <- Set.fromList <$> readStorePaths (obligationsSettingsLinkedFile settings)
  shared <- Set.fromList <$> readStorePaths (obligationsSettingsSharedFile settings)
  inputs <- gatherOweInputs manifest (obligationsSettingsSourcesDir settings) closure linked shared
  case obligationsOf manifest inputs of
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

readStorePaths :: Path Abs File -> IO [StorePath]
readStorePaths file = map (StorePath . Text.pack) . lines <$> readFile (fromAbsFile file)

-- | What the source of every Haskell library that was unpacked says it
-- compiles besides Haskell.
gatherOweInputs :: Manifest -> Path Abs Dir -> [StorePath] -> Set StorePath -> Set StorePath -> IO OweInputs
gatherOweInputs manifest sourcesDir closure linked shared = do
  let sources = Set.fromList [source | package <- manifestPackages manifest, packageHaskell package, Just source <- [packageSource package]]
  haskellSources <- fmap catMaybes $ forM (Set.toList sources) $ \source -> do
    mRoot <- sourceRoot sourcesDir source
    forM mRoot $ \root -> (,) source <$> readHaskellSource root
  pure
    OweInputs
      { oweInputsClosure = closure,
        oweInputsLinked = linked,
        oweInputsShared = shared,
        oweInputsHaskellSources = Map.fromList haskellSources
      }

-- | The foreign files of the Haskell library whose source is at the given
-- root, from its one cabal file: what it compiles, every file of a kind C
-- includes beside those and under its include directories, and the headers
-- it names.
-- Beside them as well, because a source includes the headers next to it
-- without any include directory.
readHaskellSource :: Path Abs Dir -> IO HaskellSource
readHaskellSource root = do
  (_, rootFiles) <- listDir root
  case sortOn filename [file | file <- rootFiles, fileExtension file == Just ".cabal"] of
    [] -> pure HaskellSourceNoCabalFile
    [cabalFile] -> do
      contents <- SB.readFile (fromAbsFile cabalFile)
      case cabalForeign contents of
        Nothing -> pure HaskellSourceUnparseable
        Just foreignCode -> HaskellSourceForeign <$> foreignFiles root foreignCode
    several -> pure (HaskellSourceSeveralCabalFiles [Text.pack (toFilePath (filename file)) | file <- several])

foreignFiles :: Path Abs Dir -> CabalForeign -> IO [Text]
foreignFiles root foreignCode = do
  let relative :: FilePath -> FilePath
      relative = FilePath.normalise
  let filesIn :: Bool -> FilePath -> IO [FilePath]
      filesIn recursive dir = case parseRelDir (relative dir) of
        Nothing -> pure []
        Just relDir -> do
          let absDir = root </> relDir
          exists <- doesDirExist absDir
          if not exists
            then pure []
            else do
              (_, files) <- if recursive then listDirRecur absDir else listDir absDir
              pure [fromRelFile relFile | file <- files, isForeign file, Just relFile <- [stripProperPrefix root file]]
  let existing :: FilePath -> IO [FilePath]
      existing file = case parseRelFile (relative file) of
        Nothing -> pure []
        Just relFile -> do
          exists <- doesFileExist (root </> relFile)
          pure [fromRelFile relFile | exists]
  let sources = map relative (cabalForeignSources foreignCode)
  beside <- concat <$> mapM (filesIn False . FilePath.takeDirectory) sources
  underIncludeDirs <- concat <$> mapM (filesIn True) (cabalForeignIncludeDirs foreignCode)
  headers <- concat <$> mapM existing (cabalForeignHeaders foreignCode)
  pure (map Text.pack (Set.toAscList (Set.fromList (concat [sources, beside, underIncludeDirs, headers]))))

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
-- path, or the one directory in it, which is what a source tarball holds.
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
        else pure Nothing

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
