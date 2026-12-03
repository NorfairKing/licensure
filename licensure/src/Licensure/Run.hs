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
import qualified Data.Text.Encoding as TE
import Licensure
import Licensure.Fulfil
import Licensure.Fulfilments
import Licensure.Manifest
import Licensure.Obligations
import Licensure.OptParse
import Licensure.Owe
import Path
import Path.IO (doesDirExist, doesFileExist, listDir)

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
  inputs <- gatherOweInputs manifest (obligationsSettingsSourcesDir settings) closure linked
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

-- | The cabal file at the root of every unpacked source that has exactly one.
gatherOweInputs :: Manifest -> Path Abs Dir -> [StorePath] -> Set StorePath -> IO OweInputs
gatherOweInputs manifest sourcesDir closure linked = do
  let sources = Set.fromList [source | package <- manifestPackages manifest, Just source <- [packageSource package]]
  cabalFiles <- fmap catMaybes $ forM (Set.toList sources) $ \source -> do
    mRoot <- sourceRoot sourcesDir source
    case mRoot of
      Nothing -> pure Nothing
      Just root -> do
        rootFiles <- readRootFiles root
        pure $ case [contents | (file, contents) <- rootFiles, ".cabal" `Text.isSuffixOf` file] of
          [cabalFile] -> Just (source, cabalFile)
          _ -> Nothing
  pure
    OweInputs
      { oweInputsClosure = closure,
        oweInputsLinked = linked,
        oweInputsCabalFiles = Map.fromList cabalFiles
      }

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

readFileIfExists :: Path Abs File -> IO (Maybe Text)
readFileIfExists file = do
  exists <- doesFileExist file
  if exists
    then Just . TE.decodeUtf8Lenient <$> SB.readFile (fromAbsFile file)
    else pure Nothing
