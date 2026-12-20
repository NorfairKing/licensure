{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Where the source of each crate in cargo metadata lives in the store, and
-- how the build changed the copy of it that it compiles.
-- A Rust build vendors each crate either in its own store path, which the
-- vendor directory links to, or in the vendor directory that cargoSetupHook
-- copies into the top of the build, where the build can edit it.
-- [ref:CargoMetadata]
module Licensure.Records.CargoSources
  ( CargoLayout (..),
    CargoFeatures (..),
    DefaultFeatures (..),
    nixWords,
    defaultFeaturesOf,
    cargoFeatureFlags,
    withCrateSources,
  )
where

import Control.Monad (foldM, forM)
import qualified Data.Aeson as JSON
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Maybe (catMaybes, fromMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import Licensure.Records (Record (..), writeRecord)
import Licensure.Records.FileName
import Licensure.Records.Fingerprint (Links (..), fingerprintTree)
import Licensure.Records.Patched (changedFileOf, differingPaths)
import Licensure.Records.Store
import Path
import Path.IO (canonicalizePath, doesDirExist)

-- | Where a Rust package's build keeps the crates it vendors.
data CargoLayout = CargoLayout
  { -- | The store the sources of crates are found in.
    cargoLayoutStoreDir :: !StoreDir,
    -- | The top of the build.
    cargoLayoutBuildTop :: !Text,
    -- | Its cargoDeps, which nixpkgs' buildRustPackage sets.
    cargoLayoutCargoDeps :: !(Maybe Text),
    -- | Its cargoVendorDir, which crane sets.
    cargoLayoutCargoVendorDir :: !(Maybe Text)
  }

-- | How a Rust package's build chooses the features of its crates.
data CargoFeatures = CargoFeatures
  { -- | Its cargoBuildFeatures, which nixpkgs' buildRustPackage sets, as
    -- words, where it is set.
    cargoFeaturesBuildFeatures :: !(Maybe [Text]),
    -- | As its cargoBuildNoDefaultFeatures, which nixpkgs' buildRustPackage
    -- sets, says.
    cargoFeaturesDefaultFeatures :: !DefaultFeatures,
    -- | Its cargoExtraArgs, which crane sets, as words.
    cargoFeaturesExtraArgs :: ![Text],
    -- | Its cargoBuildFlags, which nixpkgs' buildRustPackage passes to cargo
    -- build, as words.
    cargoFeaturesBuildFlags :: ![Text]
  }

-- | Whether a build has cargo build the default features of its crates.
data DefaultFeatures = DefaultFeaturesBuilt | DefaultFeaturesLeftOut

-- | The words of an attribute of a derivation, where it is set: given, and
-- not empty, which is how the builder sees false and an empty list.
nixWords :: Maybe Text -> Maybe [Text]
nixWords = \case
  Nothing -> Nothing
  Just value
    | Text.null value -> Nothing
    | otherwise -> Just (Text.words value)

-- | What cargoBuildNoDefaultFeatures says of the default features, from the
-- attribute of the derivation, which leaves them out wherever it is set:
-- given, and not empty, which is how the builder sees true.
defaultFeaturesOf :: Maybe Text -> DefaultFeatures
defaultFeaturesOf noDefaultFeatures = case nixWords noDefaultFeatures of
  Nothing -> DefaultFeaturesBuilt
  Just _ -> DefaultFeaturesLeftOut

-- | The arguments that ask cargo for the features a Rust package's build
-- builds its crates with, and no others.
cargoFeatureFlags :: CargoFeatures -> [Text]
cargoFeatureFlags features =
  let fromCargoArgs :: [Text] -> [Text]
      fromCargoArgs = \case
        flag : value : rest | flag `elem` ["--features", "-F"] -> "--features" : value : fromCargoArgs rest
        flag : rest
          | "--features=" `Text.isPrefixOf` flag || flag `elem` ["--all-features", "--no-default-features"] -> flag : fromCargoArgs rest
          -- Cargo takes the value of a short flag in the same argument, with
          -- or without an equals sign.
          | Just attached <- Text.stripPrefix "-F" flag, not (Text.null attached) -> "--features" : fromMaybe attached (Text.stripPrefix "=" attached) : fromCargoArgs rest
          | otherwise -> fromCargoArgs rest
        [] -> []
   in concat
        [ [Text.concat ["--features=", Text.intercalate "," buildFeatures] | Just buildFeatures <- [cargoFeaturesBuildFeatures features]],
          case cargoFeaturesDefaultFeatures features of
            DefaultFeaturesBuilt -> []
            DefaultFeaturesLeftOut -> ["--no-default-features"],
          fromCargoArgs (cargoFeaturesExtraArgs features),
          fromCargoArgs (cargoFeaturesBuildFlags features)
        ]

-- | What cargo metadata says, with the store path of the source of each crate
-- as src, or null where that source is not in the store, such as the
-- package's own crates in the build directory, or a vendored crate whose
-- store path is not found.
-- Each crate gets as changes the record of how the copy of it that the build
-- compiles differs from its source, which it writes in a directory of its
-- own under the given one, or null where the build compiles no copy, or one
-- that does not differ.
withCrateSources :: CargoLayout -> Path Abs Dir -> JSON.Value -> IO JSON.Value
withCrateSources layout recordsDir =
  let nullable :: Maybe Text -> JSON.Value
      nullable = maybe JSON.Null JSON.String
      withSource :: JSON.Value -> IO JSON.Value
      withSource = \case
        JSON.Object package -> case KeyMap.lookup "manifest_path" package of
          Just (JSON.String manifest) -> do
            source <- crateSource layout manifest
            changes <- case crateSourceCopy source of
              Nothing -> pure Nothing
              Just copy -> recordCrateChanges (cargoLayoutStoreDir layout) recordsDir copy
            pure (JSON.Object (KeyMap.insert "changes" (nullable changes) (KeyMap.insert "src" (nullable (crateSourceSrc source)) package)))
          _ -> pure (JSON.Object package)
        other -> pure other
   in \case
        JSON.Object metadata -> case KeyMap.lookup "packages" metadata of
          Just (JSON.Array packages) -> do
            withSources <- traverse withSource packages
            pure (JSON.Object (KeyMap.insert "packages" (JSON.Array withSources) metadata))
          _ -> pure (JSON.Object metadata)
        other -> pure other

-- | Where the source of a crate is in the store, and the copy of that source
-- that the build compiles, where it compiles one.
data CrateSource = CrateSource
  { crateSourceSrc :: !(Maybe Text),
    crateSourceCopy :: !(Maybe CrateCopy)
  }

-- | A copy of the source of a crate in the copy of cargoDeps that
-- cargoSetupHook makes at the top of the build, which the build can edit.
data CrateCopy = CrateCopy
  { crateCopyDir :: !Text,
    -- | Its path inside the copy of cargoDeps.
    crateCopyPath :: !Text,
    -- | The source in the store that it is a copy of.
    crateCopySource :: !Text
  }

crateSource :: CargoLayout -> Text -> IO CrateSource
crateSource layout manifest = do
  let dir = Text.dropWhileEnd (/= '/') manifest
  let name = Text.takeWhileEnd (/= '/') (Text.dropWhileEnd (== '/') dir)
  let inStore :: Text -> Bool
      inStore = isInStore (cargoLayoutStoreDir layout)
  -- The canonical path of a directory, or the path unchanged when it is not
  -- absolute.
  let real :: Text -> IO Text
      real path = case parseAbsDir (Text.unpack path) of
        Nothing -> pure path
        Just found -> dirText <$> canonicalizePath found
  -- The vendor directories, and what is in them, are in the store, so their
  -- paths are absolute.
  let isDirectory :: Text -> IO Bool
      isDirectory path = case parseAbsDir (Text.unpack path) of
        Nothing -> ioError (userError (unwords ["licensure-records: the vendored path", Text.unpack path, "is not absolute."]))
        Just found -> doesDirExist found
  built <- real dir
  vendorCopy <- case cargoLayoutCargoDeps layout of
    Nothing -> pure Nothing
    Just deps -> do
      isDeps <- isDirectory deps
      pure (if isDeps then Just (Text.intercalate "/" [cargoLayoutBuildTop layout, stripHash deps]) else Nothing)
  copy <- case (vendorCopy, cargoLayoutCargoDeps layout) of
    (Just copyDir, Just deps)
      | Just inCopy <- Text.stripPrefix (Text.concat [copyDir, "/"]) built -> do
          source <- real (Text.intercalate "/" [deps, inCopy])
          pure
            ( Just
                CrateCopy
                  { crateCopyDir = built,
                    crateCopyPath = inCopy,
                    crateCopySource = source
                  }
            )
    _ -> pure Nothing
  found <-
    foldM
      ( \source vendor ->
          if inStore source
            then pure source
            else do
              vendored <- isDirectory (Text.intercalate "/" [vendor, name])
              if vendored then real (Text.intercalate "/" [vendor, name]) else pure source
      )
      (maybe built crateCopySource copy)
      (catMaybes [cargoLayoutCargoDeps layout, cargoLayoutCargoVendorDir layout])
  pure
    CrateSource
      { crateSourceSrc = if inStore found then Just found else Nothing,
        crateSourceCopy = copy
      }

-- | Writes the record of how a copy of the source of a crate differs from
-- that source, where it does, and gives where it wrote it.
-- The copy follows the symbolic links of the source, as cargoSetupHook's
-- does, so the source is compared through them.
recordCrateChanges :: StoreDir -> Path Abs Dir -> CrateCopy -> IO (Maybe Text)
recordCrateChanges storeDir recordsDir copy = do
  let source = Text.unpack (crateCopySource copy)
  let built = Text.unpack (crateCopyDir copy)
  sourceFingerprints <- rawFilePath source >>= \raw -> fingerprintTree LinksFollowed raw Nothing
  builtFingerprints <- rawFilePath built >>= \raw -> fingerprintTree LinksKept raw Nothing
  case differingPaths sourceFingerprints builtFingerprints of
    [] -> pure Nothing
    paths -> do
      changes <- forM paths $ \path -> do
        sourcePath <- parseAbsFile (concat [source, "/", Text.unpack path]) >>= canonicalizePath
        changedFileOf storeDir path (fromAbsFile sourcePath) (concat [built, "/", Text.unpack path])
      dir <- (recordsDir </>) <$> parseRelDir (Text.unpack (crateCopyPath copy))
      writeRecord
        dir
        Record
          { recordPatches = Just [],
            recordFiles = map fst changes,
            recordEditedFiles = Just paths,
            recordSourceSubdir = Nothing
          }
        (map snd changes)
      pure (Just (dirText dir))
