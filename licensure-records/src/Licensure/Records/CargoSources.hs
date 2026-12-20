{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Where the source of each crate in cargo metadata lives in the store.
-- A Rust build vendors each crate either in its own store path, which the
-- vendor directory links to, or in the vendor directory that cargoSetupHook
-- copies into the top of the build.
-- [ref:CargoMetadata]
module Licensure.Records.CargoSources
  ( CargoLayout (..),
    CargoFeatures (..),
    cargoFeatureFlags,
    withCrateSources,
  )
where

import Control.Monad (foldM)
import qualified Data.Aeson as JSON
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Maybe (catMaybes, fromMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import Licensure.Records.FileName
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
    -- words.
    cargoFeaturesBuildFeatures :: !(Maybe Text),
    -- | Its cargoBuildNoDefaultFeatures, which nixpkgs' buildRustPackage sets.
    cargoFeaturesNoDefaultFeatures :: !(Maybe Text),
    -- | Its cargoExtraArgs, which crane sets, as words.
    cargoFeaturesExtraArgs :: !(Maybe Text),
    -- | Its cargoBuildFlags, which nixpkgs' buildRustPackage passes to cargo
    -- build, as words.
    cargoFeaturesBuildFlags :: !(Maybe Text)
  }

-- | The arguments that ask cargo for the features a Rust package's build
-- builds its crates with, and no others.
cargoFeatureFlags :: CargoFeatures -> [Text]
cargoFeatureFlags features =
  let set :: Maybe Text -> Maybe Text
      set = \case
        Just value | not (Text.null value) -> Just value
        _ -> Nothing
      fromCargoArgs :: [Text] -> [Text]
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
        [ [Text.concat ["--features=", Text.intercalate "," (Text.words buildFeatures)] | Just buildFeatures <- [set (cargoFeaturesBuildFeatures features)]],
          ["--no-default-features" | Just _ <- [set (cargoFeaturesNoDefaultFeatures features)]],
          maybe [] (fromCargoArgs . Text.words) (cargoFeaturesExtraArgs features),
          maybe [] (fromCargoArgs . Text.words) (cargoFeaturesBuildFlags features)
        ]

-- | What cargo metadata says, with the store path of the source of each crate
-- as src, or null where that source is not in the store, such as the
-- package's own crates in the build directory, or a vendored crate whose
-- store path is not found.
withCrateSources :: CargoLayout -> JSON.Value -> IO JSON.Value
withCrateSources layout =
  let withSource :: JSON.Value -> IO JSON.Value
      withSource = \case
        JSON.Object package -> case KeyMap.lookup "manifest_path" package of
          Just (JSON.String manifest) -> do
            source <- crateSource layout manifest
            pure (JSON.Object (KeyMap.insert "src" (maybe JSON.Null JSON.String source) package))
          _ -> pure (JSON.Object package)
        other -> pure other
   in \case
        JSON.Object metadata -> case KeyMap.lookup "packages" metadata of
          Just (JSON.Array packages) -> do
            withSources <- traverse withSource packages
            pure (JSON.Object (KeyMap.insert "packages" (JSON.Array withSources) metadata))
          _ -> pure (JSON.Object metadata)
        other -> pure other

crateSource :: CargoLayout -> Text -> IO (Maybe Text)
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
  copied <- case (vendorCopy, cargoLayoutCargoDeps layout) of
    (Just copy, Just deps)
      | Just inCopy <- Text.stripPrefix (Text.concat [copy, "/"]) built ->
          real (Text.intercalate "/" [deps, inCopy])
    _ -> pure built
  found <-
    foldM
      ( \source vendor ->
          if inStore source
            then pure source
            else do
              vendored <- isDirectory (Text.intercalate "/" [vendor, name])
              if vendored then real (Text.intercalate "/" [vendor, name]) else pure source
      )
      copied
      (catMaybes [cargoLayoutCargoDeps layout, cargoLayoutCargoVendorDir layout])
  pure (if inStore found then Just found else Nothing)
