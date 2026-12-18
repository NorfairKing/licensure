{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Where the source of each crate that cargo metadata lists is in the store,
-- as a Rust package's build lays out the crates it vendors: in a store path
-- of its own, which the vendor directory links to, or in the vendor directory
-- that nixpkgs' cargoSetupHook copies into the top of the build, under its
-- name.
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
import Path
import Path.IO (canonicalizePath, doesDirExist)

-- | Where a Rust package's build keeps the crates it vendors.
data CargoLayout = CargoLayout
  { -- | The top of the build.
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
    cargoFeaturesExtraArgs :: !(Maybe Text)
  }

-- | The arguments that ask cargo for the features a Rust package's build
-- builds its crates with, and no others.
cargoFeatureFlags :: CargoFeatures -> [Text]
cargoFeatureFlags features =
  let set :: Maybe Text -> Maybe Text
      set = \case
        Just value | not (Text.null value) -> Just value
        _ -> Nothing
      fromExtraArgs :: [Text] -> [Text]
      fromExtraArgs = \case
        flag : value : rest | flag `elem` ["--features", "-F"] -> "--features" : value : fromExtraArgs rest
        flag : rest
          | "--features=" `Text.isPrefixOf` flag || flag `elem` ["--all-features", "--no-default-features"] -> flag : fromExtraArgs rest
          -- Cargo takes the value of a short flag in the same argument, with
          -- or without an equals sign.
          | Just attached <- Text.stripPrefix "-F" flag, not (Text.null attached) -> "--features" : fromMaybe attached (Text.stripPrefix "=" attached) : fromExtraArgs rest
          | otherwise -> fromExtraArgs rest
        [] -> []
   in concat
        [ [Text.concat ["--features=", Text.intercalate "," (Text.words buildFeatures)] | Just buildFeatures <- [set (cargoFeaturesBuildFeatures features)]],
          ["--no-default-features" | Just _ <- [set (cargoFeaturesNoDefaultFeatures features)]],
          maybe [] (fromExtraArgs . Text.words) (set (cargoFeaturesExtraArgs features))
        ]

-- | What cargo metadata says, with the store path of the source of each crate
-- as src, or null for one whose source is left in the build, as a crate from
-- a registry or a git repository whose source licensure does not find.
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
      inStore = Text.isPrefixOf "/nix/store/"
  -- What realpath says of a directory, or the path itself where it is none.
  let real :: Text -> IO Text
      real path = case parseAbsDir (Text.unpack path) of
        Nothing -> pure path
        Just found -> Text.dropWhileEnd (== '/') . Text.pack . toFilePath <$> canonicalizePath found
  let isDirectory :: Text -> IO Bool
      isDirectory path = maybe (pure False) doesDirExist (parseAbsDir (Text.unpack path))
  built <- real dir
  vendorCopy <- case cargoLayoutCargoDeps layout of
    Nothing -> pure Nothing
    Just deps -> do
      isDeps <- isDirectory deps
      pure (if isDeps then Just (Text.intercalate "/" [cargoLayoutBuildTop layout, Text.drop 33 (Text.takeWhileEnd (/= '/') deps)]) else Nothing)
  copied <- case (vendorCopy, cargoLayoutCargoDeps layout) of
    (Just copy, Just deps)
      | not (inStore built),
        Just inCopy <- Text.stripPrefix (Text.concat [copy, "/"]) built ->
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
