{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Licensure.Records.CargoSourcesSpec (spec) where

import qualified Data.Aeson as JSON
import qualified Data.ByteString as SB
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import Licensure.Records.CargoSources
import Licensure.Records.Store
import Path
import Path.IO (canonicalizePath, createDirLink, ensureDir, withSystemTempDir)
import Test.Syd

spec :: Spec
spec = do
  describe "nixWords" $
    it "takes the words of an attribute that is set, and none of one that is not given or empty" $
      map nixWords [Nothing, Just "", Just "1", Just "a  b"]
        `shouldBe` [Nothing, Nothing, Just ["1"], Just ["a", "b"]]

  describe "defaultFeaturesOf" $
    it "leaves out the default features where cargoBuildNoDefaultFeatures is set, as true is, and not where it is not given or empty, as false is" $
      map
        ( \value ->
            cargoFeatureFlags
              CargoFeatures
                { cargoFeaturesBuildFeatures = Nothing,
                  cargoFeaturesDefaultFeatures = defaultFeaturesOf value,
                  cargoFeaturesExtraArgs = [],
                  cargoFeaturesBuildFlags = []
                }
        )
        [Nothing, Just "", Just "1"]
        `shouldBe` [[], [], ["--no-default-features"]]

  describe "cargoFeatureFlags" $ do
    it "asks for the features that nixpkgs' buildRustPackage builds with" $
      cargoFeatureFlags
        CargoFeatures
          { cargoFeaturesBuildFeatures = Just ["a", "b"],
            cargoFeaturesDefaultFeatures = DefaultFeaturesLeftOut,
            cargoFeaturesExtraArgs = [],
            cargoFeaturesBuildFlags = []
          }
        `shouldBe` ["--features=a,b", "--no-default-features"]

    it "takes from crane's extra arguments those that choose features, and no others" $
      cargoFeatureFlags
        CargoFeatures
          { cargoFeaturesBuildFeatures = Nothing,
            cargoFeaturesDefaultFeatures = DefaultFeaturesBuilt,
            cargoFeaturesExtraArgs = Text.words "--locked -F x --features y --features=z --all-features --no-default-features --release",
            cargoFeaturesBuildFlags = []
          }
        `shouldBe` ["--features", "x", "--features", "y", "--features=z", "--all-features", "--no-default-features"]

    it "takes the features of crane's extra arguments where they follow the short flag in the same argument" $
      cargoFeatureFlags
        CargoFeatures
          { cargoFeaturesBuildFeatures = Nothing,
            cargoFeaturesDefaultFeatures = DefaultFeaturesBuilt,
            cargoFeaturesExtraArgs = Text.words "-Fx -F=y,z",
            cargoFeaturesBuildFlags = []
          }
        `shouldBe` ["--features", "x", "--features", "y,z"]

    it "takes a short flag for features with nothing after it for no features" $
      cargoFeatureFlags
        CargoFeatures
          { cargoFeaturesBuildFeatures = Nothing,
            cargoFeaturesDefaultFeatures = DefaultFeaturesBuilt,
            cargoFeaturesExtraArgs = Text.words "--locked -F",
            cargoFeaturesBuildFlags = []
          }
        `shouldBe` []

    it "asks for nothing where nothing is set, or set to nothing" $
      cargoFeatureFlags
        CargoFeatures
          { cargoFeaturesBuildFeatures = nixWords (Just ""),
            cargoFeaturesDefaultFeatures = defaultFeaturesOf (Just ""),
            cargoFeaturesExtraArgs = fromMaybe [] (nixWords (Just "")),
            cargoFeaturesBuildFlags = fromMaybe [] (nixWords (Just ""))
          }
        `shouldBe` []

    it "takes from the build flags of nixpkgs' buildRustPackage those that choose features, and no others" $
      cargoFeatureFlags
        CargoFeatures
          { cargoFeaturesBuildFeatures = Nothing,
            cargoFeaturesDefaultFeatures = DefaultFeaturesBuilt,
            cargoFeaturesExtraArgs = [],
            cargoFeaturesBuildFlags = Text.words "--bin=dotenvy --features=cli --features x -F y --all-features --no-default-features -p z"
          }
        `shouldBe` ["--features=cli", "--features", "x", "--features", "y", "--all-features", "--no-default-features"]

    it "asks for the features of both crane's extra arguments and the build flags of nixpkgs' buildRustPackage" $
      cargoFeatureFlags
        CargoFeatures
          { cargoFeaturesBuildFeatures = Nothing,
            cargoFeaturesDefaultFeatures = DefaultFeaturesBuilt,
            cargoFeaturesExtraArgs = Text.words "--features=a",
            cargoFeaturesBuildFlags = Text.words "--features=b"
          }
        `shouldBe` ["--features=a", "--features=b"]

  describe "withCrateSources" $ do
    it "takes the source of a crate in the copy of cargoDeps at the top of the build, or named as one in it, to be where cargoDeps links it to, and that of a crate of the package or of one in the store to be itself" $
      withSystemTempDir "cargo-sources" $ \tmp -> do
        dir <- canonicalizePath tmp
        let store = dir </> [reldir|store|]
        let crate = store </> [reldir|00000000000000000000000000000000-crate-1.0|]
        let other = store </> [reldir|44444444444444444444444444444444-other-1.0|]
        let deps = store </> [reldir|11111111111111111111111111111111-vendor|]
        let buildTop = dir </> [reldir|build|]
        ensureDir (crate </> [reldir|inner|])
        ensureDir other
        ensureDir deps
        createDirLink crate (deps </> [reldir|crate-1.0|])
        -- A crate in the store is its own source, whatever a vendor
        -- directory holds of its name.
        createDirLink crate (deps </> [reldir|44444444444444444444444444444444-other-1.0|])
        ensureDir (buildTop </> [reldir|vendor/crate-1.0/inner|])
        ensureDir (buildTop </> [reldir|source|])
        let text :: Path Abs t -> Text
            text = Text.dropWhileEnd (== '/') . Text.pack . toFilePath
        let package :: Text -> Path Abs File -> JSON.Value
            package name manifest = JSON.object ["name" JSON..= name, "manifest_path" JSON..= text manifest]
        let withSource :: Text -> Path Abs File -> JSON.Value -> JSON.Value
            withSource name manifest src = JSON.object ["name" JSON..= name, "manifest_path" JSON..= text manifest, "src" JSON..= src]
        let vendoredManifest = buildTop </> [relfile|vendor/crate-1.0/Cargo.toml|]
        let innerManifest = buildTop </> [relfile|vendor/crate-1.0/inner/Cargo.toml|]
        let fetchedManifest = dir </> [relfile|registry/crate-1.0/Cargo.toml|]
        let ownManifest = buildTop </> [relfile|source/Cargo.toml|]
        let storeManifest = other </> [relfile|Cargo.toml|]
        let unnamed = JSON.object ["name" JSON..= ("no-manifest" :: Text)]
        withCrateSources
          CargoLayout
            { cargoLayoutStoreDir = StoreDir (text store),
              cargoLayoutBuildTop = text buildTop,
              cargoLayoutCargoDeps = Just (text deps),
              cargoLayoutCargoVendorDir = Nothing
            }
          ( JSON.object
              [ "packages" JSON..= [package "crate" vendoredManifest, package "inner" innerManifest, package "fetched" fetchedManifest, package "own" ownManifest, package "in-store" storeManifest, unnamed, JSON.Number 3],
                "version" JSON..= (1 :: Int)
              ]
          )
          `shouldReturn` JSON.object
            [ "packages"
                JSON..= [ withSource "crate" vendoredManifest (JSON.String (text crate)),
                          withSource "inner" innerManifest (JSON.String (text (crate </> [reldir|inner|]))),
                          withSource "fetched" fetchedManifest (JSON.String (text crate)),
                          withSource "own" ownManifest JSON.Null,
                          withSource "in-store" storeManifest (JSON.String (text other)),
                          unnamed,
                          JSON.Number 3
                        ],
              "version" JSON..= (1 :: Int)
            ]

    it "takes the source of a crate to be where crane's vendor directory links its name to, and takes nothing at the top of the build for a copy of cargoDeps where that is no directory" $
      withSystemTempDir "cargo-sources" $ \tmp -> do
        dir <- canonicalizePath tmp
        let store = dir </> [reldir|store|]
        let crate = store </> [reldir|00000000000000000000000000000000-crate-1.0|]
        let vendorDir = store </> [reldir|22222222222222222222222222222222-vendor-cargo-deps|]
        let tarball = store </> [relfile|33333333333333333333333333333333-cargo-deps.tar.gz|]
        ensureDir crate
        ensureDir vendorDir
        createDirLink crate (vendorDir </> [reldir|crate-1.0|])
        SB.writeFile (fromAbsFile tarball) ""
        let text :: Path Abs t -> Text
            text = Text.dropWhileEnd (== '/') . Text.pack . toFilePath
        let manifest = text (dir </> [relfile|build/cargo-deps.tar.gz/crate-1.0/Cargo.toml|])
        let withSrc :: Maybe JSON.Value -> JSON.Value
            withSrc src = JSON.object ["packages" JSON..= [JSON.object (("manifest_path" JSON..= manifest) : maybe [] (\value -> ["src" JSON..= value]) src)]]
        let layout =
              CargoLayout
                { cargoLayoutStoreDir = StoreDir (text store),
                  cargoLayoutBuildTop = text (dir </> [reldir|build|]),
                  cargoLayoutCargoDeps = Nothing,
                  cargoLayoutCargoVendorDir = Nothing
                }
        mapM
          (`withCrateSources` withSrc Nothing)
          [ layout {cargoLayoutCargoVendorDir = Just (text vendorDir)},
            layout {cargoLayoutCargoDeps = Just (text tarball)}
          ]
          `shouldReturn` [withSrc (Just (JSON.String (text crate))), withSrc (Just JSON.Null)]

    it "leaves what is not cargo metadata with packages as it is" $
      withSystemTempDir "cargo-sources" $ \tmp -> do
        let layout =
              CargoLayout
                { cargoLayoutStoreDir = StoreDir (Text.pack (fromAbsDir tmp)),
                  cargoLayoutBuildTop = Text.pack (fromAbsDir tmp),
                  cargoLayoutCargoDeps = Nothing,
                  cargoLayoutCargoVendorDir = Nothing
                }
        let notMetadata = [JSON.String "metadata", JSON.object ["version" JSON..= (1 :: Int)], JSON.object ["packages" JSON..= JSON.Null]]
        mapM (withCrateSources layout) notMetadata `shouldReturn` notMetadata

    it "fails on a vendor directory whose path is not absolute, as no path in the store is" $
      withSystemTempDir "cargo-sources" $ \tmp ->
        withCrateSources
          CargoLayout
            { cargoLayoutStoreDir = StoreDir (Text.pack (fromAbsDir tmp)),
              cargoLayoutBuildTop = Text.pack (fromAbsDir tmp),
              cargoLayoutCargoDeps = Nothing,
              cargoLayoutCargoVendorDir = Just "vendor"
            }
          (JSON.object ["packages" JSON..= [JSON.object ["manifest_path" JSON..= ("/build/crate-1.0/Cargo.toml" :: Text)]]])
          `shouldThrow` (== userError "licensure-records: the vendored path vendor/crate-1.0 is not absolute.")
