{-# LANGUAGE OverloadedStrings #-}

module Licensure.Records.CargoSourcesSpec (spec) where

import Licensure.Records.CargoSources
import Test.Syd

spec :: Spec
spec =
  describe "cargoFeatureFlags" $ do
    it "asks for the features that nixpkgs' buildRustPackage builds with" $
      cargoFeatureFlags
        CargoFeatures
          { cargoFeaturesBuildFeatures = Just "a  b",
            cargoFeaturesNoDefaultFeatures = Just "1",
            cargoFeaturesExtraArgs = Nothing,
            cargoFeaturesBuildFlags = Nothing
          }
        `shouldBe` ["--features=a,b", "--no-default-features"]

    it "takes from crane's extra arguments those that choose features, and no others" $
      cargoFeatureFlags
        CargoFeatures
          { cargoFeaturesBuildFeatures = Nothing,
            cargoFeaturesNoDefaultFeatures = Nothing,
            cargoFeaturesExtraArgs = Just "--locked -F x --features y --features=z --all-features --no-default-features --release",
            cargoFeaturesBuildFlags = Nothing
          }
        `shouldBe` ["--features", "x", "--features", "y", "--features=z", "--all-features", "--no-default-features"]

    it "takes the features of crane's extra arguments where they follow the short flag in the same argument" $
      cargoFeatureFlags
        CargoFeatures
          { cargoFeaturesBuildFeatures = Nothing,
            cargoFeaturesNoDefaultFeatures = Nothing,
            cargoFeaturesExtraArgs = Just "-Fx -F=y,z",
            cargoFeaturesBuildFlags = Nothing
          }
        `shouldBe` ["--features", "x", "--features", "y,z"]

    it "asks for nothing where nothing is set, or set to nothing" $
      cargoFeatureFlags
        CargoFeatures
          { cargoFeaturesBuildFeatures = Just "",
            cargoFeaturesNoDefaultFeatures = Just "",
            cargoFeaturesExtraArgs = Just "",
            cargoFeaturesBuildFlags = Just ""
          }
        `shouldBe` []

    it "takes from the build flags of nixpkgs' buildRustPackage those that choose features, and no others" $
      cargoFeatureFlags
        CargoFeatures
          { cargoFeaturesBuildFeatures = Nothing,
            cargoFeaturesNoDefaultFeatures = Nothing,
            cargoFeaturesExtraArgs = Nothing,
            cargoFeaturesBuildFlags = Just "--bin=dotenvy --features=cli --features x -F y --all-features --no-default-features -p z"
          }
        `shouldBe` ["--features=cli", "--features", "x", "--features", "y", "--all-features", "--no-default-features"]

    it "asks for the features of both crane's extra arguments and the build flags of nixpkgs' buildRustPackage" $
      cargoFeatureFlags
        CargoFeatures
          { cargoFeaturesBuildFeatures = Nothing,
            cargoFeaturesNoDefaultFeatures = Nothing,
            cargoFeaturesExtraArgs = Just "--features=a",
            cargoFeaturesBuildFlags = Just "--features=b"
          }
        `shouldBe` ["--features=a", "--features=b"]
