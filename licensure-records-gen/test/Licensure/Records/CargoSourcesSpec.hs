{-# LANGUAGE OverloadedStrings #-}

module Licensure.Records.CargoSourcesSpec (spec) where

import Data.Maybe (fromMaybe)
import qualified Data.Text as Text
import Licensure.Records.CargoSources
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
