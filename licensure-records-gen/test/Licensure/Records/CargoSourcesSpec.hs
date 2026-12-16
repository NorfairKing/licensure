{-# LANGUAGE OverloadedStrings #-}

module Licensure.Records.CargoSourcesSpec (spec) where

import Licensure.Records.CargoSources
import Test.Syd

spec :: Spec
spec =
  describe "cargoFeatureFlags" $ do
    it "asks for the features that nixpkgs' buildRustPackage builds with" $
      cargoFeatureFlags (CargoFeatures (Just "a  b") (Just "1") Nothing)
        `shouldBe` ["--features=a,b", "--no-default-features"]

    it "takes from crane's extra arguments those that choose features, and no others" $
      cargoFeatureFlags (CargoFeatures Nothing Nothing (Just "--locked -F x --features y --features=z --all-features --no-default-features --release"))
        `shouldBe` ["--features", "x", "--features", "y", "--features=z", "--all-features", "--no-default-features"]

    it "asks for nothing where nothing is set, or set to nothing" $
      cargoFeatureFlags (CargoFeatures (Just "") (Just "") (Just ""))
        `shouldBe` []
