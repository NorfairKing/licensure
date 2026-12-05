{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module Licensure.LicenseSpec (spec) where

import qualified Data.Text as Text
import Licensure.Gen ()
import Licensure.License
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  genValidSpec @License

  describe "License" $ do
    it "is invalid as an other license spelled like a known one" $
      isValid (LicenseOther "MIT") `shouldBe` False

    it "is valid as an other license spelled unlike any known one" $
      isValid (LicenseOther "Some-License") `shouldBe` True

  describe "licenseObligations" $ do
    it "knows what every known license obliges us to" $
      pureGoldenStringFile "test_resources/license-obligations.txt" $
        unlines
          [ unwords
              [ concat [Text.unpack (renderLicense license), ":"],
                if licenseObligationsNotice obligations then "notice" else "no-notice",
                if licenseObligationsSource obligations then "source" else "no-source"
              ]
          | license <- knownLicenses,
            let obligations = licenseObligations license
          ]

  describe "parseLicense" $ do
    it "reads back every license renderLicense writes" $
      forAllValid $ \license ->
        parseLicense (renderLicense license) `shouldBe` license

    it "reads a license it does not know as an other one" $
      parseLicense "LicenseRef-RPI-RC4"
        `shouldBe` LicenseOther "LicenseRef-RPI-RC4"

    it "spells every known license differently" $
      map (parseLicense . renderLicense) knownLicenses `shouldBe` knownLicenses

    it "asks for no source of a known license that asks for no notice" $
      [license | license <- knownLicenses, let obligations = licenseObligations license, licenseObligationsSource obligations, not (licenseObligationsNotice obligations)]
        `shouldBe` []

    it "asks everything of a license it does not know" $
      licenseObligations (LicenseOther "Some-License") `shouldBe` LicenseObligations True True

  describe "needsNotice" $ do
    it "asks a notice for a license that asks for one" $
      needsNotice [LicenseCC0, LicenseMIT] `shouldBe` True

    it "asks no notice for only licenses that ask for none" $
      needsNotice [LicenseCC0, License0BSD] `shouldBe` False

    it "asks no notice of nothing" $
      needsNotice [] `shouldBe` False

  describe "needsSource" $ do
    it "asks for the source under a license that asks for it" $
      needsSource [LicenseMIT, LicenseGPL3Only] `shouldBe` True

    it "asks for no source under only licenses that ask for none" $
      needsSource [LicenseMIT, LicenseCC0] `shouldBe` False

    it "asks for the source without a license" $
      needsSource [] `shouldBe` True

  describe "licensesNamedBy" $ do
    it "reads the license a license file is named for, before or after the word license, without its extension" $
      map
        licensesNamedBy
        [ "LICENSE-MIT",
          "LICENCE-MIT",
          "COPYING-MIT",
          "MIT-LICENSE",
          "MIT-LICENCE",
          "LICENSE.MIT",
          "LICENSE-MIT.md",
          "LICENSE-MIT.txt",
          "license-mit",
          "LICENSE-APACHE",
          "LICENSE-APACHE2",
          "LICENSE-APACHE-2",
          "LICENSE-Apache-2.0",
          "LICENSE-Apache-2.0_WITH_LLVM-exception",
          "UNLICENSE",
          "LICENSE-ZLIB",
          "LICENSE-BOOST",
          "LICENSE-BSL",
          "LICENSE-MPL",
          "LICENSE-0BSD"
        ]
        `shouldBe` [ [LicenseMIT],
                     [LicenseMIT],
                     [LicenseMIT],
                     [LicenseMIT],
                     [LicenseMIT],
                     [LicenseMIT],
                     [LicenseMIT],
                     [LicenseMIT],
                     [LicenseMIT],
                     [LicenseApache2],
                     [LicenseApache2],
                     [LicenseApache2],
                     [LicenseApache2],
                     [LicenseApache2WithLLVMException],
                     [LicenseUnlicense],
                     [LicenseZlib],
                     [LicenseBSL1],
                     [LicenseBSL1],
                     [LicenseMPL2],
                     [License0BSD]
                   ]

    it "reads either Unicode license for a file named for Unicode" $
      licensesNamedBy "LICENSE-UNICODE" `shouldBe` [LicenseUnicode3, LicenseUnicodeDFS2016]

    it "reads no license of a file named for none" $
      map licensesNamedBy ["LICENSE", "LICENSE.md", "COPYING", "COPYRIGHT", "NOTICE", "LICENSE-THIRD-PARTY", "README.md"]
        `shouldBe` [[], [], [], [], [], [], []]
