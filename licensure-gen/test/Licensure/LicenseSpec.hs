{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module Licensure.LicenseSpec (spec) where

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

  describe "parseLicense" $ do
    it "reads back every license renderLicense writes" $
      forAllValid $ \license ->
        parseLicense (renderLicense license) `shouldBe` license

    it "reads a license it does not know as an other one" $
      parseLicense "LicenseRef-Some-Notice"
        `shouldBe` LicenseOther "LicenseRef-Some-Notice"

    it "reads the identifiers SPDX deprecated as the licenses they meant" $
      map parseLicense ["GPL-2.0", "GPL-3.0", "LGPL-2.0", "LGPL-2.1", "LGPL-3.0"]
        `shouldBe` [LicenseGPL2Only, LicenseGPL3Only, LicenseLGPL2Only, LicenseLGPL21Only, LicenseLGPL3Only]

    it "spells every known license differently" $
      map (parseLicense . renderLicense) knownLicenses `shouldBe` knownLicenses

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
