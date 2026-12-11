{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module Licensure.LicenseNameSpec (spec) where

import Licensure.Gen ()
import Licensure.LicenseName
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  genValidSpec @LicenseName

  describe "License" $ do
    it "is invalid as an other license spelled like a known one" $
      isValid (LicenseNameOther "MIT") `shouldBe` False

    it "is valid as an other license spelled unlike any known one" $
      isValid (LicenseNameOther "Some-License") `shouldBe` True

  describe "parseLicenseName" $ do
    it "reads back every license renderLicenseName writes" $
      forAllValid $ \license ->
        parseLicenseName (renderLicenseName license) `shouldBe` license

    it "reads a license it does not know as an other one" $
      parseLicenseName "LicenseRef-Some-Notice"
        `shouldBe` LicenseNameOther "LicenseRef-Some-Notice"

    it "reads the identifiers SPDX deprecated as the licenses they meant" $
      map parseLicenseName ["GPL-2.0", "GPL-3.0", "LGPL-2.0", "LGPL-2.1", "LGPL-3.0"]
        `shouldBe` [LicenseNameGPL2Only, LicenseNameGPL3Only, LicenseNameLGPL2Only, LicenseNameLGPL21Only, LicenseNameLGPL3Only]

    it "spells every known license differently" $
      map (parseLicenseName . renderLicenseName) knownLicenseNames `shouldBe` knownLicenseNames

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
        `shouldBe` [ [LicenseNameMIT],
                     [LicenseNameMIT],
                     [LicenseNameMIT],
                     [LicenseNameMIT],
                     [LicenseNameMIT],
                     [LicenseNameMIT],
                     [LicenseNameMIT],
                     [LicenseNameMIT],
                     [LicenseNameMIT],
                     [LicenseNameApache2],
                     [LicenseNameApache2],
                     [LicenseNameApache2],
                     [LicenseNameApache2],
                     [LicenseNameApache2WithLLVMException],
                     [LicenseNameUnlicense],
                     [LicenseNameZlib],
                     [LicenseNameBSL1],
                     [LicenseNameBSL1],
                     [LicenseNameMPL2],
                     [LicenseName0BSD]
                   ]

    it "reads either Unicode license for a file named for Unicode" $
      licensesNamedBy "LICENSE-UNICODE" `shouldBe` [LicenseNameUnicode3, LicenseNameUnicodeDFS2016]

    it "reads no license of a file named for none" $
      map licensesNamedBy ["LICENSE", "LICENSE.md", "COPYING", "COPYRIGHT", "NOTICE", "LICENSE-THIRD-PARTY", "README.md"]
        `shouldBe` [[], [], [], [], [], [], []]
