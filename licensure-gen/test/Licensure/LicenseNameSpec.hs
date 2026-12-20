{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module Licensure.LicenseNameSpec (spec) where

import Autodocodec (eitherDecodeJSONViaCodec, encodeJSONViaCodec)
import Data.Char (toLower)
import qualified Data.Text as Text
import Licensure.Gen ()
import Licensure.LicenseName
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  genValidSpec @LicenseName
  genValidSpec @ExceptionName

  describe "LicenseName" $ do
    it "is invalid as an other license spelled like a known one" $
      isValid (LicenseNameOther "MIT") `shouldBe` False

    it "is valid as an other license spelled unlike any known one" $
      isValid (LicenseNameOther "Some-License") `shouldBe` True

  describe "renderLicenseName" $ do
    it "writes a license with an exception as SPDX does" $
      map renderLicenseName [LicenseNameWith LicenseNameGPL2OrLater ExceptionNameGCC20, LicenseNameWith LicenseNameApache2 ExceptionNameLLVM]
        `shouldBe` ["GPL-2.0-or-later WITH GCC-exception-2.0", "Apache-2.0 WITH LLVM-exception"]

  describe "parseLicenseName" $ do
    it "reads back every license renderLicenseName writes" $
      forAllValid $ \license ->
        parseLicenseName (renderLicenseName license) `shouldBe` license

    it "reads a license it does not know as an other one" $
      parseLicenseName "LicenseRef-Some-Notice"
        `shouldBe` LicenseNameOther "LicenseRef-Some-Notice"

    it "reads the identifiers SPDX deprecated as the licenses they meant" $
      map parseLicenseName ["GPL-2.0", "GPL-3.0", "LGPL-2.0", "LGPL-2.1", "LGPL-3.0", "AGPL-3.0", "GPL-1.0+", "GPL-2.0+", "GPL-3.0+", "LGPL-2.0+", "LGPL-2.1+", "LGPL-3.0+"]
        `shouldBe` [LicenseNameGPL2Only, LicenseNameGPL3Only, LicenseNameLGPL2Only, LicenseNameLGPL21Only, LicenseNameLGPL3Only, LicenseNameAGPL3Only, LicenseNameGPL1OrLater, LicenseNameGPL2OrLater, LicenseNameGPL3OrLater, LicenseNameLGPL2OrLater, LicenseNameLGPL21OrLater, LicenseNameLGPL3OrLater]

    it "reads a license with an exception it knows as that license with that exception" $
      map parseLicenseName ["GPL-3.0-or-later WITH GCC-exception-3.1", "Apache-2.0 WITH LLVM-exception", "LicenseRef-Some-Notice WITH Bison-exception-2.2"]
        `shouldBe` [ LicenseNameWith LicenseNameGPL3OrLater ExceptionNameGCC31,
                     LicenseNameWith LicenseNameApache2 ExceptionNameLLVM,
                     LicenseNameWith (LicenseNameOther "LicenseRef-Some-Notice") ExceptionNameBison22
                   ]

    it "reads a license with an exception it does not know as an other license, which permits nothing until declared" $
      parseLicenseName "GPL-2.0-or-later WITH Classpath-exception-2.0"
        `shouldBe` LicenseNameOther "GPL-2.0-or-later WITH Classpath-exception-2.0"

    it "spells every known license differently" $
      map (parseLicenseName . renderLicenseName) knownLicenseNames `shouldBe` knownLicenseNames

    -- [check:tag GoldenLicenseNames]
    -- Mutation is off for the code that refers to this, because this covers
    -- every case of it.
    -- Keep it covering every case when that code changes, or turn mutation
    -- back on there.
    it "reads every license it knows, every identifier SPDX deprecated, and every exception it knows or not, as it says" $
      pureGoldenStringFile "test_resources/license-names.txt" $
        unlines
          [ concat [Text.unpack name, ": ", show (parseLicenseName name), if isValid (parseLicenseName name) then "" else " (invalid)", ", decodes as ", show (eitherDecodeJSONViaCodec @LicenseName (encodeJSONViaCodec name)), ", encodes as ", show (encodeJSONViaCodec (parseLicenseName name))]
          | name <-
              map renderLicenseName knownLicenseNames
                ++ ["GPL-2.0", "GPL-3.0", "LGPL-2.0", "LGPL-2.1", "LGPL-3.0", "AGPL-3.0", "GPL-1.0+", "GPL-2.0+", "GPL-3.0+", "LGPL-2.0+", "LGPL-2.1+", "LGPL-3.0+"]
                ++ [ "LicenseRef-Some-Notice",
                     "LicenseRef-Some-Notice WITH Bison-exception-2.2",
                     "GPL-2.0-or-later WITH Classpath-exception-2.0",
                     "GPL-2.0-or-later WITH",
                     "WITH GCC-exception-2.0"
                   ]
          ]
          ++ unlines
            [ concat ["another license spelled ", Text.unpack name, if isValid (LicenseNameOther name) then ": valid" else ": invalid"]
            | name <- map renderLicenseName knownLicenseNames ++ ["LicenseRef-Some-Notice"]
            ]

  describe "parseExceptionName" $ do
    it "reads back every exception renderExceptionName writes" $
      forAllValid $ \exception ->
        parseExceptionName (renderExceptionName exception) `shouldBe` Just exception

    it "reads no exception it does not know" $
      parseExceptionName "Classpath-exception-2.0" `shouldBe` Nothing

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
                     [LicenseNameWith LicenseNameApache2 ExceptionNameLLVM],
                     [LicenseNameUnlicense],
                     [LicenseNameZlib],
                     [LicenseNameBSL1],
                     [LicenseNameBSL1],
                     [LicenseNameMPL2],
                     [LicenseName0BSD]
                   ]

    it "takes only what follows a dot for an extension, so that a license whose name ends in MD or TXT is read" $
      map licensesNamedBy ["LICENSE-RSA-MD", "LICENSE-RSA-MD.md", "LICENSE-RSA-MD.TXT", "LICENSE-MIT.MD"]
        `shouldBe` [[LicenseNameRSAMD], [LicenseNameRSAMD], [LicenseNameRSAMD], [LicenseNameMIT]]

    it "reads either Unicode license for a file named for Unicode" $
      licensesNamedBy "LICENSE-UNICODE" `shouldBe` [LicenseNameUnicode3, LicenseNameUnicodeDFS2016]

    it "reads no license of a file named for none" $
      map licensesNamedBy ["LICENSE", "LICENSE.md", "COPYING", "COPYRIGHT", "NOTICE", "LICENSE-THIRD-PARTY", "README.md"]
        `shouldBe` [[], [], [], [], [], [], []]

    -- [check:tag GoldenLicenseFileNames]
    -- Mutation is off for the code that refers to this, because this covers
    -- every case of it.
    -- Keep it covering every case when that code changes, or turn mutation
    -- back on there.
    it "reads the licenses a file is named for, of every license it knows, and of every alias and a few licenses spelled every way" $
      pureGoldenStringFile "test_resources/license-file-names.txt" $
        unlines
          [ concat [file, ": ", unwords (map (Text.unpack . renderLicenseName) (licensesNamedBy (Text.pack file)))]
          | file <-
              [concat ["LICENSE-", Text.unpack (renderLicenseName license)] | license <- knownLicenseNames]
                ++ [ spelling
                   | spelled <- ["MIT", "Apache-2.0", "0BSD", "APACHE", "APACHE2", "APACHE-2", "BOOST", "BSL", "MPL", "UNICODE", "Apache-2.0_WITH_LLVM-exception", "THIRD-PARTY", ""],
                     spelling <-
                       [ concat ["LICENSE-", spelled],
                         concat ["LICENCE-", spelled],
                         concat ["COPYING-", spelled],
                         concat [spelled, "-LICENSE"],
                         concat [spelled, "-LICENCE"],
                         concat ["LICENSE.", spelled],
                         concat ["license-", map toLower spelled, ".md"],
                         concat ["LICENSE-", spelled, ".txt"],
                         spelled
                       ]
                   ]
          ]
