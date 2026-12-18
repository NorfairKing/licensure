{-# LANGUAGE OverloadedStrings #-}

module Licensure.Records.BootSpec (spec) where

import Licensure.Records
import Licensure.Records.Boot
import Test.Syd

spec :: Spec
spec = do
  describe "fromCabalTemplate" $
    it "fills in the versions, the name suffix and the source root that GHC's build leaves to itself" $
      fromCabalTemplate "name: ghc-boot@Suffix@\nversion: @ProjectVersionMunged@\nbuild-depends: base == @ProjectVersionForLib@\nhs-source-dirs: @SourceRoot@\nmail: me@ProjectVersion.org\n"
        `shouldBe` "name: ghc-boot\nversion: 0\nbuild-depends: base == 0\nhs-source-dirs: .\nmail: me@ProjectVersion.org\n"

  describe "confUnitName" $ do
    it "takes the name of a unit from its name field" $
      confUnitName "id: base-4.21\nname: base\nversion: 4.21\n"
        `shouldBe` Just "base"

    it "takes no name from a file without a name field, or with an empty one" $
      map confUnitName ["id: base-4.21\nversion: 4.21\n", "name:  \nid: x\n"]
        `shouldBe` [Nothing, Nothing]

  describe "bootRecord" $ do
    it "takes from every record of GHC's the files under the directory of the library, by their paths inside it, without the names of the patches" $
      bootRecord
        "libraries/base"
        [ (Record (Just ["fix.patch"]) ["libraries/base/A.hs", "libraries/based/B.hs", "rts/C.c"] (Just []), ["a", "b", "c"]),
          (Record (Just []) ["$out/bin/ghc", "libraries/base/D.hs"] (Just ["$out/bin/ghc"]), ["out", "d"])
        ]
        `shouldBe` (Record Nothing ["A.hs", "D.hs"] Nothing, ["a", "d"])

    it "takes every file for a library at the top of GHC's source" $
      bootRecord "." [(Record (Just []) ["rts/C.c"] Nothing, ["c"])]
        `shouldBe` (Record Nothing ["rts/C.c"] Nothing, ["c"])

  describe "isLicenseFileName" $
    it "takes licen[cs]e* and copying* in any case for license files" $
      map isLicenseFileName ["LICENSE", "licence.txt", "COPYING.LIB", "Copying", "README", "LICENSES-AND-MORE", "my-license"]
        `shouldBe` [True, True, True, True, False, True, False]
