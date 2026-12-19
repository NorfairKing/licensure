{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TypeApplications #-}

module Licensure.UnpackSpec (spec) where

import Autodocodec
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Licensure.Gen ()
import Licensure.Manifest
import Licensure.Unpack
import Path (relfile)
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  genValidSpec @Extraction

  describe "sourcesToUnpack" $
    it "unpacks the source of every Haskell package whole, and of every other package that can be a part, as code, in the runtime closure or used by an override, its top alone" $
      let package :: Text -> PackageKind -> Package
          package name kind =
            Package
              { packageKey = Text.concat ["/drv/", name],
                packageName = name,
                packageLinksAgainst = [],
                packagePropagates = [],
                packageCompiledInWith = [],
                packageBuiltWith = [],
                packageVersion = "1",
                packageLicenses = [],
                packageSource = Just (StorePath (Text.concat ["/nix/store/h-", name, "-src"])),
                packageSourceSubdir = Nothing,
                packageSources = [],
                packageChanges = [],
                packageOutputs = [Output "out" (StorePath (Text.concat ["/nix/store/h-", name]))],
                packageLinkedIn = LinkageNone,
                packageCompiledInto = [],
                packageOurs = OwnershipOthers,
                packageDistributed = DistributionNotGiven,
                packageKind = kind,
                packageCompiler = Nothing,
                packageDirect = DirectnessIndirect
              }
       in sourcesToUnpack
            (Set.fromList ["/drv/code", "/drv/haskell-code"])
            (Set.fromList [StorePath "/nix/store/h-shipped"])
            (Set.fromList ["used"])
            [ package "haskell-tool" PackageKindHaskell,
              package "haskell-code" PackageKindHaskell,
              package "code" PackageKindNix,
              package "shipped" PackageKindNix,
              package "used" PackageKindNix,
              package "tool" PackageKindNix,
              (package "unpacked" PackageKindNix) {packageSource = Nothing}
            ]
            `shouldBe` Unpacking
              { unpackingWhole = Set.fromList [StorePath "/nix/store/h-haskell-tool-src", StorePath "/nix/store/h-haskell-code-src"],
                unpackingTop = Set.fromList [StorePath "/nix/store/h-code-src", StorePath "/nix/store/h-shipped-src", StorePath "/nix/store/h-used-src"]
              }

  describe "namedFiles" $
    it "takes what a fulfilment names that is a file below the root of a source, and leaves out the rest" $
      namedFiles ["docs/LICENSE", "./COPYING", "docs/../LICENSE", "docs/", "/etc/passwd", ""]
        `shouldBe` [[relfile|docs/LICENSE|], [relfile|COPYING|]]

  describe "Extraction" $ do
    it "reads back any value it writes" $
      forAllValid $ \extraction ->
        eitherDecodeJSONViaCodec (encodeJSONViaCodec extraction) `shouldBe` Right (extraction :: Extraction)

    -- [check:ref ExtractionFormat]
    -- [check:tag ExtractionJson]
    -- Mutation is off for the code that refers to this, because this reads a
    -- value with every field.
    -- Keep it covering every case when that code changes, or turn mutation
    -- back on there.
    it "reads what nix/fulfil.nix writes" $
      eitherDecodeJSONViaCodec "[{\"files\":[\"doc/COPYING\"],\"src\":\"/nix/store/h-a-1.tar.gz\"}]"
        `shouldBe` Right [Extraction (StorePath "/nix/store/h-a-1.tar.gz") ["doc/COPYING"]]
