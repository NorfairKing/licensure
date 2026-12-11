{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module Licensure.ObligationsSpec (spec) where

import Autodocodec
import qualified Data.Aeson.Encode.Pretty as JSON
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as Map
import Licensure
import Licensure.Gen ()
import Licensure.License (Obligation (..))
import Licensure.Manifest (StorePath (..))
import Licensure.Obligations
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  genValidSpec @Obligations
  genValidSpec @OwedPart
  genValidSpec @Owed
  genValidSpec @OwedVendored
  genValidSpec @Overridden

  describe "Obligations" $ do
    it "reads back any value it writes" $
      forAllValid $ \value ->
        eitherDecodeJSONViaCodec (encodeJSONViaCodec value) `shouldBe` Right (value :: Obligations)

    let obligations =
          Obligations
            [ OwedPart
                { owedPartName = "hashable",
                  owedPartVersion = "1.5",
                  owedPartUse = SectionStatic,
                  owedPartLicenses = [LicenseNameBSD3Clause],
                  owedPartChosenFrom = Nothing,
                  owedPartSource = Just (StorePath "/nix/store/h-hashable-1.5.tar.gz"),
                  owedPartSources = [],
                  owedPartOwed = Owed True False,
                  owedPartOwedTo = Map.singleton "recipients" [ObligationNotice],
                  owedPartVendored = [OwedVendored "xxHash" [LicenseNameBSD2Clause] True (Map.singleton "recipients" [ObligationNotice])],
                  owedPartOverridden = [Overridden "cSources" Nothing]
                },
              OwedPart
                { owedPartName = "glibc",
                  owedPartVersion = "2.42",
                  owedPartUse = SectionDynamic,
                  owedPartLicenses = [LicenseNameLGPL21OrLater],
                  owedPartChosenFrom = Nothing,
                  owedPartSource = Just (StorePath "/nix/store/h-glibc-2.42.tar.xz"),
                  owedPartSources = [StorePath "/nix/store/h-glibc-2.42.tar.xz"],
                  owedPartOwed = Owed True False,
                  owedPartOwedTo = Map.fromList [("self-hosters", [ObligationNotice, ObligationSource]), ("users", [ObligationNotice])],
                  owedPartVendored = [],
                  owedPartOverridden = [Overridden "obligations.source" (Just "The source is offered in writing.")]
                },
              OwedPart
                { owedPartName = "memchr",
                  owedPartVersion = "2.8.1",
                  owedPartUse = SectionStatic,
                  owedPartLicenses = [LicenseNameUnlicense],
                  owedPartChosenFrom = Just (ExpressionOr (ExpressionLeaf LicenseNameUnlicense) (ExpressionLeaf LicenseNameMIT :| [])),
                  owedPartSource = Just (StorePath "/nix/store/h-memchr-2.8.1"),
                  owedPartSources = [StorePath "/nix/store/h-memchr-2.8.1"],
                  owedPartOwed = Owed False False,
                  owedPartOwedTo = Map.empty,
                  owedPartVendored = [],
                  owedPartOverridden = []
                }
            ]
    -- [check:ref ObligationsFormat]
    it "writes obligations as it always has" $
      pureGoldenLazyByteStringFile "test_resources/obligations/example.json" $
        JSON.encodePretty'
          JSON.defConfig
            { JSON.confIndent = JSON.Spaces 2,
              JSON.confCompare = compare,
              JSON.confTrailingNewline = True
            }
          (toJSONViaCodec obligations)

    it "reads back what it writes" $
      eitherDecodeJSONViaCodec (encodeJSONViaCodec obligations) `shouldBe` Right obligations
