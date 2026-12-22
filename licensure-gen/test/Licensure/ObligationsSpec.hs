{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module Licensure.ObligationsSpec (spec) where

import Autodocodec
import qualified Data.Aeson.Encode.Pretty as JSON
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as Map
import Licensure
import Licensure.Gen ()
import Licensure.License (Form (..), Obligation (..), Shown (..), Sourced (..))
import Licensure.Manifest (StorePath (..), StoreSource (..))
import Licensure.Obligations
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  genValidSpec @Obligations
  genValidSpec @OwedPart
  genValidSpec @OwedVendored
  genValidSpec @Overridden
  genValidSpec @OverriddenWhat

  describe "OverriddenWhat" $
    -- [check:tag GoldenOverriddenWhat]
    -- This spells every value, and reads each back.
    -- Keep it covering every value when the type changes.
    it "spells everything an override can decide as the key of the override that says it, and reads each back" $
      pureGoldenStringFile "test_resources/overridden-what.txt" $
        unlines
          [ unwords
              [ concat [show what, ":"],
                show (encodeJSONViaCodec what),
                "reads back as",
                show (eitherDecodeJSONViaCodec (encodeJSONViaCodec what) `asTypeOf` Right what)
              ]
          | what <-
              [ OverriddenWhatLicenses,
                OverriddenWhatChoice,
                OverriddenWhatCSources,
                OverriddenWhatVendored,
                OverriddenWhatUse,
                OverriddenWhatForm,
                OverriddenWhatOpaque,
                OverriddenWhatObligationsNotice,
                OverriddenWhatObligationsSource,
                OverriddenWhatObligationsNetworkSource
              ]
          ]

  describe "Obligations" $ do
    it "reads back any value it writes" $
      forAllValid $ \value ->
        eitherDecodeJSONViaCodec (encodeJSONViaCodec value) `shouldBe` Right (value :: Obligations)

    let obligations =
          Obligations
            [ OwedPart
                { owedPartName = "hashable",
                  owedPartKind = PartKindHaskell,
                  owedPartActs = ["cache", "release"],
                  owedPartVersion = "1.5",
                  owedPartUse = SectionStatic,
                  owedPartForm = FormObject,
                  owedPartLicenses = [LicenseNameBSD3Clause],
                  owedPartChosenFrom = Nothing,
                  owedPartSource = Just (StorePath "/nix/store/h-hashable-1.5.tar.gz"),
                  owedPartSources = [],
                  owedPartOwedTo = Map.singleton "recipients" [ObligationShown ShownNotice],
                  owedPartChanges = [],
                  owedPartVendored = [OwedVendored "xxHash" [LicenseNameBSD2Clause] [] (Map.singleton "recipients" [ObligationShown ShownNotice])],
                  owedPartLaterVersions = [],
                  owedPartOverridden = [Overridden OverriddenWhatCSources Nothing]
                },
              OwedPart
                { owedPartName = "glibc",
                  owedPartKind = PartKindOther,
                  owedPartActs = ["release"],
                  owedPartVersion = "2.42",
                  owedPartUse = SectionDynamic,
                  owedPartForm = FormObject,
                  owedPartLicenses = [LicenseNameLGPL21OrLater],
                  owedPartChosenFrom = Nothing,
                  owedPartSource = Just (StorePath "/nix/store/h-glibc-2.42.tar.xz"),
                  owedPartSources = [StoreSource (StorePath "/nix/store/h-glibc-2.42.tar.xz") (Just (SourceOriginFetched (Fetched (SourceUrl "https://ftpmirror.gnu.org/glibc/glibc-2.42.tar.xz" :| []) (Just (SourceHash "sha256-0VbVTzMw6sKdEvLlxbIvLR4yy2B1N+1MPXkFz49SOgQ=")) Nothing Nothing))) Nothing],
                  owedPartOwedTo = Map.fromList [("self-hosters", [ObligationShown ShownNotice, ObligationShown ShownChangesDated, ObligationShown ShownChangedFiles, ObligationSourced SourcedSource]), ("users", [ObligationShown ShownNotice, ObligationShown ShownChangesDated, ObligationShown ShownChangedFiles])],
                  owedPartChanges = [StorePath "/nix/store/h-glibc-changes"],
                  owedPartVendored = [OwedVendored "gnulib" [LicenseNameLGPL21OrLater] [LicenseNameLGPL3Only] (Map.singleton "users" [ObligationShown ShownNotice])],
                  owedPartLaterVersions = [LicenseNameLGPL3Only],
                  owedPartOverridden = [Overridden OverriddenWhatObligationsSource (Just "The source is offered in writing.")]
                },
              OwedPart
                { owedPartName = "memchr",
                  owedPartKind = PartKindRust,
                  owedPartActs = [],
                  owedPartVersion = "2.8.1",
                  owedPartUse = SectionStatic,
                  owedPartForm = FormObject,
                  owedPartLicenses = [LicenseNameUnlicense],
                  owedPartChosenFrom = Just (ExpressionOr (ExpressionLeaf LicenseNameUnlicense) (ExpressionLeaf LicenseNameMIT :| [])),
                  owedPartSource = Just (StorePath "/nix/store/h-memchr-2.8.1"),
                  owedPartSources = [StoreSource (StorePath "/nix/store/h-memchr-2.8.1") Nothing Nothing],
                  owedPartOwedTo = Map.empty,
                  owedPartChanges = [],
                  owedPartVendored = [],
                  owedPartLaterVersions = [],
                  owedPartOverridden = []
                }
            ]
    -- [check:ref ObligationsFormat]
    -- [check:tag GoldenObligationsJson]
    -- Mutation is off for the code that refers to this, because this
    -- writes a value with every field, and every value reads back as
    -- written.
    -- Keep it covering every case when that code changes, or turn mutation
    -- back on there.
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
