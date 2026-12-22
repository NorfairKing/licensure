{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TypeApplications #-}

module Licensure.FulfilmentsSpec (spec) where

import Autodocodec
import qualified Data.Aeson.Encode.Pretty as JSON
import qualified Data.ByteString.Lazy as LB
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as Map
import Data.Time.Calendar (fromGregorian)
import Licensure
import Licensure.Fulfilments
import Licensure.Gen ()
import Licensure.Manifest (StorePath (..), StoreSource (..))
import Licensure.TestUtils
import Path
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  genValidSpec @Fulfilments
  genValidSpec @Fulfilment
  genValidSpec @VendoredFulfilment
  genValidSpec @VendoredNotice
  genValidSpec @SourcesFulfilment

  describe "Fulfilments" $ do
    it "reads back any value it writes" $
      forAllValid $ \value ->
        eitherDecodeJSONViaCodec (encodeJSONViaCodec value) `shouldBe` Right (value :: Fulfilments)

    let fulfilments =
          emptyFulfilments
            { fulfilmentsParts =
                Map.fromList
                  [ ( "zstd",
                      emptyFulfilment
                        { fulfilmentVersions = Just ["1.5.7"],
                          fulfilmentLicenseFiles = Just ["LICENSE"]
                        }
                    ),
                    ("bulma", emptyFulfilment {fulfilmentText = Just (StorePath "/nix/store/h-bulma-LICENSE")}),
                    ( "libfoo",
                      emptyFulfilment
                        { fulfilmentSources = Just (SourcesFulfilment (Just [StoreSource (StorePath "/nix/store/h-libfoo-src") Nothing Nothing, StoreSource (StorePath "/nix/store/h-libfoo-1.tar.gz") (Just (SourceOriginFetched (Fetched (SourceUrl "https://example.org/libfoo-1.tar.gz" :| []) Nothing Nothing Nothing))) Nothing]) (Map.singleton "libfoo-src" (SourceOriginGit (GitCheckout (SourceUrl "https://example.org/libfoo.git") (Revision "v1") Nothing Nothing))) "nixpkgs names none."),
                          fulfilmentExcludedLicenseFiles = ["COPYING"],
                          fulfilmentReason = Just "nixpkgs names none."
                        }
                    ),
                    ("hashable", emptyFulfilment {fulfilmentVendored = Map.fromList [("xxHash", VendoredFulfilment [[relfile|LICENSE.xxhash|]] [[relfile|xxHash/xxhash.h|]] [LicenseNameBSD2Clause] [] VendoredNoticeSeparate)]}),
                    ("cmark", emptyFulfilment {fulfilmentVendored = Map.fromList [("libcmark", emptyVendoredFulfilment {vendoredFulfilmentInPartLicenseFiles = VendoredNoticeInPartLicenseFiles}), ("houdini", emptyVendoredFulfilment {vendoredFulfilmentTexts = [StorePath "/nix/store/h-houdini-COPYING"]})]})
                  ],
              fulfilmentsActs = Map.singleton "release" (Map.singleton "zstd" emptyFulfilment {fulfilmentLicenseFiles = Just ["COPYING"]}),
              fulfilmentsKnown = Map.fromList [("glibc", emptyFulfilment {fulfilmentLicenseFiles = Just ["COPYING.LIB", "LICENSES"]})],
              fulfilmentsModificationDate = Just (ChangesDate (fromGregorian 2026 11 30)),
              fulfilmentsMirrors = Map.singleton "gnu" [SourceUrl "https://ftpmirror.gnu.org/", SourceUrl "https://ftp.gnu.org/pub/gnu/"],
              fulfilmentsPatchNormalisation = "filterdiff --clean \"$out\"\n"
            }
    -- [check:ref FulfilmentsFormat]
    -- [check:tag GoldenFulfilmentsJson]
    -- Mutation is off for the code that refers to this, because this
    -- writes a value with every field, and every value reads back as
    -- written.
    -- Keep it covering every case when that code changes, or turn mutation
    -- back on there.
    it "writes fulfilments as nix/fulfil.nix does" $
      pureGoldenLazyByteStringFile "test_resources/fulfilments/full.json" $
        JSON.encodePretty'
          JSON.defConfig
            { JSON.confIndent = JSON.Spaces 2,
              JSON.confCompare = compare,
              JSON.confTrailingNewline = True
            }
          (toJSONViaCodec fulfilments)

    it "reads back what it writes" $
      eitherDecodeJSONViaCodec (encodeJSONViaCodec fulfilments) `shouldBe` Right fulfilments

    let invalidDir = [reldir|test_resources/fulfilments-invalid|]
    let errorDir = [reldir|test_resources/fulfilments-invalid-error|]
    scenarioDir invalidDir $ \rf -> do
      errorFile <- liftIO $ replaceExtension ".txt" (errorDir </> rf)
      it (unwords ["refuses", fromRelFile rf]) $
        goldenStringFile (fromRelFile errorFile) $ do
          contents <- LB.readFile (fromRelFile (invalidDir </> rf))
          case eitherDecodeJSONViaCodec contents of
            Left err -> pure err
            Right parsed -> expectationFailure (unwords ["Expected a failure, but read:", show (parsed :: Fulfilments)])
