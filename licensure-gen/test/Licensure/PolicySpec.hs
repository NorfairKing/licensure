{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module Licensure.PolicySpec (spec) where

import Autodocodec
import qualified Data.Aeson.Encode.Pretty as JSON
import qualified Data.Map.Strict as Map
import Licensure.Gen ()
import Licensure.Policy
import Licensure.TestUtils
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  genValidSpec @Policy
  genValidSpec @Audience
  genValidSpec @Binaries
  genValidSpec @OwnSource
  genValidSpec @Network
  genValidSpec @Advertising
  genValidSpec @UserProduct
  genValidSpec @Declared
  genValidSpec @LicenseTerms
  genValidSpec @Asks

  describe "Policy" $ do
    it "reads back any value it writes" $
      forAllValid $ \policy ->
        eitherDecodeJSONViaCodec (encodeJSONViaCodec policy) `shouldBe` Right (policy :: Policy)

    it "is invalid without an audience" $
      isValid (Policy Map.empty (Declared Nothing Nothing Nothing Nothing) Map.empty) `shouldBe` False

    it "is read only with an audience" $
      case eitherDecodeJSONViaCodec "{\"audiences\":{}}" of
        Left _ -> pure ()
        Right policy -> expectationFailure (unwords ["Expected a failure, but read:", show (policy :: Policy)])

    it "is read only with audiences that receive, use or are advertised something, which a misspelling leaves none of" $
      case eitherDecodeJSONViaCodec "{\"audiences\":{\"customers\":{\"binary\":true}}}" of
        Left _ -> pure ()
        Right policy -> expectationFailure (unwords ["Expected a failure, but read:", show (policy :: Policy)])

    it "reads what an audience leaves out as what it does not receive or do" $
      eitherDecodeJSONViaCodec "{\"audiences\":{\"users\":{\"network\":true}}}"
        `shouldBe` Right
          ( Policy
              { policyAudiences =
                  Map.singleton
                    "users"
                    recipients
                      { audienceBinaries = BinariesWithheld,
                        audienceNetwork = NetworkInteraction
                      },
                policyDeclared = Declared Nothing Nothing Nothing Nothing,
                policyLicenses = Map.empty
              }
          )

    it "writes a policy as it always has" $
      pureGoldenLazyByteStringFile "test_resources/policy/example.json" $
        JSON.encodePretty'
          JSON.defConfig
            { JSON.confIndent = JSON.Spaces 2,
              JSON.confCompare = compare,
              JSON.confTrailingNewline = True
            }
          ( toJSONViaCodec
              Policy
                { policyAudiences =
                    Map.fromList
                      [ ( "self-hosters",
                          recipients
                            { audienceOwnSource = OwnSourceReceived,
                              audienceAdvertising = AdvertisingDone,
                              audienceUserProduct = UserProductIncluded
                            }
                        ),
                        ( "users",
                          recipients
                            { audienceBinaries = BinariesWithheld,
                              audienceNetwork = NetworkInteraction
                            }
                        )
                      ],
                  policyDeclared =
                    Declared
                      { declaredAdvertisingAcknowledgement = Just "Our advertising acknowledges what it mentions.",
                        declaredInstallationInformation = Just "We publish how to install a modified version.",
                        declaredModificationPermitted = Just "Our terms permit modifying it for one's own use, and reverse engineering to debug that.",
                        declaredRelinkable = Just "We give them its object files."
                      },
                  policyLicenses = Map.singleton "LicenseRef-Notice" (LicenseTerms AsksNotice "It asks that its notice be kept.")
                }
          )
