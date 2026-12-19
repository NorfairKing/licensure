{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module Licensure.PolicySpec (spec) where

import Autodocodec
import qualified Data.Aeson.Encode.Pretty as JSON
import qualified Data.Map.Strict as Map
import Licensure.Gen ()
import Licensure.License.Obligation (Attested (..), Obligation (..), OfProgram (..), Shown (..))
import Licensure.Policy
import Licensure.TestUtils
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  genValidSpec @Policy
  genValidSpec @Audience
  genValidSpec @Delivery
  genValidSpec @OwnSource
  genValidSpec @Network
  genValidSpec @Advertising
  genValidSpec @UserProduct
  genValidSpec @Commercial
  genValidSpec @LicenseTerms
  genValidSpec @Asks

  describe "Policy" $ do
    it "reads back any value it writes" $
      forAllValid $ \policy ->
        eitherDecodeJSONViaCodec (encodeJSONViaCodec policy) `shouldBe` Right (policy :: Policy)

    it "reads a policy that says nothing as declaring nothing" $
      eitherDecodeJSONViaCodec "{}" `shouldBe` Right (Policy Map.empty Map.empty)

    it "refuses a declaration of what no obligation needs, which a misspelling makes" $
      case eitherDecodeJSONViaCodec "{\"declared\":{\"relinkabel\":\"We give them its object files.\"}}" of
        Left err -> err `shouldBe` "Error in $.declared: policy.declared.relinkabel: it names no obligation that a declaration can meet."
        Right policy -> expectationFailure (unwords ["Expected a failure, but read:", show (policy :: Policy)])

    it "is invalid with a declaration of what no declaration can meet" $
      isValid
        Policy
          { policyDeclared = Map.singleton (ObligationShown ShownNotice) "We show it.",
            policyLicenseTerms = Map.empty
          }
        `shouldBe` False

    -- [check:tag GoldenPolicyJson]
    -- Mutation is off for the code that refers to this, because this
    -- writes a value with every field, and every value reads back as
    -- written.
    -- Keep it covering every case when that code changes, or turn mutation
    -- back on there.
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
                { policyDeclared =
                    Map.fromList
                      [ (ObligationAttested AttestedAdvertisingAcknowledgement, "Our advertising acknowledges what it mentions."),
                        (ObligationAttested AttestedInstallationInformation, "We publish how to install a modified version."),
                        (ObligationOfProgram OfProgramModificationPermitted, "Our terms permit modifying it for one's own use, and reverse engineering to debug that."),
                        (ObligationOfProgram OfProgramRelinkable, "We give them its object files.")
                      ],
                  policyLicenseTerms = Map.singleton "LicenseRef-Notice" (LicenseTerms AsksNotice "It asks that its notice be kept.")
                }
          )

  describe "Audience" $ do
    it "reads back any value it writes" $
      forAllValid $ \audience ->
        eitherDecodeJSONViaCodec (encodeJSONViaCodec audience) `shouldBe` Right (audience :: Audience)

    it "reads what an audience leaves out as what it does not receive, but for being charged, so that what permits only what is not commercial refuses" $
      eitherDecodeJSONViaCodec "{\"advertising\":false,\"userProduct\":false}" `shouldBe` Right recipients

    it "refuses an audience that does not say whether we advertise to it, nor whether it receives a consumer product, as licenses ask more of either" $
      map
        ( ( \case
              Left err -> err
              Right audience -> show (audience :: Audience)
          )
            . eitherDecodeJSONViaCodec
        )
        ["{\"userProduct\":false}", "{\"advertising\":false}"]
        `shouldBe` ["Error in $: key \"advertising\" not found", "Error in $: key \"userProduct\" not found"]

    it "reads what an audience says it does not receive or do as such" $
      eitherDecodeJSONViaCodec "{\"ourSource\":false,\"advertising\":false,\"userProduct\":false,\"commercial\":false}"
        `shouldBe` Right recipients {audienceCommercial = CommercialNone}

    it "reads that an audience receives our source and a consumer product, is a service used over a network, and is advertised it" $
      eitherDecodeJSONViaCodec "{\"ourSource\":true,\"delivery\":\"service\",\"advertising\":true,\"userProduct\":true,\"commercial\":true}"
        `shouldBe` Right
          Audience
            { audienceOwnSource = OwnSourceReceived,
              audienceDelivery = DeliveryService,
              audienceAdvertising = AdvertisingDone,
              audienceUserProduct = UserProductIncluded,
              audienceCommercial = CommercialUse
            }
