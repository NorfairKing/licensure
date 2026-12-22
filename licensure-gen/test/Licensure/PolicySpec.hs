{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TypeApplications #-}

module Licensure.PolicySpec (spec) where

import Autodocodec
import qualified Data.Aeson.Encode.Pretty as JSON
import qualified Data.ByteString.Lazy as LB
import qualified Data.Map.Strict as Map
import Licensure.Gen ()
import Licensure.License.Obligation (Attested (..), Obligation (..), OfProgram (..), Shown (..))
import Licensure.Policy
import Licensure.TestUtils
import Path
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
  genValidSpec @Owes
  genValidSpec @LicenseTerms
  genValidSpec @Asks

  describe "Policy" $ do
    it "reads back any value it writes" $
      forAllValid $ \policy ->
        eitherDecodeJSONViaCodec (encodeJSONViaCodec policy) `shouldBe` Right (policy :: Policy)

    it "reads a policy that says nothing as declaring nothing" $ do
      contents <- LB.readFile "test_resources/policy/says-nothing.json"
      eitherDecodeJSONViaCodec contents `shouldBe` Right (Policy Map.empty Map.empty)

    let invalidDir = [reldir|test_resources/policy/invalid|]
    let errorDir = [reldir|test_resources/policy/invalid-error|]
    scenarioDir invalidDir $ \rf -> do
      errorFile <- liftIO $ replaceExtension ".txt" (errorDir </> rf)
      it (unwords ["refuses", fromRelFile rf]) $
        goldenStringFile (fromRelFile errorFile) $ do
          contents <- LB.readFile (fromRelFile (invalidDir </> rf))
          case eitherDecodeJSONViaCodec contents of
            Left err -> pure err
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

    it "reads what an audience leaves out as what it does not receive, but for being charged, so that what permits only what is not commercial refuses" $ do
      contents <- LB.readFile "test_resources/audience/leaves-out-what-it-does-not-receive.json"
      eitherDecodeJSONViaCodec contents `shouldBe` Right recipients

    -- Such as one that does not say whether we advertise to it, nor whether it
    -- receives a consumer product, as licenses ask more of either.
    let invalidDir = [reldir|test_resources/audience/invalid|]
    let errorDir = [reldir|test_resources/audience/invalid-error|]
    scenarioDir invalidDir $ \rf -> do
      errorFile <- liftIO $ replaceExtension ".txt" (errorDir </> rf)
      it (unwords ["refuses", fromRelFile rf]) $
        goldenStringFile (fromRelFile errorFile) $ do
          contents <- LB.readFile (fromRelFile (invalidDir </> rf))
          case eitherDecodeJSONViaCodec contents of
            Left err -> pure err
            Right audience -> expectationFailure (unwords ["Expected a failure, but read:", show (audience :: Audience)])

    it "reads that an audience is owed nothing" $ do
      contents <- LB.readFile "test_resources/audience/owed-nothing.json"
      eitherDecodeJSONViaCodec contents
        `shouldBe` Right recipients {audienceOwes = OwesNothing}

    it "reads what an audience says it does not receive or do as such" $ do
      contents <- LB.readFile "test_resources/audience/receives-nothing.json"
      eitherDecodeJSONViaCodec contents
        `shouldBe` Right recipients {audienceCommercial = CommercialNone}

    it "reads that an audience receives our source and a consumer product, is a service used over a network, and is advertised it" $ do
      contents <- LB.readFile "test_resources/audience/receives-everything.json"
      eitherDecodeJSONViaCodec contents
        `shouldBe` Right
          Audience
            { audienceOwnSource = OwnSourceReceived,
              audienceDelivery = DeliveryService,
              audienceAdvertising = AdvertisingDone,
              audienceUserProduct = UserProductIncluded,
              audienceCommercial = CommercialUse,
              audienceOwes = OwesWhatLicensesAsk
            }
