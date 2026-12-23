{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TypeApplications #-}

module Licensure.PolicySpec (spec) where

import Autodocodec
import qualified Data.Aeson.Encode.Pretty as JSON
import qualified Data.ByteString.Lazy as LB
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import qualified Data.Text as Text
import Licensure.Gen ()
import Licensure.License.Obligation (Attested (..), Obligation (..), OfProgram (..), Shown (..), renderObligation)
import Licensure.Policy
import Licensure.TestUtils
import Path
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  genValidSpec @Policy
  genValidSpec @Setting
  genValidSpec @Claim
  genValidSpec @Stated
  genValidSpec @RuntimeNotices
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

    it "reads a policy that says nothing as stating nothing" $ do
      contents <- LB.readFile "test_resources/policy/says-nothing.json"
      eitherDecodeJSONViaCodec contents `shouldBe` Right emptyPolicy

    it "reads each claim as whether the obligation it bears on is met, as its name says" $ do
      contents <- LB.readFile "test_resources/policy/states-every-fact.json"
      eitherDecodeJSONViaCodec contents
        `shouldBe` Right
          emptyPolicy
            { policyClaims =
                Map.fromList
                  [ (ClaimPublishesBuildScripts, StatedUnmet),
                    (ClaimImposesFurtherRestrictions, StatedUnmet),
                    (ClaimIsBoundByConflictingObligations, StatedMet),
                    (ClaimIsCompiledByGplCompatibleSoftware, StatedUnmet),
                    (ClaimOffersChangesUnderPartLicenses, StatedMet),
                    (ClaimDistributesParserGenerator, StatedMet),
                    (ClaimPermitsModifyingOurs, StatedUnmet),
                    (ClaimPermitsRedistributingOurSource, StatedMet),
                    (ClaimGivesObjectFiles, StatedUnmet),
                    (ClaimAcknowledgesInAdvertising, StatedMet),
                    (ClaimAcknowledgesInMaterials, StatedUnmet),
                    (ClaimEndorsesWithReservedNames, StatedUnmet),
                    (ClaimGivesInstallationInformation, StatedMet),
                    (ClaimLabelsModifiedAsOriginal, StatedMet),
                    (ClaimSellsPartsAlone, StatedUnmet)
                  ],
              policyRuntimeNotices = Just RuntimeNoticesIncludingThoseLicensesAsk
            }

    it "writes back each of the notices shown at runtime as it read them" $
      [ fmap encodeJSONViaCodec (eitherDecodeJSONViaCodec @Policy notices)
      | notices <- ["{\"showsRuntimeNotices\":\"noneAndNotInteractive\"}", "{\"showsRuntimeNotices\":\"includingThoseLicensesAsk\"}", "{\"showsRuntimeNotices\":\"omittingThoseLicensesAsk\"}"]
      ]
        `shouldBe` [ Right "{\"showsRuntimeNotices\":\"noneAndNotInteractive\"}",
                     Right "{\"showsRuntimeNotices\":\"includingThoseLicensesAsk\"}",
                     Right "{\"showsRuntimeNotices\":\"omittingThoseLicensesAsk\"}"
                   ]

    it "reads which notices shown at runtime meet what licenses ask" $
      map runtimeNoticesStated [RuntimeNoticesNoneAndNotInteractive, RuntimeNoticesIncludingThoseLicensesAsk, RuntimeNoticesOmittingThoseLicensesAsk]
        `shouldBe` [StatedMet, StatedMet, StatedUnmet]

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

    -- [check:tag GoldenPolicyJson]
    -- Mutation is off for the code that refers to this, because this
    -- writes a value with every field and every claim, met and unmet, and
    -- every value reads back as written.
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
                { policyClaims = Map.fromList (zip everyClaim (cycle [StatedMet, StatedUnmet])),
                  policyRuntimeNotices = Just RuntimeNoticesOmittingThoseLicensesAsk,
                  policyLicenseTerms = Map.singleton "LicenseRef-Notice" (LicenseTerms AsksNotice "It asks that its notice be kept.")
                }
          )

  describe "settingOf" $ do
    -- [check:tag GoldenPolicySettings]
    -- Mutation is off for the code that refers to this, because this covers
    -- every case of it.
    -- Keep it covering every case when that code changes, or turn mutation
    -- back on there.
    it "names each setting, with what meets it, its default and the obligations it bears on" $
      pureGoldenStringFile "test_resources/policy/settings.txt" $
        unlines
          [ unwords
              [ concat [Text.unpack (settingName setting), ":"],
                concat ["met by ", Text.unpack (renderSettingValue setting StatedMet), ","],
                concat ["not by ", Text.unpack (renderSettingValue setting StatedUnmet), ","],
                concat ["by default ", maybe "nothing" (const (Text.unpack (renderSettingDefault setting))) (settingDefault setting), ","],
                "read back as",
                concat [show (eitherDecodeJSONViaCodec @Setting (encodeJSONViaCodec setting)), ","],
                "bears on",
                show [renderObligation obligation | obligation <- everyObligation, settingOf obligation == Just setting]
              ]
          | setting <- everySetting
          ]

    it "states each obligation that no licenses page can meet in every case by a setting, and only those" $
      filter (isJust . settingOf) everyObligation
        `shouldBe` [ ObligationOfProgram OfProgramRelinkable,
                     ObligationOfProgram OfProgramWholeSourceRedistributable,
                     ObligationOfProgram OfProgramModificationPermitted,
                     ObligationOfProgram OfProgramNoParserGenerator,
                     ObligationOfProgram OfProgramRuntimeNotices,
                     ObligationAttested AttestedAdvertisingAcknowledgement,
                     ObligationAttested AttestedMaterialsAcknowledgement,
                     ObligationAttested AttestedInstallationInformation,
                     ObligationAttested AttestedEligibleCompilation,
                     ObligationAttested AttestedNoFurtherRestrictions,
                     ObligationAttested AttestedNoConflictingObligations,
                     ObligationAttested AttestedChangesLicensed,
                     ObligationAttested AttestedBuildScripts,
                     ObligationAttested AttestedDistinctName,
                     ObligationAttested AttestedNotSoldAlone,
                     ObligationAttested AttestedNoEndorsement
                   ]

  describe "policyStatement" $ do
    it "takes what the policy states of a setting over its default" $
      forAllValid $ \(claim, stated) ->
        policyStatement (emptyPolicy {policyClaims = Map.singleton claim stated}) (SettingClaim claim) `shouldBe` Just (Statement StatementByPolicy stated)

    it "takes a setting the policy leaves out to be its default" $
      forAllValid $ \setting ->
        policyStatement emptyPolicy setting `shouldBe` (Statement StatementByDefault <$> settingDefault setting)

    it "takes a typical open project to publish its build scripts, impose no further restrictions, be bound by nothing that conflicts and show no notices as it runs, and says nothing else of it" $
      [setting | setting <- everySetting, isJust (settingDefault setting)]
        `shouldBe` [SettingClaim ClaimPublishesBuildScripts, SettingClaim ClaimImposesFurtherRestrictions, SettingClaim ClaimIsBoundByConflictingObligations, SettingShowsRuntimeNotices]

  describe "statedSettings" $
    it "lists each setting the policy states, with what it means" $
      [ statedSettings
          emptyPolicy
            { policyClaims = Map.singleton ClaimSellsPartsAlone StatedUnmet,
              policyRuntimeNotices = Just notices
            }
      | notices <- [RuntimeNoticesOmittingThoseLicensesAsk, RuntimeNoticesIncludingThoseLicensesAsk]
      ]
        `shouldBe` [ [(SettingClaim ClaimSellsPartsAlone, StatedUnmet), (SettingShowsRuntimeNotices, StatedUnmet)],
                     [(SettingClaim ClaimSellsPartsAlone, StatedUnmet), (SettingShowsRuntimeNotices, StatedMet)]
                   ]

  describe "defaultFor" $
    it "names the setting whose default meets an obligation, where the policy leaves it out and its default meets it" $
      [defaultFor policy obligation | policy <- [emptyPolicy, emptyPolicy {policyClaims = Map.singleton ClaimPublishesBuildScripts StatedMet}], obligation <- [ObligationAttested AttestedBuildScripts, ObligationAttested AttestedNotSoldAlone, ObligationShown ShownNotice]]
        `shouldBe` [Just (SettingClaim ClaimPublishesBuildScripts), Nothing, Nothing, Nothing, Nothing, Nothing]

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
