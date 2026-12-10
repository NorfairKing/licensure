{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module Licensure.ObligationSpec (spec) where

import Autodocodec
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as Map
import qualified Data.Text as Text
import Licensure
import Licensure.Gen ()
import Licensure.Obligation
import Licensure.Policy
import Licensure.TestUtils
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  genValidSpec @Obligation
  genValidSpec @Modified

  describe "Obligation" $
    it "reads back any value it writes" $
      forAllValid $ \obligation ->
        eitherDecodeJSONViaCodec (encodeJSONViaCodec obligation) `shouldBe` Right (obligation :: Obligation)

  describe "parseObligation" $ do
    it "reads back every obligation renderObligation writes" $
      forAllValid $ \obligation ->
        parseObligation (renderObligation obligation) `shouldBe` Just obligation

    it "reads no obligation it does not know" $
      parseObligation "something-else" `shouldBe` Nothing

  describe "licenseObligations" $ do
    it "knows what every license obliges us to towards every kind of audience" $
      pureGoldenStringFile "test_resources/license-obligations.txt" $
        unlines
          [ unwords
              [ concat [Text.unpack (renderLicense license), ","],
                concat [Text.unpack (renderSection use), ","],
                concat [modifiedName, ","],
                concat [audienceName, ":"],
                case licenseObligations license (Conditions use modified audience) of
                  [] -> "nothing"
                  obligations -> unwords (map (Text.unpack . renderObligation) obligations)
              ]
          | license <- knownLicenses ++ [LicenseOther "Some-License"],
            use <- [minBound .. maxBound],
            (modifiedName, modified) <- [("unmodified", ModifiedUnpatched), ("modified", ModifiedPatched)],
            (audienceName, audience) <-
              [ ("receiving", recipients),
                ( "receiving in an advertised consumer product",
                  recipients
                    { audienceAdvertising = AdvertisingDone,
                      audienceUserProduct = UserProductIncluded
                    }
                ),
                ( "over a network",
                  recipients
                    { audienceBinaries = BinariesWithheld,
                      audienceNetwork = NetworkInteraction
                    }
                ),
                ("neither", recipients {audienceBinaries = BinariesWithheld})
              ]
          ]

    it "owes an audience that neither receives nor uses a part nothing for it" $
      forAllValid $ \license ->
        forAllValid $ \use ->
          forAllValid $ \modified ->
            licenseObligations license (Conditions use modified recipients {audienceBinaries = BinariesWithheld}) `shouldBe` []

    it "owes everything it could under a license it does not know" $
      licenseObligations (LicenseOther "Some-License") (Conditions SectionStatic ModifiedPatched recipients {audienceNetwork = NetworkInteraction})
        `shouldBe` [ObligationNotice, ObligationSource, ObligationChangesStated, ObligationCombinedUnder (LicenseOther "Some-License"), ObligationRelinkable, ObligationNetworkSource]

    it "owes the acknowledgement of a license with an advertising clause to an audience it is advertised to, whether or not it receives it" $
      forAllValid $ \use ->
        licenseObligations
          LicenseBSD4Clause
          ( Conditions
              use
              ModifiedUnpatched
              ( recipients
                  { audienceBinaries = BinariesWithheld,
                    audienceAdvertising = AdvertisingDone
                  }
              )
          )
          `shouldBe` [ObligationAdvertisingAcknowledgement]

    it "asks that what is embedded under the LGPL can be relinked, as what is compiled in" $
      licenseObligations LicenseLGPL21Only (Conditions SectionEmbedded ModifiedUnpatched recipients)
        `shouldBe` [ObligationNotice, ObligationSource, ObligationRelinkable]

    it "owes those who use a modified program under the AGPL over a network its source, though it is only shipped" $
      licenseObligations
        LicenseAGPL3Only
        ( Conditions
            SectionShipped
            ModifiedPatched
            ( recipients
                { audienceBinaries = BinariesWithheld,
                  audienceNetwork = NetworkInteraction
                }
            )
        )
        `shouldBe` [ObligationNetworkSource]

    it "waives what Apache 2.0 asks of what LLVM's exception covers only for what is compiled in" $ do
      licenseObligations LicenseApache2WithLLVMException (Conditions SectionStatic ModifiedPatched recipients) `shouldBe` []
      licenseObligations LicenseApache2WithLLVMException (Conditions SectionDynamic ModifiedPatched recipients) `shouldBe` [ObligationNotice, ObligationChangesStated]

  describe "mayBeCombinedUnder" $ do
    it "knows what every license combines into" $
      pureGoldenStringFile "test_resources/license-combinations.txt" $
        unlines
          [ unwords
              ( concat [Text.unpack (renderLicense license), ":"]
                  : [ Text.unpack (renderLicense target)
                    | target <- knownLicenses ++ [other],
                      mayBeCombinedUnder (OurWorkLicensed (([license] :| []) :| [])) target
                    ]
              )
          | let other = LicenseOther "Some-License",
            license <- knownLicenses ++ [other]
          ]

    it "combines nothing proprietary into anything" $
      forAllValid $ \target ->
        mayBeCombinedUnder OurWorkProprietary target `shouldBe` False

    it "combines what is ours only where every part of it combines" $
      mayBeCombinedUnder (OurWorkLicensed (([LicenseMIT] :| []) :| [[LicenseOpenSSL] :| []])) LicenseGPL3Only `shouldBe` False

    it "combines what is ours where any of its choices does" $
      mayBeCombinedUnder (OurWorkLicensed (([LicenseOpenSSL] :| [[LicenseMIT]]) :| [])) LicenseGPL3Only `shouldBe` True

    it "combines a part of ours only where every license it is under at once does" $
      mayBeCombinedUnder (OurWorkLicensed (([LicenseMIT, LicenseOpenSSL] :| []) :| [])) LicenseGPL3Only `shouldBe` False

  describe "unmetBy" $ do
    let policy =
          Policy
            { policyAudiences = Map.singleton "recipients" recipients,
              policyDeclared = Declared Nothing Nothing,
              policyLicenses = Map.empty
            }
    let declaring =
          policy {policyDeclared = Declared (Just "Our advertising acknowledges it.") (Just "We publish how to install it.")}
    let mit = OurWorkLicensed (([LicenseMIT] :| []) :| [])
    let withOwnSource = recipients {audienceOwnSource = OwnSourceReceived}

    it "meets a notice, a source and the changes made in any case" $
      map (unmetBy policy OurWorkProprietary recipients) [ObligationNotice, ObligationSource, ObligationChangesStated]
        `shouldBe` [Nothing, Nothing, Nothing]

    it "needs our source to make what is compiled in relinkable, or to offer it to those who use it over a network" $ do
      map (unmetBy policy OurWorkProprietary recipients) [ObligationRelinkable, ObligationNetworkSource]
        `shouldBe` [Just UnmetWithoutOwnSource, Just UnmetWithoutOwnSource]
      map (unmetBy policy OurWorkProprietary withOwnSource) [ObligationRelinkable, ObligationNetworkSource]
        `shouldBe` [Nothing, Nothing]

    it "offers what something is combined into under its license only where what is ours may be, and our source comes along" $ do
      unmetBy policy OurWorkProprietary withOwnSource (ObligationCombinedUnder LicenseGPL3Only) `shouldBe` Just UnmetOurWorkIncompatible
      unmetBy policy mit recipients (ObligationCombinedUnder LicenseGPL3Only) `shouldBe` Just UnmetWithoutOwnSource
      unmetBy policy mit withOwnSource (ObligationCombinedUnder LicenseGPL3Only) `shouldBe` Nothing

    it "needs a declaration of how we meet what no licenses page can" $ do
      map (unmetBy policy OurWorkProprietary recipients) [ObligationAdvertisingAcknowledgement, ObligationInstallationInformation]
        `shouldBe` [Just (UnmetUndeclared DeclarationAdvertisingAcknowledgement), Just (UnmetUndeclared DeclarationInstallationInformation)]
      map (unmetBy declaring OurWorkProprietary recipients) [ObligationAdvertisingAcknowledgement, ObligationInstallationInformation]
        `shouldBe` [Nothing, Nothing]
