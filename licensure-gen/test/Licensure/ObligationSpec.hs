{-# LANGUAGE OverloadedStrings #-}

module Licensure.ObligationSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as Map
import qualified Data.Text as Text
import Licensure
import Licensure.Gen ()
import Licensure.License
import Licensure.Obligation
import Licensure.Policy
import Licensure.TestUtils
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  let policy =
        Policy
          { policyAudiences = Map.singleton "recipients" recipients,
            policyDeclared = Declared Nothing Nothing Nothing Nothing,
            policyLicenses = Map.empty
          }

  describe "mayBeCombinedUnder" $ do
    it "knows what every license combines into" $
      pureGoldenStringFile "test_resources/license-combinations.txt" $
        unlines
          [ unwords
              ( concat [Text.unpack (renderLicenseName license), ":"]
                  : [ Text.unpack (renderLicenseName target)
                    | target <- knownLicenseNames ++ [other],
                      mayBeCombinedUnder policy (OurWorkLicensed (([license] :| []) :| [])) target
                    ]
              )
          | let other = LicenseNameOther "Some-License",
            license <- knownLicenseNames ++ [other]
          ]

    it "combines nothing proprietary into anything" $
      forAllValid $ \target ->
        mayBeCombinedUnder policy OurWorkProprietary target `shouldBe` False

    it "combines what is ours only where every part of it combines" $
      mayBeCombinedUnder policy (OurWorkLicensed (([LicenseNameMIT] :| []) :| [[LicenseNameOpenSSL] :| []])) LicenseNameGPL3Only `shouldBe` False

    it "combines what is ours where any of its choices does" $
      mayBeCombinedUnder policy (OurWorkLicensed (([LicenseNameOpenSSL] :| [[LicenseNameMIT]]) :| [])) LicenseNameGPL3Only `shouldBe` True

    it "combines a part of ours only where every license it is under at once does" $
      mayBeCombinedUnder policy (OurWorkLicensed (([LicenseNameMIT, LicenseNameOpenSSL] :| []) :| [])) LicenseNameGPL3Only `shouldBe` False

  describe "unmetBy" $ do
    let declaring =
          policy
            { policyDeclared =
                Declared
                  { declaredAdvertisingAcknowledgement = Just "Our advertising acknowledges it.",
                    declaredInstallationInformation = Just "We publish how to install it.",
                    declaredModificationPermitted = Just "Our terms permit it.",
                    declaredRelinkable = Just "We give them its object files."
                  }
            }
    let mit = OurWorkLicensed (([LicenseNameMIT] :| []) :| [])
    let withOwnSource = recipients {audienceOwnSource = OwnSourceReceived}

    it "meets a notice, a source and the changes made in any case" $
      map (unmetBy policy OurWorkProprietary recipients) [ObligationNotice, ObligationSource, ObligationChangesStated]
        `shouldBe` [Nothing, Nothing, Nothing]

    it "makes what is compiled in relinkable without our source where the policy declares how" $
      unmetBy policy {policyDeclared = Declared Nothing Nothing Nothing (Just "We give them its object files.")} OurWorkProprietary recipients ObligationRelinkable `shouldBe` Nothing

    it "needs our source to make what is compiled in relinkable, or to offer it to those who use it over a network" $ do
      map (unmetBy policy OurWorkProprietary recipients) [ObligationRelinkable, ObligationNetworkSource]
        `shouldBe` [Just UnmetWithoutRelinking, Just UnmetWithoutOwnSource]
      map (unmetBy policy OurWorkProprietary withOwnSource) [ObligationRelinkable, ObligationNetworkSource]
        `shouldBe` [Nothing, Nothing]

    it "offers what something is combined into under its license only where what is ours may be, and our source comes along" $ do
      unmetBy policy OurWorkProprietary withOwnSource (ObligationCombinedUnder LicenseNameGPL3Only) `shouldBe` Just UnmetOurWorkIncompatible
      unmetBy policy mit recipients (ObligationCombinedUnder LicenseNameGPL3Only) `shouldBe` Just UnmetWithoutOwnSource
      unmetBy policy mit withOwnSource (ObligationCombinedUnder LicenseNameGPL3Only) `shouldBe` Nothing

    it "takes the free licenses of what is ours to permit modifying it and reverse engineering it, and needs a declaration for what is proprietary" $ do
      unmetBy policy mit recipients ObligationModificationPermitted `shouldBe` Nothing
      unmetBy policy OurWorkProprietary recipients ObligationModificationPermitted `shouldBe` Just (UnmetUndeclared DeclarationModificationPermitted)

    it "needs a declaration of how we meet what no licenses page can" $ do
      map (unmetBy policy OurWorkProprietary recipients) [ObligationAdvertisingAcknowledgement, ObligationInstallationInformation, ObligationModificationPermitted]
        `shouldBe` [Just (UnmetUndeclared DeclarationAdvertisingAcknowledgement), Just (UnmetUndeclared DeclarationInstallationInformation), Just (UnmetUndeclared DeclarationModificationPermitted)]
      map (unmetBy declaring OurWorkProprietary recipients) [ObligationAdvertisingAcknowledgement, ObligationInstallationInformation, ObligationModificationPermitted]
        `shouldBe` [Nothing, Nothing, Nothing]
