{-# LANGUAGE OverloadedStrings #-}

module Licensure.ObligationSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as Map
import Data.Maybe (isNothing)
import qualified Data.Text as Text
import Licensure
import Licensure.Gen ()
import Licensure.License
import Licensure.Licenses (Refusal (..))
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
            policyDeclared = Map.empty,
            policyLicenseTerms = Map.empty
          }

  describe "ourWorkIncompatibility" $ do
    it "knows what every license permits what it covers to be part of" $
      pureGoldenStringFile "test_resources/license-combinations.txt" $
        unlines
          [ unwords
              ( concat [Text.unpack (renderLicenseName license), ":"]
                  : [ Text.unpack (renderLicenseName target)
                    | target <- knownLicenseNames ++ [other],
                      isNothing (ourWorkIncompatibility policy (OurWorkLicensed (([license] :| []) :| [])) target)
                    ]
              )
          | let other = LicenseNameOther "Some-License",
            license <- knownLicenseNames ++ [other]
          ]

    it "permits nothing proprietary to be part of anything" $
      forAllValid $ \target ->
        ourWorkIncompatibility policy OurWorkProprietary target `shouldBe` Just IncompatibilityProprietary

    it "permits what is ours to be part of a whole only where every part of it permits that, citing what refuses" $
      ourWorkIncompatibility policy (OurWorkLicensed (([LicenseNameMIT] :| []) :| [[LicenseNameOpenSSL] :| []])) LicenseNameGPL3Only
        `shouldBe` Just
          ( IncompatibilityRefused
              ( Refusal
                  { refusalLicense = LicenseNameOpenSSL,
                    refusalGrants = []
                  }
                  :| []
              )
          )

    it "takes what is ours to be compiled in as object code, which an exception for object code lets be part of any whole" $
      ourWorkIncompatibility policy (OurWorkLicensed (([LicenseNameWith LicenseNameGPL2Only ExceptionNameGCC20] :| []) :| [])) LicenseNameGPL3Only `shouldBe` Nothing

    it "permits what is ours to be part of a whole where any of its choices does" $
      ourWorkIncompatibility policy (OurWorkLicensed (([LicenseNameOpenSSL] :| [[LicenseNameMIT]]) :| [])) LicenseNameGPL3Only `shouldBe` Nothing

    it "cites each license that refuses once, however many parts of ours are under it" $
      ourWorkIncompatibility policy (OurWorkLicensed (([LicenseNameOpenSSL] :| []) :| [[LicenseNameOther "Some-License"] :| [], [LicenseNameOpenSSL] :| []])) LicenseNameGPL3Only
        `shouldBe` Just
          ( IncompatibilityRefused
              ( Refusal
                  { refusalLicense = LicenseNameOpenSSL,
                    refusalGrants = []
                  }
                  :| [ Refusal
                         { refusalLicense = LicenseNameOther "Some-License",
                           refusalGrants = []
                         }
                     ]
              )
          )

    it "permits a part of ours to be part of a whole only where every license it is under at once does" $
      ourWorkIncompatibility policy (OurWorkLicensed (([LicenseNameMIT, LicenseNameOpenSSL] :| []) :| [])) LicenseNameGPL3Only
        `shouldBe` Just
          ( IncompatibilityRefused
              ( Refusal
                  { refusalLicense = LicenseNameOpenSSL,
                    refusalGrants = []
                  }
                  :| []
              )
          )

  describe "unmetBy" $ do
    let declaring =
          policy
            { policyDeclared =
                Map.fromList
                  [ (ObligationAdvertisingAcknowledgement, "Our advertising acknowledges it."),
                    (ObligationInstallationInformation, "We publish how to install it."),
                    (ObligationModificationPermitted, "Our terms permit it."),
                    (ObligationRelinkable, "We give them its object files.")
                  ]
            }
    let mit = OurWorkLicensed (([LicenseNameMIT] :| []) :| [])
    let withOwnSource = recipients {audienceOwnSource = OwnSourceReceived}

    it "meets a notice, a source and the changes made in any case" $
      map (unmetBy policy OurWorkProprietary recipients) [ObligationNotice, ObligationSource, ObligationChangesMarked, ObligationChangesDated, ObligationChangedFiles, ObligationChangesDiff, ObligationChangesSummary]
        `shouldBe` [Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, Nothing]

    it "makes what is compiled in relinkable without our source where the policy declares how" $
      unmetBy policy {policyDeclared = Map.singleton ObligationRelinkable "We give them its object files."} OurWorkProprietary recipients ObligationRelinkable `shouldBe` Nothing

    it "needs our source to make what is compiled in relinkable, or to offer it, or that of what a part is in, to those who use it over a network" $ do
      map (unmetBy policy OurWorkProprietary recipients) [ObligationRelinkable, ObligationNetworkSource, ObligationWholeSource]
        `shouldBe` [Just UnmetWithoutRelinking, Just UnmetWithoutOwnSource, Just UnmetWithoutOwnSource]
      map (unmetBy policy OurWorkProprietary withOwnSource) [ObligationRelinkable, ObligationNetworkSource, ObligationWholeSource]
        `shouldBe` [Nothing, Nothing, Nothing]

    it "takes what is loaded to be replaceable with a modified version of it without our source, because what nixpkgs builds loads it from a file of its own" $
      unmetBy policy OurWorkProprietary recipients ObligationReplaceable `shouldBe` Nothing

    it "offers what something is combined into under its license only where what is ours may be, and our source comes along" $ do
      unmetBy policy OurWorkProprietary withOwnSource (ObligationCombinedUnder LicenseNameGPL3Only) `shouldBe` Just (UnmetOurWorkIncompatible IncompatibilityProprietary)
      unmetBy policy mit recipients (ObligationCombinedUnder LicenseNameGPL3Only) `shouldBe` Just UnmetWithoutOwnSource
      unmetBy policy mit withOwnSource (ObligationCombinedUnder LicenseNameGPL3Only) `shouldBe` Nothing

    it "offers what something is combined into under the license it asks for, citing what of ours may not be" $ do
      let gpl2 = OurWorkLicensed (([LicenseNameGPL2Only] :| []) :| [])
      map (unmetBy policy gpl2 withOwnSource . ObligationCombinedUnder) [LicenseNameGPL2Only, LicenseNameAGPL3Only]
        `shouldBe` [ Nothing,
                     Just
                       ( UnmetOurWorkIncompatible
                           ( IncompatibilityRefused
                               ( Refusal
                                   { refusalLicense = LicenseNameGPL2Only,
                                     refusalGrants = []
                                   }
                                   :| []
                               )
                           )
                       )
                   ]

    it "takes the free licenses of what is ours to permit modifying it and reverse engineering it, and needs a declaration for what is proprietary" $ do
      unmetBy policy mit recipients ObligationModificationPermitted `shouldBe` Nothing
      unmetBy policy OurWorkProprietary recipients ObligationModificationPermitted `shouldBe` Just UnmetUndeclared

    it "needs a declaration of how we meet what no licenses page can" $ do
      map (unmetBy policy OurWorkProprietary recipients) [ObligationAdvertisingAcknowledgement, ObligationInstallationInformation, ObligationModificationPermitted]
        `shouldBe` [Just UnmetUndeclared, Just UnmetUndeclared, Just UnmetUndeclared]
      map (unmetBy declaring OurWorkProprietary recipients) [ObligationAdvertisingAcknowledgement, ObligationInstallationInformation, ObligationModificationPermitted]
        `shouldBe` [Nothing, Nothing, Nothing]

    it "needs a declaration of how we meet what no licenses page can, however free what is ours and whatever its audience receives" $ do
      let undeclared =
            [ ObligationMaterialsAcknowledgement,
              ObligationEligibleCompilation,
              ObligationNoParserGenerator,
              ObligationNoFurtherRestrictions,
              ObligationNoConflictingObligations,
              ObligationRuntimeNotices,
              ObligationChangesLicensed,
              ObligationBuildScripts,
              ObligationDistinctName,
              ObligationNotSoldAlone,
              ObligationNoEndorsement
            ]
      map (unmetBy policy mit withOwnSource) undeclared
        `shouldBe` map (const (Just UnmetUndeclared)) undeclared
      map (unmetBy policy {policyDeclared = Map.fromList [(obligation, "We do.") | obligation <- undeclared]} mit withOwnSource) undeclared
        `shouldBe` map (const Nothing) undeclared
