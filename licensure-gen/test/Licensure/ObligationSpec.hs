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
          { policyDeclared = Map.empty,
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
                  [ (ObligationAttested AttestedAdvertisingAcknowledgement, "Our advertising acknowledges it."),
                    (ObligationAttested AttestedInstallationInformation, "We publish how to install it."),
                    (ObligationOfProgram OfProgramModificationPermitted, "Our terms permit it."),
                    (ObligationOfProgram OfProgramRelinkable, "We give them its object files.")
                  ]
            }
    let mit = OurWorkLicensed (([LicenseNameMIT] :| []) :| [])
    let withOwnSource = recipients {audienceOwnSource = OwnSourceReceived}

    it "takes a declaration in the policy to meet any obligation, whatever is ours and whatever its audience receives, where anything may be owed to it" $
      forAllValid $ \(obligation, audience) ->
        map (\ourWork -> unmetBy policy (Map.singleton obligation "We do.") ourWork audience {audienceOwes = OwesWhatLicensesAsk} obligation) [OurWorkProprietary, mit]
          `shouldBe` [Nothing, Nothing]

    it "meets what a licenses page shows and what the sources it points at give, whatever is ours and whatever its audience receives, where anything may be owed to it" $
      forAllValid $ \(shown, sourced, audience) ->
        [unmetBy policy (policyDeclared policy) ourWork audience {audienceOwes = OwesWhatLicensesAsk} obligation | ourWork <- [OurWorkProprietary, mit], obligation <- [ObligationShown shown, ObligationSourced sourced]]
          `shouldBe` [Nothing, Nothing, Nothing, Nothing]

    it "takes the free licenses of what is ours to let its source be redistributed freely, and needs a declaration for what is proprietary" $
      map (\ourWork -> unmetBy policy (policyDeclared policy) ourWork withOwnSource (ObligationOfProgram OfProgramWholeSourceRedistributable)) [mit, OurWorkProprietary]
        `shouldBe` [Nothing, Just UnmetUndeclared]

    it "meets a notice, a source, also as those it is a service to use it, and the changes made in any case" $
      map (unmetBy policy (policyDeclared policy) OurWorkProprietary recipients) [ObligationShown ShownNotice, ObligationSourced SourcedSource, ObligationSourced SourcedNetworkSource, ObligationShown ShownChangesMarked, ObligationShown ShownChangesDated, ObligationShown ShownChangedFiles, ObligationShown ShownChangesDiff, ObligationShown ShownChangesSummary]
        `shouldBe` [Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, Nothing]

    it "makes what is compiled in relinkable without our source where the policy declares how" $
      unmetBy policy (Map.singleton (ObligationOfProgram OfProgramRelinkable) "We give them its object files.") OurWorkProprietary recipients (ObligationOfProgram OfProgramRelinkable) `shouldBe` Nothing

    it "needs our source to make what is compiled in relinkable, or to offer it, or that of what a part is in" $ do
      map (unmetBy policy (policyDeclared policy) OurWorkProprietary recipients) [ObligationOfProgram OfProgramRelinkable, ObligationOfProgram OfProgramWholeSource]
        `shouldBe` [Just UnmetWithoutRelinking, Just UnmetWithoutOwnSource]
      map (unmetBy policy (policyDeclared policy) OurWorkProprietary withOwnSource) [ObligationOfProgram OfProgramRelinkable, ObligationOfProgram OfProgramWholeSource]
        `shouldBe` [Nothing, Nothing]

    it "takes what is loaded to be replaceable with a modified version of it without our source, because what nixpkgs builds loads it from a file of its own" $
      unmetBy policy (policyDeclared policy) OurWorkProprietary recipients (ObligationOfProgram OfProgramReplaceable) `shouldBe` Nothing

    it "offers what something is combined into under its license only where what is ours may be, and our source comes along" $ do
      unmetBy policy (policyDeclared policy) OurWorkProprietary withOwnSource (ObligationOfProgram (OfProgramCombinedUnder LicenseNameGPL3Only)) `shouldBe` Just (UnmetOurWorkIncompatible IncompatibilityProprietary)
      unmetBy policy (policyDeclared policy) mit recipients (ObligationOfProgram (OfProgramCombinedUnder LicenseNameGPL3Only)) `shouldBe` Just UnmetWithoutOwnSource
      unmetBy policy (policyDeclared policy) mit withOwnSource (ObligationOfProgram (OfProgramCombinedUnder LicenseNameGPL3Only)) `shouldBe` Nothing

    it "offers what something is combined into under the license it asks for, citing what of ours may not be" $ do
      let gpl2 = OurWorkLicensed (([LicenseNameGPL2Only] :| []) :| [])
      map (unmetBy policy (policyDeclared policy) gpl2 withOwnSource . ObligationOfProgram . OfProgramCombinedUnder) [LicenseNameGPL2Only, LicenseNameAGPL3Only]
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
      unmetBy policy (policyDeclared policy) mit recipients (ObligationOfProgram OfProgramModificationPermitted) `shouldBe` Nothing
      unmetBy policy (policyDeclared policy) OurWorkProprietary recipients (ObligationOfProgram OfProgramModificationPermitted) `shouldBe` Just UnmetUndeclared

    it "meets nothing owed to an audience owed nothing, whatever is declared and however free what is ours" $
      let owedNothing =
            recipients
              { audienceOwnSource = OwnSourceReceived,
                audienceOwes = OwesNothing
              }
       in map (unmetBy declaring (policyDeclared declaring) mit owedNothing) everyObligation
            `shouldBe` map (const (Just UnmetOwesNothing)) everyObligation

    it "needs a declaration of how we meet what no licenses page can" $ do
      map (unmetBy policy (policyDeclared policy) OurWorkProprietary recipients) [ObligationAttested AttestedAdvertisingAcknowledgement, ObligationAttested AttestedInstallationInformation, ObligationOfProgram OfProgramModificationPermitted]
        `shouldBe` [Just UnmetUndeclared, Just UnmetUndeclared, Just UnmetUndeclared]
      map (unmetBy declaring (policyDeclared declaring) OurWorkProprietary recipients) [ObligationAttested AttestedAdvertisingAcknowledgement, ObligationAttested AttestedInstallationInformation, ObligationOfProgram OfProgramModificationPermitted]
        `shouldBe` [Nothing, Nothing, Nothing]

    it "needs a declaration of how we meet what no licenses page can, however free what is ours and whatever its audience receives" $ do
      let undeclared =
            [ ObligationAttested AttestedMaterialsAcknowledgement,
              ObligationAttested AttestedEligibleCompilation,
              ObligationOfProgram OfProgramNoParserGenerator,
              ObligationAttested AttestedNoFurtherRestrictions,
              ObligationAttested AttestedNoConflictingObligations,
              ObligationOfProgram OfProgramRuntimeNotices,
              ObligationAttested AttestedChangesLicensed,
              ObligationAttested AttestedBuildScripts,
              ObligationAttested AttestedDistinctName,
              ObligationAttested AttestedNotSoldAlone,
              ObligationAttested AttestedNoEndorsement
            ]
      map (unmetBy policy (policyDeclared policy) mit withOwnSource) undeclared
        `shouldBe` map (const (Just UnmetUndeclared)) undeclared
      map (unmetBy policy (Map.fromList [(obligation, "We do.") | obligation <- undeclared]) mit withOwnSource) undeclared
        `shouldBe` map (const Nothing) undeclared
