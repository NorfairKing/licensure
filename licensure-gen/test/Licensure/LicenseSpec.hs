{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module Licensure.LicenseSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Licensure
import Licensure.Gen ()
import Licensure.License
import Licensure.Policy
import Licensure.TestUtils
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  genValidSpec @Activity
  genValidSpec @Form
  genValidSpec @Conveyed
  genValidSpec @Modified
  genValidSpec @Act

  describe "activityOf" $ do
    it "gives copies to an audience given copies, and none to one it is a service to, which uses it over a network instead, as it receives and uses them" $
      forAllValid $ \use ->
        forAllValid $ \form ->
          forAllValid $ \partModified ->
            forAllValid $ \audience ->
              activityOf use form partModified audience
                `shouldBe` Activity
                  { activityUse = use,
                    activityForm = form,
                    activityModified = partModified,
                    activityConveyed = case audienceDelivery audience of
                      DeliveryCopies -> ConveyedCopies
                      DeliveryService -> ConveyedNothing,
                    activityNetwork = case audienceDelivery audience of
                      DeliveryCopies -> NetworkNone
                      DeliveryService -> NetworkInteraction,
                    activityAdvertising = audienceAdvertising audience,
                    activityUserProduct = audienceUserProduct audience,
                    activityCommercial = audienceCommercial audience
                  }

  describe "activityActs" $ do
    it "always runs what is distributed" $
      forAllValid $ \activity ->
        ActRun `elem` activityActs activity `shouldBe` True

    it "consists of every act a part used every way asks permission for" $
      activityActs (activityOf SectionStatic FormObject ModifiedChanged recipients)
        `shouldBe` ActRun :| [ActModify, ActConvey, ActCombine]

    it "consists of running alone what is shipped, unmodified, to nobody" $
      activityActs (activityOf SectionShipped FormObject ModifiedUnchanged recipients) {activityConveyed = ConveyedNothing}
        `shouldBe` ActRun :| []

  describe "satisfies" $ do
    it "satisfies a condition that holds always" $
      forAllValid $ \activity ->
        satisfies activity always `shouldBe` True

    it "satisfies a choice of nothing never" $
      forAllValid $ \activity ->
        satisfies activity (ConditionAny []) `shouldBe` False

    it "satisfies the negation of a condition exactly when it does not satisfy it" $
      forAllValid $ \activity ->
        satisfies activity (notC conveyed) `shouldBe` not (satisfies activity conveyed)

    it "satisfies both of two conditions, and either, as each says" $
      forAllValid $ \activity ->
        (satisfies activity (conveyed .&& modified), satisfies activity (conveyed .|| modified))
          `shouldBe` (holds activity FactConveyed && holds activity FactModified, holds activity FactConveyed || holds activity FactModified)

  describe "evaluate" $ do
    it "permits nothing that no clause permits" $
      forAllValid $ \activity ->
        evaluate
          ( License
              { licenseName = LicenseNameOther "Some-License",
                licenseClauses = [],
                licenseWholeGrants = [],
                licenseVersions = []
              }
          )
          activity
          `shouldBe` TermsForbidden (activityActs activity)

    it "forbids the acts that no active clause permits, and only those" $
      evaluate
        ( License
            { licenseName = LicenseNameOther "Some-License",
              licenseClauses = [clause "§1" always (permits ActRun), clause "§2" modified (permits ActModify), clause "§3" (notC modified) (permits ActConvey)],
              licenseWholeGrants = [],
              licenseVersions = []
            }
        )
        (activityOf SectionShipped FormObject ModifiedChanged recipients)
        `shouldBe` TermsForbidden (ActConvey :| [])

    it "forbids conveying what a license that permits only what is not commercial covers to an audience we charge, and permits it to one we do not" $ do
      let nonCommercial =
            License
              { licenseName = LicenseNameOther "Some-NonCommercial-License",
                licenseClauses =
                  [ clause "§1" always (permits ActRun),
                    clause "§2" (notC commercial) (permits ActConvey)
                  ],
                licenseWholeGrants = [],
                licenseVersions = []
              }
      map
        (\audience -> evaluate nonCommercial (activityOf SectionShipped FormObject ModifiedUnchanged audience))
        [recipients, recipients {audienceCommercial = CommercialNone}]
        `shouldBe` [TermsForbidden (ActConvey :| []), TermsPermitted []]

    it "obliges us to what each active clause says, citing it" $
      evaluate
        ( License
            { licenseName = LicenseNameOther "Some-License",
              licenseClauses =
                permitsEverything "§0"
                  ++ [ clause "§1" conveyed (obliges (ObligationShown ShownNotice)),
                       clause "§2" (conveyed .&& modified) (obliges (ObligationShown ShownChangesMarked))
                     ],
              licenseWholeGrants = [],
              licenseVersions = []
            }
        )
        (activityOf SectionStatic FormObject ModifiedUnchanged recipients)
        `shouldBe` TermsPermitted [Activation (LicenseNameOther "Some-License") "§1" (ObligationShown ShownNotice)]

    it "waives what an active clause says it waives, either only what it names or all but what it keeps" $
      map
        ( \waiver ->
            evaluate
              ( License
                  { licenseName = LicenseNameOther "Some-License",
                    licenseClauses =
                      permitsEverything "§0"
                        ++ [ clause "§1" conveyed (obliges (ObligationShown ShownNotice)),
                             clause "§1" conveyed (obliges (ObligationSourced SourcedSource)),
                             clause "§1" conveyed (obliges (ObligationAttested AttestedBuildScripts)),
                             clause "§2" combined (waives waiver),
                             clause "§3" (notC combined) (waives (WaiverAllBut []))
                           ],
                    licenseWholeGrants = [],
                    licenseVersions = []
                  }
              )
              (activityOf SectionStatic FormObject ModifiedUnchanged recipients)
        )
        [WaiverOnly [ObligationSourced SourcedSource, ObligationAttested AttestedBuildScripts], WaiverAllBut [ObligationSourced SourcedSource, ObligationAttested AttestedBuildScripts]]
        `shouldBe` [ TermsPermitted [Activation (LicenseNameOther "Some-License") "§1" (ObligationShown ShownNotice)],
                     TermsPermitted
                       [ Activation (LicenseNameOther "Some-License") "§1" (ObligationSourced SourcedSource),
                         Activation (LicenseNameOther "Some-License") "§1" (ObligationAttested AttestedBuildScripts)
                       ]
                   ]

  describe "permitsEveryAct" $
    it "takes a license to permit every act only where it permits each without condition" $
      map
        ( \clauses ->
            permitsEveryAct
              License
                { licenseName = LicenseNameOther "Some-License",
                  licenseClauses = clauses,
                  licenseWholeGrants = [],
                  licenseVersions = []
                }
        )
        [ permitsEverything "§1",
          clause "§1" always (obliges (ObligationShown ShownNotice)) : permitsEverything "§2",
          [clause "§1" always (permits act) | act <- [ActRun, ActModify, ActConvey]],
          [clause "§1" (if act == ActConvey then notC commercial else always) (permits act) | act <- [minBound .. maxBound]],
          [clause "§1" always (obliges (ObligationShown ShownNotice)) | _ <- [minBound .. maxBound :: Act]]
        ]
        `shouldBe` [True, True, False, False, False]
