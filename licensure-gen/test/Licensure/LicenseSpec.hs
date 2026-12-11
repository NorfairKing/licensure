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
    it "gives copies to an audience that receives what is distributed" $
      forAllValid $ \use ->
        forAllValid $ \form ->
          forAllValid $ \partModified ->
            activityOf use form partModified recipients
              `shouldBe` Activity
                { activityUse = use,
                  activityForm = form,
                  activityModified = partModified,
                  activityConveyed = ConveyedCopies,
                  activityNetwork = NetworkNone,
                  activityAdvertising = AdvertisingNone,
                  activityUserProduct = UserProductNone,
                  activityCommercial = CommercialUse
                }

    it "gives copies of what is embedded in a web application to those who use it over a network, and of nothing else" $ do
      let users =
            recipients
              { audienceBinaries = BinariesWithheld,
                audienceNetwork = NetworkInteraction
              }
      activityOf SectionEmbedded FormBoth ModifiedUnpatched users
        `shouldBe` Activity
          { activityUse = SectionEmbedded,
            activityForm = FormBoth,
            activityModified = ModifiedUnpatched,
            activityConveyed = ConveyedCopies,
            activityNetwork = NetworkInteraction,
            activityAdvertising = AdvertisingNone,
            activityUserProduct = UserProductNone,
            activityCommercial = CommercialUse
          }
      activityOf SectionStatic FormObject ModifiedUnpatched users
        `shouldBe` Activity
          { activityUse = SectionStatic,
            activityForm = FormObject,
            activityModified = ModifiedUnpatched,
            activityConveyed = ConveyedNothing,
            activityNetwork = NetworkInteraction,
            activityAdvertising = AdvertisingNone,
            activityUserProduct = UserProductNone,
            activityCommercial = CommercialUse
          }

  describe "activityActs" $ do
    it "always runs what is distributed" $
      forAllValid $ \activity ->
        ActRun `elem` activityActs activity `shouldBe` True

    it "consists of every act a part used every way asks permission for" $
      activityActs (activityOf SectionStatic FormObject ModifiedPatched recipients)
        `shouldBe` ActRun :| [ActModify, ActConvey, ActCombine]

    it "consists of running alone what is shipped, unmodified, to nobody" $
      activityActs
        ( activityOf
            SectionShipped
            FormObject
            ModifiedUnpatched
            recipients
              { audienceBinaries = BinariesWithheld,
                audienceNetwork = NetworkInteraction
              }
        )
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
              licenseVersions = []
            }
        )
        (activityOf SectionShipped FormObject ModifiedPatched recipients)
        `shouldBe` TermsForbidden (ActConvey :| [])

    it "forbids conveying what a license that permits only what is not commercial covers to an audience we charge, and permits it to one we do not" $ do
      let nonCommercial =
            License
              { licenseName = LicenseNameOther "Some-NonCommercial-License",
                licenseClauses =
                  [ clause "§1" always (permits ActRun),
                    clause "§2" (notC commercial) (permits ActConvey)
                  ],
                licenseVersions = []
              }
      map
        (\audience -> evaluate nonCommercial (activityOf SectionShipped FormObject ModifiedUnpatched audience))
        [recipients, recipients {audienceCommercial = CommercialNone}]
        `shouldBe` [TermsForbidden (ActConvey :| []), TermsPermitted []]

    it "obliges us to what each active clause says, citing it" $
      evaluate
        ( License
            { licenseName = LicenseNameOther "Some-License",
              licenseClauses =
                permitsEverything "§0"
                  ++ [ clause "§1" conveyed (obliges ObligationNotice),
                       clause "§2" (conveyed .&& modified) (obliges ObligationChangesStated)
                     ],
              licenseVersions = []
            }
        )
        (activityOf SectionStatic FormObject ModifiedUnpatched recipients)
        `shouldBe` TermsPermitted [Activation (LicenseNameOther "Some-License") "§1" ObligationNotice]
