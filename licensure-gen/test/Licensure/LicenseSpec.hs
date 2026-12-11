{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module Licensure.LicenseSpec (spec) where

import Autodocodec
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
  genValidSpec @Conveyed
  genValidSpec @Modified
  genValidSpec @Act
  genValidSpec @Obligation

  describe "activityOf" $ do
    it "gives copies to an audience that receives what is distributed" $
      forAllValid $ \use ->
        forAllValid $ \partModified ->
          activityConveyed (activityOf use partModified recipients) `shouldBe` ConveyedCopies

    it "gives copies of what is embedded in a web application to those who use it over a network, and of nothing else" $ do
      let users =
            recipients
              { audienceBinaries = BinariesWithheld,
                audienceNetwork = NetworkInteraction
              }
      map (\use -> activityConveyed (activityOf use ModifiedUnpatched users)) [SectionStatic, SectionDynamic, SectionShipped, SectionEmbedded]
        `shouldBe` [ConveyedNothing, ConveyedNothing, ConveyedNothing, ConveyedCopies]

  describe "activityActs" $ do
    it "always runs what is distributed" $
      forAllValid $ \activity ->
        ActRun `elem` activityActs activity `shouldBe` True

    it "consists of every act a part used every way asks permission for" $
      activityActs (activityOf SectionStatic ModifiedPatched recipients)
        `shouldBe` ActRun :| [ActModify, ActConvey, ActCombine]

    it "consists of running alone what is shipped, unmodified, to nobody" $
      activityActs
        ( activityOf
            SectionShipped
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

  describe "evaluate" $ do
    let license clauses =
          License
            { licenseName = LicenseNameOther "Some-License",
              licenseClauses = clauses,
              licenseCombinesInto = CombinesIntoOnly [],
              licenseVersions = []
            }

    it "permits nothing that no clause permits" $
      forAllValid $ \activity ->
        evaluate (license []) activity `shouldBe` TermsForbidden (activityActs activity)

    it "forbids the acts that no active clause permits, and only those" $
      evaluate
        (license [clause "§1" always (permits ActRun), clause "§2" modified (permits ActModify), clause "§3" (notC modified) (permits ActConvey)])
        (activityOf SectionShipped ModifiedPatched recipients)
        `shouldBe` TermsForbidden (ActConvey :| [])

    it "obliges us to what each active clause says, citing it" $
      evaluate
        ( license
            ( permitsEverything "§0"
                ++ [ clause "§1" conveyed (obliges ObligationNotice),
                     clause "§2" (conveyed .&& modified) (obliges ObligationChangesStated)
                   ]
            )
        )
        (activityOf SectionStatic ModifiedUnpatched recipients)
        `shouldBe` TermsPermitted [Activation (LicenseNameOther "Some-License") "§1" ObligationNotice]
