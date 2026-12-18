{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module Licensure.LicenseSpec (spec) where

import qualified Data.List as List
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import qualified Data.Text as Text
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

  describe "holds" $
    -- [check:tag GoldenActivityFacts] Mutation is off for the code that refers
    -- to this, because this covers every case of it: each fact reads one field
    -- of an activity, and this varies every field over every value.
    -- Keep it covering every case when that code changes, or turn mutation
    -- back on there.
    it "says which facts hold of an activity, and which acts it consists of, for every value of every field" $
      let base = activityOf SectionShipped FormObject ModifiedUnchanged recipients
          variants =
            concat
              [ [(concat ["use ", show use], base {activityUse = use}) | use <- [SectionStatic, SectionDynamic, SectionShipped, SectionEmbedded]],
                [(concat ["form ", show form], base {activityForm = form}) | form <- [FormObject, FormSource, FormBoth]],
                [(concat ["modified ", show partModified], base {activityModified = partModified}) | partModified <- [ModifiedChanged, ModifiedUnchanged]],
                [(concat ["conveyed ", show conveyedTo], base {activityConveyed = conveyedTo}) | conveyedTo <- [ConveyedCopies, ConveyedNothing]],
                [(concat ["network ", show network], base {activityNetwork = network}) | network <- [NetworkInteraction, NetworkNone]],
                [(concat ["advertising ", show advertising], base {activityAdvertising = advertising}) | advertising <- [AdvertisingDone, AdvertisingNone]],
                [(concat ["user product ", show included], base {activityUserProduct = included}) | included <- [UserProductIncluded, UserProductNone]],
                [(concat ["commercial ", show commerce], base {activityCommercial = commerce}) | commerce <- [CommercialUse, CommercialNone]]
              ]
          facts = [FactConveyed, FactCompiledIn, FactCombined, FactSourceForm, FactObjectForm, FactModified, FactNetworkInteraction, FactAdvertised, FactUserProduct, FactCommercial]
       in pureGoldenStringFile "test_resources/activity-facts.txt" $
            unlines
              [ concat
                  [ label,
                    ": ",
                    unwords [show fact | fact <- facts, holds activity fact],
                    "; ",
                    List.intercalate ", " (map (Text.unpack . renderAct) (NE.toList (activityActs activity)))
                  ]
              | (label, activity) <- variants
              ]

  describe "building blocks" $
    -- [check:tag GoldenBuildingBlocks] Mutation is off for the code that
    -- refers to this, because this covers every case of it: every condition
    -- a fact makes and every way of joining conditions, of three activities
    -- that tell them apart; the activity of every value of what it is made
    -- of; and a license that permits every act, and every way one may not.
    -- Keep it covering every case when that code changes, or turn mutation
    -- back on there.
    it "makes conditions, activities and licenses that permit everything as it says" $
      let base = activityOf SectionShipped FormObject ModifiedUnchanged recipients
          activities =
            [ ("conveyed", base),
              ("modified", base {activityModified = ModifiedChanged}),
              ("served", base {activityConveyed = ConveyedNothing})
            ]
          conditions =
            [ ("always", always),
              ("conveyed", conveyed),
              ("compiledIn", compiledIn),
              ("combined", combined),
              ("sourceForm", sourceForm),
              ("objectForm", objectForm),
              ("modified", modified),
              ("networkInteraction", networkInteraction),
              ("advertised", advertised),
              ("userProduct", userProduct),
              ("commercial", commercial),
              ("any of none", ConditionAny []),
              ("not conveyed", notC conveyed),
              ("conveyed and modified", conveyed .&& modified),
              ("conveyed or modified", conveyed .|| modified),
              ("not conveyed or modified", notC (conveyed .|| modified))
            ]
          audiences =
            [ ("recipients", recipients),
              ("served", recipients {audienceDelivery = DeliveryService}),
              ("not advertised to", recipients {audienceAdvertising = AdvertisingNone}),
              ("advertised to", recipients {audienceAdvertising = AdvertisingDone}),
              ("given no user product", recipients {audienceUserProduct = UserProductNone}),
              ("given a user product", recipients {audienceUserProduct = UserProductIncluded}),
              ("not charged", recipients {audienceCommercial = CommercialNone}),
              ("charged", recipients {audienceCommercial = CommercialUse})
            ]
          licensed clauses =
            License
              { licenseName = LicenseNameMIT,
                licenseClauses = clauses,
                licenseWholeGrants = [],
                licenseVersions = []
              }
          everything = permitsEverything "§1"
          licenses =
            [ ("everything", licensed everything),
              ("conditionally", licensed [clause "§1" conveyed (permits act) | act <- [minBound .. maxBound]]),
              ("with an obligation instead", licensed (clause "§1" always (obliges (ObligationShown ShownNotice)) : drop 1 everything))
            ]
              ++ [(concat ["all but ", Text.unpack (renderAct act)], licensed [permitting | permitting <- everything, clauseEffect permitting /= permits act]) | act <- [minBound .. maxBound]]
       in pureGoldenStringFile "test_resources/license-building-blocks.txt" $
            unlines $
              [ concat [label, ": ", show condition, "; ", unwords [concat [name, "=", show (satisfies activity condition)] | (name, activity) <- activities]]
              | (label, condition) <- conditions
              ]
                ++ [ concat [show use, ", ", show form, ", ", show partModified, ", ", label, ": ", show (activityOf use form partModified audience)]
                   | (label, audience) <- audiences,
                     (use, form, partModified) <- [(SectionShipped, FormObject, ModifiedUnchanged)]
                   ]
                ++ [ concat [show use, ", ", show form, ", ", show partModified, ": ", show (activityOf use form partModified recipients)]
                   | (use, form, partModified) <-
                       [(use, FormObject, ModifiedUnchanged) | use <- [SectionStatic, SectionDynamic, SectionEmbedded]]
                         ++ [(SectionShipped, form, ModifiedUnchanged) | form <- [FormSource, FormBoth]]
                         ++ [(SectionShipped, FormObject, ModifiedChanged)]
                   ]
                ++ [concat ["permits every act, ", label, ": ", show (permitsEveryAct license)] | (label, license) <- licenses]
                ++ [concat ["permits everything: ", show everything]]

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
