{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module Licensure.LicenseSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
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

  describe "withException" $
    it "adds the clauses and whole grants of an exception to a license, and keeps only the versions it is written for, with the exception" $
      withException
        License
          { licenseName = LicenseNameGPL2OrLater,
            licenseClauses = [clause "§1" always (permits ActRun)],
            licenseWholeGrants = [permitsWholeUnder "§2" WholeFormsAny (WholeLicensesOnly [LicenseNameGPL2Only])],
            licenseVersions = [LicenseNameGPL2Only, LicenseNameGPL3Only]
          }
        Exception
          { exceptionName = ExceptionNameGCC20,
            exceptionLicenses = [LicenseNameGPL2OrLater, LicenseNameGPL2Only],
            exceptionClauses = [clause "§E" combined (waives (WaiverOnly [ObligationSourced SourcedSource]))],
            exceptionWholeGrants = [permitsWholeUnder "§E" WholeFormsObjectCode WholeLicensesAny]
          }
        `shouldBe` License
          { licenseName = LicenseNameWith LicenseNameGPL2OrLater ExceptionNameGCC20,
            licenseClauses =
              [ clause "§1" always (permits ActRun),
                clause "§E" combined (waives (WaiverOnly [ObligationSourced SourcedSource]))
              ],
            licenseWholeGrants =
              [ permitsWholeUnder "§2" WholeFormsAny (WholeLicensesOnly [LicenseNameGPL2Only]),
                permitsWholeUnder "§E" WholeFormsObjectCode WholeLicensesAny
              ],
            licenseVersions = [LicenseNameWith LicenseNameGPL2Only ExceptionNameGCC20]
          }

  describe "activityOf" $ do
    it "gives copies to an audience an act gives copies to, who do not use them over a network" $
      forAllValid $ \(use, form, partModified, audience) ->
        map (holds (activityOf use form partModified audience {audienceDelivery = DeliveryCopies})) [FactConveyed, FactNetworkInteraction]
          `shouldBe` [True, False]

    it "gives an audience a service is to, who use it over a network, copies only of what the service sends them" $
      forAllValid $ \(form, partModified, audience) ->
        map (\use -> map (holds (activityOf use form partModified audience {audienceDelivery = DeliveryService})) [FactConveyed, FactNetworkInteraction]) [SectionStatic, SectionDynamic, SectionShipped, SectionEmbedded, SectionServed]
          `shouldBe` [[False, True], [False, True], [False, True], [False, True], [True, True]]

    it "takes what is compiled in, embedded or served to be compiled into what is distributed, and what is loaded or shipped not to be" $
      forAllValid $ \(form, partModified, audience) ->
        map (\use -> holds (activityOf use form partModified audience) FactCompiledIn) [SectionStatic, SectionDynamic, SectionShipped, SectionEmbedded, SectionServed]
          `shouldBe` [True, False, False, True, True]

    it "takes what is compiled in, loaded, embedded or served to be part of one program with other code, and what is shipped alongside not to be" $
      forAllValid $ \(form, partModified, audience) ->
        map (\use -> holds (activityOf use form partModified audience) FactCombined) [SectionStatic, SectionDynamic, SectionShipped, SectionEmbedded, SectionServed]
          `shouldBe` [True, True, False, True, True]

    it "takes a copy in both forms to be in source form and in object form" $
      forAllValid $ \(use, partModified, audience) ->
        map (\form -> map (holds (activityOf use form partModified audience)) [FactSourceForm, FactObjectForm]) [FormSource, FormObject, FormBoth]
          `shouldBe` [[True, False], [False, True], [True, True]]

    it "takes a part to be modified exactly where it was" $
      forAllValid $ \(use, form, audience) ->
        map (\partModified -> holds (activityOf use form partModified audience) FactModified) [ModifiedChanged, ModifiedUnchanged]
          `shouldBe` [True, False]

    it "takes from the audience whether we advertise to it, give it a consumer product, and charge it" $
      forAllValid $ \(use, form, partModified, audience) ->
        map
          (\towards -> map (holds (activityOf use form partModified towards)) [FactAdvertised, FactUserProduct, FactCommercial])
          [ audience
              { audienceAdvertising = AdvertisingDone,
                audienceUserProduct = UserProductNone,
                audienceCommercial = CommercialNone
              },
            audience
              { audienceAdvertising = AdvertisingNone,
                audienceUserProduct = UserProductIncluded,
                audienceCommercial = CommercialNone
              },
            audience
              { audienceAdvertising = AdvertisingNone,
                audienceUserProduct = UserProductNone,
                audienceCommercial = CommercialUse
              }
          ]
          `shouldBe` [[True, False, False], [False, True, False], [False, False, True]]

  describe "activityActs" $ do
    it "always runs what is distributed" $
      forAllValid $ \activity ->
        ActRun `elem` activityActs activity `shouldBe` True

    it "modifies, gives copies of and combines what it covers exactly where each of those holds" $
      forAllValid $ \activity ->
        map (`elem` activityActs activity) [ActModify, ActConvey, ActCombine]
          `shouldBe` map (holds activity) [FactModified, FactConveyed, FactCombined]

    it "consists of every act a part used every way asks permission for" $
      activityActs (activityOf SectionStatic FormObject ModifiedChanged recipients)
        `shouldBe` ActRun :| [ActModify, ActConvey, ActCombine]

    it "consists of running alone what is shipped, unmodified, to nobody" $
      activityActs (activityOf SectionShipped FormObject ModifiedUnchanged recipients) {activityConveyed = ConveyedNothing}
        `shouldBe` ActRun :| []

  describe "building blocks" $
    -- [check:tag GoldenBuildingBlocks] Mutation is off for the code that
    -- refers to this, because this covers every case of it: the condition
    -- each fact makes, and the clauses of a license that permits everything.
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
              ("advertised to", recipients {audienceAdvertising = AdvertisingDone}),
              ("given a user product", recipients {audienceUserProduct = UserProductIncluded}),
              ("not charged", recipients {audienceCommercial = CommercialNone})
            ]
          licensed :: [Clause] -> License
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
    it "satisfies the condition of a fact exactly where it holds" $
      forAllValid $ \activity ->
        let facts = [FactConveyed, FactCompiledIn, FactCombined, FactSourceForm, FactObjectForm, FactModified, FactNetworkInteraction, FactAdvertised, FactUserProduct, FactCommercial]
         in map (satisfies activity . ConditionFact) facts `shouldBe` map (holds activity) facts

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

  describe "sameTerms" $
    it "takes two licenses to say the same where they differ only in the license each asks a whole to be offered under, whichever that is, but not where they let what they cover be part of different wholes" $
      let combinedUnder :: LicenseName -> LicenseName -> License
          combinedUnder name whole =
            License
              { licenseName = name,
                licenseClauses = [clause "§1" always (obliges (ObligationOfProgram (OfProgramCombinedUnder whole)))],
                licenseWholeGrants = [],
                licenseVersions = []
              }
       in map
            (uncurry sameTerms)
            [ (combinedUnder LicenseNameGPL2OrLater LicenseNameGPL2OrLater, combinedUnder LicenseNameGPL2Only LicenseNameGPL2Only),
              (combinedUnder LicenseNameGPL2OrLater LicenseNameGPL3Only, combinedUnder LicenseNameGPL2OrLater LicenseNameGPL3Only),
              ( combinedUnder LicenseNameGPL2OrLater LicenseNameGPL2OrLater,
                (combinedUnder LicenseNameGPL2Only LicenseNameGPL2Only) {licenseWholeGrants = [WholeClause "§2" WholeFormsAny WholeLicensesAny]}
              )
            ]
            `shouldBe` [True, True, False]

  describe "wholeGrants" $
    it "grants a copy in any form what a clause for any form grants, and only a copy in object form alone what a clause for object code grants" $
      let license =
            License
              { licenseName = LicenseNameMIT,
                licenseClauses = [],
                licenseWholeGrants =
                  [ permitsWholeUnder "§1" WholeFormsAny (WholeLicensesOnly [LicenseNameGPL3Only]),
                    permitsWholeUnder "§2" WholeFormsObjectCode WholeLicensesAny
                  ],
                licenseVersions = []
              }
          anyForm =
            WholeGrant
              { wholeGrantLicense = LicenseNameMIT,
                wholeGrantCitation = "§1",
                wholeGrantLicenses = WholeLicensesOnly [LicenseNameGPL3Only]
              }
          objectCode =
            WholeGrant
              { wholeGrantLicense = LicenseNameMIT,
                wholeGrantCitation = "§2",
                wholeGrantLicenses = WholeLicensesAny
              }
       in map (wholeGrants license) [FormSource, FormObject, FormBoth]
            `shouldBe` [[anyForm], [anyForm, objectCode], [anyForm]]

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
