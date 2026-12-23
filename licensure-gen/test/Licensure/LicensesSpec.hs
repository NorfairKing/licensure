{-# LANGUAGE OverloadedStrings #-}

module Licensure.LicensesSpec (spec) where

import qualified Data.List as List
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, isNothing)
import qualified Data.Text as Text
import Licensure
import Licensure.Gen ()
import Licensure.License
import Licensure.License.GPL (gpl2Family, gpl3Family)
import Licensure.Licenses
import Licensure.Policy
import Licensure.TestUtils
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  let policy =
        Policy
          { policyClaims = Map.empty,
            policyRuntimeNotices = Nothing,
            policyLicenseTerms = Map.empty
          }

  describe "licenseFor" $ do
    it "knows every license it knows the name of, by that name" $
      map (fmap licenseName . licenseFor) knownLicenseNames `shouldBe` map Just knownLicenseNames

    it "takes lsof and Vim to permit running and modifying what they cover, lsof to ask its notice and changes marked of copies, and Vim its notice of unmodified copies and to permit no modified ones, as their texts say" $
      [ evaluate (licenseUnder policy (parseLicenseName name)) activity
      | name <- ["lsof", "Vim"],
        activity <-
          [ activityOf SectionShipped FormBoth ModifiedChanged recipients {audienceDelivery = DeliveryService},
            activityOf SectionShipped FormBoth ModifiedUnchanged recipients,
            activityOf SectionShipped FormBoth ModifiedChanged recipients
          ]
      ]
        `shouldBe` [ TermsPermitted [],
                     TermsPermitted [Activation LicenseNameLsof "conditions 2 and 4" (ObligationShown ShownNotice)],
                     TermsPermitted [Activation LicenseNameLsof "conditions 2 and 4" (ObligationShown ShownNotice), Activation LicenseNameLsof "condition 3" (ObligationShown ShownChangesMarked)],
                     TermsPermitted [],
                     TermsPermitted [Activation LicenseNameVim "I, II 1) and IV" (ObligationShown ShownNotice)],
                     TermsForbidden (ActConvey :| [])
                   ]

    it "takes OML to permit everything, asking its notice of copies and that changes are licensed as it allows, and GFDL-1.3-or-later to permit running and modifying, and giving only unmodified copies of what it covers that are part of no program, with its notice, no further restrictions and, of copies in object form, a Transparent copy, as their texts say" $
      [ evaluate (licenseUnder policy (parseLicenseName name)) activity
      | name <- ["OML", "GFDL-1.3-or-later"],
        activity <-
          [ activityOf SectionStatic FormBoth ModifiedChanged recipients {audienceDelivery = DeliveryService},
            activityOf SectionShipped FormSource ModifiedUnchanged recipients,
            activityOf SectionShipped FormBoth ModifiedUnchanged recipients,
            activityOf SectionShipped FormBoth ModifiedChanged recipients,
            activityOf SectionStatic FormBoth ModifiedUnchanged recipients
          ]
      ]
        `shouldBe` [ TermsPermitted [],
                     TermsPermitted [Activation LicenseNameOML "its permission notice" (ObligationShown ShownNotice)],
                     TermsPermitted [Activation LicenseNameOML "its permission notice" (ObligationShown ShownNotice)],
                     TermsPermitted [Activation LicenseNameOML "its permission notice" (ObligationShown ShownNotice), Activation LicenseNameOML "its permission notice" (ObligationAttested AttestedChangesLicensed)],
                     TermsPermitted [Activation LicenseNameOML "its permission notice" (ObligationShown ShownNotice)],
                     TermsPermitted [],
                     TermsPermitted [Activation LicenseNameGFDL13OrLater "§2" (ObligationShown ShownNotice), Activation LicenseNameGFDL13OrLater "§2" (ObligationAttested AttestedNoFurtherRestrictions)],
                     TermsPermitted [Activation LicenseNameGFDL13OrLater "§2" (ObligationShown ShownNotice), Activation LicenseNameGFDL13OrLater "§2" (ObligationAttested AttestedNoFurtherRestrictions), Activation LicenseNameGFDL13OrLater "§3" (ObligationSourced SourcedSource)],
                     TermsForbidden (ActConvey :| []),
                     TermsForbidden (ActConvey :| [])
                   ]

    it "takes Rich Salz's wildmatch license to permit everything, asking its notice of copies, the acknowledgement in the documentation of copies in object form and altered versions marked, and the ConvertUTF license of Unicode to permit everything, asking its notice of copies, as their texts say" $
      [ evaluate (licenseUnder policy (parseLicenseName name)) activity
      | name <- ["LicenseRef-Salz-Wildmatch", "LicenseRef-Unicode-ConvertUTF"],
        activity <-
          [ (activityOf SectionDynamic FormObject ModifiedChanged recipients {audienceDelivery = DeliveryService}) {activityConveyed = ConveyedNothing},
            activityOf SectionDynamic FormObject ModifiedUnchanged recipients,
            activityOf SectionShipped FormSource ModifiedChanged recipients
          ]
      ]
        `shouldBe` [ TermsPermitted [],
                     TermsPermitted
                       [ Activation LicenseNameRefSalzWildmatch "restrictions 1 and 3" (ObligationShown ShownNotice),
                         Activation LicenseNameRefSalzWildmatch "restriction 2" (ObligationAttested AttestedMaterialsAcknowledgement)
                       ],
                     TermsPermitted
                       [ Activation LicenseNameRefSalzWildmatch "restrictions 1 and 3" (ObligationShown ShownNotice),
                         Activation LicenseNameRefSalzWildmatch "restriction 4" (ObligationShown ShownChangesMarked)
                       ],
                     TermsPermitted [],
                     TermsPermitted [Activation LicenseNameRefUnicodeConvertUTF "its limitations on rights to redistribute" (ObligationShown ShownNotice)],
                     TermsPermitted [Activation LicenseNameRefUnicodeConvertUTF "its limitations on rights to redistribute" (ObligationShown ShownNotice)]
                   ]

    it "knows no license by another name" $
      fmap licenseName (licenseFor (LicenseNameOther "Some-License")) `shouldBe` Nothing

    it "permits every act of what every license it knows covers, which are all free, towards an audience we do not charge, of what is not modified, but for giving copies of an extended Vim, and of what the GFDL covers as part of a program" $
      forAllValid $ \activity ->
        [ name
        | name <- knownLicenseNames,
          Just license <- [licenseFor name],
          TermsForbidden acts <-
            [ evaluate
                license
                activity
                  { activityCommercial = CommercialNone,
                    activityModified = ModifiedUnchanged
                  }
            ],
          (name, acts) `notElem` [(LicenseNameVim, ActConvey :| []), (LicenseNameGFDL13OrLater, ActConvey :| [])]
        ]
          `shouldBe` []

    it "forbids, of what is modified, only modifying what BSD-4.3TAHOE covers and giving copies of what RSA-MD, Vim and the GFDL cover, towards an audience we do not charge" $
      forAllValid $ \activity ->
        [ (name, acts)
        | name <- knownLicenseNames,
          Just license <- [licenseFor name],
          TermsForbidden acts <-
            [ evaluate
                license
                activity
                  { activityCommercial = CommercialNone,
                    activityModified = ModifiedChanged
                  }
            ],
          (name, acts) `notElem` [(LicenseNameBSD43Tahoe, ActModify :| []), (LicenseNameRSAMD, ActConvey :| []), (LicenseNameVim, ActConvey :| []), (LicenseNameGFDL13OrLater, ActConvey :| [])]
        ]
          `shouldBe` []

    it "forbids towards an audience we charge only what it forbids towards one we do not, but for giving copies of what version 1 of the Artistic License covers" $
      forAllValid $ \activity ->
        [ (name, acts)
        | name <- knownLicenseNames,
          Just license <- [licenseFor name],
          TermsForbidden acts <- [evaluate license activity {activityCommercial = CommercialUse}],
          not (name `elem` [LicenseNameArtistic1, LicenseNameArtistic1Perl] && ActConvey `elem` acts),
          Just (TermsForbidden acts) /= fmap (\uncharged -> evaluate uncharged activity {activityCommercial = CommercialNone}) (licenseFor name)
        ]
          `shouldBe` []

    it "knows a license with an exception only where the exception's text names that license" $
      map
        (\(name, exception) -> fmap licenseName (licenseFor (LicenseNameWith name exception)))
        [ (LicenseNameGPL3Only, ExceptionNameGCC31),
          (LicenseNameMIT, ExceptionNameGCC31),
          (LicenseNameGPL2Only, ExceptionNameGCC31),
          (LicenseNameLGPL2Only, ExceptionNameGCC20),
          (LicenseNameGPL3OrLater, ExceptionNameGCC20),
          (LicenseNameGPL2OrLater, ExceptionNameBison22),
          (LicenseNameLGPL21OrLater, ExceptionNameBison22),
          (LicenseNameApache2, ExceptionNameLLVM),
          (LicenseNameMIT, ExceptionNameLLVM),
          (LicenseNameOther "Some-License", ExceptionNameLLVM)
        ]
        `shouldBe` [ Just (LicenseNameWith LicenseNameGPL3Only ExceptionNameGCC31),
                     Nothing,
                     Nothing,
                     Just (LicenseNameWith LicenseNameLGPL2Only ExceptionNameGCC20),
                     Nothing,
                     Just (LicenseNameWith LicenseNameGPL2OrLater ExceptionNameBison22),
                     Nothing,
                     Just (LicenseNameWith LicenseNameApache2 ExceptionNameLLVM),
                     Nothing,
                     Nothing
                   ]

    it "knows each exception with exactly the licenses its text is an exception to" $
      [ (exception, [name | name <- knownLicenseNames, Just _ <- [licenseFor (LicenseNameWith name exception)]])
      | exception <- [ExceptionNameBison22, ExceptionNameGCC20, ExceptionNameGCC31, ExceptionNameLLVM]
      ]
        `shouldBe` [ (ExceptionNameBison22, [LicenseNameGPL2Only, LicenseNameGPL2OrLater, LicenseNameGPL3Only, LicenseNameGPL3OrLater]),
                     (ExceptionNameGCC20, [LicenseNameGPL2Only, LicenseNameGPL2OrLater, LicenseNameLGPL2Only, LicenseNameLGPL2OrLater, LicenseNameLGPL21Only, LicenseNameLGPL21OrLater]),
                     (ExceptionNameGCC31, [LicenseNameGPL3Only, LicenseNameGPL3OrLater]),
                     (ExceptionNameLLVM, [LicenseNameApache2])
                   ]

    it "offers what an or-later license with an exception covers under only those later versions the exception names" $
      fmap licenseVersions (licenseFor (LicenseNameWith LicenseNameGPL2OrLater ExceptionNameGCC20))
        `shouldBe` Just [LicenseNameWith LicenseNameGPL2Only ExceptionNameGCC20]

    it "keeps the changes to a modified file under GCC's exception 2.0 to be stated, though it is linked into what is ours, as the exception says the GPL covers modifying it" $
      evaluate (licenseUnder policy (LicenseNameWith LicenseNameGPL2OrLater ExceptionNameGCC20)) (activityOf SectionStatic FormObject ModifiedChanged recipients)
        `shouldBe` TermsPermitted
          [ Activation (LicenseNameWith LicenseNameGPL2OrLater ExceptionNameGCC20) "§2(a)" (ObligationShown ShownChangedFiles),
            Activation (LicenseNameWith LicenseNameGPL2OrLater ExceptionNameGCC20) "§2(a)" (ObligationShown ShownChangesDated),
            Activation (LicenseNameWith LicenseNameGPL2OrLater ExceptionNameGCC20) "§2(b)" (ObligationAttested AttestedChangesLicensed)
          ]

    it "takes GCC's runtime exception to hold of the object code it is compiled into, as long as that is compiled by an Eligible Compilation Process, and not of copies in source form or apart from what it is compiled into" $
      map
        (\(use, form) -> evaluate (licenseUnder policy (LicenseNameWith LicenseNameGPL3OrLater ExceptionNameGCC31)) (activityOf use form ModifiedUnchanged recipients))
        [(SectionStatic, FormObject), (SectionEmbedded, FormBoth), (SectionShipped, FormObject)]
        `shouldBe` [ TermsPermitted [Activation (LicenseNameWith LicenseNameGPL3OrLater ExceptionNameGCC31) "§1" (ObligationAttested AttestedEligibleCompilation)],
                     TermsPermitted
                       [ Activation (LicenseNameWith LicenseNameGPL3OrLater ExceptionNameGCC31) "§4 and §5" (ObligationShown ShownNotice),
                         Activation (LicenseNameWith LicenseNameGPL3OrLater ExceptionNameGCC31) "§6" (ObligationShown ShownNotice),
                         Activation (LicenseNameWith LicenseNameGPL3OrLater ExceptionNameGCC31) "§6" (ObligationSourced SourcedSource),
                         Activation (LicenseNameWith LicenseNameGPL3OrLater ExceptionNameGCC31) "§1 and §6" (ObligationAttested AttestedBuildScripts),
                         Activation (LicenseNameWith LicenseNameGPL3OrLater ExceptionNameGCC31) "§5(c)" (ObligationOfProgram (OfProgramCombinedUnder LicenseNameGPL3OrLater)),
                         Activation (LicenseNameWith LicenseNameGPL3OrLater ExceptionNameGCC31) "§5(d)" (ObligationOfProgram OfProgramRuntimeNotices),
                         Activation (LicenseNameWith LicenseNameGPL3OrLater ExceptionNameGCC31) "§10" (ObligationAttested AttestedNoFurtherRestrictions),
                         Activation (LicenseNameWith LicenseNameGPL3OrLater ExceptionNameGCC31) "§11 and §12" (ObligationAttested AttestedNoConflictingObligations)
                       ],
                     TermsPermitted
                       [ Activation (LicenseNameWith LicenseNameGPL3OrLater ExceptionNameGCC31) "§6" (ObligationShown ShownNotice),
                         Activation (LicenseNameWith LicenseNameGPL3OrLater ExceptionNameGCC31) "§6" (ObligationSourced SourcedSource),
                         Activation (LicenseNameWith LicenseNameGPL3OrLater ExceptionNameGCC31) "§1 and §6" (ObligationAttested AttestedBuildScripts),
                         Activation (LicenseNameWith LicenseNameGPL3OrLater ExceptionNameGCC31) "§10" (ObligationAttested AttestedNoFurtherRestrictions),
                         Activation (LicenseNameWith LicenseNameGPL3OrLater ExceptionNameGCC31) "§11 and §12" (ObligationAttested AttestedNoConflictingObligations)
                       ]
                   ]

    it "takes Bison's exception to hold of what its skeleton is part of only as long as that is not itself a parser generator using it" $
      evaluate (licenseUnder policy (LicenseNameWith LicenseNameGPL3OrLater ExceptionNameBison22)) (activityOf SectionStatic FormObject ModifiedUnchanged recipients)
        `shouldBe` TermsPermitted [Activation (LicenseNameWith LicenseNameGPL3OrLater ExceptionNameBison22) "its special exception" (ObligationOfProgram OfProgramNoParserGenerator)]

    it "permits every act of what every license it knows covers with any exception it knows, towards an audience we do not charge" $
      forAllValid $ \activity ->
        forAllValid $ \exception ->
          [name | name <- knownLicenseNames, Just license <- [licenseFor (LicenseNameWith name exception)], TermsForbidden _ <- [evaluate license activity {activityCommercial = CommercialNone}]]
            `shouldBe` []

    -- [check:tag GoldenLicenseObligations]
    -- Mutation is off for the code that refers to this, because this covers
    -- every case of it.
    -- Keep it covering every case when that code changes, or turn mutation
    -- back on there.
    it "knows what every license obliges us to towards every kind of audience, and where it says so" $
      let declaring =
            policy
              { policyLicenseTerms =
                  Map.fromList
                    [ ("LicenseRef-Notice", LicenseTerms AsksNotice "It asks that its notice be kept."),
                      ("LicenseRef-Nothing", LicenseTerms AsksNothing "It asks nothing.")
                    ]
              }
       in pureGoldenStringFile "test_resources/license-obligations.txt" $
            unlines
              [ unwords
                  [ concat [Text.unpack (renderLicenseName name), ","],
                    concat [Text.unpack (renderSection use), ","],
                    concat [formName, ","],
                    concat [modifiedName, ","],
                    concat [audienceName, ":"],
                    case evaluate (licenseUnder declaring name) (activityOf use form partModified audience) {activityConveyed = conveyedTo} of
                      TermsForbidden acts -> unwords ["forbids", List.intercalate ", " (map (Text.unpack . renderAct) (NE.toList acts))]
                      TermsPermitted [] -> "nothing"
                      TermsPermitted activations ->
                        unwords
                          [ concat [Text.unpack (renderObligation (activationObligation activation)), " (", Text.unpack (activationCitation activation), ")"]
                          | activation <- activations
                          ]
                  ]
              | name <- knownLicenseNames ++ [LicenseNameWith LicenseNameMIT ExceptionNameLLVM, LicenseNameOther "Some-License", LicenseNameOther "LicenseRef-Notice", LicenseNameOther "LicenseRef-Nothing"],
                (use, formName, form) <-
                  [ (SectionStatic, "object", FormObject),
                    (SectionDynamic, "object", FormObject),
                    (SectionDynamic, "with scripts", FormBoth),
                    (SectionShipped, "object", FormObject),
                    (SectionShipped, "source", FormSource),
                    (SectionShipped, "with scripts", FormBoth),
                    (SectionEmbedded, "both", FormBoth)
                  ],
                (modifiedName, partModified) <- [("unmodified", ModifiedUnchanged), ("modified", ModifiedChanged)],
                (audienceName, audience, conveyedTo) <-
                  [ ("receiving", recipients, ConveyedCopies),
                    ( "receiving in an advertised consumer product",
                      recipients
                        { audienceAdvertising = AdvertisingDone,
                          audienceUserProduct = UserProductIncluded
                        },
                      ConveyedCopies
                    ),
                    ("over a network", recipients {audienceDelivery = DeliveryService}, ConveyedNothing),
                    ( "receiving without being charged, advertised to",
                      recipients
                        { audienceCommercial = CommercialNone,
                          audienceAdvertising = AdvertisingDone
                        },
                      ConveyedCopies
                    )
                  ]
              ]

    it "owes an audience that neither receives nor uses a part nothing for it" $
      forAllValid $ \use ->
        forAllValid $ \form ->
          forAllValid $ \partModified ->
            [ (name, activations)
            | name <- knownLicenseNames,
              Just license <- [licenseFor name],
              TermsPermitted activations@(_ : _) <- [evaluate license (activityOf use form partModified recipients) {activityConveyed = ConveyedNothing}]
            ]
              `shouldBe` []

    it "owes the acknowledgement of a license with an advertising clause to an audience it is advertised to, whether or not it receives it" $
      forAllValid $ \use ->
        evaluate
          (licenseUnder policy LicenseNameBSD4Clause)
          (activityOf use FormObject ModifiedUnchanged recipients {audienceAdvertising = AdvertisingDone}) {activityConveyed = ConveyedNothing}
          `shouldBe` TermsPermitted
            [ Activation LicenseNameBSD4Clause "condition 3" (ObligationAttested AttestedAdvertisingAcknowledgement),
              Activation LicenseNameBSD4Clause "condition 4" (ObligationAttested AttestedNoEndorsement)
            ]

    it "owes no acknowledgement in advertising of what BSD-4-Clause-UC covers, as the University of California rescinded that clause, but still forbids endorsing with its names" $
      evaluate
        (licenseUnder policy LicenseNameBSD4ClauseUC)
        (activityOf SectionStatic FormObject ModifiedUnchanged recipients {audienceAdvertising = AdvertisingDone})
        `shouldBe` TermsPermitted
          [ Activation LicenseNameBSD4ClauseUC "conditions 1 and 2" (ObligationShown ShownNotice),
            Activation LicenseNameBSD4ClauseUC "condition 4" (ObligationAttested AttestedNoEndorsement)
          ]

    it "forbids modifying what BSD-4.3TAHOE covers, as its text grants only redistribution and use" $
      map
        (\partModified -> evaluate (licenseUnder policy LicenseNameBSD43Tahoe) (activityOf SectionShipped FormObject partModified recipients))
        [ModifiedUnchanged, ModifiedChanged]
        `shouldBe` [ TermsPermitted
                       [ Activation LicenseNameBSD43Tahoe "that the notice is duplicated in all forms" (ObligationShown ShownNotice),
                         Activation LicenseNameBSD43Tahoe "that documentation and other materials acknowledge the University" (ObligationAttested AttestedMaterialsAcknowledgement)
                       ],
                     TermsForbidden (ActModify :| [])
                   ]

    it "owes the acknowledgement BSD-4.3TAHOE asks in the documentation and other materials of what it is part of that we give or serve, and nothing for running it" $
      map
        (evaluate (licenseUnder policy LicenseNameBSD43Tahoe))
        [ (activityOf SectionStatic FormObject ModifiedUnchanged recipients {audienceDelivery = DeliveryService}) {activityConveyed = ConveyedNothing},
          activityOf SectionServed FormSource ModifiedUnchanged recipients {audienceDelivery = DeliveryService}
        ]
        `shouldBe` [ TermsPermitted [],
                     TermsPermitted
                       [ Activation LicenseNameBSD43Tahoe "that the notice is duplicated in all forms" (ObligationShown ShownNotice),
                         Activation LicenseNameBSD43Tahoe "that documentation and other materials acknowledge the University" (ObligationAttested AttestedMaterialsAcknowledgement)
                       ]
                   ]

    it "owes the identification RSA-MD asks in the material mentioning what it covers that we give or serve, and nothing for running it, and forbids giving copies of a derived work, which it grants only to make and use" $
      map
        (evaluate (licenseUnder policy LicenseNameRSAMD))
        [ activityOf SectionStatic FormObject ModifiedUnchanged recipients,
          activityOf SectionStatic FormObject ModifiedChanged recipients,
          (activityOf SectionStatic FormObject ModifiedChanged recipients {audienceDelivery = DeliveryService}) {activityConveyed = ConveyedNothing},
          activityOf SectionServed FormSource ModifiedUnchanged recipients {audienceDelivery = DeliveryService}
        ]
        `shouldBe` [ TermsPermitted
                       [ Activation LicenseNameRSAMD "that the notice is retained in copies" (ObligationShown ShownNotice),
                         Activation LicenseNameRSAMD "that material mentioning it identifies it as RSA's" (ObligationAttested AttestedMaterialsAcknowledgement)
                       ],
                     TermsForbidden (ActConvey :| []),
                     TermsPermitted [],
                     TermsPermitted
                       [ Activation LicenseNameRSAMD "that the notice is retained in copies" (ObligationShown ShownNotice),
                         Activation LicenseNameRSAMD "that material mentioning it identifies it as RSA's" (ObligationAttested AttestedMaterialsAcknowledgement)
                       ]
                   ]

    it "asks that what is embedded under the LGPL can be relinked, as what is compiled in" $
      evaluate (licenseUnder policy LicenseNameLGPL21Only) (activityOf SectionEmbedded FormBoth ModifiedUnchanged recipients)
        `shouldBe` TermsPermitted
          [ Activation LicenseNameLGPL21Only "§1" (ObligationShown ShownNotice),
            Activation LicenseNameLGPL21Only "§1 and §4" (ObligationShown ShownNotice),
            Activation LicenseNameLGPL21Only "§4" (ObligationSourced SourcedSource),
            Activation LicenseNameLGPL21Only "§0 and §4" (ObligationAttested AttestedBuildScripts),
            Activation LicenseNameLGPL21Only "§6(a)" (ObligationOfProgram OfProgramRelinkable),
            Activation LicenseNameLGPL21Only "§6" (ObligationOfProgram OfProgramModificationPermitted),
            Activation LicenseNameLGPL21Only "§6" (ObligationOfProgram OfProgramRuntimeNotices),
            Activation LicenseNameLGPL21Only "§10" (ObligationAttested AttestedNoFurtherRestrictions),
            Activation LicenseNameLGPL21Only "§11" (ObligationAttested AttestedNoConflictingObligations)
          ]

    it "owes those who use a modified program under the AGPL over a network its source, though it is only shipped" $
      evaluate
        (licenseUnder policy LicenseNameAGPL3Only)
        ( activityOf
            SectionShipped
            FormObject
            ModifiedChanged
            recipients {audienceDelivery = DeliveryService}
        )
          { activityConveyed = ConveyedNothing
          }
        `shouldBe` TermsPermitted
          [ Activation LicenseNameAGPL3Only "§13" (ObligationSourced SourcedNetworkSource),
            Activation LicenseNameAGPL3Only "§1 and §13" (ObligationAttested AttestedBuildScripts),
            Activation LicenseNameAGPL3Only "§5(c), as §13 conveys its source to them" (ObligationAttested AttestedChangesLicensed),
            Activation LicenseNameAGPL3Only "§10, as §13 conveys its source to them" (ObligationAttested AttestedNoFurtherRestrictions),
            Activation LicenseNameAGPL3Only "§11 and §12, as §13 conveys its source to them" (ObligationAttested AttestedNoConflictingObligations)
          ]

    it "permits giving copies of what Artistic 1.0 covers to an audience we charge only where we do not advertise it, which may advertise it as our own product, as its §5 forbids" $
      map
        (\audience -> evaluate (licenseUnder policy LicenseNameArtistic1) (activityOf SectionShipped FormSource ModifiedUnchanged audience))
        [ recipients,
          recipients {audienceAdvertising = AdvertisingDone},
          recipients
            { audienceAdvertising = AdvertisingDone,
              audienceCommercial = CommercialNone
            }
        ]
        `shouldBe` [ TermsPermitted [Activation LicenseNameArtistic1 "§1" (ObligationShown ShownNotice), Activation LicenseNameArtistic1 "§5" (ObligationAttested AttestedNotSoldAlone)],
                     TermsForbidden (ActConvey :| []),
                     TermsPermitted
                       [ Activation LicenseNameArtistic1 "§1" (ObligationShown ShownNotice),
                         Activation LicenseNameArtistic1 "§8" (ObligationAttested AttestedNoEndorsement)
                       ]
                   ]

    it "permits giving copies of what Artistic 2.0 covers to an audience we charge, owing that it is not sold by itself, as its §7 forbids a licensing fee for it alone" $
      map
        (\audience -> evaluate (licenseUnder policy LicenseNameArtistic2) (activityOf SectionShipped FormSource ModifiedUnchanged audience))
        [recipients, recipients {audienceCommercial = CommercialNone}]
        `shouldBe` [ TermsPermitted
                       [ Activation LicenseNameArtistic2 "§2" (ObligationShown ShownNotice),
                         Activation LicenseNameArtistic2 "§7" (ObligationAttested AttestedNotSoldAlone)
                       ],
                     TermsPermitted [Activation LicenseNameArtistic2 "§2" (ObligationShown ShownNotice)]
                   ]

    it "owes the source of what the GPL covers only for copies in object form, which are not their own source" $
      map
        (\(name, form) -> evaluate (licenseUnder policy name) (activityOf SectionShipped form ModifiedUnchanged recipients))
        [(LicenseNameGPL2Only, FormSource), (LicenseNameGPL2Only, FormObject), (LicenseNameGPL3Only, FormSource), (LicenseNameGPL3Only, FormObject)]
        `shouldBe` [ TermsPermitted
                       [ Activation LicenseNameGPL2Only "§1" (ObligationShown ShownNotice),
                         Activation LicenseNameGPL2Only "§6" (ObligationAttested AttestedNoFurtherRestrictions),
                         Activation LicenseNameGPL2Only "§7" (ObligationAttested AttestedNoConflictingObligations)
                       ],
                     TermsPermitted
                       [ Activation LicenseNameGPL2Only "§1 and §3" (ObligationShown ShownNotice),
                         Activation LicenseNameGPL2Only "§3" (ObligationSourced SourcedSource),
                         Activation LicenseNameGPL2Only "§6" (ObligationAttested AttestedNoFurtherRestrictions),
                         Activation LicenseNameGPL2Only "§3" (ObligationAttested AttestedBuildScripts),
                         Activation LicenseNameGPL2Only "§7" (ObligationAttested AttestedNoConflictingObligations)
                       ],
                     TermsPermitted
                       [ Activation LicenseNameGPL3Only "§4 and §5" (ObligationShown ShownNotice),
                         Activation LicenseNameGPL3Only "§10" (ObligationAttested AttestedNoFurtherRestrictions),
                         Activation LicenseNameGPL3Only "§11 and §12" (ObligationAttested AttestedNoConflictingObligations)
                       ],
                     TermsPermitted
                       [ Activation LicenseNameGPL3Only "§6" (ObligationShown ShownNotice),
                         Activation LicenseNameGPL3Only "§6" (ObligationSourced SourcedSource),
                         Activation LicenseNameGPL3Only "§1 and §6" (ObligationAttested AttestedBuildScripts),
                         Activation LicenseNameGPL3Only "§10" (ObligationAttested AttestedNoFurtherRestrictions),
                         Activation LicenseNameGPL3Only "§11 and §12" (ObligationAttested AttestedNoConflictingObligations)
                       ]
                   ]

    it "asks of the changes to a modified part conveyed in both forms what the text of each license asks, and no more" $
      [ (name, [(activationCitation activation, activationObligation activation) | activation <- activations, activationObligation activation `elem` [ObligationShown ShownChangesMarked, ObligationShown ShownChangesDated, ObligationShown ShownChangedFiles, ObligationShown ShownChangesDiff, ObligationShown ShownChangesSummary]])
      | name <-
          [ LicenseNameGPL2Only,
            LicenseNameLGPL21Only,
            LicenseNameGPL3Only,
            LicenseNameAGPL3Only,
            LicenseNameLGPL3Only,
            LicenseNameApache2,
            LicenseNameArtistic1,
            LicenseNameArtistic2,
            LicenseNameEUPL12,
            LicenseNamePython2,
            LicenseNameInfoZIP,
            LicenseNameSpencer86,
            LicenseNameSpencer99,
            LicenseNameBoehmGC,
            LicenseNameBzip2106,
            LicenseNameZlib,
            LicenseNameUnicodeDFS2015,
            LicenseNameRefMITSIPB,
            LicenseNameRefCostelloPunycode,
            LicenseNameCCBY4,
            LicenseNameMPL2,
            LicenseNameMIT
          ],
        TermsPermitted activations <- [evaluate (licenseUnder policy name) (activityOf SectionShipped FormBoth ModifiedChanged recipients {audienceCommercial = CommercialNone})]
      ]
        `shouldBe` [ (LicenseNameGPL2Only, [("§2(a)", ObligationShown ShownChangedFiles), ("§2(a)", ObligationShown ShownChangesDated)]),
                     (LicenseNameLGPL21Only, [("§2(b)", ObligationShown ShownChangedFiles), ("§2(b)", ObligationShown ShownChangesDated)]),
                     (LicenseNameGPL3Only, [("§5(a)", ObligationShown ShownChangesMarked), ("§5(a)", ObligationShown ShownChangesDated)]),
                     (LicenseNameAGPL3Only, [("§5(a)", ObligationShown ShownChangesMarked), ("§5(a)", ObligationShown ShownChangesDated)]),
                     (LicenseNameLGPL3Only, [("GPL-3.0 §5(a)", ObligationShown ShownChangesMarked), ("GPL-3.0 §5(a)", ObligationShown ShownChangesDated)]),
                     (LicenseNameApache2, [("§4(b)", ObligationShown ShownChangedFiles)]),
                     (LicenseNameArtistic1, [("§3", ObligationShown ShownChangesDiff), ("§3", ObligationShown ShownChangesDated)]),
                     (LicenseNameArtistic2, [("§4", ObligationShown ShownChangesDiff)]),
                     (LicenseNameEUPL12, [("Article 5, Attribution right", ObligationShown ShownChangesMarked), ("Article 5, Attribution right", ObligationShown ShownChangesDated)]),
                     (LicenseNamePython2, [("§3", ObligationShown ShownChangesSummary)]),
                     (LicenseNameInfoZIP, [("its third restriction", ObligationShown ShownChangesMarked)]),
                     (LicenseNameSpencer86, [("condition 3", ObligationShown ShownChangesMarked)]),
                     (LicenseNameSpencer99, [("its permission notice", ObligationShown ShownChangesSummary)]),
                     (LicenseNameBoehmGC, [("its permission notice", ObligationShown ShownChangesMarked)]),
                     (LicenseNameBzip2106, [("condition 3", ObligationShown ShownChangesMarked)]),
                     (LicenseNameZlib, [("condition 2", ObligationShown ShownChangesMarked)]),
                     (LicenseNameUnicodeDFS2015, [("(c)", ObligationShown ShownChangesMarked)]),
                     (LicenseNameRefMITSIPB, [("its permission notice", ObligationShown ShownChangesMarked)]),
                     (LicenseNameRefCostelloPunycode, [("its permission notice", ObligationShown ShownChangesMarked)]),
                     (LicenseNameCCBY4, [("§3(a)(1)(B)", ObligationShown ShownChangesMarked)]),
                     (LicenseNameMPL2, []),
                     (LicenseNameMIT, [])
                   ]

    it "owes the notice that a modified part under the EUPL was modified, with its date, to those who use it over a network, as Article 1 counts giving them access as distributing it" $
      evaluate
        (licenseUnder policy LicenseNameEUPL12)
        ( activityOf
            SectionShipped
            FormObject
            ModifiedChanged
            recipients {audienceDelivery = DeliveryService}
        )
          { activityConveyed = ConveyedNothing
          }
        `shouldBe` TermsPermitted
          [ Activation LicenseNameEUPL12 "Article 5, Attribution right, as Article 1 counts access over a network" (ObligationShown ShownNotice),
            Activation LicenseNameEUPL12 "Article 5, Provision of Source Code, as Article 1 counts access over a network" (ObligationSourced SourcedSource),
            Activation LicenseNameEUPL12 "Article 5, Attribution right, as Article 1 counts access over a network" (ObligationShown ShownChangesMarked),
            Activation LicenseNameEUPL12 "Article 5, Attribution right, as Article 1 counts access over a network" (ObligationShown ShownChangesDated),
            Activation LicenseNameEUPL12 "Article 5, Copyleft clause, as Article 1 counts access over a network" (ObligationAttested AttestedNoFurtherRestrictions),
            Activation LicenseNameEUPL12 "Article 5, Copyleft clause, as Article 1 counts access over a network" (ObligationAttested AttestedChangesLicensed)
          ]

    it "owes that no further restrictions are imposed on what the licenses that forbid them cover, and that no conflicting obligation holds where they forbid that, to those who receive it" $
      [ (name, [(activationCitation activation, activationObligation activation) | activation <- activations, activationObligation activation `elem` [ObligationAttested AttestedNoFurtherRestrictions, ObligationAttested AttestedNoConflictingObligations]])
      | name <-
          [ LicenseNameGPL1OrLater,
            LicenseNameGPL2Only,
            LicenseNameGPL3Only,
            LicenseNameAGPL3Only,
            LicenseNameLGPL2Only,
            LicenseNameLGPL21Only,
            LicenseNameLGPL3Only,
            LicenseNameMPL2,
            LicenseNameEUPL12,
            LicenseNameCCBY4,
            LicenseNameOFL11,
            LicenseNameApache2,
            LicenseNameMIT
          ],
        TermsPermitted activations <- [evaluate (licenseUnder policy name) (activityOf SectionShipped FormObject ModifiedUnchanged recipients {audienceCommercial = CommercialNone})]
      ]
        `shouldBe` [ (LicenseNameGPL1OrLater, [("§6", ObligationAttested AttestedNoFurtherRestrictions)]),
                     (LicenseNameGPL2Only, [("§6", ObligationAttested AttestedNoFurtherRestrictions), ("§7", ObligationAttested AttestedNoConflictingObligations)]),
                     (LicenseNameGPL3Only, [("§10", ObligationAttested AttestedNoFurtherRestrictions), ("§11 and §12", ObligationAttested AttestedNoConflictingObligations)]),
                     (LicenseNameAGPL3Only, [("§10", ObligationAttested AttestedNoFurtherRestrictions), ("§11 and §12", ObligationAttested AttestedNoConflictingObligations)]),
                     (LicenseNameLGPL2Only, [("§10", ObligationAttested AttestedNoFurtherRestrictions), ("§11", ObligationAttested AttestedNoConflictingObligations)]),
                     (LicenseNameLGPL21Only, [("§10", ObligationAttested AttestedNoFurtherRestrictions), ("§11", ObligationAttested AttestedNoConflictingObligations)]),
                     (LicenseNameLGPL3Only, [("GPL-3.0 §10", ObligationAttested AttestedNoFurtherRestrictions), ("GPL-3.0 §11 and §12", ObligationAttested AttestedNoConflictingObligations)]),
                     (LicenseNameMPL2, [("§3.1 and §3.2(b)", ObligationAttested AttestedNoFurtherRestrictions)]),
                     (LicenseNameEUPL12, [("Article 5, Copyleft clause", ObligationAttested AttestedNoFurtherRestrictions)]),
                     (LicenseNameCCBY4, [("§2(a)(5)(B) and §3(a)(4)", ObligationAttested AttestedNoFurtherRestrictions)]),
                     (LicenseNameOFL11, [("condition 5", ObligationAttested AttestedNoFurtherRestrictions)]),
                     (LicenseNameApache2, []),
                     (LicenseNameMIT, [])
                   ]

    it "owes the notices the GPL and the LGPL ask what a modified or combined copy shows as it runs, to those who receive it" $
      [ (name, use, partModified, [activationCitation activation | activation <- activations, activationObligation activation == ObligationOfProgram OfProgramRuntimeNotices])
      | name <- [LicenseNameGPL1OrLater, LicenseNameGPL2Only, LicenseNameGPL3Only, LicenseNameLGPL2Only, LicenseNameLGPL21Only, LicenseNameLGPL3Only, LicenseNameMPL2],
        (use, partModified) <- [(SectionShipped, ModifiedUnchanged), (SectionShipped, ModifiedChanged), (SectionDynamic, ModifiedUnchanged)],
        TermsPermitted activations <- [evaluate (licenseUnder policy name) (activityOf use FormObject partModified recipients)]
      ]
        `shouldBe` [ (LicenseNameGPL1OrLater, SectionShipped, ModifiedUnchanged, []),
                     (LicenseNameGPL1OrLater, SectionShipped, ModifiedChanged, ["§2(c)"]),
                     (LicenseNameGPL1OrLater, SectionDynamic, ModifiedUnchanged, ["§2(c)"]),
                     (LicenseNameGPL2Only, SectionShipped, ModifiedUnchanged, []),
                     (LicenseNameGPL2Only, SectionShipped, ModifiedChanged, ["§2(c)"]),
                     (LicenseNameGPL2Only, SectionDynamic, ModifiedUnchanged, ["§2(c)"]),
                     (LicenseNameGPL3Only, SectionShipped, ModifiedUnchanged, []),
                     (LicenseNameGPL3Only, SectionShipped, ModifiedChanged, ["§5(d)"]),
                     (LicenseNameGPL3Only, SectionDynamic, ModifiedUnchanged, ["§5(d)"]),
                     (LicenseNameLGPL2Only, SectionShipped, ModifiedUnchanged, []),
                     (LicenseNameLGPL2Only, SectionShipped, ModifiedChanged, []),
                     (LicenseNameLGPL2Only, SectionDynamic, ModifiedUnchanged, ["§6"]),
                     (LicenseNameLGPL21Only, SectionShipped, ModifiedUnchanged, []),
                     (LicenseNameLGPL21Only, SectionShipped, ModifiedChanged, []),
                     (LicenseNameLGPL21Only, SectionDynamic, ModifiedUnchanged, ["§6"]),
                     (LicenseNameLGPL3Only, SectionShipped, ModifiedUnchanged, []),
                     (LicenseNameLGPL3Only, SectionShipped, ModifiedChanged, ["GPL-3.0 §5(d)"]),
                     (LicenseNameLGPL3Only, SectionDynamic, ModifiedUnchanged, ["§4(c)"]),
                     (LicenseNameMPL2, SectionShipped, ModifiedUnchanged, []),
                     (LicenseNameMPL2, SectionShipped, ModifiedChanged, []),
                     (LicenseNameMPL2, SectionDynamic, ModifiedUnchanged, [])
                   ]

    it "owes that the changes made to a modified part are under its license, or as it otherwise asks of a modified version, where its license asks that" $
      [ (name, [activationCitation activation | activation <- activations, activationObligation activation == ObligationAttested AttestedChangesLicensed])
      | name <-
          [ LicenseNameGPL1OrLater,
            LicenseNameGPL2Only,
            LicenseNameGPL3Only,
            LicenseNameAGPL3Only,
            LicenseNameLGPL2Only,
            LicenseNameLGPL21Only,
            LicenseNameLGPL3Only,
            LicenseNameMPL2,
            LicenseNameEUPL12,
            LicenseNameArtistic1,
            LicenseNameArtistic1Perl,
            LicenseNameArtistic2,
            LicenseNameApache2,
            LicenseNameWith LicenseNameGPL2OrLater ExceptionNameGCC20
          ],
        TermsPermitted activations <- [evaluate (licenseUnder policy name) (activityOf SectionStatic FormObject ModifiedChanged recipients {audienceCommercial = CommercialNone})]
      ]
        `shouldBe` [ (LicenseNameGPL1OrLater, ["§2(b)"]),
                     (LicenseNameGPL2Only, ["§2(b)"]),
                     (LicenseNameGPL3Only, ["§5(c)"]),
                     (LicenseNameAGPL3Only, ["§5(c)"]),
                     (LicenseNameLGPL2Only, ["§2(a), §2(c) and §2(d)"]),
                     (LicenseNameLGPL21Only, ["§2(a), §2(c) and §2(d)"]),
                     (LicenseNameLGPL3Only, ["GPL-3.0 §5(c)"]),
                     (LicenseNameMPL2, ["§3.1"]),
                     (LicenseNameEUPL12, ["Article 5, Copyleft clause"]),
                     (LicenseNameArtistic1, ["§3, at least one of (a) to (d)"]),
                     (LicenseNameArtistic1Perl, ["§3, at least one of (a) to (d)"]),
                     (LicenseNameArtistic2, ["§4 and §6, one of (a) to (c)"]),
                     (LicenseNameApache2, []),
                     (LicenseNameWith LicenseNameGPL2OrLater ExceptionNameGCC20, ["§2(b)"])
                   ]

    it "owes that the changes made to a modified part under the AGPL or the EUPL are under its license to those who use it over a network" $
      [ (name, [activationCitation activation | activation <- activations, activationObligation activation == ObligationAttested AttestedChangesLicensed])
      | name <- [LicenseNameGPL3Only, LicenseNameAGPL3Only, LicenseNameEUPL12],
        TermsPermitted activations <-
          [ evaluate
              (licenseUnder policy name)
              ( activityOf
                  SectionShipped
                  FormObject
                  ModifiedChanged
                  recipients {audienceDelivery = DeliveryService}
              )
                { activityConveyed = ConveyedNothing
                }
          ]
      ]
        `shouldBe` [ (LicenseNameGPL3Only, []),
                     (LicenseNameAGPL3Only, ["§5(c), as §13 conveys its source to them"]),
                     (LicenseNameEUPL12, ["Article 5, Copyleft clause, as Article 1 counts access over a network"])
                   ]

    it "owes the scripts that control compilation and installation with the source of copies in object form, where the license counts them as part of it" $
      [ (name, [activationCitation activation | activation <- activations, activationObligation activation == ObligationAttested AttestedBuildScripts])
      | name <- [LicenseNameGPL1OrLater, LicenseNameGPL2Only, LicenseNameGPL3Only, LicenseNameAGPL3Only, LicenseNameLGPL2Only, LicenseNameLGPL21Only, LicenseNameLGPL3Only, LicenseNameMPL2, LicenseNameEUPL12],
        TermsPermitted activations <- [evaluate (licenseUnder policy name) (activityOf SectionShipped FormObject ModifiedUnchanged recipients)]
      ]
        `shouldBe` [ (LicenseNameGPL1OrLater, []),
                     (LicenseNameGPL2Only, ["§3"]),
                     (LicenseNameGPL3Only, ["§1 and §6"]),
                     (LicenseNameAGPL3Only, ["§1 and §6"]),
                     (LicenseNameLGPL2Only, ["§0 and §4"]),
                     (LicenseNameLGPL21Only, ["§0 and §4"]),
                     (LicenseNameLGPL3Only, ["GPL-3.0 §1 and §6"]),
                     (LicenseNameMPL2, []),
                     (LicenseNameEUPL12, [])
                   ]

    it "owes, of what the LGPL covers and what is ours loads, that it can be replaced with a modified version of it, as its shared library mechanism asks, and of what is ours compiles in that it can be relinked" $
      [ (name, use, [(activationCitation activation, activationObligation activation) | activation <- activations, activationObligation activation `elem` [ObligationOfProgram OfProgramRelinkable, ObligationOfProgram OfProgramReplaceable]])
      | name <- [LicenseNameLGPL2Only, LicenseNameLGPL21Only, LicenseNameLGPL3Only],
        use <- [SectionStatic, SectionDynamic, SectionShipped],
        TermsPermitted activations <- [evaluate (licenseUnder policy name) (activityOf use FormObject ModifiedUnchanged recipients)]
      ]
        `shouldBe` [ (LicenseNameLGPL2Only, SectionStatic, [("§6(a)", ObligationOfProgram OfProgramRelinkable)]),
                     (LicenseNameLGPL2Only, SectionDynamic, [("§6(a), as what loads it relinks it", ObligationOfProgram OfProgramReplaceable)]),
                     (LicenseNameLGPL2Only, SectionShipped, []),
                     (LicenseNameLGPL21Only, SectionStatic, [("§6(a)", ObligationOfProgram OfProgramRelinkable)]),
                     (LicenseNameLGPL21Only, SectionDynamic, [("§6(b)", ObligationOfProgram OfProgramReplaceable)]),
                     (LicenseNameLGPL21Only, SectionShipped, []),
                     (LicenseNameLGPL3Only, SectionStatic, [("§4(d)", ObligationOfProgram OfProgramRelinkable)]),
                     (LicenseNameLGPL3Only, SectionDynamic, [("§4(d)(1)", ObligationOfProgram OfProgramReplaceable)]),
                     (LicenseNameLGPL3Only, SectionShipped, [])
                   ]

    it "owes that no further restrictions are imposed on what the AGPL and the EUPL cover to those who use it over a network, but nothing of what CC-BY 4.0 covers" $
      [ (name, [(activationCitation activation, activationObligation activation) | activation <- activations, activationObligation activation `elem` [ObligationAttested AttestedNoFurtherRestrictions, ObligationAttested AttestedNoConflictingObligations]])
      | name <- [LicenseNameGPL3Only, LicenseNameAGPL3Only, LicenseNameEUPL12, LicenseNameCCBY4],
        TermsPermitted activations <-
          [ evaluate
              (licenseUnder policy name)
              ( activityOf
                  SectionStatic
                  FormObject
                  ModifiedUnchanged
                  recipients {audienceDelivery = DeliveryService}
              )
                { activityConveyed = ConveyedNothing
                }
          ]
      ]
        `shouldBe` [ (LicenseNameGPL3Only, []),
                     (LicenseNameAGPL3Only, [("§10, as §13 conveys its source to them", ObligationAttested AttestedNoFurtherRestrictions), ("§11 and §12, as §13 conveys its source to them", ObligationAttested AttestedNoConflictingObligations)]),
                     (LicenseNameEUPL12, [("Article 5, Copyleft clause, as Article 1 counts access over a network", ObligationAttested AttestedNoFurtherRestrictions)]),
                     (LicenseNameCCBY4, [])
                   ]

    it "owes that a modified version is not named as the original where a license reserves its names, and that a font is not sold by itself, to those who receive it" $
      [ (name, partModified, commercialUse, [(activationCitation activation, activationObligation activation) | activation <- activations, activationObligation activation `elem` [ObligationAttested AttestedDistinctName, ObligationAttested AttestedNotSoldAlone]])
      | name <- [LicenseNameOFL11, LicenseNameInfoZIP, LicenseNameOpenSSL, LicenseNameMIT],
        (partModified, commercialUse) <- [(ModifiedUnchanged, CommercialNone), (ModifiedChanged, CommercialNone), (ModifiedUnchanged, CommercialUse)],
        TermsPermitted activations <- [evaluate (licenseUnder policy name) (activityOf SectionShipped FormObject partModified recipients {audienceCommercial = commercialUse})]
      ]
        `shouldBe` [ (LicenseNameOFL11, ModifiedUnchanged, CommercialNone, []),
                     (LicenseNameOFL11, ModifiedChanged, CommercialNone, [("condition 3", ObligationAttested AttestedDistinctName)]),
                     (LicenseNameOFL11, ModifiedUnchanged, CommercialUse, [("condition 1", ObligationAttested AttestedNotSoldAlone)]),
                     (LicenseNameInfoZIP, ModifiedUnchanged, CommercialNone, []),
                     (LicenseNameInfoZIP, ModifiedChanged, CommercialNone, [("its third restriction", ObligationAttested AttestedDistinctName)]),
                     (LicenseNameInfoZIP, ModifiedUnchanged, CommercialUse, []),
                     (LicenseNameOpenSSL, ModifiedUnchanged, CommercialNone, []),
                     (LicenseNameOpenSSL, ModifiedChanged, CommercialNone, [("condition 5", ObligationAttested AttestedDistinctName)]),
                     (LicenseNameOpenSSL, ModifiedUnchanged, CommercialUse, []),
                     (LicenseNameMIT, ModifiedUnchanged, CommercialNone, []),
                     (LicenseNameMIT, ModifiedChanged, CommercialNone, []),
                     (LicenseNameMIT, ModifiedUnchanged, CommercialUse, [])
                   ]

    it "owes that what is derived from OpenSSL is not called OpenSSL where it is combined with what is ours" $
      [activation | TermsPermitted activations <- [evaluate (licenseUnder policy LicenseNameOpenSSL) (activityOf SectionStatic FormObject ModifiedUnchanged recipients)], activation <- activations]
        `shouldBe` [ Activation LicenseNameOpenSSL "conditions 1 and 2" (ObligationShown ShownNotice),
                     Activation LicenseNameOpenSSL "condition 5" (ObligationAttested AttestedDistinctName)
                   ]

    it "owes that the names a license reserves are not used to endorse what it covers to an audience it is advertised to, where its text forbids that" $ do
      let advertisedFree =
            recipients
              { audienceAdvertising = AdvertisingDone,
                audienceCommercial = CommercialNone
              }
      [ (name, [activationCitation activation | activation <- activations, activationObligation activation == ObligationAttested AttestedNoEndorsement])
        | name <-
            [ LicenseNameBSD3Clause,
              LicenseNameBSD4Clause,
              LicenseNameBSD4ClauseUC,
              LicenseNameBSD43Tahoe,
              LicenseNameOpenSSL,
              LicenseNameSleepycat,
              LicenseNameNCSA,
              LicenseNameBrianGladman3Clause,
              LicenseNameBzip2106,
              LicenseNameX11,
              LicenseNameCurl,
              LicenseNameICU,
              LicenseNameUnicodeDFS2015,
              LicenseNameUnicodeDFS2016,
              LicenseNameUnicode3,
              LicenseNameRefMITSIPB,
              LicenseNameArtistic1,
              LicenseNameArtistic1Perl,
              LicenseNameOFL11,
              LicenseNameMIT,
              LicenseNameBSD2Clause
            ],
          TermsPermitted activations <- [evaluate (licenseUnder policy name) (activityOf SectionShipped FormObject ModifiedUnchanged advertisedFree)]
        ]
        `shouldBe` [ (LicenseNameBSD3Clause, ["condition 3"]),
                     (LicenseNameBSD4Clause, ["condition 4"]),
                     (LicenseNameBSD4ClauseUC, ["condition 4"]),
                     (LicenseNameBSD43Tahoe, ["its permission notice"]),
                     (LicenseNameOpenSSL, ["condition 4"]),
                     (LicenseNameSleepycat, ["the conditions of its University notices"]),
                     (LicenseNameNCSA, ["its permission notice"]),
                     (LicenseNameBrianGladman3Clause, ["condition 3"]),
                     (LicenseNameBzip2106, ["condition 4"]),
                     (LicenseNameX11, ["its permission notice"]),
                     (LicenseNameCurl, ["its permission notice"]),
                     (LicenseNameICU, ["its permission notice"]),
                     (LicenseNameUnicodeDFS2015, ["its permission notice"]),
                     (LicenseNameUnicodeDFS2016, ["its permission notice"]),
                     (LicenseNameUnicode3, ["its permission notice"]),
                     (LicenseNameRefMITSIPB, ["its permission notice"]),
                     (LicenseNameArtistic1, ["§8"]),
                     (LicenseNameArtistic1Perl, ["§9"]),
                     (LicenseNameOFL11, []),
                     (LicenseNameMIT, []),
                     (LicenseNameBSD2Clause, [])
                   ]
      evaluate (licenseUnder policy LicenseNameOFL11) (activityOf SectionShipped FormObject ModifiedChanged advertisedFree)
        `shouldBe` TermsPermitted
          [ Activation LicenseNameOFL11 "condition 2" (ObligationShown ShownNotice),
            Activation LicenseNameOFL11 "condition 3" (ObligationAttested AttestedDistinctName),
            Activation LicenseNameOFL11 "condition 4" (ObligationAttested AttestedNoEndorsement),
            Activation LicenseNameOFL11 "condition 5" (ObligationAttested AttestedNoFurtherRestrictions)
          ]

    it "owes the attribution of CC-BY 4.0, and the indication that what it covers was modified, to those it serves it to, but nothing to those who use what runs it over a network" $
      map
        (evaluate (licenseUnder policy LicenseNameCCBY4))
        [ activityOf SectionServed FormSource ModifiedChanged recipients {audienceDelivery = DeliveryService},
          (activityOf SectionShipped FormSource ModifiedChanged recipients {audienceDelivery = DeliveryService}) {activityConveyed = ConveyedNothing}
        ]
        `shouldBe` [ TermsPermitted
                       [ Activation LicenseNameCCBY4 "§3(a)" (ObligationShown ShownNotice),
                         Activation LicenseNameCCBY4 "§3(a)(1)(B)" (ObligationShown ShownChangesMarked),
                         Activation LicenseNameCCBY4 "§2(a)(5)(B) and §3(a)(4)" (ObligationAttested AttestedNoFurtherRestrictions)
                       ],
                     TermsPermitted []
                   ]

    it "asks of the changes to a modified part under Henry Spencer's 1999 license only in copies in source form" $
      map
        (\form -> evaluate (licenseUnder policy LicenseNameSpencer99) (activityOf SectionShipped form ModifiedChanged recipients))
        [FormSource, FormObject]
        `shouldBe` [ TermsPermitted
                       [ Activation LicenseNameSpencer99 "its permission notice" (ObligationShown ShownNotice),
                         Activation LicenseNameSpencer99 "its permission notice" (ObligationShown ShownChangesSummary)
                       ],
                     TermsPermitted [Activation LicenseNameSpencer99 "its permission notice" (ObligationShown ShownNotice)]
                   ]

    it "owes the notice of zlib, and that changes to it are marked, only for copies in source form, as its conditions 2 and 3 say" $
      map
        (\form -> evaluate (licenseUnder policy LicenseNameZlib) (activityOf SectionShipped form ModifiedChanged recipients))
        [FormSource, FormObject, FormBoth]
        `shouldBe` [ TermsPermitted
                       [ Activation LicenseNameZlib "condition 2" (ObligationShown ShownChangesMarked),
                         Activation LicenseNameZlib "condition 3" (ObligationShown ShownNotice)
                       ],
                     TermsPermitted [],
                     TermsPermitted
                       [ Activation LicenseNameZlib "condition 2" (ObligationShown ShownChangesMarked),
                         Activation LicenseNameZlib "condition 3" (ObligationShown ShownNotice)
                       ]
                   ]

    it "owes the notice of libpng 2.0, and that changes to it are marked, only for copies in source form, as its conditions 2 and 3 say" $
      let libpng = parseLicenseName "libpng-2.0"
       in map
            (\form -> evaluate (licenseUnder policy libpng) (activityOf SectionShipped form ModifiedChanged recipients))
            [FormSource, FormObject, FormBoth]
            `shouldBe` [ TermsPermitted
                           [ Activation libpng "condition 2" (ObligationShown ShownChangesMarked),
                             Activation libpng "condition 3" (ObligationShown ShownNotice)
                           ],
                         TermsPermitted [],
                         TermsPermitted
                           [ Activation libpng "condition 2" (ObligationShown ShownChangesMarked),
                             Activation libpng "condition 3" (ObligationShown ShownNotice)
                           ]
                       ]

    it "owes the notice of the Boost Software License for every copy that is not solely object code" $
      map
        (\form -> evaluate (licenseUnder policy LicenseNameBSL1) (activityOf SectionShipped form ModifiedUnchanged recipients))
        [FormSource, FormObject, FormBoth]
        `shouldBe` [ TermsPermitted [Activation LicenseNameBSL1 "its permission notice" (ObligationShown ShownNotice)],
                     TermsPermitted [],
                     TermsPermitted [Activation LicenseNameBSL1 "its permission notice" (ObligationShown ShownNotice)]
                   ]

    it "owes that altered source of bzip2 is marked as such only for copies in source form" $
      map
        (\form -> evaluate (licenseUnder policy LicenseNameBzip2106) (activityOf SectionShipped form ModifiedChanged recipients))
        [FormSource, FormObject]
        `shouldBe` [ TermsPermitted
                       [ Activation LicenseNameBzip2106 "its permission notice" (ObligationShown ShownNotice),
                         Activation LicenseNameBzip2106 "condition 3" (ObligationShown ShownChangesMarked)
                       ],
                     TermsPermitted [Activation LicenseNameBzip2106 "its permission notice" (ObligationShown ShownNotice)]
                   ]

    it "owes the notices Apache 2.0 asks to be retained in source form beside those it asks of every copy" $
      evaluate (licenseUnder policy LicenseNameApache2) (activityOf SectionShipped FormSource ModifiedUnchanged recipients)
        `shouldBe` TermsPermitted
          [ Activation LicenseNameApache2 "§4(a) and §4(d)" (ObligationShown ShownNotice),
            Activation LicenseNameApache2 "§4(c)" (ObligationShown ShownNotice)
          ]

    it "waives nothing Apache 2.0 asks of what LLVM's exception covers, as licensure cannot tell the portions compiling embeds in object code, which it is about, from a library of LLVM compiled in" $
      evaluate (licenseUnder policy (LicenseNameWith LicenseNameApache2 ExceptionNameLLVM)) (activityOf SectionStatic FormObject ModifiedChanged recipients)
        `shouldBe` TermsPermitted
          [ Activation (LicenseNameWith LicenseNameApache2 ExceptionNameLLVM) "§4(a) and §4(d)" (ObligationShown ShownNotice),
            Activation (LicenseNameWith LicenseNameApache2 ExceptionNameLLVM) "§4(b)" (ObligationShown ShownChangedFiles)
          ]

    it "names only licenses it knows as versions, or as wholes to permit what it covers to be part of" $
      [ (name, other)
      | name <- knownLicenseNames,
        Just license <- [licenseFor name],
        other <-
          licenseVersions license
            ++ [target | WholeClause {wholeClauseLicenses = WholeLicensesOnly targets} <- licenseWholeGrants license, target <- targets],
        Nothing <- [licenseFor other]
      ]
        `shouldBe` []

  describe "licenseUnder" $ do
    it "permits nothing of what a license nobody read covers" $
      forAllValid $ \activity ->
        evaluate (licenseUnder policy (LicenseNameOther "Some-License")) activity `shouldBe` TermsForbidden (activityActs activity)

    it "takes a license the policy declares to ask its notice as permitting everything, for its notice" $
      evaluate
        (licenseUnder policy {policyLicenseTerms = Map.singleton "LicenseRef-Notice" (LicenseTerms AsksNotice "It asks that its notice be kept.")} (LicenseNameOther "LicenseRef-Notice"))
        (activityOf SectionStatic FormObject ModifiedChanged recipients)
        `shouldBe` TermsPermitted [Activation (LicenseNameOther "LicenseRef-Notice") "the policy" (ObligationShown ShownNotice)]

    it "takes a license the policy declares to ask nothing as permitting everything, for nothing" $
      evaluate
        (licenseUnder policy {policyLicenseTerms = Map.singleton "LicenseRef-Nothing" (LicenseTerms AsksNothing "It asks nothing.")} (LicenseNameOther "LicenseRef-Nothing"))
        (activityOf SectionStatic FormObject ModifiedChanged recipients)
        `shouldBe` TermsPermitted []

    it "takes a license nobody read to be one of that name without a clause" $
      licenseUnder policy (LicenseNameOther "Some-License")
        `shouldBe` License
          { licenseName = LicenseNameOther "Some-License",
            licenseClauses = [],
            licenseWholeGrants = [],
            licenseVersions = []
          }

    it "takes what licensure knows of a license over what the policy declares of it" $
      licenseUnder policy {policyLicenseTerms = Map.singleton "GPL-3.0-only" (LicenseTerms AsksNothing "Wrong.")} LicenseNameGPL3Only
        `shouldBe` licenseUnder policy LicenseNameGPL3Only

  describe "wholeGrants" $
    -- [check:tag GoldenWholeGrants] Mutation is off for the code that refers
    -- to this, because this covers every case of it: every license, one the
    -- policy declares and one nobody read, in every form.
    -- Keep it covering every case when that code changes, or turn mutation
    -- back on there.
    it "knows under what else code under every license, in every form, may be part of a whole" $
      let declaring = policy {policyLicenseTerms = Map.singleton "LicenseRef-Notice" (LicenseTerms AsksNotice "It asks that its notice be kept.")}
       in pureGoldenStringFile "test_resources/whole-grants.txt" $
            unlines
              [ concat [Text.unpack (renderLicenseName name), ", ", show form, ": ", show (wholeGrants (licenseUnder declaring name) form)]
              | name <- knownLicenseNames ++ [LicenseNameOther "Some-License", LicenseNameOther "LicenseRef-Notice"],
                form <- [FormObject, FormSource, FormBoth]
              ]

  describe "combinationRefusal" $ do
    -- [check:tag GoldenLicenseRefusals]
    -- Mutation is off for the code that refers to this, because this covers
    -- every case of it.
    -- Keep it covering every case when that code changes, or turn mutation
    -- back on there.
    it "knows what code under every license, in every form, may be part of, and under what else it may be" $
      let declaring = policy {policyLicenseTerms = Map.singleton "LicenseRef-Notice" (LicenseTerms AsksNotice "It asks that its notice be kept.")}
          names = knownLicenseNames ++ [LicenseNameOther "Some-License", LicenseNameOther "LicenseRef-Notice"]
          renderGrant :: WholeGrant -> String
          renderGrant grant =
            concat
              [ Text.unpack (renderLicenseName (wholeGrantLicense grant)),
                " ",
                Text.unpack (wholeGrantCitation grant),
                " (",
                case wholeGrantLicenses grant of
                  WholeLicensesAny -> "any license"
                  WholeLicensesOnly licenses -> unwords (map (Text.unpack . renderLicenseName) licenses),
                ")"
              ]
       in pureGoldenStringFile "test_resources/license-refusals.txt" $
            unlines
              [ concat
                  [ Text.unpack (renderLicenseName name),
                    ", ",
                    formName,
                    ": part of a whole under ",
                    unwords [Text.unpack (renderLicenseName target) | (target, Nothing) <- refusals],
                    concat
                      [ concat ["; refused as ", Text.unpack (renderLicenseName (refusalLicense refusal)), ", permitted only under: ", List.intercalate ", " (map renderGrant (refusalGrants refusal))]
                      | refusal <- take 1 [refusal | (_, Just refusal) <- refusals]
                      ]
                  ]
              | name <- names,
                (formName, form) <- [("object", FormObject), ("source", FormSource), ("both", FormBoth)],
                let refusals = [(target, combinationRefusal declaring form name target) | target <- names]
              ]

    it "permits code under every license to be part of a whole under that same license" $
      forAllValid $ \form ->
        forAllValid $ \name ->
          combinationRefusal policy form name name `shouldBe` Nothing

    it "permits what a license the policy declares covers to be part of any whole, in any form" $
      map
        (\form -> combinationRefusal policy {policyLicenseTerms = Map.singleton "LicenseRef-Notice" (LicenseTerms AsksNotice "It asks that its notice be kept.")} form (LicenseNameOther "LicenseRef-Notice") LicenseNameGPL2Only)
        [FormObject, FormSource, FormBoth]
        `shouldBe` [Nothing, Nothing, Nothing]

    it "permits what a license nobody read covers to be part of no whole but one under itself, as no clause of it permits that" $
      map (combinationRefusal policy FormObject (LicenseNameOther "Some-License")) [LicenseNameGPL2Only, LicenseNameMIT, LicenseNameOther "Some-License"]
        `shouldBe` [ Just
                       Refusal
                         { refusalLicense = LicenseNameOther "Some-License",
                           refusalGrants = []
                         },
                     Just
                       Refusal
                         { refusalLicense = LicenseNameOther "Some-License",
                           refusalGrants = []
                         },
                     Nothing
                   ]

    it "permits code under an or-later license to be part of whatever a later version of it permits" $
      map (combinationRefusal policy FormObject LicenseNameLGPL21OrLater) [LicenseNameAGPL3Only, LicenseNameLGPL3Only]
        `shouldBe` [Nothing, Nothing]

    it "permits code under BSD-4-Clause-UC to be part of a whole under the GPL, as the University of California rescinded its advertising clause" $
      map (combinationRefusal policy FormObject LicenseNameBSD4ClauseUC) [LicenseNameGPL2Only, LicenseNameGPL3Only]
        `shouldBe` [Nothing, Nothing]

    it "permits code under the GPL 2 or later to be part of a whole under the GPL 1 or later, which may be offered under the GPL 2" $
      combinationRefusal policy FormObject LicenseNameGPL2OrLater LicenseNameGPL1OrLater `shouldBe` Nothing

    it "cites the clause that permits code to be part of other wholes, where it refuses one" $
      combinationRefusal policy FormObject LicenseNameApache2 LicenseNameGPL2Only
        `shouldBe` Just
          Refusal
            { refusalLicense = LicenseNameApache2,
              refusalGrants = [WholeGrant LicenseNameApache2 "§4" (WholeLicensesOnly [LicenseNameGPL3Only, LicenseNameGPL3OrLater, LicenseNameAGPL3Only, LicenseNameAGPL3OrLater])]
            }

    it "accepts a license with an exception wherever the license without it is accepted" $
      combinationRefusal policy FormBoth (LicenseNameWith LicenseNameGPL2OrLater ExceptionNameGCC20) LicenseNameAGPL3Only
        `shouldBe` Nothing

    it "cites the clauses of every version an or-later license may be used under, where it refuses a whole" $
      combinationRefusal policy FormObject LicenseNameLGPL21OrLater LicenseNameEUPL12
        `shouldBe` Just
          Refusal
            { refusalLicense = LicenseNameLGPL21OrLater,
              refusalGrants =
                [ WholeGrant LicenseNameLGPL21OrLater "§3" (WholeLicensesOnly gpl2Family),
                  WholeGrant LicenseNameLGPL21Only "§3" (WholeLicensesOnly gpl2Family),
                  WholeGrant LicenseNameLGPL3Only "GPL-3.0 §7" (WholeLicensesOnly gpl3Family),
                  WholeGrant LicenseNameLGPL3OrLater "GPL-3.0 §7" (WholeLicensesOnly gpl3Family)
                ]
            }

    it "cites the clauses of every version an or-later license of the GPL family may be used under, where it refuses a whole" $
      map (\name -> combinationRefusal policy FormObject name LicenseNameMIT) [LicenseNameGPL1OrLater, LicenseNameGPL2OrLater, LicenseNameGPL3OrLater, LicenseNameAGPL3OrLater, LicenseNameLGPL2OrLater]
        `shouldBe` [ Just
                       Refusal
                         { refusalLicense = LicenseNameGPL1OrLater,
                           refusalGrants =
                             [ WholeGrant LicenseNameGPL3Only "§13" (WholeLicensesOnly [LicenseNameAGPL3Only, LicenseNameAGPL3OrLater]),
                               WholeGrant LicenseNameGPL3OrLater "§13" (WholeLicensesOnly [LicenseNameAGPL3Only, LicenseNameAGPL3OrLater])
                             ]
                         },
                     Just
                       Refusal
                         { refusalLicense = LicenseNameGPL2OrLater,
                           refusalGrants =
                             [ WholeGrant LicenseNameGPL3Only "§13" (WholeLicensesOnly [LicenseNameAGPL3Only, LicenseNameAGPL3OrLater]),
                               WholeGrant LicenseNameGPL3OrLater "§13" (WholeLicensesOnly [LicenseNameAGPL3Only, LicenseNameAGPL3OrLater])
                             ]
                         },
                     Just
                       Refusal
                         { refusalLicense = LicenseNameGPL3OrLater,
                           refusalGrants =
                             [ WholeGrant LicenseNameGPL3OrLater "§13" (WholeLicensesOnly [LicenseNameAGPL3Only, LicenseNameAGPL3OrLater]),
                               WholeGrant LicenseNameGPL3Only "§13" (WholeLicensesOnly [LicenseNameAGPL3Only, LicenseNameAGPL3OrLater])
                             ]
                         },
                     Just
                       Refusal
                         { refusalLicense = LicenseNameAGPL3OrLater,
                           refusalGrants =
                             [ WholeGrant LicenseNameAGPL3OrLater "§13" (WholeLicensesOnly [LicenseNameGPL3Only, LicenseNameGPL3OrLater]),
                               WholeGrant LicenseNameAGPL3Only "§13" (WholeLicensesOnly [LicenseNameGPL3Only, LicenseNameGPL3OrLater])
                             ]
                         },
                     Just
                       Refusal
                         { refusalLicense = LicenseNameLGPL2OrLater,
                           refusalGrants =
                             [ WholeGrant LicenseNameLGPL2OrLater "§3" (WholeLicensesOnly [LicenseNameGPL2Only, LicenseNameGPL2OrLater, LicenseNameGPL3Only, LicenseNameGPL3OrLater, LicenseNameAGPL3Only, LicenseNameAGPL3OrLater]),
                               WholeGrant LicenseNameLGPL2Only "§3" (WholeLicensesOnly [LicenseNameGPL2Only, LicenseNameGPL2OrLater, LicenseNameGPL3Only, LicenseNameGPL3OrLater, LicenseNameAGPL3Only, LicenseNameAGPL3OrLater]),
                               WholeGrant LicenseNameLGPL21Only "§3" (WholeLicensesOnly [LicenseNameGPL2Only, LicenseNameGPL2OrLater, LicenseNameGPL3Only, LicenseNameGPL3OrLater, LicenseNameAGPL3Only, LicenseNameAGPL3OrLater]),
                               WholeGrant LicenseNameLGPL21OrLater "§3" (WholeLicensesOnly [LicenseNameGPL2Only, LicenseNameGPL2OrLater, LicenseNameGPL3Only, LicenseNameGPL3OrLater, LicenseNameAGPL3Only, LicenseNameAGPL3OrLater]),
                               WholeGrant LicenseNameLGPL3Only "GPL-3.0 §7" (WholeLicensesOnly [LicenseNameGPL3Only, LicenseNameGPL3OrLater, LicenseNameAGPL3Only, LicenseNameAGPL3OrLater]),
                               WholeGrant LicenseNameLGPL3OrLater "GPL-3.0 §7" (WholeLicensesOnly [LicenseNameGPL3Only, LicenseNameGPL3OrLater, LicenseNameAGPL3Only, LicenseNameAGPL3OrLater])
                             ]
                         }
                   ]

    it "permits code under MPL 2.0 to be part of a whole under a secondary license, but not code that its Exhibit B says is incompatible with them" $
      map (\name -> combinationRefusal policy FormObject name LicenseNameGPL2Only) [LicenseNameMPL2, LicenseNameMPL2NoCopyleftException]
        `shouldBe` [ Nothing,
                     Just
                       Refusal
                         { refusalLicense = LicenseNameMPL2NoCopyleftException,
                           refusalGrants = []
                         }
                   ]

    it "permits code under Apache 2.0 with LLVM's exception to be part of no whole under the GPL 2, as the exception permits that only where a court finds the two conflict" $
      map (combinationRefusal policy FormObject (LicenseNameWith LicenseNameApache2 ExceptionNameLLVM)) [LicenseNameGPL3Only, LicenseNameGPL2Only]
        `shouldBe` [ Nothing,
                     Just
                       Refusal
                         { refusalLicense = LicenseNameWith LicenseNameApache2 ExceptionNameLLVM,
                           refusalGrants =
                             [ WholeGrant (LicenseNameWith LicenseNameApache2 ExceptionNameLLVM) "§4" (WholeLicensesOnly gpl3Family),
                               WholeGrant LicenseNameApache2 "§4" (WholeLicensesOnly gpl3Family)
                             ]
                         }
                   ]

    it "permits what an exception for object code covers to be part of any whole only as object code alone, as the exception says" $
      map
        (\form -> combinationRefusal policy form (LicenseNameWith LicenseNameGPL2Only ExceptionNameGCC20) LicenseNameGPL3Only)
        [FormObject, FormSource, FormBoth]
        `shouldBe` [ Nothing,
                     Just
                       Refusal
                         { refusalLicense = LicenseNameWith LicenseNameGPL2Only ExceptionNameGCC20,
                           refusalGrants = []
                         },
                     Just
                       Refusal
                         { refusalLicense = LicenseNameWith LicenseNameGPL2Only ExceptionNameGCC20,
                           refusalGrants = []
                         }
                   ]

    it "permits what a license with an exception covers to be part of whatever the license without it permits, as the exception only adds permissions" $
      map
        (\(name, target) -> combinationRefusal policy FormBoth name target)
        [ (LicenseNameWith LicenseNameGPL2Only ExceptionNameGCC20, LicenseNameGPL2Only),
          (LicenseNameWith LicenseNameGPL2OrLater ExceptionNameGCC20, LicenseNameGPL3Only),
          (LicenseNameWith LicenseNameGPL3OrLater ExceptionNameGCC31, LicenseNameAGPL3Only)
        ]
        `shouldBe` [Nothing, Nothing, Nothing]

  describe "ownVersionRefusal" $ do
    it "permits code to be part of a whole under a license only through the versions that say what its own does, and not through later ones" $
      map
        (\(name, target) -> isNothing (ownVersionRefusal policy FormObject name target))
        [ (LicenseNameGPL2OrLater, LicenseNameGPL2Only),
          (LicenseNameGPL2OrLater, LicenseNameGPL3Only),
          (LicenseNameGPL3Only, LicenseNameGPL3OrLater),
          (LicenseNameApache2, LicenseNameGPL2OrLater),
          (LicenseNameApache2, LicenseNameGPL3OrLater),
          (LicenseNameGPL1OrLater, LicenseNameGPL2Only),
          (LicenseNameLGPL21OrLater, LicenseNameGPL3Only),
          (LicenseNameWith LicenseNameGPL2OrLater ExceptionNameGCC20, LicenseNameGPL2Only)
        ]
        `shouldBe` [True, False, True, False, True, False, True, True]

    it "refuses no more than combinationRefusal does, which also takes later versions" $
      forAllValid $ \form ->
        [ (name, target)
        | name <- knownLicenseNames,
          target <- knownLicenseNames,
          isNothing (ownVersionRefusal policy form name target),
          isJust (combinationRefusal policy form name target)
        ]
          `shouldBe` []
