{-# LANGUAGE OverloadedStrings #-}

module Licensure.OweSpec (spec) where

import Control.Applicative ((<|>))
import Control.Monad (void)
import Data.Either (fromLeft, isLeft)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Licensure
import Licensure.Gen ()
import Licensure.License (Act (..), Activation (..), Attested (..), Form (..), Obligation (..), OfProgram (..), Shown (..), Sourced (..), WholeGrant (..), WholeLicenses (..))
import Licensure.Licenses (Refusal (..))
import Licensure.Manifest
import Licensure.Obligation
import Licensure.Obligations
import Licensure.Owe
import Licensure.Policy
import Licensure.SourcePath (ChangedPath (..), SourcePath (..))
import Licensure.TestUtils
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  -- Every problem, with every kind of thing each says.
  let everyProblem :: [OweProblem]
      everyProblem =
        [ OweProblemOpaque "a",
          OweProblemUnmet "a" Nothing "users" (Activation LicenseNameLGPL21Only "§6(a)" (ObligationOfProgram OfProgramRelinkable)) UnmetWithoutRelinking,
          OweProblemUnmet "a" (Just "v") "users" (Activation LicenseNameGPL3Only "§5(c)" (ObligationOfProgram (OfProgramCombinedUnder LicenseNameGPL3Only))) (UnmetOurWorkIncompatible IncompatibilityProprietary),
          OweProblemUnmet "a" Nothing "users" (Activation LicenseNameAGPL3Only "§13" (ObligationSourced SourcedNetworkSource)) UnmetWithoutOwnSource,
          OweProblemUnmet "a" Nothing "users" (Activation LicenseNameBSD4Clause "condition 3" (ObligationAttested AttestedAdvertisingAcknowledgement)) (UnmetUnstated (SettingClaim ClaimAcknowledgesInAdvertising)),
          OweProblemUnmet "a" Nothing "users" (Activation LicenseNameGPL3Only "§6" (ObligationAttested AttestedInstallationInformation)) (UnmetUnstated (SettingClaim ClaimGivesInstallationInformation)),
          OweProblemUnmet "a" Nothing "users" (Activation LicenseNameLGPL21Only "§6" (ObligationOfProgram OfProgramModificationPermitted)) (UnmetUnstated (SettingClaim ClaimPermitsModifyingOurs)),
          OweProblemUnmet "a" Nothing "users" (Activation LicenseNameSleepycat "condition 3" (ObligationOfProgram OfProgramWholeSource)) UnmetWithoutOwnSource,
          OweProblemUnmet "a" Nothing "users" (Activation LicenseNameSleepycat "condition 3" (ObligationOfProgram OfProgramWholeSourceRedistributable)) (UnmetUnstated (SettingClaim ClaimPermitsRedistributingOurSource)),
          OweProblemUnmet "a" Nothing "users" (Activation (LicenseNameWith LicenseNameGPL3OrLater ExceptionNameGCC31) "§1" (ObligationAttested AttestedEligibleCompilation)) (UnmetCompilationUnseen (UnseenCompiler "a" (CompilerLicensed "icc" (ExpressionLeaf (LicenseNameOther "unfree") :| [ExpressionLeaf LicenseNameMIT])) :| [UnseenCompiler "a" (CompilerUnlicensed "cc"), UnseenTool "a" (CompilerLicensed "nvcc" (ExpressionLeaf (LicenseNameOther "unfree") :| [])), UnseenTool "a" (CompilerUnlicensed "hook"), UnseenNoCompiler "b", UnseenBinary "c", UnseenSourceUnstated "d", UnseenExtraPart "e", UnseenOurPath (StorePath "/nix/store/h-f")])),
          OweProblemUnmet "a" Nothing "users" (Activation LicenseNameLGPL21Only "§2(a), §2(c) and §2(d)" (ObligationAttested AttestedChangesLicensed)) (UnmetChangesUnseen ChangesByUnseen),
          OweProblemUnmet "a" Nothing "users" (Activation LicenseNameLGPL21Only "§2(a), §2(c) and §2(d)" (ObligationAttested AttestedChangesLicensed)) (UnmetChangesUnseen ChangesByExtraPart),
          OweProblemUnmet "a" Nothing "users" (Activation LicenseNameLGPL21Only "§2(a), §2(c) and §2(d)" (ObligationAttested AttestedChangesLicensed)) (UnmetStatedOtherwise (StatedAtParts ("a" :| ["b"])) (SettingClaim ClaimOffersChangesUnderPartLicenses)),
          OweProblemUnmet "a" Nothing "users" (Activation LicenseNameLGPL21Only "§6" (ObligationOfProgram OfProgramRuntimeNotices)) (UnmetStatedOtherwise StatedAtPolicy SettingShowsRuntimeNotices),
          OweProblemClaimUnneeded "a" PartClaimIsCompiledByGplCompatibleSoftware,
          OweProblemClaimUnneeded "a" PartClaimOffersChangesUnderPartLicenses,
          OweProblemUnmet "a" Nothing "users" (Activation LicenseNameLGPL21Only "§0 and §4" (ObligationAttested AttestedBuildScripts)) (UnmetStatedOtherwise StatedAtPolicy (SettingClaim ClaimPublishesBuildScripts)),
          OweProblemUnmet "a" Nothing "users" (Activation LicenseNameGPL3Only "§10" (ObligationAttested AttestedNoFurtherRestrictions)) (UnmetStatedOtherwise StatedAtPolicy (SettingClaim ClaimImposesFurtherRestrictions)),
          OweProblemUnmet "a" Nothing "users" (Activation LicenseNameMIT "its permission notice" (ObligationShown ShownNotice)) UnmetOwesNothing,
          OweProblemForbidden "a" Nothing "users" (LicenseNameOther "LicenseRef-a") (ActRun :| [ActModify, ActConvey, ActCombine]),
          OweProblemForbidden "a" (Just "v") "users" (LicenseNameOther "LicenseRef-v") (ActRun :| [ActConvey]),
          OweProblemForbidden "a" Nothing "users" LicenseNameArtistic2 (ActConvey :| []),
          OweProblemVendoredUnlicensed "a" "v",
          OweProblemLicenseTermsUnneeded "LicenseRef-a",
          OweProblemCombinationRefused
            "a"
            LicenseNameGPL2Only
            "b"
            Refusal
              { refusalLicense = LicenseNameApache2,
                refusalGrants = [WholeGrant LicenseNameApache2 "§4" (WholeLicensesOnly [LicenseNameGPL3Only, LicenseNameGPL3OrLater, LicenseNameAGPL3Only, LicenseNameAGPL3OrLater])]
              },
          OweProblemCombinationRefused
            "a"
            LicenseNameGPL2Only
            "c"
            Refusal
              { refusalLicense = LicenseNameOpenSSL,
                refusalGrants = []
              },
          OweProblemCombinationRefused
            "a"
            LicenseNameEUPL12
            "d"
            Refusal
              { refusalLicense = LicenseNameLGPL21Only,
                refusalGrants = [WholeGrant LicenseNameLGPL21Only "§3" (WholeLicensesOnly [LicenseNameGPL2Only, LicenseNameGPL2OrLater, LicenseNameGPL3Only, LicenseNameGPL3OrLater, LicenseNameAGPL3Only, LicenseNameAGPL3OrLater])]
              },
          OweProblemUnmet
            "a"
            Nothing
            "users"
            (Activation LicenseNameGPL3Only "§5(c)" (ObligationOfProgram (OfProgramCombinedUnder LicenseNameGPL3Only)))
            ( UnmetOurWorkIncompatible
                ( IncompatibilityRefused
                    ( Refusal
                        { refusalLicense = LicenseNameOpenSSL,
                          refusalGrants = []
                        }
                        :| [ Refusal
                               { refusalLicense = LicenseNameGPL2Only,
                                 refusalGrants = []
                               }
                           ]
                    )
                )
            ),
          OweProblemSettingUnneeded (SettingClaim ClaimAcknowledgesInAdvertising),
          OweProblemSettingUnneeded (SettingClaim ClaimGivesInstallationInformation),
          OweProblemSettingUnneeded (SettingClaim ClaimPermitsModifyingOurs),
          OweProblemUnlicensed "a",
          OweProblemUnknownPath (StorePath "/nix/store/h-a-1"),
          OweProblemToolOnlyInClosure "a" (StorePath "/nix/store/h-a-1"),
          OweProblemUnparseableCabalFile "a",
          OweProblemUnclassifiedCSources "a" ["cbits/a.c", "cbits/b.c"],
          OweProblemCSourcesWithoutC "a",
          OweProblemStale "a",
          OweProblemStaleCSources "a",
          OweProblemDuplicateName SectionStatic "a" "1",
          OweProblemDuplicateName SectionDynamic "a" "1",
          OweProblemDuplicateName SectionShipped "a" "1",
          OweProblemDuplicateName SectionEmbedded "a" "1",
          OweProblemDuplicateName SectionServed "a" "1",
          OweProblemUseUnneeded "a" UseStatic,
          OweProblemUseUnneeded "a" UseDynamic,
          OweProblemUseUnneeded "a" UseShipped,
          OweProblemUseUnneeded "a" UseNone,
          OweProblemOpaqueUnneeded "a",
          OweProblemUnused "a",
          OweProblemUseNoneInClosure "a",
          OweProblemUndecided "a" SharedLibrariesNone,
          OweProblemUndecided "a" SharedLibrariesHeld,
          OweProblemBuildScriptUndecided "a",
          OweProblemCrateSourceUnresolved "a",
          OweProblemCratesUncompared "a",
          OweProblemMembersDiffer "a" "1",
          OweProblemNoForeignSource "a",
          OweProblemNoCabalFile "a",
          OweProblemSeveralCabalFiles "a" ["a.cabal", "b.cabal"],
          OweProblemCSourcesOverlap "a" "cbits/a.c",
          OweProblemCSourcesUnmatched "a" "cbits/",
          OweProblemVendoredUndeclared "a",
          OweProblemStaleVendored "a",
          OweProblemNoChoiceAccepted
            "a"
            SectionStatic
            [ ([LicenseNameGPL3Only], [OweProblemUnmet "a" Nothing "users" (Activation LicenseNameGPL3Only "§5(c)" (ObligationOfProgram (OfProgramCombinedUnder LicenseNameGPL3Only))) (UnmetOurWorkIncompatible IncompatibilityProprietary)]),
              ([LicenseNameMPL2, LicenseNameMIT], [OweProblemForbidden "a" (Just "v") "users" (LicenseNameOther "LicenseRef-v") (ActRun :| [ActConvey, ActCombine])])
            ],
          OweProblemNoChoiceAccepted
            "a"
            SectionShipped
            [ ([LicenseNameOther "unfree"], [OweProblemForbidden "a" Nothing "users" (LicenseNameOther "unfree") (ActRun :| [ActConvey])]),
              ([LicenseNameOther "other-unfree"], [OweProblemForbidden "a" Nothing "users" (LicenseNameOther "other-unfree") (ActRun :| [ActConvey])])
            ],
          OweProblemNotAChoice "a" [LicenseNameISC] [[LicenseNameMIT], [LicenseNameApache2]],
          OweProblemChoiceUnneeded "a",
          OweProblemOurPathUnneeded (StorePath "/nix/store/h-a.desktop"),
          OweProblemCopyrightHeldUnneeded "a",
          OweProblemFormUnneeded "a" FormBoth,
          OweProblemNotForExtraPart "a" ("use" :| []),
          OweProblemOverriddenInActs "a",
          OweProblemActsDiffer SectionShipped "a" "1" ("its licenses" :| []),
          OweProblemInAct "cache" (OweProblemUnlicensed "a"),
          OweProblemInActParts "release" (OweProblemUseUnneeded "a" UseNone)
        ]

  describe "problemScope" $
    -- [check:tag GoldenProblemScopes]
    -- Mutation is off for the code that refers to this, because this
    -- covers every case of it.
    -- Keep it covering every case when that code changes, or turn mutation
    -- back on there.
    it "says of what every problem one act finds holds" $
      pureGoldenStringFile "test_resources/problem-scopes.txt" $
        unlines [concat [takeWhile (/= ' ') (show problem), ": ", show (problemScope problem)] | problem <- everyProblem]

  describe "entryField" $
    -- [check:tag GoldenEntryFields]
    -- Mutation is off for the code that refers to this, because this
    -- covers every case of it, against an entry saying each thing alone.
    -- Keep it covering every case when that code changes, or turn mutation
    -- back on there.
    it "says of every problem with what an entry of a part says which part it is about, and which entries say that" $
      let saying :: [(String, PartOverride)]
          saying =
            [ ("nothing", emptyPartOverride),
              ("versions", emptyPartOverride {partOverrideVersions = Just ["1"]}),
              ("onlyOutputs", emptyPartOverride {partOverrideOnlyOutputs = Just ["out"]}),
              ("licenses", emptyPartOverride {partOverrideLicenses = Just [LicenseNameMIT]}),
              ("choice", emptyPartOverride {partOverrideChoice = Just (ChoiceOverride [LicenseNameMIT] "We take MIT.")}),
              ("cSources", emptyPartOverride {partOverrideCSources = Just (CSources [] [] [])}),
              ("vendored", emptyPartOverride {partOverrideVendored = Just (VendoredDeclaration [] "Looked through.")}),
              ("obligations", emptyPartOverride {partOverrideObligations = Just (ObligationsOverride (Just Waived) Nothing Nothing "We may.")}),
              ("use", emptyPartOverride {partOverrideUse = Just (UseOverride UseShipped "It is shipped.")}),
              ("form", emptyPartOverride {partOverrideForm = Just (FormOverride FormObject "It is a program.")}),
              ("opaque", emptyPartOverride {partOverrideOpaque = Just "Nobody can read it."}),
              ("reason", emptyPartOverride {partOverrideReason = Just "Its authors say so."})
            ]
       in pureGoldenStringFile "test_resources/entry-fields.txt" $
            unlines
              [ concat
                  [ takeWhile (/= ' ') (show problem),
                    ": ",
                    case entryField problem of
                      Nothing -> "about no entry"
                      Just (name, says) -> unwords ["about the entry of", show name, "where it says", unwords [what | (what, override) <- saying, says override]]
                  ]
              | problem <- everyProblem
              ]

  describe "mergeParts" $ do
    let part =
          OwedPart
            { owedPartName = "tool",
              owedPartKind = PartKindHaskell,
              owedPartActs = [],
              owedPartVersion = "1",
              owedPartUse = SectionShipped,
              owedPartForm = FormObject,
              owedPartLicenses = [LicenseNameMIT],
              owedPartChosenFrom = Nothing,
              owedPartSource = Nothing,
              owedPartSources = [],
              owedPartOwedTo = Map.singleton "customers" [ObligationShown ShownNotice],
              owedPartChanges = [],
              owedPartVendored = [OwedVendored "vendored" [LicenseNameMIT] [] (Map.singleton "customers" [ObligationShown ShownNotice])],
              owedPartLaterVersions = [],
              owedPartOverridden = []
            }
    it "lists a part that acts find alike once, owing what each owes, whoever the code of others it holds is owed to, with the acts that list it" $
      mergeParts
        [ ("sold", part),
          ( "given",
            part
              { owedPartOwedTo = Map.singleton "donors" [ObligationShown ShownNotice],
                owedPartVendored = [OwedVendored "vendored" [LicenseNameMIT] [] (Map.singleton "donors" [ObligationShown ShownNotice])]
              }
          )
        ]
        `shouldBe` ( [],
                     [ part
                         { owedPartOwedTo = Map.fromList [("customers", [ObligationShown ShownNotice]), ("donors", [ObligationShown ShownNotice])],
                           owedPartVendored = [OwedVendored "vendored" [LicenseNameMIT] [] (Map.fromList [("customers", [ObligationShown ShownNotice]), ("donors", [ObligationShown ShownNotice])])],
                           owedPartActs = ["given", "sold"]
                         }
                     ]
                   )

    it "owes an audience that two acts give a part to, copies in one and a service in the other, what either act owes it" $
      mergeParts
        [ ("sold", part),
          ( "served",
            part
              { owedPartOwedTo = Map.singleton "customers" [ObligationSourced SourcedNetworkSource],
                owedPartVendored = [OwedVendored "vendored" [LicenseNameMIT] [] (Map.singleton "customers" [ObligationSourced SourcedNetworkSource])]
              }
          )
        ]
        `shouldBe` ( [],
                     [ part
                         { owedPartOwedTo = Map.singleton "customers" [ObligationShown ShownNotice, ObligationSourced SourcedNetworkSource],
                           owedPartVendored = [OwedVendored "vendored" [LicenseNameMIT] [] (Map.singleton "customers" [ObligationShown ShownNotice, ObligationSourced SourcedNetworkSource])],
                           owedPartActs = ["served", "sold"]
                         }
                     ]
                   )

    it "lists a part that acts find in different forms once, in every form any of them finds it in, as a licenses page shows no form" $ do
      let merged :: Form -> OwedPart
          merged form =
            part
              { owedPartForm = form,
                owedPartActs = ["served", "sold"]
              }
      mergeParts [("sold", part), ("served", part {owedPartForm = FormBoth})]
        `shouldBe` ([], [merged FormBoth])
      mergeParts [("sold", part), ("served", part {owedPartForm = FormSource})]
        `shouldBe` ([], [merged FormBoth])
      mergeParts [("sold", part {owedPartForm = FormSource}), ("served", part {owedPartForm = FormSource})]
        `shouldBe` ([], [merged FormSource])

    it "refuses a part that acts find differently in its licenses where only the choice it is under differs" $
      mergeParts [("sold", part), ("given", part {owedPartChosenFrom = Just (ExpressionLeaf LicenseNameMIT)})]
        `shouldBe` ([OweProblemActsDiffer SectionShipped "tool" "1" ("its licenses" :| [])], [])

    it "says every way in which acts find a part differently" $
      mergeParts
        [ ("sold", part),
          ( "given",
            part
              { owedPartLicenses = [LicenseNameISC],
                owedPartForm = FormBoth,
                owedPartVendored = [],
                owedPartLaterVersions = [],
                owedPartOverridden = [Overridden OverriddenWhatForm Nothing]
              }
          )
        ]
        `shouldBe` ([OweProblemActsDiffer SectionShipped "tool" "1" ("its licenses" :| ["the code of others it holds", "what overrides it"])], [])

  describe "resolveGraph" $ do
    let node :: Text -> Package
        node key =
          Package
            { packageKey = PackageKey key,
              packageName = PartName key,
              packageVersion = "1",
              packageLicenses = [],
              packageSource = Nothing,
              packageSourceSubdir = Nothing,
              packageSources = [],
              packageChanges = [],
              packageOutputs = [Output "out" (StorePath (Text.concat ["/nix/store/h-", key]))],
              packageLinksAgainst = [],
              packagePropagates = [],
              packageCompiledInWith = [],
              packageBuiltWith = [],
              packageLinkedIn = LinkageNone,
              packageCompiledInto = [],
              packageOurs = OwnershipOthers,
              packageDistributed = DistributionNotGiven,
              packageKind = PackageKindNix,
              packageCompiler = Nothing,
              packageCompilers = [],
              packageTools = [],
              packageBuiltFrom = BuiltFromSource,
              packageDefinedBy = DefinedByNixpkgs,
              packageDirect = DirectnessIndirect
            }
    let flags :: [Package] -> [(PackageKey, Linkage, Directness)]
        flags packages = [(packageKey package, packageLinkedIn package, packageDirect package) | package <- packages]

    it "takes what a program of others in the runtime closure links against, and what that hands on and compiles in with it, but is not in the runtime closure itself, to be compiled into it" $
      [ (packageKey package, packageCompiledInto package)
      | package <-
          resolveGraph
            (Set.fromList [StorePath "/nix/store/h-tool", StorePath "/nix/store/h-tool2", StorePath "/nix/store/h-shared", StorePath "/nix/store/h-ours", StorePath "/nix/store/h-ours-shipped"])
            [ (node "tool") {packageLinksAgainst = ["static", "shared"]},
              (node "tool2") {packageLinksAgainst = ["static"]},
              (node "ours-shipped")
                { packageOurs = OwnershipOurs,
                  packageLinksAgainst = ["only-ours-shipped"]
                },
              node "only-ours-shipped",
              (node "static")
                { packagePropagates = ["handed-on"],
                  packageCompiledInWith = ["with-it"]
                },
              node "handed-on",
              node "with-it",
              (node "shared") {packageCompiledInWith = ["with-shared"]},
              node "with-shared",
              (node "not-shipped") {packageLinksAgainst = ["only-not-shipped"]},
              node "only-not-shipped",
              (node "ours")
                { packageOurs = OwnershipOurs,
                  packageDistributed = DistributionGiven,
                  packageLinksAgainst = ["only-ours"]
                },
              node "only-ours"
            ]
      ]
        `shouldBe` [ ("tool", []),
                     ("tool2", []),
                     ("ours-shipped", []),
                     ("only-ours-shipped", []),
                     ("static", ["tool2", "tool"]),
                     ("handed-on", ["tool2", "tool"]),
                     ("with-it", ["tool2", "tool"]),
                     ("shared", []),
                     ("with-shared", []),
                     ("not-shipped", []),
                     ("only-not-shipped", []),
                     ("ours", []),
                     ("only-ours", [])
                   ]

    it "takes what what is distributed links against, and what that hands on, for linked in and built with directly, with what builds and is compiled in with those" $
      flags
        ( resolveGraph
            Set.empty
            [ (node "app")
                { packageDistributed = DistributionGiven,
                  packageOurs = OwnershipOurs,
                  packageLinksAgainst = ["lib"],
                  packageBuiltWith = ["compiler"]
                },
              (node "lib")
                { packagePropagates = ["handed-on"],
                  packageCompiledInWith = ["static-dep"],
                  packageBuiltWith = ["generator"]
                },
              node "handed-on",
              node "static-dep",
              node "generator",
              node "compiler",
              node "unrelated"
            ]
        )
        `shouldBe` [ ("app", LinkageNone, DirectnessIndirect),
                     ("lib", LinkageLinkedIn, DirectnessDirect),
                     ("handed-on", LinkageLinkedIn, DirectnessDirect),
                     ("static-dep", LinkageNone, DirectnessDirect),
                     ("generator", LinkageNone, DirectnessDirect),
                     ("compiler", LinkageNone, DirectnessDirect),
                     ("unrelated", LinkageNone, DirectnessIndirect)
                   ]

    it "follows what is handed on through cycles, from everything of ours that is distributed links against" $
      flags
        ( resolveGraph
            Set.empty
            [ (node "app")
                { packageDistributed = DistributionGiven,
                  packageOurs = OwnershipOurs,
                  packageLinksAgainst = ["a", "b"]
                },
              (node "a") {packagePropagates = ["c"]},
              node "b",
              (node "c") {packagePropagates = ["a"]}
            ]
        )
        `shouldBe` [ ("app", LinkageNone, DirectnessIndirect),
                     ("a", LinkageLinkedIn, DirectnessDirect),
                     ("b", LinkageLinkedIn, DirectnessDirect),
                     ("c", LinkageLinkedIn, DirectnessDirect)
                   ]

    it "leaves how a library that what is ours loads from the runtime closure is built to it" $
      flags
        ( resolveGraph
            (Set.fromList [StorePath "/nix/store/h-loaded"])
            [ (node "app")
                { packageDistributed = DistributionGiven,
                  packageOurs = OwnershipOurs,
                  packageLinksAgainst = ["loaded"]
                },
              (node "loaded")
                { packageCompiledInWith = ["its-static-dep"],
                  packageBuiltWith = ["its-compiler"]
                },
              node "its-static-dep",
              node "its-compiler"
            ]
        )
        `shouldBe` [ ("app", LinkageNone, DirectnessIndirect),
                     ("loaded", LinkageLinkedIn, DirectnessDirect),
                     ("its-static-dep", LinkageNone, DirectnessIndirect),
                     ("its-compiler", LinkageNone, DirectnessIndirect)
                   ]

    it "leaves what a shipped package of others links against and is built with to it" $
      flags
        ( resolveGraph
            (Set.fromList [StorePath "/nix/store/h-tool"])
            [ (node "tool")
                { packageLinksAgainst = ["its-lib"],
                  packageBuiltWith = ["its-compiler"]
                },
              node "its-lib",
              node "its-compiler"
            ]
        )
        `shouldBe` [ ("tool", LinkageNone, DirectnessIndirect),
                     ("its-lib", LinkageNone, DirectnessIndirect),
                     ("its-compiler", LinkageNone, DirectnessIndirect)
                   ]

    it "takes what a program of others that is given links against to be compiled into it or shipped with it, not linked into what is ours, though what builds it is built with directly" $
      [ (packageKey package, packageLinkedIn package, packageCompiledInto package, packageDirect package)
      | package <-
          resolveGraph
            (Set.fromList [StorePath "/nix/store/h-given-tool", StorePath "/nix/store/h-its-shared"])
            [ (node "given-tool")
                { packageDistributed = DistributionGiven,
                  packageLinksAgainst = ["its-static", "its-shared"],
                  packageBuiltWith = ["its-compiler"]
                },
              (node "its-static") {packageCompiledInWith = ["with-it"]},
              node "with-it",
              node "its-shared",
              node "its-compiler"
            ]
      ]
        `shouldBe` [ ("given-tool", LinkageNone, [], DirectnessIndirect),
                     ("its-static", LinkageNone, ["given-tool"], DirectnessIndirect),
                     ("with-it", LinkageNone, ["given-tool"], DirectnessIndirect),
                     ("its-shared", LinkageNone, [], DirectnessIndirect),
                     ("its-compiler", LinkageNone, [], DirectnessDirect)
                   ]

    it "treats a shipped package of ours as what is distributed" $
      flags
        ( resolveGraph
            (Set.fromList [StorePath "/nix/store/h-wrapped"])
            [ (node "wrapped")
                { packageOurs = OwnershipOurs,
                  packageLinksAgainst = ["lib"],
                  packageBuiltWith = ["compiler"]
                },
              node "lib",
              node "compiler",
              (node "not-shipped")
                { packageOurs = OwnershipOurs,
                  packageBuiltWith = ["other-compiler"]
                },
              node "other-compiler"
            ]
        )
        `shouldBe` [ ("wrapped", LinkageNone, DirectnessIndirect),
                     ("lib", LinkageLinkedIn, DirectnessDirect),
                     ("compiler", LinkageNone, DirectnessDirect),
                     ("not-shipped", LinkageNone, DirectnessIndirect),
                     ("other-compiler", LinkageNone, DirectnessIndirect)
                   ]

  describe "saysInstead" $
    it "takes an entry to say instead what another says only where it says that too" $
      let saying :: [PartOverride]
          saying =
            [ emptyPartOverride {partOverrideLicenses = Just [LicenseNameMIT]},
              emptyPartOverride {partOverrideChoice = Just (ChoiceOverride [LicenseNameMIT] "We take MIT.")},
              emptyPartOverride {partOverrideCSources = Just (CSources [] [] [])},
              emptyPartOverride {partOverrideVendored = Just (VendoredDeclaration [] "Looked through.")},
              emptyPartOverride {partOverrideObligations = Just (ObligationsOverride (Just Waived) Nothing Nothing "We may.")},
              emptyPartOverride {partOverrideUse = Just (UseOverride UseShipped "It is shipped.")},
              emptyPartOverride {partOverrideForm = Just (FormOverride FormObject "It is a program.")},
              emptyPartOverride {partOverrideOpaque = Just "Nobody can read it."},
              emptyPartOverride {partOverrideCompiled = Just StatedMet},
              emptyPartOverride {partOverrideChanges = Just StatedUnmet}
            ]
       in [saysInstead over under | under <- saying, over <- [emptyPartOverride, under]]
            `shouldBe` concat (replicate 10 [False, True])

  describe "overriding" $ do
    it "takes each thing the entry over another says, and else what the one under it says" $
      forAllValid $ \(over, under) ->
        (overriding over under) {partOverrideReason = Nothing}
          `shouldBe` PartOverride
            { partOverrideVersions = partOverrideVersions over <|> partOverrideVersions under,
              partOverrideOnlyOutputs = partOverrideOnlyOutputs over <|> partOverrideOnlyOutputs under,
              partOverrideLicenses = partOverrideLicenses over <|> partOverrideLicenses under,
              partOverrideChoice = partOverrideChoice over <|> partOverrideChoice under,
              partOverrideCSources = partOverrideCSources over <|> partOverrideCSources under,
              partOverrideVendored = partOverrideVendored over <|> partOverrideVendored under,
              partOverrideObligations = partOverrideObligations over <|> partOverrideObligations under,
              partOverrideUse = partOverrideUse over <|> partOverrideUse under,
              partOverrideForm = partOverrideForm over <|> partOverrideForm under,
              partOverrideOpaque = partOverrideOpaque over <|> partOverrideOpaque under,
              partOverrideCompiled = partOverrideCompiled over <|> partOverrideCompiled under,
              partOverrideChanges = partOverrideChanges over <|> partOverrideChanges under,
              partOverrideReason = Nothing
            }

    it "gives the reasons of the entries that say its licenses and its foreign sources, each once, and no reason where neither says either" $
      let licensesBy :: Text -> PartOverride
          licensesBy reason =
            emptyPartOverride
              { partOverrideLicenses = Just [LicenseNameMIT],
                partOverrideReason = Just reason
              }
          cSourcesBy :: Text -> PartOverride
          cSourcesBy reason =
            emptyPartOverride
              { partOverrideCSources = Just (CSources ["x.c"] [] []),
                partOverrideReason = Just reason
              }
       in map
            (\(over, under) -> partOverrideReason (overriding over under))
            [ (licensesBy "Over.", cSourcesBy "Under."),
              (cSourcesBy "Over.", licensesBy "Under."),
              ((licensesBy "Over.") {partOverrideCSources = Just (CSources ["x.c"] [] [])}, emptyPartOverride),
              ((licensesBy "Over.") {partOverrideCSources = Just (CSources ["x.c"] [] [])}, licensesBy "Under."),
              (licensesBy "Same.", cSourcesBy "Same."),
              (emptyPartOverride {partOverrideReason = Just "Over."}, licensesBy "Under."),
              (emptyPartOverride {partOverrideReason = Just "Over."}, emptyPartOverride {partOverrideReason = Just "Under."})
            ]
            `shouldBe` [Just "Over. Under.", Just "Under. Over.", Just "Over.", Just "Over.", Just "Same.", Just "Under.", Nothing]

  describe "sectionAndFormOf" $ do
    let everyHold :: [OutputsHold]
        everyHold =
          [ OutputsHold
              { outputsHoldObject = object,
                outputsHoldScripts = scripts,
                outputsHoldOnlyCompiledIntoOthers = compiledInto
              }
          | object <- [ObjectCodeHeld, ObjectCodeNone],
            scripts <- [ScriptsHeld, ScriptsNone],
            compiledInto <- [CompiledIntoOthersOnly, CompiledIntoOthersNotOnly]
          ]
    it "takes what is compiled in to be object code, whatever its outputs hold" $
      map (`sectionAndFormOf` UseStatic) everyHold
        `shouldBe` replicate 8 (Just (SectionStatic, FormObject))

    it "takes what is loaded to be object code, or both where its outputs also hold scripts" $
      map (`sectionAndFormOf` UseDynamic) everyHold
        `shouldBe` map (Just . (,) SectionDynamic) [FormBoth, FormBoth, FormObject, FormObject, FormBoth, FormBoth, FormObject, FormObject]

    it "takes what is shipped to be object code where its outputs hold object code, both where they hold scripts as well, object code where it is only compiled into programs of others, and source otherwise" $
      map (`sectionAndFormOf` UseShipped) everyHold
        `shouldBe` map (Just . (,) SectionShipped) [FormBoth, FormBoth, FormObject, FormObject, FormObject, FormSource, FormObject, FormSource]

    it "lists nothing of what is not used" $
      map (`sectionAndFormOf` UseNone) everyHold
        `shouldBe` replicate 8 Nothing

  describe "owesOwnSource" $
    it "takes a part to owe its own source only where it owes something of its source" $
      map owesOwnSource [[ObligationShown ShownNotice, ObligationSourced SourcedSource], [ObligationShown ShownNotice], [ObligationOfProgram OfProgramRelinkable], [ObligationAttested AttestedBuildScripts], []]
        `shouldBe` [True, False, False, False, False]

  describe "bestChoice" $ do
    -- What each choice owes: the GPL its source and notice, MIT and Apache
    -- their notice, and CC0 nothing.
    let owedBy :: [LicenseName] -> [Obligation]
        owedBy licenses = concat [[ObligationShown ShownNotice | any (`elem` [LicenseNameGPL3Only, LicenseNameMIT, LicenseNameApache2]) licenses], [ObligationSourced SourcedSource | LicenseNameGPL3Only `elem` licenses]]
    it "takes nothing where nothing is accepted" $
      bestChoice (const False) owedBy (const True) ([LicenseNameMIT] :| []) `shouldBe` Nothing

    it "takes, of those accepted, the one that asks least, preferring notices it can find, and else the first" $
      bestChoice
        (notElem LicenseNameCC0)
        owedBy
        (== LicenseNameApache2)
        ([LicenseNameGPL3Only] :| [[LicenseNameMIT], [LicenseNameApache2], [LicenseNameCC0]])
        `shouldBe` Just [LicenseNameApache2]

    it "takes one that asks nothing of the whole a part is in over one that does, then nothing of what is ours, then nothing of its own source, before what its notices cost" $ do
      let reaching :: [LicenseName] -> [Obligation]
          reaching licenses =
            concat
              [ [ObligationOfProgram (OfProgramCombinedUnder LicenseNameGPL3Only) | LicenseNameGPL3Only `elem` licenses],
                [ObligationOfProgram OfProgramRelinkable | LicenseNameLGPL3Only `elem` licenses],
                [ObligationSourced SourcedSource | LicenseNameMPL2 `elem` licenses],
                [ObligationShown ShownNotice | LicenseNameMIT `elem` licenses]
              ]
      map
        (bestChoice (const True) reaching (const True))
        [ [LicenseNameGPL3Only] :| [[LicenseNameLGPL3Only]],
          [LicenseNameLGPL3Only] :| [[LicenseNameMPL2]],
          [LicenseNameMPL2] :| [[LicenseNameMIT]]
        ]
        `shouldBe` [Just [LicenseNameLGPL3Only], Just [LicenseNameMPL2], Just [LicenseNameMIT]]

  describe "renderOweProblem" $
    -- [check:tag GoldenOweProblems]
    -- Mutation is off for the code that refers to this, because this
    -- says what to do about every problem.
    -- Keep it covering every case when that code changes, or turn mutation
    -- back on there.
    it "says what to do about every problem" $
      pureGoldenStringFile "test_resources/owe-problems.txt" $
        unlines $
          map
            renderOweProblem
            [ OweProblemOpaque "a",
              OweProblemUnmet "a" Nothing "users" (Activation LicenseNameLGPL21Only "§6(a)" (ObligationOfProgram OfProgramRelinkable)) UnmetWithoutRelinking,
              OweProblemUnmet "a" (Just "v") "users" (Activation LicenseNameGPL3Only "§5(c)" (ObligationOfProgram (OfProgramCombinedUnder LicenseNameGPL3Only))) (UnmetOurWorkIncompatible IncompatibilityProprietary),
              OweProblemUnmet "a" Nothing "users" (Activation LicenseNameAGPL3Only "§13" (ObligationSourced SourcedNetworkSource)) UnmetWithoutOwnSource,
              OweProblemUnmet "a" Nothing "users" (Activation LicenseNameBSD4Clause "condition 3" (ObligationAttested AttestedAdvertisingAcknowledgement)) (UnmetUnstated (SettingClaim ClaimAcknowledgesInAdvertising)),
              OweProblemUnmet "a" Nothing "users" (Activation LicenseNameGPL3Only "§6" (ObligationAttested AttestedInstallationInformation)) (UnmetUnstated (SettingClaim ClaimGivesInstallationInformation)),
              OweProblemUnmet "a" Nothing "users" (Activation LicenseNameLGPL21Only "§6" (ObligationOfProgram OfProgramModificationPermitted)) (UnmetUnstated (SettingClaim ClaimPermitsModifyingOurs)),
              OweProblemUnmet "a" Nothing "users" (Activation LicenseNameSleepycat "condition 3" (ObligationOfProgram OfProgramWholeSource)) UnmetWithoutOwnSource,
              OweProblemUnmet "a" Nothing "users" (Activation LicenseNameSleepycat "condition 3" (ObligationOfProgram OfProgramWholeSourceRedistributable)) (UnmetUnstated (SettingClaim ClaimPermitsRedistributingOurSource)),
              OweProblemUnmet "a" Nothing "users" (Activation (LicenseNameWith LicenseNameGPL3OrLater ExceptionNameGCC31) "§1" (ObligationAttested AttestedEligibleCompilation)) (UnmetCompilationUnseen (UnseenCompiler "a" (CompilerLicensed "icc" (ExpressionLeaf (LicenseNameOther "unfree") :| [ExpressionLeaf LicenseNameMIT])) :| [UnseenCompiler "a" (CompilerUnlicensed "cc"), UnseenTool "a" (CompilerLicensed "nvcc" (ExpressionLeaf (LicenseNameOther "unfree") :| [])), UnseenTool "a" (CompilerUnlicensed "hook"), UnseenNoCompiler "b", UnseenBinary "c", UnseenSourceUnstated "d", UnseenExtraPart "e", UnseenOurPath (StorePath "/nix/store/h-f")])),
              OweProblemUnmet "a" Nothing "users" (Activation LicenseNameLGPL21Only "§2(a), §2(c) and §2(d)" (ObligationAttested AttestedChangesLicensed)) (UnmetChangesUnseen ChangesByUnseen),
              OweProblemUnmet "a" Nothing "users" (Activation LicenseNameLGPL21Only "§2(a), §2(c) and §2(d)" (ObligationAttested AttestedChangesLicensed)) (UnmetChangesUnseen ChangesByExtraPart),
              OweProblemUnmet "a" Nothing "users" (Activation LicenseNameLGPL21Only "§2(a), §2(c) and §2(d)" (ObligationAttested AttestedChangesLicensed)) (UnmetStatedOtherwise (StatedAtParts ("a" :| ["b"])) (SettingClaim ClaimOffersChangesUnderPartLicenses)),
              OweProblemUnmet "a" Nothing "users" (Activation LicenseNameLGPL21Only "§6" (ObligationOfProgram OfProgramRuntimeNotices)) (UnmetStatedOtherwise StatedAtPolicy SettingShowsRuntimeNotices),
              OweProblemClaimUnneeded "a" PartClaimIsCompiledByGplCompatibleSoftware,
              OweProblemClaimUnneeded "a" PartClaimOffersChangesUnderPartLicenses,
              OweProblemUnmet "a" Nothing "users" (Activation LicenseNameLGPL21Only "§0 and §4" (ObligationAttested AttestedBuildScripts)) (UnmetStatedOtherwise StatedAtPolicy (SettingClaim ClaimPublishesBuildScripts)),
              OweProblemUnmet "a" Nothing "users" (Activation LicenseNameGPL3Only "§10" (ObligationAttested AttestedNoFurtherRestrictions)) (UnmetStatedOtherwise StatedAtPolicy (SettingClaim ClaimImposesFurtherRestrictions)),
              OweProblemUnmet "a" Nothing "users" (Activation LicenseNameMIT "its permission notice" (ObligationShown ShownNotice)) UnmetOwesNothing,
              OweProblemForbidden "a" Nothing "users" (LicenseNameOther "LicenseRef-a") (ActRun :| [ActModify, ActConvey, ActCombine]),
              OweProblemForbidden "a" (Just "v") "users" (LicenseNameOther "LicenseRef-v") (ActRun :| [ActConvey]),
              OweProblemForbidden "a" Nothing "users" LicenseNameArtistic2 (ActConvey :| []),
              OweProblemVendoredUnlicensed "a" "v",
              OweProblemLicenseTermsUnneeded "LicenseRef-a",
              OweProblemCombinationRefused
                "a"
                LicenseNameGPL2Only
                "b"
                Refusal
                  { refusalLicense = LicenseNameApache2,
                    refusalGrants = [WholeGrant LicenseNameApache2 "§4" (WholeLicensesOnly [LicenseNameGPL3Only, LicenseNameGPL3OrLater, LicenseNameAGPL3Only, LicenseNameAGPL3OrLater])]
                  },
              OweProblemCombinationRefused
                "a"
                LicenseNameGPL2Only
                "c"
                Refusal
                  { refusalLicense = LicenseNameOpenSSL,
                    refusalGrants = []
                  },
              OweProblemCombinationRefused
                "a"
                LicenseNameEUPL12
                "d"
                Refusal
                  { refusalLicense = LicenseNameLGPL21Only,
                    refusalGrants = [WholeGrant LicenseNameLGPL21Only "§3" (WholeLicensesOnly [LicenseNameGPL2Only, LicenseNameGPL2OrLater, LicenseNameGPL3Only, LicenseNameGPL3OrLater, LicenseNameAGPL3Only, LicenseNameAGPL3OrLater])]
                  },
              OweProblemCombinationRefused
                "a"
                LicenseNameEUPL12
                "e"
                Refusal
                  { refusalLicense = LicenseNameWith LicenseNameGPL3OrLater ExceptionNameGCC31,
                    refusalGrants =
                      [ WholeGrant LicenseNameGPL3OrLater "§13" (WholeLicensesOnly [LicenseNameAGPL3Only, LicenseNameAGPL3OrLater]),
                        WholeGrant (LicenseNameWith LicenseNameGPL3OrLater ExceptionNameGCC31) "§1" WholeLicensesAny
                      ]
                  },
              OweProblemUnmet
                "a"
                Nothing
                "users"
                (Activation LicenseNameGPL3Only "§5(c)" (ObligationOfProgram (OfProgramCombinedUnder LicenseNameGPL3Only)))
                ( UnmetOurWorkIncompatible
                    ( IncompatibilityRefused
                        ( Refusal
                            { refusalLicense = LicenseNameOpenSSL,
                              refusalGrants = []
                            }
                            :| [ Refusal
                                   { refusalLicense = LicenseNameGPL2Only,
                                     refusalGrants = []
                                   }
                               ]
                        )
                    )
                ),
              OweProblemSettingUnneeded (SettingClaim ClaimAcknowledgesInAdvertising),
              OweProblemSettingUnneeded (SettingClaim ClaimGivesInstallationInformation),
              OweProblemSettingUnneeded (SettingClaim ClaimPermitsModifyingOurs),
              OweProblemUnlicensed "a",
              OweProblemUnknownPath (StorePath "/nix/store/h-a-1"),
              OweProblemToolOnlyInClosure "a" (StorePath "/nix/store/h-a-1"),
              OweProblemUnparseableCabalFile "a",
              OweProblemUnclassifiedCSources "a" ["cbits/a.c", "cbits/b.c"],
              OweProblemCSourcesWithoutC "a",
              OweProblemStale "a",
              OweProblemStaleCSources "a",
              OweProblemDuplicateName SectionStatic "a" "1",
              OweProblemDuplicateName SectionDynamic "a" "1",
              OweProblemDuplicateName SectionShipped "a" "1",
              OweProblemDuplicateName SectionEmbedded "a" "1",
              OweProblemDuplicateName SectionServed "a" "1",
              OweProblemUseUnneeded "a" UseStatic,
              OweProblemUseUnneeded "a" UseDynamic,
              OweProblemUseUnneeded "a" UseShipped,
              OweProblemUseUnneeded "a" UseNone,
              OweProblemOpaqueUnneeded "a",
              OweProblemUnused "a",
              OweProblemUseNoneInClosure "a",
              OweProblemUndecided "a" SharedLibrariesNone,
              OweProblemUndecided "a" SharedLibrariesHeld,
              OweProblemBuildScriptUndecided "a",
              OweProblemCrateSourceUnresolved "a",
              OweProblemCratesUncompared "a",
              OweProblemMembersDiffer "a" "1",
              OweProblemNoForeignSource "a",
              OweProblemNoCabalFile "a",
              OweProblemSeveralCabalFiles "a" ["a.cabal", "b.cabal"],
              OweProblemCSourcesOverlap "a" "cbits/a.c",
              OweProblemCSourcesUnmatched "a" "cbits/",
              OweProblemVendoredUndeclared "a",
              OweProblemStaleVendored "a",
              OweProblemNoChoiceAccepted
                "a"
                SectionStatic
                [ ([LicenseNameGPL3Only], [OweProblemUnmet "a" Nothing "users" (Activation LicenseNameGPL3Only "§5(c)" (ObligationOfProgram (OfProgramCombinedUnder LicenseNameGPL3Only))) (UnmetOurWorkIncompatible IncompatibilityProprietary)]),
                  ([LicenseNameMPL2, LicenseNameMIT], [OweProblemForbidden "a" (Just "v") "users" (LicenseNameOther "LicenseRef-v") (ActRun :| [ActConvey, ActCombine])])
                ],
              OweProblemNoChoiceAccepted
                "a"
                SectionDynamic
                [ ([LicenseNameOther "unfree"], [OweProblemForbidden "a" Nothing "users" (LicenseNameOther "unfree") (ActRun :| [ActConvey, ActCombine])]),
                  ([LicenseNameOther "other-unfree"], [OweProblemForbidden "a" Nothing "users" (LicenseNameOther "other-unfree") (ActRun :| [ActConvey, ActCombine])])
                ],
              OweProblemNoChoiceAccepted
                "a"
                SectionEmbedded
                [ ([LicenseNameOther "unfree"], [OweProblemForbidden "a" Nothing "users" (LicenseNameOther "unfree") (ActRun :| [ActConvey, ActCombine])]),
                  ([LicenseNameOther "other-unfree"], [OweProblemForbidden "a" Nothing "users" (LicenseNameOther "other-unfree") (ActRun :| [ActConvey, ActCombine])])
                ],
              OweProblemNoChoiceAccepted
                "a"
                SectionServed
                [ ([LicenseNameOther "unfree"], [OweProblemForbidden "a" Nothing "users" (LicenseNameOther "unfree") (ActRun :| [ActConvey, ActCombine])]),
                  ([LicenseNameOther "other-unfree"], [OweProblemForbidden "a" Nothing "users" (LicenseNameOther "other-unfree") (ActRun :| [ActConvey, ActCombine])])
                ],
              OweProblemNoChoiceAccepted
                "a"
                SectionShipped
                [ ([LicenseNameOther "unfree"], [OweProblemForbidden "a" Nothing "users" (LicenseNameOther "unfree") (ActRun :| [ActConvey])]),
                  ([LicenseNameOther "other-unfree"], [OweProblemForbidden "a" Nothing "users" (LicenseNameOther "other-unfree") (ActRun :| [ActConvey])])
                ],
              OweProblemNotAChoice "a" [LicenseNameISC] [[LicenseNameMIT], [LicenseNameApache2]],
              OweProblemNotAChoice "a" [] [[LicenseNameMIT], [LicenseNameApache2]],
              OweProblemChoiceUnneeded "a",
              OweProblemOurPathUnneeded (StorePath "/nix/store/h-a.desktop"),
              OweProblemCopyrightHeldUnneeded "a",
              OweProblemFormUnneeded "a" FormSource,
              OweProblemFormUnneeded "a" FormObject,
              OweProblemFormUnneeded "a" FormBoth,
              OweProblemNotForExtraPart "a" ("use" :| []),
              OweProblemNotForExtraPart "a" ("onlyOutputs" :| ["licenses", "choice", "use"]),
              OweProblemOverriddenInActs "a",
              OweProblemActsDiffer SectionShipped "a" "1" ("its licenses" :| []),
              OweProblemActsDiffer SectionDynamic "a" "1" ("its licenses" :| ["what overrides it"]),
              OweProblemInAct "cache" (OweProblemUnlicensed "a"),
              OweProblemInActParts "release" (OweProblemUseUnneeded "a" UseNone)
            ]

  describe "namesExtraPart" $ do
    let extra =
          ExtraPart
            { extraPartName = "nix-manual",
              extraPartVersion = "2.30",
              extraPartLicenses = [LicenseNameLGPL21OrLater],
              extraPartUse = SectionShipped
            }
    it "names a store path of the part, or of an output of it, by its name and version, wherever the store is" $
      map
        (namesExtraPart extra . StorePath)
        [ "/nix/store/h-nix-manual-2.30",
          "/nix/store/h-nix-manual-2.30-man",
          "/var/my-store/h-nix-manual-2.30",
          "/nix/store/h-nix-manual-2.31",
          "/nix/store/h-nix-manual-2.300",
          "/nix/store/h-other-nix-manual-2.30"
        ]
        `shouldBe` [True, True, True, False, False, False]

  describe "counted" $
    it "counts every obligation that cannot be met, but what what is served owes an audience owed nothing" $
      pureGoldenStringFile "test_resources/counted.txt" $
        unlines
          [ unwords [show use, show unmet, show (counted use unmet)]
          | use <- [minBound .. maxBound],
            unmet <- [UnmetWithoutOwnSource, UnmetWithoutRelinking, UnmetOurWorkIncompatible IncompatibilityProprietary, UnmetUnstated (SettingClaim ClaimPublishesBuildScripts), UnmetCompilationUnseen (UnseenNoCompiler "a" :| []), UnmetChangesUnseen ChangesByUnseen, UnmetStatedOtherwise StatedAtPolicy (SettingClaim ClaimPublishesBuildScripts), UnmetOwesNothing]
          ]

  describe "unseenWhereOnlyRun" $ do
    let undeclared = OweProblemVendoredUndeclared "tool"
    let unclassified = OweProblemUnclassifiedCSources "lib" ["x.c"]
    let run = Map.singleton "visitors" recipients {audienceDelivery = DeliveryService}
    it "takes what no one has looked into to hold no code of others where an act only runs it" $
      map
        (unseenWhereOnlyRun run . Left)
        [[undeclared], [unclassified, undeclared]]
        `shouldBe` [Right [], Right []]

    it "keeps every problem where any other is among them, or an act gives it to anyone, or to no one" $
      [ unseenWhereOnlyRun run (Left [undeclared, OweProblemUnlicensed "tool"]),
        unseenWhereOnlyRun (Map.insert "customers" recipients run) (Left [undeclared]),
        unseenWhereOnlyRun Map.empty (Left [undeclared])
      ]
        `shouldBe` [ Left [undeclared, OweProblemUnlicensed "tool"],
                     Left [undeclared],
                     Left [undeclared]
                   ]

  describe "actView" $ do
    let noInputs =
          OweInputs
            { oweInputsClosure = [],
              oweInputsLinked = Set.empty,
              oweInputsShared = Set.empty,
              oweInputsStatic = Set.empty,
              oweInputsObject = Set.empty,
              oweInputsScripts = Set.empty,
              oweInputsForeignSources = Map.empty,
              oweInputsRootFiles = Map.empty,
              oweInputsChanged = Map.empty,
              oweInputsCratesUncompared = Set.empty
            }
    it "takes the store path that a source is a file of out of the runtime closure, as it is what is said of a part rather than a part" $ do
      let sourced =
            Package
              { packageKey = "/drv/sourced",
                packageName = "sourced",
                packageLinksAgainst = [],
                packagePropagates = [],
                packageCompiledInWith = [],
                packageBuiltWith = [],
                packageVersion = "1",
                packageLicenses = [ExpressionLeaf LicenseNameLGPL3Only],
                packageSource = Just (StorePath "/nix/store/h-sourced-sdist/sourced-1.tar.gz"),
                packageSourceSubdir = Nothing,
                packageSources = [StoreSource (StorePath "/nix/store/h-sourced-sdist/sourced-1.tar.gz") Nothing Nothing],
                packageChanges = [],
                packageOutputs = [Output "out" (StorePath "/nix/store/h-sourced-1")],
                packageLinkedIn = LinkageNone,
                packageCompiledInto = [],
                packageOurs = OwnershipOthers,
                packageDistributed = DistributionGiven,
                packageKind = PackageKindNix,
                packageCompiler = Nothing,
                packageCompilers = [],
                packageTools = [],
                packageBuiltFrom = BuiltFromSource,
                packageDefinedBy = DefinedByNixpkgs,
                packageDirect = DirectnessIndirect
              }
      let act =
            Act
              { actRoots = ["/drv/sourced"],
                actDelivery = DeliveryService,
                actTo = "visitors" :| [],
                actFound = ["/drv/sourced"],
                actExtraRoots = [],
                actParts = Map.empty,
                actClosure = StorePath "/nix/store/h-closure",
                actGenerated = [],
                actHandsOn = HandsOnClosure
              }
      let inputs = noInputs {oweInputsClosure = [StorePath "/nix/store/h-sourced-1", StorePath "/nix/store/h-sourced-sdist", StorePath "/nix/store/h-sourced-sdist-other"]}
      actViewInputs (actView emptyManifest {manifestPackages = [sourced]} inputs Map.empty "hosting" act (oweInputsClosure inputs) [])
        `shouldBe` inputs {oweInputsClosure = [StorePath "/nix/store/h-sourced-1", StorePath "/nix/store/h-sourced-sdist-other"]}

    it "leaves out the records of edits made only to outputs of a package that are not in the runtime closure, as nothing of those is handed on" $ do
      let tool =
            Package
              { packageKey = "/drv/tool",
                packageName = "tool",
                packageLinksAgainst = [],
                packagePropagates = [],
                packageCompiledInWith = [],
                packageBuiltWith = [],
                packageVersion = "1",
                packageLicenses = [ExpressionLeaf LicenseNameGPL3Only],
                packageSource = Nothing,
                packageSourceSubdir = Nothing,
                packageSources = [],
                packageChanges = [StorePath "/nix/store/h-tool-changes", StorePath "/nix/store/h-tool-out-late", StorePath "/nix/store/h-tool-debug-late", StorePath "/nix/store/h-tool-late"],
                packageOutputs = [Output "out" (StorePath "/nix/store/h-tool"), Output "debug" (StorePath "/nix/store/h-tool-debug")],
                packageLinkedIn = LinkageNone,
                packageCompiledInto = [],
                packageOurs = OwnershipOthers,
                packageDistributed = DistributionGiven,
                packageKind = PackageKindNix,
                packageCompiler = Nothing,
                packageCompilers = [],
                packageTools = [],
                packageBuiltFrom = BuiltFromSource,
                packageDefinedBy = DefinedByNixpkgs,
                packageDirect = DirectnessIndirect
              }
      let act =
            Act
              { actRoots = ["/drv/tool"],
                actDelivery = DeliveryCopies,
                actTo = "recipients" :| [],
                actFound = ["/drv/tool"],
                actExtraRoots = [],
                actParts = Map.empty,
                actClosure = StorePath "/nix/store/h-closure",
                actGenerated = [],
                actHandsOn = HandsOnGiven
              }
      let changed =
            Map.fromList
              [ (StorePath "/nix/store/h-tool-changes", ["src/tool.c"]),
                (StorePath "/nix/store/h-tool-out-late", ["$out/bin/tool"]),
                (StorePath "/nix/store/h-tool-debug-late", ["$debug/src/tool.sh", "$debug"]),
                (StorePath "/nix/store/h-tool-late", ["$debug/src/tool.sh", "$out/bin/tool"])
              ]
      let inputs =
            noInputs
              { oweInputsClosure = [StorePath "/nix/store/h-tool"],
                oweInputsChanged = changed
              }
      oweInputsChanged (actViewInputs (actView emptyManifest {manifestPackages = [tool]} inputs Map.empty "release" act (oweInputsClosure inputs) []))
        `shouldBe` Map.delete (StorePath "/nix/store/h-tool-debug-late") changed
      -- A record that several packages list is left out only where it is
      -- about nothing that any of them hands on.
      let sharing =
            tool
              { packageKey = "/drv/tool-sharing",
                packageOutputs = [Output "out" (StorePath "/nix/store/h-tool-sharing"), Output "debug" (StorePath "/nix/store/h-tool-sharing-debug")]
              }
      oweInputsChanged (actViewInputs (actView emptyManifest {manifestPackages = [tool, sharing]} inputs Map.empty "release" act (oweInputsClosure inputs) []))
        `shouldBe` Map.delete (StorePath "/nix/store/h-tool-debug-late") changed
      oweInputsChanged (actViewInputs (actView emptyManifest {manifestPackages = [tool, sharing {packageOutputs = [Output "debug" (StorePath "/nix/store/h-tool")]}]} inputs Map.empty "release" act (oweInputsClosure inputs) []))
        `shouldBe` changed

    it "sees of every act what one act gives, as though it were all that is distributed, to those it gives it to" $ do
      let package :: Text -> Text -> [PackageKey] -> Package
          package key name links =
            Package
              { packageKey = PackageKey key,
                packageName = PartName name,
                packageLinksAgainst = links,
                packagePropagates = [],
                packageCompiledInWith = [],
                packageBuiltWith = [],
                packageVersion = "1",
                packageLicenses = [ExpressionLeaf LicenseNameMIT],
                packageSource = Nothing,
                packageSourceSubdir = Nothing,
                packageSources = [],
                packageChanges = [],
                packageOutputs = [Output "out" (StorePath (Text.concat ["/nix/store/h-", name]))],
                packageLinkedIn = LinkageNone,
                packageCompiledInto = [],
                packageOurs = OwnershipOthers,
                packageDistributed = DistributionNotGiven,
                packageKind = PackageKindNix,
                packageCompiler = Nothing,
                packageCompilers = [],
                packageTools = [],
                packageBuiltFrom = BuiltFromSource,
                packageDefinedBy = DefinedByNixpkgs,
                packageDirect = DirectnessIndirect
              }
      let crate :: Text -> Text -> Package
          crate key name =
            (package key name [])
              { packageKind = PackageKindCrate,
                packageOutputs = []
              }
      let buildCrate :: Text -> Text -> Package
          buildCrate key name = (crate key name) {packageKind = PackageKindBuildCrate}
      let boot :: Text -> Text -> [PackageKey] -> Package
          boot key name links =
            (package key name links)
              { packageKind = PackageKindBoot,
                packageOutputs = []
              }
      let inputs =
            OweInputs
              { oweInputsClosure = [StorePath "/nix/store/h-everything"],
                oweInputsLinked = Set.singleton (StorePath "/nix/store/h-everything"),
                oweInputsShared = Set.singleton (StorePath "/nix/store/h-shared"),
                oweInputsStatic = Set.empty,
                oweInputsObject = Set.empty,
                oweInputsScripts = Set.empty,
                oweInputsForeignSources = Map.empty,
                oweInputsRootFiles = Map.empty,
                oweInputsChanged = Map.empty,
                oweInputsCratesUncompared = Set.empty
              }
      let manifest =
            emptyManifest
              { manifestAudiences = Map.fromList [("customers", recipients), ("developers", recipients {audienceOwnSource = OwnSourceReceived})],
                manifestPackages =
                  [ (package "/drv/app" "app" ["/drv/lib", "crate:/drv/app:c", "boot:x"])
                      { packageDistributed = DistributionGiven,
                        packageOurs = OwnershipOurs
                      },
                    package "/drv/lib" "lib" ["crate:/drv/lib:b", "crate:/drv/lib:e", "/drv/haskell-other", "/drv/nix-other"],
                    (package "/drv/haskell-other" "haskell-other" []) {packageKind = PackageKindHaskell},
                    package "/drv/nix-other" "nix-other" [],
                    boot "boot:x" "x" ["boot:y"],
                    boot "boot:y" "y" ["boot:x"],
                    crate "crate:/drv/lib:b" "b",
                    buildCrate "crate:/drv/lib:e" "e",
                    crate "crate:/drv/app:c" "c",
                    (package "/drv/other" "other" ["crate:/drv/other:d"]) {packageDistributed = DistributionGiven},
                    crate "crate:/drv/other:d" "d",
                    (package "/drv/mine" "mine" []) {packageOurs = OwnershipOurs},
                    package "/drv/elsewhere" "elsewhere" [],
                    (package "/drv/sourced" "sourced" [])
                      { packageSources = [StoreSource (StorePath "/nix/store/h-sourced-src") Nothing Nothing, StoreSource (StorePath "/nix/store/h-elsewhere") Nothing Nothing],
                        packageChanges = [StorePath "/nix/store/h-sourced-changes"]
                      }
                  ],
                manifestOurPaths = [StorePath "/nix/store/h-ours"]
              }
      let act =
            Act
              { actRoots = ["/drv/app"],
                actDelivery = DeliveryService,
                actTo = "developers" :| [],
                actFound = ["/drv/app", "/drv/lib", "/drv/mine"],
                actExtraRoots = [],
                actParts = Map.singleton "lib" emptyPartOverride {partOverrideUse = Just (UseOverride UseDynamic "It is loaded.")},
                actClosure = StorePath "/nix/store/h-closure",
                actGenerated = [],
                actHandsOn = HandsOnClosure
              }
      let closure = [StorePath "/nix/store/h-app", StorePath "/nix/store/h-lib", StorePath "/nix/store/h-mine", StorePath "/nix/store/h-ours", StorePath "/nix/store/h-generated", StorePath "/nix/store/h-elsewhere", StorePath "/nix/store/h-sourced-src", StorePath "/nix/store/h-sourced-changes"]
      let loads =
            Map.fromList
              [ (StorePath "/nix/store/h-app", Set.singleton (StorePath "/nix/store/h-lib")),
                (StorePath "/nix/store/h-lib", Set.singleton (StorePath "/nix/store/h-into-lib")),
                (StorePath "/nix/store/h-ours", Set.singleton (StorePath "/nix/store/h-into-ours")),
                (StorePath "/nix/store/h-mine", Set.singleton (StorePath "/nix/store/h-into-mine")),
                (StorePath "/nix/store/h-other", Set.singleton (StorePath "/nix/store/h-into-other"))
              ]
      actView manifest inputs loads "release" act closure [StorePath "/nix/store/h-generated", StorePath "/nix/store/h-built-only"]
        `shouldBe` ActView
          { actViewName = "release",
            actViewHandsOn = HandsOnClosure,
            actViewParts = Map.singleton "lib" emptyPartOverride {partOverrideUse = Just (UseOverride UseDynamic "It is loaded.")},
            actViewManifest =
              manifest
                { manifestAudiences =
                    Map.singleton
                      "developers"
                      recipients
                        { audienceOwnSource = OwnSourceReceived,
                          audienceDelivery = DeliveryService
                        },
                  manifestOurPaths = [StorePath "/nix/store/h-ours", StorePath "/nix/store/h-generated"],
                  manifestPackages =
                    [ (package "/drv/app" "app" ["/drv/lib", "crate:/drv/app:c", "boot:x"])
                        { packageDistributed = DistributionGiven,
                          packageOurs = OwnershipOurs
                        },
                      (package "/drv/lib" "lib" ["crate:/drv/lib:b", "crate:/drv/lib:e", "/drv/haskell-other", "/drv/nix-other"])
                        { packageLinkedIn = LinkageLinkedIn,
                          packageDirect = DirectnessDirect
                        },
                      (boot "boot:x" "x" ["boot:y"])
                        { packageLinkedIn = LinkageLinkedIn,
                          packageDirect = DirectnessDirect
                        },
                      boot "boot:y" "y" ["boot:x"],
                      (crate "crate:/drv/lib:b" "b") {packageCompiledInto = ["/drv/lib"]},
                      (buildCrate "crate:/drv/lib:e" "e") {packageCompiledInto = ["/drv/lib"]},
                      (crate "crate:/drv/app:c" "c")
                        { packageLinkedIn = LinkageLinkedIn,
                          packageDirect = DirectnessDirect
                        },
                      (package "/drv/mine" "mine" [])
                        { packageOurs = OwnershipOurs,
                          packageDistributed = DistributionGiven
                        },
                      package "/drv/elsewhere" "elsewhere" []
                    ]
                },
            actViewInputs =
              inputs
                { oweInputsClosure = filter (`notElem` [StorePath "/nix/store/h-sourced-src", StorePath "/nix/store/h-sourced-changes"]) closure,
                  oweInputsLinked = Set.fromList [StorePath "/nix/store/h-lib", StorePath "/nix/store/h-into-ours", StorePath "/nix/store/h-into-mine"]
                }
          }
      -- An act that gives copies holds only what its walk finds, so it
      -- takes up nothing else whose outputs are in its closure.
      map packageName (manifestPackages (actViewManifest (actView manifest inputs loads "release" act {actDelivery = DeliveryCopies} closure [])))
        `shouldBe` ["app", "lib", "x", "y", "b", "e", "c", "mine"]

    it "takes what is ours in the runtime closure of an act that runs it to be run as what is ours, as what it runs is, and not what an act that gives copies holds of it" $ do
      let ours =
            Package
              { packageKey = "/drv/ours-data",
                packageName = "ours-data",
                packageLinksAgainst = [],
                packagePropagates = [],
                packageCompiledInWith = [],
                packageBuiltWith = [],
                packageVersion = "1",
                packageLicenses = [],
                packageSource = Nothing,
                packageSourceSubdir = Nothing,
                packageSources = [],
                packageChanges = [],
                packageOutputs = [Output "out" (StorePath "/nix/store/h-ours-data")],
                packageLinkedIn = LinkageNone,
                packageCompiledInto = [],
                packageOurs = OwnershipOurs,
                packageDistributed = DistributionNotGiven,
                packageKind = PackageKindNix,
                packageCompiler = Nothing,
                packageCompilers = [],
                packageTools = [],
                packageBuiltFrom = BuiltFromSource,
                packageDefinedBy = DefinedByNixpkgs,
                packageDirect = DirectnessIndirect
              }
      let act =
            Act
              { actRoots = [],
                actDelivery = DeliveryService,
                actTo = "recipients" :| [],
                actFound = ["/drv/ours-data", "/drv/ours-elsewhere", "/drv/theirs"],
                actExtraRoots = [],
                actParts = Map.empty,
                actClosure = StorePath "/nix/store/h-closure",
                actGenerated = [],
                actHandsOn = HandsOnClosure
              }
      let closure = [StorePath "/nix/store/h-ours-data", StorePath "/nix/store/h-theirs"]
      let packages =
            [ ours,
              ours
                { packageKey = "/drv/ours-elsewhere",
                  packageName = "ours-elsewhere",
                  packageOutputs = [Output "out" (StorePath "/nix/store/h-ours-elsewhere")]
                },
              ours
                { packageKey = "/drv/theirs",
                  packageName = "theirs",
                  packageOutputs = [Output "out" (StorePath "/nix/store/h-theirs")],
                  packageOurs = OwnershipOthers
                }
            ]
      let inputs = noInputs {oweInputsClosure = closure}
      let distributedIn :: Licensure.Manifest.Act -> [Distribution]
          distributedIn shown = map packageDistributed (manifestPackages (actViewManifest (actView emptyManifest {manifestPackages = packages} inputs Map.empty "hosting" shown closure [])))
      map distributedIn [act, act {actDelivery = DeliveryCopies}]
        `shouldBe` [[DistributionGiven, DistributionNotGiven, DistributionNotGiven], [DistributionNotGiven, DistributionNotGiven, DistributionNotGiven]]

    it "takes nothing NixOS names that is the source of a part to be ours, as it is what is said of that part" $ do
      let sourced =
            Package
              { packageKey = "/drv/sourced",
                packageName = "sourced",
                packageLinksAgainst = [],
                packagePropagates = [],
                packageCompiledInWith = [],
                packageBuiltWith = [],
                packageVersion = "1",
                packageLicenses = [ExpressionLeaf LicenseNameMIT],
                packageSource = Nothing,
                packageSourceSubdir = Nothing,
                packageSources = [StoreSource (StorePath "/nix/store/h-sourced-patch") Nothing Nothing],
                packageChanges = [],
                packageOutputs = [Output "out" (StorePath "/nix/store/h-sourced")],
                packageLinkedIn = LinkageNone,
                packageCompiledInto = [],
                packageOurs = OwnershipOthers,
                packageDistributed = DistributionNotGiven,
                packageKind = PackageKindNix,
                packageCompiler = Nothing,
                packageCompilers = [],
                packageTools = [],
                packageBuiltFrom = BuiltFromSource,
                packageDefinedBy = DefinedByNixpkgs,
                packageDirect = DirectnessIndirect
              }
      let act =
            Act
              { actRoots = [],
                actDelivery = DeliveryService,
                actTo = "recipients" :| [],
                actFound = ["/drv/sourced"],
                actExtraRoots = [],
                actParts = Map.empty,
                actClosure = StorePath "/nix/store/h-closure",
                actGenerated = [],
                actHandsOn = HandsOnClosure
              }
      let closure = [StorePath "/nix/store/h-sourced", StorePath "/nix/store/h-sourced-patch", StorePath "/nix/store/h-generated"]
      manifestOurPaths (actViewManifest (actView emptyManifest {manifestPackages = [sourced]} noInputs {oweInputsClosure = closure} Map.empty "hosting" act closure [StorePath "/nix/store/h-sourced-patch", StorePath "/nix/store/h-generated"]))
        `shouldBe` [StorePath "/nix/store/h-generated"]

  describe "obligationsOf" $ do
    let noInputs =
          OweInputs
            { oweInputsClosure = [],
              oweInputsLinked = Set.empty,
              oweInputsShared = Set.empty,
              oweInputsStatic = Set.empty,
              oweInputsObject = Set.empty,
              oweInputsScripts = Set.empty,
              oweInputsForeignSources = Map.empty,
              oweInputsRootFiles = Map.empty,
              oweInputsChanged = Map.empty,
              oweInputsCratesUncompared = Set.empty
            }
    -- A Haskell library of the given name, version and licenses, with one
    -- output and one source, both named for it.
    let package :: Text -> Text -> [Expression LicenseName] -> Package
        package name version licenses =
          Package
            { packageKey = PackageKey (Text.concat ["/drv/", name, "-", version]),
              packageName = PartName name,
              packageLinksAgainst = [],
              packagePropagates = [],
              packageCompiledInWith = [],
              packageBuiltWith = [],
              packageVersion = Version version,
              packageLicenses = licenses,
              packageSource = Just (StorePath (Text.concat ["/src/", name])),
              packageSourceSubdir = Nothing,
              packageSources = [StoreSource (StorePath (Text.concat ["/src/", name])) Nothing Nothing],
              packageChanges = [],
              packageOutputs = [Output "out" (StorePath (Text.concat ["/nix/store/h-", name, "-", version]))],
              packageLinkedIn = LinkageNone,
              packageCompiledInto = [],
              packageOurs = OwnershipOthers,
              packageDistributed = DistributionNotGiven,
              packageKind = PackageKindHaskell,
              packageCompiler = Nothing,
              packageCompilers = [CompilerLicensed "gcc" (ExpressionLeaf LicenseNameGPL3OrLater :| [])],
              packageTools = [],
              packageBuiltFrom = BuiltFromSource,
              packageDefinedBy = DefinedByNixpkgs,
              packageDirect = DirectnessIndirect
            }
    let static :: Text -> Package
        static name = (package name "1" [ExpressionLeaf LicenseNameMIT]) {packageLinkedIn = LinkageLinkedIn}
    -- A library that is not a Haskell library, so licensure cannot find what
    -- code of others it holds without a declaration.
    let cLibrary :: Text -> Package
        cLibrary name = (package name "1" [ExpressionLeaf LicenseNameMIT]) {packageKind = PackageKindNix}
    let declaredNone = emptyPartOverride {partOverrideVendored = Just (VendoredDeclaration [] "Looked through.")}
    -- Inputs in which every Haskell library compiles nothing but Haskell,
    -- unless the inputs give its foreign sources, and every package also holds
    -- a static archive and object code.
    let withEveryPackageStaticAndHaskellOnly :: Manifest -> OweInputs -> OweInputs
        withEveryPackageStaticAndHaskellOnly manifest inputs =
          inputs
            { oweInputsForeignSources =
                Map.union
                  (oweInputsForeignSources inputs)
                  (Map.fromList [(source, ForeignSourceFiles []) | p <- manifestPackages manifest, packageKind p == PackageKindHaskell, Just source <- [packageSource p]]),
              oweInputsStatic = Set.union (oweInputsStatic inputs) (Set.fromList [outputPath output | p <- manifestPackages manifest, output <- packageOutputs p]),
              oweInputsObject = Set.union (oweInputsObject inputs) (Set.fromList [outputPath output | p <- manifestPackages manifest, output <- packageOutputs p])
            }
    -- What one act owes, alone.
    let alone :: Manifest -> OweInputs -> Either [OweProblem] Obligations
        alone manifest inputs =
          obligationsOf
            [ ActView
                { actViewName = "act",
                  actViewHandsOn = HandsOnClosure,
                  actViewManifest = manifest,
                  actViewParts = Map.empty,
                  actViewInputs = inputs
                }
            ]
    let runWithEveryPackageStaticAndHaskellOnly :: Manifest -> OweInputs -> Either [OweProblem] Obligations
        runWithEveryPackageStaticAndHaskellOnly manifest inputs = alone manifest (withEveryPackageStaticAndHaskellOnly manifest inputs)
    -- What licensure owes for a part found by the walk, used the given way,
    -- with nothing overridden, where it owes the one audience of the empty
    -- manifest the given obligations.
    let owed :: Text -> Text -> Section -> [LicenseName] -> [Obligation] -> OwedPart
        owed name version use licenses obligations =
          OwedPart
            { owedPartName = PartName name,
              owedPartKind = PartKindHaskell,
              owedPartActs = ["act"],
              owedPartVersion = Version version,
              owedPartUse = use,
              owedPartForm = case use of
                SectionStatic -> FormObject
                SectionDynamic -> FormObject
                SectionShipped -> FormObject
                SectionEmbedded -> FormBoth
                SectionServed -> FormBoth,
              owedPartLicenses = licenses,
              owedPartChosenFrom = Nothing,
              owedPartSource = Just (StorePath (Text.concat ["/src/", name])),
              owedPartSources = [StoreSource (StorePath (Text.concat ["/src/", name])) Nothing Nothing],
              owedPartOwedTo = case obligations of
                [] -> Map.empty
                _ : _ -> Map.singleton "recipients" obligations,
              owedPartChanges = [],
              owedPartVendored = [],
              owedPartLaterVersions = [],
              owedPartOverridden = []
            }
    -- The default policy, declaring how we meet each of the given obligations,
    -- which no licenses page can.
    let declaring :: [Obligation] -> Policy
        declaring obligations = stating [(setting, StatedMet) | obligation <- obligations, Just setting <- [settingOf obligation]]
    -- The default policy, stating that we do not meet each of the given
    -- obligations, so that each shows as refused.
    let refusing :: [Obligation] -> Policy
        refusing obligations = stating [(setting, StatedUnmet) | obligation <- obligations, Just setting <- [settingOf obligation]]
    -- What the GPL 2 and 3 ask of a copy in object form of what they cover,
    -- which only a declaration meets.
    let gplDeclared = [ObligationAttested AttestedNoFurtherRestrictions, ObligationAttested AttestedNoConflictingObligations, ObligationAttested AttestedBuildScripts]
    -- What the GPL 2 and 3 ask of a copy in object form of what they cover
    -- that is only shipped.
    let gplOwed = ObligationShown ShownNotice : ObligationSourced SourcedSource : gplDeclared
    -- What the GPL asks of what it covers that is compiled or loaded into what
    -- is ours, which only a declaration meets.
    let gplCombinedDeclared = [ObligationOfProgram OfProgramRuntimeNotices, ObligationAttested AttestedNoFurtherRestrictions, ObligationAttested AttestedNoConflictingObligations, ObligationAttested AttestedBuildScripts]
    -- What the LGPL asks of what it covers that what is ours loads, towards an
    -- audience without our source, which only a declaration meets.
    let lgplLoadedDeclared = [ObligationOfProgram OfProgramModificationPermitted, ObligationOfProgram OfProgramRuntimeNotices, ObligationAttested AttestedNoFurtherRestrictions, ObligationAttested AttestedNoConflictingObligations, ObligationAttested AttestedBuildScripts]

    it "takes nothing for compiled in that holds no static archive, though it is linked against" $
      alone
        emptyManifest
          { manifestPackages =
              [ (static "shared-only") {packageDirect = DirectnessDirect},
                static "also-shared-only"
              ]
          }
        noInputs {oweInputsForeignSources = Map.fromList [(StorePath "/src/shared-only", ForeignSourceFiles []), (StorePath "/src/also-shared-only", ForeignSourceFiles [])]}
        `shouldBe` Left [OweProblemUnused "shared-only"]

    it "owes nothing for nothing" $
      runWithEveryPackageStaticAndHaskellOnly emptyManifest noInputs `shouldBe` Right (Obligations [])

    it "finds every static, dynamic, shipped and extra part, and what each owes" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPolicy = declaring (ObligationOfProgram OfProgramModificationPermitted : ObligationOfProgram OfProgramRuntimeNotices : gplDeclared),
            manifestPackages =
              [ static "a",
                (static "free") {packageLicenses = [ExpressionLeaf LicenseNameCC0]},
                package "l" "1" [ExpressionLeaf LicenseNameLGPL21Only],
                package "s" "2" [ExpressionLeaf LicenseNameGPL3Only],
                (package "ours" "1" []) {packageOurs = OwnershipOurs}
              ],
            manifestExtraParts = [ExtraPart "e" "3" [LicenseNameMIT] SectionEmbedded],
            manifestCopyrightHeld = Map.fromList [("ours", "Its author wrote all of it.")]
          }
        noInputs
          { oweInputsClosure = [StorePath "/nix/store/h-l-1", StorePath "/nix/store/h-s-2", StorePath "/nix/store/h-ours-1"],
            oweInputsLinked = Set.fromList [StorePath "/nix/store/h-l-1"]
          }
        `shouldBe` Right
          ( Obligations
              [ owed "a" "1" SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice],
                owed "free" "1" SectionStatic [LicenseNameCC0] [],
                (owed "l" "1" SectionDynamic [LicenseNameLGPL21Only] [ObligationShown ShownNotice, ObligationSourced SourcedSource]) {owedPartOwedTo = Map.singleton "recipients" [ObligationShown ShownNotice, ObligationSourced SourcedSource, ObligationOfProgram OfProgramModificationPermitted, ObligationOfProgram OfProgramRuntimeNotices, ObligationOfProgram OfProgramReplaceable, ObligationAttested AttestedNoFurtherRestrictions, ObligationAttested AttestedNoConflictingObligations, ObligationAttested AttestedBuildScripts]},
                (owed "s" "2" SectionShipped [LicenseNameGPL3Only] [ObligationShown ShownNotice, ObligationSourced SourcedSource]) {owedPartOwedTo = Map.singleton "recipients" gplOwed},
                OwedPart
                  { owedPartName = "e",
                    owedPartKind = PartKindOther,
                    owedPartActs = ["act"],
                    owedPartVersion = "3",
                    owedPartUse = SectionEmbedded,
                    owedPartForm = FormBoth,
                    owedPartLicenses = [LicenseNameMIT],
                    owedPartChosenFrom = Nothing,
                    owedPartSource = Nothing,
                    owedPartSources = [],
                    owedPartOwedTo = Map.singleton "recipients" [ObligationShown ShownNotice],
                    owedPartChanges = [],
                    owedPartVendored = [],
                    owedPartLaterVersions = [],
                    owedPartOverridden = []
                  }
              ]
          )

    it "ships a part in the closure that holds a shared library but that nothing distributed links against or loads" $
      alone
        emptyManifest
          { manifestPolicy = declaring gplDeclared,
            manifestPackages = [package "gpl" "1" [ExpressionLeaf LicenseNameGPL3Only]]
          }
        noInputs
          { oweInputsClosure = [StorePath "/nix/store/h-gpl-1"],
            oweInputsShared = Set.fromList [StorePath "/nix/store/h-gpl-1"],
            oweInputsObject = Set.fromList [StorePath "/nix/store/h-gpl-1"],
            oweInputsForeignSources = Map.fromList [(StorePath "/src/gpl", ForeignSourceFiles [])]
          }
        `shouldBe` Right (Obligations [(owed "gpl" "1" SectionShipped [LicenseNameGPL3Only] [ObligationShown ShownNotice, ObligationSourced SourcedSource]) {owedPartOwedTo = Map.singleton "recipients" gplOwed}])

    it "asks how a package is used that is linked against and in the closure without being loaded, saying whether it can be loaded with dlopen" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest {manifestPackages = [static "both", static "both-shared"]}
        noInputs
          { oweInputsClosure = [StorePath "/nix/store/h-both-1", StorePath "/nix/store/h-both-shared-1"],
            oweInputsShared = Set.fromList [StorePath "/nix/store/h-both-shared-1"]
          }
        `shouldBe` Left [OweProblemUndecided "both" SharedLibrariesNone, OweProblemUndecided "both-shared" SharedLibrariesHeld]

    it "takes a package that is linked against and in the closure without being loaded, and holds no static archive, for shipped, or for loaded where it holds a shared library" $
      alone
        emptyManifest {manifestPackages = [static "shipped", static "shared"]}
        noInputs
          { oweInputsClosure = [StorePath "/nix/store/h-shipped-1", StorePath "/nix/store/h-shared-1"],
            oweInputsShared = Set.fromList [StorePath "/nix/store/h-shared-1"],
            oweInputsObject = Set.fromList [StorePath "/nix/store/h-shipped-1", StorePath "/nix/store/h-shared-1"],
            oweInputsForeignSources = Map.fromList [(StorePath "/src/shipped", ForeignSourceFiles []), (StorePath "/src/shared", ForeignSourceFiles [])]
          }
        `shouldBe` Right
          ( Obligations
              [ owed "shared" "1" SectionDynamic [LicenseNameMIT] [ObligationShown ShownNotice],
                owed "shipped" "1" SectionShipped [LicenseNameMIT] [ObligationShown ShownNotice]
              ]
          )

    it "takes what is shipped for source form where its outputs hold no object code, and for both where they hold scripts beside it, as what is loaded that holds scripts, and owes what its licenses ask of that form" $
      alone
        emptyManifest
          { manifestPolicy = declaring gplDeclared,
            manifestPackages =
              [ package "scripts" "1" [ExpressionLeaf LicenseNameGPL3Only],
                package "program" "1" [ExpressionLeaf LicenseNameGPL3Only],
                package "mixed" "1" [ExpressionLeaf LicenseNameGPL3Only],
                (static "loaded") {packageLicenses = [ExpressionLeaf LicenseNameZlib]}
              ]
          }
        noInputs
          { oweInputsClosure = [StorePath "/nix/store/h-scripts-1", StorePath "/nix/store/h-program-1", StorePath "/nix/store/h-mixed-1", StorePath "/nix/store/h-loaded-1"],
            oweInputsLinked = Set.fromList [StorePath "/nix/store/h-loaded-1"],
            oweInputsObject = Set.fromList [StorePath "/nix/store/h-program-1", StorePath "/nix/store/h-mixed-1", StorePath "/nix/store/h-loaded-1"],
            oweInputsScripts = Set.fromList [StorePath "/nix/store/h-scripts-1", StorePath "/nix/store/h-mixed-1", StorePath "/nix/store/h-loaded-1"],
            oweInputsForeignSources = Map.fromList [(StorePath (Text.concat ["/src/", name]), ForeignSourceFiles []) | name <- ["scripts", "program", "mixed", "loaded"]]
          }
        `shouldBe` Right
          ( Obligations
              [ (owed "loaded" "1" SectionDynamic [LicenseNameZlib] [ObligationShown ShownNotice]) {owedPartForm = FormBoth},
                (owed "mixed" "1" SectionShipped [LicenseNameGPL3Only] [ObligationShown ShownNotice, ObligationSourced SourcedSource])
                  { owedPartForm = FormBoth,
                    owedPartOwedTo = Map.singleton "recipients" gplOwed
                  },
                (owed "program" "1" SectionShipped [LicenseNameGPL3Only] [ObligationShown ShownNotice, ObligationSourced SourcedSource]) {owedPartOwedTo = Map.singleton "recipients" gplOwed},
                (owed "scripts" "1" SectionShipped [LicenseNameGPL3Only] [ObligationShown ShownNotice])
                  { owedPartForm = FormSource,
                    owedPartOwedTo = Map.singleton "recipients" [ObligationShown ShownNotice, ObligationAttested AttestedNoFurtherRestrictions, ObligationAttested AttestedNoConflictingObligations]
                  }
              ]
          )

    it "takes the form the user's override of a part says, saying why, but not where it is the form licensure finds" $ do
      let compiledScripts = emptyPartOverride {partOverrideForm = Just (FormOverride FormObject "Its scripts are compiled to bytecode as they are installed.")}
      let inputs =
            noInputs
              { oweInputsClosure = [StorePath "/nix/store/h-compiled-scripts-1", StorePath "/nix/store/h-program-1"],
                oweInputsObject = Set.fromList [StorePath "/nix/store/h-program-1"],
                oweInputsForeignSources = Map.fromList [(StorePath (Text.concat ["/src/", name]), ForeignSourceFiles []) | name <- ["compiled-scripts", "program"]]
              }
      let manifest =
            emptyManifest
              { manifestPolicy = declaring gplDeclared,
                manifestPackages = [package "compiled-scripts" "1" [ExpressionLeaf LicenseNameGPL3Only], package "program" "1" [ExpressionLeaf LicenseNameMIT]],
                manifestParts = Map.fromList [("compiled-scripts", compiledScripts)]
              }
      alone manifest inputs
        `shouldBe` Right
          ( Obligations
              [ (owed "compiled-scripts" "1" SectionShipped [LicenseNameGPL3Only] [ObligationShown ShownNotice, ObligationSourced SourcedSource])
                  { owedPartOwedTo = Map.singleton "recipients" gplOwed,
                    owedPartLaterVersions = [],
                    owedPartOverridden = [Overridden OverriddenWhatForm (Just "Its scripts are compiled to bytecode as they are installed.")]
                  },
                owed "program" "1" SectionShipped [LicenseNameMIT] [ObligationShown ShownNotice]
              ]
          )
      alone manifest {manifestParts = Map.insert "program" emptyPartOverride {partOverrideForm = Just (FormOverride FormObject "It is a program.")} (manifestParts manifest)} inputs
        `shouldBe` Left [OweProblemFormUnneeded "program" FormObject]

    it "loads a package that is linked against, in the closure and loaded" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest {manifestPackages = [static "l"]}
        noInputs
          { oweInputsClosure = [StorePath "/nix/store/h-l-1"],
            oweInputsLinked = Set.fromList [StorePath "/nix/store/h-l-1"]
          }
        `shouldBe` Right (Obligations [owed "l" "1" SectionDynamic [LicenseNameMIT] [ObligationShown ShownNotice]])

    it "asks how a package is used that what is distributed is built with directly but that is found nowhere in it" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPackages =
              [ (package "compiler" "1" [ExpressionLeaf LicenseNameMIT]) {packageDirect = DirectnessDirect},
                package "dependency-of-a-tool" "1" [ExpressionLeaf LicenseNameMIT]
              ]
          }
        noInputs
        `shouldBe` Left [OweProblemUnused "compiler"]

    it "takes what licensure knows about the use of a package it cannot decide, but not over what it derives, nor for what nothing distributed is built with" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPackages =
              [ (cLibrary "compiler") {packageDirect = DirectnessDirect},
                (package "tool" "1" [ExpressionLeaf LicenseNameMIT]) {packageDirect = DirectnessDirect},
                static "both",
                static "both-loaded",
                package "shipped" "1" [ExpressionLeaf LicenseNameMIT],
                package "loaded" "1" [ExpressionLeaf LicenseNameMIT],
                cLibrary "built-with-elsewhere"
              ],
            manifestKnown =
              Map.fromList
                [ ("compiler", declaredNone {partOverrideUse = Just (UseOverride UseStatic "Its runtime is compiled in.")}),
                  ("tool", emptyPartOverride {partOverrideUse = Just (UseOverride UseNone "It only builds.")}),
                  ("both", emptyPartOverride {partOverrideUse = Just (UseOverride UseShipped "It is only shipped.")}),
                  ("both-loaded", emptyPartOverride {partOverrideUse = Just (UseOverride UseDynamic "It is loaded with dlopen.")}),
                  ("shipped", emptyPartOverride {partOverrideUse = Just (UseOverride UseNone "Not wrong either.")}),
                  ("loaded", emptyPartOverride {partOverrideUse = Just (UseOverride UseNone "Not wrong.")}),
                  ("built-with-elsewhere", declaredNone {partOverrideUse = Just (UseOverride UseStatic "What it generates holds its skeleton.")})
                ]
          }
        noInputs
          { oweInputsClosure = [StorePath "/nix/store/h-both-1", StorePath "/nix/store/h-both-loaded-1", StorePath "/nix/store/h-loaded-1", StorePath "/nix/store/h-shipped-1"],
            oweInputsLinked = Set.fromList [StorePath "/nix/store/h-loaded-1"]
          }
        `shouldBe` Right
          ( Obligations
              [ (owed "compiler" "1" SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice])
                  { owedPartKind = PartKindOther,
                    owedPartOverridden =
                      [ Overridden OverriddenWhatVendored (Just "Looked through."),
                        Overridden OverriddenWhatUse (Just "Its runtime is compiled in.")
                      ]
                  },
                (owed "both-loaded" "1" SectionDynamic [LicenseNameMIT] [ObligationShown ShownNotice]) {owedPartOverridden = [Overridden OverriddenWhatUse (Just "It is loaded with dlopen.")]},
                (owed "loaded" "1" SectionDynamic [LicenseNameMIT] [ObligationShown ShownNotice]) {owedPartOverridden = [Overridden OverriddenWhatUse (Just "Not wrong.")]},
                (owed "both" "1" SectionShipped [LicenseNameMIT] [ObligationShown ShownNotice]) {owedPartOverridden = [Overridden OverriddenWhatUse (Just "It is only shipped.")]},
                (owed "shipped" "1" SectionShipped [LicenseNameMIT] [ObligationShown ShownNotice]) {owedPartOverridden = [Overridden OverriddenWhatUse (Just "Not wrong either.")]}
              ]
          )

    it "asks what code of other projects a part that is not a Haskell library holds, and lists what is declared" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPolicy = declaring [ObligationOfProgram OfProgramRuntimeNotices, ObligationAttested AttestedNoFurtherRestrictions, ObligationAttested AttestedNoConflictingObligations, ObligationAttested AttestedBuildScripts],
            manifestPackages =
              [ (cLibrary "undeclared") {packageLinkedIn = LinkageLinkedIn},
                (cLibrary "declared") {packageLinkedIn = LinkageLinkedIn},
                cLibrary "loaded"
              ],
            manifestParts =
              Map.fromList
                [ ("declared", emptyPartOverride {partOverrideVendored = Just (VendoredDeclaration [VendoredCode "v" [LicenseNameCC0] Nothing] "Its third_party holds v.")}),
                  ("loaded", emptyPartOverride {partOverrideVendored = Just (VendoredDeclaration [VendoredCode "w" [LicenseNameLGPL21Only] Nothing, VendoredCode "x" [LicenseNameGPL3Only] Nothing] "Its lib holds w and x.")})
                ]
          }
        noInputs
          { oweInputsClosure = [StorePath "/nix/store/h-loaded-1"],
            oweInputsLinked = Set.fromList [StorePath "/nix/store/h-loaded-1"]
          }
        `shouldBe` Left
          [ OweProblemUnmet "loaded" (Just "w") "recipients" (Activation LicenseNameLGPL21Only "§6" (ObligationOfProgram OfProgramModificationPermitted)) (UnmetUnstated (SettingClaim ClaimPermitsModifyingOurs)),
            OweProblemUnmet "loaded" (Just "x") "recipients" (Activation LicenseNameGPL3Only "§5(c)" (ObligationOfProgram (OfProgramCombinedUnder LicenseNameGPL3Only))) (UnmetOurWorkIncompatible IncompatibilityProprietary),
            OweProblemVendoredUndeclared "undeclared"
          ]

    it "asks the code of others a part holds to name its licenses" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPackages = [cLibrary "shipped"],
            manifestParts =
              Map.fromList
                [("shipped", emptyPartOverride {partOverrideVendored = Just (VendoredDeclaration [VendoredCode "nameless" [] Nothing] "Its lib holds it.")})]
          }
        noInputs {oweInputsClosure = [StorePath "/nix/store/h-shipped-1"]}
        `shouldBe` Left [OweProblemVendoredUnlicensed "shipped" "nameless"]

    it "owes the source of a part for the code of other projects it holds, if their licenses ask for it" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPolicy = declaring [ObligationOfProgram OfProgramModificationPermitted, ObligationOfProgram OfProgramRuntimeNotices, ObligationAttested AttestedNoFurtherRestrictions, ObligationAttested AttestedNoConflictingObligations, ObligationAttested AttestedBuildScripts],
            manifestPackages = [cLibrary "loaded"],
            manifestParts =
              Map.fromList
                [("loaded", emptyPartOverride {partOverrideVendored = Just (VendoredDeclaration [VendoredCode "l" [LicenseNameLGPL21Only] Nothing] "Its lib holds l.")})]
          }
        noInputs
          { oweInputsClosure = [StorePath "/nix/store/h-loaded-1"],
            oweInputsLinked = Set.fromList [StorePath "/nix/store/h-loaded-1"]
          }
        `shouldBe` Right
          ( Obligations
              [ (owed "loaded" "1" SectionDynamic [LicenseNameMIT] [ObligationShown ShownNotice, ObligationSourced SourcedSource])
                  { owedPartKind = PartKindOther,
                    owedPartOwedTo = Map.singleton "recipients" [ObligationShown ShownNotice],
                    owedPartVendored = [OwedVendored "l" [LicenseNameLGPL21Only] [] (Map.singleton "recipients" [ObligationShown ShownNotice, ObligationSourced SourcedSource, ObligationOfProgram OfProgramModificationPermitted, ObligationOfProgram OfProgramRuntimeNotices, ObligationOfProgram OfProgramReplaceable, ObligationAttested AttestedNoFurtherRestrictions, ObligationAttested AttestedNoConflictingObligations, ObligationAttested AttestedBuildScripts])],
                    owedPartLaterVersions = [],
                    owedPartOverridden = [Overridden OverriddenWhatVendored (Just "Its lib holds l.")]
                  }
              ]
          )

    it "hands on the code of others a shipped part holds as it is, whatever its licenses, and owes its source if they ask for it" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPolicy = declaring gplDeclared,
            manifestPackages = [cLibrary "shipped"],
            manifestParts =
              Map.fromList
                [("shipped", emptyPartOverride {partOverrideVendored = Just (VendoredDeclaration [VendoredCode "g" [LicenseNameGPL3Only] Nothing] "Its lib holds g.")})]
          }
        noInputs {oweInputsClosure = [StorePath "/nix/store/h-shipped-1"]}
        `shouldBe` Right
          ( Obligations
              [ (owed "shipped" "1" SectionShipped [LicenseNameMIT] [ObligationShown ShownNotice, ObligationSourced SourcedSource])
                  { owedPartKind = PartKindOther,
                    owedPartOwedTo = Map.singleton "recipients" [ObligationShown ShownNotice],
                    owedPartVendored = [OwedVendored "g" [LicenseNameGPL3Only] [] (Map.singleton "recipients" gplOwed)],
                    owedPartLaterVersions = [],
                    owedPartOverridden = [Overridden OverriddenWhatVendored (Just "Its lib holds g.")]
                  }
              ]
          )

    it "lists the code of other projects that is declared, with what each owes" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPackages = [(cLibrary "declared") {packageLinkedIn = LinkageLinkedIn}],
            manifestParts = Map.fromList [("declared", emptyPartOverride {partOverrideVendored = Just (VendoredDeclaration [VendoredCode "v" [LicenseNameCC0] Nothing, VendoredCode "w" [LicenseNameMIT] Nothing] "Its third_party holds v and w.")})]
          }
        noInputs
        `shouldBe` Right
          ( Obligations
              [ (owed "declared" "1" SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice])
                  { owedPartKind = PartKindOther,
                    owedPartVendored = [OwedVendored "v" [LicenseNameCC0] [] Map.empty, OwedVendored "w" [LicenseNameMIT] [] (Map.singleton "recipients" [ObligationShown ShownNotice])],
                    owedPartLaterVersions = [],
                    owedPartOverridden = [Overridden OverriddenWhatVendored (Just "Its third_party holds v and w.")]
                  }
              ]
          )

    it "classifies every foreign file of a Haskell library by the most specific path, and lists the code of other projects among them, but not what is never compiled" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPackages = [static "a"],
            manifestParts =
              Map.fromList
                [ ( "a",
                    emptyPartOverride
                      { partOverrideCSources =
                          Just
                            ( CSources
                                ["cbits/", "include/", "include/"]
                                [ VendoredSources "v" [LicenseNameMIT] ["cbits/v/"],
                                  VendoredSources "w" [LicenseNameCC0] ["cbits/w.c"]
                                ]
                                ["win32/"]
                            ),
                        partOverrideReason = Just "Some of its C is vendored."
                      }
                  )
                ]
          }
        noInputs {oweInputsForeignSources = Map.fromList [(StorePath "/src/a", ForeignSourceFiles ["cbits/own.c", "cbits/v/v.c", "cbits/v/v.h", "cbits/w.c", "include/a.h", "win32/x.c"])]}
        `shouldBe` Right
          ( Obligations
              [ (owed "a" "1" SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice])
                  { owedPartVendored = [OwedVendored "v" [LicenseNameMIT] [] (Map.singleton "recipients" [ObligationShown ShownNotice]), OwedVendored "w" [LicenseNameCC0] [] Map.empty],
                    owedPartLaterVersions = [],
                    owedPartOverridden = [Overridden OverriddenWhatCSources (Just "Some of its C is vendored.")]
                  }
              ]
          )

    it "classifies every foreign file of a source by ./, less specifically than by any other path, even of one letter" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPackages = [static "a"],
            manifestParts =
              Map.fromList
                [ ( "a",
                    emptyPartOverride
                      { partOverrideCSources = Just (CSources ["./"] [VendoredSources "v" [LicenseNameMIT] ["v"]] []),
                        partOverrideReason = Just "All of its C is its own, but v."
                      }
                  )
                ]
          }
        noInputs {oweInputsForeignSources = Map.fromList [(StorePath "/src/a", ForeignSourceFiles ["a.c", "sub/b.h", "v"])]}
        `shouldBe` Right
          ( Obligations
              [ (owed "a" "1" SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice])
                  { owedPartVendored = [OwedVendored "v" [LicenseNameMIT] [] (Map.singleton "recipients" [ObligationShown ShownNotice])],
                    owedPartLaterVersions = [],
                    owedPartOverridden = [Overridden OverriddenWhatCSources (Just "All of its C is its own, but v.")]
                  }
              ]
          )

    it "reports every foreign file classified never or twice as specifically, every path of the user's that classifies nothing, and every source it cannot read" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPackages =
              [ static "a",
                (static "no-source") {packageSource = Nothing},
                static "no-cabal",
                static "no-cabal-known",
                static "several",
                static "unparseable",
                static "unparseable-known"
              ],
            manifestParts =
              Map.fromList
                [ ( "a",
                    emptyPartOverride
                      { partOverrideCSources =
                          Just
                            ( CSources
                                ["cbits/", "cbits/x/", "gone.c", "twice.c"]
                                [VendoredSources "v" [LicenseNameMIT] ["cbits/v.c", "cbits/x/x.c", "twice.c"]]
                                []
                            )
                      }
                  ),
                  ("unparseable", emptyPartOverride {partOverrideCSources = Just (CSources ["c.c"] [] [])})
                ],
            manifestKnown =
              Map.fromList
                [ ("no-cabal-known", emptyPartOverride {partOverrideCSources = Just (CSources ["c.c"] [] [])}),
                  ("unparseable-known", emptyPartOverride {partOverrideCSources = Just (CSources ["c.c"] [] [])})
                ]
          }
        noInputs
          { oweInputsForeignSources =
              Map.fromList
                [ (StorePath "/src/a", ForeignSourceFiles ["cbits/own.c", "cbits/v.c", "cbits/x/x.c", "other.c", "twice.c"]),
                  (StorePath "/src/no-cabal", ForeignSourceNoCabalFile),
                  (StorePath "/src/no-cabal-known", ForeignSourceNoCabalFile),
                  (StorePath "/src/several", ForeignSourceSeveralCabalFiles ["a.cabal", "b.cabal"]),
                  (StorePath "/src/unparseable", ForeignSourceUnparseableCabalFile),
                  (StorePath "/src/unparseable-known", ForeignSourceUnparseableCabalFile)
                ]
          }
        `shouldBe` Left
          [ OweProblemUnclassifiedCSources "a" ["other.c"],
            OweProblemCSourcesOverlap "a" "twice.c",
            OweProblemCSourcesUnmatched "a" "cbits/x/",
            OweProblemCSourcesUnmatched "a" "gone.c",
            OweProblemNoCabalFile "no-cabal",
            OweProblemNoCabalFile "no-cabal-known",
            OweProblemNoForeignSource "no-source",
            OweProblemSeveralCabalFiles "several" ["a.cabal", "b.cabal"],
            OweProblemUnparseableCabalFile "unparseable-known"
          ]

    it "reports a classification of a library that compiles nothing foreign, unless licensure knows it" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPackages = [static "user", static "known"],
            manifestParts = Map.fromList [("user", emptyPartOverride {partOverrideCSources = Just (CSources ["c.c"] [] [])})],
            manifestKnown = Map.fromList [("known", emptyPartOverride {partOverrideCSources = Just (CSources ["c.c"] [VendoredSources "v" [LicenseNameMIT] ["v/"]] [])})]
          }
        noInputs
        `shouldBe` Left [OweProblemCSourcesWithoutC "user"]

    it "takes what a user's classification says a library compiles where the root of its source holds no cabal file" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPackages = [static "no-cabal"],
            manifestParts = Map.fromList [("no-cabal", emptyPartOverride {partOverrideCSources = Just (CSources ["own.c"] [VendoredSources "v" [LicenseNameMIT] ["v/"]] [])})]
          }
        noInputs {oweInputsForeignSources = Map.fromList [(StorePath "/src/no-cabal", ForeignSourceNoCabalFile)]}
        `shouldBe` Right
          ( Obligations
              [ (owed "no-cabal" "1" SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice])
                  { owedPartVendored = [OwedVendored "v" [LicenseNameMIT] [] (Map.singleton "recipients" [ObligationShown ShownNotice])],
                    owedPartOverridden = [Overridden OverriddenWhatCSources Nothing]
                  }
              ]
          )

    it "lists only the code of other projects that licensure knows of and that a library compiles" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPackages = [static "known"],
            manifestKnown =
              Map.fromList
                [ ( "known",
                    emptyPartOverride
                      { partOverrideCSources =
                          Just
                            ( CSources
                                ["own.c", "gone.c"]
                                [ VendoredSources "v" [LicenseNameMIT] ["v/"],
                                  VendoredSources "gone" [LicenseNameMIT] ["gone/"]
                                ]
                                []
                            )
                      }
                  )
                ]
          }
        noInputs {oweInputsForeignSources = Map.fromList [(StorePath "/src/known", ForeignSourceFiles ["own.c", "v/v.c"])]}
        `shouldBe` Right
          ( Obligations
              [ (owed "known" "1" SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice])
                  { owedPartVendored = [OwedVendored "v" [LicenseNameMIT] [] (Map.singleton "recipients" [ObligationShown ShownNotice])],
                    owedPartLaterVersions = [],
                    owedPartOverridden = [Overridden OverriddenWhatCSources Nothing]
                  }
              ]
          )

    it "lists a library whose copyright is held for the code of other projects it compiles, owing nothing for itself, and nothing for one that compiles none" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPackages =
              [ (static "ours")
                  { packageOurs = OwnershipOurs,
                    packageLicenses = [ExpressionLeaf LicenseNameBSD3Clause, ExpressionLeaf LicenseNameISC]
                  },
                (package "distributed" "1" [])
                  { packageDistributed = DistributionGiven,
                    packageOurs = OwnershipOurs
                  },
                (package "distributed-known" "1" [])
                  { packageDistributed = DistributionGiven,
                    packageOurs = OwnershipOurs
                  },
                (static "plain") {packageOurs = OwnershipOurs},
                (package "unused" "1" []) {packageOurs = OwnershipOurs},
                (cLibrary "ours-c")
                  { packageOurs = OwnershipOurs,
                    packageLinkedIn = LinkageLinkedIn
                  }
              ],
            manifestParts =
              Map.fromList
                [ ("ours", emptyPartOverride {partOverrideCSources = Just (CSources ["own.c"] [VendoredSources "v" [LicenseNameMIT] ["v.c"]] [])}),
                  ("distributed", emptyPartOverride {partOverrideCSources = Just (CSources ["own.c"] [] [])}),
                  ("unused", emptyPartOverride {partOverrideCSources = Just (CSources [] [VendoredSources "u" [LicenseNameMIT] ["u.c"]] [])}),
                  ("ours-c", declaredNone)
                ],
            manifestKnown = Map.fromList [("distributed-known", emptyPartOverride {partOverrideCSources = Just (CSources ["own.c"] [] [])})],
            manifestCopyrightHeld = Map.fromList [(name, "Its author wrote all of it.") | name <- ["ours", "distributed", "distributed-known", "plain", "unused", "ours-c"]]
          }
        noInputs
          { oweInputsForeignSources =
              Map.fromList
                [ (StorePath "/src/ours", ForeignSourceFiles ["own.c", "v.c"]),
                  (StorePath "/src/distributed", ForeignSourceFiles ["own.c"]),
                  (StorePath "/src/unused", ForeignSourceFiles ["u.c"])
                ]
          }
        `shouldBe` Right
          ( Obligations
              [ (owed "ours" "1" SectionStatic [LicenseNameBSD3Clause, LicenseNameISC] [])
                  { owedPartVendored = [OwedVendored "v" [LicenseNameMIT] [] (Map.singleton "recipients" [ObligationShown ShownNotice])],
                    owedPartLaterVersions = [],
                    owedPartOverridden = [Overridden OverriddenWhatCSources Nothing]
                  }
              ]
          )

    it "holds the code of other projects a library whose copyright is held compiles to what its licenses ask of what it is compiled into" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPolicy = declaring [ObligationOfProgram OfProgramRuntimeNotices, ObligationAttested AttestedNoFurtherRestrictions, ObligationAttested AttestedNoConflictingObligations, ObligationAttested AttestedBuildScripts],
            manifestCopyrightHeld = Map.fromList [(name, "Its author wrote all of it.") | name <- ["ours", "also-ours"]],
            manifestPackages =
              [ (static "ours") {packageOurs = OwnershipOurs},
                (static "also-ours") {packageOurs = OwnershipOurs}
              ],
            manifestParts =
              Map.fromList
                [ ("ours", emptyPartOverride {partOverrideCSources = Just (CSources [] [VendoredSources "m" [LicenseNameMIT] ["m.c"]] [])}),
                  ("also-ours", emptyPartOverride {partOverrideCSources = Just (CSources [] [VendoredSources "g" [LicenseNameGPL3Only] ["g.c"]] [])})
                ]
          }
        noInputs
          { oweInputsForeignSources =
              Map.fromList
                [ (StorePath "/src/ours", ForeignSourceFiles ["m.c"]),
                  (StorePath "/src/also-ours", ForeignSourceFiles ["g.c"])
                ]
          }
        `shouldBe` Left [OweProblemUnmet "also-ours" (Just "g") "recipients" (Activation LicenseNameGPL3Only "§5(c)" (ObligationOfProgram (OfProgramCombinedUnder LicenseNameGPL3Only))) UnmetWithoutOwnSource]

    it "holds the code of other projects in what is ours to what its licenses ask in the form what is ours is in" $
      alone
        emptyManifest
          { manifestCopyrightHeld = Map.fromList [("ours", "Its author wrote all of it.")],
            manifestPackages =
              [ (package "ours" "1" [])
                  { packageOurs = OwnershipOurs,
                    packageDistributed = DistributionGiven
                  }
              ],
            manifestParts = Map.singleton "ours" emptyPartOverride {partOverrideCSources = Just (CSources [] [VendoredSources "z" [LicenseNameZlib] ["z.js"]] [])}
          }
        noInputs
          { oweInputsClosure = [StorePath "/nix/store/h-ours-1"],
            oweInputsScripts = Set.fromList [StorePath "/nix/store/h-ours-1"],
            oweInputsForeignSources = Map.singleton (StorePath "/src/ours") (ForeignSourceFiles ["z.js"])
          }
        `shouldBe` Right
          ( Obligations
              [ (owed "ours" "1" SectionStatic [] [])
                  { owedPartForm = FormSource,
                    owedPartVendored = [OwedVendored "z" [LicenseNameZlib] [] (Map.singleton "recipients" [ObligationShown ShownNotice])],
                    owedPartLaterVersions = [],
                    owedPartOverridden = [Overridden OverriddenWhatCSources Nothing]
                  }
              ]
          )

    it "lists packages of one name and version whose copyright is held as one part, built from the source of any of them, in the form of what all their outputs hold" $
      alone
        emptyManifest
          { manifestCopyrightHeld = Map.fromList [("ours", "Its author wrote all of it.")],
            manifestPackages =
              [ (package "ours" "1" [ExpressionLeaf LicenseNameMIT])
                  { packageKey = "/drv/ours-1-copy",
                    packageOutputs = [Output "out" (StorePath "/nix/store/h-ours-1-copy")],
                    packageSource = Nothing,
                    packageSourceSubdir = Nothing,
                    packageSources = [],
                    packageOurs = OwnershipOurs,
                    packageDistributed = DistributionGiven
                  },
                (package "ours" "1" [ExpressionLeaf LicenseNameMIT])
                  { packageOurs = OwnershipOurs,
                    packageDistributed = DistributionGiven
                  }
              ],
            manifestParts = Map.singleton "ours" emptyPartOverride {partOverrideCSources = Just (CSources [] [VendoredSources "z" [LicenseNameZlib] ["z.c"]] [])}
          }
        noInputs
          { oweInputsClosure = map StorePath ["/nix/store/h-ours-1", "/nix/store/h-ours-1-copy"],
            oweInputsObject = Set.fromList [StorePath "/nix/store/h-ours-1"],
            oweInputsScripts = Set.fromList [StorePath "/nix/store/h-ours-1-copy"],
            oweInputsForeignSources = Map.singleton (StorePath "/src/ours") (ForeignSourceFiles ["z.c"])
          }
        `shouldBe` Right
          ( Obligations
              [ (owed "ours" "1" SectionStatic [LicenseNameMIT] [])
                  { owedPartForm = FormBoth,
                    owedPartVendored = [OwedVendored "z" [LicenseNameZlib] [] (Map.singleton "recipients" [ObligationShown ShownNotice])],
                    owedPartLaterVersions = [],
                    owedPartOverridden = [Overridden OverriddenWhatCSources Nothing]
                  }
              ]
          )

    it "refuses packages of one name and version whose copyright is held under different licenses" $
      alone
        emptyManifest
          { manifestCopyrightHeld = Map.fromList [("ours", "Its author wrote all of it.")],
            manifestPackages =
              [ (package "ours" "1" [ExpressionLeaf LicenseNameMIT])
                  { packageOurs = OwnershipOurs,
                    packageDistributed = DistributionGiven
                  },
                (package "ours" "1" [ExpressionLeaf LicenseNameISC])
                  { packageKey = "/drv/ours-1-copy",
                    packageOutputs = [Output "out" (StorePath "/nix/store/h-ours-1-copy")],
                    packageOurs = OwnershipOurs,
                    packageDistributed = DistributionGiven
                  }
              ],
            manifestParts = Map.singleton "ours" emptyPartOverride {partOverrideCSources = Just (CSources [] [VendoredSources "m" [LicenseNameMIT] ["m.c"]] [])}
          }
        noInputs
          { oweInputsClosure = map StorePath ["/nix/store/h-ours-1", "/nix/store/h-ours-1-copy"],
            oweInputsForeignSources = Map.singleton (StorePath "/src/ours") (ForeignSourceFiles ["m.c"])
          }
        `shouldBe` Left [OweProblemMembersDiffer "ours" "1"]

    it "keeps what licensure knows of a part that the user's entry for it says nothing of" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPackages = [(package "tool" "1" [ExpressionLeaf LicenseNameGPL3Only]) {packageDirect = DirectnessDirect}],
            manifestParts =
              Map.singleton
                "tool"
                emptyPartOverride
                  { partOverrideLicenses = Just [LicenseNameMIT],
                    partOverrideReason = Just "It is MIT."
                  },
            manifestKnown = Map.singleton "tool" emptyPartOverride {partOverrideUse = Just (UseOverride UseStatic "Its runtime is compiled in.")}
          }
        noInputs
        `shouldBe` Right
          ( Obligations
              [ (owed "tool" "1" SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice])
                  { owedPartOverridden =
                      [ Overridden OverriddenWhatLicenses (Just "It is MIT."),
                        Overridden OverriddenWhatUse (Just "Its runtime is compiled in.")
                      ]
                  }
              ]
          )

    it "takes the choice licensure knows of a part whose user's entry says no choice" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPolicy = declaring gplDeclared,
            manifestPackages = [package "dual" "1" [ExpressionOr (ExpressionLeaf LicenseNameMIT) (ExpressionLeaf LicenseNameGPL3Only :| [])]],
            manifestParts = Map.singleton "dual" emptyPartOverride {partOverrideVersions = Just ["1"]},
            manifestKnown = Map.singleton "dual" emptyPartOverride {partOverrideChoice = Just (ChoiceOverride [LicenseNameGPL3Only] "It is taken under the GPL.")}
          }
        noInputs {oweInputsClosure = [StorePath "/nix/store/h-dual-1"]}
        `shouldBe` Right
          ( Obligations
              [ OwedPart
                  { owedPartName = "dual",
                    owedPartKind = PartKindHaskell,
                    owedPartActs = ["act"],
                    owedPartVersion = "1",
                    owedPartUse = SectionShipped,
                    owedPartForm = FormObject,
                    owedPartLicenses = [LicenseNameGPL3Only],
                    owedPartChosenFrom = Just (ExpressionOr (ExpressionLeaf LicenseNameMIT) (ExpressionLeaf LicenseNameGPL3Only :| [])),
                    owedPartSource = Just (StorePath "/src/dual"),
                    owedPartSources = [StoreSource (StorePath "/src/dual") Nothing Nothing],
                    owedPartOwedTo = Map.singleton "recipients" [ObligationShown ShownNotice, ObligationSourced SourcedSource, ObligationAttested AttestedNoFurtherRestrictions, ObligationAttested AttestedNoConflictingObligations, ObligationAttested AttestedBuildScripts],
                    owedPartChanges = [],
                    owedPartVendored = [],
                    owedPartLaterVersions = [],
                    owedPartOverridden = [Overridden OverriddenWhatChoice (Just "It is taken under the GPL.")]
                  }
              ]
          )

    it "holds the code of others in what is ours in object form where its outputs hold object code, or nothing it can tell, and in both where they hold scripts too" $
      alone
        emptyManifest
          { manifestCopyrightHeld = Map.fromList [(name, "Its author wrote all of it.") | name <- ["both", "neither", "object"]],
            manifestPackages =
              [ (package name "1" [])
                  { packageOurs = OwnershipOurs,
                    packageDistributed = DistributionGiven
                  }
              | name <- ["both", "neither", "object"]
              ],
            manifestParts = Map.fromList [(name, emptyPartOverride {partOverrideCSources = Just (CSources [] [VendoredSources "m" [LicenseNameMIT] ["m.c"]] [])}) | name <- ["both", "neither", "object"]]
          }
        noInputs
          { oweInputsClosure = map StorePath ["/nix/store/h-both-1", "/nix/store/h-neither-1", "/nix/store/h-object-1"],
            oweInputsObject = Set.fromList (map StorePath ["/nix/store/h-both-1", "/nix/store/h-object-1"]),
            oweInputsScripts = Set.fromList [StorePath "/nix/store/h-both-1"],
            oweInputsForeignSources = Map.fromList [(StorePath (Text.concat ["/src/", name]), ForeignSourceFiles ["m.c"]) | name <- ["both", "neither", "object"]]
          }
        `shouldBe` Right
          ( Obligations
              [ OwedPart
                  { owedPartName = "both",
                    owedPartKind = PartKindHaskell,
                    owedPartActs = ["act"],
                    owedPartVersion = "1",
                    owedPartUse = SectionStatic,
                    owedPartForm = FormBoth,
                    owedPartLicenses = [],
                    owedPartChosenFrom = Nothing,
                    owedPartSource = Just (StorePath "/src/both"),
                    owedPartSources = [StoreSource (StorePath "/src/both") Nothing Nothing],
                    owedPartOwedTo = Map.empty,
                    owedPartChanges = [],
                    owedPartVendored = [OwedVendored "m" [LicenseNameMIT] [] (Map.singleton "recipients" [ObligationShown ShownNotice])],
                    owedPartLaterVersions = [],
                    owedPartOverridden = [Overridden OverriddenWhatCSources Nothing]
                  },
                OwedPart
                  { owedPartName = "neither",
                    owedPartKind = PartKindHaskell,
                    owedPartActs = ["act"],
                    owedPartVersion = "1",
                    owedPartUse = SectionStatic,
                    owedPartForm = FormObject,
                    owedPartLicenses = [],
                    owedPartChosenFrom = Nothing,
                    owedPartSource = Just (StorePath "/src/neither"),
                    owedPartSources = [StoreSource (StorePath "/src/neither") Nothing Nothing],
                    owedPartOwedTo = Map.empty,
                    owedPartChanges = [],
                    owedPartVendored = [OwedVendored "m" [LicenseNameMIT] [] (Map.singleton "recipients" [ObligationShown ShownNotice])],
                    owedPartLaterVersions = [],
                    owedPartOverridden = [Overridden OverriddenWhatCSources Nothing]
                  },
                OwedPart
                  { owedPartName = "object",
                    owedPartKind = PartKindHaskell,
                    owedPartActs = ["act"],
                    owedPartVersion = "1",
                    owedPartUse = SectionStatic,
                    owedPartForm = FormObject,
                    owedPartLicenses = [],
                    owedPartChosenFrom = Nothing,
                    owedPartSource = Just (StorePath "/src/object"),
                    owedPartSources = [StoreSource (StorePath "/src/object") Nothing Nothing],
                    owedPartOwedTo = Map.empty,
                    owedPartChanges = [],
                    owedPartVendored = [OwedVendored "m" [LicenseNameMIT] [] (Map.singleton "recipients" [ObligationShown ShownNotice])],
                    owedPartLaterVersions = [],
                    owedPartOverridden = [Overridden OverriddenWhatCSources Nothing]
                  }
              ]
          )

    it "lists a distributed package that isOurs does not claim as shipped, whatever loads it" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPolicy = declaring gplDeclared,
            manifestPackages =
              [ (package "git" "1" [ExpressionLeaf LicenseNameGPL3Only])
                  { packageDistributed = DistributionGiven,
                    packageLinkedIn = LinkageLinkedIn
                  }
              ]
          }
        noInputs
          { oweInputsClosure = [StorePath "/nix/store/h-git-1"],
            oweInputsLinked = Set.fromList [StorePath "/nix/store/h-git-1"]
          }
        `shouldBe` Right (Obligations [(owed "git" "1" SectionShipped [LicenseNameGPL3Only] [ObligationShown ShownNotice, ObligationSourced SourcedSource]) {owedPartOwedTo = Map.singleton "recipients" gplOwed}])

    it "ships beside a program of others an act gives what only it loads or compiles in, owing what a copy of it owes, but combines with what is ours what that loads too" $ do
      let app = package "app" "1" []
      let tool = package "tool" "1" [ExpressionLeaf LicenseNameGPL2Only]
      let gpl = package "gpl" "1" [ExpressionLeaf LicenseNameGPL2Only]
      let compiled = package "compiled" "1" [ExpressionLeaf LicenseNameGPL2Only]
      let outputOf :: Package -> StorePath
          outputOf part = StorePath (Text.concat ["/nix/store/h-", unPartName (packageName part), "-1"])
      let closure = map outputOf [app, tool, gpl]
      let owedWhereAppLoads :: [Obligation] -> [Package] -> Either [OweProblem] Obligations
          owedWhereAppLoads declared appLoads =
            let manifest =
                  emptyManifest
                    { manifestPolicy = declaring declared,
                      manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
                      manifestPackages =
                        [ app
                            { packageOurs = OwnershipOurs,
                              packageDistributed = DistributionGiven,
                              packageLinksAgainst = map packageKey appLoads
                            },
                          tool
                            { packageDistributed = DistributionGiven,
                              packageLinksAgainst = [packageKey gpl, packageKey compiled]
                            },
                          gpl,
                          compiled
                        ]
                    }
                act =
                  Act
                    { actRoots = [packageKey app, packageKey tool],
                      actDelivery = DeliveryCopies,
                      actTo = "recipients" :| [],
                      actFound = map packageKey [app, tool, gpl, compiled],
                      actExtraRoots = [],
                      actParts = Map.empty,
                      actClosure = StorePath "/nix/store/h-closure",
                      actGenerated = [],
                      actHandsOn = HandsOnClosure
                    }
                loads = Map.fromList [(outputOf app, Set.fromList (map outputOf appLoads)), (outputOf tool, Set.singleton (outputOf gpl))]
                view = actView manifest (withEveryPackageStaticAndHaskellOnly manifest noInputs {oweInputsClosure = closure}) loads "act" act closure []
             in obligationsOf [view]
      let gplShipped = [ObligationShown ShownNotice, ObligationSourced SourcedSource] ++ gplDeclared
      owedWhereAppLoads gplDeclared []
        `shouldBe` Right
          ( Obligations
              [ (owed "compiled" "1" SectionShipped [LicenseNameGPL2Only] []) {owedPartOwedTo = Map.singleton "recipients" gplShipped},
                (owed "gpl" "1" SectionShipped [LicenseNameGPL2Only] []) {owedPartOwedTo = Map.singleton "recipients" gplShipped},
                (owed "tool" "1" SectionShipped [LicenseNameGPL2Only] []) {owedPartOwedTo = Map.singleton "recipients" gplShipped}
              ]
          )
      owedWhereAppLoads (ObligationOfProgram OfProgramRuntimeNotices : gplDeclared) [gpl]
        `shouldBe` Left [OweProblemUnmet "gpl" Nothing "recipients" (Activation LicenseNameGPL2Only "§2(b)" (ObligationOfProgram (OfProgramCombinedUnder LicenseNameGPL2Only))) (UnmetOurWorkIncompatible IncompatibilityProprietary)]

    it "owes nothing for handing on what an act that hands on only what it gives leaves its audiences to fetch from elsewhere, but still combines with what is ours what that loads, and hands on what is compiled into what it gives" $ do
      let app = package "app" "1" []
      let compiled = package "compiled" "1" [ExpressionLeaf LicenseNameMIT]
      let lgpl = package "lgpl" "1" [ExpressionLeaf LicenseNameLGPL21Only]
      let gpl = package "gpl" "1" [ExpressionLeaf LicenseNameGPL2Only]
      let program = (cLibrary "program") {packageLicenses = [ExpressionLeaf LicenseNameGPL3Only]}
      let outputOf :: Package -> StorePath
          outputOf part = StorePath (Text.concat ["/nix/store/h-", unPartName (packageName part), "-1"])
      let unknown = StorePath "/nix/store/h-unknown-1"
      let owedWhereAppLoads :: [Obligation] -> [Package] -> Either [OweProblem] Obligations
          owedWhereAppLoads declared appLoads =
            let closure = unknown : map outputOf ([app, program] ++ appLoads)
                manifest =
                  emptyManifest
                    { manifestPolicy = declaring declared,
                      manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
                      manifestPackages =
                        [ app
                            { packageOurs = OwnershipOurs,
                              packageDistributed = DistributionGiven,
                              packageLinksAgainst = map packageKey (compiled : appLoads)
                            },
                          compiled,
                          program
                        ]
                          ++ appLoads
                    }
                act =
                  Act
                    { actRoots = [packageKey app],
                      actDelivery = DeliveryCopies,
                      actTo = "recipients" :| [],
                      actFound = map packageKey ([app, compiled, program] ++ appLoads),
                      actExtraRoots = [],
                      actParts = Map.empty,
                      actClosure = StorePath "/nix/store/h-closure",
                      actGenerated = [],
                      actHandsOn = HandsOnGiven
                    }
                loads = Map.singleton (outputOf app) (Set.fromList (map outputOf appLoads))
                view = actView manifest (withEveryPackageStaticAndHaskellOnly manifest noInputs {oweInputsClosure = closure}) loads "act" act closure []
             in obligationsOf [view]
      let lgplCombined = [ObligationOfProgram OfProgramModificationPermitted, ObligationOfProgram OfProgramRuntimeNotices, ObligationAttested AttestedNoFurtherRestrictions, ObligationAttested AttestedNoConflictingObligations]
      owedWhereAppLoads lgplCombined [lgpl]
        `shouldBe` Right
          ( Obligations
              [ owed "compiled" "1" SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice],
                (owed "lgpl" "1" SectionDynamic [LicenseNameLGPL21Only] []) {owedPartOwedTo = Map.singleton "recipients" [ObligationOfProgram OfProgramModificationPermitted, ObligationOfProgram OfProgramRuntimeNotices, ObligationOfProgram OfProgramReplaceable, ObligationAttested AttestedNoFurtherRestrictions, ObligationAttested AttestedNoConflictingObligations]}
              ]
          )
      owedWhereAppLoads lgplCombined [lgpl, gpl]
        `shouldBe` Left [OweProblemUnmet "gpl" Nothing "recipients" (Activation LicenseNameGPL2Only "§2(b)" (ObligationOfProgram (OfProgramCombinedUnder LicenseNameGPL2Only))) (UnmetOurWorkIncompatible IncompatibilityProprietary)]

    it "hands on what is compiled into a program of others that an act that hands on only what it gives gives, and what of ours what is ours loads, but not what is compiled into one its audiences fetch, nor a tool they fetch, nor what it is built with that is shipped elsewhere, and owes for the code of others what it loads holds only what combines with what is ours" $ do
      let app = package "app" "1" []
      let given = package "given" "1" [ExpressionLeaf LicenseNameGPL3Only]
      let givenStatic = package "given-static" "1" [ExpressionLeaf LicenseNameMIT]
      let fetched = package "fetched" "1" [ExpressionLeaf LicenseNameGPL3Only]
      let fetchedStatic = package "fetched-static" "1" [ExpressionLeaf LicenseNameMIT]
      let tool = package "tool" "1" [ExpressionLeaf LicenseNameMIT]
      let loaded = cLibrary "loaded"
      let ourLibrary = (package "our-library" "1" [ExpressionLeaf LicenseNameMIT]) {packageOurs = OwnershipOurs}
      let interpreter = package "interpreter" "1" [ExpressionLeaf LicenseNameGPL3Only]
      let outputOf :: Package -> StorePath
          outputOf part = StorePath (Text.concat ["/nix/store/h-", unPartName (packageName part), "-1"])
      let closure = map outputOf [app, given, fetched, tool, loaded, ourLibrary]
      let manifest =
            emptyManifest
              { manifestPolicy = declaring (ObligationOfProgram OfProgramModificationPermitted : ObligationOfProgram OfProgramRuntimeNotices : gplDeclared),
                manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
                manifestPackages =
                  [ app
                      { packageOurs = OwnershipOurs,
                        packageDistributed = DistributionGiven,
                        packageLinksAgainst = [packageKey loaded, packageKey ourLibrary],
                        packageBuiltWith = [packageKey interpreter]
                      },
                    given
                      { packageDistributed = DistributionGiven,
                        packageLinksAgainst = [packageKey givenStatic]
                      },
                    givenStatic,
                    fetched {packageLinksAgainst = [packageKey fetchedStatic]},
                    fetchedStatic,
                    tool,
                    loaded,
                    ourLibrary,
                    interpreter
                  ],
                manifestToolsOnly = [packageKey tool],
                manifestKnown = Map.fromList [("interpreter", emptyPartOverride {partOverrideUse = Just (UseOverride UseShipped "It runs what links against it.")})],
                manifestParts =
                  Map.fromList
                    [("loaded", emptyPartOverride {partOverrideVendored = Just (VendoredDeclaration [VendoredCode "l" [LicenseNameLGPL21Only] Nothing] "Its lib holds l.")})]
              }
      let act =
            Act
              { actRoots = [packageKey app, packageKey given],
                actDelivery = DeliveryCopies,
                actTo = "recipients" :| [],
                actFound = map packageKey [app, given, givenStatic, fetched, fetchedStatic, tool, loaded, ourLibrary, interpreter],
                actExtraRoots = [],
                actParts = Map.empty,
                actClosure = StorePath "/nix/store/h-closure",
                actGenerated = [],
                actHandsOn = HandsOnGiven
              }
      let loads = Map.singleton (outputOf app) (Set.fromList [outputOf loaded, outputOf ourLibrary])
      obligationsOf [actView manifest (withEveryPackageStaticAndHaskellOnly manifest noInputs {oweInputsClosure = closure}) loads "act" act closure []]
        `shouldBe` Right
          ( Obligations
              [ (owed "loaded" "1" SectionDynamic [LicenseNameMIT] [])
                  { owedPartKind = PartKindOther,
                    owedPartVendored = [OwedVendored "l" [LicenseNameLGPL21Only] [] (Map.singleton "recipients" [ObligationOfProgram OfProgramModificationPermitted, ObligationOfProgram OfProgramRuntimeNotices, ObligationOfProgram OfProgramReplaceable, ObligationAttested AttestedNoFurtherRestrictions, ObligationAttested AttestedNoConflictingObligations])],
                    owedPartOverridden = [Overridden OverriddenWhatVendored (Just "Its lib holds l.")]
                  },
                owed "our-library" "1" SectionDynamic [LicenseNameMIT] [ObligationShown ShownNotice],
                (owed "given" "1" SectionShipped [LicenseNameGPL3Only] []) {owedPartOwedTo = Map.singleton "recipients" gplOwed},
                owed "given-static" "1" SectionShipped [LicenseNameMIT] [ObligationShown ShownNotice]
              ]
          )

    it "refuses what an act that hands on only what it gives leaves its audiences to fetch from elsewhere, but what is ours loads, where no one has looked for the code of others it holds, as that code combines with what is ours" $ do
      let app = package "app" "1" []
      let undeclared = cLibrary "undeclared"
      let outputOf :: Package -> StorePath
          outputOf part = StorePath (Text.concat ["/nix/store/h-", unPartName (packageName part), "-1"])
      let closure = map outputOf [app, undeclared]
      let manifest =
            emptyManifest
              { manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
                manifestPackages =
                  [ app
                      { packageOurs = OwnershipOurs,
                        packageDistributed = DistributionGiven,
                        packageLinksAgainst = [packageKey undeclared]
                      },
                    undeclared
                  ]
              }
      let act =
            Act
              { actRoots = [packageKey app],
                actDelivery = DeliveryCopies,
                actTo = "recipients" :| [],
                actFound = map packageKey [app, undeclared],
                actExtraRoots = [],
                actParts = Map.empty,
                actClosure = StorePath "/nix/store/h-closure",
                actGenerated = [],
                actHandsOn = HandsOnGiven
              }
      let loads = Map.singleton (outputOf app) (Set.fromList [outputOf undeclared])
      obligationsOf [actView manifest (withEveryPackageStaticAndHaskellOnly manifest noInputs {oweInputsClosure = closure}) loads "act" act closure []]
        `shouldBe` Left [OweProblemVendoredUndeclared "undeclared"]

    it "takes what is ours to be offered under the licenses of what of ours an act gives, whatever the licenses of a program of others it gives" $
      fmap
        (\obligations -> [(owedPartName part, owedPartUse part) | part <- unObligations obligations])
        ( runWithEveryPackageStaticAndHaskellOnly
            emptyManifest
              { manifestAudiences = Map.singleton "recipients" recipients {audienceOwnSource = OwnSourceReceived},
                manifestPolicy = declaring (ObligationOfProgram OfProgramRuntimeNotices : gplDeclared),
                manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
                manifestPackages =
                  [ (package "app" "1" [ExpressionLeaf LicenseNameMIT])
                      { packageOurs = OwnershipOurs,
                        packageDistributed = DistributionGiven
                      },
                    (package "tool" "1" [ExpressionLeaf LicenseNameApache2]) {packageDistributed = DistributionGiven},
                    package "gpl" "1" [ExpressionLeaf LicenseNameGPL2Only]
                  ]
              }
            noInputs
              { oweInputsClosure = map StorePath ["/nix/store/h-app-1", "/nix/store/h-tool-1", "/nix/store/h-gpl-1"],
                oweInputsLinked = Set.fromList [StorePath "/nix/store/h-gpl-1"]
              }
        )
        `shouldBe` Right [("gpl", SectionDynamic), ("tool", SectionShipped)]

    it "finds the code a Haskell library vendors, and records the overrides of its licenses" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPackages = [static "a"],
            manifestParts =
              Map.fromList
                [ ( "a",
                    emptyPartOverride
                      { partOverrideLicenses = Just [LicenseNameMIT],
                        partOverrideCSources = Just (CSources [] [VendoredSources "v" [LicenseNameMIT] ["v/"], VendoredSources "w" [LicenseNameCC0] ["w/"]] []),
                        partOverrideReason = Just "Its C is all vendored."
                      }
                  )
                ]
          }
        noInputs {oweInputsForeignSources = Map.fromList [(StorePath "/src/a", ForeignSourceFiles ["v/v.c", "w/w.c"])]}
        `shouldBe` Right
          ( Obligations
              [ (owed "a" "1" SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice])
                  { owedPartVendored = [OwedVendored "v" [LicenseNameMIT] [] (Map.singleton "recipients" [ObligationShown ShownNotice]), OwedVendored "w" [LicenseNameCC0] [] Map.empty],
                    owedPartLaterVersions = [],
                    owedPartOverridden =
                      [ Overridden OverriddenWhatLicenses (Just "Its C is all vendored."),
                        Overridden OverriddenWhatCSources (Just "Its C is all vendored.")
                      ]
                  }
              ]
          )

    it "applies an override of the licenses and of the obligations, saying why" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPolicy = declaring [ObligationAttested AttestedNoFurtherRestrictions, ObligationAttested AttestedNoConflictingObligations],
            manifestPackages = [package "s" "1" [ExpressionLeaf (LicenseNameOther "unfree")]],
            manifestParts =
              Map.fromList
                [ ( "s",
                    emptyPartOverride
                      { partOverrideLicenses = Just [LicenseNameGPL2Only],
                        partOverrideObligations = Just (ObligationsOverride Nothing (Just Waived) Nothing "The source is offered in writing."),
                        partOverrideReason = Just "Its library is GPL-2.0-only."
                      }
                  )
                ]
          }
        noInputs {oweInputsClosure = [StorePath "/nix/store/h-s-1"]}
        `shouldBe` Right
          ( Obligations
              [ (owed "s" "1" SectionShipped [LicenseNameGPL2Only] [ObligationShown ShownNotice])
                  { owedPartOwedTo = Map.singleton "recipients" [ObligationShown ShownNotice, ObligationAttested AttestedNoFurtherRestrictions, ObligationAttested AttestedNoConflictingObligations],
                    owedPartLaterVersions = [],
                    owedPartOverridden =
                      [ Overridden OverriddenWhatLicenses (Just "Its library is GPL-2.0-only."),
                        Overridden OverriddenWhatObligationsSource (Just "The source is offered in writing.")
                      ]
                  }
              ]
          )

    it "applies an override only to the versions and outputs it is about" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPackages =
              [ package "versioned" "1" [ExpressionLeaf (LicenseNameOther "unfree-v1")],
                package "versioned" "2" [ExpressionLeaf (LicenseNameOther "unfree-v2")],
                (package "library" "1" [ExpressionLeaf (LicenseNameOther "unfree-l1")])
                  { packageOutputs =
                      [ Output "out" (StorePath "/nix/store/h-library-1"),
                        Output "bin" (StorePath "/nix/store/h-library-1-bin")
                      ]
                  },
                (package "library" "2" [ExpressionLeaf (LicenseNameOther "unfree-l2")])
                  { packageOutputs =
                      [ Output "out" (StorePath "/nix/store/h-library-2"),
                        Output "bin" (StorePath "/nix/store/h-library-2-bin")
                      ]
                  }
              ],
            manifestKnown =
              Map.fromList
                [ ( "versioned",
                    emptyPartOverride
                      { partOverrideVersions = Just ["1"],
                        partOverrideLicenses = Just [LicenseNameMIT]
                      }
                  ),
                  ( "library",
                    emptyPartOverride
                      { partOverrideOnlyOutputs = Just ["out"],
                        partOverrideLicenses = Just [LicenseNameMIT]
                      }
                  )
                ]
          }
        noInputs
          { oweInputsClosure =
              [ StorePath "/nix/store/h-versioned-1",
                StorePath "/nix/store/h-versioned-2",
                StorePath "/nix/store/h-library-1",
                StorePath "/nix/store/h-library-2",
                StorePath "/nix/store/h-library-2-bin"
              ]
          }
        `shouldBe` Left
          [ OweProblemForbidden "library" Nothing "recipients" (LicenseNameOther "unfree-l2") (ActRun :| [ActConvey]),
            OweProblemForbidden "versioned" Nothing "recipients" (LicenseNameOther "unfree-v2") (ActRun :| [ActConvey])
          ]

    it "applies an override about some outputs to a part where no other output of it is in the closure, though another part of that name and version, used another way, has one there" $ do
      let shipped =
            (cLibrary "xz")
              { packageKey = "/drv/xz-shipped",
                packageDistributed = DistributionGiven,
                packageOutputs = [Output "bin" (StorePath "/nix/store/h-xz-1-bin"), Output "out" (StorePath "/nix/store/h-xz-1")]
              }
      let loaded =
            (cLibrary "xz")
              { packageKey = "/drv/xz-loaded",
                packageOutputs = [Output "bin" (StorePath "/nix/store/h-other-xz-1-bin"), Output "out" (StorePath "/nix/store/h-other-xz-1")]
              }
      let manifest =
            emptyManifest
              { manifestPackages = [shipped, loaded],
                manifestParts =
                  Map.singleton
                    "xz"
                    emptyPartOverride
                      { partOverrideOnlyOutputs = Just ["out"],
                        partOverrideLicenses = Just [LicenseNameISC],
                        partOverrideReason = Just "Its library is ISC."
                      },
                manifestKnown = Map.singleton "xz" declaredNone
              }
      runWithEveryPackageStaticAndHaskellOnly
        manifest
        noInputs
          { oweInputsClosure = [StorePath "/nix/store/h-xz-1-bin", StorePath "/nix/store/h-xz-1", StorePath "/nix/store/h-other-xz-1"],
            oweInputsLinked = Set.singleton (StorePath "/nix/store/h-other-xz-1")
          }
        `shouldBe` Right
          ( Obligations
              [ (owed "xz" "1" SectionDynamic [LicenseNameISC] [ObligationShown ShownNotice])
                  { owedPartKind = PartKindOther,
                    owedPartOverridden =
                      [ Overridden OverriddenWhatLicenses (Just "Its library is ISC."),
                        Overridden OverriddenWhatVendored (Just "Looked through.")
                      ]
                  },
                (owed "xz" "1" SectionShipped [LicenseNameMIT] [ObligationShown ShownNotice])
                  { owedPartKind = PartKindOther,
                    owedPartOverridden = [Overridden OverriddenWhatVendored (Just "Looked through.")]
                  }
              ]
          )

    it "applies an override about some outputs to no package of the part where another output of the part is in the closure, whichever package holds it" $ do
      let lib =
            (cLibrary "foo")
              { packageKey = "/drv/foo-lib",
                packageOutputs = [Output "lib" (StorePath "/nix/store/h-foo-1-lib")]
              }
      let bin =
            (cLibrary "foo")
              { packageKey = "/drv/foo-bin",
                packageOutputs = [Output "bin" (StorePath "/nix/store/h-foo-1-bin")]
              }
      let manifest =
            emptyManifest
              { manifestParts =
                  Map.singleton
                    "foo"
                    declaredNone
                      { partOverrideOnlyOutputs = Just ["lib"],
                        partOverrideObligations = Just (ObligationsOverride (Just Waived) Nothing Nothing "Its library shows no notice.")
                      }
              }
      let inputs = noInputs {oweInputsClosure = [StorePath "/nix/store/h-foo-1-lib", StorePath "/nix/store/h-foo-1-bin"]}
      runWithEveryPackageStaticAndHaskellOnly manifest {manifestPackages = [lib, bin]} inputs
        `shouldBe` Left [OweProblemVendoredUndeclared "foo", OweProblemStale "foo"]
      runWithEveryPackageStaticAndHaskellOnly manifest {manifestPackages = [bin, lib]} inputs
        `shouldBe` Left [OweProblemVendoredUndeclared "foo", OweProblemStale "foo"]

    it "reports an override of the user's that is about no version or output found" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPackages = [package "s" "1" [ExpressionLeaf (LicenseNameOther "unfree")]],
            manifestParts =
              Map.fromList
                [ ( "s",
                    emptyPartOverride
                      { partOverrideVersions = Just ["2"],
                        partOverrideLicenses = Just [LicenseNameMIT]
                      }
                  ),
                  ( "e",
                    emptyPartOverride
                      { partOverrideVersions = Just ["1"],
                        partOverrideForm = Just (FormOverride FormObject "Only its compiled form is embedded.")
                      }
                  ),
                  ("f", emptyPartOverride {partOverrideVersions = Just ["2"]})
                ],
            manifestExtraParts = [ExtraPart "e" "1" [LicenseNameMIT] SectionEmbedded, ExtraPart "f" "1" [LicenseNameMIT] SectionEmbedded]
          }
        noInputs {oweInputsClosure = [StorePath "/nix/store/h-s-1"]}
        `shouldBe` Left [OweProblemForbidden "s" Nothing "recipients" (LicenseNameOther "unfree") (ActRun :| [ActConvey]), OweProblemStale "f", OweProblemStale "s"]

    it "reports what the user's entry of an extra part says that an extra part does not take, unless a package of its name is found" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPackages = [package "both" "1" [ExpressionLeaf LicenseNameMIT]],
            manifestParts =
              Map.fromList
                [ ( "bulma",
                    emptyPartOverride
                      { partOverrideOnlyOutputs = Just ["out"],
                        partOverrideLicenses = Just [LicenseNameGPL3Only],
                        partOverrideChoice = Just (ChoiceOverride [LicenseNameMIT] "MIT."),
                        partOverrideUse = Just (UseOverride UseStatic "It is compiled in."),
                        partOverrideForm = Just (FormOverride FormObject "Only its compiled form is embedded.")
                      }
                  ),
                  ("other", emptyPartOverride {partOverrideUse = Just (UseOverride UseStatic "It is compiled in.")}),
                  ("both", emptyPartOverride {partOverrideLicenses = Just [LicenseNameISC]})
                ],
            manifestExtraParts =
              [ ExtraPart "bulma" "1.0.4" [LicenseNameMIT] SectionEmbedded,
                ExtraPart "other" "1" [LicenseNameMIT] SectionEmbedded,
                ExtraPart "both" "2" [LicenseNameMIT] SectionEmbedded
              ]
          }
        noInputs {oweInputsClosure = [StorePath "/nix/store/h-both-1"]}
        `shouldBe` Left
          [ OweProblemNotForExtraPart "bulma" ("onlyOutputs" :| ["licenses", "choice", "use"]),
            OweProblemNotForExtraPart "other" ("use" :| [])
          ]

    it "takes what licensure knows where the user overrides nothing, and each thing the user says of a part over what licensure knows of it" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPolicy = declaring gplDeclared,
            manifestPackages =
              [ package "k" "1" [ExpressionLeaf (LicenseNameOther "unfree")],
                package "u" "1" [ExpressionLeaf (LicenseNameOther "unfree")]
              ],
            manifestParts = Map.fromList [("u", emptyPartOverride {partOverrideLicenses = Just [LicenseNameGPL3Only]})],
            manifestKnown =
              Map.fromList
                [ ( "k",
                    emptyPartOverride
                      { partOverrideLicenses = Just [LicenseNameGPL2Only],
                        partOverrideReason = Just "k reason"
                      }
                  ),
                  ( "u",
                    emptyPartOverride
                      { partOverrideLicenses = Just [LicenseNameMIT],
                        partOverrideObligations = Just (ObligationsOverride (Just Waived) (Just Waived) Nothing "u reason")
                      }
                  )
                ]
          }
        noInputs {oweInputsClosure = [StorePath "/nix/store/h-k-1", StorePath "/nix/store/h-u-1"]}
        `shouldBe` Right
          ( Obligations
              [ (owed "k" "1" SectionShipped [LicenseNameGPL2Only] [ObligationShown ShownNotice, ObligationSourced SourcedSource])
                  { owedPartOwedTo = Map.singleton "recipients" gplOwed,
                    owedPartLaterVersions = [],
                    owedPartOverridden = [Overridden OverriddenWhatLicenses (Just "k reason")]
                  },
                (owed "u" "1" SectionShipped [LicenseNameGPL3Only] [ObligationShown ShownNotice, ObligationSourced SourcedSource])
                  { owedPartOwedTo = Map.singleton "recipients" [ObligationAttested AttestedNoFurtherRestrictions, ObligationAttested AttestedNoConflictingObligations],
                    owedPartLaterVersions = [],
                    owedPartOverridden =
                      [ Overridden OverriddenWhatLicenses Nothing,
                        Overridden OverriddenWhatObligationsNotice (Just "u reason"),
                        Overridden OverriddenWhatObligationsSource (Just "u reason")
                      ]
                  }
              ]
          )

    it "never reports what licensure knows as stale" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPackages = [package "runtime" "1" [ExpressionLeaf LicenseNameMIT]],
            manifestKnown =
              Map.fromList
                [ ("absent", emptyPartOverride {partOverrideLicenses = Just [LicenseNameMIT]}),
                  ("runtime", emptyPartOverride {partOverrideCSources = Just (CSources [] [] [])})
                ]
          }
        noInputs {oweInputsClosure = [StorePath "/nix/store/h-runtime-1"]}
        `shouldBe` Right (Obligations [(owed "runtime" "1" SectionShipped [LicenseNameMIT] [ObligationShown ShownNotice]) {owedPartOverridden = [Overridden OverriddenWhatCSources Nothing]}])

    it "takes the source of a package from another of the same name and version that only copies its outputs" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPolicy = declaring gplDeclared,
            manifestPackages =
              [ (package "s" "1" [ExpressionLeaf LicenseNameGPL3Only]) {packageSources = [StoreSource (StorePath "/src/s") Nothing Nothing, StoreSource (StorePath "/patch/s") Nothing Nothing]},
                (package "s" "1" [ExpressionLeaf LicenseNameGPL3Only])
                  { packageSource = Nothing,
                    packageSources = [],
                    packageChanges = [],
                    packageOutputs = [Output "out" (StorePath "/nix/store/h-more-s-1")]
                  }
              ]
          }
        noInputs {oweInputsClosure = [StorePath "/nix/store/h-s-1", StorePath "/nix/store/h-more-s-1"]}
        `shouldBe` Right
          ( Obligations
              [ (owed "s" "1" SectionShipped [LicenseNameGPL3Only] [ObligationShown ShownNotice, ObligationSourced SourcedSource])
                  { owedPartSources = [StoreSource (StorePath "/src/s") Nothing Nothing, StoreSource (StorePath "/patch/s") Nothing Nothing],
                    owedPartOwedTo = Map.singleton "recipients" gplOwed
                  }
              ]
          )

    it "merges packages of the same name and version, loaded if either is" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPolicy = declaring lgplLoadedDeclared,
            manifestPackages =
              [ (package "l" "1" [ExpressionLeaf LicenseNameLGPL21Only]) {packageSources = [StoreSource (StorePath "/src/l") Nothing Nothing]},
                (package "l" "1" [ExpressionLeaf LicenseNameLGPL21Only])
                  { packageSource = Nothing,
                    packageSources = [StoreSource (StorePath "/patch/l") Nothing Nothing],
                    packageChanges = [],
                    packageOutputs = [Output "lib" (StorePath "/nix/store/h-l-1-lib")]
                  }
              ]
          }
        noInputs
          { oweInputsClosure = [StorePath "/nix/store/h-l-1", StorePath "/nix/store/h-l-1-lib"],
            oweInputsLinked = Set.fromList [StorePath "/nix/store/h-l-1-lib"]
          }
        `shouldBe` Right
          ( Obligations
              [ (owed "l" "1" SectionDynamic [LicenseNameLGPL21Only] [ObligationShown ShownNotice, ObligationSourced SourcedSource])
                  { owedPartSources = [StoreSource (StorePath "/src/l") Nothing Nothing, StoreSource (StorePath "/patch/l") Nothing Nothing],
                    owedPartOwedTo = Map.singleton "recipients" [ObligationShown ShownNotice, ObligationSourced SourcedSource, ObligationOfProgram OfProgramModificationPermitted, ObligationOfProgram OfProgramRuntimeNotices, ObligationOfProgram OfProgramReplaceable, ObligationAttested AttestedNoFurtherRestrictions, ObligationAttested AttestedNoConflictingObligations, ObligationAttested AttestedBuildScripts]
                  }
              ]
          )

    it "merges packages of the same name and version that are compiled in" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPackages =
              [ static "a",
                (static "a")
                  { packageSource = Nothing,
                    packageSources = [StoreSource (StorePath "/patch/a") Nothing Nothing],
                    packageChanges = [],
                    packageOutputs = [Output "static" (StorePath "/nix/store/h-a-1-static")]
                  }
              ]
          }
        noInputs
        `shouldBe` Right (Obligations [(owed "a" "1" SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice]) {owedPartSources = [StoreSource (StorePath "/src/a") Nothing Nothing, StoreSource (StorePath "/patch/a") Nothing Nothing]}])

    it "reports packages of the same name and version under different licenses" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPackages =
              [ static "a",
                (static "a")
                  { packageLicenses = [ExpressionLeaf LicenseNameCC0],
                    packageOutputs = [Output "static" (StorePath "/nix/store/h-a-1-static")]
                  }
              ]
          }
        noInputs
        `shouldBe` Left [OweProblemMembersDiffer "a" "1"]

    it "holds every package of a part to what its licenses ask, and reports a problem once however many share it" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPolicy = declaring gplCombinedDeclared,
            manifestPackages =
              [ package "d" "1" [ExpressionLeaf LicenseNameGPL3Only],
                (package "d" "1" [ExpressionLeaf LicenseNameGPL3Only]) {packageOutputs = [Output "lib" (StorePath "/nix/store/h-d-1-lib")]},
                package "d" "2" [ExpressionLeaf LicenseNameGPL3Only],
                package "u" "1" [ExpressionLeaf (LicenseNameOther "unfree")],
                (package "u" "1" [ExpressionLeaf (LicenseNameOther "unfree")]) {packageOutputs = [Output "bin" (StorePath "/nix/store/h-u-1-bin")]}
              ]
          }
        noInputs
          { oweInputsClosure = [StorePath "/nix/store/h-d-1", StorePath "/nix/store/h-d-1-lib", StorePath "/nix/store/h-d-2", StorePath "/nix/store/h-u-1", StorePath "/nix/store/h-u-1-bin"],
            oweInputsLinked = Set.fromList [StorePath "/nix/store/h-d-1", StorePath "/nix/store/h-d-2"]
          }
        `shouldBe` Left
          [ OweProblemUnmet "d" Nothing "recipients" (Activation LicenseNameGPL3Only "§5(c)" (ObligationOfProgram (OfProgramCombinedUnder LicenseNameGPL3Only))) (UnmetOurWorkIncompatible IncompatibilityProprietary),
            OweProblemForbidden "u" Nothing "recipients" (LicenseNameOther "unfree") (ActRun :| [ActConvey])
          ]

    it "lists every version of a part on its own, by name and then version" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPackages =
              [ (package "a" "2" [ExpressionLeaf LicenseNameMIT]) {packageLinkedIn = LinkageLinkedIn},
                static "b",
                static "a",
                package "l" "2" [ExpressionLeaf LicenseNameMIT],
                package "l" "1" [ExpressionLeaf LicenseNameMIT]
              ]
          }
        noInputs
          { oweInputsClosure = [StorePath "/nix/store/h-l-1", StorePath "/nix/store/h-l-2"],
            oweInputsLinked = Set.fromList [StorePath "/nix/store/h-l-1", StorePath "/nix/store/h-l-2"]
          }
        `shouldBe` Right
          ( Obligations
              [ owed "a" "1" SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice],
                owed "a" "2" SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice],
                owed "b" "1" SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice],
                owed "l" "1" SectionDynamic [LicenseNameMIT] [ObligationShown ShownNotice],
                owed "l" "2" SectionDynamic [LicenseNameMIT] [ObligationShown ShownNotice]
              ]
          )

    it "lists a Haskell library and a C library of one name and version as two parts, each of its kind" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPackages =
              [ static "zlib",
                (cLibrary "zlib")
                  { packageKey = PackageKey "/drv/c-zlib-1",
                    packageSource = Just (StorePath "/src/c-zlib"),
                    packageSources = [StoreSource (StorePath "/src/c-zlib") Nothing Nothing],
                    packageOutputs = [Output "out" (StorePath "/nix/store/h-c-zlib-1")],
                    packageLinkedIn = LinkageLinkedIn
                  }
              ],
            manifestParts = Map.singleton "zlib" declaredNone
          }
        noInputs
        `shouldBe` Right
          ( Obligations
              -- An entry is about every part of its name, whatever its kind.
              [ (owed "zlib" "1" SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice]) {owedPartOverridden = [Overridden OverriddenWhatVendored (Just "Looked through.")]},
                (owed "zlib" "1" SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice])
                  { owedPartKind = PartKindOther,
                    owedPartSource = Just (StorePath "/src/c-zlib"),
                    owedPartSources = [StoreSource (StorePath "/src/c-zlib") Nothing Nothing],
                    owedPartOverridden = [Overridden OverriddenWhatVendored (Just "Looked through.")]
                  }
              ]
          )

    it "reports the problems of parts by name and then version" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPolicy = declaring gplCombinedDeclared,
            manifestPackages =
              [ (package "b" "1" [ExpressionLeaf LicenseNameGPL3Only]) {packageLinkedIn = LinkageLinkedIn},
                (package "a" "2" [ExpressionLeaf LicenseNameGPL3Only]) {packageLinkedIn = LinkageLinkedIn}
              ]
          }
        noInputs
        `shouldBe` Left
          [ OweProblemUnmet "a" Nothing "recipients" (Activation LicenseNameGPL3Only "§5(c)" (ObligationOfProgram (OfProgramCombinedUnder LicenseNameGPL3Only))) (UnmetOurWorkIncompatible IncompatibilityProprietary),
            OweProblemUnmet "b" Nothing "recipients" (Activation LicenseNameGPL3Only "§5(c)" (ObligationOfProgram (OfProgramCombinedUnder LicenseNameGPL3Only))) (UnmetOurWorkIncompatible IncompatibilityProprietary)
          ]

    it "takes a path of the runtime closure that is the source of a package found for part of that package" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPackages =
              [ (cLibrary "scripts")
                  { packageOurs = OwnershipOurs,
                    packageDistributed = DistributionGiven,
                    packageSources = [StoreSource (StorePath "/nix/store/h-scripts-src") Nothing Nothing]
                  }
              ],
            manifestParts = Map.fromList [("scripts", emptyPartOverride {partOverrideVendored = Just (VendoredDeclaration [] "We wrote all of it.")})]
          }
        noInputs {oweInputsClosure = [StorePath "/nix/store/h-scripts-1", StorePath "/nix/store/h-scripts-src"]}
        `shouldBe` Right
          ( Obligations
              [ (owed "scripts" "1" SectionShipped [LicenseNameMIT] [ObligationShown ShownNotice])
                  { owedPartKind = PartKindOther,
                    owedPartSources = [StoreSource (StorePath "/nix/store/h-scripts-src") Nothing Nothing],
                    owedPartLaterVersions = [],
                    owedPartOverridden = [Overridden OverriddenWhatVendored (Just "We wrote all of it.")]
                  }
              ]
          )

    it "takes a path of the runtime closure that a source of a package found is a file of for part of that package" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPackages =
              [ (cLibrary "scripts")
                  { packageOurs = OwnershipOurs,
                    packageDistributed = DistributionGiven,
                    packageSources = [StoreSource (StorePath "/nix/store/h-scripts-sdist/scripts-1.tar.gz") Nothing Nothing]
                  }
              ],
            manifestParts = Map.fromList [("scripts", emptyPartOverride {partOverrideVendored = Just (VendoredDeclaration [] "We wrote all of it.")})]
          }
        noInputs {oweInputsClosure = [StorePath "/nix/store/h-scripts-1", StorePath "/nix/store/h-scripts-sdist", StorePath "/nix/store/h-scripts-sdist-other"]}
        `shouldBe` Left [OweProblemUnknownPath (StorePath "/nix/store/h-scripts-sdist-other")]

    it "takes a path of the runtime closure that is among ourPaths for ours, and reports one that is not in it" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest {manifestOurPaths = [StorePath "/nix/store/h-ours.desktop", StorePath "/nix/store/h-gone.desktop"]}
        noInputs {oweInputsClosure = [StorePath "/nix/store/h-ours.desktop"]}
        `shouldBe` Left [OweProblemOurPathUnneeded (StorePath "/nix/store/h-gone.desktop")]

    it "refuses a package found only as a tool, whose changes are not recorded, where its outputs are in the runtime closure, naming it once, and not one whose outputs are not" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPackages =
              [ (cLibrary "spliced")
                  { packageOutputs =
                      [ Output "out" (StorePath "/nix/store/h-spliced-1"),
                        Output "lib" (StorePath "/nix/store/h-spliced-1-lib")
                      ]
                  },
                cLibrary "builder"
              ],
            manifestToolsOnly = ["/drv/spliced-1", "/drv/builder-1"],
            manifestParts = Map.singleton "spliced" declaredNone
          }
        noInputs {oweInputsClosure = [StorePath "/nix/store/h-spliced-1", StorePath "/nix/store/h-spliced-1-lib"]}
        `shouldBe` Left [OweProblemToolOnlyInClosure "spliced" (StorePath "/nix/store/h-spliced-1")]

    it "reports every problem with the runtime closure" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPolicy = declaring gplCombinedDeclared,
            manifestPackages =
              [ package "gpl" "1" [ExpressionLeaf LicenseNameGPL3Only],
                package "unfree" "1" [ExpressionLeaf (LicenseNameOther "unfree")]
              ],
            manifestParts = Map.fromList [("c-library", emptyPartOverride {partOverrideCSources = Just (CSources [] [] [])})]
          }
        noInputs
          { oweInputsClosure = [StorePath "/nix/store/h-gpl-1", StorePath "/nix/store/h-unfree-1", StorePath "/nix/store/h-unknown-1"],
            oweInputsLinked = Set.fromList [StorePath "/nix/store/h-gpl-1"]
          }
        `shouldBe` Left
          [ OweProblemUnmet "gpl" Nothing "recipients" (Activation LicenseNameGPL3Only "§5(c)" (ObligationOfProgram (OfProgramCombinedUnder LicenseNameGPL3Only))) (UnmetOurWorkIncompatible IncompatibilityProprietary),
            OweProblemForbidden "unfree" Nothing "recipients" (LicenseNameOther "unfree") (ActRun :| [ActConvey]),
            OweProblemUnknownPath (StorePath "/nix/store/h-unknown-1"),
            OweProblemStale "c-library"
          ]

    it "reports classifications of what is not a Haskell library or not used, and declarations of what is" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPackages =
              [ cLibrary "c",
                static "haskell"
              ],
            manifestParts =
              Map.fromList
                [ ("c", declaredNone {partOverrideCSources = Just (CSources [] [] [])}),
                  ("haskell", emptyPartOverride {partOverrideVendored = Just (VendoredDeclaration [] "Looked through.")})
                ]
          }
        noInputs {oweInputsClosure = [StorePath "/nix/store/h-c-1"]}
        `shouldBe` Left
          [ OweProblemStaleCSources "c",
            OweProblemStaleVendored "haskell"
          ]

    it "owes what the policy declares a license it does not know asks, and refuses one it declares nothing of, which permits nothing" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPolicy =
              (manifestPolicy emptyManifest)
                { policyLicenseTerms =
                    Map.fromList
                      [ ("LicenseRef-Notice", LicenseTerms AsksNotice "It asks that its notice be kept."),
                        ("LicenseRef-Nothing", LicenseTerms AsksNothing "It is a dedication to the public domain.")
                      ]
                },
            manifestPackages =
              [ (static "notice") {packageLicenses = [ExpressionLeaf (LicenseNameOther "LicenseRef-Notice")]},
                (static "nothing") {packageLicenses = [ExpressionLeaf (LicenseNameOther "LicenseRef-Nothing")]},
                (static "unknown") {packageLicenses = [ExpressionLeaf (LicenseNameOther "LicenseRef-Unknown")]}
              ]
          }
        noInputs
        `shouldBe` Left
          [OweProblemForbidden "unknown" Nothing "recipients" (LicenseNameOther "LicenseRef-Unknown") (ActRun :| [ActConvey, ActCombine])]

    it "takes what is ours to be offered under no license where one of its licenses does not permit everything, as one nobody read, and under its licenses where all of them do" $ do
      let unread =
            emptyManifest
              { manifestPolicy = declaring [ObligationOfProgram OfProgramRuntimeNotices, ObligationAttested AttestedNoFurtherRestrictions, ObligationAttested AttestedNoConflictingObligations, ObligationAttested AttestedBuildScripts],
                manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
                manifestPackages =
                  [ (static "lgpl") {packageLicenses = [ExpressionLeaf LicenseNameLGPL3Only]},
                    (package "app" "1" [ExpressionLeaf (LicenseNameOther "LicenseRef-OwnershipOurs")])
                      { packageOurs = OwnershipOurs,
                        packageDistributed = DistributionGiven
                      }
                  ]
              }
      let inputs = noInputs {oweInputsClosure = [StorePath "/nix/store/h-app-1"]}
      runWithEveryPackageStaticAndHaskellOnly unread inputs
        `shouldBe` Left
          [ OweProblemUnmet "lgpl" Nothing "recipients" (Activation LicenseNameLGPL3Only "§4" (ObligationOfProgram OfProgramModificationPermitted)) (UnmetUnstated (SettingClaim ClaimPermitsModifyingOurs)),
            OweProblemUnmet "lgpl" Nothing "recipients" (Activation LicenseNameLGPL3Only "§4(d)" (ObligationOfProgram OfProgramRelinkable)) UnmetWithoutRelinking
          ]
      runWithEveryPackageStaticAndHaskellOnly unread {manifestPolicy = (manifestPolicy unread) {policyLicenseTerms = Map.fromList [("LicenseRef-OwnershipOurs", LicenseTerms AsksNothing "It permits everything.")]}} inputs
        `shouldBe` Left
          [ OweProblemUnmet "lgpl" Nothing "recipients" (Activation LicenseNameLGPL3Only "§4(d)" (ObligationOfProgram OfProgramRelinkable)) UnmetWithoutRelinking
          ]

    it "lists what is owed under a license the policy declares" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPolicy =
              (manifestPolicy emptyManifest)
                { policyLicenseTerms = Map.fromList [("LicenseRef-Notice", LicenseTerms AsksNotice "It asks that its notice be kept.")]
                },
            manifestPackages = [(static "notice") {packageLicenses = [ExpressionLeaf (LicenseNameOther "LicenseRef-Notice")]}]
          }
        noInputs
        `shouldBe` Right (Obligations [owed "notice" "1" SectionStatic [LicenseNameOther "LicenseRef-Notice"] [ObligationShown ShownNotice]])

    it "lists what is owed under a license licensure does not know with an exception it knows, as the policy declares" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPolicy =
              (manifestPolicy emptyManifest)
                { policyLicenseTerms = Map.fromList [("LicenseRef-Notice WITH LLVM-exception", LicenseTerms AsksNotice "It asks that its notice be kept.")]
                },
            manifestPackages = [(static "notice") {packageLicenses = [ExpressionLeaf (LicenseNameWith (LicenseNameOther "LicenseRef-Notice") ExceptionNameLLVM)]}]
          }
        noInputs
        `shouldBe` Right (Obligations [owed "notice" "1" SectionStatic [LicenseNameWith (LicenseNameOther "LicenseRef-Notice") ExceptionNameLLVM] [ObligationShown ShownNotice]])

    it "lists what is owed under a license licensure knows the terms of, as the policy declares where it declares them, and reports none of them that nothing is under" $ do
      let manifest =
            emptyManifest
              { manifestKnownLicenseTerms =
                  Map.fromList
                    [ ("LicenseRef-Notice", LicenseTerms AsksNotice "It asks that its notice be kept."),
                      ("LicenseRef-Elsewhere", LicenseTerms AsksNothing "No part here is under it.")
                    ],
                manifestPackages = [(static "notice") {packageLicenses = [ExpressionLeaf (LicenseNameOther "LicenseRef-Notice")]}]
              }
      runWithEveryPackageStaticAndHaskellOnly manifest noInputs
        `shouldBe` Right (Obligations [owed "notice" "1" SectionStatic [LicenseNameOther "LicenseRef-Notice"] [ObligationShown ShownNotice]])
      runWithEveryPackageStaticAndHaskellOnly manifest {manifestPolicy = (manifestPolicy manifest) {policyLicenseTerms = Map.singleton "LicenseRef-Notice" (LicenseTerms AsksNothing "We read it to ask nothing.")}} noInputs
        `shouldBe` Right (Obligations [owed "notice" "1" SectionStatic [LicenseNameOther "LicenseRef-Notice"] []])

    it "reports a declaration of a license that says what licensure knows of it" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestKnownLicenseTerms = Map.singleton "LicenseRef-Notice" (LicenseTerms AsksNotice "It asks that its notice be kept."),
            manifestPolicy = (manifestPolicy emptyManifest) {policyLicenseTerms = Map.singleton "LicenseRef-Notice" (LicenseTerms AsksNotice "It asks that its notice be kept.")},
            manifestPackages = [(static "notice") {packageLicenses = [ExpressionLeaf (LicenseNameOther "LicenseRef-Notice")]}]
          }
        noInputs
        `shouldBe` Left [OweProblemLicenseTermsUnneeded "LicenseRef-Notice"]

    it "reports a declaration of a license no part is under, or that licensure knows" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPolicy =
              (manifestPolicy emptyManifest)
                { policyLicenseTerms =
                    Map.fromList
                      [ ("LicenseRef-Gone", LicenseTerms AsksNotice "It asks that its notice be kept."),
                        ("MIT", LicenseTerms AsksNothing "Not so.")
                      ]
                }
          }
        noInputs
        `shouldBe` Left [OweProblemLicenseTermsUnneeded "LicenseRef-Gone", OweProblemLicenseTermsUnneeded "MIT"]

    describe "towards an audience owed nothing" $ do
      let visitors =
            recipients
              { audienceDelivery = DeliveryService,
                audienceOwes = OwesNothing
              }
      it "refuses a part that owes them its notice, saying which license and clause ask it" $
        runWithEveryPackageStaticAndHaskellOnly
          emptyManifest
            { manifestAudiences = Map.singleton "recipients" recipients {audienceOwes = OwesNothing},
              manifestPackages = [package "tool" "1" [ExpressionLeaf LicenseNameMIT]]
            }
          noInputs {oweInputsClosure = [StorePath "/nix/store/h-tool-1"]}
          `shouldBe` Left [OweProblemUnmet "tool" Nothing "recipients" (Activation LicenseNameMIT "its permission notice" (ObligationShown ShownNotice)) UnmetOwesNothing]

      it "refuses a modified part under the AGPL that it runs for them, which owes them its source" $
        runWithEveryPackageStaticAndHaskellOnly
          emptyManifest
            { manifestAudiences = Map.singleton "visitors" visitors,
              manifestPackages = [(package "tool" "1" [ExpressionLeaf LicenseNameAGPL3Only]) {packageChanges = [StorePath "/changes/tool"]}]
            }
          noInputs
            { oweInputsClosure = [StorePath "/nix/store/h-tool-1"],
              oweInputsChanged = Map.singleton (StorePath "/changes/tool") ["tool.c"]
            }
          `shouldBe` Left
            [ OweProblemUnmet "tool" Nothing "visitors" (Activation LicenseNameAGPL3Only citation obligation) UnmetOwesNothing
            | (citation, obligation) <-
                [ ("§1 and §13", ObligationAttested AttestedBuildScripts),
                  ("§10, as §13 conveys its source to them", ObligationAttested AttestedNoFurtherRestrictions),
                  ("§11 and §12, as §13 conveys its source to them", ObligationAttested AttestedNoConflictingObligations),
                  ("§13", ObligationSourced SourcedNetworkSource),
                  ("§5(c), as §13 conveys its source to them", ObligationAttested AttestedChangesLicensed)
                ]
            ]

      it "accepts what only runs parts under MIT and the GPL for them, which owe them nothing" $
        runWithEveryPackageStaticAndHaskellOnly
          emptyManifest
            { manifestAudiences = Map.singleton "visitors" visitors,
              manifestPackages =
                [ package "tool" "1" [ExpressionLeaf LicenseNameMIT],
                  package "gpltool" "1" [ExpressionLeaf LicenseNameGPL3Only]
                ]
            }
          noInputs {oweInputsClosure = [StorePath "/nix/store/h-tool-1", StorePath "/nix/store/h-gpltool-1"]}
          `shouldBe` Right
            ( Obligations
                [ owed "gpltool" "1" SectionShipped [LicenseNameGPL3Only] [],
                  owed "tool" "1" SectionShipped [LicenseNameMIT] []
                ]
            )

      it "still counts what a part that is served owes an audience that may be owed, where no licenses page can meet it" $
        runWithEveryPackageStaticAndHaskellOnly
          emptyManifest
            { manifestAudiences = Map.singleton "recipients" recipients {audienceDelivery = DeliveryService},
              manifestPolicy = refusing [ObligationAttested AttestedBuildScripts, ObligationAttested AttestedNoFurtherRestrictions, ObligationAttested AttestedNoConflictingObligations, ObligationOfProgram OfProgramRuntimeNotices],
              manifestExtraParts = [ExtraPart "web" "1" [LicenseNameGPL3Only] SectionServed]
            }
          noInputs
          `shouldBe` Left
            [ OweProblemUnmet "web" Nothing "recipients" (Activation LicenseNameGPL3Only citation obligation) unmet
            | (citation, obligation, unmet) <-
                [ ("§1 and §6", ObligationAttested AttestedBuildScripts, UnmetStatedOtherwise StatedAtPolicy (SettingClaim ClaimPublishesBuildScripts)),
                  ("§10", ObligationAttested AttestedNoFurtherRestrictions, UnmetStatedOtherwise StatedAtPolicy (SettingClaim ClaimImposesFurtherRestrictions)),
                  ("§11 and §12", ObligationAttested AttestedNoConflictingObligations, UnmetStatedOtherwise StatedAtPolicy (SettingClaim ClaimIsBoundByConflictingObligations)),
                  ("§5(c)", ObligationOfProgram (OfProgramCombinedUnder LicenseNameGPL3Only), UnmetOurWorkIncompatible IncompatibilityProprietary),
                  ("§5(d)", ObligationOfProgram OfProgramRuntimeNotices, UnmetStatedOtherwise StatedAtPolicy SettingShowsRuntimeNotices)
                ]
            ]

      it "refuses an extra part that is not served and owes them its notice" $
        runWithEveryPackageStaticAndHaskellOnly
          emptyManifest
            { manifestAudiences = Map.singleton "recipients" recipients {audienceOwes = OwesNothing},
              manifestExtraParts = [ExtraPart "doc" "1" [LicenseNameMIT] SectionShipped]
            }
          noInputs
          `shouldBe` Left [OweProblemUnmet "doc" Nothing "recipients" (Activation LicenseNameMIT "its permission notice" (ObligationShown ShownNotice)) UnmetOwesNothing]

      it "does not count what a part that is served owes them, but still refuses one served under a license that does not permit it" $
        runWithEveryPackageStaticAndHaskellOnly
          emptyManifest
            { manifestAudiences = Map.singleton "visitors" visitors,
              manifestExtraParts =
                [ ExtraPart "web" "1" [LicenseNameMIT] SectionServed,
                  ExtraPart "unread" "1" [LicenseNameOther "LicenseRef-Unread"] SectionServed
                ]
            }
          noInputs
          `shouldBe` Left [OweProblemForbidden "unread" Nothing "visitors" (LicenseNameOther "LicenseRef-Unread") (ActRun :| [ActConvey, ActCombine])]

      it "refuses a part under a license that does not permit running it" $
        runWithEveryPackageStaticAndHaskellOnly
          emptyManifest
            { manifestAudiences = Map.singleton "visitors" visitors,
              manifestPackages = [package "tool" "1" [ExpressionLeaf (LicenseNameOther "LicenseRef-Unread")]]
            }
          noInputs {oweInputsClosure = [StorePath "/nix/store/h-tool-1"]}
          `shouldBe` Left [OweProblemForbidden "tool" Nothing "visitors" (LicenseNameOther "LicenseRef-Unread") (ActRun :| [])]

    it "owes those a modified program is a service to its source, unless an override says they never interact with it" $ do
      let manifest =
            emptyManifest
              { manifestAudiences = Map.singleton "users" recipients {audienceDelivery = DeliveryService},
                manifestPolicy = stating [(setting, StatedMet) | obligation <- [ObligationAttested AttestedNoFurtherRestrictions, ObligationAttested AttestedNoConflictingObligations, ObligationAttested AttestedBuildScripts], Just setting <- [settingOf obligation]],
                manifestPackages =
                  [ (package "tool" "1" [ExpressionLeaf LicenseNameAGPL3Only])
                      { packageChanges = [StorePath "/changes/tool"]
                      }
                  ]
              }
      let inputs =
            noInputs
              { oweInputsClosure = [StorePath "/nix/store/h-tool-1"],
                oweInputsChanged = Map.singleton (StorePath "/changes/tool") ["tool.c"]
              }
      runWithEveryPackageStaticAndHaskellOnly manifest inputs
        `shouldBe` Right
          ( Obligations
              [ (owed "tool" "1" SectionShipped [LicenseNameAGPL3Only] [])
                  { owedPartOwedTo = Map.singleton "users" [ObligationSourced SourcedNetworkSource, ObligationAttested AttestedNoFurtherRestrictions, ObligationAttested AttestedNoConflictingObligations, ObligationAttested AttestedChangesLicensed, ObligationAttested AttestedBuildScripts],
                    owedPartChanges = [StorePath "/changes/tool"]
                  }
              ]
          )
      runWithEveryPackageStaticAndHaskellOnly
        manifest
          { manifestPolicy = manifestPolicy emptyManifest,
            manifestParts = Map.singleton "tool" emptyPartOverride {partOverrideObligations = Just (ObligationsOverride Nothing Nothing (Just Waived) "Nothing that users use over a network runs it.")}
          }
        inputs
        `shouldBe` Right
          ( Obligations
              [ (owed "tool" "1" SectionShipped [LicenseNameAGPL3Only] [])
                  { owedPartOwedTo = Map.empty,
                    owedPartLaterVersions = [],
                    owedPartOverridden = [Overridden OverriddenWhatObligationsNetworkSource (Just "Nothing that users use over a network runs it.")],
                    owedPartChanges = [StorePath "/changes/tool"]
                  }
              ]
          )

    it "waives the source a part owes for the code of others it holds where an override says its source is not owed" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPolicy = declaring [ObligationAttested AttestedNoFurtherRestrictions, ObligationAttested AttestedNoConflictingObligations],
            manifestPackages = [cLibrary "c"],
            manifestParts =
              Map.singleton
                "c"
                emptyPartOverride
                  { partOverrideVendored = Just (VendoredDeclaration [VendoredCode "g" [LicenseNameGPL3Only] Nothing] "Its lib holds g."),
                    partOverrideObligations = Just (ObligationsOverride Nothing (Just Waived) Nothing "The source is offered in writing.")
                  }
          }
        noInputs {oweInputsClosure = [StorePath "/nix/store/h-c-1"]}
        `shouldBe` Right
          ( Obligations
              [ (owed "c" "1" SectionShipped [LicenseNameMIT] [ObligationShown ShownNotice])
                  { owedPartKind = PartKindOther,
                    owedPartVendored = [OwedVendored "g" [LicenseNameGPL3Only] [] (Map.singleton "recipients" [ObligationShown ShownNotice, ObligationAttested AttestedNoFurtherRestrictions, ObligationAttested AttestedNoConflictingObligations])],
                    owedPartLaterVersions = [],
                    owedPartOverridden =
                      [ Overridden OverriddenWhatVendored (Just "Its lib holds g."),
                        Overridden OverriddenWhatObligationsSource (Just "The source is offered in writing.")
                      ]
                  }
              ]
          )

    it "accepts parts in one whole that may all be under a license one of them lets the whole be under instead of its own" $
      void
        ( runWithEveryPackageStaticAndHaskellOnly
            emptyManifest
              { manifestAudiences = Map.singleton "recipients" recipients {audienceOwnSource = OwnSourceReceived},
                manifestPolicy = stating [(setting, StatedMet) | obligation <- gplCombinedDeclared, Just setting <- [settingOf obligation]],
                manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
                manifestPackages =
                  [ (package "app" "1" [ExpressionLeaf LicenseNameMIT])
                      { packageOurs = OwnershipOurs,
                        packageDistributed = DistributionGiven
                      },
                    (static "gpl") {packageLicenses = [ExpressionLeaf LicenseNameGPL2Only]},
                    (static "eupl") {packageLicenses = [ExpressionLeaf LicenseNameEUPL12]}
                  ]
              }
            noInputs {oweInputsClosure = [StorePath "/nix/store/h-app-1"]}
        )
        `shouldBe` Right ()

    it "accepts parts in one whole that may all be under only a license one of them lets the whole be under instead of its own" $
      void
        ( runWithEveryPackageStaticAndHaskellOnly
            emptyManifest
              { manifestAudiences = Map.singleton "recipients" recipients {audienceOwnSource = OwnSourceReceived},
                manifestPolicy = stating [(setting, StatedMet) | obligation <- ObligationOfProgram OfProgramRuntimeNotices : gplCombinedDeclared, Just setting <- [settingOf obligation]],
                manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
                manifestPackages =
                  [ (package "app" "1" [ExpressionLeaf LicenseNameMIT])
                      { packageOurs = OwnershipOurs,
                        packageDistributed = DistributionGiven
                      },
                    (static "lgpl") {packageLicenses = [ExpressionLeaf LicenseNameLGPL21Only]},
                    (static "eupl") {packageLicenses = [ExpressionLeaf LicenseNameEUPL12]}
                  ]
              }
            noInputs {oweInputsClosure = [StorePath "/nix/store/h-app-1"]}
        )
        `shouldBe` Right ()

    it "refuses parts in one whole where no license that one of them asks for, or lets it be under instead, is one every license in it permits" $ do
      let apacheRefusal = Refusal LicenseNameApache2 [WholeGrant LicenseNameApache2 "§4" (WholeLicensesOnly [LicenseNameGPL3Only, LicenseNameGPL3OrLater, LicenseNameAGPL3Only, LicenseNameAGPL3OrLater])]
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestAudiences = Map.singleton "recipients" recipients {audienceOwnSource = OwnSourceReceived},
            manifestPolicy = stating [(setting, StatedMet) | obligation <- gplCombinedDeclared, Just setting <- [settingOf obligation]],
            manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
            manifestPackages =
              [ (package "app" "1" [ExpressionLeaf LicenseNameMIT])
                  { packageOurs = OwnershipOurs,
                    packageDistributed = DistributionGiven
                  },
                (static "gpl") {packageLicenses = [ExpressionLeaf LicenseNameGPL2Only]},
                (static "apache") {packageLicenses = [ExpressionLeaf LicenseNameApache2]},
                (static "eupl") {packageLicenses = [ExpressionLeaf LicenseNameEUPL12]}
              ]
          }
        noInputs {oweInputsClosure = [StorePath "/nix/store/h-app-1"]}
        `shouldBe` Left
          [ OweProblemCombinationRefused "eupl" LicenseNameEUPL12 "apache" apacheRefusal,
            OweProblemCombinationRefused "eupl" LicenseNameEUPL12 "gpl" (Refusal LicenseNameGPL2Only []),
            OweProblemCombinationRefused "gpl" LicenseNameGPL2Only "apache" apacheRefusal
          ]

    it "refuses parts in one whole that each permit a version of a license of every version after one, but no one version" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestAudiences = Map.singleton "recipients" recipients {audienceOwnSource = OwnSourceReceived},
            manifestPolicy = stating [(setting, StatedMet) | obligation <- gplCombinedDeclared, Just setting <- [settingOf obligation]],
            manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
            manifestPackages =
              [ (package "app" "1" [ExpressionLeaf LicenseNameMIT])
                  { packageOurs = OwnershipOurs,
                    packageDistributed = DistributionGiven
                  },
                (static "gpl") {packageLicenses = [ExpressionLeaf LicenseNameGPL2Only]},
                (static "gpl-or-later") {packageLicenses = [ExpressionLeaf LicenseNameGPL2OrLater]},
                (static "apache") {packageLicenses = [ExpressionLeaf LicenseNameApache2]}
              ]
          }
        noInputs {oweInputsClosure = [StorePath "/nix/store/h-app-1"]}
        `shouldBe` Left
          [ OweProblemCombinationRefused
              "gpl"
              LicenseNameGPL2Only
              "apache"
              Refusal
                { refusalLicense = LicenseNameApache2,
                  refusalGrants = [WholeGrant LicenseNameApache2 "§4" (WholeLicensesOnly [LicenseNameGPL3Only, LicenseNameGPL3OrLater, LicenseNameAGPL3Only, LicenseNameAGPL3OrLater])]
                }
          ]

    it "owes the source of every part of others in a whole whose source a license of a part in it asks for, beside its own" $
      fmap
        (filter ((/= "app") . owedPartName) . unObligations)
        ( runWithEveryPackageStaticAndHaskellOnly
            emptyManifest
              { manifestAudiences = Map.singleton "recipients" recipients {audienceOwnSource = OwnSourceReceived},
                manifestPolicy = stating [(setting, StatedMet) | obligation <- gplCombinedDeclared, Just setting <- [settingOf obligation]],
                manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
                manifestPackages =
                  [ (package "app" "1" [ExpressionLeaf LicenseNameMIT])
                      { packageOurs = OwnershipOurs,
                        packageDistributed = DistributionGiven
                      },
                    (static "gpl") {packageLicenses = [ExpressionLeaf LicenseNameGPL3Only]},
                    static "mit"
                  ]
              }
            noInputs {oweInputsClosure = [StorePath "/nix/store/h-app-1"]}
        )
        `shouldBe` Right
          [ owed "gpl" "1" SectionStatic [LicenseNameGPL3Only] [ObligationShown ShownNotice, ObligationSourced SourcedSource, ObligationOfProgram (OfProgramCombinedUnder LicenseNameGPL3Only), ObligationOfProgram OfProgramRuntimeNotices, ObligationAttested AttestedNoFurtherRestrictions, ObligationAttested AttestedNoConflictingObligations, ObligationAttested AttestedBuildScripts],
            owed "mit" "1" SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice, ObligationSourced (SourcedInWhole LicenseNameGPL3Only)]
          ]

    it "owes the source of a part as part of the whole only for what is compiled, loaded or embedded in object form, is not ours nor a System Library, does not owe it already, and whose entry does not waive it" $
      fmap
        (\obligations -> [(owedPartName part, [obligation | obligation@(ObligationSourced (SourcedInWhole _)) <- concat (Map.elems (owedPartOwedTo part))]) | part <- unObligations obligations])
        ( runWithEveryPackageStaticAndHaskellOnly
            emptyManifest
              { manifestAudiences = Map.singleton "recipients" recipients {audienceOwnSource = OwnSourceReceived},
                manifestPolicy = stating [(setting, StatedMet) | obligation <- gplCombinedDeclared, Just setting <- [settingOf obligation]],
                manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
                manifestPackages =
                  [ (package "app" "1" [ExpressionLeaf LicenseNameMIT])
                      { packageOurs = OwnershipOurs,
                        packageDistributed = DistributionGiven
                      },
                    (static "gpl") {packageLicenses = [ExpressionLeaf LicenseNameGPL3Only]},
                    static "mit",
                    (static "boot") {packageKind = PackageKindBoot},
                    (static "gcc") {packageLicenses = [ExpressionLeaf (LicenseNameWith LicenseNameGPL3OrLater ExceptionNameGCC31)]},
                    (static "our-lib") {packageOurs = OwnershipOurs},
                    static "waived",
                    static "script",
                    package "tool" "1" [ExpressionLeaf LicenseNameMIT]
                  ],
                manifestParts =
                  Map.fromList
                    [ ("waived", emptyPartOverride {partOverrideObligations = Just (ObligationsOverride Nothing (Just Waived) Nothing "The source is offered in writing.")}),
                      ("script", emptyPartOverride {partOverrideForm = Just (FormOverride FormSource "It is a script.")})
                    ],
                manifestExtraParts = [ExtraPart "asset" "1" [LicenseNameMIT] SectionEmbedded]
              }
            noInputs
              { oweInputsClosure = [StorePath "/nix/store/h-app-1", StorePath "/nix/store/h-tool-1"],
                oweInputsForeignSources = Map.singleton (StorePath "/src/boot") (ForeignSourceFiles [])
              }
        )
        `shouldBe` Right
          [ ("boot", []),
            ("gcc", []),
            ("gpl", []),
            ("mit", [ObligationSourced (SourcedInWhole LicenseNameGPL3Only)]),
            ("our-lib", []),
            ("script", []),
            ("waived", []),
            ("tool", []),
            ("asset", [ObligationSourced (SourcedInWhole LicenseNameGPL3Only)])
          ]

    it "owes the source of a part in a whole where what of ours an act gives, the code of others a part holds, or that a package whose copyright we hold holds, asks for the source of the whole" $
      map
        ( \(app, holder, held) ->
            fmap
              (\obligations -> [(owedPartName part, [obligation | obligation@(ObligationSourced (SourcedInWhole _)) <- concat (Map.elems (owedPartOwedTo part))]) | part <- unObligations obligations, owedPartName part == "mit"])
              ( runWithEveryPackageStaticAndHaskellOnly
                  emptyManifest
                    { manifestAudiences = Map.singleton "recipients" recipients {audienceOwnSource = OwnSourceReceived},
                      manifestPolicy = stating [(setting, StatedMet) | obligation <- if holder then gplCombinedDeclared else gplDeclared, Just setting <- [settingOf obligation]],
                      manifestCopyrightHeld = Map.fromList ([("app", "Its author wrote all of it.") | app == LicenseNameMIT] ++ [("holder", "Its author wrote all of it but gplcode.") | held]),
                      manifestPackages =
                        [ (package "app" "1" [ExpressionLeaf app])
                            { packageOurs = OwnershipOurs,
                              packageDistributed = DistributionGiven
                            },
                          static "mit"
                        ]
                          ++ [(cLibrary "holder") {packageLinkedIn = LinkageLinkedIn} | holder],
                      manifestParts = Map.fromList [("holder", emptyPartOverride {partOverrideVendored = Just (VendoredDeclaration [VendoredCode "gplcode" [LicenseNameGPL3Only] Nothing] "Looked through.")}) | holder]
                    }
                  noInputs {oweInputsClosure = [StorePath "/nix/store/h-app-1"]}
              )
        )
        [(LicenseNameGPL3Only, False, False), (LicenseNameMIT, True, False), (LicenseNameMIT, True, True)]
        `shouldBe` replicate 3 (Right [("mit", [ObligationSourced (SourcedInWhole LicenseNameGPL3Only)])])

    it "owes the source of a part in a whole for what asks for the source of what it is in, as Sleepycat does, to those given copies or using it over a network, even where it is in source form, but not for the LGPL" $
      map
        ( \(license, delivery, declared) ->
            fmap
              (\obligations -> [(owedPartName part, [obligation | obligation@(ObligationSourced (SourcedInWhole _)) <- concat (Map.elems (owedPartOwedTo part))]) | part <- unObligations obligations, owedPartName part `elem` ["mit", "script"]])
              ( runWithEveryPackageStaticAndHaskellOnly
                  emptyManifest
                    { manifestAudiences =
                        Map.singleton
                          "recipients"
                          ( recipients
                              { audienceOwnSource = OwnSourceReceived,
                                audienceDelivery = delivery
                              }
                          ),
                      manifestPolicy = stating [(setting, StatedMet) | obligation <- declared, Just setting <- [settingOf obligation]],
                      manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
                      manifestPackages =
                        [ (package "app" "1" [ExpressionLeaf LicenseNameMIT])
                            { packageOurs = OwnershipOurs,
                              packageDistributed = DistributionGiven
                            },
                          (static "asking") {packageLicenses = [ExpressionLeaf license]},
                          static "mit",
                          static "script"
                        ],
                      manifestParts = Map.singleton "script" emptyPartOverride {partOverrideForm = Just (FormOverride FormSource "It is a script.")}
                    }
                  noInputs {oweInputsClosure = [StorePath "/nix/store/h-app-1"]}
              )
        )
        [ (LicenseNameSleepycat, DeliveryCopies, []),
          (LicenseNameAGPL3Only, DeliveryService, [ObligationAttested AttestedNoFurtherRestrictions, ObligationAttested AttestedNoConflictingObligations, ObligationAttested AttestedBuildScripts]),
          (LicenseNameLGPL21Only, DeliveryCopies, gplCombinedDeclared)
        ]
        `shouldBe` [ Right [("mit", [ObligationSourced (SourcedInWhole LicenseNameSleepycat)]), ("script", [])],
                     Right [("mit", [ObligationSourced (SourcedInWhole LicenseNameAGPL3Only)]), ("script", [ObligationSourced (SourcedInWhole LicenseNameAGPL3Only)])],
                     Right [("mit", []), ("script", [])]
                   ]

    it "owes what the later version of a part's license asks, where the whole it is part of may be offered only under that version" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestAudiences =
              Map.singleton
                "recipients"
                ( recipients
                    { audienceOwnSource = OwnSourceReceived,
                      audienceUserProduct = UserProductIncluded
                    }
                ),
            manifestPolicy = stating [(setting, StatedMet) | obligation <- gplCombinedDeclared, Just setting <- [settingOf obligation]],
            manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
            manifestPackages =
              [ (package "app" "1" [ExpressionLeaf LicenseNameMIT])
                  { packageOurs = OwnershipOurs,
                    packageDistributed = DistributionGiven
                  },
                (static "gpl-or-later") {packageLicenses = [ExpressionLeaf LicenseNameGPL2OrLater]},
                (static "apache") {packageLicenses = [ExpressionLeaf LicenseNameApache2]}
              ]
          }
        noInputs {oweInputsClosure = [StorePath "/nix/store/h-app-1"]}
        `shouldBe` Left [OweProblemUnmet "gpl-or-later" Nothing "recipients" (Activation LicenseNameGPL3Only "§6" (ObligationAttested AttestedInstallationInformation)) (UnmetUnstated (SettingClaim ClaimGivesInstallationInformation))]

    it "uses under a later version of their license only what is in the whole: the code of others a part holds and an extra part compiled, loaded, embedded or served, but not what is only shipped" $
      fmap
        ( \obligations ->
            [ (owedPartName part, owedPartLaterVersions part, map owedVendoredLaterVersions (owedPartVendored part), [target | byAudience <- owedPartOwedTo part : map owedVendoredOwedTo (owedPartVendored part), ObligationOfProgram (OfProgramCombinedUnder target) <- concat (Map.elems byAudience)])
            | part <- unObligations obligations
            ]
        )
        ( runWithEveryPackageStaticAndHaskellOnly
            emptyManifest
              { manifestAudiences = Map.singleton "recipients" recipients {audienceOwnSource = OwnSourceReceived},
                manifestPolicy = stating [(setting, StatedMet) | obligation <- gplCombinedDeclared, Just setting <- [settingOf obligation]],
                manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it."), ("ours-lib", "Its author wrote all of it but gplcode.")],
                manifestPackages =
                  [ (package "app" "1" [ExpressionLeaf LicenseNameMIT])
                      { packageOurs = OwnershipOurs,
                        packageDistributed = DistributionGiven
                      },
                    (static "gpl-or-later") {packageLicenses = [ExpressionLeaf LicenseNameGPL2OrLater]},
                    (static "apache") {packageLicenses = [ExpressionLeaf LicenseNameApache2]},
                    (cLibrary "ours-lib") {packageLinkedIn = LinkageLinkedIn},
                    (cLibrary "bundling") {packageLinkedIn = LinkageLinkedIn},
                    package "tool" "1" [ExpressionLeaf LicenseNameGPL2OrLater]
                  ],
                manifestParts =
                  Map.fromList
                    [ (name, emptyPartOverride {partOverrideVendored = Just (VendoredDeclaration [VendoredCode "gplcode" [LicenseNameGPL2OrLater] Nothing] "Looked through.")})
                    | name <- ["ours-lib", "bundling"]
                    ],
                manifestExtraParts =
                  [ ExtraPart "asset" "1" [LicenseNameGPL2OrLater] SectionEmbedded,
                    ExtraPart "web" "1" [LicenseNameGPL2OrLater] SectionServed,
                    ExtraPart "doc" "1" [LicenseNameGPL2OrLater] SectionShipped
                  ]
              }
            noInputs {oweInputsClosure = [StorePath "/nix/store/h-app-1", StorePath "/nix/store/h-tool-1"]}
        )
        `shouldBe` Right
          [ ("apache", [], [], []),
            ("bundling", [], [[LicenseNameGPL3Only]], [LicenseNameGPL3Only]),
            ("gpl-or-later", [LicenseNameGPL3Only], [], [LicenseNameGPL3Only]),
            ("ours-lib", [], [[LicenseNameGPL3Only]], [LicenseNameGPL3Only]),
            ("doc", [], [], []),
            ("tool", [], [], []),
            ("asset", [LicenseNameGPL3Only], [], [LicenseNameGPL3Only]),
            ("web", [LicenseNameGPL3Only], [], [LicenseNameGPL3Only])
          ]

    it "refuses a part that one act uses under a later version of its license and another under its own, which one entry of a licenses page could not show" $ do
      let manifestWith :: [Package] -> Manifest
          manifestWith others =
            emptyManifest
              { manifestAudiences = Map.singleton "recipients" recipients {audienceOwnSource = OwnSourceReceived},
                manifestPolicy = stating [(setting, StatedMet) | obligation <- gplCombinedDeclared, Just setting <- [settingOf obligation]],
                manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
                manifestPackages =
                  [ (package "app" "1" [ExpressionLeaf LicenseNameMIT])
                      { packageOurs = OwnershipOurs,
                        packageDistributed = DistributionGiven
                      },
                    (static "gpl-or-later") {packageLicenses = [ExpressionLeaf LicenseNameGPL2OrLater]}
                  ]
                    ++ others
              }
      let viewOf :: Text -> Manifest -> ActView
          viewOf name manifest =
            ActView
              { actViewName = ActName name,
                actViewHandsOn = HandsOnClosure,
                actViewManifest = manifest,
                actViewParts = Map.empty,
                actViewInputs = withEveryPackageStaticAndHaskellOnly manifest noInputs {oweInputsClosure = [StorePath "/nix/store/h-app-1"]}
              }
      obligationsOf [viewOf "alone" (manifestWith []), viewOf "with-apache" (manifestWith [(static "apache") {packageLicenses = [ExpressionLeaf LicenseNameApache2]}])]
        `shouldBe` Left [OweProblemActsDiffer SectionStatic "gpl-or-later" "1" ("its licenses" :| [])]

    it "lists the later version a part's license is used under, owing what it asks, only where the whole may not be offered under the part's own version" $
      map
        ( \others ->
            fmap
              (filter ((== "gpl-or-later") . owedPartName) . unObligations)
              ( runWithEveryPackageStaticAndHaskellOnly
                  emptyManifest
                    { manifestAudiences =
                        Map.singleton
                          "recipients"
                          ( recipients
                              { audienceOwnSource = OwnSourceReceived,
                                audienceUserProduct = UserProductIncluded
                              }
                          ),
                      manifestPolicy = stating [(setting, StatedMet) | obligation <- ObligationAttested AttestedInstallationInformation : gplCombinedDeclared, Just setting <- [settingOf obligation]],
                      manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
                      manifestPackages =
                        [ (package "app" "1" [ExpressionLeaf LicenseNameMIT])
                            { packageOurs = OwnershipOurs,
                              packageDistributed = DistributionGiven
                            },
                          (static "gpl-or-later") {packageLicenses = [ExpressionLeaf LicenseNameGPL2OrLater]}
                        ]
                          ++ others
                    }
                  noInputs {oweInputsClosure = [StorePath "/nix/store/h-app-1"]}
              )
        )
        [[], [(static "apache") {packageLicenses = [ExpressionLeaf LicenseNameApache2]}]]
        `shouldBe` [ -- Under the GPL 2, which the whole may be offered under,
                     -- nothing owes installation information.
                     Left [OweProblemSettingUnneeded (SettingClaim ClaimGivesInstallationInformation)],
                     Right
                       [ ( owed
                             "gpl-or-later"
                             "1"
                             SectionStatic
                             [LicenseNameGPL2OrLater]
                             [ObligationShown ShownNotice, ObligationSourced SourcedSource, ObligationOfProgram (OfProgramCombinedUnder LicenseNameGPL3Only), ObligationOfProgram OfProgramRuntimeNotices, ObligationAttested AttestedInstallationInformation, ObligationAttested AttestedNoFurtherRestrictions, ObligationAttested AttestedNoConflictingObligations, ObligationAttested AttestedBuildScripts]
                         )
                           { owedPartLaterVersions = [LicenseNameGPL3Only]
                           }
                       ]
                   ]

    it "takes a program of others that is only shipped to bear neither on the license the whole may be offered under nor on whose source the whole asks for" $
      fmap
        (\obligations -> [(owedPartName part, owedPartLaterVersions part, [obligation | obligation@(ObligationSourced (SourcedInWhole _)) <- concat (Map.elems (owedPartOwedTo part))]) | part <- unObligations obligations])
        ( runWithEveryPackageStaticAndHaskellOnly
            emptyManifest
              { manifestAudiences = Map.singleton "recipients" recipients {audienceOwnSource = OwnSourceReceived},
                manifestPolicy = stating [(setting, StatedMet) | obligation <- gplCombinedDeclared, Just setting <- [settingOf obligation]],
                manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
                manifestPackages =
                  [ (package "app" "1" [ExpressionLeaf LicenseNameMIT])
                      { packageOurs = OwnershipOurs,
                        packageDistributed = DistributionGiven
                      },
                    (static "gpl-or-later") {packageLicenses = [ExpressionLeaf LicenseNameGPL2OrLater]},
                    (static "apache") {packageLicenses = [ExpressionLeaf LicenseNameApache2]},
                    package "tool" "1" [ExpressionLeaf LicenseNameGPL2Only]
                  ]
              }
            noInputs {oweInputsClosure = [StorePath "/nix/store/h-app-1", StorePath "/nix/store/h-tool-1"]}
        )
        `shouldBe` Right
          [ ("apache", [], [ObligationSourced (SourcedInWhole LicenseNameGPL3Only)]),
            ("gpl-or-later", [LicenseNameGPL3Only], []),
            ("tool", [], [])
          ]

    it "owes the source of a part in a whole only to the audiences a license of a part in it asks that for" $
      fmap
        (\obligations -> [(owedPartName part, owedPartOwedTo part) | part <- unObligations obligations, owedPartName part == "free"])
        ( runWithEveryPackageStaticAndHaskellOnly
            emptyManifest
              { manifestAudiences =
                  Map.fromList
                    [ ("recipients", recipients {audienceOwnSource = OwnSourceReceived}),
                      ( "visitors",
                        recipients
                          { audienceOwnSource = OwnSourceReceived,
                            audienceDelivery = DeliveryService
                          }
                      )
                    ],
                manifestPolicy = stating [(setting, StatedMet) | obligation <- gplCombinedDeclared, Just setting <- [settingOf obligation]],
                manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
                manifestPackages =
                  [ (package "app" "1" [ExpressionLeaf LicenseNameMIT])
                      { packageOurs = OwnershipOurs,
                        packageDistributed = DistributionGiven
                      },
                    (static "gpl") {packageLicenses = [ExpressionLeaf LicenseNameGPL3Only]},
                    (static "free") {packageLicenses = [ExpressionLeaf LicenseNameCC0]}
                  ]
              }
            noInputs {oweInputsClosure = [StorePath "/nix/store/h-app-1"]}
        )
        `shouldBe` Right [("free", Map.singleton "recipients" [ObligationSourced (SourcedInWhole LicenseNameGPL3Only)])]

    it "owes the source of a part in a whole as its entry says, but for what it waives, and not to those using it over a network where it says those are owed nothing" $
      map
        ( \obligationsOverride ->
            fmap
              (\obligations -> [(owedPartName part, owedPartOwedTo part) | part <- unObligations obligations, owedPartName part == "mit"])
              ( runWithEveryPackageStaticAndHaskellOnly
                  emptyManifest
                    { manifestAudiences =
                        Map.fromList
                          [ ("recipients", recipients {audienceOwnSource = OwnSourceReceived}),
                            ( "visitors",
                              recipients
                                { audienceOwnSource = OwnSourceReceived,
                                  audienceDelivery = DeliveryService
                                }
                            )
                          ],
                      manifestPolicy = stating [(setting, StatedMet) | obligation <- gplCombinedDeclared, Just setting <- [settingOf obligation]],
                      manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
                      manifestPackages =
                        [ (package "app" "1" [ExpressionLeaf LicenseNameMIT])
                            { packageOurs = OwnershipOurs,
                              packageDistributed = DistributionGiven
                            },
                          (static "agpl") {packageLicenses = [ExpressionLeaf LicenseNameAGPL3Only]},
                          static "mit"
                        ],
                      manifestParts = Map.singleton "mit" emptyPartOverride {partOverrideObligations = Just obligationsOverride}
                    }
                  noInputs {oweInputsClosure = [StorePath "/nix/store/h-app-1"]}
              )
        )
        [ ObligationsOverride (Just Waived) Nothing Nothing "Its notice is shown elsewhere.",
          ObligationsOverride Nothing Nothing (Just Waived) "Its users never interact with it."
        ]
        `shouldBe` [ Right
                       [ ( "mit",
                           Map.fromList
                             [ ("recipients", [ObligationSourced (SourcedInWhole LicenseNameAGPL3Only)]),
                               ("visitors", [ObligationSourced (SourcedInWhole LicenseNameAGPL3Only)])
                             ]
                         )
                       ],
                     Right [("mit", Map.singleton "recipients" [ObligationShown ShownNotice, ObligationSourced (SourcedInWhole LicenseNameAGPL3Only)])]
                   ]

    it "owes the source of a part in a whole once for each license that asks for it, however many parts, or codes of others they hold, are under that license" $
      map
        ( \(others, parts, held) ->
            fmap
              (\obligations -> [(owedPartName part, owedPartOwedTo part) | part <- unObligations obligations, owedPartName part == "free"])
              ( runWithEveryPackageStaticAndHaskellOnly
                  emptyManifest
                    { manifestAudiences = Map.singleton "recipients" recipients {audienceOwnSource = OwnSourceReceived},
                      manifestPolicy = stating [(setting, StatedMet) | obligation <- gplCombinedDeclared, Just setting <- [settingOf obligation]],
                      manifestCopyrightHeld = Map.fromList ([("app", "Its author wrote all of it.")] ++ [("holder", "Its author wrote all of it but its codes of others.") | held]),
                      manifestPackages =
                        [ (package "app" "1" [ExpressionLeaf LicenseNameMIT])
                            { packageOurs = OwnershipOurs,
                              packageDistributed = DistributionGiven
                            },
                          (static "free") {packageLicenses = [ExpressionLeaf LicenseNameCC0]}
                        ]
                          ++ others,
                      manifestParts = parts
                    }
                  noInputs {oweInputsClosure = [StorePath "/nix/store/h-app-1"]}
              )
        )
        [ ( [(static "gpl") {packageLicenses = [ExpressionLeaf LicenseNameGPL3Only]}, (static "also-gpl") {packageLicenses = [ExpressionLeaf LicenseNameGPL3Only]}],
            Map.empty,
            False
          ),
          ( [ (cLibrary "holder")
                { packageLicenses = [ExpressionLeaf LicenseNameGPL3Only],
                  packageLinkedIn = LinkageLinkedIn
                }
            ],
            Map.singleton "holder" emptyPartOverride {partOverrideVendored = Just (VendoredDeclaration [VendoredCode "gplcode" [LicenseNameGPL3Only] Nothing] "Looked through.")},
            False
          ),
          ( [(cLibrary "holder") {packageLinkedIn = LinkageLinkedIn}],
            Map.singleton "holder" emptyPartOverride {partOverrideVendored = Just (VendoredDeclaration [VendoredCode "gplcode" [LicenseNameGPL3Only] Nothing, VendoredCode "more-gplcode" [LicenseNameGPL3Only] Nothing] "Looked through.")},
            True
          )
        ]
        `shouldBe` replicate 3 (Right [("free", Map.singleton "recipients" [ObligationSourced (SourcedInWhole LicenseNameGPL3Only)])])

    it "uses each license of a whole under the later version the whole needs, in the forms code under it is in" $
      map
        ( \(others, parts) ->
            fmap
              (\obligations -> [(owedPartName part, owedPartLaterVersions part) | part <- unObligations obligations, owedPartName part /= "app"])
              ( runWithEveryPackageStaticAndHaskellOnly
                  emptyManifest
                    { manifestAudiences = Map.singleton "recipients" recipients {audienceOwnSource = OwnSourceReceived},
                      manifestPolicy = stating [(setting, StatedMet) | obligation <- gplCombinedDeclared, Just setting <- [settingOf obligation]],
                      manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
                      manifestPackages =
                        (package "app" "1" [ExpressionLeaf LicenseNameMIT])
                          { packageOurs = OwnershipOurs,
                            packageDistributed = DistributionGiven
                          }
                          : others,
                      manifestParts = parts
                    }
                  noInputs {oweInputsClosure = [StorePath "/nix/store/h-app-1"]}
              )
        )
        [ ([(static "gpl-1-or-later") {packageLicenses = [ExpressionLeaf LicenseNameGPL1OrLater]}, (static "gpl-2") {packageLicenses = [ExpressionLeaf LicenseNameGPL2Only]}], Map.empty),
          ([(static "gpl-1-or-later") {packageLicenses = [ExpressionLeaf LicenseNameGPL1OrLater]}, (static "gpl-3") {packageLicenses = [ExpressionLeaf LicenseNameGPL3Only]}], Map.empty),
          ([(static "gpl-1-or-later") {packageLicenses = [ExpressionLeaf LicenseNameGPL1OrLater]}, (static "apache") {packageLicenses = [ExpressionLeaf LicenseNameApache2]}], Map.empty),
          ( [ (static "gpl-or-later") {packageLicenses = [ExpressionLeaf LicenseNameGPL2OrLater]},
              (static "apache") {packageLicenses = [ExpressionLeaf LicenseNameApache2]},
              (static "excepted") {packageLicenses = [ExpressionLeaf (LicenseNameWith LicenseNameGPL2Only ExceptionNameGCC20)]},
              static "script"
            ],
            Map.singleton "script" emptyPartOverride {partOverrideForm = Just (FormOverride FormSource "It is a script.")}
          ),
          ( [ (static "gpl-or-later") {packageLicenses = [ExpressionLeaf LicenseNameGPL2OrLater]},
              (static "apache") {packageLicenses = [ExpressionLeaf LicenseNameApache2]},
              (static "excepted") {packageLicenses = [ExpressionLeaf (LicenseNameWith LicenseNameGPL2Only ExceptionNameGCC20)]}
            ],
            Map.singleton "excepted" emptyPartOverride {partOverrideForm = Just (FormOverride FormSource "It is compiled in from source.")}
          )
        ]
        `shouldBe` [ Right [("gpl-1-or-later", [LicenseNameGPL2Only]), ("gpl-2", [])],
                     Right [("gpl-1-or-later", [LicenseNameGPL3Only]), ("gpl-3", [])],
                     Right [("apache", []), ("gpl-1-or-later", [LicenseNameGPL3Only])],
                     Right [("apache", []), ("excepted", []), ("gpl-or-later", [LicenseNameGPL3Only]), ("script", [])],
                     Left
                       [ OweProblemCombinationRefused
                           "excepted"
                           LicenseNameGPL2Only
                           "apache"
                           Refusal
                             { refusalLicense = LicenseNameApache2,
                               refusalGrants = [WholeGrant LicenseNameApache2 "§4" (WholeLicensesOnly [LicenseNameGPL3Only, LicenseNameGPL3OrLater, LicenseNameAGPL3Only, LicenseNameAGPL3OrLater])]
                             }
                       ]
                   ]

    it "uses an extra part in a whole under the later version of its license the whole needs, owing what that asks, and asking for the source of the whole under it" $
      map
        ( \userProduct ->
            fmap
              (\obligations -> [(owedPartName part, owedPartLaterVersions part, [obligation | obligation@(ObligationSourced (SourcedInWhole _)) <- concat (Map.elems (owedPartOwedTo part))]) | part <- unObligations obligations, owedPartName part /= "app"])
              ( runWithEveryPackageStaticAndHaskellOnly
                  emptyManifest
                    { manifestAudiences =
                        Map.singleton
                          "recipients"
                          ( recipients
                              { audienceOwnSource = OwnSourceReceived,
                                audienceUserProduct = userProduct
                              }
                          ),
                      manifestPolicy = stating [(setting, StatedMet) | obligation <- gplCombinedDeclared, Just setting <- [settingOf obligation]],
                      manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
                      manifestPackages =
                        [ (package "app" "1" [ExpressionLeaf LicenseNameMIT])
                            { packageOurs = OwnershipOurs,
                              packageDistributed = DistributionGiven
                            },
                          (static "apache") {packageLicenses = [ExpressionLeaf LicenseNameApache2]},
                          static "mit"
                        ],
                      manifestExtraParts = [ExtraPart "asset" "1" [LicenseNameGPL2OrLater] SectionEmbedded]
                    }
                  noInputs {oweInputsClosure = [StorePath "/nix/store/h-app-1"]}
              )
        )
        [UserProductNone, UserProductIncluded]
        `shouldBe` [ Right
                       [ ("apache", [], [ObligationSourced (SourcedInWhole LicenseNameGPL3Only)]),
                         ("mit", [], [ObligationSourced (SourcedInWhole LicenseNameGPL3Only)]),
                         ("asset", [LicenseNameGPL3Only], [])
                       ],
                     Left [OweProblemUnmet "asset" Nothing "recipients" (Activation LicenseNameGPL3Only "§6" (ObligationAttested AttestedInstallationInformation)) (UnmetUnstated (SettingClaim ClaimGivesInstallationInformation))]
                   ]

    it "takes what of ours an act gives, whose copyright we do not hold, to ask what its licenses ask of the whole it makes one program with, under the later version the whole needs, as code compiled in in its form, of those it is owed to" $
      map
        ( \(app, parts, audiences, declared) ->
            fmap
              (\obligations -> [(owedPartName part, owedPartLaterVersions part, [obligation | obligation@(ObligationSourced (SourcedInWhole _)) <- concat (Map.elems (owedPartOwedTo part))]) | part <- unObligations obligations])
              ( runWithEveryPackageStaticAndHaskellOnly
                  emptyManifest
                    { manifestAudiences = audiences,
                      manifestPolicy = stating [(setting, StatedMet) | obligation <- declared, Just setting <- [settingOf obligation]],
                      manifestPackages =
                        [ (package "app" "1" [ExpressionLeaf app])
                            { packageOurs = OwnershipOurs,
                              packageDistributed = DistributionGiven
                            },
                          (static "apache") {packageLicenses = [ExpressionLeaf LicenseNameApache2]}
                        ],
                      manifestParts = parts
                    }
                  noInputs {oweInputsClosure = [StorePath "/nix/store/h-app-1"]}
              )
        )
        [ (LicenseNameGPL2OrLater, Map.empty, Map.singleton "recipients" recipients {audienceOwnSource = OwnSourceReceived}, gplDeclared),
          (LicenseNameGPL3Only, Map.empty, Map.singleton "recipients" recipients {audienceOwnSource = OwnSourceReceived}, gplDeclared),
          (LicenseNameWith LicenseNameGPL2Only ExceptionNameGCC20, Map.empty, Map.singleton "recipients" recipients {audienceOwnSource = OwnSourceReceived}, gplDeclared),
          (LicenseNameWith LicenseNameGPL2Only ExceptionNameGCC20, Map.singleton "app" emptyPartOverride {partOverrideForm = Just (FormOverride FormSource "It is a script.")}, Map.singleton "recipients" recipients {audienceOwnSource = OwnSourceReceived}, [ObligationAttested AttestedNoFurtherRestrictions, ObligationAttested AttestedNoConflictingObligations]),
          ( LicenseNameAGPL3Only,
            Map.singleton "app" emptyPartOverride {partOverrideObligations = Just (ObligationsOverride Nothing Nothing (Just Waived) "Its users never interact with it.")},
            Map.singleton
              "visitors"
              recipients
                { audienceOwnSource = OwnSourceReceived,
                  audienceDelivery = DeliveryService
                },
            []
          )
        ]
        `shouldBe` [ Right [("apache", [], [ObligationSourced (SourcedInWhole LicenseNameGPL3Only)]), ("app", [LicenseNameGPL3Only], [])],
                     Right [("apache", [], [ObligationSourced (SourcedInWhole LicenseNameGPL3Only)]), ("app", [], [])],
                     Right [("apache", [], []), ("app", [], [])],
                     Left
                       [ OweProblemCombinationRefused
                           "app"
                           LicenseNameGPL2Only
                           "apache"
                           Refusal
                             { refusalLicense = LicenseNameApache2,
                               refusalGrants = [WholeGrant LicenseNameApache2 "§4" (WholeLicensesOnly [LicenseNameGPL3Only, LicenseNameGPL3OrLater, LicenseNameAGPL3Only, LicenseNameAGPL3OrLater])]
                             }
                       ],
                     Right [("apache", [], []), ("app", [], [])]
                   ]

    it "takes packages of one name and version to be what of ours an act gives, or ours, where any of them is" $
      fmap
        (\obligations -> [(owedPartName part, [obligation | obligation@(ObligationSourced (SourcedInWhole _)) <- concat (Map.elems (owedPartOwedTo part))]) | part <- unObligations obligations])
        ( runWithEveryPackageStaticAndHaskellOnly
            emptyManifest
              { manifestAudiences = Map.singleton "recipients" recipients {audienceOwnSource = OwnSourceReceived},
                manifestPolicy = stating [(setting, StatedMet) | obligation <- gplDeclared, Just setting <- [settingOf obligation]],
                manifestPackages =
                  [ (package "app" "1" [ExpressionLeaf LicenseNameGPL3Only])
                      { packageKey = "/drv/app-lib-1",
                        packageOurs = OwnershipOurs,
                        packageOutputs = [Output "lib" (StorePath "/nix/store/h-app-lib-1")]
                      },
                    (package "app" "1" [ExpressionLeaf LicenseNameGPL3Only])
                      { packageOurs = OwnershipOurs,
                        packageDistributed = DistributionGiven
                      },
                    (static "lib") {packageKey = "/drv/lib-of-others-1"},
                    (static "lib") {packageOurs = OwnershipOurs},
                    static "mit"
                  ]
              }
            noInputs {oweInputsClosure = [StorePath "/nix/store/h-app-1", StorePath "/nix/store/h-app-lib-1"]}
        )
        `shouldBe` Right [("lib", []), ("mit", [ObligationSourced (SourcedInWhole LicenseNameGPL3Only)]), ("app", [])]

    it "uses the code of others a part in a whole holds under the later version of its license the whole needs" $
      fmap
        (\obligations -> [(owedPartName part, [(owedVendoredName code, owedVendoredOwedTo code) | code <- owedPartVendored part], [obligation | obligation@(ObligationSourced (SourcedInWhole _)) <- concat (Map.elems (owedPartOwedTo part))]) | part <- unObligations obligations, owedPartName part `elem` ["holder", "mit"]])
        ( runWithEveryPackageStaticAndHaskellOnly
            emptyManifest
              { manifestAudiences = Map.singleton "recipients" recipients {audienceOwnSource = OwnSourceReceived},
                manifestPolicy = stating [(setting, StatedMet) | obligation <- gplCombinedDeclared, Just setting <- [settingOf obligation]],
                manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
                manifestPackages =
                  [ (package "app" "1" [ExpressionLeaf LicenseNameMIT])
                      { packageOurs = OwnershipOurs,
                        packageDistributed = DistributionGiven
                      },
                    (static "gpl-or-later") {packageLicenses = [ExpressionLeaf LicenseNameGPL2OrLater]},
                    (static "apache") {packageLicenses = [ExpressionLeaf LicenseNameApache2]},
                    (cLibrary "holder") {packageLinkedIn = LinkageLinkedIn},
                    static "mit"
                  ],
                manifestParts = Map.singleton "holder" emptyPartOverride {partOverrideVendored = Just (VendoredDeclaration [VendoredCode "gplcode" [LicenseNameGPL2OrLater] Nothing] "Looked through.")}
              }
            noInputs {oweInputsClosure = [StorePath "/nix/store/h-app-1"]}
        )
        `shouldBe` Right
          [ ( "holder",
              [ ( "gplcode",
                  Map.singleton
                    "recipients"
                    [ObligationShown ShownNotice, ObligationSourced SourcedSource, ObligationOfProgram (OfProgramCombinedUnder LicenseNameGPL3Only), ObligationOfProgram OfProgramRuntimeNotices, ObligationAttested AttestedNoFurtherRestrictions, ObligationAttested AttestedNoConflictingObligations, ObligationAttested AttestedBuildScripts]
                )
              ],
              [ObligationSourced (SourcedInWhole LicenseNameGPL3Only)]
            ),
            ("mit", [], [ObligationSourced (SourcedInWhole LicenseNameGPL3Only)])
          ]

    it "reports an entry that is about no package found nor any extra part of its name and versions as one that can go" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestParts =
              Map.fromList
                [ ("gone", emptyPartOverride {partOverrideUse = Just (UseOverride UseStatic "It is compiled in.")}),
                  ( "versioned",
                    emptyPartOverride
                      { partOverrideVersions = Just ["2"],
                        partOverrideUse = Just (UseOverride UseStatic "It is compiled in.")
                      }
                  )
                ],
            manifestExtraParts =
              [ ExtraPart "other" "1" [LicenseNameMIT] SectionEmbedded,
                ExtraPart "versioned" "1" [LicenseNameMIT] SectionEmbedded
              ]
          }
        noInputs
        `shouldBe` Left [OweProblemStale "gone", OweProblemStale "versioned"]

    it "keeps the classification of the foreign files of a crate that only build scripts depend on, where it is compiled in" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPackages = [(static "lua-src") {packageKind = PackageKindBuildCrate}],
            manifestParts =
              Map.singleton
                "lua-src"
                emptyPartOverride
                  { partOverrideUse = Just (UseOverride UseStatic "Its build script compiles Lua in."),
                    partOverrideCSources = Just (CSources [] [VendoredSources "Lua" [LicenseNameMIT] ["lua/"]] [])
                  }
          }
        noInputs {oweInputsForeignSources = Map.singleton (StorePath "/src/lua-src") (ForeignSourceFiles ["lua/lapi.c"])}
        `shouldBe` Right
          ( Obligations
              [ (owed "lua-src" "1" SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice])
                  { owedPartKind = PartKindRust,
                    owedPartVendored = [OwedVendored "Lua" [LicenseNameMIT] [] (Map.singleton "recipients" [ObligationShown ShownNotice])],
                    owedPartOverridden = [Overridden OverriddenWhatCSources Nothing, Overridden OverriddenWhatUse (Just "Its build script compiles Lua in.")]
                  }
              ]
          )

    it "owes the source of a part in a whole that what of ours an act gives asks for the source of, without asking the whole to be offered under its license, as Sleepycat does" $
      fmap
        (\obligations -> [(owedPartName part, [obligation | obligation@(ObligationSourced (SourcedInWhole _)) <- concat (Map.elems (owedPartOwedTo part))]) | part <- unObligations obligations])
        ( runWithEveryPackageStaticAndHaskellOnly
            emptyManifest
              { manifestAudiences = Map.singleton "recipients" recipients {audienceOwnSource = OwnSourceReceived},
                manifestPolicy = emptyPolicy,
                manifestPackages =
                  [ (package "app" "1" [ExpressionLeaf LicenseNameSleepycat])
                      { packageOurs = OwnershipOurs,
                        packageDistributed = DistributionGiven
                      },
                    static "mit"
                  ]
              }
            noInputs {oweInputsClosure = [StorePath "/nix/store/h-app-1"]}
        )
        `shouldBe` Right [("mit", [ObligationSourced (SourcedInWhole LicenseNameSleepycat)]), ("app", [])]

    it "refuses what of ours an act gives under a license that a part in the whole it makes refuses to be part of" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestAudiences = Map.singleton "recipients" recipients {audienceOwnSource = OwnSourceReceived},
            manifestPolicy = stating [(setting, StatedMet) | obligation <- gplDeclared, Just setting <- [settingOf obligation]],
            manifestPackages =
              [ (package "app" "1" [ExpressionLeaf LicenseNameGPL3Only])
                  { packageOurs = OwnershipOurs,
                    packageDistributed = DistributionGiven
                  },
                (static "bsd") {packageLicenses = [ExpressionLeaf LicenseNameBSD4Clause]}
              ]
          }
        noInputs {oweInputsClosure = [StorePath "/nix/store/h-app-1"]}
        `shouldBe` Left [OweProblemCombinationRefused "app" LicenseNameGPL3Only "bsd" (Refusal LicenseNameBSD4Clause [])]

    it "takes neither a program of others that is only shipped, nor its license, to bear on whether the whole may be offered under one license" $
      void
        ( runWithEveryPackageStaticAndHaskellOnly
            emptyManifest
              { manifestAudiences = Map.singleton "recipients" recipients {audienceOwnSource = OwnSourceReceived},
                manifestPolicy = stating [(setting, StatedMet) | obligation <- gplCombinedDeclared, Just setting <- [settingOf obligation]],
                manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
                manifestPackages =
                  [ (package "app" "1" [ExpressionLeaf LicenseNameMIT])
                      { packageOurs = OwnershipOurs,
                        packageDistributed = DistributionGiven
                      },
                    (static "eupl") {packageLicenses = [ExpressionLeaf LicenseNameEUPL12]},
                    (static "gpl") {packageLicenses = [ExpressionLeaf LicenseNameGPL3Only]},
                    package "tool" "1" [ExpressionLeaf LicenseNameGPL2Only]
                  ]
              }
            noInputs {oweInputsClosure = [StorePath "/nix/store/h-app-1", StorePath "/nix/store/h-tool-1"]}
        )
        `shouldBe` Right ()

    it "takes a boot library compiled into a program of others to be shipped with it" $
      fmap
        (\obligations -> [(owedPartName part, owedPartUse part) | part <- unObligations obligations])
        ( runWithEveryPackageStaticAndHaskellOnly
            emptyManifest
              { manifestPackages =
                  [ package "tool" "1" [ExpressionLeaf LicenseNameMIT],
                    (package "boot" "1" [ExpressionLeaf LicenseNameMIT])
                      { packageKind = PackageKindBoot,
                        packageCompiledInto = ["/drv/tool-1"]
                      }
                  ]
              }
            noInputs
              { oweInputsClosure = [StorePath "/nix/store/h-tool-1"],
                oweInputsForeignSources = Map.singleton (StorePath "/src/boot") (ForeignSourceFiles [])
              }
        )
        `shouldBe` Right [("boot", SectionShipped), ("tool", SectionShipped)]

    it "takes a crate that only build scripts depend on to be used as licensure's entry of it says" $
      fmap
        (\obligations -> [(owedPartName part, owedPartUse part) | part <- unObligations obligations])
        ( runWithEveryPackageStaticAndHaskellOnly
            emptyManifest
              { manifestPackages = [(static "crate") {packageKind = PackageKindBuildCrate}],
                manifestKnown = Map.singleton "crate" emptyPartOverride {partOverrideUse = Just (UseOverride UseShipped "It is shipped.")}
              }
            noInputs {oweInputsForeignSources = Map.singleton (StorePath "/src/crate") (ForeignSourceFiles [])}
        )
        `shouldBe` Right [("crate", SectionShipped)]

    it "accepts parts in one whole that may all be under one license, where one of them permits that license only as object code" $
      map
        ( \override ->
            void
              ( runWithEveryPackageStaticAndHaskellOnly
                  emptyManifest
                    { manifestAudiences = Map.singleton "recipients" recipients {audienceOwnSource = OwnSourceReceived},
                      manifestPolicy = stating [(setting, StatedMet) | obligation <- ObligationOfProgram OfProgramRuntimeNotices : gplCombinedDeclared, Just setting <- [settingOf obligation]],
                      manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
                      manifestPackages =
                        [ (package "app" "1" [ExpressionLeaf LicenseNameMIT])
                            { packageOurs = OwnershipOurs,
                              packageDistributed = DistributionGiven
                            },
                          (static "lgpl") {packageLicenses = [ExpressionLeaf LicenseNameLGPL21Only]},
                          (static "eupl") {packageLicenses = [ExpressionLeaf LicenseNameEUPL12]},
                          (static "apache") {packageLicenses = [ExpressionLeaf LicenseNameApache2]},
                          (static "excepted") {packageLicenses = [ExpressionLeaf (LicenseNameWith LicenseNameGPL2Only ExceptionNameGCC20)]}
                        ],
                      manifestParts = maybe Map.empty (\form -> Map.singleton "excepted" emptyPartOverride {partOverrideForm = Just (FormOverride form "As this test says.")}) override
                    }
                  noInputs {oweInputsClosure = [StorePath "/nix/store/h-app-1"]}
              )
        )
        [Nothing, Just FormSource]
        `shouldBe` [ Right (),
                     Left
                       [ OweProblemCombinationRefused "eupl" LicenseNameEUPL12 "apache" (Refusal LicenseNameApache2 [WholeGrant LicenseNameApache2 "§4" (WholeLicensesOnly [LicenseNameGPL3Only, LicenseNameGPL3OrLater, LicenseNameAGPL3Only, LicenseNameAGPL3OrLater])]),
                         OweProblemCombinationRefused "eupl" LicenseNameEUPL12 "excepted" (Refusal (LicenseNameWith LicenseNameGPL2Only ExceptionNameGCC20) []),
                         OweProblemCombinationRefused "eupl" LicenseNameEUPL12 "lgpl" (Refusal LicenseNameLGPL21Only [WholeGrant LicenseNameLGPL21Only "§3" (WholeLicensesOnly [LicenseNameGPL2Only, LicenseNameGPL2OrLater, LicenseNameGPL3Only, LicenseNameGPL3OrLater, LicenseNameAGPL3Only, LicenseNameAGPL3OrLater])]),
                         OweProblemCombinationRefused "excepted" LicenseNameGPL2Only "apache" (Refusal LicenseNameApache2 [WholeGrant LicenseNameApache2 "§4" (WholeLicensesOnly [LicenseNameGPL3Only, LicenseNameGPL3OrLater, LicenseNameAGPL3Only, LicenseNameAGPL3OrLater])])
                       ]
                   ]

    it "accepts code under an exception for object code in a whole under another license only as object code" $
      map
        ( \override ->
            void
              ( runWithEveryPackageStaticAndHaskellOnly
                  emptyManifest
                    { manifestAudiences = Map.singleton "recipients" recipients {audienceOwnSource = OwnSourceReceived},
                      manifestPolicy = stating [(setting, StatedMet) | obligation <- ObligationOfProgram OfProgramRuntimeNotices : gplCombinedDeclared, Just setting <- [settingOf obligation]],
                      manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
                      manifestPackages =
                        [ (package "app" "1" [ExpressionLeaf LicenseNameMIT])
                            { packageOurs = OwnershipOurs,
                              packageDistributed = DistributionGiven
                            },
                          (static "gpl") {packageLicenses = [ExpressionLeaf LicenseNameGPL3Only]},
                          (static "excepted") {packageLicenses = [ExpressionLeaf (LicenseNameWith LicenseNameGPL2Only ExceptionNameGCC20)]}
                        ],
                      manifestParts = maybe Map.empty (\form -> Map.singleton "excepted" emptyPartOverride {partOverrideForm = Just (FormOverride form "As this test says.")}) override
                    }
                  noInputs {oweInputsClosure = [StorePath "/nix/store/h-app-1"]}
              )
        )
        [Nothing, Just FormSource]
        `shouldBe` [ Right (),
                     Left
                       [ OweProblemCombinationRefused "excepted" LicenseNameGPL2Only "gpl" (Refusal LicenseNameGPL3Only [WholeGrant LicenseNameGPL3Only "§13" (WholeLicensesOnly [LicenseNameAGPL3Only, LicenseNameAGPL3OrLater])]),
                         OweProblemCombinationRefused "gpl" LicenseNameGPL3Only "excepted" (Refusal (LicenseNameWith LicenseNameGPL2Only ExceptionNameGCC20) [])
                       ]
                   ]

    it "refuses parts in one whole whose licenses may not be combined, though what is ours may be under each" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestAudiences = Map.singleton "recipients" recipients {audienceOwnSource = OwnSourceReceived},
            manifestPolicy = stating [(setting, StatedMet) | obligation <- gplCombinedDeclared, Just setting <- [settingOf obligation]],
            manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
            manifestPackages =
              [ (package "app" "1" [ExpressionLeaf LicenseNameMIT])
                  { packageOurs = OwnershipOurs,
                    packageDistributed = DistributionGiven
                  },
                (static "gpl") {packageLicenses = [ExpressionLeaf LicenseNameGPL2Only]},
                (static "apache") {packageLicenses = [ExpressionLeaf LicenseNameApache2]}
              ]
          }
        noInputs {oweInputsClosure = [StorePath "/nix/store/h-app-1"]}
        `shouldBe` Left
          [ OweProblemCombinationRefused
              "gpl"
              LicenseNameGPL2Only
              "apache"
              Refusal
                { refusalLicense = LicenseNameApache2,
                  refusalGrants = [WholeGrant LicenseNameApache2 "§4" (WholeLicensesOnly [LicenseNameGPL3Only, LicenseNameGPL3OrLater, LicenseNameAGPL3Only, LicenseNameAGPL3OrLater])]
                }
          ]

    it "owes the notice of what is compiled into a program of others, which is shipped with it in object form" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestAudiences = Map.singleton "recipients" recipients {audienceOwnSource = OwnSourceReceived},
            manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
            manifestPackages =
              [ (package "app" "1" [ExpressionLeaf LicenseNameMIT])
                  { packageOurs = OwnershipOurs,
                    packageDistributed = DistributionGiven
                  },
                package "tool" "1" [ExpressionLeaf LicenseNameMIT],
                (package "slib" "1" [ExpressionLeaf LicenseNameMIT]) {packageCompiledInto = ["/drv/tool-1"]}
              ]
          }
        noInputs
          { oweInputsClosure = [StorePath "/nix/store/h-app-1", StorePath "/nix/store/h-tool-1"],
            oweInputsObject = Set.fromList [StorePath "/nix/store/h-tool-1"],
            oweInputsStatic = Set.fromList [StorePath "/nix/store/h-slib-1"]
          }
        `shouldBe` Right
          ( Obligations
              [ OwedPart
                  { owedPartName = "slib",
                    owedPartKind = PartKindHaskell,
                    owedPartActs = ["act"],
                    owedPartVersion = "1",
                    owedPartUse = SectionShipped,
                    owedPartForm = FormObject,
                    owedPartLicenses = [LicenseNameMIT],
                    owedPartChosenFrom = Nothing,
                    owedPartSource = Just (StorePath "/src/slib"),
                    owedPartSources = [StoreSource (StorePath "/src/slib") Nothing Nothing],
                    owedPartOwedTo = Map.singleton "recipients" [ObligationShown ShownNotice],
                    owedPartChanges = [],
                    owedPartVendored = [],
                    owedPartLaterVersions = [],
                    owedPartOverridden = []
                  },
                OwedPart
                  { owedPartName = "tool",
                    owedPartKind = PartKindHaskell,
                    owedPartActs = ["act"],
                    owedPartVersion = "1",
                    owedPartUse = SectionShipped,
                    owedPartForm = FormObject,
                    owedPartLicenses = [LicenseNameMIT],
                    owedPartChosenFrom = Nothing,
                    owedPartSource = Just (StorePath "/src/tool"),
                    owedPartSources = [StoreSource (StorePath "/src/tool") Nothing Nothing],
                    owedPartOwedTo = Map.singleton "recipients" [ObligationShown ShownNotice],
                    owedPartChanges = [],
                    owedPartVendored = [],
                    owedPartLaterVersions = [],
                    owedPartOverridden = []
                  }
              ]
          )

    it "holds what it hands on of others to what the license of each asks of a copy of it, and not to whether its authors may combine it with the rest" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestAudiences = Map.singleton "recipients" recipients,
            manifestPolicy = stating [(setting, StatedMet) | obligation <- gplDeclared, Just setting <- [settingOf obligation]],
            manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
            manifestPackages =
              [ (package "app" "1" [ExpressionLeaf LicenseNameMIT])
                  { packageOurs = OwnershipOurs,
                    packageDistributed = DistributionGiven
                  },
                package "tool" "1" [ExpressionLeaf LicenseNameGPL2Only],
                package "libapache" "1" [ExpressionLeaf LicenseNameApache2]
              ]
          }
        noInputs
          { oweInputsClosure = map StorePath ["/nix/store/h-app-1", "/nix/store/h-tool-1", "/nix/store/h-libapache-1"],
            oweInputsObject = Set.fromList (map StorePath ["/nix/store/h-tool-1", "/nix/store/h-libapache-1"])
          }
        `shouldBe` Right
          ( Obligations
              [ OwedPart
                  { owedPartName = "libapache",
                    owedPartKind = PartKindHaskell,
                    owedPartActs = ["act"],
                    owedPartVersion = "1",
                    owedPartUse = SectionShipped,
                    owedPartForm = FormObject,
                    owedPartLicenses = [LicenseNameApache2],
                    owedPartChosenFrom = Nothing,
                    owedPartSource = Just (StorePath "/src/libapache"),
                    owedPartSources = [StoreSource (StorePath "/src/libapache") Nothing Nothing],
                    owedPartOwedTo = Map.singleton "recipients" [ObligationShown ShownNotice],
                    owedPartChanges = [],
                    owedPartVendored = [],
                    owedPartLaterVersions = [],
                    owedPartOverridden = []
                  },
                OwedPart
                  { owedPartName = "tool",
                    owedPartKind = PartKindHaskell,
                    owedPartActs = ["act"],
                    owedPartVersion = "1",
                    owedPartUse = SectionShipped,
                    owedPartForm = FormObject,
                    owedPartLicenses = [LicenseNameGPL2Only],
                    owedPartChosenFrom = Nothing,
                    owedPartSource = Just (StorePath "/src/tool"),
                    owedPartSources = [StoreSource (StorePath "/src/tool") Nothing Nothing],
                    owedPartOwedTo = Map.singleton "recipients" [ObligationShown ShownNotice, ObligationSourced SourcedSource, ObligationAttested AttestedNoFurtherRestrictions, ObligationAttested AttestedNoConflictingObligations, ObligationAttested AttestedBuildScripts],
                    owedPartChanges = [],
                    owedPartVendored = [],
                    owedPartLaterVersions = [],
                    owedPartOverridden = []
                  }
              ]
          )

    it "takes the code of others a part holds to be modified only where the files it is in were changed, where its entry names them" $
      let manifest :: Maybe [SourcePath] -> Manifest
          manifest files =
            emptyManifest
              { manifestAudiences = Map.singleton "recipients" recipients,
                manifestPolicy = stating [(SettingClaim ClaimAcknowledgesInMaterials, StatedMet)],
                manifestPackages =
                  [ (package "util" "1" [ExpressionLeaf LicenseNameMIT])
                      { packageKind = PackageKindNix,
                        packageChanges = [StorePath "/changes/util"]
                      }
                  ],
                manifestParts = Map.singleton "util" emptyPartOverride {partOverrideVendored = Just (VendoredDeclaration [VendoredCode "more" [LicenseNameBSD43Tahoe] files] "It holds more of BSD.")}
              }
          inputs :: ChangedPath -> OweInputs
          inputs changed =
            noInputs
              { oweInputsClosure = [StorePath "/nix/store/h-util-1"],
                oweInputsChanged = Map.singleton (StorePath "/changes/util") [changed]
              }
       in [ alone (manifest files) (inputs changed)
          | (files, changed) <- [(Just ["text-utils/more.c"], "other.c"), (Just ["text-utils/more.c"], "text-utils/more.c"), (Nothing, "other.c")]
          ]
            `shouldBe` [ Right
                           ( Obligations
                               [ OwedPart
                                   { owedPartName = "util",
                                     owedPartKind = PartKindOther,
                                     owedPartActs = ["act"],
                                     owedPartVersion = "1",
                                     owedPartUse = SectionShipped,
                                     owedPartForm = FormSource,
                                     owedPartLicenses = [LicenseNameMIT],
                                     owedPartChosenFrom = Nothing,
                                     owedPartSource = Just (StorePath "/src/util"),
                                     owedPartSources = [StoreSource (StorePath "/src/util") Nothing Nothing],
                                     owedPartOwedTo = Map.singleton "recipients" [ObligationShown ShownNotice],
                                     owedPartChanges = [StorePath "/changes/util"],
                                     owedPartVendored = [OwedVendored "more" [LicenseNameBSD43Tahoe] [] (Map.singleton "recipients" [ObligationShown ShownNotice, ObligationAttested AttestedMaterialsAcknowledgement])],
                                     owedPartLaterVersions = [],
                                     owedPartOverridden = [Overridden OverriddenWhatVendored (Just "It holds more of BSD.")]
                                   }
                               ]
                           ),
                         Left [OweProblemForbidden "util" (Just "more") "recipients" LicenseNameBSD43Tahoe (ActModify :| []), OweProblemSettingUnneeded (SettingClaim ClaimAcknowledgesInMaterials)],
                         Left [OweProblemForbidden "util" (Just "more") "recipients" LicenseNameBSD43Tahoe (ActModify :| []), OweProblemSettingUnneeded (SettingClaim ClaimAcknowledgesInMaterials)]
                       ]

    it "takes what is said to be shipped, none of whose outputs are in the runtime closure, and which nothing compiles in, to be in source form" $
      alone
        emptyManifest
          { manifestAudiences = Map.singleton "recipients" recipients {audienceOwnSource = OwnSourceReceived},
            manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
            manifestPackages =
              [ (package "app" "1" [ExpressionLeaf LicenseNameMIT])
                  { packageOurs = OwnershipOurs,
                    packageDistributed = DistributionGiven,
                    packageKind = PackageKindNix
                  },
                (package "docs" "1" [ExpressionLeaf LicenseNameMIT]) {packageKind = PackageKindNix}
              ],
            manifestParts =
              Map.fromList
                [ ("app", declaredNone),
                  ("docs", declaredNone {partOverrideUse = Just (UseOverride UseShipped "Its pages are copied into ours.")})
                ]
          }
        noInputs {oweInputsClosure = [StorePath "/nix/store/h-app-1"]}
        `shouldBe` Right
          ( Obligations
              [ OwedPart
                  { owedPartName = "docs",
                    owedPartKind = PartKindOther,
                    owedPartActs = ["act"],
                    owedPartVersion = "1",
                    owedPartUse = SectionShipped,
                    owedPartForm = FormSource,
                    owedPartLicenses = [LicenseNameMIT],
                    owedPartChosenFrom = Nothing,
                    owedPartSource = Just (StorePath "/src/docs"),
                    owedPartSources = [StoreSource (StorePath "/src/docs") Nothing Nothing],
                    owedPartOwedTo = Map.singleton "recipients" [ObligationShown ShownNotice],
                    owedPartChanges = [],
                    owedPartVendored = [],
                    owedPartLaterVersions = [],
                    owedPartOverridden = [Overridden OverriddenWhatVendored (Just "Looked through."), Overridden OverriddenWhatUse (Just "Its pages are copied into ours.")]
                  }
              ]
          )

    it "takes what is compiled into a program of others, but has outputs of its own in the runtime closure, to be in the form those hold" $
      alone
        emptyManifest
          { manifestAudiences = Map.singleton "recipients" recipients {audienceOwnSource = OwnSourceReceived},
            manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
            manifestPackages =
              [ (package "app" "1" [ExpressionLeaf LicenseNameMIT])
                  { packageOurs = OwnershipOurs,
                    packageDistributed = DistributionGiven,
                    packageKind = PackageKindNix
                  },
                (package "tool" "1" [ExpressionLeaf LicenseNameMIT]) {packageKind = PackageKindNix},
                (package "slib" "1" [ExpressionLeaf LicenseNameMIT])
                  { packageCompiledInto = ["/drv/tool-1"],
                    packageKind = PackageKindNix
                  }
              ],
            manifestParts = Map.fromList [(name, declaredNone) | name <- ["app", "tool", "slib"]]
          }
        noInputs
          { oweInputsClosure = map StorePath ["/nix/store/h-app-1", "/nix/store/h-tool-1", "/nix/store/h-slib-1"],
            oweInputsScripts = Set.fromList [StorePath "/nix/store/h-tool-1"],
            oweInputsStatic = Set.fromList [StorePath "/nix/store/h-slib-1"]
          }
        `shouldBe` Right
          ( Obligations
              [ OwedPart
                  { owedPartName = "slib",
                    owedPartKind = PartKindOther,
                    owedPartActs = ["act"],
                    owedPartVersion = "1",
                    owedPartUse = SectionShipped,
                    owedPartForm = FormSource,
                    owedPartLicenses = [LicenseNameMIT],
                    owedPartChosenFrom = Nothing,
                    owedPartSource = Just (StorePath "/src/slib"),
                    owedPartSources = [StoreSource (StorePath "/src/slib") Nothing Nothing],
                    owedPartOwedTo = Map.singleton "recipients" [ObligationShown ShownNotice],
                    owedPartChanges = [],
                    owedPartVendored = [],
                    owedPartLaterVersions = [],
                    owedPartOverridden = [Overridden OverriddenWhatVendored (Just "Looked through.")]
                  },
                OwedPart
                  { owedPartName = "tool",
                    owedPartKind = PartKindOther,
                    owedPartActs = ["act"],
                    owedPartVersion = "1",
                    owedPartUse = SectionShipped,
                    owedPartForm = FormSource,
                    owedPartLicenses = [LicenseNameMIT],
                    owedPartChosenFrom = Nothing,
                    owedPartSource = Just (StorePath "/src/tool"),
                    owedPartSources = [StoreSource (StorePath "/src/tool") Nothing Nothing],
                    owedPartOwedTo = Map.singleton "recipients" [ObligationShown ShownNotice],
                    owedPartChanges = [],
                    owedPartVendored = [],
                    owedPartLaterVersions = [],
                    owedPartOverridden = [Overridden OverriddenWhatVendored (Just "Looked through.")]
                  }
              ]
          )

    it "takes what is shipped only compiled into a program of others to be in object form, whatever its outputs hold" $
      alone
        emptyManifest
          { manifestAudiences = Map.singleton "recipients" recipients {audienceOwnSource = OwnSourceReceived},
            manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
            manifestPackages =
              [ (package "app" "1" [ExpressionLeaf LicenseNameMIT])
                  { packageOurs = OwnershipOurs,
                    packageDistributed = DistributionGiven,
                    packageKind = PackageKindNix
                  },
                (package "tool" "1" [ExpressionLeaf LicenseNameMIT]) {packageKind = PackageKindNix},
                (package "slib" "1" [ExpressionLeaf LicenseNameMIT])
                  { packageCompiledInto = ["/drv/tool-1"],
                    packageKind = PackageKindNix
                  }
              ],
            manifestParts = Map.fromList [(name, declaredNone) | name <- ["app", "tool", "slib"]]
          }
        noInputs
          { oweInputsClosure = [StorePath "/nix/store/h-app-1", StorePath "/nix/store/h-tool-1"],
            oweInputsScripts = Set.fromList [StorePath "/nix/store/h-tool-1"],
            oweInputsStatic = Set.fromList [StorePath "/nix/store/h-slib-1"]
          }
        `shouldBe` Right
          ( Obligations
              [ OwedPart
                  { owedPartName = "slib",
                    owedPartKind = PartKindOther,
                    owedPartActs = ["act"],
                    owedPartVersion = "1",
                    owedPartUse = SectionShipped,
                    owedPartForm = FormObject,
                    owedPartLicenses = [LicenseNameMIT],
                    owedPartChosenFrom = Nothing,
                    owedPartSource = Just (StorePath "/src/slib"),
                    owedPartSources = [StoreSource (StorePath "/src/slib") Nothing Nothing],
                    owedPartOwedTo = Map.singleton "recipients" [ObligationShown ShownNotice],
                    owedPartChanges = [],
                    owedPartVendored = [],
                    owedPartLaterVersions = [],
                    owedPartOverridden = [Overridden OverriddenWhatVendored (Just "Looked through.")]
                  },
                OwedPart
                  { owedPartName = "tool",
                    owedPartKind = PartKindOther,
                    owedPartActs = ["act"],
                    owedPartVersion = "1",
                    owedPartUse = SectionShipped,
                    owedPartForm = FormSource,
                    owedPartLicenses = [LicenseNameMIT],
                    owedPartChosenFrom = Nothing,
                    owedPartSource = Just (StorePath "/src/tool"),
                    owedPartSources = [StoreSource (StorePath "/src/tool") Nothing Nothing],
                    owedPartOwedTo = Map.singleton "recipients" [ObligationShown ShownNotice],
                    owedPartChanges = [],
                    owedPartVendored = [],
                    owedPartLaterVersions = [],
                    owedPartOverridden = [Overridden OverriddenWhatVendored (Just "Looked through.")]
                  }
              ]
          )

    it "takes what a program of others links against to be compiled into it only where it holds a static archive" $
      alone
        emptyManifest
          { manifestAudiences = Map.singleton "recipients" recipients {audienceOwnSource = OwnSourceReceived},
            manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
            manifestPackages =
              [ (package "app" "1" [ExpressionLeaf LicenseNameMIT])
                  { packageOurs = OwnershipOurs,
                    packageDistributed = DistributionGiven,
                    packageKind = PackageKindNix
                  },
                (package "tool" "1" [ExpressionLeaf LicenseNameMIT]) {packageKind = PackageKindNix},
                (package "headers" "1" [ExpressionLeaf LicenseNameMIT])
                  { packageCompiledInto = ["/drv/tool-1"],
                    packageKind = PackageKindNix
                  }
              ],
            manifestParts = Map.fromList [(name, declaredNone) | name <- ["app", "tool"]]
          }
        noInputs
          { oweInputsClosure = [StorePath "/nix/store/h-app-1", StorePath "/nix/store/h-tool-1"],
            oweInputsObject = Set.fromList [StorePath "/nix/store/h-tool-1"]
          }
        `shouldBe` Right
          ( Obligations
              [ OwedPart
                  { owedPartName = "tool",
                    owedPartKind = PartKindOther,
                    owedPartActs = ["act"],
                    owedPartVersion = "1",
                    owedPartUse = SectionShipped,
                    owedPartForm = FormObject,
                    owedPartLicenses = [LicenseNameMIT],
                    owedPartChosenFrom = Nothing,
                    owedPartSource = Just (StorePath "/src/tool"),
                    owedPartSources = [StoreSource (StorePath "/src/tool") Nothing Nothing],
                    owedPartOwedTo = Map.singleton "recipients" [ObligationShown ShownNotice],
                    owedPartChanges = [],
                    owedPartVendored = [],
                    owedPartLaterVersions = [],
                    owedPartOverridden = [Overridden OverriddenWhatVendored (Just "Looked through.")]
                  }
              ]
          )

    it "reports a declaration about what is ours that only a program of others owes" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestAudiences = Map.singleton "recipients" recipients,
            manifestPolicy = stating [(setting, StatedMet) | obligation <- ObligationOfProgram OfProgramRelinkable : gplDeclared, Just setting <- [settingOf obligation]],
            manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
            manifestPackages =
              [ (package "app" "1" [ExpressionLeaf LicenseNameMIT])
                  { packageOurs = OwnershipOurs,
                    packageDistributed = DistributionGiven
                  },
                package "tool" "1" [ExpressionLeaf LicenseNameMIT],
                (package "lib" "1" [ExpressionLeaf LicenseNameLGPL21Only]) {packageCompiledInto = ["/drv/tool-1"]}
              ]
          }
        noInputs
          { oweInputsClosure = [StorePath "/nix/store/h-app-1", StorePath "/nix/store/h-tool-1"],
            oweInputsObject = Set.fromList [StorePath "/nix/store/h-tool-1"],
            oweInputsStatic = Set.fromList [StorePath "/nix/store/h-lib-1"]
          }
        `shouldBe` Left [OweProblemSettingUnneeded (SettingClaim ClaimGivesObjectFiles)]

    it "takes the choice that does not make the whole its own over one that does" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestAudiences = Map.singleton "recipients" recipients {audienceOwnSource = OwnSourceReceived},
            manifestPolicy = stating [(SettingClaim ClaimImposesFurtherRestrictions, StatedMet)],
            manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
            manifestPackages =
              [ (package "app" "1" [ExpressionLeaf LicenseNameMIT])
                  { packageOurs = OwnershipOurs,
                    packageDistributed = DistributionGiven
                  },
                (static "either") {packageLicenses = [ExpressionOr (ExpressionLeaf LicenseNameGPL3Only) (ExpressionLeaf LicenseNameMPL2 :| [])]}
              ]
          }
        noInputs {oweInputsClosure = [StorePath "/nix/store/h-app-1"]}
        `shouldBe` Right
          ( Obligations
              [ (owed "either" "1" SectionStatic [LicenseNameMPL2] [ObligationShown ShownNotice, ObligationSourced SourcedSource])
                  { owedPartChosenFrom = Just (ExpressionOr (ExpressionLeaf LicenseNameGPL3Only) (ExpressionLeaf LicenseNameMPL2 :| [])),
                    owedPartOwedTo = Map.singleton "recipients" [ObligationShown ShownNotice, ObligationSourced SourcedSource, ObligationAttested AttestedNoFurtherRestrictions]
                  }
              ]
          )

    it "takes the code of others a part holds to be modified where the changes made to the part change its files, and code whose files it does not know wherever the part is modified" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPackages =
              [ (static "a") {packageChanges = [StorePath "/changes/a"]},
                (cLibrary "c")
                  { packageLinkedIn = LinkageLinkedIn,
                    packageChanges = [StorePath "/changes/c"]
                  },
                (static "ours")
                  { packageOurs = OwnershipOurs,
                    packageChanges = [StorePath "/changes/ours"]
                  }
              ],
            manifestCopyrightHeld = Map.fromList [("ours", "Its author wrote all of it.")],
            manifestParts =
              Map.fromList
                [ ("a", emptyPartOverride {partOverrideCSources = Just (CSources [] [VendoredSources "v" [LicenseNameApache2] ["cbits/v/"], VendoredSources "w" [LicenseNameApache2] ["cbits/w/"]] [])}),
                  ("c", emptyPartOverride {partOverrideVendored = Just (VendoredDeclaration [VendoredCode "x" [LicenseNameApache2] Nothing] "It holds x.")}),
                  ("ours", emptyPartOverride {partOverrideCSources = Just (CSources [] [VendoredSources "y" [LicenseNameApache2] ["y.c"]] [])})
                ]
          }
        noInputs
          { oweInputsForeignSources =
              Map.fromList
                [ (StorePath "/src/a", ForeignSourceFiles ["cbits/v/v.c", "cbits/w/w.c"]),
                  (StorePath "/src/ours", ForeignSourceFiles ["y.c"])
                ],
            oweInputsChanged =
              Map.fromList
                [ (StorePath "/changes/a", ["cbits/v/v.c"]),
                  (StorePath "/changes/c", ["c.c"]),
                  (StorePath "/changes/ours", ["y.c"])
                ]
          }
        `shouldBe` Right
          ( Obligations
              [ (owed "a" "1" SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice])
                  { owedPartChanges = [StorePath "/changes/a"],
                    owedPartVendored =
                      [ OwedVendored "v" [LicenseNameApache2] [] (Map.singleton "recipients" [ObligationShown ShownNotice, ObligationShown ShownChangedFiles]),
                        OwedVendored "w" [LicenseNameApache2] [] (Map.singleton "recipients" [ObligationShown ShownNotice])
                      ],
                    owedPartLaterVersions = [],
                    owedPartOverridden = [Overridden OverriddenWhatCSources Nothing]
                  },
                (owed "c" "1" SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice])
                  { owedPartKind = PartKindOther,
                    owedPartChanges = [StorePath "/changes/c"],
                    owedPartVendored = [OwedVendored "x" [LicenseNameApache2] [] (Map.singleton "recipients" [ObligationShown ShownNotice, ObligationShown ShownChangedFiles])],
                    owedPartLaterVersions = [],
                    owedPartOverridden = [Overridden OverriddenWhatVendored (Just "It holds x.")]
                  },
                (owed "ours" "1" SectionStatic [LicenseNameMIT] [])
                  { owedPartChanges = [StorePath "/changes/ours"],
                    owedPartVendored = [OwedVendored "y" [LicenseNameApache2] [] (Map.singleton "recipients" [ObligationShown ShownNotice, ObligationShown ShownChangedFiles])],
                    owedPartLaterVersions = [],
                    owedPartOverridden = [Overridden OverriddenWhatCSources Nothing]
                  }
              ]
          )

    it "takes the code of others a Haskell package holds to be modified where a change, named from the top of its source, is to its files inside the directory its build builds, and not where it is to a file of the same path outside that directory" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPackages =
              [ (static "a")
                  { packageChanges = [StorePath "/changes/a"],
                    packageSourceSubdir = Just "sub"
                  }
              ],
            manifestParts =
              Map.fromList
                [ ("a", emptyPartOverride {partOverrideCSources = Just (CSources [] [VendoredSources "v" [LicenseNameApache2] ["cbits/v/"], VendoredSources "w" [LicenseNameApache2] ["cbits/w/"]] [])})
                ]
          }
        noInputs
          { oweInputsForeignSources = Map.singleton (StorePath "/src/a/sub") (ForeignSourceFiles ["cbits/v/v.c", "cbits/w/w.c"]),
            oweInputsChanged = Map.singleton (StorePath "/changes/a") ["sub/cbits/v/v.c", "cbits/w/w.c"]
          }
        `shouldBe` Right
          ( Obligations
              [ (owed "a" "1" SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice])
                  { owedPartChanges = [StorePath "/changes/a"],
                    owedPartVendored =
                      [ OwedVendored "v" [LicenseNameApache2] [] (Map.singleton "recipients" [ObligationShown ShownNotice, ObligationShown ShownChangedFiles]),
                        OwedVendored "w" [LicenseNameApache2] [] (Map.singleton "recipients" [ObligationShown ShownNotice])
                      ],
                    owedPartLaterVersions = [],
                    owedPartOverridden = [Overridden OverriddenWhatCSources Nothing]
                  }
              ]
          )

    it "takes the code of others that covers every file of a Haskell package to be modified where a script it installs was edited, though its build builds a directory inside its source" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPackages =
              [ (static "a")
                  { packageChanges = [StorePath "/changes/a"],
                    packageSourceSubdir = Just "sub"
                  }
              ],
            manifestParts =
              Map.fromList
                [ ("a", emptyPartOverride {partOverrideCSources = Just (CSources [] [VendoredSources "v" [LicenseNameApache2] ["./"]] [])})
                ]
          }
        noInputs
          { oweInputsForeignSources = Map.singleton (StorePath "/src/a/sub") (ForeignSourceFiles ["v.c"]),
            oweInputsChanged = Map.singleton (StorePath "/changes/a") [ChangedPathInstalled "out" (Just "bin/a")]
          }
        `shouldBe` Right
          ( Obligations
              [ (owed "a" "1" SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice])
                  { owedPartChanges = [StorePath "/changes/a"],
                    owedPartVendored = [OwedVendored "v" [LicenseNameApache2] [] (Map.singleton "recipients" [ObligationShown ShownNotice, ObligationShown ShownChangedFiles])],
                    owedPartLaterVersions = [],
                    owedPartOverridden = [Overridden OverriddenWhatCSources Nothing]
                  }
              ]
          )

    it "takes a part to be modified where the source of any package of its name and version is changed before it is built" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPackages =
              [ (static "a") {packageLicenses = [ExpressionLeaf LicenseNameApache2]},
                (static "a")
                  { packageLicenses = [ExpressionLeaf LicenseNameApache2],
                    packageOutputs = [Output "dev" (StorePath "/nix/store/h-a-1-dev")],
                    packageChanges = [StorePath "/changes/a"]
                  }
              ]
          }
        noInputs {oweInputsChanged = Map.singleton (StorePath "/changes/a") ["a.c"]}
        `shouldBe` Right
          ( Obligations
              [ (owed "a" "1" SectionStatic [LicenseNameApache2] [ObligationShown ShownNotice, ObligationSourced SourcedSource])
                  { owedPartOwedTo = Map.singleton "recipients" [ObligationShown ShownNotice, ObligationShown ShownChangedFiles],
                    owedPartChanges = [StorePath "/changes/a"]
                  }
              ]
          )

    it "takes a part whose derivation can change its source not to be modified where the record of what it changes lists no file" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPackages =
              [ (static "a")
                  { packageLicenses = [ExpressionLeaf LicenseNameApache2],
                    packageChanges = [StorePath "/changes/a"]
                  }
              ]
          }
        noInputs
        `shouldBe` Right (Obligations [owed "a" "1" SectionStatic [LicenseNameApache2] [ObligationShown ShownNotice]])

    it "owes, of code under Sleepycat compiled into what is ours, that the source of what is ours is freely redistributable, which only licenses of ours that permit everything give without a declaration" $ do
      let manifest =
            emptyManifest
              { manifestAudiences = Map.singleton "recipients" recipients {audienceOwnSource = OwnSourceReceived},
                manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
                manifestPackages =
                  [ (static "db") {packageLicenses = [ExpressionLeaf LicenseNameSleepycat]},
                    (package "app" "1" [ExpressionLeaf (LicenseNameOther "LicenseRef-OwnershipOurs")])
                      { packageOurs = OwnershipOurs,
                        packageDistributed = DistributionGiven
                      }
                  ]
              }
      let inputs = noInputs {oweInputsClosure = [StorePath "/nix/store/h-app-1"]}
      runWithEveryPackageStaticAndHaskellOnly manifest inputs
        `shouldBe` Left [OweProblemUnmet "db" Nothing "recipients" (Activation LicenseNameSleepycat "condition 3" (ObligationOfProgram OfProgramWholeSourceRedistributable)) (UnmetUnstated (SettingClaim ClaimPermitsRedistributingOurSource))]
      runWithEveryPackageStaticAndHaskellOnly manifest {manifestPolicy = (manifestPolicy manifest) {policyLicenseTerms = Map.fromList [("LicenseRef-OwnershipOurs", LicenseTerms AsksNothing "It permits everything.")]}} inputs
        `shouldBe` Right
          ( Obligations
              [ (owed "db" "1" SectionStatic [LicenseNameSleepycat] [ObligationShown ShownNotice, ObligationSourced SourcedSource]) {owedPartOwedTo = Map.singleton "recipients" [ObligationShown ShownNotice, ObligationSourced SourcedSource, ObligationOfProgram OfProgramWholeSource, ObligationOfProgram OfProgramWholeSourceRedistributable]}
              ]
          )

    it "does not report a setting that a part refused for another reason needs, under any choice of its licenses, as one nothing owed asks about" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPolicy = declaring [ObligationOfProgram OfProgramRuntimeNotices, ObligationAttested AttestedBuildScripts],
            manifestPackages = [(static "gpl") {packageLicenses = [ExpressionOr (ExpressionLeaf LicenseNameGPL3Only) (ExpressionLeaf LicenseNameGPL2Only :| [])]}]
          }
        noInputs
        `shouldBe` Left
          [ OweProblemNoChoiceAccepted
              "gpl"
              SectionStatic
              [ ( [LicenseNameGPL3Only],
                  [ OweProblemUnmet "gpl" Nothing "recipients" (Activation LicenseNameGPL3Only "§5(c)" (ObligationOfProgram (OfProgramCombinedUnder LicenseNameGPL3Only))) (UnmetOurWorkIncompatible IncompatibilityProprietary)
                  ]
                ),
                ( [LicenseNameGPL2Only],
                  [ OweProblemUnmet "gpl" Nothing "recipients" (Activation LicenseNameGPL2Only "§2(b)" (ObligationOfProgram (OfProgramCombinedUnder LicenseNameGPL2Only))) (UnmetOurWorkIncompatible IncompatibilityProprietary)
                  ]
                )
              ]
          ]

    it "reports a setting that states an obligation is met that nothing owed asks about, but never one that states one is not, as that is what someone who sees what licensure cannot says" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPolicy =
              stating
                [ (SettingClaim ClaimAcknowledgesInAdvertising, StatedMet),
                  (SettingClaim ClaimGivesInstallationInformation, StatedUnmet),
                  (SettingClaim ClaimPermitsModifyingOurs, StatedMet),
                  (SettingClaim ClaimGivesObjectFiles, StatedUnmet),
                  (SettingClaim ClaimPublishesBuildScripts, StatedMet),
                  (SettingShowsRuntimeNotices, StatedMet)
                ]
          }
        noInputs
        `shouldBe` Left
          [ OweProblemSettingUnneeded (SettingClaim ClaimPublishesBuildScripts),
            OweProblemSettingUnneeded (SettingClaim ClaimPermitsModifyingOurs),
            OweProblemSettingUnneeded (SettingClaim ClaimAcknowledgesInAdvertising),
            OweProblemSettingUnneeded SettingShowsRuntimeNotices
          ]

    it "refuses a library under the LGPL compiled in for an audience that does not receive our source, to relink it with" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPolicy = declaring gplCombinedDeclared,
            manifestPackages = [(static "lgpl") {packageLicenses = [ExpressionLeaf LicenseNameLGPL3Only]}]
          }
        noInputs
        `shouldBe` Left
          [ OweProblemUnmet "lgpl" Nothing "recipients" (Activation LicenseNameLGPL3Only "§4" (ObligationOfProgram OfProgramModificationPermitted)) (UnmetUnstated (SettingClaim ClaimPermitsModifyingOurs)),
            OweProblemUnmet "lgpl" Nothing "recipients" (Activation LicenseNameLGPL3Only "§4(d)" (ObligationOfProgram OfProgramRelinkable)) UnmetWithoutRelinking
          ]

    it "accepts a library under the LGPL compiled in for an audience that receives our source" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestAudiences = Map.singleton "recipients" recipients {audienceOwnSource = OwnSourceReceived},
            manifestPolicy = stating [(setting, StatedMet) | obligation <- gplCombinedDeclared, Just setting <- [settingOf obligation]],
            manifestPackages =
              [ (static "lgpl") {packageLicenses = [ExpressionLeaf LicenseNameLGPL3Only]},
                static "mit",
                (static "our-mit") {packageOurs = OwnershipOurs},
                (package "app" "1" [ExpressionLeaf LicenseNameMIT])
                  { packageOurs = OwnershipOurs,
                    packageDistributed = DistributionGiven
                  },
                (package "tool" "1" [ExpressionLeaf LicenseNameMIT]) {packageDistributed = DistributionGiven}
              ]
          }
        noInputs {oweInputsClosure = [StorePath "/nix/store/h-app-1", StorePath "/nix/store/h-tool-1"]}
        `shouldBe` Right
          ( Obligations
              [ (owed "lgpl" "1" SectionStatic [LicenseNameLGPL3Only] [ObligationShown ShownNotice, ObligationSourced SourcedSource]) {owedPartOwedTo = Map.singleton "recipients" ([ObligationShown ShownNotice, ObligationSourced SourcedSource, ObligationOfProgram OfProgramRelinkable, ObligationOfProgram OfProgramModificationPermitted] ++ gplCombinedDeclared)},
                owed "mit" "1" SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice],
                owed "our-mit" "1" SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice],
                owed "app" "1" SectionShipped [LicenseNameMIT] [ObligationShown ShownNotice],
                owed "tool" "1" SectionShipped [LicenseNameMIT] [ObligationShown ShownNotice]
              ]
          )

    it "takes the licenses of what is ours from what is distributed and what of what we hold is in it, and not from what we hold that is not" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestAudiences = Map.singleton "recipients" recipients {audienceOwnSource = OwnSourceReceived},
            manifestPolicy = stating [(setting, StatedMet) | obligation <- gplCombinedDeclared, Just setting <- [settingOf obligation]],
            manifestCopyrightHeld = Map.fromList [("unused-held", "Its author wrote all of it.")],
            manifestPackages =
              [ (static "lgpl") {packageLicenses = [ExpressionLeaf LicenseNameLGPL3Only]},
                (package "app" "1" [ExpressionLeaf LicenseNameMIT])
                  { packageOurs = OwnershipOurs,
                    packageDistributed = DistributionGiven
                  },
                (package "unused-held" "1" [ExpressionLeaf (LicenseNameOther "unknown")]) {packageOurs = OwnershipOurs}
              ]
          }
        noInputs {oweInputsClosure = [StorePath "/nix/store/h-app-1"]}
        `shouldBe` Right
          ( Obligations
              [ (owed "lgpl" "1" SectionStatic [LicenseNameLGPL3Only] [ObligationShown ShownNotice, ObligationSourced SourcedSource]) {owedPartOwedTo = Map.singleton "recipients" ([ObligationShown ShownNotice, ObligationSourced SourcedSource, ObligationOfProgram OfProgramRelinkable, ObligationOfProgram OfProgramModificationPermitted] ++ gplCombinedDeclared)},
                owed "app" "1" SectionShipped [LicenseNameMIT] [ObligationShown ShownNotice]
              ]
          )

    it "reports no opaque dependencies of a part that only shares its name with an opaque package, such as a Haskell library named as a Go program is" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPackages = [static "prometheus"],
            manifestOpaque = ["/drv/prometheus-go-1"]
          }
        noInputs
        `shouldBe` Right (Obligations [owed "prometheus" "1" SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice]])

    it "reports opaque dependencies of a part an act gives, once of each name, though it is only shipped, as of one loaded, as problems are reported once each" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPackages =
              [ package "shipped-go" "1" [ExpressionLeaf LicenseNameMIT],
                package "shipped-go" "2" [ExpressionLeaf LicenseNameMIT],
                package "loaded" "1" [ExpressionLeaf LicenseNameMIT]
              ],
            manifestOpaque = ["/drv/shipped-go-1", "/drv/shipped-go-2", "/drv/loaded-1"]
          }
        noInputs
          { oweInputsClosure = [StorePath "/nix/store/h-shipped-go-1", StorePath "/nix/store/h-shipped-go-2", StorePath "/nix/store/h-loaded-1"],
            oweInputsLinked = Set.singleton (StorePath "/nix/store/h-loaded-1")
          }
        `shouldBe` Left [OweProblemOpaque "shipped-go", OweProblemOpaque "loaded"]

    it "reports opaque dependencies of a part an act only runs only where what is ours is combined with it, or it is ours" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestAudiences = Map.singleton "visitors" recipients {audienceDelivery = DeliveryService},
            manifestPackages =
              [ package "run-go" "1" [ExpressionLeaf LicenseNameMIT],
                static "linked-go",
                (package "our-go" "1" [ExpressionLeaf LicenseNameMIT]) {packageOurs = OwnershipOurs}
              ],
            manifestOpaque = ["/drv/run-go-1", "/drv/linked-go-1", "/drv/our-go-1"]
          }
        noInputs {oweInputsClosure = [StorePath "/nix/store/h-run-go-1"]}
        `shouldBe` Left [OweProblemOpaque "linked-go", OweProblemOpaque "our-go"]

    it "reports opaque dependencies of what is used or ours, unless said to be accounted for, and of nothing unused" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPackages =
              [ static "rusty",
                (package "our-rusty" "1" [ExpressionLeaf LicenseNameMIT]) {packageOurs = OwnershipOurs},
                package "cargo" "1" [ExpressionLeaf LicenseNameMIT],
                static "accounted",
                static "plain"
              ],
            manifestOpaque = ["/drv/rusty-1", "/drv/our-rusty-1", "/drv/cargo-1", "/drv/accounted-1"],
            manifestParts =
              Map.fromList
                [ ("accounted", emptyPartOverride {partOverrideOpaque = Just "Its crates are extra parts."}),
                  ("plain", emptyPartOverride {partOverrideOpaque = Just "Nothing to account for."})
                ]
          }
        noInputs
        `shouldBe` Left
          [ OweProblemOpaque "rusty",
            OweProblemOpaque "our-rusty",
            OweProblemOpaqueUnneeded "plain"
          ]

    it "reports a Rust package whose crates licensure could not compare where it is used or ours, once, and nothing of one unused or with crates it could compare" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPackages =
              [ static "rusty",
                (static "rusty") {packageKey = "/drv/rusty-1-copy"},
                (package "our-rusty" "1" [ExpressionLeaf LicenseNameMIT]) {packageOurs = OwnershipOurs},
                package "cargo" "1" [ExpressionLeaf LicenseNameMIT],
                static "compared"
              ]
          }
        noInputs {oweInputsCratesUncompared = Set.fromList ["/drv/rusty-1", "/drv/rusty-1-copy", "/drv/our-rusty-1", "/drv/cargo-1"]}
        `shouldBe` Left
          [ OweProblemCratesUncompared "rusty",
            OweProblemCratesUncompared "our-rusty"
          ]

    it "records an override of opaque dependencies" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPackages = [package "rusty" "1" [ExpressionLeaf LicenseNameMIT], static "rusty-lib"],
            manifestOpaque = ["/drv/rusty-1", "/drv/rusty-lib-1"],
            manifestParts =
              Map.fromList
                [ ("rusty", emptyPartOverride {partOverrideOpaque = Just "Its crates are extra parts."}),
                  ("rusty-lib", emptyPartOverride {partOverrideOpaque = Just "Its crates are extra parts too."})
                ]
          }
        noInputs {oweInputsClosure = [StorePath "/nix/store/h-rusty-1"]}
        `shouldBe` Right
          ( Obligations
              [ (owed "rusty-lib" "1" SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice]) {owedPartOverridden = [Overridden OverriddenWhatOpaque (Just "Its crates are extra parts too.")]},
                (owed "rusty" "1" SectionShipped [LicenseNameMIT] [ObligationShown ShownNotice]) {owedPartOverridden = [Overridden OverriddenWhatOpaque (Just "Its crates are extra parts.")]}
              ]
          )

    it "finds no part in a package that nothing links against and that is not in the closure" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest {manifestPackages = [package "build-tool" "1" [ExpressionLeaf LicenseNameGPL3Only]]}
        noInputs
        `shouldBe` Right (Obligations [])

    it "holds every extra part to the policy for how it is used" $ do
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPolicy = declaring lgplLoadedDeclared,
            manifestExtraParts =
              [ ExtraPart "s" "1" [LicenseNameMIT] SectionStatic,
                ExtraPart "d" "1" [LicenseNameLGPL21Only] SectionDynamic,
                ExtraPart "sh" "1" [LicenseNameGPL3Only] SectionShipped,
                ExtraPart "e" "1" [LicenseNameMIT] SectionEmbedded
              ],
            manifestParts = Map.fromList [("s", emptyPartOverride {partOverrideObligations = Just (ObligationsOverride (Just Waived) Nothing Nothing "Shown elsewhere.")})]
          }
        noInputs
        `shouldBe` Right
          ( Obligations
              [ OwedPart
                  { owedPartName = "s",
                    owedPartKind = PartKindOther,
                    owedPartActs = ["act"],
                    owedPartVersion = "1",
                    owedPartUse = SectionStatic,
                    owedPartForm = FormObject,
                    owedPartLicenses = [LicenseNameMIT],
                    owedPartChosenFrom = Nothing,
                    owedPartSource = Nothing,
                    owedPartSources = [],
                    owedPartOwedTo = Map.empty,
                    owedPartChanges = [],
                    owedPartVendored = [],
                    owedPartLaterVersions = [],
                    owedPartOverridden = [Overridden OverriddenWhatObligationsNotice (Just "Shown elsewhere.")]
                  },
                OwedPart
                  { owedPartName = "d",
                    owedPartKind = PartKindOther,
                    owedPartActs = ["act"],
                    owedPartVersion = "1",
                    owedPartUse = SectionDynamic,
                    owedPartForm = FormObject,
                    owedPartLicenses = [LicenseNameLGPL21Only],
                    owedPartChosenFrom = Nothing,
                    owedPartSource = Nothing,
                    owedPartSources = [],
                    owedPartOwedTo = Map.singleton "recipients" [ObligationShown ShownNotice, ObligationSourced SourcedSource, ObligationOfProgram OfProgramModificationPermitted, ObligationOfProgram OfProgramRuntimeNotices, ObligationOfProgram OfProgramReplaceable, ObligationAttested AttestedNoFurtherRestrictions, ObligationAttested AttestedNoConflictingObligations, ObligationAttested AttestedBuildScripts],
                    owedPartChanges = [],
                    owedPartVendored = [],
                    owedPartLaterVersions = [],
                    owedPartOverridden = []
                  },
                OwedPart
                  { owedPartName = "sh",
                    owedPartKind = PartKindOther,
                    owedPartActs = ["act"],
                    owedPartVersion = "1",
                    owedPartUse = SectionShipped,
                    owedPartForm = FormBoth,
                    owedPartLicenses = [LicenseNameGPL3Only],
                    owedPartChosenFrom = Nothing,
                    owedPartSource = Nothing,
                    owedPartSources = [],
                    owedPartOwedTo = Map.singleton "recipients" gplOwed,
                    owedPartChanges = [],
                    owedPartVendored = [],
                    owedPartLaterVersions = [],
                    owedPartOverridden = []
                  },
                OwedPart
                  { owedPartName = "e",
                    owedPartKind = PartKindOther,
                    owedPartActs = ["act"],
                    owedPartVersion = "1",
                    owedPartUse = SectionEmbedded,
                    owedPartForm = FormBoth,
                    owedPartLicenses = [LicenseNameMIT],
                    owedPartChosenFrom = Nothing,
                    owedPartSource = Nothing,
                    owedPartSources = [],
                    owedPartOwedTo = Map.singleton "recipients" [ObligationShown ShownNotice],
                    owedPartChanges = [],
                    owedPartVendored = [],
                    owedPartLaterVersions = [],
                    owedPartOverridden = []
                  }
              ]
          )
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPolicy = declaring gplCombinedDeclared,
            manifestExtraParts =
              [ ExtraPart "s" "1" [LicenseNameGPL3Only] SectionStatic,
                ExtraPart "d" "1" [LicenseNameGPL3Only] SectionDynamic,
                ExtraPart "sh" "1" [] SectionShipped,
                ExtraPart "e" "1" [LicenseNameGPL3Only] SectionEmbedded
              ]
          }
        noInputs
        `shouldBe` Left
          [ OweProblemUnmet "s" Nothing "recipients" (Activation LicenseNameGPL3Only "§5(c)" (ObligationOfProgram (OfProgramCombinedUnder LicenseNameGPL3Only))) (UnmetOurWorkIncompatible IncompatibilityProprietary),
            OweProblemUnmet "d" Nothing "recipients" (Activation LicenseNameGPL3Only "§5(c)" (ObligationOfProgram (OfProgramCombinedUnder LicenseNameGPL3Only))) (UnmetOurWorkIncompatible IncompatibilityProprietary),
            OweProblemUnlicensed "sh",
            OweProblemUnmet "e" Nothing "recipients" (Activation LicenseNameGPL3Only "§5(c)" (ObligationOfProgram (OfProgramCombinedUnder LicenseNameGPL3Only))) (UnmetOurWorkIncompatible IncompatibilityProprietary)
          ]

    it "refuses what is compiled in under no license at all" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest {manifestPackages = [(static "a") {packageLicenses = []}]}
        noInputs
        `shouldBe` Left [OweProblemUnlicensed "a"]

    it "reports an extra part of the same name, kind, version and use as a part found, but not of another use or kind" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPackages =
              [ (cLibrary "a") {packageLinkedIn = LinkageLinkedIn},
                static "h",
                (package "s" "1" [ExpressionLeaf LicenseNameMIT]) {packageKind = PackageKindNix}
              ],
            manifestParts = Map.fromList [("a", declaredNone), ("s", declaredNone)],
            manifestExtraParts =
              [ ExtraPart "a" "1" [LicenseNameMIT] SectionStatic,
                ExtraPart "h" "1" [LicenseNameMIT] SectionStatic,
                ExtraPart "s" "1" [LicenseNameMIT] SectionShipped,
                ExtraPart "s" "1" [LicenseNameMIT] SectionEmbedded
              ]
          }
        noInputs {oweInputsClosure = [StorePath "/nix/store/h-s-1"]}
        `shouldBe` Left
          [ OweProblemDuplicateName SectionStatic "a" "1",
            OweProblemDuplicateName SectionShipped "s" "1",
            -- Only the parts found are declared to hold no code of others.
            OweProblemActsDiffer SectionStatic "a" "1" ("what overrides it" :| []),
            OweProblemActsDiffer SectionShipped "s" "1" ("what overrides it" :| [])
          ]

    it "uses a part as the user's override of its use says, held to the policy for that, saying why" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPolicy = declaring lgplLoadedDeclared,
            manifestPackages =
              [ (static "test-only") {packageLicenses = [ExpressionLeaf LicenseNameGPL3Only]},
                package "dlopened" "1" [ExpressionLeaf LicenseNameLGPL21Only],
                package "loaded" "1" [ExpressionLeaf LicenseNameLGPL21Only],
                package "compiled" "1" [ExpressionLeaf LicenseNameMIT]
              ],
            manifestParts =
              Map.fromList
                [ ("test-only", emptyPartOverride {partOverrideUse = Just (UseOverride UseNone "Only its tests take it.")}),
                  ("dlopened", emptyPartOverride {partOverrideUse = Just (UseOverride UseDynamic "The app loads it with dlopen.")}),
                  ("loaded", emptyPartOverride {partOverrideUse = Just (UseOverride UseShipped "Only a test loads it.")}),
                  ("compiled", emptyPartOverride {partOverrideUse = Just (UseOverride UseStatic "It is linked in statically.")})
                ]
          }
        noInputs
          { oweInputsClosure = [StorePath "/nix/store/h-dlopened-1", StorePath "/nix/store/h-loaded-1"],
            oweInputsLinked = Set.fromList [StorePath "/nix/store/h-loaded-1"]
          }
        `shouldBe` Right
          ( Obligations
              [ (owed "compiled" "1" SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice]) {owedPartOverridden = [Overridden OverriddenWhatUse (Just "It is linked in statically.")]},
                (owed "dlopened" "1" SectionDynamic [LicenseNameLGPL21Only] [ObligationShown ShownNotice, ObligationSourced SourcedSource])
                  { owedPartOverridden = [Overridden OverriddenWhatUse (Just "The app loads it with dlopen.")],
                    owedPartOwedTo = Map.singleton "recipients" [ObligationShown ShownNotice, ObligationSourced SourcedSource, ObligationOfProgram OfProgramModificationPermitted, ObligationOfProgram OfProgramRuntimeNotices, ObligationOfProgram OfProgramReplaceable, ObligationAttested AttestedNoFurtherRestrictions, ObligationAttested AttestedNoConflictingObligations, ObligationAttested AttestedBuildScripts]
                  },
                (owed "loaded" "1" SectionShipped [LicenseNameLGPL21Only] [ObligationShown ShownNotice, ObligationSourced SourcedSource])
                  { owedPartOverridden = [Overridden OverriddenWhatUse (Just "Only a test loads it.")],
                    owedPartOwedTo = Map.singleton "recipients" gplOwed
                  }
              ]
          )

    it "holds a part to what its licenses ask under the use its override says" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPolicy = declaring gplCombinedDeclared,
            manifestPackages =
              [ package "dlopened" "1" [ExpressionLeaf LicenseNameGPL3Only],
                package "shipped" "1" [ExpressionLeaf (LicenseNameOther "unfree")],
                package "compiled" "1" [ExpressionLeaf LicenseNameLGPL21Only]
              ],
            manifestParts =
              Map.fromList
                [ ("dlopened", emptyPartOverride {partOverrideUse = Just (UseOverride UseDynamic "The app loads it with dlopen.")}),
                  ("shipped", emptyPartOverride {partOverrideUse = Just (UseOverride UseShipped "It is in the closure some other way.")}),
                  ("compiled", emptyPartOverride {partOverrideUse = Just (UseOverride UseStatic "It is linked in statically.")})
                ]
          }
        noInputs {oweInputsClosure = [StorePath "/nix/store/h-dlopened-1"]}
        `shouldBe` Left
          [ OweProblemUnmet "compiled" Nothing "recipients" (Activation LicenseNameLGPL21Only "§6" (ObligationOfProgram OfProgramModificationPermitted)) (UnmetUnstated (SettingClaim ClaimPermitsModifyingOurs)),
            OweProblemUnmet "compiled" Nothing "recipients" (Activation LicenseNameLGPL21Only "§6(a)" (ObligationOfProgram OfProgramRelinkable)) UnmetWithoutRelinking,
            OweProblemUnmet "dlopened" Nothing "recipients" (Activation LicenseNameGPL3Only "§5(c)" (ObligationOfProgram (OfProgramCombinedUnder LicenseNameGPL3Only))) (UnmetOurWorkIncompatible IncompatibilityProprietary),
            OweProblemForbidden "shipped" Nothing "recipients" (LicenseNameOther "unfree") (ActRun :| [ActConvey])
          ]

    it "reports an override of the use of a part that is how licensure finds it used" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPackages =
              [ static "a",
                package "l" "1" [ExpressionLeaf LicenseNameMIT],
                package "s" "1" [ExpressionLeaf LicenseNameMIT],
                package "n" "1" [ExpressionLeaf LicenseNameMIT],
                (package "tool" "1" [ExpressionLeaf LicenseNameMIT]) {packageDirect = DirectnessDirect},
                package "both" "1" [ExpressionLeaf LicenseNameMIT],
                (package "both" "2" [ExpressionLeaf LicenseNameMIT]) {packageLinkedIn = LinkageLinkedIn},
                (package "other-version" "2" [ExpressionLeaf LicenseNameMIT]) {packageLinkedIn = LinkageLinkedIn}
              ],
            manifestParts =
              Map.fromList
                [ ("a", emptyPartOverride {partOverrideUse = Just (UseOverride UseStatic "a")}),
                  ("l", emptyPartOverride {partOverrideUse = Just (UseOverride UseDynamic "l")}),
                  ("s", emptyPartOverride {partOverrideUse = Just (UseOverride UseShipped "s")}),
                  ("n", emptyPartOverride {partOverrideUse = Just (UseOverride UseNone "n")}),
                  ("tool", emptyPartOverride {partOverrideUse = Just (UseOverride UseNone "It only builds.")}),
                  ("both", emptyPartOverride {partOverrideUse = Just (UseOverride UseNone "both")}),
                  ( "other-version",
                    emptyPartOverride
                      { partOverrideVersions = Just ["1"],
                        partOverrideUse = Just (UseOverride UseStatic "other")
                      }
                  ),
                  ("gone", emptyPartOverride {partOverrideUse = Just (UseOverride UseNone "gone")})
                ]
          }
        noInputs
          { oweInputsClosure = [StorePath "/nix/store/h-l-1", StorePath "/nix/store/h-s-1"],
            oweInputsLinked = Set.fromList [StorePath "/nix/store/h-l-1"]
          }
        `shouldBe` Left
          [ OweProblemStale "gone",
            OweProblemStale "other-version",
            OweProblemUseUnneeded "a" UseStatic,
            OweProblemUseUnneeded "l" UseDynamic,
            OweProblemUseUnneeded "n" UseNone,
            OweProblemUseUnneeded "s" UseShipped
          ]

    it "takes an extra part to owe nothing an override waives, so that what it would owe is not refused" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPolicy = declaring [ObligationAttested AttestedNoFurtherRestrictions, ObligationAttested AttestedNoConflictingObligations],
            manifestExtraParts = [ExtraPart "e" "1" [LicenseNameGPL2Only] SectionShipped],
            manifestParts = Map.singleton "e" emptyPartOverride {partOverrideObligations = Just (ObligationsOverride Nothing (Just Waived) Nothing "Its source is beside it.")}
          }
        noInputs
        `shouldBe` Right
          ( Obligations
              [ OwedPart
                  { owedPartName = "e",
                    owedPartKind = PartKindOther,
                    owedPartActs = ["act"],
                    owedPartVersion = "1",
                    owedPartUse = SectionShipped,
                    owedPartForm = FormBoth,
                    owedPartLicenses = [LicenseNameGPL2Only],
                    owedPartChosenFrom = Nothing,
                    owedPartSource = Nothing,
                    owedPartSources = [],
                    owedPartOwedTo = Map.singleton "recipients" [ObligationShown ShownNotice, ObligationAttested AttestedNoFurtherRestrictions, ObligationAttested AttestedNoConflictingObligations],
                    owedPartChanges = [],
                    owedPartVendored = [],
                    owedPartLaterVersions = [],
                    owedPartOverridden = [Overridden OverriddenWhatObligationsSource (Just "Its source is beside it.")]
                  }
              ]
          )

    it "refuses nothing an override waives of a part, of an extra part or of the code of others either holds, though the policy says what would refuse it" $ do
      let waived = emptyPartOverride {partOverrideObligations = Just (ObligationsOverride Nothing (Just Waived) Nothing "Its source is beside it.")}
      let held = Just (VendoredDeclaration [VendoredCode "g" [LicenseNameGPL3Only] Nothing] "Its lib holds g.")
      let manifest =
            emptyManifest
              { manifestAudiences = Map.singleton "recipients" recipients {audienceOwnSource = OwnSourceReceived},
                manifestPolicy = refusing [ObligationAttested AttestedBuildScripts],
                manifestCopyrightHeld = Map.singleton "ours" "Its author wrote all of it.",
                manifestPackages =
                  [ package "gpl" "1" [ExpressionLeaf LicenseNameGPL3Only],
                    cLibrary "c",
                    (cLibrary "ours")
                      { packageOurs = OwnershipOurs,
                        packageDistributed = DistributionGiven
                      }
                  ],
                manifestExtraParts = [ExtraPart "e" "1" [LicenseNameGPL2Only] SectionShipped],
                manifestParts =
                  Map.fromList
                    [ ("gpl", waived),
                      ("e", waived),
                      ("c", waived {partOverrideVendored = held}),
                      ("ours", waived {partOverrideVendored = held})
                    ]
              }
      fromLeft [] (runWithEveryPackageStaticAndHaskellOnly manifest noInputs {oweInputsClosure = map StorePath ["/nix/store/h-gpl-1", "/nix/store/h-c-1", "/nix/store/h-ours-1"]})
        `shouldBe` ([] :: [OweProblem])

    it "asks whether everything is compiled eligibly for a part of others and an extra part under GCC's runtime library exception, where a compiler of what is found is not known to be GPL-compatible" $
      fromLeft
        []
        ( runWithEveryPackageStaticAndHaskellOnly
            emptyManifest
              { manifestPackages =
                  [ (static "gccrt")
                      { packageLicenses = [ExpressionLeaf (LicenseNameWith LicenseNameGPL3OrLater ExceptionNameGCC31)],
                        packageCompilers = [CompilerLicensed "icc" (ExpressionLeaf (LicenseNameOther "unfree") :| [])]
                      }
                  ],
                manifestExtraParts = [ExtraPart "rt" "1" [LicenseNameWith LicenseNameGPL3OrLater ExceptionNameGCC31] SectionStatic]
              }
            noInputs
        )
        `shouldBe` [ OweProblemUnmet name Nothing "recipients" (Activation (LicenseNameWith LicenseNameGPL3OrLater ExceptionNameGCC31) "§1" (ObligationAttested AttestedEligibleCompilation)) (UnmetCompilationUnseen (UnseenCompiler "gccrt" (CompilerLicensed "icc" (ExpressionLeaf (LicenseNameOther "unfree") :| [])) :| [UnseenExtraPart "rt"]))
                   | name <- ["gccrt", "rt"]
                   ]

    it "asks whether the changes made to the code of others that what is ours holds are under its license, where what is ours is not what nixpkgs' own expression makes" $
      fromLeft
        []
        ( runWithEveryPackageStaticAndHaskellOnly
            emptyManifest
              { manifestCopyrightHeld = Map.singleton "app" "Its author wrote all of it.",
                manifestPackages =
                  [ (cLibrary "app")
                      { packageOurs = OwnershipOurs,
                        packageDistributed = DistributionGiven,
                        packageChanges = [StorePath "/changes/app"],
                        packageDefinedBy = DefinedByElsewhere
                      }
                  ],
                manifestParts = Map.singleton "app" emptyPartOverride {partOverrideVendored = Just (VendoredDeclaration [VendoredCode "demangle" [LicenseNameWith LicenseNameGPL2OrLater ExceptionNameGCC20] Nothing] "It holds it.")}
              }
            noInputs
              { oweInputsClosure = [StorePath "/nix/store/h-app-1"],
                oweInputsChanged = Map.singleton (StorePath "/changes/app") ["app.c"]
              }
        )
        `shouldBe` [OweProblemUnmet "app" (Just "demangle") "recipients" (Activation (LicenseNameWith LicenseNameGPL2OrLater ExceptionNameGCC20) "§2(b)" (ObligationAttested AttestedChangesLicensed)) (UnmetChangesUnseen ChangesByUnseen)]

    it "takes a store path named for an extra part, or for an output of it, to be that part" $
      void
        ( runWithEveryPackageStaticAndHaskellOnly
            emptyManifest {manifestExtraParts = [ExtraPart "nss-cacert" "3.1" [LicenseNameMIT] SectionShipped]}
            noInputs {oweInputsClosure = map StorePath ["/nix/store/00000000000000000000000000000000-nss-cacert-3.1", "/nix/store/00000000000000000000000000000000-nss-cacert-3.1-p11kit", "/nix/store/00000000000000000000000000000000-nss-cacert-3.10"]}
        )
        `shouldBe` Left [OweProblemUnknownPath (StorePath "/nix/store/00000000000000000000000000000000-nss-cacert-3.10")]

    it "asks no one to look for the code of others in a part that is only run, but does in one also given" $
      map
        ( \audiences ->
            runWithEveryPackageStaticAndHaskellOnly
              emptyManifest
                { manifestAudiences = audiences,
                  manifestPackages = [cLibrary "unseen", (package "classless" "1" [ExpressionLeaf LicenseNameMIT]) {packageKind = PackageKindHaskell}]
                }
              noInputs
                { oweInputsClosure = map StorePath ["/nix/store/h-unseen-1", "/nix/store/h-classless-1"],
                  oweInputsForeignSources = Map.singleton (StorePath "/src/classless") (ForeignSourceFiles ["cbits/c.c"])
                }
        )
        [ Map.singleton "visitors" recipients {audienceDelivery = DeliveryService},
          Map.fromList [("recipients", recipients), ("visitors", recipients {audienceDelivery = DeliveryService})]
        ]
        `shouldBe` [ Right (Obligations [(owed "classless" "1" SectionShipped [LicenseNameMIT] []) {owedPartOwedTo = Map.empty}, (owed "unseen" "1" SectionShipped [LicenseNameMIT] []) {owedPartKind = PartKindOther}]),
                     Left [OweProblemUnclassifiedCSources "classless" ["cbits/c.c"], OweProblemVendoredUndeclared "unseen"]
                   ]

    it "asks how a package what is given is built with directly is used, where licensure finds none of it, but not of what is only run" $
      map
        ( \audience ->
            runWithEveryPackageStaticAndHaskellOnly
              emptyManifest
                { manifestAudiences = Map.singleton "audience" audience,
                  manifestPackages = [(package "tool" "1" [ExpressionLeaf LicenseNameMIT]) {packageDirect = DirectnessDirect}]
                }
              noInputs
        )
        [recipients, recipients {audienceDelivery = DeliveryService}]
        `shouldBe` [Left [OweProblemUnused "tool"], Right (Obligations [])]

    it "keeps an override of an extra part, and reports one of nothing once" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestExtraParts = [ExtraPart "e" "1" [LicenseNameCC0] SectionEmbedded],
            manifestParts =
              Map.fromList
                [ ("e", emptyPartOverride {partOverrideForm = Just (FormOverride FormObject "Only its compiled form is embedded.")}),
                  ("nothing", emptyPartOverride {partOverrideCSources = Just (CSources [] [] [])})
                ]
          }
        noInputs
        `shouldBe` Left [OweProblemStale "nothing"]

    it "accepts a loaded package under the LGPL, but not a compiled one for an audience without our source" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPolicy = declaring lgplLoadedDeclared,
            manifestPackages =
              [ package "l" "1" [ExpressionLeaf LicenseNameLGPL21Only],
                (static "c") {packageLicenses = [ExpressionLeaf LicenseNameLGPL21Only]}
              ]
          }
        noInputs
          { oweInputsClosure = [StorePath "/nix/store/h-l-1"],
            oweInputsLinked = Set.fromList [StorePath "/nix/store/h-l-1"]
          }
        `shouldBe` Left [OweProblemUnmet "c" Nothing "recipients" (Activation LicenseNameLGPL21Only "§6(a)" (ObligationOfProgram OfProgramRelinkable)) UnmetWithoutRelinking]

    it "holds the code of others a part holds to what its licenses ask under how the part is used" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPolicy = declaring gplCombinedDeclared,
            manifestPackages =
              [ (cLibrary "compiled") {packageLinkedIn = LinkageLinkedIn},
                cLibrary "shipped"
              ],
            manifestParts =
              Map.fromList
                [ ("compiled", emptyPartOverride {partOverrideVendored = Just (VendoredDeclaration [VendoredCode "v" [LicenseNameLGPL21Only] Nothing] "It holds v.")}),
                  ("shipped", emptyPartOverride {partOverrideVendored = Just (VendoredDeclaration [VendoredCode "w" [LicenseNameLGPL21Only] Nothing] "It holds w.")})
                ]
          }
        noInputs {oweInputsClosure = [StorePath "/nix/store/h-shipped-1"]}
        `shouldBe` Left
          [ OweProblemUnmet "compiled" (Just "v") "recipients" (Activation LicenseNameLGPL21Only "§6" (ObligationOfProgram OfProgramModificationPermitted)) (UnmetUnstated (SettingClaim ClaimPermitsModifyingOurs)),
            OweProblemUnmet "compiled" (Just "v") "recipients" (Activation LicenseNameLGPL21Only "§6(a)" (ObligationOfProgram OfProgramRelinkable)) UnmetWithoutRelinking
          ]

    it "reports every problem of a part at once, though what it holds is unknown" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPolicy = declaring gplCombinedDeclared,
            manifestPackages =
              [ (cLibrary "x")
                  { packageLinkedIn = LinkageLinkedIn,
                    packageLicenses = [ExpressionLeaf LicenseNameGPL3Only]
                  },
                (cLibrary "x")
                  { packageLinkedIn = LinkageLinkedIn,
                    packageLicenses = [ExpressionLeaf LicenseNameMIT],
                    packageOutputs = [Output "static" (StorePath "/nix/store/h-x-1-static")]
                  }
              ]
          }
        noInputs
        `shouldBe` Left
          [ OweProblemMembersDiffer "x" "1",
            OweProblemUnmet "x" Nothing "recipients" (Activation LicenseNameGPL3Only "§5(c)" (ObligationOfProgram (OfProgramCombinedUnder LicenseNameGPL3Only))) (UnmetOurWorkIncompatible IncompatibilityProprietary),
            OweProblemVendoredUndeclared "x"
          ]

    it "lists the code of others the user's classification names for a library whose cabal file cannot be parsed" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPackages = [static "a"],
            manifestParts = Map.fromList [("a", emptyPartOverride {partOverrideCSources = Just (CSources ["a.c"] [VendoredSources "v" [LicenseNameMIT] ["v/"]] [])})]
          }
        noInputs {oweInputsForeignSources = Map.fromList [(StorePath "/src/a", ForeignSourceUnparseableCabalFile)]}
        `shouldBe` Right
          ( Obligations
              [ (owed "a" "1" SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice])
                  { owedPartVendored = [OwedVendored "v" [LicenseNameMIT] [] (Map.singleton "recipients" [ObligationShown ShownNotice])],
                    owedPartLaterVersions = [],
                    owedPartOverridden = [Overridden OverriddenWhatCSources Nothing]
                  }
              ]
          )

    it "classifies a path without a trailing slash as that file alone" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPackages = [static "a"],
            manifestParts = Map.fromList [("a", emptyPartOverride {partOverrideCSources = Just (CSources ["a.c"] [] [])})]
          }
        noInputs {oweInputsForeignSources = Map.fromList [(StorePath "/src/a", ForeignSourceFiles ["a.c", "a.cc"])]}
        `shouldBe` Left [OweProblemUnclassifiedCSources "a" ["a.cc"]]

    it "takes what licensure knows of how opaque dependencies are accounted for" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPackages = [static "rusty"],
            manifestOpaque = ["/drv/rusty-1"],
            manifestKnown = Map.fromList [("rusty", emptyPartOverride {partOverrideOpaque = Just "Its crates are known."})]
          }
        noInputs
        `shouldBe` Right (Obligations [(owed "rusty" "1" SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice]) {owedPartOverridden = [Overridden OverriddenWhatOpaque (Just "Its crates are known.")]}])

    it "reports an override of the use of the versions it is about, and of a package what is distributed is built with, that is how licensure finds it used" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPackages =
              [ static "versioned",
                (static "direct") {packageDirect = DirectnessDirect}
              ],
            manifestParts =
              Map.fromList
                [ ( "versioned",
                    emptyPartOverride
                      { partOverrideVersions = Just ["1"],
                        partOverrideUse = Just (UseOverride UseStatic "It is compiled in.")
                      }
                  ),
                  ("direct", emptyPartOverride {partOverrideUse = Just (UseOverride UseStatic "It is compiled in.")})
                ]
          }
        noInputs
        `shouldBe` Left
          [ OweProblemUseUnneeded "direct" UseStatic,
            OweProblemUseUnneeded "versioned" UseStatic
          ]

    it "reports classifications of foreign sources of a Haskell library that is unused, or of ours that is not a Haskell library" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPackages =
              [ package "unused" "1" [ExpressionLeaf LicenseNameMIT],
                (cLibrary "ours-c") {packageOurs = OwnershipOurs}
              ],
            manifestParts =
              Map.fromList
                [ ("unused", emptyPartOverride {partOverrideCSources = Just (CSources [] [] [])}),
                  ("ours-c", emptyPartOverride {partOverrideCSources = Just (CSources [] [] [])})
                ]
          }
        noInputs
        `shouldBe` Left
          [ OweProblemStaleCSources "ours-c",
            OweProblemStaleCSources "unused"
          ]

    it "reports a declaration of vendored code about no version found once, as stale" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPackages = [cLibrary "c"],
            manifestParts =
              Map.fromList
                [ ( "c",
                    emptyPartOverride
                      { partOverrideVersions = Just ["2"],
                        partOverrideVendored = Just (VendoredDeclaration [] "Looked through.")
                      }
                  )
                ]
          }
        noInputs
        `shouldBe` Left [OweProblemStale "c"]

    it "reports the problems of the foreign files of a library whose copyright is held" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPackages =
              [ (package "unclassified" "1" [ExpressionLeaf LicenseNameMIT])
                  { packageDistributed = DistributionGiven,
                    packageOurs = OwnershipOurs
                  },
                (package "without-c" "1" [ExpressionLeaf LicenseNameMIT])
                  { packageDistributed = DistributionGiven,
                    packageOurs = OwnershipOurs
                  }
              ],
            manifestParts = Map.fromList [("without-c", emptyPartOverride {partOverrideCSources = Just (CSources ["c.c"] [] [])})],
            manifestCopyrightHeld = Map.fromList [(name, "Its author wrote all of it.") | name <- ["unclassified", "without-c"]]
          }
        noInputs {oweInputsForeignSources = Map.fromList [(StorePath "/src/unclassified", ForeignSourceFiles ["a.c"])]}
        `shouldBe` Left
          [ OweProblemUnclassifiedCSources "unclassified" ["a.c"],
            OweProblemCSourcesWithoutC "without-c"
          ]

    it "owes the source of a library whose copyright is held for the code of other projects it compiles, if their licenses ask for it" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestAudiences = Map.singleton "recipients" recipients {audienceOwnSource = OwnSourceReceived},
            manifestPolicy = stating [(setting, StatedMet) | obligation <- gplCombinedDeclared, Just setting <- [settingOf obligation]],
            manifestPackages = [static "held"],
            manifestParts = Map.fromList [("held", emptyPartOverride {partOverrideCSources = Just (CSources [] [VendoredSources "v" [LicenseNameLGPL3Only] ["v.c"]] [])})],
            manifestCopyrightHeld = Map.fromList [("held", "Its author wrote all of it.")]
          }
        noInputs {oweInputsForeignSources = Map.fromList [(StorePath "/src/held", ForeignSourceFiles ["v.c"])]}
        `shouldBe` Right
          ( Obligations
              [ (owed "held" "1" SectionStatic [LicenseNameMIT] [ObligationSourced SourcedSource])
                  { owedPartOwedTo = Map.empty,
                    owedPartVendored = [OwedVendored "v" [LicenseNameLGPL3Only] [] (Map.singleton "recipients" ([ObligationShown ShownNotice, ObligationSourced SourcedSource, ObligationOfProgram OfProgramRelinkable, ObligationOfProgram OfProgramModificationPermitted] ++ gplCombinedDeclared))],
                    owedPartLaterVersions = [],
                    owedPartOverridden = [Overridden OverriddenWhatCSources Nothing]
                  }
              ]
          )

    it "keeps the classification of the foreign files of a Haskell library whose copyright is held, though isOurs does not claim it, but not that of another library that is unused" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPackages =
              [ (package "held" "1" [ExpressionLeaf LicenseNameMIT]) {packageDistributed = DistributionGiven},
                package "unused" "1" [ExpressionLeaf LicenseNameMIT]
              ],
            manifestParts =
              Map.fromList
                [ ("held", emptyPartOverride {partOverrideCSources = Just (CSources ["a.c"] [] [])}),
                  ("unused", emptyPartOverride {partOverrideCSources = Just (CSources ["a.c"] [] [])})
                ],
            manifestCopyrightHeld = Map.fromList [("held", "Its author wrote all of it.")]
          }
        noInputs {oweInputsForeignSources = Map.fromList [(StorePath "/src/held", ForeignSourceFiles ["a.c"])]}
        `shouldBe` Left [OweProblemStaleCSources "unused"]

    it "asks what code of other projects a crate or a package that is not a Haskell library holds, though its copyright is held, and keeps what is said of it" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPackages =
              [ (static "held-crate")
                  { packageKind = PackageKindCrate,
                    packageOutputs = []
                  },
                (cLibrary "held-c") {packageLinkedIn = LinkageLinkedIn},
                (cLibrary "held-declared") {packageDistributed = DistributionGiven},
                cLibrary "held-in-closure",
                (static "held-classified")
                  { packageKind = PackageKindCrate,
                    packageOutputs = []
                  }
              ],
            manifestParts =
              Map.fromList
                [ ("held-declared", declaredNone),
                  ("held-classified", emptyPartOverride {partOverrideCSources = Just (CSources ["c/k.c"] [] [])})
                ],
            manifestCopyrightHeld = Map.fromList [(name, "Its author wrote all of it.") | name <- ["held-crate", "held-c", "held-declared", "held-in-closure", "held-classified"]]
          }
        noInputs
          { oweInputsForeignSources =
              Map.fromList
                [ (StorePath "/src/held-crate", ForeignSourceFiles ["c/k.c"]),
                  (StorePath "/src/held-classified", ForeignSourceFiles ["c/k.c"])
                ],
            oweInputsClosure = [StorePath "/nix/store/h-held-in-closure-1"]
          }
        `shouldBe` Left
          [ OweProblemUnclassifiedCSources "held-crate" ["c/k.c"],
            OweProblemVendoredUndeclared "held-c",
            OweProblemVendoredUndeclared "held-in-closure"
          ]

    it "asks where the source of a crate from a registry or a git repository is, which was not found" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPackages =
              [ (static "unresolved")
                  { packageKind = PackageKindCrate,
                    packageOutputs = [],
                    packageSource = Nothing,
                    packageSourceSubdir = Nothing,
                    packageSources = []
                  }
              ]
          }
        noInputs
        `shouldBe` Left [OweProblemCrateSourceUnresolved "unresolved"]

    it "owes what their own licenses ask for packages of ours, as for any other, because others contribute to them" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPolicy = declaring gplCombinedDeclared,
            manifestPackages =
              [ (static "ours") {packageOurs = OwnershipOurs},
                (static "ours-gpl")
                  { packageOurs = OwnershipOurs,
                    packageLicenses = [ExpressionLeaf LicenseNameGPL3Only]
                  },
                (package "app" "1" [ExpressionLeaf LicenseNameGPL3Only])
                  { packageOurs = OwnershipOurs,
                    packageDistributed = DistributionGiven
                  }
              ],
            manifestParts = Map.fromList [("ours", emptyPartOverride {partOverrideCSources = Just (CSources [] [VendoredSources "v" [LicenseNameMIT] ["v.c"]] [])})]
          }
        noInputs
          { oweInputsClosure = [StorePath "/nix/store/h-app-1"],
            oweInputsForeignSources = Map.fromList [(StorePath "/src/ours", ForeignSourceFiles ["v.c"])]
          }
        `shouldBe` Left [OweProblemUnmet "ours-gpl" Nothing "recipients" (Activation LicenseNameGPL3Only "§5(c)" (ObligationOfProgram (OfProgramCombinedUnder LicenseNameGPL3Only))) UnmetWithoutOwnSource]

    it "lists a library of ours under its own licenses, with what they ask" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPolicy = declaring gplDeclared,
            manifestPackages =
              [ (static "ours") {packageOurs = OwnershipOurs},
                (package "app" "1" [ExpressionLeaf LicenseNameGPL3Only])
                  { packageOurs = OwnershipOurs,
                    packageDistributed = DistributionGiven
                  }
              ],
            manifestParts = Map.fromList [("ours", emptyPartOverride {partOverrideCSources = Just (CSources [] [VendoredSources "v" [LicenseNameCC0] ["v.c"]] [])})]
          }
        noInputs
          { oweInputsClosure = [StorePath "/nix/store/h-app-1"],
            oweInputsForeignSources = Map.fromList [(StorePath "/src/ours", ForeignSourceFiles ["v.c"])]
          }
        `shouldBe` Right
          ( Obligations
              [ (owed "ours" "1" SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice])
                  { owedPartVendored = [OwedVendored "v" [LicenseNameCC0] [] Map.empty],
                    owedPartLaterVersions = [],
                    owedPartOverridden = [Overridden OverriddenWhatCSources Nothing]
                  },
                (owed "app" "1" SectionShipped [LicenseNameGPL3Only] [ObligationShown ShownNotice, ObligationSourced SourcedSource]) {owedPartOwedTo = Map.singleton "recipients" gplOwed}
              ]
          )

    it "reports a package whose copyright is said to be held that is not found" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPackages = [(static "ours") {packageOurs = OwnershipOurs}],
            manifestCopyrightHeld = Map.fromList [("ours", "Its author wrote all of it."), ("gone", "Its author wrote all of it.")]
          }
        noInputs
        `shouldBe` Left [OweProblemCopyrightHeldUnneeded "gone"]

    it "keeps a classification of a distributed Haskell library that isOurs does not claim, and of a boot library, and reports one of another name" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPackages =
              [ (package "claimed-not" "1" [ExpressionLeaf LicenseNameMIT]) {packageDistributed = DistributionGiven},
                (static "mine") {packageOurs = OwnershipOurs},
                (static "boot-lib") {packageKind = PackageKindBoot},
                cLibrary "c"
              ],
            manifestParts =
              Map.fromList
                [ ("claimed-not", emptyPartOverride {partOverrideCSources = Just (CSources ["a.c"] [] [])}),
                  ("boot-lib", emptyPartOverride {partOverrideCSources = Just (CSources ["b.c"] [] [])}),
                  ("c", declaredNone {partOverrideCSources = Just (CSources [] [] [])})
                ]
          }
        noInputs {oweInputsForeignSources = Map.fromList [(StorePath "/src/claimed-not", ForeignSourceFiles ["a.c"]), (StorePath "/src/boot-lib", ForeignSourceFiles ["b.c"])]}
        `shouldBe` Left
          [ OweProblemStaleCSources "c",
            OweProblemStaleVendored "c"
          ]

    it "reports an override of the user's about outputs other than those in the closure as stale" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPackages =
              [ (package "library" "1" [ExpressionLeaf LicenseNameMIT])
                  { packageOutputs =
                      [ Output "out" (StorePath "/nix/store/h-library-1"),
                        Output "bin" (StorePath "/nix/store/h-library-1-bin")
                      ]
                  }
              ],
            manifestParts =
              Map.fromList
                [ ( "library",
                    emptyPartOverride
                      { partOverrideOnlyOutputs = Just ["out"],
                        partOverrideLicenses = Just [LicenseNameMIT]
                      }
                  )
                ]
          }
        noInputs {oweInputsClosure = [StorePath "/nix/store/h-library-1", StorePath "/nix/store/h-library-1-bin"]}
        `shouldBe` Left [OweProblemStale "library"]

    let eitherOf :: LicenseName -> NonEmpty LicenseName -> Expression LicenseName
        eitherOf first rest = ExpressionOr (ExpressionLeaf first) (fmap ExpressionLeaf rest)
    let chosen :: Text -> Section -> [LicenseName] -> [Obligation] -> Expression LicenseName -> OwedPart
        chosen name use licenses obligations from =
          (owed name "1" use licenses obligations) {owedPartChosenFrom = Just from}

    it "takes the choice of a part's licenses that asks least of us, and records what it chose from" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPackages =
              [ (static "a") {packageLicenses = [eitherOf LicenseNameMIT (LicenseNameCC0 :| [])]},
                (static "b") {packageLicenses = [ExpressionLeaf LicenseNameMIT, eitherOf LicenseNameCC0 (LicenseNameMIT :| [])]}
              ]
          }
        noInputs
        `shouldBe` Right
          ( Obligations
              [ chosen "a" SectionStatic [LicenseNameCC0] [] (ExpressionOr (ExpressionLeaf LicenseNameMIT) (ExpressionLeaf LicenseNameCC0 :| [])),
                chosen "b" SectionStatic [LicenseNameMIT, LicenseNameCC0] [ObligationShown ShownNotice] (ExpressionAnd (ExpressionLeaf LicenseNameMIT) (ExpressionOr (ExpressionLeaf LicenseNameCC0) (ExpressionLeaf LicenseNameMIT :| []) :| []))
              ]
          )

    it "takes a choice that is accepted over one that asks less, and one that asks for no source over one that does" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPackages =
              [ (static "a") {packageLicenses = [ExpressionOr (ExpressionLeaf (LicenseNameOther "LicenseRef-Unread")) (ExpressionLeaf LicenseNameMIT :| [])]},
                package "l" "1" [eitherOf LicenseNameLGPL21Only (LicenseNameMIT :| [])]
              ]
          }
        noInputs
          { oweInputsClosure = [StorePath "/nix/store/h-l-1"],
            oweInputsLinked = Set.fromList [StorePath "/nix/store/h-l-1"]
          }
        `shouldBe` Right
          ( Obligations
              [ chosen "a" SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice] (ExpressionOr (ExpressionLeaf (LicenseNameOther "LicenseRef-Unread")) (ExpressionLeaf LicenseNameMIT :| [])),
                chosen "l" SectionDynamic [LicenseNameMIT] [ObligationShown ShownNotice] (ExpressionOr (ExpressionLeaf LicenseNameLGPL21Only) (ExpressionLeaf LicenseNameMIT :| []))
              ]
          )

    it "prefers a choice whose notices the root of its source holds a license file named for, and otherwise the one listed first" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPackages =
              [ (static "named") {packageLicenses = [eitherOf LicenseNameApache2 (LicenseNameMIT :| [])]},
                (static "unnamed") {packageLicenses = [eitherOf LicenseNameApache2 (LicenseNameMIT :| [])]}
              ]
          }
        noInputs {oweInputsRootFiles = Map.fromList [(StorePath "/src/named", ["LICENSE-MIT", "README"]), (StorePath "/src/unnamed", ["LICENSE"])]}
        `shouldBe` Right
          ( Obligations
              [ chosen "named" SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice] (ExpressionOr (ExpressionLeaf LicenseNameApache2) (ExpressionLeaf LicenseNameMIT :| [])),
                chosen "unnamed" SectionStatic [LicenseNameApache2] [ObligationShown ShownNotice] (ExpressionOr (ExpressionLeaf LicenseNameApache2) (ExpressionLeaf LicenseNameMIT :| []))
              ]
          )

    it "refuses what is shipped under no license at all" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest {manifestPackages = [(package "s" "1" []) {packageDistributed = DistributionGiven}]}
        noInputs {oweInputsClosure = [StorePath "/nix/store/h-s-1"]}
        `shouldBe` Left [OweProblemUnlicensed "s"]

    it "prefers a choice that asks for nothing over one whose notice a license file is named for, and one that asks for no source over one whose notices it holds" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPackages =
              [ (static "a") {packageLicenses = [eitherOf LicenseNameMIT (LicenseNameCC0 :| [])]},
                package "l" "1" [eitherOf LicenseNameLGPL21Only (LicenseNameMIT :| [])]
              ]
          }
        noInputs
          { oweInputsClosure = [StorePath "/nix/store/h-l-1"],
            oweInputsLinked = Set.fromList [StorePath "/nix/store/h-l-1"],
            oweInputsRootFiles =
              Map.fromList
                [ (StorePath "/src/a", ["LICENSE-MIT"]),
                  (StorePath "/src/l", ["LICENSE-LGPL-2.1-only"])
                ]
          }
        `shouldBe` Right
          ( Obligations
              [ chosen "a" SectionStatic [LicenseNameCC0] [] (ExpressionOr (ExpressionLeaf LicenseNameMIT) (ExpressionLeaf LicenseNameCC0 :| [])),
                chosen "l" SectionDynamic [LicenseNameMIT] [ObligationShown ShownNotice] (ExpressionOr (ExpressionLeaf LicenseNameLGPL21Only) (ExpressionLeaf LicenseNameMIT :| []))
              ]
          )

    it "reports a part whose licenses leave no choice accepted for how it is used, with every choice" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPolicy = declaring gplDeclared,
            manifestPackages =
              [ (static "compiled") {packageLicenses = [eitherOf LicenseNameGPL3Only (LicenseNameGPL2Only :| [])]},
                package "loaded" "1" [eitherOf LicenseNameGPL3Only (LicenseNameGPL2Only :| [])],
                (package "shipped" "1" [ExpressionOr (ExpressionLeaf (LicenseNameOther "unfree")) (ExpressionLeaf (LicenseNameOther "other-unfree") :| [])]) {packageDistributed = DistributionGiven},
                (package "free" "1" [ExpressionOr (ExpressionLeaf (LicenseNameOther "unfree")) (ExpressionLeaf LicenseNameGPL3Only :| [])]) {packageDistributed = DistributionGiven}
              ]
          }
        noInputs
          { oweInputsClosure = map StorePath ["/nix/store/h-loaded-1", "/nix/store/h-shipped-1", "/nix/store/h-free-1"],
            oweInputsLinked = Set.fromList [StorePath "/nix/store/h-loaded-1"]
          }
        `shouldBe` Left
          [ OweProblemNoChoiceAccepted
              "compiled"
              SectionStatic
              [ ([LicenseNameGPL3Only], [OweProblemUnmet "compiled" Nothing "recipients" (Activation LicenseNameGPL3Only "§5(c)" (ObligationOfProgram (OfProgramCombinedUnder LicenseNameGPL3Only))) (UnmetOurWorkIncompatible IncompatibilityProprietary)]),
                ([LicenseNameGPL2Only], [OweProblemUnmet "compiled" Nothing "recipients" (Activation LicenseNameGPL2Only "§2(b)" (ObligationOfProgram (OfProgramCombinedUnder LicenseNameGPL2Only))) (UnmetOurWorkIncompatible IncompatibilityProprietary)])
              ],
            OweProblemNoChoiceAccepted
              "loaded"
              SectionDynamic
              [ ([LicenseNameGPL3Only], [OweProblemUnmet "loaded" Nothing "recipients" (Activation LicenseNameGPL3Only "§5(c)" (ObligationOfProgram (OfProgramCombinedUnder LicenseNameGPL3Only))) (UnmetOurWorkIncompatible IncompatibilityProprietary)]),
                ([LicenseNameGPL2Only], [OweProblemUnmet "loaded" Nothing "recipients" (Activation LicenseNameGPL2Only "§2(b)" (ObligationOfProgram (OfProgramCombinedUnder LicenseNameGPL2Only))) (UnmetOurWorkIncompatible IncompatibilityProprietary)])
              ],
            OweProblemNoChoiceAccepted
              "shipped"
              SectionShipped
              [ ([LicenseNameOther "unfree"], [OweProblemForbidden "shipped" Nothing "recipients" (LicenseNameOther "unfree") (ActRun :| [ActConvey])]),
                ([LicenseNameOther "other-unfree"], [OweProblemForbidden "shipped" Nothing "recipients" (LicenseNameOther "other-unfree") (ActRun :| [ActConvey])])
              ]
          ]

    it "takes the choice someone made, saying why, and reports one that is not a choice, is not accepted, or is the one licensure takes" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPackages =
              [ (static "made") {packageLicenses = [eitherOf LicenseNameMIT (LicenseNameApache2 :| [])]},
                (static "unordered") {packageLicenses = [ExpressionLeaf LicenseNameMIT, eitherOf LicenseNameApache2 (LicenseNameISC :| [])]},
                (static "none") {packageLicenses = [eitherOf LicenseNameMIT (LicenseNameApache2 :| [])]},
                (static "refused") {packageLicenses = [eitherOf LicenseNameGPL3Only (LicenseNameMIT :| [])]},
                (static "taken") {packageLicenses = [eitherOf LicenseNameMIT (LicenseNameApache2 :| [])]},
                (static "known") {packageLicenses = [eitherOf LicenseNameMIT (LicenseNameApache2 :| [])]}
              ],
            manifestParts =
              Map.fromList
                [ ("made", emptyPartOverride {partOverrideChoice = Just (ChoiceOverride [LicenseNameApache2] "Its other users take it under Apache.")}),
                  ("unordered", emptyPartOverride {partOverrideChoice = Just (ChoiceOverride [LicenseNameISC, LicenseNameMIT] "ISC.")}),
                  ("none", emptyPartOverride {partOverrideChoice = Just (ChoiceOverride [LicenseNameISC] "ISC.")}),
                  ("refused", emptyPartOverride {partOverrideChoice = Just (ChoiceOverride [LicenseNameGPL3Only] "GPL.")}),
                  ("taken", emptyPartOverride {partOverrideChoice = Just (ChoiceOverride [LicenseNameMIT] "MIT.")})
                ],
            manifestKnown = Map.fromList [("known", emptyPartOverride {partOverrideChoice = Just (ChoiceOverride [LicenseNameMIT] "MIT.")})]
          }
        noInputs
        `shouldBe` Left
          [ OweProblemNotAChoice "none" [LicenseNameISC] [[LicenseNameMIT], [LicenseNameApache2]],
            OweProblemUnmet "refused" Nothing "recipients" (Activation LicenseNameGPL3Only "§5(c)" (ObligationOfProgram (OfProgramCombinedUnder LicenseNameGPL3Only))) (UnmetOurWorkIncompatible IncompatibilityProprietary),
            OweProblemChoiceUnneeded "taken"
          ]

    it "lists a part under the choice someone made, with why" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPackages = [(static "made") {packageLicenses = [eitherOf LicenseNameMIT (LicenseNameApache2 :| [])]}],
            manifestParts = Map.fromList [("made", emptyPartOverride {partOverrideChoice = Just (ChoiceOverride [LicenseNameApache2] "Its other users take it under Apache.")})]
          }
        noInputs
        `shouldBe` Right
          ( Obligations
              [ (chosen "made" SectionStatic [LicenseNameApache2] [ObligationShown ShownNotice] (ExpressionOr (ExpressionLeaf LicenseNameMIT) (ExpressionLeaf LicenseNameApache2 :| [])))
                  { owedPartOverridden = [Overridden OverriddenWhatChoice (Just "Its other users take it under Apache.")]
                  }
              ]
          )

    it "compiles in a crate that what is distributed links against, without any static archive, and asks whose the foreign files of its source are" $
      let crate :: Text -> Package
          crate name =
            (static name)
              { packageKind = PackageKindCrate,
                packageOutputs = []
              }
       in alone
            emptyManifest {manifestPackages = [crate "plain", crate "foreign", crate "unread"]}
            noInputs
              { oweInputsForeignSources =
                  Map.fromList
                    [ (StorePath "/src/plain", ForeignSourceFiles []),
                      (StorePath "/src/foreign", ForeignSourceFiles ["c/k.c"])
                    ]
              }
            `shouldBe` Left
              [ OweProblemUnclassifiedCSources "foreign" ["c/k.c"],
                OweProblemNoForeignSource "unread"
              ]

    it "compiles in a crate whose source compiles nothing foreign" $
      alone
        emptyManifest
          { manifestPackages =
              [ (static "plain")
                  { packageKind = PackageKindCrate,
                    packageOutputs = []
                  }
              ]
          }
        noInputs {oweInputsForeignSources = Map.fromList [(StorePath "/src/plain", ForeignSourceFiles [])]}
        `shouldBe` Right (Obligations [(owed "plain" "1" SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice]) {owedPartKind = PartKindRust}])

    it "compiles in a boot library that what is distributed links against, without any static archive, and asks how a crate that only build scripts depend on is used there" $
      [ alone
          emptyManifest
            { manifestPackages =
                [ (static "boot")
                    { packageKind = PackageKindBoot,
                      packageOutputs = []
                    }
                ]
            }
          noInputs {oweInputsForeignSources = Map.fromList [(StorePath "/src/boot", ForeignSourceFiles [])]},
        alone
          emptyManifest
            { manifestPackages =
                [ (static "scripted")
                    { packageKind = PackageKindBuildCrate,
                      packageOutputs = []
                    }
                ]
            }
          noInputs {oweInputsForeignSources = Map.fromList [(StorePath "/src/scripted", ForeignSourceFiles [])]}
      ]
        `shouldBe` [ Right (Obligations [owed "boot" "1" SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice]]),
                     Left [OweProblemBuildScriptUndecided "scripted"]
                   ]

    it "refuses each part in the whole a part asks to be offered under its license, however it is in it, and the code of others a part holds, but not what is only shipped beside it" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestAudiences = Map.singleton "recipients" recipients {audienceOwnSource = OwnSourceReceived},
            manifestPolicy = stating [(setting, StatedMet) | obligation <- ObligationAttested AttestedDistinctName : gplCombinedDeclared, Just setting <- [settingOf obligation]],
            manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
            manifestPackages =
              [ (package "app" "1" [ExpressionLeaf LicenseNameMIT])
                  { packageOurs = OwnershipOurs,
                    packageDistributed = DistributionGiven
                  },
                (static "gpl") {packageLicenses = [ExpressionLeaf LicenseNameGPL3Only]},
                (static "holder") {packageKind = PackageKindNix},
                package "loaded" "1" [ExpressionLeaf LicenseNameOpenSSL],
                package "shipped" "1" [ExpressionLeaf LicenseNameOpenSSL]
              ],
            manifestParts = Map.singleton "holder" emptyPartOverride {partOverrideVendored = Just (VendoredDeclaration [VendoredCode "ssl" [LicenseNameOpenSSL] Nothing] "Its lib holds ssl.")},
            manifestExtraParts = [ExtraPart "asset" "1" [LicenseNameOpenSSL] SectionEmbedded]
          }
        noInputs
          { oweInputsClosure = [StorePath "/nix/store/h-app-1", StorePath "/nix/store/h-loaded-1", StorePath "/nix/store/h-shipped-1"],
            oweInputsLinked = Set.fromList [StorePath "/nix/store/h-loaded-1"]
          }
        `shouldBe` Left
          [ OweProblemCombinationRefused
              "gpl"
              LicenseNameGPL3Only
              "holder"
              Refusal
                { refusalLicense = LicenseNameOpenSSL,
                  refusalGrants = []
                },
            OweProblemCombinationRefused
              "gpl"
              LicenseNameGPL3Only
              "loaded"
              Refusal
                { refusalLicense = LicenseNameOpenSSL,
                  refusalGrants = []
                },
            OweProblemCombinationRefused
              "gpl"
              LicenseNameGPL3Only
              "asset"
              Refusal
                { refusalLicense = LicenseNameOpenSSL,
                  refusalGrants = []
                }
          ]

    it "refuses each part in the whole that what of ours an act gives asks to be offered under its license, but not what else it gives, nor for a program of others it gives, nor for what is only shipped" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestAudiences = Map.singleton "recipients" recipients {audienceOwnSource = OwnSourceReceived},
            manifestPolicy = declaring gplDeclared,
            manifestPackages =
              [ (package "app" "1" [ExpressionLeaf LicenseNameGPL2Only])
                  { packageOurs = OwnershipOurs,
                    packageDistributed = DistributionGiven
                  },
                (package "viewer" "1" [ExpressionLeaf LicenseNameApache2])
                  { packageOurs = OwnershipOurs,
                    packageDistributed = DistributionGiven
                  },
                (package "theirs" "1" [ExpressionLeaf LicenseNameGPL2Only]) {packageDistributed = DistributionGiven},
                (package "tool" "1" [ExpressionLeaf LicenseNameGPL2Only]) {packageOurs = OwnershipOurs},
                package "lib" "1" [ExpressionLeaf LicenseNameApache2]
              ]
          }
        noInputs
          { oweInputsClosure = map StorePath ["/nix/store/h-app-1", "/nix/store/h-viewer-1", "/nix/store/h-theirs-1", "/nix/store/h-tool-1", "/nix/store/h-lib-1"],
            oweInputsLinked = Set.fromList [StorePath "/nix/store/h-lib-1"]
          }
        `shouldBe` Left
          [ OweProblemCombinationRefused
              "app"
              LicenseNameGPL2Only
              "lib"
              Refusal
                { refusalLicense = LicenseNameApache2,
                  refusalGrants = [WholeGrant LicenseNameApache2 "§4" (WholeLicensesOnly [LicenseNameGPL3Only, LicenseNameGPL3OrLater, LicenseNameAGPL3Only, LicenseNameAGPL3OrLater])]
                }
          ]

    it "permits code under an exception for object code to be part of any whole only in the form that exception is about" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestAudiences = Map.singleton "recipients" recipients {audienceOwnSource = OwnSourceReceived},
            manifestPolicy = stating [(setting, StatedMet) | obligation <- gplCombinedDeclared, Just setting <- [settingOf obligation]],
            manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
            manifestPackages =
              [ (package "app" "1" [ExpressionLeaf LicenseNameMIT])
                  { packageOurs = OwnershipOurs,
                    packageDistributed = DistributionGiven
                  },
                (static "gpl") {packageLicenses = [ExpressionLeaf LicenseNameGPL3Only]},
                (static "object") {packageLicenses = [ExpressionLeaf (LicenseNameWith LicenseNameGPL2Only ExceptionNameGCC20)]}
              ],
            manifestExtraParts = [ExtraPart "embedded" "1" [LicenseNameWith LicenseNameGPL2Only ExceptionNameGCC20] SectionEmbedded]
          }
        noInputs {oweInputsClosure = [StorePath "/nix/store/h-app-1"]}
        `shouldBe` Left
          [ OweProblemCombinationRefused
              "gpl"
              LicenseNameGPL3Only
              "embedded"
              Refusal
                { refusalLicense = LicenseNameWith LicenseNameGPL2Only ExceptionNameGCC20,
                  refusalGrants = []
                },
            OweProblemCombinationRefused
              "embedded"
              LicenseNameGPL2Only
              "gpl"
              Refusal
                { refusalLicense = LicenseNameGPL3Only,
                  refusalGrants = [WholeGrant LicenseNameGPL3Only "§13" (WholeLicensesOnly [LicenseNameAGPL3Only, LicenseNameAGPL3OrLater])]
                }
          ]

    it "refuses a part in the whole that the code of others a part holds asks to be offered under its license" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestAudiences = Map.singleton "recipients" recipients {audienceOwnSource = OwnSourceReceived},
            manifestPolicy = stating [(setting, StatedMet) | obligation <- gplCombinedDeclared, Just setting <- [settingOf obligation]],
            manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
            manifestPackages =
              [ (package "app" "1" [ExpressionLeaf LicenseNameMIT])
                  { packageOurs = OwnershipOurs,
                    packageDistributed = DistributionGiven
                  },
                (static "holder") {packageKind = PackageKindNix},
                (static "apache") {packageLicenses = [ExpressionLeaf LicenseNameApache2]}
              ],
            manifestParts = Map.singleton "holder" emptyPartOverride {partOverrideVendored = Just (VendoredDeclaration [VendoredCode "g" [LicenseNameGPL2Only] Nothing] "Its lib holds g.")}
          }
        noInputs {oweInputsClosure = [StorePath "/nix/store/h-app-1"]}
        `shouldBe` Left
          [ OweProblemCombinationRefused
              "holder"
              LicenseNameGPL2Only
              "apache"
              Refusal
                { refusalLicense = LicenseNameApache2,
                  refusalGrants = [WholeGrant LicenseNameApache2 "§4" (WholeLicensesOnly [LicenseNameGPL3Only, LicenseNameGPL3OrLater, LicenseNameAGPL3Only, LicenseNameAGPL3OrLater])]
                }
          ]

    it "refuses the code of others a part holds under a license that does not permit what we do with it" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPackages = [(static "holder") {packageKind = PackageKindNix}],
            manifestParts = Map.singleton "holder" emptyPartOverride {partOverrideVendored = Just (VendoredDeclaration [VendoredCode "u" [LicenseNameOther "LicenseRef-Unknown"] Nothing] "Its lib holds u.")}
          }
        noInputs
        `shouldBe` Left [OweProblemForbidden "holder" (Just "u") "recipients" (LicenseNameOther "LicenseRef-Unknown") (ActRun :| [ActConvey, ActCombine])]

    it "refuses an extra part under a license that does not permit what we do with it" $
      runWithEveryPackageStaticAndHaskellOnly emptyManifest {manifestExtraParts = [ExtraPart "unread" "1" [LicenseNameOther "LicenseRef-Unknown"] SectionShipped]} noInputs
        `shouldBe` Left [OweProblemForbidden "unread" Nothing "recipients" (LicenseNameOther "LicenseRef-Unknown") (ActRun :| [ActConvey])]

    it "takes what licenses the policy declares to be used by the code of others parts hold, as the user or licensure declares or classifies it, and by extra parts, and reports one licensure knows though a part is under it" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPolicy = (manifestPolicy emptyManifest) {policyLicenseTerms = Map.fromList [(name, LicenseTerms AsksNotice "It asks that its notice be kept.") | name <- ["LicenseRef-Declared", "LicenseRef-Known", "LicenseRef-Classified", "LicenseRef-Extra", "MIT"]]},
            manifestPackages =
              [ (static "declared") {packageKind = PackageKindNix},
                (static "known") {packageKind = PackageKindNix},
                static "classified"
              ],
            manifestParts =
              Map.fromList
                [ ("declared", emptyPartOverride {partOverrideVendored = Just (VendoredDeclaration [VendoredCode "d" [LicenseNameOther "LicenseRef-Declared"] Nothing] "Its lib holds d.")}),
                  ("classified", emptyPartOverride {partOverrideCSources = Just (CSources [] [VendoredSources "c" [LicenseNameOther "LicenseRef-Classified"] ["cbits/"]] [])})
                ],
            manifestKnown = Map.singleton "known" emptyPartOverride {partOverrideVendored = Just (VendoredDeclaration [VendoredCode "k" [LicenseNameOther "LicenseRef-Known"] Nothing] "Its lib holds k.")},
            manifestExtraParts = [ExtraPart "extra" "1" [LicenseNameOther "LicenseRef-Extra"] SectionStatic]
          }
        noInputs {oweInputsForeignSources = Map.singleton (StorePath "/src/classified") (ForeignSourceFiles ["cbits/c.c"])}
        `shouldBe` Left [OweProblemLicenseTermsUnneeded "MIT"]

    it "keeps every setting that something owed asks about, though nothing owed asks for what the GPL asks" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestAudiences = Map.singleton "readers" recipients {audienceAdvertising = AdvertisingDone},
            manifestPolicy = stating [(SettingClaim ClaimAcknowledgesInAdvertising, StatedMet), (SettingClaim ClaimEndorsesWithReservedNames, StatedMet)],
            manifestPackages = [(static "adv") {packageLicenses = [ExpressionLeaf LicenseNameBSD4Clause]}]
          }
        noInputs
        `shouldBe` Right (Obligations [(owed "adv" "1" SectionStatic [LicenseNameBSD4Clause] [ObligationShown ShownNotice]) {owedPartOwedTo = Map.singleton "readers" [ObligationShown ShownNotice, ObligationAttested AttestedAdvertisingAcknowledgement, ObligationAttested AttestedNoEndorsement]}])

    it "waives only the notice of a part where an override says its notice is not owed" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPolicy = declaring gplDeclared,
            manifestPackages = [package "s" "2" [ExpressionLeaf LicenseNameGPL3Only]],
            manifestParts = Map.singleton "s" emptyPartOverride {partOverrideObligations = Just (ObligationsOverride (Just Waived) Nothing Nothing "Its notice is in the documentation we ship.")}
          }
        noInputs {oweInputsClosure = [StorePath "/nix/store/h-s-2"]}
        `shouldBe` Right
          ( Obligations
              [ (owed "s" "2" SectionShipped [LicenseNameGPL3Only] [ObligationSourced SourcedSource])
                  { owedPartOwedTo = Map.singleton "recipients" (ObligationSourced SourcedSource : gplDeclared),
                    owedPartLaterVersions = [],
                    owedPartOverridden = [Overridden OverriddenWhatObligationsNotice (Just "Its notice is in the documentation we ship.")]
                  }
              ]
          )

    it "refuses a part that asks for the whole to be offered under its license, where a license of what is ours, which permits everything, may not be" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestAudiences = Map.singleton "recipients" recipients {audienceOwnSource = OwnSourceReceived},
            manifestPolicy = stating [(setting, StatedMet) | obligation <- gplCombinedDeclared, Just setting <- [settingOf obligation]],
            manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
            manifestPackages =
              [ (package "app" "1" [ExpressionLeaf LicenseNameGPL2Only])
                  { packageOurs = OwnershipOurs,
                    packageDistributed = DistributionGiven
                  },
                (static "agpl") {packageLicenses = [ExpressionLeaf LicenseNameAGPL3Only]}
              ]
          }
        noInputs {oweInputsClosure = [StorePath "/nix/store/h-app-1"]}
        `shouldBe` Left
          [ OweProblemUnmet
              "agpl"
              Nothing
              "recipients"
              (Activation LicenseNameAGPL3Only "§5(c)" (ObligationOfProgram (OfProgramCombinedUnder LicenseNameAGPL3Only)))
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

    it "takes no one to use the code of others in what is ours over a network where an override of what is ours says they never interact with it, saying why" $
      alone
        emptyManifest
          { manifestAudiences = Map.fromList [("customers", recipients {audienceOwnSource = OwnSourceReceived}), ("users", recipients {audienceDelivery = DeliveryService})],
            manifestPolicy = declaring (ObligationOfProgram OfProgramRuntimeNotices : gplDeclared),
            manifestCopyrightHeld = Map.fromList [("ours", "Its author wrote all of it.")],
            manifestPackages =
              [ (cLibrary "ours")
                  { packageOurs = OwnershipOurs,
                    packageDistributed = DistributionGiven
                  }
              ],
            manifestParts =
              Map.singleton
                "ours"
                emptyPartOverride
                  { partOverrideVendored = Just (VendoredDeclaration [VendoredCode "a" [LicenseNameAGPL3Only] Nothing] "It holds a."),
                    partOverrideObligations = Just (ObligationsOverride Nothing Nothing (Just Waived) "Nothing that users use over a network runs it.")
                  }
          }
        noInputs
          { oweInputsClosure = [StorePath "/nix/store/h-ours-1"],
            oweInputsObject = Set.fromList [StorePath "/nix/store/h-ours-1"]
          }
        `shouldBe` Right
          ( Obligations
              [ OwedPart
                  { owedPartName = "ours",
                    owedPartKind = PartKindOther,
                    owedPartActs = ["act"],
                    owedPartVersion = "1",
                    owedPartUse = SectionStatic,
                    owedPartForm = FormObject,
                    owedPartLicenses = [LicenseNameMIT],
                    owedPartChosenFrom = Nothing,
                    owedPartSource = Just (StorePath "/src/ours"),
                    owedPartSources = [StoreSource (StorePath "/src/ours") Nothing Nothing],
                    owedPartOwedTo = Map.empty,
                    owedPartChanges = [],
                    owedPartVendored = [OwedVendored "a" [LicenseNameAGPL3Only] [] (Map.singleton "customers" [ObligationShown ShownNotice, ObligationSourced SourcedSource, ObligationOfProgram (OfProgramCombinedUnder LicenseNameAGPL3Only), ObligationOfProgram OfProgramRuntimeNotices, ObligationAttested AttestedNoFurtherRestrictions, ObligationAttested AttestedNoConflictingObligations, ObligationAttested AttestedBuildScripts])],
                    owedPartLaterVersions = [],
                    owedPartOverridden =
                      [ Overridden OverriddenWhatVendored (Just "It holds a."),
                        Overridden OverriddenWhatObligationsNetworkSource (Just "Nothing that users use over a network runs it.")
                      ]
                  }
              ]
          )

    it "owes no source for the code of others in what is ours where an override of what is ours says its source is not owed, saying why" $
      alone
        emptyManifest
          { manifestAudiences = Map.singleton "customers" recipients {audienceOwnSource = OwnSourceReceived},
            manifestPolicy = declaring (ObligationOfProgram OfProgramRuntimeNotices : filter (/= ObligationAttested AttestedBuildScripts) gplDeclared),
            manifestCopyrightHeld = Map.fromList [("ours", "Its author wrote all of it.")],
            manifestPackages =
              [ (cLibrary "ours")
                  { packageOurs = OwnershipOurs,
                    packageDistributed = DistributionGiven
                  }
              ],
            manifestParts =
              Map.singleton
                "ours"
                emptyPartOverride
                  { partOverrideVendored = Just (VendoredDeclaration [VendoredCode "a" [LicenseNameAGPL3Only] Nothing] "It holds a."),
                    partOverrideObligations = Just (ObligationsOverride Nothing (Just Waived) Nothing "The source is offered in writing.")
                  }
          }
        noInputs
          { oweInputsClosure = [StorePath "/nix/store/h-ours-1"],
            oweInputsObject = Set.fromList [StorePath "/nix/store/h-ours-1"]
          }
        `shouldBe` Right
          ( Obligations
              [ OwedPart
                  { owedPartName = "ours",
                    owedPartKind = PartKindOther,
                    owedPartActs = ["act"],
                    owedPartVersion = "1",
                    owedPartUse = SectionStatic,
                    owedPartForm = FormObject,
                    owedPartLicenses = [LicenseNameMIT],
                    owedPartChosenFrom = Nothing,
                    owedPartSource = Just (StorePath "/src/ours"),
                    owedPartSources = [StoreSource (StorePath "/src/ours") Nothing Nothing],
                    owedPartOwedTo = Map.empty,
                    owedPartChanges = [],
                    owedPartVendored = [OwedVendored "a" [LicenseNameAGPL3Only] [] (Map.singleton "customers" [ObligationShown ShownNotice, ObligationOfProgram (OfProgramCombinedUnder LicenseNameAGPL3Only), ObligationOfProgram OfProgramRuntimeNotices, ObligationAttested AttestedNoFurtherRestrictions, ObligationAttested AttestedNoConflictingObligations])],
                    owedPartLaterVersions = [],
                    owedPartOverridden =
                      [ Overridden OverriddenWhatVendored (Just "It holds a."),
                        Overridden OverriddenWhatObligationsSource (Just "The source is offered in writing.")
                      ]
                  }
              ]
          )

    it "takes no one to use an extra part, or the code of others a part holds, over a network where an override says they never interact with it" $ do
      let neverInteract = Just (ObligationsOverride Nothing Nothing (Just Waived) "Nothing that users use over a network runs it.")
      -- What the AGPL asks of a copy of what it covers that is only shipped,
      -- without the source it asks for those who use it over a network.
      let agplShipped = ObligationShown ShownNotice : ObligationSourced SourcedSource : gplDeclared
      let manifest =
            emptyManifest
              { manifestAudiences = Map.fromList [("customers", recipients), ("users", recipients {audienceDelivery = DeliveryService})],
                manifestPolicy = declaring gplDeclared,
                manifestPackages = [cLibrary "holder"],
                manifestParts =
                  Map.fromList
                    [ ( "holder",
                        emptyPartOverride
                          { partOverrideVendored = Just (VendoredDeclaration [VendoredCode "a" [LicenseNameAGPL3Only] Nothing] "Its lib holds a."),
                            partOverrideObligations = neverInteract
                          }
                      ),
                      ("web", emptyPartOverride {partOverrideObligations = neverInteract})
                    ],
                manifestExtraParts = [ExtraPart "web" "1" [LicenseNameAGPL3Only] SectionShipped]
              }
      let inputs = noInputs {oweInputsClosure = [StorePath "/nix/store/h-holder-1"]}
      runWithEveryPackageStaticAndHaskellOnly manifest inputs
        `shouldBe` Right
          ( Obligations
              [ (owed "holder" "1" SectionShipped [LicenseNameMIT] [ObligationShown ShownNotice])
                  { owedPartKind = PartKindOther,
                    owedPartOwedTo = Map.singleton "customers" [ObligationShown ShownNotice],
                    owedPartVendored = [OwedVendored "a" [LicenseNameAGPL3Only] [] (Map.singleton "customers" agplShipped)],
                    owedPartLaterVersions = [],
                    owedPartOverridden =
                      [ Overridden OverriddenWhatVendored (Just "Its lib holds a."),
                        Overridden OverriddenWhatObligationsNetworkSource (Just "Nothing that users use over a network runs it.")
                      ]
                  },
                OwedPart
                  { owedPartName = "web",
                    owedPartKind = PartKindOther,
                    owedPartActs = ["act"],
                    owedPartVersion = "1",
                    owedPartUse = SectionShipped,
                    owedPartForm = FormBoth,
                    owedPartLicenses = [LicenseNameAGPL3Only],
                    owedPartChosenFrom = Nothing,
                    owedPartSource = Nothing,
                    owedPartSources = [],
                    owedPartOwedTo = Map.singleton "customers" agplShipped,
                    owedPartChanges = [],
                    owedPartVendored = [],
                    owedPartLaterVersions = [],
                    owedPartOverridden = [Overridden OverriddenWhatObligationsNetworkSource (Just "Nothing that users use over a network runs it.")]
                  }
              ]
          )
      -- Only what the AGPL asks of the copies they are given, and nothing it
      -- asks of use over a network, is owed them.
      let agplRefused =
            [ ("§1 and §6", ObligationAttested AttestedBuildScripts, SettingClaim ClaimPublishesBuildScripts),
              ("§10", ObligationAttested AttestedNoFurtherRestrictions, SettingClaim ClaimImposesFurtherRestrictions),
              ("§11 and §12", ObligationAttested AttestedNoConflictingObligations, SettingClaim ClaimIsBoundByConflictingObligations)
            ]
      let undeclared :: PartName -> Maybe Text -> [OweProblem]
          undeclared name code =
            [ OweProblemUnmet name code "customers" (Activation LicenseNameAGPL3Only citation obligation) (UnmetStatedOtherwise StatedAtPolicy setting)
            | (citation, obligation, setting) <- agplRefused
            ]
      runWithEveryPackageStaticAndHaskellOnly manifest {manifestPolicy = refusing [obligation | (_, obligation, _) <- agplRefused]} inputs
        `shouldBe` Left (undeclared "holder" (Just "a") ++ undeclared "web" Nothing)
      -- Compiled into what is ours, it owes them what the AGPL asks of what it
      -- is part of besides, but still nothing it asks of use over a network.
      let compiledIn :: PartName -> Maybe Text -> [OweProblem]
          compiledIn name code =
            undeclared name code
              ++ [ OweProblemUnmet name code "customers" (Activation LicenseNameAGPL3Only "§5(c)" (ObligationOfProgram (OfProgramCombinedUnder LicenseNameAGPL3Only))) (UnmetOurWorkIncompatible IncompatibilityProprietary),
                   OweProblemUnmet name code "customers" (Activation LicenseNameAGPL3Only "§5(d)" (ObligationOfProgram OfProgramRuntimeNotices)) (UnmetStatedOtherwise StatedAtPolicy SettingShowsRuntimeNotices)
                 ]
      runWithEveryPackageStaticAndHaskellOnly
        manifest
          { manifestPolicy = refusing (ObligationOfProgram OfProgramRuntimeNotices : [obligation | (_, obligation, _) <- agplRefused]),
            manifestPackages = [(static "holder") {packageKind = PackageKindNix}],
            manifestExtraParts = [ExtraPart "web" "1" [LicenseNameAGPL3Only] SectionEmbedded]
          }
        noInputs
        `shouldBe` Left (compiledIn "holder" (Just "a") ++ compiledIn "web" Nothing)

    it "takes the form the user's override of a part says, and what of it the packages of its name and version hold, and says nothing of a form licensure knows that is the one it finds" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPackages =
              [ static "sources",
                static "known",
                package "dup" "1" [ExpressionLeaf LicenseNameMIT],
                (package "dup" "1" [ExpressionLeaf LicenseNameMIT])
                  { packageKey = "/drv/dup-scripts",
                    packageOutputs = [Output "out" (StorePath "/nix/store/h-dup-scripts")]
                  }
              ],
            manifestParts = Map.singleton "sources" emptyPartOverride {partOverrideForm = Just (FormOverride FormSource "Its headers are all it compiles in.")},
            manifestKnown = Map.singleton "known" emptyPartOverride {partOverrideForm = Just (FormOverride FormObject "It is a library.")}
          }
        noInputs
          { oweInputsClosure = [StorePath "/nix/store/h-dup-1", StorePath "/nix/store/h-dup-scripts"],
            oweInputsScripts = Set.fromList [StorePath "/nix/store/h-dup-scripts"]
          }
        `shouldBe` Right
          ( Obligations
              [ (owed "known" "1" SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice]) {owedPartOverridden = [Overridden OverriddenWhatForm (Just "It is a library.")]},
                (owed "sources" "1" SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice])
                  { owedPartForm = FormSource,
                    owedPartLaterVersions = [],
                    owedPartOverridden = [Overridden OverriddenWhatForm (Just "Its headers are all it compiles in.")]
                  },
                (owed "dup" "1" SectionShipped [LicenseNameMIT] [ObligationShown ShownNotice]) {owedPartForm = FormBoth}
              ]
          )

    it "takes the form of an extra part the user's override says, and reports one that is the form licensure takes, but not one licensure knows" $ do
      let manifest =
            emptyManifest
              { manifestPolicy = declaring [ObligationAttested AttestedNoFurtherRestrictions, ObligationAttested AttestedNoConflictingObligations],
                manifestParts = Map.singleton "fonts" emptyPartOverride {partOverrideForm = Just (FormOverride FormSource "They are font sources.")},
                manifestKnown = Map.singleton "known" emptyPartOverride {partOverrideForm = Just (FormOverride FormBoth "It is a bundle.")},
                manifestExtraParts =
                  [ ExtraPart "fonts" "1" [LicenseNameGPL3Only] SectionShipped,
                    ExtraPart "known" "1" [LicenseNameMIT] SectionShipped
                  ]
              }
      runWithEveryPackageStaticAndHaskellOnly manifest noInputs
        `shouldBe` Right
          ( Obligations
              [ OwedPart
                  { owedPartName = "fonts",
                    owedPartKind = PartKindOther,
                    owedPartActs = ["act"],
                    owedPartVersion = "1",
                    owedPartUse = SectionShipped,
                    owedPartForm = FormSource,
                    owedPartLicenses = [LicenseNameGPL3Only],
                    owedPartChosenFrom = Nothing,
                    owedPartSource = Nothing,
                    owedPartSources = [],
                    owedPartOwedTo = Map.singleton "recipients" [ObligationShown ShownNotice, ObligationAttested AttestedNoFurtherRestrictions, ObligationAttested AttestedNoConflictingObligations],
                    owedPartChanges = [],
                    owedPartVendored = [],
                    owedPartLaterVersions = [],
                    owedPartOverridden = []
                  },
                OwedPart
                  { owedPartName = "known",
                    owedPartKind = PartKindOther,
                    owedPartActs = ["act"],
                    owedPartVersion = "1",
                    owedPartUse = SectionShipped,
                    owedPartForm = FormBoth,
                    owedPartLicenses = [LicenseNameMIT],
                    owedPartChosenFrom = Nothing,
                    owedPartSource = Nothing,
                    owedPartSources = [],
                    owedPartOwedTo = Map.singleton "recipients" [ObligationShown ShownNotice],
                    owedPartChanges = [],
                    owedPartVendored = [],
                    owedPartLaterVersions = [],
                    owedPartOverridden = []
                  }
              ]
          )
      runWithEveryPackageStaticAndHaskellOnly
        manifest
          { manifestParts =
              Map.fromList
                [ ("same", emptyPartOverride {partOverrideForm = Just (FormOverride FormBoth "It is a bundle.")}),
                  ("lib", emptyPartOverride {partOverrideForm = Just (FormOverride FormObject "It is a library.")})
                ],
            manifestExtraParts =
              [ ExtraPart "same" "1" [LicenseNameMIT] SectionShipped,
                ExtraPart "lib" "1" [LicenseNameMIT] SectionStatic,
                ExtraPart "gpl" "1" [LicenseNameGPL3Only] SectionShipped
              ]
          }
        noInputs
        `shouldBe` Left
          [ OweProblemFormUnneeded "same" FormBoth,
            OweProblemFormUnneeded "lib" FormObject
          ]

    it "holds the code of others a part holds, in the form its override says, and an extra part, to what is ours being offered under its licenses" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestAudiences = Map.singleton "recipients" recipients {audienceOwnSource = OwnSourceReceived},
            manifestPolicy = stating [(setting, StatedMet) | obligation <- gplCombinedDeclared, Just setting <- [settingOf obligation]],
            manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
            manifestPackages =
              [ (package "app" "1" [ExpressionLeaf LicenseNameMIT])
                  { packageOurs = OwnershipOurs,
                    packageDistributed = DistributionGiven
                  },
                (static "holder") {packageKind = PackageKindNix}
              ],
            manifestParts =
              Map.singleton
                "holder"
                emptyPartOverride
                  { partOverrideVendored = Just (VendoredDeclaration [VendoredCode "g" [LicenseNameGPL3Only] Nothing] "Its lib holds g."),
                    partOverrideForm = Just (FormOverride FormSource "It compiles g in from its headers.")
                  },
            manifestExtraParts = [ExtraPart "e" "1" [LicenseNameGPL3Only] SectionStatic]
          }
        noInputs {oweInputsClosure = [StorePath "/nix/store/h-app-1"]}
        `shouldBe` Right
          ( Obligations
              [ OwedPart
                  { owedPartName = "e",
                    owedPartKind = PartKindOther,
                    owedPartActs = ["act"],
                    owedPartVersion = "1",
                    owedPartUse = SectionStatic,
                    owedPartForm = FormObject,
                    owedPartLicenses = [LicenseNameGPL3Only],
                    owedPartChosenFrom = Nothing,
                    owedPartSource = Nothing,
                    owedPartSources = [],
                    owedPartOwedTo = Map.singleton "recipients" [ObligationShown ShownNotice, ObligationSourced SourcedSource, ObligationOfProgram (OfProgramCombinedUnder LicenseNameGPL3Only), ObligationOfProgram OfProgramRuntimeNotices, ObligationAttested AttestedNoFurtherRestrictions, ObligationAttested AttestedNoConflictingObligations, ObligationAttested AttestedBuildScripts],
                    owedPartChanges = [],
                    owedPartVendored = [],
                    owedPartLaterVersions = [],
                    owedPartOverridden = []
                  },
                (owed "holder" "1" SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice])
                  { owedPartKind = PartKindOther,
                    owedPartForm = FormSource,
                    owedPartVendored = [OwedVendored "g" [LicenseNameGPL3Only] [] (Map.singleton "recipients" [ObligationShown ShownNotice, ObligationOfProgram (OfProgramCombinedUnder LicenseNameGPL3Only), ObligationOfProgram OfProgramRuntimeNotices, ObligationAttested AttestedNoFurtherRestrictions, ObligationAttested AttestedNoConflictingObligations])],
                    owedPartLaterVersions = [],
                    owedPartOverridden =
                      [ Overridden OverriddenWhatVendored (Just "Its lib holds g."),
                        Overridden OverriddenWhatForm (Just "It compiles g in from its headers.")
                      ]
                  }
              ]
          )

    it "reports that what gives our object files changes nothing where every audience receives our source" $
      fromLeft
        []
        ( runWithEveryPackageStaticAndHaskellOnly
            emptyManifest
              { manifestAudiences = Map.singleton "recipients" recipients {audienceOwnSource = OwnSourceReceived},
                manifestPolicy = stating [(SettingClaim ClaimGivesObjectFiles, StatedMet)],
                manifestCopyrightHeld = Map.singleton "app" "Its author wrote all of it.",
                manifestPackages =
                  [ (package "app" "1" [ExpressionLeaf LicenseNameMIT])
                      { packageOurs = OwnershipOurs,
                        packageDistributed = DistributionGiven
                      },
                    (static "lgpl") {packageLicenses = [ExpressionLeaf LicenseNameLGPL21Only]}
                  ]
              }
            noInputs {oweInputsClosure = [StorePath "/nix/store/h-app-1"]}
        )
        `shouldBe` [OweProblemSettingUnneeded (SettingClaim ClaimGivesObjectFiles)]

    it "asks whether an extra part compiled in under GCC's runtime library exception was compiled eligibly, as nothing says what compiled it, but for what its entry states" $ do
      let eligible = Activation (LicenseNameWith LicenseNameGPL3OrLater ExceptionNameGCC31) "§1" (ObligationAttested AttestedEligibleCompilation)
      [ fromLeft
          []
          ( runWithEveryPackageStaticAndHaskellOnly
              emptyManifest
                { manifestExtraParts = [ExtraPart "vendor-rt" "1" [LicenseNameWith LicenseNameGPL3OrLater ExceptionNameGCC31] SectionStatic],
                  manifestParts = Map.fromList [("vendor-rt", emptyPartOverride {partOverrideCompiled = Just stated}) | Just stated <- [claim]]
                }
              noInputs
          )
        | claim <- [Nothing, Just StatedMet, Just StatedUnmet]
        ]
        `shouldBe` [ [OweProblemUnmet "vendor-rt" Nothing "recipients" eligible (UnmetCompilationUnseen (UnseenExtraPart "vendor-rt" :| []))],
                     [],
                     [OweProblemUnmet "vendor-rt" Nothing "recipients" eligible (UnmetStatedOtherwise (StatedAtParts ("vendor-rt" :| [])) (SettingClaim ClaimIsCompiledByGplCompatibleSoftware))]
                   ]

    it "takes what is ours to be compiled eligibly where it is built from source by GPL-compatible compilers and free tools, and else asks, naming why, and takes what an entry or the policy states over that, reporting a statement that it is met that changes nothing" $ do
      let manifest :: [Compiler] -> [Compiler] -> BuiltFrom -> DefinedBy -> [(Setting, Stated)] -> Maybe Stated -> Manifest
          manifest compilers tools builtFrom definedBy stated claim =
            emptyManifest
              { manifestPolicy = stating stated,
                manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
                manifestPackages =
                  [ (cLibrary "app")
                      { packageOurs = OwnershipOurs,
                        packageDistributed = DistributionGiven,
                        packageCompilers = compilers,
                        packageTools = tools,
                        packageBuiltFrom = builtFrom,
                        packageDefinedBy = definedBy
                      }
                  ],
                manifestParts =
                  Map.singleton
                    "app"
                    emptyPartOverride
                      { partOverrideVendored = Just (VendoredDeclaration [VendoredCode "gccrt" [LicenseNameWith LicenseNameGPL3OrLater ExceptionNameGCC31] Nothing] "It holds it."),
                        partOverrideCompiled = claim
                      }
              }
      let gcc = CompilerLicensed "gcc" (ExpressionLeaf LicenseNameGPL3OrLater :| [])
      let icc = CompilerLicensed "icc" (ExpressionLeaf (LicenseNameOther "unfree") :| [])
      let perl = CompilerLicensed "perl" (ExpressionLeaf LicenseNameArtistic1 :| [])
      let hook = CompilerUnlicensed "hook"
      let policyStates = [(SettingClaim ClaimIsCompiledByGplCompatibleSoftware, StatedMet)]
      let policyDenies = [(SettingClaim ClaimIsCompiledByGplCompatibleSoftware, StatedUnmet)]
      let unmet = OweProblemUnmet "app" (Just "gccrt") "recipients" (Activation (LicenseNameWith LicenseNameGPL3OrLater ExceptionNameGCC31) "§1" (ObligationAttested AttestedEligibleCompilation))
      let setting = SettingClaim ClaimIsCompiledByGplCompatibleSoftware
      [ fromLeft [] (runWithEveryPackageStaticAndHaskellOnly (manifest compilers tools builtFrom definedBy stated claim) noInputs {oweInputsClosure = [StorePath "/nix/store/h-app-1"]})
        | (compilers, tools, builtFrom, definedBy, stated, claim) <-
            [ ([gcc], [perl], BuiltFromSource, DefinedByElsewhere, [], Nothing),
              ([gcc], [], BuiltFromUnstated, DefinedByNixpkgs, [], Nothing),
              ([gcc, icc], [hook], BuiltFromUnstated, DefinedByElsewhere, [], Nothing),
              ([], [], BuiltFromBinary, DefinedByNixpkgs, [], Nothing),
              ([gcc, icc], [], BuiltFromSource, DefinedByNixpkgs, policyStates, Nothing),
              ([gcc, icc], [], BuiltFromSource, DefinedByNixpkgs, policyDenies, Just StatedMet),
              ([gcc, icc], [], BuiltFromSource, DefinedByNixpkgs, [], Just StatedMet),
              ([gcc], [], BuiltFromSource, DefinedByNixpkgs, policyStates, Nothing),
              ([gcc], [], BuiltFromSource, DefinedByNixpkgs, [], Just StatedMet),
              ([gcc], [], BuiltFromSource, DefinedByNixpkgs, policyDenies, Nothing),
              ([gcc], [], BuiltFromSource, DefinedByNixpkgs, [], Just StatedUnmet)
            ]
        ]
        `shouldBe` [ [],
                     [],
                     [unmet (UnmetCompilationUnseen (UnseenSourceUnstated "app" :| [UnseenCompiler "app" icc, UnseenTool "app" hook]))],
                     [unmet (UnmetCompilationUnseen (UnseenBinary "app" :| [UnseenNoCompiler "app"]))],
                     [],
                     [unmet (UnmetStatedOtherwise StatedAtPolicy setting)],
                     [],
                     [OweProblemSettingUnneeded setting],
                     [OweProblemClaimUnneeded "app" PartClaimIsCompiledByGplCompatibleSoftware],
                     [unmet (UnmetStatedOtherwise StatedAtPolicy setting)],
                     [unmet (UnmetStatedOtherwise (StatedAtParts ("app" :| [])) setting)]
                   ]

    it "takes the changes made to a part whose derivation is nixpkgs' own to be under its license, and else asks, and takes what its entry, or else the policy, states over that, reporting a statement that it is met that changes nothing" $ do
      let manifest :: [(PartName, DefinedBy, Maybe Stated)] -> [(Setting, Stated)] -> Manifest
          manifest tools stated =
            emptyManifest
              { manifestPolicy = stating stated,
                manifestPackages =
                  [ (package (unPartName name) "1" [ExpressionLeaf LicenseNameGPL3Only])
                      { packageChanges = [StorePath (Text.concat ["/changes/", unPartName name])],
                        packageDefinedBy = definedBy
                      }
                  | (name, definedBy, _) <- tools
                  ],
                manifestParts = Map.fromList [(name, emptyPartOverride {partOverrideChanges = Just claim}) | (name, _, Just claim) <- tools]
              }
      let inputs :: [(PartName, DefinedBy, Maybe Stated)] -> OweInputs
          inputs tools =
            noInputs
              { oweInputsClosure = [StorePath (Text.concat ["/nix/store/h-", unPartName name, "-1"]) | (name, _, _) <- tools],
                oweInputsChanged = Map.fromList [(StorePath (Text.concat ["/changes/", unPartName name]), ["tool.c"]) | (name, _, _) <- tools]
              }
      let setting = SettingClaim ClaimOffersChangesUnderPartLicenses
      let unmet :: PartName -> Unmet -> OweProblem
          unmet name = OweProblemUnmet name Nothing "recipients" (Activation LicenseNameGPL3Only "§5(c)" (ObligationAttested AttestedChangesLicensed))
      [ fromLeft [] (runWithEveryPackageStaticAndHaskellOnly (manifest tools stated) (inputs tools))
        | (tools, stated) <-
            [ ([("tool", DefinedByNixpkgs, Nothing)], []),
              ([("tool", DefinedByElsewhere, Nothing)], []),
              ([("tool", DefinedByElsewhere, Just StatedMet), ("other", DefinedByElsewhere, Nothing)], []),
              ([("tool", DefinedByElsewhere, Nothing)], [(setting, StatedMet)]),
              ([("tool", DefinedByElsewhere, Just StatedMet)], [(setting, StatedUnmet)]),
              ([("tool", DefinedByNixpkgs, Just StatedMet)], []),
              ([("tool", DefinedByNixpkgs, Nothing)], [(setting, StatedMet)]),
              ([("tool", DefinedByNixpkgs, Nothing)], [(setting, StatedUnmet)]),
              ([("tool", DefinedByNixpkgs, Just StatedUnmet)], [])
            ]
        ]
        `shouldBe` [ [],
                     [unmet "tool" (UnmetChangesUnseen ChangesByUnseen)],
                     [unmet "other" (UnmetChangesUnseen ChangesByUnseen)],
                     [],
                     [],
                     [OweProblemClaimUnneeded "tool" PartClaimOffersChangesUnderPartLicenses],
                     [OweProblemSettingUnneeded setting],
                     [unmet "tool" (UnmetStatedOtherwise StatedAtPolicy setting)],
                     [unmet "tool" (UnmetStatedOtherwise (StatedAtParts ("tool" :| [])) setting)]
                   ]

    it "reports a statement of an entry of the user's own that a part was compiled eligibly where nothing owes that, but not one licensure knows, nor one of a part refused for something else" $ do
      let icc = CompilerLicensed "icc" (ExpressionLeaf (LicenseNameOther "unfree") :| [])
      let manifest :: Maybe Stated -> Maybe Stated -> [VendoredCode] -> [(Setting, Stated)] -> Manifest
          manifest own known vendored stated =
            emptyManifest
              { manifestPolicy = stating stated,
                manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
                manifestPackages =
                  [ (cLibrary "app")
                      { packageOurs = OwnershipOurs,
                        packageDistributed = DistributionGiven,
                        packageCompilers = [icc]
                      }
                  ],
                manifestParts =
                  Map.singleton
                    "app"
                    emptyPartOverride
                      { partOverrideVendored = Just (VendoredDeclaration vendored "It holds it."),
                        partOverrideCompiled = own
                      },
                manifestKnown = Map.fromList [("app", emptyPartOverride {partOverrideCompiled = Just claim}) | Just claim <- [known]]
              }
      let gccrt = VendoredCode "gccrt" [LicenseNameWith LicenseNameGPL3OrLater ExceptionNameGCC31] Nothing
      let gpl = VendoredCode "gpl" [LicenseNameGPL3Only] Nothing
      [ fromLeft [] (runWithEveryPackageStaticAndHaskellOnly (manifest own known vendored stated) noInputs {oweInputsClosure = [StorePath "/nix/store/h-app-1"]})
        | (own, known, vendored, stated) <-
            [ (Just StatedMet, Nothing, [], []),
              (Nothing, Just StatedMet, [], []),
              (Just StatedMet, Nothing, [gccrt, gpl], [(SettingClaim ClaimImposesFurtherRestrictions, StatedUnmet)])
            ]
        ]
        `shouldBe` [ [OweProblemClaimUnneeded "app" PartClaimIsCompiledByGplCompatibleSoftware],
                     [],
                     [ OweProblemUnmet "app" (Just "gpl") "recipients" (Activation LicenseNameGPL3Only "§10" (ObligationAttested AttestedNoFurtherRestrictions)) (UnmetStatedOtherwise StatedAtPolicy (SettingClaim ClaimImposesFurtherRestrictions)),
                       OweProblemUnmet "app" (Just "gpl") "recipients" (Activation LicenseNameGPL3Only "§5(c)" (ObligationOfProgram (OfProgramCombinedUnder LicenseNameGPL3Only))) UnmetWithoutOwnSource
                     ]
                   ]

    it "reports a statement of an entry that the changes made to a part are under its license where nothing that part owes asks that, but not one of a part refused for something else" $ do
      let manifest :: [(PartName, LicenseName)] -> [(Setting, Stated)] -> Manifest
          manifest tools stated =
            emptyManifest
              { manifestPolicy = stating stated,
                manifestPackages =
                  [ (package (unPartName name) "1" [ExpressionLeaf license])
                      { packageChanges = [StorePath (Text.concat ["/changes/", unPartName name])],
                        packageDefinedBy = DefinedByElsewhere
                      }
                  | (name, license) <- tools
                  ],
                manifestParts = Map.fromList [(name, emptyPartOverride {partOverrideChanges = Just StatedMet}) | (name, _) <- tools]
              }
      let inputs :: [(PartName, LicenseName)] -> OweInputs
          inputs tools =
            noInputs
              { oweInputsClosure = [StorePath (Text.concat ["/nix/store/h-", unPartName name, "-1"]) | (name, _) <- tools],
                oweInputsChanged = Map.fromList [(StorePath (Text.concat ["/changes/", unPartName name]), ["tool.c"]) | (name, _) <- tools]
              }
      [ fromLeft [] (runWithEveryPackageStaticAndHaskellOnly (manifest tools stated) (inputs tools))
        | (tools, stated) <-
            [ ([("tool", LicenseNameMIT), ("other", LicenseNameGPL3Only)], []),
              ([("tool", LicenseNameGPL3Only)], [(SettingClaim ClaimImposesFurtherRestrictions, StatedUnmet)])
            ]
        ]
        `shouldBe` [ [OweProblemClaimUnneeded "tool" PartClaimOffersChangesUnderPartLicenses],
                     [OweProblemUnmet "tool" Nothing "recipients" (Activation LicenseNameGPL3Only "§10" (ObligationAttested AttestedNoFurtherRestrictions)) (UnmetStatedOtherwise StatedAtPolicy (SettingClaim ClaimImposesFurtherRestrictions))]
                   ]

    it "takes the changes made to the code of others in what is ours to be under its license where what is ours is nixpkgs' own, and else asks, but for what its entry states" $ do
      let manifest :: DefinedBy -> Maybe Stated -> Manifest
          manifest definedBy claim =
            emptyManifest
              { manifestAudiences = Map.singleton "recipients" recipients {audienceOwnSource = OwnSourceReceived},
                manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
                manifestPackages =
                  [ (cLibrary "app")
                      { packageOurs = OwnershipOurs,
                        packageDistributed = DistributionGiven,
                        packageChanges = [StorePath "/changes/app"],
                        packageDefinedBy = definedBy
                      }
                  ],
                manifestParts =
                  Map.singleton
                    "app"
                    emptyPartOverride
                      { partOverrideVendored = Just (VendoredDeclaration [VendoredCode "gpl" [LicenseNameGPL3Only] Nothing] "It holds it."),
                        partOverrideChanges = claim
                      }
              }
      let inputs =
            noInputs
              { oweInputsClosure = [StorePath "/nix/store/h-app-1"],
                oweInputsChanged = Map.singleton (StorePath "/changes/app") ["app.c"]
              }
      [ fromLeft [] (runWithEveryPackageStaticAndHaskellOnly (manifest definedBy claim) inputs)
        | (definedBy, claim) <- [(DefinedByNixpkgs, Nothing), (DefinedByElsewhere, Nothing), (DefinedByElsewhere, Just StatedMet)]
        ]
        `shouldBe` [ [],
                     [OweProblemUnmet "app" (Just "gpl") "recipients" (Activation LicenseNameGPL3Only "§5(c)" (ObligationAttested AttestedChangesLicensed)) (UnmetChangesUnseen ChangesByUnseen)],
                     []
                   ]

    it "asks what compiled only the object code an act hands on: that of what it hands on, of the extra parts compiled in or loaded, and of our files" $ do
      let icc = CompilerLicensed "icc" (ExpressionLeaf (LicenseNameOther "unfree") :| [])
      let act :: HandsOn -> [ExtraPart] -> [StorePath] -> [StorePath] -> Either [OweProblem] Obligations
          act handsOn extras ourPaths objects =
            obligationsOf
              [ ActView
                  { actViewName = "act",
                    actViewHandsOn = handsOn,
                    actViewManifest =
                      emptyManifest
                        { manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
                          manifestPackages =
                            [ (cLibrary "app")
                                { packageOurs = OwnershipOurs,
                                  packageDistributed = DistributionGiven
                                },
                              (cLibrary "other") {packageCompilers = [icc]}
                            ],
                          manifestParts =
                            Map.fromList
                              [ ("app", emptyPartOverride {partOverrideVendored = Just (VendoredDeclaration [VendoredCode "gccrt" [LicenseNameWith LicenseNameGPL3OrLater ExceptionNameGCC31] Nothing] "It holds it.")}),
                                ("other", declaredNone)
                              ],
                          manifestExtraParts = extras,
                          manifestOurPaths = ourPaths
                        },
                    actViewParts = Map.empty,
                    actViewInputs =
                      noInputs
                        { oweInputsClosure = [StorePath "/nix/store/h-app-1", StorePath "/nix/store/h-other-1"] ++ ourPaths,
                          oweInputsObject = Set.fromList objects
                        }
                  }
              ]
      let app = StorePath "/nix/store/h-app-1"
      let other = StorePath "/nix/store/h-other-1"
      let ours = StorePath "/nix/store/h-ours"
      let unseen :: Unseen -> OweProblem
          unseen reason = OweProblemUnmet "app" (Just "gccrt") "recipients" (Activation (LicenseNameWith LicenseNameGPL3OrLater ExceptionNameGCC31) "§1" (ObligationAttested AttestedEligibleCompilation)) (UnmetCompilationUnseen (reason :| []))
      [ fromLeft [] (act handsOn extras ourPaths objects)
        | (handsOn, extras, ourPaths, objects) <-
            [ (HandsOnClosure, [], [], [app, other]),
              (HandsOnClosure, [], [], [app]),
              (HandsOnGiven, [], [], [app, other]),
              (HandsOnClosure, [ExtraPart "shipped" "1" [LicenseNameMIT] SectionShipped], [], [app]),
              (HandsOnClosure, [ExtraPart "loaded" "1" [LicenseNameMIT] SectionDynamic], [], [app]),
              (HandsOnClosure, [], [ours], [app, ours]),
              (HandsOnClosure, [], [ours], [app])
            ]
        ]
        `shouldBe` [ [unseen (UnseenCompiler "other" icc)],
                     [],
                     [OweProblemStaleVendored "other"],
                     [],
                     [unseen (UnseenExtraPart "loaded")],
                     [unseen (UnseenOurPath ours)],
                     []
                   ]

    it "asks of the changes made to a part where licensure cannot tell them of every version of it, as one entry of a licenses page lists every version, but for what the entries of every version state" $ do
      let manifest :: LicenseName -> [(Version, DefinedBy, Maybe Stated)] -> Manifest
          manifest license versions =
            emptyManifest
              { manifestPackages =
                  [ (package "tool" (unVersion version) [ExpressionLeaf license])
                      { packageChanges = [StorePath (Text.concat ["/changes/tool-", unVersion version])],
                        packageDefinedBy = definedBy
                      }
                  | (version, definedBy, _) <- versions
                  ],
                manifestParts =
                  Map.fromList
                    [ ( "tool",
                        emptyPartOverride
                          { partOverrideVersions = Just [version],
                            partOverrideChanges = Just claim
                          }
                      )
                    | (version, _, Just claim) <- versions
                    ]
              }
      let inputs :: [(Version, DefinedBy, Maybe Stated)] -> OweInputs
          inputs versions =
            noInputs
              { oweInputsClosure = [StorePath (Text.concat ["/nix/store/h-tool-", unVersion version]) | (version, _, _) <- versions],
                oweInputsChanged = Map.fromList [(StorePath (Text.concat ["/changes/tool-", unVersion version]), ["tool.c"]) | (version, _, _) <- versions]
              }
      let unseen = OweProblemUnmet "tool" Nothing "recipients" (Activation LicenseNameGPL3Only "§5(c)" (ObligationAttested AttestedChangesLicensed)) (UnmetChangesUnseen ChangesByUnseen)
      [ fromLeft [] (runWithEveryPackageStaticAndHaskellOnly (manifest license versions) (inputs versions))
        | (license, versions) <-
            [ (LicenseNameGPL3Only, [("1", DefinedByNixpkgs, Nothing), ("2", DefinedByElsewhere, Nothing)]),
              (LicenseNameGPL3Only, [("1", DefinedByElsewhere, Nothing), ("2", DefinedByNixpkgs, Nothing)]),
              (LicenseNameGPL3Only, [("1", DefinedByNixpkgs, Nothing), ("2", DefinedByNixpkgs, Nothing)]),
              (LicenseNameGPL3Only, [("1", DefinedByElsewhere, Just StatedMet), ("2", DefinedByElsewhere, Nothing)]),
              (LicenseNameGPL3Only, [("1", DefinedByElsewhere, Just StatedMet)]),
              (LicenseNameMIT, [("1", DefinedByElsewhere, Just StatedMet), ("2", DefinedByElsewhere, Nothing)]),
              (LicenseNameMIT, [("1", DefinedByElsewhere, Nothing), ("2", DefinedByElsewhere, Just StatedMet)])
            ]
        ]
        `shouldBe` [ [unseen],
                     [unseen],
                     [],
                     [unseen],
                     [],
                     [OweProblemClaimUnneeded "tool" PartClaimOffersChangesUnderPartLicenses],
                     [OweProblemClaimUnneeded "tool" PartClaimOffersChangesUnderPartLicenses]
                   ]

    it "reports what the entry of an extra part states of the changes made to it as unneeded, as it takes an extra part to be unmodified" $
      fromLeft
        []
        ( runWithEveryPackageStaticAndHaskellOnly
            emptyManifest
              { manifestExtraParts = [ExtraPart "e" "1" [LicenseNameGPL3Only] SectionShipped],
                manifestParts = Map.singleton "e" emptyPartOverride {partOverrideChanges = Just StatedMet}
              }
            noInputs
        )
        `shouldBe` [OweProblemClaimUnneeded "e" PartClaimOffersChangesUnderPartLicenses]

    it "takes what the policy states of the changes made to a part to be needed where some version of it needs it" $ do
      let manifest :: [(Version, DefinedBy, Maybe Stated)] -> Manifest
          manifest versions =
            emptyManifest
              { manifestPolicy = stating [(SettingClaim ClaimOffersChangesUnderPartLicenses, StatedMet)],
                manifestPackages =
                  [ (package "tool" (unVersion version) [ExpressionLeaf LicenseNameGPL3Only])
                      { packageChanges = [StorePath (Text.concat ["/changes/tool-", unVersion version])],
                        packageDefinedBy = definedBy
                      }
                  | (version, definedBy, _) <- versions
                  ],
                manifestParts =
                  Map.fromList
                    [ ( "tool",
                        emptyPartOverride
                          { partOverrideVersions = Just [version],
                            partOverrideChanges = Just claim
                          }
                      )
                    | (version, _, Just claim) <- versions
                    ]
              }
      let inputs :: [(Version, DefinedBy, Maybe Stated)] -> OweInputs
          inputs versions =
            noInputs
              { oweInputsClosure = [StorePath (Text.concat ["/nix/store/h-tool-", unVersion version]) | (version, _, _) <- versions],
                oweInputsChanged = Map.fromList [(StorePath (Text.concat ["/changes/tool-", unVersion version]), ["tool.c"]) | (version, _, _) <- versions]
              }
      [ fromLeft [] (runWithEveryPackageStaticAndHaskellOnly (manifest versions) (inputs versions))
        | versions <-
            [ [("1", DefinedByNixpkgs, Nothing), ("2", DefinedByElsewhere, Nothing)],
              [("1", DefinedByElsewhere, Nothing), ("2", DefinedByNixpkgs, Nothing)],
              [("1", DefinedByElsewhere, Just StatedMet), ("2", DefinedByElsewhere, Nothing)],
              [("1", DefinedByNixpkgs, Nothing), ("2", DefinedByNixpkgs, Nothing)]
            ]
        ]
        `shouldBe` [[], [], [], [OweProblemSettingUnneeded (SettingClaim ClaimOffersChangesUnderPartLicenses)]]

    it "takes the changes made to a part made of several packages to be nixpkgs' only where those of every package are" $ do
      let manifest :: [DefinedBy] -> Manifest
          manifest definedBys =
            emptyManifest
              { manifestPolicy = stating [(SettingClaim ClaimOffersChangesUnderPartLicenses, StatedMet)],
                manifestPackages =
                  [ (package "tool" "1" [ExpressionLeaf LicenseNameGPL3Only])
                      { packageKey = PackageKey (Text.concat ["/drv/tool-1-", Text.pack (show index)]),
                        packageOutputs = [Output "out" (StorePath (Text.concat ["/nix/store/h-tool-1-", Text.pack (show index)]))],
                        packageChanges = [StorePath "/changes/tool"],
                        packageDefinedBy = definedBy
                      }
                  | (index, definedBy) <- zip [1 :: Int ..] definedBys
                  ]
              }
      let inputs :: [DefinedBy] -> OweInputs
          inputs definedBys =
            noInputs
              { oweInputsClosure = [StorePath (Text.concat ["/nix/store/h-tool-1-", Text.pack (show index)]) | index <- [1 .. length definedBys]],
                oweInputsChanged = Map.singleton (StorePath "/changes/tool") ["tool.c"]
              }
      [ fromLeft [] (runWithEveryPackageStaticAndHaskellOnly (manifest definedBys) (inputs definedBys))
        | definedBys <- [[DefinedByNixpkgs, DefinedByElsewhere], [DefinedByElsewhere, DefinedByNixpkgs], [DefinedByNixpkgs, DefinedByNixpkgs]]
        ]
        `shouldBe` [[], [], [OweProblemSettingUnneeded (SettingClaim ClaimOffersChangesUnderPartLicenses)]]

    it "reports a statement that a part was compiled eligibly that changes nothing where an entry of the user's own states it, in parts or in the act, but not where only what licensure knows does" $
      let withApp =
            [ (package "app" "1" [ExpressionLeaf LicenseNameMIT])
                { packageOurs = OwnershipOurs,
                  packageDistributed = DistributionGiven
                },
              static "a",
              static "b",
              static "c"
            ]
       in fromLeft
            []
            ( obligationsOf
                [ ActView
                    { actViewName = "act",
                      actViewHandsOn = HandsOnClosure,
                      actViewManifest =
                        emptyManifest
                          { manifestCopyrightHeld = Map.singleton "app" "Its author wrote all of it.",
                            manifestPackages = withApp,
                            manifestParts =
                              Map.fromList
                                [ ("a", emptyPartOverride {partOverrideCompiled = Just StatedMet}),
                                  ("b", emptyPartOverride),
                                  ("c", emptyPartOverride)
                                ],
                            manifestKnown = Map.singleton "b" emptyPartOverride {partOverrideCompiled = Just StatedMet}
                          },
                      actViewParts = Map.singleton "c" emptyPartOverride {partOverrideCompiled = Just StatedMet},
                      actViewInputs = withEveryPackageStaticAndHaskellOnly emptyManifest {manifestPackages = withApp} noInputs {oweInputsClosure = [StorePath "/nix/store/h-app-1"]}
                    }
                ]
            )
            `shouldBe` [OweProblemClaimUnneeded "a" PartClaimIsCompiledByGplCompatibleSoftware, OweProblemInActParts "act" (OweProblemClaimUnneeded "c" PartClaimIsCompiledByGplCompatibleSoftware)]

    it "reports that what lets those we distribute to modify what is ours changes nothing where what is ours is under licenses that let them" $
      fromLeft
        []
        ( runWithEveryPackageStaticAndHaskellOnly
            emptyManifest
              { manifestAudiences = Map.singleton "recipients" recipients {audienceOwnSource = OwnSourceReceived},
                manifestPolicy = stating [(SettingClaim ClaimPermitsModifyingOurs, StatedMet)],
                manifestCopyrightHeld = Map.singleton "app" "Its author wrote all of it.",
                manifestPackages =
                  [ (package "app" "1" [ExpressionLeaf LicenseNameMIT])
                      { packageOurs = OwnershipOurs,
                        packageDistributed = DistributionGiven
                      },
                    (static "lgpl") {packageLicenses = [ExpressionLeaf LicenseNameLGPL21Only]}
                  ]
              }
            noInputs {oweInputsClosure = [StorePath "/nix/store/h-app-1"]}
        )
        `shouldBe` [OweProblemSettingUnneeded (SettingClaim ClaimPermitsModifyingOurs)]

    it "reports an entry's statement of the changes made to a part as unneeded where the packages of that version make no change licensure cannot tell of, or owe nothing of changes, though another version does" $ do
      let tool :: Text -> Int -> DefinedBy -> [StorePath] -> Package
          tool version index definedBy changes =
            (package "tool" version [ExpressionLeaf LicenseNameGPL3Only])
              { packageKey = PackageKey (Text.concat ["/drv/tool-", version, "-", Text.pack (show index)]),
                packageOutputs = [Output "out" (StorePath (Text.concat ["/nix/store/h-tool-", version, "-", Text.pack (show index)]))],
                packageChanges = changes,
                packageDefinedBy = definedBy
              }
      let run :: [Package] -> Maybe Version -> [(Setting, Stated)] -> [OweProblem]
          run packages version stated =
            fromLeft
              []
              ( runWithEveryPackageStaticAndHaskellOnly
                  emptyManifest
                    { manifestPolicy = stating stated,
                      manifestPackages = packages,
                      manifestParts =
                        Map.singleton
                          "tool"
                          emptyPartOverride
                            { partOverrideVersions = fmap (: []) version,
                              partOverrideChanges = Just StatedMet
                            }
                    }
                  noInputs
                    { oweInputsClosure = [outputPath output | p <- packages, output <- packageOutputs p],
                      oweInputsChanged = Map.singleton (StorePath "/changes/tool") ["tool.c"]
                    }
              )
      [ run [tool "1" 1 DefinedByNixpkgs [StorePath "/changes/tool"], tool "1" 2 DefinedByNixpkgs [StorePath "/changes/tool"]] Nothing [],
        run [tool "1" 1 DefinedByElsewhere [StorePath "/changes/tool"], tool "2" 1 DefinedByElsewhere []] (Just "2") [(SettingClaim ClaimOffersChangesUnderPartLicenses, StatedMet)]
        ]
        `shouldBe` [ [OweProblemClaimUnneeded "tool" PartClaimOffersChangesUnderPartLicenses],
                     [OweProblemClaimUnneeded "tool" PartClaimOffersChangesUnderPartLicenses]
                   ]

    it "holds the code of others in what is ours to what its licenses ask of object code compiled into it, modified where what is ours is" $ do
      let manifest =
            emptyManifest
              { manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
                manifestPackages =
                  [ (cLibrary "app")
                      { packageOurs = OwnershipOurs,
                        packageDistributed = DistributionGiven,
                        packageChanges = [StorePath "/changes/app"]
                      }
                  ],
                manifestParts = Map.singleton "app" emptyPartOverride {partOverrideVendored = Just (VendoredDeclaration [VendoredCode "apache" [LicenseNameApache2] Nothing, VendoredCode "gccrt" [LicenseNameWith LicenseNameGPL3OrLater ExceptionNameGCC31] Nothing] "It holds them.")}
              }
      let inputs =
            noInputs
              { oweInputsClosure = [StorePath "/nix/store/h-app-1"],
                oweInputsChanged = Map.singleton (StorePath "/changes/app") ["app.c"]
              }
      runWithEveryPackageStaticAndHaskellOnly manifest inputs
        `shouldBe` Right
          ( Obligations
              [ (owed "app" "1" SectionStatic [LicenseNameMIT] [])
                  { owedPartKind = PartKindOther,
                    owedPartChanges = [StorePath "/changes/app"],
                    owedPartVendored =
                      [ OwedVendored "apache" [LicenseNameApache2] [] (Map.singleton "recipients" [ObligationShown ShownNotice, ObligationShown ShownChangedFiles]),
                        OwedVendored "gccrt" [LicenseNameWith LicenseNameGPL3OrLater ExceptionNameGCC31] [] (Map.singleton "recipients" [ObligationAttested AttestedEligibleCompilation])
                      ],
                    owedPartLaterVersions = [],
                    owedPartOverridden = [Overridden OverriddenWhatVendored (Just "It holds them.")]
                  }
              ]
          )
      runWithEveryPackageStaticAndHaskellOnly manifest inputs {oweInputsChanged = Map.empty}
        `shouldBe` Right
          ( Obligations
              [ (owed "app" "1" SectionStatic [LicenseNameMIT] [])
                  { owedPartKind = PartKindOther,
                    owedPartVendored =
                      [ OwedVendored "apache" [LicenseNameApache2] [] (Map.singleton "recipients" [ObligationShown ShownNotice]),
                        OwedVendored "gccrt" [LicenseNameWith LicenseNameGPL3OrLater ExceptionNameGCC31] [] (Map.singleton "recipients" [ObligationAttested AttestedEligibleCompilation])
                      ],
                    owedPartLaterVersions = [],
                    owedPartOverridden = [Overridden OverriddenWhatVendored (Just "It holds them.")]
                  }
              ]
          )

    it "lists a part that several acts hand on once, owing what each act owes those it gives it to" $ do
      let manifest = emptyManifest {manifestPackages = [package "tool" "1" [ExpressionLeaf LicenseNameMIT]]}
      let inputs = withEveryPackageStaticAndHaskellOnly manifest noInputs {oweInputsClosure = [StorePath "/nix/store/h-tool-1"]}
      obligationsOf
        [ ActView
            { actViewName = "sold",
              actViewHandsOn = HandsOnClosure,
              actViewManifest = manifest {manifestAudiences = Map.singleton "customers" recipients},
              actViewParts = Map.empty,
              actViewInputs = inputs
            },
          ActView
            { actViewName = "given",
              actViewHandsOn = HandsOnClosure,
              actViewManifest = manifest {manifestAudiences = Map.singleton "donors" recipients {audienceCommercial = CommercialNone}},
              actViewParts = Map.empty,
              actViewInputs = inputs
            }
        ]
        `shouldBe` Right
          ( Obligations
              [ (owed "tool" "1" SectionShipped [LicenseNameMIT] [ObligationShown ShownNotice])
                  { owedPartOwedTo = Map.fromList [("customers", [ObligationShown ShownNotice]), ("donors", [ObligationShown ShownNotice])],
                    owedPartActs = ["given", "sold"]
                  }
              ]
          )

    it "names the act of a problem where there are several, and refuses a part that acts find differently, which one entry could not show" $ do
      let inputs = noInputs {oweInputsClosure = [StorePath "/nix/store/h-tool-1"]}
      let view :: Text -> [Expression LicenseName] -> ActView
          view name licenses =
            let manifest = emptyManifest {manifestPackages = [package "tool" "1" licenses]}
             in ActView
                  { actViewName = ActName name,
                    actViewHandsOn = HandsOnClosure,
                    actViewManifest = manifest,
                    actViewParts = Map.empty,
                    actViewInputs = withEveryPackageStaticAndHaskellOnly manifest inputs
                  }
      obligationsOf [view "first" [ExpressionLeaf LicenseNameMIT], view "second" []]
        `shouldBe` Left [OweProblemInAct "second" (OweProblemUnlicensed "tool")]
      obligationsOf [view "first" [ExpressionLeaf LicenseNameMIT], view "second" [ExpressionLeaf LicenseNameISC]]
        `shouldBe` Left [OweProblemActsDiffer SectionShipped "tool" "1" ("its licenses" :| [])]

    it "says a declaration can go only where no act needs it, once" $ do
      let inputs = noInputs {oweInputsClosure = [StorePath "/nix/store/h-tool-1"]}
      let view :: Text -> LicenseName -> ActView
          view name license =
            let manifest =
                  emptyManifest
                    { manifestPolicy = declaring gplDeclared,
                      manifestPackages = [package "tool" "1" [ExpressionLeaf license]]
                    }
             in ActView
                  { actViewName = ActName name,
                    actViewHandsOn = HandsOnClosure,
                    actViewManifest = manifest,
                    actViewParts = Map.empty,
                    actViewInputs = withEveryPackageStaticAndHaskellOnly manifest inputs
                  }
      obligationsOf [view "gpl" LicenseNameGPL3Only, view "mit" LicenseNameMIT]
        `shouldBe` Left [OweProblemActsDiffer SectionShipped "tool" "1" ("its licenses" :| [])]
      obligationsOf [view "first" LicenseNameMIT, view "second" LicenseNameMIT]
        `shouldBe` Left (map OweProblemSettingUnneeded [SettingClaim ClaimPublishesBuildScripts, SettingClaim ClaimImposesFurtherRestrictions, SettingClaim ClaimIsBoundByConflictingObligations])

    it "says what is said of a part can go only where no act that uses the part needs it, once" $ do
      let manifest =
            emptyManifest
              { manifestPackages = [package "tool" "1" [ExpressionLeaf LicenseNameMIT]],
                manifestParts = Map.singleton "tool" emptyPartOverride {partOverrideForm = Just (FormOverride FormObject "It is a program.")}
              }
      let view :: Text -> OweInputs -> ActView
          view name inputs =
            ActView
              { actViewName = ActName name,
                actViewHandsOn = HandsOnClosure,
                actViewManifest = manifest,
                actViewParts = Map.empty,
                actViewInputs = withEveryPackageStaticAndHaskellOnly manifest inputs
              }
      let shipping = noInputs {oweInputsClosure = [StorePath "/nix/store/h-tool-1"]}
      obligationsOf [view "shipping" shipping, view "without" noInputs]
        `shouldBe` Left [OweProblemFormUnneeded "tool" FormObject]
      obligationsOf [view "shipping" shipping, view "with-scripts" shipping {oweInputsScripts = Set.singleton (StorePath "/nix/store/h-tool-1")}]
        `shouldBe` Right
          ( Obligations
              [ (owed "tool" "1" SectionShipped [LicenseNameMIT] [ObligationShown ShownNotice])
                  { owedPartOverridden = [Overridden OverriddenWhatForm (Just "It is a program.")],
                    owedPartActs = ["shipping", "with-scripts"]
                  }
              ]
          )

    it "says an override of a part can go where no act needs it, though an act without the part finds the override about nothing" $ do
      let manifest =
            emptyManifest
              { manifestPackages = [package "tool" "1" [ExpressionLeaf LicenseNameMIT]],
                manifestParts = Map.singleton "tool" emptyPartOverride {partOverrideUse = Just (UseOverride UseShipped "It is shipped.")}
              }
      obligationsOf
        [ ActView
            { actViewName = "shipping",
              actViewHandsOn = HandsOnClosure,
              actViewManifest = manifest,
              actViewParts = Map.empty,
              actViewInputs = withEveryPackageStaticAndHaskellOnly manifest noInputs {oweInputsClosure = [StorePath "/nix/store/h-tool-1"]}
            },
          ActView
            { actViewName = "without",
              actViewHandsOn = HandsOnClosure,
              actViewManifest = manifest {manifestPackages = []},
              actViewParts = Map.empty,
              actViewInputs = noInputs
            }
        ]
        `shouldBe` Left [OweProblemUseUnneeded "tool" UseShipped]

    it "keeps an override of a part that an act with the part needs, though another finds it changes nothing" $ do
      let manifest =
            emptyManifest
              { manifestPackages = [package "tool" "1" [ExpressionLeaf LicenseNameMIT]],
                manifestParts = Map.singleton "tool" emptyPartOverride {partOverrideUse = Just (UseOverride UseShipped "It is shipped.")}
              }
      let view :: Text -> OweInputs -> ActView
          view name inputs =
            ActView
              { actViewName = ActName name,
                actViewHandsOn = HandsOnClosure,
                actViewManifest = manifest,
                actViewParts = Map.empty,
                actViewInputs = withEveryPackageStaticAndHaskellOnly manifest inputs
              }
      obligationsOf [view "shipping" noInputs {oweInputsClosure = [StorePath "/nix/store/h-tool-1"]}, view "needing" noInputs]
        `shouldBe` Right
          ( Obligations
              [ (owed "tool" "1" SectionShipped [LicenseNameMIT] [ObligationShown ShownNotice])
                  { owedPartOverridden = [Overridden OverriddenWhatUse (Just "It is shipped.")],
                    owedPartActs = ["needing", "shipping"]
                  }
              ]
          )

    it "takes what an act's own entry says of a part for that act alone, so that a part one act is only built with can be in the runtime closure of another" $ do
      let view :: Text -> Package -> Map PartName PartOverride -> OweInputs -> ActView
          view name found parts inputs =
            let manifest = emptyManifest {manifestPackages = [found]}
             in ActView
                  { actViewName = ActName name,
                    actViewHandsOn = HandsOnClosure,
                    actViewManifest = manifest,
                    actViewParts = parts,
                    actViewInputs = withEveryPackageStaticAndHaskellOnly manifest inputs
                  }
      let tool = package "tool" "1" [ExpressionLeaf LicenseNameMIT]
      obligationsOf
        [ view "release" tool {packageDirect = DirectnessDirect} (Map.singleton "tool" emptyPartOverride {partOverrideUse = Just (UseOverride UseNone "Nothing of it is shipped.")}) noInputs,
          view "machines" tool Map.empty noInputs {oweInputsClosure = [StorePath "/nix/store/h-tool-1"]}
        ]
        `shouldBe` Right (Obligations [(owed "tool" "1" SectionShipped [LicenseNameMIT] [ObligationShown ShownNotice]) {owedPartActs = ["machines"]}])

    it "says an act's own entry of a part that the act does not hold can go, naming the act, though another act holds the part" $ do
      let view :: Text -> [Package] -> Map PartName PartOverride -> OweInputs -> ActView
          view name found parts inputs =
            let manifest = emptyManifest {manifestPackages = found}
             in ActView
                  { actViewName = ActName name,
                    actViewHandsOn = HandsOnClosure,
                    actViewManifest = manifest,
                    actViewParts = parts,
                    actViewInputs = withEveryPackageStaticAndHaskellOnly manifest inputs
                  }
      obligationsOf
        [ view "release" [] (Map.singleton "tool" emptyPartOverride {partOverrideUse = Just (UseOverride UseNone "Nothing of it is shipped.")}) noInputs,
          view "machines" [package "tool" "1" [ExpressionLeaf LicenseNameMIT]] Map.empty noInputs {oweInputsClosure = [StorePath "/nix/store/h-tool-1"]}
        ]
        `shouldBe` Left [OweProblemInActParts "release" (OweProblemStale "tool")]

    it "says what an act's own entry says of a part can go where it changes nothing for the act, naming the act, though it is the only one" $ do
      let manifest = emptyManifest {manifestPackages = [package "tool" "1" [ExpressionLeaf LicenseNameMIT]]}
      obligationsOf
        [ ActView
            { actViewName = "release",
              actViewHandsOn = HandsOnClosure,
              actViewManifest = manifest,
              actViewParts = Map.singleton "tool" emptyPartOverride {partOverrideForm = Just (FormOverride FormObject "It is a program.")},
              actViewInputs = withEveryPackageStaticAndHaskellOnly manifest noInputs {oweInputsClosure = [StorePath "/nix/store/h-tool-1"]}
            }
        ]
        `shouldBe` Left [OweProblemInActParts "release" (OweProblemFormUnneeded "tool" FormObject)]

    it "takes each thing an act's own entry of a part says over what the entry in parts says of it, and the rest of that entry" $ do
      let manifest =
            emptyManifest
              { manifestPackages = [package "tool" "1" [ExpressionLeaf LicenseNameMIT]],
                manifestParts =
                  Map.singleton
                    "tool"
                    emptyPartOverride
                      { partOverrideLicenses = Just [LicenseNameISC],
                        partOverrideForm = Just (FormOverride FormObject "It is a program."),
                        partOverrideReason = Just "Its authors say so."
                      }
              }
      obligationsOf
        [ ActView
            { actViewName = "act",
              actViewHandsOn = HandsOnClosure,
              actViewManifest = manifest,
              actViewParts = Map.singleton "tool" emptyPartOverride {partOverrideForm = Just (FormOverride FormSource "Only its scripts are shipped.")},
              actViewInputs = withEveryPackageStaticAndHaskellOnly manifest noInputs {oweInputsClosure = [StorePath "/nix/store/h-tool-1"]}
            }
        ]
        `shouldBe` Right
          ( Obligations
              [ (owed "tool" "1" SectionShipped [LicenseNameISC] [ObligationShown ShownNotice])
                  { owedPartForm = FormSource,
                    owedPartOverridden = [Overridden OverriddenWhatLicenses (Just "Its authors say so."), Overridden OverriddenWhatForm (Just "Only its scripts are shipped.")]
                  }
              ]
          )

    it "refuses a part that acts list differently because the entry of one of them says otherwise, which one entry of a licenses page could not show" $ do
      let view :: Text -> Map PartName PartOverride -> ActView
          view name parts =
            let manifest = emptyManifest {manifestPackages = [package "tool" "1" [ExpressionLeaf LicenseNameMIT]]}
             in ActView
                  { actViewName = ActName name,
                    actViewHandsOn = HandsOnClosure,
                    actViewManifest = manifest,
                    actViewParts = parts,
                    actViewInputs = withEveryPackageStaticAndHaskellOnly manifest noInputs {oweInputsClosure = [StorePath "/nix/store/h-tool-1"]}
                  }
      let isc =
            emptyPartOverride
              { partOverrideLicenses = Just [LicenseNameISC],
                partOverrideReason = Just "Its authors say so."
              }
      obligationsOf [view "release" (Map.singleton "tool" isc), view "machines" Map.empty]
        `shouldBe` Left [OweProblemActsDiffer SectionShipped "tool" "1" ("its licenses" :| ["what overrides it"])]

    it "lists a part that two acts find with other sources once, with the sources and the records of the changes of both" $ do
      let manifest :: Text -> Text -> Manifest
          manifest source changes =
            emptyManifest
              { manifestPackages =
                  [ (package "tool" "1" [ExpressionLeaf LicenseNameMIT])
                      { packageSources = [StoreSource (StorePath source) Nothing Nothing],
                        packageChanges = [StorePath changes]
                      }
                  ]
              }
      let view :: Text -> Text -> Text -> ActView
          view name source changes =
            ActView
              { actViewName = ActName name,
                actViewHandsOn = HandsOnClosure,
                actViewManifest = manifest source changes,
                actViewParts = Map.empty,
                actViewInputs =
                  (withEveryPackageStaticAndHaskellOnly (manifest source changes) noInputs)
                    { oweInputsClosure = [StorePath "/nix/store/h-tool-1"],
                      oweInputsChanged = Map.singleton (StorePath changes) []
                    }
              }
      obligationsOf [view "one" "/src/one" "/changes/one", view "other" "/src/other" "/changes/other"]
        `shouldBe` Right
          ( Obligations
              [ OwedPart
                  { owedPartName = "tool",
                    owedPartKind = PartKindHaskell,
                    owedPartActs = ["one", "other"],
                    owedPartVersion = "1",
                    owedPartUse = SectionShipped,
                    owedPartForm = FormObject,
                    owedPartLicenses = [LicenseNameMIT],
                    owedPartChosenFrom = Nothing,
                    owedPartSource = Just (StorePath "/src/tool"),
                    owedPartSources = [StoreSource (StorePath "/src/one") Nothing Nothing, StoreSource (StorePath "/src/other") Nothing Nothing],
                    owedPartOwedTo = Map.singleton "recipients" [ObligationShown ShownNotice],
                    owedPartChanges = [StorePath "/changes/one", StorePath "/changes/other"],
                    owedPartVendored = [],
                    owedPartLaterVersions = [],
                    owedPartOverridden = []
                  }
              ]
          )

    it "refuses a part compiled in that acts find differently, however it is used" $ do
      let view :: Text -> LicenseName -> ActView
          view name license =
            let manifest = emptyManifest {manifestPackages = [(static "lib") {packageLicenses = [ExpressionLeaf license]}]}
             in ActView
                  { actViewName = ActName name,
                    actViewHandsOn = HandsOnClosure,
                    actViewManifest = manifest,
                    actViewParts = Map.empty,
                    actViewInputs = withEveryPackageStaticAndHaskellOnly manifest noInputs
                  }
      obligationsOf [view "first" LicenseNameMIT, view "second" LicenseNameISC]
        `shouldBe` Left [OweProblemActsDiffer SectionStatic "lib" "1" ("its licenses" :| [])]

    it "says the classification of the foreign files of what we hold the copyright of can go only where no act that uses it needs it" $ do
      let manifest =
            emptyManifest
              { manifestCopyrightHeld = Map.singleton "ours" "Its author wrote all of it.",
                manifestPackages =
                  [ (package "ours" "1" [ExpressionLeaf LicenseNameMIT])
                      { packageOurs = OwnershipOurs,
                        packageDistributed = DistributionGiven
                      }
                  ],
                manifestParts = Map.singleton "ours" emptyPartOverride {partOverrideCSources = Just (CSources ["c.c"] [] [])}
              }
      let view :: Text -> [SourcePath] -> ActView
          view name files =
            ActView
              { actViewName = ActName name,
                actViewHandsOn = HandsOnClosure,
                actViewManifest = manifest,
                actViewParts = Map.empty,
                actViewInputs =
                  noInputs
                    { oweInputsClosure = [StorePath "/nix/store/h-ours-1"],
                      oweInputsForeignSources = Map.singleton (StorePath "/src/ours") (ForeignSourceFiles files)
                    }
              }
      obligationsOf [view "without" [], view "with" ["c.c"]]
        `shouldBe` Right (Obligations [])
      obligationsOf [view "without" [], view "also-without" []]
        `shouldBe` Left [OweProblemCSourcesWithoutC "ours"]

    it "lists a part whose choice one act needs alike in an act where that choice is the one licensure takes, owing what each act owes" $ do
      let licenses = ExpressionOr (ExpressionLeaf LicenseNameGPL3Only) (ExpressionLeaf LicenseNameMIT :| [])
      let manifest =
            emptyManifest
              { manifestPackages = [package "dual" "1" [licenses]],
                manifestParts = Map.singleton "dual" emptyPartOverride {partOverrideChoice = Just (ChoiceOverride [LicenseNameMIT] "We take MIT.")}
              }
      let inputs = withEveryPackageStaticAndHaskellOnly manifest noInputs {oweInputsClosure = [StorePath "/nix/store/h-dual-1"]}
      obligationsOf
        [ ActView
            { actViewName = "sold",
              actViewHandsOn = HandsOnClosure,
              actViewManifest = manifest {manifestAudiences = Map.singleton "customers" recipients},
              actViewParts = Map.empty,
              actViewInputs = inputs
            },
          ActView
            { actViewName = "hosted",
              actViewHandsOn = HandsOnClosure,
              actViewManifest = manifest {manifestAudiences = Map.singleton "visitors" recipients {audienceDelivery = DeliveryService}},
              actViewParts = Map.empty,
              actViewInputs = inputs
            }
        ]
        `shouldBe` Right
          ( Obligations
              [ (owed "dual" "1" SectionShipped [LicenseNameMIT] [])
                  { owedPartChosenFrom = Just licenses,
                    owedPartOwedTo = Map.singleton "customers" [ObligationShown ShownNotice],
                    owedPartLaterVersions = [],
                    owedPartOverridden = [Overridden OverriddenWhatChoice (Just "We take MIT.")],
                    owedPartActs = ["hosted", "sold"]
                  }
              ]
          )

    it "lists a part whose form one act needs alike in an act where that form is the one licensure finds, owing what each act owes" $ do
      let manifest =
            emptyManifest
              { manifestPackages = [package "tool" "1" [ExpressionLeaf LicenseNameMIT]],
                manifestParts = Map.singleton "tool" emptyPartOverride {partOverrideForm = Just (FormOverride FormObject "It is a program.")}
              }
      let inputs = withEveryPackageStaticAndHaskellOnly manifest noInputs {oweInputsClosure = [StorePath "/nix/store/h-tool-1"]}
      obligationsOf
        [ ActView
            { actViewName = "shipping",
              actViewHandsOn = HandsOnClosure,
              actViewManifest = manifest {manifestAudiences = Map.singleton "customers" recipients},
              actViewParts = Map.empty,
              actViewInputs = inputs
            },
          ActView
            { actViewName = "with-scripts",
              actViewHandsOn = HandsOnClosure,
              actViewManifest = manifest {manifestAudiences = Map.singleton "donors" recipients},
              actViewParts = Map.empty,
              actViewInputs = inputs {oweInputsScripts = Set.singleton (StorePath "/nix/store/h-tool-1")}
            }
        ]
        `shouldBe` Right
          ( Obligations
              [ (owed "tool" "1" SectionShipped [LicenseNameMIT] [])
                  { owedPartOwedTo = Map.fromList [("customers", [ObligationShown ShownNotice]), ("donors", [ObligationShown ShownNotice])],
                    owedPartLaterVersions = [],
                    owedPartOverridden = [Overridden OverriddenWhatForm (Just "It is a program.")],
                    owedPartActs = ["shipping", "with-scripts"]
                  }
              ]
          )

    it "lists a part whose classification of foreign files one act needs alike in acts where some of it classifies nothing, owing what each act owes" $ do
      let manifest =
            emptyManifest
              { manifestPackages = [static "lib"],
                manifestParts = Map.singleton "lib" emptyPartOverride {partOverrideCSources = Just (CSources ["c.c", "d.c"] [] [])}
              }
      let view :: Text -> [SourcePath] -> ActView
          view name files =
            ActView
              { actViewName = ActName name,
                actViewHandsOn = HandsOnClosure,
                actViewManifest = manifest {manifestAudiences = Map.singleton (AudienceName name) recipients},
                actViewParts = Map.empty,
                actViewInputs = withEveryPackageStaticAndHaskellOnly manifest noInputs {oweInputsForeignSources = Map.singleton (StorePath "/src/lib") (ForeignSourceFiles files)}
              }
      obligationsOf [view "all" ["c.c", "d.c"], view "some" ["c.c"], view "none" []]
        `shouldBe` Right
          ( Obligations
              [ (owed "lib" "1" SectionStatic [LicenseNameMIT] [])
                  { owedPartOwedTo = Map.fromList [(name, [ObligationShown ShownNotice]) | name <- ["all", "none", "some"]],
                    owedPartLaterVersions = [],
                    owedPartOverridden = [Overridden OverriddenWhatCSources Nothing],
                    owedPartActs = ["all", "none", "some"]
                  }
              ]
          )

    it "says what the entry in parts says of a part can go where it changes nothing for one act and another act's own entry says that instead" $ do
      let manifest =
            emptyManifest
              { manifestPackages = [package "tool" "1" [ExpressionLeaf LicenseNameMIT]],
                manifestParts = Map.singleton "tool" emptyPartOverride {partOverrideForm = Just (FormOverride FormObject "As its maintainers say.")}
              }
      let inputs = withEveryPackageStaticAndHaskellOnly manifest noInputs {oweInputsClosure = [StorePath "/nix/store/h-tool-1"]}
      obligationsOf
        [ ActView
            { actViewName = "shipping",
              actViewHandsOn = HandsOnClosure,
              actViewManifest = manifest,
              actViewParts = Map.empty,
              actViewInputs = inputs
            },
          ActView
            { actViewName = "with-scripts",
              actViewHandsOn = HandsOnClosure,
              actViewManifest = manifest,
              actViewParts = Map.singleton "tool" emptyPartOverride {partOverrideForm = Just (FormOverride FormSource "As its maintainers say.")},
              actViewInputs = inputs {oweInputsScripts = Set.singleton (StorePath "/nix/store/h-tool-1")}
            }
        ]
        `shouldBe` Left [OweProblemFormUnneeded "tool" FormObject]

    it "says how the entry in parts says a part is used can go where it changes nothing for one act and another act's own entry says that instead" $ do
      let shipped = emptyPartOverride {partOverrideUse = Just (UseOverride UseShipped "It is shipped.")}
      let manifest =
            emptyManifest
              { manifestPackages = [package "tool" "1" [ExpressionLeaf LicenseNameMIT]],
                manifestParts = Map.singleton "tool" shipped
              }
      obligationsOf
        [ ActView
            { actViewName = "shipping",
              actViewHandsOn = HandsOnClosure,
              actViewManifest = manifest,
              actViewParts = Map.empty,
              actViewInputs = withEveryPackageStaticAndHaskellOnly manifest noInputs {oweInputsClosure = [StorePath "/nix/store/h-tool-1"]}
            },
          ActView
            { actViewName = "needing",
              actViewHandsOn = HandsOnClosure,
              actViewManifest = manifest,
              actViewParts = Map.singleton "tool" shipped,
              actViewInputs = withEveryPackageStaticAndHaskellOnly manifest noInputs
            }
        ]
        `shouldBe` Left [OweProblemUseUnneeded "tool" UseShipped]

    it "keeps what the entry in parts says of a part that one act needs, though another finds it changes nothing, where the own entries of both say only something else of the part" $ do
      let manifest =
            emptyManifest
              { manifestPackages = [package "tool" "1" [ExpressionLeaf LicenseNameMIT]],
                manifestParts = Map.singleton "tool" emptyPartOverride {partOverrideForm = Just (FormOverride FormObject "It is a program.")}
              }
      let own =
            Map.singleton
              "tool"
              emptyPartOverride
                { partOverrideLicenses = Just [LicenseNameMIT],
                  partOverrideReason = Just "Its authors say so."
                }
      let inputs = withEveryPackageStaticAndHaskellOnly manifest noInputs {oweInputsClosure = [StorePath "/nix/store/h-tool-1"]}
      obligationsOf
        [ ActView
            { actViewName = "shipping",
              actViewHandsOn = HandsOnClosure,
              actViewManifest = manifest,
              actViewParts = own,
              actViewInputs = inputs
            },
          ActView
            { actViewName = "with-scripts",
              actViewHandsOn = HandsOnClosure,
              actViewManifest = manifest,
              actViewParts = own,
              actViewInputs = inputs {oweInputsScripts = Set.singleton (StorePath "/nix/store/h-tool-1")}
            }
        ]
        `shouldBe` Right
          ( Obligations
              [ (owed "tool" "1" SectionShipped [LicenseNameMIT] [ObligationShown ShownNotice])
                  { owedPartActs = ["shipping", "with-scripts"],
                    owedPartOverridden = [Overridden OverriddenWhatLicenses (Just "Its authors say so."), Overridden OverriddenWhatForm (Just "It is a program.")]
                  }
              ]
          )

    it "takes an act's own entry of a part that is about other outputs of it to say nothing, so that what the entry in parts says is what changes nothing" $ do
      let manifest =
            emptyManifest
              { manifestPackages = [package "tool" "1" [ExpressionLeaf LicenseNameMIT]],
                manifestParts = Map.singleton "tool" emptyPartOverride {partOverrideForm = Just (FormOverride FormObject "It is a program.")}
              }
      obligationsOf
        [ ActView
            { actViewName = "release",
              actViewHandsOn = HandsOnClosure,
              actViewManifest = manifest,
              actViewParts =
                Map.singleton
                  "tool"
                  emptyPartOverride
                    { partOverrideOnlyOutputs = Just ["lib"],
                      partOverrideForm = Just (FormOverride FormObject "It is a program.")
                    },
              actViewInputs = withEveryPackageStaticAndHaskellOnly manifest noInputs {oweInputsClosure = [StorePath "/nix/store/h-tool-1"]}
            }
        ]
        `shouldBe` Left [OweProblemFormUnneeded "tool" FormObject, OweProblemInActParts "release" (OweProblemStale "tool")]

    it "says how an act's own entry says a part is used can go where that is how the act finds it used, naming the act" $ do
      let manifest = emptyManifest {manifestPackages = [package "tool" "1" [ExpressionLeaf LicenseNameMIT]]}
      obligationsOf
        [ ActView
            { actViewName = "release",
              actViewHandsOn = HandsOnClosure,
              actViewManifest = manifest,
              actViewParts = Map.singleton "tool" emptyPartOverride {partOverrideUse = Just (UseOverride UseShipped "It is shipped.")},
              actViewInputs = withEveryPackageStaticAndHaskellOnly manifest noInputs {oweInputsClosure = [StorePath "/nix/store/h-tool-1"]}
            }
        ]
        `shouldBe` Left [OweProblemInActParts "release" (OweProblemUseUnneeded "tool" UseShipped)]

    it "keeps how an act's own entry says a part is used where that is how the act finds it used, but the entry in parts says otherwise" $ do
      let manifest :: Text -> Manifest
          manifest version =
            emptyManifest
              { manifestPackages = [package "tool" version [ExpressionLeaf LicenseNameMIT]],
                manifestParts = Map.singleton "tool" emptyPartOverride {partOverrideUse = Just (UseOverride UseDynamic "It is loaded.")}
              }
      obligationsOf
        [ ActView
            { actViewName = "dev",
              actViewHandsOn = HandsOnClosure,
              actViewManifest = manifest "1",
              actViewParts = Map.singleton "tool" emptyPartOverride {partOverrideUse = Just (UseOverride UseShipped "It is shipped.")},
              actViewInputs = withEveryPackageStaticAndHaskellOnly (manifest "1") noInputs {oweInputsClosure = [StorePath "/nix/store/h-tool-1"]}
            },
          ActView
            { actViewName = "release",
              actViewHandsOn = HandsOnClosure,
              actViewManifest = manifest "2",
              actViewParts = Map.empty,
              actViewInputs = withEveryPackageStaticAndHaskellOnly (manifest "2") noInputs
            }
        ]
        `shouldBe` Right
          ( Obligations
              [ (owed "tool" "2" SectionDynamic [LicenseNameMIT] [ObligationShown ShownNotice])
                  { owedPartActs = ["release"],
                    owedPartOverridden = [Overridden OverriddenWhatUse (Just "It is loaded.")]
                  },
                (owed "tool" "1" SectionShipped [LicenseNameMIT] [ObligationShown ShownNotice])
                  { owedPartActs = ["dev"],
                    owedPartOverridden = [Overridden OverriddenWhatUse (Just "It is shipped.")]
                  }
              ]
          )

    it "keeps the form an act's own entry gives a part where that is the form the act finds it in, but the entry in parts says otherwise" $ do
      let manifest :: Text -> Manifest
          manifest version =
            emptyManifest
              { manifestPackages = [package "tool" version [ExpressionLeaf LicenseNameMIT]],
                manifestParts = Map.singleton "tool" emptyPartOverride {partOverrideForm = Just (FormOverride FormSource "Only its scripts are shipped.")}
              }
      let view :: ActName -> Text -> Map PartName PartOverride -> ActView
          view name version parts =
            ActView
              { actViewName = name,
                actViewHandsOn = HandsOnClosure,
                actViewManifest = manifest version,
                actViewParts = parts,
                actViewInputs = withEveryPackageStaticAndHaskellOnly (manifest version) noInputs {oweInputsClosure = [StorePath (Text.concat ["/nix/store/h-tool-", version])]}
              }
      obligationsOf
        [ view "dev" "1" (Map.singleton "tool" emptyPartOverride {partOverrideForm = Just (FormOverride FormObject "It is a program.")}),
          view "release" "2" Map.empty
        ]
        `shouldBe` Right
          ( Obligations
              [ (owed "tool" "1" SectionShipped [LicenseNameMIT] [ObligationShown ShownNotice])
                  { owedPartActs = ["dev"],
                    owedPartOverridden = [Overridden OverriddenWhatForm (Just "It is a program.")]
                  },
                (owed "tool" "2" SectionShipped [LicenseNameMIT] [ObligationShown ShownNotice])
                  { owedPartActs = ["release"],
                    owedPartForm = FormSource,
                    owedPartOverridden = [Overridden OverriddenWhatForm (Just "Only its scripts are shipped.")]
                  }
              ]
          )

    it "keeps the choice an act's own entry makes of a part's licenses where that is the one licensure takes, but the entry in parts says otherwise" $ do
      let licenses = ExpressionOr (ExpressionLeaf LicenseNameISC) (ExpressionLeaf LicenseNameMIT :| [])
      let manifest :: Text -> Manifest
          manifest version =
            emptyManifest
              { manifestPackages = [package "dual" version [licenses]],
                manifestParts = Map.singleton "dual" emptyPartOverride {partOverrideChoice = Just (ChoiceOverride [LicenseNameMIT] "We take MIT.")}
              }
      let view :: ActName -> Text -> Map PartName PartOverride -> ActView
          view name version parts =
            ActView
              { actViewName = name,
                actViewHandsOn = HandsOnClosure,
                actViewManifest = manifest version,
                actViewParts = parts,
                actViewInputs = withEveryPackageStaticAndHaskellOnly (manifest version) noInputs {oweInputsClosure = [StorePath (Text.concat ["/nix/store/h-dual-", version])]}
              }
      obligationsOf
        [ view "dev" "1" (Map.singleton "dual" emptyPartOverride {partOverrideChoice = Just (ChoiceOverride [LicenseNameISC] "We take ISC.")}),
          view "release" "2" Map.empty
        ]
        `shouldBe` Right
          ( Obligations
              [ (owed "dual" "1" SectionShipped [LicenseNameISC] [ObligationShown ShownNotice])
                  { owedPartActs = ["dev"],
                    owedPartChosenFrom = Just licenses,
                    owedPartOverridden = [Overridden OverriddenWhatChoice (Just "We take ISC.")]
                  },
                (owed "dual" "2" SectionShipped [LicenseNameMIT] [ObligationShown ShownNotice])
                  { owedPartActs = ["release"],
                    owedPartChosenFrom = Just licenses,
                    owedPartOverridden = [Overridden OverriddenWhatChoice (Just "We take MIT.")]
                  }
              ]
          )

    it "says what the entry in parts says of a part can go where it changes nothing for a version that an act's own entry of the part is not about" $ do
      let manifest =
            emptyManifest
              { manifestPackages = [package "tool" "1" [ExpressionLeaf LicenseNameMIT], package "tool" "2" [ExpressionLeaf LicenseNameMIT]],
                manifestParts = Map.singleton "tool" emptyPartOverride {partOverrideForm = Just (FormOverride FormObject "It is a program.")}
              }
      obligationsOf
        [ ActView
            { actViewName = "dev",
              actViewHandsOn = HandsOnClosure,
              actViewManifest = manifest,
              actViewParts =
                Map.singleton
                  "tool"
                  emptyPartOverride
                    { partOverrideVersions = Just ["1"],
                      partOverrideForm = Just (FormOverride FormSource "Only its scripts are shipped.")
                    },
              actViewInputs = withEveryPackageStaticAndHaskellOnly manifest noInputs {oweInputsClosure = [StorePath "/nix/store/h-tool-1", StorePath "/nix/store/h-tool-2"]}
            }
        ]
        `shouldBe` Left [OweProblemFormUnneeded "tool" FormObject]

    it "keeps what the entry in parts says of a part that one act needs for a version that another act's own entry of the part is not about" $ do
      let manifest :: [Text] -> Manifest
          manifest versions =
            emptyManifest
              { manifestPackages = [package "tool" version [ExpressionLeaf LicenseNameMIT] | version <- versions],
                manifestParts = Map.singleton "tool" emptyPartOverride {partOverrideForm = Just (FormOverride FormObject "As its maintainers say.")}
              }
      obligationsOf
        [ ActView
            { actViewName = "a",
              actViewHandsOn = HandsOnClosure,
              actViewManifest = manifest ["1"],
              actViewParts = Map.empty,
              actViewInputs = withEveryPackageStaticAndHaskellOnly (manifest ["1"]) noInputs {oweInputsClosure = [StorePath "/nix/store/h-tool-1"]}
            },
          ActView
            { actViewName = "b",
              actViewHandsOn = HandsOnClosure,
              actViewManifest = manifest ["1", "2"],
              actViewParts =
                Map.singleton
                  "tool"
                  emptyPartOverride
                    { partOverrideVersions = Just ["1"],
                      partOverrideForm = Just (FormOverride FormSource "As its maintainers say.")
                    },
              actViewInputs =
                withEveryPackageStaticAndHaskellOnly
                  (manifest ["1", "2"])
                  noInputs
                    { oweInputsClosure = [StorePath "/nix/store/h-tool-1", StorePath "/nix/store/h-tool-2"],
                      oweInputsScripts = Set.singleton (StorePath "/nix/store/h-tool-2")
                    }
            }
        ]
        `shouldBe` Right
          ( Obligations
              [ (owed "tool" "1" SectionShipped [LicenseNameMIT] [ObligationShown ShownNotice])
                  { owedPartActs = ["a", "b"],
                    owedPartForm = FormBoth,
                    owedPartOverridden = [Overridden OverriddenWhatForm (Just "As its maintainers say.")]
                  },
                (owed "tool" "2" SectionShipped [LicenseNameMIT] [ObligationShown ShownNotice])
                  { owedPartActs = ["b"],
                    owedPartOverridden = [Overridden OverriddenWhatForm (Just "As its maintainers say.")]
                  }
              ]
          )

    it "says the entry in parts of a part can go where the own entry of every act that holds the part says all it says instead" $ do
      let manifest =
            emptyManifest
              { manifestPackages = [package "tool" "1" [ExpressionLeaf LicenseNameMIT]],
                manifestParts = Map.singleton "tool" emptyPartOverride {partOverrideForm = Just (FormOverride FormSource "Only its scripts are shipped.")}
              }
      obligationsOf
        [ ActView
            { actViewName = "dev",
              actViewHandsOn = HandsOnClosure,
              actViewManifest = manifest,
              actViewParts = Map.singleton "tool" emptyPartOverride {partOverrideForm = Just (FormOverride FormBoth "It has scripts too.")},
              actViewInputs = withEveryPackageStaticAndHaskellOnly manifest noInputs {oweInputsClosure = [StorePath "/nix/store/h-tool-1"]}
            },
          ActView
            { actViewName = "without",
              actViewHandsOn = HandsOnClosure,
              actViewManifest = manifest {manifestPackages = []},
              actViewParts = Map.empty,
              actViewInputs = noInputs
            }
        ]
        `shouldBe` Left [OweProblemOverriddenInActs "tool"]

    it "says the entry in parts of a part can go where the own entry of every act that holds the part says all it says instead, though the entry in parts of another part it holds is in effect" $ do
      let manifest =
            emptyManifest
              { manifestPackages = [package "tool" "1" [ExpressionLeaf LicenseNameMIT], package "lib" "1" [ExpressionLeaf LicenseNameMIT]],
                manifestParts =
                  Map.fromList
                    [ ("tool", emptyPartOverride {partOverrideForm = Just (FormOverride FormSource "Only its scripts are shipped.")}),
                      ("lib", emptyPartOverride {partOverrideForm = Just (FormOverride FormSource "Only its scripts are shipped.")})
                    ]
              }
      obligationsOf
        [ ActView
            { actViewName = "dev",
              actViewHandsOn = HandsOnClosure,
              actViewManifest = manifest,
              actViewParts = Map.singleton "tool" emptyPartOverride {partOverrideForm = Just (FormOverride FormBoth "It has scripts too.")},
              actViewInputs = withEveryPackageStaticAndHaskellOnly manifest noInputs {oweInputsClosure = [StorePath "/nix/store/h-tool-1", StorePath "/nix/store/h-lib-1"]}
            },
          ActView
            { actViewName = "without",
              actViewHandsOn = HandsOnClosure,
              actViewManifest = manifest {manifestPackages = []},
              actViewParts = Map.empty,
              actViewInputs = noInputs
            }
        ]
        `shouldBe` Left [OweProblemOverriddenInActs "tool"]

    it "says the entry in parts of an extra part can go where the own entry of every act says all it says instead" $
      obligationsOf
        [ ActView
            { actViewName = "release",
              actViewHandsOn = HandsOnClosure,
              actViewManifest =
                emptyManifest
                  { manifestExtraParts = [ExtraPart "asset" "1" [LicenseNameMIT] SectionEmbedded],
                    manifestParts = Map.singleton "asset" emptyPartOverride {partOverrideForm = Just (FormOverride FormSource "Only its source is embedded.")}
                  },
              actViewParts = Map.singleton "asset" emptyPartOverride {partOverrideForm = Just (FormOverride FormBoth "Its program is embedded too.")},
              actViewInputs = noInputs
            }
        ]
        `shouldBe` Left [OweProblemOverriddenInActs "asset"]

    it "says how an act's own entry and the entry in parts say a part is used can both go where that is how the act finds it used" $ do
      let manifest :: Use -> Manifest
          manifest use =
            emptyManifest
              { manifestPackages = [package "tool" "1" [ExpressionLeaf LicenseNameMIT]],
                manifestParts = Map.singleton "tool" emptyPartOverride {partOverrideUse = Just (UseOverride use "As its maintainers say.")}
              }
      let view :: Use -> OweInputs -> ActView
          view use inputs =
            ActView
              { actViewName = "dev",
                actViewHandsOn = HandsOnClosure,
                actViewManifest = manifest use,
                actViewParts = Map.singleton "tool" emptyPartOverride {partOverrideUse = Just (UseOverride use "As its maintainers say.")},
                actViewInputs = withEveryPackageStaticAndHaskellOnly (manifest use) inputs
              }
      [ obligationsOf [view UseShipped noInputs {oweInputsClosure = [StorePath "/nix/store/h-tool-1"]}],
        obligationsOf [view UseNone noInputs]
        ]
        `shouldBe` [ Left [OweProblemOverriddenInActs "tool", OweProblemUseUnneeded "tool" UseShipped, OweProblemInActParts "dev" (OweProblemUseUnneeded "tool" UseShipped)],
                     Left [OweProblemOverriddenInActs "tool", OweProblemUseUnneeded "tool" UseNone, OweProblemInActParts "dev" (OweProblemUseUnneeded "tool" UseNone)]
                   ]

    it "says what the entry in parts says of a part can go where it changes nothing for one act, and for another act it is about only a version whose own entry says that instead, though the entry in parts of another part is in effect there" $ do
      let manifest :: [Package] -> Manifest
          manifest found =
            emptyManifest
              { manifestPackages = found,
                manifestParts =
                  Map.fromList
                    [ ( "tool",
                        emptyPartOverride
                          { partOverrideVersions = Just ["1"],
                            partOverrideForm = Just (FormOverride FormObject "As its maintainers say.")
                          }
                      ),
                      ("lib", emptyPartOverride {partOverrideForm = Just (FormOverride FormSource "Only its scripts are shipped.")})
                    ]
              }
      let tool :: Text -> Package
          tool version = package "tool" version [ExpressionLeaf LicenseNameMIT]
      let everything = [tool "1", tool "2", package "lib" "1" [ExpressionLeaf LicenseNameMIT]]
      obligationsOf
        [ ActView
            { actViewName = "a",
              actViewHandsOn = HandsOnClosure,
              actViewManifest = manifest [tool "1"],
              actViewParts = Map.empty,
              actViewInputs = withEveryPackageStaticAndHaskellOnly (manifest [tool "1"]) noInputs {oweInputsClosure = [StorePath "/nix/store/h-tool-1"]}
            },
          ActView
            { actViewName = "b",
              actViewHandsOn = HandsOnClosure,
              actViewManifest = manifest everything,
              actViewParts =
                Map.singleton
                  "tool"
                  emptyPartOverride
                    { partOverrideVersions = Just ["1"],
                      partOverrideForm = Just (FormOverride FormSource "As its maintainers say.")
                    },
              actViewInputs = withEveryPackageStaticAndHaskellOnly (manifest everything) noInputs {oweInputsClosure = [StorePath "/nix/store/h-tool-1", StorePath "/nix/store/h-tool-2", StorePath "/nix/store/h-lib-1"]}
            }
        ]
        `shouldBe` Left [OweProblemFormUnneeded "tool" FormObject]

    it "names the act whose own entry of a part makes a choice its licenses do not leave" $ do
      let licenses = ExpressionOr (ExpressionLeaf LicenseNameISC) (ExpressionLeaf LicenseNameMIT :| [])
      let manifest = emptyManifest {manifestPackages = [package "dual" "1" [licenses]]}
      obligationsOf
        [ ActView
            { actViewName = "dev",
              actViewHandsOn = HandsOnClosure,
              actViewManifest = manifest,
              actViewParts = Map.singleton "dual" emptyPartOverride {partOverrideChoice = Just (ChoiceOverride [LicenseNameApache2] "We take Apache.")},
              actViewInputs = withEveryPackageStaticAndHaskellOnly manifest noInputs {oweInputsClosure = [StorePath "/nix/store/h-dual-1"]}
            }
        ]
        `shouldBe` Left [OweProblemInActParts "dev" (OweProblemNotAChoice "dual" [LicenseNameApache2] [[LicenseNameISC], [LicenseNameMIT]])]

    it "keeps an act's own classification of the foreign files of a library the act compiles in" $ do
      let manifest = emptyManifest {manifestPackages = [static "lib"]}
      obligationsOf
        [ ActView
            { actViewName = "release",
              actViewHandsOn = HandsOnClosure,
              actViewManifest = manifest,
              actViewParts = Map.singleton "lib" emptyPartOverride {partOverrideCSources = Just (CSources ["c.c"] [] [])},
              actViewInputs = withEveryPackageStaticAndHaskellOnly manifest noInputs {oweInputsForeignSources = Map.singleton (StorePath "/src/lib") (ForeignSourceFiles ["c.c"])}
            }
        ]
        `shouldBe` Right
          ( Obligations
              [ (owed "lib" "1" SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice])
                  { owedPartActs = ["release"],
                    owedPartOverridden = [Overridden OverriddenWhatCSources Nothing]
                  }
              ]
          )

    it "keeps an act's own declaration of the code of others held by what the act gives, whose copyright we hold, but that is not a Haskell library" $ do
      let manifest =
            emptyManifest
              { manifestCopyrightHeld = Map.singleton "ours" "Its author wrote all of it.",
                manifestPackages =
                  [ (cLibrary "ours")
                      { packageOurs = OwnershipOurs,
                        packageDistributed = DistributionGiven
                      }
                  ]
              }
      obligationsOf
        [ ActView
            { actViewName = "release",
              actViewHandsOn = HandsOnClosure,
              actViewManifest = manifest,
              actViewParts = Map.singleton "ours" declaredNone,
              actViewInputs = noInputs {oweInputsClosure = [StorePath "/nix/store/h-ours-1"]}
            }
        ]
        `shouldBe` Right (Obligations [])

    it "takes what an act's own entry says of an extra part" $
      obligationsOf
        [ ActView
            { actViewName = "release",
              actViewHandsOn = HandsOnClosure,
              actViewManifest = emptyManifest {manifestExtraParts = [ExtraPart "asset" "1" [LicenseNameMIT] SectionEmbedded]},
              actViewParts = Map.singleton "asset" emptyPartOverride {partOverrideForm = Just (FormOverride FormSource "Only its source is embedded.")},
              actViewInputs = noInputs
            }
        ]
        `shouldBe` Right
          ( Obligations
              [ (owed "asset" "1" SectionEmbedded [LicenseNameMIT] [ObligationShown ShownNotice])
                  { owedPartKind = PartKindOther,
                    owedPartActs = ["release"],
                    owedPartForm = FormSource,
                    owedPartSource = Nothing,
                    owedPartSources = []
                  }
              ]
          )

    it "takes an opaque dependency to be accounted for where an act's own entry of it says so, or licensure's" $ do
      let manifest =
            emptyManifest
              { manifestPackages = [static "rusty"],
                manifestOpaque = ["/drv/rusty-1"]
              }
      let accounted = emptyPartOverride {partOverrideOpaque = Just "Its crates are extra parts."}
      let inputs = withEveryPackageStaticAndHaskellOnly manifest noInputs
      [ obligationsOf
          [ ActView
              { actViewName = "release",
                actViewHandsOn = HandsOnClosure,
                actViewManifest = manifest,
                actViewParts = Map.singleton "rusty" accounted,
                actViewInputs = inputs
              }
          ],
        alone manifest {manifestKnown = Map.singleton "rusty" accounted} inputs
        ]
        `shouldBe` [ Right
                       ( Obligations
                           [ (owed "rusty" "1" SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice])
                               { owedPartActs = ["release"],
                                 owedPartOverridden = [Overridden OverriddenWhatOpaque (Just "Its crates are extra parts.")]
                               }
                           ]
                       ),
                     Right (Obligations [(owed "rusty" "1" SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice]) {owedPartOverridden = [Overridden OverriddenWhatOpaque (Just "Its crates are extra parts.")]}])
                   ]

    it "keeps a declaration of the terms of a license that only the code of others an act's own entry declares is under" $ do
      let manifest =
            emptyManifest
              { manifestPolicy = (manifestPolicy emptyManifest) {policyLicenseTerms = Map.singleton "LicenseRef-Vendored" (LicenseTerms AsksNotice "It asks that its notice be kept.")},
                manifestPackages = [(cLibrary "lib") {packageLinkedIn = LinkageLinkedIn}]
              }
      obligationsOf
        [ ActView
            { actViewName = "release",
              actViewHandsOn = HandsOnClosure,
              actViewManifest = manifest,
              actViewParts = Map.singleton "lib" emptyPartOverride {partOverrideVendored = Just (VendoredDeclaration [VendoredCode "v" [LicenseNameOther "LicenseRef-Vendored"] Nothing] "It holds v.")},
              actViewInputs = withEveryPackageStaticAndHaskellOnly manifest noInputs
            }
        ]
        `shouldBe` Right
          ( Obligations
              [ (owed "lib" "1" SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice])
                  { owedPartKind = PartKindOther,
                    owedPartActs = ["release"],
                    owedPartVendored = [OwedVendored "v" [LicenseNameOther "LicenseRef-Vendored"] [] (Map.singleton "recipients" [ObligationShown ShownNotice])],
                    owedPartOverridden = [Overridden OverriddenWhatVendored (Just "It holds v.")]
                  }
              ]
          )

    it "takes a crate compiled into a program of others to be shipped with it, and one that only build scripts depend on where its entry says a build script compiles it in" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPackages =
              [ package "tool" "1" [ExpressionLeaf LicenseNameMIT],
                (package "crate" "1" [ExpressionLeaf LicenseNameMIT])
                  { packageKind = PackageKindCrate,
                    packageCompiledInto = ["/drv/tool-1"]
                  },
                (package "scripted" "1" [ExpressionLeaf LicenseNameMIT])
                  { packageKind = PackageKindBuildCrate,
                    packageCompiledInto = ["/drv/tool-1"]
                  }
              ],
            manifestParts = Map.singleton "scripted" emptyPartOverride {partOverrideUse = Just (UseOverride UseStatic "Its build script compiles it in.")}
          }
        noInputs
          { oweInputsClosure = [StorePath "/nix/store/h-tool-1"],
            oweInputsForeignSources = Map.fromList [(StorePath "/src/crate", ForeignSourceFiles []), (StorePath "/src/scripted", ForeignSourceFiles [])]
          }
        `shouldBe` Right
          ( Obligations
              [ (owed "crate" "1" SectionShipped [LicenseNameMIT] [ObligationShown ShownNotice]) {owedPartKind = PartKindRust},
                (owed "scripted" "1" SectionShipped [LicenseNameMIT] [ObligationShown ShownNotice])
                  { owedPartKind = PartKindRust,
                    owedPartOverridden = [Overridden OverriddenWhatUse (Just "Its build script compiles it in.")]
                  },
                owed "tool" "1" SectionShipped [LicenseNameMIT] [ObligationShown ShownNotice]
              ]
          )

    it "takes a crate that only build scripts depend on, compiled into a program of others, to be used as licensure's entry of it says" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPackages =
              [ package "tool" "1" [ExpressionLeaf LicenseNameMIT],
                (package "scripted" "1" [ExpressionLeaf LicenseNameMIT])
                  { packageKind = PackageKindBuildCrate,
                    packageCompiledInto = ["/drv/tool-1"]
                  }
              ],
            manifestKnown = Map.singleton "scripted" emptyPartOverride {partOverrideUse = Just (UseOverride UseNone "It only runs while compiling.")}
          }
        noInputs
          { oweInputsClosure = [StorePath "/nix/store/h-tool-1"],
            oweInputsForeignSources = Map.singleton (StorePath "/src/scripted") (ForeignSourceFiles [])
          }
        `shouldBe` Right (Obligations [owed "tool" "1" SectionShipped [LicenseNameMIT] [ObligationShown ShownNotice]])

    it "takes the code of others a package that is not a Haskell library holds to be modified where a change, named from the top of its source, is to its files, though its build builds a directory inside its source" $
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPackages =
              [ (cLibrary "c")
                  { packageLinkedIn = LinkageLinkedIn,
                    packageChanges = [StorePath "/changes/c"],
                    packageSourceSubdir = Just "sub"
                  }
              ],
            manifestParts = Map.singleton "c" emptyPartOverride {partOverrideVendored = Just (VendoredDeclaration [VendoredCode "v" [LicenseNameApache2] (Just ["v/"])] "It holds v.")}
          }
        noInputs {oweInputsChanged = Map.singleton (StorePath "/changes/c") ["v/v.c"]}
        `shouldBe` Right
          ( Obligations
              [ (owed "c" "1" SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice])
                  { owedPartKind = PartKindOther,
                    owedPartChanges = [StorePath "/changes/c"],
                    owedPartVendored = [OwedVendored "v" [LicenseNameApache2] [] (Map.singleton "recipients" [ObligationShown ShownNotice, ObligationShown ShownChangedFiles])],
                    owedPartOverridden = [Overridden OverriddenWhatVendored (Just "It holds v.")]
                  }
              ]
          )

    it "takes the code of others a crate or a boot library holds to be modified where a change is to its files" $ do
      let classified = emptyPartOverride {partOverrideCSources = Just (CSources [] [VendoredSources "v" [LicenseNameApache2] ["v/"]] [])}
      let changed :: Text -> PackageKind -> Package
          changed name kind =
            (static name)
              { packageKind = kind,
                packageChanges = [StorePath (Text.concat ["/changes/", name])]
              }
      let owedChanged :: Text -> OwedPart
          owedChanged name =
            (owed name "1" SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice])
              { owedPartChanges = [StorePath (Text.concat ["/changes/", name])],
                owedPartVendored = [OwedVendored "v" [LicenseNameApache2] [] (Map.singleton "recipients" [ObligationShown ShownNotice, ObligationShown ShownChangedFiles])],
                owedPartOverridden = [Overridden OverriddenWhatCSources Nothing]
              }
      runWithEveryPackageStaticAndHaskellOnly
        emptyManifest
          { manifestPackages = [changed "boot" PackageKindBoot, changed "crate" PackageKindCrate, changed "scripted" PackageKindBuildCrate],
            manifestParts =
              Map.fromList
                [ ("boot", classified),
                  ("crate", classified),
                  ("scripted", classified {partOverrideUse = Just (UseOverride UseStatic "Its build script compiles it in.")})
                ]
          }
        noInputs
          { oweInputsForeignSources = Map.fromList [(StorePath (Text.concat ["/src/", name]), ForeignSourceFiles ["v/v.c"]) | name <- ["boot", "crate", "scripted"]],
            oweInputsChanged = Map.fromList [(StorePath (Text.concat ["/changes/", name]), ["v/v.c"]) | name <- ["boot", "crate", "scripted"]]
          }
        `shouldBe` Right
          ( Obligations
              [ owedChanged "boot",
                (owedChanged "crate") {owedPartKind = PartKindRust},
                (owedChanged "scripted")
                  { owedPartKind = PartKindRust,
                    owedPartOverridden = [Overridden OverriddenWhatCSources Nothing, Overridden OverriddenWhatUse (Just "Its build script compiles it in.")]
                  }
              ]
          )

    -- What the documentation of pkgs.licensure.licenses promises, each
    -- written from it and the texts of the licenses rather than from how
    -- licensure derives it, with the side a false pass would hide.
    describe "as the documentation of pkgs.licensure.licenses promises" $ do
      -- A part under MIT, used each way a package found can be.
      let usedEach :: [(Section, Manifest, OweInputs)]
          usedEach =
            [ (SectionStatic, emptyManifest {manifestPackages = [static "mit"]}, noInputs),
              ( SectionDynamic,
                emptyManifest {manifestPackages = [package "mit" "1" [ExpressionLeaf LicenseNameMIT]]},
                noInputs
                  { oweInputsClosure = [StorePath "/nix/store/h-mit-1"],
                    oweInputsLinked = Set.singleton (StorePath "/nix/store/h-mit-1")
                  }
              ),
              ( SectionShipped,
                emptyManifest {manifestPackages = [package "mit" "1" [ExpressionLeaf LicenseNameMIT]]},
                noInputs {oweInputsClosure = [StorePath "/nix/store/h-mit-1"]}
              )
            ]
      let withAudience :: Audience -> Manifest -> Manifest
          withAudience audience manifest = manifest {manifestAudiences = Map.singleton "recipients" audience}
      -- Given copies, and owed what their licenses ask.
      let receiving :: Audience -> Audience
          receiving audience =
            audience
              { audienceDelivery = DeliveryCopies,
                audienceOwes = OwesWhatLicensesAsk
              }

      it "holds every copy handed on, of others, to what its license asks of whoever hands it on, such as its notice, however it is used and whoever receives it, where anything may be owed to them" $
        forAllValid $ \audience ->
          map (\(_, manifest, inputs) -> runWithEveryPackageStaticAndHaskellOnly (withAudience (receiving audience) manifest) inputs) usedEach
            `shouldBe` [Right (Obligations [owed "mit" "1" use [LicenseNameMIT] [ObligationShown ShownNotice]]) | (use, _, _) <- usedEach]

      it "takes an extra part that is shipped, embedded or served to be in both forms" $
        forAllValid $ \audience ->
          [ fmap (map owedPartForm . unObligations) (runWithEveryPackageStaticAndHaskellOnly (withAudience (receiving audience) emptyManifest {manifestExtraParts = [ExtraPart "asset" "1" [LicenseNameMIT] use]}) noInputs)
          | use <- [SectionShipped, SectionEmbedded, SectionServed]
          ]
            `shouldBe` [Right [FormBoth], Right [FormBoth], Right [FormBoth]]

      it "refuses a part that states no license in what an act runs, though an override says those it is run for never interact with it" $
        runWithEveryPackageStaticAndHaskellOnly
          emptyManifest
            { manifestAudiences = Map.singleton "recipients" recipients {audienceDelivery = DeliveryService},
              manifestPackages = [package "unlicensed" "1" []],
              manifestParts = Map.singleton "unlicensed" emptyPartOverride {partOverrideObligations = Just (ObligationsOverride Nothing Nothing (Just Waived) "No one uses it over a network.")}
            }
          noInputs {oweInputsClosure = [StorePath "/nix/store/h-unlicensed-1"]}
          `shouldBe` Left [OweProblemUnlicensed "unlicensed"]

      it "takes a license with an exception that the exception's text is not about, such as MIT WITH GCC-exception-3.1, to be one licensure does not know, which permits nothing until it is declared" $ do
        let mitWithGcc = LicenseNameWith LicenseNameMIT ExceptionNameGCC31
        let manifest = emptyManifest {manifestPackages = [(static "excepted") {packageLicenses = [ExpressionLeaf mitWithGcc]}]}
        runWithEveryPackageStaticAndHaskellOnly manifest noInputs
          `shouldBe` Left [OweProblemForbidden "excepted" Nothing "recipients" mitWithGcc (ActRun :| [ActConvey, ActCombine])]
        runWithEveryPackageStaticAndHaskellOnly manifest {manifestPolicy = (manifestPolicy manifest) {policyLicenseTerms = Map.singleton "MIT WITH GCC-exception-3.1" (LicenseTerms AsksNotice "It asks that its notice be kept.")}} noInputs
          `shouldBe` Right (Obligations [owed "excepted" "1" SectionStatic [mitWithGcc] [ObligationShown ShownNotice]])

      it "checks what licenses ask of advertising, so that a part under the original BSD license in what an act runs for those it advertises to is refused until how its advertising acknowledges it is declared" $
        runWithEveryPackageStaticAndHaskellOnly
          emptyManifest
            { manifestAudiences =
                Map.singleton
                  "recipients"
                  recipients
                    { audienceDelivery = DeliveryService,
                      audienceAdvertising = AdvertisingDone
                    },
              manifestPackages = [package "bsd4" "1" [ExpressionLeaf LicenseNameBSD4Clause]]
            }
          noInputs {oweInputsClosure = [StorePath "/nix/store/h-bsd4-1"]}
          `shouldBe` Left
            [ OweProblemUnmet "bsd4" Nothing "recipients" (Activation LicenseNameBSD4Clause "condition 3" (ObligationAttested AttestedAdvertisingAcknowledgement)) (UnmetUnstated (SettingClaim ClaimAcknowledgesInAdvertising)),
              OweProblemUnmet "bsd4" Nothing "recipients" (Activation LicenseNameBSD4Clause "condition 4" (ObligationAttested AttestedNoEndorsement)) (UnmetUnstated (SettingClaim ClaimEndorsesWithReservedNames))
            ]

      it "gives every extra part to every audience in the to of every act, so that one served, such as a web asset a service sends its users' browsers, owes its notice to those a service is run for as much as to those given copies" $
        forAllValid $ \audience ->
          runWithEveryPackageStaticAndHaskellOnly (withAudience audience emptyManifest {manifestExtraParts = [ExtraPart "bulma" "1.0.4" [LicenseNameMIT] SectionServed]}) noInputs
            `shouldBe` Right
              ( Obligations
                  [ OwedPart
                      { owedPartName = "bulma",
                        owedPartKind = PartKindOther,
                        owedPartActs = ["act"],
                        owedPartVersion = "1.0.4",
                        owedPartUse = SectionServed,
                        owedPartForm = FormBoth,
                        owedPartLicenses = [LicenseNameMIT],
                        owedPartChosenFrom = Nothing,
                        owedPartSource = Nothing,
                        owedPartSources = [],
                        owedPartOwedTo = Map.singleton "recipients" [ObligationShown ShownNotice],
                        owedPartChanges = [],
                        owedPartVendored = [],
                        owedPartLaterVersions = [],
                        owedPartOverridden = []
                      }
                  ]
              )

      it "gives those a service is run for no copy of an extra part embedded in what it runs, as it stays on the machines that run it" $
        forAllValid $ \audience ->
          fmap
            (map owedPartOwedTo . unObligations)
            (runWithEveryPackageStaticAndHaskellOnly (withAudience audience {audienceDelivery = DeliveryService} emptyManifest {manifestExtraParts = [ExtraPart "asset" "1" [LicenseNameMIT] SectionEmbedded]}) noInputs)
            `shouldBe` Right [Map.empty]

      it "refuses an override saying a part is not used where its outputs are in the runtime closure, as every copy handed on owes what its license asks" $
        forAllValid $ \audience ->
          runWithEveryPackageStaticAndHaskellOnly
            ( withAudience
                audience
                emptyManifest
                  { manifestPackages = [package "tool" "1" [ExpressionLeaf LicenseNameMIT]],
                    manifestParts = Map.singleton "tool" emptyPartOverride {partOverrideUse = Just (UseOverride UseNone "It is never run.")}
                  }
            )
            noInputs {oweInputsClosure = [StorePath "/nix/store/h-tool-1"]}
            `shouldBe` Left [OweProblemUseNoneInClosure "tool"]

      it "refuses a part under a license not declared, which permits nothing, however it is used and whoever it is for, whatever an override of its obligations waives, as an override waives only what it says" $
        forAllValid $ \audience ->
          forAllValid $ \obligationsOverride ->
            let unfree = ExpressionLeaf (LicenseNameOther "LicenseRef-Unfree")
                used =
                  [ (withAudience audience emptyManifest {manifestPackages = [(static "unfree") {packageLicenses = [unfree]}]}, noInputs),
                    (withAudience audience emptyManifest {manifestPackages = [package "unfree" "1" [unfree]]}, noInputs {oweInputsClosure = [StorePath "/nix/store/h-unfree-1"]})
                  ]
                overridden manifest = manifest {manifestParts = Map.singleton "unfree" emptyPartOverride {partOverrideObligations = Just obligationsOverride}}
             in [(isLeft (runWithEveryPackageStaticAndHaskellOnly manifest inputs), runWithEveryPackageStaticAndHaskellOnly (overridden manifest) inputs) | (manifest, inputs) <- used]
                  `shouldBe` [(True, runWithEveryPackageStaticAndHaskellOnly manifest inputs) | (manifest, inputs) <- used]

      it "refuses a part under a license not declared in what an act runs, though an override says those it is run for never interact with it, as running it needs a permission that license does not give" $
        runWithEveryPackageStaticAndHaskellOnly
          emptyManifest
            { manifestAudiences = Map.singleton "recipients" recipients {audienceDelivery = DeliveryService},
              manifestPackages = [package "unfree" "1" [ExpressionLeaf (LicenseNameOther "LicenseRef-Unfree")]],
              manifestParts = Map.singleton "unfree" emptyPartOverride {partOverrideObligations = Just (ObligationsOverride Nothing Nothing (Just Waived) "No one uses it over a network.")}
            }
          noInputs {oweInputsClosure = [StorePath "/nix/store/h-unfree-1"]}
          `shouldBe` Left [OweProblemForbidden "unfree" Nothing "recipients" (LicenseNameOther "LicenseRef-Unfree") (ActRun :| [])]

      it "lists in laterVersions the later version of a part's license whose obligations it owes, where the whole may be offered only under it, whatever an override of its other obligations waives" $
        let manifestWaiving :: Maybe ObligationsOverride -> Manifest
            manifestWaiving waiver =
              emptyManifest
                { manifestAudiences = Map.singleton "recipients" recipients {audienceOwnSource = OwnSourceReceived},
                  manifestPolicy = stating [(setting, StatedMet) | obligation <- gplCombinedDeclared, Just setting <- [settingOf obligation]],
                  manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
                  manifestPackages =
                    [ (package "app" "1" [ExpressionLeaf LicenseNameMIT])
                        { packageOurs = OwnershipOurs,
                          packageDistributed = DistributionGiven
                        },
                      (static "gpl-or-later") {packageLicenses = [ExpressionLeaf LicenseNameGPL2OrLater]},
                      (static "apache") {packageLicenses = [ExpressionLeaf LicenseNameApache2]}
                    ],
                  manifestParts = maybe Map.empty (\obligationsOverride -> Map.singleton "gpl-or-later" emptyPartOverride {partOverrideObligations = Just obligationsOverride}) waiver
                }
         in [ fmap
                (\obligations -> [(owedPartName part, owedPartLaterVersions part) | part <- unObligations obligations])
                (runWithEveryPackageStaticAndHaskellOnly (manifestWaiving waiver) noInputs {oweInputsClosure = [StorePath "/nix/store/h-app-1"]})
            | waiver <-
                [ Nothing,
                  Just (ObligationsOverride (Just Waived) Nothing Nothing "Its notice is shown elsewhere."),
                  Just (ObligationsOverride Nothing Nothing (Just Waived) "No one uses it over a network.")
                ]
            ]
              `shouldBe` replicate 3 (Right [("apache", []), ("gpl-or-later", [LicenseNameGPL3Only])])
