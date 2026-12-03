{-# LANGUAGE OverloadedStrings #-}

module Licensure.OweSpec (spec) where

import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as Text
import Licensure
import Licensure.Manifest
import Licensure.Obligations
import Licensure.Owe
import Licensure.TestUtils
import Test.Syd

spec :: Spec
spec = do
  describe "obligationsOf" $ do
    let noInputs =
          OweInputs
            { oweInputsClosure = [],
              oweInputsLinked = Set.empty,
              oweInputsCabalFiles = Map.empty
            }
    -- A package of the given name, version and licenses, with one output and
    -- one source, both named for it.
    let package name version licenses =
          Package
            { packageName = name,
              packageVersion = version,
              packageLicenses = licenses,
              packageSource = Just (StorePath (Text.concat ["/src/", name])),
              packageSources = [StorePath (Text.concat ["/src/", name])],
              packageOutputs = [StorePath (Text.concat ["/nix/store/h-", name, "-", version])],
              packageLinkedIn = False,
              packageOurs = False
            }
    let static name = (package name "1" [PackageLicense LicenseMIT True]) {packageLinkedIn = True}
    let cabalFile cSourcesLine = mconcat ["cabal-version: 2.4\nname: a\nversion: 1\nlibrary\n  exposed-modules: A\n  c-sources: ", cSourcesLine, "\n"]
    -- What licensure owes for a part found by the walk, used the given way,
    -- with nothing overridden.
    let owed name version use licenses notice source =
          OwedPart
            { owedPartName = name,
              owedPartVersion = version,
              owedPartUse = use,
              owedPartLicenses = licenses,
              owedPartSource = Just (StorePath (Text.concat ["/src/", name])),
              owedPartSources = [StorePath (Text.concat ["/src/", name])],
              owedPartOwed = Owed notice source,
              owedPartVendored = [],
              owedPartOverridden = []
            }

    it "owes nothing for nothing" $
      obligationsOf emptyManifest noInputs `shouldBe` Right (Obligations [])

    it "finds every static, dynamic, shipped and extra part, and what each owes" $
      obligationsOf
        emptyManifest
          { manifestPolicy = Policy [LicenseMIT, LicenseCC0] [LicenseLGPL21Only],
            manifestPackages =
              [ static "a",
                (static "free") {packageLicenses = [PackageLicense LicenseCC0 True]},
                package "l" "1" [PackageLicense LicenseLGPL21Only True],
                package "s" "2" [PackageLicense LicenseGPL3Only True],
                (package "ours" "1" []) {packageOurs = True}
              ],
            manifestExtraParts = [ExtraPart "e" "3" [LicenseMIT] SectionEmbedded]
          }
        noInputs
          { oweInputsClosure = [StorePath "/nix/store/h-l-1", StorePath "/nix/store/h-s-2", StorePath "/nix/store/h-ours-1"],
            oweInputsLinked = Set.fromList [StorePath "/nix/store/h-l-1"]
          }
        `shouldBe` Right
          ( Obligations
              [ owed "a" "1" SectionStatic [LicenseMIT] True False,
                owed "free" "1" SectionStatic [LicenseCC0] False False,
                owed "l" "1" SectionDynamic [LicenseLGPL21Only] True True,
                owed "s" "2" SectionShipped [LicenseGPL3Only] True True,
                OwedPart "e" "3" SectionEmbedded [LicenseMIT] Nothing [] (Owed True False) [] []
              ]
          )

    it "treats a package that is linked against but in the closure as a runtime part" $
      obligationsOf
        emptyManifest {manifestPackages = [static "l"]}
        noInputs
          { oweInputsClosure = [StorePath "/nix/store/h-l-1"],
            oweInputsLinked = Set.fromList [StorePath "/nix/store/h-l-1"]
          }
        `shouldBe` Right (Obligations [owed "l" "1" SectionDynamic [LicenseMIT] True False])

    it "finds the code a Haskell library vendors, and what each piece owes" $
      obligationsOf
        emptyManifest
          { manifestPackages = [static "a"],
            manifestParts =
              Map.fromList
                [ ( "a",
                    emptyPartOverride
                      { partOverrideLicenses = Just [LicenseMIT],
                        partOverrideCSources = Just (CSources False [VendoredCode "v" [LicenseMIT], VendoredCode "w" [LicenseCC0]]),
                        partOverrideReason = Just "Its C is all vendored."
                      }
                  )
                ]
          }
        noInputs {oweInputsCabalFiles = Map.fromList [(StorePath "/src/a", cabalFile "v/v.c")]}
        `shouldBe` Right
          ( Obligations
              [ (owed "a" "1" SectionStatic [LicenseMIT] True False)
                  { owedPartVendored = [OwedVendored "v" [LicenseMIT] True, OwedVendored "w" [LicenseCC0] False],
                    owedPartOverridden =
                      [ Overridden "licenses" (Just "Its C is all vendored."),
                        Overridden "cSources" (Just "Its C is all vendored.")
                      ]
                  }
              ]
          )

    it "applies an override of the licenses, which count as free, and of the obligations, saying why" $
      obligationsOf
        emptyManifest
          { manifestPackages = [package "s" "1" [PackageLicense (LicenseOther "unfree") False]],
            manifestParts =
              Map.fromList
                [ ( "s",
                    emptyPartOverride
                      { partOverrideLicenses = Just [LicenseGPL2Only],
                        partOverrideObligations = Just (ObligationsOverride Nothing (Just False) "The source is offered in writing."),
                        partOverrideReason = Just "Its library is GPL-2.0-only."
                      }
                  )
                ]
          }
        noInputs {oweInputsClosure = [StorePath "/nix/store/h-s-1"]}
        `shouldBe` Right
          ( Obligations
              [ (owed "s" "1" SectionShipped [LicenseGPL2Only] True False)
                  { owedPartOverridden =
                      [ Overridden "licenses" (Just "Its library is GPL-2.0-only."),
                        Overridden "obligations.source" (Just "The source is offered in writing.")
                      ]
                  }
              ]
          )

    it "takes what licensure knows where the user overrides nothing, and the user's override whole where they do" $
      obligationsOf
        emptyManifest
          { manifestPolicy = Policy [LicenseMIT] [],
            manifestPackages =
              [ package "k" "1" [PackageLicense (LicenseOther "unfree") False],
                package "u" "1" [PackageLicense (LicenseOther "unfree") False]
              ],
            manifestParts = Map.fromList [("u", emptyPartOverride {partOverrideLicenses = Just [LicenseGPL3Only]})],
            manifestKnown =
              Map.fromList
                [ ( "k",
                    emptyPartOverride
                      { partOverrideLicenses = Just [LicenseGPL2Only],
                        partOverrideReason = Just "k reason"
                      }
                  ),
                  ( "u",
                    emptyPartOverride
                      { partOverrideLicenses = Just [LicenseMIT],
                        partOverrideObligations = Just (ObligationsOverride (Just False) (Just False) "u reason")
                      }
                  )
                ]
          }
        noInputs {oweInputsClosure = [StorePath "/nix/store/h-k-1", StorePath "/nix/store/h-u-1"]}
        `shouldBe` Right
          ( Obligations
              [ (owed "k" "1" SectionShipped [LicenseGPL2Only] True True) {owedPartOverridden = [Overridden "licenses" (Just "k reason")]},
                (owed "u" "1" SectionShipped [LicenseGPL3Only] True True) {owedPartOverridden = [Overridden "licenses" Nothing]}
              ]
          )

    it "never reports what licensure knows as stale, nor its foreign sources of a library that compiles none or of a part that is not compiled in" $
      obligationsOf
        emptyManifest
          { manifestPackages =
              [ static "without-c",
                package "runtime" "1" [PackageLicense LicenseMIT True]
              ],
            manifestKnown =
              Map.fromList
                [ ("absent", emptyPartOverride {partOverrideLicenses = Just [LicenseMIT]}),
                  ("without-c", emptyPartOverride {partOverrideCSources = Just (CSources True [])}),
                  ("runtime", emptyPartOverride {partOverrideCSources = Just (CSources True [])})
                ]
          }
        noInputs {oweInputsClosure = [StorePath "/nix/store/h-runtime-1"]}
        `shouldBe` Right
          ( Obligations
              [ (owed "without-c" "1" SectionStatic [LicenseMIT] True False) {owedPartOverridden = [Overridden "cSources" Nothing]},
                owed "runtime" "1" SectionShipped [LicenseMIT] True False
              ]
          )

    it "takes the source of a package from another of the same name and version that only copies its outputs" $
      obligationsOf
        emptyManifest
          { manifestPackages =
              [ (package "s" "1" [PackageLicense LicenseGPL3Only True]) {packageSources = [StorePath "/src/s", StorePath "/patch/s"]},
                (package "s" "1" [PackageLicense LicenseGPL3Only True])
                  { packageSource = Nothing,
                    packageSources = [],
                    packageOutputs = [StorePath "/nix/store/h-more-s-1"]
                  }
              ]
          }
        noInputs {oweInputsClosure = [StorePath "/nix/store/h-s-1", StorePath "/nix/store/h-more-s-1"]}
        `shouldBe` Right (Obligations [(owed "s" "1" SectionShipped [LicenseGPL3Only] True True) {owedPartSources = [StorePath "/src/s", StorePath "/patch/s"]}])

    it "loads a package whose loaded output comes after one that is not" $
      obligationsOf
        emptyManifest {manifestPackages = [(package "l" "1" [PackageLicense LicenseMIT True]) {packageOutputs = [StorePath "/nix/store/h-l-1", StorePath "/nix/store/h-l-1-dev"]}]}
        noInputs
          { oweInputsClosure = [StorePath "/nix/store/h-l-1-dev", StorePath "/nix/store/h-l-1"],
            oweInputsLinked = Set.fromList [StorePath "/nix/store/h-l-1"]
          }
        `shouldBe` Right (Obligations [owed "l" "1" SectionDynamic [LicenseMIT] True False])

    it "reports every problem with what is compiled in" $
      obligationsOf
        emptyManifest
          { manifestPackages =
              [ (static "gpl") {packageLicenses = [PackageLicense LicenseGPL3Only True]},
                static "c",
                static "own",
                static "unclassified",
                static "unparseable",
                static "v"
              ],
            manifestParts =
              Map.fromList
                [ ("own", emptyPartOverride {partOverrideCSources = Just (CSources True [])}),
                  ("unclassified", emptyPartOverride {partOverrideCSources = Just (CSources False [])}),
                  ("v", emptyPartOverride {partOverrideCSources = Just (CSources False [VendoredCode "x" [LicenseGPL3Only]])}),
                  ("gone", emptyPartOverride {partOverrideLicenses = Just [LicenseMIT]})
                ],
            manifestExtraParts = [ExtraPart "lgpl" "1" [LicenseLGPL21Only] SectionEmbedded]
          }
        noInputs
          { oweInputsCabalFiles =
              Map.fromList
                [ (StorePath "/src/c", cabalFile "cbits/c.c"),
                  (StorePath "/src/unclassified", cabalFile "cbits/u.c"),
                  (StorePath "/src/unparseable", "\255"),
                  (StorePath "/src/v", cabalFile "cbits/v.c")
                ]
          }
        `shouldBe` Left
          [ OweProblemNotAllowedStatic "gpl" [LicenseGPL3Only],
            OweProblemUnclassifiedCSources "c" ["cbits/c.c"],
            OweProblemCSourcesWithoutC "own",
            OweProblemUnclassifiedCSources "unclassified" ["cbits/u.c"],
            OweProblemUnparseableCabalFile "unparseable",
            OweProblemVendoredNotAllowed "v" "x" [LicenseGPL3Only],
            OweProblemNotAllowedStatic "lgpl" [LicenseLGPL21Only],
            OweProblemStale "gone"
          ]

    it "reports every problem with the runtime closure" $
      obligationsOf
        emptyManifest
          { manifestPackages =
              [ package "gpl" "1" [PackageLicense LicenseGPL3Only True],
                package "unfree" "1" [PackageLicense (LicenseOther "unfree") False],
                package "twice" "1" [PackageLicense LicenseMIT True],
                package "twice" "2" [PackageLicense LicenseMIT True]
              ],
            manifestParts = Map.fromList [("gpl", emptyPartOverride {partOverrideCSources = Just (CSources True [])})]
          }
        noInputs
          { oweInputsClosure = [StorePath "/nix/store/h-gpl-1", StorePath "/nix/store/h-unfree-1", StorePath "/nix/store/h-twice-1", StorePath "/nix/store/h-twice-2", StorePath "/nix/store/h-unknown-1"],
            oweInputsLinked = Set.fromList [StorePath "/nix/store/h-gpl-1", StorePath "/nix/store/h-twice-1", StorePath "/nix/store/h-twice-2"]
          }
        `shouldBe` Left
          [ OweProblemNotAllowed "gpl" [LicenseGPL3Only],
            OweProblemUnfree "unfree" [LicenseOther "unfree"],
            OweProblemUnknownPath (StorePath "/nix/store/h-unknown-1"),
            OweProblemStaleCSources "gpl",
            OweProblemDuplicateName SectionDynamic "twice"
          ]

    it "reports a policy that accepts a license asking for its source for what is compiled in, and opaque dependencies" $
      obligationsOf
        emptyManifest
          { manifestPolicy = Policy [LicenseMIT, LicenseLGPL21Only, LicenseGPL2Only] [],
            manifestOpaque = ["rusty"]
          }
        noInputs
        `shouldBe` Left [OweProblemStaticAsksForSource LicenseLGPL21Only, OweProblemStaticAsksForSource LicenseGPL2Only, OweProblemOpaque "rusty"]

    it "finds no part in a package that nothing links against and that is not in the closure, nor in one of ours" $
      obligationsOf
        emptyManifest
          { manifestPackages =
              [ package "build-tool" "1" [PackageLicense LicenseGPL3Only True],
                (static "our-library")
                  { packageOurs = True,
                    packageLicenses = []
                  }
              ]
          }
        noInputs
        `shouldBe` Right (Obligations [])

    it "merges packages of the same name and version, loaded if either is" $
      obligationsOf
        emptyManifest
          { manifestPolicy = Policy [LicenseMIT] [LicenseLGPL21Only],
            manifestPackages =
              [ (package "l" "1" [PackageLicense LicenseLGPL21Only True]) {packageSources = [StorePath "/src/l"]},
                (package "l" "1" [PackageLicense LicenseLGPL21Only True])
                  { packageSource = Nothing,
                    packageSources = [StorePath "/patch/l"],
                    packageOutputs = [StorePath "/nix/store/h-l-1-lib"]
                  }
              ]
          }
        noInputs
          { oweInputsClosure = [StorePath "/nix/store/h-l-1", StorePath "/nix/store/h-l-1-lib"],
            oweInputsLinked = Set.fromList [StorePath "/nix/store/h-l-1-lib"]
          }
        `shouldBe` Right (Obligations [(owed "l" "1" SectionDynamic [LicenseLGPL21Only] True True) {owedPartSources = [StorePath "/src/l", StorePath "/patch/l"]}])

    it "loads a merged package if only the earlier one is loaded" $
      obligationsOf
        emptyManifest
          { manifestPackages =
              [ package "l" "1" [PackageLicense LicenseMIT True],
                (package "l" "1" [PackageLicense LicenseMIT True]) {packageOutputs = [StorePath "/nix/store/h-l-1-doc"]}
              ]
          }
        noInputs
          { oweInputsClosure = [StorePath "/nix/store/h-l-1", StorePath "/nix/store/h-l-1-doc"],
            oweInputsLinked = Set.fromList [StorePath "/nix/store/h-l-1"]
          }
        `shouldBe` Right (Obligations [owed "l" "1" SectionDynamic [LicenseMIT] True False])

    it "owes the source of a shipped part only where its licenses ask for it" $
      obligationsOf
        emptyManifest {manifestPackages = [package "s" "1" [PackageLicense LicenseMIT True]]}
        noInputs {oweInputsClosure = [StorePath "/nix/store/h-s-1"]}
        `shouldBe` Right (Obligations [owed "s" "1" SectionShipped [LicenseMIT] True False])

    it "holds every extra part to the policy for how it is used" $ do
      obligationsOf
        emptyManifest
          { manifestPolicy = Policy [LicenseMIT, LicenseCC0] [LicenseLGPL21Only],
            manifestExtraParts =
              [ ExtraPart "s" "1" [LicenseMIT] SectionStatic,
                ExtraPart "d" "1" [LicenseLGPL21Only] SectionDynamic,
                ExtraPart "sh" "1" [LicenseGPL3Only] SectionShipped,
                ExtraPart "e" "1" [LicenseMIT] SectionEmbedded
              ],
            manifestParts = Map.fromList [("s", emptyPartOverride {partOverrideObligations = Just (ObligationsOverride (Just False) Nothing "Shown elsewhere.")})]
          }
        noInputs
        `shouldBe` Right
          ( Obligations
              [ OwedPart "s" "1" SectionStatic [LicenseMIT] Nothing [] (Owed False False) [] [Overridden "obligations.notice" (Just "Shown elsewhere.")],
                OwedPart "d" "1" SectionDynamic [LicenseLGPL21Only] Nothing [] (Owed True True) [] [],
                OwedPart "sh" "1" SectionShipped [LicenseGPL3Only] Nothing [] (Owed True True) [] [],
                OwedPart "e" "1" SectionEmbedded [LicenseMIT] Nothing [] (Owed True False) [] []
              ]
          )
      obligationsOf
        emptyManifest
          { manifestExtraParts =
              [ ExtraPart "s" "1" [LicenseGPL3Only] SectionStatic,
                ExtraPart "d" "1" [LicenseGPL3Only] SectionDynamic,
                ExtraPart "sh" "1" [] SectionShipped,
                ExtraPart "e" "1" [LicenseGPL3Only] SectionEmbedded
              ]
          }
        noInputs
        `shouldBe` Left
          [ OweProblemNotAllowedStatic "s" [LicenseGPL3Only],
            OweProblemNotAllowed "d" [LicenseGPL3Only],
            OweProblemUnfree "sh" [],
            OweProblemNotAllowedStatic "e" [LicenseGPL3Only]
          ]

    it "refuses what is compiled in under no license at all" $
      obligationsOf
        emptyManifest {manifestPackages = [(static "a") {packageLicenses = []}]}
        noInputs
        `shouldBe` Left [OweProblemNotAllowedStatic "a" []]

    it "reports a name more than one static part has" $
      obligationsOf
        emptyManifest
          { manifestPackages =
              [ static "a",
                (static "a")
                  { packageVersion = "2",
                    packageOutputs = [StorePath "/nix/store/h-a-2"]
                  }
              ]
          }
        noInputs
        `shouldBe` Left [OweProblemDuplicateName SectionStatic "a"]

    it "keeps an override of an extra part, and reports one of nothing once" $
      obligationsOf
        emptyManifest
          { manifestExtraParts = [ExtraPart "e" "1" [LicenseCC0] SectionEmbedded],
            manifestParts =
              Map.fromList
                [ ("e", emptyPartOverride {partOverrideLicenses = Just [LicenseMIT]}),
                  ("nothing", emptyPartOverride {partOverrideCSources = Just (CSources True [])})
                ]
          }
        noInputs
        `shouldBe` Left [OweProblemStale "nothing"]

    it "accepts a loaded package under a license accepted only for what is loaded, but not a compiled one" $
      obligationsOf
        emptyManifest
          { manifestPolicy = Policy [LicenseMIT] [LicenseLGPL21Only],
            manifestPackages =
              [ package "l" "1" [PackageLicense LicenseLGPL21Only True],
                (static "c") {packageLicenses = [PackageLicense LicenseLGPL21Only True]}
              ]
          }
        noInputs
          { oweInputsClosure = [StorePath "/nix/store/h-l-1"],
            oweInputsLinked = Set.fromList [StorePath "/nix/store/h-l-1"]
          }
        `shouldBe` Left [OweProblemNotAllowedStatic "c" [LicenseLGPL21Only]]

    it "reports a problem once however many outputs share it" $
      obligationsOf
        emptyManifest {manifestPackages = [(package "u" "1" [PackageLicense (LicenseOther "unfree") False]) {packageOutputs = [StorePath "/nix/store/h-u-1", StorePath "/nix/store/h-u-1-bin"]}]}
        noInputs {oweInputsClosure = [StorePath "/nix/store/h-u-1", StorePath "/nix/store/h-u-1-bin"]}
        `shouldBe` Left [OweProblemUnfree "u" [LicenseOther "unfree"]]

  describe "renderOweProblem" $
    it "says what to do about every problem" $
      pureGoldenStringFile "test_resources/owe-problems.txt" $
        unlines $
          map
            renderOweProblem
            [ OweProblemStaticAsksForSource LicenseLGPL21Only,
              OweProblemOpaque "a",
              OweProblemNotAllowed "a" [LicenseGPL3Only, LicenseMIT],
              OweProblemNotAllowed "a" [],
              OweProblemNotAllowedStatic "a" [LicenseLGPL21Only],
              OweProblemUnfree "a" [LicenseOther "unfree"],
              OweProblemUnknownPath (StorePath "/nix/store/h-a-1"),
              OweProblemUnparseableCabalFile "a",
              OweProblemUnclassifiedCSources "a" ["cbits/a.c", "cbits/b.c"],
              OweProblemCSourcesWithoutC "a",
              OweProblemVendoredNotAllowed "a" "v" [LicenseGPL3Only],
              OweProblemStale "a",
              OweProblemStaleCSources "a",
              OweProblemDuplicateName SectionStatic "a",
              OweProblemDuplicateName SectionDynamic "a",
              OweProblemDuplicateName SectionShipped "a",
              OweProblemDuplicateName SectionEmbedded "a"
            ]
