{-# LANGUAGE OverloadedStrings #-}

module Licensure.OweSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as Text
import Licensure
import Licensure.Manifest
import Licensure.Obligation
import Licensure.Obligations
import Licensure.Owe
import Licensure.Policy
import Licensure.TestUtils
import Test.Syd

spec :: Spec
spec = do
  describe "obligationsOf" $ do
    let noInputs =
          OweInputs
            { oweInputsClosure = [],
              oweInputsLinked = Set.empty,
              oweInputsShared = Set.empty,
              oweInputsStatic = Set.empty,
              oweInputsForeignSources = Map.empty,
              oweInputsRootFiles = Map.empty
            }
    -- A Haskell library of the given name, version and licenses, with one
    -- output and one source, both named for it.
    let package name version licenses =
          Package
            { packageKey = Text.concat ["/drv/", name, "-", version],
              packageName = name,
              packageLinksAgainst = [],
              packagePropagates = [],
              packageCompiledInWith = [],
              packageBuiltWith = [],
              packageVersion = version,
              packageLicenses = licenses,
              packageSource = Just (StorePath (Text.concat ["/src/", name])),
              packageSources = [StorePath (Text.concat ["/src/", name])],
              packageModified = ModifiedUnpatched,
              packageOutputs = [Output "out" (StorePath (Text.concat ["/nix/store/h-", name, "-", version]))],
              packageLinkedIn = False,
              packageOurs = False,
              packageDistributed = False,
              packageKind = PackageKindHaskell,
              packageCompiler = Nothing,
              packageDirect = False
            }
    let static name = (package name "1" [ExpressionLeaf (PackageLicense LicenseMIT True)]) {packageLinkedIn = True}
    -- A library that is no Haskell library, with what it holds declared.
    let cLibrary name = (package name "1" [ExpressionLeaf (PackageLicense LicenseMIT True)]) {packageKind = PackageKindNix}
    let declaredNone = emptyPartOverride {partOverrideVendored = Just (VendoredDeclaration [] "Looked through.")}
    -- Inputs in which every Haskell library of the manifest compiles nothing
    -- but Haskell, and every package holds a static archive, unless the inputs
    -- say otherwise.
    let withSources manifest inputs =
          inputs
            { oweInputsForeignSources =
                Map.union
                  (oweInputsForeignSources inputs)
                  (Map.fromList [(source, ForeignSourceFiles []) | p <- manifestPackages manifest, packageKind p == PackageKindHaskell, Just source <- [packageSource p]]),
              oweInputsStatic = Set.union (oweInputsStatic inputs) (Set.fromList [outputPath output | p <- manifestPackages manifest, output <- packageOutputs p])
            }
    let run manifest inputs = obligationsOf manifest (withSources manifest inputs)
    -- What licensure owes for a part found by the walk, used the given way,
    -- with nothing overridden, where it owes the one audience of the default
    -- policy only a notice, its source, or both.
    let owed name version use licenses notice source =
          OwedPart
            { owedPartName = name,
              owedPartVersion = version,
              owedPartUse = use,
              owedPartLicenses = licenses,
              owedPartChosenFrom = Nothing,
              owedPartSource = Just (StorePath (Text.concat ["/src/", name])),
              owedPartSources = [StorePath (Text.concat ["/src/", name])],
              owedPartOwed = Owed notice source,
              owedPartOwedTo = case [obligation | (True, obligation) <- [(notice, ObligationNotice), (source, ObligationSource)]] of
                [] -> Map.empty
                obligations -> Map.singleton "recipients" obligations,
              owedPartVendored = [],
              owedPartOverridden = []
            }

    it "takes nothing for compiled in that holds no static archive, though it is linked against" $
      obligationsOf
        emptyManifest
          { manifestPackages =
              [ (static "shared-only") {packageDirect = True},
                static "also-shared-only"
              ]
          }
        noInputs {oweInputsForeignSources = Map.fromList [(StorePath "/src/shared-only", ForeignSourceFiles []), (StorePath "/src/also-shared-only", ForeignSourceFiles [])]}
        `shouldBe` Left [OweProblemUnused "shared-only"]

    it "owes nothing for nothing" $
      run emptyManifest noInputs `shouldBe` Right (Obligations [])

    it "finds every static, dynamic, shipped and extra part, and what each owes" $
      run
        emptyManifest
          { manifestPackages =
              [ static "a",
                (static "free") {packageLicenses = [ExpressionLeaf (PackageLicense LicenseCC0 True)]},
                package "l" "1" [ExpressionLeaf (PackageLicense LicenseLGPL21Only True)],
                package "s" "2" [ExpressionLeaf (PackageLicense LicenseGPL3Only True)],
                (package "ours" "1" []) {packageOurs = True}
              ],
            manifestExtraParts = [ExtraPart "e" "3" [LicenseMIT] SectionEmbedded],
            manifestCopyrightHeld = Map.fromList [("ours", "Its author wrote all of it.")]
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
                OwedPart "e" "3" SectionEmbedded [LicenseMIT] Nothing Nothing [] (Owed True False) (Map.singleton "recipients" [ObligationNotice]) [] []
              ]
          )

    it "ships a part in the closure that holds a shared library but that nothing distributed links against or loads" $
      obligationsOf
        emptyManifest
          { manifestPackages = [package "gpl" "1" [ExpressionLeaf (PackageLicense LicenseGPL3Only True)]]
          }
        noInputs
          { oweInputsClosure = [StorePath "/nix/store/h-gpl-1"],
            oweInputsShared = Set.fromList [StorePath "/nix/store/h-gpl-1"],
            oweInputsForeignSources = Map.fromList [(StorePath "/src/gpl", ForeignSourceFiles [])]
          }
        `shouldBe` Right (Obligations [owed "gpl" "1" SectionShipped [LicenseGPL3Only] True True])

    it "asks how a package is used that is linked against and in the closure without being loaded, saying whether it can be loaded with dlopen" $
      run
        emptyManifest {manifestPackages = [static "both", static "both-shared"]}
        noInputs
          { oweInputsClosure = [StorePath "/nix/store/h-both-1", StorePath "/nix/store/h-both-shared-1"],
            oweInputsShared = Set.fromList [StorePath "/nix/store/h-both-shared-1"]
          }
        `shouldBe` Left [OweProblemUndecided "both" SharedLibrariesNone, OweProblemUndecided "both-shared" SharedLibrariesHeld]

    it "takes a package that is linked against and in the closure without being loaded, and holds no static archive, for shipped, or for loaded where it holds a shared library" $
      obligationsOf
        emptyManifest {manifestPackages = [static "shipped", static "shared"]}
        noInputs
          { oweInputsClosure = [StorePath "/nix/store/h-shipped-1", StorePath "/nix/store/h-shared-1"],
            oweInputsShared = Set.fromList [StorePath "/nix/store/h-shared-1"],
            oweInputsForeignSources = Map.fromList [(StorePath "/src/shipped", ForeignSourceFiles []), (StorePath "/src/shared", ForeignSourceFiles [])]
          }
        `shouldBe` Right
          ( Obligations
              [ owed "shared" "1" SectionDynamic [LicenseMIT] True False,
                owed "shipped" "1" SectionShipped [LicenseMIT] True False
              ]
          )

    it "loads a package that is linked against, in the closure and loaded" $
      run
        emptyManifest {manifestPackages = [static "l"]}
        noInputs
          { oweInputsClosure = [StorePath "/nix/store/h-l-1"],
            oweInputsLinked = Set.fromList [StorePath "/nix/store/h-l-1"]
          }
        `shouldBe` Right (Obligations [owed "l" "1" SectionDynamic [LicenseMIT] True False])

    it "asks how a package is used that what is distributed is built with directly but that is found nowhere in it" $
      run
        emptyManifest
          { manifestPackages =
              [ (package "compiler" "1" [ExpressionLeaf (PackageLicense LicenseMIT True)]) {packageDirect = True},
                package "dependency-of-a-tool" "1" [ExpressionLeaf (PackageLicense LicenseMIT True)]
              ]
          }
        noInputs
        `shouldBe` Left [OweProblemUnused "compiler"]

    it "takes what licensure knows about the use of a package it cannot decide, but not over what it derives, nor for what nothing distributed is built with" $
      run
        emptyManifest
          { manifestPackages =
              [ (cLibrary "compiler") {packageDirect = True},
                (package "tool" "1" [ExpressionLeaf (PackageLicense LicenseMIT True)]) {packageDirect = True},
                static "both",
                static "both-loaded",
                package "shipped" "1" [ExpressionLeaf (PackageLicense LicenseMIT True)],
                package "loaded" "1" [ExpressionLeaf (PackageLicense LicenseMIT True)],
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
              [ (owed "compiler" "1" SectionStatic [LicenseMIT] True False)
                  { owedPartOverridden =
                      [ Overridden "vendored" (Just "Looked through."),
                        Overridden "use" (Just "Its runtime is compiled in.")
                      ]
                  },
                (owed "both-loaded" "1" SectionDynamic [LicenseMIT] True False) {owedPartOverridden = [Overridden "use" (Just "It is loaded with dlopen.")]},
                (owed "loaded" "1" SectionDynamic [LicenseMIT] True False) {owedPartOverridden = [Overridden "use" (Just "Not wrong.")]},
                (owed "both" "1" SectionShipped [LicenseMIT] True False) {owedPartOverridden = [Overridden "use" (Just "It is only shipped.")]},
                (owed "shipped" "1" SectionShipped [LicenseMIT] True False) {owedPartOverridden = [Overridden "use" (Just "Not wrong either.")]}
              ]
          )

    it "asks what code of other projects a part that is no Haskell library holds, and lists what is declared" $
      run
        emptyManifest
          { manifestPackages =
              [ (cLibrary "undeclared") {packageLinkedIn = True},
                (cLibrary "declared") {packageLinkedIn = True},
                cLibrary "loaded"
              ],
            manifestParts =
              Map.fromList
                [ ("declared", emptyPartOverride {partOverrideVendored = Just (VendoredDeclaration [VendoredCode "v" [LicenseCC0]] "Its third_party holds v.")}),
                  ("loaded", emptyPartOverride {partOverrideVendored = Just (VendoredDeclaration [VendoredCode "w" [LicenseLGPL21Only], VendoredCode "x" [LicenseGPL3Only]] "Its lib holds w and x.")})
                ]
          }
        noInputs
          { oweInputsClosure = [StorePath "/nix/store/h-loaded-1"],
            oweInputsLinked = Set.fromList [StorePath "/nix/store/h-loaded-1"]
          }
        `shouldBe` Left
          [ OweProblemUnmet "loaded" (Just "x") "recipients" (ObligationCombinedUnder LicenseGPL3Only) UnmetOurWorkIncompatible,
            OweProblemVendoredUndeclared "undeclared"
          ]

    it "asks the code of others a part holds to name its licenses" $
      run
        emptyManifest
          { manifestPackages = [cLibrary "shipped"],
            manifestParts =
              Map.fromList
                [("shipped", emptyPartOverride {partOverrideVendored = Just (VendoredDeclaration [VendoredCode "nameless" []] "Its lib holds it.")})]
          }
        noInputs {oweInputsClosure = [StorePath "/nix/store/h-shipped-1"]}
        `shouldBe` Left [OweProblemVendoredUnlicensed "shipped" "nameless"]

    it "owes the source of a part for the code of other projects it holds, if their licenses ask for it" $
      run
        emptyManifest
          { manifestPackages = [cLibrary "loaded"],
            manifestParts =
              Map.fromList
                [("loaded", emptyPartOverride {partOverrideVendored = Just (VendoredDeclaration [VendoredCode "l" [LicenseLGPL21Only]] "Its lib holds l.")})]
          }
        noInputs
          { oweInputsClosure = [StorePath "/nix/store/h-loaded-1"],
            oweInputsLinked = Set.fromList [StorePath "/nix/store/h-loaded-1"]
          }
        `shouldBe` Right
          ( Obligations
              [ (owed "loaded" "1" SectionDynamic [LicenseMIT] True True)
                  { owedPartOwedTo = Map.singleton "recipients" [ObligationNotice],
                    owedPartVendored = [OwedVendored "l" [LicenseLGPL21Only] True (Map.singleton "recipients" [ObligationNotice, ObligationSource])],
                    owedPartOverridden = [Overridden "vendored" (Just "Its lib holds l.")]
                  }
              ]
          )

    it "hands on the code of others a shipped part holds as it is, whatever its licenses, and owes its source if they ask for it" $
      run
        emptyManifest
          { manifestPackages = [cLibrary "shipped"],
            manifestParts =
              Map.fromList
                [("shipped", emptyPartOverride {partOverrideVendored = Just (VendoredDeclaration [VendoredCode "g" [LicenseGPL3Only]] "Its lib holds g.")})]
          }
        noInputs {oweInputsClosure = [StorePath "/nix/store/h-shipped-1"]}
        `shouldBe` Right
          ( Obligations
              [ (owed "shipped" "1" SectionShipped [LicenseMIT] True True)
                  { owedPartOwedTo = Map.singleton "recipients" [ObligationNotice],
                    owedPartVendored = [OwedVendored "g" [LicenseGPL3Only] True (Map.singleton "recipients" [ObligationNotice, ObligationSource])],
                    owedPartOverridden = [Overridden "vendored" (Just "Its lib holds g.")]
                  }
              ]
          )

    it "lists the code of other projects that is declared, with what each owes" $
      run
        emptyManifest
          { manifestPackages = [(cLibrary "declared") {packageLinkedIn = True}],
            manifestParts = Map.fromList [("declared", emptyPartOverride {partOverrideVendored = Just (VendoredDeclaration [VendoredCode "v" [LicenseCC0], VendoredCode "w" [LicenseMIT]] "Its third_party holds v and w.")})]
          }
        noInputs
        `shouldBe` Right
          ( Obligations
              [ (owed "declared" "1" SectionStatic [LicenseMIT] True False)
                  { owedPartVendored = [OwedVendored "v" [LicenseCC0] False Map.empty, OwedVendored "w" [LicenseMIT] True (Map.singleton "recipients" [ObligationNotice])],
                    owedPartOverridden = [Overridden "vendored" (Just "Its third_party holds v and w.")]
                  }
              ]
          )

    it "classifies every foreign file of a Haskell library by the most specific path, and lists the code of other projects among them, but not what is never compiled" $
      run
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
                                [ VendoredSources "v" [LicenseMIT] ["cbits/v/"],
                                  VendoredSources "w" [LicenseCC0] ["cbits/w.c"]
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
              [ (owed "a" "1" SectionStatic [LicenseMIT] True False)
                  { owedPartVendored = [OwedVendored "v" [LicenseMIT] True (Map.singleton "recipients" [ObligationNotice]), OwedVendored "w" [LicenseCC0] False Map.empty],
                    owedPartOverridden = [Overridden "cSources" (Just "Some of its C is vendored.")]
                  }
              ]
          )

    it "classifies every foreign file of a source by ./, less specifically than by any other path, even of one letter" $
      run
        emptyManifest
          { manifestPackages = [static "a"],
            manifestParts =
              Map.fromList
                [ ( "a",
                    emptyPartOverride
                      { partOverrideCSources = Just (CSources ["./"] [VendoredSources "v" [LicenseMIT] ["v"]] []),
                        partOverrideReason = Just "All of its C is its own, but v."
                      }
                  )
                ]
          }
        noInputs {oweInputsForeignSources = Map.fromList [(StorePath "/src/a", ForeignSourceFiles ["a.c", "sub/b.h", "v"])]}
        `shouldBe` Right
          ( Obligations
              [ (owed "a" "1" SectionStatic [LicenseMIT] True False)
                  { owedPartVendored = [OwedVendored "v" [LicenseMIT] True (Map.singleton "recipients" [ObligationNotice])],
                    owedPartOverridden = [Overridden "cSources" (Just "All of its C is its own, but v.")]
                  }
              ]
          )

    it "reports every foreign file classified never or twice as specifically, every path of the user's that classifies nothing, and every source it cannot read" $
      run
        emptyManifest
          { manifestPackages =
              [ static "a",
                (static "no-source") {packageSource = Nothing},
                static "no-cabal",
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
                                [VendoredSources "v" [LicenseMIT] ["cbits/v.c", "cbits/x/x.c", "twice.c"]]
                                []
                            )
                      }
                  ),
                  ("unparseable", emptyPartOverride {partOverrideCSources = Just (CSources ["c.c"] [] [])})
                ],
            manifestKnown = Map.fromList [("unparseable-known", emptyPartOverride {partOverrideCSources = Just (CSources ["c.c"] [] [])})]
          }
        noInputs
          { oweInputsForeignSources =
              Map.fromList
                [ (StorePath "/src/a", ForeignSourceFiles ["cbits/own.c", "cbits/v.c", "cbits/x/x.c", "other.c", "twice.c"]),
                  (StorePath "/src/no-cabal", ForeignSourceNoCabalFile),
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
            OweProblemNoForeignSource "no-source",
            OweProblemSeveralCabalFiles "several" ["a.cabal", "b.cabal"],
            OweProblemUnparseableCabalFile "unparseable-known"
          ]

    it "reports a classification of a library that compiles nothing foreign, unless licensure knows it" $
      run
        emptyManifest
          { manifestPackages = [static "user", static "known"],
            manifestParts = Map.fromList [("user", emptyPartOverride {partOverrideCSources = Just (CSources ["c.c"] [] [])})],
            manifestKnown = Map.fromList [("known", emptyPartOverride {partOverrideCSources = Just (CSources ["c.c"] [VendoredSources "v" [LicenseMIT] ["v/"]] [])})]
          }
        noInputs
        `shouldBe` Left [OweProblemCSourcesWithoutC "user"]

    it "lists only the code of other projects that licensure knows of and that a library compiles" $
      run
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
                                [ VendoredSources "v" [LicenseMIT] ["v/"],
                                  VendoredSources "gone" [LicenseMIT] ["gone/"]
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
              [ (owed "known" "1" SectionStatic [LicenseMIT] True False)
                  { owedPartVendored = [OwedVendored "v" [LicenseMIT] True (Map.singleton "recipients" [ObligationNotice])],
                    owedPartOverridden = [Overridden "cSources" Nothing]
                  }
              ]
          )

    it "lists a library whose copyright is held for the code of other projects it compiles, owing nothing for itself, and nothing for one that compiles none" $
      run
        emptyManifest
          { manifestPackages =
              [ (static "ours")
                  { packageOurs = True,
                    packageLicenses = [ExpressionLeaf (PackageLicense LicenseBSD3Clause True), ExpressionLeaf (PackageLicense LicenseISC True)]
                  },
                (package "distributed" "1" [])
                  { packageDistributed = True,
                    packageOurs = True
                  },
                (package "distributed-known" "1" [])
                  { packageDistributed = True,
                    packageOurs = True
                  },
                (static "plain") {packageOurs = True},
                (package "unused" "1" []) {packageOurs = True},
                (cLibrary "ours-c")
                  { packageOurs = True,
                    packageLinkedIn = True
                  }
              ],
            manifestParts =
              Map.fromList
                [ ("ours", emptyPartOverride {partOverrideCSources = Just (CSources ["own.c"] [VendoredSources "v" [LicenseMIT] ["v.c"]] [])}),
                  ("distributed", emptyPartOverride {partOverrideCSources = Just (CSources ["own.c"] [] [])}),
                  ("unused", emptyPartOverride {partOverrideCSources = Just (CSources [] [VendoredSources "u" [LicenseMIT] ["u.c"]] [])}),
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
              [ (owed "ours" "1" SectionStatic [LicenseBSD3Clause, LicenseISC] False False)
                  { owedPartVendored = [OwedVendored "v" [LicenseMIT] True (Map.singleton "recipients" [ObligationNotice])],
                    owedPartOverridden = [Overridden "cSources" Nothing]
                  }
              ]
          )

    it "holds the code of other projects a library whose copyright is held compiles to what its licenses ask of what it is compiled into" $
      run
        emptyManifest
          { manifestCopyrightHeld = Map.fromList [(name, "Its author wrote all of it.") | name <- ["ours", "also-ours"]],
            manifestPackages =
              [ (static "ours") {packageOurs = True},
                (static "also-ours") {packageOurs = True}
              ],
            manifestParts =
              Map.fromList
                [ ("ours", emptyPartOverride {partOverrideCSources = Just (CSources [] [VendoredSources "m" [LicenseMIT] ["m.c"]] [])}),
                  ("also-ours", emptyPartOverride {partOverrideCSources = Just (CSources [] [VendoredSources "g" [LicenseGPL3Only] ["g.c"]] [])})
                ]
          }
        noInputs
          { oweInputsForeignSources =
              Map.fromList
                [ (StorePath "/src/ours", ForeignSourceFiles ["m.c"]),
                  (StorePath "/src/also-ours", ForeignSourceFiles ["g.c"])
                ]
          }
        `shouldBe` Left [OweProblemUnmet "also-ours" (Just "g") "recipients" (ObligationCombinedUnder LicenseGPL3Only) UnmetWithoutOwnSource]

    it "lists a distributed package that isOurs does not claim as shipped, whatever loads it" $
      run
        emptyManifest
          { manifestPackages =
              [ (package "git" "1" [ExpressionLeaf (PackageLicense LicenseGPL3Only True)])
                  { packageDistributed = True,
                    packageLinkedIn = True
                  }
              ]
          }
        noInputs
          { oweInputsClosure = [StorePath "/nix/store/h-git-1"],
            oweInputsLinked = Set.fromList [StorePath "/nix/store/h-git-1"]
          }
        `shouldBe` Right (Obligations [owed "git" "1" SectionShipped [LicenseGPL3Only] True True])

    it "finds the code a Haskell library vendors, and records the overrides of its licenses" $
      run
        emptyManifest
          { manifestPackages = [static "a"],
            manifestParts =
              Map.fromList
                [ ( "a",
                    emptyPartOverride
                      { partOverrideLicenses = Just [LicenseMIT],
                        partOverrideCSources = Just (CSources [] [VendoredSources "v" [LicenseMIT] ["v/"], VendoredSources "w" [LicenseCC0] ["w/"]] []),
                        partOverrideReason = Just "Its C is all vendored."
                      }
                  )
                ]
          }
        noInputs {oweInputsForeignSources = Map.fromList [(StorePath "/src/a", ForeignSourceFiles ["v/v.c", "w/w.c"])]}
        `shouldBe` Right
          ( Obligations
              [ (owed "a" "1" SectionStatic [LicenseMIT] True False)
                  { owedPartVendored = [OwedVendored "v" [LicenseMIT] True (Map.singleton "recipients" [ObligationNotice]), OwedVendored "w" [LicenseCC0] False Map.empty],
                    owedPartOverridden =
                      [ Overridden "licenses" (Just "Its C is all vendored."),
                        Overridden "cSources" (Just "Its C is all vendored.")
                      ]
                  }
              ]
          )

    it "applies an override of the licenses, which count as free, and of the obligations, saying why" $
      run
        emptyManifest
          { manifestPackages = [package "s" "1" [ExpressionLeaf (PackageLicense (LicenseOther "unfree") False)]],
            manifestParts =
              Map.fromList
                [ ( "s",
                    emptyPartOverride
                      { partOverrideLicenses = Just [LicenseGPL2Only],
                        partOverrideObligations = Just (ObligationsOverride Nothing (Just False) Nothing "The source is offered in writing."),
                        partOverrideReason = Just "Its library is GPL-2.0-only."
                      }
                  )
                ]
          }
        noInputs {oweInputsClosure = [StorePath "/nix/store/h-s-1"]}
        `shouldBe` Right
          ( Obligations
              [ (owed "s" "1" SectionShipped [LicenseGPL2Only] True False)
                  { owedPartOwedTo = Map.singleton "recipients" [ObligationNotice],
                    owedPartOverridden =
                      [ Overridden "licenses" (Just "Its library is GPL-2.0-only."),
                        Overridden "obligations.source" (Just "The source is offered in writing.")
                      ]
                  }
              ]
          )

    it "applies an override only to the versions and outputs it is about" $
      run
        emptyManifest
          { manifestPackages =
              [ package "versioned" "1" [ExpressionLeaf (PackageLicense (LicenseOther "unfree-v1") False)],
                package "versioned" "2" [ExpressionLeaf (PackageLicense (LicenseOther "unfree-v2") False)],
                (package "library" "1" [ExpressionLeaf (PackageLicense (LicenseOther "unfree-l1") False)])
                  { packageOutputs =
                      [ Output "out" (StorePath "/nix/store/h-library-1"),
                        Output "bin" (StorePath "/nix/store/h-library-1-bin")
                      ]
                  },
                (package "library" "2" [ExpressionLeaf (PackageLicense (LicenseOther "unfree-l2") False)])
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
                        partOverrideLicenses = Just [LicenseMIT]
                      }
                  ),
                  ( "library",
                    emptyPartOverride
                      { partOverrideOnlyOutputs = Just ["out"],
                        partOverrideLicenses = Just [LicenseMIT]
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
          [ OweProblemUnfree "library" [LicenseOther "unfree-l2"],
            OweProblemUnfree "versioned" [LicenseOther "unfree-v2"]
          ]

    it "reports an override of the user's that is about no version or output found" $
      run
        emptyManifest
          { manifestPackages = [package "s" "1" [ExpressionLeaf (PackageLicense (LicenseOther "unfree") False)]],
            manifestParts =
              Map.fromList
                [ ( "s",
                    emptyPartOverride
                      { partOverrideVersions = Just ["2"],
                        partOverrideLicenses = Just [LicenseMIT]
                      }
                  ),
                  ( "e",
                    emptyPartOverride
                      { partOverrideVersions = Just ["1"],
                        partOverrideLicenses = Just [LicenseMIT]
                      }
                  ),
                  ("f", emptyPartOverride {partOverrideVersions = Just ["2"]})
                ],
            manifestExtraParts = [ExtraPart "e" "1" [LicenseMIT] SectionEmbedded, ExtraPart "f" "1" [LicenseMIT] SectionEmbedded]
          }
        noInputs {oweInputsClosure = [StorePath "/nix/store/h-s-1"]}
        `shouldBe` Left [OweProblemUnfree "s" [LicenseOther "unfree"], OweProblemStale "f", OweProblemStale "s"]

    it "takes what licensure knows where the user overrides nothing, and the user's override whole where they do" $
      run
        emptyManifest
          { manifestPackages =
              [ package "k" "1" [ExpressionLeaf (PackageLicense (LicenseOther "unfree") False)],
                package "u" "1" [ExpressionLeaf (PackageLicense (LicenseOther "unfree") False)]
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
                        partOverrideObligations = Just (ObligationsOverride (Just False) (Just False) Nothing "u reason")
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

    it "never reports what licensure knows as stale" $
      run
        emptyManifest
          { manifestPackages = [package "runtime" "1" [ExpressionLeaf (PackageLicense LicenseMIT True)]],
            manifestKnown =
              Map.fromList
                [ ("absent", emptyPartOverride {partOverrideLicenses = Just [LicenseMIT]}),
                  ("runtime", emptyPartOverride {partOverrideCSources = Just (CSources [] [] [])})
                ]
          }
        noInputs {oweInputsClosure = [StorePath "/nix/store/h-runtime-1"]}
        `shouldBe` Right (Obligations [(owed "runtime" "1" SectionShipped [LicenseMIT] True False) {owedPartOverridden = [Overridden "cSources" Nothing]}])

    it "takes the source of a package from another of the same name and version that only copies its outputs" $
      run
        emptyManifest
          { manifestPackages =
              [ (package "s" "1" [ExpressionLeaf (PackageLicense LicenseGPL3Only True)]) {packageSources = [StorePath "/src/s", StorePath "/patch/s"]},
                (package "s" "1" [ExpressionLeaf (PackageLicense LicenseGPL3Only True)])
                  { packageSource = Nothing,
                    packageSources = [],
                    packageModified = ModifiedUnpatched,
                    packageOutputs = [Output "out" (StorePath "/nix/store/h-more-s-1")],
                    packageKind = PackageKindNix
                  }
              ]
          }
        noInputs {oweInputsClosure = [StorePath "/nix/store/h-s-1", StorePath "/nix/store/h-more-s-1"]}
        `shouldBe` Right (Obligations [(owed "s" "1" SectionShipped [LicenseGPL3Only] True True) {owedPartSources = [StorePath "/src/s", StorePath "/patch/s"]}])

    it "merges packages of the same name and version, loaded if either is" $
      run
        emptyManifest
          { manifestPackages =
              [ (package "l" "1" [ExpressionLeaf (PackageLicense LicenseLGPL21Only True)]) {packageSources = [StorePath "/src/l"]},
                (package "l" "1" [ExpressionLeaf (PackageLicense LicenseLGPL21Only True)])
                  { packageSource = Nothing,
                    packageSources = [StorePath "/patch/l"],
                    packageModified = ModifiedUnpatched,
                    packageOutputs = [Output "lib" (StorePath "/nix/store/h-l-1-lib")]
                  }
              ]
          }
        noInputs
          { oweInputsClosure = [StorePath "/nix/store/h-l-1", StorePath "/nix/store/h-l-1-lib"],
            oweInputsLinked = Set.fromList [StorePath "/nix/store/h-l-1-lib"]
          }
        `shouldBe` Right (Obligations [(owed "l" "1" SectionDynamic [LicenseLGPL21Only] True True) {owedPartSources = [StorePath "/src/l", StorePath "/patch/l"]}])

    it "merges packages of the same name and version that are compiled in" $
      run
        emptyManifest
          { manifestPackages =
              [ static "a",
                (static "a")
                  { packageSource = Nothing,
                    packageSources = [StorePath "/patch/a"],
                    packageModified = ModifiedUnpatched,
                    packageOutputs = [Output "static" (StorePath "/nix/store/h-a-1-static")]
                  }
              ]
          }
        noInputs
        `shouldBe` Right (Obligations [(owed "a" "1" SectionStatic [LicenseMIT] True False) {owedPartSources = [StorePath "/src/a", StorePath "/patch/a"]}])

    it "reports packages of the same name and version under different licenses" $
      run
        emptyManifest
          { manifestPackages =
              [ static "a",
                (static "a")
                  { packageLicenses = [ExpressionLeaf (PackageLicense LicenseCC0 True)],
                    packageOutputs = [Output "static" (StorePath "/nix/store/h-a-1-static")]
                  }
              ]
          }
        noInputs
        `shouldBe` Left [OweProblemMembersDiffer "a" "1"]

    it "holds every package of a part to what its licenses ask, and reports a problem once however many share it" $
      run
        emptyManifest
          { manifestPackages =
              [ package "d" "1" [ExpressionLeaf (PackageLicense LicenseGPL3Only True)],
                (package "d" "1" [ExpressionLeaf (PackageLicense LicenseGPL3Only True)]) {packageOutputs = [Output "lib" (StorePath "/nix/store/h-d-1-lib")]},
                package "d" "2" [ExpressionLeaf (PackageLicense LicenseGPL3Only True)],
                package "u" "1" [ExpressionLeaf (PackageLicense (LicenseOther "unfree") False)],
                (package "u" "1" [ExpressionLeaf (PackageLicense (LicenseOther "unfree") False)]) {packageOutputs = [Output "bin" (StorePath "/nix/store/h-u-1-bin")]}
              ]
          }
        noInputs
          { oweInputsClosure = [StorePath "/nix/store/h-d-1", StorePath "/nix/store/h-d-1-lib", StorePath "/nix/store/h-d-2", StorePath "/nix/store/h-u-1", StorePath "/nix/store/h-u-1-bin"],
            oweInputsLinked = Set.fromList [StorePath "/nix/store/h-d-1", StorePath "/nix/store/h-d-2"]
          }
        `shouldBe` Left
          [ OweProblemUnmet "d" Nothing "recipients" (ObligationCombinedUnder LicenseGPL3Only) UnmetOurWorkIncompatible,
            OweProblemUnfree "u" [LicenseOther "unfree"]
          ]

    it "lists every version of a part on its own, by name and then version" $
      run
        emptyManifest
          { manifestPackages =
              [ (package "a" "2" [ExpressionLeaf (PackageLicense LicenseMIT True)]) {packageLinkedIn = True},
                static "b",
                static "a",
                package "l" "2" [ExpressionLeaf (PackageLicense LicenseMIT True)],
                package "l" "1" [ExpressionLeaf (PackageLicense LicenseMIT True)]
              ]
          }
        noInputs
          { oweInputsClosure = [StorePath "/nix/store/h-l-1", StorePath "/nix/store/h-l-2"],
            oweInputsLinked = Set.fromList [StorePath "/nix/store/h-l-1", StorePath "/nix/store/h-l-2"]
          }
        `shouldBe` Right
          ( Obligations
              [ owed "a" "1" SectionStatic [LicenseMIT] True False,
                owed "a" "2" SectionStatic [LicenseMIT] True False,
                owed "b" "1" SectionStatic [LicenseMIT] True False,
                owed "l" "1" SectionDynamic [LicenseMIT] True False,
                owed "l" "2" SectionDynamic [LicenseMIT] True False
              ]
          )

    it "reports the problems of parts by name and then version" $
      run
        emptyManifest
          { manifestPackages =
              [ (package "b" "1" [ExpressionLeaf (PackageLicense LicenseGPL3Only True)]) {packageLinkedIn = True},
                (package "a" "2" [ExpressionLeaf (PackageLicense LicenseGPL3Only True)]) {packageLinkedIn = True}
              ]
          }
        noInputs
        `shouldBe` Left
          [ OweProblemUnmet "a" Nothing "recipients" (ObligationCombinedUnder LicenseGPL3Only) UnmetOurWorkIncompatible,
            OweProblemUnmet "b" Nothing "recipients" (ObligationCombinedUnder LicenseGPL3Only) UnmetOurWorkIncompatible
          ]

    it "takes a path of the runtime closure that is the source of a package found for part of that package" $
      run
        emptyManifest
          { manifestPackages =
              [ (cLibrary "scripts")
                  { packageOurs = True,
                    packageDistributed = True,
                    packageSources = [StorePath "/nix/store/h-scripts-src"]
                  }
              ],
            manifestParts = Map.fromList [("scripts", emptyPartOverride {partOverrideVendored = Just (VendoredDeclaration [] "We wrote all of it.")})]
          }
        noInputs {oweInputsClosure = [StorePath "/nix/store/h-scripts-1", StorePath "/nix/store/h-scripts-src"]}
        `shouldBe` Right
          ( Obligations
              [ (owed "scripts" "1" SectionShipped [LicenseMIT] True False)
                  { owedPartSources = [StorePath "/nix/store/h-scripts-src"],
                    owedPartOverridden = [Overridden "vendored" (Just "We wrote all of it.")]
                  }
              ]
          )

    it "takes a path of the runtime closure that is among ourPaths for ours, and reports one that is not in it" $
      run
        emptyManifest {manifestOurPaths = [StorePath "/nix/store/h-ours.desktop", StorePath "/nix/store/h-gone.desktop"]}
        noInputs {oweInputsClosure = [StorePath "/nix/store/h-ours.desktop"]}
        `shouldBe` Left [OweProblemOurPathUnneeded (StorePath "/nix/store/h-gone.desktop")]

    it "reports every problem with the runtime closure" $
      run
        emptyManifest
          { manifestPackages =
              [ package "gpl" "1" [ExpressionLeaf (PackageLicense LicenseGPL3Only True)],
                package "unfree" "1" [ExpressionLeaf (PackageLicense (LicenseOther "unfree") False)]
              ],
            manifestParts = Map.fromList [("c-library", emptyPartOverride {partOverrideCSources = Just (CSources [] [] [])})]
          }
        noInputs
          { oweInputsClosure = [StorePath "/nix/store/h-gpl-1", StorePath "/nix/store/h-unfree-1", StorePath "/nix/store/h-unknown-1"],
            oweInputsLinked = Set.fromList [StorePath "/nix/store/h-gpl-1"]
          }
        `shouldBe` Left
          [ OweProblemUnmet "gpl" Nothing "recipients" (ObligationCombinedUnder LicenseGPL3Only) UnmetOurWorkIncompatible,
            OweProblemUnfree "unfree" [LicenseOther "unfree"],
            OweProblemUnknownPath (StorePath "/nix/store/h-unknown-1"),
            OweProblemStale "c-library"
          ]

    it "reports classifications of what is no Haskell library or not used, and declarations of what is" $
      run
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

    it "owes what the policy declares a license it does not know asks, and everything it could under one it declares nothing of" $
      run
        emptyManifest
          { manifestPolicy =
              (manifestPolicy emptyManifest)
                { policyLicenses =
                    Map.fromList
                      [ ("LicenseRef-Notice", LicenseTerms AsksNotice "It asks that its notice be kept."),
                        ("LicenseRef-Nothing", LicenseTerms AsksNothing "It is a dedication to the public domain.")
                      ]
                },
            manifestPackages =
              [ (static "notice") {packageLicenses = [ExpressionLeaf (PackageLicense (LicenseOther "LicenseRef-Notice") True)]},
                (static "nothing") {packageLicenses = [ExpressionLeaf (PackageLicense (LicenseOther "LicenseRef-Nothing") True)]},
                (static "unknown") {packageLicenses = [ExpressionLeaf (PackageLicense (LicenseOther "LicenseRef-Unknown") True)]}
              ]
          }
        noInputs
        `shouldBe` Left
          [ OweProblemUnmet "unknown" Nothing "recipients" ObligationRelinkable UnmetWithoutOwnSource,
            OweProblemUnmet "unknown" Nothing "recipients" (ObligationCombinedUnder (LicenseOther "LicenseRef-Unknown")) UnmetOurWorkIncompatible
          ]

    it "lists what is owed under a license the policy declares" $
      run
        emptyManifest
          { manifestPolicy =
              (manifestPolicy emptyManifest)
                { policyLicenses = Map.fromList [("LicenseRef-Notice", LicenseTerms AsksNotice "It asks that its notice be kept.")]
                },
            manifestPackages = [(static "notice") {packageLicenses = [ExpressionLeaf (PackageLicense (LicenseOther "LicenseRef-Notice") True)]}]
          }
        noInputs
        `shouldBe` Right (Obligations [owed "notice" "1" SectionStatic [LicenseOther "LicenseRef-Notice"] True False])

    it "reports a declaration of a license no part is under, or that licensure knows" $
      run
        emptyManifest
          { manifestPolicy =
              (manifestPolicy emptyManifest)
                { policyLicenses =
                    Map.fromList
                      [ ("LicenseRef-Gone", LicenseTerms AsksNotice "It asks that its notice be kept."),
                        ("MIT", LicenseTerms AsksNothing "Not so.")
                      ]
                }
          }
        noInputs
        `shouldBe` Left [OweProblemLicenseTermsUnneeded "LicenseRef-Gone", OweProblemLicenseTermsUnneeded "MIT"]

    it "owes those who use what is distributed over a network the source of a modified program shipped with it, unless an override says they never interact with it" $ do
      let manifest =
            emptyManifest
              { manifestPolicy =
                  Policy
                    ( Map.singleton
                        "users"
                        ( recipients
                            { audienceBinaries = BinariesWithheld,
                              audienceNetwork = NetworkInteraction
                            }
                        )
                    )
                    (Declared Nothing Nothing)
                    Map.empty,
                manifestPackages =
                  [ (package "tool" "1" [ExpressionLeaf (PackageLicense LicenseEUPL12 True)])
                      { packageModified = ModifiedPatched
                      }
                  ]
              }
      let inputs = noInputs {oweInputsClosure = [StorePath "/nix/store/h-tool-1"]}
      run manifest inputs
        `shouldBe` Left [OweProblemUnmet "tool" Nothing "users" ObligationNetworkSource UnmetWithoutOwnSource]
      run
        manifest {manifestParts = Map.singleton "tool" emptyPartOverride {partOverrideObligations = Just (ObligationsOverride Nothing Nothing (Just False) "Nothing that users use over a network runs it.")}}
        inputs
        `shouldBe` Right
          ( Obligations
              [ (owed "tool" "1" SectionShipped [LicenseEUPL12] False False)
                  { owedPartOverridden = [Overridden "obligations.networkSource" (Just "Nothing that users use over a network runs it.")]
                  }
              ]
          )

    it "refuses parts in one whole whose licenses may not be combined, though what is ours may be under each" $
      run
        emptyManifest
          { manifestPolicy = Policy (Map.singleton "recipients" recipients {audienceOwnSource = OwnSourceReceived}) (Declared Nothing Nothing) Map.empty,
            manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
            manifestPackages =
              [ (package "app" "1" [ExpressionLeaf (PackageLicense LicenseMIT True)])
                  { packageOurs = True,
                    packageDistributed = True
                  },
                (static "gpl") {packageLicenses = [ExpressionLeaf (PackageLicense LicenseGPL2Only True)]},
                (static "apache") {packageLicenses = [ExpressionLeaf (PackageLicense LicenseApache2 True)]}
              ]
          }
        noInputs {oweInputsClosure = [StorePath "/nix/store/h-app-1"]}
        `shouldBe` Left [OweProblemCombinationRefused "gpl" LicenseGPL2Only "apache" LicenseApache2]

    it "takes the choice that does not make the whole its own over one that does" $
      run
        emptyManifest
          { manifestPolicy = Policy (Map.singleton "recipients" recipients {audienceOwnSource = OwnSourceReceived}) (Declared Nothing Nothing) Map.empty,
            manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
            manifestPackages =
              [ (package "app" "1" [ExpressionLeaf (PackageLicense LicenseMIT True)])
                  { packageOurs = True,
                    packageDistributed = True
                  },
                (static "either") {packageLicenses = [ExpressionOr (ExpressionLeaf (PackageLicense LicenseGPL3Only True)) (ExpressionLeaf (PackageLicense LicenseMPL2 True) :| [])]}
              ]
          }
        noInputs {oweInputsClosure = [StorePath "/nix/store/h-app-1"]}
        `shouldBe` Right
          ( Obligations
              [ (owed "either" "1" SectionStatic [LicenseMPL2] True True)
                  { owedPartChosenFrom = Just (ExpressionOr (ExpressionLeaf LicenseGPL3Only) (ExpressionLeaf LicenseMPL2 :| []))
                  }
              ]
          )

    it "takes a part patched where any package of its name and version is" $
      run
        emptyManifest
          { manifestPackages =
              [ (static "a") {packageLicenses = [ExpressionLeaf (PackageLicense LicenseApache2 True)]},
                (static "a")
                  { packageLicenses = [ExpressionLeaf (PackageLicense LicenseApache2 True)],
                    packageOutputs = [Output "dev" (StorePath "/nix/store/h-a-1-dev")],
                    packageModified = ModifiedPatched
                  }
              ]
          }
        noInputs
        `shouldBe` Right
          ( Obligations
              [ (owed "a" "1" SectionStatic [LicenseApache2] True True)
                  { owedPartOwedTo = Map.singleton "recipients" [ObligationNotice, ObligationChangesStated]
                  }
              ]
          )

    it "reports a declaration of how we meet what nothing owed asks for" $
      run
        emptyManifest {manifestPolicy = (manifestPolicy emptyManifest) {policyDeclared = Declared (Just "Our advertising acknowledges it.") (Just "We publish it.")}}
        noInputs
        `shouldBe` Left [OweProblemDeclarationUnneeded DeclarationAdvertisingAcknowledgement, OweProblemDeclarationUnneeded DeclarationInstallationInformation]

    it "refuses a library under the LGPL compiled in for an audience that does not receive our source, to relink it with" $
      run
        emptyManifest {manifestPackages = [(static "lgpl") {packageLicenses = [ExpressionLeaf (PackageLicense LicenseLGPL3Only True)]}]}
        noInputs
        `shouldBe` Left [OweProblemUnmet "lgpl" Nothing "recipients" ObligationRelinkable UnmetWithoutOwnSource]

    it "accepts a library under the LGPL compiled in for an audience that receives our source" $
      run
        emptyManifest
          { manifestPolicy = Policy (Map.singleton "recipients" recipients {audienceOwnSource = OwnSourceReceived}) (Declared Nothing Nothing) Map.empty,
            manifestPackages =
              [ (static "lgpl") {packageLicenses = [ExpressionLeaf (PackageLicense LicenseLGPL3Only True)]},
                static "mit",
                (static "our-mit") {packageOurs = True},
                (package "app" "1" [ExpressionLeaf (PackageLicense LicenseMIT True)])
                  { packageOurs = True,
                    packageDistributed = True
                  },
                (package "tool" "1" [ExpressionLeaf (PackageLicense LicenseMIT True)]) {packageDistributed = True}
              ]
          }
        noInputs {oweInputsClosure = [StorePath "/nix/store/h-app-1", StorePath "/nix/store/h-tool-1"]}
        `shouldBe` Right
          ( Obligations
              [ (owed "lgpl" "1" SectionStatic [LicenseLGPL3Only] True True) {owedPartOwedTo = Map.singleton "recipients" [ObligationNotice, ObligationSource, ObligationRelinkable]},
                owed "mit" "1" SectionStatic [LicenseMIT] True False,
                owed "our-mit" "1" SectionStatic [LicenseMIT] True False,
                owed "app" "1" SectionShipped [LicenseMIT] True False,
                owed "tool" "1" SectionShipped [LicenseMIT] True False
              ]
          )

    it "reports opaque dependencies of what is used or ours, unless said to be accounted for, and of nothing unused" $
      run
        emptyManifest
          { manifestPackages =
              [ static "rusty",
                (package "our-rusty" "1" [ExpressionLeaf (PackageLicense LicenseMIT True)]) {packageOurs = True},
                package "cargo" "1" [ExpressionLeaf (PackageLicense LicenseMIT True)],
                static "accounted",
                static "plain"
              ],
            manifestOpaque = ["rusty", "our-rusty", "cargo", "accounted"],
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

    it "records an override of opaque dependencies" $
      run
        emptyManifest
          { manifestPackages = [package "rusty" "1" [ExpressionLeaf (PackageLicense LicenseMIT True)], static "rusty-lib"],
            manifestOpaque = ["rusty", "rusty-lib"],
            manifestParts =
              Map.fromList
                [ ("rusty", emptyPartOverride {partOverrideOpaque = Just "Its crates are extra parts."}),
                  ("rusty-lib", emptyPartOverride {partOverrideOpaque = Just "Its crates are extra parts too."})
                ]
          }
        noInputs {oweInputsClosure = [StorePath "/nix/store/h-rusty-1"]}
        `shouldBe` Right
          ( Obligations
              [ (owed "rusty-lib" "1" SectionStatic [LicenseMIT] True False) {owedPartOverridden = [Overridden "opaque" (Just "Its crates are extra parts too.")]},
                (owed "rusty" "1" SectionShipped [LicenseMIT] True False) {owedPartOverridden = [Overridden "opaque" (Just "Its crates are extra parts.")]}
              ]
          )

    it "finds no part in a package that nothing links against and that is not in the closure" $
      run
        emptyManifest {manifestPackages = [package "build-tool" "1" [ExpressionLeaf (PackageLicense LicenseGPL3Only True)]]}
        noInputs
        `shouldBe` Right (Obligations [])

    it "holds every extra part to the policy for how it is used" $ do
      run
        emptyManifest
          { manifestExtraParts =
              [ ExtraPart "s" "1" [LicenseMIT] SectionStatic,
                ExtraPart "d" "1" [LicenseLGPL21Only] SectionDynamic,
                ExtraPart "sh" "1" [LicenseGPL3Only] SectionShipped,
                ExtraPart "e" "1" [LicenseMIT] SectionEmbedded
              ],
            manifestParts = Map.fromList [("s", emptyPartOverride {partOverrideObligations = Just (ObligationsOverride (Just False) Nothing Nothing "Shown elsewhere.")})]
          }
        noInputs
        `shouldBe` Right
          ( Obligations
              [ OwedPart "s" "1" SectionStatic [LicenseMIT] Nothing Nothing [] (Owed False False) Map.empty [] [Overridden "obligations.notice" (Just "Shown elsewhere.")],
                OwedPart "d" "1" SectionDynamic [LicenseLGPL21Only] Nothing Nothing [] (Owed True True) (Map.singleton "recipients" [ObligationNotice, ObligationSource]) [] [],
                OwedPart "sh" "1" SectionShipped [LicenseGPL3Only] Nothing Nothing [] (Owed True True) (Map.singleton "recipients" [ObligationNotice, ObligationSource]) [] [],
                OwedPart "e" "1" SectionEmbedded [LicenseMIT] Nothing Nothing [] (Owed True False) (Map.singleton "recipients" [ObligationNotice]) [] []
              ]
          )
      run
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
          [ OweProblemUnmet "s" Nothing "recipients" (ObligationCombinedUnder LicenseGPL3Only) UnmetOurWorkIncompatible,
            OweProblemUnmet "d" Nothing "recipients" (ObligationCombinedUnder LicenseGPL3Only) UnmetOurWorkIncompatible,
            OweProblemUnfree "sh" [],
            OweProblemUnmet "e" Nothing "recipients" (ObligationCombinedUnder LicenseGPL3Only) UnmetOurWorkIncompatible
          ]

    it "refuses what is compiled in under no license at all" $
      run
        emptyManifest {manifestPackages = [(static "a") {packageLicenses = []}]}
        noInputs
        `shouldBe` Left [OweProblemUnfree "a" []]

    it "reports an extra part of the same name, version and use as a part found, but not of another use" $
      run
        emptyManifest
          { manifestPackages =
              [ static "a",
                package "s" "1" [ExpressionLeaf (PackageLicense LicenseMIT True)]
              ],
            manifestExtraParts =
              [ ExtraPart "a" "1" [LicenseMIT] SectionStatic,
                ExtraPart "s" "1" [LicenseMIT] SectionShipped,
                ExtraPart "s" "1" [LicenseMIT] SectionEmbedded
              ]
          }
        noInputs {oweInputsClosure = [StorePath "/nix/store/h-s-1"]}
        `shouldBe` Left
          [ OweProblemDuplicateName SectionStatic "a" "1",
            OweProblemDuplicateName SectionShipped "s" "1"
          ]

    it "uses a part as the user's override of its use says, held to the policy for that, saying why" $
      run
        emptyManifest
          { manifestPackages =
              [ (static "test-only") {packageLicenses = [ExpressionLeaf (PackageLicense LicenseGPL3Only True)]},
                package "dlopened" "1" [ExpressionLeaf (PackageLicense LicenseLGPL21Only True)],
                package "loaded" "1" [ExpressionLeaf (PackageLicense LicenseLGPL21Only True)],
                package "compiled" "1" [ExpressionLeaf (PackageLicense LicenseMIT True)]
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
              [ (owed "compiled" "1" SectionStatic [LicenseMIT] True False) {owedPartOverridden = [Overridden "use" (Just "It is linked in statically.")]},
                (owed "dlopened" "1" SectionDynamic [LicenseLGPL21Only] True True) {owedPartOverridden = [Overridden "use" (Just "The app loads it with dlopen.")]},
                (owed "loaded" "1" SectionShipped [LicenseLGPL21Only] True True) {owedPartOverridden = [Overridden "use" (Just "Only a test loads it.")]}
              ]
          )

    it "holds a part to what its licenses ask under the use its override says" $
      run
        emptyManifest
          { manifestPackages =
              [ package "dlopened" "1" [ExpressionLeaf (PackageLicense LicenseGPL3Only True)],
                package "shipped" "1" [ExpressionLeaf (PackageLicense (LicenseOther "unfree") False)],
                package "compiled" "1" [ExpressionLeaf (PackageLicense LicenseLGPL21Only True)]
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
          [ OweProblemUnmet "compiled" Nothing "recipients" ObligationRelinkable UnmetWithoutOwnSource,
            OweProblemUnmet "dlopened" Nothing "recipients" (ObligationCombinedUnder LicenseGPL3Only) UnmetOurWorkIncompatible,
            OweProblemUnfree "shipped" [LicenseOther "unfree"]
          ]

    it "reports an override of the use of a part that is how licensure finds it used" $
      run
        emptyManifest
          { manifestPackages =
              [ static "a",
                package "l" "1" [ExpressionLeaf (PackageLicense LicenseMIT True)],
                package "s" "1" [ExpressionLeaf (PackageLicense LicenseMIT True)],
                package "n" "1" [ExpressionLeaf (PackageLicense LicenseMIT True)],
                (package "tool" "1" [ExpressionLeaf (PackageLicense LicenseMIT True)]) {packageDirect = True},
                package "both" "1" [ExpressionLeaf (PackageLicense LicenseMIT True)],
                (package "both" "2" [ExpressionLeaf (PackageLicense LicenseMIT True)]) {packageLinkedIn = True},
                (package "other-version" "2" [ExpressionLeaf (PackageLicense LicenseMIT True)]) {packageLinkedIn = True}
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

    it "keeps an override of an extra part, and reports one of nothing once" $
      run
        emptyManifest
          { manifestExtraParts = [ExtraPart "e" "1" [LicenseCC0] SectionEmbedded],
            manifestParts =
              Map.fromList
                [ ("e", emptyPartOverride {partOverrideLicenses = Just [LicenseMIT]}),
                  ("nothing", emptyPartOverride {partOverrideCSources = Just (CSources [] [] [])})
                ]
          }
        noInputs
        `shouldBe` Left [OweProblemStale "nothing"]

    it "accepts a loaded package under the LGPL, but not a compiled one for an audience without our source" $
      run
        emptyManifest
          { manifestPackages =
              [ package "l" "1" [ExpressionLeaf (PackageLicense LicenseLGPL21Only True)],
                (static "c") {packageLicenses = [ExpressionLeaf (PackageLicense LicenseLGPL21Only True)]}
              ]
          }
        noInputs
          { oweInputsClosure = [StorePath "/nix/store/h-l-1"],
            oweInputsLinked = Set.fromList [StorePath "/nix/store/h-l-1"]
          }
        `shouldBe` Left [OweProblemUnmet "c" Nothing "recipients" ObligationRelinkable UnmetWithoutOwnSource]

    it "holds the code of others a part holds to what its licenses ask under how the part is used" $
      run
        emptyManifest
          { manifestPackages =
              [ (cLibrary "compiled") {packageLinkedIn = True},
                cLibrary "shipped"
              ],
            manifestParts =
              Map.fromList
                [ ("compiled", emptyPartOverride {partOverrideVendored = Just (VendoredDeclaration [VendoredCode "v" [LicenseLGPL21Only]] "It holds v.")}),
                  ("shipped", emptyPartOverride {partOverrideVendored = Just (VendoredDeclaration [VendoredCode "w" [LicenseLGPL21Only]] "It holds w.")})
                ]
          }
        noInputs {oweInputsClosure = [StorePath "/nix/store/h-shipped-1"]}
        `shouldBe` Left [OweProblemUnmet "compiled" (Just "v") "recipients" ObligationRelinkable UnmetWithoutOwnSource]

    it "reports every problem of a part at once, though what it holds is unknown" $
      run
        emptyManifest
          { manifestPackages =
              [ (cLibrary "x")
                  { packageLinkedIn = True,
                    packageLicenses = [ExpressionLeaf (PackageLicense LicenseGPL3Only True)]
                  },
                (cLibrary "x")
                  { packageLinkedIn = True,
                    packageLicenses = [ExpressionLeaf (PackageLicense LicenseMIT True)],
                    packageOutputs = [Output "static" (StorePath "/nix/store/h-x-1-static")]
                  }
              ]
          }
        noInputs
        `shouldBe` Left
          [ OweProblemMembersDiffer "x" "1",
            OweProblemUnmet "x" Nothing "recipients" (ObligationCombinedUnder LicenseGPL3Only) UnmetOurWorkIncompatible,
            OweProblemVendoredUndeclared "x"
          ]

    it "lists the code of others the user's classification names for a library whose cabal file cannot be parsed" $
      run
        emptyManifest
          { manifestPackages = [static "a"],
            manifestParts = Map.fromList [("a", emptyPartOverride {partOverrideCSources = Just (CSources ["a.c"] [VendoredSources "v" [LicenseMIT] ["v/"]] [])})]
          }
        noInputs {oweInputsForeignSources = Map.fromList [(StorePath "/src/a", ForeignSourceUnparseableCabalFile)]}
        `shouldBe` Right
          ( Obligations
              [ (owed "a" "1" SectionStatic [LicenseMIT] True False)
                  { owedPartVendored = [OwedVendored "v" [LicenseMIT] True (Map.singleton "recipients" [ObligationNotice])],
                    owedPartOverridden = [Overridden "cSources" Nothing]
                  }
              ]
          )

    it "classifies a path without a trailing slash as that file alone" $
      run
        emptyManifest
          { manifestPackages = [static "a"],
            manifestParts = Map.fromList [("a", emptyPartOverride {partOverrideCSources = Just (CSources ["a.c"] [] [])})]
          }
        noInputs {oweInputsForeignSources = Map.fromList [(StorePath "/src/a", ForeignSourceFiles ["a.c", "a.cc"])]}
        `shouldBe` Left [OweProblemUnclassifiedCSources "a" ["a.cc"]]

    it "takes what licensure knows of how opaque dependencies are accounted for" $
      run
        emptyManifest
          { manifestPackages = [static "rusty"],
            manifestOpaque = ["rusty"],
            manifestKnown = Map.fromList [("rusty", emptyPartOverride {partOverrideOpaque = Just "Its crates are known."})]
          }
        noInputs
        `shouldBe` Right (Obligations [(owed "rusty" "1" SectionStatic [LicenseMIT] True False) {owedPartOverridden = [Overridden "opaque" (Just "Its crates are known.")]}])

    it "reports an override of the use of the versions it is about, and of a package what is distributed is built with, that is how licensure finds it used" $
      run
        emptyManifest
          { manifestPackages =
              [ static "versioned",
                (static "direct") {packageDirect = True}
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

    it "reports classifications of foreign sources of a Haskell library that is unused, or of ours that is no Haskell library" $
      run
        emptyManifest
          { manifestPackages =
              [ package "unused" "1" [ExpressionLeaf (PackageLicense LicenseMIT True)],
                (cLibrary "ours-c") {packageOurs = True}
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
      run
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
      run
        emptyManifest
          { manifestPackages =
              [ (package "unclassified" "1" [ExpressionLeaf (PackageLicense LicenseMIT True)])
                  { packageDistributed = True,
                    packageOurs = True
                  },
                (package "without-c" "1" [ExpressionLeaf (PackageLicense LicenseMIT True)])
                  { packageDistributed = True,
                    packageOurs = True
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
      run
        emptyManifest
          { manifestPolicy = Policy (Map.singleton "recipients" recipients {audienceOwnSource = OwnSourceReceived}) (Declared Nothing Nothing) Map.empty,
            manifestPackages = [static "held"],
            manifestParts = Map.fromList [("held", emptyPartOverride {partOverrideCSources = Just (CSources [] [VendoredSources "v" [LicenseLGPL3Only] ["v.c"]] [])})],
            manifestCopyrightHeld = Map.fromList [("held", "Its author wrote all of it.")]
          }
        noInputs {oweInputsForeignSources = Map.fromList [(StorePath "/src/held", ForeignSourceFiles ["v.c"])]}
        `shouldBe` Right
          ( Obligations
              [ (owed "held" "1" SectionStatic [LicenseMIT] False True)
                  { owedPartOwedTo = Map.empty,
                    owedPartVendored = [OwedVendored "v" [LicenseLGPL3Only] True (Map.singleton "recipients" [ObligationNotice, ObligationSource, ObligationRelinkable])],
                    owedPartOverridden = [Overridden "cSources" Nothing]
                  }
              ]
          )

    it "keeps the classification of the foreign files of a Haskell library whose copyright is held, though isOurs does not claim it, but not that of another library that is unused" $
      run
        emptyManifest
          { manifestPackages =
              [ (package "held" "1" [ExpressionLeaf (PackageLicense LicenseMIT True)]) {packageDistributed = True},
                package "unused" "1" [ExpressionLeaf (PackageLicense LicenseMIT True)]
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

    it "asks what code of other projects a crate or a package that is no Haskell library holds, though its copyright is held, and keeps what is said of it" $
      run
        emptyManifest
          { manifestPackages =
              [ (static "held-crate")
                  { packageKind = PackageKindCrate,
                    packageOutputs = []
                  },
                (cLibrary "held-c") {packageLinkedIn = True},
                (cLibrary "held-declared") {packageDistributed = True},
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
      run
        emptyManifest
          { manifestPackages =
              [ (static "unresolved")
                  { packageKind = PackageKindCrate,
                    packageOutputs = [],
                    packageSource = Nothing,
                    packageSources = []
                  }
              ]
          }
        noInputs
        `shouldBe` Left [OweProblemCrateSourceUnresolved "unresolved"]

    it "owes what their own licenses ask for packages of ours, as for any other, because others contribute to them" $
      run
        emptyManifest
          { manifestPackages =
              [ (static "ours") {packageOurs = True},
                (static "ours-gpl")
                  { packageOurs = True,
                    packageLicenses = [ExpressionLeaf (PackageLicense LicenseGPL3Only True)]
                  },
                (package "app" "1" [ExpressionLeaf (PackageLicense LicenseGPL3Only True)])
                  { packageOurs = True,
                    packageDistributed = True
                  }
              ],
            manifestParts = Map.fromList [("ours", emptyPartOverride {partOverrideCSources = Just (CSources [] [VendoredSources "v" [LicenseMIT] ["v.c"]] [])})]
          }
        noInputs
          { oweInputsClosure = [StorePath "/nix/store/h-app-1"],
            oweInputsForeignSources = Map.fromList [(StorePath "/src/ours", ForeignSourceFiles ["v.c"])]
          }
        `shouldBe` Left [OweProblemUnmet "ours-gpl" Nothing "recipients" (ObligationCombinedUnder LicenseGPL3Only) UnmetWithoutOwnSource]

    it "lists a library of ours under its own licenses, with what they ask" $
      run
        emptyManifest
          { manifestPackages =
              [ (static "ours") {packageOurs = True},
                (package "app" "1" [ExpressionLeaf (PackageLicense LicenseGPL3Only True)])
                  { packageOurs = True,
                    packageDistributed = True
                  }
              ],
            manifestParts = Map.fromList [("ours", emptyPartOverride {partOverrideCSources = Just (CSources [] [VendoredSources "v" [LicenseCC0] ["v.c"]] [])})]
          }
        noInputs
          { oweInputsClosure = [StorePath "/nix/store/h-app-1"],
            oweInputsForeignSources = Map.fromList [(StorePath "/src/ours", ForeignSourceFiles ["v.c"])]
          }
        `shouldBe` Right
          ( Obligations
              [ (owed "ours" "1" SectionStatic [LicenseMIT] True False)
                  { owedPartVendored = [OwedVendored "v" [LicenseCC0] False Map.empty],
                    owedPartOverridden = [Overridden "cSources" Nothing]
                  },
                owed "app" "1" SectionShipped [LicenseGPL3Only] True True
              ]
          )

    it "reports a package whose copyright is said to be held that is not found" $
      run
        emptyManifest
          { manifestPackages = [(static "ours") {packageOurs = True}],
            manifestCopyrightHeld = Map.fromList [("ours", "Its author wrote all of it."), ("gone", "Its author wrote all of it.")]
          }
        noInputs
        `shouldBe` Left [OweProblemCopyrightHeldUnneeded "gone"]

    it "keeps a classification of a distributed Haskell library that isOurs does not claim, and of a boot library, and reports one of another name" $
      run
        emptyManifest
          { manifestPackages =
              [ (package "claimed-not" "1" [ExpressionLeaf (PackageLicense LicenseMIT True)]) {packageDistributed = True},
                (static "mine") {packageOurs = True},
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
      run
        emptyManifest
          { manifestPackages =
              [ (package "library" "1" [ExpressionLeaf (PackageLicense LicenseMIT True)])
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
                        partOverrideLicenses = Just [LicenseMIT]
                      }
                  )
                ]
          }
        noInputs {oweInputsClosure = [StorePath "/nix/store/h-library-1", StorePath "/nix/store/h-library-1-bin"]}
        `shouldBe` Left [OweProblemStale "library"]

    let leaf license = ExpressionLeaf (PackageLicense license True)
    let eitherOf first rest = ExpressionOr (leaf first) (fmap leaf rest)
    let chosen name use licenses notice source from =
          (owed name "1" use licenses notice source) {owedPartChosenFrom = Just from}

    it "takes the choice of a part's licenses that asks least of us, and records what it chose from" $
      run
        emptyManifest
          { manifestPackages =
              [ (static "a") {packageLicenses = [eitherOf LicenseMIT (LicenseCC0 :| [])]},
                (static "b") {packageLicenses = [leaf LicenseMIT, eitherOf LicenseCC0 (LicenseMIT :| [])]}
              ]
          }
        noInputs
        `shouldBe` Right
          ( Obligations
              [ chosen "a" SectionStatic [LicenseCC0] False False (ExpressionOr (ExpressionLeaf LicenseMIT) (ExpressionLeaf LicenseCC0 :| [])),
                chosen "b" SectionStatic [LicenseMIT, LicenseCC0] True False (ExpressionAnd (ExpressionLeaf LicenseMIT) (ExpressionOr (ExpressionLeaf LicenseCC0) (ExpressionLeaf LicenseMIT :| []) :| []))
              ]
          )

    it "takes a choice that is accepted over one that asks less, and one that asks for no source over one that does" $
      run
        emptyManifest
          { manifestPackages =
              [ (static "a") {packageLicenses = [ExpressionOr (ExpressionLeaf (PackageLicense LicenseCC0 False)) (leaf LicenseMIT :| [])]},
                package "l" "1" [eitherOf LicenseLGPL21Only (LicenseMIT :| [])]
              ]
          }
        noInputs
          { oweInputsClosure = [StorePath "/nix/store/h-l-1"],
            oweInputsLinked = Set.fromList [StorePath "/nix/store/h-l-1"]
          }
        `shouldBe` Right
          ( Obligations
              [ chosen "a" SectionStatic [LicenseMIT] True False (ExpressionOr (ExpressionLeaf LicenseCC0) (ExpressionLeaf LicenseMIT :| [])),
                chosen "l" SectionDynamic [LicenseMIT] True False (ExpressionOr (ExpressionLeaf LicenseLGPL21Only) (ExpressionLeaf LicenseMIT :| []))
              ]
          )

    it "prefers a choice whose notices the root of its source holds a license file named for, and otherwise the one listed first" $
      run
        emptyManifest
          { manifestPackages =
              [ (static "named") {packageLicenses = [eitherOf LicenseApache2 (LicenseMIT :| [])]},
                (static "unnamed") {packageLicenses = [eitherOf LicenseApache2 (LicenseMIT :| [])]}
              ]
          }
        noInputs {oweInputsRootFiles = Map.fromList [(StorePath "/src/named", ["LICENSE-MIT", "README"]), (StorePath "/src/unnamed", ["LICENSE"])]}
        `shouldBe` Right
          ( Obligations
              [ chosen "named" SectionStatic [LicenseMIT] True False (ExpressionOr (ExpressionLeaf LicenseApache2) (ExpressionLeaf LicenseMIT :| [])),
                chosen "unnamed" SectionStatic [LicenseApache2] True False (ExpressionOr (ExpressionLeaf LicenseApache2) (ExpressionLeaf LicenseMIT :| []))
              ]
          )

    it "refuses what is shipped under no license at all" $
      run
        emptyManifest {manifestPackages = [(package "s" "1" []) {packageDistributed = True}]}
        noInputs {oweInputsClosure = [StorePath "/nix/store/h-s-1"]}
        `shouldBe` Left [OweProblemUnfree "s" []]

    it "prefers a choice that asks for nothing over one whose notice a license file is named for, and one that asks for no source over one whose notices it holds" $
      run
        emptyManifest
          { manifestPackages =
              [ (static "a") {packageLicenses = [eitherOf LicenseMIT (LicenseCC0 :| [])]},
                package "l" "1" [eitherOf LicenseLGPL21Only (LicenseMIT :| [])]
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
              [ chosen "a" SectionStatic [LicenseCC0] False False (ExpressionOr (ExpressionLeaf LicenseMIT) (ExpressionLeaf LicenseCC0 :| [])),
                chosen "l" SectionDynamic [LicenseMIT] True False (ExpressionOr (ExpressionLeaf LicenseLGPL21Only) (ExpressionLeaf LicenseMIT :| []))
              ]
          )

    it "reports a part whose licenses leave no choice accepted for how it is used, with every choice" $
      run
        emptyManifest
          { manifestPackages =
              [ (static "compiled") {packageLicenses = [eitherOf LicenseGPL3Only (LicenseGPL2Only :| [])]},
                package "loaded" "1" [eitherOf LicenseGPL3Only (LicenseGPL2Only :| [])],
                (package "shipped" "1" [ExpressionOr (ExpressionLeaf (PackageLicense (LicenseOther "unfree") False)) (ExpressionLeaf (PackageLicense LicenseMIT False) :| [])]) {packageDistributed = True},
                (package "free" "1" [ExpressionOr (ExpressionLeaf (PackageLicense (LicenseOther "unfree") False)) (leaf LicenseGPL3Only :| [])]) {packageDistributed = True}
              ]
          }
        noInputs
          { oweInputsClosure = map StorePath ["/nix/store/h-loaded-1", "/nix/store/h-shipped-1", "/nix/store/h-free-1"],
            oweInputsLinked = Set.fromList [StorePath "/nix/store/h-loaded-1"]
          }
        `shouldBe` Left
          [ OweProblemNoChoiceAccepted "compiled" SectionStatic [[LicenseGPL3Only], [LicenseGPL2Only]],
            OweProblemNoChoiceAccepted "loaded" SectionDynamic [[LicenseGPL3Only], [LicenseGPL2Only]],
            OweProblemNoChoiceAccepted "shipped" SectionShipped [[LicenseOther "unfree"], [LicenseMIT]]
          ]

    it "takes the choice someone made, saying why, and reports one that is no choice, is not accepted, or is the one licensure takes" $
      run
        emptyManifest
          { manifestPackages =
              [ (static "made") {packageLicenses = [eitherOf LicenseMIT (LicenseApache2 :| [])]},
                (static "unordered") {packageLicenses = [leaf LicenseMIT, eitherOf LicenseApache2 (LicenseISC :| [])]},
                (static "none") {packageLicenses = [eitherOf LicenseMIT (LicenseApache2 :| [])]},
                (static "refused") {packageLicenses = [eitherOf LicenseGPL3Only (LicenseMIT :| [])]},
                (static "taken") {packageLicenses = [eitherOf LicenseMIT (LicenseApache2 :| [])]},
                (static "known") {packageLicenses = [eitherOf LicenseMIT (LicenseApache2 :| [])]}
              ],
            manifestParts =
              Map.fromList
                [ ("made", emptyPartOverride {partOverrideChoice = Just (ChoiceOverride [LicenseApache2] "Its other users take it under Apache.")}),
                  ("unordered", emptyPartOverride {partOverrideChoice = Just (ChoiceOverride [LicenseISC, LicenseMIT] "ISC.")}),
                  ("none", emptyPartOverride {partOverrideChoice = Just (ChoiceOverride [LicenseISC] "ISC.")}),
                  ("refused", emptyPartOverride {partOverrideChoice = Just (ChoiceOverride [LicenseGPL3Only] "GPL.")}),
                  ("taken", emptyPartOverride {partOverrideChoice = Just (ChoiceOverride [LicenseMIT] "MIT.")})
                ],
            manifestKnown = Map.fromList [("known", emptyPartOverride {partOverrideChoice = Just (ChoiceOverride [LicenseMIT] "MIT.")})]
          }
        noInputs
        `shouldBe` Left
          [ OweProblemNotAChoice "none" [LicenseISC] [[LicenseMIT], [LicenseApache2]],
            OweProblemUnmet "refused" Nothing "recipients" (ObligationCombinedUnder LicenseGPL3Only) UnmetOurWorkIncompatible,
            OweProblemChoiceUnneeded "taken"
          ]

    it "lists a part under the choice someone made, with why" $
      run
        emptyManifest
          { manifestPackages = [(static "made") {packageLicenses = [eitherOf LicenseMIT (LicenseApache2 :| [])]}],
            manifestParts = Map.fromList [("made", emptyPartOverride {partOverrideChoice = Just (ChoiceOverride [LicenseApache2] "Its other users take it under Apache.")})]
          }
        noInputs
        `shouldBe` Right
          ( Obligations
              [ (chosen "made" SectionStatic [LicenseApache2] True False (ExpressionOr (ExpressionLeaf LicenseMIT) (ExpressionLeaf LicenseApache2 :| [])))
                  { owedPartOverridden = [Overridden "choice" (Just "Its other users take it under Apache.")]
                  }
              ]
          )

    it "compiles in a crate that what is distributed links against, without any static archive, and asks whose the foreign files of its source are" $
      let crate name =
            (static name)
              { packageKind = PackageKindCrate,
                packageOutputs = []
              }
       in obligationsOf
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
      obligationsOf
        emptyManifest
          { manifestPackages =
              [ (static "plain")
                  { packageKind = PackageKindCrate,
                    packageOutputs = []
                  }
              ]
          }
        noInputs {oweInputsForeignSources = Map.fromList [(StorePath "/src/plain", ForeignSourceFiles [])]}
        `shouldBe` Right (Obligations [owed "plain" "1" SectionStatic [LicenseMIT] True False])

  describe "bestChoice" $ do
    let free license = PackageLicense license True
    -- What each choice owes: the GPL its source and notice, MIT and Apache
    -- their notice, and CC0 nothing.
    let owedBy licenses = concat [[ObligationNotice | any (`elem` [LicenseGPL3Only, LicenseMIT, LicenseApache2]) licenses], [ObligationSource | LicenseGPL3Only `elem` licenses]]
    it "takes nothing where nothing is accepted" $
      bestChoice (const False) owedBy (const True) ([free LicenseMIT] :| []) `shouldBe` Nothing

    it "takes, of those accepted, the one that asks least, preferring notices it can find, and else the first" $
      bestChoice
        (notElem (free LicenseCC0))
        owedBy
        (== LicenseApache2)
        ([free LicenseGPL3Only] :| [[free LicenseMIT], [free LicenseApache2], [free LicenseCC0]])
        `shouldBe` Just [free LicenseApache2]

  describe "resolveGraph" $ do
    let node key =
          Package
            { packageKey = key,
              packageName = key,
              packageVersion = "1",
              packageLicenses = [],
              packageSource = Nothing,
              packageSources = [],
              packageModified = ModifiedUnpatched,
              packageOutputs = [Output "out" (StorePath (Text.concat ["/nix/store/h-", key]))],
              packageLinksAgainst = [],
              packagePropagates = [],
              packageCompiledInWith = [],
              packageBuiltWith = [],
              packageLinkedIn = False,
              packageOurs = False,
              packageDistributed = False,
              packageKind = PackageKindNix,
              packageCompiler = Nothing,
              packageDirect = False
            }
    let flags packages = [(packageKey package, packageLinkedIn package, packageDirect package) | package <- packages]

    it "takes what what is distributed links against, and what that hands on, for linked in and built with directly, with what builds and is compiled in with those" $
      flags
        ( resolveGraph
            Set.empty
            [ (node "app")
                { packageDistributed = True,
                  packageOurs = True,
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
        `shouldBe` [ ("app", False, False),
                     ("lib", True, True),
                     ("handed-on", True, True),
                     ("static-dep", False, True),
                     ("generator", False, True),
                     ("compiler", False, True),
                     ("unrelated", False, False)
                   ]

    it "follows what is handed on through cycles, from everything what is distributed links against" $
      flags
        ( resolveGraph
            Set.empty
            [ (node "app")
                { packageDistributed = True,
                  packageLinksAgainst = ["a", "b"]
                },
              (node "a") {packagePropagates = ["c"]},
              node "b",
              (node "c") {packagePropagates = ["a"]}
            ]
        )
        `shouldBe` [ ("app", False, False),
                     ("a", True, True),
                     ("b", True, True),
                     ("c", True, True)
                   ]

    it "leaves how a library that what is distributed loads from the runtime closure is built to it" $
      flags
        ( resolveGraph
            (Set.fromList [StorePath "/nix/store/h-loaded"])
            [ (node "app")
                { packageDistributed = True,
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
        `shouldBe` [ ("app", False, False),
                     ("loaded", True, True),
                     ("its-static-dep", False, False),
                     ("its-compiler", False, False)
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
        `shouldBe` [ ("tool", False, False),
                     ("its-lib", False, False),
                     ("its-compiler", False, False)
                   ]

    it "treats a shipped package of ours as what is distributed" $
      flags
        ( resolveGraph
            (Set.fromList [StorePath "/nix/store/h-wrapped"])
            [ (node "wrapped")
                { packageOurs = True,
                  packageLinksAgainst = ["lib"],
                  packageBuiltWith = ["compiler"]
                },
              node "lib",
              node "compiler",
              (node "not-shipped")
                { packageOurs = True,
                  packageBuiltWith = ["other-compiler"]
                },
              node "other-compiler"
            ]
        )
        `shouldBe` [ ("wrapped", False, False),
                     ("lib", True, True),
                     ("compiler", False, True),
                     ("not-shipped", False, False),
                     ("other-compiler", False, False)
                   ]

  describe "renderOweProblem" $
    it "says what to do about every problem" $
      pureGoldenStringFile "test_resources/owe-problems.txt" $
        unlines $
          map
            renderOweProblem
            [ OweProblemOpaque "a",
              OweProblemUnmet "a" Nothing "users" ObligationRelinkable UnmetWithoutOwnSource,
              OweProblemUnmet "a" (Just "v") "users" (ObligationCombinedUnder LicenseGPL3Only) UnmetOurWorkIncompatible,
              OweProblemUnmet "a" Nothing "users" ObligationNetworkSource UnmetWithoutOwnSource,
              OweProblemUnmet "a" Nothing "users" ObligationAdvertisingAcknowledgement (UnmetUndeclared DeclarationAdvertisingAcknowledgement),
              OweProblemUnmet "a" Nothing "users" ObligationInstallationInformation (UnmetUndeclared DeclarationInstallationInformation),
              OweProblemUnmet "a" Nothing "users" ObligationNotice UnmetWithoutOwnSource,
              OweProblemUnmet "a" Nothing "users" ObligationSource UnmetWithoutOwnSource,
              OweProblemUnmet "a" Nothing "users" ObligationChangesStated UnmetWithoutOwnSource,
              OweProblemVendoredUnlicensed "a" "v",
              OweProblemLicenseTermsUnneeded "LicenseRef-a",
              OweProblemCombinationRefused "a" LicenseGPL2Only "b" LicenseApache2,
              OweProblemDeclarationUnneeded DeclarationAdvertisingAcknowledgement,
              OweProblemDeclarationUnneeded DeclarationInstallationInformation,
              OweProblemUnfree "a" [LicenseOther "unfree"],
              OweProblemUnknownPath (StorePath "/nix/store/h-a-1"),
              OweProblemUnparseableCabalFile "a",
              OweProblemUnclassifiedCSources "a" ["cbits/a.c", "cbits/b.c"],
              OweProblemCSourcesWithoutC "a",
              OweProblemStale "a",
              OweProblemStaleCSources "a",
              OweProblemDuplicateName SectionStatic "a" "1",
              OweProblemDuplicateName SectionDynamic "a" "1",
              OweProblemDuplicateName SectionShipped "a" "1",
              OweProblemDuplicateName SectionEmbedded "a" "1",
              OweProblemUseUnneeded "a" UseStatic,
              OweProblemUseUnneeded "a" UseDynamic,
              OweProblemUseUnneeded "a" UseShipped,
              OweProblemUseUnneeded "a" UseNone,
              OweProblemOpaqueUnneeded "a",
              OweProblemUnused "a",
              OweProblemUndecided "a" SharedLibrariesNone,
              OweProblemUndecided "a" SharedLibrariesHeld,
              OweProblemCrateSourceUnresolved "a",
              OweProblemMembersDiffer "a" "1",
              OweProblemNoForeignSource "a",
              OweProblemNoCabalFile "a",
              OweProblemSeveralCabalFiles "a" ["a.cabal", "b.cabal"],
              OweProblemCSourcesOverlap "a" "cbits/a.c",
              OweProblemCSourcesUnmatched "a" "cbits/",
              OweProblemVendoredUndeclared "a",
              OweProblemStaleVendored "a",
              OweProblemNoChoiceAccepted "a" SectionStatic [[LicenseGPL3Only], [LicenseMPL2, LicenseMIT]],
              OweProblemNoChoiceAccepted "a" SectionDynamic [[LicenseGPL3Only], [LicenseMPL2]],
              OweProblemNoChoiceAccepted "a" SectionShipped [[LicenseOther "unfree"], [LicenseOther "other-unfree"]],
              OweProblemNoChoiceAccepted "a" SectionEmbedded [[LicenseGPL3Only], [LicenseMPL2]],
              OweProblemNotAChoice "a" [LicenseISC] [[LicenseMIT], [LicenseApache2]],
              OweProblemChoiceUnneeded "a",
              OweProblemOurPathUnneeded (StorePath "/nix/store/h-a.desktop"),
              OweProblemCopyrightHeldUnneeded "a"
            ]
