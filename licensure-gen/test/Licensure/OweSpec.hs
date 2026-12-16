{-# LANGUAGE OverloadedStrings #-}

module Licensure.OweSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as Text
import Licensure
import Licensure.License (Act (..), Activation (..), Attested (..), Form (..), Obligation (..), OfProgram (..), Shown (..), Sourced (..), WholeGrant (..), WholeLicenses (..))
import Licensure.Licenses (Refusal (..))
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
              oweInputsObject = Set.empty,
              oweInputsScripts = Set.empty,
              oweInputsLoads = Map.empty,
              oweInputsForeignSources = Map.empty,
              oweInputsRootFiles = Map.empty,
              oweInputsChanged = Map.empty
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
              packageChanges = [],
              packageOutputs = [Output "out" (StorePath (Text.concat ["/nix/store/h-", name, "-", version]))],
              packageLinkedIn = False,
              packageCompiledInto = [],
              packageOurs = False,
              packageDistributed = False,
              packageKind = PackageKindHaskell,
              packageCompiler = Nothing,
              packageDirect = False
            }
    let static name = (package name "1" [ExpressionLeaf LicenseNameMIT]) {packageLinkedIn = True}
    -- A library that is no Haskell library, with what it holds declared.
    let cLibrary name = (package name "1" [ExpressionLeaf LicenseNameMIT]) {packageKind = PackageKindNix}
    let declaredNone = emptyPartOverride {partOverrideVendored = Just (VendoredDeclaration [] "Looked through.")}
    -- Inputs in which every Haskell library of the manifest compiles nothing
    -- but Haskell, and every package holds a static archive and object code,
    -- unless the inputs say otherwise.
    let withSources manifest inputs =
          inputs
            { oweInputsForeignSources =
                Map.union
                  (oweInputsForeignSources inputs)
                  (Map.fromList [(source, ForeignSourceFiles []) | p <- manifestPackages manifest, packageKind p == PackageKindHaskell, Just source <- [packageSource p]]),
              oweInputsStatic = Set.union (oweInputsStatic inputs) (Set.fromList [outputPath output | p <- manifestPackages manifest, output <- packageOutputs p]),
              oweInputsObject = Set.union (oweInputsObject inputs) (Set.fromList [outputPath output | p <- manifestPackages manifest, output <- packageOutputs p])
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
              owedPartForm = case use of
                SectionStatic -> FormObject
                SectionDynamic -> FormObject
                SectionShipped -> FormObject
                SectionEmbedded -> FormBoth,
              owedPartLicenses = licenses,
              owedPartChosenFrom = Nothing,
              owedPartSource = Just (StorePath (Text.concat ["/src/", name])),
              owedPartSources = [StorePath (Text.concat ["/src/", name])],
              owedPartOwedTo = case [obligation | (True, obligation) <- [(notice, ObligationShown ShownNotice), (source, ObligationSourced SourcedSource)]] of
                [] -> Map.empty
                obligations -> Map.singleton "recipients" obligations,
              owedPartChanges = [],
              owedPartVendored = [],
              owedPartOverridden = []
            }
    -- The default policy, declaring how we meet each of the given obligations,
    -- which no licenses page can.
    let declaring obligations = (manifestPolicy emptyManifest) {policyDeclared = Map.fromList [(obligation, "We do.") | obligation <- obligations]}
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
          { manifestPolicy = declaring (ObligationOfProgram OfProgramModificationPermitted : ObligationOfProgram OfProgramRuntimeNotices : gplDeclared),
            manifestPackages =
              [ static "a",
                (static "free") {packageLicenses = [ExpressionLeaf LicenseNameCC0]},
                package "l" "1" [ExpressionLeaf LicenseNameLGPL21Only],
                package "s" "2" [ExpressionLeaf LicenseNameGPL3Only],
                (package "ours" "1" []) {packageOurs = True}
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
              [ owed "a" "1" SectionStatic [LicenseNameMIT] True False,
                owed "free" "1" SectionStatic [LicenseNameCC0] False False,
                (owed "l" "1" SectionDynamic [LicenseNameLGPL21Only] True True) {owedPartOwedTo = Map.singleton "recipients" [ObligationShown ShownNotice, ObligationSourced SourcedSource, ObligationOfProgram OfProgramModificationPermitted, ObligationOfProgram OfProgramRuntimeNotices, ObligationOfProgram OfProgramReplaceable, ObligationAttested AttestedNoFurtherRestrictions, ObligationAttested AttestedNoConflictingObligations, ObligationAttested AttestedBuildScripts]},
                (owed "s" "2" SectionShipped [LicenseNameGPL3Only] True True) {owedPartOwedTo = Map.singleton "recipients" gplOwed},
                OwedPart "e" "3" SectionEmbedded FormBoth [LicenseNameMIT] Nothing Nothing [] (Map.singleton "recipients" [ObligationShown ShownNotice]) [] [] []
              ]
          )

    it "ships a part in the closure that holds a shared library but that nothing distributed links against or loads" $
      obligationsOf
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
        `shouldBe` Right (Obligations [(owed "gpl" "1" SectionShipped [LicenseNameGPL3Only] True True) {owedPartOwedTo = Map.singleton "recipients" gplOwed}])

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
            oweInputsObject = Set.fromList [StorePath "/nix/store/h-shipped-1", StorePath "/nix/store/h-shared-1"],
            oweInputsForeignSources = Map.fromList [(StorePath "/src/shipped", ForeignSourceFiles []), (StorePath "/src/shared", ForeignSourceFiles [])]
          }
        `shouldBe` Right
          ( Obligations
              [ owed "shared" "1" SectionDynamic [LicenseNameMIT] True False,
                owed "shipped" "1" SectionShipped [LicenseNameMIT] True False
              ]
          )

    it "takes what is shipped for source form where its outputs hold no object code, and for both where they hold scripts beside it, as what is loaded that holds scripts, and owes what its licenses ask of that form" $
      obligationsOf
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
              [ (owed "loaded" "1" SectionDynamic [LicenseNameZlib] True False) {owedPartForm = FormBoth},
                (owed "mixed" "1" SectionShipped [LicenseNameGPL3Only] True True)
                  { owedPartForm = FormBoth,
                    owedPartOwedTo = Map.singleton "recipients" gplOwed
                  },
                (owed "program" "1" SectionShipped [LicenseNameGPL3Only] True True) {owedPartOwedTo = Map.singleton "recipients" gplOwed},
                (owed "scripts" "1" SectionShipped [LicenseNameGPL3Only] True False)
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
      obligationsOf manifest inputs
        `shouldBe` Right
          ( Obligations
              [ (owed "compiled-scripts" "1" SectionShipped [LicenseNameGPL3Only] True True)
                  { owedPartOwedTo = Map.singleton "recipients" gplOwed,
                    owedPartOverridden = [Overridden "form" (Just "Its scripts are compiled to bytecode as they are installed.")]
                  },
                owed "program" "1" SectionShipped [LicenseNameMIT] True False
              ]
          )
      obligationsOf manifest {manifestParts = Map.insert "program" emptyPartOverride {partOverrideForm = Just (FormOverride FormObject "It is a program.")} (manifestParts manifest)} inputs
        `shouldBe` Left [OweProblemFormUnneeded "program" FormObject]

    it "loads a package that is linked against, in the closure and loaded" $
      run
        emptyManifest {manifestPackages = [static "l"]}
        noInputs
          { oweInputsClosure = [StorePath "/nix/store/h-l-1"],
            oweInputsLinked = Set.fromList [StorePath "/nix/store/h-l-1"]
          }
        `shouldBe` Right (Obligations [owed "l" "1" SectionDynamic [LicenseNameMIT] True False])

    it "asks how a package is used that what is distributed is built with directly but that is found nowhere in it" $
      run
        emptyManifest
          { manifestPackages =
              [ (package "compiler" "1" [ExpressionLeaf LicenseNameMIT]) {packageDirect = True},
                package "dependency-of-a-tool" "1" [ExpressionLeaf LicenseNameMIT]
              ]
          }
        noInputs
        `shouldBe` Left [OweProblemUnused "compiler"]

    it "takes what licensure knows about the use of a package it cannot decide, but not over what it derives, nor for what nothing distributed is built with" $
      run
        emptyManifest
          { manifestPackages =
              [ (cLibrary "compiler") {packageDirect = True},
                (package "tool" "1" [ExpressionLeaf LicenseNameMIT]) {packageDirect = True},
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
              [ (owed "compiler" "1" SectionStatic [LicenseNameMIT] True False)
                  { owedPartOverridden =
                      [ Overridden "vendored" (Just "Looked through."),
                        Overridden "use" (Just "Its runtime is compiled in.")
                      ]
                  },
                (owed "both-loaded" "1" SectionDynamic [LicenseNameMIT] True False) {owedPartOverridden = [Overridden "use" (Just "It is loaded with dlopen.")]},
                (owed "loaded" "1" SectionDynamic [LicenseNameMIT] True False) {owedPartOverridden = [Overridden "use" (Just "Not wrong.")]},
                (owed "both" "1" SectionShipped [LicenseNameMIT] True False) {owedPartOverridden = [Overridden "use" (Just "It is only shipped.")]},
                (owed "shipped" "1" SectionShipped [LicenseNameMIT] True False) {owedPartOverridden = [Overridden "use" (Just "Not wrong either.")]}
              ]
          )

    it "asks what code of other projects a part that is no Haskell library holds, and lists what is declared" $
      run
        emptyManifest
          { manifestPolicy = declaring [ObligationOfProgram OfProgramRuntimeNotices, ObligationAttested AttestedNoFurtherRestrictions, ObligationAttested AttestedNoConflictingObligations, ObligationAttested AttestedBuildScripts],
            manifestPackages =
              [ (cLibrary "undeclared") {packageLinkedIn = True},
                (cLibrary "declared") {packageLinkedIn = True},
                cLibrary "loaded"
              ],
            manifestParts =
              Map.fromList
                [ ("declared", emptyPartOverride {partOverrideVendored = Just (VendoredDeclaration [VendoredCode "v" [LicenseNameCC0]] "Its third_party holds v.")}),
                  ("loaded", emptyPartOverride {partOverrideVendored = Just (VendoredDeclaration [VendoredCode "w" [LicenseNameLGPL21Only], VendoredCode "x" [LicenseNameGPL3Only]] "Its lib holds w and x.")})
                ]
          }
        noInputs
          { oweInputsClosure = [StorePath "/nix/store/h-loaded-1"],
            oweInputsLinked = Set.fromList [StorePath "/nix/store/h-loaded-1"]
          }
        `shouldBe` Left
          [ OweProblemUnmet "loaded" (Just "w") "recipients" (Activation LicenseNameLGPL21Only "§6" (ObligationOfProgram OfProgramModificationPermitted)) UnmetUndeclared,
            OweProblemUnmet "loaded" (Just "x") "recipients" (Activation LicenseNameGPL3Only "§5(c)" (ObligationOfProgram (OfProgramCombinedUnder LicenseNameGPL3Only))) (UnmetOurWorkIncompatible IncompatibilityProprietary),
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
          { manifestPolicy = declaring [ObligationOfProgram OfProgramModificationPermitted, ObligationOfProgram OfProgramRuntimeNotices, ObligationAttested AttestedNoFurtherRestrictions, ObligationAttested AttestedNoConflictingObligations, ObligationAttested AttestedBuildScripts],
            manifestPackages = [cLibrary "loaded"],
            manifestParts =
              Map.fromList
                [("loaded", emptyPartOverride {partOverrideVendored = Just (VendoredDeclaration [VendoredCode "l" [LicenseNameLGPL21Only]] "Its lib holds l.")})]
          }
        noInputs
          { oweInputsClosure = [StorePath "/nix/store/h-loaded-1"],
            oweInputsLinked = Set.fromList [StorePath "/nix/store/h-loaded-1"]
          }
        `shouldBe` Right
          ( Obligations
              [ (owed "loaded" "1" SectionDynamic [LicenseNameMIT] True True)
                  { owedPartOwedTo = Map.singleton "recipients" [ObligationShown ShownNotice],
                    owedPartVendored = [OwedVendored "l" [LicenseNameLGPL21Only] (Map.singleton "recipients" [ObligationShown ShownNotice, ObligationSourced SourcedSource, ObligationOfProgram OfProgramModificationPermitted, ObligationOfProgram OfProgramRuntimeNotices, ObligationOfProgram OfProgramReplaceable, ObligationAttested AttestedNoFurtherRestrictions, ObligationAttested AttestedNoConflictingObligations, ObligationAttested AttestedBuildScripts])],
                    owedPartOverridden = [Overridden "vendored" (Just "Its lib holds l.")]
                  }
              ]
          )

    it "hands on the code of others a shipped part holds as it is, whatever its licenses, and owes its source if they ask for it" $
      run
        emptyManifest
          { manifestPolicy = declaring gplDeclared,
            manifestPackages = [cLibrary "shipped"],
            manifestParts =
              Map.fromList
                [("shipped", emptyPartOverride {partOverrideVendored = Just (VendoredDeclaration [VendoredCode "g" [LicenseNameGPL3Only]] "Its lib holds g.")})]
          }
        noInputs {oweInputsClosure = [StorePath "/nix/store/h-shipped-1"]}
        `shouldBe` Right
          ( Obligations
              [ (owed "shipped" "1" SectionShipped [LicenseNameMIT] True True)
                  { owedPartOwedTo = Map.singleton "recipients" [ObligationShown ShownNotice],
                    owedPartVendored = [OwedVendored "g" [LicenseNameGPL3Only] (Map.singleton "recipients" gplOwed)],
                    owedPartOverridden = [Overridden "vendored" (Just "Its lib holds g.")]
                  }
              ]
          )

    it "lists the code of other projects that is declared, with what each owes" $
      run
        emptyManifest
          { manifestPackages = [(cLibrary "declared") {packageLinkedIn = True}],
            manifestParts = Map.fromList [("declared", emptyPartOverride {partOverrideVendored = Just (VendoredDeclaration [VendoredCode "v" [LicenseNameCC0], VendoredCode "w" [LicenseNameMIT]] "Its third_party holds v and w.")})]
          }
        noInputs
        `shouldBe` Right
          ( Obligations
              [ (owed "declared" "1" SectionStatic [LicenseNameMIT] True False)
                  { owedPartVendored = [OwedVendored "v" [LicenseNameCC0] Map.empty, OwedVendored "w" [LicenseNameMIT] (Map.singleton "recipients" [ObligationShown ShownNotice])],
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
              [ (owed "a" "1" SectionStatic [LicenseNameMIT] True False)
                  { owedPartVendored = [OwedVendored "v" [LicenseNameMIT] (Map.singleton "recipients" [ObligationShown ShownNotice]), OwedVendored "w" [LicenseNameCC0] Map.empty],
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
                      { partOverrideCSources = Just (CSources ["./"] [VendoredSources "v" [LicenseNameMIT] ["v"]] []),
                        partOverrideReason = Just "All of its C is its own, but v."
                      }
                  )
                ]
          }
        noInputs {oweInputsForeignSources = Map.fromList [(StorePath "/src/a", ForeignSourceFiles ["a.c", "sub/b.h", "v"])]}
        `shouldBe` Right
          ( Obligations
              [ (owed "a" "1" SectionStatic [LicenseNameMIT] True False)
                  { owedPartVendored = [OwedVendored "v" [LicenseNameMIT] (Map.singleton "recipients" [ObligationShown ShownNotice])],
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
                                [VendoredSources "v" [LicenseNameMIT] ["cbits/v.c", "cbits/x/x.c", "twice.c"]]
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
            manifestKnown = Map.fromList [("known", emptyPartOverride {partOverrideCSources = Just (CSources ["c.c"] [VendoredSources "v" [LicenseNameMIT] ["v/"]] [])})]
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
              [ (owed "known" "1" SectionStatic [LicenseNameMIT] True False)
                  { owedPartVendored = [OwedVendored "v" [LicenseNameMIT] (Map.singleton "recipients" [ObligationShown ShownNotice])],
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
                    packageLicenses = [ExpressionLeaf LicenseNameBSD3Clause, ExpressionLeaf LicenseNameISC]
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
              [ (owed "ours" "1" SectionStatic [LicenseNameBSD3Clause, LicenseNameISC] False False)
                  { owedPartVendored = [OwedVendored "v" [LicenseNameMIT] (Map.singleton "recipients" [ObligationShown ShownNotice])],
                    owedPartOverridden = [Overridden "cSources" Nothing]
                  }
              ]
          )

    it "holds the code of other projects a library whose copyright is held compiles to what its licenses ask of what it is compiled into" $
      run
        emptyManifest
          { manifestPolicy = declaring [ObligationOfProgram OfProgramRuntimeNotices, ObligationAttested AttestedNoFurtherRestrictions, ObligationAttested AttestedNoConflictingObligations, ObligationAttested AttestedBuildScripts],
            manifestCopyrightHeld = Map.fromList [(name, "Its author wrote all of it.") | name <- ["ours", "also-ours"]],
            manifestPackages =
              [ (static "ours") {packageOurs = True},
                (static "also-ours") {packageOurs = True}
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

    it "lists a distributed package that isOurs does not claim as shipped, whatever loads it" $
      run
        emptyManifest
          { manifestPolicy = declaring gplDeclared,
            manifestPackages =
              [ (package "git" "1" [ExpressionLeaf LicenseNameGPL3Only])
                  { packageDistributed = True,
                    packageLinkedIn = True
                  }
              ]
          }
        noInputs
          { oweInputsClosure = [StorePath "/nix/store/h-git-1"],
            oweInputsLinked = Set.fromList [StorePath "/nix/store/h-git-1"]
          }
        `shouldBe` Right (Obligations [(owed "git" "1" SectionShipped [LicenseNameGPL3Only] True True) {owedPartOwedTo = Map.singleton "recipients" gplOwed}])

    it "finds the code a Haskell library vendors, and records the overrides of its licenses" $
      run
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
              [ (owed "a" "1" SectionStatic [LicenseNameMIT] True False)
                  { owedPartVendored = [OwedVendored "v" [LicenseNameMIT] (Map.singleton "recipients" [ObligationShown ShownNotice]), OwedVendored "w" [LicenseNameCC0] Map.empty],
                    owedPartOverridden =
                      [ Overridden "licenses" (Just "Its C is all vendored."),
                        Overridden "cSources" (Just "Its C is all vendored.")
                      ]
                  }
              ]
          )

    it "applies an override of the licenses and of the obligations, saying why" $
      run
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
              [ (owed "s" "1" SectionShipped [LicenseNameGPL2Only] True False)
                  { owedPartOwedTo = Map.singleton "recipients" [ObligationShown ShownNotice, ObligationAttested AttestedNoFurtherRestrictions, ObligationAttested AttestedNoConflictingObligations],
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

    it "reports an override of the user's that is about no version or output found" $
      run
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
                        partOverrideLicenses = Just [LicenseNameMIT]
                      }
                  ),
                  ("f", emptyPartOverride {partOverrideVersions = Just ["2"]})
                ],
            manifestExtraParts = [ExtraPart "e" "1" [LicenseNameMIT] SectionEmbedded, ExtraPart "f" "1" [LicenseNameMIT] SectionEmbedded]
          }
        noInputs {oweInputsClosure = [StorePath "/nix/store/h-s-1"]}
        `shouldBe` Left [OweProblemForbidden "s" Nothing "recipients" (LicenseNameOther "unfree") (ActRun :| [ActConvey]), OweProblemStale "f", OweProblemStale "s"]

    it "takes what licensure knows where the user overrides nothing, and the user's override whole where they do" $
      run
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
              [ (owed "k" "1" SectionShipped [LicenseNameGPL2Only] True True)
                  { owedPartOwedTo = Map.singleton "recipients" gplOwed,
                    owedPartOverridden = [Overridden "licenses" (Just "k reason")]
                  },
                (owed "u" "1" SectionShipped [LicenseNameGPL3Only] True True)
                  { owedPartOwedTo = Map.singleton "recipients" gplOwed,
                    owedPartOverridden = [Overridden "licenses" Nothing]
                  }
              ]
          )

    it "never reports what licensure knows as stale" $
      run
        emptyManifest
          { manifestPackages = [package "runtime" "1" [ExpressionLeaf LicenseNameMIT]],
            manifestKnown =
              Map.fromList
                [ ("absent", emptyPartOverride {partOverrideLicenses = Just [LicenseNameMIT]}),
                  ("runtime", emptyPartOverride {partOverrideCSources = Just (CSources [] [] [])})
                ]
          }
        noInputs {oweInputsClosure = [StorePath "/nix/store/h-runtime-1"]}
        `shouldBe` Right (Obligations [(owed "runtime" "1" SectionShipped [LicenseNameMIT] True False) {owedPartOverridden = [Overridden "cSources" Nothing]}])

    it "takes the source of a package from another of the same name and version that only copies its outputs" $
      run
        emptyManifest
          { manifestPolicy = declaring gplDeclared,
            manifestPackages =
              [ (package "s" "1" [ExpressionLeaf LicenseNameGPL3Only]) {packageSources = [StorePath "/src/s", StorePath "/patch/s"]},
                (package "s" "1" [ExpressionLeaf LicenseNameGPL3Only])
                  { packageSource = Nothing,
                    packageSources = [],
                    packageChanges = [],
                    packageOutputs = [Output "out" (StorePath "/nix/store/h-more-s-1")],
                    packageKind = PackageKindNix
                  }
              ]
          }
        noInputs {oweInputsClosure = [StorePath "/nix/store/h-s-1", StorePath "/nix/store/h-more-s-1"]}
        `shouldBe` Right
          ( Obligations
              [ (owed "s" "1" SectionShipped [LicenseNameGPL3Only] True True)
                  { owedPartSources = [StorePath "/src/s", StorePath "/patch/s"],
                    owedPartOwedTo = Map.singleton "recipients" gplOwed
                  }
              ]
          )

    it "merges packages of the same name and version, loaded if either is" $
      run
        emptyManifest
          { manifestPolicy = declaring lgplLoadedDeclared,
            manifestPackages =
              [ (package "l" "1" [ExpressionLeaf LicenseNameLGPL21Only]) {packageSources = [StorePath "/src/l"]},
                (package "l" "1" [ExpressionLeaf LicenseNameLGPL21Only])
                  { packageSource = Nothing,
                    packageSources = [StorePath "/patch/l"],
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
              [ (owed "l" "1" SectionDynamic [LicenseNameLGPL21Only] True True)
                  { owedPartSources = [StorePath "/src/l", StorePath "/patch/l"],
                    owedPartOwedTo = Map.singleton "recipients" [ObligationShown ShownNotice, ObligationSourced SourcedSource, ObligationOfProgram OfProgramModificationPermitted, ObligationOfProgram OfProgramRuntimeNotices, ObligationOfProgram OfProgramReplaceable, ObligationAttested AttestedNoFurtherRestrictions, ObligationAttested AttestedNoConflictingObligations, ObligationAttested AttestedBuildScripts]
                  }
              ]
          )

    it "merges packages of the same name and version that are compiled in" $
      run
        emptyManifest
          { manifestPackages =
              [ static "a",
                (static "a")
                  { packageSource = Nothing,
                    packageSources = [StorePath "/patch/a"],
                    packageChanges = [],
                    packageOutputs = [Output "static" (StorePath "/nix/store/h-a-1-static")]
                  }
              ]
          }
        noInputs
        `shouldBe` Right (Obligations [(owed "a" "1" SectionStatic [LicenseNameMIT] True False) {owedPartSources = [StorePath "/src/a", StorePath "/patch/a"]}])

    it "reports packages of the same name and version under different licenses" $
      run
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
      run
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
      run
        emptyManifest
          { manifestPackages =
              [ (package "a" "2" [ExpressionLeaf LicenseNameMIT]) {packageLinkedIn = True},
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
              [ owed "a" "1" SectionStatic [LicenseNameMIT] True False,
                owed "a" "2" SectionStatic [LicenseNameMIT] True False,
                owed "b" "1" SectionStatic [LicenseNameMIT] True False,
                owed "l" "1" SectionDynamic [LicenseNameMIT] True False,
                owed "l" "2" SectionDynamic [LicenseNameMIT] True False
              ]
          )

    it "reports the problems of parts by name and then version" $
      run
        emptyManifest
          { manifestPolicy = declaring gplCombinedDeclared,
            manifestPackages =
              [ (package "b" "1" [ExpressionLeaf LicenseNameGPL3Only]) {packageLinkedIn = True},
                (package "a" "2" [ExpressionLeaf LicenseNameGPL3Only]) {packageLinkedIn = True}
              ]
          }
        noInputs
        `shouldBe` Left
          [ OweProblemUnmet "a" Nothing "recipients" (Activation LicenseNameGPL3Only "§5(c)" (ObligationOfProgram (OfProgramCombinedUnder LicenseNameGPL3Only))) (UnmetOurWorkIncompatible IncompatibilityProprietary),
            OweProblemUnmet "b" Nothing "recipients" (Activation LicenseNameGPL3Only "§5(c)" (ObligationOfProgram (OfProgramCombinedUnder LicenseNameGPL3Only))) (UnmetOurWorkIncompatible IncompatibilityProprietary)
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
              [ (owed "scripts" "1" SectionShipped [LicenseNameMIT] True False)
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

    it "owes what the policy declares a license it does not know asks, and refuses one it declares nothing of, which permits nothing" $
      run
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
                    (package "app" "1" [ExpressionLeaf (LicenseNameOther "LicenseRef-Ours")])
                      { packageOurs = True,
                        packageDistributed = True
                      }
                  ]
              }
      let inputs = noInputs {oweInputsClosure = [StorePath "/nix/store/h-app-1"]}
      run unread inputs
        `shouldBe` Left
          [ OweProblemUnmet "lgpl" Nothing "recipients" (Activation LicenseNameLGPL3Only "§4" (ObligationOfProgram OfProgramModificationPermitted)) UnmetUndeclared,
            OweProblemUnmet "lgpl" Nothing "recipients" (Activation LicenseNameLGPL3Only "§4(d)" (ObligationOfProgram OfProgramRelinkable)) UnmetWithoutRelinking
          ]
      run unread {manifestPolicy = (manifestPolicy unread) {policyLicenseTerms = Map.fromList [("LicenseRef-Ours", LicenseTerms AsksNothing "It permits everything.")]}} inputs
        `shouldBe` Left
          [ OweProblemUnmet "lgpl" Nothing "recipients" (Activation LicenseNameLGPL3Only "§4(d)" (ObligationOfProgram OfProgramRelinkable)) UnmetWithoutRelinking
          ]

    it "lists what is owed under a license the policy declares" $
      run
        emptyManifest
          { manifestPolicy =
              (manifestPolicy emptyManifest)
                { policyLicenseTerms = Map.fromList [("LicenseRef-Notice", LicenseTerms AsksNotice "It asks that its notice be kept.")]
                },
            manifestPackages = [(static "notice") {packageLicenses = [ExpressionLeaf (LicenseNameOther "LicenseRef-Notice")]}]
          }
        noInputs
        `shouldBe` Right (Obligations [owed "notice" "1" SectionStatic [LicenseNameOther "LicenseRef-Notice"] True False])

    it "lists what is owed under a license licensure does not know with an exception it knows, as the policy declares" $
      run
        emptyManifest
          { manifestPolicy =
              (manifestPolicy emptyManifest)
                { policyLicenseTerms = Map.fromList [("LicenseRef-Notice WITH LLVM-exception", LicenseTerms AsksNotice "It asks that its notice be kept.")]
                },
            manifestPackages = [(static "notice") {packageLicenses = [ExpressionLeaf (LicenseNameWith (LicenseNameOther "LicenseRef-Notice") ExceptionNameLLVM)]}]
          }
        noInputs
        `shouldBe` Right (Obligations [owed "notice" "1" SectionStatic [LicenseNameWith (LicenseNameOther "LicenseRef-Notice") ExceptionNameLLVM] True False])

    it "reports a declaration of a license no part is under, or that licensure knows" $
      run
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
                    (Map.fromList [(obligation, "We do.") | obligation <- [ObligationAttested AttestedNoFurtherRestrictions, ObligationAttested AttestedNoConflictingObligations, ObligationAttested AttestedChangesLicensed, ObligationAttested AttestedBuildScripts]])
                    Map.empty
                    Map.empty,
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
      run manifest inputs
        `shouldBe` Left [OweProblemUnmet "tool" Nothing "users" (Activation LicenseNameAGPL3Only "§13" (ObligationSourced SourcedNetworkSource)) UnmetWithoutOwnSource]
      run
        manifest
          { manifestPolicy = (manifestPolicy manifest) {policyDeclared = Map.empty},
            manifestParts = Map.singleton "tool" emptyPartOverride {partOverrideObligations = Just (ObligationsOverride Nothing Nothing (Just Waived) "Nothing that users use over a network runs it.")}
          }
        inputs
        `shouldBe` Right
          ( Obligations
              [ (owed "tool" "1" SectionShipped [LicenseNameAGPL3Only] False False)
                  { owedPartOverridden = [Overridden "obligations.networkSource" (Just "Nothing that users use over a network runs it.")],
                    owedPartChanges = [StorePath "/changes/tool"]
                  }
              ]
          )

    it "waives the source a part owes for the code of others it holds where an override says its source is not owed" $
      run
        emptyManifest
          { manifestPolicy = declaring [ObligationAttested AttestedNoFurtherRestrictions, ObligationAttested AttestedNoConflictingObligations],
            manifestPackages = [cLibrary "c"],
            manifestParts =
              Map.singleton
                "c"
                emptyPartOverride
                  { partOverrideVendored = Just (VendoredDeclaration [VendoredCode "g" [LicenseNameGPL3Only]] "Its lib holds g."),
                    partOverrideObligations = Just (ObligationsOverride Nothing (Just Waived) Nothing "The source is offered in writing.")
                  }
          }
        noInputs {oweInputsClosure = [StorePath "/nix/store/h-c-1"]}
        `shouldBe` Right
          ( Obligations
              [ (owed "c" "1" SectionShipped [LicenseNameMIT] True False)
                  { owedPartVendored = [OwedVendored "g" [LicenseNameGPL3Only] (Map.singleton "recipients" [ObligationShown ShownNotice, ObligationAttested AttestedNoFurtherRestrictions, ObligationAttested AttestedNoConflictingObligations])],
                    owedPartOverridden =
                      [ Overridden "vendored" (Just "Its lib holds g."),
                        Overridden "obligations.source" (Just "The source is offered in writing.")
                      ]
                  }
              ]
          )

    it "refuses parts in one whole whose licenses may not be combined, though what is ours may be under each" $
      run
        emptyManifest
          { manifestPolicy = Policy (Map.singleton "recipients" recipients {audienceOwnSource = OwnSourceReceived}) (Map.fromList [(obligation, "We do.") | obligation <- gplCombinedDeclared]) Map.empty Map.empty,
            manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
            manifestPackages =
              [ (package "app" "1" [ExpressionLeaf LicenseNameMIT])
                  { packageOurs = True,
                    packageDistributed = True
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

    it "refuses a program of others shipped beside what is ours whose license asks that it is offered whole with what it loads under it, where what it loads may not be" $
      run
        emptyManifest
          { manifestPolicy = Policy (Map.singleton "recipients" recipients {audienceOwnSource = OwnSourceReceived}) (Map.fromList [(obligation, "We do.") | obligation <- gplDeclared]) Map.empty Map.empty,
            manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
            manifestPackages =
              [ (package "app" "1" [ExpressionLeaf LicenseNameMIT])
                  { packageOurs = True,
                    packageDistributed = True
                  },
                package "tool" "1" [ExpressionLeaf LicenseNameGPL2Only],
                package "lib" "1" [ExpressionLeaf LicenseNameApache2]
              ]
          }
        noInputs
          { oweInputsClosure = [StorePath "/nix/store/h-app-1", StorePath "/nix/store/h-tool-1", StorePath "/nix/store/h-lib-1"],
            oweInputsObject = Set.fromList [StorePath "/nix/store/h-tool-1", StorePath "/nix/store/h-lib-1"],
            oweInputsLoads = Map.singleton (StorePath "/nix/store/h-tool-1") (Set.singleton (StorePath "/nix/store/h-lib-1"))
          }
        `shouldBe` Left
          [ OweProblemProgramCombinationRefused
              "tool"
              "tool"
              LicenseNameGPL2Only
              "lib"
              Refusal
                { refusalLicense = LicenseNameApache2,
                  refusalGrants = [WholeGrant LicenseNameApache2 "§4" (WholeLicensesOnly [LicenseNameGPL3Only, LicenseNameGPL3OrLater, LicenseNameAGPL3Only, LicenseNameAGPL3OrLater])]
                }
          ]

    it "lists what is compiled into a program of others as shipped with it, in object form, and refuses it where the license of that program asks for the whole of it, and that of what is compiled in may not be" $
      run
        emptyManifest
          { manifestPolicy = Policy (Map.singleton "recipients" recipients {audienceOwnSource = OwnSourceReceived}) (Map.fromList [(obligation, "We do.") | obligation <- gplDeclared]) Map.empty Map.empty,
            manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
            manifestPackages =
              [ (package "app" "1" [ExpressionLeaf LicenseNameMIT])
                  { packageOurs = True,
                    packageDistributed = True
                  },
                package "tool" "1" [ExpressionLeaf LicenseNameGPL2Only],
                (package "slib" "1" [ExpressionLeaf LicenseNameApache2]) {packageCompiledInto = ["/drv/tool-1"]}
              ]
          }
        noInputs
          { oweInputsClosure = [StorePath "/nix/store/h-app-1", StorePath "/nix/store/h-tool-1"],
            oweInputsObject = Set.fromList [StorePath "/nix/store/h-tool-1"],
            oweInputsStatic = Set.fromList [StorePath "/nix/store/h-slib-1"]
          }
        `shouldBe` Left
          [ OweProblemProgramCombinationRefused
              "tool"
              "tool"
              LicenseNameGPL2Only
              "slib"
              Refusal
                { refusalLicense = LicenseNameApache2,
                  refusalGrants = [WholeGrant LicenseNameApache2 "§4" (WholeLicensesOnly [LicenseNameGPL3Only, LicenseNameGPL3OrLater, LicenseNameAGPL3Only, LicenseNameAGPL3OrLater])]
                }
          ]

    it "owes the notice of what is compiled into a program of others, which is shipped with it in object form" $
      fmap
        (map (\part -> (owedPartName part, owedPartUse part, owedPartForm part, owedPartOwedTo part)) . unObligations)
        ( run
            emptyManifest
              { manifestPolicy = Policy (Map.singleton "recipients" recipients {audienceOwnSource = OwnSourceReceived}) Map.empty Map.empty Map.empty,
                manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
                manifestPackages =
                  [ (package "app" "1" [ExpressionLeaf LicenseNameMIT])
                      { packageOurs = True,
                        packageDistributed = True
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
        )
        `shouldBe` Right
          [ ("slib", SectionShipped, FormObject, Map.singleton "recipients" [ObligationShown ShownNotice]),
            ("tool", SectionShipped, FormObject, Map.singleton "recipients" [ObligationShown ShownNotice])
          ]

    it "owes nothing of the source of a program of others for what under the LGPL it loads, which a file of its own holds, so that it can be replaced" $
      fmap
        (map (\part -> (owedPartName part, owedPartOwedTo part)) . unObligations)
        ( run
            emptyManifest
              { manifestPolicy = Policy (Map.singleton "recipients" recipients) (Map.fromList [(obligation, "We do.") | obligation <- gplDeclared]) Map.empty Map.empty,
                manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
                manifestPackages =
                  [ (package "app" "1" [ExpressionLeaf LicenseNameMIT])
                      { packageOurs = True,
                        packageDistributed = True
                      },
                    package "tool" "1" [ExpressionLeaf LicenseNameMIT],
                    package "lib" "1" [ExpressionLeaf LicenseNameLGPL21Only]
                  ]
              }
            noInputs
              { oweInputsClosure = [StorePath "/nix/store/h-app-1", StorePath "/nix/store/h-tool-1", StorePath "/nix/store/h-lib-1"],
                oweInputsObject = Set.fromList [StorePath "/nix/store/h-tool-1", StorePath "/nix/store/h-lib-1"],
                oweInputsLoads = Map.singleton (StorePath "/nix/store/h-tool-1") (Set.singleton (StorePath "/nix/store/h-lib-1"))
              }
        )
        `shouldBe` Right
          [ ("lib", Map.singleton "recipients" [ObligationShown ShownNotice, ObligationSourced SourcedSource, ObligationAttested AttestedNoFurtherRestrictions, ObligationAttested AttestedNoConflictingObligations, ObligationAttested AttestedBuildScripts]),
            ("tool", Map.singleton "recipients" [ObligationShown ShownNotice])
          ]

    it "owes the source of a program of others that what is under the LGPL is compiled into, so that it can be relinked" $
      fmap
        (map (\part -> (owedPartName part, owedPartOwedTo part)) . unObligations)
        ( run
            emptyManifest
              { manifestPolicy = Policy (Map.singleton "recipients" recipients) (Map.fromList [(obligation, "We do.") | obligation <- gplDeclared]) Map.empty Map.empty,
                manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
                manifestPackages =
                  [ (package "app" "1" [ExpressionLeaf LicenseNameMIT])
                      { packageOurs = True,
                        packageDistributed = True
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
        )
        `shouldBe` Right
          [ ("lib", Map.singleton "recipients" [ObligationShown ShownNotice, ObligationSourced SourcedSource, ObligationAttested AttestedNoFurtherRestrictions, ObligationAttested AttestedNoConflictingObligations, ObligationAttested AttestedBuildScripts]),
            ("tool", Map.singleton "recipients" [ObligationShown ShownNotice, ObligationSourced SourcedSource])
          ]

    it "refuses what a program of others loads where its terms ask that the program may be modified, and the licenses of the program do not permit every act" $
      run
        emptyManifest
          { manifestPolicy = Policy (Map.singleton "recipients" recipients {audienceCommercial = CommercialNone}) (Map.fromList [(obligation, "We do.") | obligation <- gplDeclared]) Map.empty Map.empty,
            manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
            manifestPackages =
              [ (package "app" "1" [ExpressionLeaf LicenseNameMIT])
                  { packageOurs = True,
                    packageDistributed = True
                  },
                package "tool" "1" [ExpressionLeaf LicenseNameArtistic1],
                package "lib" "1" [ExpressionLeaf LicenseNameLGPL21Only]
              ]
          }
        noInputs
          { oweInputsClosure = [StorePath "/nix/store/h-app-1", StorePath "/nix/store/h-tool-1", StorePath "/nix/store/h-lib-1"],
            oweInputsObject = Set.fromList [StorePath "/nix/store/h-tool-1", StorePath "/nix/store/h-lib-1"],
            oweInputsLoads = Map.singleton (StorePath "/nix/store/h-tool-1") (Set.singleton (StorePath "/nix/store/h-lib-1"))
          }
        `shouldBe` Left
          [ OweProblemProgramUnmet "tool" "lib" "recipients" (Activation LicenseNameLGPL21Only "§6" (ObligationOfProgram OfProgramModificationPermitted)) UnmetUndeclared
          ]

    it "checks what is distributed as a whole with what it loads, as it does a program of others" $
      run
        emptyManifest
          { manifestPolicy = Policy (Map.singleton "recipients" recipients {audienceOwnSource = OwnSourceReceived}) (Map.fromList [(obligation, "We do.") | obligation <- gplDeclared]) Map.empty Map.empty,
            manifestPackages =
              [ (package "tool" "1" [ExpressionLeaf LicenseNameGPL2Only]) {packageDistributed = True},
                package "lib" "1" [ExpressionLeaf LicenseNameApache2]
              ]
          }
        noInputs
          { oweInputsClosure = [StorePath "/nix/store/h-tool-1", StorePath "/nix/store/h-lib-1"],
            oweInputsObject = Set.fromList [StorePath "/nix/store/h-tool-1", StorePath "/nix/store/h-lib-1"],
            oweInputsLinked = Set.fromList [StorePath "/nix/store/h-lib-1"],
            oweInputsLoads = Map.singleton (StorePath "/nix/store/h-tool-1") (Set.singleton (StorePath "/nix/store/h-lib-1"))
          }
        `shouldBe` Left
          [ OweProblemProgramCombinationRefused
              "tool"
              "tool"
              LicenseNameGPL2Only
              "lib"
              Refusal
                { refusalLicense = LicenseNameApache2,
                  refusalGrants = [WholeGrant LicenseNameApache2 "§4" (WholeLicensesOnly [LicenseNameGPL3Only, LicenseNameGPL3OrLater, LicenseNameAGPL3Only, LicenseNameAGPL3OrLater])]
                }
          ]

    it "takes neither the other outputs of a program, nor another version of what it loads, to be in its whole" $
      fmap
        (map owedPartName . unObligations)
        ( run
            emptyManifest
              { manifestPolicy = Policy (Map.singleton "recipients" recipients {audienceOwnSource = OwnSourceReceived}) (Map.fromList [(obligation, "We do.") | obligation <- gplDeclared]) Map.empty Map.empty,
                manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
                manifestPackages =
                  [ (package "app" "1" [ExpressionLeaf LicenseNameMIT])
                      { packageOurs = True,
                        packageDistributed = True
                      },
                    (package "tool" "1" [ExpressionLeaf LicenseNameGPL2Only])
                      { packageOutputs = [Output "out" (StorePath "/nix/store/h-tool-1"), Output "lib" (StorePath "/nix/store/h-tool-1-lib")]
                      },
                    package "lib" "1" [ExpressionLeaf LicenseNameMIT],
                    package "lib" "2" [ExpressionLeaf LicenseNameApache2],
                    package "other" "1" [ExpressionLeaf LicenseNameApache2]
                  ]
              }
            noInputs
              { oweInputsClosure = map StorePath ["/nix/store/h-app-1", "/nix/store/h-tool-1", "/nix/store/h-tool-1-lib", "/nix/store/h-lib-1", "/nix/store/h-lib-2", "/nix/store/h-other-1"],
                oweInputsObject = Set.fromList (map StorePath ["/nix/store/h-tool-1", "/nix/store/h-tool-1-lib", "/nix/store/h-lib-1", "/nix/store/h-lib-2"]),
                oweInputsLoads = Map.singleton (StorePath "/nix/store/h-tool-1") (Set.fromList (map StorePath ["/nix/store/h-tool-1-lib", "/nix/store/h-lib-1"]))
              }
        )
        `shouldBe` Right ["lib", "lib", "other", "tool"]

    it "owes nothing of what is compiled into a program of others to those who only use it over a network, where its license asks nothing of that" $
      fmap
        (map (\part -> (owedPartName part, owedPartOwedTo part)) . unObligations)
        ( run
            emptyManifest
              { manifestPolicy =
                  Policy
                    ( Map.singleton
                        "visitors"
                        recipients
                          { audienceBinaries = BinariesWithheld,
                            audienceNetwork = NetworkInteraction
                          }
                    )
                    Map.empty
                    Map.empty
                    Map.empty,
                manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
                manifestPackages =
                  [ (package "app" "1" [ExpressionLeaf LicenseNameMIT])
                      { packageOurs = True,
                        packageDistributed = True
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
        )
        `shouldBe` Right [("lib", Map.empty), ("tool", Map.empty)]

    it "holds the runtime of GCC loaded into a program of others in object form to what its exception asks of what it is compiled into" $
      run
        emptyManifest
          { manifestPolicy = Policy (Map.singleton "recipients" recipients {audienceOwnSource = OwnSourceReceived}) (Map.fromList [(obligation, "We do.") | obligation <- gplDeclared]) Map.empty Map.empty,
            manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
            manifestPackages =
              [ (package "app" "1" [ExpressionLeaf LicenseNameMIT])
                  { packageOurs = True,
                    packageDistributed = True
                  },
                package "tool" "1" [ExpressionLeaf LicenseNameMIT],
                package "runtime" "1" [ExpressionLeaf (LicenseNameWith LicenseNameGPL3OrLater ExceptionNameGCC31)]
              ]
          }
        noInputs
          { oweInputsClosure = map StorePath ["/nix/store/h-app-1", "/nix/store/h-tool-1", "/nix/store/h-runtime-1"],
            oweInputsObject = Set.fromList (map StorePath ["/nix/store/h-tool-1", "/nix/store/h-runtime-1"]),
            oweInputsLoads = Map.singleton (StorePath "/nix/store/h-tool-1") (Set.singleton (StorePath "/nix/store/h-runtime-1"))
          }
        `shouldBe` Left
          [ OweProblemProgramUnmet "tool" "runtime" "recipients" (Activation (LicenseNameWith LicenseNameGPL3OrLater ExceptionNameGCC31) "§1" (ObligationAttested AttestedEligibleCompilation)) UnmetUndeclared
          ]

    it "owes the source of a program of others where what it loads asks for that of what it is loaded into, from those who receive it or use it over a network" $
      fmap
        (map (\part -> (owedPartName part, owedPartOwedTo part)) . unObligations)
        ( run
            emptyManifest
              { manifestPolicy =
                  Policy
                    ( Map.fromList
                        [ ("recipients", recipients),
                          ( "visitors",
                            recipients
                              { audienceBinaries = BinariesWithheld,
                                audienceNetwork = NetworkInteraction
                              }
                          )
                        ]
                    )
                    (Map.fromList [(obligation, "We do.") | obligation <- gplDeclared])
                    Map.empty
                    Map.empty,
                manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
                manifestPackages =
                  [ (package "app" "1" [ExpressionLeaf LicenseNameMIT])
                      { packageOurs = True,
                        packageDistributed = True
                      },
                    package "tool" "1" [ExpressionLeaf LicenseNameAGPL3Only],
                    package "db" "1" [ExpressionLeaf LicenseNameSleepycat],
                    package "lib" "1" [ExpressionLeaf LicenseNameAGPL3Only]
                  ]
              }
            noInputs
              { oweInputsClosure = map StorePath ["/nix/store/h-app-1", "/nix/store/h-tool-1", "/nix/store/h-db-1", "/nix/store/h-lib-1"],
                oweInputsObject = Set.fromList (map StorePath ["/nix/store/h-tool-1", "/nix/store/h-db-1", "/nix/store/h-lib-1"]),
                oweInputsLoads = Map.singleton (StorePath "/nix/store/h-tool-1") (Set.fromList (map StorePath ["/nix/store/h-db-1", "/nix/store/h-lib-1"]))
              }
        )
        `shouldBe` Right
          [ ("db", Map.singleton "recipients" [ObligationShown ShownNotice, ObligationSourced SourcedSource]),
            ("lib", Map.singleton "recipients" [ObligationShown ShownNotice, ObligationSourced SourcedSource, ObligationAttested AttestedNoFurtherRestrictions, ObligationAttested AttestedNoConflictingObligations, ObligationAttested AttestedBuildScripts]),
            ( "tool",
              Map.fromList
                [ ("recipients", [ObligationShown ShownNotice, ObligationSourced SourcedSource, ObligationAttested AttestedNoFurtherRestrictions, ObligationAttested AttestedNoConflictingObligations, ObligationAttested AttestedBuildScripts]),
                  ("visitors", [ObligationSourced SourcedSource])
                ]
            )
          ]

    it "owes the source of a program of others that what is under the LGPL is compiled into, though the policy declares how what is ours is relinked" $
      fmap
        (map (\part -> (owedPartName part, Map.toList (owedPartOwedTo part))) . unObligations)
        ( run
            emptyManifest
              { manifestPolicy = Policy (Map.singleton "recipients" recipients) (Map.fromList [(obligation, "We do.") | obligation <- ObligationOfProgram OfProgramRelinkable : ObligationOfProgram OfProgramRuntimeNotices : gplDeclared]) Map.empty Map.empty,
                manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
                manifestPackages =
                  [ (package "app" "1" [ExpressionLeaf LicenseNameMIT])
                      { packageOurs = True,
                        packageDistributed = True,
                        packageLinksAgainst = ["ourlib"]
                      },
                    (static "ourlib") {packageLicenses = [ExpressionLeaf LicenseNameLGPL21Only]},
                    package "tool" "1" [ExpressionLeaf LicenseNameMIT],
                    (package "lib" "1" [ExpressionLeaf LicenseNameLGPL21Only]) {packageCompiledInto = ["/drv/tool-1"]}
                  ],
                manifestParts = Map.fromList [("tool", emptyPartOverride {partOverrideDeclared = Map.empty})]
              }
            noInputs
              { oweInputsClosure = [StorePath "/nix/store/h-app-1", StorePath "/nix/store/h-tool-1"],
                oweInputsObject = Set.fromList [StorePath "/nix/store/h-tool-1"],
                oweInputsStatic = Set.fromList [StorePath "/nix/store/h-lib-1"]
              }
        )
        `shouldBe` Right
          [ ("ourlib", [("recipients", [ObligationShown ShownNotice, ObligationSourced SourcedSource, ObligationOfProgram OfProgramRelinkable, ObligationOfProgram OfProgramModificationPermitted, ObligationOfProgram OfProgramRuntimeNotices, ObligationAttested AttestedNoFurtherRestrictions, ObligationAttested AttestedNoConflictingObligations, ObligationAttested AttestedBuildScripts])]),
            ("lib", [("recipients", [ObligationShown ShownNotice, ObligationSourced SourcedSource, ObligationAttested AttestedNoFurtherRestrictions, ObligationAttested AttestedNoConflictingObligations, ObligationAttested AttestedBuildScripts])]),
            ("tool", [("recipients", [ObligationShown ShownNotice, ObligationSourced SourcedSource])])
          ]

    it "owes nothing of the source of a program of others that what is under the LGPL is compiled into where its own entry declares how it is relinked" $
      fmap
        (map (\part -> (owedPartName part, Map.toList (owedPartOwedTo part))) . unObligations)
        ( run
            emptyManifest
              { manifestPolicy = Policy (Map.singleton "recipients" recipients) (Map.fromList [(obligation, "We do.") | obligation <- ObligationOfProgram OfProgramRelinkable : ObligationOfProgram OfProgramRuntimeNotices : gplDeclared]) Map.empty Map.empty,
                manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
                manifestPackages =
                  [ (package "app" "1" [ExpressionLeaf LicenseNameMIT])
                      { packageOurs = True,
                        packageDistributed = True,
                        packageLinksAgainst = ["ourlib"]
                      },
                    (static "ourlib") {packageLicenses = [ExpressionLeaf LicenseNameLGPL21Only]},
                    package "tool" "1" [ExpressionLeaf LicenseNameMIT],
                    (package "lib" "1" [ExpressionLeaf LicenseNameLGPL21Only]) {packageCompiledInto = ["/drv/tool-1"]}
                  ],
                manifestParts = Map.fromList [("tool", emptyPartOverride {partOverrideDeclared = Map.singleton OfProgramRelinkable "Its object files come along."})]
              }
            noInputs
              { oweInputsClosure = [StorePath "/nix/store/h-app-1", StorePath "/nix/store/h-tool-1"],
                oweInputsObject = Set.fromList [StorePath "/nix/store/h-tool-1"],
                oweInputsStatic = Set.fromList [StorePath "/nix/store/h-lib-1"]
              }
        )
        `shouldBe` Right
          [ ("ourlib", [("recipients", [ObligationShown ShownNotice, ObligationSourced SourcedSource, ObligationOfProgram OfProgramRelinkable, ObligationOfProgram OfProgramModificationPermitted, ObligationOfProgram OfProgramRuntimeNotices, ObligationAttested AttestedNoFurtherRestrictions, ObligationAttested AttestedNoConflictingObligations, ObligationAttested AttestedBuildScripts])]),
            ("lib", [("recipients", [ObligationShown ShownNotice, ObligationSourced SourcedSource, ObligationAttested AttestedNoFurtherRestrictions, ObligationAttested AttestedNoConflictingObligations, ObligationAttested AttestedBuildScripts])]),
            ("tool", [("recipients", [ObligationShown ShownNotice])])
          ]

    it "owes nothing of the source of a program of others that what is under the LGPL is compiled into where the policy declares how every program of others is relinked" $
      fmap
        (map (\part -> (owedPartName part, Map.toList (owedPartOwedTo part))) . unObligations)
        ( run
            emptyManifest
              { manifestPolicy = Policy (Map.singleton "recipients" recipients) (Map.fromList [(obligation, "We do.") | obligation <- ObligationOfProgram OfProgramRelinkable : ObligationOfProgram OfProgramRuntimeNotices : gplDeclared]) Map.empty (Map.singleton OfProgramRelinkable "The object files of every program come along."),
                manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
                manifestPackages =
                  [ (package "app" "1" [ExpressionLeaf LicenseNameMIT])
                      { packageOurs = True,
                        packageDistributed = True,
                        packageLinksAgainst = ["ourlib"]
                      },
                    (static "ourlib") {packageLicenses = [ExpressionLeaf LicenseNameLGPL21Only]},
                    package "tool" "1" [ExpressionLeaf LicenseNameMIT],
                    (package "lib" "1" [ExpressionLeaf LicenseNameLGPL21Only]) {packageCompiledInto = ["/drv/tool-1"]}
                  ],
                manifestParts = Map.fromList [("tool", emptyPartOverride {partOverrideDeclared = Map.empty})]
              }
            noInputs
              { oweInputsClosure = [StorePath "/nix/store/h-app-1", StorePath "/nix/store/h-tool-1"],
                oweInputsObject = Set.fromList [StorePath "/nix/store/h-tool-1"],
                oweInputsStatic = Set.fromList [StorePath "/nix/store/h-lib-1"]
              }
        )
        `shouldBe` Right
          [ ("ourlib", [("recipients", [ObligationShown ShownNotice, ObligationSourced SourcedSource, ObligationOfProgram OfProgramRelinkable, ObligationOfProgram OfProgramModificationPermitted, ObligationOfProgram OfProgramRuntimeNotices, ObligationAttested AttestedNoFurtherRestrictions, ObligationAttested AttestedNoConflictingObligations, ObligationAttested AttestedBuildScripts])]),
            ("lib", [("recipients", [ObligationShown ShownNotice, ObligationSourced SourcedSource, ObligationAttested AttestedNoFurtherRestrictions, ObligationAttested AttestedNoConflictingObligations, ObligationAttested AttestedBuildScripts])]),
            ("tool", [("recipients", [ObligationShown ShownNotice])])
          ]

    it "refuses what is loaded into a program of others, or what code of others it holds, that asks for the whole to be under a license the program may not be offered under" $
      run
        emptyManifest
          { manifestPolicy = Policy (Map.singleton "recipients" recipients {audienceOwnSource = OwnSourceReceived}) (Map.fromList [(obligation, "We do.") | obligation <- gplDeclared]) Map.empty Map.empty,
            manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
            manifestPackages =
              [ (package "app" "1" [ExpressionLeaf LicenseNameMIT])
                  { packageOurs = True,
                    packageDistributed = True
                  },
                package "tool" "1" [ExpressionLeaf LicenseNameApache2],
                (package "holder" "1" [ExpressionLeaf LicenseNameMIT]) {packageKind = PackageKindNix}
              ],
            manifestParts = Map.singleton "holder" emptyPartOverride {partOverrideVendored = Just (VendoredDeclaration [VendoredCode "v" [LicenseNameGPL2Only]] "Its lib holds v.")}
          }
        noInputs
          { oweInputsClosure = map StorePath ["/nix/store/h-app-1", "/nix/store/h-tool-1", "/nix/store/h-holder-1"],
            oweInputsObject = Set.fromList (map StorePath ["/nix/store/h-tool-1", "/nix/store/h-holder-1"]),
            oweInputsLoads = Map.singleton (StorePath "/nix/store/h-tool-1") (Set.singleton (StorePath "/nix/store/h-holder-1"))
          }
        `shouldBe` Left
          [ OweProblemProgramUnmet
              "tool"
              "holder"
              "recipients"
              (Activation LicenseNameGPL2Only "§2(b)" (ObligationOfProgram (OfProgramCombinedUnder LicenseNameGPL2Only)))
              ( UnmetOurWorkIncompatible
                  ( IncompatibilityRefused
                      ( Refusal
                          { refusalLicense = LicenseNameApache2,
                            refusalGrants = [WholeGrant LicenseNameApache2 "§4" (WholeLicensesOnly [LicenseNameGPL3Only, LicenseNameGPL3OrLater, LicenseNameAGPL3Only, LicenseNameAGPL3OrLater])]
                          }
                          :| []
                      )
                  )
              )
          ]

    it "meets what only what is in a program of others asks for by what the policy declares of every program of others" $
      fmap
        (map owedPartName . unObligations)
        ( run
            emptyManifest
              { manifestPolicy = Policy (Map.singleton "recipients" recipients {audienceCommercial = CommercialNone}) (Map.fromList [(obligation, "We do.") | obligation <- gplDeclared]) Map.empty (Map.singleton OfProgramModificationPermitted "Every program we ship may be modified and reverse engineered."),
                manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
                manifestPackages =
                  [ (package "app" "1" [ExpressionLeaf LicenseNameMIT])
                      { packageOurs = True,
                        packageDistributed = True
                      },
                    package "tool" "1" [ExpressionLeaf LicenseNameArtistic1],
                    package "lib" "1" [ExpressionLeaf LicenseNameLGPL21Only]
                  ]
              }
            noInputs
              { oweInputsClosure = map StorePath ["/nix/store/h-app-1", "/nix/store/h-tool-1", "/nix/store/h-lib-1"],
                oweInputsObject = Set.fromList (map StorePath ["/nix/store/h-tool-1", "/nix/store/h-lib-1"]),
                oweInputsLoads = Map.singleton (StorePath "/nix/store/h-tool-1") (Set.singleton (StorePath "/nix/store/h-lib-1"))
              }
        )
        `shouldBe` Right ["lib", "tool"]

    it "takes what is said to be shipped, none of whose outputs are in the runtime closure, and which nothing compiles in, to be in source form" $
      fmap
        (map (\part -> (owedPartName part, owedPartForm part)) . unObligations)
        ( obligationsOf
            emptyManifest
              { manifestPolicy = Policy (Map.singleton "recipients" recipients {audienceOwnSource = OwnSourceReceived}) Map.empty Map.empty Map.empty,
                manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
                manifestPackages =
                  [ (package "app" "1" [ExpressionLeaf LicenseNameMIT])
                      { packageOurs = True,
                        packageDistributed = True,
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
        )
        `shouldBe` Right [("docs", FormSource)]

    it "takes what is compiled into a program of others, but has outputs of its own in the runtime closure, to be in the form those hold" $
      fmap
        (map (\part -> (owedPartName part, owedPartForm part)) . unObligations)
        ( obligationsOf
            emptyManifest
              { manifestPolicy = Policy (Map.singleton "recipients" recipients {audienceOwnSource = OwnSourceReceived}) Map.empty Map.empty Map.empty,
                manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
                manifestPackages =
                  [ (package "app" "1" [ExpressionLeaf LicenseNameMIT])
                      { packageOurs = True,
                        packageDistributed = True,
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
        )
        `shouldBe` Right [("slib", FormSource), ("tool", FormSource)]

    it "takes what is shipped only compiled into a program of others to be in object form, whatever its outputs hold" $
      fmap
        (map (\part -> (owedPartName part, owedPartForm part)) . unObligations)
        ( obligationsOf
            emptyManifest
              { manifestPolicy = Policy (Map.singleton "recipients" recipients {audienceOwnSource = OwnSourceReceived}) Map.empty Map.empty Map.empty,
                manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
                manifestPackages =
                  [ (package "app" "1" [ExpressionLeaf LicenseNameMIT])
                      { packageOurs = True,
                        packageDistributed = True,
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
        )
        `shouldBe` Right [("slib", FormObject), ("tool", FormSource)]

    it "takes what a program of others links against to be compiled into it only where it holds a static archive" $
      fmap
        (map owedPartName . unObligations)
        ( obligationsOf
            emptyManifest
              { manifestPolicy = Policy (Map.singleton "recipients" recipients {audienceOwnSource = OwnSourceReceived}) Map.empty Map.empty Map.empty,
                manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
                manifestPackages =
                  [ (package "app" "1" [ExpressionLeaf LicenseNameMIT])
                      { packageOurs = True,
                        packageDistributed = True,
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
        )
        `shouldBe` Right ["tool"]

    it "takes another version of a program that it loads to be in its whole" $
      run
        emptyManifest
          { manifestPolicy = Policy (Map.singleton "recipients" recipients {audienceOwnSource = OwnSourceReceived}) (Map.fromList [(obligation, "We do.") | obligation <- gplDeclared]) Map.empty Map.empty,
            manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
            manifestPackages =
              [ (package "app" "1" [ExpressionLeaf LicenseNameMIT])
                  { packageOurs = True,
                    packageDistributed = True
                  },
                package "tool" "1" [ExpressionLeaf LicenseNameGPL2Only],
                package "tool" "2" [ExpressionLeaf LicenseNameApache2]
              ]
          }
        noInputs
          { oweInputsClosure = map StorePath ["/nix/store/h-app-1", "/nix/store/h-tool-1", "/nix/store/h-tool-2"],
            oweInputsLoads = Map.singleton (StorePath "/nix/store/h-tool-1") (Set.singleton (StorePath "/nix/store/h-tool-2"))
          }
        `shouldBe` Left
          [ OweProblemProgramCombinationRefused
              "tool"
              "tool"
              LicenseNameGPL2Only
              "tool"
              Refusal
                { refusalLicense = LicenseNameApache2,
                  refusalGrants = [WholeGrant LicenseNameApache2 "§4" (WholeLicensesOnly [LicenseNameGPL3Only, LicenseNameGPL3OrLater, LicenseNameAGPL3Only, LicenseNameAGPL3OrLater])]
                }
          ]

    it "refuses in a program of others what a part in it, or the code of others a part holds, asks of the whole that another part or the code of others it holds may not be" $
      run
        emptyManifest
          { manifestPolicy = Policy (Map.singleton "recipients" recipients {audienceOwnSource = OwnSourceReceived}) (Map.fromList [(obligation, "We do.") | obligation <- ObligationAttested AttestedDistinctName : gplDeclared]) Map.empty Map.empty,
            manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
            manifestPackages =
              [ (package "app" "1" [ExpressionLeaf LicenseNameMIT])
                  { packageOurs = True,
                    packageDistributed = True
                  },
                package "tool" "1" [ExpressionLeaf LicenseNameMIT],
                (package "holder" "1" [ExpressionLeaf LicenseNameMIT]) {packageKind = PackageKindNix},
                (package "other" "1" [ExpressionLeaf LicenseNameMIT]) {packageKind = PackageKindNix}
              ],
            manifestParts =
              Map.fromList
                [ ("holder", emptyPartOverride {partOverrideVendored = Just (VendoredDeclaration [VendoredCode "v" [LicenseNameGPL3Only]] "Its lib holds v.")}),
                  ("other", emptyPartOverride {partOverrideVendored = Just (VendoredDeclaration [VendoredCode "w" [LicenseNameOpenSSL]] "Its lib holds w.")})
                ]
          }
        noInputs
          { oweInputsClosure = map StorePath ["/nix/store/h-app-1", "/nix/store/h-tool-1", "/nix/store/h-holder-1", "/nix/store/h-other-1"],
            oweInputsLoads = Map.singleton (StorePath "/nix/store/h-tool-1") (Set.fromList (map StorePath ["/nix/store/h-holder-1", "/nix/store/h-other-1"]))
          }
        `shouldBe` Left
          [ OweProblemProgramCombinationRefused
              "tool"
              "holder"
              LicenseNameGPL3Only
              "other"
              Refusal
                { refusalLicense = LicenseNameOpenSSL,
                  refusalGrants = []
                }
          ]

    it "owes the source of a program of others that what it loads asks that of, though its own entry declares how what is compiled into it is relinked" $
      fmap
        (map (\part -> (owedPartName part, owedPartOwedTo part)) . unObligations)
        ( run
            emptyManifest
              { manifestPolicy = Policy (Map.singleton "recipients" recipients) (Map.fromList [(obligation, "We do.") | obligation <- gplDeclared]) Map.empty Map.empty,
                manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
                manifestPackages =
                  [ (package "app" "1" [ExpressionLeaf LicenseNameMIT])
                      { packageOurs = True,
                        packageDistributed = True
                      },
                    package "tool" "1" [ExpressionLeaf LicenseNameMIT],
                    package "db" "1" [ExpressionLeaf LicenseNameSleepycat],
                    (package "lib" "1" [ExpressionLeaf LicenseNameLGPL21Only]) {packageCompiledInto = ["/drv/tool-1"]}
                  ],
                manifestParts = Map.singleton "tool" emptyPartOverride {partOverrideDeclared = Map.singleton OfProgramRelinkable "Its object files come along."}
              }
            noInputs
              { oweInputsClosure = map StorePath ["/nix/store/h-app-1", "/nix/store/h-tool-1", "/nix/store/h-db-1"],
                oweInputsLoads = Map.singleton (StorePath "/nix/store/h-tool-1") (Set.singleton (StorePath "/nix/store/h-db-1"))
              }
        )
        `shouldBe` Right
          [ ("db", Map.singleton "recipients" [ObligationShown ShownNotice, ObligationSourced SourcedSource]),
            ("lib", Map.singleton "recipients" [ObligationShown ShownNotice, ObligationSourced SourcedSource, ObligationAttested AttestedNoFurtherRestrictions, ObligationAttested AttestedNoConflictingObligations, ObligationAttested AttestedBuildScripts]),
            ("tool", Map.singleton "recipients" [ObligationShown ShownNotice, ObligationSourced SourcedSource])
          ]

    it "owes runtime notices of a program of others that nixpkgs modified, which hold its library under the LGPL, and takes the policy's declaration of every program of others for them" $
      let manifest ofOthers =
            emptyManifest
              { manifestPolicy = Policy (Map.singleton "recipients" recipients) (Map.fromList [(obligation, "We do.") | obligation <- gplDeclared]) Map.empty ofOthers,
                manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
                manifestPackages =
                  [ (package "app" "1" [ExpressionLeaf LicenseNameMIT])
                      { packageOurs = True,
                        packageDistributed = True
                      },
                    (package "tool" "1" [ExpressionLeaf LicenseNameMIT]) {packageChanges = [StorePath "/changes/tool"]},
                    package "lib" "1" [ExpressionLeaf LicenseNameLGPL21Only]
                  ]
              }
          inputs =
            noInputs
              { oweInputsClosure = map StorePath ["/nix/store/h-app-1", "/nix/store/h-tool-1", "/nix/store/h-lib-1"],
                oweInputsLoads = Map.singleton (StorePath "/nix/store/h-tool-1") (Set.singleton (StorePath "/nix/store/h-lib-1")),
                oweInputsChanged = Map.singleton (StorePath "/changes/tool") ["tool.c"]
              }
       in map
            (fmap (map owedPartName . unObligations) . (`run` inputs) . manifest)
            [Map.empty, Map.singleton OfProgramRuntimeNotices "It shows the notices its authors' release shows."]
            `shouldBe` [ Left [OweProblemProgramUnmet "tool" "lib" "recipients" (Activation LicenseNameLGPL21Only "§6" (ObligationOfProgram OfProgramRuntimeNotices)) UnmetUndeclared],
                         Right ["lib", "tool"]
                       ]

    it "reports what an entry of a program of others, or the policy of every one, declares that nothing owed in their wholes asks for" $
      run
        emptyManifest
          { manifestPolicy = Policy (Map.singleton "recipients" recipients) (Map.fromList [(obligation, "We do.") | obligation <- gplDeclared]) Map.empty (Map.fromList [(OfProgramRelinkable, "Their object files come along."), (OfProgramModificationPermitted, "Their terms permit it.")]),
            manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
            manifestPackages =
              [ (package "app" "1" [ExpressionLeaf LicenseNameMIT])
                  { packageOurs = True,
                    packageDistributed = True
                  },
                package "tool" "1" [ExpressionLeaf LicenseNameMIT],
                package "lib" "1" [ExpressionLeaf LicenseNameLGPL21Only]
              ],
            manifestParts = Map.singleton "tool" emptyPartOverride {partOverrideDeclared = Map.fromList [(OfProgramModificationPermitted, "Its terms permit it."), (OfProgramRuntimeNotices, "It shows none.")]}
          }
        noInputs
          { oweInputsClosure = map StorePath ["/nix/store/h-app-1", "/nix/store/h-tool-1", "/nix/store/h-lib-1"],
            oweInputsLoads = Map.singleton (StorePath "/nix/store/h-tool-1") (Set.singleton (StorePath "/nix/store/h-lib-1"))
          }
        `shouldBe` Left
          [ OweProblemProgramDeclarationUnneeded "tool" OfProgramRuntimeNotices,
            OweProblemDeclarationOfOthersUnneeded OfProgramRelinkable
          ]

    it "does not hold a program of others to what is in it by its own library, which it loads" $
      fmap
        (map owedPartName . unObligations)
        ( run
            emptyManifest
              { manifestPolicy = Policy (Map.singleton "recipients" recipients) (Map.fromList [(obligation, "We do.") | obligation <- gplDeclared]) Map.empty Map.empty,
                manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
                manifestPackages =
                  [ (package "app" "1" [ExpressionLeaf LicenseNameMIT])
                      { packageOurs = True,
                        packageDistributed = True
                      },
                    (package "tool" "1" [ExpressionLeaf LicenseNameApache2])
                      { packageOutputs = [Output "out" (StorePath "/nix/store/h-tool-1"), Output "lib" (StorePath "/nix/store/h-tool-1-lib")],
                        packageKind = PackageKindNix
                      }
                  ],
                manifestParts = Map.singleton "tool" emptyPartOverride {partOverrideVendored = Just (VendoredDeclaration [VendoredCode "v" [LicenseNameGPL2Only]] "Its program holds v.")}
              }
            noInputs
              { oweInputsClosure = map StorePath ["/nix/store/h-app-1", "/nix/store/h-tool-1", "/nix/store/h-tool-1-lib"],
                oweInputsLoads = Map.singleton (StorePath "/nix/store/h-tool-1") (Set.singleton (StorePath "/nix/store/h-tool-1-lib"))
              }
        )
        `shouldBe` Right ["tool"]

    it "reports a declaration about what is ours that only a program of others owes" $
      run
        emptyManifest
          { manifestPolicy = Policy (Map.singleton "recipients" recipients) (Map.fromList [(obligation, "We do.") | obligation <- ObligationOfProgram OfProgramRelinkable : gplDeclared]) Map.empty Map.empty,
            manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
            manifestPackages =
              [ (package "app" "1" [ExpressionLeaf LicenseNameMIT])
                  { packageOurs = True,
                    packageDistributed = True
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
        `shouldBe` Left [OweProblemDeclarationUnneeded (ObligationOfProgram OfProgramRelinkable)]

    it "holds what is in a program of others in source form to what its license asks of that form alone" $
      fmap
        (map owedPartName . unObligations)
        ( obligationsOf
            emptyManifest
              { manifestPolicy = Policy (Map.singleton "recipients" recipients) (Map.fromList [(obligation, "We do.") | obligation <- [ObligationAttested AttestedNoFurtherRestrictions, ObligationAttested AttestedNoConflictingObligations]]) Map.empty Map.empty,
                manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
                manifestPackages =
                  [ (package "app" "1" [ExpressionLeaf LicenseNameMIT])
                      { packageOurs = True,
                        packageDistributed = True,
                        packageKind = PackageKindNix
                      },
                    (package "tool" "1" [ExpressionLeaf LicenseNameMIT]) {packageKind = PackageKindNix},
                    (package "module" "1" [ExpressionLeaf LicenseNameGPL3Only]) {packageKind = PackageKindNix}
                  ],
                manifestParts = Map.fromList [(name, declaredNone) | name <- ["app", "tool", "module"]]
              }
            noInputs
              { oweInputsClosure = map StorePath ["/nix/store/h-app-1", "/nix/store/h-tool-1", "/nix/store/h-module-1"],
                oweInputsObject = Set.fromList [StorePath "/nix/store/h-tool-1"],
                oweInputsScripts = Set.fromList [StorePath "/nix/store/h-module-1"],
                oweInputsLoads = Map.singleton (StorePath "/nix/store/h-tool-1") (Set.singleton (StorePath "/nix/store/h-module-1"))
              }
        )
        `shouldBe` Right ["module", "tool"]

    it "permits what a program of others loads in object form to be part of its whole where an exception permits that of object code alone" $
      fmap
        (map owedPartName . unObligations)
        ( run
            emptyManifest
              { manifestPolicy = Policy (Map.singleton "recipients" recipients {audienceOwnSource = OwnSourceReceived}) (Map.fromList [(obligation, "We do.") | obligation <- gplDeclared]) Map.empty Map.empty,
                manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
                manifestPackages =
                  [ (package "app" "1" [ExpressionLeaf LicenseNameMIT])
                      { packageOurs = True,
                        packageDistributed = True
                      },
                    package "tool" "1" [ExpressionLeaf LicenseNameGPL3Only],
                    package "runtime" "1" [ExpressionLeaf (LicenseNameWith LicenseNameGPL2Only ExceptionNameGCC20)]
                  ]
              }
            noInputs
              { oweInputsClosure = map StorePath ["/nix/store/h-app-1", "/nix/store/h-tool-1", "/nix/store/h-runtime-1"],
                oweInputsLoads = Map.singleton (StorePath "/nix/store/h-tool-1") (Set.singleton (StorePath "/nix/store/h-runtime-1"))
              }
        )
        `shouldBe` Right ["runtime", "tool"]

    it "refuses what a program of others loads in source form where an exception permits that of object code alone" $
      obligationsOf
        emptyManifest
          { manifestPolicy = Policy (Map.singleton "recipients" recipients {audienceOwnSource = OwnSourceReceived}) (Map.fromList [(obligation, "We do.") | obligation <- gplDeclared]) Map.empty Map.empty,
            manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
            manifestPackages =
              [ (package "app" "1" [ExpressionLeaf LicenseNameMIT])
                  { packageOurs = True,
                    packageDistributed = True,
                    packageKind = PackageKindNix
                  },
                (package "tool" "1" [ExpressionLeaf LicenseNameGPL3Only]) {packageKind = PackageKindNix},
                (package "runtime" "1" [ExpressionLeaf (LicenseNameWith LicenseNameGPL2Only ExceptionNameGCC20)]) {packageKind = PackageKindNix}
              ],
            manifestParts = Map.fromList [(name, declaredNone) | name <- ["app", "tool", "runtime"]]
          }
        noInputs
          { oweInputsClosure = map StorePath ["/nix/store/h-app-1", "/nix/store/h-tool-1", "/nix/store/h-runtime-1"],
            oweInputsObject = Set.fromList [StorePath "/nix/store/h-tool-1"],
            oweInputsScripts = Set.fromList [StorePath "/nix/store/h-runtime-1"],
            oweInputsLoads = Map.singleton (StorePath "/nix/store/h-tool-1") (Set.singleton (StorePath "/nix/store/h-runtime-1"))
          }
        `shouldBe` Left
          [ OweProblemProgramCombinationRefused
              "tool"
              "tool"
              LicenseNameGPL3Only
              "runtime"
              Refusal
                { refusalLicense = LicenseNameWith LicenseNameGPL2Only ExceptionNameGCC20,
                  refusalGrants = []
                },
            OweProblemProgramUnmet
              "tool"
              "runtime"
              "recipients"
              (Activation (LicenseNameWith LicenseNameGPL2Only ExceptionNameGCC20) "§2(b)" (ObligationOfProgram (OfProgramCombinedUnder LicenseNameGPL2Only)))
              ( UnmetOurWorkIncompatible
                  ( IncompatibilityRefused
                      ( Refusal
                          { refusalLicense = LicenseNameGPL3Only,
                            refusalGrants = [WholeGrant LicenseNameGPL3Only "§13" (WholeLicensesOnly [LicenseNameAGPL3Only, LicenseNameAGPL3OrLater])]
                          }
                          :| []
                      )
                  )
              )
          ]

    it "accepts a program of others shipped beside what is ours whose license permits what it loads to be offered whole with it" $
      fmap
        (map owedPartName . unObligations)
        ( run
            emptyManifest
              { manifestPolicy = Policy (Map.singleton "recipients" recipients {audienceOwnSource = OwnSourceReceived}) (Map.fromList [(obligation, "We do.") | obligation <- gplDeclared]) Map.empty Map.empty,
                manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
                manifestPackages =
                  [ (package "app" "1" [ExpressionLeaf LicenseNameMIT])
                      { packageOurs = True,
                        packageDistributed = True
                      },
                    package "tool" "1" [ExpressionLeaf LicenseNameGPL3Only],
                    package "lib" "1" [ExpressionLeaf LicenseNameApache2]
                  ]
              }
            noInputs
              { oweInputsClosure = [StorePath "/nix/store/h-app-1", StorePath "/nix/store/h-tool-1", StorePath "/nix/store/h-lib-1"],
                oweInputsObject = Set.fromList [StorePath "/nix/store/h-tool-1", StorePath "/nix/store/h-lib-1"],
                oweInputsLoads = Map.singleton (StorePath "/nix/store/h-tool-1") (Set.singleton (StorePath "/nix/store/h-lib-1"))
              }
        )
        `shouldBe` Right ["lib", "tool"]

    it "takes the choice that does not make the whole its own over one that does" $
      run
        emptyManifest
          { manifestPolicy = Policy (Map.singleton "recipients" recipients {audienceOwnSource = OwnSourceReceived}) (Map.singleton (ObligationAttested AttestedNoFurtherRestrictions) "We do.") Map.empty Map.empty,
            manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
            manifestPackages =
              [ (package "app" "1" [ExpressionLeaf LicenseNameMIT])
                  { packageOurs = True,
                    packageDistributed = True
                  },
                (static "either") {packageLicenses = [ExpressionOr (ExpressionLeaf LicenseNameGPL3Only) (ExpressionLeaf LicenseNameMPL2 :| [])]}
              ]
          }
        noInputs {oweInputsClosure = [StorePath "/nix/store/h-app-1"]}
        `shouldBe` Right
          ( Obligations
              [ (owed "either" "1" SectionStatic [LicenseNameMPL2] True True)
                  { owedPartChosenFrom = Just (ExpressionOr (ExpressionLeaf LicenseNameGPL3Only) (ExpressionLeaf LicenseNameMPL2 :| [])),
                    owedPartOwedTo = Map.singleton "recipients" [ObligationShown ShownNotice, ObligationSourced SourcedSource, ObligationAttested AttestedNoFurtherRestrictions]
                  }
              ]
          )

    it "takes the code of others a part holds to be modified where the changes made to the part change its files, and code whose files it does not know wherever the part is modified" $
      run
        emptyManifest
          { manifestPackages =
              [ (static "a") {packageChanges = [StorePath "/changes/a"]},
                (cLibrary "c")
                  { packageLinkedIn = True,
                    packageChanges = [StorePath "/changes/c"]
                  },
                (static "ours")
                  { packageOurs = True,
                    packageChanges = [StorePath "/changes/ours"]
                  }
              ],
            manifestCopyrightHeld = Map.fromList [("ours", "Its author wrote all of it.")],
            manifestParts =
              Map.fromList
                [ ("a", emptyPartOverride {partOverrideCSources = Just (CSources [] [VendoredSources "v" [LicenseNameApache2] ["cbits/v/"], VendoredSources "w" [LicenseNameApache2] ["cbits/w/"]] [])}),
                  ("c", emptyPartOverride {partOverrideVendored = Just (VendoredDeclaration [VendoredCode "x" [LicenseNameApache2]] "It holds x.")}),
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
              [ (owed "a" "1" SectionStatic [LicenseNameMIT] True False)
                  { owedPartChanges = [StorePath "/changes/a"],
                    owedPartVendored =
                      [ OwedVendored "v" [LicenseNameApache2] (Map.singleton "recipients" [ObligationShown ShownNotice, ObligationShown ShownChangedFiles]),
                        OwedVendored "w" [LicenseNameApache2] (Map.singleton "recipients" [ObligationShown ShownNotice])
                      ],
                    owedPartOverridden = [Overridden "cSources" Nothing]
                  },
                (owed "c" "1" SectionStatic [LicenseNameMIT] True False)
                  { owedPartChanges = [StorePath "/changes/c"],
                    owedPartVendored = [OwedVendored "x" [LicenseNameApache2] (Map.singleton "recipients" [ObligationShown ShownNotice, ObligationShown ShownChangedFiles])],
                    owedPartOverridden = [Overridden "vendored" (Just "It holds x.")]
                  },
                (owed "ours" "1" SectionStatic [LicenseNameMIT] False False)
                  { owedPartChanges = [StorePath "/changes/ours"],
                    owedPartVendored = [OwedVendored "y" [LicenseNameApache2] (Map.singleton "recipients" [ObligationShown ShownNotice, ObligationShown ShownChangedFiles])],
                    owedPartOverridden = [Overridden "cSources" Nothing]
                  }
              ]
          )

    it "takes a part to be modified where the source of any package of its name and version is changed before it is built" $
      run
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
              [ (owed "a" "1" SectionStatic [LicenseNameApache2] True True)
                  { owedPartOwedTo = Map.singleton "recipients" [ObligationShown ShownNotice, ObligationShown ShownChangedFiles],
                    owedPartChanges = [StorePath "/changes/a"]
                  }
              ]
          )

    it "takes a part whose derivation can change its source not to be modified where the record of what it changes lists no file" $
      run
        emptyManifest
          { manifestPackages =
              [ (static "a")
                  { packageLicenses = [ExpressionLeaf LicenseNameApache2],
                    packageChanges = [StorePath "/changes/a"]
                  }
              ]
          }
        noInputs
        `shouldBe` Right (Obligations [owed "a" "1" SectionStatic [LicenseNameApache2] True False])

    it "owes, of code under Sleepycat compiled into what is ours, that the source of what is ours is freely redistributable, which only licenses of ours that permit everything give without a declaration" $ do
      let manifest =
            emptyManifest
              { manifestPolicy = Policy (Map.singleton "recipients" recipients {audienceOwnSource = OwnSourceReceived}) Map.empty Map.empty Map.empty,
                manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
                manifestPackages =
                  [ (static "db") {packageLicenses = [ExpressionLeaf LicenseNameSleepycat]},
                    (package "app" "1" [ExpressionLeaf (LicenseNameOther "LicenseRef-Ours")])
                      { packageOurs = True,
                        packageDistributed = True
                      }
                  ]
              }
      let inputs = noInputs {oweInputsClosure = [StorePath "/nix/store/h-app-1"]}
      run manifest inputs
        `shouldBe` Left [OweProblemUnmet "db" Nothing "recipients" (Activation LicenseNameSleepycat "condition 3" (ObligationOfProgram OfProgramWholeSourceRedistributable)) UnmetUndeclared]
      run manifest {manifestPolicy = (manifestPolicy manifest) {policyLicenseTerms = Map.fromList [("LicenseRef-Ours", LicenseTerms AsksNothing "It permits everything.")]}} inputs
        `shouldBe` Right
          ( Obligations
              [ (owed "db" "1" SectionStatic [LicenseNameSleepycat] True True) {owedPartOwedTo = Map.singleton "recipients" [ObligationShown ShownNotice, ObligationSourced SourcedSource, ObligationOfProgram OfProgramWholeSource, ObligationOfProgram OfProgramWholeSourceRedistributable]}
              ]
          )

    it "does not report a declaration that a part refused for another reason needs, under any choice of its licenses, as one nothing owed asks for" $
      run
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
                  [ OweProblemUnmet "gpl" Nothing "recipients" (Activation LicenseNameGPL3Only "§10" (ObligationAttested AttestedNoFurtherRestrictions)) UnmetUndeclared,
                    OweProblemUnmet "gpl" Nothing "recipients" (Activation LicenseNameGPL3Only "§11 and §12" (ObligationAttested AttestedNoConflictingObligations)) UnmetUndeclared,
                    OweProblemUnmet "gpl" Nothing "recipients" (Activation LicenseNameGPL3Only "§5(c)" (ObligationOfProgram (OfProgramCombinedUnder LicenseNameGPL3Only))) (UnmetOurWorkIncompatible IncompatibilityProprietary)
                  ]
                ),
                ( [LicenseNameGPL2Only],
                  [ OweProblemUnmet "gpl" Nothing "recipients" (Activation LicenseNameGPL2Only "§2(b)" (ObligationOfProgram (OfProgramCombinedUnder LicenseNameGPL2Only))) (UnmetOurWorkIncompatible IncompatibilityProprietary),
                    OweProblemUnmet "gpl" Nothing "recipients" (Activation LicenseNameGPL2Only "§6" (ObligationAttested AttestedNoFurtherRestrictions)) UnmetUndeclared,
                    OweProblemUnmet "gpl" Nothing "recipients" (Activation LicenseNameGPL2Only "§7" (ObligationAttested AttestedNoConflictingObligations)) UnmetUndeclared
                  ]
                )
              ]
          ]

    it "reports a declaration of how we meet what nothing owed asks for" $
      run
        emptyManifest
          { manifestPolicy =
              (manifestPolicy emptyManifest)
                { policyDeclared =
                    Map.fromList
                      [ (ObligationAttested AttestedAdvertisingAcknowledgement, "Our advertising acknowledges it."),
                        (ObligationAttested AttestedInstallationInformation, "We publish it."),
                        (ObligationOfProgram OfProgramModificationPermitted, "Our terms permit it."),
                        (ObligationOfProgram OfProgramRelinkable, "We give them its object files.")
                      ]
                }
          }
        noInputs
        `shouldBe` Left
          [ OweProblemDeclarationUnneeded (ObligationOfProgram OfProgramRelinkable),
            OweProblemDeclarationUnneeded (ObligationOfProgram OfProgramModificationPermitted),
            OweProblemDeclarationUnneeded (ObligationAttested AttestedAdvertisingAcknowledgement),
            OweProblemDeclarationUnneeded (ObligationAttested AttestedInstallationInformation)
          ]

    it "reports a declaration of what is met in programs of others, of every one or of one, that nothing owed in their wholes asks for" $
      run
        emptyManifest
          { manifestPolicy = (manifestPolicy emptyManifest) {policyDeclaredOfOthers = Map.singleton OfProgramRuntimeNotices "None shows copyright notices as it runs."},
            manifestPackages = [static "compiled"],
            manifestParts = Map.singleton "compiled" emptyPartOverride {partOverrideDeclared = Map.singleton OfProgramRelinkable "Its object files come along."}
          }
        noInputs
        `shouldBe` Left
          [ OweProblemProgramDeclarationUnneeded "compiled" OfProgramRelinkable,
            OweProblemDeclarationOfOthersUnneeded OfProgramRuntimeNotices
          ]

    it "refuses a library under the LGPL compiled in for an audience that does not receive our source, to relink it with" $
      run
        emptyManifest
          { manifestPolicy = declaring gplCombinedDeclared,
            manifestPackages = [(static "lgpl") {packageLicenses = [ExpressionLeaf LicenseNameLGPL3Only]}]
          }
        noInputs
        `shouldBe` Left
          [ OweProblemUnmet "lgpl" Nothing "recipients" (Activation LicenseNameLGPL3Only "§4" (ObligationOfProgram OfProgramModificationPermitted)) UnmetUndeclared,
            OweProblemUnmet "lgpl" Nothing "recipients" (Activation LicenseNameLGPL3Only "§4(d)" (ObligationOfProgram OfProgramRelinkable)) UnmetWithoutRelinking
          ]

    it "accepts a library under the LGPL compiled in for an audience that receives our source" $
      run
        emptyManifest
          { manifestPolicy = Policy (Map.singleton "recipients" recipients {audienceOwnSource = OwnSourceReceived}) (Map.fromList [(obligation, "We do.") | obligation <- ObligationOfProgram OfProgramModificationPermitted : gplCombinedDeclared]) Map.empty Map.empty,
            manifestPackages =
              [ (static "lgpl") {packageLicenses = [ExpressionLeaf LicenseNameLGPL3Only]},
                static "mit",
                (static "our-mit") {packageOurs = True},
                (package "app" "1" [ExpressionLeaf LicenseNameMIT])
                  { packageOurs = True,
                    packageDistributed = True
                  },
                (package "tool" "1" [ExpressionLeaf LicenseNameMIT]) {packageDistributed = True}
              ]
          }
        noInputs {oweInputsClosure = [StorePath "/nix/store/h-app-1", StorePath "/nix/store/h-tool-1"]}
        `shouldBe` Right
          ( Obligations
              [ (owed "lgpl" "1" SectionStatic [LicenseNameLGPL3Only] True True) {owedPartOwedTo = Map.singleton "recipients" ([ObligationShown ShownNotice, ObligationSourced SourcedSource, ObligationOfProgram OfProgramRelinkable, ObligationOfProgram OfProgramModificationPermitted] ++ gplCombinedDeclared)},
                owed "mit" "1" SectionStatic [LicenseNameMIT] True False,
                owed "our-mit" "1" SectionStatic [LicenseNameMIT] True False,
                owed "app" "1" SectionShipped [LicenseNameMIT] True False,
                owed "tool" "1" SectionShipped [LicenseNameMIT] True False
              ]
          )

    it "takes the licenses of what is ours from what is distributed and what of what we hold is in it, and not from what we hold that is not" $
      run
        emptyManifest
          { manifestPolicy = Policy (Map.singleton "recipients" recipients {audienceOwnSource = OwnSourceReceived}) (Map.fromList [(obligation, "We do.") | obligation <- gplCombinedDeclared]) Map.empty Map.empty,
            manifestCopyrightHeld = Map.fromList [("unused-held", "Its author wrote all of it.")],
            manifestPackages =
              [ (static "lgpl") {packageLicenses = [ExpressionLeaf LicenseNameLGPL3Only]},
                (package "app" "1" [ExpressionLeaf LicenseNameMIT])
                  { packageOurs = True,
                    packageDistributed = True
                  },
                (package "unused-held" "1" [ExpressionLeaf (LicenseNameOther "unknown")]) {packageOurs = True}
              ]
          }
        noInputs {oweInputsClosure = [StorePath "/nix/store/h-app-1"]}
        `shouldBe` Right
          ( Obligations
              [ (owed "lgpl" "1" SectionStatic [LicenseNameLGPL3Only] True True) {owedPartOwedTo = Map.singleton "recipients" ([ObligationShown ShownNotice, ObligationSourced SourcedSource, ObligationOfProgram OfProgramRelinkable, ObligationOfProgram OfProgramModificationPermitted] ++ gplCombinedDeclared)},
                owed "app" "1" SectionShipped [LicenseNameMIT] True False
              ]
          )

    it "reports opaque dependencies of what is used or ours, unless said to be accounted for, and of nothing unused" $
      run
        emptyManifest
          { manifestPackages =
              [ static "rusty",
                (package "our-rusty" "1" [ExpressionLeaf LicenseNameMIT]) {packageOurs = True},
                package "cargo" "1" [ExpressionLeaf LicenseNameMIT],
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
          { manifestPackages = [package "rusty" "1" [ExpressionLeaf LicenseNameMIT], static "rusty-lib"],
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
              [ (owed "rusty-lib" "1" SectionStatic [LicenseNameMIT] True False) {owedPartOverridden = [Overridden "opaque" (Just "Its crates are extra parts too.")]},
                (owed "rusty" "1" SectionShipped [LicenseNameMIT] True False) {owedPartOverridden = [Overridden "opaque" (Just "Its crates are extra parts.")]}
              ]
          )

    it "finds no part in a package that nothing links against and that is not in the closure" $
      run
        emptyManifest {manifestPackages = [package "build-tool" "1" [ExpressionLeaf LicenseNameGPL3Only]]}
        noInputs
        `shouldBe` Right (Obligations [])

    it "holds every extra part to the policy for how it is used" $ do
      run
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
              [ OwedPart "s" "1" SectionStatic FormObject [LicenseNameMIT] Nothing Nothing [] Map.empty [] [] [Overridden "obligations.notice" (Just "Shown elsewhere.")],
                OwedPart "d" "1" SectionDynamic FormObject [LicenseNameLGPL21Only] Nothing Nothing [] (Map.singleton "recipients" [ObligationShown ShownNotice, ObligationSourced SourcedSource, ObligationOfProgram OfProgramModificationPermitted, ObligationOfProgram OfProgramRuntimeNotices, ObligationOfProgram OfProgramReplaceable, ObligationAttested AttestedNoFurtherRestrictions, ObligationAttested AttestedNoConflictingObligations, ObligationAttested AttestedBuildScripts]) [] [] [],
                OwedPart "sh" "1" SectionShipped FormBoth [LicenseNameGPL3Only] Nothing Nothing [] (Map.singleton "recipients" gplOwed) [] [] [],
                OwedPart "e" "1" SectionEmbedded FormBoth [LicenseNameMIT] Nothing Nothing [] (Map.singleton "recipients" [ObligationShown ShownNotice]) [] [] []
              ]
          )
      run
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
      run
        emptyManifest {manifestPackages = [(static "a") {packageLicenses = []}]}
        noInputs
        `shouldBe` Left [OweProblemUnlicensed "a"]

    it "reports an extra part of the same name, version and use as a part found, but not of another use" $
      run
        emptyManifest
          { manifestPackages =
              [ static "a",
                package "s" "1" [ExpressionLeaf LicenseNameMIT]
              ],
            manifestExtraParts =
              [ ExtraPart "a" "1" [LicenseNameMIT] SectionStatic,
                ExtraPart "s" "1" [LicenseNameMIT] SectionShipped,
                ExtraPart "s" "1" [LicenseNameMIT] SectionEmbedded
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
              [ (owed "compiled" "1" SectionStatic [LicenseNameMIT] True False) {owedPartOverridden = [Overridden "use" (Just "It is linked in statically.")]},
                (owed "dlopened" "1" SectionDynamic [LicenseNameLGPL21Only] True True)
                  { owedPartOverridden = [Overridden "use" (Just "The app loads it with dlopen.")],
                    owedPartOwedTo = Map.singleton "recipients" [ObligationShown ShownNotice, ObligationSourced SourcedSource, ObligationOfProgram OfProgramModificationPermitted, ObligationOfProgram OfProgramRuntimeNotices, ObligationOfProgram OfProgramReplaceable, ObligationAttested AttestedNoFurtherRestrictions, ObligationAttested AttestedNoConflictingObligations, ObligationAttested AttestedBuildScripts]
                  },
                (owed "loaded" "1" SectionShipped [LicenseNameLGPL21Only] True True)
                  { owedPartOverridden = [Overridden "use" (Just "Only a test loads it.")],
                    owedPartOwedTo = Map.singleton "recipients" gplOwed
                  }
              ]
          )

    it "holds a part to what its licenses ask under the use its override says" $
      run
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
          [ OweProblemUnmet "compiled" Nothing "recipients" (Activation LicenseNameLGPL21Only "§6" (ObligationOfProgram OfProgramModificationPermitted)) UnmetUndeclared,
            OweProblemUnmet "compiled" Nothing "recipients" (Activation LicenseNameLGPL21Only "§6(a)" (ObligationOfProgram OfProgramRelinkable)) UnmetWithoutRelinking,
            OweProblemUnmet "dlopened" Nothing "recipients" (Activation LicenseNameGPL3Only "§5(c)" (ObligationOfProgram (OfProgramCombinedUnder LicenseNameGPL3Only))) (UnmetOurWorkIncompatible IncompatibilityProprietary),
            OweProblemForbidden "shipped" Nothing "recipients" (LicenseNameOther "unfree") (ActRun :| [ActConvey])
          ]

    it "reports an override of the use of a part that is how licensure finds it used" $
      run
        emptyManifest
          { manifestPackages =
              [ static "a",
                package "l" "1" [ExpressionLeaf LicenseNameMIT],
                package "s" "1" [ExpressionLeaf LicenseNameMIT],
                package "n" "1" [ExpressionLeaf LicenseNameMIT],
                (package "tool" "1" [ExpressionLeaf LicenseNameMIT]) {packageDirect = True},
                package "both" "1" [ExpressionLeaf LicenseNameMIT],
                (package "both" "2" [ExpressionLeaf LicenseNameMIT]) {packageLinkedIn = True},
                (package "other-version" "2" [ExpressionLeaf LicenseNameMIT]) {packageLinkedIn = True}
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
          { manifestExtraParts = [ExtraPart "e" "1" [LicenseNameCC0] SectionEmbedded],
            manifestParts =
              Map.fromList
                [ ("e", emptyPartOverride {partOverrideLicenses = Just [LicenseNameMIT]}),
                  ("nothing", emptyPartOverride {partOverrideCSources = Just (CSources [] [] [])})
                ]
          }
        noInputs
        `shouldBe` Left [OweProblemStale "nothing"]

    it "accepts a loaded package under the LGPL, but not a compiled one for an audience without our source" $
      run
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
      run
        emptyManifest
          { manifestPolicy = declaring gplCombinedDeclared,
            manifestPackages =
              [ (cLibrary "compiled") {packageLinkedIn = True},
                cLibrary "shipped"
              ],
            manifestParts =
              Map.fromList
                [ ("compiled", emptyPartOverride {partOverrideVendored = Just (VendoredDeclaration [VendoredCode "v" [LicenseNameLGPL21Only]] "It holds v.")}),
                  ("shipped", emptyPartOverride {partOverrideVendored = Just (VendoredDeclaration [VendoredCode "w" [LicenseNameLGPL21Only]] "It holds w.")})
                ]
          }
        noInputs {oweInputsClosure = [StorePath "/nix/store/h-shipped-1"]}
        `shouldBe` Left
          [ OweProblemUnmet "compiled" (Just "v") "recipients" (Activation LicenseNameLGPL21Only "§6" (ObligationOfProgram OfProgramModificationPermitted)) UnmetUndeclared,
            OweProblemUnmet "compiled" (Just "v") "recipients" (Activation LicenseNameLGPL21Only "§6(a)" (ObligationOfProgram OfProgramRelinkable)) UnmetWithoutRelinking
          ]

    it "reports every problem of a part at once, though what it holds is unknown" $
      run
        emptyManifest
          { manifestPolicy = declaring gplCombinedDeclared,
            manifestPackages =
              [ (cLibrary "x")
                  { packageLinkedIn = True,
                    packageLicenses = [ExpressionLeaf LicenseNameGPL3Only]
                  },
                (cLibrary "x")
                  { packageLinkedIn = True,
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
      run
        emptyManifest
          { manifestPackages = [static "a"],
            manifestParts = Map.fromList [("a", emptyPartOverride {partOverrideCSources = Just (CSources ["a.c"] [VendoredSources "v" [LicenseNameMIT] ["v/"]] [])})]
          }
        noInputs {oweInputsForeignSources = Map.fromList [(StorePath "/src/a", ForeignSourceUnparseableCabalFile)]}
        `shouldBe` Right
          ( Obligations
              [ (owed "a" "1" SectionStatic [LicenseNameMIT] True False)
                  { owedPartVendored = [OwedVendored "v" [LicenseNameMIT] (Map.singleton "recipients" [ObligationShown ShownNotice])],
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
        `shouldBe` Right (Obligations [(owed "rusty" "1" SectionStatic [LicenseNameMIT] True False) {owedPartOverridden = [Overridden "opaque" (Just "Its crates are known.")]}])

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
              [ package "unused" "1" [ExpressionLeaf LicenseNameMIT],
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
              [ (package "unclassified" "1" [ExpressionLeaf LicenseNameMIT])
                  { packageDistributed = True,
                    packageOurs = True
                  },
                (package "without-c" "1" [ExpressionLeaf LicenseNameMIT])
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
          { manifestPolicy = Policy (Map.singleton "recipients" recipients {audienceOwnSource = OwnSourceReceived}) (Map.fromList [(obligation, "We do.") | obligation <- ObligationOfProgram OfProgramModificationPermitted : gplCombinedDeclared]) Map.empty Map.empty,
            manifestPackages = [static "held"],
            manifestParts = Map.fromList [("held", emptyPartOverride {partOverrideCSources = Just (CSources [] [VendoredSources "v" [LicenseNameLGPL3Only] ["v.c"]] [])})],
            manifestCopyrightHeld = Map.fromList [("held", "Its author wrote all of it.")]
          }
        noInputs {oweInputsForeignSources = Map.fromList [(StorePath "/src/held", ForeignSourceFiles ["v.c"])]}
        `shouldBe` Right
          ( Obligations
              [ (owed "held" "1" SectionStatic [LicenseNameMIT] False True)
                  { owedPartOwedTo = Map.empty,
                    owedPartVendored = [OwedVendored "v" [LicenseNameLGPL3Only] (Map.singleton "recipients" ([ObligationShown ShownNotice, ObligationSourced SourcedSource, ObligationOfProgram OfProgramRelinkable, ObligationOfProgram OfProgramModificationPermitted] ++ gplCombinedDeclared))],
                    owedPartOverridden = [Overridden "cSources" Nothing]
                  }
              ]
          )

    it "keeps the classification of the foreign files of a Haskell library whose copyright is held, though isOurs does not claim it, but not that of another library that is unused" $
      run
        emptyManifest
          { manifestPackages =
              [ (package "held" "1" [ExpressionLeaf LicenseNameMIT]) {packageDistributed = True},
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
          { manifestPolicy = declaring gplCombinedDeclared,
            manifestPackages =
              [ (static "ours") {packageOurs = True},
                (static "ours-gpl")
                  { packageOurs = True,
                    packageLicenses = [ExpressionLeaf LicenseNameGPL3Only]
                  },
                (package "app" "1" [ExpressionLeaf LicenseNameGPL3Only])
                  { packageOurs = True,
                    packageDistributed = True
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
      run
        emptyManifest
          { manifestPolicy = declaring gplDeclared,
            manifestPackages =
              [ (static "ours") {packageOurs = True},
                (package "app" "1" [ExpressionLeaf LicenseNameGPL3Only])
                  { packageOurs = True,
                    packageDistributed = True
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
              [ (owed "ours" "1" SectionStatic [LicenseNameMIT] True False)
                  { owedPartVendored = [OwedVendored "v" [LicenseNameCC0] Map.empty],
                    owedPartOverridden = [Overridden "cSources" Nothing]
                  },
                (owed "app" "1" SectionShipped [LicenseNameGPL3Only] True True) {owedPartOwedTo = Map.singleton "recipients" gplOwed}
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
              [ (package "claimed-not" "1" [ExpressionLeaf LicenseNameMIT]) {packageDistributed = True},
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

    let eitherOf first rest = ExpressionOr (ExpressionLeaf first) (fmap ExpressionLeaf rest)
    let chosen name use licenses notice source from =
          (owed name "1" use licenses notice source) {owedPartChosenFrom = Just from}

    it "takes the choice of a part's licenses that asks least of us, and records what it chose from" $
      run
        emptyManifest
          { manifestPackages =
              [ (static "a") {packageLicenses = [eitherOf LicenseNameMIT (LicenseNameCC0 :| [])]},
                (static "b") {packageLicenses = [ExpressionLeaf LicenseNameMIT, eitherOf LicenseNameCC0 (LicenseNameMIT :| [])]}
              ]
          }
        noInputs
        `shouldBe` Right
          ( Obligations
              [ chosen "a" SectionStatic [LicenseNameCC0] False False (ExpressionOr (ExpressionLeaf LicenseNameMIT) (ExpressionLeaf LicenseNameCC0 :| [])),
                chosen "b" SectionStatic [LicenseNameMIT, LicenseNameCC0] True False (ExpressionAnd (ExpressionLeaf LicenseNameMIT) (ExpressionOr (ExpressionLeaf LicenseNameCC0) (ExpressionLeaf LicenseNameMIT :| []) :| []))
              ]
          )

    it "takes a choice that is accepted over one that asks less, and one that asks for no source over one that does" $
      run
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
              [ chosen "a" SectionStatic [LicenseNameMIT] True False (ExpressionOr (ExpressionLeaf (LicenseNameOther "LicenseRef-Unread")) (ExpressionLeaf LicenseNameMIT :| [])),
                chosen "l" SectionDynamic [LicenseNameMIT] True False (ExpressionOr (ExpressionLeaf LicenseNameLGPL21Only) (ExpressionLeaf LicenseNameMIT :| []))
              ]
          )

    it "prefers a choice whose notices the root of its source holds a license file named for, and otherwise the one listed first" $
      run
        emptyManifest
          { manifestPackages =
              [ (static "named") {packageLicenses = [eitherOf LicenseNameApache2 (LicenseNameMIT :| [])]},
                (static "unnamed") {packageLicenses = [eitherOf LicenseNameApache2 (LicenseNameMIT :| [])]}
              ]
          }
        noInputs {oweInputsRootFiles = Map.fromList [(StorePath "/src/named", ["LICENSE-MIT", "README"]), (StorePath "/src/unnamed", ["LICENSE"])]}
        `shouldBe` Right
          ( Obligations
              [ chosen "named" SectionStatic [LicenseNameMIT] True False (ExpressionOr (ExpressionLeaf LicenseNameApache2) (ExpressionLeaf LicenseNameMIT :| [])),
                chosen "unnamed" SectionStatic [LicenseNameApache2] True False (ExpressionOr (ExpressionLeaf LicenseNameApache2) (ExpressionLeaf LicenseNameMIT :| []))
              ]
          )

    it "refuses what is shipped under no license at all" $
      run
        emptyManifest {manifestPackages = [(package "s" "1" []) {packageDistributed = True}]}
        noInputs {oweInputsClosure = [StorePath "/nix/store/h-s-1"]}
        `shouldBe` Left [OweProblemUnlicensed "s"]

    it "prefers a choice that asks for nothing over one whose notice a license file is named for, and one that asks for no source over one whose notices it holds" $
      run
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
              [ chosen "a" SectionStatic [LicenseNameCC0] False False (ExpressionOr (ExpressionLeaf LicenseNameMIT) (ExpressionLeaf LicenseNameCC0 :| [])),
                chosen "l" SectionDynamic [LicenseNameMIT] True False (ExpressionOr (ExpressionLeaf LicenseNameLGPL21Only) (ExpressionLeaf LicenseNameMIT :| []))
              ]
          )

    it "reports a part whose licenses leave no choice accepted for how it is used, with every choice" $
      run
        emptyManifest
          { manifestPolicy = declaring gplDeclared,
            manifestPackages =
              [ (static "compiled") {packageLicenses = [eitherOf LicenseNameGPL3Only (LicenseNameGPL2Only :| [])]},
                package "loaded" "1" [eitherOf LicenseNameGPL3Only (LicenseNameGPL2Only :| [])],
                (package "shipped" "1" [ExpressionOr (ExpressionLeaf (LicenseNameOther "unfree")) (ExpressionLeaf (LicenseNameOther "other-unfree") :| [])]) {packageDistributed = True},
                (package "free" "1" [ExpressionOr (ExpressionLeaf (LicenseNameOther "unfree")) (ExpressionLeaf LicenseNameGPL3Only :| [])]) {packageDistributed = True}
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
              [ ([LicenseNameGPL3Only], [OweProblemUnmet "compiled" Nothing "recipients" (Activation LicenseNameGPL3Only "§5(c)" (ObligationOfProgram (OfProgramCombinedUnder LicenseNameGPL3Only))) (UnmetOurWorkIncompatible IncompatibilityProprietary), OweProblemUnmet "compiled" Nothing "recipients" (Activation LicenseNameGPL3Only "§5(d)" (ObligationOfProgram OfProgramRuntimeNotices)) UnmetUndeclared]),
                ([LicenseNameGPL2Only], [OweProblemUnmet "compiled" Nothing "recipients" (Activation LicenseNameGPL2Only "§2(b)" (ObligationOfProgram (OfProgramCombinedUnder LicenseNameGPL2Only))) (UnmetOurWorkIncompatible IncompatibilityProprietary), OweProblemUnmet "compiled" Nothing "recipients" (Activation LicenseNameGPL2Only "§2(c)" (ObligationOfProgram OfProgramRuntimeNotices)) UnmetUndeclared])
              ],
            OweProblemNoChoiceAccepted
              "loaded"
              SectionDynamic
              [ ([LicenseNameGPL3Only], [OweProblemUnmet "loaded" Nothing "recipients" (Activation LicenseNameGPL3Only "§5(c)" (ObligationOfProgram (OfProgramCombinedUnder LicenseNameGPL3Only))) (UnmetOurWorkIncompatible IncompatibilityProprietary), OweProblemUnmet "loaded" Nothing "recipients" (Activation LicenseNameGPL3Only "§5(d)" (ObligationOfProgram OfProgramRuntimeNotices)) UnmetUndeclared]),
                ([LicenseNameGPL2Only], [OweProblemUnmet "loaded" Nothing "recipients" (Activation LicenseNameGPL2Only "§2(b)" (ObligationOfProgram (OfProgramCombinedUnder LicenseNameGPL2Only))) (UnmetOurWorkIncompatible IncompatibilityProprietary), OweProblemUnmet "loaded" Nothing "recipients" (Activation LicenseNameGPL2Only "§2(c)" (ObligationOfProgram OfProgramRuntimeNotices)) UnmetUndeclared])
              ],
            OweProblemNoChoiceAccepted
              "shipped"
              SectionShipped
              [ ([LicenseNameOther "unfree"], [OweProblemForbidden "shipped" Nothing "recipients" (LicenseNameOther "unfree") (ActRun :| [ActConvey])]),
                ([LicenseNameOther "other-unfree"], [OweProblemForbidden "shipped" Nothing "recipients" (LicenseNameOther "other-unfree") (ActRun :| [ActConvey])])
              ]
          ]

    it "takes the choice someone made, saying why, and reports one that is no choice, is not accepted, or is the one licensure takes" $
      run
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
            OweProblemUnmet "refused" Nothing "recipients" (Activation LicenseNameGPL3Only "§1 and §6" (ObligationAttested AttestedBuildScripts)) UnmetUndeclared,
            OweProblemUnmet "refused" Nothing "recipients" (Activation LicenseNameGPL3Only "§10" (ObligationAttested AttestedNoFurtherRestrictions)) UnmetUndeclared,
            OweProblemUnmet "refused" Nothing "recipients" (Activation LicenseNameGPL3Only "§11 and §12" (ObligationAttested AttestedNoConflictingObligations)) UnmetUndeclared,
            OweProblemUnmet "refused" Nothing "recipients" (Activation LicenseNameGPL3Only "§5(c)" (ObligationOfProgram (OfProgramCombinedUnder LicenseNameGPL3Only))) (UnmetOurWorkIncompatible IncompatibilityProprietary),
            OweProblemUnmet "refused" Nothing "recipients" (Activation LicenseNameGPL3Only "§5(d)" (ObligationOfProgram OfProgramRuntimeNotices)) UnmetUndeclared,
            OweProblemChoiceUnneeded "taken"
          ]

    it "lists a part under the choice someone made, with why" $
      run
        emptyManifest
          { manifestPackages = [(static "made") {packageLicenses = [eitherOf LicenseNameMIT (LicenseNameApache2 :| [])]}],
            manifestParts = Map.fromList [("made", emptyPartOverride {partOverrideChoice = Just (ChoiceOverride [LicenseNameApache2] "Its other users take it under Apache.")})]
          }
        noInputs
        `shouldBe` Right
          ( Obligations
              [ (chosen "made" SectionStatic [LicenseNameApache2] True False (ExpressionOr (ExpressionLeaf LicenseNameMIT) (ExpressionLeaf LicenseNameApache2 :| [])))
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
        `shouldBe` Right (Obligations [owed "plain" "1" SectionStatic [LicenseNameMIT] True False])

    it "refuses each part in the whole a part asks to be offered under its license, however it is in it, and the code of others a part holds, but not what is only shipped beside it" $
      run
        emptyManifest
          { manifestPolicy = Policy (Map.singleton "recipients" recipients {audienceOwnSource = OwnSourceReceived}) (Map.fromList [(obligation, "We do.") | obligation <- ObligationAttested AttestedDistinctName : gplCombinedDeclared]) Map.empty Map.empty,
            manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
            manifestPackages =
              [ (package "app" "1" [ExpressionLeaf LicenseNameMIT])
                  { packageOurs = True,
                    packageDistributed = True
                  },
                (static "gpl") {packageLicenses = [ExpressionLeaf LicenseNameGPL3Only]},
                (static "holder") {packageKind = PackageKindNix},
                package "loaded" "1" [ExpressionLeaf LicenseNameOpenSSL],
                package "shipped" "1" [ExpressionLeaf LicenseNameOpenSSL]
              ],
            manifestParts = Map.singleton "holder" emptyPartOverride {partOverrideVendored = Just (VendoredDeclaration [VendoredCode "ssl" [LicenseNameOpenSSL]] "Its lib holds ssl.")},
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

    it "permits code under an exception for object code to be part of any whole only in the form that exception is about" $
      run
        emptyManifest
          { manifestPolicy = Policy (Map.singleton "recipients" recipients {audienceOwnSource = OwnSourceReceived}) (Map.fromList [(obligation, "We do.") | obligation <- gplCombinedDeclared]) Map.empty Map.empty,
            manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
            manifestPackages =
              [ (package "app" "1" [ExpressionLeaf LicenseNameMIT])
                  { packageOurs = True,
                    packageDistributed = True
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
      run
        emptyManifest
          { manifestPolicy = Policy (Map.singleton "recipients" recipients {audienceOwnSource = OwnSourceReceived}) (Map.fromList [(obligation, "We do.") | obligation <- gplCombinedDeclared]) Map.empty Map.empty,
            manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
            manifestPackages =
              [ (package "app" "1" [ExpressionLeaf LicenseNameMIT])
                  { packageOurs = True,
                    packageDistributed = True
                  },
                (static "holder") {packageKind = PackageKindNix},
                (static "apache") {packageLicenses = [ExpressionLeaf LicenseNameApache2]}
              ],
            manifestParts = Map.singleton "holder" emptyPartOverride {partOverrideVendored = Just (VendoredDeclaration [VendoredCode "g" [LicenseNameGPL2Only]] "Its lib holds g.")}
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
      run
        emptyManifest
          { manifestPackages = [(static "holder") {packageKind = PackageKindNix}],
            manifestParts = Map.singleton "holder" emptyPartOverride {partOverrideVendored = Just (VendoredDeclaration [VendoredCode "u" [LicenseNameOther "LicenseRef-Unknown"]] "Its lib holds u.")}
          }
        noInputs
        `shouldBe` Left [OweProblemForbidden "holder" (Just "u") "recipients" (LicenseNameOther "LicenseRef-Unknown") (ActRun :| [ActConvey, ActCombine])]

    it "refuses an extra part under a license that does not permit what we do with it" $
      run emptyManifest {manifestExtraParts = [ExtraPart "unread" "1" [LicenseNameOther "LicenseRef-Unknown"] SectionShipped]} noInputs
        `shouldBe` Left [OweProblemForbidden "unread" Nothing "recipients" (LicenseNameOther "LicenseRef-Unknown") (ActRun :| [ActConvey])]

    it "takes what licenses the policy declares to be used by the code of others parts hold, as the user or licensure declares or classifies it, and by extra parts, and reports one licensure knows though a part is under it" $
      run
        emptyManifest
          { manifestPolicy = (manifestPolicy emptyManifest) {policyLicenseTerms = Map.fromList [(name, LicenseTerms AsksNotice "It asks that its notice be kept.") | name <- ["LicenseRef-Declared", "LicenseRef-Known", "LicenseRef-Classified", "LicenseRef-Extra", "MIT"]]},
            manifestPackages =
              [ (static "declared") {packageKind = PackageKindNix},
                (static "known") {packageKind = PackageKindNix},
                static "classified"
              ],
            manifestParts =
              Map.fromList
                [ ("declared", emptyPartOverride {partOverrideVendored = Just (VendoredDeclaration [VendoredCode "d" [LicenseNameOther "LicenseRef-Declared"]] "Its lib holds d.")}),
                  ("classified", emptyPartOverride {partOverrideCSources = Just (CSources [] [VendoredSources "c" [LicenseNameOther "LicenseRef-Classified"] ["cbits/"]] [])})
                ],
            manifestKnown = Map.singleton "known" emptyPartOverride {partOverrideVendored = Just (VendoredDeclaration [VendoredCode "k" [LicenseNameOther "LicenseRef-Known"]] "Its lib holds k.")},
            manifestExtraParts = [ExtraPart "extra" "1" [LicenseNameOther "LicenseRef-Extra"] SectionStatic]
          }
        noInputs {oweInputsForeignSources = Map.singleton (StorePath "/src/classified") (ForeignSourceFiles ["cbits/c.c"])}
        `shouldBe` Left [OweProblemLicenseTermsUnneeded "MIT"]

    it "keeps every declaration that something owed asks for, though nothing owed asks for what the GPL asks" $
      run
        emptyManifest
          { manifestPolicy =
              Policy
                (Map.singleton "readers" recipients {audienceAdvertising = AdvertisingDone})
                (Map.fromList [(ObligationAttested AttestedAdvertisingAcknowledgement, "Our advertising acknowledges it."), (ObligationAttested AttestedNoEndorsement, "Our advertising names no one.")])
                Map.empty
                Map.empty,
            manifestPackages = [(static "adv") {packageLicenses = [ExpressionLeaf LicenseNameBSD4Clause]}]
          }
        noInputs
        `shouldBe` Right (Obligations [(owed "adv" "1" SectionStatic [LicenseNameBSD4Clause] True False) {owedPartOwedTo = Map.singleton "readers" [ObligationShown ShownNotice, ObligationAttested AttestedAdvertisingAcknowledgement, ObligationAttested AttestedNoEndorsement]}])

    it "waives only the notice of a part where an override says its notice is not owed" $
      run
        emptyManifest
          { manifestPolicy = declaring gplDeclared,
            manifestPackages = [package "s" "2" [ExpressionLeaf LicenseNameGPL3Only]],
            manifestParts = Map.singleton "s" emptyPartOverride {partOverrideObligations = Just (ObligationsOverride (Just Waived) Nothing Nothing "Its notice is in the documentation we ship.")}
          }
        noInputs {oweInputsClosure = [StorePath "/nix/store/h-s-2"]}
        `shouldBe` Right
          ( Obligations
              [ (owed "s" "2" SectionShipped [LicenseNameGPL3Only] False True)
                  { owedPartOwedTo = Map.singleton "recipients" (ObligationSourced SourcedSource : gplDeclared),
                    owedPartOverridden = [Overridden "obligations.notice" (Just "Its notice is in the documentation we ship.")]
                  }
              ]
          )

    it "refuses a part that asks for the whole to be offered under its license, where a license of what is ours, which permits everything, may not be" $
      run
        emptyManifest
          { manifestPolicy = Policy (Map.singleton "recipients" recipients {audienceOwnSource = OwnSourceReceived}) (Map.fromList [(obligation, "We do.") | obligation <- gplCombinedDeclared]) Map.empty Map.empty,
            manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
            manifestPackages =
              [ (package "app" "1" [ExpressionLeaf LicenseNameGPL2Only])
                  { packageOurs = True,
                    packageDistributed = True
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

    it "takes no one to use an extra part, or the code of others a part holds, over a network where an override says they never interact with it" $ do
      let neverInteract = Just (ObligationsOverride Nothing Nothing (Just Waived) "Nothing that users use over a network runs it.")
      run
        emptyManifest
          { manifestPolicy =
              Policy
                ( Map.singleton
                    "users"
                    recipients
                      { audienceBinaries = BinariesWithheld,
                        audienceNetwork = NetworkInteraction
                      }
                )
                Map.empty
                Map.empty
                Map.empty,
            manifestPackages = [(static "holder") {packageKind = PackageKindNix}],
            manifestParts =
              Map.fromList
                [ ( "holder",
                    emptyPartOverride
                      { partOverrideVendored = Just (VendoredDeclaration [VendoredCode "a" [LicenseNameAGPL3Only]] "Its lib holds a."),
                        partOverrideObligations = neverInteract
                      }
                  ),
                  ("web", emptyPartOverride {partOverrideObligations = neverInteract})
                ],
            manifestExtraParts = [ExtraPart "web" "1" [LicenseNameAGPL3Only] SectionStatic]
          }
        noInputs
        `shouldBe` Right
          ( Obligations
              [ (owed "holder" "1" SectionStatic [LicenseNameMIT] False False)
                  { owedPartVendored = [OwedVendored "a" [LicenseNameAGPL3Only] Map.empty],
                    owedPartOverridden =
                      [ Overridden "vendored" (Just "Its lib holds a."),
                        Overridden "obligations.networkSource" (Just "Nothing that users use over a network runs it.")
                      ]
                  },
                OwedPart "web" "1" SectionStatic FormObject [LicenseNameAGPL3Only] Nothing Nothing [] Map.empty [] [] [Overridden "obligations.networkSource" (Just "Nothing that users use over a network runs it.")]
              ]
          )

    it "takes the form the user's override of a part says, and what of it the packages of its name and version hold, and says nothing of a form licensure knows that is the one it finds" $
      run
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
              [ (owed "known" "1" SectionStatic [LicenseNameMIT] True False) {owedPartOverridden = [Overridden "form" (Just "It is a library.")]},
                (owed "sources" "1" SectionStatic [LicenseNameMIT] True False)
                  { owedPartForm = FormSource,
                    owedPartOverridden = [Overridden "form" (Just "Its headers are all it compiles in.")]
                  },
                (owed "dup" "1" SectionShipped [LicenseNameMIT] True False) {owedPartForm = FormBoth}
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
      run manifest noInputs
        `shouldBe` Right
          ( Obligations
              [ OwedPart "fonts" "1" SectionShipped FormSource [LicenseNameGPL3Only] Nothing Nothing [] (Map.singleton "recipients" [ObligationShown ShownNotice, ObligationAttested AttestedNoFurtherRestrictions, ObligationAttested AttestedNoConflictingObligations]) [] [] [],
                OwedPart "known" "1" SectionShipped FormBoth [LicenseNameMIT] Nothing Nothing [] (Map.singleton "recipients" [ObligationShown ShownNotice]) [] [] []
              ]
          )
      run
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
            OweProblemFormUnneeded "lib" FormObject,
            OweProblemUnmet "gpl" Nothing "recipients" (Activation LicenseNameGPL3Only "§1 and §6" (ObligationAttested AttestedBuildScripts)) UnmetUndeclared
          ]

    it "holds the code of others a part holds, in the form its override says, and an extra part, to what is ours being offered under its licenses" $
      run
        emptyManifest
          { manifestPolicy = Policy (Map.singleton "recipients" recipients {audienceOwnSource = OwnSourceReceived}) (Map.fromList [(obligation, "We do.") | obligation <- gplCombinedDeclared]) Map.empty Map.empty,
            manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
            manifestPackages =
              [ (package "app" "1" [ExpressionLeaf LicenseNameMIT])
                  { packageOurs = True,
                    packageDistributed = True
                  },
                (static "holder") {packageKind = PackageKindNix}
              ],
            manifestParts =
              Map.singleton
                "holder"
                emptyPartOverride
                  { partOverrideVendored = Just (VendoredDeclaration [VendoredCode "g" [LicenseNameGPL3Only]] "Its lib holds g."),
                    partOverrideForm = Just (FormOverride FormSource "It compiles g in from its headers.")
                  },
            manifestExtraParts = [ExtraPart "e" "1" [LicenseNameGPL3Only] SectionStatic]
          }
        noInputs {oweInputsClosure = [StorePath "/nix/store/h-app-1"]}
        `shouldBe` Right
          ( Obligations
              [ OwedPart "e" "1" SectionStatic FormObject [LicenseNameGPL3Only] Nothing Nothing [] (Map.singleton "recipients" [ObligationShown ShownNotice, ObligationSourced SourcedSource, ObligationOfProgram (OfProgramCombinedUnder LicenseNameGPL3Only), ObligationOfProgram OfProgramRuntimeNotices, ObligationAttested AttestedNoFurtherRestrictions, ObligationAttested AttestedNoConflictingObligations, ObligationAttested AttestedBuildScripts]) [] [] [],
                (owed "holder" "1" SectionStatic [LicenseNameMIT] True False)
                  { owedPartForm = FormSource,
                    owedPartVendored = [OwedVendored "g" [LicenseNameGPL3Only] (Map.singleton "recipients" [ObligationShown ShownNotice, ObligationOfProgram (OfProgramCombinedUnder LicenseNameGPL3Only), ObligationOfProgram OfProgramRuntimeNotices, ObligationAttested AttestedNoFurtherRestrictions, ObligationAttested AttestedNoConflictingObligations])],
                    owedPartOverridden =
                      [ Overridden "vendored" (Just "Its lib holds g."),
                        Overridden "form" (Just "It compiles g in from its headers.")
                      ]
                  }
              ]
          )

    it "holds the code of others in what is ours to what its licenses ask of object code compiled into it, modified where what is ours is, and given to those it is given to" $ do
      let manifest =
            emptyManifest
              { manifestPolicy = declaring [ObligationAttested AttestedEligibleCompilation],
                manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
                manifestPackages =
                  [ (cLibrary "app")
                      { packageOurs = True,
                        packageDistributed = True,
                        packageChanges = [StorePath "/changes/app"]
                      }
                  ],
                manifestParts = Map.singleton "app" emptyPartOverride {partOverrideVendored = Just (VendoredDeclaration [VendoredCode "apache" [LicenseNameApache2], VendoredCode "gccrt" [LicenseNameWith LicenseNameGPL3OrLater ExceptionNameGCC31]] "It holds them.")}
              }
      let inputs =
            noInputs
              { oweInputsClosure = [StorePath "/nix/store/h-app-1"],
                oweInputsChanged = Map.singleton (StorePath "/changes/app") ["app.c"]
              }
      run manifest inputs
        `shouldBe` Right
          ( Obligations
              [ (owed "app" "1" SectionStatic [LicenseNameMIT] False False)
                  { owedPartChanges = [StorePath "/changes/app"],
                    owedPartVendored =
                      [ OwedVendored "apache" [LicenseNameApache2] (Map.singleton "recipients" [ObligationShown ShownNotice, ObligationShown ShownChangedFiles]),
                        OwedVendored "gccrt" [LicenseNameWith LicenseNameGPL3OrLater ExceptionNameGCC31] (Map.singleton "recipients" [ObligationAttested AttestedEligibleCompilation])
                      ],
                    owedPartOverridden = [Overridden "vendored" (Just "It holds them.")]
                  }
              ]
          )
      run
        manifest
          { manifestPolicy =
              Policy
                ( Map.fromList
                    [ ("recipients", recipients),
                      ( "users",
                        recipients
                          { audienceBinaries = BinariesWithheld,
                            audienceNetwork = NetworkInteraction
                          }
                      )
                    ]
                )
                (Map.singleton (ObligationAttested AttestedEligibleCompilation) "Only GCC compiles it.")
                Map.empty
                Map.empty
          }
        inputs {oweInputsChanged = Map.empty}
        `shouldBe` Right
          ( Obligations
              [ (owed "app" "1" SectionStatic [LicenseNameMIT] False False)
                  { owedPartVendored =
                      [ OwedVendored "apache" [LicenseNameApache2] (Map.singleton "recipients" [ObligationShown ShownNotice]),
                        OwedVendored "gccrt" [LicenseNameWith LicenseNameGPL3OrLater ExceptionNameGCC31] (Map.singleton "recipients" [ObligationAttested AttestedEligibleCompilation])
                      ],
                    owedPartOverridden = [Overridden "vendored" (Just "It holds them.")]
                  }
              ]
          )

  describe "bestChoice" $ do
    -- What each choice owes: the GPL its source and notice, MIT and Apache
    -- their notice, and CC0 nothing.
    let owedBy licenses = concat [[ObligationShown ShownNotice | any (`elem` [LicenseNameGPL3Only, LicenseNameMIT, LicenseNameApache2]) licenses], [ObligationSourced SourcedSource | LicenseNameGPL3Only `elem` licenses]]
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
      let reaching licenses =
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

  describe "resolveGraph" $ do
    let node key =
          Package
            { packageKey = key,
              packageName = key,
              packageVersion = "1",
              packageLicenses = [],
              packageSource = Nothing,
              packageSources = [],
              packageChanges = [],
              packageOutputs = [Output "out" (StorePath (Text.concat ["/nix/store/h-", key]))],
              packageLinksAgainst = [],
              packagePropagates = [],
              packageCompiledInWith = [],
              packageBuiltWith = [],
              packageLinkedIn = False,
              packageCompiledInto = [],
              packageOurs = False,
              packageDistributed = False,
              packageKind = PackageKindNix,
              packageCompiler = Nothing,
              packageDirect = False
            }
    let flags packages = [(packageKey package, packageLinkedIn package, packageDirect package) | package <- packages]

    it "takes what a program of others in the runtime closure links against, and what that hands on and compiles in with it, but is not in the runtime closure itself, to be compiled into it" $
      [ (packageKey package, packageCompiledInto package)
      | package <-
          resolveGraph
            (Set.fromList [StorePath "/nix/store/h-tool", StorePath "/nix/store/h-tool2", StorePath "/nix/store/h-shared", StorePath "/nix/store/h-ours", StorePath "/nix/store/h-ours-shipped"])
            [ (node "tool") {packageLinksAgainst = ["static", "shared"]},
              (node "tool2") {packageLinksAgainst = ["static"]},
              (node "ours-shipped")
                { packageOurs = True,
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
                { packageOurs = True,
                  packageDistributed = True,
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
              OweProblemUnmet "a" Nothing "users" (Activation LicenseNameLGPL21Only "§6(a)" (ObligationOfProgram OfProgramRelinkable)) UnmetWithoutRelinking,
              OweProblemUnmet "a" (Just "v") "users" (Activation LicenseNameGPL3Only "§5(c)" (ObligationOfProgram (OfProgramCombinedUnder LicenseNameGPL3Only))) (UnmetOurWorkIncompatible IncompatibilityProprietary),
              OweProblemUnmet "a" Nothing "users" (Activation LicenseNameAGPL3Only "§13" (ObligationSourced SourcedNetworkSource)) UnmetWithoutOwnSource,
              OweProblemUnmet "a" Nothing "users" (Activation LicenseNameBSD4Clause "condition 3" (ObligationAttested AttestedAdvertisingAcknowledgement)) UnmetUndeclared,
              OweProblemUnmet "a" Nothing "users" (Activation LicenseNameGPL3Only "§6" (ObligationAttested AttestedInstallationInformation)) UnmetUndeclared,
              OweProblemUnmet "a" Nothing "users" (Activation LicenseNameLGPL21Only "§6" (ObligationOfProgram OfProgramModificationPermitted)) UnmetUndeclared,
              OweProblemUnmet "a" Nothing "users" (Activation LicenseNameSleepycat "condition 3" (ObligationOfProgram OfProgramWholeSource)) UnmetWithoutOwnSource,
              OweProblemUnmet "a" Nothing "users" (Activation LicenseNameSleepycat "condition 3" (ObligationOfProgram OfProgramWholeSourceRedistributable)) UnmetUndeclared,
              OweProblemProgramUnmet "p" "a" "users" (Activation LicenseNameLGPL21Only "§6" (ObligationOfProgram OfProgramModificationPermitted)) UnmetUndeclared,
              OweProblemProgramUnmet "p" "a" "users" (Activation LicenseNameLGPL21Only "§6(a)" (ObligationOfProgram OfProgramRelinkable)) UnmetWithoutRelinking,
              OweProblemProgramUnmet "p" "a" "users" (Activation LicenseNameAGPL3Only "§13" (ObligationSourced SourcedNetworkSource)) UnmetWithoutOwnSource,
              OweProblemProgramUnmet "p" "a" "users" (Activation LicenseNameGPL3Only "§5(c)" (ObligationOfProgram (OfProgramCombinedUnder LicenseNameGPL3Only))) (UnmetOurWorkIncompatible IncompatibilityProprietary),
              OweProblemProgramUnmet "p" "a" "users" (Activation LicenseNameGPL3Only "§5(c)" (ObligationOfProgram (OfProgramCombinedUnder LicenseNameGPL3Only))) (UnmetOurWorkIncompatible (IncompatibilityRefused (Refusal LicenseNameApache2 [] :| []))),
              OweProblemProgramCombinationRefused "p" "a" LicenseNameGPL2Only "b" (Refusal LicenseNameApache2 []),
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
              OweProblemDeclarationUnneeded (ObligationAttested AttestedAdvertisingAcknowledgement),
              OweProblemDeclarationUnneeded (ObligationAttested AttestedInstallationInformation),
              OweProblemDeclarationUnneeded (ObligationOfProgram OfProgramModificationPermitted),
              OweProblemUnlicensed "a",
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
              OweProblemFormUnneeded "a" FormBoth
            ]
