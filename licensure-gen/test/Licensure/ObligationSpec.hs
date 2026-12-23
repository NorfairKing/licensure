{-# LANGUAGE OverloadedStrings #-}

module Licensure.ObligationSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (isJust, isNothing)
import qualified Data.Text as Text
import Licensure
import Licensure.Gen ()
import Licensure.License
import Licensure.Licenses (Refusal (..))
import Licensure.Literals ()
import Licensure.Manifest (BuiltFrom (..), Compiler (..), DefinedBy (..), Directness (..), Distribution (..), Linkage (..), Ownership (..), Package (..), PackageKind (..))
import Licensure.Obligation
import Licensure.Policy
import Licensure.TestUtils
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  let policy = emptyPolicy

  describe "ourWorkIncompatibility" $ do
    it "knows what every license permits what it covers to be part of" $
      pureGoldenStringFile "test_resources/license-combinations.txt" $
        unlines
          [ unwords
              ( concat [Text.unpack (renderLicenseName license), ":"]
                  : [ Text.unpack (renderLicenseName target)
                    | target <- knownLicenseNames ++ [other],
                      isNothing (ourWorkIncompatibility policy (OurWorkLicensed (([license] :| []) :| [])) target)
                    ]
              )
          | let other = LicenseNameOther "Some-License",
            license <- knownLicenseNames ++ [other]
          ]

    it "permits nothing proprietary to be part of anything" $
      forAllValid $ \target ->
        ourWorkIncompatibility policy OurWorkProprietary target `shouldBe` Just IncompatibilityProprietary

    it "permits what is ours to be part of a whole only where every part of it permits that, citing what refuses" $
      ourWorkIncompatibility policy (OurWorkLicensed (([LicenseNameMIT] :| []) :| [[LicenseNameOpenSSL] :| []])) LicenseNameGPL3Only
        `shouldBe` Just
          ( IncompatibilityRefused
              ( Refusal
                  { refusalLicense = LicenseNameOpenSSL,
                    refusalGrants = []
                  }
                  :| []
              )
          )

    it "takes what is ours to be compiled in as object code, which an exception for object code lets be part of any whole" $
      ourWorkIncompatibility policy (OurWorkLicensed (([LicenseNameWith LicenseNameGPL2Only ExceptionNameGCC20] :| []) :| [])) LicenseNameGPL3Only `shouldBe` Nothing

    it "permits what is ours to be part of a whole where any of its choices does" $
      ourWorkIncompatibility policy (OurWorkLicensed (([LicenseNameOpenSSL] :| [[LicenseNameMIT]]) :| [])) LicenseNameGPL3Only `shouldBe` Nothing

    it "cites each license that refuses once, however many parts of ours are under it" $
      ourWorkIncompatibility policy (OurWorkLicensed (([LicenseNameOpenSSL] :| []) :| [[LicenseNameOther "Some-License"] :| [], [LicenseNameOpenSSL] :| []])) LicenseNameGPL3Only
        `shouldBe` Just
          ( IncompatibilityRefused
              ( Refusal
                  { refusalLicense = LicenseNameOpenSSL,
                    refusalGrants = []
                  }
                  :| [ Refusal
                         { refusalLicense = LicenseNameOther "Some-License",
                           refusalGrants = []
                         }
                     ]
              )
          )

    it "permits a part of ours to be part of a whole only where every license it is under at once does" $
      ourWorkIncompatibility policy (OurWorkLicensed (([LicenseNameMIT, LicenseNameOpenSSL] :| []) :| [])) LicenseNameGPL3Only
        `shouldBe` Just
          ( IncompatibilityRefused
              ( Refusal
                  { refusalLicense = LicenseNameOpenSSL,
                    refusalGrants = []
                  }
                  :| []
              )
          )

  describe "gplCompatible" $ do
    -- [check:tag GoldenCompilerCompatibility]
    -- Mutation is off for what this covers every case of, the license
    -- GPL-compatibility is judged against.
    -- Keep it covering every license licensure knows.
    it "takes a compiler under each license it knows, or under one it does not, to be GPL-compatible where code under that license may be part of a whole under the GPL 3, as object code" $
      pureGoldenStringFile "test_resources/compiler-compatibility.txt" $
        unlines
          [ unwords [concat [Text.unpack (renderLicenseName license), ":"], show (gplCompatible (CompilerLicensed "cc" (ExpressionLeaf license :| [])))]
          | license <- knownLicenseNames ++ [LicenseNameWith LicenseNameGPL2Only ExceptionNameGCC20, LicenseNameWith LicenseNameGPL3OrLater ExceptionNameGCC31, LicenseNameWith LicenseNameGPL3OrLater ExceptionNameBison22, LicenseNameWith LicenseNameApache2 ExceptionNameLLVM, LicenseNameOther "Some-License"]
          ]

    it "takes a compiler to be GPL-compatible where any choice its licenses leave is, but not one that states no license" $
      map gplCompatible [CompilerLicensed "cc" (ExpressionOr (ExpressionLeaf (LicenseNameOther "LicenseRef-Proprietary")) (ExpressionLeaf LicenseNameMIT :| []) :| []), CompilerLicensed "cc" (ExpressionLeaf LicenseNameMIT :| [ExpressionLeaf LicenseNameGPL2Only]), CompilerUnlicensed "cc"]
        `shouldBe` [True, False, False]

  describe "packageUnseen" $ do
    let package :: [Compiler] -> [Compiler] -> BuiltFrom -> DefinedBy -> Package
        package compilers tools builtFrom definedBy =
          Package
            { packageKey = "/drv/app",
              packageName = "app",
              packageVersion = "1",
              packageLicenses = [],
              packageSource = Nothing,
              packageSourceSubdir = Nothing,
              packageSources = [],
              packageChanges = [],
              packageOutputs = [],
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
              packageCompilers = compilers,
              packageTools = tools,
              packageBuiltFrom = builtFrom,
              packageDefinedBy = definedBy,
              packageDirect = DirectnessIndirect
            }
    let gcc = CompilerLicensed "gcc" (ExpressionLeaf LicenseNameGPL3OrLater :| [])
    it "takes what is built from source by GPL-compatible compilers and with free tools to be compiled eligibly, nixpkgs' own being built from source unless it says otherwise" $
      [ packageUnseen (package [gcc] [CompilerLicensed "perl" (ExpressionLeaf LicenseNameArtistic1 :| [])] BuiltFromSource DefinedByElsewhere),
        packageUnseen (package [gcc] [] BuiltFromUnstated DefinedByNixpkgs)
      ]
        `shouldBe` [[], []]

    it "names why it cannot tell what compiled the rest" $
      [ packageUnseen (package [] [] BuiltFromBinary DefinedByNixpkgs),
        packageUnseen (package [gcc, CompilerUnlicensed "cc"] [CompilerLicensed "nvcc" (ExpressionLeaf (LicenseNameOther "unfree") :| []), CompilerUnlicensed "hook"] BuiltFromUnstated DefinedByElsewhere)
      ]
        `shouldBe` [ [UnseenBinary "app", UnseenNoCompiler "app"],
                     [UnseenSourceUnstated "app", UnseenCompiler "app" (CompilerUnlicensed "cc"), UnseenTool "app" (CompilerLicensed "nvcc" (ExpressionLeaf (LicenseNameOther "unfree") :| [])), UnseenTool "app" (CompilerUnlicensed "hook")]
                   ]

    it "takes no terms the policy declares of a license to make a compiler under it GPL-compatible, as they say what it asks of whoever distributes, not what it is compatible with" $
      packageUnseen (package [CompilerLicensed "vcc" (ExpressionLeaf (LicenseNameOther "LicenseRef-Vendor") :| [])] [] BuiltFromSource DefinedByNixpkgs)
        `shouldBe` [UnseenCompiler "app" (CompilerLicensed "vcc" (ExpressionLeaf (LicenseNameOther "LicenseRef-Vendor") :| []))]

  describe "compilationOf" $
    it "takes what an entry states of a part over what licensure tells of it" $
      compilationOf
        [ Compiled "seen" [] Nothing,
          Compiled "unseen" [UnseenNoCompiler "unseen"] Nothing,
          Compiled "said" [UnseenNoCompiler "said"] (Just StatedMet),
          Compiled "said-of-seen" [] (Just StatedMet),
          Compiled "denied" [] (Just StatedUnmet)
        ]
        `shouldBe` Compilation
          { compilationStatedUnmet = ["denied"],
            compilationStatedMet = ["said"],
            compilationUnseen = [UnseenNoCompiler "unseen"]
          }

  describe "changesOf" $
    it "takes the changes of what nixpkgs' own expression makes to be nixpkgs', and the rest to be unseen" $
      [changesOf DefinedByNixpkgs Nothing, changesOf DefinedByElsewhere (Just StatedMet)]
        `shouldBe` [PartChanges ChangesByNixpkgs Nothing, PartChanges ChangesByUnseen (Just StatedMet)]

  describe "decide" $ do
    let mit = OurWorkLicensed (([LicenseNameMIT] :| []) :| [])
    let withOwnSource = recipients {audienceOwnSource = OwnSourceReceived}
    let made :: Compilation -> PartChanges -> Made
        made compilation changes =
          Made
            { madeCompilation = compilation,
              madePart = "part",
              madeChanges = changes
            }
    let unseen = made (Compilation [] [] [UnseenNoCompiler "icc"]) (PartChanges ChangesByUnseen Nothing)
    let seen = made (Compilation [] [] []) (PartChanges ChangesByNixpkgs Nothing)
    let stated :: Stated -> Obligation -> Policy
        stated how obligation = stating [(setting, how) | Just setting <- [settingOf obligation]]
    let compiled = ObligationAttested AttestedEligibleCompilation
    let changed = ObligationAttested AttestedChangesLicensed

    it "meets an obligation whose setting the policy states it is met by, whatever is ours and whatever its audience receives, where anything may be owed to it" $
      forAllValid $ \(obligation, audience) ->
        [unmetBy (stated StatedMet obligation) unseen ourWork audience {audienceOwes = OwesWhatLicensesAsk} obligation | isJust (settingOf obligation), ourWork <- [OurWorkProprietary, mit]]
          `shouldBe` [Nothing | isJust (settingOf obligation), _ <- [OurWorkProprietary, mit]]

    it "refuses an obligation whose setting the policy states it is not met by, whatever else meets it, naming the setting" $
      forAllValid $ \(obligation, audience) ->
        [unmetBy (stated StatedUnmet obligation) seen ourWork audience {audienceOwes = OwesWhatLicensesAsk} obligation | isJust (settingOf obligation), ourWork <- [OurWorkProprietary, mit]]
          `shouldBe` [UnmetStatedOtherwise StatedAtPolicy <$> settingOf obligation | isJust (settingOf obligation), _ <- [OurWorkProprietary, mit]]

    it "takes a typical open project to publish its build scripts, impose no further restrictions, be bound by nothing that conflicts and show no notices as it runs, where the policy leaves that out, and says it is a default that meets each" $
      map (decide emptyPolicy unseen OurWorkProprietary recipients) [ObligationAttested AttestedBuildScripts, ObligationAttested AttestedNoFurtherRestrictions, ObligationAttested AttestedNoConflictingObligations, ObligationOfProgram OfProgramRuntimeNotices]
        `shouldBe` map Right [MetByDefault (SettingClaim ClaimPublishesBuildScripts), MetByDefault (SettingClaim ClaimImposesFurtherRestrictions), MetByDefault (SettingClaim ClaimIsBoundByConflictingObligations), MetByDefault SettingShowsRuntimeNotices]

    it "relies on a default exactly where the policy says the default meets an obligation" $
      forAllValid $ \(policy', obligation) ->
        (case decide policy' seen mit withOwnSource obligation of Right (MetByDefault setting) -> Just setting; _ -> Nothing)
          `shouldBe` defaultFor policy' obligation

    it "asks the policy for what no licenses page can meet and nothing else tells, however free what is ours and whatever its audience receives" $ do
      let asked =
            [ ObligationOfProgram OfProgramNoParserGenerator,
              ObligationAttested AttestedAdvertisingAcknowledgement,
              ObligationAttested AttestedMaterialsAcknowledgement,
              ObligationAttested AttestedInstallationInformation,
              ObligationAttested AttestedDistinctName,
              ObligationAttested AttestedNotSoldAlone,
              ObligationAttested AttestedNoEndorsement
            ]
      map (unmetBy emptyPolicy seen mit withOwnSource) asked
        `shouldBe` map (fmap UnmetUnstated . settingOf) asked

    it "tells what is compiled eligibly and what nixpkgs changed itself, and else asks, naming why" $
      [decide emptyPolicy made' OurWorkProprietary recipients obligation | made' <- [seen, unseen], obligation <- [compiled, changed]]
        `shouldBe` [Right MetByDerivation, Right MetByDerivation, Left (UnmetCompilationUnseen (UnseenNoCompiler "icc" :| [])), Left (UnmetChangesUnseen ChangesByUnseen)]

    it "takes what the entries of parts state over what licensure tells and what the policy states, refusing where any says it is not met" $
      [ decide policy' (made compilation changes) OurWorkProprietary recipients obligation
      | (policy', compilation, changes, obligation) <-
          [ (emptyPolicy, Compilation [] ["a"] [], PartChanges ChangesByNixpkgs Nothing, compiled),
            (stated StatedUnmet compiled, Compilation [] ["a"] [], PartChanges ChangesByNixpkgs Nothing, compiled),
            (stated StatedMet compiled, Compilation ["a"] [] [], PartChanges ChangesByNixpkgs Nothing, compiled),
            (stated StatedMet compiled, Compilation [] [] [UnseenNoCompiler "b"], PartChanges ChangesByNixpkgs Nothing, compiled),
            (stated StatedUnmet changed, Compilation [] [] [], PartChanges ChangesByUnseen (Just StatedMet), changed),
            (stated StatedMet changed, Compilation [] [] [], PartChanges ChangesByNixpkgs (Just StatedUnmet), changed),
            (stated StatedMet changed, Compilation [] [] [], PartChanges ChangesByUnseen Nothing, changed),
            (emptyPolicy, Compilation [] [] [], PartChanges ChangesByExtraPart Nothing, changed),
            (emptyPolicy, Compilation [] [] [], PartChanges ChangesByExtraPart (Just StatedMet), changed),
            (emptyPolicy, Compilation [] [] [], PartChanges ChangesByNixpkgs (Just StatedMet), changed)
          ]
      ]
        `shouldBe` [ Right (MetByStatement (StatedAtParts ("a" :| [])) (SettingClaim ClaimIsCompiledByGplCompatibleSoftware)),
                     Left (UnmetStatedOtherwise StatedAtPolicy (SettingClaim ClaimIsCompiledByGplCompatibleSoftware)),
                     Left (UnmetStatedOtherwise (StatedAtParts ("a" :| [])) (SettingClaim ClaimIsCompiledByGplCompatibleSoftware)),
                     Right (MetByStatement StatedAtPolicy (SettingClaim ClaimIsCompiledByGplCompatibleSoftware)),
                     Right (MetByStatement (StatedAtParts ("part" :| [])) (SettingClaim ClaimOffersChangesUnderPartLicenses)),
                     Left (UnmetStatedOtherwise (StatedAtParts ("part" :| [])) (SettingClaim ClaimOffersChangesUnderPartLicenses)),
                     Right (MetByStatement StatedAtPolicy (SettingClaim ClaimOffersChangesUnderPartLicenses)),
                     Left (UnmetChangesUnseen ChangesByExtraPart),
                     Right (MetByStatement (StatedAtParts ("part" :| [])) (SettingClaim ClaimOffersChangesUnderPartLicenses)),
                     Right MetByDerivation
                   ]

    it "meets what a licenses page shows and what the sources it points at give, whatever is ours and whatever its audience receives, where anything may be owed to it" $
      forAllValid $ \(shown, sourced, audience) ->
        [decide emptyPolicy unseen ourWork audience {audienceOwes = OwesWhatLicensesAsk} obligation | ourWork <- [OurWorkProprietary, mit], obligation <- [ObligationShown shown, ObligationSourced sourced]]
          `shouldBe` replicate 4 (Right MetByLicensesPage)

    it "takes the free licenses of what is ours to permit redistributing its source, modifying it and reverse engineering it, and asks the policy for what is proprietary" $
      [decide emptyPolicy unseen ourWork withOwnSource obligation | obligation <- [ObligationOfProgram OfProgramWholeSourceRedistributable, ObligationOfProgram OfProgramModificationPermitted], ourWork <- [mit, OurWorkProprietary]]
        `shouldBe` [Right MetByOurLicenses, Left (UnmetUnstated (SettingClaim ClaimPermitsRedistributingOurSource)), Right MetByOurLicenses, Left (UnmetUnstated (SettingClaim ClaimPermitsModifyingOurs))]

    it "makes what is compiled in relinkable with our source, or where the policy states that we give our object files" $
      [ decide policy' unseen OurWorkProprietary audience (ObligationOfProgram OfProgramRelinkable)
      | (policy', audience) <- [(emptyPolicy, recipients), (stated StatedMet (ObligationOfProgram OfProgramRelinkable), recipients), (emptyPolicy, withOwnSource)]
      ]
        `shouldBe` [Left UnmetWithoutRelinking, Right (MetByStatement StatedAtPolicy (SettingClaim ClaimGivesObjectFiles)), Right MetByOurSource]

    it "needs our source to offer the source of what a part is in" $
      map (\audience -> decide emptyPolicy unseen OurWorkProprietary audience (ObligationOfProgram OfProgramWholeSource)) [recipients, withOwnSource]
        `shouldBe` [Left UnmetWithoutOwnSource, Right MetByOurSource]

    it "takes what is loaded to be replaceable with a modified version of it without our source, because what nixpkgs builds loads it from a file of its own" $
      decide emptyPolicy unseen OurWorkProprietary recipients (ObligationOfProgram OfProgramReplaceable) `shouldBe` Right MetByReplaceableLibraries

    it "offers what something is combined into under its license only where what is ours may be, and our source comes along" $
      [decide emptyPolicy unseen ourWork audience (ObligationOfProgram (OfProgramCombinedUnder LicenseNameGPL3Only)) | (ourWork, audience) <- [(OurWorkProprietary, withOwnSource), (mit, recipients), (mit, withOwnSource)]]
        `shouldBe` [Left (UnmetOurWorkIncompatible IncompatibilityProprietary), Left UnmetWithoutOwnSource, Right MetByOurSource]

    it "offers what something is combined into under the license it asks for, citing what of ours may not be" $ do
      let gpl2 = OurWorkLicensed (([LicenseNameGPL2Only] :| []) :| [])
      map (unmetBy emptyPolicy unseen gpl2 withOwnSource . ObligationOfProgram . OfProgramCombinedUnder) [LicenseNameGPL2Only, LicenseNameAGPL3Only]
        `shouldBe` [ Nothing,
                     Just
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

    it "meets nothing owed to an audience owed nothing, whatever is stated and told and however free what is ours" $
      let owedNothing =
            recipients
              { audienceOwnSource = OwnSourceReceived,
                audienceOwes = OwesNothing
              }
          everyMet = stating [(setting, StatedMet) | setting <- everySetting]
       in map (unmetBy everyMet seen mit owedNothing) everyObligation
            `shouldBe` map (const (Just UnmetOwesNothing)) everyObligation

  describe "consultedSetting" $
    it "consults the setting of the policy that decides an obligation, and no other" $
      map consultedSetting [Right (MetByStatement StatedAtPolicy SettingShowsRuntimeNotices), Left (UnmetStatedOtherwise StatedAtPolicy (SettingClaim ClaimSellsPartsAlone)), Right (MetByStatement (StatedAtParts ("a" :| [])) SettingShowsRuntimeNotices), Right (MetByDefault SettingShowsRuntimeNotices), Right MetByDerivation, Left (UnmetUnstated SettingShowsRuntimeNotices)]
        `shouldBe` [Just SettingShowsRuntimeNotices, Just (SettingClaim ClaimSellsPartsAlone), Nothing, Nothing, Nothing, Nothing]
