{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Licensure.FulfilSpec (spec) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as SB
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TE
import Data.Time.Calendar (fromGregorian)
import Licensure
import Licensure.Changes
import Licensure.Fulfil
import Licensure.Fulfilments
import Licensure.Gen ()
import Licensure.License (Form (..))
import Licensure.License.Obligation (Attested (..), Obligation (..), OfProgram (..), Shown (..), Sourced (..))
import Licensure.Manifest (StorePath (..), StoreSource (..))
import Licensure.Obligations
import Licensure.SourcePath (ChangedPath)
import Licensure.TestUtils
import Path (File, Path, Rel, fromRelDir, fromRelFile, reldir, relfile, (</>))
import Test.Syd
import Test.Syd.Validity (forAllValid)

spec :: Spec
spec = do
  -- Where a source of the given name can be fetched from, as a test needs one.
  let fetchedFrom :: Text -> SourceOrigin
      fetchedFrom name =
        SourceOriginFetched
          Fetched
            { fetchedUrls = SourceUrl (Text.concat ["https://example.org/", name]) :| [],
              fetchedHash = Nothing,
              fetchedSubpath = Nothing,
              fetchedPostFetch = Nothing
            }
  -- A part that owes the one audience the given obligations, with a source
  -- named for it, fetched from where it is named for.
  let owing :: Text -> Section -> [LicenseName] -> [Obligation] -> OwedPart
      owing name use licenses obligations =
        OwedPart
          { owedPartName = PartName name,
            owedPartKind = PartKindHaskell,
            owedPartActs = [],
            owedPartVersion = "1",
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
            owedPartSources = [StoreSource (StorePath (Text.concat ["/nix/store/h-", name])) (Just (fetchedFrom name)) Nothing],
            owedPartOwedTo = case obligations of
              [] -> Map.empty
              _ : _ -> Map.singleton "recipients" obligations,
            owedPartChanges = [],
            owedPartVendored = [],
            owedPartLaterVersions = [],
            owedPartOverridden = []
          }
  describe "noticeComment" $ do
    let foundDir = [reldir|test_resources/fulfil/notice-comment/found|]
    scenarioDirOfDirs foundDir $ \scenario ->
      it (unwords ["finds the notice in", fromRelDir scenario]) $
        goldenTextFile (fromRelFile (foundDir </> scenario </> [relfile|notice.txt|])) $ do
          source <- TE.decodeUtf8Lenient <$> SB.readFile (fromRelFile (foundDir </> scenario </> [relfile|source.c|]))
          case noticeComment source of
            Just notice -> pure notice
            Nothing -> expectationFailure "Expected a notice, but found none."

    let noneDir = [reldir|test_resources/fulfil/notice-comment/none|]
    scenarioDir noneDir $ \rf ->
      it (unwords ["finds no notice in", fromRelFile rf]) $ do
        source <- TE.decodeUtf8Lenient <$> SB.readFile (fromRelFile (noneDir </> rf))
        noticeComment source `shouldBe` Nothing

  describe "isLicenseFile" $ do
    it "knows every name of a license file, whatever its case" $
      map isLicenseFile ["LICENSE", "LICENCE.md", "COPYING.LIB", "copyright", "NOTICE", "License", "MIT-LICENSE", "UNLICENSE", "LICENSE-APACHE", "COPYRIGHT.txt"]
        `shouldBe` [True, True, True, True, True, True, True, True, True, True]

    it "leaves out sources and build files named like one" $
      map isLicenseFile ["README", "license.c", "LICENSE.h", "Copyright.pl", "Copyright.pm", "copying.sh", "LICENSE.in", "COPYING.am", "licenses.nix", "license-check.py", "check-license.js", "license.ts", "license.rs", "license.go", "License.hs", "license.rb", "License.java", "licensure.cabal"]
        `shouldBe` replicate 18 False

  describe "licenseText" $ do
    it "finds no text in a source without a license file" $
      licenseText "a" LicenseFilesChoiceIfSeveral Nothing [] [("README", "read me")] `shouldBe` Right Nothing

    it "takes the one license file" $
      licenseText "a" LicenseFilesChoiceIfSeveral Nothing [] [("README", "read me"), ("LICENSE", "the license")]
        `shouldBe` Right (Just "the license")

    it "asks for a choice between several different license files" $
      licenseText "a" LicenseFilesChoiceIfSeveral Nothing [] [("LICENSE", "one"), ("COPYING", "two")]
        `shouldBe` Left [FulfilProblemAmbiguous "a" ["LICENSE", "COPYING"]]

    it "asks for a choice of even one license file where it must" $
      licenseText "a" LicenseFilesChoiceAlways Nothing [] [("LICENSE", "one")]
        `shouldBe` Left [FulfilProblemChoiceNeeded "a" ["LICENSE"]]

    it "needs no choice where it must but there is no license file" $
      licenseText "a" LicenseFilesChoiceAlways Nothing [] [("README", "read me")]
        `shouldBe` Right Nothing

    it "takes the first of license files that differ only in their copyright years and whitespace" $
      licenseText "a" LicenseFilesChoiceIfSeveral Nothing [] [("LICENSE", "Copyright 2020 A\nthe license"), ("COPYING", "Copyright  2021 A the license")]
        `shouldBe` Right (Just "Copyright 2020 A\nthe license")

    it "takes the chosen license files, a blank line apart, whether or not each ends in a newline" $ do
      licenseText "a" LicenseFilesChoiceIfSeveral (Just ["COPYING", "LICENSE"]) [] [("LICENSE", "one"), ("COPYING", "two")]
        `shouldBe` Right (Just "two\n\none")
      licenseText "a" LicenseFilesChoiceIfSeveral (Just ["COPYING", "LICENSE"]) [] [("LICENSE", "one\n"), ("COPYING", "two\n")]
        `shouldBe` Right (Just "two\n\none\n")

    it "takes every one of more than two chosen license files, a blank line apart" $
      licenseText "a" LicenseFilesChoiceIfSeveral (Just ["COPYING", "LICENSE", "NOTICE"]) [] [("LICENSE", "one\n"), ("COPYING", "two"), ("NOTICE", "three")]
        `shouldBe` Right (Just "two\n\none\n\nthree")

    it "takes the one license file that is not excluded, and a choice of it where it must" $ do
      licenseText "a" LicenseFilesChoiceIfSeveral Nothing ["COPYING"] [("LICENSE", "one"), ("COPYING", "two")]
        `shouldBe` Right (Just "one")
      licenseText "a" LicenseFilesChoiceAlways (Just ["LICENSE"]) [] [("LICENSE", "one")]
        `shouldBe` Right (Just "one")

    it "takes a choice beside an exclusion, though one file is left" $
      licenseText "a" LicenseFilesChoiceIfSeveral (Just ["LICENSE"]) ["COPYING"] [("LICENSE", "one"), ("COPYING", "two")]
        `shouldBe` Right (Just "one")

    it "takes no file below the root for a license file unless it is chosen, and then needs the choice beside the one license file at the root" $ do
      licenseText "a" LicenseFilesChoiceIfSeveral Nothing [] [("README", "read me"), ("doc/COPYING", "the license")]
        `shouldBe` Right Nothing
      licenseText "a" LicenseFilesChoiceIfSeveral (Just ["doc/COPYING", "doc/COPYING.LGPL"]) [] [("README", "read me"), ("doc/COPYING", "one"), ("doc/COPYING.LGPL", "two")]
        `shouldBe` Right (Just "one\n\ntwo")
      licenseText "a" LicenseFilesChoiceIfSeveral (Just ["LICENSE", "doc/LICENSE"]) [] [("LICENSE", "one"), ("doc/LICENSE", "two")]
        `shouldBe` Right (Just "one\n\ntwo")
      licenseText "a" LicenseFilesChoiceIfSeveral (Just ["doc/COPYING"]) [] [("README", "read me")]
        `shouldBe` Left [FulfilProblemChoiceMissing "a" "doc/COPYING" []]

    it "says when a license file is neither chosen nor excluded, unless it is the same as a chosen one" $
      licenseText "a" LicenseFilesChoiceIfSeveral (Just ["LICENSE"]) [] [("LICENSE", "one"), ("COPYING", "two"), ("NOTICE", "three"), ("LICENCE", "one")]
        `shouldBe` Left [FulfilProblemUnchosen "a" "COPYING", FulfilProblemUnchosen "a" "NOTICE"]

    it "takes a chosen file that is not named like a license file, where none is" $
      licenseText "a" LicenseFilesChoiceIfSeveral (Just ["README"]) [] [("README", "Copyright A, under the MIT license"), ("Makefile", "all:")]
        `shouldBe` Right (Just "Copyright A, under the MIT license")

    it "says when a choice is no longer needed" $
      licenseText "a" LicenseFilesChoiceIfSeveral (Just ["LICENSE"]) [] [("LICENSE", "one"), ("COPYING", "one")]
        `shouldBe` Left [FulfilProblemChoiceUnneeded "a"]

    it "says a license file is neither chosen nor excluded, and then that a chosen one is missing" $
      licenseText "a" LicenseFilesChoiceIfSeveral (Just ["NOTICE"]) ["COPYING"] [("LICENSE", "one"), ("COPYING", "two"), ("README", "three")]
        `shouldBe` Left [FulfilProblemUnchosen "a" "LICENSE", FulfilProblemChoiceMissing "a" "NOTICE" ["LICENSE"]]

    it "says a misspelt chosen file is missing, rather than that the choice can go, where the one license file is not chosen" $
      licenseText "a" LicenseFilesChoiceIfSeveral (Just ["LICENCE"]) [] [("LICENSE", "one")]
        `shouldBe` Left [FulfilProblemUnchosen "a" "LICENSE", FulfilProblemChoiceMissing "a" "LICENCE" ["LICENSE"]]

    it "says when a chosen file is not there, though every license file is chosen" $
      licenseText "a" LicenseFilesChoiceIfSeveral (Just ["LICENSE", "COPYING", "NOTICE"]) [] [("LICENSE", "one"), ("COPYING", "two")]
        `shouldBe` Left [FulfilProblemChoiceMissing "a" "NOTICE" ["LICENSE", "COPYING"]]

    it "takes no notice from a choice of no license files" $
      licenseText "a" LicenseFilesChoiceAlways (Just []) ["LICENSE"] [("LICENSE", "one")]
        `shouldBe` Right Nothing

    it "refuses a license file that is not UTF-8" $
      licenseText "a" LicenseFilesChoiceIfSeveral Nothing [] [("LICENSE", "\xff\xfe")]
        `shouldBe` Left [FulfilProblemNotUtf8 "a" "LICENSE"]

  describe "choiceUnneeded" $
    it "takes a choice to be unneeded only where one file can be assumed, the root holds one license file, the choice is of it and nothing at the root is excluded" $
      [ choiceUnneeded LicenseFilesChoiceIfSeveral ["LICENSE"] [] [("LICENSE", "one"), ("COPYING", "one"), ("doc/COPYING", "two")],
        choiceUnneeded LicenseFilesChoiceAlways ["LICENSE"] [] [("LICENSE", "one")],
        choiceUnneeded LicenseFilesChoiceIfSeveral ["LICENSE"] [] [("LICENSE", "one"), ("COPYING", "two")],
        choiceUnneeded LicenseFilesChoiceIfSeveral ["LICENCE"] [] [("LICENSE", "one")],
        choiceUnneeded LicenseFilesChoiceIfSeveral ["doc/COPYING"] [] [("LICENSE", "one"), ("doc/COPYING", "one")],
        choiceUnneeded LicenseFilesChoiceIfSeveral ["LICENSE"] ["COPYING"] [("LICENSE", "one"), ("COPYING", "two")],
        choiceUnneeded LicenseFilesChoiceIfSeveral ["LICENSE"] ["doc/COPYING"] [("LICENSE", "one"), ("doc/COPYING", "two")],
        choiceUnneeded LicenseFilesChoiceIfSeveral ["LICENSE"] [] [("LICENSE", "one"), ("README", "two")],
        choiceUnneeded LicenseFilesChoiceIfSeveral ["README"] [] [("LICENSE", "one"), ("README", "one")]
      ]
        `shouldBe` [True, False, False, False, False, False, True, True, False]

  describe "fulfil" $ do
    let noInputs =
          FulfilInputs
            { fulfilInputsSources = Map.empty,
              fulfilInputsSpdxTexts = Map.empty,
              fulfilInputsTexts = Map.empty,
              fulfilInputsChanges = Map.empty,
              fulfilInputsOrigins = Map.empty
            }
    let source :: [(Text, ByteString)] -> [(Path Rel File, ByteString)] -> SourceFiles
        source rootFiles namedFiles =
          SourceFiles
            { sourceFilesAtRoot = Map.fromList rootFiles,
              sourceFilesNamed = Map.fromList namedFiles
            }
    let assumed = emptyFulfilment {fulfilmentSources = Just (SourcesFulfilment Nothing Map.empty "Its src is all of it.")}
    let noLicenses = Licenses [] [] [] [] []

    it "takes the license files named for the licenses a part is used under, where its licenses left a choice, without those named for other choices" $
      let mitOrApache = ExpressionOr (ExpressionLeaf LicenseNameMIT) (ExpressionLeaf LicenseNameApache2 :| [])
          chosen :: Text -> OwedPart
          chosen name = (owing name SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice]) {owedPartChosenFrom = Just mitOrApache}
       in fulfil
            (Obligations [chosen "named", chosen "beside", chosen "unnamed"])
            emptyFulfilments
            noInputs
              { fulfilInputsSources =
                  Map.fromList
                    [ (StorePath "/src/named", source [("LICENSE-APACHE", "apache"), ("LICENSE-MIT", "mit"), ("LICENSE-UNICODE", "unicode"), ("README", "read me")] []),
                      (StorePath "/src/beside", source [("COPYRIGHT", "who"), ("LICENSE-APACHE", "apache"), ("LICENSE-MIT", "mit")] []),
                      (StorePath "/src/unnamed", source [("COPYING", "two"), ("LICENSE", "one")] [])
                    ]
              }
            `shouldBe` Left
              [ FulfilProblemAmbiguous "named" ["LICENSE-MIT", "LICENSE-UNICODE"],
                FulfilProblemAmbiguous "beside" ["COPYRIGHT", "LICENSE-MIT"],
                FulfilProblemAmbiguous "unnamed" ["COPYING", "LICENSE"]
              ]

    it "lists a part whose licenses left a choice with the license files named for its choice, but for those excluded, or the one license file left" $
      let mitOrApache = ExpressionOr (ExpressionLeaf LicenseNameMIT) (ExpressionLeaf LicenseNameApache2 :| [])
          chosen :: Text -> OwedPart
          chosen name = (owing name SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice]) {owedPartChosenFrom = Just mitOrApache}
       in fulfil
            (Obligations [chosen "named", chosen "generic", chosen "chosen", chosen "alone", chosen "excluding", chosen "twice"])
            emptyFulfilments
              { fulfilmentsParts =
                  Map.fromList
                    [ ("chosen", emptyFulfilment {fulfilmentLicenseFiles = Just ["COPYRIGHT", "LICENSE-MIT"]}),
                      ("excluding", emptyFulfilment {fulfilmentExcludedLicenseFiles = ["COPYING"]}),
                      ("alone", emptyFulfilment {fulfilmentReason = Just "It is ours to say something of."})
                    ]
              }
            noInputs
              { fulfilInputsSources =
                  Map.fromList
                    [ (StorePath "/src/named", source [("LICENSE-APACHE", "apache"), ("LICENSE-MIT", "mit"), ("README", "read me")] []),
                      (StorePath "/src/generic", source [("LICENSE", "mit"), ("LICENSE-APACHE", "apache")] []),
                      (StorePath "/src/chosen", source [("COPYRIGHT", "who"), ("LICENSE-APACHE", "apache"), ("LICENSE-MIT", "mit")] []),
                      (StorePath "/src/alone", source [("LICENSE-MIT", "mit")] []),
                      (StorePath "/src/excluding", source [("COPYING", "its programs'"), ("LICENSE-APACHE", "apache"), ("LICENSE-MIT", "mit")] []),
                      (StorePath "/src/twice", source [("LICENSE-APACHE", "apache"), ("LICENSE-MIT", "mit"), ("MIT-LICENSE", "mit too")] [])
                    ]
              }
            `shouldBe` Right
              noLicenses
                { licensesStatic =
                    [ Part "alone" PartKindHaskell [LicenseNameMIT] (Just "mit") [] [] Nothing,
                      Part "chosen" PartKindHaskell [LicenseNameMIT] (Just "who\n\nmit") [] [] Nothing,
                      Part "excluding" PartKindHaskell [LicenseNameMIT] (Just "mit") [] [] Nothing,
                      Part "generic" PartKindHaskell [LicenseNameMIT] (Just "mit") [] [] Nothing,
                      Part "named" PartKindHaskell [LicenseNameMIT] (Just "mit") [] [] Nothing,
                      Part "twice" PartKindHaskell [LicenseNameMIT] (Just "mit\n\nmit too") [] [] Nothing
                    ]
                }

    it "lists a part with the license files its entry names below the root of its source, and takes no other file below it for one of its own" $
      fulfil
        (Obligations [owing "below" SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice], owing "vendoring" SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice]])
        emptyFulfilments {fulfilmentsParts = Map.singleton "below" emptyFulfilment {fulfilmentLicenseFiles = Just ["doc/COPYING", "doc/COPYING.LGPL"]}}
        noInputs
          { fulfilInputsSources =
              Map.fromList
                [ (StorePath "/src/below", source [("README", "read me")] [([relfile|doc/COPYING|], "gpl"), ([relfile|doc/COPYING.LGPL|], "lgpl")]),
                  (StorePath "/src/vendoring", source [("LICENSE", "mit")] [([relfile|third_party/LICENSE|], "theirs")])
                ]
          }
        `shouldBe` Right
          noLicenses
            { licensesStatic =
                [ Part "below" PartKindHaskell [LicenseNameMIT] (Just "gpl\n\nlgpl") [] [] Nothing,
                  Part "vendoring" PartKindHaskell [LicenseNameMIT] (Just "mit") [] [] Nothing
                ]
            }

    it "takes a file at the root that the entry of the code of others a part holds names for one license file, not two" $
      fulfil
        (Obligations [owing "a" SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice]])
        emptyFulfilments
        noInputs {fulfilInputsSources = Map.singleton (StorePath "/src/a") (source [("COPYING", "two"), ("LICENSE", "one")] [([relfile|COPYING|], "two")])}
        `shouldBe` Left [FulfilProblemAmbiguous "a" ["COPYING", "LICENSE"]]

    it "takes every license file named for a license a part is used under, where its licenses left a choice" $
      fulfil
        ( Obligations
            [ (owing "a" SectionStatic [LicenseNameMIT, LicenseNameUnicodeDFS2016] [ObligationShown ShownNotice])
                { owedPartChosenFrom =
                    Just
                      ( ExpressionAnd
                          (ExpressionOr (ExpressionLeaf LicenseNameMIT) (ExpressionLeaf LicenseNameApache2 :| []))
                          (ExpressionLeaf LicenseNameUnicodeDFS2016 :| [])
                      )
                }
            ]
        )
        emptyFulfilments
        noInputs {fulfilInputsSources = Map.fromList [(StorePath "/src/a", source [("LICENSE-APACHE", "apache"), ("LICENSE-MIT", "mit"), ("LICENSE-UNICODE", "unicode"), ("README", "read me")] [])]}
        `shouldBe` Right noLicenses {licensesStatic = [Part "a" PartKindHaskell [LicenseNameMIT, LicenseNameUnicodeDFS2016] (Just "mit\n\nunicode") [] [] Nothing]}

    it "asks which license files make the notice of a part whose licenses left a choice, where a license it is used under has no license file named for it" $
      fulfil
        ( Obligations
            [ (owing "a" SectionStatic [LicenseNameMIT, LicenseNameUnicodeDFS2016] [ObligationShown ShownNotice])
                { owedPartChosenFrom =
                    Just
                      ( ExpressionAnd
                          (ExpressionOr (ExpressionLeaf LicenseNameMIT) (ExpressionLeaf LicenseNameApache2 :| []))
                          (ExpressionLeaf LicenseNameUnicodeDFS2016 :| [])
                      )
                }
            ]
        )
        emptyFulfilments
        noInputs {fulfilInputsSources = Map.fromList [(StorePath "/src/a", source [("LICENSE-APACHE", "apache"), ("LICENSE-MIT", "mit")] [])]}
        `shouldBe` Left [FulfilProblemChoiceNeeded "a" ["LICENSE-MIT"]]

    it "asks which license files make the notice of a part under several licenses that left no choice, though each is named for one" $
      fulfil
        (Obligations [owing "a" SectionStatic [LicenseNameMIT, LicenseNameISC] [ObligationShown ShownNotice]])
        emptyFulfilments
        noInputs {fulfilInputsSources = Map.fromList [(StorePath "/src/a", source [("LICENSE-ISC", "isc"), ("LICENSE-MIT", "mit")] [])]}
        `shouldBe` Left [FulfilProblemChoiceNeeded "a" ["LICENSE-ISC", "LICENSE-MIT"]]

    it "lists nothing for nothing owed" $
      fulfil (Obligations []) emptyFulfilments noInputs `shouldBe` Right noLicenses

    it "takes what the own entry of the act that lists a part says of how what it owes is met, over what its entry in parts says" $
      fulfil
        ( Obligations
            [ (owing "a" SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice]) {owedPartActs = ["release"]},
              (owing "a" SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice])
                { owedPartVersion = "2",
                  owedPartActs = ["machines"]
                }
            ]
        )
        emptyFulfilments
          { fulfilmentsParts = Map.singleton "a" emptyFulfilment {fulfilmentText = Just (StorePath "/nix/store/h-a-LICENSE")},
            fulfilmentsActs = Map.singleton "release" (Map.singleton "a" emptyFulfilment {fulfilmentText = Just (StorePath "/nix/store/h-a-release-LICENSE")})
          }
        noInputs {fulfilInputsTexts = Map.fromList [(StorePath "/nix/store/h-a-LICENSE", "a"), (StorePath "/nix/store/h-a-release-LICENSE", "b")]}
        `shouldBe` Right noLicenses {licensesStatic = [Part "a" PartKindHaskell [LicenseNameMIT] (Just "b") [] [] Nothing, Part "a" PartKindHaskell [LicenseNameMIT] (Just "a") [] [] Nothing]}

    it "says the entry in parts of a part can go where the own entry of every act that lists the part says all it says instead" $
      fulfil
        (Obligations [(owing "a" SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice]) {owedPartActs = ["release"]}])
        emptyFulfilments
          { fulfilmentsParts = Map.singleton "a" emptyFulfilment {fulfilmentText = Just (StorePath "/nix/store/h-a-LICENSE")},
            fulfilmentsActs = Map.singleton "release" (Map.singleton "a" emptyFulfilment {fulfilmentText = Just (StorePath "/nix/store/h-a-release-LICENSE")})
          }
        noInputs {fulfilInputsTexts = Map.fromList [(StorePath "/nix/store/h-a-LICENSE", "a"), (StorePath "/nix/store/h-a-release-LICENSE", "b")]}
        `shouldBe` Left [FulfilProblemOverriddenInActs "a"]

    it "keeps the entry in parts of a part where the own entry of an act that lists the part says only some of what it says instead" $
      fulfil
        (Obligations [(owing "a" SectionStatic [LicenseNameGPL3Only] [ObligationShown ShownNotice, ObligationSourced SourcedSource]) {owedPartActs = ["release"]}])
        emptyFulfilments
          { fulfilmentsParts =
              Map.singleton
                "a"
                emptyFulfilment
                  { fulfilmentText = Just (StorePath "/nix/store/h-a-LICENSE"),
                    fulfilmentSources = Just (SourcesFulfilment (Just [StoreSource (StorePath "/nix/store/h-a-full") (Just (fetchedFrom "a-full")) Nothing]) Map.empty "Its src leaves out its tests.")
                  },
            fulfilmentsActs = Map.singleton "release" (Map.singleton "a" emptyFulfilment {fulfilmentText = Just (StorePath "/nix/store/h-a-release-LICENSE")})
          }
        noInputs {fulfilInputsTexts = Map.fromList [(StorePath "/nix/store/h-a-LICENSE", "a"), (StorePath "/nix/store/h-a-release-LICENSE", "b")]}
        `shouldBe` Right noLicenses {licensesStatic = [Part "a" PartKindHaskell [LicenseNameGPL3Only] (Just "b") [] [Source "a-full" (fetchedFrom "a-full")] Nothing]}

    it "says nothing of an entry in parts of a part that says nothing of how what it owes is met, where the own entry of every act that lists the part says that" $
      fulfil
        (Obligations [(owing "a" SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice]) {owedPartActs = ["release"]}])
        emptyFulfilments
          { fulfilmentsParts = Map.singleton "a" emptyFulfilment {fulfilmentReason = Just "It is ours to say something of."},
            fulfilmentsActs = Map.singleton "release" (Map.singleton "a" emptyFulfilment {fulfilmentText = Just (StorePath "/nix/store/h-a-release-LICENSE")})
          }
        noInputs {fulfilInputsTexts = Map.singleton (StorePath "/nix/store/h-a-release-LICENSE") "b"}
        `shouldBe` Right noLicenses {licensesStatic = [Part "a" PartKindHaskell [LicenseNameMIT] (Just "b") [] [] Nothing]}

    it "names the act whose own entry gives the sources of a part that does not owe them" $
      fulfil
        (Obligations [(owing "x" SectionShipped [LicenseNameMIT] [ObligationShown ShownNotice]) {owedPartActs = ["a"]}])
        emptyFulfilments {fulfilmentsActs = Map.singleton "a" (Map.singleton "x" emptyFulfilment {fulfilmentSources = Just (SourcesFulfilment (Just [StoreSource (StorePath "/nix/store/h-x") Nothing Nothing]) Map.empty "Its src is all of it.")})}
        noInputs {fulfilInputsSources = Map.singleton (StorePath "/src/x") (source [("LICENSE", "x")] [])}
        `shouldBe` Left [FulfilProblemInActParts "a" (FulfilProblemSourcesUnneeded "x")]

    it "names the act whose own entry chooses the license files of a part where none need be chosen, but not where the entry in parts does that for another act" $
      fulfil
        (Obligations [(owing "x" SectionShipped [LicenseNameMIT] [ObligationShown ShownNotice]) {owedPartActs = ["a", "b"]}])
        emptyFulfilments
          { fulfilmentsParts = Map.singleton "x" emptyFulfilment {fulfilmentLicenseFiles = Just ["LICENSE"]},
            fulfilmentsActs = Map.singleton "a" (Map.singleton "x" emptyFulfilment {fulfilmentLicenseFiles = Just ["LICENSE"]})
          }
        noInputs {fulfilInputsSources = Map.singleton (StorePath "/src/x") (source [("LICENSE", "x")] [])}
        `shouldBe` Left [FulfilProblemInActParts "a" (FulfilProblemChoiceUnneeded "x"), FulfilProblemChoiceUnneeded "x"]

    it "says the entry in parts of a part can go where the own entry of every act that lists the part says all it says instead, though the entry in parts of another part is in effect" $
      fulfil
        ( Obligations
            [ (owing "a" SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice]) {owedPartActs = ["release"]},
              (owing "b" SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice]) {owedPartActs = ["release"]}
            ]
        )
        emptyFulfilments
          { fulfilmentsParts =
              Map.fromList
                [ ("a", emptyFulfilment {fulfilmentText = Just (StorePath "/nix/store/h-a-LICENSE")}),
                  ("b", emptyFulfilment {fulfilmentText = Just (StorePath "/nix/store/h-b-LICENSE")})
                ],
            fulfilmentsActs = Map.singleton "release" (Map.singleton "a" emptyFulfilment {fulfilmentText = Just (StorePath "/nix/store/h-a-release-LICENSE")})
          }
        noInputs {fulfilInputsTexts = Map.fromList [(StorePath "/nix/store/h-a-LICENSE", "a"), (StorePath "/nix/store/h-a-release-LICENSE", "b"), (StorePath "/nix/store/h-b-LICENSE", "c")]}
        `shouldBe` Left [FulfilProblemOverriddenInActs "a"]

    it "names the act whose own entry excludes a license file its source does not hold, but not where the entry in parts does" $
      fulfil
        ( Obligations
            [ (owing "x" SectionShipped [LicenseNameMIT] [ObligationShown ShownNotice]) {owedPartActs = ["a"]},
              (owing "y" SectionShipped [LicenseNameMIT] [ObligationShown ShownNotice]) {owedPartActs = ["a"]}
            ]
        )
        emptyFulfilments
          { fulfilmentsParts = Map.singleton "y" emptyFulfilment {fulfilmentExcludedLicenseFiles = ["COPYING"]},
            fulfilmentsActs = Map.singleton "a" (Map.singleton "x" emptyFulfilment {fulfilmentExcludedLicenseFiles = ["COPYING"]})
          }
        noInputs {fulfilInputsSources = Map.fromList [(StorePath "/src/x", source [("LICENSE", "x")] []), (StorePath "/src/y", source [("LICENSE", "y")] [])]}
        `shouldBe` Left [FulfilProblemInActParts "a" (FulfilProblemExcludedMissing "x" "COPYING"), FulfilProblemExcludedMissing "y" "COPYING"]

    it "refuses a part whose acts say differently in their own entries how what it owes is met, which one entry of a licenses page could not show" $
      fulfil
        (Obligations [(owing "a" SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice]) {owedPartActs = ["machines", "release"]}])
        emptyFulfilments
          { fulfilmentsParts = Map.singleton "a" emptyFulfilment {fulfilmentText = Just (StorePath "/nix/store/h-a-LICENSE")},
            fulfilmentsActs = Map.singleton "release" (Map.singleton "a" emptyFulfilment {fulfilmentText = Just (StorePath "/nix/store/h-a-release-LICENSE")})
          }
        noInputs {fulfilInputsTexts = Map.fromList [(StorePath "/nix/store/h-a-LICENSE", "a"), (StorePath "/nix/store/h-a-release-LICENSE", "b")]}
        `shouldBe` Left [FulfilProblemActsDiffer "a" ["machines", "release"]]

    it "takes what the own entries of the acts that list a part say alike of how what it owes is met" $
      fulfil
        (Obligations [(owing "a" SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice]) {owedPartActs = ["machines", "release"]}])
        emptyFulfilments {fulfilmentsActs = Map.fromList [(act, Map.singleton "a" emptyFulfilment {fulfilmentText = Just (StorePath "/nix/store/h-a-LICENSE")}) | act <- ["machines", "release"]]}
        noInputs {fulfilInputsTexts = Map.singleton (StorePath "/nix/store/h-a-LICENSE") "a"}
        `shouldBe` Right noLicenses {licensesStatic = [Part "a" PartKindHaskell [LicenseNameMIT] (Just "a") [] [] Nothing]}

    it "says an act's own entry of a part that the act does not list can go, naming the act, though another act lists the part" $
      fulfil
        (Obligations [(owing "a" SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice]) {owedPartActs = ["machines"]}])
        emptyFulfilments {fulfilmentsActs = Map.singleton "release" (Map.singleton "a" emptyFulfilment {fulfilmentLicenseFiles = Just ["LICENSE"]})}
        noInputs {fulfilInputsSources = Map.singleton (StorePath "/src/a") (source [("LICENSE", "a")] [])}
        `shouldBe` Left [FulfilProblemInActParts "release" (FulfilProblemStale "a")]

    it "takes a part to owe its source where only the code of others it holds asks for it, because that comes along with it" $
      fulfil
        (Obligations [(owing "a" SectionStatic [LicenseNameCC0] []) {owedPartVendored = [OwedVendored "g" [LicenseNameGPL3Only] [] (Map.singleton "recipients" [ObligationSourced SourcedSource])]}])
        emptyFulfilments
        noInputs
        `shouldBe` Right noLicenses {licensesStatic = [Part "a" PartKindHaskell [LicenseNameCC0] Nothing [VendoredPart "g" [LicenseNameGPL3Only] Nothing] [Source "a" (fetchedFrom "a")] Nothing]}

    it "ships what nixpkgs builds a part that owes its source from as its source, without an entry saying that is all of it" $
      fulfil
        (Obligations [owing "a" SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice, ObligationSourced (SourcedInWhole LicenseNameGPL3Only)]])
        emptyFulfilments
        noInputs {fulfilInputsSources = Map.singleton (StorePath "/src/a") (source [("LICENSE", "a license")] [])}
        `shouldBe` Right noLicenses {licensesStatic = [Part "a" PartKindHaskell [LicenseNameMIT] (Just "a license") [] [Source "a" (fetchedFrom "a")] Nothing]}

    it "lists every part that owes something, in the section of its use, by name, once where its versions differ in nothing a licenses page shows, and leaves out the rest" $
      fulfil
        ( Obligations
            [ owing "a" SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice],
              owing "free" SectionStatic [LicenseNameCC0] [],
              (owing "free-vendoring" SectionStatic [LicenseNameCC0] []) {owedPartVendored = [OwedVendored "v" [LicenseNameCC0] [] Map.empty]},
              owing "source-only" SectionShipped [LicenseNameCC0] [ObligationSourced SourcedSource],
              owing "l" SectionDynamic [LicenseNameLGPL21Only] [ObligationShown ShownNotice, ObligationSourced SourcedSource],
              (owing "s" SectionShipped [LicenseNameGPL3Only] [ObligationShown ShownNotice, ObligationSourced SourcedSource]) {owedPartVersion = "2"},
              owing "s" SectionShipped [LicenseNameGPL3Only] [ObligationShown ShownNotice, ObligationSourced SourcedSource],
              (owing "e" SectionEmbedded [LicenseNameMIT] [ObligationShown ShownNotice])
                { owedPartSource = Nothing,
                  owedPartSources = []
                },
              (owing "w" SectionServed [LicenseNameMIT] [ObligationShown ShownNotice])
                { owedPartSource = Nothing,
                  owedPartSources = []
                }
            ]
        )
        emptyFulfilments {fulfilmentsParts = Map.fromList [("e", emptyFulfilment {fulfilmentText = Just (StorePath "/nix/store/h-e-LICENSE")}), ("w", emptyFulfilment {fulfilmentText = Just (StorePath "/nix/store/h-w-LICENSE")})]}
        noInputs
          { fulfilInputsSources =
              Map.fromList
                [ (StorePath "/src/a", source [("LICENSE", "a license")] []),
                  (StorePath "/src/l", source [("COPYING", "l license")] []),
                  (StorePath "/src/s", source [("COPYING", "s license")] [])
                ],
            fulfilInputsTexts = Map.fromList [(StorePath "/nix/store/h-e-LICENSE", "e license"), (StorePath "/nix/store/h-w-LICENSE", "w license")]
          }
        `shouldBe` Right
          Licenses
            { licensesStatic = [Part "a" PartKindHaskell [LicenseNameMIT] (Just "a license") [] [] Nothing],
              licensesDynamic = [Part "l" PartKindHaskell [LicenseNameLGPL21Only] (Just "l license") [] [Source "l" (fetchedFrom "l")] Nothing],
              licensesShipped =
                [ Part "s" PartKindHaskell [LicenseNameGPL3Only] (Just "s license") [] [Source "s" (fetchedFrom "s")] Nothing,
                  Part "source-only" PartKindHaskell [LicenseNameCC0] Nothing [] [Source "source-only" (fetchedFrom "source-only")] Nothing
                ],
              licensesEmbedded = [Part "e" PartKindHaskell [LicenseNameMIT] (Just "e license") [] [] Nothing],
              licensesServed = [Part "w" PartKindHaskell [LicenseNameMIT] (Just "w license") [] [] Nothing]
            }

    it "lists parts of one name by their kinds, and then by their versions" $
      fulfil
        ( Obligations
            [ (owing "z" SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice]) {owedPartVersion = "2"},
              (owing "z" SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice]) {owedPartKind = PartKindOther}
            ]
        )
        emptyFulfilments
        noInputs {fulfilInputsSources = Map.singleton (StorePath "/src/z") (source [("LICENSE", "z license")] [])}
        `shouldBe` Right
          noLicenses
            { licensesStatic =
                [ Part "z" PartKindHaskell [LicenseNameMIT] (Just "z license") [] [] Nothing,
                  Part "z" PartKindOther [LicenseNameMIT] (Just "z license") [] [] Nothing
                ]
            }

    it "asks which license files make the notice of a part under several licenses, or licenses that were overridden" $
      fulfil
        ( Obligations
            [ owing "several" SectionStatic [LicenseNameMIT, LicenseNameISC] [ObligationShown ShownNotice],
              (owing "overridden" SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice]) {owedPartOverridden = [Overridden OverriddenWhatLicenses (Just "It is MIT.")]},
              owing "chosen" SectionStatic [LicenseNameMIT, LicenseNameISC] [ObligationShown ShownNotice],
              (owing "use-overridden" SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice]) {owedPartOverridden = [Overridden OverriddenWhatUse (Just "It is compiled in.")]}
            ]
        )
        emptyFulfilments {fulfilmentsParts = Map.fromList [("chosen", emptyFulfilment {fulfilmentLicenseFiles = Just ["LICENSE"]})]}
        noInputs
          { fulfilInputsSources =
              Map.fromList
                [ (StorePath "/src/several", source [("LICENSE", "one")] []),
                  (StorePath "/src/overridden", source [("LICENSE", "one")] []),
                  (StorePath "/src/chosen", source [("LICENSE", "one")] []),
                  (StorePath "/src/use-overridden", source [("LICENSE", "one")] [])
                ]
          }
        `shouldBe` Left
          [ FulfilProblemChoiceNeeded "several" ["LICENSE"],
            FulfilProblemChoiceNeeded "overridden" ["LICENSE"]
          ]

    it "lists the code a part vendors, with its notices, or with the part's" $
      fulfil
        (Obligations [(owing "a" SectionStatic [LicenseNameCC0] []) {owedPartVendored = [OwedVendored "v" [LicenseNameMIT] [] (Map.singleton "recipients" [ObligationShown ShownNotice]), OwedVendored "w" [LicenseNameMIT] [] (Map.singleton "recipients" [ObligationShown ShownNotice]), OwedVendored "x" [LicenseNameCC0] [] Map.empty]}])
        emptyFulfilments
          { fulfilmentsParts =
              Map.fromList
                [ ( "a",
                    emptyFulfilment
                      { fulfilmentVendored =
                          Map.fromList
                            [ ("v", VendoredFulfilment [[relfile|v/LICENSE|]] [[relfile|v/v.c|]] [LicenseNameMIT, LicenseNameISC] [] VendoredNoticeSeparate),
                              ("w", emptyVendoredFulfilment {vendoredFulfilmentInPartLicenseFiles = VendoredNoticeInPartLicenseFiles})
                            ]
                      }
                  )
                ]
          }
        noInputs
          { fulfilInputsSources = Map.fromList [(StorePath "/src/a", source [("LICENSE", "a and w license")] [([relfile|v/LICENSE|], "license"), ([relfile|v/v.c|], "/* Copyright v */")])],
            fulfilInputsSpdxTexts = Map.fromList [(LicenseNameMIT, "MIT text"), (LicenseNameISC, "ISC text")]
          }
        `shouldBe` Right
          noLicenses
            { licensesStatic =
                [ Part
                    "a"
                    PartKindHaskell
                    [LicenseNameCC0]
                    (Just "a and w license")
                    [ VendoredPart "v" [LicenseNameMIT] (Just "license\n\n/* Copyright v */\n\nMIT text\n\nISC text"),
                      VendoredPart "w" [LicenseNameMIT] Nothing,
                      VendoredPart "x" [LicenseNameCC0] Nothing
                    ]
                    []
                    Nothing
                ]
            }

    it "lists the notices of vendored code a blank line apart" $
      fulfil
        (Obligations [(owing "a" SectionStatic [LicenseNameCC0] []) {owedPartVendored = [OwedVendored "v" [LicenseNameMIT] [] (Map.singleton "recipients" [ObligationShown ShownNotice])]}])
        emptyFulfilments {fulfilmentsParts = Map.fromList [("a", emptyFulfilment {fulfilmentVendored = Map.fromList [("v", emptyVendoredFulfilment {vendoredFulfilmentLicenseFiles = [[relfile|v/ONE|], [relfile|v/TWO|]]})]})]}
        noInputs {fulfilInputsSources = Map.fromList [(StorePath "/src/a", source [] [([relfile|v/ONE|], "one"), ([relfile|v/TWO|], "two")])]}
        `shouldBe` Right noLicenses {licensesStatic = [Part "a" PartKindHaskell [LicenseNameCC0] Nothing [VendoredPart "v" [LicenseNameMIT] (Just "one\n\ntwo")] [] Nothing]}

    it "takes the notice of vendored code given as a file" $
      fulfil
        (Obligations [(owing "a" SectionStatic [LicenseNameCC0] []) {owedPartVendored = [OwedVendored "v" [LicenseNameMIT] [] (Map.singleton "recipients" [ObligationShown ShownNotice])]}])
        emptyFulfilments
          { fulfilmentsParts =
              Map.fromList
                [ ( "a",
                    emptyFulfilment
                      { fulfilmentVendored = Map.fromList [("v", emptyVendoredFulfilment {vendoredFulfilmentTexts = [StorePath "/nix/store/h-v-notice"]})]
                      }
                  )
                ]
          }
        noInputs {fulfilInputsTexts = Map.fromList [(StorePath "/nix/store/h-v-notice", "Copyright v")]}
        `shouldBe` Right noLicenses {licensesStatic = [Part "a" PartKindHaskell [LicenseNameCC0] Nothing [VendoredPart "v" [LicenseNameMIT] (Just "Copyright v")] [] Nothing]}

    it "fulfils a part of a version by the fulfilment of its name and version, before that of its name" $
      fulfil
        ( Obligations
            [ owing "a" SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice],
              (owing "a" SectionShipped [LicenseNameMIT] [ObligationShown ShownNotice])
                { owedPartVersion = "2",
                  owedPartSource = Just (StorePath "/src/a2")
                }
            ]
        )
        emptyFulfilments
          { fulfilmentsParts =
              Map.fromList
                [ ( "a",
                    emptyFulfilment
                      { fulfilmentLicenseFiles = Just ["COPYING"],
                        fulfilmentExcludedLicenseFiles = ["LICENSE"]
                      }
                  ),
                  ( "a@2",
                    emptyFulfilment
                      { fulfilmentLicenseFiles = Just ["LICENSE"],
                        fulfilmentExcludedLicenseFiles = ["COPYING"]
                      }
                  )
                ]
          }
        noInputs
          { fulfilInputsSources =
              Map.fromList
                [ (StorePath "/src/a", source [("COPYING", "one"), ("LICENSE", "two")] []),
                  (StorePath "/src/a2", source [("COPYING", "three"), ("LICENSE", "four")] [])
                ]
          }
        `shouldBe` Right
          noLicenses
            { licensesStatic = [Part "a" PartKindHaskell [LicenseNameMIT] (Just "one") [] [] Nothing],
              licensesShipped = [Part "a" PartKindHaskell [LicenseNameMIT] (Just "four") [] [] Nothing]
            }

    it "fulfils only the parts of the versions a fulfilment is scoped to" $
      fulfil
        ( Obligations
            [ owing "a" SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice],
              (owing "a" SectionShipped [LicenseNameMIT] [ObligationShown ShownNotice])
                { owedPartVersion = "2",
                  owedPartSource = Just (StorePath "/src/a2")
                }
            ]
        )
        emptyFulfilments
          { fulfilmentsParts =
              Map.fromList
                [ ( "a",
                    emptyFulfilment
                      { fulfilmentVersions = Just ["1", "3"],
                        fulfilmentText = Just (StorePath "/nix/store/h-a-notice")
                      }
                  )
                ]
          }
        noInputs
          { fulfilInputsSources = Map.fromList [(StorePath "/src/a2", source [("LICENSE", "four")] [])],
            fulfilInputsTexts = Map.fromList [(StorePath "/nix/store/h-a-notice", "notice")]
          }
        `shouldBe` Right
          noLicenses
            { licensesStatic = [Part "a" PartKindHaskell [LicenseNameMIT] (Just "notice") [] [] Nothing],
              licensesShipped = [Part "a" PartKindHaskell [LicenseNameMIT] (Just "four") [] [] Nothing]
            }

    it "reports a fulfilment scoped to versions no part of its name has as stale" $
      fulfil
        (Obligations [owing "a" SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice]])
        emptyFulfilments
          { fulfilmentsParts =
              Map.fromList
                [ ( "a",
                    emptyFulfilment
                      { fulfilmentVersions = Just ["2"],
                        fulfilmentText = Just (StorePath "/nix/store/h-a-notice")
                      }
                  )
                ]
          }
        noInputs {fulfilInputsSources = Map.fromList [(StorePath "/src/a", source [("LICENSE", "one")] [])]}
        `shouldBe` Left [FulfilProblemStale "a"]

    it "reports a fulfilment of a name that one of a version of every part of that name shadows as stale" $
      fulfil
        (Obligations [owing "a" SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice]])
        emptyFulfilments
          { fulfilmentsParts =
              Map.fromList
                [ ("a", emptyFulfilment {fulfilmentText = Just (StorePath "/nix/store/h-a-notice")}),
                  ("a@1", emptyFulfilment {fulfilmentText = Just (StorePath "/nix/store/h-a-notice")})
                ]
          }
        noInputs {fulfilInputsTexts = Map.fromList [(StorePath "/nix/store/h-a-notice", "notice")]}
        `shouldBe` Left [FulfilProblemStale "a"]

    it "reports a fulfilment of a version of a part that no part of that name has as stale" $
      fulfil
        (Obligations [owing "a" SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice]])
        emptyFulfilments {fulfilmentsParts = Map.fromList [("a@2", emptyFulfilment {fulfilmentText = Just (StorePath "/nix/store/h-a-notice")})]}
        noInputs {fulfilInputsSources = Map.fromList [(StorePath "/src/a", source [("LICENSE", "one")] [])]}
        `shouldBe` Left [FulfilProblemStale "a@2"]

    it "takes chosen license files, excluded ones, and sources given outright" $
      fulfil
        (Obligations [(owing "s" SectionShipped [LicenseNameGPL3Only] [ObligationShown ShownNotice, ObligationSourced SourcedSource]) {owedPartSources = []}])
        emptyFulfilments
          { fulfilmentsParts =
              Map.fromList
                [ ( "s",
                    emptyFulfilment
                      { fulfilmentLicenseFiles = Just ["COPYING"],
                        fulfilmentExcludedLicenseFiles = ["LICENSE"],
                        fulfilmentSources = Just (SourcesFulfilment (Just [StoreSource (StorePath "/nix/store/h-s-src") (Just (fetchedFrom "s-src")) Nothing]) Map.empty "nixpkgs names none.")
                      }
                  )
                ]
          }
        noInputs {fulfilInputsSources = Map.fromList [(StorePath "/src/s", source [("COPYING", "two"), ("LICENSE", "one")] [])]}
        `shouldBe` Right noLicenses {licensesShipped = [Part "s" PartKindHaskell [LicenseNameGPL3Only] (Just "two") [] [Source "s-src" (fetchedFrom "s-src")] Nothing]}

    it "takes what licensure knows where the user gives no fulfilment, and the user's whole where they do" $
      fulfil
        (Obligations [owing "k" SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice], owing "u" SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice]])
        emptyFulfilments
          { fulfilmentsParts =
              Map.fromList
                [ ( "u",
                    emptyFulfilment
                      { fulfilmentLicenseFiles = Just ["COPYING"],
                        fulfilmentExcludedLicenseFiles = ["LICENSE"]
                      }
                  )
                ],
            fulfilmentsKnown =
              Map.fromList
                [ ( "k",
                    emptyFulfilment
                      { fulfilmentLicenseFiles = Just ["COPYING"],
                        fulfilmentExcludedLicenseFiles = ["LICENSE"]
                      }
                  ),
                  ( "u",
                    emptyFulfilment
                      { fulfilmentLicenseFiles = Just ["LICENSE"],
                        fulfilmentText = Just (StorePath "/nix/store/h-u-LICENSE")
                      }
                  )
                ]
          }
        noInputs
          { fulfilInputsSources =
              Map.fromList
                [ (StorePath "/src/k", source [("LICENSE", "k one"), ("COPYING", "k two")] []),
                  (StorePath "/src/u", source [("LICENSE", "u one"), ("COPYING", "u two")] [])
                ],
            fulfilInputsTexts = Map.fromList [(StorePath "/nix/store/h-u-LICENSE", "u given")]
          }
        `shouldBe` Right
          noLicenses
            { licensesStatic =
                [ Part "k" PartKindHaskell [LicenseNameMIT] (Just "k two") [] [] Nothing,
                  Part "u" PartKindHaskell [LicenseNameMIT] (Just "u two") [] [] Nothing
                ]
            }

    it "keeps how licensure knows a part's notice is fulfilled where the user's fulfilment of it says only where its source is" $
      fulfil
        (Obligations [owing "u" SectionShipped [LicenseNameMIT] [ObligationShown ShownNotice, ObligationSourced SourcedSource]])
        emptyFulfilments
          { fulfilmentsParts = Map.fromList [("u", emptyFulfilment {fulfilmentSources = Just (SourcesFulfilment (Just [StoreSource (StorePath "/nix/store/h-u-src") (Just (fetchedFrom "u-src")) Nothing]) Map.empty "nixpkgs names none.")})],
            fulfilmentsKnown =
              Map.fromList
                [ ( "u",
                    emptyFulfilment
                      { fulfilmentLicenseFiles = Just ["COPYING"],
                        fulfilmentExcludedLicenseFiles = ["LICENSE"]
                      }
                  )
                ]
          }
        noInputs {fulfilInputsSources = Map.fromList [(StorePath "/src/u", source [("LICENSE", "u one"), ("COPYING", "u two")] [])]}
        `shouldBe` Right noLicenses {licensesShipped = [Part "u" PartKindHaskell [LicenseNameMIT] (Just "u two") [] [Source "u-src" (fetchedFrom "u-src")] Nothing]}

    it "keeps what licensure knows of the source of a part where the user's fulfilment of it says only where its notice is" $
      fulfil
        (Obligations [owing "u" SectionShipped [LicenseNameMIT] [ObligationShown ShownNotice, ObligationSourced SourcedSource]])
        emptyFulfilments
          { fulfilmentsParts =
              Map.fromList
                [ ( "u",
                    emptyFulfilment
                      { fulfilmentLicenseFiles = Just ["COPYING"],
                        fulfilmentExcludedLicenseFiles = ["LICENSE"]
                      }
                  )
                ],
            fulfilmentsKnown = Map.fromList [("u", emptyFulfilment {fulfilmentSources = Just (SourcesFulfilment Nothing Map.empty "Its src is all of it.")})]
          }
        noInputs {fulfilInputsSources = Map.fromList [(StorePath "/src/u", source [("LICENSE", "u one"), ("COPYING", "u two")] [])]}
        `shouldBe` Right noLicenses {licensesShipped = [Part "u" PartKindHaskell [LicenseNameMIT] (Just "u two") [] [Source "u" (fetchedFrom "u")] Nothing]}

    it "lists a part that owes any audience its notice, or only its source to those who use it over a network, whoever that audience is" $
      forAllValid $ \audience ->
        fulfil
          ( Obligations
              [ (owing "notice" SectionStatic [LicenseNameMIT] []) {owedPartOwedTo = Map.singleton audience [ObligationShown ShownNotice]},
                (owing "network-source" SectionShipped [LicenseNameAGPL3Only] []) {owedPartOwedTo = Map.singleton audience [ObligationSourced SourcedNetworkSource]}
              ]
          )
          emptyFulfilments
          noInputs {fulfilInputsSources = Map.singleton (StorePath "/src/notice") (source [("LICENSE", "a license")] [])}
          `shouldBe` Right
            noLicenses
              { licensesStatic = [Part "notice" PartKindHaskell [LicenseNameMIT] (Just "a license") [] [] Nothing],
                licensesShipped = [Part "network-source" PartKindHaskell [LicenseNameAGPL3Only] Nothing [] [Source "network-source" (fetchedFrom "network-source")] Nothing]
              }

    it "leaves off a part that owes only what no licenses page shows" $
      fulfil
        ( Obligations
            [ (owing "attested" SectionStatic [LicenseNameMIT] []) {owedPartOwedTo = Map.singleton "recipients" [ObligationAttested AttestedNoFurtherRestrictions]},
              (owing "of-program" SectionStatic [LicenseNameMIT] []) {owedPartOwedTo = Map.singleton "recipients" [ObligationOfProgram OfProgramRuntimeNotices]}
            ]
        )
        emptyFulfilments
        noInputs
        `shouldBe` Right noLicenses

    it "never reports what licensure knows as stale, nor a choice or exclusion of license files it knows as unneeded, nor sources it gives without paths" $
      fulfil
        (Obligations [owing "one" SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice], owing "owing" SectionShipped [LicenseNameGPL3Only] [ObligationSourced SourcedSource]])
        emptyFulfilments
          { fulfilmentsKnown =
              Map.fromList
                [ ( "one",
                    emptyFulfilment
                      { fulfilmentLicenseFiles = Just ["COPYING", "LICENSE"],
                        fulfilmentExcludedLicenseFiles = ["gone"],
                        fulfilmentVendored = Map.fromList [("gone", emptyVendoredFulfilment)],
                        fulfilmentSources = Just (SourcesFulfilment Nothing Map.empty "Its src is all of it.")
                      }
                  ),
                  ("absent", emptyFulfilment),
                  ("owing", assumed)
                ]
          }
        noInputs {fulfilInputsSources = Map.fromList [(StorePath "/src/one", source [("LICENSE", "the license")] [])]}
        `shouldBe` Right
          noLicenses
            { licensesStatic = [Part "one" PartKindHaskell [LicenseNameMIT] (Just "the license") [] [] Nothing],
              licensesShipped = [Part "owing" PartKindHaskell [LicenseNameGPL3Only] Nothing [] [Source "owing" (fetchedFrom "owing")] Nothing]
            }

    it "reports a choice of license files of the user's that is not needed, though licensure knows one" $
      fulfil
        (Obligations [owing "one" SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice]])
        emptyFulfilments
          { fulfilmentsParts = Map.fromList [("one", emptyFulfilment {fulfilmentLicenseFiles = Just ["LICENSE"]})],
            fulfilmentsKnown = Map.fromList [("one", emptyFulfilment {fulfilmentLicenseFiles = Just ["COPYING", "LICENSE"]})]
          }
        noInputs {fulfilInputsSources = Map.fromList [(StorePath "/src/one", source [("LICENSE", "the license")] [])]}
        `shouldBe` Left [FulfilProblemChoiceUnneeded "one"]

    it "reports an exclusion of a license file that is not there, but no choice as unneeded, of a part whose license files licensure takes as named for its choice" $
      fulfil
        (Obligations [(owing "chosen" SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice]) {owedPartChosenFrom = Just (ExpressionOr (ExpressionLeaf LicenseNameMIT) (ExpressionLeaf LicenseNameApache2 :| []))}])
        emptyFulfilments {fulfilmentsParts = Map.fromList [("chosen", emptyFulfilment {fulfilmentExcludedLicenseFiles = ["LICENSE-GPL"]})]}
        noInputs {fulfilInputsSources = Map.fromList [(StorePath "/src/chosen", source [("LICENSE-MIT", "mit")] [])]}
        `shouldBe` Left [FulfilProblemExcludedMissing "chosen" "LICENSE-GPL"]

    it "reports a license file licensure knows to choose that is not there" $
      fulfil
        (Obligations [owing "k" SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice]])
        emptyFulfilments {fulfilmentsKnown = Map.fromList [("k", emptyFulfilment {fulfilmentLicenseFiles = Just ["COPYING", "COPYING.LIB"]})]}
        noInputs {fulfilInputsSources = Map.fromList [(StorePath "/src/k", source [("COPYING", "two"), ("LICENSE", "one")] [])]}
        `shouldBe` Left [FulfilProblemUnchosen "k" "LICENSE", FulfilProblemChoiceMissing "k" "COPYING.LIB" ["COPYING", "LICENSE"]]

    it "takes the license files licensure knows to choose where the choice is needed, because they are not all license files, or a license file at the root is excluded, or the part is under several licenses" $
      [ fulfil
          (Obligations [owing "k" SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice]])
          emptyFulfilments {fulfilmentsKnown = Map.singleton "k" emptyFulfilment {fulfilmentLicenseFiles = Just ["LICENSE", "NOTES"]}}
          noInputs {fulfilInputsSources = Map.singleton (StorePath "/src/k") (source [("LICENSE", "one"), ("NOTES", "two")] [])},
        fulfil
          (Obligations [owing "k" SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice]])
          emptyFulfilments
            { fulfilmentsKnown =
                Map.singleton
                  "k"
                  emptyFulfilment
                    { fulfilmentLicenseFiles = Just ["LICENSE"],
                      fulfilmentExcludedLicenseFiles = ["COPYING"]
                    }
            }
          noInputs {fulfilInputsSources = Map.singleton (StorePath "/src/k") (source [("COPYING", "the license 2021"), ("LICENSE", "the license 2020")] [])},
        fulfil
          (Obligations [owing "k" SectionStatic [LicenseNameMIT, LicenseNameApache2] [ObligationShown ShownNotice]])
          emptyFulfilments {fulfilmentsKnown = Map.singleton "k" emptyFulfilment {fulfilmentLicenseFiles = Just ["LICENSE-MIT", "LICENSE-APACHE"]}}
          noInputs {fulfilInputsSources = Map.singleton (StorePath "/src/k") (source [("LICENSE", "both")] [])}
      ]
        `shouldBe` [ Right noLicenses {licensesStatic = [Part "k" PartKindHaskell [LicenseNameMIT] (Just "one\n\ntwo") [] [] Nothing]},
                     Right noLicenses {licensesStatic = [Part "k" PartKindHaskell [LicenseNameMIT] (Just "the license 2020") [] [] Nothing]},
                     Left [FulfilProblemUnchosen "k" "LICENSE", FulfilProblemChoiceMissing "k" "LICENSE-MIT" ["LICENSE"], FulfilProblemChoiceMissing "k" "LICENSE-APACHE" ["LICENSE"]]
                   ]

    it "takes the paths of the sources licensure knows a part to have, where the user gives none" $
      fulfil
        (Obligations [owing "k" SectionShipped [LicenseNameGPL3Only] [ObligationSourced SourcedSource]])
        emptyFulfilments {fulfilmentsKnown = Map.singleton "k" emptyFulfilment {fulfilmentSources = Just (SourcesFulfilment (Just [StoreSource (StorePath "/nix/store/h-k-src") (Just (fetchedFrom "k-src")) Nothing]) Map.empty "nixpkgs names none.")}}
        noInputs
        `shouldBe` Right noLicenses {licensesShipped = [Part "k" PartKindHaskell [LicenseNameGPL3Only] Nothing [] [Source "k-src" (fetchedFrom "k-src")] Nothing]}

    it "reports every obligation nothing fulfils, and every fulfilment that fulfils nothing" $
      fulfil
        ( Obligations
            [ (owing "nosource" SectionDynamic [LicenseNameLGPL21Only] [ObligationSourced SourcedSource]) {owedPartSources = []},
              (owing "shipped-nosource" SectionShipped [LicenseNameGPL3Only] [ObligationSourced SourcedSource]) {owedPartSources = []},
              owing "given-nosource" SectionShipped [LicenseNameGPL3Only] [ObligationSourced SourcedSource],
              owing "given-nosource-loaded" SectionDynamic [LicenseNameLGPL21Only] [ObligationSourced SourcedSource],
              owing "assumed" SectionShipped [LicenseNameGPL3Only] [ObligationSourced SourcedSource],
              (owing "unfetched" SectionShipped [LicenseNameGPL3Only] [ObligationSourced SourcedSource]) {owedPartSources = [StoreSource (StorePath "/nix/store/h-unfetched") Nothing Nothing]},
              owing "unowed-sources" SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice],
              (owing "ambiguous" SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice]) {owedPartVendored = [OwedVendored "q" [LicenseNameMIT] [] (Map.singleton "recipients" [ObligationShown ShownNotice])]},
              owing "missing-text" SectionEmbedded [LicenseNameMIT] [ObligationShown ShownNotice],
              owing "garbled-text" SectionEmbedded [LicenseNameMIT] [ObligationShown ShownNotice],
              owing "unnoticed" SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice],
              owing "excluding" SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice],
              (owing "v" SectionStatic [LicenseNameCC0] []) {owedPartVendored = [OwedVendored "x" [LicenseNameMIT] [] (Map.singleton "recipients" [ObligationShown ShownNotice]), OwedVendored "y" [LicenseNameMIT] [] (Map.singleton "recipients" [ObligationShown ShownNotice]), OwedVendored "z" [LicenseNameMIT] [] (Map.singleton "recipients" [ObligationShown ShownNotice]), OwedVendored "w" [LicenseNameMIT] [] (Map.singleton "recipients" [ObligationShown ShownNotice])]},
              (owing "vendoring" SectionStatic [LicenseNameCC0] []) {owedPartVendored = [OwedVendored "z" [LicenseNameMIT] [] (Map.singleton "recipients" [ObligationShown ShownNotice])]},
              owing "free" SectionStatic [LicenseNameCC0] []
            ]
        )
        emptyFulfilments
          { fulfilmentsParts =
              Map.fromList
                [ ("nosource", assumed),
                  ("shipped-nosource", assumed),
                  ("assumed", assumed),
                  ("given-nosource", emptyFulfilment {fulfilmentSources = Just (SourcesFulfilment (Just []) Map.empty "None of it is needed.")}),
                  ("given-nosource-loaded", emptyFulfilment {fulfilmentSources = Just (SourcesFulfilment (Just []) Map.empty "None of it is needed.")}),
                  ("unowed-sources", assumed),
                  ("ambiguous", emptyFulfilment {fulfilmentVendored = Map.fromList [("q", emptyVendoredFulfilment {vendoredFulfilmentInPartLicenseFiles = VendoredNoticeInPartLicenseFiles})]}),
                  ("missing-text", emptyFulfilment {fulfilmentText = Just (StorePath "/nix/store/h-gone")}),
                  ("garbled-text", emptyFulfilment {fulfilmentText = Just (StorePath "/nix/store/h-garbled")}),
                  ("excluding", emptyFulfilment {fulfilmentExcludedLicenseFiles = ["COPYING"]}),
                  ( "v",
                    emptyFulfilment
                      { fulfilmentVendored =
                          Map.fromList
                            [ ("x", VendoredFulfilment [[relfile|missing|]] [[relfile|x.c|]] [LicenseNameOther "NOT-SPDX"] [] VendoredNoticeSeparate),
                              ("z", VendoredFulfilment [[relfile|z.c|]] [] [LicenseNameISC, LicenseNameBSD2Clause] [] VendoredNoticeSeparate),
                              ("w", emptyVendoredFulfilment {vendoredFulfilmentTexts = [StorePath "/nix/store/h-w-garbled"]}),
                              ("gone", emptyVendoredFulfilment)
                            ]
                      }
                  ),
                  ("vendoring", emptyFulfilment {fulfilmentVendored = Map.fromList [("z", emptyVendoredFulfilment {vendoredFulfilmentInPartLicenseFiles = VendoredNoticeInPartLicenseFiles})]}),
                  ("free", emptyFulfilment {fulfilmentLicenseFiles = Just ["LICENSE"]}),
                  ("nowhere", emptyFulfilment)
                ]
          }
        noInputs
          { fulfilInputsSources =
              Map.fromList
                [ (StorePath "/src/unowed-sources", source [("LICENSE", "one")] []),
                  (StorePath "/src/ambiguous", source [("COPYING", "two"), ("LICENSE", "one")] []),
                  (StorePath "/src/unnoticed", source [("README", "read me")] []),
                  (StorePath "/src/excluding", source [("LICENSE", "one")] []),
                  (StorePath "/src/v", source [] [([relfile|x.c|], "/* no notice */"), ([relfile|z.c|], "\xff")])
                ],
            fulfilInputsTexts = Map.fromList [(StorePath "/nix/store/h-garbled", "\xfe"), (StorePath "/nix/store/h-w-garbled", "\xfb")],
            fulfilInputsSpdxTexts = Map.fromList [(LicenseNameISC, "\xfd"), (LicenseNameBSD2Clause, "\xfc")]
          }
        `shouldBe` Left
          [ FulfilProblemNoSource SectionDynamic "nosource",
            FulfilProblemNoSource SectionShipped "shipped-nosource",
            FulfilProblemNoSource SectionShipped "given-nosource",
            FulfilProblemNoSource SectionDynamic "given-nosource-loaded",
            FulfilProblemSourcesAssumed "assumed",
            FulfilProblemNoOrigin "unfetched" "unfetched",
            FulfilProblemSourcesUnneeded "unowed-sources",
            FulfilProblemAmbiguous "ambiguous" ["COPYING", "LICENSE"],
            FulfilProblemTextMissing "missing-text" (StorePath "/nix/store/h-gone"),
            FulfilProblemNotUtf8 "garbled-text" "/nix/store/h-garbled",
            FulfilProblemNoNotice "unnoticed",
            FulfilProblemExcludedMissing "excluding" "COPYING",
            FulfilProblemVendoredFileMissing "v" "x" [relfile|missing|],
            FulfilProblemNoNoticeComment "v" "x" [relfile|x.c|],
            FulfilProblemUnknownSpdxText "v" "x" (LicenseNameOther "NOT-SPDX"),
            FulfilProblemNoVendoredNotice "v" "y",
            FulfilProblemNotUtf8 "v" "z.c",
            FulfilProblemNotUtf8 "v" "ISC",
            FulfilProblemNotUtf8 "v" "BSD-2-Clause",
            FulfilProblemNotUtf8 "v" "/nix/store/h-w-garbled",
            FulfilProblemNoPartTextForVendored "vendoring" "z",
            FulfilProblemStale "free",
            FulfilProblemStale "nowhere",
            FulfilProblemStaleVendored "v" "gone"
          ]

    it "lists what the licenses of each modified part ask of its changes, and only that, from the records of them" $ do
      let record :: Text -> Maybe [Text] -> [ChangedPath] -> Maybe [ChangedPath] -> [ByteString] -> (StorePath, RecordedChanges)
          record path patches files editedFiles diffs =
            ( StorePath path,
              RecordedChanges
                { recordedChangesRecord =
                    ChangesRecord
                      { changesRecordPatches = patches,
                        changesRecordFiles =
                          [ ChangedFile
                              { changedFilePath = file,
                                changedFileContents = ContentsChangeDiffed
                              }
                          | file <- files
                          ],
                        changesRecordEditedFiles = editedFiles,
                        changesRecordSourceSubdir = Nothing
                      },
                  recordedChangesDiffs = diffs
                }
            )
      let modifiedPart :: Text -> [Obligation] -> [Text] -> OwedPart
          modifiedPart name obligations records =
            (owing name SectionStatic [LicenseNameMIT] [])
              { owedPartOwedTo = Map.fromList [("recipients", ObligationShown ShownNotice : obligations), ("others", [])],
                owedPartChanges = map StorePath records
              }
      fulfil
        ( Obligations
            [ modifiedPart "dated-files" [ObligationShown ShownChangesDated, ObligationShown ShownChangedFiles] ["/r/a"],
              modifiedPart "files" [ObligationShown ShownChangedFiles] ["/r/a", "/r/b"],
              modifiedPart "marked" [ObligationShown ShownChangesMarked] ["/r/a"],
              modifiedPart "marked-dated" [ObligationShown ShownChangesMarked, ObligationShown ShownChangesDated] ["/r/a"],
              modifiedPart "diff" [ObligationShown ShownChangesDiff] ["/r/b"],
              modifiedPart "summary" [ObligationShown ShownChangesSummary] ["/r/a"],
              modifiedPart "unmodified" [] [],
              (modifiedPart "only-changes" [ObligationShown ShownChangesMarked] ["/r/a"]) {owedPartOwedTo = Map.singleton "recipients" [ObligationShown ShownChangesMarked]}
            ]
        )
        emptyFulfilments {fulfilmentsModificationDate = Just (ChangesDate (fromGregorian 2026 11 30))}
        noInputs
          { fulfilInputsSources = Map.fromList [(StorePath (Text.concat ["/src/", name]), source [("LICENSE", "mit")] []) | name <- ["dated-files", "files", "marked", "marked-dated", "diff", "summary", "unmodified", "only-changes"]],
            fulfilInputsChanges =
              Map.fromList
                [ record "/r/a" (Just ["a.patch"]) ["b.c", "a.c"] (Just ["a.c"]) ["--- a/b.c\n+++ b/b.c\n", "\xff\xfe"],
                  record "/r/b" Nothing ["c.c", "a.c"] Nothing ["--- a/c.c\n+++ b/c.c\n", "--- a/a.c\n+++ b/a.c\n"]
                ]
          }
        `shouldBe` Right
          noLicenses
            { licensesStatic =
                [ Part "dated-files" PartKindHaskell [LicenseNameMIT] (Just "mit") [] [] (Just (Changes (Just (ChangesDate (fromGregorian 2026 11 30))) (Just ["a.c", "b.c"]) Nothing Nothing)),
                  Part "diff" PartKindHaskell [LicenseNameMIT] (Just "mit") [] [] (Just (Changes Nothing Nothing (Just "--- a/c.c\n+++ b/c.c\n--- a/a.c\n+++ b/a.c\n") Nothing)),
                  Part "files" PartKindHaskell [LicenseNameMIT] (Just "mit") [] [] (Just (Changes Nothing (Just ["a.c", "b.c", "c.c"]) Nothing Nothing)),
                  Part "marked" PartKindHaskell [LicenseNameMIT] (Just "mit") [] [] (Just (Changes Nothing Nothing Nothing Nothing)),
                  Part "marked-dated" PartKindHaskell [LicenseNameMIT] (Just "mit") [] [] (Just (Changes (Just (ChangesDate (fromGregorian 2026 11 30))) Nothing Nothing Nothing)),
                  Part "only-changes" PartKindHaskell [LicenseNameMIT] (Just "mit") [] [] (Just (Changes Nothing Nothing Nothing Nothing)),
                  Part "summary" PartKindHaskell [LicenseNameMIT] (Just "mit") [] [] (Just (Changes Nothing Nothing Nothing (Just "Patched with a.patch. Edited without a patch: a.c."))),
                  Part "unmodified" PartKindHaskell [LicenseNameMIT] (Just "mit") [] [] Nothing
                ]
            }

    it "lists what the licenses of the code of others a part holds ask of the changes made to the part" $
      fulfil
        ( Obligations
            [ (owing "holder" SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice])
                { owedPartChanges = [StorePath "/r/a"],
                  owedPartVendored = [OwedVendored "v" [LicenseNameApache2] [] (Map.singleton "recipients" [ObligationShown ShownNotice, ObligationShown ShownChangedFiles])]
                }
            ]
        )
        emptyFulfilments {fulfilmentsParts = Map.fromList [("holder", emptyFulfilment {fulfilmentVendored = Map.fromList [("v", emptyVendoredFulfilment {vendoredFulfilmentInPartLicenseFiles = VendoredNoticeInPartLicenseFiles})]})]}
        noInputs
          { fulfilInputsSources = Map.fromList [(StorePath "/src/holder", source [("LICENSE", "mit")] [])],
            fulfilInputsChanges =
              Map.fromList
                [ ( StorePath "/r/a",
                    RecordedChanges
                      { recordedChangesRecord =
                          ChangesRecord
                            { changesRecordPatches = Just ["v.patch"],
                              changesRecordFiles =
                                [ ChangedFile
                                    { changedFilePath = "v/v.c",
                                      changedFileContents = ContentsChangeDiffed
                                    }
                                ],
                              changesRecordEditedFiles = Just [],
                              changesRecordSourceSubdir = Nothing
                            },
                        recordedChangesDiffs = ["--- a/v/v.c\n+++ b/v/v.c\n"]
                      }
                  )
                ]
          }
        `shouldBe` Right noLicenses {licensesStatic = [Part "holder" PartKindHaskell [LicenseNameMIT] (Just "mit") [VendoredPart "v" [LicenseNameApache2] Nothing] [] (Just (Changes Nothing (Just ["v/v.c"]) Nothing Nothing))]}

    it "refuses a part whose licenses ask how its files were changed, where the record of its changes cannot show how some were, in every record, beside every other problem with its changes" $
      fulfil
        ( Obligations
            [ (owing "a" SectionStatic [LicenseNameArtistic2] [ObligationShown ShownNotice, ObligationShown ShownChangesDiff])
                { owedPartChanges = [StorePath "/r/a", StorePath "/r/b"]
                },
              (owing "undated" SectionStatic [LicenseNameArtistic1] [ObligationShown ShownNotice, ObligationShown ShownChangesDiff, ObligationShown ShownChangesDated])
                { owedPartChanges = [StorePath "/r/b"]
                }
            ]
        )
        emptyFulfilments
        noInputs
          { fulfilInputsSources = Map.fromList [(StorePath (Text.concat ["/src/", name]), source [("LICENSE", "artistic")] []) | name <- ["a", "undated"]],
            fulfilInputsChanges =
              Map.fromList
                [ ( StorePath "/r/a",
                    RecordedChanges
                      { recordedChangesRecord =
                          ChangesRecord
                            { changesRecordPatches = Just ["a.patch"],
                              changesRecordFiles =
                                [ ChangedFile
                                    { changedFilePath = "a.c",
                                      changedFileContents = ContentsChangeDiffed
                                    },
                                  ChangedFile
                                    { changedFilePath = "b.cabal",
                                      changedFileContents = ContentsChangeIncomparable
                                    },
                                  ChangedFile
                                    { changedFilePath = "c.c",
                                      changedFileContents = ContentsChangeDiffed
                                    }
                                ],
                              changesRecordEditedFiles = Just ["b.cabal"],
                              changesRecordSourceSubdir = Nothing
                            },
                        recordedChangesDiffs = ["--- a/a.c\n+++ b/a.c\n", "Binary files a/b.cabal and b/b.cabal differ\n", "\xff\xfe"]
                      }
                  ),
                  ( StorePath "/r/b",
                    RecordedChanges
                      { recordedChangesRecord =
                          ChangesRecord
                            { changesRecordPatches = Just [],
                              changesRecordFiles =
                                [ ChangedFile
                                    { changedFilePath = "d.c",
                                      changedFileContents = ContentsChangeDiffed
                                    }
                                ],
                              changesRecordEditedFiles = Just ["d.c"],
                              changesRecordSourceSubdir = Nothing
                            },
                        recordedChangesDiffs = ["--- a/d.c\n+++ b/d.c\n\xff"]
                      }
                  )
                ]
          }
        `shouldBe` Left
          [ FulfilProblemDiffUnshown "a" ["b.cabal", "c.c", "d.c"],
            FulfilProblemNoChangesDate "undated",
            FulfilProblemDiffUnshown "undated" ["d.c"]
          ]

    it "shows a change of a file's mode alone, as git writes it, both as the diff of the file and as a change to the source a part was built from" $ do
      let record :: Text -> (StorePath, RecordedChanges)
          record path =
            ( StorePath path,
              RecordedChanges
                { recordedChangesRecord =
                    ChangesRecord
                      { changesRecordPatches = Just [],
                        changesRecordFiles =
                          [ ChangedFile
                              { changedFilePath = "run.sh",
                                changedFileContents = ContentsChangeNone
                              }
                          ],
                        changesRecordEditedFiles = Just ["run.sh"],
                        changesRecordSourceSubdir = Nothing
                      },
                  recordedChangesDiffs = ["diff --git a/run.sh b/run.sh\nold mode 100644\nnew mode 100755\n"]
                }
            )
      fulfil
        ( Obligations
            [ (owing "diffed" SectionStatic [LicenseNameArtistic2] [ObligationShown ShownNotice, ObligationShown ShownChangesDiff])
                { owedPartChanges = [StorePath "/r/diffed"]
                },
              (owing "sourced" SectionShipped [LicenseNameMPL2] [ObligationSourced SourcedSource])
                { owedPartChanges = [StorePath "/r/sourced"]
                }
            ]
        )
        emptyFulfilments
        noInputs
          { fulfilInputsSources = Map.singleton (StorePath "/src/diffed") (source [("LICENSE", "artistic")] []),
            fulfilInputsChanges = Map.fromList [record "/r/diffed", record "/r/sourced"]
          }
        `shouldBe` Right
          noLicenses
            { licensesStatic = [Part "diffed" PartKindHaskell [LicenseNameArtistic2] (Just "artistic") [] [] (Just (Changes Nothing Nothing (Just "diff --git a/run.sh b/run.sh\nold mode 100644\nnew mode 100755\n") Nothing))],
              licensesShipped = [Part "sourced" PartKindHaskell [LicenseNameMPL2] Nothing [] [Source "sourced" (fetchedFrom "sourced"), Source "/r/sourced" (SourceOriginEdits "diff --git a/run.sh b/run.sh\nold mode 100644\nnew mode 100755\n")] Nothing]
            }

    it "lists a source inside the output of a derivation as where that derivation fetched it, and refuses one that no one says where to fetch from" $
      fulfil
        ( Obligations
            [ (owing "inside" SectionShipped [LicenseNameGPL3Only] [ObligationSourced SourcedSource]) {owedPartSources = [StoreSource (StorePath "/nix/store/h-tree/inside") Nothing Nothing]},
              (owing "nowhere" SectionShipped [LicenseNameGPL3Only] [ObligationSourced SourcedSource]) {owedPartSources = [StoreSource (StorePath "/nix/store/h-built/nowhere") Nothing Nothing]}
            ]
        )
        emptyFulfilments
        noInputs {fulfilInputsOrigins = Map.fromList [(StorePath "/nix/store/h-tree/inside", fetchedFrom "tree")]}
        `shouldBe` Left [FulfilProblemNoOrigin "nowhere" "built/nowhere"]

    it "lists, with the sources of a part whose source is owed, the records of the changes its build makes to it without a patch, which hold them, and refuses one whose record cannot show them, unless its entry gives its sources" $ do
      let record :: Text -> Maybe [ChangedPath] -> ContentsChange -> [ByteString] -> (StorePath, RecordedChanges)
          record path editedFiles cabalChange diffs =
            ( StorePath path,
              RecordedChanges
                { recordedChangesRecord =
                    ChangesRecord
                      { changesRecordPatches = Just ["a.patch"],
                        changesRecordFiles =
                          [ ChangedFile
                              { changedFilePath = "a.c",
                                changedFileContents = ContentsChangeDiffed
                              },
                            ChangedFile
                              { changedFilePath = "b.cabal",
                                changedFileContents = cabalChange
                              }
                          ],
                        changesRecordEditedFiles = editedFiles,
                        changesRecordSourceSubdir = Nothing
                      },
                  recordedChangesDiffs = diffs
                }
            )
      let changedPart :: Text -> [Text] -> OwedPart
          changedPart name records = (owing name SectionShipped [LicenseNameMPL2] [ObligationSourced SourcedSource]) {owedPartChanges = map StorePath records}
      let given = emptyFulfilment {fulfilmentSources = Just (SourcesFulfilment (Just [StoreSource (StorePath "/given/all") (Just (fetchedFrom "all")) Nothing]) Map.empty "This is all of it.")}
      let inputs =
            noInputs
              { fulfilInputsChanges =
                  Map.fromList
                    [ record "/r/patched" (Just []) ContentsChangeDiffed ["--- a/a.c\n+++ b/a.c\n", "--- a/b.cabal\n+++ b/b.cabal\n"],
                      record "/r/edited" (Just ["b.cabal"]) ContentsChangeDiffed ["--- a/a.c\n+++ b/a.c\n", "--- a/b.cabal\n+++ b/b.cabal\n"],
                      record "/r/unknown" Nothing ContentsChangeDiffed ["--- a/a.c\n+++ b/a.c\n", "--- a/b.cabal\n+++ b/b.cabal\n"],
                      record "/r/binary" (Just ["b.cabal"]) ContentsChangeIncomparable ["--- a/a.c\n+++ b/a.c\n", "Binary files a/b.cabal and b/b.cabal differ\n"],
                      record "/r/binary-patched" (Just ["a.c"]) ContentsChangeIncomparable ["--- a/a.c\n+++ b/a.c\n", "Binary files a/b.cabal and b/b.cabal differ\n"],
                      record "/r/binary-mode" (Just ["b.cabal"]) ContentsChangeIncomparable ["--- a/a.c\n+++ b/a.c\n", "diff --git a/b.cabal b/b.cabal\nold mode 100644\nnew mode 100755\nBinary files a/b.cabal and b/b.cabal differ\n"]
                    ]
              }
      fulfil
        (Obligations [changedPart name [path] | (name, path) <- [("patched", "/r/patched"), ("edited", "/r/edited"), ("unknown", "/r/unknown"), ("binary-patched", "/r/binary-patched")]])
        emptyFulfilments
        inputs
        `shouldBe` Right
          noLicenses
            { licensesShipped =
                [ Part "binary-patched" PartKindHaskell [LicenseNameMPL2] Nothing [] [Source "binary-patched" (fetchedFrom "binary-patched"), Source "/r/binary-patched" (SourceOriginEdits "--- a/a.c\n+++ b/a.c\n")] Nothing,
                  Part "edited" PartKindHaskell [LicenseNameMPL2] Nothing [] [Source "edited" (fetchedFrom "edited"), Source "/r/edited" (SourceOriginEdits "--- a/b.cabal\n+++ b/b.cabal\n")] Nothing,
                  Part "patched" PartKindHaskell [LicenseNameMPL2] Nothing [] [Source "patched" (fetchedFrom "patched")] Nothing,
                  Part "unknown" PartKindHaskell [LicenseNameMPL2] Nothing [] [Source "unknown" (fetchedFrom "unknown"), Source "/r/unknown" (SourceOriginEdits "--- a/a.c\n+++ b/a.c\n--- a/b.cabal\n+++ b/b.cabal\n")] Nothing
                ]
            }
      fulfil
        (Obligations [changedPart "binary" ["/r/binary"], changedPart "binary-mode" ["/r/binary-mode"], changedPart "given" ["/r/binary"]])
        emptyFulfilments {fulfilmentsParts = Map.singleton "given" given}
        inputs
        `shouldBe` Left [FulfilProblemEditsUnshown "binary" ["b.cabal"], FulfilProblemEditsUnshown "binary-mode" ["b.cabal"]]

    it "asks for the date of the changes where a license asks for it and none is given, and for a record of them where none was read" $
      fulfil
        ( Obligations
            [ (owing "undated" SectionStatic [LicenseNameMIT] [])
                { owedPartOwedTo = Map.singleton "recipients" [ObligationShown ShownChangesDated],
                  owedPartChanges = [StorePath "/r/a"]
                },
              (owing "unrecorded" SectionStatic [LicenseNameMIT] [])
                { owedPartOwedTo = Map.singleton "recipients" [ObligationShown ShownChangesMarked],
                  owedPartChanges = [StorePath "/r/gone"]
                },
              (owing "unrecorded-anywhere" SectionStatic [LicenseNameMIT] [])
                { owedPartOwedTo = Map.singleton "recipients" [ObligationShown ShownChangesMarked]
                }
            ]
        )
        emptyFulfilments
        noInputs
          { fulfilInputsChanges =
              Map.singleton
                (StorePath "/r/a")
                RecordedChanges
                  { recordedChangesRecord =
                      ChangesRecord
                        { changesRecordPatches = Just [],
                          changesRecordFiles =
                            [ ChangedFile
                                { changedFilePath = "a.c",
                                  changedFileContents = ContentsChangeDiffed
                                }
                            ],
                          changesRecordEditedFiles = Just ["a.c"],
                          changesRecordSourceSubdir = Nothing
                        },
                    recordedChangesDiffs = ["diff"]
                  }
          }
        `shouldBe` Left
          [ FulfilProblemNoChangesDate "undated",
            FulfilProblemChangesUnrecorded "unrecorded",
            FulfilProblemChangesUnrecorded "unrecorded-anywhere"
          ]

    it "keeps where the notice of code is that only one of several parts of a name vendors" $
      fulfil
        ( Obligations
            [ (owing "z" SectionStatic [LicenseNameMIT] [ObligationShown ShownNotice]) {owedPartVendored = [OwedVendored "v" [LicenseNameMIT] [] (Map.singleton "recipients" [ObligationShown ShownNotice])]},
              (owing "z" SectionDynamic [LicenseNameMIT] [ObligationShown ShownNotice]) {owedPartVersion = "2"}
            ]
        )
        emptyFulfilments {fulfilmentsParts = Map.fromList [("z", emptyFulfilment {fulfilmentVendored = Map.fromList [("v", emptyVendoredFulfilment {vendoredFulfilmentInPartLicenseFiles = VendoredNoticeInPartLicenseFiles})]})]}
        noInputs {fulfilInputsSources = Map.fromList [(StorePath "/src/z", source [("LICENSE", "mit")] [])]}
        `shouldBe` Right
          noLicenses
            { licensesStatic = [Part "z" PartKindHaskell [LicenseNameMIT] (Just "mit") [VendoredPart "v" [LicenseNameMIT] Nothing] [] Nothing],
              licensesDynamic = [Part "z" PartKindHaskell [LicenseNameMIT] (Just "mit") [] [] Nothing]
            }

  describe "otherChoiceFiles" $ do
    it "takes the files named only for licenses of the choice a part is not used under" $
      otherChoiceFiles
        ((owing "a" SectionStatic [LicenseNameMIT] []) {owedPartChosenFrom = Just (ExpressionOr (ExpressionLeaf LicenseNameMIT) (ExpressionLeaf LicenseNameApache2 :| []))})
        ["LICENSE", "LICENSE-APACHE", "LICENSE-GPL", "LICENSE-MIT", "README", "UNLICENSE"]
        `shouldBe` ["LICENSE-APACHE"]

    it "takes none where a part's licenses left no choice" $
      otherChoiceFiles (owing "a" SectionStatic [LicenseNameMIT] []) ["LICENSE-APACHE", "LICENSE-MIT"]
        `shouldBe` []

  describe "filesNamedForChosen" $
    it "takes the license files that are not excluded where each is named for a license a part is used under and each of those has one, only where its licenses left a choice" $
      let mitOrApache = ExpressionOr (ExpressionLeaf LicenseNameMIT) (ExpressionLeaf LicenseNameApache2 :| [])
          chosen :: [LicenseName] -> OwedPart
          chosen licenses = (owing "a" SectionStatic licenses []) {owedPartChosenFrom = Just mitOrApache}
       in [ filesNamedForChosen (chosen [LicenseNameMIT]) [] ["LICENSE-MIT", "README"],
            filesNamedForChosen (chosen [LicenseNameMIT]) ["LICENSE"] ["LICENSE", "LICENSE-MIT"],
            filesNamedForChosen (chosen [LicenseNameMIT]) [] ["LICENSE", "LICENSE-MIT"],
            filesNamedForChosen (chosen [LicenseNameMIT, LicenseNameApache2]) [] ["LICENSE-MIT"],
            filesNamedForChosen (chosen [LicenseNameMIT]) [] ["README"],
            filesNamedForChosen (owing "a" SectionStatic [LicenseNameMIT] []) [] ["LICENSE-MIT"]
          ]
            `shouldBe` [Just ["LICENSE-MIT"], Just ["LICENSE-MIT"], Nothing, Nothing, Nothing, Nothing]

  describe "sourcesPointedAt" $ do
    let sources :: Maybe [StoreSource] -> Fulfilment
        sources given = emptyFulfilment {fulfilmentSources = Just (SourcesFulfilment given Map.empty "Its src is all of it.")}
    let saying :: Maybe [StoreSource] -> [(SourceName, SourceOrigin)] -> Fulfilment
        saying given origins = emptyFulfilment {fulfilmentSources = Just (SourcesFulfilment given (Map.fromList origins) "Its sources are fetched from these.")}
    let fetched =
          SourceOriginFetched
            Fetched
              { fetchedUrls = SourceUrl "https://example.org/s-1.tar.gz" :| [],
                fetchedHash = Just (SourceHash "sha256-AAAA"),
                fetchedSubpath = Nothing,
                fetchedPostFetch = Nothing
              }
    let owingSource = owing "a" SectionShipped [LicenseNameGPL3Only] [ObligationSourced SourcedSource]
    let owingNone = owing "a" SectionShipped [LicenseNameMIT] [ObligationShown ShownNotice]
    it "gives no sources for a part that owes none, and reports the user's entry that gives them as stale" $
      [ sourcesPointedAt Map.empty Map.empty (emptyFulfilment, emptyFulfilment) owingNone,
        sourcesPointedAt Map.empty Map.empty (sources (Just [StoreSource (StorePath "/nix/store/h-s") Nothing Nothing]), emptyFulfilment) owingNone,
        sourcesPointedAt Map.empty Map.empty (sources (Just [StoreSource (StorePath "/nix/store/h-s") Nothing Nothing]), sources (Just [StoreSource (StorePath "/nix/store/h-s") Nothing Nothing])) owingNone,
        sourcesPointedAt Map.empty Map.empty (saying Nothing [("a", fetched)], saying Nothing [("a", fetched)]) owingNone
      ]
        `shouldBe` [Right [], Right [], Left [FulfilProblemSourcesUnneeded "a"], Left [FulfilProblemSourcesUnneeded "a"]]

    it "points at where the sources a fulfilment gives can be fetched, by their names rather than their store paths, and refuses one that gives none" $
      [ sourcesPointedAt Map.empty Map.empty (sources (Just [StoreSource (StorePath "/nix/store/h-s-1.tar.gz") (Just fetched) Nothing, StoreSource (StorePath "/nix/store/h-mine") (Just (fetchedFrom "mine")) Nothing]), emptyFulfilment) owingSource,
        sourcesPointedAt Map.empty Map.empty (sources (Just []), sources (Just [])) owingSource
      ]
        `shouldBe` [ Right [Source "s-1.tar.gz" fetched, Source "mine" (fetchedFrom "mine")],
                     Left [FulfilProblemNoSource SectionShipped "a"]
                   ]

    it "points at what nixpkgs builds a part from, where no fulfilment gives sources, but reports the user's entry that only says why that is all of it as stale" $
      let owingFetched = owingSource {owedPartSources = [StoreSource (StorePath "/nix/store/h-a-1.tar.gz") (Just fetched) Nothing]}
       in [ sourcesPointedAt Map.empty Map.empty (emptyFulfilment, emptyFulfilment) owingFetched,
            sourcesPointedAt Map.empty Map.empty (sources Nothing, emptyFulfilment) owingFetched,
            sourcesPointedAt Map.empty Map.empty (sources Nothing, sources Nothing) owingFetched,
            sourcesPointedAt Map.empty Map.empty (sources Nothing, sources Nothing) owingSource {owedPartSources = []}
          ]
            `shouldBe` [ Right [Source "a-1.tar.gz" fetched],
                         Right [Source "a-1.tar.gz" fetched],
                         Left [FulfilProblemSourcesAssumed "a"],
                         Left [FulfilProblemNoSource SectionShipped "a"]
                       ]

    it "points at a source inside the output of a derivation where that derivation's .drv file says it can be fetched, by its store path, whether nixpkgs builds the part from it or a fulfilment gives it" $
      let inTree = [StoreSource (StorePath "/nix/store/h-tree/a") Nothing Nothing]
          origins = Map.singleton (StorePath "/nix/store/h-tree/a") fetched
       in [ sourcesPointedAt origins Map.empty (emptyFulfilment, emptyFulfilment) owingSource {owedPartSources = inTree},
            sourcesPointedAt origins Map.empty (sources (Just inTree), emptyFulfilment) owingSource,
            sourcesPointedAt origins Map.empty (saying Nothing [("b", fetched)], emptyFulfilment) owingSource {owedPartSources = inTree}
          ]
            `shouldBe` [Right [Source "tree/a" fetched], Right [Source "tree/a" fetched], Right [Source "tree/a" fetched]]

    it "refuses each source that no one says where to fetch from, but points at one where an entry of the user's or licensure's says, by its name" $
      let owingUnfetched = owingSource {owedPartSources = [StoreSource (StorePath "/nix/store/h-a-sdist/a-1.tar.gz") Nothing Nothing, StoreSource (StorePath "/nix/store/h-a.patch") Nothing Nothing]}
       in [ sourcesPointedAt Map.empty Map.empty (emptyFulfilment, emptyFulfilment) owingUnfetched,
            sourcesPointedAt Map.empty Map.empty (saying Nothing [("a-sdist/a-1.tar.gz", fetched)], saying Nothing [("a-sdist/a-1.tar.gz", fetched)]) owingUnfetched,
            sourcesPointedAt Map.empty Map.empty (saying Nothing [("a-sdist/a-1.tar.gz", fetched), ("a.patch", fetchedFrom "a.patch")], emptyFulfilment) owingUnfetched,
            sourcesPointedAt Map.empty Map.empty (saying (Just [StoreSource (StorePath "/given/mine") Nothing Nothing]) [("/given/mine", fetched)], saying (Just [StoreSource (StorePath "/given/mine") Nothing Nothing]) [("/given/mine", fetched)]) owingUnfetched
          ]
            `shouldBe` [ Left [FulfilProblemNoOrigin "a" "a-sdist/a-1.tar.gz", FulfilProblemNoOrigin "a" "a.patch"],
                         Left [FulfilProblemNoOrigin "a" "a.patch"],
                         Right [Source "a-sdist/a-1.tar.gz" fetched, Source "a.patch" (fetchedFrom "a.patch")],
                         Right [Source "/given/mine" fetched]
                       ]

    it "reports where an entry of the user's says a source can be fetched from that licensure knows, or that the part does not have, as stale, but not where licensure's own entry does" $
      [ sourcesPointedAt Map.empty Map.empty (saying Nothing [("a", fetched), ("b", fetched)], saying Nothing [("a", fetched), ("b", fetched)]) owingSource,
        sourcesPointedAt Map.empty Map.empty (saying Nothing [("a", fetched), ("b", fetched)], emptyFulfilment) owingSource
      ]
        `shouldBe` [ Left [FulfilProblemOriginKnown "a" "a", FulfilProblemOriginOfNoSource "a" "b" ["a"]],
                     Right [Source "a" (fetchedFrom "a")]
                   ]

    it "gives what nixpkgs builds a part from with the edits its build made without a patch, where licensure knows that is all of it" $
      let edited =
            RecordedChanges
              { recordedChangesRecord =
                  ChangesRecord
                    { changesRecordPatches = Just [],
                      changesRecordFiles =
                        [ ChangedFile
                            { changedFilePath = "a.c",
                              changedFileContents = ContentsChangeDiffed
                            }
                        ],
                      changesRecordEditedFiles = Just ["a.c"],
                      changesRecordSourceSubdir = Nothing
                    },
                recordedChangesDiffs = ["diff"]
              }
       in sourcesPointedAt Map.empty (Map.singleton (StorePath "/nix/store/h-a-changes") edited) (sources Nothing, emptyFulfilment) owingSource {owedPartChanges = [StorePath "/nix/store/h-a-changes"]}
            `shouldBe` Right [Source "a" (fetchedFrom "a"), Source "a-changes" (SourceOriginEdits "diff")]

  describe "builtFromSources" $ do
    let recorded :: ContentsChange -> Maybe [ChangedPath] -> RecordedChanges
        recorded contents edited =
          RecordedChanges
            { recordedChangesRecord =
                ChangesRecord
                  { changesRecordPatches = Just [],
                    changesRecordFiles =
                      [ ChangedFile
                          { changedFilePath = "a.c",
                            changedFileContents = contents
                          }
                      ],
                    changesRecordEditedFiles = edited,
                    changesRecordSourceSubdir = Nothing
                  },
              recordedChangesDiffs = ["diff"]
            }
    it "gives what nixpkgs builds a part from with the edits of each record of changes made without a patch, and refuses where it names nothing" $
      [ builtFromSources Map.empty Map.empty (owing "a" SectionShipped [] []),
        builtFromSources Map.empty Map.empty (owing "a" SectionDynamic [] []) {owedPartSources = []},
        builtFromSources
          Map.empty
          (Map.fromList [(StorePath "/nix/store/h-edited", recorded ContentsChangeDiffed Nothing), (StorePath "/nix/store/h-patched", recorded ContentsChangeDiffed (Just []))])
          (owing "a" SectionShipped [] []) {owedPartChanges = [StorePath "/nix/store/h-edited", StorePath "/nix/store/h-patched", StorePath "/nix/store/h-unread"]},
        builtFromSources Map.empty Map.empty (owing "a" SectionShipped [] []) {owedPartSources = [StoreSource (StorePath "/nix/store/h-mine") Nothing Nothing]}
      ]
        `shouldBe` [ Right [SourceFound "a" (Just (fetchedFrom "a"))],
                     Left [FulfilProblemNoSource SectionDynamic "a"],
                     Right [SourceFound "a" (Just (fetchedFrom "a")), SourceFound "edited" (Just (SourceOriginEdits "diff"))],
                     Right [SourceFound "mine" Nothing]
                   ]

    it "gives as the edits of a record the diffs of only the files the build edited, each in turn" $
      let record =
            RecordedChanges
              { recordedChangesRecord =
                  ChangesRecord
                    { changesRecordPatches = Just ["fix.patch"],
                      changesRecordFiles =
                        [ ChangedFile "a.c" ContentsChangeDiffed,
                          ChangedFile "b.c" ContentsChangeDiffed,
                          ChangedFile "c.c" ContentsChangeDiffed
                        ],
                      changesRecordEditedFiles = Just ["a.c", "c.c"],
                      changesRecordSourceSubdir = Nothing
                    },
                recordedChangesDiffs = ["a diff\n", "b diff\n", "c diff\n"]
              }
       in builtFromSources Map.empty (Map.singleton (StorePath "/nix/store/h-edited") record) (owing "a" SectionShipped [] []) {owedPartChanges = [StorePath "/nix/store/h-edited"]}
            `shouldBe` Right [SourceFound "a" (Just (fetchedFrom "a")), SourceFound "edited" (Just (SourceOriginEdits "a diff\nc diff\n"))]

    it "refuses a part whose build made a change without a patch that its record cannot show" $
      builtFromSources Map.empty (Map.singleton (StorePath "/nix/store/h-edited") (recorded ContentsChangeIncomparable (Just ["a.c"]))) (owing "a" SectionShipped [] []) {owedPartChanges = [StorePath "/nix/store/h-edited"]}
        `shouldBe` Left [FulfilProblemEditsUnshown "a" ["a.c"]]

    it "refuses a part whose build made a change without a patch whose diff is not UTF-8" $
      builtFromSources Map.empty (Map.singleton (StorePath "/nix/store/h-edited") (recorded ContentsChangeDiffed (Just ["a.c"])) {recordedChangesDiffs = ["\xff\n"]}) (owing "a" SectionShipped [] []) {owedPartChanges = [StorePath "/nix/store/h-edited"]}
        `shouldBe` Left [FulfilProblemEditsUnshown "a" ["a.c"]]

  describe "pointedAt" $
    it "points at each source where licensure knows it can be fetched from, or else where the fulfilment in effect says, refusing those neither says, and reports what the user says that gives no source a place as stale" $
      let found = [SourceFound "known" (Just (fetchedFrom "known")), SourceFound "said" Nothing, SourceFound "unsaid" Nothing]
       in [ pointedAt "a" (Map.fromList [("said", fetchedFrom "said")]) Map.empty (take 2 found),
            pointedAt "a" (Map.fromList [("said", fetchedFrom "said"), ("known", fetchedFrom "elsewhere")]) Map.empty (take 2 found),
            pointedAt "a" Map.empty Map.empty found,
            pointedAt "a" (Map.fromList [("said", fetchedFrom "said")]) (Map.fromList [("said", fetchedFrom "said"), ("known", fetchedFrom "elsewhere"), ("none", fetchedFrom "none")]) found
          ]
            `shouldBe` [ Right [Source "known" (fetchedFrom "known"), Source "said" (fetchedFrom "said")],
                         Right [Source "known" (fetchedFrom "known"), Source "said" (fetchedFrom "said")],
                         Left [FulfilProblemNoOrigin "a" "said", FulfilProblemNoOrigin "a" "unsaid"],
                         Left [FulfilProblemNoOrigin "a" "unsaid", FulfilProblemOriginKnown "a" "known", FulfilProblemOriginOfNoSource "a" "none" ["known", "said", "unsaid"]]
                       ]

  describe "storePathSourceName" $
    it "names a source by its store path after the hash, with the path inside it, or by its whole path outside the store" $
      map
        (storePathSourceName . StorePath)
        ["/nix/store/h-glibc-2.42.tar.xz", "/nix/store/h-source/lib/amazonka-core", "/elsewhere/h-x"]
        `shouldBe` ["glibc-2.42.tar.xz", "source/lib/amazonka-core", "/elsewhere/h-x"]

  describe "overridesLicenses" $
    it "takes only an override of its licenses to replace the licenses of a part" $
      filter
        overridesLicenses
        [ OverriddenWhatLicenses,
          OverriddenWhatChoice,
          OverriddenWhatCSources,
          OverriddenWhatVendored,
          OverriddenWhatUse,
          OverriddenWhatForm,
          OverriddenWhatOpaque,
          OverriddenWhatObligationsNotice,
          OverriddenWhatObligationsSource,
          OverriddenWhatObligationsNetworkSource
        ]
        `shouldBe` [OverriddenWhatLicenses]

  describe "summariseChanges" $ do
    let record :: Maybe [Text] -> [ChangedPath] -> Maybe [ChangedPath] -> ChangesRecord
        record patches files editedFiles =
          ChangesRecord
            { changesRecordPatches = patches,
              changesRecordFiles =
                [ ChangedFile
                    { changedFilePath = file,
                      changedFileContents = ContentsChangeDiffed
                    }
                | file <- files
                ],
              changesRecordEditedFiles = editedFiles,
              changesRecordSourceSubdir = Nothing
            }
    it "names the patches and the files edited without one" $
      pureGoldenTextFile "test_resources/fulfil/summarise-changes/patches-and-edits.txt" $
        summariseChanges (record (Just ["a.patch", "b.patch"]) ["a.c", "b.c", "c.c"] (Just ["b.c", "c.c"]))

    it "names only the patches where nothing else edited a file" $
      pureGoldenTextFile "test_resources/fulfil/summarise-changes/only-patches.txt" $
        summariseChanges (record (Just ["a.patch"]) ["a.c"] (Just []))

    it "names only the files edited where there are no patches" $
      pureGoldenTextFile "test_resources/fulfil/summarise-changes/only-edits.txt" $
        summariseChanges (record (Just []) ["a.c"] (Just ["a.c"]))

    it "names every file changed where which a patch changed is not known, after the patches" $
      pureGoldenTextFile "test_resources/fulfil/summarise-changes/patches-and-unknown-edits.txt" $
        summariseChanges (record (Just ["a.patch"]) ["a.c", "b.c"] Nothing)

    it "names every file changed where which a patch changed is not known, with no patches recorded" $
      pureGoldenTextFile "test_resources/fulfil/summarise-changes/unknown-patches.txt" $
        summariseChanges (record Nothing ["a.c"] Nothing)

  describe "fulfilmentSaysInstead" $
    it "takes a fulfilment to say instead what another says only where it says that too" $
      let saying :: [Fulfilment]
          saying =
            [ emptyFulfilment {fulfilmentText = Just (StorePath "/nix/store/h-LICENSE")},
              emptyFulfilment {fulfilmentSources = Just (SourcesFulfilment Nothing Map.empty "Its src is all of it.")},
              emptyFulfilment {fulfilmentVendored = Map.singleton "v" emptyVendoredFulfilment}
            ]
       in [fulfilmentSaysInstead over under | under <- saying, over <- [emptyFulfilment, under]]
            `shouldBe` concat (replicate 3 [False, True])

  describe "renderFulfilProblem" $
    -- [check:tag GoldenFulfilProblems]
    -- Mutation is off for the code that refers to this, because this
    -- says what to do about every problem.
    -- Keep it covering every case when that code changes, or turn mutation
    -- back on there.
    it "says what to do about every problem" $
      pureGoldenStringFile "test_resources/fulfil-problems.txt" $
        unlines $
          map
            renderFulfilProblem
            [ FulfilProblemTextMissing "a" (StorePath "/nix/store/h-LICENSE"),
              FulfilProblemNoSource SectionDynamic "a",
              FulfilProblemNoSource SectionShipped "a",
              FulfilProblemVendoredFileMissing "a" "v" [relfile|v/LICENSE|],
              FulfilProblemNoNoticeComment "a" "v" [relfile|v.c|],
              FulfilProblemUnknownSpdxText "a" "v" (LicenseNameOther "NOT-SPDX"),
              FulfilProblemAmbiguous "a" ["LICENSE", "COPYING"],
              FulfilProblemChoiceUnneeded "a",
              FulfilProblemChoiceMissing "a" "NOTICE" ["LICENSE", "COPYING"],
              FulfilProblemStale "a",
              FulfilProblemOverriddenInActs "a",
              FulfilProblemStaleVendored "a" "v",
              FulfilProblemNoNotice "a",
              FulfilProblemNoVendoredNotice "a" "v",
              FulfilProblemNoPartTextForVendored "a" "v",
              FulfilProblemNotUtf8 "a" "LICENSE",
              FulfilProblemChoiceNeeded "a" ["LICENSE"],
              FulfilProblemUnchosen "a" "COPYING",
              FulfilProblemExcludedMissing "a" "COPYING",
              FulfilProblemSourcesAssumed "a",
              FulfilProblemSourcesUnneeded "a",
              FulfilProblemNoOrigin "a" "a-sdist/a-1.tar.gz",
              FulfilProblemOriginKnown "a" "a-1.tar.gz",
              FulfilProblemOriginOfNoSource "a" "b-1.tar.gz" ["a-1.tar.gz", "a.patch"],
              FulfilProblemChangesUnrecorded "a",
              FulfilProblemNoChangesDate "a",
              FulfilProblemEditsUnshown "a" ["b.cabal", "a.c"],
              FulfilProblemDiffUnshown "a" ["b.cabal", "a.c"],
              FulfilProblemActsDiffer "a" ["machines", "release"],
              FulfilProblemInActParts "release" (FulfilProblemStale "a")
            ]
