{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

-- | Checks what licensure made of the small packages of nix/e2e, as nix
-- built it: what each owes and what its licenses page lists.
-- It reads where nix put those from the environment, because sydtest takes
-- the command line.
module Licensure.E2ECheck (runE2ECheck) where

import Autodocodec (HasCodec, eitherDecodeJSONViaCodec)
import qualified Data.ByteString.Lazy as LB
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as Map
import qualified Data.Text as Text
import Data.Time.Format.ISO8601 (iso8601ParseM)
import Licensure
import Licensure.License (Form (..), Obligation (..))
import Licensure.Obligations
import Path
import Path.IO (resolveDir')
import System.Environment (getEnv)
import Test.Syd

runE2ECheck :: IO ()
runE2ECheck = do
  resultsDir <- getEnv "LICENSURE_E2E_RESULTS" >>= resolveDir'
  modificationDate <- getEnv "LICENSURE_E2E_MODIFICATION_DATE" >>= iso8601ParseM
  sydTest (spec resultsDir (ChangesDate modificationDate))

spec :: Path Abs Dir -> ChangesDate -> Spec
spec resultsDir modificationDate = do
  let obligationsAt :: Path Rel File -> IO [OwedPart]
      obligationsAt file = unObligations <$> readResult (resultsDir </> file)
  let licensesAt :: Path Rel File -> IO Licenses
      licensesAt file = do
        result <- readLicenses (resultsDir </> file)
        case result of
          Left err -> expectationFailure (renderReadLicensesError err)
          Right licenses -> pure licenses

  describe "sections" $ do
    it "lists each part in the section of how it is used" $ do
      licenses <- licensesAt [relfile|sections/licenses.json|]
      ( map partName (licensesStatic licenses),
        map partName (licensesDynamic licenses),
        "tool" `elem` map partName (licensesShipped licenses)
        )
        `shouldBe` (["gcc", "libstatic"], ["glibc", "libdynamic"], True)

    it "lists the sources of a part shipped under the GPL" $ do
      licenses <- licensesAt [relfile|sections/licenses.json|]
      [null (partSources part) | part <- licensesShipped licenses, partName part == "tool"] `shouldBe` [False]

    it "lists the license text of a part compiled in" $ do
      licenses <- licensesAt [relfile|sections/licenses.json|]
      [fmap (Text.isPrefixOf "Copyright (c) 2026 Static Author") (partText part) | part <- licensesStatic licenses, partName part == "libstatic"] `shouldBe` [Just True]

    it "lists nothing of ours" $ do
      parts <- obligationsAt [relfile|sections/obligations.json|]
      [name | part <- parts, name <- owedPartName part : map owedVendoredName (owedPartVendored part), name == "app"] `shouldBe` []

    it "says where licensure knows better than nixpkgs" $ do
      parts <- obligationsAt [relfile|sections/obligations.json|]
      [map overriddenWhat (owedPartOverridden part) | part <- parts, owedPartName part == "xgcc"] `shouldBe` [["licenses", "vendored", "use"]]

  it "finds what the program a wrapper script runs loads and compiles in, as though that program were distributed" $ do
    parts <- obligationsAt [relfile|wrapper/obligations.json|]
    [(owedPartName part, owedPartUse part) | part <- parts, owedPartName part `elem` ["libdynamic", "libstatic"]]
      `shouldBe` [("libstatic", SectionStatic), ("libdynamic", SectionDynamic)]

  it "takes Perl's own terms to let the recipient choose either license" $ do
    parts <- obligationsAt [relfile|perl-terms/obligations.json|]
    [(owedPartLicenses part, owedPartChosenFrom part) | part <- parts, owedPartName part == "tool"]
      `shouldBe` [([LicenseNameArtistic1], Just (ExpressionOr (ExpressionLeaf LicenseNameArtistic1) (ExpressionLeaf LicenseNameGPL1OrLater :| [])))]

  it "looks for the license files of a package found both as what is linked against and as a tool" $ do
    licenses <- licensesAt [relfile|linked-and-tool/licenses.json|]
    [fmap (Text.isPrefixOf "libdynamic is free software") (partText part) | part <- licensesDynamic licenses, partName part == "libdynamic"] `shouldBe` [Just True]

  describe "modified-by-hooks" $ do
    it "takes a part whose patch phase edits its source without a patch to be modified" $ do
      parts <- obligationsAt [relfile|modified-by-hooks/edited.json|]
      [Map.toList (owedPartOwedTo part) | part <- parts, owedPartName part == "tool"]
        `shouldBe` [ [ ( "recipients",
                         [ ObligationNotice,
                           ObligationSource,
                           ObligationChangesMarked,
                           ObligationChangesDated,
                           ObligationNoFurtherRestrictions,
                           ObligationNoConflictingObligations,
                           ObligationRuntimeNotices,
                           ObligationChangesLicensed,
                           ObligationBuildScripts
                         ]
                       )
                     ]
                   ]

    it "takes a part whose patch phase hooks change no file to be unmodified" $ do
      parts <- obligationsAt [relfile|modified-by-hooks/idle.json|]
      [Map.toList (owedPartOwedTo part) | part <- parts, owedPartName part == "tool"]
        `shouldBe` [[("recipients", [ObligationNotice, ObligationSource, ObligationNoFurtherRestrictions, ObligationNoConflictingObligations, ObligationBuildScripts])]]

  describe "changes-listed" $ do
    it "lists the date of the changes made to a part under the GPL 3, and nothing else of them" $ do
      licenses <- licensesAt [relfile|changes-listed/gpl.json|]
      [partChanges part | part <- licensesShipped licenses, partName part == "tool"]
        `shouldBe` [ Just
                       Changes
                         { changesDate = Just modificationDate,
                           changesFiles = Nothing,
                           changesDiff = Nothing,
                           changesSummary = Nothing
                         }
                   ]

    it "lists the files changed in a part under Apache 2.0, and nothing else of them" $ do
      licenses <- licensesAt [relfile|changes-listed/apache.json|]
      [partChanges part | part <- licensesShipped licenses, partName part == "tool"]
        `shouldBe` [ Just
                       Changes
                         { changesDate = Nothing,
                           changesFiles = Just ["tool.c"],
                           changesDiff = Nothing,
                           changesSummary = Nothing
                         }
                   ]

  describe "edited-after-build" $ do
    it "takes a script that the fixup phase edits after it is built to be modified" $ do
      parts <- obligationsAt [relfile|edited-after-build/obligations.json|]
      [Map.toList (owedPartOwedTo part) | part <- parts, owedPartName part == "greet"]
        `shouldBe` [ [ ( "recipients",
                         [ ObligationNotice,
                           ObligationChangesMarked,
                           ObligationChangesDated,
                           ObligationNoFurtherRestrictions,
                           ObligationNoConflictingObligations,
                           ObligationRuntimeNotices,
                           ObligationChangesLicensed
                         ]
                       )
                     ]
                   ]

    it "lists the files the fixup phase edits as it installs them" $ do
      licenses <- licensesAt [relfile|edited-after-build/licenses.json|]
      [partChanges part | part <- licensesShipped licenses, partName part == "greet"]
        `shouldBe` [ Just
                       Changes
                         { changesDate = Nothing,
                           changesFiles = Just ["$out/bin/greet"],
                           changesDiff = Nothing,
                           changesSummary = Nothing
                         }
                   ]

  it "lists nothing that an override says is not used" $ do
    parts <- obligationsAt [relfile|use/obligations.json|]
    [owedPartName part | part <- parts, owedPartName part == "tool"] `shouldBe` []

  describe "haskell" $ do
    it "lists exactly the boot libraries of GHC that a Haskell program links, and not GHC itself" $ do
      parts <- obligationsAt [relfile|haskell/obligations.json|]
      [(owedPartName part, owedPartUse part) | part <- parts, owedPartName part `elem` ["containers", "haskeline", "ghc"]]
        `shouldBe` [("containers", SectionStatic)]

    it "has a program of ours owe what its own license asks" $ do
      parts <- obligationsAt [relfile|haskell/obligations.json|]
      [(owedPartUse part, owedPartLicenses part, any (elem ObligationNotice) (owedPartOwedTo part)) | part <- parts, owedPartName part == "haskell-app"]
        `shouldBe` [(SectionShipped, [LicenseNameMIT], True)]

  describe "forms" $ do
    it "takes what is shipped as ELF files to be in object form, owing its source under the GPL" $ do
      parts <- obligationsAt [relfile|sections/obligations.json|]
      [(owedPartForm part, Map.toList (owedPartOwedTo part)) | part <- parts, owedPartName part == "tool"]
        `shouldBe` [(FormObject, [("recipients", [ObligationNotice, ObligationSource, ObligationNoFurtherRestrictions, ObligationNoConflictingObligations, ObligationBuildScripts])])]

    it "takes what is shipped as a script to be in source form, owing no source of its own" $ do
      parts <- obligationsAt [relfile|forms/obligations.json|]
      [(owedPartForm part, Map.toList (owedPartOwedTo part)) | part <- parts, owedPartName part == "script-tool"]
        `shouldBe` [(FormSource, [("recipients", [ObligationNotice, ObligationNoFurtherRestrictions, ObligationNoConflictingObligations])])]

  it "loads what a library that the dynamic loader finds only by its file name in the runtime closure needs, and every one of that name" $ do
    parts <- obligationsAt [relfile|closure-fallback-loads/obligations.json|]
    [(owedPartName part, owedPartUse part) | part <- parts, owedPartName part `elem` ["libchained", "libchained-other", "libgpl"]]
      `shouldBe` [("libchained", SectionDynamic), ("libchained-other", SectionDynamic), ("libgpl", SectionDynamic)]

readResult :: (HasCodec a) => Path Abs File -> IO a
readResult file = do
  contents <- LB.readFile (fromAbsFile file)
  case eitherDecodeJSONViaCodec contents of
    Left err -> expectationFailure (unwords [fromAbsFile file, "does not hold what licensure writes:", err])
    Right value -> pure value
