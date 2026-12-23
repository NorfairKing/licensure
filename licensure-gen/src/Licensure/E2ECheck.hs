{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

-- | Checks what licensure made of the small packages of nix/e2e, as nix
-- built it: what each owes and what its licenses page lists, or, for what
-- licensure must refuse, what it says is wrong, which golden files hold.
-- It reads where nix put those, and where the golden files are, from the
-- environment, because sydtest takes the command line.
-- Run it with --golden-start or --golden-reset to write the golden files from
-- what nix built.
module Licensure.E2ECheck (runE2ECheck) where

import Autodocodec (HasCodec, eitherDecodeJSONViaCodec)
import qualified Data.Aeson as JSON
import qualified Data.Aeson.Types as JSON
import qualified Data.ByteString as SB
import qualified Data.ByteString.Lazy as LB
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TE
import Data.Time.Calendar (fromGregorian)
import Data.Time.Format.ISO8601 (iso8601ParseM)
import Licensure
import Licensure.E2EEnvironment (requireEnv)
import Licensure.License (Attested (..), Form (..), Obligation (..), OfProgram (..), Shown (..), Sourced (..))
import Licensure.Manifest (StorePath (..), StoreSource (..))
import Licensure.Obligations
import Licensure.Policy (Claim (..), Setting (..))
import Licensure.Records (ChangedFile (..), ContentsChange (..), Executable (..), ModeChange (..), Record (..), readRecord)
import qualified Licensure.Records.Store as Store
import Licensure.SourcePath (SourcePath (..))
import Path
import Path.IO (doesFileExist, getSymlinkTarget, listDirRecurRel, resolveDir')
import Test.Syd

runE2ECheck :: IO ()
runE2ECheck = do
  resultsDir <- requireEnv "LICENSURE_E2E_RESULTS" >>= resolveDir'
  goldenDir <- requireEnv "LICENSURE_E2E_GOLDEN" >>= resolveDir'
  modificationDate <- requireEnv "LICENSURE_E2E_MODIFICATION_DATE" >>= iso8601ParseM
  nixpkgsRevision <- Revision . Text.pack <$> requireEnv "LICENSURE_E2E_NIXPKGS_REVISION"
  sydTest (spec resultsDir goldenDir (ChangesDate modificationDate) nixpkgsRevision)

spec :: Path Abs Dir -> Path Abs Dir -> ChangesDate -> Revision -> Spec
spec resultsDir goldenDir modificationDate nixpkgsRevision = do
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
        map partName (licensesShipped licenses),
        map partName (licensesEmbedded licenses),
        map partName (licensesServed licenses)
        )
        `shouldBe` (["gcc", "libstatic"], ["glibc", "libdynamic"], ["libidn2", "libunistring", "tool", "xgcc"], [], [])

    it "lists the sources of a part shipped under the GPL" $ do
      licenses <- licensesAt [relfile|sections/licenses.json|]
      [part | part <- licensesShipped licenses, partName part == "tool"]
        `shouldBe` [ Part
                       { partName = "tool",
                         partKind = PartKindOther,
                         partLicenses = [LicenseNameGPL3Only],
                         partText = Just "tool is free software under the GPL 3.\n",
                         partVendored = [],
                         partSources = [Source "tool" (SourceOriginFetched (Fetched (SourceUrl "https://example.org/tool.tar.gz" :| []) (Just (SourceHash "sha256-6RqOp7aEWLctETqvtiFEkEZzo4oTjj9GMY8z4uduIh0=")) Nothing Nothing))],
                         partChanges = Nothing
                       }
                   ]

    it "lists the license text of a part compiled in" $ do
      licenses <- licensesAt [relfile|sections/licenses.json|]
      [part | part <- licensesStatic licenses, partName part == "libstatic"]
        `shouldBe` [ Part
                       { partName = "libstatic",
                         partKind = PartKindOther,
                         partLicenses = [LicenseNameMIT],
                         partText = Just "Copyright (c) 2026 Static Author\n\nPermission is hereby granted, free of charge, to any person obtaining a copy.\n",
                         partVendored = [],
                         partSources = [],
                         partChanges = Nothing
                       }
                   ]

    it "lists nothing of ours" $ do
      parts <- obligationsAt [relfile|sections/obligations.json|]
      [name | part <- parts, name <- unPartName (owedPartName part) : map owedVendoredName (owedPartVendored part), name == "app"] `shouldBe` []

    it "says where licensure knows better than nixpkgs" $ do
      parts <- obligationsAt [relfile|sections/obligations.json|]
      [map overriddenWhat (owedPartOverridden part) | part <- parts, owedPartName part == "xgcc"] `shouldBe` [[OverriddenWhatLicenses, OverriddenWhatVendored, OverriddenWhatUse]]

  describe "pointed-sources" $ do
    it "holds none of the sources its parts owe in the runtime closure of the licenses page" $ do
      parts <- obligationsAt [relfile|pointed-sources/obligations.json|]
      closure <- Text.lines . TE.decodeUtf8Lenient <$> SB.readFile (fromAbsFile (resultsDir </> [relfile|pointed-sources/closure|]))
      let sources = [unStorePath path | part <- parts, path <- map storeSourcePath (owedPartSources part) ++ owedPartChanges part]
      let holdsSource :: Text -> Bool
          holdsSource path = any (\source -> source == path || Text.isPrefixOf (Text.concat [path, "/"]) source) sources
      (null sources, filter holdsSource closure) `shouldBe` (False, [])

    it "points at where a part that owes its source fetched it and its patches from, with their hashes and the script that reverses a patch, and at the file of nixpkgs it is built with" $ do
      licenses <- licensesAt [relfile|pointed-sources/licenses.json|]
      reverting <- TE.decodeUtf8Lenient <$> SB.readFile (fromAbsFile (resultsDir </> [relfile|pointed-sources/reverted-post-fetch|]))
      [partSources part | part <- licensesShipped licenses, partName part == "fetched-tool"]
        `shouldBe` [ [ Source
                         { sourceName = "fetched-tool-source",
                           sourceOrigin =
                             SourceOriginFetched
                               Fetched
                                 { fetchedUrls =
                                     SourceUrl "https://example.org/fetched-tool-3.0.tar.gz"
                                       :| [ SourceUrl "https://hackage.haskell.org/package/fetched-tool-3.0/fetched-tool-3.0.tar.gz",
                                            SourceUrl "mirror://nowhere/fetched-tool-3.0.tar.gz"
                                          ],
                                   fetchedHash = Just (SourceHash "sha256-6RqOp7aEWLctETqvtiFEkEZzo4oTjj9GMY8z4uduIh0="),
                                   fetchedSubpath = Nothing,
                                   fetchedPostFetch = Nothing
                                 }
                         },
                       Source
                         { sourceName = "tool-patched.patch",
                           sourceOrigin =
                             SourceOriginFetched
                               Fetched
                                 { fetchedUrls = SourceUrl "https://example.org/tool-patched.patch" :| [],
                                   fetchedHash = Just (SourceHash "sha256-wKtnGtY+urQH3ZZ6sug2tdXKTHnY6PPn4t56KhoDE00="),
                                   fetchedSubpath = Nothing,
                                   fetchedPostFetch = Nothing
                                 }
                         },
                       Source
                         { sourceName = "tool-reverted.patch",
                           sourceOrigin =
                             SourceOriginFetched
                               Fetched
                                 { fetchedUrls = SourceUrl "https://example.org/tool-reverted.patch" :| [],
                                   fetchedHash = Just (SourceHash "sha256-ZEIepMxnajEXySX4OL2jEMR65Ilayac0udnrM1I2tSc="),
                                   fetchedSubpath = Nothing,
                                   fetchedPostFetch = Just reverting
                                 }
                         },
                       Source
                         { sourceName = "COPYING",
                           sourceOrigin =
                             SourceOriginNixpkgs
                               NixpkgsFile
                                 { nixpkgsFileRevision = nixpkgsRevision,
                                   nixpkgsFilePath = "COPYING"
                                 }
                         }
                     ]
                   ]

    it "points at a source that is a directory of what was fetched as where that was fetched from, with that directory" $ do
      licenses <- licensesAt [relfile|pointed-sources/subpaths.json|]
      [(partName part, partSources part) | part <- licensesShipped licenses, partName part `elem` ["fetched-subpath-tool", "git-root-subpath-tool", "git-root-tool", "git-subpath-tool"]]
        `shouldBe` [ ( "fetched-subpath-tool",
                       [ Source
                           { sourceName = "fetched-tree/sub",
                             sourceOrigin =
                               SourceOriginFetched
                                 Fetched
                                   { fetchedUrls = SourceUrl "https://example.org/fetched-tree-3.0.tar.gz" :| [],
                                     fetchedHash = Just (SourceHash "sha256-HzqCyXHP3RIVnDj8bKV+Txr9uIrkSb4m7mWFrolAkzw="),
                                     fetchedSubpath = Just (SourcePath "sub"),
                                     fetchedPostFetch = Nothing
                                   }
                           }
                       ]
                     ),
                     ( "git-root-subpath-tool",
                       [ Source
                           { sourceName = "git-root-tree/sub",
                             sourceOrigin =
                               SourceOriginGit
                                 GitCheckout
                                   { gitCheckoutRepository = SourceUrl "https://example.org/tree.git",
                                     gitCheckoutRevision = Revision "v3.0",
                                     gitCheckoutHash = Nothing,
                                     gitCheckoutSubpath = Just (SourcePath "lib/sub")
                                   }
                           }
                       ]
                     ),
                     ( "git-root-tool",
                       [ Source
                           { sourceName = "git-root",
                             sourceOrigin =
                               SourceOriginGit
                                 GitCheckout
                                   { gitCheckoutRepository = SourceUrl "https://example.org/tree.git",
                                     gitCheckoutRevision = Revision "v3.0",
                                     gitCheckoutHash = Nothing,
                                     gitCheckoutSubpath = Just (SourcePath "sub")
                                   }
                           }
                       ]
                     ),
                     ( "git-subpath-tool",
                       [ Source
                           { sourceName = "git-tree/sub",
                             sourceOrigin =
                               SourceOriginGit
                                 GitCheckout
                                   { gitCheckoutRepository = SourceUrl "https://example.org/tree.git",
                                     gitCheckoutRevision = Revision "v3.0",
                                     gitCheckoutHash = Just (SourceHash "sha256-HzqCyXHP3RIVnDj8bKV+Txr9uIrkSb4m7mWFrolAkzw="),
                                     gitCheckoutSubpath = Just (SourcePath "sub")
                                   }
                           }
                       ]
                     )
                   ]

    it "points at a source that no one else has where its part's entry says it can be fetched from" $ do
      licenses <- licensesAt [relfile|pointed-sources/declared.json|]
      [partSources part | part <- licensesShipped licenses, partName part == "generated-tool"]
        `shouldBe` [ [ Source
                         { sourceName = "generated-tool-sdist/generated-tool-3.0.tar.gz",
                           sourceOrigin =
                             SourceOriginGit
                               GitCheckout
                                 { gitCheckoutRepository = SourceUrl "https://example.org/generated-tool.git",
                                   gitCheckoutRevision = Revision "v3.0",
                                   gitCheckoutHash = Nothing,
                                   gitCheckoutSubpath = Nothing
                                 }
                         }
                     ]
                   ]

  it "finds what the program a wrapper script runs loads and compiles in, as though that program were distributed" $ do
    parts <- obligationsAt [relfile|wrapper/obligations.json|]
    [(owedPartName part, owedPartUse part) | part <- parts, owedPartName part `elem` ["libdynamic", "libstatic"]]
      `shouldBe` [("libstatic", SectionStatic), ("libdynamic", SectionDynamic)]

  it "ships beside a program of others that an act gives a library under the GPL that only that program loads, owing what a copy of it owes, rather than combining it with what is ours" $ do
    parts <- obligationsAt [relfile|given-program-of-others/obligations.json|]
    [(owedPartName part, owedPartUse part, owedPartForm part, Map.toList (owedPartOwedTo part)) | part <- parts, owedPartName part == "libgpl"]
      `shouldBe` [ ( "libgpl",
                     SectionShipped,
                     FormObject,
                     [ ( "recipients",
                         [ ObligationShown ShownNotice,
                           ObligationSourced SourcedSource,
                           ObligationAttested AttestedNoFurtherRestrictions,
                           ObligationAttested AttestedNoConflictingObligations,
                           ObligationAttested AttestedBuildScripts
                         ]
                       )
                     ]
                   )
                 ]

  it "owes nothing for what an act that hands on only what it gives leaves its recipients to fetch from elsewhere, but combines with what is ours what that loads" $ do
    parts <- obligationsAt [relfile|fetched-elsewhere/obligations.json|]
    ( [name | part <- parts, let name = owedPartName part, name `elem` ["gpl-tool", "libgpl"]],
      [(owedPartUse part, Map.toList (owedPartOwedTo part)) | part <- parts, owedPartName part == "libdynamic"]
      )
      `shouldBe` ( [],
                   [ ( SectionDynamic,
                       [ ( "recipients",
                           [ ObligationOfProgram OfProgramModificationPermitted,
                             ObligationOfProgram OfProgramRuntimeNotices,
                             ObligationOfProgram OfProgramReplaceable,
                             ObligationAttested AttestedNoFurtherRestrictions,
                             ObligationAttested AttestedNoConflictingObligations
                           ]
                         )
                       ]
                     )
                   ]
                 )

  it "lists on the licenses page of an act that hands on only what it gives only what is compiled into what it gives" $ do
    licenses <- licensesAt [relfile|fetched-elsewhere/licenses.json|]
    ( map partName (licensesStatic licenses),
      map partName (licensesDynamic licenses),
      map partName (licensesShipped licenses),
      map partName (licensesEmbedded licenses),
      map partName (licensesServed licenses)
      )
      `shouldBe` (["gcc", "libstatic"], [], [], [], [])

  it "records the changes of what can be a part, before and after it is built, and of no tool that only builds it" $ do
    records <- readResult (resultsDir </> [relfile|walk/records.json|])
    records `shouldBe` (Map.fromList [("app", 2), ("generator", 0), ("libstatic", 2)] :: Map Text Int)

  it "lists the crates compiled into a Rust program of others that a wrapper script runs" $ do
    parts <- obligationsAt [relfile|rust-of-others/obligations.json|]
    [(owedPartName part, owedPartUse part) | part <- parts, owedPartName part == "memchr"]
      `shouldBe` [("memchr", SectionShipped)]

  it "lists rustc, whose standard library a Rust program of others that a wrapper script runs compiles in, as shipped in it and owing its notice" $ do
    parts <- obligationsAt [relfile|rust-of-others/obligations.json|]
    [(owedPartUse part, owedPartForm part, owedPartLicenses part, Map.toList (owedPartOwedTo part)) | part <- parts, owedPartName part == "rustc"]
      `shouldBe` [(SectionShipped, FormObject, [LicenseNameMIT], [("recipients", [ObligationShown ShownNotice])])]

  it "lists the license text of rustc, whose standard library a Rust program of others compiles in, from its source" $ do
    licenses <- licensesAt [relfile|rust-of-others/licenses.json|]
    [ ( partLicenses part,
        Text.isInfixOf "Copyright (c) The Rust Project Contributors\n\nPermission is hereby granted" <$> partText part,
        [(vendoredPartName vendored, isJust (vendoredPartText vendored)) | vendored <- partVendored part]
      )
      | part <- licensesShipped licenses,
        partName part == "rustc"
      ]
      `shouldBe` [ ( [LicenseNameMIT],
                     Just True,
                     [ ("backtrace-rs", True),
                       ("stdarch", True),
                       ("portable-simd", True),
                       ("compiler-builtins", True),
                       ("libm", True),
                       ("addr2line", True),
                       ("adler2", False),
                       ("cfg-if", True),
                       ("foldhash", False),
                       ("gimli", True),
                       ("hashbrown", True),
                       ("libc", True),
                       ("memchr", False),
                       ("miniz_oxide", False),
                       ("object", True),
                       ("rustc-demangle", True)
                     ]
                   )
                 ]

  it "lists the records of what was changed in a crate that a Rust program of others compiles in, where its build edits the crate beside its source" $ do
    parts <- obligationsAt [relfile|cargo-deps-edited/obligations.json|]
    [null (owedPartChanges part) | part <- parts, owedPartName part == "memchr"]
      `shouldBe` [False]

  it "lists the crate that a Rust program vendors as a directory, unchanged" $ do
    parts <- obligationsAt [relfile|cargo-deps-directory/obligations.json|]
    [(owedPartName part, null (owedPartChanges part)) | part <- parts, owedPartName part == "memchr"]
      `shouldBe` [("memchr", True)]

  it "lists a Rust program with no vendored crates whatever form its cargoDeps takes" $ do
    parts <- obligationsAt [relfile|cargo-deps-none/obligations.json|]
    [owedPartName part | part <- parts, owedPartName part == "featured"]
      `shouldBe` ["featured"]

  it "asks cargo about the crates of a Rust program with the features that the flags it passes to cargo build alone turn on" $ do
    metadata <- LB.readFile (fromAbsFile (resultsDir </> [relfile|cargo-features/build-flags/metadata.json|]))
    let packageNames :: JSON.Value -> JSON.Parser [Text]
        packageNames = JSON.withObject "metadata" $ \object -> object JSON..: "packages" >>= mapM (JSON.withObject "package" (JSON..: "name"))
    (JSON.eitherDecode metadata >>= JSON.parseEither packageNames)
      `shouldBe` Right ["extra", "featured"]

  it "takes Perl's own terms to let the recipient choose either license" $ do
    parts <- obligationsAt [relfile|perl-terms/obligations.json|]
    [(owedPartLicenses part, owedPartChosenFrom part) | part <- parts, owedPartName part == "tool"]
      `shouldBe` [([LicenseNameGPL1OrLater], Just (ExpressionOr (ExpressionLeaf LicenseNameArtistic1) (ExpressionLeaf LicenseNameGPL1OrLater :| [])))]

  it "looks for the license files of a package found both as what is linked against and as a tool" $ do
    licenses <- licensesAt [relfile|linked-and-tool/licenses.json|]
    [part | part <- licensesDynamic licenses, partName part == "libdynamic"]
      `shouldBe` [ Part
                     { partName = "libdynamic",
                       partKind = PartKindOther,
                       partLicenses = [LicenseNameLGPL21Only],
                       partText = Just "libdynamic is free software under the LGPL 2.1.\n",
                       partVendored = [],
                       partSources = [Source "libdynamic" (SourceOriginFetched (Fetched (SourceUrl "https://example.org/libdynamic.tar.gz" :| []) (Just (SourceHash "sha256-44tlZAMB4z7EGTl1ud1S5PH+sTaKeKrT3pw82Bcp6FA=")) Nothing Nothing))],
                       partChanges = Nothing
                     }
                 ]

  describe "modified-by-hooks" $ do
    it "names a file the build creates empty, which shows no lines of it" $ do
      diff <- SB.readFile (fromAbsFile (resultsDir </> [relfile|modified-by-hooks/empty-file/diffs/0|]))
      diff `shouldBe` "diff --git a/empty-file b/empty-file\nnew file mode 100644\nindex 0000000..eeeeeee\n"

    it "diffs a file whose name is not ASCII, though the build runs without a locale" $ do
      diff <- TE.decodeUtf8Lenient <$> SB.readFile (fromAbsFile (resultsDir </> [relfile|modified-by-hooks/non-ascii/diffs/0|]))
      diff `shouldBe` "diff --git a/na\239ve.c b/na\239ve.c\nnew file mode 100644\nindex 0000000..eeeeeee\n--- /dev/null\n+++ b/na\239ve.c\n@@ -0,0 +1 @@\n+/* edited */\n"

    it "takes a part whose patch phase edits its source without a patch to be modified" $ do
      parts <- obligationsAt [relfile|modified-by-hooks/edited.json|]
      [Map.toList (owedPartOwedTo part) | part <- parts, owedPartName part == "tool"]
        `shouldBe` [ [ ( "recipients",
                         [ ObligationShown ShownNotice,
                           ObligationShown ShownChangesMarked,
                           ObligationShown ShownChangesDated,
                           ObligationSourced SourcedSource,
                           ObligationOfProgram OfProgramRuntimeNotices,
                           ObligationAttested AttestedNoFurtherRestrictions,
                           ObligationAttested AttestedNoConflictingObligations,
                           ObligationAttested AttestedChangesLicensed,
                           ObligationAttested AttestedBuildScripts
                         ]
                       )
                     ]
                   ]

    it "takes a part whose source a setup hook of what builds it edits to be modified" $ do
      parts <- obligationsAt [relfile|modified-by-hooks/setup-hook.json|]
      [Map.toList (owedPartOwedTo part) | part <- parts, owedPartName part == "tool"]
        `shouldBe` [ [ ( "recipients",
                         [ ObligationShown ShownNotice,
                           ObligationShown ShownChangesMarked,
                           ObligationShown ShownChangesDated,
                           ObligationSourced SourcedSource,
                           ObligationOfProgram OfProgramRuntimeNotices,
                           ObligationAttested AttestedNoFurtherRestrictions,
                           ObligationAttested AttestedNoConflictingObligations,
                           ObligationAttested AttestedChangesLicensed,
                           ObligationAttested AttestedBuildScripts
                         ]
                       )
                     ]
                   ]

    it "takes a part whose patch phase hooks change no file to be unmodified" $ do
      parts <- obligationsAt [relfile|modified-by-hooks/idle.json|]
      [Map.toList (owedPartOwedTo part) | part <- parts, owedPartName part == "tool"]
        `shouldBe` [[("recipients", [ObligationShown ShownNotice, ObligationSourced SourcedSource, ObligationAttested AttestedNoFurtherRestrictions, ObligationAttested AttestedNoConflictingObligations, ObligationAttested AttestedBuildScripts])]]

    -- nixpkgs unpacks the Linux kernel into its dev output, so a record that
    -- kept that output would hold the whole of its source.
    it "records the edit of a source unpacked into an output and renamed, and keeps nothing in that output" $ do
      (record, _) <- readRecord (resultsDir </> [reldir|modified-by-hooks/output-unpacked|])
      (_, kept) <- listDirRecurRel (resultsDir </> [reldir|modified-by-hooks/output-unpacked-dev|])
      (record, kept)
        `shouldBe` ( Record
                       { recordPatches = Just [],
                         recordFiles =
                           [ ChangedFile
                               { changedFilePath = "tool.c",
                                 changedFileContents = ContentsChangeDiffed,
                                 changedFileMode = ModeChangeNone
                               }
                           ],
                         recordEditedFiles = Just ["tool.c"],
                         recordSourceSubdir = Nothing
                       },
                     []
                   )

    it "records the files of a source unpacked into the top of the build itself, and nothing else there" $ do
      (record, _) <- readRecord (resultsDir </> [reldir|modified-by-hooks/flat|])
      record
        `shouldBe` Record
          { recordPatches = Just [],
            recordFiles =
              [ ChangedFile
                  { changedFilePath = "Makefile",
                    changedFileContents = ContentsChangeDiffed,
                    changedFileMode = ModeChangeCreated ExecutableForbidden
                  },
                ChangedFile
                  { changedFilePath = "tool.c",
                    changedFileContents = ContentsChangeDiffed,
                    changedFileMode = ModeChangeNone
                  }
              ],
            recordEditedFiles = Just ["Makefile", "tool.c"],
            recordSourceSubdir = Nothing
          }

    it "records the files of a source by their paths from its top, and the directory below it that a hook after unpacking has the build build" $ do
      (record, _) <- readRecord (resultsDir </> [reldir|modified-by-hooks/nested|])
      record
        `shouldBe` Record
          { recordPatches = Just [],
            recordFiles =
              [ ChangedFile
                  { changedFilePath = "sub/tool.c",
                    changedFileContents = ContentsChangeDiffed,
                    changedFileMode = ModeChangeNone
                  }
              ],
            recordEditedFiles = Just ["sub/tool.c"],
            recordSourceSubdir = Just "sub"
          }

    it "records the edit of a file of a source outside the directory below its top that its sourceRoot names" $ do
      (record, _) <- readRecord (resultsDir </> [reldir|modified-by-hooks/outside|])
      record
        `shouldBe` Record
          { recordPatches = Just [],
            recordFiles =
              [ ChangedFile
                  { changedFilePath = "README",
                    changedFileContents = ContentsChangeDiffed,
                    changedFileMode = ModeChangeNone
                  }
              ],
            recordEditedFiles = Just ["README"],
            recordSourceSubdir = Just "sub"
          }

    it "tells nothing of which edits hooks made where a package has a patch phase of its own" $ do
      (record, _) <- readRecord (resultsDir </> [reldir|modified-by-hooks/own-patch-phase|])
      record
        `shouldBe` Record
          { recordPatches = Just [],
            recordFiles =
              [ ChangedFile
                  { changedFilePath = "tool.c",
                    changedFileContents = ContentsChangeDiffed,
                    changedFileMode = ModeChangeNone
                  }
              ],
            recordEditedFiles = Nothing,
            recordSourceSubdir = Nothing
          }

    it "records a file made executable, and nothing else of it" $ do
      (record, _) <- readRecord (resultsDir </> [reldir|modified-by-hooks/executable|])
      record
        `shouldBe` Record
          { recordPatches = Just [],
            recordFiles =
              [ ChangedFile
                  { changedFilePath = "tool.c",
                    changedFileContents = ContentsChangeNone,
                    changedFileMode = ModeChangeSwitched ExecutableForbidden ExecutableAllowed
                  }
              ],
            recordEditedFiles = Just ["tool.c"],
            recordSourceSubdir = Nothing
          }

    it "diffs a file made executable and edited with both changes" $ do
      (_, diffs) <- readRecord (resultsDir </> [reldir|modified-by-hooks/executable-edited|])
      map TE.decodeUtf8Lenient diffs
        `shouldBe` ["diff --git a/tool.c b/tool.c\nold mode 100644\nnew mode 100755\nindex eeeeeee..eeeeeee\n--- a/tool.c\n+++ b/tool.c\n@@ -1,2 +1,3 @@\n #include <stdio.h>\n int main(void) { puts(\"tool\"); return 0; }\n+/* edited */\n"]

  describe "changes-listed" $ do
    it "takes a flake's lastModifiedDate for the date of the changes" $ do
      licenses <- licensesAt [relfile|changes-listed/flake-date.json|]
      [partChanges part >>= changesDate | part <- licensesShipped licenses, partName part == "tool"]
        `shouldBe` [Just (ChangesDate (fromGregorian 2026 12 8))]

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
                         [ ObligationShown ShownNotice,
                           ObligationShown ShownChangesMarked,
                           ObligationShown ShownChangesDated,
                           ObligationOfProgram OfProgramRuntimeNotices,
                           ObligationAttested AttestedNoFurtherRestrictions,
                           ObligationAttested AttestedNoConflictingObligations,
                           ObligationAttested AttestedChangesLicensed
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

    it "lists no file the fixup phase edits in an output that is not handed on" $ do
      licenses <- licensesAt [relfile|edited-after-build/other-output.json|]
      [partChanges part | part <- licensesShipped licenses, partName part == "greet"]
        `shouldBe` [ Just
                       Changes
                         { changesDate = Nothing,
                           changesFiles = Just ["$out/bin/greet"],
                           changesDiff = Nothing,
                           changesSummary = Nothing
                         }
                   ]

  it "takes licensure's entry of a part for what a user's entry for it does not say" $ do
    licenses <- licensesAt [relfile|known-use/licenses.json|]
    [part | part <- licensesStatic licenses, partName part == "generator"]
      `shouldBe` [ Part
                     { partName = "generator",
                       partKind = PartKindOther,
                       partLicenses = [LicenseNameMIT],
                       partText = Just "Copyright (c) 2026 Static Author\n\nPermission is hereby granted, free of charge, to any person obtaining a copy.\n",
                       partVendored = [],
                       partSources = [],
                       partChanges = Nothing
                     }
                 ]

  it "fetches no dependency of a package again for the derivations it makes of that package" $ do
    fetched <- readResult (resultsDir </> [relfile|renamed/fetched.json|])
    fetched `shouldBe` (Map.fromList [("cargo-metadata-cargo-deps", True), ("changes-cargo-deps", True), ("changes-go-modules", True)] :: Map Text Bool)

  it "links each source, in both stages, to an unpacking of it that every call over it shares" $ do
    -- Each result links to the entry of the source in the sources of a call,
    -- which must itself be a link, rather than a copy of what was unpacked.
    let unpackingOf :: Path Rel File -> IO (Path Abs File)
        unpackingOf entry = getSymlinkTarget (resultsDir </> entry) >>= parseAbsFile >>= getSymlinkTarget >>= parseAbsFile
    firstStage <- mapM unpackingOf [[relfile|shared-sources/first-stage/obligations|], [relfile|shared-sources/first-stage/wrapped|]]
    secondStage <- mapM unpackingOf [[relfile|shared-sources/second-stage/deeper-notice|], [relfile|shared-sources/second-stage/doc-licensed-alone|]]
    (take 1 firstStage, take 1 secondStage) `shouldBe` (drop 1 firstStage, drop 1 secondStage)

  it "has every call over an output depend on the one scan of it that every call shares" $ do
    shared <- readResult (resultsDir </> [relfile|shared-scans/shared.json|])
    shared `shouldBe` (Map.fromList [("libdynamic", True)] :: Map Text Bool)

  it "scans only those store paths of the runtime closure itself that no package outputs" $ do
    let unscannedIn :: Path Rel Dir -> IO [Text]
        unscannedIn dir = do
          closure <- Text.lines . TE.decodeUtf8Lenient <$> SB.readFile (fromAbsFile (resultsDir </> dir </> [relfile|closure|]))
          scanned <- Text.lines . TE.decodeUtf8Lenient <$> SB.readFile (fromAbsFile (resultsDir </> dir </> [relfile|scanned|]))
          -- By name, as the hash of a store path changes with anything that
          -- goes into building it.
          pure [Text.drop 1 (snd (Text.breakOn "-" path)) | path <- closure, path `notElem` scanned]
    app <- unscannedIn [reldir|shared-scans/unscanned/app|]
    sourceFile <- unscannedIn [reldir|shared-scans/unscanned/source-file|]
    (app, sourceFile) `shouldBe` ([], ["tool-data.txt"])

  describe "haskell" $ do
    it "lists exactly the boot libraries of GHC that a Haskell program links, and not GHC itself" $ do
      parts <- obligationsAt [relfile|haskell/obligations.json|]
      [(owedPartName part, owedPartUse part) | part <- parts, owedPartName part `elem` ["containers", "haskeline", "ghc"]]
        `shouldBe` [("containers", SectionStatic)]

    it "has a program of ours owe what its own license asks" $ do
      parts <- obligationsAt [relfile|haskell/obligations.json|]
      [(owedPartUse part, owedPartLicenses part, Map.toList (owedPartOwedTo part)) | part <- parts, owedPartName part == "haskell-app"]
        `shouldBe` [(SectionShipped, [LicenseNameMIT], [("users", [ObligationShown ShownNotice])])]

    it "lists the Haskell libraries that GHC links, and not those that only an executable or a sub-library of one depends on" $ do
      parts <- obligationsAt [relfile|haskell-linked/obligations.json|]
      [(owedPartName part, owedPartUse part) | part <- parts, owedPartName part `elem` ["aeson-pretty", "vector", "cmdargs", "tasty"]]
        `shouldBe` [("aeson-pretty", SectionStatic), ("vector", SectionStatic)]

  describe "forms" $ do
    it "takes what is shipped as ELF files to be in object form, owing its source under the GPL" $ do
      parts <- obligationsAt [relfile|sections/obligations.json|]
      [(owedPartForm part, Map.toList (owedPartOwedTo part)) | part <- parts, owedPartName part == "tool"]
        `shouldBe` [(FormObject, [("recipients", [ObligationShown ShownNotice, ObligationSourced SourcedSource, ObligationAttested AttestedNoFurtherRestrictions, ObligationAttested AttestedNoConflictingObligations, ObligationAttested AttestedBuildScripts])])]

    it "takes what is shipped as a script to be in source form, owing no source of its own" $ do
      parts <- obligationsAt [relfile|forms/obligations.json|]
      [(owedPartForm part, Map.toList (owedPartOwedTo part)) | part <- parts, owedPartName part == "script-tool"]
        `shouldBe` [(FormSource, [("recipients", [ObligationShown ShownNotice, ObligationAttested AttestedNoFurtherRestrictions, ObligationAttested AttestedNoConflictingObligations])])]

  it "lists the license file an entry names below the root of a source as the part's notice" $ do
    licenses <- licensesAt [relfile|deeper-notice/licenses.json|]
    [partText part | part <- licensesShipped licenses, partName part == "doc-licensed"]
      `shouldBe` [Just "Copyright (c) 2026 Deep Author\n\nPermission is hereby granted, free of charge, to any person obtaining a copy\nof this software, to deal in it without restriction.\n"]

  it "lists the notice of each part from its own source, where the sources of two are directories of the same name in different store paths" $ do
    licenses <- licensesAt [relfile|subpath-sources/licenses.json|]
    [(partName part, partText part) | part <- licensesShipped licenses]
      `shouldBe` [ ("subpath-a", Just "Copyright (c) 2026 First Subpath Author\n\nPermission is hereby granted, free of charge, to any person obtaining a copy.\n"),
                   ("subpath-b", Just "Copyright (c) 2026 Second Subpath Author\n\nPermission is hereby granted, free of charge, to any person obtaining a copy.\n")
                 ]

  it "passes the example of the README, listing GCC's runtime it compiles in" $ do
    licenses <- licensesAt [relfile|readme-example/licenses.json|]
    map partName (licensesStatic licenses) `shouldBe` ["gcc"]

  it "records each obligation of the example of the README that only a default of the policy meets, with that setting" $ do
    written <- readResult (resultsDir </> [relfile|readme-example/obligations.json|])
    writtenMetByDefault written
      `shouldBe` [ MetByDefault "glibc" Nothing "customers" (ObligationOfProgram OfProgramRuntimeNotices) SettingShowsRuntimeNotices,
                   MetByDefault "glibc" Nothing "customers" (ObligationAttested AttestedNoFurtherRestrictions) (SettingClaim ClaimImposesFurtherRestrictions),
                   MetByDefault "glibc" Nothing "customers" (ObligationAttested AttestedNoConflictingObligations) (SettingClaim ClaimIsBoundByConflictingObligations)
                 ]

  it "lists the notice of a part made of the SPDX text of its license, with its copyright" $ do
    licenses <- licensesAt [relfile|spdx-notice/licenses.json|]
    [part | part <- licensesServed licenses, partName part == "widget"]
      `shouldBe` [ Part
                     { partName = "widget",
                       partKind = PartKindOther,
                       partLicenses = [LicenseNameMIT],
                       partText =
                         Just $
                           Text.unlines
                             [ "MIT License",
                               "",
                               "Copyright (c) 2025 Jane Doe",
                               "",
                               "Permission is hereby granted, free of charge, to any person obtaining a copy of this software and",
                               "associated documentation files (the \"Software\"), to deal in the Software without restriction, including",
                               "without limitation the rights to use, copy, modify, merge, publish, distribute, sublicense, and/or sell",
                               "copies of the Software, and to permit persons to whom the Software is furnished to do so, subject to the",
                               "following conditions:",
                               "",
                               "The above copyright notice and this permission notice shall be included in all copies or substantial",
                               "portions of the Software.",
                               "",
                               "THE SOFTWARE IS PROVIDED \"AS IS\", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR IMPLIED, INCLUDING BUT NOT",
                               "LIMITED TO THE WARRANTIES OF MERCHANTABILITY, FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO",
                               "EVENT SHALL THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER LIABILITY, WHETHER",
                               "IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE",
                               "USE OR OTHER DEALINGS IN THE SOFTWARE."
                             ],
                       partVendored = [],
                       partSources = [],
                       partChanges = Nothing
                     }
                 ]

  describe "npm-parts" $ do
    it "lists a package of npm with the license file of its tarball as its notice" $ do
      licenses <- licensesAt [relfile|npm-parts/licenses.json|]
      [part | part <- licensesServed licenses, partName part == "instant.page"]
        `shouldBe` [ Part
                       { partName = "instant.page",
                         partKind = PartKindOther,
                         partLicenses = [LicenseNameMIT],
                         partText =
                           Just $
                             Text.unlines
                               [ "Copyright (C) 2019-2023 Alexandre Dieulot",
                                 "",
                                 "Permission is hereby granted, free of charge, to any person obtaining a copy of this software and associated documentation files (the \"Software\"), to deal in the Software without restriction, including without limitation the rights to use, copy, modify, merge, publish, distribute, sublicense, and/or sell copies of the Software, and to permit persons to whom the Software is furnished to do so, subject to the following conditions:",
                                 "",
                                 "The above copyright notice and this permission notice shall be included in all copies or substantial portions of the Software.",
                                 "",
                                 "THE SOFTWARE IS PROVIDED \"AS IS\", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY, FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE SOFTWARE."
                               ],
                         partVendored = [],
                         partSources = [],
                         partChanges = Nothing
                       }
                   ]

    it "lists nothing of a package of npm whose license asks for nothing, where its entry gives no notice of it" $ do
      licenses <- licensesAt [relfile|npm-parts/licenses.json|]
      [part | part <- licensesServed licenses, partName part == "htmx.org"] `shouldBe` []

    it "points at the tarball of a package of npm in the registry, where its source is owed" $ do
      licenses <- licensesAt [relfile|npm-parts/licenses.json|]
      [ (partLicenses part, fmap (Text.isPrefixOf "Mozilla Public License Version 2.0\n") (partText part), partSources part)
        | part <- licensesServed licenses,
          partName part == "webextension-polyfill"
        ]
        `shouldBe` [ ( [LicenseNameMPL2],
                       Just True,
                       [ Source
                           { sourceName = "webextension-polyfill-0.12.0.tgz",
                             sourceOrigin =
                               SourceOriginFetched
                                 Fetched
                                   { fetchedUrls = SourceUrl "https://registry.npmjs.org/webextension-polyfill/-/webextension-polyfill-0.12.0.tgz" :| [],
                                     fetchedHash = Just (SourceHash "sha256-+CLBYE9Yh1DPZjFumZK6RXHwTAGTFt3LxYAQtbLHjkY="),
                                     fetchedSubpath = Nothing,
                                     fetchedPostFetch = Nothing
                                   }
                           }
                       ]
                     )
                   ]

  describe "acts" $ do
    it "walks each act from what it gives and its own extra roots alone" $ do
      parts <- obligationsAt [relfile|acts-roots/obligations.json|]
      [Map.keys (owedPartOwedTo part) | part <- parts, owedPartName part == "tool"]
        `shouldBe` [["recipients"]]

    it "refuses a key it does not read of an audience, an act or the policy, such as the declarations it once read, an audience that leaves out a key it must say, and an act that says both what it gives and what it runs" $ do
      evaluated <- readResult (resultsDir </> [relfile|rejected/evaluated.json|])
      evaluated `shouldBe` (Map.fromList [("accepted", True), ("act-key", False), ("audience-key", False), ("audience-unsaid", False), ("gives-and-runs", False), ("hands-on-runs", False), ("hands-on-unknown", False), ("ours-name", False), ("policy-declared", False), ("policy-key", False)] :: Map Text Bool)

    it "lists a part that two acts hand on once, owing what each owes those it gives it to" $ do
      parts <- obligationsAt [relfile|acts/obligations.json|]
      let lgplCompiledIn = [ObligationShown ShownNotice, ObligationSourced SourcedSource, ObligationOfProgram OfProgramRelinkable, ObligationOfProgram OfProgramModificationPermitted, ObligationOfProgram OfProgramRuntimeNotices, ObligationAttested AttestedNoFurtherRestrictions, ObligationAttested AttestedNoConflictingObligations, ObligationAttested AttestedBuildScripts]
      [Map.toList (owedPartOwedTo part) | part <- parts, owedPartName part == "libstatic"]
        `shouldBe` [[("customers", lgplCompiledIn), ("developers", lgplCompiledIn)]]

    it "takes what an act's own entry says of a part for that act alone, both of how it is used and of how what it owes is met" $ do
      parts <- obligationsAt [relfile|act-parts/obligations.json|]
      licenses <- licensesAt [relfile|act-parts/licenses.json|]
      ( [owedPartActs part | part <- parts, owedPartName part == "generator"],
        [partText part | part <- licensesShipped licenses, partName part == "generator"]
        )
        `shouldBe` ([["tools"]], [Just "The notice of the generator, as the tools act gives it.\n"])

    it "owes those a NixOS system runs a changed program under the AGPL for, as a service, its source, and nothing for one unchanged" $ do
      parts <- obligationsAt [relfile|runs/obligations.json|]
      [(owedPartName part, Map.toList (owedPartOwedTo part)) | part <- parts, owedPartName part `elem` ["agpl-changed", "agpl-unchanged"]]
        `shouldBe` [ ("agpl-changed", [("visitors", [ObligationSourced SourcedNetworkSource, ObligationAttested AttestedNoFurtherRestrictions, ObligationAttested AttestedNoConflictingObligations, ObligationAttested AttestedChangesLicensed, ObligationAttested AttestedBuildScripts])]),
                     ("agpl-unchanged", [])
                   ]

    it "accepts what owes visitors nothing but what a web asset it serves owes them, which the program that serves it owes, though it runs changed programs under CC-BY 4.0 and RSA-MD, and one under BSD-4.3TAHOE" $ do
      parts <- obligationsAt [relfile|owes-nothing/obligations.json|]
      ( [(owedPartName part, owedPartUse part, Map.toList (owedPartOwedTo part)) | part <- parts, not (Map.null (owedPartOwedTo part))],
        [owedPartName part | part <- parts, owedPartName part `elem` ["cc-by-tool", "rsa-tool", "tahoe-tool"]]
        )
        `shouldBe` ([("asset", SectionServed, [("visitors", [ObligationShown ShownNotice])])], ["cc-by-tool", "rsa-tool", "tahoe-tool"])

    it "takes what a NixOS system runs from what it holds, and lists no package it does not hold, though licensure knows NixOS can run it" $ do
      parts <- obligationsAt [relfile|runs/obligations.json|]
      closure <- Text.lines . TE.decodeUtf8Lenient <$> SB.readFile (fromAbsFile (resultsDir </> [relfile|runs/unrun/closure|]))
      usable <- map Text.words . Text.lines . TE.decodeUtf8Lenient <$> SB.readFile (fromAbsFile (resultsDir </> [relfile|runs/unrun/usable|]))
      let unrun = [name | name : outputs <- usable, all (`notElem` closure) outputs]
      -- The system must leave some of them out, or this asserts nothing.
      (null unrun, [unPartName (owedPartName part) | part <- parts, unPartName (owedPartName part) `elem` unrun])
        `shouldBe` (False, [])

  -- The refusals of these gotchas are among the failures.
  describe "gotchas" $ do
    it "owes that the whole a library under the GPL is loaded into is offered under the GPL, which a program of ours under it is, with its source" $ do
      parts <- obligationsAt [relfile|gotchas/gpl-linked.json|]
      [(owedPartName part, owedPartUse part, Map.toList (owedPartOwedTo part)) | part <- parts, owedPartName part == "libgpl"]
        `shouldBe` [ ( "libgpl",
                       SectionDynamic,
                       [ ( "recipients",
                           [ ObligationShown ShownNotice,
                             ObligationSourced SourcedSource,
                             ObligationOfProgram (OfProgramCombinedUnder LicenseNameGPL3Only),
                             ObligationOfProgram OfProgramRuntimeNotices,
                             ObligationAttested AttestedNoFurtherRestrictions,
                             ObligationAttested AttestedNoConflictingObligations,
                             ObligationAttested AttestedBuildScripts
                           ]
                         )
                       ]
                     )
                   ]

    it "offers a program of ours under GPL-2.0-or-later with a library under Apache-2.0 as a whole under GPL-3.0" $ do
      parts <- obligationsAt [relfile|gotchas/gpl2-or-later-with-apache.json|]
      [(owedPartName part, owedPartUse part, Map.toList (owedPartOwedTo part)) | part <- parts, owedPartName part == "libapache"]
        `shouldBe` [ ( "libapache",
                       SectionDynamic,
                       [("recipients", [ObligationShown ShownNotice, ObligationSourced (SourcedInWhole LicenseNameGPL3Only)])]
                     )
                   ]

    it "owes those a program of ours that loads a library under the AGPL is run for over a network its source, as a whole under the AGPL" $ do
      parts <- obligationsAt [relfile|gotchas/agpl-linked-service.json|]
      [(owedPartName part, owedPartUse part, Map.toList (owedPartOwedTo part)) | part <- parts, owedPartName part == "libagpl"]
        `shouldBe` [ ( "libagpl",
                       SectionDynamic,
                       [ ( "visitors",
                           [ ObligationSourced SourcedNetworkSource,
                             ObligationOfProgram (OfProgramCombinedUnder LicenseNameAGPL3Only),
                             ObligationAttested AttestedNoFurtherRestrictions,
                             ObligationAttested AttestedNoConflictingObligations,
                             ObligationAttested AttestedBuildScripts
                           ]
                         )
                       ]
                     )
                   ]

    it "owes those a library under BSD-4-Clause is advertised to its acknowledgement in advertising, and that its authors' names endorse nothing" $ do
      parts <- obligationsAt [relfile|gotchas/advertising-clause.json|]
      [(owedPartName part, owedPartUse part, Map.toList (owedPartOwedTo part)) | part <- parts, owedPartName part == "libbsd4"]
        `shouldBe` [ ( "libbsd4",
                       SectionStatic,
                       [ ( "recipients",
                           [ ObligationShown ShownNotice,
                             ObligationAttested AttestedAdvertisingAcknowledgement,
                             ObligationAttested AttestedNoEndorsement
                           ]
                         )
                       ]
                     )
                   ]

    it "shows both the LICENSE and the NOTICE of a library under Apache-2.0 where its entry names both" $ do
      licenses <- licensesAt [relfile|gotchas/apache-notice.json|]
      [(partName part, partText part) | part <- licensesDynamic licenses, partName part == "libapache-notice"]
        `shouldBe` [("libapache-notice", Just "libapache-notice is free software under the Apache License 2.0.\n\nlibapache-notice\nCopyright 2026 Notice Author\n\nThis product includes software developed by the authors of libapache-notice.\n")]

    it "owes only the source of a library under MPL-2.0 compiled into a program of ours, and not that the whole is offered under it or can be relinked" $ do
      parts <- obligationsAt [relfile|gotchas/mpl-file-level.json|]
      [(owedPartName part, owedPartUse part, Map.toList (owedPartOwedTo part)) | part <- parts, owedPartName part == "libstatic"]
        `shouldBe` [ ( "libstatic",
                       SectionStatic,
                       [ ( "recipients",
                           [ ObligationShown ShownNotice,
                             ObligationSourced SourcedSource,
                             ObligationAttested AttestedNoFurtherRestrictions
                           ]
                         )
                       ]
                     )
                   ]

    it "owes the date and files of a change of our own to a library under the LGPL, and that it is offered under its license" $ do
      parts <- obligationsAt [relfile|gotchas/own-patch-lgpl.json|]
      [(owedPartName part, owedPartUse part, Map.toList (owedPartOwedTo part)) | part <- parts, owedPartName part == "libdynamic"]
        `shouldBe` [ ( "libdynamic",
                       SectionDynamic,
                       [ ( "recipients",
                           [ ObligationShown ShownNotice,
                             ObligationShown ShownChangesDated,
                             ObligationShown ShownChangedFiles,
                             ObligationSourced SourcedSource,
                             ObligationOfProgram OfProgramModificationPermitted,
                             ObligationOfProgram OfProgramRuntimeNotices,
                             ObligationOfProgram OfProgramReplaceable,
                             ObligationAttested AttestedNoFurtherRestrictions,
                             ObligationAttested AttestedNoConflictingObligations,
                             ObligationAttested AttestedChangesLicensed,
                             ObligationAttested AttestedBuildScripts
                           ]
                         )
                       ]
                     )
                   ]

    it "owes those who receive a program under the GPL 3 in a consumer device what is needed to install a modified version of it there" $ do
      parts <- obligationsAt [relfile|gotchas/user-product.json|]
      [(owedPartName part, owedPartUse part, Map.toList (owedPartOwedTo part)) | part <- parts, owedPartName part == "tool"]
        `shouldBe` [ ( "tool",
                       SectionShipped,
                       [ ( "recipients",
                           [ ObligationShown ShownNotice,
                             ObligationSourced SourcedSource,
                             ObligationAttested AttestedInstallationInformation,
                             ObligationAttested AttestedNoFurtherRestrictions,
                             ObligationAttested AttestedNoConflictingObligations,
                             ObligationAttested AttestedBuildScripts
                           ]
                         )
                       ]
                     )
                   ]

  describe "failures" $ do
    let failuresDir = resultsDir </> [reldir|failures|]
    let failuresGoldenDir = goldenDir </> [reldir|failures|]
    -- The golden file holds the whole log, so a failure that also fails for
    -- another reason does not pass.
    -- The hash of a store path changes with anything that goes into building
    -- it, so the problems name store paths with their hashes replaced.
    scenarioDirOfDirs failuresDir $ \failure ->
      it "refuses it, saying why, and for nothing else" $ do
        logged <- TE.decodeUtf8Lenient . Store.withoutStoreHashes Store.defaultStoreDir <$> SB.readFile (fromAbsFile (failuresDir </> failure </> [relfile|log|]))
        exitCode <- Text.strip . TE.decodeUtf8Lenient <$> SB.readFile (fromAbsFile (failuresDir </> failure </> [relfile|exit|]))
        exitCode `shouldNotBe` "0"
        pure (pureGoldenTextFile (fromAbsFile (failuresGoldenDir </> failure </> [relfile|outcome|])) (Text.concat ["exit ", exitCode, "\n", logged]))

  it "unpacks the license files at the root of a source whatever its tarball names its members from, and nothing below them" $ do
    -- [allow:HsFileExistenceToctou] Which files unpacking left is what this
    -- asserts, and no action follows.
    license <- doesFileExist (resultsDir </> [relfile|dotted-source/LICENSE|])
    -- [allow:HsFileExistenceToctou] Which files unpacking left is what this
    -- asserts, and no action follows.
    deeper <- doesFileExist (resultsDir </> [relfile|dotted-source/sub/deeper|])
    (license, deeper) `shouldBe` (True, False)

readResult :: (HasCodec a) => Path Abs File -> IO a
readResult file = do
  contents <- LB.readFile (fromAbsFile file)
  case eitherDecodeJSONViaCodec contents of
    Left err -> expectationFailure (unwords [fromAbsFile file, "does not hold what licensure writes:", err])
    Right value -> pure value
