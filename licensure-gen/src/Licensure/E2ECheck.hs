{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

-- | Checks what licensure made of the small packages of nix/e2e, as nix
-- built it: what each owes and what its licenses page lists.
-- It reads where nix put those from the environment, because sydtest takes
-- the command line.
module Licensure.E2ECheck (runE2ECheck) where

import Autodocodec (HasCodec, eitherDecodeJSONViaCodec)
import Control.Monad (forM_)
import qualified Data.ByteString as SB
import qualified Data.ByteString.Lazy as LB
import qualified Data.List as List
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TE
import Data.Time.Calendar (fromGregorian)
import Data.Time.Format.ISO8601 (iso8601ParseM)
import Licensure
import Licensure.License (Attested (..), Form (..), Obligation (..), OfProgram (..), Shown (..), Sourced (..))
import Licensure.Obligations
import Path
import Path.IO (doesFileExist, listDir, resolveDir')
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

  -- The hash of a store path changes with anything that goes into building
  -- it, so only the name after it is compared.
  let withoutStoreHashes :: Part -> Part
      withoutStoreHashes part = part {partSources = map (Text.drop 1 . snd . Text.breakOn "-") (partSources part)}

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
      [withoutStoreHashes part | part <- licensesShipped licenses, partName part == "tool"]
        `shouldBe` [ Part
                       { partName = "tool",
                         partVersion = "3.0",
                         partLicenses = [LicenseNameGPL3Only],
                         partText = Just "tool is free software under the GPL 3.\n",
                         partVendored = [],
                         partSources = ["tool"],
                         partChanges = Nothing
                       }
                   ]

    it "lists the license text of a part compiled in" $ do
      licenses <- licensesAt [relfile|sections/licenses.json|]
      [part | part <- licensesStatic licenses, partName part == "libstatic"]
        `shouldBe` [ Part
                       { partName = "libstatic",
                         partVersion = "1.0",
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

  it "finds what the program a wrapper script runs loads and compiles in, as though that program were distributed" $ do
    parts <- obligationsAt [relfile|wrapper/obligations.json|]
    [(owedPartName part, owedPartUse part) | part <- parts, owedPartName part `elem` ["libdynamic", "libstatic"]]
      `shouldBe` [("libstatic", SectionStatic), ("libdynamic", SectionDynamic)]

  it "records the changes of what can be a part, before and after it is built, and of no tool that only builds it" $ do
    records <- readResult (resultsDir </> [relfile|walk/records.json|])
    records `shouldBe` (Map.fromList [("app", 2), ("generator", 0), ("libstatic", 2)] :: Map.Map Text.Text Int)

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

  it "takes Perl's own terms to let the recipient choose either license" $ do
    parts <- obligationsAt [relfile|perl-terms/obligations.json|]
    [(owedPartLicenses part, owedPartChosenFrom part) | part <- parts, owedPartName part == "tool"]
      `shouldBe` [([LicenseNameGPL1OrLater], Just (ExpressionOr (ExpressionLeaf LicenseNameArtistic1) (ExpressionLeaf LicenseNameGPL1OrLater :| [])))]

  it "looks for the license files of a package found both as what is linked against and as a tool" $ do
    licenses <- licensesAt [relfile|linked-and-tool/licenses.json|]
    [withoutStoreHashes part | part <- licensesDynamic licenses, partName part == "libdynamic"]
      `shouldBe` [ Part
                     { partName = "libdynamic",
                       partVersion = "2.0",
                       partLicenses = [LicenseNameLGPL21Only],
                       partText = Just "libdynamic is free software under the LGPL 2.1.\n",
                       partVendored = [],
                       partSources = ["libdynamic"],
                       partChanges = Nothing
                     }
                 ]

  describe "modified-by-hooks" $ do
    it "names a file the build creates empty, which diff shows nothing of" $ do
      diff <- SB.readFile (fromAbsFile (resultsDir </> [relfile|modified-by-hooks/empty-file/diffs/0|]))
      diff `shouldBe` "diff --git a/empty-file b/empty-file\nnew file mode 100644\n--- /dev/null\n+++ b/empty-file\n"

    it "diffs a file whose name is not ASCII, though the build runs without a locale" $ do
      diff <- TE.decodeUtf8Lenient <$> SB.readFile (fromAbsFile (resultsDir </> [relfile|modified-by-hooks/non-ascii/diffs/0|]))
      diff `shouldBe` "diff --git a/na\239ve.c b/na\239ve.c\nnew file mode 100644\n--- /dev/null\n+++ b/na\239ve.c\n@@ -0,0 +1 @@\n+/* edited */\n"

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

  it "takes licensure's entry of a part for what a user's entry for it does not say" $ do
    licenses <- licensesAt [relfile|known-use/licenses.json|]
    [part | part <- licensesStatic licenses, partName part == "generator"]
      `shouldBe` [ Part
                     { partName = "generator",
                       partVersion = "1.0",
                       partLicenses = [LicenseNameMIT],
                       partText = Just "Copyright (c) 2026 Static Author\n\nPermission is hereby granted, free of charge, to any person obtaining a copy.\n",
                       partVendored = [],
                       partSources = [],
                       partChanges = Nothing
                     }
                 ]

  it "fetches no dependency of a package again for the derivations it makes of that package" $ do
    fetched <- readResult (resultsDir </> [relfile|renamed/fetched.json|])
    fetched `shouldBe` (Map.fromList [("cargo-metadata-cargo-deps", True), ("changes-cargo-deps", True), ("changes-go-modules", True)] :: Map.Map Text.Text Bool)

  describe "haskell" $ do
    it "lists exactly the boot libraries of GHC that a Haskell program links, and not GHC itself" $ do
      parts <- obligationsAt [relfile|haskell/obligations.json|]
      [(owedPartName part, owedPartUse part) | part <- parts, owedPartName part `elem` ["containers", "haskeline", "ghc"]]
        `shouldBe` [("containers", SectionStatic)]

    it "has a program of ours owe what its own license asks" $ do
      parts <- obligationsAt [relfile|haskell/obligations.json|]
      [(owedPartUse part, owedPartLicenses part, Map.toList (owedPartOwedTo part)) | part <- parts, owedPartName part == "haskell-app"]
        `shouldBe` [(SectionShipped, [LicenseNameMIT], [("users", [ObligationShown ShownNotice])])]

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

  it "passes the example of the README, listing GCC's runtime it compiles in" $ do
    licenses <- licensesAt [relfile|readme-example/licenses.json|]
    map partName (licensesStatic licenses) `shouldBe` ["gcc"]

  describe "acts" $ do
    it "walks each act from what it gives and its own extra roots alone" $ do
      parts <- obligationsAt [relfile|acts-roots/obligations.json|]
      [Map.keys (owedPartOwedTo part) | part <- parts, owedPartName part == "tool"]
        `shouldBe` [["recipients"]]

    it "refuses a key it does not read of an audience or an act, an audience that leaves out a key it must say, and an act that says both what it gives and what it runs" $ do
      evaluated <- readResult (resultsDir </> [relfile|rejected/evaluated.json|])
      evaluated `shouldBe` (Map.fromList [("accepted", True), ("act-key", False), ("audience-key", False), ("audience-unsaid", False), ("gives-and-runs", False), ("ours-name", False), ("policy-key", False)] :: Map.Map Text.Text Bool)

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

    it "takes what a NixOS system runs from what it holds, and lists no package it does not hold, though licensure knows NixOS can run it" $ do
      parts <- obligationsAt [relfile|runs/obligations.json|]
      unrun <- readResult (resultsDir </> [relfile|runs/unrun.json|])
      -- The system must leave some of them out, or this asserts nothing.
      (null unrun, [unPartName (owedPartName part) | part <- parts, unPartName (owedPartName part) `elem` (unrun :: [Text.Text])])
        `shouldBe` (False, [])

    it "refuses what only one act cannot do, naming that act alone" $ do
      logged <- TE.decodeUtf8Lenient <$> SB.readFile (fromAbsFile (resultsDir </> [relfile|failures/acts-relinkable/log|]))
      exitCode <- Text.strip . TE.decodeUtf8Lenient <$> SB.readFile (fromAbsFile (resultsDir </> [relfile|failures/acts-relinkable/exit|]))
      (exitCode /= "0", filter (not . Text.null) (Text.lines logged))
        `shouldBe` (True, ["binaries: libstatic: it owes customers that what it is compiled into can be relinked with a modified version of it (LGPL-2.1-only, §6(a)), which cannot be met: they do not receive the source of what is ours; if they do, say so in audiences.customers.ourSource, and if we give them what relinking needs otherwise, such as our object files, say how in policy.declared.relinkable."])

  -- Each fixture lists every problem it reports, in order, so that a fixture
  -- that also fails for another reason does not pass.
  -- An expected message need only be part of the problem, so it can leave out
  -- store paths and long advice.
  let failures :: [(String, [String])]
      failures =
        [ ( "runs-unlisted",
            [ "-agpl-changed-3.0 is in the runtime closure of what is distributed, but is not an output of any package found, so add its package to the extraRoots of the act that gives it, or to the runs.packages of the act that runs it",
              -- Only the program, which is no part here, asks these of the policy.
              "policy.declared.noConflictingObligations: nothing owed asks for it any more",
              "policy.declared.buildScripts: nothing owed asks for it any more"
            ]
          ),
          ("combined-under-gpl", ["libstatic: it owes recipients that the whole of what it is compiled or loaded into is offered under GPL-3.0-only (GPL-3.0-only, §5(c)), which cannot be met"]),
          ("dlopen-under-gpl", ["libgpl: it owes recipients that the whole of what it is compiled or loaded into is offered under GPL-3.0-only (GPL-3.0-only, §5(c)), which cannot be met"]),
          ("relinkable", ["libstatic: it owes recipients that what it is compiled into can be relinked with a modified version of it (LGPL-2.1-only, §6(a)), which cannot be met"]),
          ("unknown-path", ["is in the runtime closure of what is distributed, but is not an output of any package found, so add its package to the extraRoots of the act that gives it, or to the runs.packages of the act that runs it, or, where no package of nixpkgs is it, say what it is in extraParts, by its name and version, or, if it is a file of our own, add it to ours.paths."]),
          ("stale-override", ["nothing-like-it: it is overridden, but no package or extra part of that name is found any more, or not of the versions and outputs the override is about, so the override can go."]),
          ("non-ascii-problem", ["naïve-part: it is overridden, but no package or extra part of that name is found any more"]),
          ("stale-fulfilment", ["nothing-like-it: its entry says how what it owes is met, but it owes nothing any more, so that can go."]),
          ("stale-sources", ["tool: its entry's sources give no paths, only why what nixpkgs builds it from is all of its source, which licensure takes for granted because nixpkgs bootstraps itself from source, so they can go."]),
          ("missing-library", ["needs libGL.so.1, which is in none of:"]),
          ("stale-system-library", ["systemLibraries.\"libGL.so.1\": nothing needs it from outside the search path of the dynamic loader any more, so it can go."]),
          ( "undated-changes",
            [ Text.unpack (Text.concat [name, ": its licenses ask for the date of the changes made to it, so give the date by which they were made"])
            | -- nixpkgs builds GCC, its runtime and glibc from changed sources,
              -- just like the tool, so they need a date too.
              name <- ["gcc", "glibc", "tool", "xgcc"]
            ]
          ),
          ("stale-form", ["tool: its form is overridden as object, which is the form licensure finds it in, so the override can go."]),
          ("stale-use", ["tool: its use is overridden as shipped, which is how licensure finds it used, so the override can go."]),
          ("plugin-library-not-found", ["/lib/libplugin.so needs libchained.so, which is in none of:"]),
          ( "every-problem-at-once",
            [ "needs libGL.so.1, which is in none of:",
              "nothing-like-it: it is overridden, but no package or extra part of that name is found any more"
            ]
          ),
          ("stale-extra-root", ["acts.release.extraRoots"]),
          ("act-parts-stale", ["acts.library.parts: tool: it is overridden, but no package or extra part of that name is found any more, or not of the versions and outputs the override is about, so the override can go."]),
          ("use-none-in-closure", ["tool: its use is overridden as none, but its outputs are in the runtime closure of what is distributed"]),
          ( "cargo-deps-tarball",
            [ "ripgrep: it is a Rust package that vendors its crates in a form licensure cannot compare with their sources",
              -- licensure leaves out every crate of ripgrep, which the entry
              -- shared with the passing checks of ripgrep is about.
              "pcre2-sys: it is overridden, but no package or extra part of that name is found any more"
            ]
          ),
          ("cargo-deps-moved", ["vendoring: it is a Rust package that vendors its crates in a form licensure cannot compare with their sources"])
        ]
  describe "failures" $ do
    -- So that the outcome of a failure that nix keeps under another name, or
    -- not at all, is not left unchecked.
    it "checks the outcome of every failure nix keeps, and of no other" $ do
      (kept, _) <- listDir (resultsDir </> [reldir|failures|])
      List.sort [Text.unpack (Text.dropWhileEnd (== '/') (Text.pack (fromRelDir (dirname dir)))) | dir <- kept]
        `shouldBe` List.sort ("acts-relinkable" : "spliced-tool" : map fst failures)
    -- Its store path holds a hash that changes with how it is built, so this
    -- asserts that the one problem names it by the rest of that path and
    -- asks for it in extraRoots.
    it "refuses a build tool spliced into what is distributed, whose changes licensure does not record, asking to add it to the extraRoots of the act" $ do
      logged <- TE.decodeUtf8Lenient <$> SB.readFile (fromAbsFile (resultsDir </> [relfile|failures/spliced-tool/log|]))
      exitCode <- Text.strip . TE.decodeUtf8Lenient <$> SB.readFile (fromAbsFile (resultsDir </> [relfile|failures/spliced-tool/exit|]))
      let problems = filter (not . Text.null) (Text.lines logged)
      (exitCode /= "0", [all (`Text.isInfixOf` problem) ["-tool-3.0", "extraRoots"] | problem <- problems])
        `shouldBe` (True, [True])
    forM_ failures $ \(failure, messages) ->
      it (unwords ["refuses", failure, "saying why, and for nothing else"]) $ do
        outcomeDir <- parseRelDir (concat ["failures/", failure])
        logged <- TE.decodeUtf8Lenient <$> SB.readFile (fromAbsFile (resultsDir </> outcomeDir </> [relfile|log|]))
        exitCode <- Text.strip . TE.decodeUtf8Lenient <$> SB.readFile (fromAbsFile (resultsDir </> outcomeDir </> [relfile|exit|]))
        let problems = filter (not . Text.null) (Text.lines logged)
        -- Each problem that contains its expected message is replaced by that
        -- message, so a mismatch shows the whole problem.
        let saying = zipWith (\message problem -> if Text.pack message `Text.isInfixOf` problem then message else Text.unpack problem) messages problems
        (exitCode /= "0", saying, length problems) `shouldBe` (True, messages, length messages)

  it "unpacks the license files at the root of a source whatever its tarball names its members from, and nothing below them" $ do
    license <- doesFileExist (resultsDir </> [relfile|dotted-source/LICENSE|])
    deeper <- doesFileExist (resultsDir </> [relfile|dotted-source/sub/deeper|])
    (license, deeper) `shouldBe` (True, False)

readResult :: (HasCodec a) => Path Abs File -> IO a
readResult file = do
  contents <- LB.readFile (fromAbsFile file)
  case eitherDecodeJSONViaCodec contents of
    Left err -> expectationFailure (unwords [fromAbsFile file, "does not hold what licensure writes:", err])
    Right value -> pure value
