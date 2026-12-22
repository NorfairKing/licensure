{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TypeApplications #-}

module LicensureSpec (spec) where

import Autodocodec
import qualified Data.Aeson.Encode.Pretty as JSON
import Data.List.NonEmpty (NonEmpty (..))
import Data.Time.Calendar (fromGregorian)
import Licensure
import Licensure.Gen ()
import Licensure.SourcePath (SourcePath (..))
import Path
import Path.IO (makeAbsolute)
import Test.Syd
import Test.Syd.Path
import Test.Syd.Validity

spec :: Spec
spec = do
  -- A short list of the kind the check writes, which, unlike a real one,
  -- moves only when the format does.
  let exampleLicenses :: Licenses
      exampleLicenses =
        Licenses
          { licensesStatic =
              [ Part
                  { partName = "aeson",
                    partKind = PartKindHaskell,
                    partLicenses = [LicenseNameBSD3Clause],
                    partText = Just "Copyright (c) 2011, MailRank, Inc.",
                    partVendored = [],
                    partChanges = Nothing,
                    partSources = []
                  },
                Part
                  { partName = "amazonka-core",
                    partKind = PartKindHaskell,
                    partLicenses = [LicenseNameMPL2],
                    partText = Just "Copyright (c) 2013-2023 Brendan Hay",
                    partVendored = [],
                    partChanges = Nothing,
                    partSources =
                      [ Source
                          { sourceName = "source/lib/amazonka-core",
                            sourceOrigin =
                              SourceOriginFetched
                                Fetched
                                  { fetchedUrls = SourceUrl "https://github.com/brendanhay/amazonka/archive/2.0.tar.gz" :| [],
                                    fetchedHash = Just (SourceHash "sha256-ZnB7PSr2pL4+VnKOpybBJdUkBoqo6UUt9hXcCt4OrvE="),
                                    fetchedSubpath = Just (SourcePath "lib/amazonka-core"),
                                    fetchedPostFetch = Nothing
                                  }
                          }
                      ]
                  },
                Part
                  { partName = "amazonka-s3",
                    partKind = PartKindHaskell,
                    partLicenses = [LicenseNameMPL2],
                    partText = Just "Copyright (c) 2013-2023 Brendan Hay",
                    partVendored = [],
                    partChanges = Nothing,
                    partSources =
                      [ Source
                          { sourceName = "source/lib/services/amazonka-s3",
                            sourceOrigin =
                              SourceOriginGit
                                GitCheckout
                                  { gitCheckoutRepository = SourceUrl "https://github.com/brendanhay/amazonka.git",
                                    gitCheckoutRevision = Revision "2.0",
                                    gitCheckoutHash = Nothing,
                                    gitCheckoutSubpath = Just (SourcePath "lib/services/amazonka-s3")
                                  }
                          }
                      ]
                  },
                Part
                  { partName = "libyaml-clib",
                    partKind = PartKindHaskell,
                    partLicenses = [LicenseNameMIT],
                    partText = Just "Copyright (c) 2015 Kazu Yamamoto",
                    partVendored =
                      [ VendoredPart
                          { vendoredPartName = "libyaml",
                            vendoredPartLicenses = [LicenseNameMIT],
                            vendoredPartText = Just "Copyright (c) 2006-2016 Kirill Simonov"
                          }
                      ],
                    partChanges = Nothing,
                    partSources = []
                  }
              ],
            licensesDynamic =
              [ Part
                  { partName = "glibc",
                    partKind = PartKindOther,
                    partLicenses = [LicenseNameLGPL21OrLater],
                    partText = Just "GNU LESSER GENERAL PUBLIC LICENSE",
                    partVendored = [],
                    partChanges =
                      Just
                        Changes
                          { changesDate = Just (ChangesDate (fromGregorian 2026 11 30)),
                            changesFiles = Just ["elf/dl-load.c", "nscd/nscd.h"],
                            changesDiff = Nothing,
                            changesSummary = Nothing
                          },
                    partSources =
                      [ Source
                          { sourceName = "glibc-2.42.tar.xz",
                            sourceOrigin =
                              SourceOriginFetched
                                Fetched
                                  { fetchedUrls = SourceUrl "https://ftpmirror.gnu.org/glibc/glibc-2.42.tar.xz" :| [SourceUrl "https://ftp.gnu.org/pub/gnu/glibc/glibc-2.42.tar.xz"],
                                    fetchedHash = Just (SourceHash "sha256-0VbVTzMw6sKdEvLlxbIvLR4yy2B1N+1MPXkFz49SOgQ="),
                                    fetchedSubpath = Nothing,
                                    fetchedPostFetch = Nothing
                                  }
                          },
                        Source
                          { sourceName = "nix-locale-archive.patch",
                            sourceOrigin =
                              SourceOriginNixpkgs
                                NixpkgsFile
                                  { nixpkgsFileRevision = Revision "4d32be5ef474bfdd57d7074c70e61e1f029b62af",
                                    nixpkgsFilePath = "pkgs/development/libraries/glibc/nix-locale-archive.patch"
                                  }
                          },
                        Source
                          { sourceName = "glibc-changes",
                            sourceOrigin = SourceOriginEdits "--- a/nscd/nscd.h\n+++ b/nscd/nscd.h\n@@ -1 +1 @@\n-#define _PATH_NSCDPID \"/var/run/nscd/nscd.pid\"\n+#define _PATH_NSCDPID \"/run/nscd/nscd.pid\"\n"
                          }
                      ]
                  }
              ],
            licensesShipped =
              [ Part
                  { partName = "bash",
                    partKind = PartKindOther,
                    partLicenses = [LicenseNameGPL3OrLater],
                    partText = Just "GNU GENERAL PUBLIC LICENSE",
                    partVendored = [],
                    partChanges =
                      Just
                        Changes
                          { changesDate = Just (ChangesDate (fromGregorian 2026 11 30)),
                            changesFiles = Nothing,
                            changesDiff = Nothing,
                            changesSummary = Nothing
                          },
                    partSources =
                      [ Source
                          { sourceName = "bash-5.3.tar.gz",
                            sourceOrigin =
                              SourceOriginFetched
                                Fetched
                                  { fetchedUrls = SourceUrl "https://ftpmirror.gnu.org/bash/bash-5.3.tar.gz" :| [],
                                    fetchedHash = Just (SourceHash "sha256-DVzYaWX4aaJs9k9Lcb57lvkKO6iz104n6OnZ1VUPMbo="),
                                    fetchedSubpath = Nothing,
                                    fetchedPostFetch = Nothing
                                  }
                          },
                        Source
                          { sourceName = "bash53-001",
                            sourceOrigin =
                              SourceOriginFetched
                                Fetched
                                  { fetchedUrls = SourceUrl "https://ftpmirror.gnu.org/bash/bash-5.3-patches/bash53-001" :| [],
                                    fetchedHash = Just (SourceHash "sha256-H2CENDZK+GubRciw6j+zsWX7gw0naX5s38esF97jKH8="),
                                    fetchedSubpath = Nothing,
                                    fetchedPostFetch = Nothing
                                  }
                          },
                        Source
                          { sourceName = "reverted.diff",
                            sourceOrigin =
                              SourceOriginFetched
                                Fetched
                                  { fetchedUrls = SourceUrl "https://git.savannah.gnu.org/cgit/bash.git/patch/?id=0000000" :| [],
                                    fetchedHash = Just (SourceHash "sha256-oC+bRjEHixv1QEFO9XAm4HHOwoiT+NkhknKGPydnZ5E="),
                                    fetchedSubpath = Nothing,
                                    fetchedPostFetch = Just "filterdiff --clean \"$out\" > \"$tmpfile\"\ninterdiff \"$tmpfile\" /dev/null > \"$out\"\n"
                                  }
                          }
                      ]
                  },
                Part
                  { partName = "perl",
                    partKind = PartKindOther,
                    partLicenses = [LicenseNameArtistic2],
                    partText = Just "The Artistic License 2.0",
                    partVendored = [],
                    partChanges =
                      Just
                        Changes
                          { changesDate = Just (ChangesDate (fromGregorian 2026 11 30)),
                            changesFiles = Nothing,
                            changesDiff = Just "--- a/Configure\n+++ b/Configure\n@@ -1 +1 @@\n-#! /bin/sh\n+#! /nix/store/eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee-bash-5.3p9/bin/sh\n",
                            changesSummary = Nothing
                          },
                    partSources =
                      [ Source
                          { sourceName = "source",
                            sourceOrigin =
                              SourceOriginGit
                                GitCheckout
                                  { gitCheckoutRepository = SourceUrl "https://github.com/Perl/perl5.git",
                                    gitCheckoutRevision = Revision "v5.40.0",
                                    gitCheckoutHash = Just (SourceHash "sha256-8uQSnHqAj1D9Mm4dDmN4XoYblxBy3Ihc7LTxsfBNvcU="),
                                    gitCheckoutSubpath = Nothing
                                  }
                          }
                      ]
                  },
                Part
                  { partName = "python3",
                    partKind = PartKindOther,
                    partLicenses = [LicenseNamePython2],
                    partText = Just "PYTHON SOFTWARE FOUNDATION LICENSE VERSION 2",
                    partVendored = [],
                    partChanges =
                      Just
                        Changes
                          { changesDate = Just (ChangesDate (fromGregorian 2026 11 30)),
                            changesFiles = Nothing,
                            changesDiff = Nothing,
                            changesSummary = Just "Applied no-ldconfig.patch."
                          },
                    partSources =
                      [ Source
                          { sourceName = "Python-3.13.9.tar.xz",
                            sourceOrigin =
                              SourceOriginFetched
                                Fetched
                                  { fetchedUrls = SourceUrl "https://www.python.org/ftp/python/3.13.9/Python-3.13.9.tar.xz" :| [],
                                    fetchedHash = Nothing,
                                    fetchedSubpath = Nothing,
                                    fetchedPostFetch = Nothing
                                  }
                          },
                        Source
                          { sourceName = "no-ldconfig.patch",
                            sourceOrigin =
                              SourceOriginNixpkgs
                                NixpkgsFile
                                  { nixpkgsFileRevision = Revision "4d32be5ef474bfdd57d7074c70e61e1f029b62af",
                                    nixpkgsFilePath = "pkgs/development/interpreters/python/cpython/3.13/no-ldconfig.patch"
                                  }
                          }
                      ]
                  },
                Part
                  { partName = "zlib",
                    partKind = PartKindOther,
                    partLicenses = [LicenseNameZlib],
                    partText = Just "Copyright (C) 1995-2024 Jean-loup Gailly and Mark Adler",
                    partVendored = [],
                    partChanges = Nothing,
                    partSources = []
                  },
                Part
                  { partName = "zlib",
                    partKind = PartKindOther,
                    partLicenses = [LicenseNameZlib],
                    partText = Just "Copyright (C) 1995-2026 Jean-loup Gailly and Mark Adler",
                    partVendored = [],
                    partChanges = Nothing,
                    partSources = []
                  }
              ],
            licensesEmbedded =
              [ Part
                  { partName = "bulma",
                    partKind = PartKindOther,
                    partLicenses = [LicenseNameMIT],
                    partText = Just "Copyright (c) 2023 Jeremy Thomas",
                    partVendored = [],
                    partChanges = Nothing,
                    partSources = []
                  }
              ],
            licensesServed =
              [ Part
                  { partName = "alpinejs",
                    partKind = PartKindOther,
                    partLicenses = [LicenseNameMIT],
                    partText = Just "Copyright (c) 2019-2021 Caleb Porzio and contributors",
                    partVendored = [],
                    partChanges = Nothing,
                    partSources = []
                  }
              ]
          }

  genValidSpec @Licenses
  genValidSpec @Part
  genValidSpec @PartKind
  genValidSpec @Changes
  genValidSpec @ChangesDate
  genValidSpec @VendoredPart
  genValidSpec @Section
  genValidSpec @Source
  genValidSpec @SourceOrigin
  genValidSpec @Fetched
  genValidSpec @GitCheckout
  genValidSpec @NixpkgsFile
  genValidSpec @SourceName
  genValidSpec @SourceUrl
  genValidSpec @SourceHash
  genValidSpec @Revision

  describe "Licenses" $ do
    it "reads back what it writes" $
      forAllValid $ \licenses ->
        eitherDecodeJSONViaCodec (encodeJSONViaCodec licenses) `shouldBe` Right (licenses :: Licenses)

    -- [check:ref LicensesFormat]
    -- [check:tag GoldenLicensesJson]
    -- Mutation is off for the code that refers to this, because this
    -- writes a value with every field, and every value reads back as
    -- written.
    -- Keep it covering every case when that code changes, or turn mutation
    -- back on there.
    it "writes the example as it always has" $
      pureGoldenLazyByteStringFile "test_resources/licenses/example.json" $
        JSON.encodePretty'
          JSON.defConfig
            { JSON.confIndent = JSON.Spaces 2,
              JSON.confCompare = compare,
              JSON.confTrailingNewline = True
            }
          (toJSONViaCodec exampleLicenses)

  describe "Source" $
    it "reads back what it writes" $
      forAllValid $ \source ->
        eitherDecodeJSONViaCodec (encodeJSONViaCodec source) `shouldBe` Right (source :: Source)

  describe "SourceOrigin" $
    it "reads back what it writes" $
      forAllValid $ \origin ->
        eitherDecodeJSONViaCodec (encodeJSONViaCodec origin) `shouldBe` Right (origin :: SourceOrigin)

  describe "ChangesDate" $
    it "is valid only in a year of four digits" $
      map (\year -> isValid (ChangesDate (fromGregorian year 1 1))) [-1, 0, 9999, 10000]
        `shouldBe` [False, True, True, False]

  describe "licensesSection" $
    it "picks each section" $
      map (`licensesSection` exampleLicenses) [minBound .. maxBound]
        `shouldBe` [ licensesStatic exampleLicenses,
                     licensesDynamic exampleLicenses,
                     licensesShipped exampleLicenses,
                     licensesEmbedded exampleLicenses,
                     licensesServed exampleLicenses
                   ]

  describe "renderSection" $
    it "names each section for its URL" $
      map renderSection [minBound .. maxBound]
        `shouldBe` ["static", "dynamic", "shipped", "embedded", "served"]

  describe "parseSection" $ do
    it "reads back what renderSection writes" $
      map (parseSection . renderSection) [minBound .. maxBound]
        `shouldBe` map Just [minBound .. maxBound]

    it "reads no other name" $
      parseSection "Static" `shouldBe` Nothing

  describe "renderReadLicensesError" $ do
    it "names the file it could not parse" $
      pureGoldenStringFile "test_resources/read-licenses-error/unparseable.txt" $
        renderReadLicensesError (ReadLicensesErrorUnparseable [absfile|/licenses.json|] "an error")

    it "names the file it could not read" $
      pureGoldenStringFile "test_resources/read-licenses-error/unreadable.txt" $
        renderReadLicensesError (ReadLicensesErrorUnreadable [absfile|/licenses.json|] "gone")

    it "names the file whose licenses are not valid" $
      pureGoldenStringFile "test_resources/read-licenses-error/invalid.txt" $
        renderReadLicensesError (ReadLicensesErrorInvalid [absfile|/licenses.json|] "a year of five digits")

  describe "readLicenses" $ do
    it "reads the example" $ do
      file <- makeAbsolute [relfile|test_resources/licenses/example.json|]
      readLicenses file `shouldReturn` Right exampleLicenses

    it "reads a file without parts" $ do
      file <- makeAbsolute [relfile|test_resources/licenses/empty.json|]
      readLicenses file `shouldReturn` Right (Licenses mempty mempty mempty mempty mempty)

    tempDirSpec "licensure" $ do
      it "refuses a file it cannot read, saying why" $ \tmp -> do
        let file = tmp </> [relfile|missing.json|]
        readLicenses file `shouldReturn` Left (ReadLicensesErrorUnreadable file (concat [fromAbsFile file, ": withBinaryFile: does not exist (No such file or directory)"]))

    let notValidDir = [reldir|test_resources/licenses-not-valid|]
    let notValidErrorDir = [reldir|test_resources/licenses-not-valid-error|]
    scenarioDir notValidDir $ \rf -> do
      errorFile <- liftIO $ replaceExtension ".txt" (notValidErrorDir </> rf)
      it (unwords ["refuses licenses that are not valid, saying why:", fromRelFile rf]) $
        goldenStringFile (fromRelFile errorFile) $ do
          af <- makeAbsolute (notValidDir </> rf)
          result <- readLicenses af
          case result of
            Left (ReadLicensesErrorInvalid erroredFile err) -> do
              erroredFile `shouldBe` af
              pure err
            Left err@(ReadLicensesErrorUnreadable _ _) -> expectationFailure (renderReadLicensesError err)
            Left err@(ReadLicensesErrorUnparseable _ _) -> expectationFailure (renderReadLicensesError err)
            Right licenses -> expectationFailure (unwords ["Expected a failure, but read:", show licenses])

    let invalidDir = [reldir|test_resources/licenses-invalid|]
    let errorDir = [reldir|test_resources/licenses-invalid-error|]
    scenarioDir invalidDir $ \rf -> do
      errorFile <- liftIO $ replaceExtension ".txt" (errorDir </> rf)
      it (unwords ["refuses", fromRelFile rf]) $
        goldenStringFile (fromRelFile errorFile) $ do
          af <- makeAbsolute (invalidDir </> rf)
          result <- readLicenses af
          case result of
            Left (ReadLicensesErrorUnparseable erroredFile err) -> do
              erroredFile `shouldBe` af
              pure err
            Left err@(ReadLicensesErrorUnreadable _ _) -> expectationFailure (renderReadLicensesError err)
            Left err@(ReadLicensesErrorInvalid _ _) -> expectationFailure (renderReadLicensesError err)
            Right licenses -> expectationFailure (unwords ["Expected a failure, but read:", show licenses])
