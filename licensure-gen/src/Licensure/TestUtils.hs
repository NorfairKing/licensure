{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Licensure.TestUtils
  ( exampleLicenses,
    everyObligation,
    emptyManifest,
    recipients,
    emptyFulfilments,
    readStorePathLines,
    readStoreScan,
  )
where

import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as Text
import Data.Time.Calendar (fromGregorian)
import Licensure
import Licensure.Fulfilments
import Licensure.License.Obligation
import Licensure.Manifest
import Licensure.Policy
import Licensure.Run (StoreScan (..))
import Path (Abs, File, Path, absdir, fromAbsFile)

-- | A short list of the kind the check writes, for a program that reads one
-- to test against, because a real one moves whenever nixpkgs does.
exampleLicenses :: Licenses
exampleLicenses =
  Licenses
    { licensesStatic =
        [ Part
            { partName = "aeson",
              partVersion = "2.2.3.0",
              partLicenses = [LicenseNameBSD3Clause],
              partText = Just "Copyright (c) 2011, MailRank, Inc.",
              partVendored = [],
              partChanges = Nothing,
              partSources = []
            },
          Part
            { partName = "libyaml-clib",
              partVersion = "0.2.5",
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
              partVersion = "2.42",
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
              partSources = ["/nix/store/6zxixmszg0vbhpaa8rxwfr05by9axj68-glibc-2.42.tar.xz"]
            }
        ],
      licensesShipped =
        [ Part
            { partName = "bash",
              partVersion = "5.3p9",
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
                [ "/nix/store/kwm524zjlnnq4yfhhmb5r14f2wxf8a2j-bash-5.3.tar.gz",
                  "/nix/store/2dq4hzsxkjycb5rw0hhn0ri9a6b0v1yp-bash53-001"
                ]
            },
          Part
            { partName = "perl",
              partVersion = "5.40.0",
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
              partSources = ["/nix/store/q2zqlbqb0a9pj2lb3vhgdk3dvqv0b6ic-perl-5.40.0.tar.gz"]
            },
          Part
            { partName = "python3",
              partVersion = "3.13.9",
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
              partSources = ["/nix/store/3m8b4kfbdl5w6pzrnjv0cq6phq4m5zr1-Python-3.13.9.tar.xz"]
            },
          Part
            { partName = "zlib",
              partVersion = "1.3.1",
              partLicenses = [LicenseNameZlib],
              partText = Just "Copyright (C) 1995-2024 Jean-loup Gailly and Mark Adler",
              partVendored = [],
              partChanges = Nothing,
              partSources = []
            },
          Part
            { partName = "zlib",
              partVersion = "1.3.2",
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
              partVersion = "1.0.4",
              partLicenses = [LicenseNameMIT],
              partText = Just "Copyright (c) 2023 Jeremy Thomas",
              partVendored = [],
              partChanges = Nothing,
              partSources = []
            }
        ]
    }

-- | A manifest with one audience, "recipients", who receive what is
-- distributed without our source, and one act, "distribution", that gives
-- nothing to them, and which lists nothing, for a test to add what it is
-- about to.
emptyManifest :: Manifest
emptyManifest =
  Manifest
    { manifestPolicy =
        Policy
          { policyDeclared = Map.empty,
            policyLicenseTerms = Map.empty
          },
      manifestAudiences = Map.singleton "recipients" recipients,
      manifestActs =
        Map.singleton
          "distribution"
          Act
            { actRoots = [],
              actDelivery = DeliveryCopies,
              actTo = "recipients" :| [],
              actFound = [],
              actClosure = StorePath "/nix/store/h-closure",
              actGenerated = Nothing
            },
      manifestPackages = [],
      manifestParts = Map.empty,
      manifestKnown = Map.empty,
      manifestKnownLicenseTerms = Map.empty,
      manifestExtraParts = [],
      manifestOpaque = [],
      manifestCargoMetadata = [],
      manifestOurPaths = [],
      manifestHaskellUnits = [],
      manifestGhcs = [],
      manifestCopyrightHeld = Map.empty,
      manifestSystemLibraries = Map.empty
    }

-- | Fulfilments that say nothing, for a test to add what it is about to.
emptyFulfilments :: Fulfilments
emptyFulfilments =
  Fulfilments
    { fulfilmentsSpdxDir = [absdir|/spdx|],
      fulfilmentsParts = Map.empty,
      fulfilmentsKnown = Map.empty,
      fulfilmentsModificationDate = Nothing
    }

-- | An audience that receives what is distributed, without our source, and is
-- charged for it, as licensure takes an audience to be by default, for a
-- test to change what it is about.
recipients :: Audience
recipients =
  Audience
    { audienceOwnSource = OwnSourceWithheld,
      audienceDelivery = DeliveryCopies,
      audienceAdvertising = AdvertisingNone,
      audienceUserProduct = UserProductNone,
      audienceCommercial = CommercialUse
    }

-- | The store paths a file lists, one per line.
readStorePathLines :: Path Abs File -> IO [StorePath]
readStorePathLines file = map (StorePath . Text.pack) . lines <$> readFile (fromAbsFile file)

-- | What the files of the runtime closure are, as files list the store paths
-- of each kind: those holding shared libraries, static archives, object
-- code, and scripts, with nothing loaded into any of them.
readStoreScan :: Path Abs File -> Path Abs File -> Path Abs File -> Path Abs File -> IO StoreScan
readStoreScan shared static objectCode scripts = do
  let readSet :: Path Abs File -> IO (Set.Set StorePath)
      readSet file = Set.fromList <$> readStorePathLines file
  sharedPaths <- readSet shared
  staticPaths <- readSet static
  objectPaths <- readSet objectCode
  scriptPaths <- readSet scripts
  pure
    StoreScan
      { storeScanLoads = Map.empty,
        storeScanShared = sharedPaths,
        storeScanStatic = staticPaths,
        storeScanObject = objectPaths,
        storeScanScripts = scriptPaths
      }

-- | Every obligation, with one license for what asks for a whole under it.
everyObligation :: [Obligation]
everyObligation =
  [ ObligationShown ShownNotice,
    ObligationShown ShownChangesMarked,
    ObligationShown ShownChangesDated,
    ObligationShown ShownChangedFiles,
    ObligationShown ShownChangesDiff,
    ObligationShown ShownChangesSummary,
    ObligationSourced SourcedSource,
    ObligationSourced SourcedNetworkSource,
    ObligationOfProgram OfProgramRelinkable,
    ObligationOfProgram (OfProgramCombinedUnder LicenseNameGPL3Only),
    ObligationOfProgram OfProgramWholeSource,
    ObligationOfProgram OfProgramWholeSourceRedistributable,
    ObligationOfProgram OfProgramModificationPermitted,
    ObligationOfProgram OfProgramNoParserGenerator,
    ObligationOfProgram OfProgramRuntimeNotices,
    ObligationOfProgram OfProgramReplaceable,
    ObligationAttested AttestedAdvertisingAcknowledgement,
    ObligationAttested AttestedMaterialsAcknowledgement,
    ObligationAttested AttestedInstallationInformation,
    ObligationAttested AttestedEligibleCompilation,
    ObligationAttested AttestedNoFurtherRestrictions,
    ObligationAttested AttestedNoConflictingObligations,
    ObligationAttested AttestedChangesLicensed,
    ObligationAttested AttestedBuildScripts,
    ObligationAttested AttestedDistinctName,
    ObligationAttested AttestedNotSoldAlone,
    ObligationAttested AttestedNoEndorsement
  ]
