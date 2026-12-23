{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Licensure.TestUtils
  ( everyObligation,
    stating,
    emptyManifest,
    recipients,
    emptyFulfilments,
    readStoreScan,
  )
where

import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Licensure
import Licensure.Fulfilments
import Licensure.License.Obligation
import Licensure.Literals ()
import Licensure.Manifest
import Licensure.Policy
import Licensure.Run (StoreScan (..), readStorePaths)
import Path (Abs, File, Path, absdir)

-- | A manifest with one audience, who receive what is distributed without
-- our source, and one act that gives nothing to them and lists nothing, for
-- a test to add what it is about to.
emptyManifest :: Manifest
emptyManifest =
  Manifest
    { manifestPolicy =
        emptyPolicy,
      manifestAudiences = Map.singleton "recipients" recipients,
      manifestActs =
        Map.singleton
          "distribution"
          Act
            { actRoots = [],
              actDelivery = DeliveryCopies,
              actTo = "recipients" :| [],
              actFound = [],
              actExtraRoots = [],
              actParts = Map.empty,
              actClosure = StorePath "/nix/store/h-closure",
              actGenerated = [],
              actHandsOn = HandsOnClosure
            },
      manifestPackages = [],
      manifestToolsOnly = [],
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
      fulfilmentsActs = Map.empty,
      fulfilmentsKnown = Map.empty,
      fulfilmentsModificationDate = Nothing,
      fulfilmentsMirrors = Map.empty,
      fulfilmentsPatchNormalisation = ""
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
      audienceCommercial = CommercialUse,
      audienceOwes = OwesWhatLicensesAsk
    }

-- | A store scan read from four files listing the store paths that hold
-- shared libraries, static archives, object code and scripts, with nothing
-- loaded into any of them.
readStoreScan :: Path Abs File -> Path Abs File -> Path Abs File -> Path Abs File -> IO StoreScan
readStoreScan shared static objectCode scripts = do
  let readSet :: Path Abs File -> IO (Set StorePath)
      readSet file = Set.fromList <$> readStorePaths file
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
    ObligationSourced (SourcedInWhole LicenseNameGPL3Only),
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

-- | A policy stating each setting given as meaning its obligation is met, or
-- not, and nothing else.
stating :: [(Setting, Stated)] -> Policy
stating settings =
  emptyPolicy
    { policyClaims = Map.fromList [(claim, stated) | (SettingClaim claim, stated) <- settings],
      policyRuntimeNotices = case [stated | (SettingShowsRuntimeNotices, stated) <- settings] of
        [] -> Nothing
        StatedMet : _ -> Just RuntimeNoticesIncludingThoseLicensesAsk
        StatedUnmet : _ -> Just RuntimeNoticesOmittingThoseLicensesAsk
    }
