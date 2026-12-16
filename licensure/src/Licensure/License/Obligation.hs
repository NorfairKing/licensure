{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | What a license can oblige us to, and what holds of each obligation
-- whichever license it comes from, each as one function over every
-- obligation.
module Licensure.License.Obligation
  ( Obligation (..),
    renderObligation,
    parseObligation,
    metBySource,
    partOfSource,
    Reach (..),
    obligationReach,
    renderOwedObligation,
    declarationName,
    parseDeclarationName,
  )
where

import Autodocodec
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Validity
import GHC.Generics (Generic)
import Licensure.LicenseName

-- | What a license can oblige us to towards an audience.
data Obligation
  = -- | Show its notice: its copyright and license text.
    ObligationNotice
  | -- | Make its corresponding source available.
    ObligationSource
  | -- | A notice that it was modified, where it was.
    ObligationChangesMarked
  | -- | The date of the changes made to it, where it was modified.
    ObligationChangesDated
  | -- | Notices naming the files changed in it, where it was modified.
    ObligationChangedFiles
  | -- | How its files were changed, where it was modified.
    ObligationChangesDiff
  | -- | A brief summary of the changes made to it, where it was modified.
    ObligationChangesSummary
  | -- | Make it possible to relink what it is compiled into with a modified
    -- version of it.
    ObligationRelinkable
  | -- | Offer the whole of what it is compiled into or loaded into under this
    -- license.
    ObligationCombinedUnder !LicenseName
  | -- | Offer its source, and that of what it is part of, to those who use it
    -- over a network.
    ObligationNetworkSource
  | -- | Acknowledge it in advertising that mentions what it does.
    ObligationAdvertisingAcknowledgement
  | -- | Acknowledge it, worded as its license asks, in the documentation and
    -- other material that comes with what it is part of or mentions it.
    ObligationMaterialsAcknowledgement
  | -- | Give what is needed to install a modified version of it in the
    -- consumer product it comes in.
    ObligationInstallationInformation
  | -- | Make the source of what it is compiled or loaded into available,
    -- without that being offered under its license.
    ObligationWholeSource
  | -- | That the source of what it is compiled or loaded into is freely
    -- redistributable, under reasonable conditions.
    ObligationWholeSourceRedistributable
  | -- | Offer what it is compiled or loaded into under terms that permit
    -- modifying that for one's own use, and reverse engineering to debug
    -- such modifications.
    ObligationModificationPermitted
  | -- | That everything it is compiled into was compiled by what GCC's runtime
    -- exception calls an Eligible Compilation Process: by GCC, or by other
    -- GPL-compatible software, without a plugin or other tool that is not.
    -- It is the condition of that exception, which licensure cannot see, so
    -- it is owed where the exception is taken to hold.
    ObligationEligibleCompilation
  | -- | That what it is part of is not itself a parser generator that uses it
    -- as a parser skeleton, which is the condition of Bison's exception.
    ObligationNoParserGenerator
  | -- | That no terms of ours, nor any technical measure, restrict what its
    -- license lets those who receive it do with it.
    ObligationNoFurtherRestrictions
  | -- | That no patent license, judgment or other obligation of ours conflicts
    -- with what its license asks, or limits the rights it gives those who
    -- receive it.
    ObligationNoConflictingObligations
  | -- | That what it is part of, where it shows copyright notices as it runs, or
    -- reads commands interactively, shows among them those its license asks
    -- for.
    ObligationRuntimeNotices
  | -- | That the changes made to it are offered under its license, as it asks of
    -- a modified version, or meet what else it allows a modified version to
    -- be distributed on.
    ObligationChangesLicensed
  | -- | The scripts that control its compilation and installation, with its
    -- source, which its license counts as part of that.
    ObligationBuildScripts
  | -- | That what loads it uses the copy of it on their system, which they can
    -- replace with a modified version of it.
    ObligationReplaceable
  | -- | That a modified version of it, or what is derived from it, is not named
    -- or labelled so as to be taken for the original, by the names its license
    -- reserves.
    ObligationDistinctName
  | -- | That it is not sold by itself, nor licensed for a fee of its own.
    ObligationNotSoldAlone
  | -- | That the names its license reserves are not used to endorse or promote
    -- what holds it without permission.
    ObligationNoEndorsement
  deriving (Show, Eq, Ord, Generic)

instance Validity Obligation

instance HasCodec Obligation where
  codec = bimapCodec (\name -> maybe (Left (unwords ["Unknown obligation:", Text.unpack name])) Right (parseObligation name)) renderObligation codec

{-# ANN renderObligation ("DisableMutations" :: String) #-}
renderObligation :: Obligation -> Text
renderObligation = \case
  ObligationNotice -> "notice"
  ObligationSource -> "source"
  ObligationChangesMarked -> "changes-marked"
  ObligationChangesDated -> "changes-dated"
  ObligationChangedFiles -> "changed-files"
  ObligationChangesDiff -> "changes-diff"
  ObligationChangesSummary -> "changes-summary"
  ObligationRelinkable -> "relinkable"
  ObligationCombinedUnder license -> Text.concat ["combined-under ", renderLicenseName license]
  ObligationNetworkSource -> "network-source"
  ObligationAdvertisingAcknowledgement -> "advertising-acknowledgement"
  ObligationMaterialsAcknowledgement -> "materials-acknowledgement"
  ObligationInstallationInformation -> "installation-information"
  ObligationWholeSource -> "whole-source"
  ObligationWholeSourceRedistributable -> "whole-source-redistributable"
  ObligationModificationPermitted -> "modification-permitted"
  ObligationEligibleCompilation -> "eligible-compilation"
  ObligationNoParserGenerator -> "no-parser-generator"
  ObligationNoFurtherRestrictions -> "no-further-restrictions"
  ObligationNoConflictingObligations -> "no-conflicting-obligations"
  ObligationRuntimeNotices -> "runtime-notices"
  ObligationChangesLicensed -> "changes-licensed"
  ObligationBuildScripts -> "build-scripts"
  ObligationReplaceable -> "replaceable"
  ObligationDistinctName -> "distinct-name"
  ObligationNotSoldAlone -> "not-sold-alone"
  ObligationNoEndorsement -> "no-endorsement"

parseObligation :: Text -> Maybe Obligation
parseObligation = \case
  "notice" -> Just ObligationNotice
  "source" -> Just ObligationSource
  "changes-marked" -> Just ObligationChangesMarked
  "changes-dated" -> Just ObligationChangesDated
  "changed-files" -> Just ObligationChangedFiles
  "changes-diff" -> Just ObligationChangesDiff
  "changes-summary" -> Just ObligationChangesSummary
  "relinkable" -> Just ObligationRelinkable
  "network-source" -> Just ObligationNetworkSource
  "advertising-acknowledgement" -> Just ObligationAdvertisingAcknowledgement
  "materials-acknowledgement" -> Just ObligationMaterialsAcknowledgement
  "installation-information" -> Just ObligationInstallationInformation
  "whole-source" -> Just ObligationWholeSource
  "whole-source-redistributable" -> Just ObligationWholeSourceRedistributable
  "modification-permitted" -> Just ObligationModificationPermitted
  "eligible-compilation" -> Just ObligationEligibleCompilation
  "no-parser-generator" -> Just ObligationNoParserGenerator
  "no-further-restrictions" -> Just ObligationNoFurtherRestrictions
  "no-conflicting-obligations" -> Just ObligationNoConflictingObligations
  "runtime-notices" -> Just ObligationRuntimeNotices
  "changes-licensed" -> Just ObligationChangesLicensed
  "build-scripts" -> Just ObligationBuildScripts
  "replaceable" -> Just ObligationReplaceable
  "distinct-name" -> Just ObligationDistinctName
  "not-sold-alone" -> Just ObligationNotSoldAlone
  "no-endorsement" -> Just ObligationNoEndorsement
  name -> ObligationCombinedUnder . parseLicenseName <$> Text.stripPrefix "combined-under " name

-- | Whether an obligation is met by the source of a part coming along: its
-- own, which comes with its patches, and which is what is offered to those
-- who use it over a network.
-- What was changed in it is not: its patches are not all its changes, and a
-- licenses page lists what of them is owed instead.
metBySource :: Obligation -> Bool
metBySource = \case
  ObligationNotice -> False
  ObligationSource -> True
  ObligationChangesMarked -> False
  ObligationChangesDated -> False
  ObligationChangedFiles -> False
  ObligationChangesDiff -> False
  ObligationChangesSummary -> False
  ObligationRelinkable -> False
  ObligationCombinedUnder _ -> False
  ObligationNetworkSource -> True
  ObligationAdvertisingAcknowledgement -> False
  ObligationMaterialsAcknowledgement -> False
  ObligationInstallationInformation -> False
  ObligationWholeSource -> False
  ObligationWholeSourceRedistributable -> False
  ObligationModificationPermitted -> False
  ObligationEligibleCompilation -> False
  ObligationNoParserGenerator -> False
  ObligationNoFurtherRestrictions -> False
  ObligationNoConflictingObligations -> False
  ObligationRuntimeNotices -> False
  ObligationChangesLicensed -> False
  ObligationBuildScripts -> False
  ObligationReplaceable -> False
  ObligationDistinctName -> False
  ObligationNotSoldAlone -> False
  ObligationNoEndorsement -> False

-- | Whether an obligation is owed as part of the source of a part, so that
-- where that is not owed, such as where it is offered otherwise, neither is
-- it.
partOfSource :: Obligation -> Bool
partOfSource = \case
  ObligationNotice -> False
  ObligationSource -> True
  ObligationChangesMarked -> False
  ObligationChangesDated -> False
  ObligationChangedFiles -> False
  ObligationChangesDiff -> False
  ObligationChangesSummary -> False
  ObligationRelinkable -> False
  ObligationCombinedUnder _ -> False
  ObligationNetworkSource -> True
  ObligationAdvertisingAcknowledgement -> False
  ObligationMaterialsAcknowledgement -> False
  ObligationInstallationInformation -> False
  ObligationWholeSource -> False
  ObligationWholeSourceRedistributable -> False
  ObligationModificationPermitted -> False
  ObligationEligibleCompilation -> False
  ObligationNoParserGenerator -> False
  ObligationNoFurtherRestrictions -> False
  ObligationNoConflictingObligations -> False
  ObligationRuntimeNotices -> False
  ObligationChangesLicensed -> False
  ObligationBuildScripts -> True
  ObligationReplaceable -> False
  ObligationDistinctName -> False
  ObligationNotSoldAlone -> False
  ObligationNoEndorsement -> False

-- | How far beyond a part what an obligation asks of us reaches, which is
-- what licensure weighs first when it takes a choice of a part's licenses.
data Reach
  = -- | Only the part, and how we show it.
    ReachPart
  | -- | What is ours: its source, or the terms it is offered under.
    ReachOurs
  | -- | The whole of what the part is compiled or loaded into.
    ReachWhole
  deriving (Eq)

obligationReach :: Obligation -> Reach
obligationReach = \case
  ObligationNotice -> ReachPart
  ObligationSource -> ReachPart
  ObligationChangesMarked -> ReachPart
  ObligationChangesDated -> ReachPart
  ObligationChangedFiles -> ReachPart
  ObligationChangesDiff -> ReachPart
  ObligationChangesSummary -> ReachPart
  ObligationRelinkable -> ReachOurs
  ObligationCombinedUnder _ -> ReachWhole
  ObligationNetworkSource -> ReachOurs
  ObligationAdvertisingAcknowledgement -> ReachPart
  ObligationMaterialsAcknowledgement -> ReachPart
  ObligationInstallationInformation -> ReachPart
  ObligationWholeSource -> ReachOurs
  ObligationWholeSourceRedistributable -> ReachOurs
  ObligationModificationPermitted -> ReachOurs
  ObligationEligibleCompilation -> ReachOurs
  ObligationNoParserGenerator -> ReachWhole
  ObligationNoFurtherRestrictions -> ReachOurs
  ObligationNoConflictingObligations -> ReachOurs
  ObligationRuntimeNotices -> ReachOurs
  ObligationChangesLicensed -> ReachPart
  ObligationBuildScripts -> ReachPart
  ObligationReplaceable -> ReachOurs
  ObligationDistinctName -> ReachPart
  ObligationNotSoldAlone -> ReachPart
  ObligationNoEndorsement -> ReachPart

{-# ANN renderOwedObligation ("DisableMutations" :: String) #-}

-- | What an obligation says is owed, as what follows "it owes them" in a
-- sentence.
renderOwedObligation :: Obligation -> String
renderOwedObligation = \case
  ObligationNotice -> "its notice"
  ObligationSource -> "its source"
  ObligationChangesMarked -> "a notice that it was modified"
  ObligationChangesDated -> "the date of the changes made to it"
  ObligationChangedFiles -> "notices naming the files changed in it"
  ObligationChangesDiff -> "how its files were changed"
  ObligationChangesSummary -> "a brief summary of the changes made to it"
  ObligationRelinkable -> "that what it is compiled into can be relinked with a modified version of it"
  ObligationCombinedUnder license -> unwords ["that the whole of what it is compiled or loaded into is offered under", Text.unpack (renderLicenseName license)]
  ObligationNetworkSource -> "its source, and that of what it is part of, as they use it over a network"
  ObligationAdvertisingAcknowledgement -> "its acknowledgement in advertising that mentions what it does"
  ObligationMaterialsAcknowledgement -> "its acknowledgement, worded as its license asks, in the documentation and other material that comes with what it is part of or mentions it"
  ObligationInstallationInformation -> "what is needed to install a modified version of it in the consumer product it comes in"
  ObligationWholeSource -> "the source of what it is compiled or loaded into"
  ObligationWholeSourceRedistributable -> "that the source of what it is compiled or loaded into may be redistributed freely, under reasonable conditions"
  ObligationModificationPermitted -> "that what it is compiled or loaded into may be modified for their own use, and reverse engineered to debug that"
  ObligationEligibleCompilation -> "that everything it is compiled into was compiled by GCC, or by other GPL-compatible software alone, as its exception's Eligible Compilation Process asks"
  ObligationNoParserGenerator -> "that what it is part of is not itself a parser generator that uses it as a parser skeleton"
  ObligationNoFurtherRestrictions -> "that no terms of ours, nor any technical measure, restrict what its license lets them do with it"
  ObligationNoConflictingObligations -> "that no patent license, judgment or other obligation of ours conflicts with what its license asks, or limits the rights it gives them"
  ObligationRuntimeNotices -> "that what it is part of, where it shows copyright notices as it runs or reads commands interactively, shows among them those its license asks for"
  ObligationChangesLicensed -> "that the changes made to it are offered under its license, or meet what else it allows a modified version to be distributed on"
  ObligationBuildScripts -> "the scripts that control its compilation and installation, with its source"
  ObligationReplaceable -> "that what loads it uses the copy of it on their system, which they can replace with a modified version of it"
  ObligationDistinctName -> "that a modified version of it, or what is derived from it, is not named or labelled so as to be taken for the original, by the names its license reserves"
  ObligationNotSoldAlone -> "that it is not sold by itself, nor licensed for a fee of its own"
  ObligationNoEndorsement -> "that the names its license reserves are not used to endorse or promote what holds it without permission"

-- | The name under policy.declared by which the policy says how we meet an
-- obligation, for one that no licenses page can meet in every case, and that
-- a declaration can.
declarationName :: Obligation -> Maybe Text
declarationName = \case
  ObligationNotice -> Nothing
  ObligationSource -> Nothing
  ObligationChangesMarked -> Nothing
  ObligationChangesDated -> Nothing
  ObligationChangedFiles -> Nothing
  ObligationChangesDiff -> Nothing
  ObligationChangesSummary -> Nothing
  ObligationRelinkable -> Just "relinkable"
  ObligationCombinedUnder _ -> Nothing
  ObligationNetworkSource -> Nothing
  ObligationAdvertisingAcknowledgement -> Just "advertisingAcknowledgement"
  ObligationMaterialsAcknowledgement -> Just "materialsAcknowledgement"
  ObligationInstallationInformation -> Just "installationInformation"
  ObligationWholeSource -> Nothing
  ObligationWholeSourceRedistributable -> Just "wholeSourceRedistributable"
  ObligationModificationPermitted -> Just "modificationPermitted"
  ObligationEligibleCompilation -> Just "eligibleCompilation"
  ObligationNoParserGenerator -> Just "notAParserGenerator"
  ObligationNoFurtherRestrictions -> Just "noFurtherRestrictions"
  ObligationNoConflictingObligations -> Just "noConflictingObligations"
  ObligationRuntimeNotices -> Just "runtimeNotices"
  ObligationChangesLicensed -> Just "changesLicensed"
  ObligationBuildScripts -> Just "buildScripts"
  ObligationReplaceable -> Just "replaceable"
  ObligationDistinctName -> Just "distinctName"
  ObligationNotSoldAlone -> Just "notSoldAlone"
  ObligationNoEndorsement -> Just "noEndorsement"

parseDeclarationName :: Text -> Maybe Obligation
parseDeclarationName = \case
  "relinkable" -> Just ObligationRelinkable
  "advertisingAcknowledgement" -> Just ObligationAdvertisingAcknowledgement
  "materialsAcknowledgement" -> Just ObligationMaterialsAcknowledgement
  "installationInformation" -> Just ObligationInstallationInformation
  "modificationPermitted" -> Just ObligationModificationPermitted
  "eligibleCompilation" -> Just ObligationEligibleCompilation
  "notAParserGenerator" -> Just ObligationNoParserGenerator
  "wholeSourceRedistributable" -> Just ObligationWholeSourceRedistributable
  "noFurtherRestrictions" -> Just ObligationNoFurtherRestrictions
  "noConflictingObligations" -> Just ObligationNoConflictingObligations
  "runtimeNotices" -> Just ObligationRuntimeNotices
  "changesLicensed" -> Just ObligationChangesLicensed
  "buildScripts" -> Just ObligationBuildScripts
  "replaceable" -> Just ObligationReplaceable
  "distinctName" -> Just ObligationDistinctName
  "notSoldAlone" -> Just ObligationNotSoldAlone
  "noEndorsement" -> Just ObligationNoEndorsement
  _ -> Nothing
