{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | What a license can oblige us to, grouped by how it is met, and the
-- properties of each obligation that do not depend on the license it comes
-- from.
module Licensure.License.Obligation
  ( Obligation (..),
    Shown (..),
    Sourced (..),
    OfProgram (..),
    Attested (..),
    renderObligation,
    parseObligation,
    metBySource,
    SourceMeets (..),
    partOfSource,
    PartOfSource (..),
    asksWholeSource,
    WholeSource (..),
    Reach (..),
    obligationReach,
    renderOwedObligation,
    declarationName,
    parseDeclarationName,
  )
where

import Autodocodec
import Control.Applicative ((<|>))
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Validity
import GHC.Generics (Generic)
import Licensure.LicenseName

-- | What a license can oblige us to towards an audience, by how it is met.
data Obligation
  = -- | What a licenses page shows.
    ObligationShown !Shown
  | -- | What the sources that come along with what is distributed give.
    ObligationSourced !Sourced
  | -- | What a license asks of the program its code is compiled or loaded
    -- into, which is ours: only its source, its terms, or a declaration
    -- about it can meet it.
    ObligationOfProgram !OfProgram
  | -- | What only we can say of how we distribute what we do, whichever
    -- program it is part of, which the policy declares.
    ObligationAttested !Attested
  deriving (Show, Eq, Ord, Generic)

instance Validity Obligation

data Shown
  = -- | Show its notice: its copyright and license text.
    ShownNotice
  | -- | A notice that it was modified, where it was.
    ShownChangesMarked
  | -- | The date of the changes made to it, where it was modified.
    ShownChangesDated
  | -- | Notices naming the files changed in it, where it was modified.
    ShownChangedFiles
  | -- | How its files were changed, where it was modified.
    ShownChangesDiff
  | -- | A brief summary of the changes made to it, where it was modified.
    ShownChangesSummary
  deriving (Show, Eq, Ord, Generic)

instance Validity Shown

data Sourced
  = -- | Make its corresponding source available.
    SourcedSource
  | -- | Offer its source, and that of what it is part of, to those who use it
    -- over a network.
    SourcedNetworkSource
  | -- | Make its source available as part of the source of the whole it is
    -- compiled, loaded or embedded into, whose source the code under this
    -- license in that whole asks for.
    SourcedInWhole !LicenseName
  deriving (Show, Eq, Ord, Generic)

instance Validity Sourced

data OfProgram
  = -- | Make it possible to relink what it is compiled into with a modified
    -- version of it.
    OfProgramRelinkable
  | -- | Offer the whole of what it is compiled into or loaded into under this
    -- license.
    OfProgramCombinedUnder !LicenseName
  | -- | Make the source of what it is compiled or loaded into available,
    -- without that being offered under its license.
    OfProgramWholeSource
  | -- | That the source of what it is compiled or loaded into is freely
    -- redistributable, under reasonable conditions.
    OfProgramWholeSourceRedistributable
  | -- | Offer what it is compiled or loaded into under terms that permit
    -- modifying that for one's own use, and reverse engineering to debug
    -- such modifications.
    OfProgramModificationPermitted
  | -- | That what it is part of is not itself a parser generator that uses it
    -- as a parser skeleton, which is the condition of Bison's exception.
    OfProgramNoParserGenerator
  | -- | That what it is part of, where it shows copyright notices as it runs, or
    -- reads commands interactively, shows among them those its license asks
    -- for.
    OfProgramRuntimeNotices
  | -- | That what loads it uses the copy on the recipient's system, which they
    -- can replace with a modified version of it.
    OfProgramReplaceable
  deriving (Show, Eq, Ord, Generic)

instance Validity OfProgram

data Attested
  = -- | Acknowledge it in advertising that mentions what it does.
    AttestedAdvertisingAcknowledgement
  | -- | Acknowledge it, worded as its license asks, in the documentation and
    -- other material that comes with what it is part of or mentions it.
    AttestedMaterialsAcknowledgement
  | -- | Give what is needed to install a modified version of it in the
    -- consumer product it comes in.
    AttestedInstallationInformation
  | -- | That everything it is compiled into was compiled by what GCC's runtime
    -- exception calls an Eligible Compilation Process: by GCC, or by other
    -- GPL-compatible software, without a plugin or other tool that is not.
    -- It is the condition of that exception, which licensure cannot see, so
    -- it is owed where the exception is taken to hold.
    AttestedEligibleCompilation
  | -- | That no terms of ours, nor any technical measure, restrict what its
    -- license lets those who receive it do with it.
    AttestedNoFurtherRestrictions
  | -- | That no patent license, judgment or other obligation of ours conflicts
    -- with what its license asks, or limits the rights it gives those who
    -- receive it.
    AttestedNoConflictingObligations
  | -- | That the changes made to it are offered under its license, as it asks of
    -- a modified version, or meet what else it allows a modified version to
    -- be distributed on.
    AttestedChangesLicensed
  | -- | The scripts that control its compilation and installation, with its
    -- source, which its license counts as part of that.
    AttestedBuildScripts
  | -- | That a modified version of it, or what is derived from it, is not named
    -- or labelled so as to be taken for the original, by the names its license
    -- reserves.
    AttestedDistinctName
  | -- | That it is not sold by itself, nor licensed for a fee of its own.
    AttestedNotSoldAlone
  | -- | That the names its license reserves are not used to endorse or promote
    -- what holds it without permission.
    AttestedNoEndorsement
  deriving (Show, Eq, Ord, Generic)

instance Validity Attested

instance HasCodec Obligation where
  codec = bimapCodec (\name -> maybe (Left (unwords ["Unknown obligation:", Text.unpack name])) Right (parseObligation name)) renderObligation codec

-- [check:ref GoldenObligationTable]
{-# ANN renderObligation ("DisableMutations" :: String) #-}
renderObligation :: Obligation -> Text
renderObligation = \case
  ObligationShown shown -> case shown of
    ShownNotice -> "notice"
    ShownChangesMarked -> "changes-marked"
    ShownChangesDated -> "changes-dated"
    ShownChangedFiles -> "changed-files"
    ShownChangesDiff -> "changes-diff"
    ShownChangesSummary -> "changes-summary"
  ObligationSourced sourced -> case sourced of
    SourcedSource -> "source"
    SourcedNetworkSource -> "network-source"
    SourcedInWhole license -> Text.concat ["source-in-whole ", renderLicenseName license]
  ObligationOfProgram ofProgram -> case ofProgram of
    OfProgramCombinedUnder license -> Text.concat ["combined-under ", renderLicenseName license]
    OfProgramRelinkable -> "relinkable"
    OfProgramWholeSource -> "whole-source"
    OfProgramWholeSourceRedistributable -> "whole-source-redistributable"
    OfProgramModificationPermitted -> "modification-permitted"
    OfProgramReplaceable -> "replaceable"
    OfProgramRuntimeNotices -> "runtime-notices"
    OfProgramNoParserGenerator -> "no-parser-generator"
  ObligationAttested attested -> case attested of
    AttestedAdvertisingAcknowledgement -> "advertising-acknowledgement"
    AttestedMaterialsAcknowledgement -> "materials-acknowledgement"
    AttestedInstallationInformation -> "installation-information"
    AttestedEligibleCompilation -> "eligible-compilation"
    AttestedNoFurtherRestrictions -> "no-further-restrictions"
    AttestedNoConflictingObligations -> "no-conflicting-obligations"
    AttestedChangesLicensed -> "changes-licensed"
    AttestedBuildScripts -> "build-scripts"
    AttestedDistinctName -> "distinct-name"
    AttestedNotSoldAlone -> "not-sold-alone"
    AttestedNoEndorsement -> "no-endorsement"

-- [check:ref GoldenObligationTable]
{-# ANN parseObligation ("DisableMutations" :: String) #-}
parseObligation :: Text -> Maybe Obligation
parseObligation = \case
  "notice" -> Just (ObligationShown ShownNotice)
  "changes-marked" -> Just (ObligationShown ShownChangesMarked)
  "changes-dated" -> Just (ObligationShown ShownChangesDated)
  "changed-files" -> Just (ObligationShown ShownChangedFiles)
  "changes-diff" -> Just (ObligationShown ShownChangesDiff)
  "changes-summary" -> Just (ObligationShown ShownChangesSummary)
  "source" -> Just (ObligationSourced SourcedSource)
  "network-source" -> Just (ObligationSourced SourcedNetworkSource)
  "relinkable" -> Just (ObligationOfProgram OfProgramRelinkable)
  "whole-source" -> Just (ObligationOfProgram OfProgramWholeSource)
  "whole-source-redistributable" -> Just (ObligationOfProgram OfProgramWholeSourceRedistributable)
  "modification-permitted" -> Just (ObligationOfProgram OfProgramModificationPermitted)
  "replaceable" -> Just (ObligationOfProgram OfProgramReplaceable)
  "runtime-notices" -> Just (ObligationOfProgram OfProgramRuntimeNotices)
  "no-parser-generator" -> Just (ObligationOfProgram OfProgramNoParserGenerator)
  "advertising-acknowledgement" -> Just (ObligationAttested AttestedAdvertisingAcknowledgement)
  "materials-acknowledgement" -> Just (ObligationAttested AttestedMaterialsAcknowledgement)
  "installation-information" -> Just (ObligationAttested AttestedInstallationInformation)
  "eligible-compilation" -> Just (ObligationAttested AttestedEligibleCompilation)
  "no-further-restrictions" -> Just (ObligationAttested AttestedNoFurtherRestrictions)
  "no-conflicting-obligations" -> Just (ObligationAttested AttestedNoConflictingObligations)
  "changes-licensed" -> Just (ObligationAttested AttestedChangesLicensed)
  "build-scripts" -> Just (ObligationAttested AttestedBuildScripts)
  "distinct-name" -> Just (ObligationAttested AttestedDistinctName)
  "not-sold-alone" -> Just (ObligationAttested AttestedNotSoldAlone)
  "no-endorsement" -> Just (ObligationAttested AttestedNoEndorsement)
  name ->
    (ObligationOfProgram . OfProgramCombinedUnder . parseLicenseName <$> Text.stripPrefix "combined-under " name)
      <|> (ObligationSourced . SourcedInWhole . parseLicenseName <$> Text.stripPrefix "source-in-whole " name)

-- | Whether a part's own source coming along meets an obligation.
data SourceMeets = SourceMeets | SourceMeetsNot
  deriving (Eq)

-- | Whether an obligation is owed only as part of a part's source.
data PartOfSource = PartOfSource | PartOfSourceNot

-- | Whether an obligation asks for the source of the whole a part is in.
data WholeSource = WholeSourceAsked | WholeSourceNotAsked

-- [check:ref GoldenObligationTable]
{-# ANN metBySource ("DisableMutations" :: String) #-}

-- | Whether the part's own source, with its patches, coming along meets an
-- obligation; that source is also what is offered to those who use it over a
-- network.
-- It does not meet what asks about the changes made, because its patches are
-- not all its changes; a licenses page lists what of them is owed instead.
metBySource :: Obligation -> SourceMeets
metBySource = \case
  ObligationShown _ -> SourceMeetsNot
  ObligationSourced _ -> SourceMeets
  ObligationOfProgram _ -> SourceMeetsNot
  ObligationAttested _ -> SourceMeetsNot

-- [check:ref GoldenObligationTable]
{-# ANN partOfSource ("DisableMutations" :: String) #-}

-- | Whether an obligation is owed only as part of a part's source, so that it
-- falls away wherever the source is not owed, such as where it is offered
-- otherwise.
partOfSource :: Obligation -> PartOfSource
partOfSource = \case
  ObligationShown _ -> PartOfSourceNot
  ObligationSourced _ -> PartOfSource
  ObligationOfProgram _ -> PartOfSourceNot
  ObligationAttested attested -> case attested of
    AttestedAdvertisingAcknowledgement -> PartOfSourceNot
    AttestedMaterialsAcknowledgement -> PartOfSourceNot
    AttestedInstallationInformation -> PartOfSourceNot
    AttestedEligibleCompilation -> PartOfSourceNot
    AttestedNoFurtherRestrictions -> PartOfSourceNot
    AttestedNoConflictingObligations -> PartOfSourceNot
    AttestedChangesLicensed -> PartOfSourceNot
    AttestedBuildScripts -> PartOfSource
    AttestedDistinctName -> PartOfSourceNot
    AttestedNotSoldAlone -> PartOfSourceNot
    AttestedNoEndorsement -> PartOfSourceNot

-- [check:ref GoldenObligationTable]
{-# ANN asksWholeSource ("DisableMutations" :: String) #-}

-- | Whether an obligation asks for the source of the whole a part is in, with
-- the source of every other part in it: that the whole is offered under a
-- license, as the GPL's is with its source, or that the source of what it is
-- in is available, as Sleepycat's asks.
asksWholeSource :: Obligation -> WholeSource
asksWholeSource = \case
  ObligationShown _ -> WholeSourceNotAsked
  ObligationSourced _ -> WholeSourceNotAsked
  ObligationOfProgram ofProgram -> case ofProgram of
    OfProgramCombinedUnder _ -> WholeSourceAsked
    OfProgramWholeSource -> WholeSourceAsked
    OfProgramRelinkable -> WholeSourceNotAsked
    OfProgramWholeSourceRedistributable -> WholeSourceNotAsked
    OfProgramModificationPermitted -> WholeSourceNotAsked
    OfProgramReplaceable -> WholeSourceNotAsked
    OfProgramRuntimeNotices -> WholeSourceNotAsked
    OfProgramNoParserGenerator -> WholeSourceNotAsked
  ObligationAttested _ -> WholeSourceNotAsked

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

-- [check:ref GoldenObligationTable]
{-# ANN obligationReach ("DisableMutations" :: String) #-}
obligationReach :: Obligation -> Reach
obligationReach = \case
  ObligationShown _ -> ReachPart
  ObligationSourced sourced -> case sourced of
    SourcedSource -> ReachPart
    SourcedNetworkSource -> ReachOurs
    SourcedInWhole _ -> ReachPart
  ObligationOfProgram ofProgram -> case ofProgram of
    OfProgramCombinedUnder _ -> ReachWhole
    OfProgramRelinkable -> ReachOurs
    OfProgramWholeSource -> ReachOurs
    OfProgramWholeSourceRedistributable -> ReachOurs
    OfProgramModificationPermitted -> ReachOurs
    OfProgramReplaceable -> ReachOurs
    OfProgramRuntimeNotices -> ReachOurs
    OfProgramNoParserGenerator -> ReachWhole
  ObligationAttested attested -> case attested of
    AttestedAdvertisingAcknowledgement -> ReachPart
    AttestedMaterialsAcknowledgement -> ReachPart
    AttestedInstallationInformation -> ReachPart
    AttestedEligibleCompilation -> ReachOurs
    AttestedNoFurtherRestrictions -> ReachOurs
    AttestedNoConflictingObligations -> ReachOurs
    AttestedChangesLicensed -> ReachPart
    AttestedBuildScripts -> ReachPart
    AttestedDistinctName -> ReachPart
    AttestedNotSoldAlone -> ReachPart
    AttestedNoEndorsement -> ReachPart

-- [check:ref GoldenObligationTable]
{-# ANN renderOwedObligation ("DisableMutations" :: String) #-}

-- | What an obligation says is owed, as what follows "it owes them" in a
-- sentence.
renderOwedObligation :: Obligation -> String
renderOwedObligation = \case
  ObligationShown shown -> case shown of
    ShownNotice -> "its notice"
    ShownChangesMarked -> "a notice that it was modified"
    ShownChangesDated -> "the date of the changes made to it"
    ShownChangedFiles -> "notices naming the files changed in it"
    ShownChangesDiff -> "how its files were changed"
    ShownChangesSummary -> "a brief summary of the changes made to it"
  ObligationSourced sourced -> case sourced of
    SourcedSource -> "its source"
    SourcedNetworkSource -> "its source, as they use it over a network"
    SourcedInWhole license -> unwords ["its source, as part of the whole that code under", Text.unpack (renderLicenseName license), "is compiled or loaded into, whose source that license asks for"]
  ObligationOfProgram ofProgram -> case ofProgram of
    OfProgramCombinedUnder license -> unwords ["that the whole of what it is compiled or loaded into is offered under", Text.unpack (renderLicenseName license)]
    OfProgramRelinkable -> "that what it is compiled into can be relinked with a modified version of it"
    OfProgramWholeSource -> "the source of what it is compiled or loaded into"
    OfProgramWholeSourceRedistributable -> "that the source of what it is compiled or loaded into may be redistributed freely, under reasonable conditions"
    OfProgramModificationPermitted -> "that what it is compiled or loaded into may be modified for their own use, and reverse engineered to debug that"
    OfProgramReplaceable -> "that what loads it uses the copy of it on their system, which they can replace with a modified version of it"
    OfProgramRuntimeNotices -> "that what it is part of, where it shows copyright notices as it runs or reads commands interactively, shows among them those its license asks for"
    OfProgramNoParserGenerator -> "that what it is part of is not itself a parser generator that uses it as a parser skeleton"
  ObligationAttested attested -> case attested of
    AttestedAdvertisingAcknowledgement -> "its acknowledgement in advertising that mentions what it does"
    AttestedMaterialsAcknowledgement -> "its acknowledgement, worded as its license asks, in the documentation and other material that comes with what it is part of or mentions it"
    AttestedInstallationInformation -> "what is needed to install a modified version of it in the consumer product it comes in"
    AttestedEligibleCompilation -> "that everything it is compiled into was compiled by GCC, or by other GPL-compatible software alone, as its exception's Eligible Compilation Process asks"
    AttestedNoFurtherRestrictions -> "that no terms of ours, nor any technical measure, restrict what its license lets them do with it"
    AttestedNoConflictingObligations -> "that no patent license, judgment or other obligation of ours conflicts with what its license asks, or limits the rights it gives them"
    AttestedChangesLicensed -> "that the changes made to it are offered under its license, or meet what else it allows a modified version to be distributed on"
    AttestedBuildScripts -> "the scripts that control its compilation and installation, with its source"
    AttestedDistinctName -> "that a modified version of it, or what is derived from it, is not named or labelled so as to be taken for the original, by the names its license reserves"
    AttestedNotSoldAlone -> "that it is not sold by itself, nor licensed for a fee of its own"
    AttestedNoEndorsement -> "that the names its license reserves are not used to endorse or promote what holds it without permission"

-- [check:ref GoldenObligationTable]
{-# ANN declarationName ("DisableMutations" :: String) #-}

-- | The name by which policy.declared says how we meet an obligation, for one
-- that no licenses page can meet in every case, and that a declaration can.
declarationName :: Obligation -> Maybe Text
declarationName = \case
  ObligationShown _ -> Nothing
  ObligationSourced _ -> Nothing
  ObligationOfProgram ofProgram -> case ofProgram of
    OfProgramCombinedUnder _ -> Nothing
    OfProgramRelinkable -> Just "relinkable"
    OfProgramWholeSource -> Nothing
    OfProgramWholeSourceRedistributable -> Just "wholeSourceRedistributable"
    OfProgramModificationPermitted -> Just "modificationPermitted"
    OfProgramReplaceable -> Nothing
    OfProgramRuntimeNotices -> Just "runtimeNotices"
    OfProgramNoParserGenerator -> Just "notAParserGenerator"
  ObligationAttested attested -> Just $ case attested of
    AttestedAdvertisingAcknowledgement -> "advertisingAcknowledgement"
    AttestedMaterialsAcknowledgement -> "materialsAcknowledgement"
    AttestedInstallationInformation -> "installationInformation"
    AttestedEligibleCompilation -> "eligibleCompilation"
    AttestedNoFurtherRestrictions -> "noFurtherRestrictions"
    AttestedNoConflictingObligations -> "noConflictingObligations"
    AttestedChangesLicensed -> "changesLicensed"
    AttestedBuildScripts -> "buildScripts"
    AttestedDistinctName -> "distinctName"
    AttestedNotSoldAlone -> "notSoldAlone"
    AttestedNoEndorsement -> "noEndorsement"

-- [check:ref GoldenObligationTable]
{-# ANN parseDeclarationName ("DisableMutations" :: String) #-}
parseDeclarationName :: Text -> Maybe Obligation
parseDeclarationName = \case
  "relinkable" -> Just (ObligationOfProgram OfProgramRelinkable)
  "wholeSourceRedistributable" -> Just (ObligationOfProgram OfProgramWholeSourceRedistributable)
  "modificationPermitted" -> Just (ObligationOfProgram OfProgramModificationPermitted)
  "runtimeNotices" -> Just (ObligationOfProgram OfProgramRuntimeNotices)
  "notAParserGenerator" -> Just (ObligationOfProgram OfProgramNoParserGenerator)
  "advertisingAcknowledgement" -> Just (ObligationAttested AttestedAdvertisingAcknowledgement)
  "materialsAcknowledgement" -> Just (ObligationAttested AttestedMaterialsAcknowledgement)
  "installationInformation" -> Just (ObligationAttested AttestedInstallationInformation)
  "eligibleCompilation" -> Just (ObligationAttested AttestedEligibleCompilation)
  "noFurtherRestrictions" -> Just (ObligationAttested AttestedNoFurtherRestrictions)
  "noConflictingObligations" -> Just (ObligationAttested AttestedNoConflictingObligations)
  "changesLicensed" -> Just (ObligationAttested AttestedChangesLicensed)
  "buildScripts" -> Just (ObligationAttested AttestedBuildScripts)
  "distinctName" -> Just (ObligationAttested AttestedDistinctName)
  "notSoldAlone" -> Just (ObligationAttested AttestedNotSoldAlone)
  "noEndorsement" -> Just (ObligationAttested AttestedNoEndorsement)
  _ -> Nothing
