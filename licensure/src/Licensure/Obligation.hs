-- | Whether we can meet what a license obliges us to.
module Licensure.Obligation
  ( OurWork (..),
    Incompatibility (..),
    ourWorkIncompatibility,
    Unmet (..),
    unmetBy,
  )
where

import Data.Containers.ListUtils (nubOrdOn)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import Licensure
import Licensure.License
import Licensure.Licenses
import Licensure.Policy

-- | The licenses what is ours is offered under, as the licenses of what is
-- distributed and of what we hold the copyright of say, each a choice of
-- conjunctions, where each of them permits every act, or else that it is
-- offered under none.
data OurWork
  = OurWorkLicensed !(NonEmpty (NonEmpty [LicenseName]))
  | OurWorkProprietary

-- | Why what is ours may not be offered under a license.
data Incompatibility
  = IncompatibilityProprietary
  | -- | The licenses of a part of ours, of each choice it has, that may not.
    IncompatibilityRefused !(NonEmpty Refusal)
  deriving (Show, Eq)

-- | Why what is ours may not be offered under a license towards an
-- audience, as the whole of what something under that license is compiled
-- or loaded into, if it may not: some part of ours has no choice of licenses
-- that each permit that.
-- What is ours is compiled into what is distributed, as the code its own
-- authors release, in object form.
ourWorkIncompatibility :: Policy -> OurWork -> Audience -> LicenseName -> Maybe Incompatibility
ourWorkIncompatibility policy ourWork audience target = case ourWork of
  OurWorkProprietary -> Just IncompatibilityProprietary
  OurWorkLicensed packages ->
    let refusalOf :: LicenseName -> Maybe Refusal
        refusalOf license = combinationRefusal policy (activityOf SectionStatic FormObject ModifiedUnchanged audience) license target
        refusalsOf :: [LicenseName] -> [Refusal]
        refusalsOf = mapMaybe refusalOf
        refused =
          [ refusal
          | choices <- NE.toList packages,
            not (any (null . refusalsOf) choices),
            choice <- NE.toList choices,
            refusal <- refusalsOf choice
          ]
     in IncompatibilityRefused <$> NE.nonEmpty (nubOrdOn refusalLicense refused)

-- | Why an obligation cannot be met for an audience.
data Unmet
  = -- | It needs that audience to receive the source of what is ours.
    UnmetWithoutOwnSource
  | -- | It needs that audience to receive the source of what is ours, or
    -- the policy to declare how we give them what relinking needs.
    UnmetWithoutRelinking
  | -- | It needs that audience to receive the source of what is ours, or
    -- the policy to declare how they can replace a loaded copy otherwise.
    UnmetWithoutReplacing
  | -- | What is ours may not be offered under that license.
    UnmetOurWorkIncompatible !Incompatibility
  | -- | No licenses page can meet it, and the policy does not declare how we
    -- do.
    UnmetUndeclared
  deriving (Show, Eq)

-- | Why we cannot meet an obligation towards an audience, if we cannot: a
-- notice, a source and what was changed in a part licensure lists, but
-- relinking and offering the whole of what something is part of needs that
-- audience to have the source of what is ours, and what no licenses page can
-- meet needs the policy to declare how we do, which then meets it.
unmetBy :: Policy -> OurWork -> Audience -> Obligation -> Maybe Unmet
unmetBy policy ourWork audience obligation =
  let ownSource = case audienceOwnSource audience of
        OwnSourceReceived -> Nothing
        OwnSourceWithheld -> Just UnmetWithoutOwnSource
   in case Map.lookup obligation (policyDeclared policy) of
        Just _ -> Nothing
        Nothing -> case obligation of
          ObligationNotice -> Nothing
          ObligationSource -> Nothing
          ObligationChangesMarked -> Nothing
          ObligationChangesDated -> Nothing
          ObligationChangedFiles -> Nothing
          ObligationChangesDiff -> Nothing
          ObligationChangesSummary -> Nothing
          -- The LGPL lets what is compiled in be relinked from its object
          -- files as well as from its source.
          ObligationRelinkable -> case audienceOwnSource audience of
            OwnSourceReceived -> Nothing
            OwnSourceWithheld -> Just UnmetWithoutRelinking
          ObligationNetworkSource -> ownSource
          ObligationWholeSource -> ownSource
          ObligationCombinedUnder license -> case ourWorkIncompatibility policy ourWork audience license of
            Nothing -> ownSource
            Just incompatibility -> Just (UnmetOurWorkIncompatible incompatibility)
          ObligationAdvertisingAcknowledgement -> Just UnmetUndeclared
          ObligationMaterialsAcknowledgement -> Just UnmetUndeclared
          ObligationInstallationInformation -> Just UnmetUndeclared
          ObligationEligibleCompilation -> Just UnmetUndeclared
          ObligationNoParserGenerator -> Just UnmetUndeclared
          ObligationNoFurtherRestrictions -> Just UnmetUndeclared
          ObligationNoConflictingObligations -> Just UnmetUndeclared
          ObligationRuntimeNotices -> Just UnmetUndeclared
          ObligationChangesLicensed -> Just UnmetUndeclared
          ObligationBuildScripts -> Just UnmetUndeclared
          ObligationDistinctName -> Just UnmetUndeclared
          ObligationNotSoldAlone -> Just UnmetUndeclared
          ObligationNoEndorsement -> Just UnmetUndeclared
          -- With the source of what is ours, what loads it can be rebuilt
          -- against a modified version of it, as the LGPL lets what is
          -- compiled in be relinked.
          ObligationReplaceable -> case audienceOwnSource audience of
            OwnSourceReceived -> Nothing
            OwnSourceWithheld -> Just UnmetWithoutReplacing
          -- What is ours is licensed only under licenses that permit every
          -- act, which lets anyone modify it and reverse engineer it.
          ObligationModificationPermitted -> case ourWork of
            OurWorkLicensed _ -> Nothing
            OurWorkProprietary -> Just UnmetUndeclared
          -- And lets anyone redistribute its source.
          ObligationWholeSourceRedistributable -> case ourWork of
            OurWorkLicensed _ -> Nothing
            OurWorkProprietary -> Just UnmetUndeclared
