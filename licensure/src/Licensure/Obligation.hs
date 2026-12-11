-- | Whether we can meet what a license obliges us to.
module Licensure.Obligation
  ( OurWork (..),
    mayBeCombinedUnder,
    Unmet (..),
    unmetBy,
  )
where

import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as Map
import Licensure.License
import Licensure.LicenseName
import Licensure.Licenses
import Licensure.Policy

-- | The licenses what is ours is offered under, as the licenses of what is
-- distributed and of what we hold the copyright of say, each a choice of
-- conjunctions, where each of them permits every act, or else that it is
-- offered under none.
data OurWork
  = OurWorkLicensed !(NonEmpty (NonEmpty [LicenseName]))
  | OurWorkProprietary

-- | Whether what is ours may be offered under a license, as the whole of what
-- something under that license is compiled or loaded into: whether each part
-- of ours has a choice of licenses that each permit that.
mayBeCombinedUnder :: Policy -> OurWork -> LicenseName -> Bool
mayBeCombinedUnder policy ourWork target = case ourWork of
  OurWorkProprietary -> False
  OurWorkLicensed packages -> all (any (all (\license -> combinesInto policy license target))) packages

-- | Why an obligation cannot be met for an audience.
data Unmet
  = -- | It needs that audience to receive the source of what is ours.
    UnmetWithoutOwnSource
  | -- | It needs that audience to receive the source of what is ours, or
    -- the policy to declare how we give them what relinking needs.
    UnmetWithoutRelinking
  | -- | What is ours may not be offered under that license.
    UnmetOurWorkIncompatible
  | -- | No licenses page can meet it, and the policy does not declare how we
    -- do.
    UnmetUndeclared
  deriving (Show, Eq)

-- | Why we cannot meet an obligation towards an audience, if we cannot: a
-- notice and a source licensure lists, and patches come with the source, but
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
          ObligationChangesStated -> Nothing
          -- The LGPL lets what is compiled in be relinked from its object
          -- files as well as from its source.
          ObligationRelinkable -> case audienceOwnSource audience of
            OwnSourceReceived -> Nothing
            OwnSourceWithheld -> Just UnmetWithoutRelinking
          ObligationNetworkSource -> ownSource
          ObligationWholeSource -> ownSource
          ObligationCombinedUnder license
            | mayBeCombinedUnder policy ourWork license -> ownSource
            | otherwise -> Just UnmetOurWorkIncompatible
          ObligationAdvertisingAcknowledgement -> Just UnmetUndeclared
          ObligationInstallationInformation -> Just UnmetUndeclared
          -- What is ours is licensed only under licenses that permit every
          -- act, which lets anyone modify it and reverse engineer it.
          ObligationModificationPermitted -> case ourWork of
            OurWorkLicensed _ -> Nothing
            OurWorkProprietary -> Just UnmetUndeclared
