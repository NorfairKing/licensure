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
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Licensure
import Licensure.License
import Licensure.Licenses
import Licensure.Policy

-- | The licenses what is ours is offered under, or that it is offered under
-- none.
-- Each part of ours offers a choice of conjunctions of licenses, and every
-- one of those licenses permits every act.
data OurWork
  = OurWorkLicensed !(NonEmpty (NonEmpty [LicenseName]))
  | OurWorkProprietary

-- | Why what is ours may not be offered under a license.
data Incompatibility
  = IncompatibilityProprietary
  | -- | The licenses that refuse it, from every choice of each part of ours
    -- that has no choice whose licenses all permit it.
    IncompatibilityRefused !(NonEmpty Refusal)
  deriving (Show, Eq)

-- | Why what is ours may not be offered under a license as the whole that
-- code under that license is compiled or loaded into, if it may not.
-- It may not when some part of ours has no choice of licenses that all
-- permit it.
-- Our code counts as object form, because it is compiled into what is
-- distributed.
ourWorkIncompatibility :: Policy -> OurWork -> LicenseName -> Maybe Incompatibility
ourWorkIncompatibility policy ourWork target = case ourWork of
  OurWorkProprietary -> Just IncompatibilityProprietary
  OurWorkLicensed packages ->
    let refusalOf :: LicenseName -> Maybe Refusal
        refusalOf license = combinationRefusal policy FormObject license target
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
  | -- | What is ours may not be offered under that license.
    UnmetOurWorkIncompatible !Incompatibility
  | -- | No licenses page can meet it, and the policy does not declare how we
    -- do.
    UnmetUndeclared
  | -- | Nothing is set up to meet any obligation towards that audience.
    UnmetOwesNothing
  deriving (Show, Eq)

-- | Why we cannot meet an obligation towards an audience, if we cannot.
-- A declaration in the policy meets any obligation.
-- Otherwise a licenses page shows notices and changes, and a part's source
-- ships with it.
-- That holds only where the audience gets that page: with a copy of what is
-- distributed, or, for those who use a service over a network, from the
-- service itself, which licensure cannot see, so it is left to whoever runs
-- the service.
-- Relinking, and offering the whole under a license, need the audience to
-- receive the source of what is ours.
-- What only our own licenses or a declaration can meet needs one of those.
-- Nothing at all is met towards an audience owed nothing, as nothing is set
-- up to meet it, whatever is declared.
unmetBy :: Policy -> Map Obligation Text -> OurWork -> Audience -> Obligation -> Maybe Unmet
unmetBy policy declared ourWork audience obligation =
  let ownSource = case audienceOwnSource audience of
        OwnSourceReceived -> Nothing
        OwnSourceWithheld -> Just UnmetWithoutOwnSource
   in case (audienceOwes audience, Map.lookup obligation declared) of
        (OwesNothing, _) -> Just UnmetOwesNothing
        (OwesWhatLicensesAsk, Just _) -> Nothing
        (OwesWhatLicensesAsk, Nothing) -> case obligation of
          ObligationShown _ -> Nothing
          -- A part's own source is shipped or offered with it.
          -- The source of the whole it is part of is owed through a separate
          -- obligation to offer that whole under the part's license, which
          -- every license that asks for it also makes, and which needs our
          -- source.
          ObligationSourced _ -> Nothing
          ObligationOfProgram ofProgram -> case ofProgram of
            OfProgramCombinedUnder license -> case ourWorkIncompatibility policy ourWork license of
              Nothing -> ownSource
              Just incompatibility -> Just (UnmetOurWorkIncompatible incompatibility)
            -- Relinking can also be enabled with our object files instead of
            -- our source, which only a declaration can say we give, so it has
            -- its own reason.
            OfProgramRelinkable -> case audienceOwnSource audience of
              OwnSourceReceived -> Nothing
              OwnSourceWithheld -> Just UnmetWithoutRelinking
            OfProgramWholeSource -> ownSource
            -- What is licensed only under licenses that permit every act may
            -- be modified, reverse engineered, and its source redistributed
            -- by anyone.
            OfProgramWholeSourceRedistributable -> case ourWork of
              OurWorkLicensed _ -> Nothing
              OurWorkProprietary -> Just UnmetUndeclared
            OfProgramModificationPermitted -> case ourWork of
              OurWorkLicensed _ -> Nothing
              OurWorkProprietary -> Just UnmetUndeclared
            -- Programs nixpkgs builds load each shared library from its own
            -- file, which a user can replace through LD_LIBRARY_PATH or by
            -- rebuilding with a modified version.
            OfProgramReplaceable -> Nothing
            OfProgramRuntimeNotices -> Just UnmetUndeclared
            OfProgramNoParserGenerator -> Just UnmetUndeclared
          ObligationAttested _ -> Just UnmetUndeclared
