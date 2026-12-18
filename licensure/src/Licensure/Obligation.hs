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

-- | Why what is ours may not be offered under a license, as the whole of what
-- something under that license is compiled or loaded into, if it may not:
-- some part of ours has no choice of licenses that each permit that.
-- What is ours is compiled into what is distributed in object form.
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
  deriving (Show, Eq)

-- [check:ref GoldenUnmetObligations]
{-# ANN unmetBy ("DisableMutations" :: String) #-}

-- | Why we cannot meet an obligation towards an audience, if we cannot, given
-- the declarations that hold of the whole it is owed in: a licenses page
-- shows a notice and what was changed in a part, and the source of a part
-- comes along, but relinking and offering the whole of what something is
-- part of needs that audience to have the source of the program it is part
-- of, and what only a declaration can meet needs one that holds there.
unmetBy :: Policy -> Map Obligation Text -> OurWork -> Audience -> Obligation -> Maybe Unmet
unmetBy policy declared ourWork audience obligation =
  let ownSource = case audienceOwnSource audience of
        OwnSourceReceived -> Nothing
        OwnSourceWithheld -> Just UnmetWithoutOwnSource
   in case Map.lookup obligation declared of
        Just _ -> Nothing
        Nothing -> case obligation of
          ObligationShown _ -> Nothing
          -- Its source comes along with it, and that of what it is part of
          -- is owed as the whole being offered under its license, which
          -- needs our source.
          ObligationSourced _ -> Nothing
          ObligationOfProgram ofProgram -> case ofProgram of
            OfProgramCombinedUnder license -> case ourWorkIncompatibility policy ourWork license of
              Nothing -> ownSource
              Just incompatibility -> Just (UnmetOurWorkIncompatible incompatibility)
            -- The LGPL lets what is compiled in be relinked from its object
            -- files as well as from its source.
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
            -- What nixpkgs builds loads a library from a file of its own,
            -- which LD_LIBRARY_PATH, or a rebuild with a modified version of
            -- it, replaces.
            OfProgramReplaceable -> Nothing
            OfProgramRuntimeNotices -> Just UnmetUndeclared
            OfProgramNoParserGenerator -> Just UnmetUndeclared
          ObligationAttested _ -> Just UnmetUndeclared
