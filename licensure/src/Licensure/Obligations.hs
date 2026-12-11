{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

-- | What the first stage writes and the second reads: every part that is
-- distributed, how, under which licenses, and what that obliges us to.
-- It is there to be read and argued with, so it says which of it was decided
-- by hand rather than derived.
module Licensure.Obligations
  ( Obligations (..),
    OwedPart (..),
    Owed (..),
    OwedVendored (..),
    Overridden (..),
  )
where

import Autodocodec
import Data.Map.Strict (Map)
import Data.Text (Text)
import Data.Validity
import Data.Validity.Containers ()
import Data.Validity.Path ()
import Data.Validity.Text ()
import GHC.Generics (Generic)
import Licensure
import Licensure.License (Obligation)
import Licensure.Manifest (StorePath)

newtype Obligations = Obligations
  { unObligations :: [OwedPart]
  }
  deriving (Show, Eq, Generic)

instance Validity Obligations

-- [check:tag ObligationsFormat] People read this file to see why something is
-- owed, so keep test_resources/obligations and the README in step with it.
instance HasCodec Obligations where
  codec =
    object "Obligations" $
      Obligations
        <$> requiredField "parts" "Every part that is distributed" .= unObligations

data OwedPart = OwedPart
  { owedPartName :: !Text,
    owedPartVersion :: !Text,
    owedPartUse :: !Section,
    -- | The licenses it is used under, all of which apply.
    owedPartLicenses :: ![LicenseName],
    -- | The licenses it is under, where they leave a choice, which those it is
    -- used under are.
    owedPartChosenFrom :: !(Maybe (Expression LicenseName)),
    -- | Where its license files are.
    owedPartSource :: !(Maybe StorePath),
    -- | Everything it is built from, with the patches applied to it.
    owedPartSources :: ![StorePath],
    -- | What it obliges us to, to all audiences together.
    owedPartOwed :: !Owed,
    -- | What it obliges us to towards each audience that is owed anything, by
    -- the audience's name.
    owedPartOwedTo :: !(Map Text [Obligation]),
    -- | The code of other projects it compiles in.
    owedPartVendored :: ![OwedVendored],
    owedPartOverridden :: ![Overridden]
  }
  deriving (Show, Eq, Generic)

instance Validity OwedPart

instance HasCodec OwedPart where
  codec =
    object "OwedPart" $
      OwedPart
        <$> requiredField "name" "Name" .= owedPartName
        <*> requiredField "version" "Version" .= owedPartVersion
        <*> requiredField "use" "How it ends up in what is distributed" .= owedPartUse
        <*> requiredField "licenses" "The licenses it is used under" .= owedPartLicenses
        <*> optionalFieldWith "chosenFrom" (expressionCodec codec) "The licenses it is under, where they leave a choice" .= owedPartChosenFrom
        <*> optionalFieldOrNull "source" "Where its license files are" .= owedPartSource
        <*> optionalFieldWithOmittedDefault "sources" [] "Its source and patches" .= owedPartSources
        <*> requiredField "obligations" "What it obliges us to, to all audiences together" .= owedPartOwed
        <*> optionalFieldWithOmittedDefault "owedTo" mempty "What it obliges us to towards each audience" .= owedPartOwedTo
        <*> optionalFieldWithOmittedDefault "vendored" [] "The code of other projects it compiles in" .= owedPartVendored
        <*> optionalFieldWithOmittedDefault "overridden" [] "What was decided by hand rather than derived" .= owedPartOverridden

data Owed = Owed
  { owedNotice :: !Bool,
    owedSource :: !Bool
  }
  deriving (Show, Eq, Generic)

instance Validity Owed

instance HasCodec Owed where
  codec =
    object "Owed" $
      Owed
        <$> requiredField "notice" "Whether its notice must be shown" .= owedNotice
        <*> requiredField "source" "Whether its source must come along" .= owedSource

data OwedVendored = OwedVendored
  { owedVendoredName :: !Text,
    owedVendoredLicenses :: ![LicenseName],
    owedVendoredNotice :: !Bool,
    -- | What it obliges us to towards each audience that is owed anything.
    owedVendoredOwedTo :: !(Map Text [Obligation])
  }
  deriving (Show, Eq, Generic)

instance Validity OwedVendored

instance HasCodec OwedVendored where
  codec =
    object "OwedVendored" $
      OwedVendored
        <$> requiredField "name" "Name" .= owedVendoredName
        <*> requiredField "licenses" "The licenses it is used under" .= owedVendoredLicenses
        <*> requiredField "notice" "Whether its notice must be shown" .= owedVendoredNotice
        <*> optionalFieldWithOmittedDefault "owedTo" mempty "What it obliges us to towards each audience" .= owedVendoredOwedTo

data Overridden = Overridden
  { -- | Which of what licensure derived was decided by hand instead.
    overriddenWhat :: !Text,
    overriddenReason :: !(Maybe Text)
  }
  deriving (Show, Eq, Generic)

instance Validity Overridden

instance HasCodec Overridden where
  codec =
    object "Overridden" $
      Overridden
        <$> requiredField "what" "What was overridden" .= overriddenWhat
        <*> optionalFieldOrNull "reason" "Why" .= overriddenReason
