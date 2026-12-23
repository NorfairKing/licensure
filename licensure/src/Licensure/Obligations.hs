{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

-- | What the first stage writes and the second reads: every part that is
-- distributed, how, under which licenses, and what that obliges us to.
-- It is there to be read and argued with, so it says which of it was decided
-- by hand rather than derived.
module Licensure.Obligations
  ( Obligations (..),
    Written (..),
    MetByDefault (..),
    defaultsOf,
    defaultWarnings,
    OwedPart (..),
    OwedVendored (..),
    Overridden (..),
    OverriddenWhat (..),
  )
where

import Autodocodec
import Data.Containers.ListUtils (nubOrd)
import qualified Data.List as List
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Validity
import Data.Validity.Containers ()
import Data.Validity.Path ()
import Data.Validity.Text ()
import GHC.Generics (Generic)
import Licensure
import Licensure.License (Form, Obligation)
import Licensure.Manifest (StorePath, StoreSource)
import Licensure.Policy (Policy, Setting, defaultFor, renderSettingDefault, settingCodec, settingName)

newtype Obligations = Obligations
  { unObligations :: [OwedPart]
  }
  deriving (Show, Eq, Generic)

instance Validity Obligations

-- [check:tag ObligationsFormat] People read this file to see why something is
-- owed, so keep the example obligations in step with it.
instance HasCodec Obligations where
  codec = obligationsCodec

-- [check:ref ObligationsFormat]
-- [check:ref GoldenObligationsJson]
{-# ANN obligationsCodec ("DisableMutations" :: String) #-}
obligationsCodec :: JSONCodec Obligations
obligationsCodec =
  object "Obligations" $
    Obligations
      <$> requiredField "parts" "Every part that is distributed" .= unObligations

data OwedPart = OwedPart
  { owedPartName :: !PartName,
    owedPartKind :: !PartKind,
    owedPartVersion :: !Version,
    owedPartUse :: !Section,
    -- | In which form it is in what is distributed, which some clauses of
    -- licenses bind and others do not.
    owedPartForm :: !Form,
    -- | The licenses it is used under, all of which apply.
    owedPartLicenses :: ![LicenseName],
    -- | The later versions of its licenses whose obligations it owes, because
    -- the whole it is compiled, loaded or embedded into may be offered only
    -- under them, not under the versions it is under, such as the GPL 3 for
    -- code under the GPL 2 or later combined with code under Apache 2.0,
    -- which the GPL 2 does not permit.
    owedPartLaterVersions :: ![LicenseName],
    -- | The license expression it is under, when that leaves a choice.
    -- The licenses it is used under are the choice made from it.
    owedPartChosenFrom :: !(Maybe (Expression LicenseName)),
    -- | Where its license files are.
    owedPartSource :: !(Maybe StorePath),
    -- | Everything it is built from: its sources and the patches applied to
    -- them.
    owedPartSources :: ![StoreSource],
    -- | What it obliges us to towards each audience that is owed anything, by
    -- the audience's name.
    owedPartOwedTo :: !(Map AudienceName [Obligation]),
    -- | The records of how its source was changed before and during its
    -- build that list at least one changed file. [ref:Changes]
    owedPartChanges :: ![StorePath],
    -- | The code of other projects it compiles in.
    owedPartVendored :: ![OwedVendored],
    -- | What an entry decided rather than licensure derived, so that a
    -- reviewer can argue with it.
    owedPartOverridden :: ![Overridden],
    -- | The acts that list it, by name, so that what an act's own entry of
    -- it says of how its obligations are met applies to it.
    owedPartActs :: ![ActName]
  }
  deriving (Show, Eq, Generic)

instance Validity OwedPart

instance HasCodec OwedPart where
  codec = owedPartCodec

-- [check:ref ObligationsFormat]
-- [check:ref GoldenObligationsJson]
{-# ANN owedPartCodec ("DisableMutations" :: String) #-}
owedPartCodec :: JSONCodec OwedPart
owedPartCodec =
  object "OwedPart" $
    OwedPart
      <$> requiredField "name" "Name" .= owedPartName
      <*> requiredField "kind" "What kind of code it is" .= owedPartKind
      <*> requiredField "version" "Version" .= owedPartVersion
      <*> requiredField "use" "How it ends up in what is distributed" .= owedPartUse
      <*> requiredField "form" "In which form it is in what is distributed: source, object or both" .= owedPartForm
      <*> requiredField "licenses" "The licenses it is used under" .= owedPartLicenses
      <*> optionalFieldWithOmittedDefault "laterVersions" [] "The later versions of its licenses whose obligations it owes, because the whole it is part of may be offered only under them" .= owedPartLaterVersions
      <*> optionalFieldWith "chosenFrom" (expressionCodec codec) "The licenses it is under, where they leave a choice" .= owedPartChosenFrom
      <*> optionalFieldOrNull "source" "Where its license files are" .= owedPartSource
      <*> optionalFieldWithOmittedDefault "sources" [] "Its source and patches" .= owedPartSources
      <*> optionalFieldWithOmittedDefaultWith "owedTo" (textKeysCodec AudienceName unAudienceName codec) mempty "What it obliges us to towards each audience" .= owedPartOwedTo
      <*> optionalFieldWithOmittedDefault "changes" [] "The records of how its source was changed before it was built" .= owedPartChanges
      <*> optionalFieldWithOmittedDefault "vendored" [] "The code of other projects it compiles in" .= owedPartVendored
      <*> optionalFieldWithOmittedDefault "overridden" [] "What was decided by hand rather than derived" .= owedPartOverridden
      <*> optionalFieldWithOmittedDefault "acts" [] "The acts that list it" .= owedPartActs

data OwedVendored = OwedVendored
  { owedVendoredName :: !Text,
    owedVendoredLicenses :: ![LicenseName],
    -- | The later versions of its licenses whose obligations it owes, as for
    -- a part.
    owedVendoredLaterVersions :: ![LicenseName],
    -- | What it obliges us to towards each audience that is owed anything.
    owedVendoredOwedTo :: !(Map AudienceName [Obligation])
  }
  deriving (Show, Eq, Generic)

instance Validity OwedVendored

instance HasCodec OwedVendored where
  codec = owedVendoredCodec

-- [check:ref ObligationsFormat]
-- [check:ref GoldenObligationsJson]
{-# ANN owedVendoredCodec ("DisableMutations" :: String) #-}
owedVendoredCodec :: JSONCodec OwedVendored
owedVendoredCodec =
  object "OwedVendored" $
    OwedVendored
      <$> requiredField "name" "Name" .= owedVendoredName
      <*> requiredField "licenses" "The licenses it is used under" .= owedVendoredLicenses
      <*> optionalFieldWithOmittedDefault "laterVersions" [] "The later versions of its licenses whose obligations it owes, because the whole it is part of may be offered only under them" .= owedVendoredLaterVersions
      <*> optionalFieldWithOmittedDefaultWith "owedTo" (textKeysCodec AudienceName unAudienceName codec) mempty "What it obliges us to towards each audience" .= owedVendoredOwedTo

data Overridden = Overridden
  { -- | Which of what licensure derived was decided by hand instead.
    overriddenWhat :: !OverriddenWhat,
    overriddenReason :: !(Maybe Text)
  }
  deriving (Show, Eq, Generic)

instance Validity Overridden

instance HasCodec Overridden where
  codec = overriddenCodec

-- [check:ref ObligationsFormat]
-- [check:ref GoldenObligationsJson]
{-# ANN overriddenCodec ("DisableMutations" :: String) #-}
overriddenCodec :: JSONCodec Overridden
overriddenCodec =
  object "Overridden" $
    Overridden
      <$> requiredField "what" "What was overridden" .= overriddenWhat
      <*> optionalFieldOrNull "reason" "Why" .= overriddenReason

-- | Which of what licensure derives of a part an override decided instead,
-- written as the key of the override that says it.
data OverriddenWhat
  = OverriddenWhatLicenses
  | OverriddenWhatChoice
  | OverriddenWhatCSources
  | OverriddenWhatVendored
  | OverriddenWhatUse
  | OverriddenWhatForm
  | OverriddenWhatOpaque
  | OverriddenWhatObligationsNotice
  | OverriddenWhatObligationsSource
  | OverriddenWhatObligationsNetworkSource
  deriving (Show, Eq, Generic)

instance Validity OverriddenWhat

instance HasCodec OverriddenWhat where
  codec = overriddenWhatCodec

-- [check:ref ObligationsFormat]
-- [check:ref GoldenOverriddenWhat]
overriddenWhatCodec :: JSONCodec OverriddenWhat
overriddenWhatCodec =
  stringConstCodec
    ( (OverriddenWhatLicenses, "licenses")
        :| [ (OverriddenWhatChoice, "choice"),
             (OverriddenWhatCSources, "cSources"),
             (OverriddenWhatVendored, "vendored"),
             (OverriddenWhatUse, "use"),
             (OverriddenWhatForm, "form"),
             (OverriddenWhatOpaque, "opaque"),
             (OverriddenWhatObligationsNotice, "obligations.notice"),
             (OverriddenWhatObligationsSource, "obligations.source"),
             (OverriddenWhatObligationsNetworkSource, "obligations.networkSource")
           ]
    )

-- | What the first stage writes: the parts, and each obligation that only a
-- default of the policy meets, so that whoever reads it can see what was
-- taken for granted.
data Written = Written
  { writtenObligations :: !Obligations,
    writtenMetByDefault :: ![MetByDefault]
  }
  deriving (Show, Eq, Generic)

instance Validity Written

instance HasCodec Written where
  codec = writtenCodec

-- [check:ref ObligationsFormat]
-- [check:ref GoldenObligationsJson]
{-# ANN writtenCodec ("DisableMutations" :: String) #-}
writtenCodec :: JSONCodec Written
writtenCodec =
  object "Written" $
    Written
      <$> (Obligations <$> requiredField "parts" "Every part that is distributed") .= (unObligations . writtenObligations)
      <*> optionalFieldWithOmittedDefault "metByDefault" [] "Each obligation only a default of the policy meets, with that setting" .= writtenMetByDefault

-- | An obligation of a part, or of the code of another project it holds,
-- towards an audience, that only the default of a setting meets.
data MetByDefault = MetByDefault
  { metByDefaultPart :: !PartName,
    metByDefaultCode :: !(Maybe Text),
    metByDefaultAudience :: !AudienceName,
    metByDefaultObligation :: !Obligation,
    metByDefaultSetting :: !Setting
  }
  deriving (Show, Eq, Generic)

instance Validity MetByDefault

instance HasCodec MetByDefault where
  codec = metByDefaultCodec

-- [check:ref ObligationsFormat]
-- [check:ref GoldenObligationsJson]
{-# ANN metByDefaultCodec ("DisableMutations" :: String) #-}
metByDefaultCodec :: JSONCodec MetByDefault
metByDefaultCodec =
  object "MetByDefault" $
    MetByDefault
      <$> requiredField "part" "The part" .= metByDefaultPart
      <*> optionalFieldOrNull "code" "The code of another project it holds, if the obligation is of that" .= metByDefaultCode
      <*> requiredField "audience" "Whom it is owed to" .= metByDefaultAudience
      <*> requiredField "obligation" "What is owed" .= metByDefaultObligation
      <*> requiredFieldWith "setting" settingCodec "The setting whose default meets it" .= metByDefaultSetting

-- | Each obligation the parts owe that only a default of the policy meets.
defaultsOf :: Policy -> Obligations -> [MetByDefault]
defaultsOf policy obligations =
  [ MetByDefault (owedPartName part) code audience obligation setting
  | part <- unObligations obligations,
    (code, owed) <- (Nothing, owedPartOwedTo part) : [(Just (owedVendoredName vendored), owedVendoredOwedTo vendored) | vendored <- owedPartVendored part],
    (audience, owedToIt) <- Map.toList owed,
    obligation <- owedToIt,
    Just setting <- [defaultFor policy obligation]
  ]

-- | A warning for each setting whose default something relies on, naming the
-- setting, its default and the parts that rely on it.
defaultWarnings :: [MetByDefault] -> [String]
defaultWarnings defaults =
  [ unwords
      [ "licensure: warning:",
        concat ["policy.", Text.unpack (settingName setting)],
        "is left out, so licensure takes it to be its default,",
        concat [Text.unpack (renderSettingDefault setting), ","],
        "for what is owed by",
        concat [List.intercalate ", " (nubOrd [Text.unpack (unPartName (metByDefaultPart met)) | met <- defaults, metByDefaultSetting met == setting]), ";"],
        "nix/licenses.nix says what that states, so state it in the policy where it is not true of us."
      ]
  | setting <- nubOrd (map metByDefaultSetting defaults)
  ]
