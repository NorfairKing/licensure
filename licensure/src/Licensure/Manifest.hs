{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

-- | What the first stage is handed: the packages the nix build found, their
-- licenses, and the policy and overrides it was called with.
-- Only the builder in this repository writes it, always from the same
-- revision, so it is no public format.
module Licensure.Manifest
  ( Manifest (..),
    Policy (..),
    StorePath (..),
    Package (..),
    PackageLicense (..),
    PartOverride (..),
    emptyPartOverride,
    UseOverride (..),
    Use (..),
    Origin (..),
    CSources (..),
    VendoredCode (..),
    ObligationsOverride (..),
    ExtraPart (..),
  )
where

import Autodocodec
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Text (Text)
import Data.Validity
import Data.Validity.Containers ()
import Data.Validity.Path ()
import Data.Validity.Text ()
import GHC.Generics (Generic)
import Licensure

data Manifest = Manifest
  { manifestPolicy :: !Policy,
    -- | Every package found, each once.
    manifestPackages :: ![Package],
    -- | What licensure cannot know, or knows wrong, about a part, by its name.
    manifestParts :: !(Map Text PartOverride),
    -- | What licensure knows about parts that nixpkgs gets wrong or leaves
    -- out, by their name, for those the user does not override.
    -- It is about parts that many users distribute and need not be about any
    -- part this user does, so no entry of it is ever stale.
    manifestKnown :: !(Map Text PartOverride),
    -- | Parts no walk finds.
    manifestExtraParts :: ![ExtraPart],
    -- | The names of packages whose dependencies are vendored in a way no walk
    -- of nixpkgs can see into.
    manifestOpaque :: ![Text]
  }
  deriving (Show, Eq, Generic)

instance Validity Manifest

-- [check:tag ManifestFormat] nix/obligations.nix writes this with
-- builtins.toJSON, so the two must stay in step.
instance HasCodec Manifest where
  codec =
    object "Manifest" $
      Manifest
        <$> requiredField "policy" "Which licenses are accepted" .= manifestPolicy
        <*> requiredField "packages" "Every package found" .= manifestPackages
        <*> optionalFieldWithOmittedDefault "parts" mempty "Overrides by part name" .= manifestParts
        <*> optionalFieldWithOmittedDefault "known" mempty "What licensure knows, by part name" .= manifestKnown
        <*> optionalFieldWithOmittedDefault "extraParts" [] "Parts no walk finds" .= manifestExtraParts
        <*> optionalFieldWithOmittedDefault "opaque" [] "Packages with dependencies no walk can see into" .= manifestOpaque

data Policy = Policy
  { -- | Licenses accepted for what is compiled in.
    policyAllowedStaticLicenses :: ![License],
    -- | Licenses accepted, beyond the static ones, for what is loaded at run
    -- time or shipped alongside.
    policyAllowedDynamicLicenses :: ![License]
  }
  deriving (Show, Eq, Generic)

instance Validity Policy

instance HasCodec Policy where
  codec =
    object "Policy" $
      Policy
        <$> requiredField "allowedStaticLicenses" "Licenses accepted for what is compiled in" .= policyAllowedStaticLicenses
        <*> optionalFieldWithOmittedDefault "allowedDynamicLicenses" [] "Licenses accepted, beyond those, for what is loaded or shipped" .= policyAllowedDynamicLicenses

-- | A store path, by which a package is known here rather than a file to open.
newtype StorePath = StorePath {unStorePath :: Text}
  deriving (Show, Eq, Ord, Generic)

instance Validity StorePath

instance HasCodec StorePath where
  codec = dimapCodec StorePath unStorePath codec

data Package = Package
  { packageName :: !Text,
    packageVersion :: !Text,
    packageLicenses :: ![PackageLicense],
    -- | Where its license files are.
    packageSource :: !(Maybe StorePath),
    -- | Everything it is built from, with the patches applied to it.
    packageSources :: ![StorePath],
    packageOutputs :: ![StorePath],
    -- | Whether the distributed packages link against it.
    packageLinkedIn :: !Bool,
    -- | Whether we hold its copyright, so its licenses do not bind us.
    packageOurs :: !Bool
  }
  deriving (Show, Eq, Generic)

instance Validity Package

instance HasCodec Package where
  codec =
    object "Package" $
      Package
        <$> requiredField "name" "Name" .= packageName
        <*> requiredField "version" "Version" .= packageVersion
        <*> requiredField "licenses" "Licenses" .= packageLicenses
        <*> optionalFieldOrNull "src" "Source" .= packageSource
        <*> optionalFieldWithOmittedDefault "sources" [] "Sources and patches" .= packageSources
        <*> requiredField "outputs" "The store paths of its outputs" .= packageOutputs
        <*> requiredField "linkedIn" "Whether the distributed packages link against it" .= packageLinkedIn
        <*> requiredField "ours" "Whether we hold its copyright" .= packageOurs

-- | A license as nixpkgs knows it.
data PackageLicense = PackageLicense
  { packageLicense :: !License,
    -- | Whether nixpkgs counts it as free.
    packageLicenseFree :: !Bool
  }
  deriving (Show, Eq, Generic)

instance Validity PackageLicense

instance HasCodec PackageLicense where
  codec =
    object "PackageLicense" $
      PackageLicense
        <$> requiredField "name" "SPDX expression" .= packageLicense
        <*> requiredField "free" "Whether it is free" .= packageLicenseFree

data PartOverride = PartOverride
  { -- | The licenses it is used under, where nixpkgs is wrong or lists a
    -- choice as if all of it applied.
    partOverrideLicenses :: !(Maybe [License]),
    -- | Whose the foreign sources are that a Haskell library compiles.
    partOverrideCSources :: !(Maybe CSources),
    partOverrideObligations :: !(Maybe ObligationsOverride),
    partOverrideUse :: !(Maybe UseOverride),
    -- | How the dependencies it vendors where no walk can see are accounted
    -- for, such as by extraParts.
    partOverrideOpaque :: !(Maybe Text),
    -- | Why its licenses or foreign sources are as it says.
    partOverrideReason :: !(Maybe Text)
  }
  deriving (Show, Eq, Generic)

instance Validity PartOverride

emptyPartOverride :: PartOverride
emptyPartOverride =
  PartOverride
    { partOverrideLicenses = Nothing,
      partOverrideCSources = Nothing,
      partOverrideObligations = Nothing,
      partOverrideUse = Nothing,
      partOverrideOpaque = Nothing,
      partOverrideReason = Nothing
    }

instance HasCodec PartOverride where
  codec =
    object "PartOverride" $
      PartOverride
        <$> optionalField "licenses" "The licenses it is used under" .= partOverrideLicenses
        <*> optionalField "cSources" "Whose its foreign sources are" .= partOverrideCSources
        <*> optionalField "obligations" "What it obliges us to, where licensure is wrong" .= partOverrideObligations
        <*> optionalField "use" "How it is used, where licensure is wrong" .= partOverrideUse
        <*> optionalField "opaque" "How the dependencies it vendors where no walk can see are accounted for" .= partOverrideOpaque
        <*> optionalField "reason" "Why its licenses or foreign sources are as it says" .= partOverrideReason

-- | A judgement about how a part is used, where the walk and the dynamic
-- loader cannot tell, such as a library only a test suite takes, or one
-- loaded with dlopen, so it says why.
data UseOverride = UseOverride
  { useOverrideUse :: !Use,
    useOverrideReason :: !Text
  }
  deriving (Show, Eq, Generic)

instance Validity UseOverride

instance HasCodec UseOverride where
  codec =
    object "UseOverride" $
      UseOverride
        <$> requiredField "is" "How it is used" .= useOverrideUse
        <*> requiredField "reason" "Why" .= useOverrideReason

-- | How a package licensure found is used: in one section of what is
-- distributed, or not at all.
-- A package can only be embedded as an extra part, because a Nix package is
-- not embedded without some build step that no walk sees.
data Use
  = UseStatic
  | UseDynamic
  | UseShipped
  | UseNone
  deriving (Show, Eq, Ord, Generic)

instance Validity Use

instance HasCodec Use where
  codec =
    stringConstCodec
      ( (UseStatic, "static")
          :| [ (UseDynamic, "dynamic"),
               (UseShipped, "shipped"),
               (UseNone, "none")
             ]
      )

-- | Who said what an override or a fulfilment says.
data Origin
  = -- | The user, who is held to keeping it in step with what is distributed.
    OriginUser
  | -- | licensure, which knows it about a part many users distribute.
    OriginKnown

data CSources = CSources
  { -- | Whether some of them are the library's own, under its own licenses.
    cSourcesOwn :: !Bool,
    -- | The code of other projects among them.
    cSourcesVendored :: ![VendoredCode]
  }
  deriving (Show, Eq, Generic)

instance Validity CSources

instance HasCodec CSources where
  codec =
    object "CSources" $
      CSources
        <$> optionalFieldWithOmittedDefault "own" False "Whether some are its own" .= cSourcesOwn
        <*> optionalFieldWithOmittedDefault "vendored" [] "The code of other projects" .= cSourcesVendored

-- | Code of another project, compiled into a library.
data VendoredCode = VendoredCode
  { vendoredCodeName :: !Text,
    vendoredCodeLicenses :: ![License]
  }
  deriving (Show, Eq, Generic)

instance Validity VendoredCode

instance HasCodec VendoredCode where
  codec =
    object "VendoredCode" $
      VendoredCode
        <$> requiredField "name" "Name" .= vendoredCodeName
        <*> requiredField "licenses" "Licenses" .= vendoredCodeLicenses

-- | A legal judgement someone made, so it says why.
data ObligationsOverride = ObligationsOverride
  { obligationsOverrideNotice :: !(Maybe Bool),
    obligationsOverrideSource :: !(Maybe Bool),
    obligationsOverrideReason :: !Text
  }
  deriving (Show, Eq, Generic)

instance Validity ObligationsOverride

instance HasCodec ObligationsOverride where
  codec =
    object "ObligationsOverride" $
      ObligationsOverride
        <$> optionalField "notice" "Whether a notice is owed" .= obligationsOverrideNotice
        <*> optionalField "source" "Whether the source is owed" .= obligationsOverrideSource
        <*> requiredField "reason" "Why" .= obligationsOverrideReason

data ExtraPart = ExtraPart
  { extraPartName :: !Text,
    extraPartVersion :: !Text,
    extraPartLicenses :: ![License],
    extraPartUse :: !Section
  }
  deriving (Show, Eq, Generic)

instance Validity ExtraPart

instance HasCodec ExtraPart where
  codec =
    object "ExtraPart" $
      ExtraPart
        <$> requiredField "name" "Name" .= extraPartName
        <*> requiredField "version" "Version" .= extraPartVersion
        <*> requiredField "licenses" "Licenses" .= extraPartLicenses
        <*> requiredField "use" "How it ends up in what is distributed" .= extraPartUse
