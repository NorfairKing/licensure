{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | What the first stage is handed: the packages the nix build found, their
-- licenses, what we do with them and for whom, and the policy and overrides
-- it was called with.
-- Only the builder in this repository writes it, always from the same
-- revision, so it is no public format.
module Licensure.Manifest
  ( Manifest (..),
    Act (..),
    actsProblems,
    StorePath (..),
    Package (..),
    Linkage (..),
    Ownership (..),
    Distribution (..),
    Directness (..),
    Output (..),
    PackageKind (..),
    CargoMetadata (..),
    HaskellUnits (..),
    Ghc (..),
    spdxPackageLicenses,
    ChoiceOverride (..),
    PartOverride (..),
    emptyPartOverride,
    UseOverride (..),
    Use (..),
    FormOverride (..),
    Origin (..),
    CSources (..),
    VendoredSources (..),
    VendoredDeclaration (..),
    VendoredCode (..),
    ObligationsOverride (..),
    Waived (..),
    ExtraPart (..),
  )
where

import Autodocodec
import Data.List (intercalate)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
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
import Licensure.License (Form)
import Licensure.Policy (Audience, Delivery, LicenseTerms, Policy)

data Manifest = Manifest
  { manifestPolicy :: !Policy,
    -- | Those an act gives what it gives to, by a name of our choosing.
    manifestAudiences :: !(Map Text Audience),
    -- | What we do with what is distributed, and for whom, by a name of our
    -- choosing.
    manifestActs :: !(Map Text Act),
    -- | Every package found, each once.
    manifestPackages :: ![Package],
    -- | What licensure cannot know, or knows wrong, about a part, by its name.
    manifestParts :: !(Map Text PartOverride),
    -- | What licensure knows about parts that nixpkgs gets wrong or leaves
    -- out, by their name, for those the user does not override.
    -- It is about parts that many users distribute and need not be about any
    -- part this user does, so no entry of it is ever stale.
    manifestKnown :: !(Map Text PartOverride),
    -- | What licensure knows that licenses it does not know of ask, by the
    -- names parts give them, for those the policy does not declare.
    -- Like what it knows of parts, it need not be about any part this user
    -- distributes, so no term of it is ever unneeded.
    manifestKnownLicenseTerms :: !(Map Text LicenseTerms),
    -- | Parts no walk finds.
    manifestExtraParts :: ![ExtraPart],
    -- | The names of packages whose dependencies are vendored in a way no walk
    -- of nixpkgs can see into.
    manifestOpaque :: ![Text],
    -- | What Cargo says of the crates of each Rust package found.
    manifestCargoMetadata :: ![CargoMetadata],
    -- | Store paths of the runtime closure that are files of our own, such as
    -- one of our sources that a package links to rather than copies, which
    -- no package outputs.
    manifestOurPaths :: ![StorePath],
    -- | Which units the components of each Haskell package that is
    -- distributed or ours depend on, as Cabal says.
    manifestHaskellUnits :: ![HaskellUnits],
    -- | The GHCs that build Haskell code that can be shipped.
    manifestGhcs :: ![Ghc],
    -- | The names of packages whose whole copyright we hold, each with how we
    -- know, so that their own licenses do not bind us.
    -- Nothing is by default, because others usually contribute to free
    -- software under its license.
    manifestCopyrightHeld :: !(Map Text Text),
    -- | The libraries that are needed from outside the search path of the
    -- dynamic loader, because the system it runs on provides them, by
    -- soname, each with why.
    manifestSystemLibraries :: !(Map Text Text)
  }
  deriving (Show, Eq, Generic)

instance Validity Manifest where
  validate manifest =
    mconcat
      [ genericValidate manifest,
        declare "Its acts give to its audiences, and to each of them" $ null (actsProblems (manifestAudiences manifest) (manifestActs manifest))
      ]

-- [check:tag ManifestFormat] nix/obligations.nix writes this with
-- builtins.toJSON, so the two must stay in step.
instance HasCodec Manifest where
  codec = manifestCodec

-- [check:ref GoldenManifestJson]
{-# ANN manifestCodec ("DisableMutations" :: String) #-}
manifestCodec :: JSONCodec Manifest
manifestCodec =
  bimapCodec
    ( \manifest -> case actsProblems (manifestAudiences manifest) (manifestActs manifest) of
        [] -> Right manifest
        problems -> Left (intercalate "\n" problems)
    )
    id
    $ object "Manifest"
    $ Manifest
      <$> requiredField "policy" "How we meet what no licenses page can, and what licenses licensure does not know ask" .= manifestPolicy
      <*> requiredField "audiences" "Those an act gives what it gives to, by name" .= manifestAudiences
      <*> requiredField "acts" "What we do with what is distributed, and for whom, by name" .= manifestActs
      <*> requiredField "packages" "Every package found" .= manifestPackages
      <*> optionalFieldWithOmittedDefault "parts" mempty "Overrides by part name" .= manifestParts
      <*> optionalFieldWithOmittedDefault "known" mempty "What licensure knows, by part name" .= manifestKnown
      <*> optionalFieldWithOmittedDefault "knownLicenseTerms" mempty "What licensure knows that licenses it does not know of ask, by name" .= manifestKnownLicenseTerms
      <*> optionalFieldWithOmittedDefault "extraParts" [] "Parts no walk finds" .= manifestExtraParts
      <*> optionalFieldWithOmittedDefault "opaque" [] "Packages with dependencies no walk can see into" .= manifestOpaque
      <*> optionalFieldWithOmittedDefault "cargoMetadata" [] "What Cargo says of the crates of each Rust package found" .= manifestCargoMetadata
      <*> optionalFieldWithOmittedDefault "ourPaths" [] "Store paths of the runtime closure that are files of our own" .= manifestOurPaths
      <*> optionalFieldWithOmittedDefault "haskellUnits" [] "Which units the components of each Haskell package that is distributed or ours depend on" .= manifestHaskellUnits
      <*> optionalFieldWithOmittedDefault "ghcs" [] "The GHCs that build Haskell code that can be shipped" .= manifestGhcs
      <*> optionalFieldWithOmittedDefault "copyrightHeld" mempty "The names of packages whose whole copyright we hold, with how we know" .= manifestCopyrightHeld
      <*> optionalFieldWithOmittedDefault "systemLibraries" mempty "The libraries the system it runs on provides, by soname, with why" .= manifestSystemLibraries

-- | One thing we do with what is distributed: handing on the runtime closure
-- of some packages to some audiences.
data Act = Act
  { -- | The packages it hands on, or runs, by key.
    actRoots :: ![Text],
    -- | Whether it gives copies of them, or runs them as a service.
    actDelivery :: !Delivery,
    -- | Those it hands them on to, by the name of their audience.
    actTo :: !(NonEmpty Text),
    -- | Every package found from what it hands on, as though it were all that
    -- is distributed, by key.
    actFound :: ![Text],
    -- | The store paths of the runtime closure of what it hands on, one per
    -- line.
    actClosure :: !StorePath,
    -- | Where it runs NixOS, the store paths NixOS made of its modules, rather
    -- than built of a source, one per line, which are taken to be its own.
    actGenerated :: !(Maybe StorePath)
  }
  deriving (Show, Eq, Generic)

instance Validity Act

instance HasCodec Act where
  codec = actCodec

-- [check:ref GoldenManifestJson]
{-# ANN actCodec ("DisableMutations" :: String) #-}
actCodec :: JSONCodec Act
actCodec =
  object "Act" $
    Act
      <$> requiredField "roots" "The packages it hands on, or runs, by key" .= actRoots
      <*> requiredField "delivery" "Whether it gives copies of them, or runs them as a service" .= actDelivery
      <*> requiredFieldWith
        "to"
        ( bimapCodec
            (maybe (Left "It names no audience, so it gives what it gives to no one: name those it is for.") Right . NE.nonEmpty)
            NE.toList
            codec
        )
        "Those it hands them on to, by the name of their audience"
        .= actTo
      <*> requiredField "found" "Every package found from what it hands on, by key" .= actFound
      <*> requiredField "closure" "The store paths of the runtime closure of what it hands on, one per line" .= actClosure
      <*> optionalField "generated" "Where it runs NixOS, the store paths NixOS made of its modules, one per line" .= actGenerated

-- | What is wrong with which audiences acts give to: that there is no act,
-- that an act names an audience there is not, or that no act names an
-- audience, which is then owed nothing, as a misspelling of it would be.
actsProblems :: Map Text Audience -> Map Text Act -> [String]
actsProblems audiences acts =
  concat
    [ ["acts: there is none, so nothing is distributed; say in acts what is." | Map.null acts],
      [ unwords [concat ["acts.", Text.unpack name, ".to:"], "it names", Text.unpack audience, "but there is no such audience, so say who they are in audiences, or name one that is there."]
      | (name, act) <- Map.toList acts,
        audience <- NE.toList (actTo act),
        not (Map.member audience audiences)
      ],
      [ unwords [concat ["audiences.", Text.unpack audience, ":"], "no act gives to it, so it is owed nothing, as a misspelling of it would be; name it in the to of the acts that give to it."]
      | audience <- Map.keys audiences,
        not (any ((audience `elem`) . actTo) acts)
      ]
    ]

-- | A store path, by which a package is known here rather than a file to open.
newtype StorePath = StorePath {unStorePath :: Text}
  deriving (Show, Eq, Ord, Generic)

instance Validity StorePath

instance HasCodec StorePath where
  codec = dimapCodec StorePath unStorePath codec

data Package = Package
  { -- | Its derivation, by which other packages name it.
    packageKey :: !Text,
    packageName :: !Text,
    packageVersion :: !Text,
    -- | Expressions of its licenses, all of which apply.
    packageLicenses :: ![Expression LicenseName],
    -- | Where its license files are.
    packageSource :: !(Maybe StorePath),
    -- | Everything it is built from, with the patches applied to it.
    packageSources :: ![StorePath],
    -- | The records of how stdenv changes its source before building it, which
    -- some licenses ask to be made known: one for a package whose derivation
    -- can change it, and none for any other. [ref:Changes]
    packageChanges :: ![StorePath],
    packageOutputs :: ![Output],
    -- | What it links against, by key.
    packageLinksAgainst :: ![Text],
    -- | What of that it hands on to whatever links against it, by key.
    packagePropagates :: ![Text],
    -- | What a static build of whatever links against it compiles in besides
    -- it, by key.
    packageCompiledInWith :: ![Text],
    -- | What builds it, if its code can be shipped, by key.
    packageBuiltWith :: ![Text],
    -- | Whether what is shipped links against it, which licensure decides once
    -- it knows the runtime closure, see 'Licensure.Owe.resolveGraph'.
    packageLinkedIn :: !Linkage,
    -- | The programs and libraries of others in the runtime closure that it can
    -- be compiled into, by key, which licensure decides once it knows the
    -- runtime closure, see 'Licensure.Owe.resolveGraph'.
    packageCompiledInto :: ![Text],
    -- | Whether isOurs says it is of ours, so that what it is built with is
    -- ours to account for.
    packageOurs :: !Ownership,
    -- | Whether an act gives it, which, as licensure checks each act, is
    -- whether that act does.
    packageDistributed :: !Distribution,
    packageKind :: !PackageKind,
    -- | The GHC that builds it, by key, if it is a Haskell package that
    -- nixpkgs' Haskell builder builds.
    packageCompiler :: !(Maybe Text),
    -- | Whether what is shipped is built with it directly, rather than it
    -- being found only as a dependency of what is, so that licensure must
    -- know how it is used, which licensure decides once it knows the runtime
    -- closure.
    packageDirect :: !Directness
  }
  deriving (Show, Eq, Generic)

instance Validity Package

instance HasCodec Package where
  codec = packageCodec

-- [check:ref GoldenManifestJson]
{-# ANN packageCodec ("DisableMutations" :: String) #-}
packageCodec :: JSONCodec Package
packageCodec =
  object "Package" $
    Package
      <$> requiredField "key" "Its derivation" .= packageKey
      <*> requiredField "name" "Name" .= packageName
      <*> requiredField "version" "Version" .= packageVersion
      <*> requiredFieldWith "licenses" (listCodec packageLicenseCodec) "Expressions of its licenses, all of which apply" .= packageLicenses
      <*> optionalFieldOrNull "src" "Source" .= packageSource
      <*> optionalFieldWithOmittedDefault "sources" [] "Sources and patches" .= packageSources
      <*> optionalFieldWithOmittedDefault "changes" [] "The records of how stdenv changes its source before building it" .= packageChanges
      <*> requiredField "outputs" "Its outputs" .= packageOutputs
      <*> optionalFieldWithOmittedDefault "linksAgainst" [] "What it links against" .= packageLinksAgainst
      <*> optionalFieldWithOmittedDefault "propagates" [] "What of that it hands on" .= packagePropagates
      <*> optionalFieldWithOmittedDefault "compiledInWith" [] "What a static build compiles in besides it" .= packageCompiledInWith
      <*> optionalFieldWithOmittedDefault "builtWith" [] "What builds it" .= packageBuiltWith
      <*> optionalFieldWithOmittedDefaultWith "linkedIn" linkageCodec LinkageNone "Whether what is shipped links against it" .= packageLinkedIn
      <*> optionalFieldWithOmittedDefault "compiledInto" [] "The programs of others it can be compiled into, by key" .= packageCompiledInto
      <*> requiredFieldWith "ours" ownershipCodec "Whether isOurs says it is of ours" .= packageOurs
      <*> requiredFieldWith "distributed" distributionCodec "Whether it is distributed" .= packageDistributed
      <*> requiredField "kind" "What kind of code it is" .= packageKind
      <*> optionalFieldOrNull "compiler" "The GHC that builds it" .= packageCompiler
      <*> optionalFieldWithOmittedDefaultWith "direct" directnessCodec DirectnessIndirect "Whether what is shipped is built with it directly" .= packageDirect

data Linkage = LinkageLinkedIn | LinkageNone
  deriving (Show, Eq, Generic)

instance Validity Linkage

linkageCodec :: JSONCodec Linkage
linkageCodec =
  dimapCodec
    ( \case
        True -> LinkageLinkedIn
        False -> LinkageNone
    )
    ( \case
        LinkageLinkedIn -> True
        LinkageNone -> False
    )
    codec

data Ownership = OwnershipOurs | OwnershipOthers
  deriving (Show, Eq, Generic)

instance Validity Ownership

ownershipCodec :: JSONCodec Ownership
ownershipCodec =
  dimapCodec
    ( \case
        True -> OwnershipOurs
        False -> OwnershipOthers
    )
    ( \case
        OwnershipOurs -> True
        OwnershipOthers -> False
    )
    codec

data Distribution = DistributionGiven | DistributionNotGiven
  deriving (Show, Eq, Generic)

instance Validity Distribution

distributionCodec :: JSONCodec Distribution
distributionCodec =
  dimapCodec
    ( \case
        True -> DistributionGiven
        False -> DistributionNotGiven
    )
    ( \case
        DistributionGiven -> True
        DistributionNotGiven -> False
    )
    codec

-- | Whether what is shipped is built with a package directly, or it is found
-- only as a dependency of what is.
data Directness = DirectnessDirect | DirectnessIndirect
  deriving (Show, Eq, Generic)

instance Validity Directness

directnessCodec :: JSONCodec Directness
directnessCodec =
  dimapCodec
    ( \case
        True -> DirectnessDirect
        False -> DirectnessIndirect
    )
    ( \case
        DirectnessDirect -> True
        DirectnessIndirect -> False
    )
    codec

-- | What kind of code a package is, which says how licensure finds the code
-- of other projects it compiles in.
data PackageKind
  = -- | Anything else, whose code of other projects someone must declare.
    PackageKindNix
  | -- | A Haskell package, whose cabal file says which foreign sources it
    -- compiles.
    PackageKindHaskell
  | -- | A Rust crate that a Rust package vendors, whose build script may
    -- compile any foreign file of its source.
    PackageKindCrate
  | -- | A boot library of GHC, which GHC compiles into whatever links against
    -- it from archives of its own, and whose cabal file says which foreign
    -- sources it compiles.
    PackageKindBoot
  deriving (Show, Eq, Generic)

instance Validity PackageKind

instance HasCodec PackageKind where
  codec = packageKindCodec

-- [check:ref GoldenEnumCodecs]
{-# ANN packageKindCodec ("DisableMutations" :: String) #-}
packageKindCodec :: JSONCodec PackageKind
packageKindCodec =
  stringConstCodec
    ( (PackageKindNix, "nix")
        :| [ (PackageKindHaskell, "haskell"),
             (PackageKindCrate, "crate"),
             (PackageKindBoot, "boot")
           ]
    )

-- | Where what Cargo says of the crates of a Rust package is.
data CargoMetadata = CargoMetadata
  { -- | The key of the Rust package.
    cargoMetadataKey :: !Text,
    -- | What cargo metadata wrote, with the store path of each crate's
    -- source.
    cargoMetadataFile :: !StorePath
  }
  deriving (Show, Eq, Generic)

instance Validity CargoMetadata

instance HasCodec CargoMetadata where
  codec = cargoMetadataCodec

-- [check:ref GoldenManifestJson]
{-# ANN cargoMetadataCodec ("DisableMutations" :: String) #-}
cargoMetadataCodec :: JSONCodec CargoMetadata
cargoMetadataCodec =
  object "CargoMetadata" $
    CargoMetadata
      <$> requiredField "key" "The key of the Rust package" .= cargoMetadataKey
      <*> requiredField "file" "What cargo metadata wrote" .= cargoMetadataFile

-- | Where Cabal says which units the components of a Haskell package depend
-- on, but for its test suites and benchmarks.
data HaskellUnits = HaskellUnits
  { -- | The key of the Haskell package.
    haskellUnitsKey :: !Text,
    -- | The ids of the units, one per line.
    haskellUnitsFile :: !StorePath
  }
  deriving (Show, Eq, Generic)

instance Validity HaskellUnits

instance HasCodec HaskellUnits where
  codec = haskellUnitsCodec

-- [check:ref GoldenManifestJson]
{-# ANN haskellUnitsCodec ("DisableMutations" :: String) #-}
haskellUnitsCodec :: JSONCodec HaskellUnits
haskellUnitsCodec =
  object "HaskellUnits" $
    HaskellUnits
      <$> requiredField "key" "The key of the Haskell package" .= haskellUnitsKey
      <*> requiredField "file" "The ids of the units, one per line" .= haskellUnitsFile

-- | A GHC that builds Haskell code that can be shipped.
data Ghc = Ghc
  { -- | Its key.
    ghcKey :: !Text,
    -- | Its package database, in package.conf.d, the source of each of its
    -- boot libraries that holds code, in sources, by name, and where GHC's
    -- build changes its source, the record of how it changes that of each, in
    -- changes, by name. [ref:Changes]
    ghcBoot :: !StorePath,
    -- | What it hands on to what it builds, by key, which is what its boot
    -- libraries link against.
    ghcHandsOn :: ![Text],
    -- | What it is built from, which its boot libraries are too.
    ghcSources :: ![StorePath]
  }
  deriving (Show, Eq, Generic)

instance Validity Ghc

instance HasCodec Ghc where
  codec = ghcCodec

-- [check:ref GoldenManifestJson]
{-# ANN ghcCodec ("DisableMutations" :: String) #-}
ghcCodec :: JSONCodec Ghc
ghcCodec =
  object "Ghc" $
    Ghc
      <$> requiredField "key" "Its key" .= ghcKey
      <*> requiredField "boot" "Its package database and the sources of its boot libraries" .= ghcBoot
      <*> optionalFieldWithOmittedDefault "handsOn" [] "What it hands on to what it builds" .= ghcHandsOn
      <*> optionalFieldWithOmittedDefault "sources" [] "What it is built from" .= ghcSources

-- | An expression of licenses, any of whose operands may also be an SPDX
-- expression in a string, as nixpkgs gives a license it has no attribute for.
-- [check:ref ManifestFormat]
{-# ANN packageLicenseCodec ("DisableMutations" :: String) #-}
packageLicenseCodec :: JSONCodec (Expression LicenseName)
packageLicenseCodec =
  let leafCodec :: JSONCodec (Expression LicenseName)
      leafCodec =
        dimapCodec
          ( \case
              Left name -> ExpressionLeaf name
              Right expression -> spdxPackageLicenses expression
          )
          ( \case
              ExpressionLeaf name -> Left name
              compound@(ExpressionAnd _ _) -> Right (renderExpression renderLicenseName compound)
              compound@(ExpressionOr _ _) -> Right (renderExpression renderLicenseName compound)
          )
          (eitherCodec codec (object "Spdx" (requiredField' "spdx")))
   in dimapCodec joinExpression (mapLeaves ExpressionLeaf) (expressionCodec leafCodec)

data Output = Output
  { outputName :: !Text,
    outputPath :: !StorePath
  }
  deriving (Show, Eq, Generic)

instance Validity Output

instance HasCodec Output where
  codec = outputCodec

-- [check:ref GoldenManifestJson]
{-# ANN outputCodec ("DisableMutations" :: String) #-}
outputCodec :: JSONCodec Output
outputCodec =
  object "Output" $
    Output
      <$> requiredField "name" "Name, such as out or bin" .= outputName
      <*> requiredField "path" "Store path" .= outputPath

-- [check:ref GoldenLicenseExpressions]
{-# ANN spdxPackageLicenses ("DisableMutations" :: String) #-}

-- | The licenses of an SPDX expression that a package states itself, rather
-- than nixpkgs, and an expression that does not parse as one license
-- licensure does not know.
spdxPackageLicenses :: Text -> Expression LicenseName
spdxPackageLicenses expression =
  case parseLicenseExpression expression of
    Left _ -> ExpressionLeaf (LicenseNameOther expression)
    Right parsed -> parsed

data PartOverride = PartOverride
  { -- | The versions of the part it is about, if not all.
    -- What licensure knows is about the versions someone looked at, because
    -- what a part holds and how it is licensed can change with any of them.
    partOverrideVersions :: !(Maybe [Text]),
    -- | The outputs of the part it is about, by name, if not all: it applies
    -- only where no other output of the part is in the runtime closure, such
    -- as a choice of license that holds for a library but not for the
    -- programs beside it.
    partOverrideOnlyOutputs :: !(Maybe [Text]),
    -- | The licenses it is used under, where nixpkgs is wrong or lists a
    -- choice as if all of it applied.
    partOverrideLicenses :: !(Maybe [LicenseName]),
    -- | Which choice its licenses leave it is used under, where it is not the
    -- one licensure would take.
    partOverrideChoice :: !(Maybe ChoiceOverride),
    -- | Whose the foreign sources are that a Haskell package compiles.
    partOverrideCSources :: !(Maybe CSources),
    -- | The code of other projects that a part that is no Haskell package
    -- holds.
    partOverrideVendored :: !(Maybe VendoredDeclaration),
    partOverrideObligations :: !(Maybe ObligationsOverride),
    partOverrideUse :: !(Maybe UseOverride),
    -- | In which form it is in what is distributed, where licensure is wrong.
    partOverrideForm :: !(Maybe FormOverride),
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
    { partOverrideVersions = Nothing,
      partOverrideOnlyOutputs = Nothing,
      partOverrideLicenses = Nothing,
      partOverrideChoice = Nothing,
      partOverrideCSources = Nothing,
      partOverrideVendored = Nothing,
      partOverrideObligations = Nothing,
      partOverrideUse = Nothing,
      partOverrideForm = Nothing,
      partOverrideOpaque = Nothing,
      partOverrideReason = Nothing
    }

instance HasCodec PartOverride where
  codec = partOverrideCodec

-- [check:ref GoldenManifestJson]
{-# ANN partOverrideCodec ("DisableMutations" :: String) #-}
partOverrideCodec :: JSONCodec PartOverride
partOverrideCodec =
  object "PartOverride" $
    PartOverride
      <$> optionalField "versions" "The versions it is about" .= partOverrideVersions
      <*> optionalField "onlyOutputs" "The outputs it is about" .= partOverrideOnlyOutputs
      <*> optionalField "licenses" "The licenses it is used under" .= partOverrideLicenses
      <*> optionalField "choice" "Which choice its licenses leave it is used under" .= partOverrideChoice
      <*> optionalField "cSources" "Whose its foreign sources are" .= partOverrideCSources
      <*> optionalField "vendored" "The code of other projects it holds" .= partOverrideVendored
      <*> optionalField "obligations" "What it obliges us to, where licensure is wrong" .= partOverrideObligations
      <*> optionalField "use" "How it is used, where licensure is wrong" .= partOverrideUse
      <*> optionalField "form" "In which form it is in what is distributed, where licensure is wrong" .= partOverrideForm
      <*> optionalField "opaque" "How the dependencies it vendors where no walk can see are accounted for" .= partOverrideOpaque
      <*> optionalField "reason" "Why its licenses or foreign sources are as it says" .= partOverrideReason

-- | A choice among the licenses of a part, which is the recipient's to make,
-- where licensure would take another, so it says why.
data ChoiceOverride = ChoiceOverride
  { -- | The licenses of the choice, all of which then apply.
    choiceOverrideLicenses :: ![LicenseName],
    choiceOverrideReason :: !Text
  }
  deriving (Show, Eq, Generic)

instance Validity ChoiceOverride

instance HasCodec ChoiceOverride where
  codec = choiceOverrideCodec

-- [check:ref GoldenManifestJson]
{-# ANN choiceOverrideCodec ("DisableMutations" :: String) #-}
choiceOverrideCodec :: JSONCodec ChoiceOverride
choiceOverrideCodec =
  object "ChoiceOverride" $
    ChoiceOverride
      <$> requiredField "licenses" "The licenses of the choice" .= choiceOverrideLicenses
      <*> requiredField "reason" "Why" .= choiceOverrideReason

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
  codec = useOverrideCodec

-- [check:ref GoldenManifestJson]
{-# ANN useOverrideCodec ("DisableMutations" :: String) #-}
useOverrideCodec :: JSONCodec UseOverride
useOverrideCodec =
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
  codec = useCodec

-- [check:ref GoldenEnumCodecs]
{-# ANN useCodec ("DisableMutations" :: String) #-}
useCodec :: JSONCodec Use
useCodec =
  stringConstCodec
    ( (UseStatic, "static")
        :| [ (UseDynamic, "dynamic"),
             (UseShipped, "shipped"),
             (UseNone, "none")
           ]
    )

-- | A judgement about the form a part is in, where what its outputs hold
-- does not tell, such as a program that holds its scripts compiled into it,
-- so it says why.
data FormOverride = FormOverride
  { formOverrideForm :: !Form,
    formOverrideReason :: !Text
  }
  deriving (Show, Eq, Generic)

instance Validity FormOverride

instance HasCodec FormOverride where
  codec = formOverrideCodec

-- [check:ref GoldenManifestJson]
{-# ANN formOverrideCodec ("DisableMutations" :: String) #-}
formOverrideCodec :: JSONCodec FormOverride
formOverrideCodec =
  object "FormOverride" $
    FormOverride
      <$> requiredField "is" "In which form it is: source, object or both" .= formOverrideForm
      <*> requiredField "reason" "Why" .= formOverrideReason

-- | Who said what an override or a fulfilment says.
data Origin
  = -- | The user, who is held to keeping it in step with what is distributed.
    OriginUser
  | -- | licensure, which knows it about a part many users distribute.
    OriginKnown

-- | Whose each foreign source of a Haskell package is, by path inside its
-- source: a path ending in a slash stands for everything under it.
data CSources = CSources
  { -- | Those that are the library's own, under its own licenses.
    cSourcesOwn :: ![Text],
    -- | Those that are the code of other projects.
    cSourcesVendored :: ![VendoredSources],
    -- | Those that a crate's build script never compiles, such as those of
    -- another platform, whatever they are.
    cSourcesUnused :: ![Text]
  }
  deriving (Show, Eq, Generic)

instance Validity CSources

instance HasCodec CSources where
  codec = cSourcesCodec

-- [check:ref GoldenManifestJson]
{-# ANN cSourcesCodec ("DisableMutations" :: String) #-}
cSourcesCodec :: JSONCodec CSources
cSourcesCodec =
  object "CSources" $
    CSources
      <$> optionalFieldWithOmittedDefault "own" [] "Its own, by path" .= cSourcesOwn
      <*> optionalFieldWithOmittedDefault "vendored" [] "The code of other projects" .= cSourcesVendored
      <*> optionalFieldWithOmittedDefault "unused" [] "Those its build never compiles, by path" .= cSourcesUnused

-- | Code of another project among the foreign sources of a Haskell package.
data VendoredSources = VendoredSources
  { vendoredSourcesName :: !Text,
    vendoredSourcesLicenses :: ![LicenseName],
    -- | Its foreign sources, by path, as in 'CSources'.
    vendoredSourcesFiles :: ![Text]
  }
  deriving (Show, Eq, Generic)

instance Validity VendoredSources

instance HasCodec VendoredSources where
  codec = vendoredSourcesCodec

-- [check:ref GoldenManifestJson]
{-# ANN vendoredSourcesCodec ("DisableMutations" :: String) #-}
vendoredSourcesCodec :: JSONCodec VendoredSources
vendoredSourcesCodec =
  object "VendoredSources" $
    VendoredSources
      <$> requiredField "name" "Name" .= vendoredSourcesName
      <*> requiredField "licenses" "Licenses" .= vendoredSourcesLicenses
      <*> requiredField "files" "Its files, by path" .= vendoredSourcesFiles

-- | What someone found looking through the source of a part that is no
-- Haskell package, which licensure cannot look into, so it says why.
data VendoredDeclaration = VendoredDeclaration
  { vendoredDeclarationCode :: ![VendoredCode],
    vendoredDeclarationReason :: !Text
  }
  deriving (Show, Eq, Generic)

instance Validity VendoredDeclaration

instance HasCodec VendoredDeclaration where
  codec = vendoredDeclarationCodec

-- [check:ref GoldenManifestJson]
{-# ANN vendoredDeclarationCodec ("DisableMutations" :: String) #-}
vendoredDeclarationCodec :: JSONCodec VendoredDeclaration
vendoredDeclarationCodec =
  object "VendoredDeclaration" $
    VendoredDeclaration
      <$> requiredField "code" "The code of other projects it holds" .= vendoredDeclarationCode
      <*> requiredField "reason" "How that was found" .= vendoredDeclarationReason

-- | Code of another project that a part holds.
data VendoredCode = VendoredCode
  { vendoredCodeName :: !Text,
    vendoredCodeLicenses :: ![LicenseName],
    -- | The files of the part it is in, by their path inside its source, if
    -- someone found them, so that it counts as modified only where they were
    -- changed, and not wherever the part was.
    vendoredCodeFiles :: !(Maybe [Text])
  }
  deriving (Show, Eq, Generic)

instance Validity VendoredCode

instance HasCodec VendoredCode where
  codec = vendoredCodeCodec

-- [check:ref GoldenManifestJson]
{-# ANN vendoredCodeCodec ("DisableMutations" :: String) #-}
vendoredCodeCodec :: JSONCodec VendoredCode
vendoredCodeCodec =
  object "VendoredCode" $
    VendoredCode
      <$> requiredField "name" "Name" .= vendoredCodeName
      <*> requiredField "licenses" "Licenses" .= vendoredCodeLicenses
      <*> optionalField "files" "The files of the part it is in" .= vendoredCodeFiles

-- | A legal judgement someone made, so it says why.
data ObligationsOverride = ObligationsOverride
  { obligationsOverrideNotice :: !(Maybe Waived),
    obligationsOverrideSource :: !(Maybe Waived),
    -- | Whether those who use what is distributed over a network are owed its
    -- source, where they never interact with it.
    obligationsOverrideNetworkSource :: !(Maybe Waived),
    obligationsOverrideReason :: !Text
  }
  deriving (Show, Eq, Generic)

instance Validity ObligationsOverride

instance HasCodec ObligationsOverride where
  codec = obligationsOverrideCodec

-- [check:ref GoldenManifestJson]
{-# ANN obligationsOverrideCodec ("DisableMutations" :: String) #-}
obligationsOverrideCodec :: JSONCodec ObligationsOverride
obligationsOverrideCodec =
  object "ObligationsOverride" $
    ObligationsOverride
      <$> optionalField "notice" "That a notice is not owed, as false" .= obligationsOverrideNotice
      <*> optionalField "source" "That the source is not owed, as false" .= obligationsOverrideSource
      <*> optionalField "networkSource" "That its source is not owed to those who use what is distributed over a network, as false" .= obligationsOverrideNetworkSource
      <*> requiredField "reason" "Why" .= obligationsOverrideReason

-- | That an obligation licensure derives is not owed, written as false: an
-- override can only waive what is owed, never add to it.
data Waived = Waived
  deriving (Show, Eq, Generic)

instance Validity Waived

instance HasCodec Waived where
  codec = waivedCodec

-- Waived has one value, which is written as false, so a mutant of how it is
-- written that still writes false is the same codec.
{-# ANN waivedCodec ("DisableMutation: ConstBool" :: String) #-}
waivedCodec :: JSONCodec Waived
waivedCodec = bimapCodec readWaived writtenWaived codec

-- | That an obligation is not owed, as an override can only say, as false.
-- [allow:HsNoStringError] bimapCodec takes what it cannot read as a String.
readWaived :: Bool -> Either String Waived
readWaived owed = if owed then Left "An override can only say that an obligation is not owed, as false; true would change nothing." else Right Waived

writtenWaived :: Waived -> Bool
writtenWaived Waived = False

data ExtraPart = ExtraPart
  { extraPartName :: !Text,
    extraPartVersion :: !Text,
    extraPartLicenses :: ![LicenseName],
    extraPartUse :: !Section
  }
  deriving (Show, Eq, Generic)

instance Validity ExtraPart

instance HasCodec ExtraPart where
  codec = extraPartCodec

-- [check:ref GoldenManifestJson]
{-# ANN extraPartCodec ("DisableMutations" :: String) #-}
extraPartCodec :: JSONCodec ExtraPart
extraPartCodec =
  object "ExtraPart" $
    ExtraPart
      <$> requiredField "name" "Name" .= extraPartName
      <*> requiredField "version" "Version" .= extraPartVersion
      <*> requiredField "licenses" "Licenses" .= extraPartLicenses
      <*> requiredField "use" "How it ends up in what is distributed" .= extraPartUse
