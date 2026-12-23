{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | What the first stage hands licensure: the packages the Nix walk found,
-- their licenses, what we do with them and for whom, and the policy and
-- overrides the stage was called with.
-- Only the Nix code in this repository writes it, from the same revision as
-- the licensure that reads it, so it is not a public format.
module Licensure.Manifest
  ( Manifest (..),
    Act (..),
    HandsOn (..),
    actsProblems,
    StorePath (..),
    StoreSource (..),
    Within (..),
    Package (..),
    packageBuiltSource,
    Linkage (..),
    linkageCodec,
    Ownership (..),
    Distribution (..),
    Directness (..),
    directnessCodec,
    Output (..),
    PackageKind (..),
    packagePartKind,
    CargoMetadata (..),
    HaskellUnits (..),
    Ghc (..),
    Compiler (..),
    BuiltFrom (..),
    builtFromCodec,
    DefinedBy (..),
    definedByCodec,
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
import Licensure.Policy (Audience, Claim (..), Delivery, LicenseTerms, Policy, Stated, claimName, claimStatedCodec)
import Licensure.SourcePath (SourcePath)
import Licensure.Store.StorePath (StorePath (..))

data Manifest = Manifest
  { manifestPolicy :: !Policy,
    -- | The audiences that acts give to, by a name of our choosing.
    manifestAudiences :: !(Map AudienceName Audience),
    -- | What we do with what is distributed, and for whom, by a name of our
    -- choosing.
    manifestActs :: !(Map ActName Act),
    -- | Every package found, each once.
    manifestPackages :: ![Package],
    -- | The packages found only as tools that build others, by key, whose
    -- changes are not recorded, so that none of them can be a part.
    manifestToolsOnly :: ![PackageKey],
    -- | What licensure cannot know, or knows wrong, about a part, by its name.
    manifestParts :: !(Map PartName PartOverride),
    -- | What licensure knows about parts that nixpkgs gets wrong or leaves
    -- out, by their name, for those the user does not override.
    -- It is about parts that many users distribute and need not be about any
    -- part this user does, so licensure never reports one as stale.
    manifestKnown :: !(Map PartName PartOverride),
    -- | What licensure knows that licenses it does not know of ask, by the
    -- names parts give them, for those the policy does not declare.
    -- Like what it knows of parts, it need not be about any part this user
    -- distributes, so licensure never reports one as unneeded.
    manifestKnownLicenseTerms :: !(Map Text LicenseTerms),
    -- | Parts no walk finds.
    manifestExtraParts :: ![ExtraPart],
    -- | The packages whose dependencies are vendored in a way no walk of
    -- nixpkgs can see into, by key, as another package may share its name.
    manifestOpaque :: ![PackageKey],
    -- | What Cargo says of the crates of each Rust package found.
    manifestCargoMetadata :: ![CargoMetadata],
    -- | Store paths in the runtime closure that are our own files and that no
    -- package outputs, such as one of our sources that a package links to
    -- rather than copies.
    manifestOurPaths :: ![StorePath],
    -- | Which units the components of each Haskell package that is
    -- distributed or ours depend on, as Cabal says.
    manifestHaskellUnits :: ![HaskellUnits],
    -- | The GHCs that build Haskell code that can be shipped.
    manifestGhcs :: ![Ghc],
    -- | The names of packages whose whole copyright we hold, each with how we
    -- know, so that their own licenses do not bind us.
    -- By default no package is, because others usually contribute to free
    -- software under its license.
    manifestCopyrightHeld :: !(Map PartName Text),
    -- | The libraries that are needed from outside the search path of the
    -- dynamic loader, because the system that runs what is distributed
    -- provides them, by soname, each with why.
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
      <*> requiredFieldWith "audiences" (textKeysCodec AudienceName unAudienceName codec) "Those an act gives what it gives to, by name" .= manifestAudiences
      <*> requiredFieldWith "acts" (textKeysCodec ActName unActName codec) "What we do with what is distributed, and for whom, by name" .= manifestActs
      <*> requiredField "packages" "Every package found" .= manifestPackages
      <*> optionalFieldWithOmittedDefault "toolsOnly" [] "The packages found only as tools that build others, whose changes are not recorded" .= manifestToolsOnly
      <*> optionalFieldWithOmittedDefaultWith "parts" (textKeysCodec PartName unPartName codec) mempty "Overrides by part name" .= manifestParts
      <*> optionalFieldWithOmittedDefaultWith "known" (textKeysCodec PartName unPartName codec) mempty "What licensure knows, by part name" .= manifestKnown
      <*> optionalFieldWithOmittedDefault "knownLicenseTerms" mempty "What licensure knows that licenses it does not know of ask, by name" .= manifestKnownLicenseTerms
      <*> optionalFieldWithOmittedDefault "extraParts" [] "Parts no walk finds" .= manifestExtraParts
      <*> optionalFieldWithOmittedDefault "opaque" [] "Packages with dependencies no walk can see into, by key" .= manifestOpaque
      <*> optionalFieldWithOmittedDefault "cargoMetadata" [] "What Cargo says of the crates of each Rust package found" .= manifestCargoMetadata
      <*> optionalFieldWithOmittedDefault "ourPaths" [] "Store paths of the runtime closure that are files of our own" .= manifestOurPaths
      <*> optionalFieldWithOmittedDefault "haskellUnits" [] "Which units the components of each Haskell package that is distributed or ours depend on" .= manifestHaskellUnits
      <*> optionalFieldWithOmittedDefault "ghcs" [] "The GHCs that build Haskell code that can be shipped" .= manifestGhcs
      <*> optionalFieldWithOmittedDefaultWith "copyrightHeld" (textKeysCodec PartName unPartName codec) mempty "The names of packages whose whole copyright we hold, with how we know" .= manifestCopyrightHeld
      <*> optionalFieldWithOmittedDefault "systemLibraries" mempty "The libraries the system it runs on provides, by soname, with why" .= manifestSystemLibraries

-- | One thing we do with what is distributed: giving the runtime closure of
-- some packages to some audiences, or running it as a service for them.
data Act = Act
  { -- | The packages it hands on, or runs, by key.
    actRoots :: ![PackageKey],
    -- | Whether it gives copies of them, or runs them as a service.
    actDelivery :: !Delivery,
    -- | Those it hands them on to, by the name of their audience.
    actTo :: !(NonEmpty AudienceName),
    -- | Every package found from what it hands on, as though it were all that
    -- is distributed, by key.
    actFound :: ![PackageKey],
    -- | The packages its extraRoots name, by key, each of which must have an
    -- output in its runtime closure, or it changes nothing for it.
    actExtraRoots :: ![PackageKey],
    -- | What licensure cannot know, or knows wrong, about a part in this act
    -- alone, by its name, each thing of which is taken over what the overrides
    -- of every act say of it.
    actParts :: !(Map PartName PartOverride),
    -- | A file listing the store paths of the runtime closure of what it hands
    -- on, one per line.
    actClosure :: !StorePath,
    -- | Where it runs NixOS, a file for each system it runs listing the store
    -- paths NixOS generated from its modules rather than built from a source,
    -- one per line.
    -- licensure takes these to be ours.
    actGenerated :: ![StorePath],
    -- | What of its runtime closure it hands on itself.
    actHandsOn :: !HandsOn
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
      <*> optionalFieldWithOmittedDefault "extraRoots" [] "The packages its extraRoots name, by key" .= actExtraRoots
      <*> optionalFieldWithOmittedDefaultWith "parts" (textKeysCodec PartName unPartName codec) mempty "Overrides in this act alone, by part name" .= actParts
      <*> requiredField "closure" "The store paths of the runtime closure of what it hands on, one per line" .= actClosure
      <*> optionalFieldWithOmittedDefault "generated" [] "Where it runs NixOS, a file for each system it runs listing the store paths NixOS made of its modules, one per line" .= actGenerated
      <*> optionalFieldWithOmittedDefault "handsOn" HandsOnClosure "What of its runtime closure it hands on itself" .= actHandsOn

-- | What of the runtime closure of what an act gives it hands on itself.
data HandsOn
  = -- | All of it.
    HandsOnClosure
  | -- | Only the outputs of what it gives and of what is ours, with what is
    -- compiled into them, because those it gives to fetch the rest from
    -- elsewhere, such as from the binary cache of nixpkgs.
    HandsOnGiven
  deriving (Show, Eq, Generic)

instance Validity HandsOn

instance HasCodec HandsOn where
  codec = handsOnCodec

-- [check:ref GoldenEnumCodecs]
{-# ANN handsOnCodec ("DisableMutations" :: String) #-}
handsOnCodec :: JSONCodec HandsOn
handsOnCodec = stringConstCodec ((HandsOnClosure, "closure") :| [(HandsOnGiven, "given")])

-- | What is wrong with how acts and audiences refer to each other: there is
-- no act, an act names an audience that does not exist, or an audience no act
-- names.
-- An unnamed audience is owed nothing, so it is most likely a misspelling.
actsProblems :: Map AudienceName Audience -> Map ActName Act -> [String]
actsProblems audiences acts =
  concat
    [ ["acts: there is none, so nothing is distributed; say in acts what is." | Map.null acts],
      [ unwords [concat ["acts.", Text.unpack (unActName name), ".to:"], "it names", Text.unpack (unAudienceName audience), "but there is no such audience, so say who they are in audiences, or name one that is there."]
      | (name, act) <- Map.toList acts,
        audience <- NE.toList (actTo act),
        not (Map.member audience audiences)
      ],
      [ unwords [concat ["audiences.", Text.unpack (unAudienceName audience), ":"], "no act gives to it, so it is owed nothing, which most likely means it is misspelt; name it in the to of the acts that give to it."]
      | audience <- Map.keys audiences,
        not (any ((audience `elem`) . actTo) acts)
      ]
    ]

data Package = Package
  { -- | A key unique among packages, by which other packages name it: its
    -- derivation, for a package nixpkgs builds.
    packageKey :: !PackageKey,
    packageName :: !PartName,
    packageVersion :: !Version,
    -- | Expressions of its licenses, all of which apply.
    packageLicenses :: ![Expression LicenseName],
    -- | Its source as its authors released it, where licensure looks for its
    -- license files and foreign sources.
    packageSource :: !(Maybe StorePath),
    -- | The directory inside its source that its build builds, where that is
    -- not the root of the source, which is where a Haskell package's cabal
    -- file is.
    -- The manifest leaves it out; licensure sets it from the records of how
    -- its source is changed.
    packageSourceSubdir :: !(Maybe Text),
    -- | Everything it is built from: its sources and the patches nixpkgs
    -- applies to them.
    packageSources :: ![StoreSource],
    -- | The records of how its source is changed before and during its build,
    -- which some licenses ask to be made known; none for a package without a
    -- source of its own. [ref:Changes]
    packageChanges :: ![StorePath],
    packageOutputs :: ![Output],
    -- | What it links against, by key.
    packageLinksAgainst :: ![PackageKey],
    -- | What of that it hands on to whatever links against it, by key.
    packagePropagates :: ![PackageKey],
    -- | What a static build of whatever links against it compiles in besides
    -- it, by key.
    packageCompiledInWith :: ![PackageKey],
    -- | What builds it, if its code can be shipped, by key.
    packageBuiltWith :: ![PackageKey],
    -- | Whether what is shipped links against it.
    -- The manifest leaves it out; licensure sets it once it knows the runtime
    -- closure.
    packageLinkedIn :: !Linkage,
    -- | The programs and libraries of others in the runtime closure that it can
    -- be compiled into, by key.
    -- The manifest leaves it out; licensure sets it once it knows the runtime
    -- closure.
    packageCompiledInto :: ![PackageKey],
    -- | Whether the user declared it ours, so that what it is built with is
    -- ours to account for.
    packageOurs :: !Ownership,
    -- | Whether some act gives it.
    -- While licensure checks one act, whether that act gives it.
    packageDistributed :: !Distribution,
    packageKind :: !PackageKind,
    -- | The GHC that builds it, by key, if it is a Haskell package that
    -- nixpkgs' Haskell builder builds.
    packageCompiler :: !(Maybe PackageKey),
    -- | The compilers that compile its code: its C compiler, its GHC and its
    -- rustcs.
    packageCompilers :: ![Compiler],
    -- | The other tools its build is given, any of which may compile too.
    packageTools :: ![Compiler],
    -- | Whether nixpkgs says it is built from source, or from a binary, such
    -- as one its vendor compiled.
    packageBuiltFrom :: !BuiltFrom,
    -- | Whether its derivation is the one nixpkgs' own expression makes, at
    -- a revision licensure knows.
    packageDefinedBy :: !DefinedBy,
    -- | Whether what is shipped is built with it directly, rather than
    -- reaching it only through a dependency.
    -- licensure must then know how it is used.
    -- licensure sets it once it knows the runtime closure.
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
      <*> optionalFieldOrNull "sourceSubdir" "The directory inside its source that its build builds" .= packageSourceSubdir
      <*> optionalFieldWithOmittedDefault "sources" [] "Sources and patches" .= packageSources
      <*> optionalFieldWithOmittedDefault "changes" [] "The records of how stdenv changes its source before building it" .= packageChanges
      <*> requiredField "outputs" "Its outputs" .= packageOutputs
      <*> optionalFieldWithOmittedDefault "linksAgainst" [] "What it links against" .= packageLinksAgainst
      <*> optionalFieldWithOmittedDefault "propagates" [] "What of that it hands on" .= packagePropagates
      <*> optionalFieldWithOmittedDefault "compiledInWith" [] "What a static build compiles in besides it" .= packageCompiledInWith
      <*> optionalFieldWithOmittedDefault "builtWith" [] "What builds it" .= packageBuiltWith
      <*> optionalFieldWithOmittedDefaultWith "linkedIn" linkageCodec LinkageNone "Whether what is shipped links against it" .= packageLinkedIn
      <*> optionalFieldWithOmittedDefault "compiledInto" [] "The programs and libraries of others it can be compiled into, by key" .= packageCompiledInto
      <*> requiredFieldWith "ours" ownershipCodec "Whether the user declared it ours" .= packageOurs
      <*> requiredFieldWith "distributed" distributionCodec "Whether it is distributed" .= packageDistributed
      <*> requiredField "kind" "What kind of code it is" .= packageKind
      <*> optionalFieldOrNull "compiler" "The GHC that builds it" .= packageCompiler
      <*> optionalFieldWithOmittedDefault "compilers" [] "The compilers that compile its code" .= packageCompilers
      <*> optionalFieldWithOmittedDefault "tools" [] "The other tools its build is given" .= packageTools
      <*> optionalFieldWithOmittedDefaultWith "builtFrom" builtFromCodec BuiltFromUnstated "Whether nixpkgs says it is built from source or from a binary" .= packageBuiltFrom
      <*> optionalFieldWithOmittedDefaultWith "nixpkgs" definedByCodec DefinedByElsewhere "Whether its derivation is nixpkgs' own" .= packageDefinedBy
      <*> optionalFieldWithOmittedDefaultWith "direct" directnessCodec DirectnessIndirect "Whether what is shipped is built with it directly" .= packageDirect

-- | The directory that a package's build builds, as its source's store path
-- followed by the directory inside the source, where that is not the root of
-- the source; packages built from the same source can build different
-- directories of it.
packageBuiltSource :: Package -> Maybe StorePath
packageBuiltSource package = do
  source <- packageSource package
  pure $ case packageSourceSubdir package of
    Nothing -> source
    Just subdir -> StorePath (Text.intercalate "/" [unStorePath source, subdir])

-- | A source a package is built from, or a patch applied to it, by the store
-- path licensure reads it at, with where it can be fetched, which is what a
-- licenses page points at.
data StoreSource = StoreSource
  { storeSourcePath :: !StorePath,
    storeSourceOrigin :: !(Maybe SourceOrigin),
    -- | Where nothing says where it can be fetched from, the output of a
    -- derivation it is, or is inside, which may.
    storeSourceWithin :: !(Maybe Within)
  }
  deriving (Show, Eq, Ord, Generic)

instance Validity StoreSource

instance HasCodec StoreSource where
  codec = storeSourceCodec

-- [check:ref ManifestFormat]
-- [check:ref GoldenManifestJson]
{-# ANN storeSourceCodec ("DisableMutations" :: String) #-}
storeSourceCodec :: JSONCodec StoreSource
storeSourceCodec =
  object "StoreSource" $
    StoreSource
      <$> requiredField "path" "Its store path" .= storeSourcePath
      <*> optionalFieldOrNull "origin" "Where it can be fetched from, where that is known" .= storeSourceOrigin
      <*> optionalFieldOrNull "within" "The output of a derivation it is, or is inside, where nothing else says where it can be fetched from" .= storeSourceWithin

-- | The output of a derivation that a source is, or is a directory of, as the
-- context of the string that names the source tells it.
-- The second stage reads where that can be fetched from in its .drv file,
-- which evaluation cannot, as a flake evaluates purely.
data Within = Within
  { -- | The path of its .drv file.
    withinDerivation :: !StorePath,
    withinOutput :: !Text
  }
  deriving (Show, Eq, Ord, Generic)

instance Validity Within

instance HasCodec Within where
  codec = withinCodec

-- [check:ref ManifestFormat]
-- [check:ref GoldenManifestJson]
{-# ANN withinCodec ("DisableMutations" :: String) #-}
withinCodec :: JSONCodec Within
withinCodec =
  object "Within" $
    Within
      <$> requiredField "derivation" "The path of the .drv file of the derivation" .= withinDerivation
      <*> requiredField "output" "The name of the output" .= withinOutput

data Linkage = LinkageLinkedIn | LinkageNone
  deriving (Show, Eq, Generic)

instance Validity Linkage

-- [check:ref GoldenEnumCodecs]
{-# ANN linkageCodec ("DisableMutations" :: String) #-}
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

-- [check:ref GoldenEnumCodecs]
{-# ANN directnessCodec ("DisableMutations" :: String) #-}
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
  | -- | A Rust crate that a Rust package vendors but only build scripts
    -- depend on, which runs only while compiling, but whose foreign files the
    -- build script of a crate compiled in may compile.
    PackageKindBuildCrate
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
             (PackageKindBuildCrate, "build-crate"),
             (PackageKindBoot, "boot")
           ]
    )

-- | What kind of part a package of a kind is, as a licenses page tells parts
-- of one name apart by.
packagePartKind :: PackageKind -> PartKind
packagePartKind = \case
  PackageKindNix -> PartKindOther
  PackageKindHaskell -> PartKindHaskell
  PackageKindCrate -> PartKindRust
  PackageKindBuildCrate -> PartKindRust
  PackageKindBoot -> PartKindHaskell

-- | Where what Cargo says of the crates of a Rust package is.
data CargoMetadata = CargoMetadata
  { -- | The key of the Rust package.
    cargoMetadataKey :: !PackageKey,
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
-- on, except its test suites and benchmarks, other than its own components.
data HaskellUnits = HaskellUnits
  { -- | The key of the Haskell package.
    haskellUnitsKey :: !PackageKey,
    -- | A file listing the ids of the units, one per line.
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
    ghcKey :: !PackageKey,
    -- | A directory with its package database in package.conf.d, the source
    -- of each boot library that holds code in sources, by name, and, where
    -- GHC's build changes a boot library's source, a record of that in
    -- changes, by name. [ref:Changes]
    ghcBoot :: !StorePath,
    -- | What it hands on to what it builds, by key, which is what its boot
    -- libraries link against.
    ghcHandsOn :: ![PackageKey],
    -- | What it is built from, which its boot libraries are too.
    ghcSources :: ![StoreSource],
    -- | Whether it is the GHC of nixpkgs' own expression, at a revision
    -- licensure knows, which is what changes its boot libraries.
    ghcDefinedBy :: !DefinedBy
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
      <*> optionalFieldWithOmittedDefaultWith "nixpkgs" definedByCodec DefinedByElsewhere "Whether it is nixpkgs' own GHC" .= ghcDefinedBy

-- [check:ref ManifestFormat]
-- [check:ref GoldenManifestJson]
{-# ANN packageLicenseCodec ("DisableMutations" :: String) #-}

-- | An expression of licenses, any of whose operands may instead be an object
-- holding an SPDX expression, which is how the walk passes on a license that
-- nixpkgs gives as a string.
-- licensure writes each license by its name.
packageLicenseCodec :: JSONCodec (Expression LicenseName)
packageLicenseCodec =
  let leafCodec :: JSONCodec (Either LicenseName Text)
      leafCodec = eitherCodec codec (object "Spdx" (requiredField' "spdx"))
      fromLeaf :: Either LicenseName Text -> Expression LicenseName
      fromLeaf = \case
        Left name -> ExpressionLeaf name
        Right expression -> spdxPackageLicenses expression
   in dimapCodec (joinExpression . mapLeaves fromLeaf) (mapLeaves Left) (expressionCodec leafCodec)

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
-- than through nixpkgs.
-- An expression that does not parse is read whole as the name of one license,
-- as any license name is, so that it is spelled the one way it is parsed even
-- where it ends in an exception licensure knows.
spdxPackageLicenses :: Text -> Expression LicenseName
spdxPackageLicenses expression =
  case parseLicenseExpression expression of
    Left _ -> ExpressionLeaf (parseLicenseName expression)
    Right parsed -> parsed

data PartOverride = PartOverride
  { -- | The versions of the part it is about, if not all.
    -- What licensure knows is about the versions someone looked at, because
    -- what a part holds and how it is licensed can change with any of them.
    partOverrideVersions :: !(Maybe [Version]),
    -- | The outputs of the part it is about, by name, if not all: it applies
    -- only where no other output of the part is in the runtime closure, such
    -- as a choice of license that holds for a library but not for the
    -- programs beside it.
    partOverrideOnlyOutputs :: !(Maybe [Text]),
    -- | The licenses it is used under, where nixpkgs is wrong or lists a
    -- choice as if all of it applied.
    partOverrideLicenses :: !(Maybe [LicenseName]),
    -- | The license choice a part is used under, where it differs from the
    -- one licensure would take, with why.
    partOverrideChoice :: !(Maybe ChoiceOverride),
    -- | Whose the foreign sources are that a Haskell package, boot library or
    -- crate compiles.
    partOverrideCSources :: !(Maybe CSources),
    -- | The code of other projects held by a part whose foreign sources
    -- licensure does not classify.
    partOverrideVendored :: !(Maybe VendoredDeclaration),
    partOverrideObligations :: !(Maybe ObligationsOverride),
    partOverrideUse :: !(Maybe UseOverride),
    -- | In which form it is in what is distributed, where licensure is wrong.
    partOverrideForm :: !(Maybe FormOverride),
    -- | How the dependencies it vendors where no walk can see are accounted
    -- for, such as by extraParts.
    partOverrideOpaque :: !(Maybe Text),
    -- | Whether its code is compiled by GPL-compatible software alone, as the
    -- entry states it, for a part licensure cannot tell that of.
    partOverrideCompiled :: !(Maybe Stated),
    -- | Whether the changes made to it are offered under its license, as the
    -- entry states it, for a part licensure cannot tell that of.
    partOverrideChanges :: !(Maybe Stated),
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
      partOverrideCompiled = Nothing,
      partOverrideChanges = Nothing,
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
      <*> optionalFieldWith (claimName ClaimIsCompiledByGplCompatibleSoftware) (claimStatedCodec ClaimIsCompiledByGplCompatibleSoftware) "Whether its code is compiled by GPL-compatible software alone" .= partOverrideCompiled
      <*> optionalFieldWith (claimName ClaimOffersChangesUnderPartLicenses) (claimStatedCodec ClaimOffersChangesUnderPartLicenses) "Whether the changes made to it are offered under its license" .= partOverrideChanges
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
-- A package can only be embedded or served as an extra part, because a Nix
-- package is not embedded without some build step that no walk sees.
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

-- | Whose each foreign source of a Haskell package, boot library or crate is,
-- by path inside its source: a path ending in a slash stands for everything
-- under it.
data CSources = CSources
  { -- | Those that are the library's own, under its own licenses.
    cSourcesOwn :: ![SourcePath],
    -- | Those that are the code of other projects.
    cSourcesVendored :: ![VendoredSources],
    -- | Those its build never compiles, such as those for another platform,
    -- whoever's code they are.
    cSourcesUnused :: ![SourcePath]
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

-- | Code of another project among the foreign sources of a Haskell package,
-- boot library or crate.
data VendoredSources = VendoredSources
  { vendoredSourcesName :: !Text,
    vendoredSourcesLicenses :: ![LicenseName],
    -- | Its foreign sources, by path, as in 'CSources'.
    vendoredSourcesFiles :: ![SourcePath]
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

-- | What someone found looking through the source of a part whose foreign
-- sources licensure does not classify, so it says why.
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
    -- | The paths of its files inside the part's source, where someone found
    -- them, so that it counts as modified only when those files were changed
    -- rather than whenever any of the part was.
    vendoredCodeFiles :: !(Maybe [SourcePath])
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

-- | A legal judgement that obligations licensure derives for a part are not
-- owed, with why.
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

-- With only one value to write, a mutant that writes a constant false behaves
-- the same as the original.
{-# ANN waivedCodec ("DisableMutation: ConstBool" :: String) #-}
waivedCodec :: JSONCodec Waived
waivedCodec = bimapCodec readWaived writtenWaived codec

-- | Reads whether an obligation is owed, which an override can only deny, as
-- false.
-- [allow:HsNoStringError] bimapCodec takes what it cannot read as a String.
readWaived :: Bool -> Either String Waived
readWaived owed = if owed then Left "An override can only say that an obligation is not owed, as false; true would change nothing." else Right Waived

writtenWaived :: Waived -> Bool
writtenWaived Waived = False

data ExtraPart = ExtraPart
  { extraPartName :: !PartName,
    extraPartVersion :: !Version,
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

-- | A compiler, or other tool, that builds the code of a package, by which
-- licensure tells whether that code is compiled by GPL-compatible software.
data Compiler
  = -- | One under these licenses, all of which apply.
    CompilerLicensed !PartName !(NonEmpty (Expression LicenseName))
  | -- | One that states no license, whose terms nothing says.
    CompilerUnlicensed !PartName
  deriving (Show, Eq, Generic)

instance Validity Compiler

instance HasCodec Compiler where
  codec = compilerCodec

-- | Each compiler as its name and its licenses, of which none are given for
-- one that states none.
-- [check:ref ManifestFormat]
-- [check:ref GoldenManifestJson]
{-# ANN compilerCodec ("DisableMutations" :: String) #-}
compilerCodec :: JSONCodec Compiler
compilerCodec =
  let toCompiler :: (PartName, [Expression LicenseName]) -> Compiler
      toCompiler (name, licenses) = maybe (CompilerUnlicensed name) (CompilerLicensed name) (NE.nonEmpty licenses)
      fromCompiler :: Compiler -> (PartName, [Expression LicenseName])
      fromCompiler = \case
        CompilerLicensed name licenses -> (name, NE.toList licenses)
        CompilerUnlicensed name -> (name, [])
   in dimapCodec toCompiler fromCompiler $
        object "Compiler" $
          (,)
            <$> requiredField "name" "Name" .= fst
            <*> requiredFieldWith "licenses" (listCodec packageLicenseCodec) "Expressions of its licenses, all of which apply" .= snd

-- | What nixpkgs says a package is built from.
data BuiltFrom
  = BuiltFromSource
  | -- | Something other than source, such as a binary its vendor compiled.
    BuiltFromBinary
  | -- | Its metadata does not say.
    BuiltFromUnstated
  deriving (Show, Eq, Generic)

instance Validity BuiltFrom

-- [check:ref ManifestFormat]
-- [check:ref GoldenEnumCodecs]
{-# ANN builtFromCodec ("DisableMutations" :: String) #-}
builtFromCodec :: JSONCodec BuiltFrom
builtFromCodec = stringConstCodec ((BuiltFromSource, "source") :| [(BuiltFromBinary, "binary"), (BuiltFromUnstated, "unstated")])

-- | Whether a derivation is the one nixpkgs' own expression makes, at a
-- revision of nixpkgs licensure knows, rather than one an overlay changed or
-- made, or one of a nixpkgs licensure cannot tell is published.
data DefinedBy
  = DefinedByNixpkgs
  | DefinedByElsewhere
  deriving (Show, Eq, Generic)

instance Validity DefinedBy

-- [check:ref ManifestFormat]
-- [check:ref GoldenEnumCodecs]
{-# ANN definedByCodec ("DisableMutations" :: String) #-}
definedByCodec :: JSONCodec DefinedBy
definedByCodec = dimapCodec (\case True -> DefinedByNixpkgs; False -> DefinedByElsewhere) (\case DefinedByNixpkgs -> True; DefinedByElsewhere -> False) codec
