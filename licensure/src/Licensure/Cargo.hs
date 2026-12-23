{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The crates that Cargo compiles into a Rust package, from what cargo
-- metadata says when run for the platform and features it is built with.
module Licensure.Cargo
  ( Metadata (..),
    MetadataPackage (..),
    MetadataNode (..),
    MetadataDep (..),
    compiledCrates,
    buildScriptCrates,
    Crates (..),
    comparedCrates,
    withCrates,
    crateOrigin,
  )
where

import Autodocodec
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, maybeToList)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Validity (Validity)
import Data.Validity.Text ()
import GHC.Generics (Generic)
import Licensure.Manifest
import Licensure.Name
import Licensure.Source

-- | What licensure reads of what cargo metadata writes.
-- [tag:CargoMetadata] licensure's build adds to it what cargo metadata cannot
-- know: the store path of each vendored crate's source as src, and, where the
-- build changed the copy of a crate that it compiles, the record of how as
-- changes.
data Metadata = Metadata
  { metadataPackages :: ![MetadataPackage],
    metadataWorkspaceMembers :: ![Text],
    metadataNodes :: ![MetadataNode]
  }
  deriving (Show, Eq, Generic)

instance Validity Metadata

instance HasCodec Metadata where
  codec =
    object "Metadata" $
      Metadata
        <$> requiredField "packages" "Every crate" .= metadataPackages
        <*> requiredField "workspace_members" "The crates of the workspace" .= metadataWorkspaceMembers
        <*> requiredFieldWith "resolve" (object "Resolve" (requiredField "nodes" "How the crates depend on each other")) "How the crates depend on each other" .= metadataNodes

data MetadataPackage = MetadataPackage
  { metadataPackageId :: !Text,
    metadataPackageName :: !PartName,
    metadataPackageVersion :: !Version,
    -- | Its SPDX license expression.
    metadataPackageLicense :: !(Maybe Text),
    -- | The kinds of each of its targets, such as lib, proc-macro or
    -- custom-build, which its build script is.
    metadataPackageTargetKinds :: ![[Text]],
    -- | Where Cargo takes it from, such as a registry or a git repository,
    -- which is none for a crate of the source of the Rust package.
    metadataPackageOrigin :: !(Maybe Text),
    -- | The store path of its source, for a vendored crate whose source was
    -- found.
    -- None for a crate that is part of the Rust package's own source.
    metadataPackageSource :: !(Maybe StorePath),
    -- | The record of how the build changed the copy of it that it compiles,
    -- where that differs from its source.
    metadataPackageChanges :: !(Maybe StorePath)
  }
  deriving (Show, Eq, Generic)

instance Validity MetadataPackage

instance HasCodec MetadataPackage where
  codec =
    object "MetadataPackage" $
      MetadataPackage
        <$> requiredField "id" "Its id" .= metadataPackageId
        <*> requiredField "name" "Name" .= metadataPackageName
        <*> requiredField "version" "Version" .= metadataPackageVersion
        <*> optionalFieldOrNull "license" "Its SPDX license expression" .= metadataPackageLicense
        <*> requiredFieldWith "targets" (listCodec (object "Target" (requiredField "kind" "Its kinds"))) "Its targets" .= metadataPackageTargetKinds
        <*> optionalFieldOrNull "source" "Where Cargo takes it from" .= metadataPackageOrigin
        <*> optionalFieldOrNull "src" "The store path of its source" .= metadataPackageSource
        <*> optionalFieldOrNull "changes" "The record of how the build changed it" .= metadataPackageChanges

data MetadataNode = MetadataNode
  { metadataNodeId :: !Text,
    metadataNodeDeps :: ![MetadataDep]
  }
  deriving (Show, Eq, Generic)

instance Validity MetadataNode

instance HasCodec MetadataNode where
  codec =
    object "MetadataNode" $
      MetadataNode
        <$> requiredField "id" "Its id" .= metadataNodeId
        <*> requiredField "deps" "What it depends on" .= metadataNodeDeps

data MetadataDep = MetadataDep
  { metadataDepPackage :: !Text,
    -- | The kind of each way it is depended on: none for a normal
    -- dependency, build or dev otherwise.
    metadataDepKinds :: ![Maybe Text]
  }
  deriving (Show, Eq, Generic)

instance Validity MetadataDep

instance HasCodec MetadataDep where
  codec =
    object "MetadataDep" $
      MetadataDep
        <$> requiredField "pkg" "Its id" .= metadataDepPackage
        <*> requiredFieldWith "dep_kinds" (listCodec (object "DepKind" (requiredFieldWith "kind" (maybeCodec codec) "Its kind"))) "How it is depended on" .= metadataDepKinds

-- | The vendored crates compiled into what the workspace builds: every crate
-- reachable from its members through normal dependencies.
-- Procedural macros, and what only they depend on, are left out, because they
-- only run while compiling.
-- What only a build script or a test depends on is not compiled in as Rust,
-- but see 'buildScriptCrates'.
-- A crate in the Rust package's own source is part of it, not vendored.
-- One from a registry or a git repository is vendored, whether or not its
-- vendored source was found.
compiledCrates :: Metadata -> [MetadataPackage]
compiledCrates metadata =
  let reached = reachedFrom (dependencies metadata) (metadataWorkspaceMembers metadata)
   in [package | package <- metadataPackages metadata, Set.member (metadataPackageId package) reached, isVendored package]

-- | The vendored crates that the build script of a crate of the workspace or
-- of a crate compiled in depends on, through normal dependencies, other than
-- those compiled in anyway.
-- Their Rust only runs while compiling, but a build script can compile files
-- they hold into the crate it builds, as one that depends on lua-src does
-- with the C of Lua.
-- What only the build script of such a crate depends on only builds that
-- build script, so it is left out.
buildScriptCrates :: Metadata -> [MetadataPackage]
buildScriptCrates metadata =
  let depsOf = dependencies metadata
      compiled = reachedFrom depsOf (metadataWorkspaceMembers metadata)
      scripted = Set.fromList [metadataPackageId package | package <- metadataPackages metadata, any ("custom-build" `elem`) (metadataPackageTargetKinds package)]
      buildDeps = [dep | crate <- Set.toList compiled, Set.member crate scripted, dep <- depsOf (Just "build") crate]
      reached = Set.difference (reachedFrom depsOf buildDeps) compiled
   in [package | package <- metadataPackages metadata, Set.member (metadataPackageId package) reached, isVendored package]

isVendored :: MetadataPackage -> Bool
isVendored package = isJust (metadataPackageSource package) || isJust (metadataPackageOrigin package)

-- | What each crate depends on in a way of a kind, as cargo metadata names
-- it, but for procedural macros, which only run while compiling.
dependencies :: Metadata -> Maybe Text -> Text -> [Text]
dependencies metadata =
  let procMacros = Set.fromList [metadataPackageId package | package <- metadataPackages metadata, any ("proc-macro" `elem`) (metadataPackageTargetKinds package)]
      nodes :: Map Text [MetadataDep]
      nodes = Map.fromList [(metadataNodeId node, metadataNodeDeps node) | node <- metadataNodes metadata]
   in \kind crate ->
        [ metadataDepPackage dep
        | dep <- Map.findWithDefault [] crate nodes,
          kind `elem` metadataDepKinds dep,
          not (Set.member (metadataDepPackage dep) procMacros)
        ]

-- | The crates given and every crate they reach through normal dependencies.
reachedFrom :: (Maybe Text -> Text -> [Text]) -> [Text] -> Set Text
reachedFrom depsOf =
  let go :: Set Text -> [Text] -> Set Text
      go seen = \case
        [] -> seen
        crate : rest
          | Set.member crate seen -> go seen rest
          | otherwise -> go (Set.insert crate seen) (depsOf Nothing crate ++ rest)
   in go Set.empty

-- | The vendored crates of a Rust package, as licensure tells them apart.
data Crates = Crates
  { cratesCompiled :: ![MetadataPackage],
    -- | Those that only build scripts depend on, which a build script may
    -- compile files of into what it builds.
    cratesOfBuildScripts :: ![MetadataPackage]
  }

-- | The vendored crates of a Rust package, where licensure found the source
-- of every one of them.
-- licensure's build finds the source of a crate only where it can compare
-- that with the copy the build compiles, so a crate without one may have
-- been changed in ways nothing records.
comparedCrates :: Crates -> Maybe Crates
comparedCrates crates =
  if all (isJust . metadataPackageSource) (cratesCompiled crates ++ cratesOfBuildScripts crates)
    then Just crates
    else Nothing

-- | The packages found, plus a package for each crate of a Rust package, by
-- the key of that package, which it then links against.
withCrates :: [(PackageKey, Crates)] -> [Package] -> [Package]
withCrates crates packages =
  let -- A crate is changed by the build of the Rust package that vendors it.
      definedByOf :: PackageKey -> DefinedBy
      definedByOf key = Map.findWithDefault DefinedByElsewhere key (Map.fromList [(packageKey package, packageDefinedBy package) | package <- packages])
      cratesOf :: Map PackageKey [Package]
      cratesOf =
        Map.fromList
          [ (key, map (crateOf key (definedByOf key) PackageKindCrate) (cratesCompiled ofKey) ++ map (crateOf key (definedByOf key) PackageKindBuildCrate) (cratesOfBuildScripts ofKey))
          | (key, ofKey) <- crates
          ]
      linked :: Package -> Package
      linked package = case Map.lookup (packageKey package) cratesOf of
        Nothing -> package
        Just linkedCrates -> package {packageLinksAgainst = packageLinksAgainst package ++ map packageKey linkedCrates}
   in map linked packages ++ concat (Map.elems cratesOf)

crateOf :: PackageKey -> DefinedBy -> PackageKind -> MetadataPackage -> Package
crateOf rustKey definedBy kind crate =
  Package
    { packageKey = PackageKey (Text.pack (concat ["crate:", Text.unpack (unPackageKey rustKey), ":", Text.unpack (metadataPackageId crate)])),
      packageName = metadataPackageName crate,
      packageVersion = metadataPackageVersion crate,
      packageLicenses = maybe [] (pure . spdxPackageLicenses) (metadataPackageLicense crate),
      packageSource = metadataPackageSource crate,
      packageSourceSubdir = Nothing,
      packageSources = [StoreSource source (crateOrigin crate) Nothing | source <- maybeToList (metadataPackageSource crate)],
      packageChanges = maybeToList (metadataPackageChanges crate),
      packageOutputs = [],
      packageLinksAgainst = [],
      packagePropagates = [],
      packageCompiledInWith = [],
      packageBuiltWith = [],
      packageLinkedIn = LinkageNone,
      packageCompiledInto = [],
      packageOurs = OwnershipOthers,
      packageDistributed = DistributionNotGiven,
      packageKind = kind,
      packageCompiler = Nothing,
      packageCompilers = [],
      packageTools = [],
      packageBuiltFrom = BuiltFromSource,
      packageDefinedBy = definedBy,
      packageDirect = DirectnessIndirect
    }

-- | Where Cargo fetched a crate from, by where cargo metadata says it takes it
-- from: crates.io's download of it, or the commit of the git repository it
-- names.
-- cargo metadata does not say what a crate hashes to, so none is known.
-- A crate of another registry, whose downloads Cargo finds through its index,
-- has none that licensure knows.
crateOrigin :: MetadataPackage -> Maybe SourceOrigin
crateOrigin crate =
  let name = unPartName (metadataPackageName crate)
      version = unVersion (metadataPackageVersion crate)
      fromCratesIo :: Bool
      fromCratesIo = metadataPackageOrigin crate `elem` map Just ["registry+https://github.com/rust-lang/crates.io-index", "sparse+https://index.crates.io/"]
   in case Text.stripPrefix "git+" =<< metadataPackageOrigin crate of
        Just git ->
          let (repository, revision) = Text.breakOn "#" git
           in case Text.stripPrefix "#" revision of
                Just commit
                  | not (Text.null commit) ->
                      Just
                        ( SourceOriginGit
                            GitCheckout
                              { gitCheckoutRepository = SourceUrl (Text.takeWhile (/= '?') repository),
                                gitCheckoutRevision = Revision commit,
                                gitCheckoutHash = Nothing,
                                gitCheckoutSubpath = Nothing
                              }
                        )
                _ -> Nothing
        Nothing
          | fromCratesIo ->
              Just
                ( SourceOriginFetched
                    Fetched
                      { fetchedUrls = SourceUrl (Text.concat ["https://static.crates.io/crates/", name, "/", name, "-", version, ".crate"]) :| [],
                        fetchedHash = Nothing,
                        fetchedSubpath = Nothing,
                        fetchedPostFetch = Nothing
                      }
                )
          | otherwise -> Nothing
