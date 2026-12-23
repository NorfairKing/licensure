{-# LANGUAGE OverloadedStrings #-}

-- | GHC's boot libraries, read from its package database, each as a part of
-- its own.
-- GHC compiles them into whatever links against them.
-- nixpkgs has no package for any of them, so only the package databases of
-- what it builds, and Cabal, tell which of them a program links.
module Licensure.Ghc
  ( Unit (..),
    UnitId (..),
    UnitCode (..),
    UnitLibrary (..),
    parseUnit,
    UnitError (..),
    Boot (..),
    withBootLibraries,
    withLinkedUnits,
    bootKey,
    linkerName,
  )
where

import qualified Data.ByteString as SB
import Data.Containers.ListUtils (nubOrd)
import Data.List.NonEmpty (NonEmpty)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Lazy as LazyMap
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (maybeToList)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.String (IsString (..))
import Data.Text (Text)
import qualified Data.Text as Text
import Distribution.InstalledPackageInfo (InstalledPackageInfo (..), parseInstalledPackageInfo)
import Distribution.Pretty (prettyShow)
import Distribution.Types.LibraryName (LibraryName (..))
import Distribution.Types.PackageId (PackageIdentifier (..))
import Distribution.Types.PackageName (unPackageName)
import qualified Distribution.Types.UnitId as Cabal
import Licensure.Manifest
import Licensure.Name

-- | What licensure reads of a unit of a package database.
data Unit = Unit
  { unitId :: !UnitId,
    unitName :: !PartName,
    unitVersion :: !Version,
    -- | Its SPDX license expression.
    unitLicense :: !Text,
    -- | The units it depends on.
    unitDepends :: ![UnitId],
    -- | The C libraries it links against, by the name the linker takes.
    unitExtraLibraries :: ![Text],
    unitLibrary :: !UnitLibrary,
    unitCode :: !UnitCode
  }
  deriving (Show, Eq)

-- | The id of a unit in a package database, which GHCs can share.
newtype UnitId = UnitId {unUnitId :: Text}
  deriving (Show, Eq, Ord)

instance IsString UnitId where
  fromString = UnitId . Text.pack

-- | Whether a unit holds Haskell code, which a virtual unit, such as
-- system-cxx-std-lib, does not: that only stands for what it links against.
data UnitCode = UnitCodeHaskell | UnitCodeNone
  deriving (Show, Eq)

-- | Which library of its package a unit is.
data UnitLibrary
  = UnitLibraryMain
  | -- | A library of its package besides the one named for the package,
    -- which is linked only into what depends on it by its own unit.
    UnitLibrarySub
  deriving (Show, Eq)

-- | Why a unit of a package database cannot be read.
newtype UnitError
  = -- | Cabal cannot parse it, for the reasons it gives.
    UnitErrorUnparseable (NonEmpty String)
  deriving (Show, Eq)

-- | A unit from what a package database holds of it, or why it cannot be
-- read.
parseUnit :: SB.ByteString -> Either UnitError Unit
parseUnit contents = case parseInstalledPackageInfo contents of
  Left errors -> Left (UnitErrorUnparseable errors)
  Right (_, info) ->
    Right
      Unit
        { unitId = UnitId (Text.pack (Cabal.unUnitId (installedUnitId info))),
          unitName = PartName (Text.pack (unPackageName (pkgName (sourcePackageId info)))),
          unitVersion = Version (Text.pack (prettyShow (pkgVersion (sourcePackageId info)))),
          unitLicense = Text.pack $ case license info of
            Left spdx -> prettyShow spdx
            Right legacy -> prettyShow legacy,
          unitDepends = map (UnitId . Text.pack . Cabal.unUnitId) (depends info),
          unitExtraLibraries = map Text.pack (extraLibraries info),
          unitLibrary = case sourceLibName info of
            LMainLibName -> UnitLibraryMain
            LSubLibName _ -> UnitLibrarySub,
          unitCode = if null (hsLibraries info) then UnitCodeNone else UnitCodeHaskell
        }

-- | What licensure knows of the boot libraries of one GHC.
data Boot = Boot
  { -- | The key of GHC.
    bootGhc :: !PackageKey,
    -- | What GHC is built from, which its boot libraries are too.
    bootSources :: ![StoreSource],
    -- | The record of how GHC's build changes the source of each boot
    -- library, by its name, where it can change any.
    bootChanges :: !(Map PartName StorePath),
    -- | The units of its package database.
    bootUnits :: ![Unit],
    -- | Where the source of each boot library is, by its name.
    bootSourceOf :: !(Map PartName StorePath),
    -- | For each C library, by the name the linker takes, the key of the
    -- package holding it that GHC hands on to what it builds.
    bootLibraryPackages :: !(Map Text PackageKey),
    -- | Whether GHC is nixpkgs' own, which then changes its boot libraries.
    bootDefinedBy :: !DefinedBy
  }

-- | The key of a boot library of a GHC.
bootKey :: PackageKey -> UnitId -> PackageKey
bootKey ghc unit = PackageKey (Text.pack (concat ["boot:", Text.unpack (unPackageKey ghc), ":", Text.unpack (unUnitId unit)]))

-- | The packages found, plus every boot library that holds code as a package
-- of its own.
-- A boot package links against the boot libraries it depends on and the C
-- libraries GHC hands on for it.
-- Each Haskell package also links against the boot libraries its key directly
-- depends on, taken from the GHC that builds it, or from every GHC when that is
-- unknown.
-- Each hands on what it links against, as nixpkgs' Haskell builder does.
-- A unit without code is left out, and what depends on it links against
-- what it does instead.
-- A C library that GHC does not hand on, such as libc, comes with the
-- compiler of whatever links it, as for any other package.
-- nixpkgs hands GHC itself to what depends on its ghc library, so linking
-- against GHC is linking against that boot library.
withBootLibraries :: [Boot] -> Map PackageKey (Set UnitId) -> [Package] -> [Package]
withBootLibraries boots directUnits packages =
  let -- What depending on a unit amounts to, by its GHC and its id, because
      -- GHCs can share the ids of their units: linking against it,
      -- or for one without code, against what it links against.
      linksOf :: Map (PackageKey, UnitId) [PackageKey]
      -- Lazily, because what depending on a unit without code amounts to is
      -- what depending on its own dependencies does.
      linksOf =
        LazyMap.fromList
          [ ( (bootGhc boot, unitId unit),
              case unitCode unit of
                UnitCodeHaskell -> [bootKey (bootGhc boot) (unitId unit)]
                UnitCodeNone -> unitLinks boot unit
            )
          | boot <- boots,
            unit <- bootUnits boot
          ]
      unitLinks :: Boot -> Unit -> [PackageKey]
      unitLinks boot unit =
        concat
          [ concatMap (\dependency -> Map.findWithDefault [] (bootGhc boot, dependency) linksOf) (unitDepends unit),
            [key | library <- unitExtraLibraries unit, Just key <- [Map.lookup library (bootLibraryPackages boot)]]
          ]
      bootPackage :: Boot -> Unit -> Package
      bootPackage boot unit =
        let links = nubOrd (unitLinks boot unit)
         in Package
              { packageKey = bootKey (bootGhc boot) (unitId unit),
                packageName = unitName unit,
                packageVersion = unitVersion unit,
                packageLicenses = [spdxPackageLicenses (unitLicense unit)],
                packageSource = Map.lookup (unitName unit) (bootSourceOf boot),
                packageSourceSubdir = Nothing,
                packageSources = bootSources boot,
                packageChanges = maybeToList (Map.lookup (unitName unit) (bootChanges boot)),
                packageOutputs = [],
                packageLinksAgainst = links,
                packagePropagates = links,
                packageCompiledInWith = [],
                packageBuiltWith = [],
                packageLinkedIn = LinkageNone,
                packageCompiledInto = [],
                packageOurs = OwnershipOthers,
                packageDistributed = DistributionNotGiven,
                packageKind = PackageKindBoot,
                packageCompiler = Nothing,
                packageCompilers = [],
                packageTools = [],
                packageBuiltFrom = BuiltFromSource,
                packageDefinedBy = bootDefinedBy boot,
                packageDirect = DirectnessIndirect
              }
      ghcLibraries :: Map PackageKey PackageKey
      ghcLibraries =
        Map.fromList
          [ (bootGhc boot, bootKey (bootGhc boot) (unitId unit))
          | boot <- boots,
            unit <- bootUnits boot,
            unitName unit == "ghc",
            unitCode unit == UnitCodeHaskell
          ]
      instead :: [PackageKey] -> [PackageKey]
      instead = map (\key -> Map.findWithDefault key key ghcLibraries)
      linked :: Package -> Package
      linked package =
        let units = maybe [] Set.toList (Map.lookup (packageKey package) directUnits)
            ghcs :: [PackageKey]
            ghcs = maybe (map bootGhc boots) pure (packageCompiler package)
            links = [link | ghc <- ghcs, unit <- units, link <- Map.findWithDefault [] (ghc, unit) linksOf]
         in package
              { packageLinksAgainst = nubOrd (instead (packageLinksAgainst package) ++ links),
                packagePropagates = nubOrd (instead (packagePropagates package) ++ links)
              }
   in map linked packages ++ [bootPackage boot unit | boot <- boots, unit <- bootUnits boot, unitCode unit == UnitCodeHaskell]

-- | The packages found, with what each Haskell package links against and
-- hands on among the Haskell libraries found, as their package databases
-- say, rather than as nixpkgs hands them on.
--
-- nixpkgs hands on with a Haskell library what its executables and every
-- sub-library of it depend on, but GHC links a program only against the
-- units that its components depend on, those depend on, and so on, which
-- are all GHC compiles it against too, so no code of any other library,
-- not even inlined, can be in it.
-- So a package is linked against the libraries of the units its components
-- depend on, as Cabal says, or else as its package database says, and hands
-- on those of the units its main library depends on.
-- A sub-library is linked into what depends on its unit, so depending on it
-- links against what it depends on as well.
--
-- Given the ids of the units of GHCs, which withBootLibraries links, the
-- units of each Haskell library found, by its key, and the units that the
-- components of each Haskell package that is distributed or ours depend on,
-- but its own, by its key.
-- A package keeps what nixpkgs links it against and hands on where a unit
-- it depends on is in no package database found, because what that links
-- against is unknown.
-- What is not a Haskell library found, such as a C library, it keeps either
-- way.
withLinkedUnits :: Set UnitId -> Map PackageKey [Unit] -> Map PackageKey (Set UnitId) -> [Package] -> [Package]
withLinkedUnits bootUnitIds databaseUnits cabalUnits packages =
  let -- For each unit, the packages whose databases hold it, and what
      -- depending on it links against besides those: for a sub-library,
      -- what it depends on.
      known :: Map UnitId ([PackageKey], [UnitId])
      known =
        Map.fromListWith
          (\(keys, through) (others, _) -> (keys ++ others, through))
          [ ( unitId unit,
              ( [key],
                case unitLibrary unit of
                  UnitLibraryMain -> []
                  UnitLibrarySub -> unitDepends unit
              )
            )
          | (key, units) <- Map.toList databaseUnits,
            unit <- units
          ]
      libraries :: Set PackageKey
      libraries = Set.fromList (concatMap fst (Map.elems known))
      linkedThrough :: Set UnitId -> [UnitId] -> Set PackageKey -> Maybe (Set PackageKey)
      linkedThrough seen pending linked = case pending of
        [] -> Just linked
        unit : rest
          | Set.member unit seen || Set.member unit bootUnitIds -> linkedThrough seen rest linked
          | otherwise -> do
              (keys, through) <- Map.lookup unit known
              linkedThrough (Set.insert unit seen) (through ++ rest) (Set.union linked (Set.fromList keys))
      linkedBy :: [UnitId] -> Maybe (Set PackageKey)
      linkedBy units = linkedThrough Set.empty units Set.empty
      relinked :: Package -> Package
      relinked package =
        let key = packageKey package
            own = Map.findWithDefault [] key databaseUnits
            components = case Map.lookup key cabalUnits of
              Just units -> Just (Set.toList units)
              Nothing -> concatMap unitDepends own <$ NE.nonEmpty own
            library = concatMap unitDepends <$> NE.nonEmpty [unit | unit <- own, unitLibrary unit == UnitLibraryMain]
            instead :: Maybe [UnitId] -> [PackageKey] -> [PackageKey]
            instead units nixpkgs = case units >>= linkedBy of
              Nothing -> nixpkgs
              Just linked -> filter (`Set.notMember` libraries) nixpkgs ++ Set.toList (Set.delete key linked)
         in package
              { packageLinksAgainst = instead components (packageLinksAgainst package),
                packagePropagates = instead library (packagePropagates package)
              }
   in map relinked packages

-- | The name the linker takes a library by, from the name of a file of it: a
-- static archive or a shared library.
linkerName :: Text -> Maybe Text
linkerName file = do
  rest <- Text.stripPrefix "lib" file
  case Text.stripSuffix ".a" rest of
    Just name -> Just name
    Nothing -> case Text.breakOn ".so" rest of
      (name, suffix)
        | not (Text.null name),
          suffix == ".so" || ".so." `Text.isPrefixOf` suffix ->
            Just name
      _ -> Nothing
