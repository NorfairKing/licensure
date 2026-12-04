{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The first stage: what is distributed, how, under which licenses, and so
-- what we owe for it, out of the packages the nix build found, the runtime
-- closure, and which store paths of it are loaded into the distributed
-- executables.
-- It fails on every part the policy does not accept and on everything it
-- cannot account for, reporting every problem at once.
module Licensure.Owe
  ( OweInputs (..),
    obligationsOf,
    OweProblem (..),
    renderOweProblem,
  )
where

import Control.Applicative ((<|>))
import qualified Data.ByteString as SB
import Data.Containers.ListUtils (nubOrd, nubOrdOn)
import Data.Either (partitionEithers)
import Data.List (sortOn)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Licensure
import Licensure.Cabal
import Licensure.Manifest
import Licensure.Obligations

-- | What the first stage reads from the disk.
data OweInputs = OweInputs
  { oweInputsClosure :: ![StorePath],
    -- | The store paths of the closure that the dynamic loader loads into the
    -- distributed executables.
    oweInputsLinked :: !(Set StorePath),
    -- | The cabal file at the root of each source that has one, by the store
    -- path of the source.
    oweInputsCabalFiles :: !(Map StorePath SB.ByteString)
  }
  deriving (Show, Eq)

obligationsOf :: Manifest -> OweInputs -> Either [OweProblem] Obligations
obligationsOf manifest inputs =
  let policy = manifestPolicy manifest
      overrideOf :: Text -> PartOverride
      overrideOf = fst . overrideFor manifest
      packages = map (overrideLicenses overrideOf) (manifestPackages manifest)
      byOutput = Map.fromList [(output, package) | package <- packages, output <- packageOutputs package]
      ourPaths = Set.fromList [output | package <- packages, packageOurs package, output <- packageOutputs package]
      closure = filter (not . (`Set.member` ourPaths)) (oweInputsClosure inputs)
      theirs = filter (not . packageOurs) packages
      derived :: Package -> Use
      derived = derivedUse (Set.fromList (oweInputsClosure inputs)) (oweInputsLinked inputs) theirs
      useOf :: Package -> Use
      useOf package = maybe (derived package) useOverrideUse (partOverrideUse (overrideOf (packageName package)))
      -- Packages of the same name and version, used the same way, are one
      -- part, because one of them may only copy the other's outputs.
      grouped :: [(Use, NonEmpty Package)]
      grouped =
        [ (use, members)
        | ((_, _, use), members) <-
            Map.toList $
              Map.fromListWith
                -- Map.fromListWith hands the later one first, and the earlier
                -- one comes first in what is listed.
                (flip (<>))
                [((packageName package, packageVersion package, useOf package), package :| []) | package <- theirs]
        ]
      results = [partOf policy (oweInputsCabalFiles inputs) (overrideFor manifest (packageName package)) use members | (use, members@(package :| _)) <- grouped]
      (partProblems, foundParts) = partitionResults results
      extraParts = map extraPart (manifestExtraParts manifest)
      extraProblems = concatMap (extraPartProblems policy) (manifestExtraParts manifest)
      unknownPaths = [OweProblemUnknownPath path | path <- closure, not (Map.member path byOutput)]
      staticNames = Set.fromList [packageName package | (UseStatic, package :| _) <- grouped]
      parts =
        sortOn
          (\part -> (owedPartUse part, owedPartName part, owedPartVersion part))
          (map (applyObligationsOverride overrideOf) (catMaybes foundParts ++ extraParts))
      problems =
        concat
          [ [OweProblemStaticAsksForSource license | license <- policyAllowedStaticLicenses policy, needsSource [license]],
            [OweProblemOpaque name | name <- manifestOpaque manifest, isNothing (partOverrideOpaque (overrideOf name))],
            partProblems,
            extraProblems,
            unknownPaths,
            staleOverrideProblems manifest packages staticNames,
            unneededOverrideProblems manifest derived theirs,
            duplicateProblems parts
          ]
   in case nubOrdOn renderOweProblem problems of
        [] -> Right (Obligations parts)
        unique -> Left unique

-- | How the walk and the dynamic loader say a package is used: loaded if the
-- dynamic loader loads an output of it, or of a package of the same name and
-- version, into a distributed executable, shipped if any of its outputs is in
-- the runtime closure, compiled in if something distributed links against
-- it, and otherwise not used at all.
-- Loaded by name and version, because one package may only copy the outputs
-- of another, and so be loaded where the other is.
derivedUse :: Set StorePath -> Set StorePath -> [Package] -> Package -> Use
derivedUse inClosure linked packages package =
  let key :: Package -> (Text, Text)
      key other = (packageName other, packageVersion other)
      loaded = Set.fromList [key other | other <- packages, any (`Set.member` linked) (packageOutputs other)]
      inRuntimeClosure = any (`Set.member` inClosure) (packageOutputs package)
   in case (inRuntimeClosure, Set.member (key package) loaded, packageLinkedIn package) of
        (True, True, _) -> UseDynamic
        (True, False, _) -> UseShipped
        (False, _, True) -> UseStatic
        (False, _, False) -> UseNone

-- | The part that packages of one name and version make, used the given way,
-- held to the policy for that.
-- Each of them on its own, because two packages of the same name and version
-- need not have the same licenses.
partOf :: Policy -> Map StorePath SB.ByteString -> (PartOverride, Origin) -> Use -> NonEmpty Package -> Either [OweProblem] (Maybe OwedPart)
partOf policy cabalFiles (override, origin) use (first :| rest) =
  let package = foldl' mergePackages first rest
      runtime :: Section -> [OweProblem] -> Either [OweProblem] (Maybe OwedPart)
      runtime section = \case
        [] -> Right (Just (runtimePart override package section))
        problems -> Left problems
   in case use of
        UseStatic -> Just <$> staticPart policy (override, origin) cabalFiles package
        UseDynamic -> runtime SectionDynamic (concatMap (loadedProblems policy) (first : rest))
        UseShipped -> runtime SectionShipped (concatMap shippedProblems (first : rest))
        UseNone -> Right Nothing

-- | The user's override of a part, or else what licensure knows about it.
-- The user's replaces licensure's whole, so that what they wrote is all
-- there is to read about the part.
overrideFor :: Manifest -> Text -> (PartOverride, Origin)
overrideFor manifest name =
  case Map.lookup name (manifestParts manifest) of
    Just override -> (override, OriginUser)
    Nothing -> (Map.findWithDefault emptyPartOverride name (manifestKnown manifest), OriginKnown)

partitionResults :: [Either [e] a] -> ([e], [a])
partitionResults results =
  let (problems, values) = partitionEithers results
   in (concat problems, values)

-- | Its licenses as an override says, which are free because someone
-- decided they apply.
overrideLicenses :: (Text -> PartOverride) -> Package -> Package
overrideLicenses overrideOf package =
  case partOverrideLicenses (overrideOf (packageName package)) of
    Nothing -> package
    Just licenses -> package {packageLicenses = [PackageLicense license True | license <- licenses]}

-- | Two packages of the same name and version as one part, built from what
-- either is built from, because one of them may only copy the other's outputs
-- and so name no source of its own.
mergePackages :: Package -> Package -> Package
mergePackages package other =
  package
    { packageSource = packageSource package <|> packageSource other,
      packageSources = nubOrd (packageSources package ++ packageSources other)
    }

isAllowedIn :: [License] -> [License] -> Bool
isAllowedIn allowed licenses =
  not (null licenses) && all (`elem` allowed) licenses

allowedDynamic :: Policy -> [License]
allowedDynamic policy = policyAllowedStaticLicenses policy ++ policyAllowedDynamicLicenses policy

-- | What licensure derives a part owes from its licenses.
-- What is compiled in never owes its source, but that needs no case here:
-- the policy accepts no license for it that asks for its source.
owedFor :: [License] -> Owed
owedFor licenses =
  Owed
    { owedNotice = needsNotice licenses,
      owedSource = needsSource licenses
    }

-- | Compiled in, so under licenses accepted for that, with the foreign
-- sources of a Haskell library accounted for.
staticPart :: Policy -> (PartOverride, Origin) -> Map StorePath SB.ByteString -> Package -> Either [OweProblem] OwedPart
staticPart policy (override, origin) cabalFiles package =
  let name = packageName package
      licenses = map packageLicense (packageLicenses package)
      classification = partOverrideCSources override
      foreignSources = case packageSource package >>= (`Map.lookup` cabalFiles) of
        Nothing -> Right []
        Just cabalFile -> maybe (Left (OweProblemUnparseableCabalFile name)) Right (compiledForeignSources cabalFile)
      cProblems = case (foreignSources, classification) of
        (Left problem, Nothing) -> [problem]
        -- What the user says it compiles is all there is to go on.
        (Left problem, Just _) -> case origin of
          OriginUser -> []
          OriginKnown -> [problem]
        (Right [], Just _) -> case origin of
          OriginUser -> [OweProblemCSourcesWithoutC name]
          OriginKnown -> []
        (Right files@(_ : _), Nothing) -> [OweProblemUnclassifiedCSources name files]
        (Right files@(_ : _), Just (CSources False [])) -> [OweProblemUnclassifiedCSources name files]
        _ -> []
      vendored = maybe [] cSourcesVendored classification
      problems =
        concat
          [ [OweProblemNotAllowedStatic name licenses | not (isAllowedIn (policyAllowedStaticLicenses policy) licenses)],
            cProblems,
            [ OweProblemVendoredNotAllowed name (vendoredCodeName code) (vendoredCodeLicenses code)
            | code <- vendored,
              not (isAllowedIn (policyAllowedStaticLicenses policy) (vendoredCodeLicenses code))
            ]
          ]
   in case problems of
        [] ->
          Right
            OwedPart
              { owedPartName = name,
                owedPartVersion = packageVersion package,
                owedPartUse = SectionStatic,
                owedPartLicenses = licenses,
                owedPartSource = packageSource package,
                owedPartSources = packageSources package,
                owedPartOwed = owedFor licenses,
                owedPartVendored =
                  [ OwedVendored
                      { owedVendoredName = vendoredCodeName code,
                        owedVendoredLicenses = vendoredCodeLicenses code,
                        owedVendoredNotice = needsNotice (vendoredCodeLicenses code)
                      }
                  | code <- vendored
                  ],
                owedPartOverridden = concat [licensesOverridden override, cSourcesOverridden override, useOverridden override, opaqueOverridden override]
              }
        _ -> Left problems

runtimePart :: PartOverride -> Package -> Section -> OwedPart
runtimePart override package use =
  let licenses = map packageLicense (packageLicenses package)
   in OwedPart
        { owedPartName = packageName package,
          owedPartVersion = packageVersion package,
          owedPartUse = use,
          owedPartLicenses = licenses,
          owedPartSource = packageSource package,
          owedPartSources = packageSources package,
          owedPartOwed = owedFor licenses,
          owedPartVendored = [],
          owedPartOverridden = concat [licensesOverridden override, useOverridden override, opaqueOverridden override]
        }

licensesOverridden :: PartOverride -> [Overridden]
licensesOverridden override =
  [Overridden "licenses" (partOverrideReason override) | isJust (partOverrideLicenses override)]

cSourcesOverridden :: PartOverride -> [Overridden]
cSourcesOverridden override =
  [Overridden "cSources" (partOverrideReason override) | isJust (partOverrideCSources override)]

useOverridden :: PartOverride -> [Overridden]
useOverridden override =
  [Overridden "use" (Just (useOverrideReason useOverride)) | Just useOverride <- [partOverrideUse override]]

opaqueOverridden :: PartOverride -> [Overridden]
opaqueOverridden override =
  [Overridden "opaque" (Just reason) | Just reason <- [partOverrideOpaque override]]

extraPart :: ExtraPart -> OwedPart
extraPart part =
  OwedPart
    { owedPartName = extraPartName part,
      owedPartVersion = extraPartVersion part,
      owedPartUse = extraPartUse part,
      owedPartLicenses = extraPartLicenses part,
      owedPartSource = Nothing,
      owedPartSources = [],
      owedPartOwed = owedFor (extraPartLicenses part),
      owedPartVendored = [],
      owedPartOverridden = []
    }

-- | A loaded package must be under licenses accepted for that.
loadedProblems :: Policy -> Package -> [OweProblem]
loadedProblems policy package =
  let names = map packageLicense (packageLicenses package)
   in [OweProblemNotAllowed (packageName package) names | not (isAllowedIn (allowedDynamic policy) names)]

-- | A shipped package must be free.
shippedProblems :: Package -> [OweProblem]
shippedProblems package =
  let licenses = packageLicenses package
   in [OweProblemUnfree (packageName package) (map packageLicense licenses) | null licenses || not (all packageLicenseFree licenses)]

-- | A part someone declared is held to the policy for how they say it is
-- used, and its licenses count as free because they named them.
extraPartProblems :: Policy -> ExtraPart -> [OweProblem]
extraPartProblems policy part =
  let name = extraPartName part
      licenses = extraPartLicenses part
   in case extraPartUse part of
        SectionStatic -> [OweProblemNotAllowedStatic name licenses | not (isAllowedIn (policyAllowedStaticLicenses policy) licenses)]
        SectionEmbedded -> [OweProblemNotAllowedStatic name licenses | not (isAllowedIn (policyAllowedStaticLicenses policy) licenses)]
        SectionDynamic -> [OweProblemNotAllowed name licenses | not (isAllowedIn (allowedDynamic policy) licenses)]
        SectionShipped -> [OweProblemUnfree name [] | null licenses]

applyObligationsOverride :: (Text -> PartOverride) -> OwedPart -> OwedPart
applyObligationsOverride overrideOf part =
  case partOverrideObligations (overrideOf (owedPartName part)) of
    Nothing -> part
    Just override ->
      let owed = owedPartOwed part
       in part
            { owedPartOwed =
                Owed
                  { owedNotice = fromMaybe (owedNotice owed) (obligationsOverrideNotice override),
                    owedSource = fromMaybe (owedSource owed) (obligationsOverrideSource override)
                  },
              owedPartOverridden =
                owedPartOverridden part
                  ++ [ Overridden what (Just (obligationsOverrideReason override))
                     | (what, Just _) <-
                         [ ("obligations.notice", obligationsOverrideNotice override),
                           ("obligations.source", obligationsOverrideSource override)
                         ]
                     ]
            }

-- | A part's name and version are how it is found on a licenses page, so
-- they must be unique within how it is used.
-- Packages found are merged by them, so only an extra part can collide.
duplicateProblems :: [OwedPart] -> [OweProblem]
duplicateProblems parts =
  let counts = Map.fromListWith (+) [((owedPartUse part, owedPartName part, owedPartVersion part), 1 :: Int) | part <- parts]
   in [OweProblemDuplicateName use name version | ((use, name, version), count) <- Map.toList counts, count > 1]

-- | The user's overrides that change nothing licensure derives.
unneededOverrideProblems :: Manifest -> (Package -> Use) -> [Package] -> [OweProblem]
unneededOverrideProblems manifest derived theirs =
  concat
    [ [ OweProblemUseUnneeded name (useOverrideUse useOverride)
      | (name, override) <- Map.toList (manifestParts manifest),
        let named = filter ((== name) . packageName) theirs,
        not (null named),
        Just useOverride <- [partOverrideUse override],
        all ((== useOverrideUse useOverride) . derived) named
      ],
      [ OweProblemOpaqueUnneeded name
      | (name, override) <- Map.toList (manifestParts manifest),
        isJust (partOverrideOpaque override),
        name `notElem` manifestOpaque manifest
      ]
    ]

-- | The overrides that match nothing distributed any more.
staleOverrideProblems :: Manifest -> [Package] -> Set Text -> [OweProblem]
staleOverrideProblems manifest packages staticNames =
  let allNames = Set.fromList (map packageName packages ++ map extraPartName (manifestExtraParts manifest))
   in concat
        [ [OweProblemStale name | name <- Map.keys (manifestParts manifest), not (Set.member name allNames)],
          [ OweProblemStaleCSources name
          | (name, override) <- Map.toList (manifestParts manifest),
            Set.member name allNames,
            not (Set.member name staticNames),
            Just _ <- [partOverrideCSources override]
          ]
        ]

data OweProblem
  = OweProblemStaticAsksForSource !License
  | OweProblemOpaque !Text
  | OweProblemNotAllowed !Text ![License]
  | OweProblemNotAllowedStatic !Text ![License]
  | OweProblemUnfree !Text ![License]
  | OweProblemUnknownPath !StorePath
  | OweProblemUnparseableCabalFile !Text
  | OweProblemUnclassifiedCSources !Text ![Text]
  | OweProblemCSourcesWithoutC !Text
  | OweProblemVendoredNotAllowed !Text !Text ![License]
  | OweProblemStale !Text
  | OweProblemStaleCSources !Text
  | OweProblemDuplicateName !Section !Text !Text
  | OweProblemUseUnneeded !Text !Use
  | OweProblemOpaqueUnneeded !Text
  deriving (Show, Eq)

renderOweProblem :: OweProblem -> String
renderOweProblem = \case
  OweProblemStaticAsksForSource license ->
    unwords [concat [Text.unpack (renderLicense license), ":"], "it is in allowedStaticLicenses, but asks for the source of what it covers to come along, which it never does for what is compiled in."]
  OweProblemOpaque name ->
    unwords [concat [Text.unpack name, ":"], "its dependencies are vendored in one derivation without their licenses, which licensure cannot see into yet."]
  OweProblemNotAllowed name licenses ->
    unwords [concat [Text.unpack name, ":"], "it is loaded into what is distributed as it runs, under licenses in neither allowedStaticLicenses nor allowedDynamicLicenses:", renderLicenses licenses]
  OweProblemNotAllowedStatic name licenses ->
    unwords [concat [Text.unpack name, ":"], "it is compiled into what is distributed, under licenses not in allowedStaticLicenses:", renderLicenses licenses]
  OweProblemUnfree name licenses ->
    unwords [concat [Text.unpack name, ":"], "it is in the runtime closure of what is distributed, under licenses that are not free, or none:", renderLicenses licenses]
  OweProblemUnknownPath path ->
    unwords [Text.unpack (unStorePath path), "is in the runtime closure of what is distributed, but is no output of any package found, so add its package to extraRoots."]
  OweProblemUnparseableCabalFile name ->
    unwords [concat [Text.unpack name, ":"], "its cabal file could not be parsed, so what it compiles is unknown."]
  OweProblemUnclassifiedCSources name files ->
    unwords [concat [Text.unpack name, ":"], "it compiles foreign sources, so say in its cSources which are its own and which are another project's:", unwords (map Text.unpack files)]
  OweProblemCSourcesWithoutC name ->
    unwords [concat [Text.unpack name, ":"], "its cSources are classified, but it compiles no foreign sources, so they can go."]
  OweProblemVendoredNotAllowed name part licenses ->
    unwords [concat [Text.unpack name, ":"], "it vendors", Text.unpack part, "into what is distributed, under licenses not in allowedStaticLicenses:", renderLicenses licenses]
  OweProblemStale name ->
    unwords [concat [Text.unpack name, ":"], "it is overridden, but is not part of what is distributed any more, so the override can go."]
  OweProblemStaleCSources name ->
    unwords [concat [Text.unpack name, ":"], "its cSources are classified, but it is not compiled into what is distributed any more, so they can go."]
  OweProblemDuplicateName use name version ->
    unwords [concat [Text.unpack name, ":"], "more than one", Text.unpack (renderSection use), "part has this name and version", concat [Text.unpack version, ","], "which a licenses page could not tell apart, so rename the extra part among them."]
  OweProblemUseUnneeded name use ->
    unwords [concat [Text.unpack name, ":"], "its use is overridden as", concat [renderUse use, ","], "which is how licensure finds it used, so the override can go."]
  OweProblemOpaqueUnneeded name ->
    unwords [concat [Text.unpack name, ":"], "it is said to be opaque, but it vendors no dependencies that licensure knows no walk can see into, so that can go."]

renderUse :: Use -> String
renderUse = \case
  UseStatic -> "static"
  UseDynamic -> "dynamic"
  UseShipped -> "shipped"
  UseNone -> "none"

renderLicenses :: [License] -> String
renderLicenses = \case
  [] -> "none"
  licenses -> Text.unpack (Text.intercalate ", " (map renderLicense licenses))
