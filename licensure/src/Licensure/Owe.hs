{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The first stage: what is distributed, how, under which licenses, and so
-- what we owe for it, out of the packages the nix build found, the runtime
-- closure, and which store paths of it are loaded into the distributed
-- executables.
-- It fails on every part the policy does not accept and on everything it
-- cannot account for, reporting every problem at once: where it cannot tell
-- how a part is used, what it holds or whose it is, it asks rather than
-- guesses.
module Licensure.Owe
  ( OweInputs (..),
    HaskellSource (..),
    obligationsOf,
    OweProblem (..),
    renderOweProblem,
  )
where

import Control.Applicative ((<|>))
import Data.Containers.ListUtils (nubOrd, nubOrdOn)
import Data.Either (partitionEithers)
import Data.List (sortOn)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Licensure
import Licensure.Manifest
import Licensure.Obligations

-- | What the first stage reads from the disk.
data OweInputs = OweInputs
  { oweInputsClosure :: ![StorePath],
    -- | The store paths of the closure that the dynamic loader loads into the
    -- distributed executables.
    oweInputsLinked :: !(Set StorePath),
    -- | The store paths of the closure that hold a shared library, which a
    -- program can load with dlopen without the dynamic loader showing it.
    oweInputsShared :: !(Set StorePath),
    -- | What the source of each Haskell library says it compiles besides
    -- Haskell, by the store path of the source, for the sources that were
    -- unpacked.
    oweInputsHaskellSources :: !(Map StorePath HaskellSource)
  }
  deriving (Show, Eq)

-- | The foreign files of a Haskell library's source, or why they are not
-- known.
data HaskellSource
  = -- | Every file its libraries compile besides Haskell, or include, by path
    -- inside its source.
    HaskellSourceForeign ![Text]
  | HaskellSourceNoCabalFile
  | HaskellSourceSeveralCabalFiles ![Text]
  | HaskellSourceUnparseable
  deriving (Show, Eq)

obligationsOf :: Manifest -> OweInputs -> Either [OweProblem] Obligations
obligationsOf manifest inputs =
  let policy = manifestPolicy manifest
      inClosure = Set.fromList (oweInputsClosure inputs)
      overrideOf :: Package -> (PartOverride, Origin)
      overrideOf package = overrideFor manifest (packageName package) (packageVersion package) (closureOutputs inClosure package)
      packages = map (\package -> overrideLicenses (fst (overrideOf package)) package) (manifestPackages manifest)
      byOutput = Map.fromList [(outputPath output, package) | package <- packages, output <- packageOutputs package]
      isOursOrDistributed :: Package -> Bool
      isOursOrDistributed package = packageOurs package || packageDistributed package
      theirs = filter (not . isOursOrDistributed) packages
      derived :: Package -> Derived
      derived = derivedUse inClosure (oweInputsLinked inputs) (oweInputsShared inputs) theirs
      decided :: [(Package, Either OweProblem Use)]
      decided = [(package, decideUse (overrideOf package) package (derived package)) | package <- theirs]
      -- Packages of the same name and version, used the same way, are one
      -- part, because one of them may only copy the other's outputs.
      grouped :: [(Use, NonEmpty Package)]
      grouped =
        [ (use, members)
        | ((_, use), members) <-
            Map.toList $
              Map.fromListWith
                -- Map.fromListWith hands the later one first, and the earlier
                -- one comes first in what is listed.
                (flip (<>))
                [((nameAndVersion package, use), package :| []) | (package, Right use) <- decided]
        ]
      haskellSources = oweInputsHaskellSources inputs
      results = [partOf policy haskellSources (overrideOf package) use members | (use, members@(package :| _)) <- grouped]
      oursResults =
        [ oursPart haskellSources (overrideOf package) package
        | package <- packages,
          isOursOrDistributed package,
          packageHaskell package,
          packageLinkedIn package || packageDistributed package
        ]
      (partProblems, foundParts) = partitionResults (results ++ oursResults)
      extraOverride :: ExtraPart -> (PartOverride, Origin)
      extraOverride part = overrideFor manifest (extraPartName part) (extraPartVersion part) []
      extraParts = [applyObligationsOverride (fst (extraOverride part)) (extraPart part) | part <- manifestExtraParts manifest]
      extraProblems = concatMap (extraPartProblems policy) (manifestExtraParts manifest)
      unknownPaths = [OweProblemUnknownPath path | path <- oweInputsClosure inputs, not (Map.member path byOutput)]
      usedNames = Set.fromList [packageName package | (use, package :| _) <- grouped, use /= UseNone]
      parts =
        sortOn
          (\part -> (owedPartUse part, owedPartName part, owedPartVersion part))
          (catMaybes foundParts ++ extraParts)
      problems =
        concat
          [ [OweProblemStaticAsksForSource license | license <- policyAllowedStaticLicenses policy, needsSource [license]],
            [OweProblemDistributedNotOurs (packageName package) | package <- packages, packageDistributed package, not (packageOurs package)],
            [ OweProblemOpaque name
            | name <- manifestOpaque manifest,
              Set.member name usedNames || any (\package -> packageName package == name && isOursOrDistributed package) packages,
              isNothing (partOverrideOpaque (fst (overrideByName manifest name)))
            ],
            [problem | (_, Left problem) <- decided],
            partProblems,
            extraProblems,
            unknownPaths,
            staleOverrideProblems manifest inClosure packages grouped,
            unneededOverrideProblems manifest derived theirs,
            duplicateProblems parts
          ]
   in case nubOrdOn renderOweProblem problems of
        [] -> Right (Obligations parts)
        unique -> Left unique

-- | The names of the outputs of a package that are in the runtime closure.
closureOutputs :: Set StorePath -> Package -> [Text]
closureOutputs inClosure package = [outputName output | output <- packageOutputs package, Set.member (outputPath output) inClosure]

-- | The user's override of a part, or else what licensure knows about it,
-- if it is about that version and those outputs.
-- The user's replaces licensure's whole, so that what they wrote is all
-- there is to read about the part.
overrideFor :: Manifest -> Text -> Text -> [Text] -> (PartOverride, Origin)
overrideFor manifest name version outputs =
  let applicable :: PartOverride -> PartOverride
      applicable override = if appliesTo version outputs override then override else emptyPartOverride
   in case Map.lookup name (manifestParts manifest) of
        Just override -> (applicable override, OriginUser)
        Nothing -> (maybe emptyPartOverride applicable (Map.lookup name (manifestKnown manifest)), OriginKnown)

-- | The override of a name, for what is about a package whatever its version.
overrideByName :: Manifest -> Text -> (PartOverride, Origin)
overrideByName manifest name =
  case Map.lookup name (manifestParts manifest) of
    Just override -> (override, OriginUser)
    Nothing -> (Map.findWithDefault emptyPartOverride name (manifestKnown manifest), OriginKnown)

-- | Whether an override is about this version of a part, with these of its
-- outputs in the runtime closure.
appliesTo :: Text -> [Text] -> PartOverride -> Bool
appliesTo version outputs override =
  maybe True (version `elem`) (partOverrideVersions override)
    && maybe True (\only -> all (`elem` only) outputs) (partOverrideOnlyOutputs override)

partitionResults :: [Either [e] a] -> ([e], [a])
partitionResults results =
  let (problems, values) = partitionEithers results
   in (concat problems, values)

-- | Its licenses as an override says, which are free because someone
-- decided they apply.
overrideLicenses :: PartOverride -> Package -> Package
overrideLicenses override package =
  case partOverrideLicenses override of
    Nothing -> package
    Just licenses -> package {packageLicenses = [PackageLicense license True | license <- licenses]}

-- | What the walk and the dynamic loader say about how a package is used.
data Derived
  = DerivedUse !Use
  | -- | Linked against, and in the runtime closure without being loaded: it
    -- may be compiled in with its store path referred to, or loaded with
    -- dlopen, or both.
    DerivedUndecided
  deriving (Eq)

-- | How the walk and the dynamic loader say a package is used:
--
-- * loaded, if the dynamic loader loads an output of it, or of a package of
--   the same name and version, into a distributed executable, or if it is in
--   the runtime closure and holds a shared library, which a program can load
--   with dlopen;
-- * undecided, if it is linked against and in the runtime closure otherwise;
-- * shipped, if it is in the runtime closure otherwise;
-- * compiled in, if something distributed links against it;
-- * and otherwise not used at all.
--
-- By name and version, because one package may only copy the outputs of
-- another, and so be loaded where the other is.
derivedUse :: Set StorePath -> Set StorePath -> Set StorePath -> [Package] -> Package -> Derived
derivedUse inClosure linked shared packages package =
  let holding :: Set StorePath -> Set (Text, Text)
      holding paths = Set.fromList [nameAndVersion other | other <- packages, any ((`Set.member` paths) . outputPath) (packageOutputs other)]
      loaded = holding linked
      sharing = holding shared
      inRuntimeClosure = any ((`Set.member` inClosure) . outputPath) (packageOutputs package)
      key = nameAndVersion package
   in case (inRuntimeClosure, Set.member key loaded, packageLinkedIn package, Set.member key sharing) of
        (True, True, _, _) -> DerivedUse UseDynamic
        (True, False, True, _) -> DerivedUndecided
        (True, False, False, True) -> DerivedUse UseDynamic
        (True, False, False, False) -> DerivedUse UseShipped
        (False, _, True, _) -> DerivedUse UseStatic
        (False, _, False, _) -> DerivedUse UseNone

-- | How a package is used: as the user's override says, or else as derived,
-- or else, where that leaves it undecided or unused, as licensure knows.
-- A package that what is distributed is built with directly must not end up
-- unused without anyone saying so, because licensure cannot tell what a
-- build tool or a compiler puts into what it builds.
decideUse :: (PartOverride, Origin) -> Package -> Derived -> Either OweProblem Use
decideUse (override, origin) package derived =
  let overridden = useOverrideUse <$> partOverrideUse override
   in case (origin, overridden, derived) of
        (OriginUser, Just use, _) -> Right use
        (_, Nothing, DerivedUse UseNone)
          | packageDirect package -> Left (OweProblemUnused (packageName package))
          | otherwise -> Right UseNone
        (_, Nothing, DerivedUse use) -> Right use
        (_, Nothing, DerivedUndecided) -> Left (OweProblemUndecided (packageName package))
        (OriginKnown, Just use, DerivedUse UseNone) -> Right use
        (OriginKnown, Just use, DerivedUndecided) -> Right use
        (OriginKnown, Just _, DerivedUse use) -> Right use

-- | How a part is told apart from others used the same way, and so how it is
-- listed.
nameAndVersion :: Package -> (Text, Text)
nameAndVersion package = (packageName package, packageVersion package)

-- | The part that packages of one name and version make, used the given way,
-- held to the policy for that.
-- They must agree on their licenses, because only one set of them can be
-- listed.
partOf :: Policy -> Map StorePath HaskellSource -> (PartOverride, Origin) -> Use -> NonEmpty Package -> Either [OweProblem] (Maybe OwedPart)
partOf policy haskellSources (override, origin) use members@(first :| rest) =
  let package = foldl' mergePackages first rest
      name = packageName package
      licenses = map packageLicense (packageLicenses package)
      differ = [OweProblemMembersDiffer name (packageVersion package) | any ((/= packageLicenses first) . packageLicenses) rest]
      vendoredResult = vendoredOf haskellSources (override, origin) package
      section :: Use -> Maybe Section
      section = \case
        UseStatic -> Just SectionStatic
        UseDynamic -> Just SectionDynamic
        UseShipped -> Just SectionShipped
        UseNone -> Nothing
      policyProblems :: Section -> [OweProblem]
      policyProblems = \case
        SectionStatic -> [OweProblemNotAllowedStatic name licenses | not (isAllowedIn (policyAllowedStaticLicenses policy) licenses)]
        SectionDynamic -> concatMap (loadedProblems policy) (NE.toList members)
        SectionShipped -> concatMap shippedProblems (NE.toList members)
        SectionEmbedded -> [OweProblemNotAllowedStatic name licenses | not (isAllowedIn (policyAllowedStaticLicenses policy) licenses)]
      vendoredProblems :: Section -> [VendoredCode] -> [OweProblem]
      vendoredProblems partSection vendored =
        [ OweProblemVendoredNotAllowed name (vendoredCodeName code) (vendoredCodeLicenses code)
        | code <- vendored,
          not (isAllowedIn (allowedFor policy partSection) (vendoredCodeLicenses code))
        ]
   in case section use of
        Nothing -> Right Nothing
        Just partSection -> case vendoredResult of
          Left problems -> Left (differ ++ policyProblems partSection ++ problems)
          Right vendored -> case concat [differ, policyProblems partSection, vendoredProblems partSection vendored] of
            [] ->
              Right
                ( Just
                    ( applyObligationsOverride
                        override
                        OwedPart
                          { owedPartName = name,
                            owedPartVersion = packageVersion package,
                            owedPartUse = partSection,
                            owedPartLicenses = licenses,
                            owedPartSource = packageSource package,
                            owedPartSources = packageSources package,
                            owedPartOwed = owedFor licenses,
                            owedPartVendored = map owedVendored vendored,
                            owedPartOverridden = overriddenBy override
                          }
                    )
                )
            problems -> Left problems

-- | A library of ours that compiles the code of other projects, which is
-- listed for that code alone.
oursPart :: Map StorePath HaskellSource -> (PartOverride, Origin) -> Package -> Either [OweProblem] (Maybe OwedPart)
oursPart haskellSources (override, origin) package =
  case vendoredOf haskellSources (override, origin) package of
    Left problems -> Left problems
    Right [] -> Right Nothing
    Right vendored ->
      Right
        ( Just
            OwedPart
              { owedPartName = packageName package,
                owedPartVersion = packageVersion package,
                owedPartUse = SectionStatic,
                owedPartLicenses = map packageLicense (packageLicenses package),
                owedPartSource = packageSource package,
                owedPartSources = packageSources package,
                owedPartOwed = Owed False False,
                owedPartVendored = map owedVendored vendored,
                owedPartOverridden = overriddenBy override
              }
        )

owedVendored :: VendoredCode -> OwedVendored
owedVendored code =
  OwedVendored
    { owedVendoredName = vendoredCodeName code,
      owedVendoredLicenses = vendoredCodeLicenses code,
      owedVendoredNotice = needsNotice (vendoredCodeLicenses code)
    }

-- | The code of other projects that a part holds: for a Haskell library, as
-- the classification of every foreign file of its source says, and for
-- anything else, as someone who looked through its source declared.
vendoredOf :: Map StorePath HaskellSource -> (PartOverride, Origin) -> Package -> Either [OweProblem] [VendoredCode]
vendoredOf haskellSources (override, origin) package =
  let name = packageName package
   in if packageHaskell package
        then case packageSource package >>= (`Map.lookup` haskellSources) of
          Nothing -> Left [OweProblemNoHaskellSource name]
          Just source -> classifyForeign name (override, origin) source
        else case partOverrideVendored override of
          Nothing -> Left [OweProblemVendoredUndeclared name]
          Just declaration -> Right (vendoredDeclarationCode declaration)

-- | Whose each foreign file of a Haskell library is, as its classification
-- says: every file must be classified once, and every path the user
-- classifies must match a file.
classifyForeign :: Text -> (PartOverride, Origin) -> HaskellSource -> Either [OweProblem] [VendoredCode]
classifyForeign name (override, origin) source =
  let classification = partOverrideCSources override
      byUser = case origin of
        OriginUser -> True
        OriginKnown -> False
   in case (source, classification) of
        (HaskellSourceNoCabalFile, _) -> Left [OweProblemNoCabalFile name]
        (HaskellSourceSeveralCabalFiles files, _) -> Left [OweProblemSeveralCabalFiles name files]
        (HaskellSourceUnparseable, Just _)
          -- What the user says it compiles is all there is to go on.
          | byUser -> Right (maybe [] (map vendoredSourcesCode . cSourcesVendored) classification)
        (HaskellSourceUnparseable, _) -> Left [OweProblemUnparseableCabalFile name]
        (HaskellSourceForeign [], Nothing) -> Right []
        (HaskellSourceForeign [], Just _)
          | byUser -> Left [OweProblemCSourcesWithoutC name]
          | otherwise -> Right []
        (HaskellSourceForeign files, Nothing) -> Left [OweProblemUnclassifiedCSources name files]
        (HaskellSourceForeign files, Just cSources) ->
          let classes :: [(Maybe VendoredCode, [Text])]
              classes = (Nothing, cSourcesOwn cSources) : [(Just (vendoredSourcesCode classified), vendoredSourcesFiles classified) | classified <- cSourcesVendored cSources]
              classesOf :: Text -> [Maybe VendoredCode]
              classesOf file = [code | (code, patterns) <- classes, any (`matchesPath` file) patterns]
              unclassified = [file | file <- files, null (classesOf file)]
              overlapping = [OweProblemCSourcesOverlap name file | file <- files, length (classesOf file) > 1]
              unmatched =
                [ OweProblemCSourcesUnmatched name pattern
                | byUser,
                  (_, patterns) <- classes,
                  pattern <- patterns,
                  not (any (pattern `matchesPath`) files)
                ]
              vendored = [code | (Just code, patterns) <- classes, any (\pattern -> any (pattern `matchesPath`) files) patterns]
           in case concat [[OweProblemUnclassifiedCSources name unclassified | not (null unclassified)], overlapping, unmatched] of
                [] -> Right vendored
                problems -> Left problems

-- | Whether a path in a classification stands for a file: a path ending in a
-- slash for everything under it, and any other for itself.
matchesPath :: Text -> Text -> Bool
matchesPath pattern file =
  if "/" `Text.isSuffixOf` pattern
    then pattern `Text.isPrefixOf` file
    else pattern == file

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

-- | The licenses accepted for the code of other projects that a part holds.
-- What is shipped alongside may be under any license that names itself.
allowedFor :: Policy -> Section -> [License]
allowedFor policy = \case
  SectionStatic -> policyAllowedStaticLicenses policy
  SectionEmbedded -> policyAllowedStaticLicenses policy
  SectionDynamic -> allowedDynamic policy
  SectionShipped -> allowedDynamic policy

-- | What licensure derives a part owes from its licenses.
-- What is compiled in never owes its source, but that needs no case here:
-- the policy accepts no license for it that asks for its source.
owedFor :: [License] -> Owed
owedFor licenses =
  Owed
    { owedNotice = needsNotice licenses,
      owedSource = needsSource licenses
    }

overriddenBy :: PartOverride -> [Overridden]
overriddenBy override =
  concat
    [ [Overridden "licenses" (partOverrideReason override) | isJust (partOverrideLicenses override)],
      [Overridden "cSources" (partOverrideReason override) | isJust (partOverrideCSources override)],
      [Overridden "vendored" (Just (vendoredDeclarationReason declaration)) | Just declaration <- [partOverrideVendored override]],
      [Overridden "use" (Just (useOverrideReason useOverride)) | Just useOverride <- [partOverrideUse override]],
      [Overridden "opaque" (Just reason) | Just reason <- [partOverrideOpaque override]]
    ]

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

applyObligationsOverride :: PartOverride -> OwedPart -> OwedPart
applyObligationsOverride override part =
  case partOverrideObligations override of
    Nothing -> part
    Just obligations ->
      let owed = owedPartOwed part
       in part
            { owedPartOwed =
                Owed
                  { owedNotice = fromMaybe (owedNotice owed) (obligationsOverrideNotice obligations),
                    owedSource = fromMaybe (owedSource owed) (obligationsOverrideSource obligations)
                  },
              owedPartOverridden =
                owedPartOverridden part
                  ++ [ Overridden what (Just (obligationsOverrideReason obligations))
                     | (what, Just _) <-
                         [ ("obligations.notice", obligationsOverrideNotice obligations),
                           ("obligations.source", obligationsOverrideSource obligations)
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
unneededOverrideProblems :: Manifest -> (Package -> Derived) -> [Package] -> [OweProblem]
unneededOverrideProblems manifest derived theirs =
  concat
    [ [ OweProblemUseUnneeded name (useOverrideUse useOverride)
      | (name, override) <- Map.toList (manifestParts manifest),
        let named = [package | package <- theirs, packageName package == name, maybe True (packageVersion package `elem`) (partOverrideVersions override)],
        not (null named),
        Just useOverride <- [partOverrideUse override],
        all (\package -> derived package == DerivedUse (useOverrideUse useOverride) && not (useOverrideUse useOverride == UseNone && packageDirect package)) named
      ],
      [ OweProblemOpaqueUnneeded name
      | (name, override) <- Map.toList (manifestParts manifest),
        isJust (partOverrideOpaque override),
        name `notElem` manifestOpaque manifest
      ]
    ]

-- | The user's overrides that match nothing distributed any more.
staleOverrideProblems :: Manifest -> Set StorePath -> [Package] -> [(Use, NonEmpty Package)] -> [OweProblem]
staleOverrideProblems manifest inClosure packages grouped =
  let applies :: Text -> PartOverride -> Bool
      applies name override =
        any (\package -> packageName package == name && appliesTo (packageVersion package) (closureOutputs inClosure package) override) packages
          || any (\part -> extraPartName part == name && appliesTo (extraPartVersion part) [] override) (manifestExtraParts manifest)
      usedAs :: Text -> [(Use, Package)]
      usedAs name = [(use, package) | (use, package :| _) <- grouped, packageName package == name, use /= UseNone]
      oursHaskell :: Text -> Bool
      oursHaskell name = any (\package -> packageName package == name && packageHaskell package && (packageOurs package || packageDistributed package)) packages
   in concat
        [ [OweProblemStale name | (name, override) <- Map.toList (manifestParts manifest), not (applies name override)],
          [ OweProblemStaleCSources name
          | (name, override) <- Map.toList (manifestParts manifest),
            applies name override,
            isJust (partOverrideCSources override),
            not (oursHaskell name),
            not (any (packageHaskell . snd) (usedAs name))
          ],
          [ OweProblemStaleVendored name
          | (name, override) <- Map.toList (manifestParts manifest),
            applies name override,
            isJust (partOverrideVendored override),
            not (any (not . packageHaskell . snd) (usedAs name))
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
  | OweProblemDistributedNotOurs !Text
  | OweProblemUnused !Text
  | OweProblemUndecided !Text
  | OweProblemMembersDiffer !Text !Text
  | OweProblemNoHaskellSource !Text
  | OweProblemNoCabalFile !Text
  | OweProblemSeveralCabalFiles !Text ![Text]
  | OweProblemCSourcesOverlap !Text !Text
  | OweProblemCSourcesUnmatched !Text !Text
  | OweProblemVendoredUndeclared !Text
  | OweProblemStaleVendored !Text
  deriving (Show, Eq)

renderOweProblem :: OweProblem -> String
renderOweProblem = \case
  OweProblemStaticAsksForSource license ->
    unwords [concat [Text.unpack (renderLicense license), ":"], "it is in allowedStaticLicenses, but asks for the source of what it covers to come along, which it never does for what is compiled in."]
  OweProblemOpaque name ->
    unwords [concat [Text.unpack name, ":"], "its dependencies are vendored in one derivation without their licenses, which licensure cannot see into, so say in its opaque how they are accounted for, such as by extraParts."]
  OweProblemNotAllowed name licenses ->
    unwords [concat [Text.unpack name, ":"], "it is loaded into what is distributed as it runs, or holds a shared library that can be, under licenses in neither allowedStaticLicenses nor allowedDynamicLicenses:", renderLicenses licenses]
  OweProblemNotAllowedStatic name licenses ->
    unwords [concat [Text.unpack name, ":"], "it is compiled into what is distributed, under licenses not in allowedStaticLicenses:", renderLicenses licenses]
  OweProblemUnfree name licenses ->
    unwords [concat [Text.unpack name, ":"], "it is in the runtime closure of what is distributed, under licenses that are not free, or none:", renderLicenses licenses]
  OweProblemUnknownPath path ->
    unwords [Text.unpack (unStorePath path), "is in the runtime closure of what is distributed, but is no output of any package found, so add its package to extraRoots."]
  OweProblemUnparseableCabalFile name ->
    unwords [concat [Text.unpack name, ":"], "its cabal file could not be parsed, so what it compiles is unknown."]
  OweProblemUnclassifiedCSources name files ->
    unwords [concat [Text.unpack name, ":"], "it compiles or includes foreign files, so say in its cSources which are its own and which are another project's:", unwords (map Text.unpack files)]
  OweProblemCSourcesWithoutC name ->
    unwords [concat [Text.unpack name, ":"], "its cSources are classified, but it compiles no foreign sources, so they can go."]
  OweProblemVendoredNotAllowed name part licenses ->
    unwords [concat [Text.unpack name, ":"], "it holds", Text.unpack part, "under licenses not accepted for how it is used:", renderLicenses licenses]
  OweProblemStale name ->
    unwords [concat [Text.unpack name, ":"], "it is overridden, but is not part of what is distributed any more, or not of the versions and outputs the override is about, so the override can go."]
  OweProblemStaleCSources name ->
    unwords [concat [Text.unpack name, ":"], "its cSources are classified, but it is no Haskell library that is used any more, so they can go."]
  OweProblemDuplicateName use name version ->
    unwords [concat [Text.unpack name, ":"], "more than one", Text.unpack (renderSection use), "part has this name and version", concat [Text.unpack version, ","], "which a licenses page could not tell apart, so rename the extra part among them."]
  OweProblemUseUnneeded name use ->
    unwords [concat [Text.unpack name, ":"], "its use is overridden as", concat [renderUse use, ","], "which is how licensure finds it used, so the override can go."]
  OweProblemOpaqueUnneeded name ->
    unwords [concat [Text.unpack name, ":"], "it is said to be opaque, but it vendors no dependencies that licensure knows no walk can see into, so that can go."]
  OweProblemDistributedNotOurs name ->
    unwords [concat [Text.unpack name, ":"], "it is distributed, but isOurs does not say we hold its copyright, so licensure would list nothing for it; say so in isOurs if we do, and otherwise distribute what depends on it instead."]
  OweProblemUnused name ->
    unwords [concat [Text.unpack name, ":"], "what is distributed is built with it, but licensure finds none of it in what is distributed, and cannot tell what it puts there, so say in its use how it is used: none for a tool that puts nothing of its own there, static for a compiler whose runtime it compiles in, saying why."]
  OweProblemUndecided name ->
    unwords [concat [Text.unpack name, ":"], "what is distributed links against it, and it is in the runtime closure without being loaded, so it may be compiled in, or loaded with dlopen, or both; say in its use which, saying why."]
  OweProblemMembersDiffer name version ->
    unwords [concat [Text.unpack name, ":"], "more than one package of version", Text.unpack version, "is found, under different licenses, so say in its licenses which apply."]
  OweProblemNoHaskellSource name ->
    unwords [concat [Text.unpack name, ":"], "it is a Haskell library whose source could not be read, so what it compiles besides Haskell is unknown."]
  OweProblemNoCabalFile name ->
    unwords [concat [Text.unpack name, ":"], "it is a Haskell library, but the root of its source holds no cabal file, so what it compiles besides Haskell is unknown."]
  OweProblemSeveralCabalFiles name files ->
    unwords [concat [Text.unpack name, ":"], "it is a Haskell library, but the root of its source holds several cabal files, so what it compiles besides Haskell is unknown:", unwords (map Text.unpack files)]
  OweProblemCSourcesOverlap name file ->
    unwords [concat [Text.unpack name, ":"], "its cSources classify", Text.unpack file, "more than once, so whose it is is unclear."]
  OweProblemCSourcesUnmatched name pattern ->
    unwords [concat [Text.unpack name, ":"], "its cSources classify", Text.unpack pattern, "but it compiles or includes no such file, so that can go."]
  OweProblemVendoredUndeclared name ->
    unwords [concat [Text.unpack name, ":"], "licensure cannot see what code of other projects it holds, so say in its vendored what someone found looking through its source, saying how."]
  OweProblemStaleVendored name ->
    unwords [concat [Text.unpack name, ":"], "its vendored code is declared, but it is no part used any more, or a Haskell library, whose cSources say that, so it can go."]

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
