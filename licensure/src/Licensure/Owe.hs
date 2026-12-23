{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The first stage: work out what each act distributes, how, under which
-- licenses, and so what we owe for it.
-- Its inputs are the packages the nix build found, the runtime closure of
-- what each act gives, which store paths of that closure are loaded into
-- what is ours, and which hold shared libraries or static archives.
-- Each act is checked as though it were all that is distributed.
-- It fails on every part the policy does not accept and on everything it
-- cannot account for, reporting every problem at once: where it cannot tell
-- how a part is used, what it holds or whose it is, it asks rather than
-- guesses.
module Licensure.Owe
  ( OweInputs (..),
    ForeignSource (..),
    ActView (..),
    actView,
    obligationsOf,
    mergeParts,
    namesExtraPart,
    unseenWhereOnlyRun,
    counted,
    Conveyance (..),
    OutputsHold (..),
    ObjectCode (..),
    Scripts (..),
    CompiledInto (..),
    sectionAndFormOf,
    Scope (..),
    problemScope,
    entryField,
    overriding,
    saysInstead,
    bestChoice,
    owesOwnSource,
    resolveGraph,
    OweProblem (..),
    PartClaim (..),
    SharedLibraries (..),
    renderOweProblem,
  )
where

import Control.Applicative ((<|>))
import Data.Containers.ListUtils (nubOrd, nubOrdOn)
import Data.Either (partitionEithers)
import Data.List (sortOn)
import qualified Data.List as List
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, isJust, isNothing, mapMaybe)
import Data.Ord (Down (..))
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Licensure
import Licensure.License (Activation (..), Attested (..), Form (..), Modified (..), Obligation (..), OfProgram (..), Shown (..), Sourced (..), Terms (..), WholeGrant (..), WholeLicenses (..), activityOf, evaluate, permitsEveryAct, renderAct)
import qualified Licensure.License as License
import Licensure.License.Obligation (PartOfSource (..), Reach (..), SourceMeets (..), WholeSource (..), asksWholeSource, metBySource, obligationReach, partOfSource, renderOwedObligation)
import Licensure.Licenses
import Licensure.Manifest
import Licensure.Obligation
import Licensure.Obligations
import Licensure.Policy
import Licensure.SourcePath (ChangedPath (..), SourcePath (..), renderChangedPath)

-- | What the first stage reads from the disk.
data OweInputs = OweInputs
  { oweInputsClosure :: ![StorePath],
    -- | The store paths of the closure that the dynamic loader loads into the
    -- store paths of the runtime closure that are ours.
    oweInputsLinked :: !(Set StorePath),
    -- | The store paths of the closure that hold a shared library, which a
    -- program can load with dlopen without the dynamic loader showing it.
    oweInputsShared :: !(Set StorePath),
    -- | The outputs of the packages found that hold a static archive, without
    -- which a library cannot be compiled in.
    oweInputsStatic :: !(Set StorePath),
    -- | The store paths of the runtime closure that hold object code: ELF
    -- files, or bytecode such as Java's or Python's.
    oweInputsObject :: !(Set StorePath),
    -- | The store paths of the runtime closure that hold scripts: executable
    -- files that name their interpreter, which are shipped as their source.
    oweInputsScripts :: !(Set StorePath),
    -- | The foreign files of each Haskell package, boot library and crate, by
    -- the directory its build builds, its source or a directory inside it,
    -- for the sources that could be read.
    oweInputsForeignSources :: !(Map StorePath ForeignSource),
    -- | The names of the files at the root of each readable source, by its
    -- store path; a file's name can say which license it is the text of.
    oweInputsRootFiles :: !(Map StorePath [Text]),
    -- | The records of how stdenv changes the source of a package before
    -- building it that list a file it changes, with the files each lists.
    -- [ref:Changes]
    oweInputsChanged :: !(Map StorePath [ChangedPath]),
    -- | The Rust packages with a vendored crate that licensure found no
    -- source of, by key, whose crates it leaves out.
    -- Such a crate is compiled from a copy that licensure cannot compare with
    -- its source, such as one unpacked from a tarball, so how the build
    -- changed it is unknown.
    oweInputsCratesUncompared :: !(Set PackageKey)
  }
  deriving (Show, Eq)

-- | The foreign files of the source of a Haskell package, boot library or
-- crate, or why they are not known.
data ForeignSource
  = -- | Every file it compiles besides Haskell or Rust, or includes, by path
    -- inside its source: what a Haskell package's cabal file names, and for a
    -- crate with a build script, which can compile anything, every file of a
    -- kind that is compiled or included.
    ForeignSourceFiles ![SourcePath]
  | ForeignSourceNoCabalFile
  | ForeignSourceSeveralCabalFiles ![Text]
  | ForeignSourceUnparseableCabalFile
  deriving (Show, Eq)

-- | One act, as the first stage checks it: the manifest and the inputs read
-- from disk, narrowed to what the act gives and the audiences it gives to.
data ActView = ActView
  { actViewName :: !ActName,
    -- | What of its runtime closure it hands on itself.
    actViewHandsOn :: !HandsOn,
    actViewManifest :: !Manifest,
    -- | What the act's own entries say of parts, by their names.
    actViewParts :: !(Map PartName PartOverride),
    actViewInputs :: !OweInputs
  }
  deriving (Show, Eq)

-- | The manifest and the inputs of every act, as one act sees them, so that
-- it is checked as though it were all that is distributed:
--
-- * packages: those found from what it gives or runs, and where it runs
--   them, every package with an output in its runtime closure, plus the
--   crates and boot libraries those link against, with what links against
--   what resolved in its runtime closure, and only what it gives or runs,
--   and where it runs them, what of ours its runtime closure holds, taken to
--   be distributed;
-- * runtime closure: all of it except the sources of parts and their change
--   records;
-- * audiences: only those it gives to, as what it hands on reaches them;
-- * ours: also what NixOS made of its modules;
-- * loaded paths: those loaded into store paths of its runtime closure that
--   were ours before what NixOS made was added, but not those loaded only
--   into a program of others that it gives, which its authors made load
--   them.
actView :: Manifest -> OweInputs -> Map StorePath (Set StorePath) -> ActName -> Act -> [StorePath] -> [StorePath] -> ActView
actView manifest inputs loads name act closure generated =
  let inClosure = Set.fromList closure
      -- What an act runs, it runs as a whole machine, so what of ours that
      -- machine holds, such as a file of ours that a program reads, is run as
      -- what is ours too, though it is no root of the act.
      given = Set.fromList (actRoots act ++ ranOurs)
      ranOurs = case actDelivery act of
        DeliveryCopies -> []
        DeliveryService -> [packageKey package | package <- manifestPackages manifest, packageOurs package == OwnershipOurs, any ((`Set.member` inClosure) . outputPath) (packageOutputs package)]
      byKey = Map.fromList [(packageKey package, package) | package <- manifestPackages manifest]
      -- licensure makes crates and boot libraries itself from what Cargo and
      -- GHC say, so no walk finds them; they are kept by following what kept
      -- packages link against.
      madeHere :: Package -> Bool
      madeHere package = case packageKind package of
        PackageKindCrate -> True
        PackageKindBuildCrate -> True
        PackageKindBoot -> True
        PackageKindHaskell -> False
        PackageKindNix -> False
      kept :: Set PackageKey
      kept =
        let go :: Set PackageKey -> [PackageKey] -> Set PackageKey
            go seen = \case
              [] -> seen
              key : rest
                | Set.member key seen -> go seen rest
                | otherwise -> go (Set.insert key seen) ([link | Just package <- [Map.lookup key byKey], link <- packageLinksAgainst package, any madeHere (Map.lookup link byKey)] ++ rest)
         in go Set.empty (actFound act ++ adopted)
      -- What an act runs is all a machine holds, so a package found by any
      -- walk whose outputs are in its runtime closure is part of it.
      adopted = case actDelivery act of
        DeliveryCopies -> []
        DeliveryService -> [packageKey package | package <- manifestPackages manifest, any ((`Set.member` inClosure) . outputPath) (packageOutputs package)]
      -- The sources of parts and the records of the changes made to them are
      -- what is said of parts, rather than parts, wherever a runtime closure
      -- holds them.
      referred =
        Set.difference
          (Set.fromList (filter (holdsAnyOf (Set.fromList (concat [map storeSourcePath (packageSources package) ++ packageChanges package | package <- manifestPackages manifest]))) closure))
          (Set.fromList [outputPath output | package <- manifestPackages manifest, output <- packageOutputs package])
      -- A record of edits made after a build names the output each file it
      -- lists is in, and an output outside the runtime closure is not handed
      -- on, so a record that lists only files of such outputs is about
      -- nothing the act hands on, as of a debug output nobody receives.
      -- [ref:Changes]
      aboutNothingHandedOn :: Set StorePath
      aboutNothingHandedOn =
        Map.keysSet . Map.filter id $
          Map.fromListWith
            (&&)
            [ (record, all (onlyIn (Set.fromList [outputName output | output <- packageOutputs package, Set.notMember (outputPath output) inClosure])) files)
            | package <- manifestPackages manifest,
              record <- packageChanges package,
              Just files <- [Map.lookup record (oweInputsChanged inputs)]
            ]
      onlyIn :: Set Text -> ChangedPath -> Bool
      onlyIn outputs = \case
        ChangedPathInstalled output _ -> Set.member output outputs
        ChangedPathInSource _ -> False
      packages =
        [ package {packageDistributed = if Set.member (packageKey package) given then DistributionGiven else DistributionNotGiven}
        | package <- manifestPackages manifest,
          Set.member (packageKey package) kept
        ]
      traced =
        Set.fromList
          ( manifestOurPaths manifest
              ++ [outputPath output | package <- packages, packageOurs package == OwnershipOurs, output <- packageOutputs package]
          )
   in ActView
        { actViewName = name,
          actViewHandsOn = actHandsOn act,
          actViewParts = actParts act,
          actViewManifest =
            manifest
              { manifestAudiences = Map.map (\audience -> audience {audienceDelivery = actDelivery act}) (Map.restrictKeys (manifestAudiences manifest) (Set.fromList (NE.toList (actTo act)))),
                -- What NixOS made of its modules is taken to be ours, as what
                -- is written to say what runs, but for the sources of parts,
                -- which are what is said of them.
                manifestOurPaths = manifestOurPaths manifest ++ filter (\path -> Set.member path inClosure && Set.notMember path referred) generated,
                manifestPackages = resolveGraph inClosure packages
              },
          actViewInputs =
            inputs
              { oweInputsClosure = filter (`Set.notMember` referred) closure,
                oweInputsChanged = Map.withoutKeys (oweInputsChanged inputs) aboutNothingHandedOn,
                oweInputsLinked = Set.unions [loaded | (root, loaded) <- Map.toList loads, Set.member root inClosure, Set.member root traced]
              }
        }

-- | Whether a store path is one of the given paths, or holds one of them as
-- a file inside it, as a source given as a file of the output of another
-- derivation is.
holdsAnyOf :: Set StorePath -> StorePath -> Bool
holdsAnyOf paths path =
  let inside = Text.snoc (unStorePath path) '/'
   in Set.member path paths
        || maybe False (Text.isPrefixOf inside . unStorePath) (Set.lookupGE (StorePath inside) paths)

-- | What every act owes, with each part that more than one act hands on
-- listed once, owing what it owes to the audiences of each of them.
-- When there are several acts, a problem is reported under the name of the
-- act that found it.
-- The exception is a problem saying something the user wrote changes
-- nothing: that is reported once, without an act, and only if it changes
-- nothing for every act.
-- What an act's own entry of a part says changes nothing only for that act,
-- so that is always reported under the name of the act, and what the entry
-- in parts says of the part changes nothing for an act where, for every
-- version and outputs of the part it holds, the entry in parts does not say
-- that or the act's own entry says that instead.
obligationsOf :: [ActView] -> Either [OweProblem] Obligations
obligationsOf views =
  let owed :: [(ActName, ActOwed)]
      owed = [(actViewName view, owedInAct (actViewHandsOn view) (actViewManifest view) (actViewParts view) (actViewInputs view)) | view <- views]
      saidInstead :: ActOwed -> OweProblem -> Bool
      saidInstead act problem =
        any
          (\(name, says) -> not (any (\(found, said) -> found == name && says (saidInParts said) && not (says (saidOwn said))) (actOwedSaid act)))
          (entryField problem)
      holdsOfWhole :: OweProblem -> Bool
      holdsOfWhole problem = case problemScope problem of
        ScopeAct -> True
        ScopeEveryAct -> all ((problem `elem`) . actOwedProblems . snd) owed
        ScopePart name -> all (\(_, other) -> problem `elem` actOwedProblems other || not (Set.member name (actOwedUsed other)) || saidInstead other problem) owed
        ScopeOverride name -> all (\(_, other) -> problem `elem` actOwedProblems other || OweProblemStale name `elem` actOwedProblems other || saidInstead other problem) owed
      named :: ActName -> OweProblem -> OweProblem
      named name problem =
        let inAct :: OweProblem
            inAct = case owed of
              _ : _ : _ -> OweProblemInAct name problem
              _ -> problem
         in case problemScope problem of
              ScopeAct -> inAct
              ScopeEveryAct -> problem
              ScopePart _ -> problem
              ScopeOverride _ -> problem
      reported = [named name problem | (name, act) <- owed, problem <- actOwedProblems act, holdsOfWhole problem]
      ownReported = [OweProblemInActParts name problem | (name, act) <- owed, problem <- actOwedOwnProblems act]
      (differ, parts) = mergeParts [(name, part) | (name, act) <- owed, part <- actOwedParts act]
   in case nubOrdOn renderOweProblem (reported ++ ownReported ++ differ) of
        [] -> Right (Obligations parts)
        unique -> Left unique

-- | Of what a problem that one act finds holds.
data Scope
  = -- | Of that act alone.
    ScopeAct
  | -- | That something the user said changes nothing, which holds of every
    -- act only where each finds it.
    ScopeEveryAct
  | -- | That something the user said of a part, by its name, changes nothing,
    -- which holds of every act only where each that uses the part finds it.
    ScopePart !PartName
  | -- | That something the user's entry of a part, by its name, says changes
    -- nothing, which holds of every act only where each finds it, or finds the
    -- entry about nothing it has.
    ScopeOverride !PartName
  deriving (Show)

-- [check:ref GoldenProblemScopes]
{-# ANN problemScope ("DisableMutations" :: String) #-}
problemScope :: OweProblem -> Scope
problemScope = \case
  OweProblemOpaque _ -> ScopeAct
  OweProblemUnmet {} -> ScopeAct
  OweProblemForbidden {} -> ScopeAct
  OweProblemUnlicensed _ -> ScopeAct
  OweProblemUnknownPath _ -> ScopeAct
  OweProblemToolOnlyInClosure _ _ -> ScopeAct
  OweProblemUnparseableCabalFile _ -> ScopeAct
  OweProblemUnclassifiedCSources _ _ -> ScopeAct
  OweProblemCSourcesWithoutC name -> ScopePart name
  OweProblemStale _ -> ScopeEveryAct
  OweProblemStaleCSources name -> ScopeOverride name
  OweProblemDuplicateName {} -> ScopeAct
  OweProblemUseUnneeded name _ -> ScopeOverride name
  OweProblemOpaqueUnneeded _ -> ScopeEveryAct
  OweProblemUnused _ -> ScopeAct
  OweProblemUseNoneInClosure _ -> ScopeAct
  OweProblemUndecided _ _ -> ScopeAct
  OweProblemBuildScriptUndecided _ -> ScopeAct
  OweProblemMembersDiffer _ _ -> ScopeAct
  OweProblemNoForeignSource _ -> ScopeAct
  OweProblemNoCabalFile _ -> ScopeAct
  OweProblemSeveralCabalFiles _ _ -> ScopeAct
  OweProblemCSourcesOverlap _ _ -> ScopeAct
  OweProblemCSourcesUnmatched name _ -> ScopePart name
  OweProblemVendoredUndeclared _ -> ScopeAct
  OweProblemVendoredUnlicensed _ _ -> ScopeAct
  OweProblemLicenseTermsUnneeded _ -> ScopeEveryAct
  OweProblemCombinationRefused {} -> ScopeAct
  OweProblemSettingUnneeded _ -> ScopeEveryAct
  OweProblemClaimUnneeded name _ -> ScopeOverride name
  OweProblemStaleVendored name -> ScopeOverride name
  OweProblemNoChoiceAccepted {} -> ScopeAct
  OweProblemNotAChoice {} -> ScopeAct
  OweProblemChoiceUnneeded name -> ScopePart name
  OweProblemOurPathUnneeded _ -> ScopeEveryAct
  OweProblemCopyrightHeldUnneeded _ -> ScopeEveryAct
  OweProblemCrateSourceUnresolved _ -> ScopeAct
  OweProblemCratesUncompared _ -> ScopeAct
  OweProblemFormUnneeded name _ -> ScopePart name
  OweProblemNotForExtraPart name _ -> ScopeOverride name
  OweProblemOverriddenInActs name -> ScopeOverride name
  OweProblemActsDiffer {} -> ScopeAct
  OweProblemInAct _ _ -> ScopeAct
  OweProblemInActParts _ _ -> ScopeAct

-- [check:ref GoldenEntryFields]
{-# ANN entryField ("DisableMutations" :: String) #-}

-- | Of a problem with something an entry of a part says, such as that it
-- changes nothing for an act, the name of the part, and whether an entry says
-- that thing.
entryField :: OweProblem -> Maybe (PartName, PartOverride -> Bool)
entryField = \case
  OweProblemCSourcesWithoutC name -> Just (name, isJust . partOverrideCSources)
  OweProblemCSourcesUnmatched name _ -> Just (name, isJust . partOverrideCSources)
  OweProblemStaleCSources name -> Just (name, isJust . partOverrideCSources)
  OweProblemStaleVendored name -> Just (name, isJust . partOverrideVendored)
  OweProblemUseUnneeded name _ -> Just (name, isJust . partOverrideUse)
  OweProblemChoiceUnneeded name -> Just (name, isJust . partOverrideChoice)
  OweProblemFormUnneeded name _ -> Just (name, isJust . partOverrideForm)
  OweProblemOpaqueUnneeded name -> Just (name, isJust . partOverrideOpaque)
  OweProblemStale _ -> Nothing
  OweProblemNotForExtraPart _ _ -> Nothing
  OweProblemOverriddenInActs _ -> Nothing
  OweProblemOpaque _ -> Nothing
  OweProblemUnmet {} -> Nothing
  OweProblemForbidden {} -> Nothing
  OweProblemUnlicensed _ -> Nothing
  OweProblemUnknownPath _ -> Nothing
  OweProblemToolOnlyInClosure _ _ -> Nothing
  OweProblemUnparseableCabalFile _ -> Nothing
  OweProblemUnclassifiedCSources _ _ -> Nothing
  OweProblemDuplicateName {} -> Nothing
  OweProblemUnused _ -> Nothing
  OweProblemUseNoneInClosure _ -> Nothing
  OweProblemUndecided _ _ -> Nothing
  OweProblemBuildScriptUndecided _ -> Nothing
  OweProblemMembersDiffer _ _ -> Nothing
  OweProblemNoForeignSource _ -> Nothing
  OweProblemNoCabalFile _ -> Nothing
  OweProblemSeveralCabalFiles _ _ -> Nothing
  OweProblemCSourcesOverlap _ _ -> Nothing
  OweProblemVendoredUndeclared _ -> Nothing
  OweProblemVendoredUnlicensed _ _ -> Nothing
  OweProblemLicenseTermsUnneeded _ -> Nothing
  OweProblemCombinationRefused {} -> Nothing
  OweProblemSettingUnneeded _ -> Nothing
  OweProblemClaimUnneeded name claim -> Just (name, isJust . partClaimStatedBy claim)
  OweProblemNoChoiceAccepted {} -> Nothing
  OweProblemNotAChoice name _ _ -> Just (name, isJust . partOverrideChoice)
  OweProblemOurPathUnneeded _ -> Nothing
  OweProblemCopyrightHeldUnneeded _ -> Nothing
  OweProblemCrateSourceUnresolved _ -> Nothing
  OweProblemCratesUncompared _ -> Nothing
  OweProblemActsDiffer {} -> Nothing
  OweProblemInAct _ _ -> Nothing
  OweProblemInActParts _ _ -> Nothing

-- | The parts of every act, each listed once where acts find it alike, owing
-- what it owes to the audiences of each of them, with the names of those
-- acts, which an act does not know its parts by, and those that acts find
-- differently, which one entry of a licenses page could not show.
mergeParts :: [(ActName, OwedPart)] -> ([OweProblem], [OwedPart])
mergeParts named =
  let groups :: Map (Section, PartName, PartKind, Version) (NonEmpty (ActName, OwedPart))
      groups = Map.fromListWith (<>) [((owedPartUse part, owedPartName part, owedPartKind part, owedPartVersion part), (act, part) :| []) | (act, part) <- named]
      mergeGroup :: ((Section, PartName, PartKind, Version), NonEmpty (ActName, OwedPart)) -> Either OweProblem OwedPart
      mergeGroup ((use, name, _, version), group) =
        let differing = [aspect | (aspect, differ) <- partAspects, or [differ part other | (_, part) <- NE.toList group, (_, other) <- NE.toList group]]
         in case differing of
              [] ->
                let first :| rest = NE.map snd group
                 in Right (foldl' mergeOwed first rest) {owedPartActs = nubOrd (List.sort (map fst (NE.toList group)))}
              aspect : more -> Left (OweProblemActsDiffer use name version (aspect :| more))
   in partitionEithers (map mergeGroup (Map.toList groups))

-- | What one entry of a licenses page shows of a part, besides what it owes,
-- each with whether two listings of a part differ in it.
partAspects :: [(Text, OwedPart -> OwedPart -> Bool)]
partAspects =
  let differIn :: (Eq a) => (OwedPart -> a) -> OwedPart -> OwedPart -> Bool
      differIn of_ part other = of_ part /= of_ other
   in [ ("its licenses", \part other -> differIn owedPartLicenses part other || differIn owedPartChosenFrom part other || differIn owedPartLaterVersions part other),
        ("the code of others it holds", differIn (map (\vendored -> vendored {owedVendoredOwedTo = Map.empty}) . owedPartVendored)),
        ("what overrides it", differIn owedPartOverridden)
      ]

-- | A part, owing what either of two listings of it owes, with the sources
-- and the records of the changes of both, as packages of one name and
-- version in one act are, in every form either is in.
-- An audience both are given to is owed what either owes it, because one act
-- may give it copies where another serves it, and each owes it something
-- different for that.
-- Two acts can find a part in different forms, such as where one ships the
-- scripts of a library that the other only loads, or where they hold builds
-- of it from different revisions of nixpkgs; a licenses page shows no form,
-- so one entry still lists it.
mergeOwed :: OwedPart -> OwedPart -> OwedPart
mergeOwed part other =
  let owedBoth :: Map AudienceName [Obligation] -> Map AudienceName [Obligation] -> Map AudienceName [Obligation]
      owedBoth = Map.unionWith (\owed more -> Set.toList (Set.fromList (owed ++ more)))
   in part
        { owedPartForm = eitherForm (owedPartForm part) (owedPartForm other),
          owedPartOwedTo = owedBoth (owedPartOwedTo part) (owedPartOwedTo other),
          owedPartSources = Set.toList (Set.fromList (owedPartSources part ++ owedPartSources other)),
          owedPartChanges = Set.toList (Set.fromList (owedPartChanges part ++ owedPartChanges other)),
          owedPartVendored = zipWith (\vendored more -> vendored {owedVendoredOwedTo = owedBoth (owedVendoredOwedTo vendored) (owedVendoredOwedTo more)}) (owedPartVendored part) (owedPartVendored other)
        }

-- | The form of what is in either of two forms.
eitherForm :: Form -> Form -> Form
eitherForm form other = if form == other then form else FormBoth

-- | What one act owes: its problems, its parts, and the names of the parts
-- it uses, listed or refused, but for its extra parts, which every act uses
-- alike.
-- Its problems with what its own entries say are kept apart, with what is
-- said of each package and extra part it holds, by its name.
data ActOwed = ActOwed
  { actOwedProblems :: ![OweProblem],
    actOwedOwnProblems :: ![OweProblem],
    actOwedSaid :: ![(PartName, Said)],
    actOwedParts :: ![OwedPart],
    actOwedUsed :: !(Set PartName)
  }

owedInAct :: HandsOn -> Manifest -> Map PartName PartOverride -> OweInputs -> ActOwed
owedInAct handsOn manifest own inputs =
  let -- The terms of licenses without built-in support: as the policy declares
      -- them, or else as licensure's known terms say.
      policy = (manifestPolicy manifest) {policyLicenseTerms = Map.union (policyLicenseTerms (manifestPolicy manifest)) (manifestKnownLicenseTerms manifest)}
      audiences = manifestAudiences manifest
      inClosure = Set.fromList (oweInputsClosure inputs)
      partOutputs :: Package -> [Text]
      partOutputs = partClosureOutputs inClosure derived (manifestPackages manifest)
      overrideOf :: Package -> Said
      overrideOf package = overrideFor manifest own (packageName package) (packageVersion package) (partOutputs package)
      -- What an act only runs owes nothing but under a network clause.
      -- What it is built with, and puts nothing of its own into, is taken to
      -- be under no network clause, so nobody needs to say how such a package
      -- is used.
      packages = map (\package -> (overrideLicenses (saidInEffect (overrideOf package)) package) {packageDirect = if onlyRun (manifestAudiences manifest) then DirectnessIndirect else packageDirect package}) (manifestPackages manifest)
      byOutput = Map.fromList [(outputPath output, package) | package <- packages, output <- packageOutputs package]
      held :: Package -> Bool
      held package = Map.member (packageName package) (manifestCopyrightHeld manifest)
      theirs = filter (not . held) packages
      -- What we hold the copyright of is ours to offer as we choose, but what
      -- of it is not part of what is distributed offers nothing to anyone.
      inWhatIsDistributed :: Package -> Bool
      inWhatIsDistributed package = packageLinkedIn package == LinkageLinkedIn || packageDistributed package == DistributionGiven || not (null (closureOutputs inClosure package))
      ourWork = ourWorkOf policy [package | package <- packages, (packageDistributed package == DistributionGiven && packageOurs package == OwnershipOurs) || (held package && inWhatIsDistributed package)]
      -- What tells what compiled what the act holds as object code: its
      -- packages, its extra parts and our own files, each with what its entry
      -- states.
      compiled :: [Compiled]
      compiled =
        [ Compiled (packageName package) (packageUnseen package) (partOverrideCompiled (saidInEffect (overrideOf package)))
        | package <- packages,
          conveyanceOf package == ConveyanceHandedOn,
          any ((`Set.member` oweInputsObject inputs) . outputPath) (packageOutputs package)
        ]
          ++ [ Compiled (extraPartName part) [UnseenExtraPart (extraPartName part)] (partOverrideCompiled (saidInEffect (extraOverride part)))
             | part <- manifestExtraParts manifest,
               extraPartUse part `elem` [SectionStatic, SectionDynamic]
             ]
          ++ [Compiled (PartName (unStorePath path)) [UnseenOurPath path] Nothing | path <- manifestOurPaths manifest, Set.member path (oweInputsObject inputs)]
      compilation = compilationOf compiled
      -- Who changed each part, by its name and version, as an entry may be
      -- about some versions alone.
      changesByPart :: Map (PartName, Version) PartChanges
      changesByPart =
        Map.union
          (Map.fromListWith eitherChanges [((packageName package, packageVersion package), changesOf (packageDefinedBy package) (partOverrideChanges (saidInEffect (overrideOf package)))) | package <- packages])
          (Map.fromList [((extraPartName part, extraPartVersion part), extraPartChanges (saidInEffect (extraOverride part))) | part <- manifestExtraParts manifest])
      madeOf :: OwedPart -> Maybe Made
      madeOf part = do
        changes <- Map.lookup (owedPartName part, owedPartVersion part) changesByPart
        pure
          Made
            { madeCompilation = compilation,
              madePart = owedPartName part,
              madeChanges = changes
            }
      -- How the walk and the dynamic loader find a package used, before any
      -- entry says otherwise, which also tells which packages make one part
      -- for what an entry about some outputs applies to.
      -- It reads the packages as found, since what an entry says of their
      -- licenses depends on it.
      -- That takes in those whose copyright we hold, which share a name with
      -- no package of others, so they change how none of those is found used.
      derived :: Package -> Derived
      derived = derivedUse inClosure (oweInputsLinked inputs) (oweInputsShared inputs) (oweInputsStatic inputs) (manifestPackages manifest)
      decided :: [(Package, Either OweProblem Use)]
      decided = [(package, decideUse (overrideOf package) package (derived package) >>= usedWhereHeld inClosure package) | package <- theirs]
      -- What an act that hands on only what it gives hands on itself: what it
      -- gives, and what is ours.
      handedOnItself :: Package -> Bool
      handedOnItself package = packageDistributed package == DistributionGiven || packageOurs package == OwnershipOurs
      handedOnItselfKeys :: Set PackageKey
      handedOnItselfKeys = Set.fromList [packageKey package | package <- packages, handedOnItself package]
      -- Where an act hands on only what it gives, its audiences fetch from
      -- elsewhere every other package, unless it is compiled into a program
      -- of others the act gives, or, as a part used statically, into what is
      -- ours.
      conveyanceOf :: Package -> Conveyance
      conveyanceOf package
        | handsOn == HandsOnClosure || handedOnItself package || any (`Set.member` handedOnItselfKeys) (packageCompiledInto package) = ConveyanceHandedOn
        | otherwise = ConveyanceFetched
      -- What its audiences fetch from elsewhere and nothing of ours combines
      -- with is no part of what an act hands on.
      fetchedOnly :: (Package, Either OweProblem Use) -> Bool
      fetchedOnly (package, decision) = decision == Right UseShipped && conveyanceOf package == ConveyanceFetched
      -- Packages of the same name, kind and version, used the same way, are
      -- one part, because one of them may only copy the other's outputs.
      grouped :: [(Use, NonEmpty Package)]
      grouped =
        [ (use, members)
        | ((_, use), members) <-
            Map.toList $
              Map.fromListWith
                -- Map.fromListWith passes the later value first, so flipping
                -- keeps packages in the order they were found.
                (flip (<>))
                [((partIdentity package, use), package :| []) | (package, Right use) <- filter (not . fetchedOnly) decided]
        ]
      resultsUnder :: Map LicenseName LicenseName -> [(Said, WithUnneeded (Either Refused (Maybe Listed)))]
      resultsUnder versions =
        [(overrideOf package, partOf policy audiences ourWork compilation inputs versions (overrideOf package) (if use /= UseStatic && all ((== ConveyanceFetched) . conveyanceOf) members then ConveyanceFetched else ConveyanceHandedOn) use members) | (use, members@(package :| _)) <- grouped]
          ++ [(overrideOf package, oursPart policy audiences ourWork compilation inputs versions (overrideOf package) members) | members@(package :| _) <- heldGrouped]
      -- A package whose whole copyright we hold binds us only through the code
      -- of other projects it holds.
      -- That code must still be accounted for wherever the package is linked
      -- against, distributed or shipped, however it is used.
      heldUsed = [package | package <- packages, held package, inWhatIsDistributed package]
      heldGrouped :: [NonEmpty Package]
      heldGrouped =
        [ members
        | key <- nubOrd (map partIdentity heldUsed),
          Just members <- [NE.nonEmpty [package | package <- heldUsed, partIdentity package == key]]
        ]
      extraPartsUnder :: Map LicenseName LicenseName -> [Listed]
      extraPartsUnder versions =
        [ Listed
            { listedPart = applyObligationsOverride (saidInEffect (extraOverride part)) (extraPart policy audiences versions (saidInEffect (extraOverride part)) part),
              listedWholeUnder = [],
              listedAsksSource = wholeSourceAskedBy (owingActivations (extraPartOwing policy audiences versions (saidInEffect (extraOverride part)) part)),
              listedSourceInWhole = Just (saidInEffect (extraOverride part))
            }
        | part <- manifestExtraParts manifest
        ]
      -- Which parts are in the whole, and under which licenses, is taken from
      -- what is listed with every license used under its own version.
      listedOwnVersions = [found | (_, result) <- resultsUnder Map.empty, Right (Just found) <- [withUnneededValue result]] ++ extraPartsUnder Map.empty
      wholeVersions = laterVersionsOf policy listedOwnVersions
      results = resultsUnder wholeVersions
      extraParts = extraPartsUnder wholeVersions
      (refusedParts, foundParts) = partitionEithers [withUnneededValue result | (_, result) <- results]
      -- The problems found with one part at a time, with what is said of it.
      ofParts :: [(Said, OweProblem)]
      ofParts =
        concat
          [ [(overrideOf package, problem) | (package, Left problem) <- decided],
            [ (said, problem)
            | (said, result) <- results,
              let refusing = case withUnneededValue result of
                    Left refused -> refusedProblems refused
                    Right _ -> [],
              problem <- refusing ++ withUnneededProblems result
            ],
            [(extraOverride part, problem) | part <- manifestExtraParts manifest, problem <- extraPartProblems policy audiences ourWork compilation wholeVersions (extraOverride part) part],
            [ (said, problem)
            | problem@(OweProblemClaimUnneeded name claim) <- unneededClaimProblems compiled changesByPart parts (concatMap refusedOwed refusedParts),
              -- What licensure knows of a part need not be about this user, and
              -- an entry may be about only some versions of it.
              (named, said) <- saidOfEach,
              named == name,
              any (isJust . partClaimStatedBy claim) [saidOwn said, saidInParts said]
            ]
          ]
      extraOverride :: ExtraPart -> Said
      extraOverride part = overrideFor manifest own (extraPartName part) (extraPartVersion part) []
      -- What is said of each package and extra part found, by its name.
      saidOfEach :: [(PartName, Said)]
      saidOfEach = [(packageName package, overrideOf package) | package <- packages] ++ [(extraPartName part, extraOverride part) | part <- manifestExtraParts manifest]
      -- A package whose outputs link to its source, such as a script it
      -- installs as it is, ships that source as part of itself.
      sourcePaths = Set.fromList (concatMap (map storeSourcePath . packageSources) packages)
      ourPaths = Set.fromList (manifestOurPaths manifest)
      -- An act that hands on only what it gives leaves its audiences to fetch
      -- from elsewhere what no package outputs.
      unknownPaths = [OweProblemUnknownPath path | HandsOnClosure <- [handsOn], path <- oweInputsClosure inputs, not (Map.member path byOutput), not (holdsAnyOf sourcePaths path), not (Set.member path ourPaths), not (any (`namesExtraPart` path) (manifestExtraParts manifest))]
      toolsOnly = Set.fromList (manifestToolsOnly manifest)
      -- One output of each such package is enough to name it.
      toolsInClosure =
        map (uncurry OweProblemToolOnlyInClosure) $
          nubOrdOn
            fst
            [ (packageName package, path)
            | path <- oweInputsClosure inputs,
              Just package <- [Map.lookup path byOutput],
              Set.member (packageKey package) toolsOnly,
              conveyanceOf package == ConveyanceHandedOn
            ]
      unneededOurPaths = [OweProblemOurPathUnneeded path | path <- manifestOurPaths manifest, not (Set.member path inClosure)]
      unneededCopyrightHeld = [OweProblemCopyrightHeldUnneeded name | name <- Map.keys (manifestCopyrightHeld manifest), not (any ((== name) . packageName) packages)]
      usedNames = Set.fromList [packageName package | (use, package :| _) <- grouped, use /= UseNone]
      opaque = Set.fromList (manifestOpaque manifest)
      -- The dependencies a package vendors unseen are code of others it holds,
      -- so, as unseenWhereOnlyRun says, they ask nothing of what an act only
      -- runs, but they do where what is ours is combined with them.
      opaqueAsked :: Set PackageKey
      opaqueAsked =
        Set.fromList
          [ packageKey member
          | (use, members) <- grouped,
            case use of
              UseStatic -> True
              UseDynamic -> True
              UseShipped -> not (onlyRun audiences)
              UseNone -> False,
            member <- NE.toList members
          ]
      listed = withWholeSource audiences (catMaybes foundParts ++ extraParts)
      parts = map listedPart listed
      problems =
        concat
          [ [ OweProblemOpaque name
            | name <- [packageName package | package <- packages, Set.member (packageKey package) opaque, Set.member (packageKey package) opaqueAsked || packageOurs package == OwnershipOurs],
              -- An opaque entry for the part silences this whatever versions
              -- the entry names.
              all (\overrides -> isNothing (partOverrideOpaque =<< Map.lookup name overrides)) [own, manifestParts manifest, manifestKnown manifest]
            ],
            [ OweProblemCratesUncompared (packageName package)
            | package <- packages,
              Set.member (packageKey package) (oweInputsCratesUncompared inputs),
              Set.member (packageName package) usedNames || packageOurs package == OwnershipOurs
            ],
            [problem | (said, problem) <- ofParts, not (fromOwnEntry said problem)],
            unknownPaths,
            toolsInClosure,
            unneededOurPaths,
            unneededCopyrightHeld,
            unneededTermsProblems manifest own packages,
            staleOverrideProblems manifest (manifestParts manifest) partOutputs packages grouped heldUsed,
            [ OweProblemOverriddenInActs name
            | name <- Map.keys (manifestParts manifest),
              let saidOfIt = [said | (found, said) <- saidOfEach, found == name],
              not (all (saysInstead emptyPartOverride . saidInParts) saidOfIt),
              all (\said -> saysInstead (saidOwn said) (saidInParts said)) saidOfIt
            ],
            unneededOverrideProblems manifest (manifestParts manifest) (const emptyPartOverride) derived theirs,
            duplicateProblems parts,
            combinationProblems policy listed,
            unneededSettingProblems policy audiences ourWork madeOf parts (concatMap refusedOwed refusedParts)
          ]
      -- What the act's own entry of a part says is in effect over what the
      -- entry in parts says, so where a problem found with a part is about
      -- something that its own entry says, the problem is with that entry.
      -- The other problems about what an entry says come from going through
      -- the entries in parts, and are about those.
      fromOwnEntry :: Said -> OweProblem -> Bool
      fromOwnEntry said problem = any (\(_, says) -> says (saidOwn said)) (entryField problem)
   in ActOwed
        { actOwedProblems = problems,
          actOwedOwnProblems =
            concat
              [ [problem | (said, problem) <- ofParts, fromOwnEntry said problem],
                staleOverrideProblems manifest own partOutputs packages grouped heldUsed,
                unneededOverrideProblems manifest own (saidInParts . overrideOf) derived theirs
              ],
          actOwedSaid = saidOfEach,
          actOwedParts = parts,
          actOwedUsed = Set.union usedNames (Set.fromList (map packageName heldUsed))
        }

-- | Which packages what is ours links against, which what is distributed is
-- built with directly, and which programs and libraries of others each can
-- be compiled into, given the runtime closure.
-- What is distributed is the distributed packages and what of ours is in
-- the runtime closure, which nothing but this vouches for.
-- A program of others among them was linked by its authors and nixpkgs, so
-- what it links against is shipped with it, as that of the rest of the
-- runtime closure is, which is handed on as nixpkgs builds it, so what that
-- is built from is left to its licenses as nixpkgs knows them.
--
-- * Linked in: what any of what is distributed and ours links against, and
--   from there what those hand on to whatever links against them.
-- * Built with directly: everything linked in; for each linked-in package
--   outside the runtime closure, what a static build of it compiles in
--   besides it; and what builds those packages or what is distributed.
resolveGraph :: Set StorePath -> [Package] -> [Package]
resolveGraph inClosure packages =
  let byKey = Map.fromList [(packageKey package, package) | package <- packages]
      named :: [PackageKey] -> [Package]
      named = mapMaybe (`Map.lookup` byKey)
      inRuntimeClosure :: Package -> Bool
      inRuntimeClosure = any ((`Set.member` inClosure) . outputPath) . packageOutputs
      distributed = [package | package <- packages, packageDistributed package == DistributionGiven || (packageOurs package == OwnershipOurs && inRuntimeClosure package)]
      ours = filter ((== OwnershipOurs) . packageOurs) distributed
      reach :: [Package] -> Set PackageKey
      reach =
        let go :: Set PackageKey -> [Package] -> Set PackageKey
            go seen = \case
              [] -> seen
              package : rest
                | Set.member (packageKey package) seen -> go seen rest
                | otherwise -> go (Set.insert (packageKey package) seen) (named (packagePropagates package) ++ rest)
         in go Set.empty
      linked = reach (named (concatMap packageLinksAgainst ours))
      linkedPackages = named (Set.toList linked)
      compilable = filter (not . inRuntimeClosure) linkedPackages
      direct =
        Set.unions
          [ linked,
            Set.fromList (concatMap packageCompiledInWith compilable),
            Set.fromList (concatMap packageBuiltWith (distributed ++ compilable))
          ]
      -- For each package outside the runtime closure, the programs and
      -- libraries of others in it that link against it, directly or through
      -- what a static build of theirs compiles in; outside the closure, it can
      -- only be compiled into them.
      others = [package | package <- packages, inRuntimeClosure package, packageOurs package == OwnershipOthers]
      compiledInto :: Map PackageKey [PackageKey]
      compiledInto =
        Map.fromListWith
          (++)
          [ (key, [packageKey other])
          | other <- others,
            let linkedByOther = named (Set.toList (reach (named (packageLinksAgainst other)))),
            key <- Set.toList (Set.fromList [packageKey package | package <- linkedByOther ++ named (concatMap packageCompiledInWith (filter (not . inRuntimeClosure) linkedByOther)), not (inRuntimeClosure package)])
          ]
   in [ package
          { packageLinkedIn = if Set.member (packageKey package) linked then LinkageLinkedIn else LinkageNone,
            packageCompiledInto = Map.findWithDefault [] (packageKey package) compiledInto,
            packageDirect = if Set.member (packageKey package) direct then DirectnessDirect else DirectnessIndirect
          }
      | package <- packages
      ]

-- | The names of the outputs of a package that are in the runtime closure.
closureOutputs :: Set StorePath -> Package -> [Text]
closureOutputs inClosure package = [outputName output | output <- packageOutputs package, Set.member (outputPath output) inClosure]

-- | The names of the outputs in the runtime closure of the part a package
-- makes: those of every package of its name, kind and version found used the
-- same way, given how each is found used, because one of them may hold
-- outputs the others do not.
-- A package of that name, kind and version found used another way, such as
-- the programs of another build of a library that is only loaded, is another
-- part, whose outputs say nothing of this one.
partClosureOutputs :: Set StorePath -> (Package -> Derived) -> [Package] -> Package -> [Text]
partClosureOutputs inClosure foundUse packages package =
  concatMap
    (closureOutputs inClosure)
    (filter (\other -> partIdentity other == partIdentity package && foundUse other == foundUse package) packages)

-- | What is said of one version of a part, with these of its outputs in the
-- runtime closure.
-- Each entry applies by its own versions and outputs, and one that does not
-- apply says nothing.
data Said = Said
  { -- | Each thing the user says, replacing what licensure knows of it, and
    -- the rest of what licensure knows.
    saidInEffect :: !PartOverride,
    saidOwn :: !PartOverride,
    saidInParts :: !PartOverride
  }

-- | Whether each of the user's entries of a part that says a thing says what
-- is given, so that taking away any of them leaves it said.
-- Where an act's own entry says what licensure derives, but the entry in
-- parts says otherwise, the own entry is what keeps it.
eachEntrySays :: (PartOverride -> Maybe a) -> (a -> Bool) -> Said -> Bool
eachEntrySays thing given said = all (maybe True given . thing) [saidOwn said, saidInParts said]

-- | Whether one entry of a part says every thing another says of it, so that
-- over it, nothing the other says is in effect.
saysInstead :: PartOverride -> PartOverride -> Bool
saysInstead over under =
  all
    (\says -> not (says under) || says over)
    -- [check:tag EntryFields] Each thing an entry can say of a part, which
    -- one entry over another says instead of it, so keep this in step with
    -- what overriding takes from either.
    [ isJust . partOverrideLicenses,
      isJust . partOverrideChoice,
      isJust . partOverrideCSources,
      isJust . partOverrideVendored,
      isJust . partOverrideObligations,
      isJust . partOverrideUse,
      isJust . partOverrideForm,
      isJust . partOverrideOpaque,
      isJust . partOverrideCompiled,
      isJust . partOverrideChanges
    ]

-- | What is said of a part of this version and these outputs, given the
-- act's own entries.
overrideFor :: Manifest -> Map PartName PartOverride -> PartName -> Version -> [Text] -> Said
overrideFor manifest own name version outputs =
  let of_ :: Map PartName PartOverride -> PartOverride
      of_ overrides = maybe emptyPartOverride (applicableTo version outputs) (Map.lookup name overrides)
      ownEntry = of_ own
      inParts = of_ (manifestParts manifest)
   in Said
        { saidInEffect = overriding (overriding ownEntry inParts) (of_ (manifestKnown manifest)),
          saidOwn = ownEntry,
          saidInParts = inParts
        }

-- | An override where it is about this version of a part, with these of its
-- outputs in the runtime closure, and otherwise one that says nothing.
applicableTo :: Version -> [Text] -> PartOverride -> PartOverride
applicableTo version outputs override = if appliesTo version outputs override then override else emptyPartOverride

-- [check:ref EntryFields]

-- | Each thing one override says, or else what the other says of it.
overriding :: PartOverride -> PartOverride -> PartOverride
overriding over under =
  PartOverride
    { partOverrideVersions = partOverrideVersions over <|> partOverrideVersions under,
      partOverrideOnlyOutputs = partOverrideOnlyOutputs over <|> partOverrideOnlyOutputs under,
      partOverrideLicenses = partOverrideLicenses over <|> partOverrideLicenses under,
      partOverrideChoice = partOverrideChoice over <|> partOverrideChoice under,
      partOverrideCSources = partOverrideCSources over <|> partOverrideCSources under,
      partOverrideVendored = partOverrideVendored over <|> partOverrideVendored under,
      partOverrideObligations = partOverrideObligations over <|> partOverrideObligations under,
      partOverrideUse = partOverrideUse over <|> partOverrideUse under,
      partOverrideForm = partOverrideForm over <|> partOverrideForm under,
      partOverrideOpaque = partOverrideOpaque over <|> partOverrideOpaque under,
      partOverrideCompiled = partOverrideCompiled over <|> partOverrideCompiled under,
      partOverrideChanges = partOverrideChanges over <|> partOverrideChanges under,
      -- An entry of a part gives one reason for its licenses and its foreign
      -- sources together, so the merged reason combines the reasons of
      -- whichever entries supply each.
      partOverrideReason =
        let reasonOf :: (PartOverride -> Maybe a) -> Maybe Text
            reasonOf thing
              | isJust (thing over) = partOverrideReason over
              | isJust (thing under) = partOverrideReason under
              | otherwise = Nothing
         in case nubOrd (catMaybes [reasonOf partOverrideLicenses, reasonOf partOverrideCSources]) of
              [] -> Nothing
              reasons -> Just (Text.unwords reasons)
    }

-- | Who said a thing of a part: the user, where either of their entries that
-- applies says it, or else licensure.
originOf :: (PartOverride -> Maybe a) -> Said -> Origin
originOf thing said = if any (isJust . thing) [saidOwn said, saidInParts said] then OriginUser else OriginKnown

-- | Whether an override is about this version of a part, with these of its
-- outputs in the runtime closure.
appliesTo :: Version -> [Text] -> PartOverride -> Bool
appliesTo version outputs override =
  maybe True (version `elem`) (partOverrideVersions override)
    && maybe True (\only -> all (`elem` only) outputs) (partOverrideOnlyOutputs override)

-- | A part that is not accepted, with why, and with what it owes under every
-- choice its licenses leave.
-- A setting that states whether we meet those is still needed once the part
-- is accepted, so it must not be reported as unneeded.
data Refused = Refused
  { refusedProblems :: ![OweProblem],
    refusedOwed :: ![Obligation]
  }

-- | What one act finds of a part, with what the user said of the part that
-- changes nothing there.
-- That is reported but does not refuse the part, because another act may
-- need what was said, and there the part is listed, owing what both acts
-- owe.
data WithUnneeded a = WithUnneeded
  { withUnneededProblems :: ![OweProblem],
    withUnneededValue :: !a
  }

-- | A part one act lists, with the licenses it asks the whole of what is
-- compiled or loaded into what is distributed to be offered under, beyond
-- what it owes for that.
-- That is what a package of ours that an act gives itself asks: it is listed
-- as shipped, as a copy handed on as it is, yet we made it one program with
-- what is compiled or loaded into it.
-- A program of others that an act gives was made so by its authors and
-- nixpkgs, whose combining it is.
data Listed = Listed
  { listedPart :: !OwedPart,
    listedWholeUnder :: ![LicenseName],
    -- | Towards each audience, the licenses of it, or of the code of others
    -- it holds, that ask for the source of the whole it is in.
    listedAsksSource :: !(Map AudienceName [LicenseName]),
    -- | Whether its own source is owed as part of the source of the whole it
    -- is in, where a license asks for that: not for what is ours, whose
    -- source is ours to give, nor for a System Library; and otherwise the
    -- override of it, which may waive its source.
    listedSourceInWhole :: !(Maybe PartOverride)
  }

-- | Its licenses as an override says.
overrideLicenses :: PartOverride -> Package -> Package
overrideLicenses override package =
  case partOverrideLicenses override of
    Nothing -> package
    Just licenses -> package {packageLicenses = map ExpressionLeaf licenses}

-- | What the walk and the dynamic loader say about how a package is used.
data Derived
  = DerivedUse !Use
  | -- | Linked against, in the runtime closure without being loaded, and
    -- holding a static archive: it may be compiled in with its store path
    -- referred to, or, if it holds a shared library, loaded with dlopen, or
    -- both.
    DerivedUndecided !SharedLibraries
  | -- | A crate that only build scripts depend on, whose foreign files a
    -- build script may compile in, and so use it as given, or not.
    DerivedOfBuildScripts !Use
  deriving (Eq)

-- | Whether an act hands on a copy of a part itself, or its audiences fetch
-- that from elsewhere.
data Conveyance
  = ConveyanceHandedOn
  | ConveyanceFetched
  deriving (Eq)

-- | What licenses say of a part, but, where its audiences fetch it from
-- elsewhere, for what they ask of handing a copy of it on, which the act does
-- not do.
-- What they ask of what is ours that combines with it, or of the whole that
-- is, is still owed, because that is ours that the act hands on.
conveyedOnly :: Conveyance -> Owing -> Owing
conveyedOnly conveyance owing = case conveyance of
  ConveyanceHandedOn -> owing
  ConveyanceFetched -> owing {owingActivations = without ((== ReachPart) . obligationReach . activationObligation) (owingActivations owing)}

-- | Whether a package holds a shared library, which a program can load with
-- dlopen.
data SharedLibraries
  = SharedLibrariesHeld
  | SharedLibrariesNone
  deriving (Show, Eq)

-- | How the walk and the dynamic loader say a package is used:
--
-- * shipped, if it is distributed, because it is handed on as it is;
-- * loaded, if the dynamic loader loads an output of it, or of a package of
--   the same name and version, into what is ours;
-- * undecided, if it is otherwise in the runtime closure and what is ours
--   links against it, and it holds a static archive or is a crate or boot
--   library, so that it may be compiled in as well;
-- * loaded, if it is otherwise in the runtime closure and what is ours links
--   against it, and it holds a shared library, which what is ours can load
--   with dlopen;
-- * shipped, if it is otherwise in the runtime closure;
-- * compiled in, if it is not in the runtime closure, something of ours that
--   is distributed links against it, and it holds a static archive, without
--   which it cannot be, or is a crate, which Cargo compiles in from source,
--   or a boot library, which GHC compiles in from archives of its own;
-- * shipped, if nothing of ours links against it, but it holds a static
--   archive and is compiled into a program or library of others in the
--   runtime closure, which is shipped;
-- * undecided between either of those and not used at all, if it would be
--   compiled in or shipped so, but is a crate that only build scripts
--   depend on, whose foreign files a build script may compile in, or which
--   may only run while compiling;
-- * and otherwise not used at all.
--
-- By name, kind and version, because one package may only copy the outputs
-- of another, and so be loaded where the other is.
derivedUse :: Set StorePath -> Set StorePath -> Set StorePath -> Set StorePath -> [Package] -> Package -> Derived
derivedUse inClosure linked shared static packages package =
  let holding :: Set StorePath -> Set (PartName, PartKind, Version)
      holding paths = Set.fromList [partIdentity other | other <- packages, any ((`Set.member` paths) . outputPath) (packageOutputs other)]
      loaded = holding linked
      sharing = holding shared
      archived = packageKind package `elem` [PackageKindCrate, PackageKindBuildCrate, PackageKindBoot] || any ((`Set.member` static) . outputPath) (packageOutputs package)
      inRuntimeClosure = any ((`Set.member` inClosure) . outputPath) (packageOutputs package)
      compiledIn :: Use -> Derived
      compiledIn use = case packageKind package of
        PackageKindBuildCrate -> DerivedOfBuildScripts use
        PackageKindCrate -> DerivedUse use
        PackageKindBoot -> DerivedUse use
        PackageKindHaskell -> DerivedUse use
        PackageKindNix -> DerivedUse use
      key = partIdentity package
   in case (packageDistributed package, inRuntimeClosure, Set.member key loaded, packageLinkedIn package, Set.member key sharing) of
        -- What is distributed is shipped as it is, whatever loads what of it.
        (DistributionGiven, _, _, _, _) -> DerivedUse UseShipped
        (DistributionNotGiven, True, True, _, _) -> DerivedUse UseDynamic
        (DistributionNotGiven, True, False, LinkageLinkedIn, True)
          | archived -> DerivedUndecided SharedLibrariesHeld
          | otherwise -> DerivedUse UseDynamic
        (DistributionNotGiven, True, False, LinkageLinkedIn, False)
          | archived -> DerivedUndecided SharedLibrariesNone
          | otherwise -> DerivedUse UseShipped
        (DistributionNotGiven, True, False, LinkageNone, _) -> DerivedUse UseShipped
        (DistributionNotGiven, False, _, LinkageLinkedIn, _)
          | archived -> compiledIn UseStatic
          | otherwise -> DerivedUse UseNone
        (DistributionNotGiven, False, _, LinkageNone, _)
          | archived && not (null (packageCompiledInto package)) -> compiledIn UseShipped
          | otherwise -> DerivedUse UseNone

-- | How a package is used: as the user's override says, or else as derived,
-- or else, where that leaves it undecided, or unused though what is
-- distributed is built with it directly, as licensure knows.
-- A package that what is distributed is built with directly must not end up
-- unused without anyone saying so, because licensure cannot tell what a
-- build tool or a compiler puts into what it builds.
decideUse :: Said -> Package -> Derived -> Either OweProblem Use
decideUse said package derived =
  let overridden = useOverrideUse <$> partOverrideUse (saidInEffect said)
   in case (originOf partOverrideUse said, overridden, derived) of
        -- A build script compiles a crate into what it builds, which is
        -- shipped as a whole where that is a program of others.
        (_, Just UseStatic, DerivedOfBuildScripts compiled) -> Right compiled
        (OriginUser, Just use, _) -> Right use
        (_, Nothing, DerivedUse UseNone)
          | packageDirect package == DirectnessDirect -> Left (OweProblemUnused (packageName package))
          | otherwise -> Right UseNone
        (_, Nothing, DerivedUse use) -> Right use
        (_, Nothing, DerivedUndecided sharedLibraries) -> Left (OweProblemUndecided (packageName package) sharedLibraries)
        (_, Nothing, DerivedOfBuildScripts _) -> Left (OweProblemBuildScriptUndecided (packageName package))
        (OriginKnown, Just use, DerivedUse UseNone)
          | packageDirect package == DirectnessDirect -> Right use
          | otherwise -> Right UseNone
        (OriginKnown, Just use, DerivedUndecided _) -> Right use
        (OriginKnown, Just use, DerivedOfBuildScripts _) -> Right use
        (OriginKnown, Just _, DerivedUse use) -> Right use

-- | How a part is used, as decided, unless that is not at all where its
-- outputs are in the runtime closure, which only an override can say: a copy
-- of it is handed on, or run, all the same, and owes what its licenses ask.
usedWhereHeld :: Set StorePath -> Package -> Use -> Either OweProblem Use
usedWhereHeld inClosure package = \case
  UseNone
    | not (null (closureOutputs inClosure package)) -> Left (OweProblemUseNoneInClosure (packageName package))
    | otherwise -> Right UseNone
  UseStatic -> Right UseStatic
  UseDynamic -> Right UseDynamic
  UseShipped -> Right UseShipped

-- | How a part is told apart from others used the same way, and so how it is
-- listed.
partIdentity :: Package -> (PartName, PartKind, Version)
partIdentity package = (packageName package, packagePartKind (packageKind package), packageVersion package)

-- | Whether the source a package is built from differs from its src: whether
-- a record of how stdenv changes it lists a file it changes.
modifiedIn :: OweInputs -> Package -> Modified
modifiedIn inputs package = case changedRecords inputs package of
  [] -> ModifiedUnchanged
  _ : _ -> ModifiedChanged

-- | The records of how stdenv changes the source of a package that list a
-- file it changes.
changedRecords :: OweInputs -> Package -> [StorePath]
changedRecords inputs package = filter (`Map.member` oweInputsChanged inputs) (packageChanges package)

-- | The part that packages of one name, kind and version make, used the
-- given way, held to the policy for that.
-- They must agree on their licenses, because only one set of them can be
-- listed.
partOf :: Policy -> Map AudienceName Audience -> OurWork -> Compilation -> OweInputs -> Map LicenseName LicenseName -> Said -> Conveyance -> Use -> NonEmpty Package -> WithUnneeded (Either Refused (Maybe Listed))
partOf policy audiences ourWork compilation inputs wholeVersions said conveyance use (first :| rest) =
  let override = saidInEffect said
      package = foldl' mergePackages first rest
      made =
        Made
          { madeCompilation = compilation,
            madePart = packageName package,
            madeChanges = changesOf (packageDefinedBy package) (partOverrideChanges override)
          }
      givenOurs = any (\member -> packageDistributed member == DistributionGiven && packageOurs member == OwnershipOurs) (first : rest)
      name = packageName package
      differ = [OweProblemMembersDiffer name (packageVersion package) | any ((/= packageLicenses first) . packageLicenses) rest]
      vendoredFound = vendoredOf (oweInputsForeignSources inputs) said package
      vendoredResult = unseenWhereOnlyRun audiences (withUnneededValue vendoredFound)
      rootFiles = maybe [] (\source -> Map.findWithDefault [] source (oweInputsRootFiles inputs)) (packageSource package)
      choices = alternativesOfAll (packageLicenses package)
      chosenFrom = case choices of
        _ :| [] -> Nothing
        _ -> allOf (packageLicenses package)
      modified = modifiedIn inputs package
      listed :: Section -> Form -> WithUnneeded (Either Refused (Maybe Listed))
      listed partSection derived =
        let form = maybe derived formOverrideForm (partOverrideForm override)
            -- What is only shipped is no part of the whole, unless it is what
            -- of ours an act gives, which makes one program with what is in it.
            versions = if sectionInWhole partSection || givenOurs then wholeVersions else Map.empty
            formProblems = formUnneededProblems said name derived
            owingUnder :: [LicenseName] -> Owing
            owingUnder = conveyedOnly conveyance . owingOnlyTo override audiences . owingTo policy audiences partSection form modified . underVersions versions
            owedUnder :: [LicenseName] -> Map AudienceName [Activation]
            owedUnder = waiveOverridden override activationObligation . owingActivations . owingUnder
            -- A choice is accepted where it names a license, its licenses
            -- permit what we do, and every obligation they make towards every
            -- audience can be met.
            refusal :: [LicenseName] -> [OweProblem]
            refusal licenses =
              concat
                [ [OweProblemUnlicensed name | null licenses],
                  forbiddenProblems name Nothing (owingUnder licenses),
                  unmetProblems policy audiences ourWork made name Nothing (owedUnder licenses)
                ]
            chosen = chooseLicenses said name partSection (null . refusal) refusal (concat . Map.elems . obligationsTo . owedUnder) (namedByAny rootFiles) choices
            -- The code of others a part holds is held to what its licenses ask
            -- of each audience under how the part is used, as the part's own
            -- is.
            vendoredOwed :: HeldCode -> Owing
            vendoredOwed held = conveyedOnly conveyance (waiveVendoredSource override (owingOnlyTo override audiences (owingTo policy audiences partSection form (heldModified (changedFilesOf inputs package) modified held) (underVersions versions (vendoredCodeLicenses (heldCodeCode held))))))
            vendoredProblems = case vendoredResult of
              Left problems -> problems
              Right vendored ->
                concat
                  [ vendoredCodeProblems policy audiences ourWork made name (heldCodeCode held) (vendoredOwed held)
                  | held <- vendored
                  ]
            choiceProblems = case chosen of
              Left problems -> problems
              Right _ -> []
            choiceUnneeded = case chosen of
              Left _ -> []
              Right (_, problems) -> problems
         in WithUnneeded (concat [formProblems, choiceUnneeded, withUnneededProblems vendoredFound]) $ case (concat [differ, choiceProblems, vendoredProblems], chosen, vendoredResult) of
              ([], Right (licenses, _), Right vendored) ->
                let owed = obligationsTo (owedUnder licenses)
                    givenCombined = givenWholeOwing policy (owedAudiences override audiences) form inputs package (underVersions versions licenses)
                 in Right
                      ( Just
                          Listed
                            { listedPart =
                                applyObligationsOverride
                                  override
                                  OwedPart
                                    { owedPartName = name,
                                      owedPartKind = packagePartKind (packageKind package),
                                      owedPartVersion = packageVersion package,
                                      owedPartUse = partSection,
                                      owedPartForm = form,
                                      owedPartLicenses = licenses,
                                      owedPartLaterVersions = laterVersions versions licenses,
                                      owedPartChosenFrom = chosenFrom,
                                      owedPartSource = packageSource package,
                                      owedPartSources = packageSources package,
                                      owedPartOwedTo = owed,
                                      owedPartChanges = changedRecords inputs package,
                                      owedPartVendored = [owedVendored versions (heldCodeCode held) (obligationsTo (owingActivations (vendoredOwed held))) | held <- vendored],
                                      owedPartOverridden = overriddenBy override,
                                      owedPartActs = []
                                    },
                              listedWholeUnder =
                                [ license
                                | givenOurs,
                                  activations <- Map.elems givenCombined,
                                  ObligationOfProgram (OfProgramCombinedUnder license) <- map activationObligation activations
                                ],
                              listedAsksSource =
                                Map.unionsWith
                                  (++)
                                  ( wholeSourceAskedBy (owedUnder licenses)
                                      : wholeSourceAskedBy (if givenOurs then givenCombined else Map.empty)
                                      : [wholeSourceAskedBy (owingActivations (vendoredOwed held)) | held <- vendored]
                                  ),
                              listedSourceInWhole =
                                if any ((== OwnershipOurs) . packageOurs) (first : rest) || systemLibrary package licenses
                                  then Nothing
                                  else Just override
                            }
                      )
              (problems, _, _) ->
                Left
                  Refused
                    { refusedProblems = problems,
                      refusedOwed =
                        concat
                          [ concat [obligations | choice <- NE.toList choices, obligations <- Map.elems (obligationsTo (owedUnder choice))],
                            concat [obligations | Right vendored <- [vendoredResult], held <- vendored, obligations <- Map.elems (obligationsTo (owingActivations (vendoredOwed held)))]
                          ]
                    }
   in maybe (WithUnneeded [] (Right Nothing)) (uncurry listed) (sectionAndForm inputs (first : rest) use)

-- | In which section what packages of one part put into what is distributed
-- is listed, used the given way, if at all, and in which form it is:
--
-- * compiled in: object code;
-- * loaded: object code, and source as well if its outputs hold scripts;
-- * shipped: object code if its outputs hold any, plus source if they also
--   hold scripts; object code if it is only compiled into programs of
--   others; and source otherwise.
--
-- Only an extra part is embedded or served.
sectionAndForm :: OweInputs -> [Package] -> Use -> Maybe (Section, Form)
sectionAndForm inputs packages =
  let outputs = [outputPath output | package <- packages, output <- packageOutputs package]
   in sectionAndFormOf
        OutputsHold
          { outputsHoldObject = holdsObject inputs outputs,
            outputsHoldScripts = holdsScripts inputs outputs,
            outputsHoldOnlyCompiledIntoOthers =
              if not (all (null . packageCompiledInto) packages) && all (`notElem` oweInputsClosure inputs) outputs
                then CompiledIntoOthersOnly
                else CompiledIntoOthersNotOnly
          }

-- | What the outputs of a part in the runtime closure hold.
data OutputsHold = OutputsHold
  { outputsHoldObject :: !ObjectCode,
    outputsHoldScripts :: !Scripts,
    outputsHoldOnlyCompiledIntoOthers :: !CompiledInto
  }

data ObjectCode = ObjectCodeHeld | ObjectCodeNone

holdsObject :: OweInputs -> [StorePath] -> ObjectCode
holdsObject inputs outputs =
  if any (`Set.member` oweInputsObject inputs) outputs
    then ObjectCodeHeld
    else ObjectCodeNone

data Scripts = ScriptsHeld | ScriptsNone

holdsScripts :: OweInputs -> [StorePath] -> Scripts
holdsScripts inputs outputs =
  if any (`Set.member` oweInputsScripts inputs) outputs
    then ScriptsHeld
    else ScriptsNone

-- | Whether a part is only compiled into programs of others, none of its
-- outputs being in the runtime closure.
data CompiledInto = CompiledIntoOthersOnly | CompiledIntoOthersNotOnly

-- | How a part ends up in what is distributed, and in which form.
-- The form matters because some clauses bind copies in one form only, such as
-- the GPL's asking for the source of object code, or zlib's asking for its
-- notice in copies of its source.
sectionAndFormOf :: OutputsHold -> Use -> Maybe (Section, Form)
sectionAndFormOf held = \case
  UseNone -> Nothing
  UseStatic -> Just (SectionStatic, FormObject)
  UseDynamic ->
    Just
      ( SectionDynamic,
        case outputsHoldScripts held of
          ScriptsHeld -> FormBoth
          ScriptsNone -> FormObject
      )
  UseShipped ->
    Just
      ( SectionShipped,
        case (outputsHoldObject held, outputsHoldScripts held, outputsHoldOnlyCompiledIntoOthers held) of
          (ObjectCodeHeld, ScriptsHeld, _) -> FormBoth
          (ObjectCodeHeld, ScriptsNone, _) -> FormObject
          (ObjectCodeNone, _, CompiledIntoOthersOnly) -> FormObject
          (ObjectCodeNone, _, CompiledIntoOthersNotOnly) -> FormSource
      )

-- | In which form an extra part is, which licensure cannot look at: what is
-- compiled in or loaded is object code, and what is embedded, served or
-- shipped may be either, so it is taken to be both.
extraPartDerivedForm :: Section -> Form
extraPartDerivedForm = \case
  SectionStatic -> FormObject
  SectionDynamic -> FormObject
  SectionShipped -> FormBoth
  SectionEmbedded -> FormBoth
  SectionServed -> FormBoth

-- | In which form an extra part is: as its override says, or else as derived.
extraPartForm :: PartOverride -> ExtraPart -> Form
extraPartForm override part = maybe (extraPartDerivedForm (extraPartUse part)) formOverrideForm (partOverrideForm override)

-- | That the user's form of a part is the one licensure derives, as each of
-- the user's entries that gives one says.
formUnneededProblems :: Said -> PartName -> Form -> [OweProblem]
formUnneededProblems said name derived =
  [ OweProblemFormUnneeded name derived
  | eachEntrySays partOverrideForm ((== derived) . formOverrideForm) said,
    OriginUser <- [originOf partOverrideForm said]
  ]

-- | Whether a license file at the root of a source is named for a license.
namedByAny :: [Text] -> LicenseName -> Bool
namedByAny rootFiles license = any ((license `elem`) . licensesNamedBy) rootFiles

-- | The licenses a part is used under, of the choices its licenses leave: the
-- one someone chose, or else the one licensure takes, with what is wrong
-- with the choice someone made that still leaves the part listed.
-- Where no choice is accepted for how it is used, the problems are those of
-- the one choice there is, or that none is accepted.
-- Where the chosen licenses are not among the choices, or are not accepted,
-- the problem is that.
chooseLicenses ::
  Said ->
  PartName ->
  Section ->
  ([LicenseName] -> Bool) ->
  ([LicenseName] -> [OweProblem]) ->
  ([LicenseName] -> [Obligation]) ->
  (LicenseName -> Bool) ->
  NonEmpty [LicenseName] ->
  Either [OweProblem] ([LicenseName], [OweProblem])
chooseLicenses said name section accepts refusal obligationsBy hasLicenseFile choices =
  let automatic = bestChoice accepts obligationsBy hasLicenseFile choices
      refused :: [LicenseName] -> [OweProblem]
      refused choice = case choices of
        _ :| [] -> refusal choice
        _ -> [OweProblemNoChoiceAccepted name section [(each, refusal each) | each <- NE.toList choices]]
   in case choiceOverrideLicenses <$> partOverrideChoice (saidInEffect said) of
        Nothing -> maybe (Left (refused (NE.head choices))) (\choice -> Right (choice, [])) automatic
        Just wanted -> case [choice | choice <- NE.toList choices, Set.fromList choice == Set.fromList wanted] of
          [] -> Left [OweProblemNotAChoice name wanted (NE.toList choices)]
          choice : _
            | not (accepts choice) -> Left (refusal choice)
            | otherwise ->
                Right
                  ( choice,
                    [ OweProblemChoiceUnneeded name
                    | eachEntrySays partOverrideChoice ((== fmap Set.fromList automatic) . Just . Set.fromList . choiceOverrideLicenses) said,
                      OriginUser <- [originOf partOverrideChoice said]
                    ]
                  )

-- | The accepted choice that asks least of us, comparing in turn whether it
-- asks anything of: the whole it is part of, what is ours, its own source,
-- and its notice.
-- For notices, one whose source root holds a license file named for each
-- license that asks for a notice is preferred.
-- Ties go to the choice listed first.
bestChoice :: ([LicenseName] -> Bool) -> ([LicenseName] -> [Obligation]) -> (LicenseName -> Bool) -> NonEmpty [LicenseName] -> Maybe [LicenseName]
bestChoice accepts obligationsBy hasLicenseFile choices =
  let rank :: [LicenseName] -> (Bool, Bool, Bool, NoticeCost)
      rank licenses =
        let obligations = obligationsBy licenses
            noticeCost
              | any (\license -> ObligationShown ShownNotice `elem` obligationsBy [license] && not (hasLicenseFile license)) licenses = NoticeCostUnnamed
              | ObligationShown ShownNotice `elem` obligations = NoticeCostNamed
              | otherwise = NoticeCostNone
            reaches = map obligationReach obligations
         in ( ReachWhole `elem` reaches,
              ReachOurs `elem` reaches,
              SourceMeets `elem` map metBySource obligations,
              noticeCost
            )
   in case sortOn rank (filter accepts (NE.toList choices)) of
        [] -> Nothing
        best : _ -> Just best

-- | What a choice's notices cost, from least to most.
data NoticeCost
  = NoticeCostNone
  | -- | Every notice it asks for has a license file named for it.
    NoticeCostNamed
  | NoticeCostUnnamed
  deriving (Eq, Ord)

-- | The part that packages of one name, kind and version whose whole
-- copyright we hold make, where they hold the code of other projects.
-- It is listed for that code alone, as what is compiled in, owing what the
-- licenses of that code ask.
-- They are one part for the same reason packages of others are: one of them
-- may only copy the other's outputs.
oursPart :: Policy -> Map AudienceName Audience -> OurWork -> Compilation -> OweInputs -> Map LicenseName LicenseName -> Said -> NonEmpty Package -> WithUnneeded (Either Refused (Maybe Listed))
oursPart policy audiences ourWork compilation inputs versions said (first :| rest) =
  let override = saidInEffect said
      package = foldl' mergePackages first rest
      made =
        Made
          { madeCompilation = compilation,
            madePart = packageName package,
            madeChanges = changesOf (packageDefinedBy package) (partOverrideChanges override)
          }
      differ = [OweProblemMembersDiffer (packageName package) (packageVersion package) | any ((/= packageLicenses first) . packageLicenses) rest]
      found = vendoredOf (oweInputsForeignSources inputs) said package
   in WithUnneeded (withUnneededProblems found) $ case withUnneededValue found of
        Left problems ->
          Left
            Refused
              { refusedProblems = problems,
                refusedOwed = []
              }
        Right [] -> Right Nothing
        Right vendored ->
          let outputs = [outputPath output | member <- first : rest, output <- packageOutputs member]
              form = heldForm (holdsObject inputs outputs) (holdsScripts inputs outputs)
              vendoredOwed :: HeldCode -> Owing
              vendoredOwed held = waiveVendoredSource override (owingOnlyTo override audiences (combinedOwing policy audiences form (heldModified (changedFilesOf inputs package) (modifiedIn inputs package) held) (underVersions versions (vendoredCodeLicenses (heldCodeCode held)))))
           in case differ ++ concat [vendoredCodeProblems policy audiences ourWork made (packageName package) (heldCodeCode held) (vendoredOwed held) | held <- vendored] of
                [] ->
                  Right
                    ( Just
                        Listed
                          { listedPart =
                              applyObligationsOverride
                                override
                                OwedPart
                                  { owedPartName = packageName package,
                                    owedPartKind = packagePartKind (packageKind package),
                                    owedPartVersion = packageVersion package,
                                    owedPartUse = SectionStatic,
                                    owedPartForm = form,
                                    owedPartLicenses = NE.head (alternativesOfAll (packageLicenses package)),
                                    owedPartChosenFrom = Nothing,
                                    owedPartSource = packageSource package,
                                    owedPartSources = packageSources package,
                                    owedPartOwedTo = Map.empty,
                                    owedPartChanges = changedRecords inputs package,
                                    owedPartVendored = [owedVendored versions (heldCodeCode held) (obligationsTo (owingActivations (vendoredOwed held))) | held <- vendored],
                                    owedPartLaterVersions = [],
                                    owedPartOverridden = overriddenBy override,
                                    owedPartActs = []
                                  },
                            -- We hold its whole copyright, so its own licenses
                            -- ask nothing of us.
                            listedWholeUnder = [],
                            listedAsksSource = Map.unionsWith (++) [wholeSourceAskedBy (owingActivations (vendoredOwed held)) | held <- vendored],
                            listedSourceInWhole = Nothing
                          }
                    )
                problems ->
                  Left
                    Refused
                      { refusedProblems = problems,
                        refusedOwed = concat [obligations | held <- vendored, obligations <- Map.elems (obligationsTo (owingActivations (vendoredOwed held)))]
                      }

-- | What licenses ask of code that makes one program with what is compiled
-- or loaded into it: the code of other projects that a package whose
-- copyright we hold holds, or what an act gives itself.
-- It is taken to be compiled in rather than loaded, which binds it to more,
-- such as the LGPL's clause on relinking.
-- What is embedded meets exactly the conditions of clauses that what is
-- compiled in meets, so a mutant that takes it to be embedded is one no test
-- can tell apart.
{-# ANN combinedOwing ("DisableMutation: ConstConstructor" :: String) #-}
combinedOwing :: Policy -> Map AudienceName Audience -> Form -> Modified -> [LicenseName] -> Owing
combinedOwing policy audiences = owingTo policy audiences SectionStatic

-- | What the licenses of what of ours an act gives ask of the whole it makes
-- one program with, as for code compiled into that whole.
-- Only what those licenses ask of the whole is taken from this: the license
-- it is to be offered under and its source.
-- No license asks either by whether what it covers is modified, so a mutant
-- that takes it to be modified or not is one no test can tell apart.
{-# ANN givenWholeOwing ("DisableMutation: ConstConstructor" :: String) #-}
givenWholeOwing :: Policy -> Map AudienceName Audience -> Form -> OweInputs -> Package -> [LicenseName] -> Map AudienceName [Activation]
givenWholeOwing policy audiences form inputs package = owingActivations . combinedOwing policy audiences form (modifiedIn inputs package)

-- | In which form what is ours is, and so the code of others in it, by
-- whether its outputs hold object code and scripts: what holds neither, such
-- as a library compiled into a program, is in that program, as object code.
heldForm :: ObjectCode -> Scripts -> Form
heldForm object scripts = case (object, scripts) of
  (ObjectCodeHeld, ScriptsHeld) -> FormBoth
  (ObjectCodeHeld, ScriptsNone) -> FormObject
  (ObjectCodeNone, ScriptsHeld) -> FormSource
  (ObjectCodeNone, ScriptsNone) -> FormObject

owedVendored :: Map LicenseName LicenseName -> VendoredCode -> Map AudienceName [Obligation] -> OwedVendored
owedVendored versions code owed =
  OwedVendored
    { owedVendoredName = vendoredCodeName code,
      owedVendoredLicenses = vendoredCodeLicenses code,
      owedVendoredLaterVersions = laterVersions versions (vendoredCodeLicenses code),
      owedVendoredOwedTo = owed
    }

-- | The code of another project a part holds, with the paths inside the
-- part's source that it is in, where they are known.
data HeldCode = HeldCode
  { heldCodeCode :: !VendoredCode,
    heldCodePaths :: !(Maybe [SourcePath])
  }
  deriving (Show, Eq)

-- | Whether the code of another project a part holds was changed from what
-- its authors released: where the paths it is in are known, whether a file
-- under them was changed, and otherwise whether the part was.
heldModified :: [ChangedPath] -> Modified -> HeldCode -> Modified
heldModified changedFiles partModified held = case heldCodePaths held of
  Nothing -> partModified
  Just paths -> if any (\file -> any (`matchesPath` renderChangedPath file) paths) changedFiles then ModifiedChanged else ModifiedUnchanged

-- | The files that the records of how stdenv changes the source of a package
-- list, which name them from the top of its source.
-- licensure finds the code of others a Haskell package holds inside the
-- directory its build builds, so for one those are named from there, and
-- those outside it are left out.
changedFilesOf :: OweInputs -> Package -> [ChangedPath]
changedFilesOf inputs package =
  let recorded = concat [files | record <- packageChanges package, Just files <- [Map.lookup record (oweInputsChanged inputs)]]
      insideSubdir :: Text -> ChangedPath -> Maybe ChangedPath
      insideSubdir subdir = \case
        ChangedPathInSource (SourcePath path) -> ChangedPathInSource . SourcePath <$> Text.stripPrefix (Text.concat [subdir, "/"]) path
        installed@(ChangedPathInstalled _ _) -> Just installed
   in case (packageKind package, packageSourceSubdir package) of
        (PackageKindHaskell, Just subdir) -> mapMaybe (insideSubdir subdir) recorded
        (PackageKindHaskell, Nothing) -> recorded
        (PackageKindNix, _) -> recorded
        (PackageKindCrate, _) -> recorded
        (PackageKindBuildCrate, _) -> recorded
        (PackageKindBoot, _) -> recorded

-- | The code of other projects that a part holds: for a Haskell package, a
-- boot library or a crate, as the classification of every foreign file of
-- its source says, and for anything else, as someone who looked through its
-- source declared.
vendoredOf :: Map StorePath ForeignSource -> Said -> Package -> WithUnneeded (Either [OweProblem] [HeldCode])
vendoredOf foreignSources said package =
  let name = packageName package
      classified :: WithUnneeded (Either [OweProblem] [HeldCode])
      classified = case packageBuiltSource package >>= (`Map.lookup` foreignSources) of
        Nothing -> WithUnneeded [] (Left [OweProblemNoForeignSource name])
        Just source -> classifyForeign name said source
      -- licensure leaves out the crates of the Rust package's own source, so a
      -- crate without a source of its own comes from a registry or git
      -- repository whose vendored source was not found.
      vendoredCrate :: WithUnneeded (Either [OweProblem] [HeldCode])
      vendoredCrate = maybe (WithUnneeded [] (Left [OweProblemCrateSourceUnresolved name])) (const classified) (packageSource package)
   in case packageKind package of
        PackageKindHaskell -> classified
        PackageKindBoot -> classified
        PackageKindCrate -> vendoredCrate
        PackageKindBuildCrate -> vendoredCrate
        PackageKindNix -> WithUnneeded [] $ case partOverrideVendored (saidInEffect said) of
          Nothing -> Left [OweProblemVendoredUndeclared name]
          Just declaration ->
            Right
              [ HeldCode
                  { heldCodeCode = code,
                    heldCodePaths = vendoredCodeFiles code
                  }
              | code <- vendoredDeclarationCode declaration
              ]

-- | Whose each foreign file of a Haskell package, boot library or crate is,
-- as its classification says: every file must be classified, by the path that
-- classifies it most specifically, so that code another project vendors
-- inside it can be told apart; no two classes may classify a file as
-- specifically; and every path the user classifies must be the most specific
-- match for some file.
classifyForeign :: PartName -> Said -> ForeignSource -> WithUnneeded (Either [OweProblem] [HeldCode])
classifyForeign name said source =
  let classification = partOverrideCSources (saidInEffect said)
      origin = originOf partOverrideCSources said
   in case (source, classification) of
        (ForeignSourceNoCabalFile, Just cSources)
          -- What the user says it compiles is all there is to go on.
          | OriginUser <- origin -> WithUnneeded [] (Right (map heldOf (cSourcesVendored cSources)))
        (ForeignSourceNoCabalFile, _) -> WithUnneeded [] (Left [OweProblemNoCabalFile name])
        (ForeignSourceSeveralCabalFiles files, _) -> WithUnneeded [] (Left [OweProblemSeveralCabalFiles name files])
        (ForeignSourceUnparseableCabalFile, Just cSources)
          -- What the user says it compiles is all there is to go on.
          | OriginUser <- origin -> WithUnneeded [] (Right (map heldOf (cSourcesVendored cSources)))
        (ForeignSourceUnparseableCabalFile, _) -> WithUnneeded [] (Left [OweProblemUnparseableCabalFile name])
        (ForeignSourceFiles [], Nothing) -> WithUnneeded [] (Right [])
        (ForeignSourceFiles [], Just _) -> case origin of
          OriginUser -> WithUnneeded [OweProblemCSourcesWithoutC name] (Right [])
          OriginKnown -> WithUnneeded [] (Right [])
        (ForeignSourceFiles files, Nothing) -> WithUnneeded [] (Left [OweProblemUnclassifiedCSources name files])
        (ForeignSourceFiles files, Just cSources) ->
          let classes :: [(Int, Maybe HeldCode, [SourcePath])]
              classes =
                zipWith
                  (\index (code, paths) -> (index, code, paths))
                  [0 ..]
                  ((Nothing, cSourcesOwn cSources) : (Nothing, cSourcesUnused cSources) : [(Just (heldOf classified), vendoredSourcesFiles classified) | classified <- cSourcesVendored cSources])
              -- The paths of the classes that classify a file most
              -- specifically, which may be inside what another classifies.
              winnersOf :: SourcePath -> [(Int, SourcePath)]
              winnersOf file =
                let matching = [(index, path) | (index, _, paths) <- classes, path <- paths, path `matchesPath` unSourcePath file]
                 in case sortOn (Down . pathSpecificity . snd) matching of
                      [] -> []
                      (_, best) : _ -> [(index, path) | (index, path) <- matching, pathSpecificity path == pathSpecificity best]
              winners = map (\file -> (file, winnersOf file)) files
              unclassified = [file | (file, []) <- winners]
              overlapping = [OweProblemCSourcesOverlap name file | (file, found) <- winners, length (nubOrd (map fst found)) > 1]
              winning = Set.fromList (concatMap snd winners)
              unmatched =
                [ OweProblemCSourcesUnmatched name path
                | OriginUser <- [origin],
                  (index, _, paths) <- classes,
                  path <- paths,
                  not (Set.member (index, path) winning)
                ]
              vendored = [code | (index, Just code, _) <- classes, any ((== index) . fst) (Set.toList winning)]
           in WithUnneeded unmatched $ case concat [[OweProblemUnclassifiedCSources name unclassified | not (null unclassified)], overlapping] of
                [] -> Right vendored
                problems -> Left problems

-- | The code of another project that a classification names, in the paths it
-- classifies.
heldOf :: VendoredSources -> HeldCode
heldOf classified =
  HeldCode
    { heldCodeCode = codeOf classified,
      heldCodePaths = Just (vendoredSourcesFiles classified)
    }

-- | The code of another project that a classification names.
codeOf :: VendoredSources -> VendoredCode
codeOf classified =
  VendoredCode
    { vendoredCodeName = vendoredSourcesName classified,
      vendoredCodeLicenses = vendoredSourcesLicenses classified,
      vendoredCodeFiles = Nothing
    }

-- | Whether a path in a classification stands for a file: ./ for every file of
-- the source, a path ending in a slash for everything under it, and any other
-- for itself.
matchesPath :: SourcePath -> Text -> Bool
matchesPath (SourcePath path) file
  | path == "./" = True
  | "/" `Text.isSuffixOf` path = path `Text.isPrefixOf` file
  | otherwise = path == file

-- | How specifically a path in a classification classifies the files it
-- stands for: the longer, the more, and ./, which stands for every file, the
-- least.
pathSpecificity :: SourcePath -> Int
pathSpecificity (SourcePath path) = if path == "./" then 0 else Text.length path

-- | Whether licensure finds the foreign files it compiles in its source.
compilesForeign :: Package -> Bool
compilesForeign package = case packageKind package of
  PackageKindHaskell -> True
  PackageKindCrate -> True
  PackageKindBuildCrate -> True
  PackageKindBoot -> True
  PackageKindNix -> False

-- | Two packages of the same name, kind and version as one part, built from
-- what either is built from, because one of them may only copy the other's
-- outputs and so name no source of its own.
mergePackages :: Package -> Package -> Package
mergePackages package other =
  package
    { packageSource = packageSource package <|> packageSource other,
      packageSources = nubOrd (packageSources package ++ packageSources other),
      -- Changing either is changing the part.
      packageChanges = nubOrd (packageChanges package ++ packageChanges other),
      -- Its changes are nixpkgs' only where nixpkgs made both.
      packageDefinedBy = case packageDefinedBy other of
        DefinedByNixpkgs -> packageDefinedBy package
        DefinedByElsewhere -> DefinedByElsewhere
    }

-- | The audiences a part can owe anything: where an override says that those
-- who use what an act runs over a network never interact with the part,
-- nothing a license asks of such use is owed to those it is a service to.
owedAudiences :: PartOverride -> Map AudienceName Audience -> Map AudienceName Audience
owedAudiences override audiences = case partOverrideObligations override >>= obligationsOverrideNetworkSource of
  Just Waived -> Map.filter ((== DeliveryCopies) . audienceDelivery) audiences
  Nothing -> audiences

-- | What licenses say of a part, owing only the audiences it can owe
-- anything.
-- What they do not permit stays towards every audience, because an override
-- says only what is not owed, and running a part needs a permission however
-- anyone uses it.
owingOnlyTo :: PartOverride -> Map AudienceName Audience -> Owing -> Owing
owingOnlyTo override audiences owing = owing {owingActivations = Map.restrictKeys (owingActivations owing) (Map.keysSet (owedAudiences override audiences))}

-- | What licenses say of what we do with a part towards each audience, by
-- its name: the acts one of them does not permit, and what the others oblige
-- us to, with the clauses that say so.
data Owing = Owing
  { owingForbidden :: ![(AudienceName, LicenseName, NonEmpty License.Act)],
    -- | Only for the audiences that are owed anything.
    owingActivations :: !(Map AudienceName [Activation])
  }

-- | What licenses say of a part under how it is used, in which form and
-- whether it is modified, each evaluated once for each audience.
owingTo :: Policy -> Map AudienceName Audience -> Section -> Form -> Modified -> [LicenseName] -> Owing
owingTo policy audiences section form partModified licenses =
  let terms :: [(AudienceName, LicenseName, Terms)]
      terms =
        [ (audienceName, license, evaluate (licenseUnder policy license) (activityOf section form partModified audience))
        | (audienceName, audience) <- Map.toList audiences,
          license <- licenses
        ]
   in Owing
        { owingForbidden = [(audienceName, license, acts) | (audienceName, license, TermsForbidden acts) <- terms],
          owingActivations =
            Map.filter
              (not . null)
              (Map.map (nubOrd . List.sort) (Map.fromListWith (++) [(audienceName, activations) | (audienceName, _, TermsPermitted activations) <- terms]))
        }

-- | What is owed to each audience, without the clauses that say so.
obligationsTo :: Map AudienceName [Activation] -> Map AudienceName [Obligation]
obligationsTo = Map.map (nubOrd . List.sort . map activationObligation)

-- | The licenses that do not permit what we do with a part, or with the code
-- of another project it holds, towards an audience.
forbiddenProblems :: PartName -> Maybe Text -> Owing -> [OweProblem]
forbiddenProblems name vendored owing =
  [OweProblemForbidden name vendored audienceName license acts | (audienceName, license, acts) <- owingForbidden owing]

-- | The declarations of what licenses ask that change nothing: of one that
-- licensure knows, or knows the terms of as they are declared, or that
-- nothing is under.
unneededTermsProblems :: Manifest -> Map PartName PartOverride -> [Package] -> [OweProblem]
unneededTermsProblems manifest own packages =
  let overrides = Map.elems own ++ Map.elems (manifestParts manifest) ++ Map.elems (manifestKnown manifest)
      used =
        Set.fromList
          ( concat
              [ [license | package <- packages, expression <- packageLicenses package, license <- expressionLeaves expression],
                [license | override <- overrides, Just declaration <- [partOverrideVendored override], code <- vendoredDeclarationCode declaration, license <- vendoredCodeLicenses code],
                [license | override <- overrides, Just cSources <- [partOverrideCSources override], classified <- cSourcesVendored cSources, license <- vendoredSourcesLicenses classified],
                concatMap extraPartLicenses (manifestExtraParts manifest)
              ]
          )
   in [ OweProblemLicenseTermsUnneeded name
      | (name, terms) <- Map.toList (policyLicenseTerms (manifestPolicy manifest)),
        let license = parseLicenseName name
         in isJust (licenseFor license) || Map.lookup name (manifestKnownLicenseTerms manifest) == Just terms || not (Set.member license used)
      ]

-- | The parts that ask that the whole of what they are compiled, loaded or
-- embedded into is offered under their license, beside a part in that whole,
-- or code of others it holds, whose license may not be: licensure takes
-- everything compiled, loaded or embedded into what is distributed as one
-- whole.
-- A whole is offered under one concrete license, so the candidates are the
-- known licenses that offer no other versions instead.
-- Nothing is refused if every license in the whole permits one candidate,
-- directly or through a later version or a list of compatible licenses such
-- as the EUPL's appendix.
-- Whether a license permits that is a question of the form what it covers is
-- in, which licensure takes the code of others a part holds to be in
-- wherever the part is.
-- What of ours an act gives itself asks this of the whole as well, and its
-- licenses must permit the candidate too.
-- It is not among what each asking part is checked against, though, because
-- an act may give several programs, which are no whole together; whether
-- what an act gives may be offered under the license a part in the whole
-- asks for is what that part's obligation towards our work asks.
combinationProblems :: Policy -> [Listed] -> [OweProblem]
combinationProblems policy listed =
  let whole = filter (sectionInWhole . owedPartUse) (map listedPart listed)
      asking = askingOf listed
      targetsOf :: Listed -> [LicenseName]
      targetsOf entry =
        listedWholeUnder entry
          ++ [ license
             | owed <- owedPartOwedTo (listedPart entry) : map owedVendoredOwedTo (owedPartVendored (listedPart entry)),
               obligations <- Map.elems owed,
               ObligationOfProgram (OfProgramCombinedUnder license) <- obligations
             ]
      permittedByEvery :: LicenseName -> Bool
      permittedByEvery target = and [isNothing (combinationRefusal policy (owedPartForm other) license target) | other <- map listedPart asking, license <- licensesOf other]
      underOne = any permittedByEvery (filter (null . License.licenseVersions . licenseUnder policy) knownLicenseNames)
   in [ OweProblemCombinationRefused (owedPartName (listedPart entry)) target (owedPartName other) refusal
      | not underOne,
        entry <- asking,
        target <- targetsOf entry,
        other <- whole,
        license <- licensesOf other,
        Just refusal <- [combinationRefusal policy (owedPartForm other) license target]
      ]

-- | Whether what is used one way is part of the whole that licensure takes
-- everything compiled, loaded or embedded into what is distributed to be.
sectionInWhole :: Section -> Bool
sectionInWhole = \case
  SectionStatic -> True
  SectionDynamic -> True
  SectionEmbedded -> True
  SectionServed -> True
  SectionShipped -> False

-- | The parts whose licenses bear on the license the whole may be offered
-- under: those in it, and what of ours an act gives, which asks what its
-- licenses ask of the whole.
askingOf :: [Listed] -> [Listed]
askingOf listed = [entry | entry <- listed, sectionInWhole (owedPartUse (listedPart entry)) || not (null (listedWholeUnder entry))]

-- | The licenses of a part and of the code of others it holds.
licensesOf :: OwedPart -> [LicenseName]
licensesOf part = owedPartLicenses part ++ concatMap owedVendoredLicenses (owedPartVendored part)

-- | The later version that each license of the whole must be used under, for
-- the whole to be offered under one license.
-- A license that lets what it covers be used under later versions, as the GPL
-- 2 or later does, asks the obligations of its own version only where the
-- whole may be offered under a license that version permits.
-- Where every license the whole may be offered under is one that some part
-- permits only through a later version of its license, as where code under
-- the GPL 2 or later is combined with code under Apache 2.0, which only the
-- GPL 3 permits, that part is used under that later version, and owes what
-- that asks, such as the installation information of the GPL 3's §6.
-- Of the licenses the whole may be offered under, licensure takes the one
-- that needs the fewest licenses to be used under a later version.
laterVersionsOf :: Policy -> [Listed] -> Map LicenseName LicenseName
laterVersionsOf policy listed =
  let used = [(license, owedPartForm part) | part <- map listedPart (askingOf listed), license <- licensesOf part]
      licenses = map fst used
      -- Whether code under a license, in every form it is in, may be part of
      -- a whole offered under a license, used under a version of its license,
      -- each taken in its own version.
      permitsAs :: LicenseName -> LicenseName -> LicenseName -> Bool
      permitsAs target license version = and [isNothing (ownVersionRefusal policy form version target) | (other, form) <- used, other == license]
      laterUnder :: LicenseName -> Maybe (Map LicenseName LicenseName)
      laterUnder target =
        Map.fromList . catMaybes
          <$> traverse
            ( \license ->
                if permitsAs target license license
                  then Just Nothing
                  else (\version -> Just (license, version)) <$> List.find (permitsAs target license) (License.licenseVersions (licenseUnder policy license))
            )
            licenses
   in case sortOn Map.size (mapMaybe laterUnder knownLicenseNames) of
        [] -> Map.empty
        fewest : _ -> fewest

-- | The licenses of a part as it is used under the later versions the whole
-- asks for.
underVersions :: Map LicenseName LicenseName -> [LicenseName] -> [LicenseName]
underVersions versions = map (\license -> Map.findWithDefault license license versions)

-- | Towards each audience, the licenses whose obligations ask for the source
-- of the whole the code under them is in.
wholeSourceAskedBy :: Map AudienceName [Activation] -> Map AudienceName [LicenseName]
wholeSourceAskedBy = Map.filter (not . null) . Map.map (\activations -> [activationLicense activation | activation <- activations, WholeSourceAsked <- [asksWholeSource (activationObligation activation)]])

-- | Whether a part is a System Library, whose source the source of a whole
-- under the GPL leaves out.
-- The GPL 3's §1 says the Corresponding Source "does not include the work's
-- System Libraries", which are what "is included in the normal form of
-- packaging a Major Component", such as "a compiler used to produce the
-- work", "but which is not part of that Major Component", and "serves only to
-- enable use of the work with that Major Component".
-- The GPL 2's §3 leaves out "anything that is normally distributed (in either
-- source or binary form) with the major components (compiler, kernel, and so
-- on) of the operating system on which the executable runs, unless that
-- component itself accompanies the executable".
-- licensure takes the runtime of GCC, under its runtime exception, and the
-- boot libraries of GHC, which come with those compilers, which never
-- accompany what they compile, to be such libraries.
-- The C library is one too, but it accompanies what nixpkgs builds, and its
-- own license, the LGPL, asks for its source wherever it is distributed.
systemLibrary :: Package -> [LicenseName] -> Bool
systemLibrary package licenses =
  let underRuntimeException :: LicenseName -> Bool
      underRuntimeException = \case
        LicenseNameWith _ ExceptionNameGCC31 -> True
        -- [allow:HsNoCatchAllOwnSum] Only GCC's runtime exception says what
        -- it covers is a compiler's runtime, whatever licenses are added.
        _ -> False
   in packageKind package == PackageKindBoot || any underRuntimeException licenses

-- | The parts in the whole, each owing its source, as part of the source of
-- that whole, to every audience a license of a part in it asks that of.
-- The GPL 2's §3 asks for "the complete corresponding machine-readable source
-- code", which "means all the source code for all modules it contains"; the
-- GPL 3's §6 asks for the Corresponding Source, which §1 says is "all the
-- source code needed to generate, install, and (for an executable work) run
-- the object code and to modify the work"; the AGPL's §13 offers that to
-- those who use it over a network; Sleepycat's condition 3 asks for the
-- "complete source code for the DB software and any accompanying software
-- that uses the DB software"; and the EUPL asks for the Source Code of the
-- Work, which a whole under it is.
-- So a part in that whole owes its source although its own license, such as
-- MIT, does not ask for it.
-- The LGPL asks no more of the whole than that a modified version of what it
-- covers can be put in place: its 2.1's §6(a) asks for "the complete
-- machine-readable 'work that uses the Library', as object code and/or source
-- code", which its relinking obligation asks for, and nothing of the source
-- of the rest.
-- What of ours an act gives asks this of the whole its licenses would, even
-- where they ask for its source without asking that it be offered under
-- them, as Sleepycat's does.
-- A part that owes its source already, or that is only in source form
-- towards those given copies of it, which are its source, owes nothing more.
withWholeSource :: Map AudienceName Audience -> [Listed] -> [Listed]
withWholeSource audiences listed =
  let asked = Map.unionsWith (++) (map listedAsksSource listed)
      inForm :: OwedPart -> Audience -> Bool
      inForm part audience = case (owedPartForm part, audienceDelivery audience) of
        (FormSource, DeliveryCopies) -> False
        (FormSource, DeliveryService) -> True
        (FormObject, _) -> True
        (FormBoth, _) -> True
      owing :: Listed -> Listed
      owing entry = case listedSourceInWhole entry of
        Just override
          | sectionInWhole (owedPartUse (listedPart entry)) ->
              let part = listedPart entry
                  added =
                    maybe id (without . waivedBy) (partOverrideObligations override) $
                      Map.fromList
                        [ (name, map (ObligationSourced . SourcedInWhole) (nubOrd licenses))
                        | (name, licenses) <- Map.toList asked,
                          Just audience <- [Map.lookup name (owedAudiences override audiences)],
                          inForm part audience,
                          not (owesOwnSource (Map.findWithDefault [] name (owedPartOwedTo part)))
                        ]
               in entry {listedPart = part {owedPartOwedTo = Map.unionWith (\owed more -> nubOrd (List.sort (owed ++ more))) (owedPartOwedTo part) added}}
        _ -> entry
   in map owing listed

-- | Whether a part owes its own source already, among its obligations to an
-- audience, so that the source of the whole it is in asks nothing more of it.
owesOwnSource :: [Obligation] -> Bool
owesOwnSource = any $ \case
  ObligationSourced _ -> True
  ObligationShown _ -> False
  ObligationOfProgram _ -> False
  ObligationAttested _ -> False

-- | The later versions that the licenses of a part are used under.
laterVersions :: Map LicenseName LicenseName -> [LicenseName] -> [LicenseName]
laterVersions versions = mapMaybe (`Map.lookup` versions)

-- | The settings the policy states are met that nothing owed consults: that
-- bear on no obligation owed, or only on ones something else meets, such as
-- what licensure tells from how what is distributed was made.
-- One that states an obligation is not met is never reported, as it is what
-- someone who sees what licensure cannot says.
-- Obligations of refused parts under every choice count as consulting their
-- settings, so that a setting such a part will need once accepted is not
-- reported as one that can go.
unneededSettingProblems :: Policy -> Map AudienceName Audience -> OurWork -> (OwedPart -> Maybe Made) -> [OwedPart] -> [Obligation] -> [OweProblem]
unneededSettingProblems policy audiences ourWork madeOf parts refused =
  let consulted =
        mapMaybe settingOf refused
          ++ [ setting
             | part <- parts,
               Just made <- [madeOf part],
               byAudience <- owedPartOwedTo part : map owedVendoredOwedTo (owedPartVendored part),
               (audienceName, obligations) <- Map.toList byAudience,
               Just audience <- [Map.lookup audienceName audiences],
               obligation <- obligations,
               Just setting <- [consultedSetting (decide policy made ourWork audience obligation)]
             ]
   in [ OweProblemSettingUnneeded setting
      | (setting, StatedMet) <- statedSettings policy,
        setting `notElem` consulted
      ]

-- | What the entries of parts state is met of what licensure tells itself,
-- or of what nothing owed asks: that a part is compiled by GPL-compatible
-- software, of one licensure can tell that of, or where nothing owes that
-- everything is, and that the changes made to a part are under its license,
-- of one whose changes are nixpkgs', or that owes nothing of them.
-- One that states it is not met is never reported.
unneededClaimProblems :: [Compiled] -> Map (PartName, Version) PartChanges -> [OwedPart] -> [Obligation] -> [OweProblem]
unneededClaimProblems compiled changesByPart parts refused =
  let owedOf :: OwedPart -> [Obligation]
      owedOf part = concat [obligations | byAudience <- owedPartOwedTo part : map owedVendoredOwedTo (owedPartVendored part), obligations <- Map.elems byAudience]
      owedAnywhere :: Obligation -> Bool
      owedAnywhere obligation = obligation `elem` (refused ++ concatMap owedOf parts)
      owedBy :: (PartName, Version) -> Obligation -> Bool
      owedBy (name, version) obligation = obligation `elem` (refused ++ concat [owedOf part | part <- parts, owedPartName part == name, owedPartVersion part == version])
      changesClaimed :: [((PartName, Version), PartChanges)]
      changesClaimed = [claimed | claimed@(_, changes) <- Map.toList changesByPart, partChangesStated changes == Just StatedMet]
   in nubOrdOn renderOweProblem $
        [ OweProblemClaimUnneeded (compiledName item) PartClaimIsCompiledByGplCompatibleSoftware
        | item <- compiled,
          compiledStated item == Just StatedMet,
          null (compiledUnseen item) || not (owedAnywhere (ObligationAttested AttestedEligibleCompilation))
        ]
          ++ [ OweProblemClaimUnneeded name PartClaimOffersChangesUnderPartLicenses
             | name <- [name | ((name, _), _) <- changesClaimed],
               -- An entry may be about several versions, so what it states is
               -- unneeded only where it is of every version it is stated of.
               and [partChangesBy changes == ChangesByNixpkgs || not (owedBy key (ObligationAttested AttestedChangesLicensed)) | (key@(named, _), changes) <- changesClaimed, named == name]
             ]

-- | Who changed an extra part, which licensure cannot see, with what its entry
-- states of that.
-- licensure takes an extra part to be unmodified, so nothing it owes asks
-- about its changes, and a mutant that names another way it was changed is
-- one no test can tell apart; what its entry states is reported as unneeded.
{-# ANN extraPartChanges ("DisableMutation: ConstConstructor" :: String) #-}
extraPartChanges :: PartOverride -> PartChanges
extraPartChanges override = PartChanges ChangesByExtraPart (partOverrideChanges override)

-- | Who changed a part whose packages licensure finds changed in different
-- ways: nixpkgs only where it changed all of them.
-- What is not nixpkgs' counts the same whoever it is of, as what tells who it
-- is of is decided of each package, so a mutant that names another is one no
-- test can tell apart.
{-# ANN eitherChanges ("DisableMutation: ConstConstructor" :: String) #-}
eitherChanges :: PartChanges -> PartChanges -> PartChanges
eitherChanges changes other =
  PartChanges
    { partChangesBy = if partChangesBy changes == ChangesByNixpkgs then partChangesBy other else partChangesBy changes,
      -- Packages of one name and version share their entry.
      partChangesStated = partChangesStated changes
    }

-- | The obligations of a part, or of the code of another project it holds,
-- that cannot be met for the audience they are owed to.
unmetProblems :: Policy -> Map AudienceName Audience -> OurWork -> Made -> PartName -> Maybe Text -> Map AudienceName [Activation] -> [OweProblem]
unmetProblems policy audiences ourWork made name vendored owed =
  [ OweProblemUnmet name vendored audienceName activation unmet
  | (audienceName, activations) <- Map.toList owed,
    Just audience <- [Map.lookup audienceName audiences],
    activation <- activations,
    Just unmet <- [unmetBy policy made ourWork audience (activationObligation activation)]
  ]

-- | What is wrong with the code of another project a part holds: that it
-- names no license, or that what its licenses ask cannot be met.
vendoredCodeProblems :: Policy -> Map AudienceName Audience -> OurWork -> Made -> PartName -> VendoredCode -> Owing -> [OweProblem]
vendoredCodeProblems policy audiences ourWork made name code owing =
  concat
    [ [OweProblemVendoredUnlicensed name (vendoredCodeName code) | null (vendoredCodeLicenses code)],
      forbiddenProblems name (Just (vendoredCodeName code)) owing,
      unmetProblems policy audiences ourWork made name (Just (vendoredCodeName code)) (owingActivations owing)
    ]

-- | The licenses what is ours is offered under: those of what of ours is
-- distributed and of what we hold the whole copyright of, and not those of a
-- program of others that is distributed, which is no part of what is ours.
-- Where any of it is under no license, or under one that does not permit
-- everything, such as one nobody read, it is offered under none, because
-- only such a license lets others modify it and combine it as they choose.
ourWorkOf :: Policy -> [Package] -> OurWork
ourWorkOf policy packages =
  let licensedOf :: Package -> Maybe (NonEmpty [LicenseName])
      licensedOf package
        | null (packageLicenses package) = Nothing
        | not (all (all (permitsEveryAct . licenseUnder policy) . expressionLeaves) (packageLicenses package)) = Nothing
        | otherwise = Just (alternativesOfAll (packageLicenses package))
   in case traverse licensedOf packages >>= NE.nonEmpty of
        Just licensed -> OurWorkLicensed licensed
        Nothing -> OurWorkProprietary

overriddenBy :: PartOverride -> [Overridden]
overriddenBy override =
  concat
    [ -- [check:tag OverriddenLicenses] Licensure.Fulfil takes a part whose
      -- licenses were overridden to need its license files chosen.
      [Overridden OverriddenWhatLicenses (partOverrideReason override) | isJust (partOverrideLicenses override)],
      [Overridden OverriddenWhatChoice (Just (choiceOverrideReason choice)) | Just choice <- [partOverrideChoice override]],
      [Overridden OverriddenWhatCSources (partOverrideReason override) | isJust (partOverrideCSources override)],
      [Overridden OverriddenWhatVendored (Just (vendoredDeclarationReason declaration)) | Just declaration <- [partOverrideVendored override]],
      [Overridden OverriddenWhatUse (Just (useOverrideReason useOverride)) | Just useOverride <- [partOverrideUse override]],
      [Overridden OverriddenWhatForm (Just (formOverrideReason formOverride)) | Just formOverride <- [partOverrideForm override]],
      [Overridden OverriddenWhatOpaque (Just reason) | Just reason <- [partOverrideOpaque override]]
    ]

extraPart :: Policy -> Map AudienceName Audience -> Map LicenseName LicenseName -> PartOverride -> ExtraPart -> OwedPart
extraPart policy audiences versions override part =
  OwedPart
    { owedPartName = extraPartName part,
      -- Nothing says which ecosystem an extra part is from, so it is of none
      -- licensure tells apart.
      owedPartKind = PartKindOther,
      owedPartVersion = extraPartVersion part,
      owedPartUse = extraPartUse part,
      owedPartForm = extraPartForm override part,
      owedPartLicenses = extraPartLicenses part,
      owedPartChosenFrom = Nothing,
      owedPartSource = Nothing,
      owedPartSources = [],
      owedPartOwedTo = obligationsTo (owingActivations (extraPartOwing policy audiences versions override part)),
      owedPartChanges = [],
      owedPartVendored = [],
      owedPartLaterVersions = laterVersions (extraPartVersions versions part) (extraPartLicenses part),
      owedPartOverridden = [],
      owedPartActs = []
    }

-- | What licenses say of an extra part under how someone said it is used.
extraPartOwing :: Policy -> Map AudienceName Audience -> Map LicenseName LicenseName -> PartOverride -> ExtraPart -> Owing
extraPartOwing policy audiences versions override part =
  owingOnlyTo override audiences (owingTo policy audiences (extraPartUse part) (extraPartForm override part) ModifiedUnchanged (underVersions (extraPartVersions versions part) (extraPartLicenses part)))

-- | The later versions of licenses that an extra part is used under, which
-- are those of the whole only where it is part of the whole.
extraPartVersions :: Map LicenseName LicenseName -> ExtraPart -> Map LicenseName LicenseName
extraPartVersions versions part = if sectionInWhole (extraPartUse part) then versions else Map.empty

-- | What is wrong with an extra part: that it names no license, that its form
-- override is unneeded, that a license forbids how it is used, or that an
-- obligation cannot be met.
extraPartProblems :: Policy -> Map AudienceName Audience -> OurWork -> Compilation -> Map LicenseName LicenseName -> Said -> ExtraPart -> [OweProblem]
extraPartProblems policy audiences ourWork compilation versions said part =
  let name = extraPartName part
      override = saidInEffect said
      owing = extraPartOwing policy audiences versions override part
      made =
        Made
          { madeCompilation = compilation,
            madePart = name,
            madeChanges = extraPartChanges override
          }
   in concat
        [ [OweProblemUnlicensed name | null (extraPartLicenses part)],
          formUnneededProblems said name (extraPartDerivedForm (extraPartUse part)),
          forbiddenProblems name Nothing owing,
          [ problem
          | problem@(OweProblemUnmet _ _ _ _ unmet) <- unmetProblems policy audiences ourWork made name Nothing (waiveOverridden override activationObligation (owingActivations owing)),
            counted (extraPartUse part) unmet
          ]
        ]

-- | Whether an obligation that an extra part used the given way owes, and that
-- cannot be met, counts as a problem.
-- What is served to an audience owed nothing, such as a web asset of a
-- program of ours that it runs, owes them what its licenses ask through the
-- program that serves it, which whoever makes that program meets where they
-- distribute it, so here only whether its licenses permit serving it counts.
counted :: Section -> Unmet -> Bool
counted use unmet = case use of
  SectionServed -> case unmet of
    UnmetOwesNothing -> False
    UnmetWithoutOwnSource -> True
    UnmetWithoutRelinking -> True
    UnmetOurWorkIncompatible _ -> True
    UnmetUnstated _ -> True
    UnmetCompilationUnseen _ -> True
    UnmetChangesUnseen _ -> True
    UnmetStatedOtherwise _ _ -> True
  SectionStatic -> True
  SectionDynamic -> True
  SectionShipped -> True
  SectionEmbedded -> True

-- | What is owed to each audience but for what an override says is not, so
-- that what cannot be met is not refused where it does not apply.
waiveOverridden :: PartOverride -> (a -> Obligation) -> Map AudienceName [a] -> Map AudienceName [a]
waiveOverridden override obligationOf owed =
  case partOverrideObligations override of
    Nothing -> owed
    Just obligations -> without (waivedBy obligations . obligationOf) owed

-- | What is owed to each audience but for what is waived.
without :: (a -> Bool) -> Map AudienceName [a] -> Map AudienceName [a]
without waived = Map.filter (not . null) . Map.map (filter (not . waived))

-- | Whether an override says a part does not owe an obligation.
-- A waived network source needs no handling here: nothing is owed to those
-- who use what is distributed over a network as licenses are evaluated, so
-- nothing asks for it.
waivedBy :: ObligationsOverride -> Obligation -> Bool
waivedBy obligations obligation =
  (obligationsOverrideNotice obligations == Just Waived && obligation == ObligationShown ShownNotice)
    || sourceWaivedBy obligations obligation

-- | What the code of others a part holds owes, but for what an override of
-- the part says its source does not owe: that code comes along with the
-- part's source, so it is not owed for that code either.
waiveVendoredSource :: PartOverride -> Owing -> Owing
waiveVendoredSource override owing =
  owing {owingActivations = maybe id (\obligations -> without (sourceWaivedBy obligations . activationObligation)) (partOverrideObligations override) (owingActivations owing)}

-- | Whether an override says a part does not owe its source, which an
-- obligation is part of.
sourceWaivedBy :: ObligationsOverride -> Obligation -> Bool
sourceWaivedBy obligations obligation =
  obligationsOverrideSource obligations == Just Waived && case partOfSource obligation of
    PartOfSource -> True
    PartOfSourceNot -> False

-- | What a part owes as an override says, and that it was overridden, saying
-- why.
applyObligationsOverride :: PartOverride -> OwedPart -> OwedPart
applyObligationsOverride override part =
  case partOverrideObligations override of
    Nothing -> part
    Just obligations ->
      part
        { owedPartOwedTo = without (waivedBy obligations) (owedPartOwedTo part),
          -- Only the source waiver reaches the code of others a part holds;
          -- the rest of what an override says is about the part.
          owedPartVendored = [code {owedVendoredOwedTo = without (sourceWaivedBy obligations) (owedVendoredOwedTo code)} | code <- owedPartVendored part],
          owedPartOverridden =
            owedPartOverridden part
              ++ [ Overridden what (Just (obligationsOverrideReason obligations))
                 | (what, Just _) <-
                     [ (OverriddenWhatObligationsNotice, obligationsOverrideNotice obligations),
                       (OverriddenWhatObligationsSource, obligationsOverrideSource obligations),
                       (OverriddenWhatObligationsNetworkSource, obligationsOverrideNetworkSource obligations)
                     ]
                 ]
        }

-- | A part's name, kind and version tell it apart from the others used the
-- same way, so they must be unique within how it is used.
-- Packages found are merged by them, so only an extra part can collide.
duplicateProblems :: [OwedPart] -> [OweProblem]
duplicateProblems parts =
  let counts = Map.fromListWith (+) [((owedPartUse part, owedPartName part, owedPartKind part, owedPartVersion part), 1 :: Int) | part <- parts]
   in [OweProblemDuplicateName use name version | ((use, name, _, version), count) <- Map.toList counts, count > 1]

-- | The given entries of the user's that change nothing licensure derives,
-- given what the entry under them, which would be in effect without them,
-- says of each package.
unneededOverrideProblems :: Manifest -> Map PartName PartOverride -> (Package -> PartOverride) -> (Package -> Derived) -> [Package] -> [OweProblem]
unneededOverrideProblems manifest entries under derived theirs =
  concat
    [ [ OweProblemUseUnneeded name use
      | (name, override) <- Map.toList entries,
        let named = [package | package <- theirs, packageName package == name, maybe True (packageVersion package `elem`) (partOverrideVersions override)],
        not (null named),
        Just use <- [useOverrideUse <$> partOverrideUse override],
        all
          ( \package ->
              derived package == DerivedUse use
                && not (use == UseNone && packageDirect package == DirectnessDirect)
                && maybe True ((== use) . useOverrideUse) (partOverrideUse (under package))
          )
          named
      ],
      [ OweProblemOpaqueUnneeded name
      | (name, override) <- Map.toList entries,
        isJust (partOverrideOpaque override),
        name `notElem` [packageName package | package <- manifestPackages manifest, packageKey package `elem` manifestOpaque manifest]
      ]
    ]

-- | Whether an entry of a part, by its name, is about any package or extra
-- part found.
overrideApplies :: Manifest -> (Package -> [Text]) -> [Package] -> PartName -> PartOverride -> Bool
overrideApplies manifest partOutputs packages name override =
  any (\package -> packageName package == name && appliesTo (packageVersion package) (partOutputs package) override) packages
    || any (\part -> extraPartName part == name && appliesTo (extraPartVersion part) [] override) (manifestExtraParts manifest)

-- | The given entries of the user's, or fields of them, that are about
-- nothing found any more, or about nothing an extra part has.
staleOverrideProblems :: Manifest -> Map PartName PartOverride -> (Package -> [Text]) -> [Package] -> [(Use, NonEmpty Package)] -> [Package] -> [OweProblem]
staleOverrideProblems manifest entries partOutputs packages grouped heldUsed =
  let applies :: PartName -> PartOverride -> Bool
      applies = overrideApplies manifest partOutputs packages
      usedAs :: PartName -> [Package]
      usedAs name = [package | (use, package :| _) <- grouped, packageName package == name, use /= UseNone] ++ [package | package <- heldUsed, packageName package == name]
      oursHaskell :: PartName -> Bool
      oursHaskell name = any (\package -> packageName package == name && packageKind package == PackageKindHaskell && packageOurs package == OwnershipOurs) packages
   in concat
        [ [OweProblemStale name | (name, override) <- Map.toList entries, not (applies name override)],
          [ OweProblemStaleCSources name
          | (name, override) <- Map.toList entries,
            applies name override,
            isJust (partOverrideCSources override),
            not (oursHaskell name),
            not (any compilesForeign (usedAs name))
          ],
          [ OweProblemStaleVendored name
          | (name, override) <- Map.toList entries,
            applies name override,
            isJust (partOverrideVendored override),
            all compilesForeign (usedAs name)
          ],
          [ OweProblemNotForExtraPart name keys
          | (name, override) <- Map.toList entries,
            -- Where no package of its name is found, it applies only to an
            -- extra part.
            applies name override,
            not (any ((== name) . packageName) packages),
            Just keys <-
              [ NE.nonEmpty
                  [ key
                  | (key, said) <-
                      [ ("onlyOutputs", isJust (partOverrideOnlyOutputs override)),
                        ("licenses", isJust (partOverrideLicenses override)),
                        ("choice", isJust (partOverrideChoice override)),
                        ("use", isJust (partOverrideUse override))
                      ],
                    said
                  ]
              ]
          ]
        ]

-- | A claim the entry of a part can state of that part alone.
data PartClaim
  = PartClaimIsCompiledByGplCompatibleSoftware
  | PartClaimOffersChangesUnderPartLicenses
  deriving (Show, Eq)

data OweProblem
  = OweProblemOpaque !PartName
  | -- | A part, or the code of another project it holds, owes an audience,
    -- by its name, what cannot be met.
    OweProblemUnmet !PartName !(Maybe Text) !AudienceName !Activation !Unmet
  | -- | A license of a part, or of the code of another project it holds, does
    -- not permit what we do with it towards an audience.
    OweProblemForbidden !PartName !(Maybe Text) !AudienceName !LicenseName !(NonEmpty License.Act)
  | OweProblemUnlicensed !PartName
  | OweProblemUnknownPath !StorePath
  | -- | A package found only as a tool that builds others, whose changes
    -- are not recorded, has this output in the runtime closure.
    OweProblemToolOnlyInClosure !PartName !StorePath
  | OweProblemUnparseableCabalFile !PartName
  | OweProblemUnclassifiedCSources !PartName ![SourcePath]
  | OweProblemCSourcesWithoutC !PartName
  | OweProblemStale !PartName
  | OweProblemStaleCSources !PartName
  | OweProblemDuplicateName !Section !PartName !Version
  | OweProblemUseUnneeded !PartName !Use
  | OweProblemOpaqueUnneeded !PartName
  | OweProblemUnused !PartName
  | -- | An override says a part is not used, but its outputs are in the
    -- runtime closure.
    OweProblemUseNoneInClosure !PartName
  | OweProblemUndecided !PartName !SharedLibraries
  | OweProblemBuildScriptUndecided !PartName
  | OweProblemMembersDiffer !PartName !Version
  | OweProblemNoForeignSource !PartName
  | OweProblemNoCabalFile !PartName
  | OweProblemSeveralCabalFiles !PartName ![Text]
  | OweProblemCSourcesOverlap !PartName !SourcePath
  | OweProblemCSourcesUnmatched !PartName !SourcePath
  | OweProblemVendoredUndeclared !PartName
  | OweProblemVendoredUnlicensed !PartName !Text
  | OweProblemLicenseTermsUnneeded !Text
  | -- | A part asks that the whole is offered under a license, but another
    -- part in it is under a license that may not be.
    OweProblemCombinationRefused !PartName !LicenseName !PartName !Refusal
  | OweProblemSettingUnneeded !Setting
  | -- | An entry of a part states a claim met that nothing consults.
    OweProblemClaimUnneeded !PartName !PartClaim
  | OweProblemStaleVendored !PartName
  | -- | Each choice, with why it is refused.
    OweProblemNoChoiceAccepted !PartName !Section ![([LicenseName], [OweProblem])]
  | OweProblemNotAChoice !PartName ![LicenseName] ![[LicenseName]]
  | OweProblemChoiceUnneeded !PartName
  | OweProblemOurPathUnneeded !StorePath
  | OweProblemCopyrightHeldUnneeded !PartName
  | OweProblemCrateSourceUnresolved !PartName
  | -- | A Rust package that vendors crates licensure cannot compare with
    -- their sources.
    OweProblemCratesUncompared !PartName
  | OweProblemFormUnneeded !PartName !Form
  | -- | The user's entry of an extra part says these keys, which an extra
    -- part does not take.
    OweProblemNotForExtraPart !PartName !(NonEmpty Text)
  | -- | The own entry of each act that holds a part says instead all that the
    -- entry in parts says of it.
    OweProblemOverriddenInActs !PartName
  | -- | Acts find a part of one name, kind and version, used one way,
    -- differently in what one entry of a licenses page shows.
    OweProblemActsDiffer !Section !PartName !Version !(NonEmpty Text)
  | -- | A problem found by one act, named, when there are several acts.
    OweProblemInAct !ActName !OweProblem
  | -- | A problem with what an act's own entry of a part says, by the act's
    -- name, whether there are several acts or not.
    OweProblemInActParts !ActName !OweProblem
  deriving (Show, Eq)

-- [check:ref GoldenOweProblems]
{-# ANN renderOweProblem ("DisableMutations" :: String) #-}
renderOweProblem :: OweProblem -> String
renderOweProblem = \case
  OweProblemOpaque name ->
    unwords [concat [Text.unpack (unPartName name), ":"], "its dependencies are vendored in one derivation without their licenses, which licensure cannot see into, so say in its opaque how they are accounted for, such as by extraParts."]
  OweProblemUnmet name vendored audience activation unmet ->
    unwords
      [ concat [Text.unpack (unPartName name), ":"],
        maybe "it" (\code -> unwords ["the code of", Text.unpack code, "it holds"]) vendored,
        "owes",
        Text.unpack (unAudienceName audience),
        renderOwedObligation (activationObligation activation),
        concat ["(", Text.unpack (renderLicenseName (activationLicense activation)), ", ", Text.unpack (activationCitation activation), "),"],
        "which cannot be met:",
        renderUnmet name audience unmet
      ]
  OweProblemForbidden name vendored audience license acts ->
    unwords
      [ concat [Text.unpack (unPartName name), ":"],
        maybe "it is" (\code -> unwords ["the code of", Text.unpack code, "it holds is"]) vendored,
        "under",
        concat [Text.unpack (renderLicenseName license), ","],
        "which does not permit",
        concat [renderActs acts, ","],
        "as we do towards",
        concat [Text.unpack (unAudienceName audience), "."],
        case licenseFor license of
          Just _ -> "So it may not be used that way."
          Nothing -> unwords ["licensure does not know that license, so if someone read it, say what it asks in", concat ["policy.licenseTerms.\"", Text.unpack (renderLicenseName license), "\"."]]
      ]
  OweProblemUnlicensed name ->
    unwords [concat [Text.unpack (unPartName name), ":"], "it is part of what is distributed, but states no license, so say in its licenses which it is under."]
  OweProblemUnknownPath path ->
    unwords [Text.unpack (unStorePath path), "is in the runtime closure of what is distributed, but is not an output of any package found, so add its package to the extraRoots of the act that gives it, or to the runs.packages of the act that runs it, or, where no package of nixpkgs is it, say what it is in extraParts, by its name and version, or, if it is a file of our own, add it to ours.paths."]
  OweProblemToolOnlyInClosure name path ->
    unwords [concat [Text.unpack (unPartName name), ":"], Text.unpack (unStorePath path), "is in the runtime closure of what is distributed, but its package is found only as a tool that builds what is, such as where a store path of it is spliced into a script, so licensure has no record of how it was changed; add its package to the extraRoots of the act that gives it, or to the runs.packages of the act that runs it, which walks it as code."]
  OweProblemUnparseableCabalFile name ->
    unwords [concat [Text.unpack (unPartName name), ":"], "its cabal file could not be parsed, so what it compiles is unknown."]
  OweProblemUnclassifiedCSources name files ->
    unwords [concat [Text.unpack (unPartName name), ":"], "it compiles or includes foreign files, so say in its cSources which are its own and which are another project's:", unwords (map (Text.unpack . unSourcePath) files)]
  OweProblemCSourcesWithoutC name ->
    unwords [concat [Text.unpack (unPartName name), ":"], "its cSources are classified, but it compiles no foreign sources, so they can go."]
  OweProblemStale name ->
    unwords [concat [Text.unpack (unPartName name), ":"], "it is overridden, but no package or extra part of that name is found any more, or not of the versions and outputs the override is about, so the override can go."]
  OweProblemStaleCSources name ->
    unwords [concat [Text.unpack (unPartName name), ":"], "its cSources are classified, but it is not a Haskell package, boot library or crate that is used any more, so they can go."]
  OweProblemDuplicateName use name version ->
    unwords [concat [Text.unpack (unPartName name), ":"], "more than one", Text.unpack (renderSection use), "part has this name and version", concat [Text.unpack (unVersion version), ","], "which a licenses page could not tell apart, so rename the extra part among them."]
  OweProblemUseUnneeded name use ->
    unwords [concat [Text.unpack (unPartName name), ":"], "its use is overridden as", concat [renderUse use, ","], "which is how licensure finds it used, so the override can go."]
  OweProblemOpaqueUnneeded name ->
    unwords [concat [Text.unpack (unPartName name), ":"], "it is said to be opaque, but it vendors no dependencies that licensure knows no walk can see into, so that can go."]
  OweProblemUnused name ->
    unwords [concat [Text.unpack (unPartName name), ":"], "what is distributed is built with it, but licensure finds none of it in what is distributed, and cannot tell what it puts there, so say in its use how it is used: none for a tool that puts nothing of its own there, static for a compiler whose runtime it compiles in, saying why."]
  OweProblemUseNoneInClosure name ->
    unwords [concat [Text.unpack (unPartName name), ":"], "its use is overridden as none, but its outputs are in the runtime closure of what is distributed, so a copy of it is handed on or run all the same, which owes what its licenses ask; say in its use how it is used, or remove that."]
  OweProblemUndecided name sharedLibraries ->
    unwords
      [ concat [Text.unpack (unPartName name), ":"],
        "what is ours links against it, and it is in the runtime closure without being loaded,",
        case sharedLibraries of
          SharedLibrariesHeld -> "so it may be compiled in, or loaded with dlopen, or both;"
          SharedLibrariesNone -> "and holds no shared library, so it may be compiled in, or only shipped;",
        "say in its use which, saying why."
      ]
  OweProblemBuildScriptUndecided name ->
    unwords [concat [Text.unpack (unPartName name), ":"], "it is a crate that only build scripts depend on, whose source holds, or may hold, foreign files that a build script may compile into what it builds, so say in its use whether one does: static if so, none if it only runs while compiling, saying why."]
  OweProblemMembersDiffer name version ->
    unwords [concat [Text.unpack (unPartName name), ":"], "more than one package of version", Text.unpack (unVersion version), "is found, under different licenses, so say in its licenses which apply."]
  OweProblemNoForeignSource name ->
    unwords [concat [Text.unpack (unPartName name), ":"], "its source could not be read, so what it compiles besides Haskell or Rust is unknown."]
  OweProblemNoCabalFile name ->
    unwords [concat [Text.unpack (unPartName name), ":"], "it is a Haskell package, but the directory of its source that its build builds holds no cabal file, so what it compiles besides Haskell is unknown; say in its cSources what it compiles, saying how you know."]
  OweProblemSeveralCabalFiles name files ->
    unwords [concat [Text.unpack (unPartName name), ":"], "it is a Haskell package, but the directory of its source that its build builds holds several cabal files, so what it compiles besides Haskell is unknown:", unwords (map Text.unpack files)]
  OweProblemCSourcesOverlap name file ->
    unwords [concat [Text.unpack (unPartName name), ":"], "its cSources classify", Text.unpack (unSourcePath file), "as specifically more than once, so whose it is is unclear."]
  OweProblemCSourcesUnmatched name path ->
    unwords [concat [Text.unpack (unPartName name), ":"], "its cSources classify", Text.unpack (unSourcePath path), "but no file it compiles or includes falls to that path rather than a more specific one, so that can go."]
  OweProblemVendoredUndeclared name ->
    unwords [concat [Text.unpack (unPartName name), ":"], "licensure cannot see what code of other projects it holds, so say in its vendored what someone found looking through its source, saying how."]
  OweProblemCombinationRefused name target other refusal ->
    unwords [concat [Text.unpack (unPartName name), ":"], "it asks that the whole of what it is compiled or loaded into is offered under", concat [Text.unpack (renderLicenseName target), ","], "but", Text.unpack (unPartName other), "is compiled or loaded into that too, under", concat [Text.unpack (renderLicenseName (refusalLicense refusal)), ","], "which may not be:", concat [renderRefusal refusal, "."]]
  OweProblemSettingUnneeded setting ->
    unwords [concat [renderSetting setting, ":"], "it says what meets an obligation, but nothing owed asks about it any more, or something else meets it, so it can go."]
  OweProblemClaimUnneeded name claim ->
    unwords [concat [renderClaimOf name (partClaimClaim claim), ":"], "it says what meets an obligation, but licensure tells that itself, or nothing owed asks about it, so it can go."]
  OweProblemLicenseTermsUnneeded name ->
    unwords [concat ["policy.licenseTerms.\"", Text.unpack name, "\":"], "licensure knows that license, or knows its terms as they are declared, or no part or code of others is under it any more, so it can go."]
  OweProblemVendoredUnlicensed name code ->
    unwords [concat [Text.unpack (unPartName name), ":"], "the code of", Text.unpack code, "it holds names no license, so say under which it is."]
  OweProblemStaleVendored name ->
    unwords [concat [Text.unpack (unPartName name), ":"], "its vendored code is declared, but it is not a part used any more, or it is a Haskell package, boot library or crate, whose cSources say that, so it can go."]
  OweProblemNoChoiceAccepted name use choices ->
    unwords
      ( [concat [Text.unpack (unPartName name), ":"], "it is", renderUsedAs use, "and its licenses leave choices none of which is accepted for that:", concat [intercalateChoices (map fst choices), "."]]
          ++ [ unwords (concat ["Under ", intercalateChoices [licenses], ":"] : map renderOweProblem problems)
             | (licenses, problems) <- choices
             ]
      )
  OweProblemNotAChoice name wanted choices ->
    unwords [concat [Text.unpack (unPartName name), ":"], "its choice is", concat [renderLicenses wanted, ","], "which is none of the choices its licenses leave:", intercalateChoices choices]
  OweProblemChoiceUnneeded name ->
    unwords [concat [Text.unpack (unPartName name), ":"], "its choice is the one licensure takes, so it can go."]
  OweProblemOurPathUnneeded path ->
    unwords [Text.unpack (unStorePath path), "is among ours.paths, but is not in the runtime closure of what is distributed any more, so it can go."]
  OweProblemCopyrightHeldUnneeded name ->
    unwords [concat [Text.unpack (unPartName name), ":"], "its copyright is said to be held, but no package of that name is found any more, so that can go."]
  OweProblemFormUnneeded name form ->
    unwords [concat [Text.unpack (unPartName name), ":"], "its form is overridden as", concat [renderForm form, ","], "which is the form licensure finds it in, so the override can go."]
  OweProblemNotForExtraPart name keys ->
    unwords
      [ concat [Text.unpack (unPartName name), ":"],
        "its entry in parts gives",
        concat [inSentence (NE.map Text.unpack keys), ","],
        "which an extra part does not take: its entry in extraParts says which licenses it is under and how it is used, and licensure sees no outputs of it, so say there what is meant, and remove",
        case keys of
          _ :| [] -> "it."
          _ -> "them."
      ]
  OweProblemOverriddenInActs name ->
    unwords [concat [Text.unpack (unPartName name), ":"], "the own entry of each act that holds it says instead all that its entry in parts says of it, so its entry in parts can go."]
  OweProblemCrateSourceUnresolved name ->
    unwords [concat [Text.unpack (unPartName name), ":"], "it is a crate from a registry or a git repository, but licensure found no store path of its source among what the Rust package vendors, so what it holds is unknown."]
  OweProblemCratesUncompared name ->
    unwords [concat [Text.unpack (unPartName name), ":"], "it is a Rust package that vendors its crates in a form licensure cannot compare with their sources, such as a tarball, or a copy its build makes of its own, so where their sources are and how its build changed them are unknown; vendor them in a directory, as nixpkgs' fetchCargoVendor and importCargoLock do, or say in its opaque how its crates are accounted for, such as by extraParts."]
  OweProblemActsDiffer use name version differing ->
    unwords [concat [Text.unpack (unPartName name), ":"], "acts find the", Text.unpack (renderSection use), "part of this name and version", Text.unpack (unVersion version), "differently, in", concat [Text.unpack (Text.intercalate ", " (NE.toList differing)), ","], "which one entry of a licenses page could not show; if its licenses leave a choice, say in its choice which."]
  OweProblemInAct act problem ->
    unwords [concat [Text.unpack (unActName act), ":"], renderOweProblem problem]
  OweProblemInActParts act problem ->
    unwords [concat ["acts.", Text.unpack (unActName act), ".parts:"], renderOweProblem problem]

-- | Acts as a list in a sentence.
renderActs :: NonEmpty License.Act -> String
renderActs = inSentence . NE.map (Text.unpack . renderAct)

-- [check:ref GoldenOweProblems]
{-# ANN inSentence ("DisableMutations" :: String) #-}

-- | Items as a list in a sentence.
inSentence :: NonEmpty String -> String
inSentence items = case NE.init items of
  [] -> NE.last items
  before -> unwords [List.intercalate ", " before, "and", NE.last items]

-- [check:ref GoldenOweProblems]
{-# ANN renderUnmet ("DisableMutations" :: String) #-}
renderUnmet :: PartName -> AudienceName -> Unmet -> String
renderUnmet name audience = \case
  UnmetWithoutOwnSource -> unwords ["they do not receive the source of what is ours; if they do, say so in", concat ["audiences.", Text.unpack (unAudienceName audience), ".ourSource."]]
  UnmetWithoutRelinking -> unwords ["they do not receive the source of what is ours; if they do, say so in", concat ["audiences.", Text.unpack (unAudienceName audience), ".ourSource,"], "and if we give them our object files instead, so that they can relink it, say so in", concat [renderSetting (SettingClaim ClaimGivesObjectFiles), "."]]
  UnmetOurWorkIncompatible incompatibility ->
    let ours = "what is ours, as the licenses of what of ours is distributed and of what we hold the copyright of say, may not be offered under that license"
     in case incompatibility of
          IncompatibilityProprietary -> concat [ours, "."]
          IncompatibilityRefused refusals -> unwords [concat [ours, ":"], concat [List.intercalate "; " (map renderRefusal (NE.toList refusals)), "."]]
  UnmetUnstated setting -> unwords ["no licenses page can meet it, so say whether we do in", concat [renderSetting setting, ","], "which nix/licenses.nix documents."]
  UnmetCompilationUnseen unseen ->
    unwords
      [ "licensure cannot tell that what is distributed is compiled by GPL-compatible software alone, without a plugin that is not:",
        concat [List.intercalate "; " (map renderUnseen (NE.toList unseen)), ";"],
        "so say whether it is, for each part in its entry, as",
        concat ["parts.<name>.", Text.unpack (claimName ClaimIsCompiledByGplCompatibleSoftware), ","],
        "or for all of it in",
        concat [renderSetting (SettingClaim ClaimIsCompiledByGplCompatibleSoftware), "."]
      ]
  UnmetChangesUnseen by ->
    unwords
      [ case by of
          ChangesByUnseen -> "licensure cannot tell that every change made to it is one that nixpkgs' own expression for it makes, at a revision of nixpkgs licensure knows, as its derivation is not that one, such as where an overlay changed or made it, or no revision of nixpkgs is given,"
          ChangesByExtraPart -> "it is an extra part, whose build licensure cannot see,"
          ChangesByNixpkgs -> "licensure finds the changes made to it to be nixpkgs',",
        "so say whether we offer every change made to it under its license in",
        concat [renderClaimOf name ClaimOffersChangesUnderPartLicenses, "."]
      ]
  UnmetStatedOtherwise at setting ->
    unwords
      [ inSentence (NE.map (\place -> concat [place, ".", Text.unpack (settingName setting)]) (renderStatedAt at)),
        case renderStatedAt at of
          _ :| [] -> "is"
          _ -> "are",
        concat [Text.unpack (renderSettingValue setting StatedUnmet), ","],
        "so it is not met: only distributing it so that it would truthfully be",
        Text.unpack (renderSettingValue setting StatedMet),
        "meets it, so it may not be distributed as we do."
      ]
  UnmetOwesNothing -> "nothing is set up to meet any obligation towards them, as this checks that nothing is owed to them; use it so that it owes them nothing, or do without it."

-- | Where a statement is, as what precedes the name of its setting.
renderStatedAt :: StatedAt -> NonEmpty String
renderStatedAt = \case
  StatedAtPolicy -> "policy" :| []
  StatedAtParts names -> NE.map (\part -> concat ["parts.", Text.unpack (unPartName part)]) names

-- | Why licensure cannot tell that something was compiled by GPL-compatible
-- software alone.
renderUnseen :: Unseen -> String
renderUnseen = \case
  UnseenCompiler name compiler -> case compiler of
    CompilerLicensed tool licenses -> unwords [Text.unpack (unPartName name), "is built with", concat [Text.unpack (unPartName tool), ","], "under", concat [renderExpressions (NE.toList licenses), ","], "which licensure does not know to be GPL-compatible"]
    CompilerUnlicensed tool -> unwords [Text.unpack (unPartName name), "is built with", concat [Text.unpack (unPartName tool), ","], "which states no license"]
  UnseenTool name tool -> case tool of
    CompilerLicensed tool' licenses -> unwords [Text.unpack (unPartName name), "is built with", concat [Text.unpack (unPartName tool'), ","], "under", concat [renderExpressions (NE.toList licenses), ","], "which licensure does not know, and which may compile"]
    CompilerUnlicensed tool' -> unwords [Text.unpack (unPartName name), "is built with", concat [Text.unpack (unPartName tool'), ","], "which states no license, and which may compile"]
  UnseenNoCompiler name -> unwords [Text.unpack (unPartName name), "holds object code, but its build has no compiler licensure can see, so nothing says what compiled it"]
  UnseenBinary name -> unwords ["nixpkgs says", Text.unpack (unPartName name), "is built from something other than source, such as a binary its vendor compiled"]
  UnseenSourceUnstated name -> unwords [Text.unpack (unPartName name), "is not what nixpkgs' own expression makes, and its meta.sourceProvenance does not say it is built from source"]
  UnseenExtraPart name -> unwords [Text.unpack (unPartName name), "is an extra part, whose build licensure cannot see"]
  UnseenOurPath path -> unwords [Text.unpack (unStorePath path), "is a file of our own that holds object code, whose build licensure cannot see"]

-- | Expressions of licenses as a list in a sentence.
renderExpressions :: [Expression LicenseName] -> String
renderExpressions = List.intercalate " and " . map (Text.unpack . renderExpression renderLicenseName)

renderUsedAs :: Section -> String
renderUsedAs = \case
  SectionStatic -> "compiled into what is distributed,"
  SectionDynamic -> "loaded into what is distributed as it runs, or can be with dlopen,"
  SectionShipped -> "in the runtime closure of what is distributed,"
  SectionEmbedded -> "embedded in what is distributed,"
  SectionServed -> "embedded in what is distributed and sent to those it serves,"

-- [check:ref GoldenOweProblems]
{-# ANN intercalateChoices ("DisableMutations" :: String) #-}
intercalateChoices :: [[LicenseName]] -> String
intercalateChoices = List.intercalate "; or " . map (List.intercalate " AND " . map (Text.unpack . renderLicenseName))

renderForm :: Form -> String
renderForm = \case
  FormSource -> "source"
  FormObject -> "object"
  FormBoth -> "both"

renderUse :: Use -> String
renderUse = \case
  UseStatic -> "static"
  UseDynamic -> "dynamic"
  UseShipped -> "shipped"
  UseNone -> "none"

-- [check:ref GoldenOweProblems]
{-# ANN renderLicenses ("DisableMutations" :: String) #-}
renderLicenses :: [LicenseName] -> String
renderLicenses = \case
  [] -> "none"
  licenses -> Text.unpack (Text.intercalate ", " (map renderLicenseName licenses))

-- [check:ref GoldenOweProblems]
{-# ANN renderSetting ("DisableMutations" :: String) #-}

-- | Where the policy states a fact.
renderSetting :: Setting -> String
renderSetting setting = concat ["policy.", Text.unpack (settingName setting)]

-- [check:ref GoldenOweProblems]
{-# ANN renderRefusal ("DisableMutations" :: String) #-}

-- | Why code under a license may not be part of a whole, citing the clauses
-- that permit it to be part of others, phrased to complete a sentence.
renderRefusal :: Refusal -> String
renderRefusal refusal =
  let license = Text.unpack (renderLicenseName (refusalLicense refusal))
      renderGrant :: WholeGrant -> String
      renderGrant grant =
        unwords
          [ case wholeGrantLicenses grant of
              WholeLicensesAny -> "any license"
              WholeLicensesOnly licenses -> renderLicenses licenses,
            concat ["(", Text.unpack (renderLicenseName (wholeGrantLicense grant)), ", ", Text.unpack (wholeGrantCitation grant), ")"]
          ]
   in case refusalGrants refusal of
        [] -> unwords ["no clause of", license, "permits that"]
        grants -> unwords [license, "permits that only under", List.intercalate ", or under " (map renderGrant grants)]

-- | Whether a store path is named, the way nixpkgs names what it builds, for
-- an extra part or one of its outputs.
-- This lets the user account for a store path that no nixpkgs package is
-- found for, such as one spliced into another, by declaring it as an extra
-- part.
namesExtraPart :: ExtraPart -> StorePath -> Bool
namesExtraPart part path =
  let named = Text.concat [unPartName (extraPartName part), "-", unVersion (extraPartVersion part)]
      name = Text.drop 1 (Text.dropWhile (/= '-') (Text.takeWhileEnd (/= '/') (unStorePath path)))
   in name == named || Text.isPrefixOf (Text.concat [named, "-"]) name

-- | What code of others a part holds, except that where the act only runs it
-- as a service, and no one has looked, it holds none.
-- Only a network clause would ask anything of a part that is only run, and
-- the code of others a package holds is taken to be under no network clause.
-- A part an act leaves its audiences to fetch from elsewhere is still looked
-- through, as it reaches here only where what is ours loads it, which
-- combines the code of others it holds with what is ours.
unseenWhereOnlyRun :: Map AudienceName Audience -> Either [OweProblem] [HeldCode] -> Either [OweProblem] [HeldCode]
unseenWhereOnlyRun audiences found =
  let unseen :: OweProblem -> Bool
      unseen = \case
        OweProblemVendoredUndeclared _ -> True
        OweProblemUnclassifiedCSources _ _ -> True
        -- [allow:HsNoCatchAllOwnSum] Only these two say that no one has looked,
        -- whatever problems are added.
        _ -> False
   in case found of
        Left problems
          | onlyRun audiences,
            all unseen problems ->
              Right []
        _ -> found

-- | Whether an act only runs what it holds for its audiences, as a service,
-- rather than giving it to them.
onlyRun :: Map AudienceName Audience -> Bool
onlyRun audiences = not (Map.null audiences) && all ((== DeliveryService) . audienceDelivery) audiences

partClaimClaim :: PartClaim -> Claim
partClaimClaim = \case
  PartClaimIsCompiledByGplCompatibleSoftware -> ClaimIsCompiledByGplCompatibleSoftware
  PartClaimOffersChangesUnderPartLicenses -> ClaimOffersChangesUnderPartLicenses

-- | What the entry of a part states of a claim.
partClaimStatedBy :: PartClaim -> PartOverride -> Maybe Stated
partClaimStatedBy = \case
  PartClaimIsCompiledByGplCompatibleSoftware -> partOverrideCompiled
  PartClaimOffersChangesUnderPartLicenses -> partOverrideChanges

-- | Where the entry of a part states a claim.
renderClaimOf :: PartName -> Claim -> String
renderClaimOf name claim = concat ["parts.", Text.unpack (unPartName name), ".", Text.unpack (claimName claim)]
