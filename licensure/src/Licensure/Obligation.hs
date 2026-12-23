{-# LANGUAGE LambdaCase #-}

-- | Whether we can meet what a license obliges us to.
module Licensure.Obligation
  ( OurWork (..),
    Incompatibility (..),
    ourWorkIncompatibility,
    Made (..),
    Compilation (..),
    Unseen (..),
    Compiled (..),
    packageUnseen,
    gplCompatible,
    compilationOf,
    PartChanges (..),
    ChangesBy (..),
    changesOf,
    Unmet (..),
    StatedAt (..),
    MetBy (..),
    decide,
    unmetBy,
    consultedSetting,
  )
where

import Data.Containers.ListUtils (nubOrdOn)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Maybe (isJust, isNothing, mapMaybe)
import Licensure
import Licensure.License
import Licensure.Licenses
import Licensure.Manifest (BuiltFrom (..), Compiler (..), DefinedBy (..), Package (..))
import Licensure.Policy
import Licensure.Store.StorePath (StorePath)

-- | The licenses what is ours is offered under, or that it is offered under
-- none.
-- Each part of ours offers a choice of conjunctions of licenses, and every
-- one of those licenses permits every act.
data OurWork
  = OurWorkLicensed !(NonEmpty (NonEmpty [LicenseName]))
  | OurWorkProprietary

-- | Why what is ours may not be offered under a license.
data Incompatibility
  = IncompatibilityProprietary
  | -- | The licenses that refuse it, from every choice of each part of ours
    -- that has no choice whose licenses all permit it.
    IncompatibilityRefused !(NonEmpty Refusal)
  deriving (Show, Eq)

-- | Why what is ours may not be offered under a license as the whole that
-- code under that license is compiled or loaded into, if it may not.
-- It may not when some part of ours has no choice of licenses that all
-- permit it.
-- Our code counts as object form, because it is compiled into what is
-- distributed.
ourWorkIncompatibility :: Policy -> OurWork -> LicenseName -> Maybe Incompatibility
ourWorkIncompatibility policy ourWork target = case ourWork of
  OurWorkProprietary -> Just IncompatibilityProprietary
  OurWorkLicensed packages ->
    let refusalOf :: LicenseName -> Maybe Refusal
        refusalOf license = combinationRefusal policy FormObject license target
        refusalsOf :: [LicenseName] -> [Refusal]
        refusalsOf = mapMaybe refusalOf
        refused =
          [ refusal
          | choices <- NE.toList packages,
            not (any (null . refusalsOf) choices),
            choice <- NE.toList choices,
            refusal <- refusalsOf choice
          ]
     in IncompatibilityRefused <$> NE.nonEmpty (nubOrdOn refusalLicense refused)

-- | What licensure tells of how what is distributed was made, which bears on
-- obligations that no licenses page can meet, so that it need not ask.
data Made = Made
  { madeCompilation :: !Compilation,
    -- | The part an obligation is of.
    madePart :: !PartName,
    madeChanges :: !PartChanges
  }

-- | What licensure tells of what compiled what an act distributes, as the
-- Eligible Compilation Process of GCC's runtime library exception asks.
data Compilation = Compilation
  { -- | The parts whose entries state they are not compiled so.
    compilationStatedUnmet :: ![PartName],
    -- | The parts whose entries state they are compiled so, where licensure
    -- cannot tell.
    compilationStatedMet :: ![PartName],
    -- | What licensure cannot tell was compiled so, and no entry says.
    compilationUnseen :: ![Unseen]
  }
  deriving (Show, Eq)

-- | Why licensure cannot tell that something distributed was compiled by
-- GPL-compatible software alone.
data Unseen
  = -- | A compiler or other tool that builds a part is under no license
    -- licensure knows to be GPL-compatible.
    UnseenCompiler !PartName !Compiler
  | -- | A tool the build of a part is given, which may compile it too, is
    -- under no license licensure knows, or under none.
    UnseenTool !PartName !Compiler
  | -- | Nothing says what compiled a part, as its build has no compiler.
    UnseenNoCompiler !PartName
  | -- | nixpkgs says a part is built from a binary, such as one its vendor
    -- compiled.
    UnseenBinary !PartName
  | -- | Nothing says a part, which nixpkgs' own expression does not make, is
    -- built from source.
    UnseenSourceUnstated !PartName
  | -- | An extra part, which no walk sees the build of.
    UnseenExtraPart !PartName
  | -- | A file of our own, which no walk sees the build of.
    UnseenOurPath !StorePath
  deriving (Show, Eq)

-- | Something whose code is in what is distributed as object code, with what
-- licensure cannot tell of what compiled it, and what its entry states.
data Compiled = Compiled
  { compiledName :: !PartName,
    compiledUnseen :: ![Unseen],
    compiledStated :: !(Maybe Stated)
  }

-- | What licensure cannot tell of what compiled a package: what builds it
-- must be known and GPL-compatible, and it must be built from source, which
-- nixpkgs' own expressions are unless their metadata says otherwise.
-- Its compilers must be GPL-compatible, and the other tools its build is
-- given, any of which may compile too, free under licenses licensure knows.
-- That none uses a plugin that is not, licensure cannot see, so it is a
-- requirement on whoever distributes it, as nix/licenses.nix says.
packageUnseen :: Package -> [Unseen]
packageUnseen package =
  let name = packageName package
      builtFrom = case (packageBuiltFrom package, packageDefinedBy package) of
        (BuiltFromBinary, _) -> [UnseenBinary name]
        (BuiltFromSource, _) -> []
        (BuiltFromUnstated, DefinedByNixpkgs) -> []
        (BuiltFromUnstated, DefinedByElsewhere) -> [UnseenSourceUnstated name]
      compilers = case packageCompilers package of
        [] -> [UnseenNoCompiler name]
        compilers' -> [UnseenCompiler name compiler | compiler <- compilers', not (gplCompatible compiler)]
      tools = [UnseenTool name tool | tool <- packageTools package, not (knownLicensed tool)]
   in builtFrom ++ compilers ++ tools

-- | Whether a compiler is GPL-compatible software: where some choice of its
-- licenses lets what it covers be part of a whole under GCC's license.
-- Only the licenses licensure knows count, not terms a policy declares,
-- which say what a license asks of whoever distributes what it covers, not
-- that it is GPL-compatible.
-- licensure takes the AGPL 3 to let code be part of exactly the wholes the
-- GPL 3 does, as each lets what it covers be combined with the other, so a
-- mutant that names it instead of GCC's license is one no test can tell
-- apart, and every other constant here is one the golden test of every
-- license tells apart.
-- [check:ref GoldenCompilerCompatibility]
{-# ANN gplCompatible ("DisableMutation: ConstConstructor" :: String) #-}
gplCompatible :: Compiler -> Bool
gplCompatible = \case
  CompilerUnlicensed _ -> False
  CompilerLicensed _ licenses -> any (all (\license -> isNothing (combinationRefusal emptyPolicy FormObject license LicenseNameGPL3OrLater))) (alternativesOfAll (NE.toList licenses))

-- | Whether a tool is under licenses licensure knows, which are free ones.
-- A tool that only runs during a build, such as perl running a script, takes
-- no part in compiling, so only that it is free software is asked of one,
-- whereas what compiles must be GPL-compatible.
knownLicensed :: Compiler -> Bool
knownLicensed = \case
  CompilerUnlicensed _ -> False
  CompilerLicensed _ licenses -> any (all (isJust . licenseFor)) (alternativesOfAll (NE.toList licenses))

-- | What an act tells of what compiled what it distributes, where an entry
-- that states something of a part counts over what licensure tells.
compilationOf :: [Compiled] -> Compilation
compilationOf compiled =
  Compilation
    { compilationStatedUnmet = [compiledName item | item <- compiled, compiledStated item == Just StatedUnmet],
      compilationStatedMet = [compiledName item | item <- compiled, compiledStated item == Just StatedMet, not (null (compiledUnseen item))],
      compilationUnseen = concat [compiledUnseen item | item <- compiled, isNothing (compiledStated item)]
    }

-- | Whether the changes made to a part are nixpkgs', which it offers under
-- MIT, which lets them be offered under the part's license, or else what
-- its entry states of them.
data PartChanges = PartChanges
  { partChangesBy :: !ChangesBy,
    partChangesStated :: !(Maybe Stated)
  }
  deriving (Show, Eq)

data ChangesBy
  = -- | Its derivation is nixpkgs' own, at a revision licensure knows, so
    -- every patch and edit its build makes is one nixpkgs' expression names.
    ChangesByNixpkgs
  | -- | Its derivation is not nixpkgs' own, as an overlay or another
    -- expression made or changed it, or licensure knows no revision of the
    -- nixpkgs it is of, so anyone may have changed it.
    ChangesByUnseen
  | -- | It is an extra part, which no walk sees the build of.
    ChangesByExtraPart
  deriving (Show, Eq)

changesOf :: DefinedBy -> Maybe Stated -> PartChanges
changesOf definedBy =
  PartChanges $ case definedBy of
    DefinedByNixpkgs -> ChangesByNixpkgs
    DefinedByElsewhere -> ChangesByUnseen

-- | Why an obligation cannot be met for an audience.
data Unmet
  = -- | It needs that audience to receive the source of what is ours.
    UnmetWithoutOwnSource
  | -- | It needs that audience to receive the source of what is ours, or
    -- the policy to state that we give them our object files.
    UnmetWithoutRelinking
  | -- | What is ours may not be offered under that license.
    UnmetOurWorkIncompatible !Incompatibility
  | -- | No licenses page can meet it, and the policy does not state whether
    -- we do, by the setting given.
    UnmetUnstated !Setting
  | -- | licensure cannot tell that what is distributed was compiled by
    -- GPL-compatible software alone, and nothing states whether it was.
    UnmetCompilationUnseen !(NonEmpty Unseen)
  | -- | licensure cannot tell that the changes made to the part are nixpkgs',
    -- and nothing states whether they are under its license.
    UnmetChangesUnseen !ChangesBy
  | -- | What is stated where given means that we do not meet it.
    UnmetStatedOtherwise !StatedAt !Setting
  | -- | Nothing is set up to meet any obligation towards that audience.
    UnmetOwesNothing
  deriving (Show, Eq)

-- | Where something is stated: in the policy, or in the entries of parts.
data StatedAt
  = StatedAtPolicy
  | StatedAtParts !(NonEmpty PartName)
  deriving (Show, Eq)

-- | How an obligation is met.
data MetBy
  = -- | A licenses page shows it, or the source it points at gives it.
    MetByLicensesPage
  | -- | The audience receives the source of what is ours.
    MetByOurSource
  | -- | What is ours is under licenses that permit every act.
    MetByOurLicenses
  | -- | Programs nixpkgs builds load each shared library from a file of its
    -- own, which can be replaced.
    MetByReplaceableLibraries
  | -- | licensure tells it from how what is distributed was made.
    MetByDerivation
  | -- | What is stated where given.
    MetByStatement !StatedAt !Setting
  | -- | The default of a setting the policy leaves out.
    MetByDefault !Setting
  deriving (Show, Eq)

-- | Whether we meet an obligation towards an audience, and how, or why not.
-- A licenses page shows notices and changes, and a part's source ships with
-- it.
-- That holds only where the audience gets that page: with a copy of what is
-- distributed, or, for those who use a service over a network, from the
-- service itself, which licensure cannot see, so it is left to whoever runs
-- the service.
-- Relinking, and offering the whole under a license, need the audience to
-- receive the source of what is ours.
-- What no licenses page can meet, a statement that it is not met refuses,
-- wherever it is made, as it is what someone who sees what licensure cannot
-- says; otherwise licensure tells it from how what is distributed was made
-- where it can, and else takes it from what is stated of it, or its default.
-- Nothing at all is met towards an audience owed nothing, as nothing is set
-- up to meet it, whatever is stated.
decide :: Policy -> Made -> OurWork -> Audience -> Obligation -> Either Unmet MetBy
decide policy made ourWork audience obligation =
  let ownSource = case audienceOwnSource audience of
        OwnSourceReceived -> Right MetByOurSource
        OwnSourceWithheld -> Left UnmetWithoutOwnSource
      -- What the policy states of a setting, or its default, where nothing
      -- else meets the obligation, or the given reason it is unmet.
      statedOr :: Setting -> Unmet -> Either Unmet MetBy
      statedOr setting unstated = case policyStatement policy setting of
        Just (Statement StatementByPolicy StatedMet) -> Right (MetByStatement StatedAtPolicy setting)
        Just (Statement StatementByDefault StatedMet) -> Right (MetByDefault setting)
        Just (Statement _ StatedUnmet) -> Left (UnmetStatedOtherwise StatedAtPolicy setting)
        Nothing -> Left unstated
      statedOnly :: Setting -> Either Unmet MetBy
      statedOnly setting = statedOr setting (UnmetUnstated setting)
      -- Met otherwise, but for an explicit statement of the policy that it
      -- is not.
      unlessStatedUnmet :: Setting -> Either Unmet MetBy -> Either Unmet MetBy
      unlessStatedUnmet setting otherwise' = case policyStatement policy setting of
        Just (Statement StatementByPolicy StatedUnmet) -> Left (UnmetStatedOtherwise StatedAtPolicy setting)
        Just (Statement StatementByPolicy StatedMet) -> otherwise'
        Just (Statement StatementByDefault _) -> otherwise'
        Nothing -> otherwise'
      compilation = madeCompilation made
      changes = madeChanges made
      compiledSetting = SettingClaim ClaimIsCompiledByGplCompatibleSoftware
      changesSetting = SettingClaim ClaimOffersChangesUnderPartLicenses
   in case audienceOwes audience of
        OwesNothing -> Left UnmetOwesNothing
        OwesWhatLicensesAsk -> case obligation of
          ObligationShown _ -> Right MetByLicensesPage
          -- A part's own source is shipped or offered with it.
          -- The source of the whole it is part of is owed through a separate
          -- obligation to offer that whole under the part's license, which
          -- every license that asks for it also makes, and which needs our
          -- source.
          ObligationSourced _ -> Right MetByLicensesPage
          ObligationOfProgram ofProgram -> case ofProgram of
            OfProgramCombinedUnder license -> case ourWorkIncompatibility policy ourWork license of
              Nothing -> ownSource
              Just incompatibility -> Left (UnmetOurWorkIncompatible incompatibility)
            -- Relinking can also be enabled with our object files instead of
            -- our source, which only the policy can say we give, so it has
            -- its own reason.
            OfProgramRelinkable -> unlessStatedUnmet (SettingClaim ClaimGivesObjectFiles) $ case audienceOwnSource audience of
              OwnSourceReceived -> Right MetByOurSource
              OwnSourceWithheld -> statedOr (SettingClaim ClaimGivesObjectFiles) UnmetWithoutRelinking
            OfProgramWholeSource -> ownSource
            -- What is licensed only under licenses that permit every act may
            -- be modified, reverse engineered, and its source redistributed
            -- by anyone.
            OfProgramWholeSourceRedistributable -> unlessStatedUnmet (SettingClaim ClaimPermitsRedistributingOurSource) $ case ourWork of
              OurWorkLicensed _ -> Right MetByOurLicenses
              OurWorkProprietary -> statedOnly (SettingClaim ClaimPermitsRedistributingOurSource)
            OfProgramModificationPermitted -> unlessStatedUnmet (SettingClaim ClaimPermitsModifyingOurs) $ case ourWork of
              OurWorkLicensed _ -> Right MetByOurLicenses
              OurWorkProprietary -> statedOnly (SettingClaim ClaimPermitsModifyingOurs)
            -- Programs nixpkgs builds load each shared library from its own
            -- file, which a user can replace through LD_LIBRARY_PATH or by
            -- rebuilding with a modified version.
            OfProgramReplaceable -> Right MetByReplaceableLibraries
            OfProgramRuntimeNotices -> statedOnly SettingShowsRuntimeNotices
            OfProgramNoParserGenerator -> statedOnly (SettingClaim ClaimDistributesParserGenerator)
          ObligationAttested attested -> case attested of
            AttestedEligibleCompilation -> case NE.nonEmpty (compilationStatedUnmet compilation) of
              Just parts -> Left (UnmetStatedOtherwise (StatedAtParts parts) compiledSetting)
              Nothing -> unlessStatedUnmet compiledSetting $ case (NE.nonEmpty (compilationUnseen compilation), NE.nonEmpty (compilationStatedMet compilation)) of
                (Nothing, Nothing) -> Right MetByDerivation
                (Nothing, Just parts) -> Right (MetByStatement (StatedAtParts parts) compiledSetting)
                (Just unseen, _) -> statedOr compiledSetting (UnmetCompilationUnseen unseen)
            AttestedChangesLicensed -> case partChangesStated changes of
              Just StatedUnmet -> Left (UnmetStatedOtherwise (StatedAtParts (madePart made :| [])) changesSetting)
              Just StatedMet -> case partChangesBy changes of
                ChangesByNixpkgs -> Right MetByDerivation
                ChangesByUnseen -> Right (MetByStatement (StatedAtParts (madePart made :| [])) changesSetting)
                ChangesByExtraPart -> Right (MetByStatement (StatedAtParts (madePart made :| [])) changesSetting)
              Nothing -> unlessStatedUnmet changesSetting $ case partChangesBy changes of
                ChangesByNixpkgs -> Right MetByDerivation
                ChangesByUnseen -> statedOr changesSetting (UnmetChangesUnseen ChangesByUnseen)
                ChangesByExtraPart -> statedOr changesSetting (UnmetChangesUnseen ChangesByExtraPart)
            AttestedAdvertisingAcknowledgement -> statedOnly (SettingClaim ClaimAcknowledgesInAdvertising)
            AttestedMaterialsAcknowledgement -> statedOnly (SettingClaim ClaimAcknowledgesInMaterials)
            AttestedInstallationInformation -> statedOnly (SettingClaim ClaimGivesInstallationInformation)
            AttestedNoFurtherRestrictions -> statedOnly (SettingClaim ClaimImposesFurtherRestrictions)
            AttestedNoConflictingObligations -> statedOnly (SettingClaim ClaimIsBoundByConflictingObligations)
            AttestedBuildScripts -> statedOnly (SettingClaim ClaimPublishesBuildScripts)
            AttestedDistinctName -> statedOnly (SettingClaim ClaimLabelsModifiedAsOriginal)
            AttestedNotSoldAlone -> statedOnly (SettingClaim ClaimSellsPartsAlone)
            AttestedNoEndorsement -> statedOnly (SettingClaim ClaimEndorsesWithReservedNames)

-- | Why we cannot meet an obligation towards an audience, if we cannot.
unmetBy :: Policy -> Made -> OurWork -> Audience -> Obligation -> Maybe Unmet
unmetBy policy made ourWork audience obligation = case decide policy made ourWork audience obligation of
  Left unmet -> Just unmet
  Right MetByLicensesPage -> Nothing
  Right MetByOurSource -> Nothing
  Right MetByOurLicenses -> Nothing
  Right MetByReplaceableLibraries -> Nothing
  Right MetByDerivation -> Nothing
  Right (MetByStatement _ _) -> Nothing
  Right (MetByDefault _) -> Nothing

-- | The setting of the policy whose statement decides an obligation, if any.
consultedSetting :: Either Unmet MetBy -> Maybe Setting
consultedSetting = \case
  Right (MetByStatement StatedAtPolicy setting) -> Just setting
  Left (UnmetStatedOtherwise StatedAtPolicy setting) -> Just setting
  Right MetByLicensesPage -> Nothing
  Right MetByOurSource -> Nothing
  Right MetByOurLicenses -> Nothing
  Right MetByReplaceableLibraries -> Nothing
  Right MetByDerivation -> Nothing
  Right (MetByStatement (StatedAtParts _) _) -> Nothing
  Right (MetByDefault _) -> Nothing
  Left UnmetWithoutOwnSource -> Nothing
  Left UnmetWithoutRelinking -> Nothing
  Left (UnmetOurWorkIncompatible _) -> Nothing
  Left (UnmetUnstated _) -> Nothing
  Left (UnmetCompilationUnseen _) -> Nothing
  Left (UnmetChangesUnseen _) -> Nothing
  Left (UnmetStatedOtherwise (StatedAtParts _) _) -> Nothing
  Left UnmetOwesNothing -> Nothing
