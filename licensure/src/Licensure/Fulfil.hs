{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The second stage: what fulfils each obligation the first stage found, and
-- so what a licenses page lists.
-- It fails where an obligation is unmet or a fulfilment is stale, and reports
-- every problem at once.
--
-- Only the files at the root of a source are candidate license files.
-- A file further down usually belongs to vendored code, so it counts only
-- where a fulfilment names it.
-- A fulfilment must choose which of them make the notice wherever one file
-- cannot be assumed to: where there are several different ones, and where
-- the part is under several licenses, or under licenses someone overrode.
-- Where its licenses were a choice, every license file is named for one it
-- is used under, and every one it is used under has such a file, those files
-- are its notice without a choice.
module Licensure.Fulfil
  ( FulfilInputs (..),
    SourceFiles (..),
    RecordedChanges (..),
    fulfil,
    fulfilmentFor,
    otherChoiceFiles,
    filesNamedForChosen,
    sourcesPointedAt,
    storePathSourceName,
    SourceFound (..),
    builtFromSources,
    pointedAt,
    overridesLicenses,
    fulfilmentSaysInstead,
    FulfilProblem (..),
    renderFulfilProblem,
    summariseChanges,
    noticeComment,
    LicenseFilesChoice (..),
    licenseText,
    choiceUnneeded,
    isLicenseFile,
    isBelowRoot,
  )
where

import Autodocodec (encodeJSONViaCodec)
import Control.Applicative ((<|>))
import Control.Monad (mfilter)
import qualified Data.ByteString as SB
import Data.Char (isDigit, isSpace, toUpper)
import Data.Containers.ListUtils (nubOrdOn)
import Data.Either (lefts, partitionEithers)
import Data.List (intercalate, isInfixOf, isSuffixOf, partition, sortOn)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TE
import Licensure
import Licensure.Changes
import Licensure.Fulfilments
import Licensure.License.Obligation (Obligation (..), Shown (..), SourceMeets (..), metBySource)
import Licensure.Manifest (Origin (..), StorePath (..), StoreSource (..))
import Licensure.Obligations
import Licensure.SourcePath (ChangedPath, SourcePath (..), renderChangedPath)
import Path

-- | What the second stage reads from the disk.
data FulfilInputs = FulfilInputs
  { -- | By the store path of each source.
    fulfilInputsSources :: !(Map StorePath SourceFiles),
    -- | The standard license texts that fulfilments of vendored code name, of
    -- those that exist.
    fulfilInputsSpdxTexts :: !(Map LicenseName SB.ByteString),
    -- | The notices given outright, by their store path.
    fulfilInputsTexts :: !(Map StorePath SB.ByteString),
    -- | The records of how stdenv changed the source of each part that was
    -- modified, by their store path.
    fulfilInputsChanges :: !(Map StorePath RecordedChanges),
    -- | Where each source that is the output of a derivation, or a directory
    -- of one, can be fetched from, by what the .drv file of that derivation
    -- says, by the store path of the source.
    fulfilInputsOrigins :: !(Map StorePath SourceOrigin)
  }
  deriving (Show, Eq)

data SourceFiles = SourceFiles
  { -- | The license files at its root, and the files there that the
    -- part's fulfilment names or excludes, by their names.
    sourceFilesAtRoot :: !(Map Text SB.ByteString),
    -- | The files that the part's fulfilment, or that of code it vendors,
    -- names, by their path inside the source.
    -- A named file that does not exist is absent.
    sourceFilesNamed :: !(Map (Path Rel File) SB.ByteString)
  }
  deriving (Show, Eq)

-- | A record of how stdenv changed the source of a package before building
-- it, with the diff of each of the files it lists, in their order.
data RecordedChanges = RecordedChanges
  { recordedChangesRecord :: !ChangesRecord,
    recordedChangesDiffs :: ![SB.ByteString]
  }
  deriving (Show, Eq)

emptySourceFiles :: SourceFiles
emptySourceFiles =
  SourceFiles
    { sourceFilesAtRoot = Map.empty,
      sourceFilesNamed = Map.empty
    }

fulfil :: Obligations -> Fulfilments -> FulfilInputs -> Either [FulfilProblem] Licenses
fulfil obligations fulfilments inputs =
  let owing = filter owesAnything (unObligations obligations)
      resultOf :: OwedPart -> Either [FulfilProblem] Part
      resultOf part = case fulfilmentFor fulfilments part of
        Left problem -> Left [problem]
        Right found -> fulfilPart inputs (fulfilmentsModificationDate fulfilments) (inOwnEntries (ownEntriesOf fulfilments part)) found part
      results = [(part, resultOf part) | part <- owing]
      problems = concat [partProblems | (_, Left partProblems) <- results] ++ staleFulfilmentProblems obligations fulfilments
      -- By name, then kind and then version, and once where versions of a part
      -- are listed alike, because a licenses page shows no versions, so it
      -- could not tell those apart.
      inSection :: Section -> [Part]
      inSection section =
        nubOrdOn encodeJSONViaCodec . map snd . sortOn fst $
          [((owedPartName owed, owedPartKind owed, owedPartVersion owed), part) | (owed, Right part) <- results, owedPartUse owed == section]
   in case problems of
        [] ->
          Right
            Licenses
              { licensesStatic = inSection SectionStatic,
                licensesDynamic = inSection SectionDynamic,
                licensesShipped = inSection SectionShipped,
                licensesEmbedded = inSection SectionEmbedded,
                licensesServed = inSection SectionServed
              }
        _ -> Left problems

-- | The fulfilment in effect for a part, and beside it the user's own.
-- Each is looked up by the part's name and version, as name@version, or else
-- by its name alone where that fulfilment covers this version, because parts
-- of one name can need different fulfilments, such as a C library and a
-- Haskell library of the same name.
-- The user's own is what the own entry of each act that lists the part
-- says, over what the entry in parts says, which every one of those acts
-- must say alike, as one entry of a licenses page shows the part.
-- What the user says is over what licensure knows.
fulfilmentFor :: Fulfilments -> OwedPart -> Either FulfilProblem (Fulfilment, Fulfilment)
fulfilmentFor fulfilments part =
  let global = entryOf part (fulfilmentsParts fulfilments)
      inEffect :: Fulfilment -> (Fulfilment, Fulfilment)
      inEffect user = (overridingFulfilment user (entryOf part (fulfilmentsKnown fulfilments)), user)
   in case [overridingFulfilment own global | (_, own) <- ownEntriesOf fulfilments part] of
        [] -> Right (inEffect global)
        user : others
          | all (== user) others -> Right (inEffect user)
          | otherwise -> Left (FulfilProblemActsDiffer (owedPartName part) (owedPartActs part))

-- | The entry of a part among the given ones, or one that says nothing.
-- Which versions an entry is about only decides whether it is found, so acts
-- whose entries say alike of this version say alike.
entryOf :: OwedPart -> Map Text Fulfilment -> Fulfilment
entryOf part found =
  let name = owedPartName part
      version = owedPartVersion part
   in (fromMaybe emptyFulfilment (Map.lookup (versionedKey name version) found <|> mfilter (aboutVersion version) (Map.lookup (unPartName name) found))) {fulfilmentVersions = Nothing}

-- | The own entry of each act that lists a part, by the act's name.
ownEntriesOf :: Fulfilments -> OwedPart -> [(ActName, Fulfilment)]
ownEntriesOf fulfilments part = [(act, entryOf part (Map.findWithDefault Map.empty act (fulfilmentsActs fulfilments))) | act <- owedPartActs part]

-- | A problem with what is in effect of how what a part owes is met, given
-- whether an entry says that, under the name of each act whose own entry
-- says it, and as it is where the entry in parts or licensure's says it for
-- any act.
inOwnEntries :: [(ActName, Fulfilment)] -> (Fulfilment -> Bool) -> FulfilProblem -> [FulfilProblem]
inOwnEntries owns says problem =
  let (saying, others) = partition (says . snd) owns
   in [FulfilProblemInActParts act problem | (act, _) <- saying] ++ [problem | null saying || not (null others)]

-- [check:tag FulfilmentAspects] One fulfilment replaces another in parts,
-- each as a whole, and whether an own entry says instead all that an entry
-- in parts says is told by the same parts, so keep the two in step.

-- | What one fulfilment says, or else what another says.
-- Where the first says anything of the notice, its notice replaces the
-- other's whole; its sources, and its vendored notices as a whole, replace
-- the other's where it gives any.
overridingFulfilment :: Fulfilment -> Fulfilment -> Fulfilment
overridingFulfilment over under =
  let notice = case noticeOrigin over of
        OriginUser -> over
        OriginKnown -> under
   in -- The notice of whichever says it, with its reason.
      notice
        { fulfilmentSources = fulfilmentSources over <|> fulfilmentSources under,
          fulfilmentVendored = if Map.null (fulfilmentVendored over) then fulfilmentVendored under else fulfilmentVendored over
        }

-- | Who said where the notice of a part is: the user, where what they wrote
-- says anything of it, or else licensure.
noticeOrigin :: Fulfilment -> Origin
noticeOrigin user
  | isJust (fulfilmentLicenseFiles user) || isJust (fulfilmentText user) || not (null (fulfilmentExcludedLicenseFiles user)) = OriginUser
  | otherwise = OriginKnown

-- | Whether an entry says anything of where the notice of a part is.
saysNotice :: Fulfilment -> Bool
saysNotice entry = case noticeOrigin entry of
  OriginUser -> True
  OriginKnown -> False

-- | Whether a fulfilment is about a version of its part: every version, or
-- one of those it names.
aboutVersion :: Version -> Fulfilment -> Bool
aboutVersion version fulfilment = maybe True (version `elem`) (fulfilmentVersions fulfilment)

-- | The key of a fulfilment of one version of a part.
versionedKey :: PartName -> Version -> Text
versionedKey name version = Text.concat [unPartName name, "@", unVersion version]

-- | Text from a file, which must be UTF-8, because a notice garbled in the
-- decoding would misname whoever holds the copyright.
decodeFile :: PartName -> Text -> SB.ByteString -> Either FulfilProblem Text
decodeFile name file contents =
  case TE.decodeUtf8' contents of
    Left _ -> Left (FulfilProblemNotUtf8 name file)
    Right text -> Right text

fulfilPart :: FulfilInputs -> Maybe ChangesDate -> ((Fulfilment -> Bool) -> FulfilProblem -> [FulfilProblem]) -> (Fulfilment, Fulfilment) -> OwedPart -> Either [FulfilProblem] Part
fulfilPart inputs date attribute (fulfilment, user) part =
  let name = owedPartName part
      source = maybe emptySourceFiles (\path -> Map.findWithDefault emptySourceFiles path (fulfilInputsSources inputs)) (owedPartSource part)
      -- [check:ref OverriddenLicenses]
      choice =
        if length (owedPartLicenses part) > 1 || any (overridesLicenses . overriddenWhat) (owedPartOverridden part)
          then LicenseFilesChoiceAlways
          else LicenseFilesChoiceIfSeveral
      rootFiles = Map.keys (sourceFilesAtRoot source)
      excluded = map unSourcePath (fulfilmentExcludedLicenseFiles fulfilment) ++ otherChoiceFiles part rootFiles
      namedForChosen = filesNamedForChosen part excluded rootFiles
      -- The files at its root, and those below it that its fulfilment, or that
      -- of the code of others it holds, names.
      sourceFiles = Map.toList (sourceFilesAtRoot source) ++ [(path, contents) | (file, contents) <- Map.toList (sourceFilesNamed source), let path = Text.pack (fromRelFile file), isBelowRoot path]
      foundText = case fulfilmentText fulfilment of
        Just file -> case Map.lookup file (fulfilInputsTexts inputs) of
          Nothing -> Left [FulfilProblemTextMissing name file]
          Just contents -> case decodeFile name (unStorePath file) contents of
            Left problem -> Left [problem]
            Right text -> Right (Just text)
        Nothing -> case (map unSourcePath <$> fulfilmentLicenseFiles fulfilment, namedForChosen) of
          (Nothing, Just files) -> licenseText name LicenseFilesChoiceAlways (Just files) excluded sourceFiles
          (Just files, _)
            -- What licensure knows may be about another version of the
            -- part, which needed a choice, of files this one may not hold,
            -- where this one needs none.
            | OriginKnown <- noticeOrigin user,
              choiceUnneeded choice (filter (`elem` map fst sourceFiles) files) excluded sourceFiles ->
                licenseText name LicenseFilesChoiceIfSeveral Nothing [] sourceFiles
          (files, _) -> licenseText name choice files excluded sourceFiles
      excludedProblems =
        [ FulfilProblemExcludedMissing name file
        | OriginUser <- [noticeOrigin user],
          file <- excluded,
          Map.notMember file (sourceFilesAtRoot source)
        ]
      textResult = case foundText of
        Right Nothing | owesNotice (owedPartOwedTo part) -> Left [FulfilProblemNoNotice name]
        _ -> foundText
      partNotice = case textResult of
        Left _ -> PartNoticeFound
        Right Nothing -> PartNoticeNone
        Right (Just _) -> PartNoticeFound
      sourcesResult = sourcesPointedAt (fulfilInputsOrigins inputs) (fulfilInputsChanges inputs) (fulfilment, user) part
      (vendoredProblems, vendored) =
        partitionEithers
          [ vendoredPart inputs name source partNotice (Map.findWithDefault emptyVendoredFulfilment (owedVendoredName code) (fulfilmentVendored fulfilment)) code
          | code <- owedPartVendored part
          ]
      changesResult = changesFor inputs date part
   in case (textResult, sourcesResult, changesResult, concat vendoredProblems ++ excludedProblems) of
        (Right text, Right sources, Right changes, []) ->
          Right
            Part
              { partName = name,
                partKind = owedPartKind part,
                partLicenses = owedPartLicenses part,
                partText = text,
                partVendored = vendored,
                partSources = sources,
                partChanges = changes
              }
        (text, sources, changes, _) ->
          let attributed :: (Fulfilment -> Bool) -> [FulfilProblem] -> [FulfilProblem]
              attributed says = concatMap (attribute says)
           in Left
                ( concat
                    [ attributed saysNotice (concat (lefts [text])),
                      attributed (isJust . fulfilmentSources) (concat (lefts [sources])),
                      concat (lefts [changes]),
                      concat vendoredProblems,
                      attributed saysNotice excludedProblems
                    ]
                )

-- | Where a part's licenses left a choice, the files at the root of its
-- source named only for licenses it is not used under, which are the texts
-- of another choice.
otherChoiceFiles :: OwedPart -> [Text] -> [Text]
otherChoiceFiles part rootFiles =
  [ file
  | Just chosenFrom <- [owedPartChosenFrom part],
    file <- rootFiles,
    let namedFor = licensesNamedBy file,
    any (`elem` expressionLeaves chosenFrom) namedFor,
    not (any (`elem` owedPartLicenses part) namedFor)
  ]

-- | Where a part's licenses left a choice, every license file at the root of
-- its source that is not excluded is named for a license it is used under,
-- and every license it is used under has such a file, those files, which are
-- its notice without anyone choosing them.
-- A part whose licenses left a choice is used under at least one license,
-- which no file names where there are none, so a mutant that drops the case
-- of no files is one no test can tell apart.
{-# ANN filesNamedForChosen ("DisableMutation: RemoveCase" :: String) #-}
filesNamedForChosen :: OwedPart -> [Text] -> [Text] -> Maybe [Text]
filesNamedForChosen part excluded rootFiles =
  case [file | file <- rootFiles, isLicenseFile file, file `notElem` excluded] of
    [] -> Nothing
    files
      | isJust (owedPartChosenFrom part),
        all (any (`elem` owedPartLicenses part) . licensesNamedBy) files,
        all (\license -> any ((license `elem`) . licensesNamedBy) files) (owedPartLicenses part) ->
          Just files
      | otherwise -> Nothing

-- | What a licenses page points at for the source of a part, given where
-- sources that are outputs of derivations, or inside them, can be fetched
-- from and the records of changes, each by their store paths, the
-- fulfilment in effect for it and the user's own: none where it owes none,
-- the sources a fulfilment gives, or else what nixpkgs builds it from, each
-- with where it can be fetched from, which licensure knows or else the
-- fulfilment says.
-- An entry of the user's that gives sources a part does not owe, that only
-- says why what nixpkgs builds it from is all of it, or that says where a
-- source can be fetched from that licensure knows or that the part does not
-- have, is stale.
sourcesPointedAt :: Map StorePath SourceOrigin -> Map StorePath RecordedChanges -> (Fulfilment, Fulfilment) -> OwedPart -> Either [FulfilProblem] [Source]
sourcesPointedAt origins changes (fulfilment, user) part =
  let name = owedPartName part
      userSaysWhere = maybe Map.empty sourcesFulfilmentOrigins (fulfilmentSources user)
   in case (owesSource part, fulfilmentSources fulfilment) of
        (False, Nothing) -> Right []
        (False, Just _) -> case fulfilmentSources user of
          Just _ -> Left [FulfilProblemSourcesUnneeded name]
          Nothing -> Right []
        (True, Nothing) -> builtFromSources origins changes part >>= pointedAt name Map.empty Map.empty
        (True, Just sources) ->
          let found = case sourcesFulfilmentPaths sources of
                Just given@(_ : _) -> Right (map (foundAt origins) given)
                Just [] -> Left [FulfilProblemNoSource (owedPartUse part) name]
                Nothing -> case (fulfilmentSources user, owedPartSources part) of
                  (Just _, _ : _) | Map.null userSaysWhere -> Left [FulfilProblemSourcesAssumed name]
                  _ -> builtFromSources origins changes part
           in found >>= pointedAt name (sourcesFulfilmentOrigins sources) userSaysWhere

-- | A source of a part, by the name a licenses page gives it, with where it
-- can be fetched from, where licensure knows.
data SourceFound = SourceFound
  { sourceFoundName :: !SourceName,
    sourceFoundOrigin :: !(Maybe SourceOrigin)
  }
  deriving (Show, Eq)

-- | What nixpkgs builds a part from, which is all of its source, because
-- nixpkgs bootstraps itself from source, with the edits its build made
-- without a patch, given where sources that are outputs of derivations, or
-- inside them, can be fetched from and the records of those edits, each by
-- their store paths.
-- Where a record cannot show how such an edit was made, those are not all
-- of its source.
builtFromSources :: Map StorePath SourceOrigin -> Map StorePath RecordedChanges -> OwedPart -> Either [FulfilProblem] [SourceFound]
builtFromSources origins changes part =
  case owedPartSources part of
    [] -> Left [FulfilProblemNoSource (owedPartUse part) (owedPartName part)]
    sources ->
      let edits = [(record, editsDiff recorded) | record <- owedPartChanges part, Just recorded <- [Map.lookup record changes], not (null (editedFiles recorded))]
       in case [path | (_, Left unshown) <- edits, path <- unshown] of
            [] -> Right (map (foundAt origins) sources ++ [editsSource record diff | (record, Right diff) <- edits])
            unshown -> Left [FulfilProblemEditsUnshown (owedPartName part) unshown]

-- | A source as a licenses page names it, by the name of its store path
-- rather than the path, so that whatever holds the page does not hold the
-- source too, with where it can be fetched from, given where sources that
-- are outputs of derivations, or inside them, can be, by their store paths.
foundAt :: Map StorePath SourceOrigin -> StoreSource -> SourceFound
foundAt origins source =
  SourceFound
    { sourceFoundName = storePathSourceName (storeSourcePath source),
      sourceFoundOrigin = storeSourceOrigin source <|> Map.lookup (storeSourcePath source) origins
    }

-- | The sources of a part as a licenses page points at them, given where the
-- fulfilment in effect for it and the user's own say those can be fetched
-- from that licensure knows of no place to fetch from, by their names.
-- A source that neither licensure nor the fulfilment says where to fetch from
-- is refused, because a licenses page could only name it, and so could not
-- offer it; and what the user says that gives no source a place it lacks is
-- stale.
pointedAt :: PartName -> Map SourceName SourceOrigin -> Map SourceName SourceOrigin -> [SourceFound] -> Either [FulfilProblem] [Source]
pointedAt name saysWhere userSaysWhere found =
  let lacking = [sourceFoundName source | source <- found, isNothing (sourceFoundOrigin source)]
      pointed =
        [ maybe (Left (FulfilProblemNoOrigin name (sourceFoundName source))) (Right . Source (sourceFoundName source)) (sourceFoundOrigin source <|> Map.lookup (sourceFoundName source) saysWhere)
        | source <- found
        ]
      stale =
        [ if source `elem` map sourceFoundName found
            then FulfilProblemOriginKnown name source
            else FulfilProblemOriginOfNoSource name source (map sourceFoundName found)
        | source <- Map.keys userSaysWhere,
          source `notElem` lacking
        ]
   in case (partitionEithers pointed, stale) of
        (([], sources), []) -> Right sources
        ((unpointed, _), _) -> Left (unpointed ++ stale)

-- | The name of a store path, after its hash, with the path inside it, or
-- the whole path of one outside the store.
-- [check:tag SourceName] nix/derivations.nix names a source the same way,
-- to say where it can be fetched from, so keep the two in step.
storePathSourceName :: StorePath -> SourceName
storePathSourceName (StorePath path) =
  SourceName $ case Text.stripPrefix "/nix/store/" path of
    Just inStore -> Text.drop 1 (Text.dropWhile (/= '-') inStore)
    Nothing -> path

-- | The edits a build made without a patch, by the store path of their
-- record, as the diff of each file it edited, which the licenses page gives
-- outright, because no one else has them.
editsSource :: StorePath -> Text -> SourceFound
editsSource record diff =
  SourceFound
    { sourceFoundName = storePathSourceName record,
      sourceFoundOrigin = Just (SourceOriginEdits diff)
    }

-- | Whether what an override decided replaced the licenses of a part, so that
-- no one license file of its source can be assumed to be their notice.
overridesLicenses :: OverriddenWhat -> Bool
overridesLicenses = \case
  OverriddenWhatLicenses -> True
  OverriddenWhatChoice -> False
  OverriddenWhatCSources -> False
  OverriddenWhatVendored -> False
  OverriddenWhatUse -> False
  OverriddenWhatForm -> False
  OverriddenWhatOpaque -> False
  OverriddenWhatObligationsNotice -> False
  OverriddenWhatObligationsSource -> False
  OverriddenWhatObligationsNetworkSource -> False

-- | What of the changes made to a part its licenses, or those of the code it
-- vendors, ask to be shown, taken from the records of those changes.
-- Nothing where they ask nothing.
changesFor :: FulfilInputs -> Maybe ChangesDate -> OwedPart -> Either [FulfilProblem] (Maybe Changes)
changesFor inputs date part =
  let owed = concat (concatMap Map.elems (owedPartOwedTo part : map owedVendoredOwedTo (owedPartVendored part)))
      owes :: Obligation -> Bool
      owes = (`elem` owed)
      name = owedPartName part
   in case (owesChanges part, mapM (`Map.lookup` fulfilInputsChanges inputs) (owedPartChanges part)) of
        (False, _) -> Right Nothing
        (True, Nothing) -> Left [FulfilProblemChangesUnrecorded name]
        (True, Just []) -> Left [FulfilProblemChangesUnrecorded name]
        (True, Just recorded) ->
          let records = map recordedChangesRecord recorded
              dated = owes (ObligationShown ShownChangesDated)
              dateProblems = case (dated, date) of
                (True, Nothing) -> [FulfilProblemNoChangesDate name]
                _ -> []
              fileDiffs = [(file, shownDiff file contents) | changes <- recorded, (file, contents) <- zip (changesRecordFiles (recordedChangesRecord changes)) (recordedChangesDiffs changes)]
              unshown = [changedFilePath file | (file, Nothing) <- fileDiffs]
              diffs = [diff | (_, Just diff) <- fileDiffs]
              owesDiff = owes (ObligationShown ShownChangesDiff)
              diffProblems = case (owesDiff, unshown) of
                (True, _ : _) -> [FulfilProblemDiffUnshown name unshown]
                _ -> []
           in case dateProblems ++ diffProblems of
                [] ->
                  Right
                    ( Just
                        Changes
                          { changesDate = if dated then date else Nothing,
                            changesFiles = if owes (ObligationShown ShownChangedFiles) then Just (Set.toAscList (Set.fromList (map renderChangedPath (concatMap changedPaths records)))) else Nothing,
                            changesDiff = if owesDiff then Just (Text.concat diffs) else Nothing,
                            changesSummary = if owes (ObligationShown ShownChangesSummary) then Just (Text.intercalate "\n" (map summariseChanges records)) else Nothing
                          }
                    )
                problems -> Left problems

-- | The diff a record holds of a file, where it shows how the file changed
-- and can be shown faithfully.
shownDiff :: ChangedFile -> SB.ByteString -> Maybe Text
shownDiff file contents =
  case (showsHow (changedFileContents file), TE.decodeUtf8' contents) of
    (True, Right diff) -> Just diff
    _ -> Nothing

-- | Whether the diff a record holds of a file shows how the file changed,
-- by how the record says its contents did.
-- Its diff shows how its mode changed whatever its contents did.
showsHow :: ContentsChange -> Bool
showsHow = \case
  ContentsChangeNone -> True
  ContentsChangeDiffed -> True
  ContentsChangeIncomparable -> False

-- | The paths of the files a record lists.
changedPaths :: ChangesRecord -> [ChangedPath]
changedPaths = map changedFilePath . changesRecordFiles

-- | The files a record says the build changed without a patch, or every file
-- it lists where the record does not say which those are.
editedFiles :: RecordedChanges -> [ChangedPath]
editedFiles recorded =
  let record = recordedChangesRecord recorded
   in fromMaybe (changedPaths record) (changesRecordEditedFiles record)

-- | The diffs a record holds of the files a build changed without a patch,
-- each in turn, where each shows how its file changed and can be shown
-- faithfully, so that the source it was built from follows from its src, its
-- patches and the record, but for the hashes of store paths that the record
-- replaces; or else the files whose diffs do not.
editsDiff :: RecordedChanges -> Either [ChangedPath] Text
editsDiff recorded =
  let shown =
        [ (changedFilePath file, shownDiff file contents)
        | (file, contents) <- zip (changesRecordFiles (recordedChangesRecord recorded)) (recordedChangesDiffs recorded),
          changedFilePath file `elem` editedFiles recorded
        ]
   in case [path | (path, Nothing) <- shown] of
        [] -> Right (Text.concat [diff | (_, Just diff) <- shown])
        unshown -> Left unshown

-- | A brief summary of the changes a record lists: the patches applied, and
-- the files edited without a patch, or every file changed where the record
-- does not say which were edited.
summariseChanges :: ChangesRecord -> Text
summariseChanges record =
  let listed :: [Text] -> String
      listed = intercalate ", " . map Text.unpack
      patched = case changesRecordPatches record of
        Just patches@(_ : _) -> [concat ["Patched with ", listed patches, "."]]
        Just [] -> []
        Nothing -> []
      edited = case changesRecordEditedFiles record of
        Just [] -> []
        Just files -> [concat ["Edited without a patch: ", listed (map renderChangedPath files), "."]]
        Nothing -> [concat ["Changed: ", listed (map renderChangedPath (changedPaths record)), "."]]
   in Text.pack (unwords (patched ++ edited))

-- | Whether a part has a notice of its own to hold that of code it vendors.
data PartNotice
  = -- | It has one, or finding it failed, which is then the problem to report.
    PartNoticeFound
  | PartNoticeNone
  deriving (Eq)

-- | The notice of code a part vendors, from the files and texts its
-- fulfilment names, a blank line apart as a part's license files are.
-- Where that says the notice is among the part's own license files, the part
-- must have a notice.
vendoredPart :: FulfilInputs -> PartName -> SourceFiles -> PartNotice -> VendoredFulfilment -> OwedVendored -> Either [FulfilProblem] VendoredPart
vendoredPart inputs name source partNotice vendoredFulfilment code =
  let part = owedVendoredName code
      fileContents :: Path Rel File -> Either FulfilProblem Text
      fileContents file = case Map.lookup file (sourceFilesNamed source) of
        Nothing -> Left (FulfilProblemVendoredFileMissing name part file)
        Just contents -> decodeFile name (Text.pack (fromRelFile file)) contents
      licenseTexts = map fileContents (vendoredFulfilmentLicenseFiles vendoredFulfilment)
      noticeTexts =
        [ fileContents file >>= maybe (Left (FulfilProblemNoNoticeComment name part file)) Right . noticeComment
        | file <- vendoredFulfilmentNoticeFiles vendoredFulfilment
        ]
      spdxTexts =
        [ case Map.lookup license (fulfilInputsSpdxTexts inputs) of
            Nothing -> Left (FulfilProblemUnknownSpdxText name part license)
            Just contents -> decodeFile name (renderLicenseName license) contents
        | license <- vendoredFulfilmentSpdxTexts vendoredFulfilment
        ]
      givenTexts =
        [ case Map.lookup file (fulfilInputsTexts inputs) of
            Nothing -> Left (FulfilProblemTextMissing name file)
            Just contents -> decodeFile name (unStorePath file) contents
        | file <- vendoredFulfilmentTexts vendoredFulfilment
        ]
      inPart = vendoredFulfilmentInPartLicenseFiles vendoredFulfilment == VendoredNoticeInPartLicenseFiles
   in case partitionEithers (concat [licenseTexts, noticeTexts, spdxTexts, givenTexts]) of
        ([], texts)
          | inPart && partNotice == PartNoticeNone -> Left [FulfilProblemNoPartTextForVendored name part]
          | null texts && not inPart && owesNotice (owedVendoredOwedTo code) -> Left [FulfilProblemNoVendoredNotice name part]
          | otherwise ->
              Right
                VendoredPart
                  { vendoredPartName = part,
                    vendoredPartLicenses = owedVendoredLicenses code,
                    vendoredPartText = case texts of
                      [] -> Nothing
                      text : rest -> Just (blankLineApart (text :| rest))
                  }
        (problems, _) -> Left problems

-- | Every comment of a C source that is about its copyright, block comments
-- first and then runs of line comments, a line apart.
-- Every one rather than the first, because a source can hold the code of
-- several holders, each with its notice, such as the HP and SGI notices
-- after the FSF's in libstdc++.
noticeComment :: Text -> Maybe Text
noticeComment contents =
  let isAboutCopyright :: Text -> Bool
      isAboutCopyright comment =
        let lower = Text.toLower comment
         in any (`Text.isInfixOf` lower) ["copyright", "public domain"]
      blockComments :: Text -> [Text]
      blockComments rest =
        let (_, start) = Text.breakOn "/*" rest
            (body, end) = Text.breakOn "*/" start
         in if Text.null end
              then []
              else Text.concat [body, "*/"] : blockComments (Text.drop 2 end)
      isLineComment :: Text -> Bool
      isLineComment = ("//" `Text.isPrefixOf`)
      lineCommentRuns :: [Text] -> [Text]
      lineCommentRuns sourceLines =
        [ Text.unlines (NE.toList run)
        | run <- NE.groupWith isLineComment sourceLines,
          isLineComment (NE.head run)
        ]
   in case filter isAboutCopyright (blockComments contents ++ lineCommentRuns (map Text.stripStart (Text.lines contents))) of
        [] -> Nothing
        comments -> Just (Text.intercalate "\n" comments)

-- | Whether a fulfilment must choose a part's license files even where its
-- source holds only one.
data LicenseFilesChoice
  = -- | Its licenses are several, or were overridden, so one file cannot be
    -- assumed to be the notice of all of them.
    LicenseFilesChoiceAlways
  | LicenseFilesChoiceIfSeveral
  deriving (Eq)

-- | The notice in a source's license files, given the files at its root and
-- those below it that a fulfilment chose, by their paths inside it, and which
-- files it chose, if any, and excluded.
-- Several files are shown one after the other, a blank line apart.
-- Files that differ only in their whitespace and digits, such as one license
-- twice with different copyright years, count as one.
-- Every other license file at the root must be chosen or excluded, so that one
-- that appears in a later version is not left out unseen; one below it counts
-- only where it is chosen, and makes the choice needed.
licenseText :: PartName -> LicenseFilesChoice -> Maybe [Text] -> [Text] -> [(Text, SB.ByteString)] -> Either [FulfilProblem] (Maybe Text)
licenseText name choice chosenFiles excluded sourceFiles =
  let candidateFiles = candidateLicenseFiles excluded sourceFiles
      candidates = map fst candidateFiles
      textOf :: [(Text, SB.ByteString)] -> Either [FulfilProblem] (Maybe Text)
      textOf files =
        case partitionEithers [decodeFile name file contents | (file, contents) <- files] of
          ([], []) -> Right Nothing
          ([], text : texts) -> Right (Just (blankLineApart (text :| texts)))
          (problems, _) -> Left problems
   in case chosenFiles of
        Nothing -> case (choice, nubOrdOn (essence . snd) candidateFiles) of
          (_, []) -> Right Nothing
          (LicenseFilesChoiceAlways, _ : _) -> Left [FulfilProblemChoiceNeeded name candidates]
          (LicenseFilesChoiceIfSeveral, [file]) -> textOf [file]
          (LicenseFilesChoiceIfSeveral, _ : _ : _) -> Left [FulfilProblemAmbiguous name candidates]
        Just chosen
          | choiceUnneeded choice chosen excluded sourceFiles -> Left [FulfilProblemChoiceUnneeded name]
          | otherwise ->
              let (missing, found) = partitionEithers [maybe (Left (FulfilProblemChoiceMissing name file candidates)) (Right . (,) file) (lookup file sourceFiles) | file <- chosen]
                  chosenEssences = Set.fromList (map (essence . snd) found)
                  unchosen =
                    [ FulfilProblemUnchosen name file
                    | (file, contents) <- candidateFiles,
                      essence contents `Set.notMember` chosenEssences
                    ]
               in case unchosen ++ missing of
                    [] -> textOf found
                    problems -> Left problems

-- | Whether a choice of license files changes nothing: one file can be
-- assumed to be the notice, the root of the source holds at most one license
-- file up to its whitespace and digits, the choice is of such files alone,
-- and nothing at the root is excluded.
-- A chosen file that is not there makes the choice needed, so that a
-- misspelt one is reported as missing rather than as a choice that can go.
choiceUnneeded :: LicenseFilesChoice -> [Text] -> [Text] -> [(Text, SB.ByteString)] -> Bool
choiceUnneeded choice chosen excluded sourceFiles =
  let rootFiles = [(file, contents) | (file, contents) <- sourceFiles, not (isBelowRoot file)]
      licenseFiles = filter (isLicenseFile . fst) rootFiles
   in choice == LicenseFilesChoiceIfSeveral
        && length (nubOrdOn (essence . snd) licenseFiles) <= 1
        && all (`elem` map fst licenseFiles) chosen
        && not (any (`elem` map fst rootFiles) excluded)

-- | The license files at the root of a source that are not excluded, with
-- their contents.
candidateLicenseFiles :: [Text] -> [(Text, SB.ByteString)] -> [(Text, SB.ByteString)]
candidateLicenseFiles excluded sourceFiles = [(file, contents) | (file, contents) <- sourceFiles, not (isBelowRoot file), isLicenseFile file, file `notElem` excluded]

-- | Texts one after the other, with a blank line between each and the next,
-- so that a reader can tell where one license file ends and the next begins.
blankLineApart :: NonEmpty Text -> Text
blankLineApart (text :| rest) = case rest of
  [] -> text
  next : more -> Text.concat [text, if "\n" `Text.isSuffixOf` text then "\n" else "\n\n", blankLineApart (next :| more)]

-- | What is left of a license file without its whitespace and digits.
essence :: SB.ByteString -> Text
essence = Text.filter (\c -> not (isSpace c || isDigit c)) . TE.decodeUtf8Lenient

-- | Whether a file at the root of a source is a license file: any whose name
-- speaks of a license, a copyright or a notice, but for sources and scripts
-- named like one.
-- It errs towards counting a file, because one counted in vain makes the
-- build fail until it is excluded, and one missed is left out unseen.
isLicenseFile :: Text -> Bool
isLicenseFile file =
  let upper = map toUpper (Text.unpack file)
   in any (`isInfixOf` upper) ["LICEN", "COPYING", "COPYRIGHT", "NOTICE"]
        && not (any (`isSuffixOf` upper) [".C", ".H", ".PL", ".PM", ".SH", ".IN", ".AM", ".NIX", ".PY", ".JS", ".TS", ".RS", ".GO", ".HS", ".RB", ".JAVA", ".CABAL"])

-- [check:tag BelowRoot] The nix extraction of license files a fulfilment
-- names below the root of a source uses this same rule, so keep the two in
-- step.

-- | Whether a file of a source, by its path inside it, is below its root.
isBelowRoot :: Text -> Bool
isBelowRoot = Text.isInfixOf "/"

owesAnything :: OwedPart -> Bool
owesAnything part = owesNotice (owedPartOwedTo part) || owesSource part || any (owesNotice . owedVendoredOwedTo) (owedPartVendored part) || owesChanges part

-- | Whether any audience is owed anything of the changes made to a part, for
-- itself or for code it vendors, since changes to the part are changes to
-- that code too.
owesChanges :: OwedPart -> Bool
owesChanges part = any (any (any aboutChanges)) (owedPartOwedTo part : map owedVendoredOwedTo (owedPartVendored part))

-- | Whether an obligation is to show something of the changes made.
aboutChanges :: Obligation -> Bool
aboutChanges = \case
  ObligationShown shown -> case shown of
    ShownNotice -> False
    ShownChangesMarked -> True
    ShownChangesDated -> True
    ShownChangedFiles -> True
    ShownChangesDiff -> True
    ShownChangesSummary -> True
  ObligationSourced _ -> False
  ObligationOfProgram _ -> False
  ObligationAttested _ -> False

-- | Whether any audience is owed a notice.
owesNotice :: Map AudienceName [Obligation] -> Bool
owesNotice = any (ObligationShown ShownNotice `elem`)

-- | Whether a part owes its source to any audience, for itself or for the
-- code of others it holds, which comes along with it.
owesSource :: OwedPart -> Bool
owesSource part = any (any (any ((== SourceMeets) . metBySource))) (owedPartOwedTo part : map owedVendoredOwedTo (owedPartVendored part))

-- | The user's fulfilments that match no part owing anything any more, and
-- the vendored entries of the rest that match no code those parts vendor.
-- Those of an act's own entries are about the parts that act lists alone,
-- and are named with the act.
staleFulfilmentProblems :: Obligations -> Fulfilments -> [FulfilProblem]
staleFulfilmentProblems obligations fulfilments =
  let owing = filter owesAnything (unObligations obligations)
   in concat
        [ staleEntryProblems (fulfilmentsParts fulfilments) owing,
          overriddenEntryProblems fulfilments owing,
          [ FulfilProblemInActParts act problem
          | (act, entries) <- Map.toList (fulfilmentsActs fulfilments),
            problem <- staleEntryProblems entries [part | part <- owing, act `elem` owedPartActs part]
          ]
        ]

-- | The fulfilments in parts that some of the given parts take, where the
-- own entry of every act that lists each of those parts says instead all
-- that the fulfilment says.
overriddenEntryProblems :: Fulfilments -> [OwedPart] -> [FulfilProblem]
overriddenEntryProblems fulfilments parts =
  let entries = fulfilmentsParts fulfilments
   in [ FulfilProblemOverriddenInActs key
      | (key, entry) <- Map.toList entries,
        let taking = [part | part <- parts, keyOf entries part == Just key],
        not (null taking),
        not (fulfilmentSaysInstead emptyFulfilment entry),
        all (\part -> not (null (owedPartActs part)) && all ((`fulfilmentSaysInstead` entry) . snd) (ownEntriesOf fulfilments part)) taking
      ]

-- [check:ref FulfilmentAspects]

-- | Whether one fulfilment of a part says every thing another says of it, so
-- that over it, nothing the other says is in effect.
fulfilmentSaysInstead :: Fulfilment -> Fulfilment -> Bool
fulfilmentSaysInstead over under = all (\says -> not (says under) || says over) [saysNotice, isJust . fulfilmentSources, not . Map.null . fulfilmentVendored]

-- | The key of the given fulfilment a part takes: that of its name and
-- version, or else that of its name, where that covers its version.
keyOf :: Map Text Fulfilment -> OwedPart -> Maybe Text
keyOf entries part =
  let versioned = versionedKey (owedPartName part) (owedPartVersion part)
   in if Map.member versioned entries
        then Just versioned
        else unPartName (owedPartName part) <$ mfilter (aboutVersion (owedPartVersion part)) (Map.lookup (unPartName (owedPartName part)) entries)

-- | The given fulfilments that match none of the given parts, and the
-- vendored entries of the rest that match no code those parts vendor.
staleEntryProblems :: Map Text Fulfilment -> [OwedPart] -> [FulfilProblem]
staleEntryProblems entries parts =
  let -- Several parts can take one fulfilment, so a vendored entry is stale
      -- only where none of them vendors that code.
      vendoredByKey :: Map Text (Set Text)
      vendoredByKey =
        Map.fromListWith
          Set.union
          [ (key, Set.fromList (map owedVendoredName (owedPartVendored part)))
          | part <- parts,
            Just key <- [keyOf entries part]
          ]
   in concat
        [ case Map.lookup name vendoredByKey of
            Nothing -> [FulfilProblemStale name]
            Just vendoredNames -> [FulfilProblemStaleVendored name vendored | vendored <- Map.keys (fulfilmentVendored fulfilment), not (Set.member vendored vendoredNames)]
        | (name, fulfilment) <- Map.toList entries
        ]

data FulfilProblem
  = FulfilProblemTextMissing !PartName !StorePath
  | FulfilProblemNoSource !Section !PartName
  | FulfilProblemVendoredFileMissing !PartName !Text !(Path Rel File)
  | FulfilProblemNoNoticeComment !PartName !Text !(Path Rel File)
  | FulfilProblemUnknownSpdxText !PartName !Text !LicenseName
  | FulfilProblemAmbiguous !PartName ![Text]
  | FulfilProblemChoiceUnneeded !PartName
  | FulfilProblemChoiceMissing !PartName !Text ![Text]
  | FulfilProblemStale !Text
  | -- | The own entry of each act that lists every part a fulfilment in parts
    -- matches says instead all that it says.
    FulfilProblemOverriddenInActs !Text
  | FulfilProblemStaleVendored !Text !Text
  | FulfilProblemNoNotice !PartName
  | FulfilProblemNoVendoredNotice !PartName !Text
  | FulfilProblemNoPartTextForVendored !PartName !Text
  | FulfilProblemNotUtf8 !PartName !Text
  | FulfilProblemChoiceNeeded !PartName ![Text]
  | FulfilProblemUnchosen !PartName !Text
  | FulfilProblemExcludedMissing !PartName !Text
  | FulfilProblemSourcesAssumed !PartName
  | FulfilProblemSourcesUnneeded !PartName
  | -- | A source a part owes, by its name, that no one says where to fetch
    -- from.
    FulfilProblemNoOrigin !PartName !SourceName
  | FulfilProblemOriginKnown !PartName !SourceName
  | -- | Where an entry says a source the part does not have can be fetched
    -- from, by its name, and the names of those it has.
    FulfilProblemOriginOfNoSource !PartName !SourceName ![SourceName]
  | FulfilProblemChangesUnrecorded !PartName
  | FulfilProblemNoChangesDate !PartName
  | -- | The files a build edited without a patch whose diffs cannot show
    -- how.
    FulfilProblemEditsUnshown !PartName ![ChangedPath]
  | FulfilProblemDiffUnshown !PartName ![ChangedPath]
  | -- | The acts that list a part, whose own entries say differently how
    -- what it owes is met.
    FulfilProblemActsDiffer !PartName ![ActName]
  | -- | A problem with an act's own entry of a part, by the act's name.
    FulfilProblemInActParts !ActName !FulfilProblem
  deriving (Show, Eq)

-- [check:ref GoldenFulfilProblems]
{-# ANN renderFulfilProblem ("DisableMutations" :: String) #-}
renderFulfilProblem :: FulfilProblem -> String
renderFulfilProblem = \case
  FulfilProblemTextMissing name file ->
    unwords [concat [Text.unpack (unPartName name), ":"], "its notice is given as", Text.unpack (unStorePath file), "which could not be read."]
  FulfilProblemNoSource use name ->
    unwords [concat [Text.unpack (unPartName name), ":"], "it is a", Text.unpack (renderSection use), "part whose source is owed, but nixpkgs names none for a licenses page to point at, so give its sources in its entry."]
  FulfilProblemVendoredFileMissing name part file ->
    unwords [concat [Text.unpack (unPartName name), ":"], "the notice of", Text.unpack part, "is said to be in", fromRelFile file, "which its source does not hold."]
  FulfilProblemNoNoticeComment name part file ->
    unwords [concat [Text.unpack (unPartName name), ":"], "the notice of", Text.unpack part, "is said to be in a comment of", fromRelFile file, "about its copyright, which has none."]
  FulfilProblemUnknownSpdxText name part license ->
    unwords [concat [Text.unpack (unPartName name), ":"], "the notice of", Text.unpack part, "takes the standard text of", Text.unpack (renderLicenseName license), "which has none."]
  FulfilProblemAmbiguous name candidates ->
    unwords [concat [Text.unpack (unPartName name), ":"], "its source holds several different license files, so choose which make its notice in its entry's licenseFiles:", unwords (map Text.unpack candidates)]
  FulfilProblemChoiceUnneeded name ->
    unwords [concat [Text.unpack (unPartName name), ":"], "license files are chosen, but its source holds at most one, so the choice can go."]
  FulfilProblemChoiceMissing name file candidates ->
    unwords [concat [Text.unpack (unPartName name), ":"], "the chosen license file", Text.unpack file, "is not in its source; the license files at its root are:", unwords (map Text.unpack candidates)]
  FulfilProblemStale name ->
    unwords [concat [Text.unpack name, ":"], "its entry says how what it owes is met, but it owes nothing any more, so that can go."]
  FulfilProblemOverriddenInActs name ->
    unwords [concat [Text.unpack name, ":"], "the own entry of each act that lists it says instead all that its entry in parts says of how what it owes is met, so its entry in parts can go."]
  FulfilProblemStaleVendored name part ->
    unwords [concat [Text.unpack name, ":"], "its entry says where the notice of", Text.unpack part, "is, but it vendors no such code any more, so that can go."]
  FulfilProblemNoNotice name ->
    unwords [concat [Text.unpack (unPartName name), ":"], "its licenses ask for its notice to be shown, but no license file at the root of its source makes its notice, so give its notice as a text in its entry, or override its obligations if none is owed."]
  FulfilProblemNoVendoredNotice name part ->
    unwords [concat [Text.unpack (unPartName name), ":"], "the licenses of", Text.unpack part, "ask for its notice to be shown, so say in its entry's vendored where that is, or that it is in the license files of the part with inPartLicenseFiles."]
  FulfilProblemNoPartTextForVendored name part ->
    unwords [concat [Text.unpack (unPartName name), ":"], "the notice of", Text.unpack part, "is said to be among its license files, but it has none."]
  FulfilProblemNotUtf8 name file ->
    unwords [concat [Text.unpack (unPartName name), ":"], Text.unpack file, "is not UTF-8, so its text cannot be shown faithfully; give its notice as a text in its entry."]
  FulfilProblemChoiceNeeded name candidates ->
    unwords [concat [Text.unpack (unPartName name), ":"], "it is under several licenses, or licenses that were overridden, so no one license file can be assumed to be the notice of them all; choose which make it in its entry's licenseFiles:", unwords (map Text.unpack candidates)]
  FulfilProblemUnchosen name file ->
    unwords [concat [Text.unpack (unPartName name), ":"], "its source holds the license file", Text.unpack file, "which its entry neither chooses nor excludes, so do one or the other."]
  FulfilProblemExcludedMissing name file ->
    unwords [concat [Text.unpack (unPartName name), ":"], "its entry excludes the license file", Text.unpack file, "which the root of its source does not hold any more, so that can go."]
  FulfilProblemSourcesAssumed name ->
    unwords [concat [Text.unpack (unPartName name), ":"], "its entry's sources give no paths, only why what nixpkgs builds it from is all of its source, which licensure takes for granted because nixpkgs bootstraps itself from source, so they can go."]
  FulfilProblemSourcesUnneeded name ->
    unwords [concat [Text.unpack (unPartName name), ":"], "its entry gives its sources, but it does not owe them, so they can go."]
  FulfilProblemNoOrigin name source ->
    unwords [concat [Text.unpack (unPartName name), ":"], "its source", Text.unpack (unSourceName source), "is owed, but licensure knows of no place it can be fetched from, so a licenses page could only name it; say where it can be fetched from in its entry's sources.origins, as", concat ["\"", Text.unpack (unSourceName source), "\","], "or, for a file of nixpkgs, give the revision of nixpkgs as nixpkgsRevision."]
  FulfilProblemOriginKnown name source ->
    unwords [concat [Text.unpack (unPartName name), ":"], "its entry says where its source", Text.unpack (unSourceName source), "can be fetched from, but licensure knows that already, so that can go."]
  FulfilProblemOriginOfNoSource name source sources ->
    unwords [concat [Text.unpack (unPartName name), ":"], "its entry says where", Text.unpack (unSourceName source), "can be fetched from, but it has no source of that name, so that can go; its sources are:", unwords (map (Text.unpack . unSourceName) sources)]
  FulfilProblemChangesUnrecorded name ->
    unwords [concat [Text.unpack (unPartName name), ":"], "its licenses ask what was changed in it, but no record of how its source was changed before it was built was read, so that cannot be said."]
  FulfilProblemNoChangesDate name ->
    unwords [concat [Text.unpack (unPartName name), ":"], "its licenses ask for the date of the changes made to it, so give the date by which they were made, such as that of the revision of nixpkgs it is built from, as modificationDate."]
  FulfilProblemEditsUnshown name files ->
    unwords [concat [Text.unpack (unPartName name), ":"], "its source is owed, and its build edits it without a patch in a way that its record of changes cannot show, such as a binary file or one that is not UTF-8, so its src, its patches and those edits are not all of it; give its sources in its entry's sources.paths. The files it edits so are:", unwords (map (Text.unpack . renderChangedPath) files)]
  FulfilProblemDiffUnshown name files ->
    unwords [concat [Text.unpack (unPartName name), ":"], "its licenses ask how its files were changed, but the record of its changes cannot show that of these, such as a binary file or one that is not UTF-8, so change its build so that it changes them in a way a unified diff can show, or not at all:", unwords (map (Text.unpack . renderChangedPath) files)]
  FulfilProblemActsDiffer name acts ->
    unwords [concat [Text.unpack (unPartName name), ":"], "the acts that list it,", concat [intercalate ", " (map (Text.unpack . unActName) acts), ","], "say differently in their own entries how what it owes is met, which one entry of a licenses page could not show; say it alike in each, or in its entry in parts."]
  FulfilProblemInActParts act problem ->
    unwords [concat ["acts.", Text.unpack (unActName act), ".parts:"], renderFulfilProblem problem]
