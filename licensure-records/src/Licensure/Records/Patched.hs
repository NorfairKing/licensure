{-# LANGUAGE OverloadedStrings #-}

-- | How the source a package is built from differs from its src as unpacked.
-- Compares fingerprints of the source root right after unpacking and after
-- the patch phase, and, where hooks can be told apart from patches, right
-- before and after the patches.
module Licensure.Records.Patched
  ( Fingerprinted (..),
    AroundPatches (..),
    PatchedFiles (..),
    patchedFiles,
    differingPaths,
    changedFileOf,
    diffFiles,
    Compared (..),
    comparedFile,
  )
where

import Control.Exception (throwIO)
import Control.Monad ((>=>))
import qualified Data.ByteString as SB
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Licensure.Records
import Licensure.Records.Diff
import Licensure.Records.Failure
import Licensure.Records.FileName
import Licensure.Records.Fingerprint (Fingerprint, executableOf)
import Licensure.Records.Store (StoreDir, withoutStoreHashes)
import qualified System.Posix.Files.ByteString as Files

-- | Fingerprints of a source root at several points of the build, each by
-- the path of the file it is of.
data Fingerprinted = Fingerprinted
  { fingerprintedUnpacked :: !(Map Text Fingerprint),
    fingerprintedPatched :: !(Map Text Fingerprint),
    -- | Those around the patches, where both were taken.
    fingerprintedAroundPatches :: !(Maybe AroundPatches)
  }

-- | The fingerprints of a source root right before and right after the
-- patches are applied, which tell the hooks' edits from the patches'.
data AroundPatches = AroundPatches
  { aroundPatchesBefore :: !(Map Text Fingerprint),
    aroundPatchesAfter :: !(Map Text Fingerprint)
  }

-- | The files the patch phase changed.
data PatchedFiles = PatchedFiles
  { -- | Every file that differs, by its path.
    patchedFilesChanged :: ![Text],
    -- | Those of them that the hooks rather than the patches changed, where
    -- that can be told.
    patchedFilesEdited :: !(Maybe [Text])
  }
  deriving (Show, Eq)

-- | The files the patch phase changed in a source.
-- It lists every file that differs, except the .orig backups GNU patch makes
-- when it applies a patch with fuzz, where the fingerprints around the
-- patches tell those from what a hook made.
-- Where possible, it also lists which of those files the hooks changed rather
-- than the patches.
patchedFiles :: Fingerprinted -> PatchedFiles
patchedFiles fingerprinted =
  let unpacked = fingerprintedUnpacked fingerprinted
      patched = fingerprintedPatched fingerprinted
      -- A .orig file next to a file a patch applied to with fuzz: one that
      -- applying the patches created and nothing changed afterwards.
      -- Without the fingerprints around the patches, a hook could have made
      -- it as much as GNU patch, so none is taken for a backup.
      isBackup :: Text -> Bool
      isBackup path = case (Text.stripSuffix ".orig" path, fingerprintedAroundPatches fingerprinted) of
        (Just original, Just around) ->
          let before = aroundPatchesBefore around
              after = aroundPatchesAfter around
           in not (Map.member path unpacked)
                && not (Map.member path before)
                && Map.lookup path after == Map.lookup path patched
                && Map.member original before
        (Just _, Nothing) -> False
        (Nothing, _) -> False
      changedPaths :: Map Text Fingerprint -> Map Text Fingerprint -> [Text]
      changedPaths from to = filter (not . isBackup) (differingPaths from to)
   in PatchedFiles
        { patchedFilesChanged = changedPaths unpacked patched,
          patchedFilesEdited =
            (\around -> Set.toAscList (Set.fromList (concat [changedPaths unpacked (aroundPatchesBefore around), changedPaths (aroundPatchesAfter around) patched])))
              <$> fingerprintedAroundPatches fingerprinted
        }

-- | The paths whose fingerprints differ, in order.
differingPaths :: Map Text Fingerprint -> Map Text Fingerprint -> [Text]
differingPaths from to =
  [ path
  | path <- Set.toAscList (Set.union (Map.keysSet from) (Map.keysSet to)),
    Map.lookup path from /= Map.lookup path to
  ]

-- | How a file that differs before and after changed, and its diff with the
-- hashes of the store paths in it replaced, given its path and the paths of
-- it before and after, on each side where its fingerprints say it is there.
-- A side where it is not there has nothing, though its path can lead to a
-- file through a symbolic link to a directory that took the place of a
-- directory it was or is in.
-- Where either side is a symbolic link, its mode is not recorded.
changedFileOf :: StoreDir -> Text -> Maybe String -> Maybe String -> IO (ChangedFile, SB.ByteString)
changedFileOf storeDir file pristinePath patchedPath = do
  pristineLink <- maybe (pure Nothing) linkTarget pristinePath
  patchedLink <- maybe (pure Nothing) linkTarget patchedPath
  (changed, diff) <-
    if isJust pristineLink || isJust patchedLink
      then do
        diff <- gitDiff file (copyPath <$> pristinePath) (copyPath <$> patchedPath)
        pure
          ( ChangedFile
              { changedFilePath = file,
                changedFileContents = contentsChangeOf (shownIn diff),
                changedFileMode = ModeChangeNone
              },
            diff
          )
      else diffFiles file pristinePath patchedPath
  pure (changed, withoutStoreHashes storeDir diff)

-- | How a file that differs as it was and as the build left it changed, and
-- its diff, given its path and the paths of it before and after, on each side
-- where it is there, neither of which is a symbolic link.
diffFiles :: Text -> Maybe String -> Maybe String -> IO (ChangedFile, SB.ByteString)
diffFiles path pristinePath patchedPath = do
  pristine <- traverse (rawFilePath >=> Files.getSymbolicLinkStatus) pristinePath
  patched <- traverse (rawFilePath >=> Files.getSymbolicLinkStatus) patchedPath
  diff <- gitDiff path (copyPath <$> pristinePath) (copyPath <$> patchedPath)
  let compared =
        Compared
          { comparedBefore = executableOf <$> pristine,
            comparedAfter = executableOf <$> patched,
            comparedDiff = diff
          }
  case comparedFile path compared of
    Just changed -> pure changed
    Nothing -> throwIO (RecordsFailure (unwords ["licensure-records: git diff found no difference in", Text.unpack path, "as it was and as the build left it, though its fingerprints differ."]))

-- | What git diff printed of a file as it was and as the build left it, with
-- the mode of each side where the file is there.
data Compared = Compared
  { comparedBefore :: !(Maybe Executable),
    comparedAfter :: !(Maybe Executable),
    comparedDiff :: !SB.ByteString
  }

-- | How a file changed, and its diff, from what git diff printed of it, or
-- Nothing where nothing of it changed.
-- Of a binary file, git says only that its contents differ.
-- Of an empty file created or removed, it shows no lines, but that is a
-- change of its contents all the same.
-- Swapping the sides in what tells how its contents changed is an equivalent
-- mutant, as that is the same either way round, so that mutation is off here.
{-# ANN comparedFile ("DisableMutation: TupleSwap" :: String) #-}
comparedFile :: Text -> Compared -> Maybe (ChangedFile, SB.ByteString)
comparedFile path compared =
  let diff = comparedDiff compared
      before = comparedBefore compared
      after = comparedAfter compared
      contents = case (shownIn diff, before, after) of
        (ShownBinary, _, _) -> ContentsChangeIncomparable
        (ShownLines, _, _) -> ContentsChangeDiffed
        (ShownNothing, Just _, Just _) -> ContentsChangeNone
        (ShownNothing, _, _) -> ContentsChangeDiffed
   in if SB.null diff
        then Nothing
        else
          Just
            ( ChangedFile
                { changedFilePath = path,
                  changedFileContents = contents,
                  changedFileMode = modeChangeOf before after
                },
              diff
            )

-- | How the mode of a file changed, given it on each side where the file is
-- there.
modeChangeOf :: Maybe Executable -> Maybe Executable -> ModeChange
modeChangeOf before after = case (before, after) of
  (Just beforeMode, Just afterMode)
    | beforeMode /= afterMode -> ModeChangeSwitched beforeMode afterMode
    | otherwise -> ModeChangeNone
  (Nothing, Just afterMode) -> ModeChangeCreated afterMode
  (Just beforeMode, Nothing) -> ModeChangeRemoved beforeMode
  (Nothing, Nothing) -> ModeChangeNone
