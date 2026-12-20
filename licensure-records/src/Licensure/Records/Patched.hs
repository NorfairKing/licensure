{-# LANGUAGE LambdaCase #-}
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
    replacedDiff,
    linkTarget,
    describePath,
    EmptyFileChange (..),
    emptyFileDiff,
    modeHeader,
    diffFiles,
    Compared (..),
    comparedFile,
  )
where

import Control.Exception (throwIO)
import Control.Monad ((>=>))
import qualified Data.ByteString as SB
import qualified Data.ByteString.Lazy as LB
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TE
import Licensure.Records
import Licensure.Records.Diff
import Licensure.Records.Failure
import Licensure.Records.FileName
import Licensure.Records.Fingerprint (Fingerprint, executableOf)
import Licensure.Records.Store (StoreDir, withoutStoreHashes)
import Path.IO (forgivingAbsence)
import System.Exit (ExitCode (..))
import qualified System.Posix.Files.ByteString as Files
import System.Process.Typed (proc, readProcess)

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
changedFileOf :: StoreDir -> Text -> Maybe String -> Maybe String -> IO (ChangedFile, SB.ByteString)
changedFileOf storeDir file pristinePath patchedPath = do
  pristineLink <- maybe (pure Nothing) linkTarget pristinePath
  patchedLink <- maybe (pure Nothing) linkTarget patchedPath
  let describeSide :: Maybe String -> Maybe SB.ByteString -> IO (Maybe DiffLines)
      describeSide side link = maybe (pure Nothing) (`describePath` link) side
  (changed, diff) <-
    if isJust pristineLink || isJust patchedLink
      then do
        replaced <- replacedDiff file <$> describeSide pristinePath pristineLink <*> describeSide patchedPath patchedLink
        pure
          ( ChangedFile
              { changedFilePath = file,
                changedFileContents = ContentsChangeDiffed,
                changedFileMode = ModeChangeNone
              },
            replaced
          )
      else diffFiles file pristinePath patchedPath
  pure (changed, withoutStoreHashes storeDir diff)

-- | A unified diff of a path, as one hunk that takes away every line of what
-- it was and adds every line of what it is, for what diff cannot compare,
-- such as a symbolic link, given what it was and is where it was and is
-- there.
replacedDiff :: Text -> Maybe DiffLines -> Maybe DiffLines -> SB.ByteString
replacedDiff path before after =
  wholeDiff
    DiffSide
      { diffSideLabel = sideLabel "a/" path before,
        diffSideLines = fromMaybe noLines before
      }
    DiffSide
      { diffSideLabel = sideLabel "b/" path after,
        diffSideLines = fromMaybe noLines after
      }

-- | How the header of a diff names one side of a path, given the prefix of
-- that side, a/ or b/, and what is on that side: as /dev/null where the path
-- is not there, as git names it.
sideLabel :: Text -> Text -> Maybe a -> Text
sideLabel prefix path = maybe "/dev/null" (const (Text.concat [prefix, path]))

-- | Where a path is a symbolic link to, if it is one.
linkTarget :: String -> IO (Maybe SB.ByteString)
linkTarget path = do
  raw <- rawFilePath path
  status <- forgivingAbsence (Files.getSymbolicLinkStatus raw)
  case status of
    Just found | Files.isSymbolicLink found -> Just <$> Files.readSymbolicLink raw
    _ -> pure Nothing

-- | The lines of a path, as a diff of it shows them: a symbolic link by where
-- it is to, and a file by its lines, or Nothing where the path is not there.
describePath :: String -> Maybe SB.ByteString -> IO (Maybe DiffLines)
describePath path = \case
  Just target ->
    pure
      ( Just
          DiffLines
            { diffLinesLines = [SB.concat ["symbolic link to ", target]],
              diffLinesFinalNewline = FinalNewlinePresent
            }
      )
  Nothing -> fmap diffLines <$> forgivingAbsence (SB.readFile path)

-- | Whether the build created a file that is empty, or removed one that was.
data EmptyFileChange
  = EmptyFileChangeCreated
  | EmptyFileChangeRemoved

-- | The diff of an empty file the build creates or removes.
emptyFileDiff :: Text -> EmptyFileChange -> SB.ByteString
emptyFileDiff path = \case
  EmptyFileChangeCreated -> diffHeader "/dev/null" (Text.concat ["b/", path])
  EmptyFileChangeRemoved -> diffHeader (Text.concat ["a/", path]) "/dev/null"

-- | The lines git writes ahead of the diff of a file's contents to say how
-- its mode changed, which diff does not say, or none where that is not
-- recorded.
modeHeader :: Text -> ModeChange -> SB.ByteString
modeHeader path change =
  let mode :: Executable -> String
      mode = \case
        ExecutableAllowed -> "100755"
        ExecutableForbidden -> "100644"
      header :: [String] -> SB.ByteString
      header modeLines =
        TE.encodeUtf8 (Text.pack (unlines (unwords ["diff --git", concat ["a/", Text.unpack path], concat ["b/", Text.unpack path]] : modeLines)))
   in case change of
        ModeChangeNone -> SB.empty
        ModeChangeSwitched before after -> header [unwords ["old mode", mode before], unwords ["new mode", mode after]]
        ModeChangeCreated after -> header [unwords ["new file mode", mode after]]
        ModeChangeRemoved before -> header [unwords ["deleted file mode", mode before]]

-- | How a file that differs as it was and as the build left it changed, and
-- its diff, given its path and the paths of it before and after, on each side
-- where it is there, neither of which is a symbolic link.
-- diff reads a side where it is not there as /dev/null, which is empty.
diffFiles :: Text -> Maybe String -> Maybe String -> IO (ChangedFile, SB.ByteString)
diffFiles path pristinePath patchedPath = do
  pristine <- traverse (rawFilePath >=> Files.getSymbolicLinkStatus) pristinePath
  patched <- traverse (rawFilePath >=> Files.getSymbolicLinkStatus) patchedPath
  (exitCode, out, err) <-
    readProcess
      ( proc
          "diff"
          [ "-uN",
            "--no-dereference",
            "--label",
            Text.unpack (sideLabel "a/" path pristine),
            "--label",
            Text.unpack (sideLabel "b/" path patched),
            fromMaybe "/dev/null" pristinePath,
            fromMaybe "/dev/null" patchedPath
          ]
      )
  case exitCode of
    ExitFailure status | status > 1 -> throwIO (RecordsFailure (unwords ["licensure-records: diff could not compare", Text.unpack path, "as it was and as the build left it:", show err]))
    _ -> do
      let compared =
            Compared
              { comparedBefore = executableOf <$> pristine,
                comparedAfter = executableOf <$> patched,
                comparedDiff = LB.toStrict out
              }
      case comparedFile path compared of
        Just changed -> pure changed
        Nothing -> throwIO (RecordsFailure (unwords ["licensure-records: diff found no difference in", Text.unpack path, "as it was and as the build left it, though its fingerprints differ."]))

-- | What diff -uN printed of a file as it was and as the build left it, with
-- the mode of each side where the file is there.
data Compared = Compared
  { comparedBefore :: !(Maybe Executable),
    comparedAfter :: !(Maybe Executable),
    comparedDiff :: !SB.ByteString
  }

-- | How a file changed, and its diff, from what diff -uN printed of it, or
-- Nothing where nothing of it changed.
-- diff compares contents alone, so how the mode of the file changed, which
-- the patch phase may change with or without its contents, is written as git
-- writes it ahead of what diff prints.
-- What diff prints shows how the contents changed only where it is a unified
-- diff: of a binary file, it says only that they differ.
comparedFile :: Text -> Compared -> Maybe (ChangedFile, SB.ByteString)
comparedFile path compared =
  let out = comparedDiff compared
      before = comparedBefore compared
      after = comparedAfter compared
      mode = case (before, after) of
        (Just beforeMode, Just afterMode)
          | beforeMode /= afterMode -> ModeChangeSwitched beforeMode afterMode
          | otherwise -> ModeChangeNone
        (Nothing, Just afterMode) -> ModeChangeCreated afterMode
        (Just beforeMode, Nothing) -> ModeChangeRemoved beforeMode
        (Nothing, Nothing) -> ModeChangeNone
      -- With -N, diff treats a missing file as empty, so it prints nothing
      -- for an empty file the patch phase creates or removes.
      contents = case (SB.null out, before, after) of
        (True, Just _, Just _) -> Nothing
        (True, Just _, Nothing) -> Just (ContentsChangeDiffed, emptyFileDiff path EmptyFileChangeRemoved)
        (True, Nothing, _) -> Just (ContentsChangeDiffed, emptyFileDiff path EmptyFileChangeCreated)
        (False, _, _)
          | "--- " `SB.isPrefixOf` out -> Just (ContentsChangeDiffed, out)
          | otherwise -> Just (ContentsChangeIncomparable, out)
      changedFile :: ContentsChange -> ChangedFile
      changedFile change =
        ChangedFile
          { changedFilePath = path,
            changedFileContents = change,
            changedFileMode = mode
          }
   in case (contents, mode) of
        (Just (change, diff), _) -> Just (changedFile change, SB.concat [modeHeader path mode, diff])
        (Nothing, ModeChangeNone) -> Nothing
        (Nothing, _) -> Just (changedFile ContentsChangeNone, modeHeader path mode)
