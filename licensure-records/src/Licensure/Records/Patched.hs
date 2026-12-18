{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | How the source a package is built from differs from its src as unpacked,
-- from fingerprints of its source root: as unpacking alone leaves it, and as
-- its patch phase does, and where its hooks can be told apart from its
-- patches, before and after those.
module Licensure.Records.Patched
  ( Fingerprinted (..),
    AroundPatches (..),
    patchedRecord,
    replacedDiff,
    linkTarget,
    describePath,
    EmptyFileChange (..),
    emptyFileDiff,
  )
where

import qualified Data.ByteString as SB
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Licensure.Records
import Licensure.Records.Diff
import Licensure.Records.FileName
import Path.IO (forgivingAbsence)
import qualified System.Posix.Files.ByteString as Files

-- | The fingerprints of a source root, each by the path of a file under it:
-- the hash of its contents, or of its target for a symbolic link.
data Fingerprinted = Fingerprinted
  { fingerprintedUnpacked :: !(Map Text Text),
    fingerprintedPatched :: !(Map Text Text),
    -- | Those around the patches, where both were taken.
    fingerprintedAroundPatches :: !(Maybe AroundPatches)
  }

-- | The fingerprints of a source root right before and right after the
-- patches are applied, which tell the hooks' edits from the patches'.
data AroundPatches = AroundPatches
  { aroundPatchesBefore :: !(Map Text Text),
    aroundPatchesAfter :: !(Map Text Text)
  }

-- | The record of how the patch phase changed a source, given the names of
-- the patches applied: every file that differs, but for the backups that GNU
-- patch makes of what it patches with fuzz, and of those the ones its hooks
-- rather than its patches changed, where that can be told.
patchedRecord :: [Text] -> Fingerprinted -> Record
patchedRecord patches fingerprinted =
  let unpacked = fingerprintedUnpacked fingerprinted
      patched = fingerprintedPatched fingerprinted
      -- A file beside one a patch applied to with fuzz, named for it, that
      -- applying the patches made and nothing changed after, or, without the
      -- fingerprints around the patches to tell when, a copy of what unpacking
      -- left it as.
      isBackup :: Text -> Bool
      isBackup path = case Text.stripSuffix ".orig" path of
        Nothing -> False
        Just original ->
          not (Map.member path unpacked)
            && case fingerprintedAroundPatches fingerprinted of
              Just around ->
                let before = aroundPatchesBefore around
                    after = aroundPatchesAfter around
                 in not (Map.member path before)
                      && Map.member path after
                      && Map.lookup path after == Map.lookup path patched
                      && Map.member original before
              Nothing -> Map.lookup original unpacked == Map.lookup path patched
      changed :: Map Text Text -> Map Text Text -> [Text]
      changed from to =
        [ path
        | path <- Set.toAscList (Set.union (Map.keysSet from) (Map.keysSet to)),
          Map.lookup path from /= Map.lookup path to,
          not (isBackup path)
        ]
   in Record
        { recordPatches = Just patches,
          recordFiles = changed unpacked patched,
          recordEditedFiles =
            (\around -> Set.toAscList (Set.fromList (concat [changed unpacked (aroundPatchesBefore around), changed (aroundPatchesAfter around) patched])))
              <$> fingerprintedAroundPatches fingerprinted
        }

-- | A unified diff of a path, as one hunk that takes away every line of what
-- it was and adds every line of what it is, for what diff cannot compare,
-- such as a symbolic link to where it cannot follow.
replacedDiff :: Text -> DiffLines -> DiffLines -> SB.ByteString
replacedDiff path before after =
  wholeDiff
    DiffSide
      { diffSideLabel = Text.concat ["a/", path],
        diffSideLines = before
      }
    DiffSide
      { diffSideLabel = Text.concat ["b/", path],
        diffSideLines = after
      }

-- | Where a path is a symbolic link to, if it is one.
{-# ANN linkTarget ("DisableMutations" :: String) #-}
linkTarget :: String -> IO (Maybe SB.ByteString)
linkTarget path = do
  raw <- rawFilePath path
  status <- forgivingAbsence (Files.getSymbolicLinkStatus raw)
  case status of
    Just found | Files.isSymbolicLink found -> Just <$> Files.readSymbolicLink raw
    _ -> pure Nothing

-- | The lines of a path, as a diff of it shows them: a symbolic link by where
-- it is to, a file by its lines, and nothing by none.
{-# ANN describePath ("DisableMutations" :: String) #-}
describePath :: String -> Maybe SB.ByteString -> IO DiffLines
describePath path = \case
  Just target ->
    pure
      DiffLines
        { diffLinesLines = [SB.concat ["symbolic link to ", target]],
          diffLinesFinalNewline = FinalNewlinePresent
        }
  Nothing -> maybe noLines diffLines <$> forgivingAbsence (SB.readFile path)

-- | Whether the build created a file that is empty, or removed one that was.
data EmptyFileChange
  = EmptyFileChangeCreated
  | EmptyFileChangeRemoved

-- | The diff of a file the build creates or removes empty, which diff shows
-- nothing of, because it takes a file that is not there for an empty one.
emptyFileDiff :: Text -> EmptyFileChange -> SB.ByteString
emptyFileDiff path = \case
  EmptyFileChangeCreated -> diffHeader "/dev/null" (Text.concat ["b/", path])
  EmptyFileChangeRemoved -> diffHeader (Text.concat ["a/", path]) "/dev/null"
