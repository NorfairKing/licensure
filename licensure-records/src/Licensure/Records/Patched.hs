{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | How the source a package is built from differs from its src as unpacked.
-- Compares fingerprints of the source root right after unpacking and after
-- the patch phase, and, where hooks can be told apart from patches, right
-- before and after the patches.
module Licensure.Records.Patched
  ( Fingerprinted (..),
    AroundPatches (..),
    patchedRecord,
    replacedDiff,
    linkTarget,
    describePath,
    EmptyFileChange (..),
    emptyFileDiff,
    Executable (..),
    executableOf,
    modeChangeDiff,
  )
where

import qualified Data.ByteString as SB
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TE
import Licensure.Records
import Licensure.Records.Diff
import Licensure.Records.FileName
import Path.IO (forgivingAbsence)
import qualified System.Posix.Files.ByteString as Files

-- | Fingerprints of a source root at several points of the build, each a map
-- from a file's path to the hash of its contents, or of its target for a
-- symbolic link.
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
-- the patches applied.
-- It lists every file that differs, except the .orig backups GNU patch makes
-- when it applies a patch with fuzz.
-- Where possible, it also lists which of those files the hooks changed rather
-- than the patches.
patchedRecord :: [Text] -> Fingerprinted -> Record
patchedRecord patches fingerprinted =
  let unpacked = fingerprintedUnpacked fingerprinted
      patched = fingerprintedPatched fingerprinted
      -- A .orig file next to a file a patch applied to with fuzz.
      -- With fingerprints around the patches, it is one that applying the
      -- patches created and nothing changed afterwards.
      -- Without them, it is one whose contents equal what unpacking left of
      -- the original.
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
          recordSourceSubdir = Nothing,
          recordEditedFiles =
            (\around -> Set.toAscList (Set.fromList (concat [changed unpacked (aroundPatchesBefore around), changed (aroundPatchesAfter around) patched])))
              <$> fingerprintedAroundPatches fingerprinted
        }

-- | A unified diff of a path, as one hunk that takes away every line of what
-- it was and adds every line of what it is, for what diff cannot compare,
-- such as a symbolic link.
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
linkTarget :: String -> IO (Maybe SB.ByteString)
linkTarget path = do
  raw <- rawFilePath path
  status <- forgivingAbsence (Files.getSymbolicLinkStatus raw)
  case status of
    Just found | Files.isSymbolicLink found -> Just <$> Files.readSymbolicLink raw
    _ -> pure Nothing

-- | The lines of a path, as a diff of it shows them: a symbolic link by where
-- it is to, a file by its lines, and a missing path as no lines.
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

-- | The diff of an empty file the build creates or removes.
emptyFileDiff :: Text -> EmptyFileChange -> SB.ByteString
emptyFileDiff path = \case
  EmptyFileChangeCreated -> diffHeader "/dev/null" (Text.concat ["b/", path])
  EmptyFileChangeRemoved -> diffHeader (Text.concat ["a/", path]) "/dev/null"

-- | Whether a file's owner may execute it.
data Executable
  = ExecutableAllowed
  | ExecutableForbidden
  deriving (Show, Eq)

-- | Whether the owner of a file, as its status says, may execute it.
executableOf :: Files.FileStatus -> Executable
executableOf status =
  if Files.intersectFileModes (Files.fileMode status) Files.ownerExecuteMode == Files.nullFileMode
    then ExecutableForbidden
    else ExecutableAllowed

-- | The diff of a file whose contents the build left as they were but whose
-- owner it allowed or forbade to execute it, as git writes that.
modeChangeDiff :: Text -> Executable -> Executable -> SB.ByteString
modeChangeDiff path before after =
  let mode :: Executable -> String
      mode = \case
        ExecutableAllowed -> "100755"
        ExecutableForbidden -> "100644"
   in TE.encodeUtf8
        ( Text.pack
            ( unlines
                [ unwords ["diff --git", concat ["a/", Text.unpack path], concat ["b/", Text.unpack path]],
                  unwords ["old mode", mode before],
                  unwords ["new mode", mode after]
                ]
            )
        )
