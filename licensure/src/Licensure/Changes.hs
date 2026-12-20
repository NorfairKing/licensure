{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

-- | How stdenv changes the source of a package before building it, as the
-- record that the nix build writes of it says. [ref:Changes]
module Licensure.Changes
  ( ChangesRecord (..),
    ChangedFile (..),
    ContentsChange (..),
  )
where

import Autodocodec
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Validity
import Data.Validity.Text ()
import GHC.Generics (Generic)
import Licensure.SourcePath (ChangedPath)

-- | What changes.json in a record holds.
-- Beside it, the record holds the diff of each file it lists in diffs/<i>,
-- where i is the file's index in that list, counting from 0.
data ChangesRecord = ChangesRecord
  { -- | The names of the patches applied to it, or none where which patches
    -- change what the record is about is not known, as for a boot library of
    -- GHC, whose patches are GHC's.
    changesRecordPatches :: !(Maybe [Text]),
    -- | The files that differ.
    changesRecordFiles :: ![ChangedFile],
    -- | The files that its hooks rather than its patches changed, or none
    -- where which did is not known.
    changesRecordEditedFiles :: !(Maybe [ChangedPath]),
    -- | The directory inside its source that its build builds, where that is
    -- not the root of the source; the files are named from that root.
    changesRecordSourceSubdir :: !(Maybe Text)
  }
  deriving (Show, Eq, Generic)

instance Validity ChangesRecord

-- [check:tag ChangesRecordFormat] licensure-records writes this, with a
-- codec of its own, because it depends on nothing of licensure, so the two
-- must stay in step.
instance HasCodec ChangesRecord where
  codec =
    object "ChangesRecord" $
      ChangesRecord
        <$> optionalFieldOrNull "patches" "The names of the patches applied" .= changesRecordPatches
        <*> requiredField "files" "The files that differ" .= changesRecordFiles
        <*> optionalFieldOrNull "editedFiles" "The files that its hooks changed" .= changesRecordEditedFiles
        <*> optionalFieldOrNull "sourceSubdir" "The directory inside the source that the build builds" .= changesRecordSourceSubdir

-- | A file that differs, and how its contents did.
-- The record also says how its mode changed, which its diff shows as git
-- does whatever its contents did, so licensure does not read that.
data ChangedFile = ChangedFile
  { -- | Its path inside its source, or for a script edited after it was
    -- built, inside the output that holds it.
    changedFilePath :: !ChangedPath,
    changedFileContents :: !ContentsChange
  }
  deriving (Show, Eq, Generic)

instance Validity ChangedFile

-- [check:ref ChangesRecordFormat]
instance HasCodec ChangedFile where
  codec =
    object "ChangedFile" $
      ChangedFile
        <$> requiredField "path" "Its path inside the source, or inside the output that installs it" .= changedFilePath
        <*> requiredField "contents" "How its contents changed" .= changedFileContents

-- | How the contents of a file changed.
data ContentsChange
  = -- | They are the same, so only its mode changed.
    ContentsChangeNone
  | -- | Its diff shows how, as a unified diff.
    ContentsChangeDiffed
  | -- | Its diff says only that they differ, as diff does of a binary file,
    -- which shows nothing of how.
    ContentsChangeIncomparable
  deriving (Show, Eq, Generic)

instance Validity ContentsChange

-- [check:ref ChangesRecordFormat]
instance HasCodec ContentsChange where
  codec =
    stringConstCodec
      ( (ContentsChangeNone, "none")
          :| [ (ContentsChangeDiffed, "diffed"),
               (ContentsChangeIncomparable, "incomparable")
             ]
      )
