{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

-- | How stdenv changes the source of a package before building it, as the
-- record that the nix build writes of it says. [ref:Changes]
module Licensure.Changes
  ( ChangesRecord (..),
  )
where

import Autodocodec
import Data.Text (Text)
import Data.Validity
import Data.Validity.Text ()
import GHC.Generics (Generic)
import Licensure.SourcePath (ChangedFile)

-- | What changes.json in a record holds.
-- Beside it, the record holds the diff of each file it lists in diffs/<i>,
-- where i is the file's index in that list, counting from 0.
data ChangesRecord = ChangesRecord
  { -- | The names of the patches applied to it, or none where which patches
    -- change what the record is about is not known, as for a boot library of
    -- GHC, whose patches are GHC's.
    changesRecordPatches :: !(Maybe [Text]),
    -- | The files that differ, by their path inside its source.
    changesRecordFiles :: ![ChangedFile],
    -- | The files that its hooks rather than its patches changed, or none
    -- where which did is not known.
    changesRecordEditedFiles :: !(Maybe [ChangedFile]),
    -- | The directory inside its source that its build builds, where that is
    -- not the root of the source, inside which the files are.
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
