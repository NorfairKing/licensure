{-# LANGUAGE OverloadedStrings #-}

-- | A record of how nixpkgs changes what it builds, as licensure reads it.
module Licensure.Records
  ( Record (..),
  )
where

import Autodocodec
import Data.Text (Text)

-- | What changes.json in a record holds, beside which the record holds the
-- diff of the n-th of its files in diffs/n.
data Record = Record
  { -- | The names of the patches applied, or none where which patches change
    -- what the record is about is not known.
    recordPatches :: !(Maybe [Text]),
    -- | The files that differ.
    recordFiles :: ![Text],
    -- | The files that hooks rather than patches changed, or none where which
    -- did is not known.
    recordEditedFiles :: !(Maybe [Text])
  }
  deriving (Show, Eq)

-- [check:ref ChangesRecordFormat]
instance HasCodec Record where
  codec =
    object "ChangesRecord" $
      Record
        <$> optionalFieldOrNull "patches" "The names of the patches applied" .= recordPatches
        <*> requiredField "files" "The files that differ" .= recordFiles
        <*> optionalFieldOrNull "editedFiles" "The files that its hooks changed" .= recordEditedFiles
