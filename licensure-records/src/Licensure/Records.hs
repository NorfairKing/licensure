{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

-- | A record of how nixpkgs changes what it builds, as licensure reads it.
module Licensure.Records
  ( Record (..),
    writeRecord,
    readRecord,
  )
where

import Autodocodec
import Control.Monad (forM, forM_)
import qualified Data.ByteString as SB
import qualified Data.ByteString.Lazy as LB
import Data.Text (Text)
import Data.Validity (Validity)
import Data.Validity.Text ()
import GHC.Generics (Generic)
import Path
import Path.IO (ensureDir)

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
  deriving (Show, Eq, Generic)

instance Validity Record

-- [check:ref ChangesRecordFormat]
instance HasCodec Record where
  codec =
    object "ChangesRecord" $
      Record
        <$> optionalFieldOrNull "patches" "The names of the patches applied" .= recordPatches
        <*> requiredField "files" "The files that differ" .= recordFiles
        <*> optionalFieldOrNull "editedFiles" "The files that its hooks changed" .= recordEditedFiles

-- | Writes a record into a directory, with the diff of each of its files.
-- [check:ref ChangesRecordFormat]
writeRecord :: Path Abs Dir -> Record -> [SB.ByteString] -> IO ()
writeRecord dir record diffs = do
  let diffsDir = dir </> [reldir|diffs|]
  ensureDir diffsDir
  LB.writeFile (fromAbsFile (dir </> [relfile|changes.json|])) (encodeJSONViaCodec record)
  forM_ (zip [0 :: Int ..] diffs) $ \(index, diff) -> do
    file <- (diffsDir </>) <$> parseRelFile (show index)
    SB.writeFile (fromAbsFile file) diff

-- | Reads a record from a directory, with the diff of each of its files.
-- [check:ref ChangesRecordFormat]
readRecord :: Path Abs Dir -> IO (Record, [SB.ByteString])
readRecord dir = do
  decoded <- eitherDecodeJSONViaCodec <$> LB.readFile (fromAbsFile (dir </> [relfile|changes.json|]))
  case decoded of
    Left err -> ioError (userError (unwords ["Could not read the record of changes in", fromAbsDir dir, err]))
    Right record -> do
      diffs <- forM (zipWith const [0 :: Int ..] (recordFiles record)) $ \index -> do
        file <- ((dir </> [reldir|diffs|]) </>) <$> parseRelFile (show index)
        SB.readFile (fromAbsFile file)
      pure (record, diffs)
