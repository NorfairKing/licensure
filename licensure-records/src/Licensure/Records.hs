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

-- | The contents of a record's changes.json.
-- The record also holds the diff of its n-th file in diffs/n, counting from 0.
data Record = Record
  { -- | The names of the patches applied, or Nothing when it is not known
    -- which patches changed these files.
    recordPatches :: !(Maybe [Text]),
    -- | The files that differ.
    recordFiles :: ![Text],
    -- | The files that hooks rather than patches changed, or Nothing when
    -- hooks cannot be told apart from patches.
    recordEditedFiles :: !(Maybe [Text]),
    -- | The directory inside the source that the build builds, where that is
    -- not the root of the source, inside which the files are.
    recordSourceSubdir :: !(Maybe Text)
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
        <*> optionalFieldOrNull "sourceSubdir" "The directory inside the source that the build builds" .= recordSourceSubdir

-- | Writes a record into a directory, with the diff of each of its files.
writeRecord :: Path Abs Dir -> Record -> [SB.ByteString] -> IO ()
writeRecord dir record diffs = do
  -- [check:ref ChangesRecordFormat]
  let diffsDir = dir </> [reldir|diffs|]
  ensureDir diffsDir
  LB.writeFile (fromAbsFile (dir </> [relfile|changes.json|])) (encodeJSONViaCodec record)
  forM_ (zip [0 :: Int ..] diffs) $ \(index, diff) -> do
    file <- (diffsDir </>) <$> parseRelFile (show index)
    SB.writeFile (fromAbsFile file) diff

-- | Reads a record from a directory, with the diff of each of its files.
readRecord :: Path Abs Dir -> IO (Record, [SB.ByteString])
readRecord dir = do
  -- [check:ref ChangesRecordFormat]
  decoded <- eitherDecodeJSONViaCodec <$> LB.readFile (fromAbsFile (dir </> [relfile|changes.json|]))
  case decoded of
    Left err -> ioError (userError (unwords ["Could not read the record of changes in", fromAbsDir dir, err]))
    Right record -> do
      diffs <- forM (zipWith const [0 :: Int ..] (recordFiles record)) $ \index -> do
        file <- ((dir </> [reldir|diffs|]) </>) <$> parseRelFile (show index)
        SB.readFile (fromAbsFile file)
      pure (record, diffs)
