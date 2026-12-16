{-# LANGUAGE OverloadedStrings #-}

-- | A record of how nixpkgs changes what it builds, as licensure reads it.
module Licensure.Records
  ( Record (..),
    withoutStoreHashes,
  )
where

import Autodocodec
import qualified Data.ByteString as SB
import Data.Text (Text)
import Data.Word (Word8)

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

-- | Bytes with the hash of every store path in them replaced by e's, as
-- nixpkgs' nuke-refs does, given the store directory with a slash after it,
-- so that a record does not refer to what the build used.
withoutStoreHashes :: SB.ByteString -> SB.ByteString -> SB.ByteString
withoutStoreHashes storePrefix =
  let isHashByte :: Word8 -> Bool
      isHashByte byte = (byte >= 48 && byte <= 57) || (byte >= 97 && byte <= 122)
      chunks :: SB.ByteString -> [SB.ByteString]
      chunks bytes = case SB.breakSubstring storePrefix bytes of
        (before, rest)
          | SB.null rest -> [before]
          | otherwise ->
              let afterPrefix = SB.drop (SB.length storePrefix) rest
                  (hash, afterHash) = SB.splitAt 32 afterPrefix
               in if SB.length hash == 32 && SB.all isHashByte hash && "-" `SB.isPrefixOf` afterHash
                    then before : storePrefix : SB.replicate 32 101 : chunks afterHash
                    else before : storePrefix : chunks afterPrefix
   in SB.concat . chunks
