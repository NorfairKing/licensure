{-# LANGUAGE OverloadedStrings #-}

-- | The Nix store, and the paths in it.
module Licensure.Records.Store
  ( StoreDir (..),
    storeDirOf,
    defaultStoreDir,
    storeDirPrefix,
    isInStore,
    stripHash,
    withoutStoreHashes,
  )
where

import qualified Data.ByteString as SB
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TE
import Licensure.Records.FileName
import Path

-- | A store directory, such as /nix/store, without a slash after it.
newtype StoreDir = StoreDir {storeDirPath :: Text}

storeDirOf :: Path Abs Dir -> StoreDir
storeDirOf = StoreDir . dirText

-- | The store directory of a build that licensure-records is not told it
-- of.
-- Licensure assumes the default store there, because the builds that
-- lay out the sources of crates and of GHC's boot libraries do not pass
-- theirs.
defaultStoreDir :: StoreDir
defaultStoreDir = StoreDir "/nix/store"

-- | The bytes that start every path in a store directory.
storeDirPrefix :: StoreDir -> SB.ByteString
storeDirPrefix storeDir = TE.encodeUtf8 (Text.concat [storeDirPath storeDir, "/"])

-- | Whether a path is in a store directory.
isInStore :: StoreDir -> Text -> Bool
isInStore storeDir = Text.isPrefixOf (Text.concat [storeDirPath storeDir, "/"])

-- | The name of a store path without its hash, as nixpkgs' stripHash makes
-- it: the last part of the path, without the hash and the dash that start
-- it, if they do.
stripHash :: Text -> Text
stripHash path =
  let base = Text.takeWhileEnd (/= '/') (Text.dropWhileEnd (== '/') path)
      (hash, afterHash) = Text.splitAt 32 base
   in case Text.stripPrefix "-" afterHash of
        Just name | isStoreHash (TE.encodeUtf8 hash) -> name
        _ -> base

-- | Bytes with the hash of every store path in them replaced by e's, as
-- nixpkgs' nuke-refs does, so that a record does not refer to what the build
-- used.
withoutStoreHashes :: StoreDir -> SB.ByteString -> SB.ByteString
withoutStoreHashes storeDir =
  let storePrefix = storeDirPrefix storeDir
      chunks :: SB.ByteString -> [SB.ByteString]
      chunks bytes = case SB.breakSubstring storePrefix bytes of
        (before, rest)
          | SB.null rest -> [before]
          | otherwise ->
              let afterPrefix = SB.drop (SB.length storePrefix) rest
                  (hash, afterHash) = SB.splitAt 32 afterPrefix
               in if isStoreHash hash && "-" `SB.isPrefixOf` afterHash
                    then before : storePrefix : SB.replicate 32 101 : chunks afterHash
                    else before : storePrefix : chunks afterPrefix
   in SB.concat . chunks

-- | Whether bytes are as long as the hash of a store path and made of what
-- it is made of, digits and lowercase letters.
isStoreHash :: SB.ByteString -> Bool
isStoreHash hash =
  SB.length hash == 32 && SB.all (\byte -> (byte >= 48 && byte <= 57) || (byte >= 97 && byte <= 122)) hash
