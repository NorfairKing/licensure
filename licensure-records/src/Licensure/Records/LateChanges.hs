{-# LANGUAGE OverloadedStrings #-}

-- | What nixpkgs edits in what a package installs after building it, as its
-- fixup phase rewrites the interpreter a script names, or a hook substitutes
-- paths into one: the scripts it installs that name paths in the Nix store,
-- which no author writes.
-- [ref:Changes]
module Licensure.Records.LateChanges
  ( InstalledFile (..),
    lateChanges,
  )
where

import qualified Data.ByteString as SB
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TE
import Data.Word (Word8)
import Licensure.Records

-- | An executable file that a package installs.
data InstalledFile = InstalledFile
  { -- | Where it is, as the output that holds it and the path inside that,
    -- such as $out/bin/hello.
    installedFilePath :: !Text,
    installedFileContents :: !SB.ByteString
  }
  deriving (Show)

-- | The record of what was edited after the build in what a package installs,
-- given its store directory: every script that names a path in it, with a
-- diff of each that adds it as it is installed, because what it was before
-- it was edited is not kept.
-- The hashes of the store paths in those diffs are replaced by e's, as the
-- records of the changes before the build replace them.
lateChanges :: Text -> [InstalledFile] -> (Record, [SB.ByteString])
lateChanges storeDir files =
  let storePrefix = TE.encodeUtf8 (Text.concat [storeDir, "/"])
      edited = [file | file <- files, "#!" `SB.isPrefixOf` installedFileContents file, storePrefix `SB.isInfixOf` installedFileContents file]
      paths = map installedFilePath edited
   in ( Record
          { recordPatches = Just [],
            recordFiles = paths,
            recordEditedFiles = Just paths
          },
        map (addedDiff storePrefix) edited
      )

-- | A unified diff that adds a file as it is.
addedDiff :: SB.ByteString -> InstalledFile -> SB.ByteString
addedDiff storePrefix file =
  let contents = installedFileContents file
      fileLines = SB.split 10 (fromMaybe contents (SB.stripSuffix "\n" contents))
      header =
        TE.encodeUtf8
          ( Text.pack
              ( unlines
                  [ "--- /dev/null",
                    concat ["+++ b/", Text.unpack (installedFilePath file)],
                    concat ["@@ -0,0 +1,", show (length fileLines), " @@"]
                  ]
              )
          )
   in SB.concat (header : [SB.concat ["+", withoutHashes storePrefix line, "\n"] | line <- fileLines])

-- | A line with the hash of every store path in it replaced by e's.
withoutHashes :: SB.ByteString -> SB.ByteString -> SB.ByteString
withoutHashes storePrefix line =
  let isHashByte :: Word8 -> Bool
      isHashByte byte = (byte >= 48 && byte <= 57) || (byte >= 97 && byte <= 122)
   in case SB.breakSubstring storePrefix line of
        (before, rest)
          | SB.null rest -> before
          | otherwise ->
              let afterPrefix = SB.drop (SB.length storePrefix) rest
                  (hash, afterHash) = SB.splitAt 32 afterPrefix
               in if SB.length hash == 32 && SB.all isHashByte hash && "-" `SB.isPrefixOf` afterHash
                    then SB.concat [before, storePrefix, SB.replicate 32 101, withoutHashes storePrefix afterHash]
                    else SB.concat [before, storePrefix, withoutHashes storePrefix afterPrefix]
