{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

-- | Fingerprints of a source root, to tell what a build changes in it: every
-- file under it by its path, with the hash of its contents, or of its target
-- for a symbolic link, which is not followed.
-- Paths are read as bytes, as the file system has them, and a name that is no
-- UTF-8 fails.
module Licensure.Records.Fingerprint
  ( notePristineRoot,
    pristineRootIn,
    fingerprintTree,
    entriesOf,
    hex,
  )
where

import Control.Exception (try)
import Control.Monad (forM)
import qualified Crypto.Hash.SHA256 as SHA256
import qualified Data.ByteString as SB
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Word (Word8)
import Licensure.Records.FileName
import Numeric (showHex)
import Path
import System.IO (hClose)
import System.IO.Error (isDoesNotExistError)
import System.Posix.ByteString (RawFilePath)
import qualified System.Posix.Directory.ByteString as Directory
import qualified System.Posix.Files.ByteString as Files
import qualified System.Posix.IO.ByteString as PosixIO

-- | Notes in a work directory the source root that unpacking alone leaves.
notePristineRoot :: Path Abs Dir -> Path Abs Dir -> IO ()
notePristineRoot workDir sourceRoot =
  rawFilePath (fromAbsDir sourceRoot) >>= SB.writeFile (fromAbsFile (workDir </> [relfile|pristine-root|]))

-- | The source root that unpacking alone leaves, as noted in a work directory.
pristineRootIn :: Path Abs Dir -> IO (Path Abs Dir)
pristineRootIn workDir =
  SB.readFile (fromAbsFile (workDir </> [relfile|pristine-root|])) >>= filePathOfRaw >>= parseAbsDir

-- | The fingerprints of every file under the given tops of a directory, by
-- their paths from it, or under all of it where no tops are given.
-- A top that is not there has no files.
fingerprintTree :: RawFilePath -> Maybe [RawFilePath] -> IO (Map Text Text)
fingerprintTree root tops = do
  starts <- maybe (entriesOf root) pure tops
  Map.fromList . concat <$> mapM (fingerprintsUnder root) starts

-- | The fingerprints of a path under a root, and of everything under it.
fingerprintsUnder :: RawFilePath -> RawFilePath -> IO [(Text, Text)]
fingerprintsUnder root relative = do
  let path = SB.concat [root, "/", relative]
  status <- try (Files.getSymbolicLinkStatus path)
  case status of
    Left err
      | isDoesNotExistError err -> pure []
      | otherwise -> ioError err
    Right found
      | Files.isSymbolicLink found -> do
          target <- Files.readSymbolicLink path
          name <- nameOf relative
          pure [(name, Text.concat ["link-", hex (SHA256.hash target)])]
      | Files.isDirectory found -> do
          entries <- entriesOf path
          concat <$> forM entries (\entry -> fingerprintsUnder root (SB.concat [relative, "/", entry]))
      | Files.isRegularFile found -> do
          handle <- PosixIO.openFd path PosixIO.ReadOnly PosixIO.defaultFileFlags >>= PosixIO.fdToHandle
          contents <- SB.hGetContents handle
          hClose handle
          name <- nameOf relative
          pure [(name, hex (SHA256.hash contents))]
      | otherwise -> pure []

-- | The names in a directory, but for . and ...
entriesOf :: RawFilePath -> IO [RawFilePath]
entriesOf dir = do
  stream <- Directory.openDirStream dir
  let go :: [RawFilePath] -> IO [RawFilePath]
      go found = do
        entry <- Directory.readDirStream stream
        if SB.null entry
          then pure found
          else go (if entry `elem` [".", ".."] then found else entry : found)
  entries <- go []
  Directory.closeDirStream stream
  pure entries

-- | Bytes in lowercase hexadecimal.
hex :: SB.ByteString -> Text
hex =
  let byteHex :: Word8 -> String
      byteHex byte = let digits = showHex byte "" in replicate (2 - length digits) '0' ++ digits
   in Text.pack . concatMap byteHex . SB.unpack
