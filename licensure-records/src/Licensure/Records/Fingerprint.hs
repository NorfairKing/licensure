{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

-- | Fingerprints of a source root, to tell what a build changes in it: every
-- file under it by its path, with the hash of its contents and whether its
-- owner may execute it, or the hash of its target for a symbolic link, which
-- is not followed.
-- Paths are read as bytes, as the file system has them, and a name that is
-- not valid UTF-8 fails.
module Licensure.Records.Fingerprint
  ( notePristineRoot,
    pristineRootIn,
    notePristineRootName,
    pristineRootNameIn,
    noteBuildTop,
    sourceTopsIn,
    fingerprintTree,
    entriesOf,
  )
where

import Control.Exception (bracket, evaluate)
import Control.Monad (forM, (>=>))
import qualified Crypto.Hash.SHA256 as SHA256
import qualified Data.ByteString as SB
import qualified Data.ByteString.Builder as Builder
import qualified Data.ByteString.Lazy as LB
import Data.List (dropWhileEnd)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TE
import Licensure.Records.FileName
import Path
import Path.IO (forgivingAbsence)
import System.IO (hClose)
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
  SB.readFile (fromAbsFile (workDir </> [relfile|pristine-root|])) >>= absDirOfRaw

-- | Notes in a work directory the sourceRoot that unpacking alone leaves, as
-- stdenv names it.
notePristineRootName :: Path Abs Dir -> Text -> IO ()
notePristineRootName workDir rootName =
  SB.writeFile (fromAbsFile (workDir </> [relfile|pristine-root-name|])) (TE.encodeUtf8 rootName)

-- | The sourceRoot that unpacking alone leaves, as noted in a work directory.
pristineRootNameIn :: Path Abs Dir -> IO Text
pristineRootNameIn workDir =
  TE.decodeUtf8Lenient <$> SB.readFile (fromAbsFile (workDir </> [relfile|pristine-root-name|]))

-- | Notes in a work directory the top of the build, and what is in it before
-- the build unpacks anything there, which is none of the source.
noteBuildTop :: Path Abs Dir -> Path Abs Dir -> IO ()
noteBuildTop workDir buildTop = do
  top <- rawFilePath (dropWhileEnd (== '/') (fromAbsDir buildTop))
  entries <- entriesOf top
  SB.writeFile (fromAbsFile (workDir </> [relfile|build-top|])) top
  SB.writeFile (fromAbsFile (workDir </> [relfile|build-top-entries|])) (SB.intercalate "\0" entries)

-- | The tops of a source root to fingerprint, as a work directory notes the
-- top of the build: all of it, unless the source root is the top of the
-- build itself, which holds files of the build besides the source, such as
-- its environment, so then only what was not there before unpacking.
sourceTopsIn :: Path Abs Dir -> RawFilePath -> IO (Maybe [RawFilePath])
sourceTopsIn workDir sourceRoot = do
  top <- SB.readFile (fromAbsFile (workDir </> [relfile|build-top|]))
  if top /= sourceRoot
    then pure Nothing
    else do
      before <- filter (not . SB.null) . SB.split 0 <$> SB.readFile (fromAbsFile (workDir </> [relfile|build-top-entries|]))
      Just . filter (`notElem` before) <$> entriesOf sourceRoot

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
  status <- forgivingAbsence (Files.getSymbolicLinkStatus path)
  case status of
    Nothing -> pure []
    Just found
      | Files.isSymbolicLink found -> do
          target <- Files.readSymbolicLink path
          name <- nameOf relative
          pure [(name, Text.concat ["link-", hex (SHA256.hash target)])]
      | Files.isDirectory found -> do
          entries <- entriesOf path
          concat <$> forM entries (\entry -> fingerprintsUnder root (SB.concat [relative, "/", entry]))
      | Files.isRegularFile found -> do
          hash <-
            bracket
              (PosixIO.openFd path PosixIO.ReadOnly PosixIO.defaultFileFlags >>= PosixIO.fdToHandle)
              hClose
              (LB.hGetContents >=> evaluate . SHA256.hashlazy)
          name <- nameOf relative
          let executable = Files.intersectFileModes (Files.fileMode found) Files.ownerExecuteMode /= Files.nullFileMode
          pure [(name, if executable then Text.concat ["executable-", hex hash] else hex hash)]
      | otherwise -> pure []

-- | The names in a directory, except `.` and `..`.
entriesOf :: RawFilePath -> IO [RawFilePath]
entriesOf dir =
  bracket (Directory.openDirStream dir) Directory.closeDirStream $ \stream ->
    let go :: [RawFilePath] -> IO [RawFilePath]
        go found = do
          entry <- Directory.readDirStream stream
          if SB.null entry
            then pure found
            else go (if entry `elem` [".", ".."] then found else entry : found)
     in go []

-- | Bytes in lowercase hexadecimal.
hex :: SB.ByteString -> Text
hex = TE.decodeLatin1 . LB.toStrict . Builder.toLazyByteString . Builder.byteStringHex
