{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

-- | Fingerprints of a source root, to tell what a build changes in it: every
-- file under it by its path, with the hash of its contents and whether its
-- owner may execute it, or the hash of its target for a symbolic link, which
-- is followed only where asked.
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
    Links (..),
    Fingerprint (..),
    Sha256 (..),
    executableOf,
    entriesOf,
  )
where

import Autodocodec
import Control.Exception (bracket, evaluate)
import Control.Monad (forM, (>=>))
import qualified Crypto.Hash.SHA256 as SHA256
import qualified Data.ByteString as SB
import qualified Data.ByteString.Builder as Builder
import qualified Data.ByteString.Lazy as LB
import Data.List (dropWhileEnd)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text.Encoding as TE
import Data.Validity (Validity)
import Data.Validity.Text ()
import GHC.Generics (Generic)
import Licensure.Records (Executable (..))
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
      before <- SB.split 0 <$> SB.readFile (fromAbsFile (workDir </> [relfile|build-top-entries|]))
      Just . filter (`notElem` before) <$> entriesOf sourceRoot

-- | Whether to fingerprint a symbolic link as a link, or as what it is to.
data Links = LinksKept | LinksFollowed

-- | The fingerprints of every file under the given tops of a directory, by
-- their paths from it, or under all of it where no tops are given.
-- A top that is not there has no files.
fingerprintTree :: Links -> RawFilePath -> Maybe [RawFilePath] -> IO (Map Text Fingerprint)
fingerprintTree links root tops = do
  starts <- maybe (entriesOf root) pure tops
  Map.fromList . concat <$> mapM (fingerprintsUnder links root) starts

-- | What a file is, as far as a build can change it.
data Fingerprint
  = -- | A file, by whether its owner may execute it and the hash of its
    -- contents.
    FingerprintFile !Executable !Sha256
  | -- | A symbolic link, by the hash of its target.
    FingerprintLink !Sha256
  deriving (Show, Eq, Generic)

instance Validity Fingerprint

-- | As git writes the mode of a file, and the hash.
instance HasCodec Fingerprint where
  codec =
    dimapCodec
      ( \case
          (Just executable, hash) -> FingerprintFile executable hash
          (Nothing, hash) -> FingerprintLink hash
      )
      ( \case
          FingerprintFile executable hash -> (Just executable, hash)
          FingerprintLink hash -> (Nothing, hash)
      )
      $ object "Fingerprint"
      $ (,)
        <$> requiredFieldWith
          "mode"
          (stringConstCodec ((Nothing, "120000") :| [(Just ExecutableForbidden, "100644"), (Just ExecutableAllowed, "100755")]))
          "Whether it is a symbolic link or a file, and whether its owner may execute that"
          .= fst
        <*> requiredField "sha256" "The hash of its contents, or of its target" .= snd

-- | A SHA-256 hash in lowercase hexadecimal.
newtype Sha256 = Sha256 {unSha256 :: Text}
  deriving (Show, Eq, Generic)

instance Validity Sha256

instance HasCodec Sha256 where
  codec = dimapCodec Sha256 unSha256 codec

-- | The fingerprints of a path under a root, and of everything under it.
fingerprintsUnder :: Links -> RawFilePath -> RawFilePath -> IO [(Text, Fingerprint)]
fingerprintsUnder links root relative = do
  let path = SB.concat [root, "/", relative]
  status <- forgivingAbsence $ case links of
    LinksKept -> Files.getSymbolicLinkStatus path
    LinksFollowed -> Files.getFileStatus path
  case status of
    Nothing -> pure []
    Just found
      | Files.isSymbolicLink found -> do
          target <- Files.readSymbolicLink path
          name <- nameOf relative
          pure [(name, FingerprintLink (hex (SHA256.hash target)))]
      | Files.isDirectory found -> do
          entries <- entriesOf path
          concat <$> forM entries (\entry -> fingerprintsUnder links root (SB.concat [relative, "/", entry]))
      | Files.isRegularFile found -> do
          hash <-
            bracket
              (PosixIO.openFd path PosixIO.ReadOnly PosixIO.defaultFileFlags >>= PosixIO.fdToHandle)
              hClose
              (LB.hGetContents >=> evaluate . SHA256.hashlazy)
          name <- nameOf relative
          pure [(name, FingerprintFile (executableOf found) (hex hash))]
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

-- | A hash, from its bytes.
hex :: SB.ByteString -> Sha256
hex = Sha256 . TE.decodeLatin1 . LB.toStrict . Builder.toLazyByteString . Builder.byteStringHex

-- | Whether the owner of a file, as its status says, may execute it.
executableOf :: Files.FileStatus -> Executable
executableOf status =
  if Files.intersectFileModes (Files.fileMode status) Files.ownerExecuteMode == Files.nullFileMode
    then ExecutableForbidden
    else ExecutableAllowed
