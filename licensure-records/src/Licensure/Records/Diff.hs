{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Diffs of what a file was and is, as git writes them.
module Licensure.Records.Diff
  ( gitDiff,
    Shown (..),
    shownIn,
    withoutBlobNames,
    linkTarget,
    copyPath,
  )
where

import Control.Exception (IOException, throwIO, try)
import qualified Data.ByteString as SB
import qualified Data.ByteString.Lazy as LB
import Data.Text (Text)
import qualified Data.Text as Text
import Licensure.Records.Failure
import Licensure.Records.FileName
import Path (fromAbsDir)
import Path.IO (forgivingAbsence, withSystemTempDir)
import System.Directory (copyFile, createDirectoryIfMissing)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, (</>))
import qualified System.Posix.Files.ByteString as Files
import System.Process.Typed (proc, readProcess, setEnv, setWorkingDir)

-- | The diff git writes of a path, named a/ and b/ and its path or
-- /dev/null, given what lays out what it was and what it is at a path, on
-- each side where it is there, with the names of the blobs hidden.
-- git cannot name a file other than by the path it is given, so each side is
-- laid out at that path in a directory of its own.
-- What is a symbolic link on one side alone is removed and created, rather
-- than compared, as git does for a change of type in a repository.
gitDiff :: Text -> Maybe (FilePath -> IO ()) -> Maybe (FilePath -> IO ()) -> IO SB.ByteString
gitDiff path before after =
  withSystemTempDir "licensure-records-diff" $ \scratchDir -> do
    let scratch = fromAbsDir scratchDir
    let relative = Text.unpack path
    let layOut :: FilePath -> (FilePath -> IO ()) -> IO FilePath
        layOut side write = do
          let sideDir = scratch </> side
          let destination = sideDir </> relative
          createDirectoryIfMissing True (takeDirectory destination)
          try (write destination) >>= \case
            Left err -> throwIO (RecordsFailure (unwords ["licensure-records: could not lay out", Text.unpack path, "to compare it:", show (err :: IOException)]))
            Right () -> pure sideDir
    beforeDir <- traverse (layOut "a") before
    afterDir <- traverse (layOut "b") after
    let isLinkIn :: FilePath -> IO Bool
        isLinkIn sideDir = maybe False Files.isSymbolicLink <$> (rawFilePath (sideDir </> relative) >>= forgivingAbsence . Files.getSymbolicLinkStatus)
    let removed :: FilePath -> IO SB.ByteString
        removed sideDir = runGitDiff path sideDir ["--src-prefix=a/", "--dst-prefix=b/", "--", relative, "/dev/null"]
    let created :: FilePath -> IO SB.ByteString
        created sideDir = runGitDiff path sideDir ["--src-prefix=a/", "--dst-prefix=b/", "--", "/dev/null", relative]
    withoutBlobNames <$> case (beforeDir, afterDir) of
      (Just beforeSide, Just afterSide) -> do
        beforeLink <- isLinkIn beforeSide
        afterLink <- isLinkIn afterSide
        if beforeLink == afterLink
          then runGitDiff path scratch ["--no-prefix", "--", "a" </> relative, "b" </> relative]
          else SB.append <$> removed beforeSide <*> created afterSide
      (Just beforeSide, Nothing) -> removed beforeSide
      (Nothing, Just afterSide) -> created afterSide
      (Nothing, Nothing) -> pure SB.empty

-- | What git diff --no-index prints, run in a directory with the given
-- arguments after its options.
-- git reads no configuration, attributes or repository of the machine it
-- runs on, which could change what it prints, such as a .gitattributes of a
-- repository the directory is in that makes every file binary.
runGitDiff :: Text -> FilePath -> [String] -> IO SB.ByteString
runGitDiff path dir arguments = do
  searchPath <- lookupEnv "PATH"
  let environment =
        concat
          [ [("PATH", found) | Just found <- [searchPath]],
            [ ("GIT_CONFIG_NOSYSTEM", "1"),
              ("GIT_CONFIG_GLOBAL", "/dev/null"),
              ("GIT_ATTR_NOSYSTEM", "1"),
              -- A repository that is not there, so that git looks for none.
              ("GIT_DIR", "/dev/null")
            ]
          ]
  (exitCode, out, err) <-
    readProcess
      ( setWorkingDir dir $
          setEnv environment $
            proc
              "git"
              ( concat
                  [ ["-c", "core.quotePath=false", "diff", "--no-index", "--no-color", "--no-ext-diff", "--no-textconv", "--no-renames"],
                    arguments
                  ]
              )
      )
  -- git also exits with 1 where it cannot read a file, saying so only on
  -- stderr.
  case (exitCode, LB.null err) of
    (ExitSuccess, True) -> pure SB.empty
    (ExitFailure 1, True) -> pure (LB.toStrict out)
    _ -> throwIO (RecordsFailure (unwords ["licensure-records: git diff could not compare", Text.unpack path, "as it was and as it is:", show err]))

-- | What a diff shows of how the contents of a file changed.
data Shown
  = -- | Lines it takes away or adds.
    ShownLines
  | -- | That they differ, for a binary file.
    ShownBinary
  | -- | Nothing, as for a change of mode alone or an empty file created or
    -- removed.
    ShownNothing
  deriving (Show, Eq)

-- | What a diff that git wrote shows of how the contents of a file changed.
-- A line of a hunk starts with a space, a + or a -, or a backslash, so none
-- starts like the lines git writes to say a file is binary or to start a
-- hunk.
shownIn :: SB.ByteString -> Shown
shownIn diff =
  let diffLines = SB.split 10 diff
      anyStarts :: SB.ByteString -> Bool
      anyStarts prefix = any (prefix `SB.isPrefixOf`) diffLines
   in case (anyStarts "Binary files ", anyStarts "@@ ") of
        (True, _) -> ShownBinary
        (False, True) -> ShownLines
        (False, False) -> ShownNothing

-- | Where a diff is in the lines git writes of a file.
data Section
  = -- | From the diff --git line up to what shows the contents.
    SectionHeader
  | SectionContents

-- | A diff that git wrote, with the names of the blobs on its index lines
-- replaced by as many e's, but for the zeros that name a side that is not
-- there.
-- git names a blob by the hash of its contents, before the hashes of the
-- store paths in it are replaced, so the names would make the record depend
-- on the store paths the build used.
-- The mode on an index line stays, as it alone tells a symbolic link whose
-- target changed from a file.
withoutBlobNames :: SB.ByteString -> SB.ByteString
withoutBlobNames diff =
  let hideBlob :: SB.ByteString -> SB.ByteString
      hideBlob name = if SB.all (== 48) name then name else SB.replicate (SB.length name) 101
      hideIndex :: SB.ByteString -> SB.ByteString
      hideIndex index =
        let (names, mode) = SB.break (== 32) index
            (from, rest) = SB.breakSubstring ".." names
         in SB.concat ["index ", hideBlob from, "..", hideBlob (SB.drop 2 rest), mode]
      go :: Section -> [SB.ByteString] -> [SB.ByteString]
      go section = \case
        [] -> []
        line : rest
          | "diff --git " `SB.isPrefixOf` line -> line : go SectionHeader rest
          | otherwise -> case section of
              SectionContents -> line : go SectionContents rest
              SectionHeader -> case SB.stripPrefix "index " line of
                Just index -> hideIndex index : go SectionHeader rest
                Nothing
                  | "--- " `SB.isPrefixOf` line || "Binary files " `SB.isPrefixOf` line -> line : go SectionContents rest
                  | otherwise -> line : go SectionHeader rest
   in SB.intercalate "\n" (go SectionContents (SB.split 10 diff))

-- | Where a path is a symbolic link to, if it is one.
linkTarget :: String -> IO (Maybe SB.ByteString)
linkTarget path = do
  raw <- rawFilePath path
  status <- forgivingAbsence (Files.getSymbolicLinkStatus raw)
  case status of
    Just found | Files.isSymbolicLink found -> Just <$> Files.readSymbolicLink raw
    _ -> pure Nothing

-- | Lays out what is at a path at another: a symbolic link as one to the same
-- target, and a file as a copy of it, with its permissions.
copyPath :: FilePath -> FilePath -> IO ()
copyPath source destination =
  linkTarget source >>= \case
    Just target -> rawFilePath destination >>= Files.createSymbolicLink target
    Nothing -> copyFile source destination
