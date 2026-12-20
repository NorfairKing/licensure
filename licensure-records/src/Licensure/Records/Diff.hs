{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Diffs of what a file was and is, as git writes them.
module Licensure.Records.Diff
  ( gitDiff,
    Shown (..),
    shownIn,
    namedOnBothSides,
    withoutBlobNames,
    linkTarget,
    copyPath,
  )
where

import Control.Exception (IOException, throwIO, try)
import Data.Bits (shiftR)
import qualified Data.ByteString as SB
import qualified Data.ByteString.Lazy as LB
import Data.Foldable (asum)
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
-- laid out at that path in a directory of its own, a or b, and git compares
-- those directories.
-- Given a symbolic link to a directory rather than a directory holding it,
-- git would compare what the link is to.
gitDiff :: Text -> Maybe (FilePath -> IO ()) -> Maybe (FilePath -> IO ()) -> IO SB.ByteString
gitDiff path before after =
  withSystemTempDir "licensure-records-diff" $ \scratchDir -> do
    let scratch = fromAbsDir scratchDir
    let layOut :: FilePath -> Maybe (FilePath -> IO ()) -> IO ()
        layOut side = \case
          Nothing -> createDirectoryIfMissing True (scratch </> side)
          Just write -> do
            let destination = scratch </> side </> Text.unpack path
            createDirectoryIfMissing True (takeDirectory destination)
            try (write destination) >>= \case
              Left err -> throwIO (RecordsFailure (unwords ["licensure-records: could not lay out", Text.unpack path, "to compare it:", show (err :: IOException)]))
              Right () -> pure ()
    layOut "a" before
    layOut "b" after
    withoutBlobNames . namedOnBothSides <$> runGitDiff path scratch ["--no-prefix", "--", "a", "b"]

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

-- | A diff that git wrote of two directories, a and b, with each file
-- named a/ and its path on the diff --git line of its own, and b/ and its
-- path on the other, as git names them in a repository.
-- Of a file on one side alone, git names both sides by the path on that
-- side, such as a/ and its path twice for a removed file.
-- Quoting a name, git writes a quote before the a or b.
namedOnBothSides :: SB.ByteString -> SB.ByteString
namedOnBothSides diff =
  let otherSide :: SB.ByteString -> Maybe (SB.ByteString, SB.ByteString)
      otherSide name =
        let swapped :: SB.ByteString -> SB.ByteString -> SB.ByteString -> Maybe SB.ByteString
            swapped from to quote = SB.append (SB.append quote to) <$> SB.stripPrefix (SB.append quote from) name
         in case (asum [swapped "a/" "b/" "", swapped "a/" "b/" "\""], asum [swapped "b/" "a/" "", swapped "b/" "a/" "\""]) of
              (Just bName, _) -> Just (name, bName)
              (Nothing, Just aName) -> Just (aName, name)
              (Nothing, Nothing) -> Nothing
      nameLine :: SB.ByteString -> SB.ByteString
      nameLine line = case SB.stripPrefix "diff --git " line of
        Nothing -> line
        Just names ->
          let (name, rest) = SB.splitAt (shiftR (SB.length names - 1) 1) names
           in case (rest == SB.cons 32 name, otherSide name) of
                (True, Just (aName, bName)) -> SB.concat ["diff --git ", aName, " ", bName]
                _ -> line
   in SB.intercalate "\n" (map nameLine (SB.split 10 diff))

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
