{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Licensure.Records.DiffSpec (spec) where

import qualified Data.ByteString as SB
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TE
import Licensure.Records.Diff
import Path
import Path.IO (withSystemTempDir)
import qualified System.Posix.Files.ByteString as Files
import Test.Syd

spec :: Spec
spec = do
  describe "gitDiff" $ do
    it "names a path that starts with a dash as a path rather than an option" $ do
      diff <- gitDiff "-n" Nothing (Just (\destination -> SB.writeFile (fromAbsFile destination) "added\n"))
      pure (pureGoldenByteStringFile "test_resources/diff/git-diff/dash.diff" diff)

    it "removes and then creates what is a symbolic link on one side alone, naming both sides by the path, as git does for a change of type in a repository" $ do
      let writeRegular :: Path Abs File -> IO ()
          writeRegular destination = SB.writeFile (fromAbsFile destination) "file\n"
      let writeLink :: Path Abs File -> IO ()
          writeLink destination = Files.createSymbolicLink "a.c" (TE.encodeUtf8 (Text.pack (fromAbsFile destination)))
      diff <- gitDiff "sub/f2l" (Just writeRegular) (Just writeLink)
      pure (pureGoldenByteStringFile "test_resources/diff/git-diff/type-change.diff" diff)

    it "removes a symbolic link to a directory as a link, rather than looking through it" $ do
      let writeLink :: Path Abs File -> IO ()
          writeLink destination = Files.createSymbolicLink "/" (TE.encodeUtf8 (Text.pack (fromAbsFile destination)))
      diff <- gitDiff "sub/zoneinfo" (Just writeLink) Nothing
      pure (pureGoldenByteStringFile "test_resources/diff/git-diff/link-to-directory-removed.diff" diff)

    it "compares two symbolic links to directories as links, rather than looking through them" $ do
      let writeLink :: SB.ByteString -> Path Abs File -> IO ()
          writeLink target destination = Files.createSymbolicLink target (TE.encodeUtf8 (Text.pack (fromAbsFile destination)))
      diff <- gitDiff "zoneinfo" (Just (writeLink "/")) (Just (writeLink "."))
      pure (pureGoldenByteStringFile "test_resources/diff/git-diff/links-to-directories.diff" diff)

  describe "shownIn" $ do
    it "finds lines where the diff has a hunk, though a line of it starts like what git writes of a binary file" $ do
      diff <- SB.readFile "test_resources/diff/shown-in/lines"
      shownIn diff `shouldBe` ShownLines

    it "finds a binary file where git says it differs" $ do
      diff <- SB.readFile "test_resources/diff/shown-in/binary"
      shownIn diff `shouldBe` ShownBinary

    it "finds nothing where git writes only a header" $ do
      diff <- SB.readFile "test_resources/diff/shown-in/nothing"
      shownIn diff `shouldBe` ShownNothing

  describe "namedOnBothSides" $
    it "names a file on one side alone a/ and its path and b/ and its path, quoted or not, and leaves the names of a file on both sides as they are" $ do
      diff <- SB.readFile "test_resources/diff/named-on-both-sides/printed"
      pure (pureGoldenByteStringFile "test_resources/diff/named-on-both-sides/named.diff" (namedOnBothSides diff))

  describe "withoutBlobNames" $
    it "replaces the names of blobs on index lines with e's, but for those of a side that is not there, keeping the modes and the lines of hunks" $ do
      diff <- SB.readFile "test_resources/diff/without-blob-names/printed"
      pure (pureGoldenByteStringFile "test_resources/diff/without-blob-names/recorded.diff" (withoutBlobNames diff))

  describe "linkTarget" $ do
    it "reads where a symbolic link is to as the bytes it is, though they are not valid UTF-8" $
      withSystemTempDir "diff" $ \dir -> do
        let link = dir </> [relfile|link|]
        Files.createSymbolicLink "a\255" (TE.encodeUtf8 (Text.pack (fromAbsFile link)))
        linkTarget (fromAbsFile link) `shouldReturn` Just "a\255"

    it "is Nothing for a file that is not a symbolic link, and for a missing path" $
      withSystemTempDir "diff" $ \dir -> do
        let file = fromAbsFile (dir </> [relfile|file|])
        SB.writeFile file "contents"
        (,) <$> linkTarget file <*> linkTarget (fromAbsFile (dir </> [relfile|missing|]))
          `shouldReturn` (Nothing, Nothing)
