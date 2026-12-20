{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Licensure.Records.PatchedSpec (spec) where

import qualified Data.ByteString as SB
import qualified Data.Map.Strict as Map
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TE
import Licensure.Records
import Licensure.Records.Diff
import Licensure.Records.Patched
import Path
import Path.IO (withSystemTempDir)
import qualified System.Posix.Files.ByteString as Files
import Test.Syd

spec :: Spec
spec = do
  describe "patchedRecord" $ do
    it "lists every file that differs but the backup of one patched with fuzz, and cannot tell what hooks edited without the fingerprints around the patches" $
      patchedRecord
        ["fix.patch"]
        Fingerprinted
          { fingerprintedUnpacked = Map.fromList [("a", "1"), ("b", "1"), ("gone", "1")],
            fingerprintedPatched = Map.fromList [("a", "2"), ("b", "1"), ("c", "3"), ("a.orig", "1"), ("b.orig", "9")],
            fingerprintedAroundPatches = Nothing
          }
        `shouldBe` Record
          { recordPatches = Just ["fix.patch"],
            recordFiles = ["a", "b.orig", "c", "gone"],
            recordEditedFiles = Nothing,
            recordSourceSubdir = Nothing
          }

    it "tells what hooks edited from what the patches changed, and the backup of one patched with fuzz by when it appeared" $
      patchedRecord
        ["fix.patch"]
        Fingerprinted
          { fingerprintedUnpacked = Map.fromList [("a", "1"), ("b", "1"), ("d", "1")],
            fingerprintedPatched = Map.fromList [("a", "2"), ("b", "5"), ("d", "7"), ("a.orig", "1"), ("d.orig", "1")],
            fingerprintedAroundPatches =
              Just
                AroundPatches
                  { aroundPatchesBefore = Map.fromList [("a", "1"), ("b", "1"), ("d", "7"), ("d.orig", "1")],
                    aroundPatchesAfter = Map.fromList [("a", "2"), ("b", "1"), ("d", "7"), ("a.orig", "1"), ("d.orig", "1")]
                  }
          }
        `shouldBe` Record
          { recordPatches = Just ["fix.patch"],
            recordFiles = ["a", "b", "d", "d.orig"],
            recordEditedFiles = Just ["b", "d", "d.orig"],
            recordSourceSubdir = Nothing
          }

    it "lists a .orig file that unpacking left, though it ends up as the original was" $
      patchedRecord
        ["fix.patch"]
        Fingerprinted
          { fingerprintedUnpacked = Map.fromList [("a", "1"), ("a.orig", "0")],
            fingerprintedPatched = Map.fromList [("a", "2"), ("a.orig", "1")],
            fingerprintedAroundPatches = Nothing
          }
        `shouldBe` Record
          { recordPatches = Just ["fix.patch"],
            recordFiles = ["a", "a.orig"],
            recordEditedFiles = Nothing,
            recordSourceSubdir = Nothing
          }

    it "lists a .orig file that hooks made, that hooks changed after the patches, or whose original was not there before the patches" $
      patchedRecord
        ["fix.patch"]
        Fingerprinted
          { fingerprintedUnpacked = Map.fromList [("x", "1"), ("y", "1")],
            fingerprintedPatched = Map.fromList [("x", "2"), ("y", "1"), ("y.orig", "1"), ("x.orig", "9"), ("z.orig", "1")],
            fingerprintedAroundPatches =
              Just
                AroundPatches
                  { aroundPatchesBefore = Map.fromList [("x", "1"), ("y", "1"), ("y.orig", "1")],
                    aroundPatchesAfter = Map.fromList [("x", "2"), ("y", "1"), ("y.orig", "1"), ("x.orig", "1"), ("z.orig", "1")]
                  }
          }
        `shouldBe` Record
          { recordPatches = Just ["fix.patch"],
            recordFiles = ["x", "x.orig", "y.orig", "z.orig"],
            recordEditedFiles = Just ["x.orig", "y.orig"],
            recordSourceSubdir = Nothing
          }

  describe "replacedDiff" $
    it "diffs what is described of a path before and after, line by line, as one hunk" $
      [ replacedDiff
          "ext/lib"
          DiffLines
            { diffLinesLines = [],
              diffLinesFinalNewline = FinalNewlinePresent
            }
          DiffLines
            { diffLinesLines = ["symbolic link to ../lib"],
              diffLinesFinalNewline = FinalNewlinePresent
            },
        replacedDiff
          "ext/lib"
          DiffLines
            { diffLinesLines = ["symbolic link to old", "second"],
              diffLinesFinalNewline = FinalNewlinePresent
            }
          DiffLines
            { diffLinesLines = ["symbolic link to new"],
              diffLinesFinalNewline = FinalNewlinePresent
            },
        replacedDiff
          "gone"
          DiffLines
            { diffLinesLines = ["symbolic link to x"],
              diffLinesFinalNewline = FinalNewlinePresent
            }
          DiffLines
            { diffLinesLines = [],
              diffLinesFinalNewline = FinalNewlinePresent
            }
      ]
        `shouldBe` [ "--- a/ext/lib\n+++ b/ext/lib\n@@ -0,0 +1 @@\n+symbolic link to ../lib\n",
                     "--- a/ext/lib\n+++ b/ext/lib\n@@ -1,2 +1 @@\n-symbolic link to old\n-second\n+symbolic link to new\n",
                     "--- a/gone\n+++ b/gone\n@@ -1 +0,0 @@\n-symbolic link to x\n"
                   ]

  describe "linkTarget" $ do
    it "reads where a symbolic link is to as the bytes it is, though they are not valid UTF-8" $
      withSystemTempDir "patched" $ \dir -> do
        let link = dir </> [relfile|link|]
        Files.createSymbolicLink "a\255" (TE.encodeUtf8 (Text.pack (fromAbsFile link)))
        linkTarget (fromAbsFile link) `shouldReturn` Just "a\255"

    it "is Nothing for a file that is not a symbolic link, and for a missing path" $
      withSystemTempDir "patched" $ \dir -> do
        let file = fromAbsFile (dir </> [relfile|file|])
        SB.writeFile file "contents"
        (,) <$> linkTarget file <*> linkTarget (fromAbsFile (dir </> [relfile|missing|]))
          `shouldReturn` (Nothing, Nothing)

  describe "describePath" $ do
    it "describes a symbolic link by where it is to, as one line that ends in a newline" $
      withSystemTempDir "patched" $ \dir -> do
        let missing = fromAbsFile (dir </> [relfile|missing|])
        replacedDiff "f" <$> describePath missing (Just "target") <*> describePath missing Nothing
          `shouldReturn` "--- a/f\n+++ b/f\n@@ -1 +0,0 @@\n-symbolic link to target\n"

    it "describes a file with one empty line differently from a missing file" $
      withSystemTempDir "patched" $ \dir -> do
        let missing = fromAbsFile (dir </> [relfile|missing|])
        let newline = fromAbsFile (dir </> [relfile|newline|])
        SB.writeFile newline "\n"
        replacedDiff "f" <$> describePath missing Nothing <*> describePath newline Nothing
          `shouldReturn` "--- a/f\n+++ b/f\n@@ -0,0 +1 @@\n+\n"

    it "says where a file does not end in a newline" $
      withSystemTempDir "patched" $ \dir -> do
        let missing = fromAbsFile (dir </> [relfile|missing|])
        let unterminated = fromAbsFile (dir </> [relfile|unterminated|])
        SB.writeFile unterminated "a\nb"
        replacedDiff "f" <$> describePath unterminated Nothing <*> describePath missing Nothing
          `shouldReturn` "--- a/f\n+++ b/f\n@@ -1,2 +0,0 @@\n-a\n-b\n\\ No newline at end of file\n"

  describe "emptyFileDiff" $
    it "names a file the build creates or removes empty, which diff shows nothing of" $
      [emptyFileDiff "NEWS" EmptyFileChangeCreated, emptyFileDiff "NEWS" EmptyFileChangeRemoved]
        `shouldBe` ["--- /dev/null\n+++ b/NEWS\n", "--- a/NEWS\n+++ /dev/null\n"]

  describe "executableOf" $
    it "tells whether the owner of a file may execute it" $
      withSystemTempDir "patched" $ \dir -> do
        let path = TE.encodeUtf8 (Text.pack (fromAbsFile (dir </> [relfile|file|])))
        SB.writeFile (fromAbsFile (dir </> [relfile|file|])) ""
        Files.setFileMode path 0o644
        readable <- executableOf <$> Files.getFileStatus path
        Files.setFileMode path 0o744
        runnable <- executableOf <$> Files.getFileStatus path
        (readable, runnable) `shouldBe` (ExecutableForbidden, ExecutableAllowed)

  describe "modeChangeDiff" $
    it "names a file the build makes executable or not without changing it, as git does" $
      [modeChangeDiff "run.sh" ExecutableForbidden ExecutableAllowed, modeChangeDiff "run.sh" ExecutableAllowed ExecutableForbidden]
        `shouldBe` [ "diff --git a/run.sh b/run.sh\nold mode 100644\nnew mode 100755\n",
                     "diff --git a/run.sh b/run.sh\nold mode 100755\nnew mode 100644\n"
                   ]
