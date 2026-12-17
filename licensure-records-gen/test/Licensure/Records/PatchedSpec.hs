{-# LANGUAGE OverloadedStrings #-}

module Licensure.Records.PatchedSpec (spec) where

import qualified Data.Map.Strict as Map
import Licensure.Records
import Licensure.Records.Patched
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
            recordEditedFiles = Nothing
          }

    it "tells what hooks edited from what the patches changed, and the backup of one patched with fuzz by when it appeared" $
      patchedRecord
        ["fix.patch"]
        Fingerprinted
          { fingerprintedUnpacked = Map.fromList [("a", "1"), ("b", "1"), ("d", "1")],
            fingerprintedPatched = Map.fromList [("a", "2"), ("b", "5"), ("d", "7"), ("a.orig", "1"), ("d.orig", "1")],
            fingerprintedAroundPatches =
              Just
                ( Map.fromList [("a", "1"), ("b", "1"), ("d", "7"), ("d.orig", "1")],
                  Map.fromList [("a", "2"), ("b", "1"), ("d", "7"), ("a.orig", "1"), ("d.orig", "1")]
                )
          }
        `shouldBe` Record
          { recordPatches = Just ["fix.patch"],
            recordFiles = ["a", "b", "d", "d.orig"],
            recordEditedFiles = Just ["b", "d", "d.orig"]
          }

  describe "replacedDiff" $
    it "diffs what is described of a path before and after, line by line, as one hunk" $
      [ replacedDiff "ext/lib" [] ["symbolic link to ../lib"],
        replacedDiff "ext/lib" ["symbolic link to old", "second"] ["symbolic link to new"],
        replacedDiff "gone" ["symbolic link to x"] []
      ]
        `shouldBe` [ "--- a/ext/lib\n+++ b/ext/lib\n@@ -0,0 +1 @@\n+symbolic link to ../lib\n",
                     "--- a/ext/lib\n+++ b/ext/lib\n@@ -1,2 +1 @@\n-symbolic link to old\n-second\n+symbolic link to new\n",
                     "--- a/gone\n+++ b/gone\n@@ -1 +0,0 @@\n-symbolic link to x\n"
                   ]

  describe "emptyFileDiff" $
    it "names a file the build creates or removes empty, which diff shows nothing of" $
      [emptyFileDiff "NEWS" EmptyFileChangeCreated, emptyFileDiff "NEWS" EmptyFileChangeRemoved]
        `shouldBe` ["--- /dev/null\n+++ b/NEWS\n", "--- a/NEWS\n+++ /dev/null\n"]
