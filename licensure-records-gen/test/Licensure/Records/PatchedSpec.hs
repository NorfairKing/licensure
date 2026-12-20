{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Licensure.Records.PatchedSpec (spec) where

import qualified Data.ByteString as SB
import qualified Data.Map.Strict as Map
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TE
import Licensure.Records
import Licensure.Records.Diff
import Licensure.Records.Failure (RecordsFailure (..))
import Licensure.Records.Fingerprint
import Licensure.Records.Patched
import Path
import Path.IO (withSystemTempDir)
import qualified System.Posix.Files.ByteString as Files
import System.Posix.Types (FileMode)
import Test.Syd

spec :: Spec
spec = do
  describe "patchedFiles" $ do
    it "lists every file that differs, a .orig file as much as any, and cannot tell what hooks edited, without the fingerprints around the patches that tell a backup GNU patch made from a file a hook made" $
      patchedFiles
        Fingerprinted
          { fingerprintedUnpacked =
              Map.fromList
                [ ("a", FingerprintFile ExecutableForbidden (Sha256 "1")),
                  ("b", FingerprintFile ExecutableForbidden (Sha256 "1")),
                  ("gone", FingerprintFile ExecutableForbidden (Sha256 "1")),
                  ("run", FingerprintFile ExecutableForbidden (Sha256 "1")),
                  ("link", FingerprintLink (Sha256 "1"))
                ],
            fingerprintedPatched =
              Map.fromList
                [ ("a", FingerprintFile ExecutableForbidden (Sha256 "2")),
                  ("b", FingerprintFile ExecutableForbidden (Sha256 "1")),
                  ("c", FingerprintFile ExecutableForbidden (Sha256 "3")),
                  ("a.orig", FingerprintFile ExecutableForbidden (Sha256 "1")),
                  ("b.orig", FingerprintFile ExecutableForbidden (Sha256 "9")),
                  ("run", FingerprintFile ExecutableAllowed (Sha256 "1")),
                  ("link", FingerprintFile ExecutableForbidden (Sha256 "1"))
                ],
            fingerprintedAroundPatches = Nothing
          }
        `shouldBe` PatchedFiles
          { patchedFilesChanged = ["a", "a.orig", "b.orig", "c", "gone", "link", "run"],
            patchedFilesEdited = Nothing
          }

    it "tells what hooks edited from what the patches changed, and the backup of one patched with fuzz by when it appeared" $
      patchedFiles
        Fingerprinted
          { fingerprintedUnpacked =
              Map.fromList
                [ ("a", FingerprintFile ExecutableForbidden (Sha256 "1")),
                  ("b", FingerprintFile ExecutableForbidden (Sha256 "1")),
                  ("d", FingerprintFile ExecutableForbidden (Sha256 "1"))
                ],
            fingerprintedPatched =
              Map.fromList
                [ ("a", FingerprintFile ExecutableForbidden (Sha256 "2")),
                  ("b", FingerprintFile ExecutableForbidden (Sha256 "5")),
                  ("d", FingerprintFile ExecutableForbidden (Sha256 "7")),
                  ("a.orig", FingerprintFile ExecutableForbidden (Sha256 "1")),
                  ("d.orig", FingerprintFile ExecutableForbidden (Sha256 "1"))
                ],
            fingerprintedAroundPatches =
              Just
                AroundPatches
                  { aroundPatchesBefore =
                      Map.fromList
                        [ ("a", FingerprintFile ExecutableForbidden (Sha256 "1")),
                          ("b", FingerprintFile ExecutableForbidden (Sha256 "1")),
                          ("d", FingerprintFile ExecutableForbidden (Sha256 "7")),
                          ("d.orig", FingerprintFile ExecutableForbidden (Sha256 "1"))
                        ],
                    aroundPatchesAfter =
                      Map.fromList
                        [ ("a", FingerprintFile ExecutableForbidden (Sha256 "2")),
                          ("b", FingerprintFile ExecutableForbidden (Sha256 "1")),
                          ("d", FingerprintFile ExecutableForbidden (Sha256 "7")),
                          ("a.orig", FingerprintFile ExecutableForbidden (Sha256 "1")),
                          ("d.orig", FingerprintFile ExecutableForbidden (Sha256 "1"))
                        ]
                  }
          }
        `shouldBe` PatchedFiles
          { patchedFilesChanged = ["a", "b", "d", "d.orig"],
            patchedFilesEdited = Just ["b", "d", "d.orig"]
          }

    it "lists a .orig file that unpacking left, though a hook removed it and the patches made it again as the original was" $
      patchedFiles
        Fingerprinted
          { fingerprintedUnpacked = Map.fromList [("a", FingerprintFile ExecutableForbidden (Sha256 "1")), ("a.orig", FingerprintFile ExecutableForbidden (Sha256 "0"))],
            fingerprintedPatched = Map.fromList [("a", FingerprintFile ExecutableForbidden (Sha256 "2")), ("a.orig", FingerprintFile ExecutableForbidden (Sha256 "1"))],
            fingerprintedAroundPatches =
              Just
                AroundPatches
                  { aroundPatchesBefore = Map.fromList [("a", FingerprintFile ExecutableForbidden (Sha256 "1"))],
                    aroundPatchesAfter = Map.fromList [("a", FingerprintFile ExecutableForbidden (Sha256 "2")), ("a.orig", FingerprintFile ExecutableForbidden (Sha256 "1"))]
                  }
          }
        `shouldBe` PatchedFiles
          { patchedFilesChanged = ["a", "a.orig"],
            patchedFilesEdited = Just ["a.orig"]
          }

    it "lists a .orig file that hooks made, that hooks changed after the patches, or whose original was not there before the patches" $
      patchedFiles
        Fingerprinted
          { fingerprintedUnpacked = Map.fromList [("x", FingerprintFile ExecutableForbidden (Sha256 "1")), ("y", FingerprintFile ExecutableForbidden (Sha256 "1"))],
            fingerprintedPatched = Map.fromList [("x", FingerprintFile ExecutableForbidden (Sha256 "2")), ("y", FingerprintFile ExecutableForbidden (Sha256 "1")), ("y.orig", FingerprintFile ExecutableForbidden (Sha256 "1")), ("x.orig", FingerprintFile ExecutableForbidden (Sha256 "9")), ("z.orig", FingerprintFile ExecutableForbidden (Sha256 "1"))],
            fingerprintedAroundPatches =
              Just
                AroundPatches
                  { aroundPatchesBefore = Map.fromList [("x", FingerprintFile ExecutableForbidden (Sha256 "1")), ("y", FingerprintFile ExecutableForbidden (Sha256 "1")), ("y.orig", FingerprintFile ExecutableForbidden (Sha256 "1"))],
                    aroundPatchesAfter = Map.fromList [("x", FingerprintFile ExecutableForbidden (Sha256 "2")), ("y", FingerprintFile ExecutableForbidden (Sha256 "1")), ("y.orig", FingerprintFile ExecutableForbidden (Sha256 "1")), ("x.orig", FingerprintFile ExecutableForbidden (Sha256 "1")), ("z.orig", FingerprintFile ExecutableForbidden (Sha256 "1"))]
                  }
          }
        `shouldBe` PatchedFiles
          { patchedFilesChanged = ["x", "x.orig", "y.orig", "z.orig"],
            patchedFilesEdited = Just ["x.orig", "y.orig"]
          }

  describe "replacedDiff" $
    it "diffs what is described of a path before and after, line by line, as one hunk, naming a side where the path is not there as git does" $
      [ replacedDiff
          "ext/lib"
          Nothing
          ( Just
              DiffLines
                { diffLinesLines = ["symbolic link to ../lib"],
                  diffLinesFinalNewline = FinalNewlinePresent
                }
          ),
        replacedDiff
          "ext/lib"
          ( Just
              DiffLines
                { diffLinesLines = ["symbolic link to old", "second"],
                  diffLinesFinalNewline = FinalNewlinePresent
                }
          )
          ( Just
              DiffLines
                { diffLinesLines = ["symbolic link to new"],
                  diffLinesFinalNewline = FinalNewlinePresent
                }
          ),
        replacedDiff
          "gone"
          ( Just
              DiffLines
                { diffLinesLines = ["symbolic link to x"],
                  diffLinesFinalNewline = FinalNewlinePresent
                }
          )
          Nothing,
        replacedDiff
          "emptied"
          ( Just
              DiffLines
                { diffLinesLines = ["symbolic link to x"],
                  diffLinesFinalNewline = FinalNewlinePresent
                }
          )
          (Just noLines)
      ]
        `shouldBe` [ "--- /dev/null\n+++ b/ext/lib\n@@ -0,0 +1 @@\n+symbolic link to ../lib\n",
                     "--- a/ext/lib\n+++ b/ext/lib\n@@ -1,2 +1 @@\n-symbolic link to old\n-second\n+symbolic link to new\n",
                     "--- a/gone\n+++ /dev/null\n@@ -1 +0,0 @@\n-symbolic link to x\n",
                     "--- a/emptied\n+++ b/emptied\n@@ -1 +0,0 @@\n-symbolic link to x\n"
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
          `shouldReturn` "--- a/f\n+++ /dev/null\n@@ -1 +0,0 @@\n-symbolic link to target\n"

    it "describes a file with one empty line differently from a missing file" $
      withSystemTempDir "patched" $ \dir -> do
        let missing = fromAbsFile (dir </> [relfile|missing|])
        let newline = fromAbsFile (dir </> [relfile|newline|])
        SB.writeFile newline "\n"
        replacedDiff "f" <$> describePath missing Nothing <*> describePath newline Nothing
          `shouldReturn` "--- /dev/null\n+++ b/f\n@@ -0,0 +1 @@\n+\n"

    it "describes an empty file as there, with no lines" $
      withSystemTempDir "patched" $ \dir -> do
        let empty = fromAbsFile (dir </> [relfile|empty|])
        SB.writeFile empty ""
        describePath empty Nothing `shouldReturn` Just noLines

    it "says where a file does not end in a newline" $
      withSystemTempDir "patched" $ \dir -> do
        let missing = fromAbsFile (dir </> [relfile|missing|])
        let unterminated = fromAbsFile (dir </> [relfile|unterminated|])
        SB.writeFile unterminated "a\nb"
        replacedDiff "f" <$> describePath unterminated Nothing <*> describePath missing Nothing
          `shouldReturn` "--- a/f\n+++ /dev/null\n@@ -1,2 +0,0 @@\n-a\n-b\n\\ No newline at end of file\n"

  describe "emptyFileDiff" $
    it "names a file the build creates or removes empty, which diff shows nothing of" $
      [emptyFileDiff "NEWS" EmptyFileChangeCreated, emptyFileDiff "NEWS" EmptyFileChangeRemoved]
        `shouldBe` ["--- /dev/null\n+++ b/NEWS\n", "--- a/NEWS\n+++ /dev/null\n"]

  describe "modeHeader" $
    it "says how the build changed the mode of a file as git does, and nothing where that is not recorded" $
      [ modeHeader "run.sh" (ModeChangeSwitched ExecutableForbidden ExecutableAllowed),
        modeHeader "run.sh" (ModeChangeSwitched ExecutableAllowed ExecutableForbidden),
        modeHeader "run.sh" (ModeChangeCreated ExecutableAllowed),
        modeHeader "run.sh" (ModeChangeCreated ExecutableForbidden),
        modeHeader "run.sh" (ModeChangeRemoved ExecutableForbidden),
        modeHeader "run.sh" (ModeChangeRemoved ExecutableAllowed),
        modeHeader "run.sh" ModeChangeNone
      ]
        `shouldBe` [ "diff --git a/run.sh b/run.sh\nold mode 100644\nnew mode 100755\n",
                     "diff --git a/run.sh b/run.sh\nold mode 100755\nnew mode 100644\n",
                     "diff --git a/run.sh b/run.sh\nnew file mode 100755\n",
                     "diff --git a/run.sh b/run.sh\nnew file mode 100644\n",
                     "diff --git a/run.sh b/run.sh\ndeleted file mode 100644\n",
                     "diff --git a/run.sh b/run.sh\ndeleted file mode 100755\n",
                     ""
                   ]

  describe "comparedFile" $ do
    it "takes what diff prints to show how the contents changed only where it is a unified diff" $
      [ comparedFile
          "a.c"
          Compared
            { comparedBefore = Just ExecutableForbidden,
              comparedAfter = Just ExecutableForbidden,
              comparedDiff = "--- a/a.c\n+++ b/a.c\n"
            },
        comparedFile
          "a.bin"
          Compared
            { comparedBefore = Just ExecutableForbidden,
              comparedAfter = Just ExecutableForbidden,
              comparedDiff = "Binary files a/a.bin and b/a.bin differ\n"
            }
      ]
        `shouldBe` [ Just
                       ( ChangedFile
                           { changedFilePath = "a.c",
                             changedFileContents = ContentsChangeDiffed,
                             changedFileMode = ModeChangeNone
                           },
                         "--- a/a.c\n+++ b/a.c\n"
                       ),
                     Just
                       ( ChangedFile
                           { changedFilePath = "a.bin",
                             changedFileContents = ContentsChangeIncomparable,
                             changedFileMode = ModeChangeNone
                           },
                         "Binary files a/a.bin and b/a.bin differ\n"
                       )
                   ]

    it "finds no change where diff prints nothing and the mode stayed" $
      comparedFile
        "a.c"
        Compared
          { comparedBefore = Just ExecutableAllowed,
            comparedAfter = Just ExecutableAllowed,
            comparedDiff = ""
          }
        `shouldBe` Nothing

    it "takes the mode of a removed file from before" $
      comparedFile
        "run.sh"
        Compared
          { comparedBefore = Just ExecutableAllowed,
            comparedAfter = Nothing,
            comparedDiff = "--- a/run.sh\n+++ b/run.sh\n@@ -1 +0,0 @@\n-x\n"
          }
        `shouldBe` Just
          ( ChangedFile
              { changedFilePath = "run.sh",
                changedFileContents = ContentsChangeDiffed,
                changedFileMode = ModeChangeRemoved ExecutableAllowed
              },
            "diff --git a/run.sh b/run.sh\ndeleted file mode 100755\n--- a/run.sh\n+++ b/run.sh\n@@ -1 +0,0 @@\n-x\n"
          )

  describe "diffFiles" $ do
    let diffIn :: Path Abs Dir -> Maybe (SB.ByteString, FileMode) -> Maybe (SB.ByteString, FileMode) -> IO (ChangedFile, SB.ByteString)
        diffIn dir pristineFile patchedFile = do
          let pristine = fromAbsFile (dir </> [relfile|pristine|])
          let patched = fromAbsFile (dir </> [relfile|patched|])
          let write :: String -> Maybe (SB.ByteString, FileMode) -> IO ()
              write path = \case
                Nothing -> pure ()
                Just (contents, mode) -> do
                  SB.writeFile path contents
                  Files.setFileMode (TE.encodeUtf8 (Text.pack path)) mode
          write pristine pristineFile
          write patched patchedFile
          diffFiles "f" (pristine <$ pristineFile) (patched <$ patchedFile)

    it "records an edit of a text file as the unified diff of it" $
      withSystemTempDir "patched" $ \dir ->
        diffIn dir (Just ("a\n", 0o644)) (Just ("b\n", 0o644))
          `shouldReturn` ( ChangedFile
                             { changedFilePath = "f",
                               changedFileContents = ContentsChangeDiffed,
                               changedFileMode = ModeChangeNone
                             },
                           "--- a/f\n+++ b/f\n@@ -1 +1 @@\n-a\n+b\n"
                         )

    it "records an edit of a binary file as one it cannot show" $
      withSystemTempDir "patched" $ \dir ->
        diffIn dir (Just ("a\0b", 0o644)) (Just ("a\0c", 0o644))
          `shouldReturn` ( ChangedFile
                             { changedFilePath = "f",
                               changedFileContents = ContentsChangeIncomparable,
                               changedFileMode = ModeChangeNone
                             },
                           "Binary files a/f and b/f differ\n"
                         )

    it "records a change of mode alone as git writes it" $
      withSystemTempDir "patched" $ \dir ->
        diffIn dir (Just ("a\n", 0o644)) (Just ("a\n", 0o755))
          `shouldReturn` ( ChangedFile
                             { changedFilePath = "f",
                               changedFileContents = ContentsChangeNone,
                               changedFileMode = ModeChangeSwitched ExecutableForbidden ExecutableAllowed
                             },
                           "diff --git a/f b/f\nold mode 100644\nnew mode 100755\n"
                         )

    it "records an edit of a binary file that also changes its mode as one it cannot show, though git's header comes first" $
      withSystemTempDir "patched" $ \dir ->
        diffIn dir (Just ("a\0b", 0o755)) (Just ("a\0c", 0o644))
          `shouldReturn` ( ChangedFile
                             { changedFilePath = "f",
                               changedFileContents = ContentsChangeIncomparable,
                               changedFileMode = ModeChangeSwitched ExecutableAllowed ExecutableForbidden
                             },
                           "diff --git a/f b/f\nold mode 100755\nnew mode 100644\nBinary files a/f and b/f differ\n"
                         )

    it "records the mode of an executable file the build creates" $
      withSystemTempDir "patched" $ \dir ->
        diffIn dir Nothing (Just ("#!/bin/sh\n", 0o755))
          `shouldReturn` ( ChangedFile
                             { changedFilePath = "f",
                               changedFileContents = ContentsChangeDiffed,
                               changedFileMode = ModeChangeCreated ExecutableAllowed
                             },
                           "diff --git a/f b/f\nnew file mode 100755\n--- /dev/null\n+++ b/f\n@@ -0,0 +1 @@\n+#!/bin/sh\n"
                         )

    it "records the mode of a file the build removes" $
      withSystemTempDir "patched" $ \dir ->
        diffIn dir (Just ("a\n", 0o644)) Nothing
          `shouldReturn` ( ChangedFile
                             { changedFilePath = "f",
                               changedFileContents = ContentsChangeDiffed,
                               changedFileMode = ModeChangeRemoved ExecutableForbidden
                             },
                           "diff --git a/f b/f\ndeleted file mode 100644\n--- a/f\n+++ /dev/null\n@@ -1 +0,0 @@\n-a\n"
                         )

    it "names the side of a binary file the build creates, which is not there, as git does" $
      withSystemTempDir "patched" $ \dir ->
        diffIn dir Nothing (Just ("a\0b", 0o644))
          `shouldReturn` ( ChangedFile
                             { changedFilePath = "f",
                               changedFileContents = ContentsChangeIncomparable,
                               changedFileMode = ModeChangeCreated ExecutableForbidden
                             },
                           "diff --git a/f b/f\nnew file mode 100644\nBinary files /dev/null and b/f differ\n"
                         )

    it "records an empty file the build creates, which diff shows nothing of" $
      withSystemTempDir "patched" $ \dir ->
        diffIn dir Nothing (Just ("", 0o644))
          `shouldReturn` ( ChangedFile
                             { changedFilePath = "f",
                               changedFileContents = ContentsChangeDiffed,
                               changedFileMode = ModeChangeCreated ExecutableForbidden
                             },
                           "diff --git a/f b/f\nnew file mode 100644\n--- /dev/null\n+++ b/f\n"
                         )

    it "records an empty file the build removes, which diff shows nothing of" $
      withSystemTempDir "patched" $ \dir ->
        diffIn dir (Just ("", 0o755)) Nothing
          `shouldReturn` ( ChangedFile
                             { changedFilePath = "f",
                               changedFileContents = ContentsChangeDiffed,
                               changedFileMode = ModeChangeRemoved ExecutableAllowed
                             },
                           "diff --git a/f b/f\ndeleted file mode 100755\n--- a/f\n+++ /dev/null\n"
                         )

    it "fails where the files do not differ, rather than record a change that is not there" $
      withSystemTempDir "patched" $ \dir ->
        diffIn dir (Just ("a\n", 0o644)) (Just ("a\n", 0o644)) `shouldThrow` (== RecordsFailure "licensure-records: diff found no difference in f as it was and as the build left it, though its fingerprints differ.")

    it "fails where diff cannot compare the files, saying what diff said" $
      withSystemTempDir "patched" $ \dir -> do
        let pristine = fromAbsFile (dir </> [relfile|pristine|])
        diffIn dir (Just ("a\n", 0o000)) (Just ("b\n", 0o644))
          `shouldThrow` (== RecordsFailure (unwords ["licensure-records: diff could not compare f as it was and as the build left it:", show (concat ["diff: ", pristine, ": Permission denied\n"])]))
