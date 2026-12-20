{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Licensure.Records.PatchedSpec (spec) where

import Control.Monad (forM_)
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

  describe "replacedDiff"
    $ describe "diffs what is described of a path before and after, line by line, as one hunk, naming a side where the path is not there as git does"
    $ forM_
      [ ( "created",
          replacedDiff
            "ext/lib"
            Nothing
            ( Just
                DiffLines
                  { diffLinesLines = ["symbolic link to ../lib"],
                    diffLinesFinalNewline = FinalNewlinePresent
                  }
            )
        ),
        ( "replaced",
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
            )
        ),
        ( "removed",
          replacedDiff
            "gone"
            ( Just
                DiffLines
                  { diffLinesLines = ["symbolic link to x"],
                    diffLinesFinalNewline = FinalNewlinePresent
                  }
            )
            Nothing
        ),
        ( "emptied",
          replacedDiff
            "emptied"
            ( Just
                DiffLines
                  { diffLinesLines = ["symbolic link to x"],
                    diffLinesFinalNewline = FinalNewlinePresent
                  }
            )
            (Just noLines)
        )
      ]
    $ \(name, diff) ->
      it name $
        pureGoldenByteStringFile (concat ["test_resources/patched/replaced-diff/", name, ".diff"]) diff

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
        diff <- replacedDiff "f" <$> describePath missing (Just "target") <*> describePath missing Nothing
        pure (pureGoldenByteStringFile "test_resources/patched/describe-path/link.diff" diff)

    it "describes a file with one empty line differently from a missing file" $
      withSystemTempDir "patched" $ \dir -> do
        let missing = fromAbsFile (dir </> [relfile|missing|])
        diff <- replacedDiff "f" <$> describePath missing Nothing <*> describePath "test_resources/patched/describe-path/newline" Nothing
        pure (pureGoldenByteStringFile "test_resources/patched/describe-path/newline.diff" diff)

    it "describes an empty file as there, with no lines" $
      describePath "test_resources/patched/describe-path/empty" Nothing `shouldReturn` Just noLines

    it "says where a file does not end in a newline" $
      withSystemTempDir "patched" $ \dir -> do
        let missing = fromAbsFile (dir </> [relfile|missing|])
        diff <- replacedDiff "f" <$> describePath "test_resources/patched/describe-path/unterminated" Nothing <*> describePath missing Nothing
        pure (pureGoldenByteStringFile "test_resources/patched/describe-path/unterminated.diff" diff)

  describe "emptyFileDiff" $
    describe "names a file the build creates or removes empty, which diff shows nothing of" $
      forM_ [("created", EmptyFileChangeCreated), ("removed", EmptyFileChangeRemoved)] $ \(name, change) ->
        it name $
          pureGoldenByteStringFile (concat ["test_resources/patched/empty-file-diff/", name, ".diff"]) (emptyFileDiff "NEWS" change)

  describe "modeHeader"
    $ describe "says how the build changed the mode of a file as git does, and nothing where that is not recorded"
    $ forM_
      [ ("switched-to-executable", ModeChangeSwitched ExecutableForbidden ExecutableAllowed),
        ("switched-to-not-executable", ModeChangeSwitched ExecutableAllowed ExecutableForbidden),
        ("created-executable", ModeChangeCreated ExecutableAllowed),
        ("created-not-executable", ModeChangeCreated ExecutableForbidden),
        ("removed-not-executable", ModeChangeRemoved ExecutableForbidden),
        ("removed-executable", ModeChangeRemoved ExecutableAllowed),
        ("unchanged", ModeChangeNone)
      ]
    $ \(name, change) ->
      it name $
        pureGoldenByteStringFile (concat ["test_resources/patched/mode-header/", name, ".diff"]) (modeHeader "run.sh" change)

  describe "comparedFile" $ do
    it "takes what diff prints to show how the contents changed only where it is a unified diff" $ do
      text <- SB.readFile "test_resources/patched/compared-file/text/printed"
      binary <- SB.readFile "test_resources/patched/compared-file/binary/printed"
      [ comparedFile
          "a.c"
          Compared
            { comparedBefore = Just ExecutableForbidden,
              comparedAfter = Just ExecutableForbidden,
              comparedDiff = text
            },
        comparedFile
          "a.bin"
          Compared
            { comparedBefore = Just ExecutableForbidden,
              comparedAfter = Just ExecutableForbidden,
              comparedDiff = binary
            }
        ]
        `shouldBe` [ Just
                       ( ChangedFile
                           { changedFilePath = "a.c",
                             changedFileContents = ContentsChangeDiffed,
                             changedFileMode = ModeChangeNone
                           },
                         text
                       ),
                     Just
                       ( ChangedFile
                           { changedFilePath = "a.bin",
                             changedFileContents = ContentsChangeIncomparable,
                             changedFileMode = ModeChangeNone
                           },
                         binary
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

    it "takes the mode of a removed file from before" $ do
      printed <- SB.readFile "test_resources/patched/compared-file/removed/printed"
      recorded <- SB.readFile "test_resources/patched/compared-file/removed/recorded.diff"
      comparedFile
        "run.sh"
        Compared
          { comparedBefore = Just ExecutableAllowed,
            comparedAfter = Nothing,
            comparedDiff = printed
          }
        `shouldBe` Just
          ( ChangedFile
              { changedFilePath = "run.sh",
                changedFileContents = ContentsChangeDiffed,
                changedFileMode = ModeChangeRemoved ExecutableAllowed
              },
            recorded
          )

  describe "diffFiles" $ do
    let diffIn :: Path Abs Dir -> String -> Maybe FileMode -> Maybe FileMode -> IO (ChangedFile, SB.ByteString)
        diffIn dir scenario pristineMode patchedMode = do
          let pristine = fromAbsFile (dir </> [relfile|pristine|])
          let patched = fromAbsFile (dir </> [relfile|patched|])
          let write :: String -> String -> Maybe FileMode -> IO ()
              write path name = \case
                Nothing -> pure ()
                Just mode -> do
                  contents <- SB.readFile (concat ["test_resources/patched/diff-files/", scenario, "/", name])
                  SB.writeFile path contents
                  Files.setFileMode (TE.encodeUtf8 (Text.pack path)) mode
          write pristine "pristine" pristineMode
          write patched "patched" patchedMode
          diffFiles "f" (pristine <$ pristineMode) (patched <$ patchedMode)

    it "records an edit of a text file as the unified diff of it" $
      withSystemTempDir "patched" $ \dir -> do
        recorded <- SB.readFile "test_resources/patched/diff-files/text-edit/recorded.diff"
        diffIn dir "text-edit" (Just 0o644) (Just 0o644)
          `shouldReturn` ( ChangedFile
                             { changedFilePath = "f",
                               changedFileContents = ContentsChangeDiffed,
                               changedFileMode = ModeChangeNone
                             },
                           recorded
                         )

    it "records an edit of a binary file as one it cannot show" $
      withSystemTempDir "patched" $ \dir -> do
        recorded <- SB.readFile "test_resources/patched/diff-files/binary-edit/recorded.diff"
        diffIn dir "binary-edit" (Just 0o644) (Just 0o644)
          `shouldReturn` ( ChangedFile
                             { changedFilePath = "f",
                               changedFileContents = ContentsChangeIncomparable,
                               changedFileMode = ModeChangeNone
                             },
                           recorded
                         )

    it "records a change of mode alone as git writes it" $
      withSystemTempDir "patched" $ \dir -> do
        recorded <- SB.readFile "test_resources/patched/diff-files/mode-only/recorded.diff"
        diffIn dir "mode-only" (Just 0o644) (Just 0o755)
          `shouldReturn` ( ChangedFile
                             { changedFilePath = "f",
                               changedFileContents = ContentsChangeNone,
                               changedFileMode = ModeChangeSwitched ExecutableForbidden ExecutableAllowed
                             },
                           recorded
                         )

    it "records an edit of a binary file that also changes its mode as one it cannot show, though git's header comes first" $
      withSystemTempDir "patched" $ \dir -> do
        recorded <- SB.readFile "test_resources/patched/diff-files/binary-edit-and-mode/recorded.diff"
        diffIn dir "binary-edit-and-mode" (Just 0o755) (Just 0o644)
          `shouldReturn` ( ChangedFile
                             { changedFilePath = "f",
                               changedFileContents = ContentsChangeIncomparable,
                               changedFileMode = ModeChangeSwitched ExecutableAllowed ExecutableForbidden
                             },
                           recorded
                         )

    it "records the mode of an executable file the build creates" $
      withSystemTempDir "patched" $ \dir -> do
        recorded <- SB.readFile "test_resources/patched/diff-files/created-executable/recorded.diff"
        diffIn dir "created-executable" Nothing (Just 0o755)
          `shouldReturn` ( ChangedFile
                             { changedFilePath = "f",
                               changedFileContents = ContentsChangeDiffed,
                               changedFileMode = ModeChangeCreated ExecutableAllowed
                             },
                           recorded
                         )

    it "records the mode of a file the build removes" $
      withSystemTempDir "patched" $ \dir -> do
        recorded <- SB.readFile "test_resources/patched/diff-files/removed/recorded.diff"
        diffIn dir "removed" (Just 0o644) Nothing
          `shouldReturn` ( ChangedFile
                             { changedFilePath = "f",
                               changedFileContents = ContentsChangeDiffed,
                               changedFileMode = ModeChangeRemoved ExecutableForbidden
                             },
                           recorded
                         )

    it "names the side of a binary file the build creates, which is not there, as git does" $
      withSystemTempDir "patched" $ \dir -> do
        recorded <- SB.readFile "test_resources/patched/diff-files/created-binary/recorded.diff"
        diffIn dir "created-binary" Nothing (Just 0o644)
          `shouldReturn` ( ChangedFile
                             { changedFilePath = "f",
                               changedFileContents = ContentsChangeIncomparable,
                               changedFileMode = ModeChangeCreated ExecutableForbidden
                             },
                           recorded
                         )

    it "records an empty file the build creates, which diff shows nothing of" $
      withSystemTempDir "patched" $ \dir -> do
        recorded <- SB.readFile "test_resources/patched/diff-files/created-empty/recorded.diff"
        diffIn dir "created-empty" Nothing (Just 0o644)
          `shouldReturn` ( ChangedFile
                             { changedFilePath = "f",
                               changedFileContents = ContentsChangeDiffed,
                               changedFileMode = ModeChangeCreated ExecutableForbidden
                             },
                           recorded
                         )

    it "records an empty file the build removes, which diff shows nothing of" $
      withSystemTempDir "patched" $ \dir -> do
        recorded <- SB.readFile "test_resources/patched/diff-files/removed-empty/recorded.diff"
        diffIn dir "removed-empty" (Just 0o755) Nothing
          `shouldReturn` ( ChangedFile
                             { changedFilePath = "f",
                               changedFileContents = ContentsChangeDiffed,
                               changedFileMode = ModeChangeRemoved ExecutableAllowed
                             },
                           recorded
                         )

    it "fails where the files do not differ, rather than record a change that is not there" $
      withSystemTempDir "patched" $ \dir ->
        diffIn dir "no-difference" (Just 0o644) (Just 0o644) `shouldThrow` (== RecordsFailure "licensure-records: diff found no difference in f as it was and as the build left it, though its fingerprints differ.")

    it "fails where diff cannot compare the files, saying what diff said" $
      withSystemTempDir "patched" $ \dir -> do
        let pristine = fromAbsFile (dir </> [relfile|pristine|])
        diffIn dir "unreadable" (Just 0o000) (Just 0o644)
          `shouldThrow` (== RecordsFailure (unwords ["licensure-records: diff could not compare f as it was and as the build left it:", show (concat ["diff: ", pristine, ": Permission denied\n"])]))
