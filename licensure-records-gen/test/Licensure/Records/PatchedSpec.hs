{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Licensure.Records.PatchedSpec (spec) where

import qualified Data.ByteString as SB
import Data.List (isInfixOf, isPrefixOf, isSuffixOf)
import qualified Data.Map.Strict as Map
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TE
import Licensure.Records
import Licensure.Records.Failure (RecordsFailure (..))
import Licensure.Records.Fingerprint
import Licensure.Records.Patched
import Licensure.Records.Store (StoreDir (..))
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

  describe "changedFileOf" $ do
    it "records a symbolic link the build points elsewhere as git does" $
      withSystemTempDir "patched" $ \dir -> do
        let pristine = fromAbsFile (dir </> [relfile|pristine|])
        let patched = fromAbsFile (dir </> [relfile|patched|])
        Files.createSymbolicLink "old" (TE.encodeUtf8 (Text.pack pristine))
        Files.createSymbolicLink "new" (TE.encodeUtf8 (Text.pack patched))
        (changed, recorded) <- changedFileOf (StoreDir "/nix/store") "ext/lib" (Just pristine) (Just patched)
        changed
          `shouldBe` ChangedFile
            { changedFilePath = "ext/lib",
              changedFileContents = ContentsChangeDiffed,
              changedFileMode = ModeChangeNone
            }
        pure (pureGoldenByteStringFile "test_resources/patched/changed-file-of/link-retargeted.diff" recorded)

    it "records a binary file the build replaces with a symbolic link as one it cannot show" $
      withSystemTempDir "patched" $ \dir -> do
        let pristine = fromAbsFile (dir </> [relfile|pristine|])
        let patched = fromAbsFile (dir </> [relfile|patched|])
        SB.writeFile pristine "\0binary\n"
        Files.createSymbolicLink "new" (TE.encodeUtf8 (Text.pack patched))
        (changed, recorded) <- changedFileOf (StoreDir "/nix/store") "lib.so" (Just pristine) (Just patched)
        changed
          `shouldBe` ChangedFile
            { changedFilePath = "lib.so",
              changedFileContents = ContentsChangeIncomparable,
              changedFileMode = ModeChangeNone
            }
        pure (pureGoldenByteStringFile "test_resources/patched/changed-file-of/binary-to-link.diff" recorded)

  describe "comparedFile" $ do
    it "takes what git diff prints to show how the contents changed only where it has a hunk, not where it says a binary file differs" $ do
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

    it "finds no change where git diff prints nothing and the mode stayed" $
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
      let compared =
            comparedFile
              "run.sh"
              Compared
                { comparedBefore = Just ExecutableAllowed,
                  comparedAfter = Nothing,
                  comparedDiff = printed
                }
      fst <$> compared
        `shouldBe` Just
          ChangedFile
            { changedFilePath = "run.sh",
              changedFileContents = ContentsChangeDiffed,
              changedFileMode = ModeChangeRemoved ExecutableAllowed
            }
      pure (pureGoldenByteStringFile "test_resources/patched/compared-file/removed/recorded.diff" (maybe SB.empty snd compared))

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
        (changed, recorded) <- diffIn dir "text-edit" (Just 0o644) (Just 0o644)
        changed
          `shouldBe` ChangedFile
            { changedFilePath = "f",
              changedFileContents = ContentsChangeDiffed,
              changedFileMode = ModeChangeNone
            }
        pure (pureGoldenByteStringFile "test_resources/patched/diff-files/text-edit/recorded.diff" recorded)

    it "records an edit of a text file that also changes its mode as git does" $
      withSystemTempDir "patched" $ \dir -> do
        (changed, recorded) <- diffIn dir "text-edit-and-mode" (Just 0o644) (Just 0o755)
        changed
          `shouldBe` ChangedFile
            { changedFilePath = "f",
              changedFileContents = ContentsChangeDiffed,
              changedFileMode = ModeChangeSwitched ExecutableForbidden ExecutableAllowed
            }
        pure (pureGoldenByteStringFile "test_resources/patched/diff-files/text-edit-and-mode/recorded.diff" recorded)

    it "records an edit of a binary file as one it cannot show" $
      withSystemTempDir "patched" $ \dir -> do
        (changed, recorded) <- diffIn dir "binary-edit" (Just 0o644) (Just 0o644)
        changed
          `shouldBe` ChangedFile
            { changedFilePath = "f",
              changedFileContents = ContentsChangeIncomparable,
              changedFileMode = ModeChangeNone
            }
        pure (pureGoldenByteStringFile "test_resources/patched/diff-files/binary-edit/recorded.diff" recorded)

    it "records a change of mode alone as git writes it" $
      withSystemTempDir "patched" $ \dir -> do
        (changed, recorded) <- diffIn dir "mode-only" (Just 0o644) (Just 0o755)
        changed
          `shouldBe` ChangedFile
            { changedFilePath = "f",
              changedFileContents = ContentsChangeNone,
              changedFileMode = ModeChangeSwitched ExecutableForbidden ExecutableAllowed
            }
        pure (pureGoldenByteStringFile "test_resources/patched/diff-files/mode-only/recorded.diff" recorded)

    it "records an edit of a binary file that also changes its mode as one it cannot show" $
      withSystemTempDir "patched" $ \dir -> do
        (changed, recorded) <- diffIn dir "binary-edit-and-mode" (Just 0o755) (Just 0o644)
        changed
          `shouldBe` ChangedFile
            { changedFilePath = "f",
              changedFileContents = ContentsChangeIncomparable,
              changedFileMode = ModeChangeSwitched ExecutableAllowed ExecutableForbidden
            }
        pure (pureGoldenByteStringFile "test_resources/patched/diff-files/binary-edit-and-mode/recorded.diff" recorded)

    it "records the mode of an executable file the build creates" $
      withSystemTempDir "patched" $ \dir -> do
        (changed, recorded) <- diffIn dir "created-executable" Nothing (Just 0o755)
        changed
          `shouldBe` ChangedFile
            { changedFilePath = "f",
              changedFileContents = ContentsChangeDiffed,
              changedFileMode = ModeChangeCreated ExecutableAllowed
            }
        pure (pureGoldenByteStringFile "test_resources/patched/diff-files/created-executable/recorded.diff" recorded)

    it "records the mode of a file the build removes" $
      withSystemTempDir "patched" $ \dir -> do
        (changed, recorded) <- diffIn dir "removed" (Just 0o644) Nothing
        changed
          `shouldBe` ChangedFile
            { changedFilePath = "f",
              changedFileContents = ContentsChangeDiffed,
              changedFileMode = ModeChangeRemoved ExecutableForbidden
            }
        pure (pureGoldenByteStringFile "test_resources/patched/diff-files/removed/recorded.diff" recorded)

    it "names the side of a binary file the build creates, which is not there, as git does" $
      withSystemTempDir "patched" $ \dir -> do
        (changed, recorded) <- diffIn dir "created-binary" Nothing (Just 0o644)
        changed
          `shouldBe` ChangedFile
            { changedFilePath = "f",
              changedFileContents = ContentsChangeIncomparable,
              changedFileMode = ModeChangeCreated ExecutableForbidden
            }
        pure (pureGoldenByteStringFile "test_resources/patched/diff-files/created-binary/recorded.diff" recorded)

    it "records an empty file the build creates, which shows no lines of it" $
      withSystemTempDir "patched" $ \dir -> do
        (changed, recorded) <- diffIn dir "created-empty" Nothing (Just 0o644)
        changed
          `shouldBe` ChangedFile
            { changedFilePath = "f",
              changedFileContents = ContentsChangeDiffed,
              changedFileMode = ModeChangeCreated ExecutableForbidden
            }
        pure (pureGoldenByteStringFile "test_resources/patched/diff-files/created-empty/recorded.diff" recorded)

    it "records an empty file the build removes, which shows no lines of it" $
      withSystemTempDir "patched" $ \dir -> do
        (changed, recorded) <- diffIn dir "removed-empty" (Just 0o755) Nothing
        changed
          `shouldBe` ChangedFile
            { changedFilePath = "f",
              changedFileContents = ContentsChangeDiffed,
              changedFileMode = ModeChangeRemoved ExecutableAllowed
            }
        pure (pureGoldenByteStringFile "test_resources/patched/diff-files/removed-empty/recorded.diff" recorded)

    it "fails where the files do not differ, rather than record a change that is not there" $
      withSystemTempDir "patched" $ \dir ->
        diffIn dir "no-difference" (Just 0o644) (Just 0o644) `shouldThrow` (== RecordsFailure "licensure-records: git diff found no difference in f as it was and as the build left it, though its fingerprints differ.")

    it "fails where it cannot read a file to compare it, saying which and why" $
      withSystemTempDir "patched" $ \dir -> do
        let pristine = fromAbsFile (dir </> [relfile|pristine|])
        diffIn dir "unreadable" (Just 0o000) (Just 0o644)
          `shouldThrow` ( \(RecordsFailure message) ->
                            "licensure-records: could not lay out f to compare it: " `isPrefixOf` message
                              && pristine `isInfixOf` message
                              && "(Permission denied)" `isSuffixOf` message
                        )
