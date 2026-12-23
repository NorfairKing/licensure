{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Licensure.Records.RunSpec (spec) where

import Control.Monad (forM_)
import qualified Data.ByteString as SB
import Data.List (sort)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TE
import Licensure.Records
import Licensure.Records.OptParse
import Licensure.Records.Run
import Path
import Path.IO (createDirLink, createFileLink, doesDirExist, ensureDir, listDirRecurRel, resolveFile', withSystemTempDir)
import qualified System.Posix.Files as Files
import System.Process.Typed (proc, runProcess_)
import Test.Syd

spec :: Spec
spec = do
  describe "runLate" $ do
    it "records every script an output installs that names a store path, with a diff that adds it with the hashes of those paths replaced" $
      withSystemTempDir "run" $ \tmp -> do
        let store = tmp </> [reldir|store|]
        let output = store </> [reldir|0123456789abcdefghijklmnopqrstuv-tool|]
        ensureDir (output </> [reldir|bin|])
        let script = output </> [relfile|bin/tool|]
        let storeText = Text.dropWhileEnd (== '/') (Text.pack (fromAbsDir store))
        SB.writeFile (fromAbsFile script) (TE.encodeUtf8 (Text.concat ["#!", storeText, "/0123456789abcdefghijklmnopqrstuv-bash/bin/sh\n"]))
        Files.setFileMode (fromAbsFile script) 0o755
        let outputsFile = tmp </> [relfile|outputs|]
        SB.writeFile (fromAbsFile outputsFile) (TE.encodeUtf8 (Text.concat ["out\t", Text.dropWhileEnd (== '/') (Text.pack (fromAbsDir output)), "\n"]))
        let outDir = tmp </> [reldir|record|]
        runLate
          LateSettings
            { lateSettingsOutputsFile = outputsFile,
              lateSettingsStoreDir = store,
              lateSettingsOutDir = outDir
            }
        readRecord outDir
          `shouldReturn` ( Record
                             { recordPatches = Just [],
                               recordFiles =
                                 [ ChangedFile
                                     { changedFilePath = "$out/bin/tool",
                                       changedFileContents = ContentsChangeDiffed,
                                       changedFileMode = ModeChangeNone
                                     }
                                 ],
                               recordEditedFiles = Just ["$out/bin/tool"],
                               recordSourceSubdir = Nothing
                             },
                           [TE.encodeUtf8 (Text.concat ["diff --git a/$out/bin/tool b/$out/bin/tool\nnew file mode 100755\nindex 0000000..eeeeeee\n--- /dev/null\n+++ b/$out/bin/tool\n@@ -0,0 +1 @@\n+#!", storeText, "/eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee-bash/bin/sh\n"])]
                         )

    it "fails on a line of the outputs that is not an output name, a tab and a store path" $
      withSystemTempDir "run" $ \tmp -> do
        outputsFile <- resolveFile' "test_resources/run/late/outputs-without-tab"
        runLate
          LateSettings
            { lateSettingsOutputsFile = outputsFile,
              lateSettingsStoreDir = tmp,
              lateSettingsOutDir = tmp </> [reldir|record|]
            }
          `shouldThrow` (== RecordsFailure "Not an output name, a tab and a store path: out /nix/store/0123456789abcdefghijklmnopqrstuv-tool")

    it "fails on outputs that are not UTF-8, naming where they are" $
      withSystemTempDir "run" $ \tmp -> do
        outputsFile <- resolveFile' "test_resources/run/late/outputs-not-utf8"
        runLate
          LateSettings
            { lateSettingsOutputsFile = outputsFile,
              lateSettingsStoreDir = tmp,
              lateSettingsOutDir = tmp </> [reldir|record|]
            }
          `shouldThrow` (== RecordsFailure (unwords [fromAbsFile outputsFile, "is not UTF-8."]))

  describe "runPrepare" $
    it "makes the top of the build that unpacking alone runs in and a directory for each output, beside what is already there" $
      withSystemTempDir "run" $ \tmp -> do
        let work = tmp </> [reldir|work|]
        ensureDir (work </> [reldir|outputs/out|])
        SB.writeFile (fromAbsFile (work </> [relfile|outputs/out/kept|])) "kept"
        runPrepare
          PrepareSettings
            { prepareSettingsPristineTop = work </> [reldir|pristine|],
              prepareSettingsOutputDirs = [work </> [reldir|outputs/out|], work </> [reldir|outputs/dev|]]
            }
        (dirs, files) <- listDirRecurRel work
        (sort dirs, files)
          `shouldBe` ( [[reldir|outputs/|], [reldir|outputs/dev/|], [reldir|outputs/out/|], [reldir|pristine/|]],
                       [[relfile|outputs/out/kept|]]
                     )

  describe "runPatched" $ do
    -- nixpkgs unpacks the Linux kernel into its dev output, so a record that
    -- kept that output would hold the whole of its source.
    it "keeps nothing in an output other than the record's, though the source was unpacked into it" $
      withSystemTempDir "run" $ \tmp -> do
        let workDir = tmp </> [reldir|work|]
        let buildTop = tmp </> [reldir|build|]
        let pristine = tmp </> [reldir|pristine/source|]
        let devDir = tmp </> [reldir|outputs/dev|]
        let source = devDir </> [reldir|src/source|]
        let outDir = tmp </> [reldir|outputs/out|]
        mapM_ ensureDir [workDir, buildTop]
        runProcess_ (proc "cp" ["-R", "test_resources/run/patched/unpacked-into-output/unpacked/.", fromAbsDir tmp])
        runProcess_ (proc "chmod" ["-R", "u+w", fromAbsDir tmp])
        runPristine
          PristineSettings
            { pristineSettingsWorkDir = workDir,
              pristineSettingsSourceRoot = pristine,
              pristineSettingsSourceRootName = "source",
              pristineSettingsBuildTop = buildTop
            }
        runProcess_ (proc "cp" ["-R", "test_resources/run/patched/unpacked-into-output/built/.", fromAbsDir tmp])
        runProcess_ (proc "chmod" ["-R", "u+w", fromAbsDir tmp])
        -- Unpacking can leave a directory that cannot be written, and a link to
        -- one elsewhere, which is not the output's to change.
        Files.setFileMode (fromAbsDir (devDir </> [reldir|src|])) 0o555
        let elsewhere = tmp </> [reldir|elsewhere|]
        ensureDir elsewhere
        Files.setFileMode (fromAbsDir elsewhere) 0o555
        createDirLink elsewhere (devDir </> [reldir|link|])
        runPatched
          PatchedSettings
            { patchedSettingsWorkDir = workDir,
              patchedSettingsSourceRoot = source,
              patchedSettingsSourceRootName = "source",
              patchedSettingsPatches = [],
              patchedSettingsStoreDir = tmp </> [reldir|store|],
              patchedSettingsOutputDirs = [outDir, devDir],
              patchedSettingsOutDir = outDir
            }
        (record, diffs) <- readRecord outDir
        (_, kept) <- listDirRecurRel devDir
        elsewhereStatus <- Files.getFileStatus (fromAbsDir elsewhere)
        (map changedFilePath (recordFiles record), length diffs, kept, Files.intersectFileModes (Files.fileMode elsewhereStatus) 0o777)
          `shouldBe` (["a.c"], 1, [], 0o555)

    it "records every file of the source that the build changed from what unpacking alone left, with its diff, and makes the output directories" $ stagedGolden $ \golden ->
      withSystemTempDir "run" $ \tmp -> do
        let workDir = tmp </> [reldir|work|]
        let buildTop = tmp </> [reldir|build|]
        let pristine = tmp </> [reldir|pristine/source|]
        let source = buildTop </> [reldir|source|]
        let store = tmp </> [reldir|store|]
        let storeText = Text.dropWhileEnd (== '/') (Text.pack (fromAbsDir store))
        mapM_ ensureDir [workDir, buildTop, pristine]
        SB.writeFile (fromAbsFile (buildTop </> [relfile|env-vars|])) ""
        runProcess_ (proc "cp" ["-R", "test_resources/run/patched/every-file/unpacked/.", fromAbsDir tmp])
        runProcess_ (proc "chmod" ["-R", "u+w", fromAbsDir tmp])
        createFileLink [relfile|a.c|] (pristine </> [relfile|link|])
        createFileLink [relfile|b.c|] (pristine </> [relfile|l2f|])
        runPristine
          PristineSettings
            { pristineSettingsWorkDir = workDir,
              pristineSettingsSourceRoot = pristine,
              pristineSettingsSourceRootName = "source",
              pristineSettingsBuildTop = buildTop
            }
        ensureDir source
        runProcess_ (proc "cp" ["-R", "test_resources/run/patched/every-file/built/.", fromAbsDir tmp])
        runProcess_ (proc "chmod" ["-R", "u+w", fromAbsDir tmp])
        -- This names the store of the test, which is a temporary directory, so
        -- it cannot be a file of its own.
        SB.writeFile (fromAbsFile (source </> [relfile|a.c|])) (TE.encodeUtf8 (Text.concat ["two ", storeText, "/0123456789abcdefghijklmnopqrstuv-x\n"]))
        createFileLink [relfile|b.c|] (source </> [relfile|link|])
        createFileLink [relfile|a.c|] (source </> [relfile|f2l|])
        let outputDir = tmp </> [reldir|outputs/out|]
        let outDir = tmp </> [reldir|record|]
        runPatched
          PatchedSettings
            { patchedSettingsWorkDir = workDir,
              patchedSettingsSourceRoot = source,
              patchedSettingsSourceRootName = "source",
              patchedSettingsPatches = ["fix.patch"],
              patchedSettingsStoreDir = store,
              patchedSettingsOutputDirs = [outputDir],
              patchedSettingsOutDir = outDir
            }
        let goldens = map ("test_resources/run/patched/every-file/diffs/" ++) ["c.c.diff", "d.c.diff", "e.c.diff", "f2l.diff", "l2f.diff", "link.diff"]
        (record, diffs) <- readRecord outDir
        -- [allow:HsFileExistenceToctou] Whether the output directory was made is
        -- what this asserts, and no action follows.
        made <- doesDirExist outputDir
        (record, take 1 diffs, length (drop 1 diffs), made)
          `shouldBe` ( Record
                         { recordPatches = Just ["fix.patch"],
                           recordFiles =
                             [ ChangedFile
                                 { changedFilePath = "a.c",
                                   changedFileContents = ContentsChangeDiffed,
                                   changedFileMode = ModeChangeNone
                                 },
                               ChangedFile
                                 { changedFilePath = "c.c",
                                   changedFileContents = ContentsChangeDiffed,
                                   changedFileMode = ModeChangeCreated ExecutableForbidden
                                 },
                               ChangedFile
                                 { changedFilePath = "d.c",
                                   changedFileContents = ContentsChangeDiffed,
                                   changedFileMode = ModeChangeRemoved ExecutableForbidden
                                 },
                               ChangedFile
                                 { changedFilePath = "e.c",
                                   changedFileContents = ContentsChangeDiffed,
                                   changedFileMode = ModeChangeCreated ExecutableForbidden
                                 },
                               ChangedFile
                                 { changedFilePath = "f2l",
                                   changedFileContents = ContentsChangeDiffed,
                                   changedFileMode = ModeChangeNone
                                 },
                               ChangedFile
                                 { changedFilePath = "l2f",
                                   changedFileContents = ContentsChangeDiffed,
                                   changedFileMode = ModeChangeNone
                                 },
                               ChangedFile
                                 { changedFilePath = "link",
                                   changedFileContents = ContentsChangeDiffed,
                                   changedFileMode = ModeChangeNone
                                 }
                             ],
                           recordEditedFiles = Nothing,
                           recordSourceSubdir = Nothing
                         },
                       [TE.encodeUtf8 (Text.concat ["diff --git a/a.c b/a.c\nindex eeeeeee..eeeeeee 100644\n--- a/a.c\n+++ b/a.c\n@@ -1 +1 @@\n-one\n+two ", storeText, "/eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee-x\n"])],
                       length goldens,
                       True
                     )
        forM_ (zip goldens (drop 1 diffs)) $ \(file, diff) -> golden (pureGoldenByteStringFile file diff)

    it "records what changed in the whole source, by paths from its top, where a hook moved the source root into a directory of it, and tells the hooks' edits from the patches' by the fingerprints around them" $ stagedGolden $ \golden ->
      withSystemTempDir "run" $ \tmp -> do
        let workDir = tmp </> [reldir|work|]
        let buildTop = tmp </> [reldir|build|]
        let pristine = tmp </> [reldir|pristine/source|]
        let source = buildTop </> [reldir|source/sub|]
        mapM_ ensureDir [workDir, buildTop, pristine </> [reldir|sub|]]
        runProcess_ (proc "cp" ["-R", "test_resources/run/patched/source-root-moved-by-hook/unpacked/.", fromAbsDir tmp])
        runProcess_ (proc "chmod" ["-R", "u+w", fromAbsDir tmp])
        runPristine
          PristineSettings
            { pristineSettingsWorkDir = workDir,
              pristineSettingsSourceRoot = pristine,
              pristineSettingsSourceRootName = "source",
              pristineSettingsBuildTop = buildTop
            }
        ensureDir source
        runProcess_ (proc "cp" ["-R", "test_resources/run/patched/source-root-moved-by-hook/before-patches/.", fromAbsDir tmp])
        runProcess_ (proc "chmod" ["-R", "u+w", fromAbsDir tmp])
        let fingerprint :: Text -> IO ()
            fingerprint name =
              runFingerprint
                FingerprintSettings
                  { fingerprintSettingsWorkDir = workDir,
                    fingerprintSettingsSourceRoot = source,
                    fingerprintSettingsSourceRootName = "source/sub",
                    fingerprintSettingsName = name
                  }
        fingerprint "before-patches"
        runProcess_ (proc "cp" ["-R", "test_resources/run/patched/source-root-moved-by-hook/after-patches/.", fromAbsDir tmp])
        runProcess_ (proc "chmod" ["-R", "u+w", fromAbsDir tmp])
        fingerprint "after-patches"
        let outDir = tmp </> [reldir|record|]
        runPatched
          PatchedSettings
            { patchedSettingsWorkDir = workDir,
              patchedSettingsSourceRoot = source,
              patchedSettingsSourceRootName = "source/sub",
              patchedSettingsPatches = ["fix.patch"],
              patchedSettingsStoreDir = tmp,
              patchedSettingsOutputDirs = [],
              patchedSettingsOutDir = outDir
            }
        let goldens = map ("test_resources/run/patched/source-root-moved-by-hook/diffs/" ++) ["sub/a.c.diff", "sub/h.c.diff", "top.c.diff"]
        (record, diffs) <- readRecord outDir
        (record, length diffs)
          `shouldBe` ( Record
                         { recordPatches = Just ["fix.patch"],
                           recordFiles =
                             [ ChangedFile
                                 { changedFilePath = "sub/a.c",
                                   changedFileContents = ContentsChangeDiffed,
                                   changedFileMode = ModeChangeNone
                                 },
                               ChangedFile
                                 { changedFilePath = "sub/h.c",
                                   changedFileContents = ContentsChangeDiffed,
                                   changedFileMode = ModeChangeCreated ExecutableForbidden
                                 },
                               ChangedFile
                                 { changedFilePath = "top.c",
                                   changedFileContents = ContentsChangeDiffed,
                                   changedFileMode = ModeChangeNone
                                 }
                             ],
                           recordEditedFiles = Just ["sub/h.c", "top.c"],
                           recordSourceSubdir = Just "sub"
                         },
                       length goldens
                     )
        forM_ (zip goldens diffs) $ \(file, diff) -> golden (pureGoldenByteStringFile file diff)

    it "records what changed in the whole source, by paths from its top, where its sourceRoot names a directory inside it" $ stagedGolden $ \golden ->
      withSystemTempDir "run" $ \tmp -> do
        let workDir = tmp </> [reldir|work|]
        let buildTop = tmp </> [reldir|build|]
        let pristineTop = tmp </> [reldir|pristine/source|]
        let sourceTop = buildTop </> [reldir|source|]
        mapM_ ensureDir [workDir, pristineTop </> [reldir|sub|], sourceTop </> [reldir|sub|]]
        runProcess_ (proc "cp" ["-R", "test_resources/run/patched/source-root-inside/unpacked/.", fromAbsDir tmp])
        runProcess_ (proc "chmod" ["-R", "u+w", fromAbsDir tmp])
        runPristine
          PristineSettings
            { pristineSettingsWorkDir = workDir,
              pristineSettingsSourceRoot = pristineTop </> [reldir|sub|],
              pristineSettingsSourceRootName = "source/sub",
              pristineSettingsBuildTop = buildTop
            }
        runProcess_ (proc "cp" ["-R", "test_resources/run/patched/source-root-inside/built/.", fromAbsDir tmp])
        runProcess_ (proc "chmod" ["-R", "u+w", fromAbsDir tmp])
        let outDir = tmp </> [reldir|record|]
        runPatched
          PatchedSettings
            { patchedSettingsWorkDir = workDir,
              patchedSettingsSourceRoot = sourceTop </> [reldir|sub|],
              patchedSettingsSourceRootName = "source/sub",
              patchedSettingsPatches = [],
              patchedSettingsStoreDir = tmp,
              patchedSettingsOutputDirs = [],
              patchedSettingsOutDir = outDir
            }
        let goldens = ["test_resources/run/patched/source-root-inside/diffs/top.c.diff"]
        (record, diffs) <- readRecord outDir
        (record, length diffs)
          `shouldBe` ( Record
                         { recordPatches = Just [],
                           recordFiles =
                             [ ChangedFile
                                 { changedFilePath = "top.c",
                                   changedFileContents = ContentsChangeDiffed,
                                   changedFileMode = ModeChangeNone
                                 }
                             ],
                           recordEditedFiles = Nothing,
                           recordSourceSubdir = Just "sub"
                         },
                       length goldens
                     )
        forM_ (zip goldens diffs) $ \(file, diff) -> golden (pureGoldenByteStringFile file diff)

    it "compares a source root that a hook renamed with all that unpacking alone left" $ stagedGolden $ \golden ->
      withSystemTempDir "run" $ \tmp -> do
        let workDir = tmp </> [reldir|work|]
        let buildTop = tmp </> [reldir|build|]
        let pristine = tmp </> [reldir|pristine/source|]
        let source = buildTop </> [reldir|renamed|]
        mapM_ ensureDir [workDir, buildTop, pristine </> [reldir|sub|]]
        runProcess_ (proc "cp" ["-R", "test_resources/run/patched/source-root-renamed/unpacked/.", fromAbsDir tmp])
        runProcess_ (proc "chmod" ["-R", "u+w", fromAbsDir tmp])
        runPristine
          PristineSettings
            { pristineSettingsWorkDir = workDir,
              pristineSettingsSourceRoot = pristine,
              pristineSettingsSourceRootName = "source",
              pristineSettingsBuildTop = buildTop
            }
        ensureDir (source </> [reldir|sub|])
        runProcess_ (proc "cp" ["-R", "test_resources/run/patched/source-root-renamed/built/.", fromAbsDir tmp])
        runProcess_ (proc "chmod" ["-R", "u+w", fromAbsDir tmp])
        let outDir = tmp </> [reldir|record|]
        runPatched
          PatchedSettings
            { patchedSettingsWorkDir = workDir,
              patchedSettingsSourceRoot = source,
              patchedSettingsSourceRootName = "renamed",
              patchedSettingsPatches = [],
              patchedSettingsStoreDir = tmp,
              patchedSettingsOutputDirs = [],
              patchedSettingsOutDir = outDir
            }
        let goldens = ["test_resources/run/patched/source-root-renamed/diffs/sub/a.c.diff"]
        (record, diffs) <- readRecord outDir
        (record, length diffs)
          `shouldBe` ( Record
                         { recordPatches = Just [],
                           recordFiles =
                             [ ChangedFile
                                 { changedFilePath = "sub/a.c",
                                   changedFileContents = ContentsChangeDiffed,
                                   changedFileMode = ModeChangeNone
                                 }
                             ],
                           recordEditedFiles = Nothing,
                           recordSourceSubdir = Nothing
                         },
                       length goldens
                     )
        forM_ (zip goldens diffs) $ \(file, diff) -> golden (pureGoldenByteStringFile file diff)

    it "leaves out what was at the top of the build before it unpacked anything, where the source root is the top of the build" $ stagedGolden $ \golden ->
      withSystemTempDir "run" $ \tmp -> do
        let workDir = tmp </> [reldir|work|]
        let buildTop = tmp </> [reldir|build|]
        let pristine = tmp </> [reldir|pristine|]
        mapM_ ensureDir [workDir, buildTop, pristine]
        SB.writeFile (fromAbsFile (buildTop </> [relfile|env-vars|])) ""
        runProcess_ (proc "cp" ["-R", "test_resources/run/patched/source-root-at-build-top/unpacked/.", fromAbsDir tmp])
        runProcess_ (proc "chmod" ["-R", "u+w", fromAbsDir tmp])
        runPristine
          PristineSettings
            { pristineSettingsWorkDir = workDir,
              pristineSettingsSourceRoot = pristine,
              pristineSettingsSourceRootName = ".",
              pristineSettingsBuildTop = buildTop
            }
        runProcess_ (proc "cp" ["-R", "test_resources/run/patched/source-root-at-build-top/built/.", fromAbsDir tmp])
        runProcess_ (proc "chmod" ["-R", "u+w", fromAbsDir tmp])
        let outDir = tmp </> [reldir|record|]
        runPatched
          PatchedSettings
            { patchedSettingsWorkDir = workDir,
              patchedSettingsSourceRoot = buildTop,
              patchedSettingsSourceRootName = ".",
              patchedSettingsPatches = [],
              patchedSettingsStoreDir = tmp,
              patchedSettingsOutputDirs = [],
              patchedSettingsOutDir = outDir
            }
        let goldens = ["test_resources/run/patched/source-root-at-build-top/diffs/a.c.diff"]
        (record, diffs) <- readRecord outDir
        (record, length diffs)
          `shouldBe` ( Record
                         { recordPatches = Just [],
                           recordFiles =
                             [ ChangedFile
                                 { changedFilePath = "a.c",
                                   changedFileContents = ContentsChangeDiffed,
                                   changedFileMode = ModeChangeNone
                                 }
                             ],
                           recordEditedFiles = Nothing,
                           recordSourceSubdir = Nothing
                         },
                       length goldens
                     )
        forM_ (zip goldens diffs) $ \(file, diff) -> golden (pureGoldenByteStringFile file diff)

    it "records a directory the build replaces with a symbolic link to one elsewhere as that link and the removal of what it held, and the reverse, without looking through either link" $ stagedGolden $ \golden ->
      withSystemTempDir "run" $ \tmp -> do
        let workDir = tmp </> [reldir|work|]
        let buildTop = tmp </> [reldir|build|]
        let pristine = tmp </> [reldir|pristine/source|]
        let source = buildTop </> [reldir|source|]
        let elsewhere = tmp </> [reldir|elsewhere|]
        mapM_ ensureDir [workDir, buildTop, pristine </> [reldir|dir2link|], elsewhere]
        runProcess_ (proc "cp" ["-R", "test_resources/run/patched/directory-and-link-swapped/unpacked/.", fromAbsDir tmp])
        runProcess_ (proc "chmod" ["-R", "u+w", fromAbsDir tmp])
        Files.createSymbolicLink "../../elsewhere" (fromAbsFile (pristine </> [relfile|link2dir|]))
        runPristine
          PristineSettings
            { pristineSettingsWorkDir = workDir,
              pristineSettingsSourceRoot = pristine,
              pristineSettingsSourceRootName = "source",
              pristineSettingsBuildTop = buildTop
            }
        ensureDir (source </> [reldir|link2dir|])
        runProcess_ (proc "cp" ["-R", "test_resources/run/patched/directory-and-link-swapped/built/.", fromAbsDir tmp])
        runProcess_ (proc "chmod" ["-R", "u+w", fromAbsDir tmp])
        Files.createSymbolicLink "../../elsewhere" (fromAbsFile (source </> [relfile|dir2link|]))
        let outDir = tmp </> [reldir|record|]
        runPatched
          PatchedSettings
            { patchedSettingsWorkDir = workDir,
              patchedSettingsSourceRoot = source,
              patchedSettingsSourceRootName = "source",
              patchedSettingsPatches = [],
              patchedSettingsStoreDir = tmp </> [reldir|store|],
              patchedSettingsOutputDirs = [],
              patchedSettingsOutDir = outDir
            }
        let goldens = map ("test_resources/run/patched/directory-and-link-swapped/diffs/" ++) ["dir2link.diff", "dir2link/f.diff", "link2dir.diff", "link2dir/f.diff"]
        (record, diffs) <- readRecord outDir
        (record, length diffs)
          `shouldBe` ( Record
                         { recordPatches = Just [],
                           recordFiles =
                             [ ChangedFile
                                 { changedFilePath = "dir2link",
                                   changedFileContents = ContentsChangeDiffed,
                                   changedFileMode = ModeChangeNone
                                 },
                               ChangedFile
                                 { changedFilePath = "dir2link/f",
                                   changedFileContents = ContentsChangeDiffed,
                                   changedFileMode = ModeChangeRemoved ExecutableForbidden
                                 },
                               ChangedFile
                                 { changedFilePath = "link2dir",
                                   changedFileContents = ContentsChangeDiffed,
                                   changedFileMode = ModeChangeNone
                                 },
                               ChangedFile
                                 { changedFilePath = "link2dir/f",
                                   changedFileContents = ContentsChangeDiffed,
                                   changedFileMode = ModeChangeCreated ExecutableForbidden
                                 }
                             ],
                           recordEditedFiles = Nothing,
                           recordSourceSubdir = Nothing
                         },
                       length goldens
                     )
        forM_ (zip goldens diffs) $ \(file, diff) -> golden (pureGoldenByteStringFile file diff)

    it "fails on fingerprints it cannot read, naming where they are" $
      withSystemTempDir "run" $ \tmp -> do
        let workDir = tmp </> [reldir|work|]
        let pristine = tmp </> [reldir|pristine/source|]
        mapM_ ensureDir [workDir, pristine]
        runPristine
          PristineSettings
            { pristineSettingsWorkDir = workDir,
              pristineSettingsSourceRoot = pristine,
              pristineSettingsSourceRootName = "source",
              pristineSettingsBuildTop = tmp
            }
        let unpackedFile = workDir </> [relfile|unpacked.json|]
        SB.writeFile (fromAbsFile unpackedFile) "[]"
        runPatched
          PatchedSettings
            { patchedSettingsWorkDir = workDir,
              patchedSettingsSourceRoot = pristine,
              patchedSettingsSourceRootName = "source",
              patchedSettingsPatches = [],
              patchedSettingsStoreDir = tmp,
              patchedSettingsOutputDirs = [],
              patchedSettingsOutDir = tmp </> [reldir|record|]
            }
          `shouldThrow` (== RecordsFailure (unwords ["Could not read the fingerprints in", fromAbsFile unpackedFile, "Error in $: parsing Map ~Text failed, expected Object, but encountered Array"]))

  describe "runBoot" $ do
    it "lays out each boot library of GHC's package database with its source, a license, and the part of GHC's records about it" $
      withSystemTempDir "run" $ \tmp -> do
        runProcess_ (proc "cp" ["-R", "test_resources/run/boot/lays-out/tree/.", fromAbsDir tmp])
        runProcess_ (proc "chmod" ["-R", "u+w", fromAbsDir tmp])
        let ghc = tmp </> [reldir|00000000000000000000000000000000-ghc-9.12|]
        let source = tmp </> [reldir|ghc-source|]
        let ghcRecord = tmp </> [reldir|ghc-record|]
        writeRecord
          ghcRecord
          Record
            { recordPatches = Just ["fix.patch"],
              recordFiles =
                [ ChangedFile
                    { changedFilePath = "libraries/base/A.hs",
                      changedFileContents = ContentsChangeDiffed,
                      changedFileMode = ModeChangeNone
                    },
                  ChangedFile
                    { changedFilePath = "rts/B.c",
                      changedFileContents = ContentsChangeDiffed,
                      changedFileMode = ModeChangeNone
                    }
                ],
              recordEditedFiles = Just [],
              recordSourceSubdir = Nothing
            }
          ["a diff", "b diff"]
        let recordsFile = tmp </> [relfile|records|]
        SB.writeFile (fromAbsFile recordsFile) (TE.encodeUtf8 (Text.pack (unlines [fromAbsDir ghcRecord, ""])))
        let outDir = tmp </> [reldir|out|]
        runBoot
          BootSettings
            { bootSettingsGhcDir = ghc,
              bootSettingsSource = Text.pack (fromAbsDir source),
              bootSettingsRecordsFile = recordsFile,
              bootSettingsWorkDir = tmp </> [reldir|work|],
              bootSettingsOutDir = outDir
            }
        (_, laidOut) <- listDirRecurRel outDir
        let contents :: Path Rel File -> IO SB.ByteString
            contents file = SB.readFile (fromAbsFile (outDir </> file))
        license <- SB.readFile "test_resources/run/boot/lays-out/tree/ghc-source/LICENSE"
        filled <- SB.readFile "test_resources/run/boot/lays-out/ghc-boot-filled"
        (,,,,)
          (sort laidOut)
          <$> contents [relfile|sources/base/LICENSE|]
          <*> contents [relfile|sources/ghc-boot/ghc-boot.cabal|]
          <*> readRecord (outDir </> [reldir|changes/base|])
          <*> readRecord (outDir </> [reldir|changes/ghc-boot|])
          `shouldReturn` ( sort
                             [ [relfile|package.conf.d/base-4.conf|],
                               [relfile|package.conf.d/ghc-boot-0.conf|],
                               [relfile|package.conf.d/system-cxx-std-lib.conf|],
                               [relfile|sources/base/A.hs|],
                               [relfile|sources/base/LICENSE|],
                               [relfile|sources/base/base.cabal|],
                               [relfile|sources/ghc-boot/LICENSE|],
                               [relfile|sources/ghc-boot/ghc-boot.cabal|],
                               [relfile|changes/base/changes.json|],
                               [relfile|changes/base/diffs/0|],
                               [relfile|changes/ghc-boot/changes.json|]
                             ],
                           license,
                           filled,
                           ( Record
                               { recordPatches = Nothing,
                                 recordFiles =
                                   [ ChangedFile
                                       { changedFilePath = "A.hs",
                                         changedFileContents = ContentsChangeDiffed,
                                         changedFileMode = ModeChangeNone
                                       }
                                   ],
                                 recordEditedFiles = Nothing,
                                 recordSourceSubdir = Nothing
                               },
                             ["a diff"]
                           ),
                           ( Record
                               { recordPatches = Nothing,
                                 recordFiles = [],
                                 recordEditedFiles = Nothing,
                                 recordSourceSubdir = Nothing
                               },
                             []
                           )
                         )

    it "unpacks a source that is a tarball of one directory, and writes no records where GHC has none" $
      withSystemTempDir "run" $ \tmp -> do
        runProcess_ (proc "cp" ["-R", "test_resources/run/boot/tarball/tree/.", fromAbsDir tmp])
        runProcess_ (proc "chmod" ["-R", "u+w", fromAbsDir tmp])
        let ghc = tmp </> [reldir|ghc|]
        let tarball = tmp </> [relfile|ghc-9.12-src.tar|]
        runProcess_ (proc "tar" ["-cf", fromAbsFile tarball, "-C", fromAbsDir (tmp </> [reldir|tarred|]), "ghc-9.12"])
        let recordsFile = tmp </> [relfile|records|]
        SB.writeFile (fromAbsFile recordsFile) ""
        let outDir = tmp </> [reldir|out|]
        runBoot
          BootSettings
            { bootSettingsGhcDir = ghc,
              bootSettingsSource = Text.pack (fromAbsFile tarball),
              bootSettingsRecordsFile = recordsFile,
              bootSettingsWorkDir = tmp </> [reldir|work|],
              bootSettingsOutDir = outDir
            }
        (_, laidOut) <- listDirRecurRel outDir
        sort laidOut
          `shouldBe` [ [relfile|package.conf.d/base-4.conf|],
                       [relfile|sources/base/COPYING|],
                       [relfile|sources/base/base.cabal|]
                     ]

    it "fails on a tarball that unpacks to more than one directory" $
      withSystemTempDir "run" $ \tmp -> do
        let ghc = tmp </> [reldir|00000000000000000000000000000000-ghc-9.12|]
        ensureDir (ghc </> [reldir|lib|])
        ensureDir (tmp </> [reldir|tarred/one|])
        ensureDir (tmp </> [reldir|tarred/two|])
        let tarball = tmp </> [relfile|ghc-src.tar|]
        runProcess_ (proc "tar" ["-cf", fromAbsFile tarball, "-C", fromAbsDir (tmp </> [reldir|tarred|]), "one", "two"])
        let recordsFile = tmp </> [relfile|records|]
        SB.writeFile (fromAbsFile recordsFile) ""
        runBoot
          BootSettings
            { bootSettingsGhcDir = ghc,
              bootSettingsSource = Text.pack (fromAbsFile tarball),
              bootSettingsRecordsFile = recordsFile,
              bootSettingsWorkDir = tmp </> [reldir|work|],
              bootSettingsOutDir = tmp </> [reldir|out|]
            }
          `shouldThrow` (== RecordsFailure "The source of ghc-9.12 should unpack to one directory, but unpacks to 2")

    it "fails on a file of the package database that names no unit" $
      withSystemTempDir "run" $ \tmp -> do
        runProcess_ (proc "cp" ["-R", "test_resources/run/boot/nameless/tree/.", fromAbsDir tmp])
        runProcess_ (proc "chmod" ["-R", "u+w", fromAbsDir tmp])
        let ghc = tmp </> [reldir|00000000000000000000000000000000-ghc-9.12|]
        let conf = ghc </> [relfile|lib/ghc-9.12/lib/package.conf.d/nameless.conf|]
        let recordsFile = tmp </> [relfile|records|]
        SB.writeFile (fromAbsFile recordsFile) ""
        runBoot
          BootSettings
            { bootSettingsGhcDir = ghc,
              bootSettingsSource = Text.pack (fromAbsDir tmp),
              bootSettingsRecordsFile = recordsFile,
              bootSettingsWorkDir = tmp </> [reldir|work|],
              bootSettingsOutDir = tmp </> [reldir|out|]
            }
          `shouldThrow` (== RecordsFailure (unwords ["The file", fromAbsFile conf, "of the package database of ghc-9.12 names no unit."]))

    it "fails on a boot library with more than one cabal file in GHC's source, naming them" $
      withSystemTempDir "run" $ \tmp -> do
        runProcess_ (proc "cp" ["-R", "test_resources/run/boot/two-cabal-files/tree/.", fromAbsDir tmp])
        runProcess_ (proc "chmod" ["-R", "u+w", fromAbsDir tmp])
        let ghc = tmp </> [reldir|00000000000000000000000000000000-ghc-9.12|]
        let source = tmp </> [reldir|ghc-source|]
        let recordsFile = tmp </> [relfile|records|]
        SB.writeFile (fromAbsFile recordsFile) ""
        runBoot
          BootSettings
            { bootSettingsGhcDir = ghc,
              bootSettingsSource = Text.pack (fromAbsDir source),
              bootSettingsRecordsFile = recordsFile,
              bootSettingsWorkDir = tmp </> [reldir|work|],
              bootSettingsOutDir = tmp </> [reldir|out|]
            }
          `shouldThrow` ( \(RecordsFailure message) ->
                            message
                              `elem` [ unwords ["The boot library base of ghc-9.12 should have one cabal file in GHC's source, but has 2:", fromAbsFile (source </> [relfile|libraries/base/base.cabal|]), fromAbsFile (source </> [relfile|libraries/copy/base.cabal.in|])],
                                       unwords ["The boot library base of ghc-9.12 should have one cabal file in GHC's source, but has 2:", fromAbsFile (source </> [relfile|libraries/copy/base.cabal.in|]), fromAbsFile (source </> [relfile|libraries/base/base.cabal|])]
                                     ]
                        )

  describe "cabalFilesUnder" $
    it "finds every cabal file and template of GHC's source but those of its tests, build system, linters and CI, without following links" $
      withSystemTempDir "run" $ \tmp -> do
        let source = tmp </> [reldir|source|]
        let files =
              [ [relfile|libraries/base/base.cabal|],
                [relfile|libraries/ghc-boot/ghc-boot.cabal.in|],
                [relfile|libraries/base/base.cabal.orig|],
                [relfile|testsuite/x/x.cabal|],
                [relfile|libraries/base/tests/t.cabal|],
                [relfile|libraries/unix/unix-testsuite/u.cabal|],
                [relfile|hadrian/hadrian.cabal|],
                [relfile|nofib/nofib.cabal|],
                [relfile|linters/lint.cabal|],
                [relfile|.gitlab/ci.cabal|],
                [relfile|utils/hadrian/kept.cabal|]
              ]
        mapM_ (\file -> ensureDir (parent (source </> file)) >> SB.writeFile (fromAbsFile (source </> file)) "") files
        ensureDir (tmp </> [reldir|elsewhere|])
        SB.writeFile (fromAbsFile (tmp </> [relfile|elsewhere/linked.cabal|])) ""
        createDirLink (tmp </> [reldir|elsewhere|]) (source </> [reldir|libraries/linked|])
        sort <$> cabalFilesUnder source
          `shouldReturn` sort
            [ source </> [relfile|libraries/base/base.cabal|],
              source </> [relfile|libraries/ghc-boot/ghc-boot.cabal.in|],
              source </> [relfile|utils/hadrian/kept.cabal|]
            ]
