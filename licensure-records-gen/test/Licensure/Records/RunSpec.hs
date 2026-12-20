{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Licensure.Records.RunSpec (spec) where

import qualified Data.ByteString as SB
import Data.List (sort)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TE
import Licensure.Records
import Licensure.Records.OptParse
import Licensure.Records.Run
import Path
import Path.IO (createDirLink, createFileLink, doesDirExist, ensureDir, listDirRecurRel, withSystemTempDir)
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
                           [TE.encodeUtf8 (Text.concat ["--- /dev/null\n+++ b/$out/bin/tool\n@@ -0,0 +1 @@\n+#!", storeText, "/eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee-bash/bin/sh\n"])]
                         )

    it "fails on a line of the outputs that is not an output name, a tab and a store path" $
      withSystemTempDir "run" $ \tmp -> do
        let outputsFile = tmp </> [relfile|outputs|]
        SB.writeFile (fromAbsFile outputsFile) "out /nix/store/0123456789abcdefghijklmnopqrstuv-tool\n"
        runLate
          LateSettings
            { lateSettingsOutputsFile = outputsFile,
              lateSettingsStoreDir = tmp,
              lateSettingsOutDir = tmp </> [reldir|record|]
            }
          `shouldThrow` (== RecordsFailure "Not an output name, a tab and a store path: out /nix/store/0123456789abcdefghijklmnopqrstuv-tool")

    it "fails on outputs that are not UTF-8, naming where they are" $
      withSystemTempDir "run" $ \tmp -> do
        let outputsFile = tmp </> [relfile|outputs|]
        SB.writeFile (fromAbsFile outputsFile) "out\t/nix/store/\255\n"
        runLate
          LateSettings
            { lateSettingsOutputsFile = outputsFile,
              lateSettingsStoreDir = tmp,
              lateSettingsOutDir = tmp </> [reldir|record|]
            }
          `shouldThrow` (== RecordsFailure (unwords [fromAbsFile outputsFile, "is not UTF-8."]))

  describe "runPatched" $ do
    it "records every file of the source that the build changed from what unpacking alone left, with its diff, and makes the output directories" $
      withSystemTempDir "run" $ \tmp -> do
        let workDir = tmp </> [reldir|work|]
        let buildTop = tmp </> [reldir|build|]
        let pristine = tmp </> [reldir|pristine/source|]
        let source = buildTop </> [reldir|source|]
        let store = tmp </> [reldir|store|]
        let storeText = Text.dropWhileEnd (== '/') (Text.pack (fromAbsDir store))
        mapM_ ensureDir [workDir, buildTop, pristine]
        SB.writeFile (fromAbsFile (buildTop </> [relfile|env-vars|])) ""
        SB.writeFile (fromAbsFile (pristine </> [relfile|a.c|])) "one\n"
        SB.writeFile (fromAbsFile (pristine </> [relfile|b.c|])) "same\n"
        SB.writeFile (fromAbsFile (pristine </> [relfile|d.c|])) "gone\n"
        createFileLink [relfile|a.c|] (pristine </> [relfile|link|])
        SB.writeFile (fromAbsFile (pristine </> [relfile|f2l|])) "file\n"
        createFileLink [relfile|b.c|] (pristine </> [relfile|l2f|])
        runPristine
          PristineSettings
            { pristineSettingsWorkDir = workDir,
              pristineSettingsSourceRoot = pristine,
              pristineSettingsSourceRootName = "source",
              pristineSettingsBuildTop = buildTop
            }
        ensureDir source
        SB.writeFile (fromAbsFile (source </> [relfile|a.c|])) (TE.encodeUtf8 (Text.concat ["two ", storeText, "/0123456789abcdefghijklmnopqrstuv-x\n"]))
        SB.writeFile (fromAbsFile (source </> [relfile|b.c|])) "same\n"
        SB.writeFile (fromAbsFile (source </> [relfile|c.c|])) "new\n"
        SB.writeFile (fromAbsFile (source </> [relfile|e.c|])) ""
        createFileLink [relfile|b.c|] (source </> [relfile|link|])
        createFileLink [relfile|a.c|] (source </> [relfile|f2l|])
        SB.writeFile (fromAbsFile (source </> [relfile|l2f|])) "file\n"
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
        (,) <$> readRecord outDir <*> doesDirExist outputDir
          `shouldReturn` ( ( Record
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
                             [ TE.encodeUtf8 (Text.concat ["--- a/a.c\n+++ b/a.c\n@@ -1 +1 @@\n-one\n+two ", storeText, "/eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee-x\n"]),
                               "diff --git a/c.c b/c.c\nnew file mode 100644\n--- /dev/null\n+++ b/c.c\n@@ -0,0 +1 @@\n+new\n",
                               "diff --git a/d.c b/d.c\ndeleted file mode 100644\n--- a/d.c\n+++ /dev/null\n@@ -1 +0,0 @@\n-gone\n",
                               "diff --git a/e.c b/e.c\nnew file mode 100644\n--- /dev/null\n+++ b/e.c\n",
                               "--- a/f2l\n+++ b/f2l\n@@ -1 +1 @@\n-file\n+symbolic link to a.c\n",
                               "--- a/l2f\n+++ b/l2f\n@@ -1 +1 @@\n-symbolic link to b.c\n+file\n",
                               "--- a/link\n+++ b/link\n@@ -1 +1 @@\n-symbolic link to a.c\n+symbolic link to b.c\n"
                             ]
                           ),
                           True
                         )

    it "records what changed in the whole source, by paths from its top, where a hook moved the source root into a directory of it, and tells the hooks' edits from the patches' by the fingerprints around them" $
      withSystemTempDir "run" $ \tmp -> do
        let workDir = tmp </> [reldir|work|]
        let buildTop = tmp </> [reldir|build|]
        let pristine = tmp </> [reldir|pristine/source|]
        let source = buildTop </> [reldir|source/sub|]
        mapM_ ensureDir [workDir, buildTop, pristine </> [reldir|sub|]]
        SB.writeFile (fromAbsFile (pristine </> [relfile|top.c|])) "top\n"
        SB.writeFile (fromAbsFile (pristine </> [relfile|sub/a.c|])) "one\n"
        runPristine
          PristineSettings
            { pristineSettingsWorkDir = workDir,
              pristineSettingsSourceRoot = pristine,
              pristineSettingsSourceRootName = "source",
              pristineSettingsBuildTop = buildTop
            }
        ensureDir source
        SB.writeFile (fromAbsFile (buildTop </> [relfile|source/top.c|])) "changed, outside what is built\n"
        SB.writeFile (fromAbsFile (source </> [relfile|a.c|])) "one\n"
        SB.writeFile (fromAbsFile (source </> [relfile|h.c|])) "hook\n"
        let fingerprint :: Text.Text -> IO ()
            fingerprint name =
              runFingerprint
                FingerprintSettings
                  { fingerprintSettingsWorkDir = workDir,
                    fingerprintSettingsSourceRoot = source,
                    fingerprintSettingsSourceRootName = "source/sub",
                    fingerprintSettingsName = name
                  }
        fingerprint "before-patches"
        SB.writeFile (fromAbsFile (source </> [relfile|a.c|])) "two\n"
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
        readRecord outDir
          `shouldReturn` ( Record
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
                           [ "--- a/sub/a.c\n+++ b/sub/a.c\n@@ -1 +1 @@\n-one\n+two\n",
                             "diff --git a/sub/h.c b/sub/h.c\nnew file mode 100644\n--- /dev/null\n+++ b/sub/h.c\n@@ -0,0 +1 @@\n+hook\n",
                             "--- a/top.c\n+++ b/top.c\n@@ -1 +1 @@\n-top\n+changed, outside what is built\n"
                           ]
                         )

    it "records what changed in the whole source, by paths from its top, where its sourceRoot names a directory inside it" $
      withSystemTempDir "run" $ \tmp -> do
        let workDir = tmp </> [reldir|work|]
        let buildTop = tmp </> [reldir|build|]
        let pristineTop = tmp </> [reldir|pristine/source|]
        let sourceTop = buildTop </> [reldir|source|]
        mapM_ ensureDir [workDir, pristineTop </> [reldir|sub|], sourceTop </> [reldir|sub|]]
        SB.writeFile (fromAbsFile (pristineTop </> [relfile|top.c|])) "top\n"
        SB.writeFile (fromAbsFile (pristineTop </> [relfile|sub/a.c|])) "one\n"
        runPristine
          PristineSettings
            { pristineSettingsWorkDir = workDir,
              pristineSettingsSourceRoot = pristineTop </> [reldir|sub|],
              pristineSettingsSourceRootName = "source/sub",
              pristineSettingsBuildTop = buildTop
            }
        SB.writeFile (fromAbsFile (sourceTop </> [relfile|top.c|])) "edited from below\n"
        SB.writeFile (fromAbsFile (sourceTop </> [relfile|sub/a.c|])) "one\n"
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
        readRecord outDir
          `shouldReturn` ( Record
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
                           ["--- a/top.c\n+++ b/top.c\n@@ -1 +1 @@\n-top\n+edited from below\n"]
                         )

    it "compares a source root that a hook renamed with all that unpacking alone left" $
      withSystemTempDir "run" $ \tmp -> do
        let workDir = tmp </> [reldir|work|]
        let buildTop = tmp </> [reldir|build|]
        let pristine = tmp </> [reldir|pristine/source|]
        let source = buildTop </> [reldir|renamed|]
        mapM_ ensureDir [workDir, buildTop, pristine </> [reldir|sub|]]
        SB.writeFile (fromAbsFile (pristine </> [relfile|sub/a.c|])) "one\n"
        SB.writeFile (fromAbsFile (pristine </> [relfile|sub/b.c|])) "same\n"
        runPristine
          PristineSettings
            { pristineSettingsWorkDir = workDir,
              pristineSettingsSourceRoot = pristine,
              pristineSettingsSourceRootName = "source",
              pristineSettingsBuildTop = buildTop
            }
        ensureDir (source </> [reldir|sub|])
        SB.writeFile (fromAbsFile (source </> [relfile|sub/a.c|])) "two\n"
        SB.writeFile (fromAbsFile (source </> [relfile|sub/b.c|])) "same\n"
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
        readRecord outDir
          `shouldReturn` ( Record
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
                           ["--- a/sub/a.c\n+++ b/sub/a.c\n@@ -1 +1 @@\n-one\n+two\n"]
                         )

    it "leaves out what was at the top of the build before it unpacked anything, where the source root is the top of the build" $
      withSystemTempDir "run" $ \tmp -> do
        let workDir = tmp </> [reldir|work|]
        let buildTop = tmp </> [reldir|build|]
        let pristine = tmp </> [reldir|pristine|]
        mapM_ ensureDir [workDir, buildTop, pristine]
        SB.writeFile (fromAbsFile (buildTop </> [relfile|env-vars|])) ""
        SB.writeFile (fromAbsFile (pristine </> [relfile|a.c|])) "one\n"
        runPristine
          PristineSettings
            { pristineSettingsWorkDir = workDir,
              pristineSettingsSourceRoot = pristine,
              pristineSettingsSourceRootName = ".",
              pristineSettingsBuildTop = buildTop
            }
        SB.writeFile (fromAbsFile (buildTop </> [relfile|a.c|])) "two\n"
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
        readRecord outDir
          `shouldReturn` ( Record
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
                           ["--- a/a.c\n+++ b/a.c\n@@ -1 +1 @@\n-one\n+two\n"]
                         )

    it "records a directory the build replaces with a symbolic link to one elsewhere as that link and the removal of what it held, and the reverse, without looking through either link" $
      withSystemTempDir "run" $ \tmp -> do
        let workDir = tmp </> [reldir|work|]
        let buildTop = tmp </> [reldir|build|]
        let pristine = tmp </> [reldir|pristine/source|]
        let source = buildTop </> [reldir|source|]
        let elsewhere = tmp </> [reldir|elsewhere|]
        mapM_ ensureDir [workDir, buildTop, pristine </> [reldir|dir2link|], elsewhere]
        SB.writeFile (fromAbsFile (elsewhere </> [relfile|f|])) "elsewhere\n"
        SB.writeFile (fromAbsFile (pristine </> [relfile|dir2link/f|])) "pristine\n"
        Files.createSymbolicLink "../../elsewhere" (fromAbsFile (pristine </> [relfile|link2dir|]))
        runPristine
          PristineSettings
            { pristineSettingsWorkDir = workDir,
              pristineSettingsSourceRoot = pristine,
              pristineSettingsSourceRootName = "source",
              pristineSettingsBuildTop = buildTop
            }
        ensureDir (source </> [reldir|link2dir|])
        SB.writeFile (fromAbsFile (source </> [relfile|link2dir/f|])) "patched\n"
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
        readRecord outDir
          `shouldReturn` ( Record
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
                           [ "--- /dev/null\n+++ b/dir2link\n@@ -0,0 +1 @@\n+symbolic link to ../../elsewhere\n",
                             "diff --git a/dir2link/f b/dir2link/f\ndeleted file mode 100644\n--- a/dir2link/f\n+++ /dev/null\n@@ -1 +0,0 @@\n-pristine\n",
                             "--- a/link2dir\n+++ /dev/null\n@@ -1 +0,0 @@\n-symbolic link to ../../elsewhere\n",
                             "diff --git a/link2dir/f b/link2dir/f\nnew file mode 100644\n--- /dev/null\n+++ b/link2dir/f\n@@ -0,0 +1 @@\n+patched\n"
                           ]
                         )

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
        let ghc = tmp </> [reldir|00000000000000000000000000000000-ghc-9.12|]
        let database = ghc </> [reldir|lib/ghc-9.12/lib/package.conf.d|]
        ensureDir database
        ensureDir (ghc </> [reldir|lib/other/lib/package.conf.d|])
        SB.writeFile (fromAbsFile (database </> [relfile|base-4.conf|])) "name: base\nhs-libraries: HSbase\n"
        SB.writeFile (fromAbsFile (database </> [relfile|ghc-boot-0.conf|])) "name: ghc-boot\nhs-libraries: HSghc-boot\n"
        SB.writeFile (fromAbsFile (database </> [relfile|system-cxx-std-lib.conf|])) "name: system-cxx-std-lib\n"
        SB.writeFile (fromAbsFile (database </> [relfile|package.cache|])) "binary"
        SB.writeFile (fromAbsFile (ghc </> [relfile|lib/other/lib/package.conf.d/unrelated.conf|])) "name: unrelated\nhs-libraries: HSunrelated\n"
        let source = tmp </> [reldir|ghc-source|]
        ensureDir (source </> [reldir|libraries/base|])
        ensureDir (source </> [reldir|libraries/ghc-boot|])
        SB.writeFile (fromAbsFile (source </> [relfile|LICENSE|])) "GHC's license\n"
        SB.writeFile (fromAbsFile (source </> [relfile|libraries/base/base.cabal|])) "name: base\n"
        SB.writeFile (fromAbsFile (source </> [relfile|libraries/base/A.hs|])) "module A where\n"
        SB.writeFile (fromAbsFile (source </> [relfile|libraries/ghc-boot/ghc-boot.cabal.in|])) "name: ghc-boot@Suffix@\nversion: @ProjectVersionMunged@\n"
        SB.writeFile (fromAbsFile (source </> [relfile|libraries/ghc-boot/LICENSE|])) "ghc-boot's license\n"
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
                           "GHC's license\n",
                           "name: ghc-boot\nversion: 0\n",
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
        let ghc = tmp </> [reldir|ghc|]
        let database = ghc </> [reldir|lib/ghc-9.12/lib/package.conf.d|]
        ensureDir database
        SB.writeFile (fromAbsFile (database </> [relfile|base-4.conf|])) "name: base\nhs-libraries: HSbase\n"
        ensureDir (tmp </> [reldir|tarred/ghc-9.12/libraries/base|])
        SB.writeFile (fromAbsFile (tmp </> [relfile|tarred/ghc-9.12/libraries/base/base.cabal|])) "name: base\n"
        SB.writeFile (fromAbsFile (tmp </> [relfile|tarred/ghc-9.12/libraries/base/COPYING|])) "base's license\n"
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
        let ghc = tmp </> [reldir|00000000000000000000000000000000-ghc-9.12|]
        let database = ghc </> [reldir|lib/ghc-9.12/lib/package.conf.d|]
        ensureDir database
        let conf = database </> [relfile|nameless.conf|]
        SB.writeFile (fromAbsFile conf) "hs-libraries: HSnameless\n"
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
        let ghc = tmp </> [reldir|00000000000000000000000000000000-ghc-9.12|]
        let database = ghc </> [reldir|lib/ghc-9.12/lib/package.conf.d|]
        ensureDir database
        SB.writeFile (fromAbsFile (database </> [relfile|base-4.conf|])) "name: base\nhs-libraries: HSbase\n"
        let source = tmp </> [reldir|ghc-source|]
        ensureDir (source </> [reldir|libraries/base|])
        ensureDir (source </> [reldir|libraries/copy|])
        SB.writeFile (fromAbsFile (source </> [relfile|libraries/base/base.cabal|])) "name: base\n"
        SB.writeFile (fromAbsFile (source </> [relfile|libraries/copy/base.cabal.in|])) "name: base\n"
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
