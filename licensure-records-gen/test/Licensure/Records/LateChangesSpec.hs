{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Licensure.Records.LateChangesSpec (spec) where

import Control.Monad (forM_)
import qualified Data.ByteString as SB
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TE
import Licensure.Records
import Licensure.Records.LateChanges
import Licensure.Records.Store
import Path
import Path.IO (createFileLink, emptyPermissions, ensureDir, setOwnerExecutable, setOwnerReadable, setPermissions, withSystemTempDir)
import System.IO (hClose)
import qualified System.Posix.IO.ByteString as PosixIO
import Test.Syd

spec :: Spec
spec = do
  describe "lateChanges" $ do
    it "records nothing where no script names a path in the store" $
      lateChanges
        (StoreDir "/nix/store")
        [ InstalledFile
            { installedFilePath = InstalledPath "out" (Just "bin/plain"),
              installedFileContents = "#!/bin/sh\necho plain\n"
            },
          InstalledFile
            { installedFilePath = InstalledPath "out" (Just "bin/binary"),
              installedFileContents = "\DELELF /nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-glibc/lib\n"
            },
          InstalledFile
            { installedFilePath = InstalledPath "out" (Just "bin/listing"),
              installedFileContents = "#!/bin/sh\nls /nix/store\n"
            }
        ]
        `shouldBe` ( Record
                       { recordPatches = Just [],
                         recordFiles = [],
                         recordEditedFiles = Just [],
                         recordSourceSubdir = Nothing
                       },
                     []
                   )

    it "records a script that names a path in the store, adding it as it is installed with the hashes of store paths replaced" $
      lateChanges
        (StoreDir "/nix/store")
        [ InstalledFile
            { installedFilePath = InstalledPath "out" (Just "bin/greet"),
              installedFileContents = "#!/nix/store/0123456789abcdefghijklmnopqrstuv-bash-5.3/bin/sh\necho greet\n"
            },
          InstalledFile
            { installedFilePath = InstalledPath "bin" (Just "bin/plain"),
              installedFileContents = "#!/bin/sh\necho plain\n"
            }
        ]
        `shouldBe` ( Record
                       { recordPatches = Just [],
                         recordFiles =
                           [ ChangedFile
                               { changedFilePath = "$out/bin/greet",
                                 changedFileContents = ContentsChangeDiffed,
                                 changedFileMode = ModeChangeNone
                               }
                           ],
                         recordEditedFiles = Just ["$out/bin/greet"],
                         recordSourceSubdir = Nothing
                       },
                     [ "--- /dev/null\n+++ b/$out/bin/greet\n@@ -0,0 +1,2 @@\n+#!/nix/store/eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee-bash-5.3/bin/sh\n+echo greet\n"
                     ]
                   )

    it "records a script that names a path in the store only past its interpreter line" $
      lateChanges
        (StoreDir "/nix/store")
        [ InstalledFile
            { installedFilePath = InstalledPath "out" (Just "bin/run"),
              installedFileContents = "#!/bin/sh\nexec /nix/store/0123456789abcdefghijklmnopqrstuv-hello/bin/hello /nix/store/not-a-store-path\n"
            }
        ]
        `shouldBe` ( Record
                       { recordPatches = Just [],
                         recordFiles =
                           [ ChangedFile
                               { changedFilePath = "$out/bin/run",
                                 changedFileContents = ContentsChangeDiffed,
                                 changedFileMode = ModeChangeNone
                               }
                           ],
                         recordEditedFiles = Just ["$out/bin/run"],
                         recordSourceSubdir = Nothing
                       },
                     [ "--- /dev/null\n+++ b/$out/bin/run\n@@ -0,0 +1,2 @@\n+#!/bin/sh\n+exec /nix/store/eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee-hello/bin/hello /nix/store/not-a-store-path\n"
                     ]
                   )

    it "records the scripts that name a path in the store of the build, in the order given, and no others" $
      lateChanges
        (StoreDir "/gnu/store")
        [ InstalledFile
            { installedFilePath = InstalledPath "out" (Just "bin/b"),
              installedFileContents = "#!/bin/sh\nexec /gnu/store/0123456789abcdefghijklmnopqrstuv-b/bin/b\n"
            },
          InstalledFile
            { installedFilePath = InstalledPath "out" (Just "bin/nix"),
              installedFileContents = "#!/bin/sh\nexec /nix/store/0123456789abcdefghijklmnopqrstuv-nix/bin/nix\n"
            },
          InstalledFile
            { installedFilePath = InstalledPath "out" (Just "lib/a.so"),
              installedFileContents = "\DELELF /gnu/store/0123456789abcdefghijklmnopqrstuv-glibc/lib\n"
            },
          InstalledFile
            { installedFilePath = InstalledPath "lib" (Just "bin/a"),
              installedFileContents = "#!/gnu/store/0123456789abcdefghijklmnopqrstuv-bash/bin/sh\n"
            }
        ]
        `shouldBe` ( Record
                       { recordPatches = Just [],
                         recordFiles =
                           [ ChangedFile
                               { changedFilePath = "$out/bin/b",
                                 changedFileContents = ContentsChangeDiffed,
                                 changedFileMode = ModeChangeNone
                               },
                             ChangedFile
                               { changedFilePath = "$lib/bin/a",
                                 changedFileContents = ContentsChangeDiffed,
                                 changedFileMode = ModeChangeNone
                               }
                           ],
                         recordEditedFiles = Just ["$out/bin/b", "$lib/bin/a"],
                         recordSourceSubdir = Nothing
                       },
                     [ "--- /dev/null\n+++ b/$out/bin/b\n@@ -0,0 +1,2 @@\n+#!/bin/sh\n+exec /gnu/store/eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee-b/bin/b\n",
                       "--- /dev/null\n+++ b/$lib/bin/a\n@@ -0,0 +1 @@\n+#!/gnu/store/eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee-bash/bin/sh\n"
                     ]
                   )

    it "says where a script does not end in a newline" $
      lateChanges
        (StoreDir "/nix/store")
        [ InstalledFile
            { installedFilePath = InstalledPath "out" (Just "bin/run"),
              installedFileContents = "#!/nix/store/0123456789abcdefghijklmnopqrstuv-bash-5.3/bin/sh\necho run"
            }
        ]
        `shouldBe` ( Record
                       { recordPatches = Just [],
                         recordFiles =
                           [ ChangedFile
                               { changedFilePath = "$out/bin/run",
                                 changedFileContents = ContentsChangeDiffed,
                                 changedFileMode = ModeChangeNone
                               }
                           ],
                         recordEditedFiles = Just ["$out/bin/run"],
                         recordSourceSubdir = Nothing
                       },
                     [ "--- /dev/null\n+++ b/$out/bin/run\n@@ -0,0 +1,2 @@\n+#!/nix/store/eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee-bash-5.3/bin/sh\n+echo run\n\\ No newline at end of file\n"
                     ]
                   )

  describe "readInstalledFiles" $ do
    it "reads an output that is a single script as the output itself" $
      withSystemTempDir "late" $ \dir -> do
        let script = dir </> [relfile|out|]
        SB.writeFile (fromAbsFile script) "#!/nix/store/0123456789abcdefghijklmnopqrstuv-bash-5.3/bin/sh\necho out\n"
        setPermissions script (setOwnerExecutable True (setOwnerReadable True emptyPermissions))
        lateChanges (StoreDir "/nix/store") <$> readInstalledFiles "out" script
          `shouldReturn` ( Record
                             { recordPatches = Just [],
                               recordFiles =
                                 [ ChangedFile
                                     { changedFilePath = "$out",
                                       changedFileContents = ContentsChangeDiffed,
                                       changedFileMode = ModeChangeNone
                                     }
                                 ],
                               recordEditedFiles = Just ["$out"],
                               recordSourceSubdir = Nothing
                             },
                           ["--- /dev/null\n+++ b/$out\n@@ -0,0 +1,2 @@\n+#!/nix/store/eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee-bash-5.3/bin/sh\n+echo out\n"]
                         )

    it "reads the executable files of an output that is a directory, but not a link or what is not executable" $
      withSystemTempDir "late" $ \dir -> do
        let output = dir </> [relfile|bin|]
        let executableScript = dir </> [relfile|bin/bin/greet|]
        let plainScript = dir </> [relfile|bin/share/greet.sh|]
        let link = dir </> [relfile|bin/bin/link|]
        ensureDir (parent executableScript)
        ensureDir (parent plainScript)
        forM_ [executableScript, plainScript] $ \file ->
          SB.writeFile (fromAbsFile file) "#!/nix/store/0123456789abcdefghijklmnopqrstuv-bash-5.3/bin/sh\necho greet\n"
        setPermissions executableScript (setOwnerExecutable True (setOwnerReadable True emptyPermissions))
        createFileLink executableScript link
        lateChanges (StoreDir "/nix/store") <$> readInstalledFiles "bin" output
          `shouldReturn` ( Record
                             { recordPatches = Just [],
                               recordFiles =
                                 [ ChangedFile
                                     { changedFilePath = "$bin/bin/greet",
                                       changedFileContents = ContentsChangeDiffed,
                                       changedFileMode = ModeChangeNone
                                     }
                                 ],
                               recordEditedFiles = Just ["$bin/bin/greet"],
                               recordSourceSubdir = Nothing
                             },
                           ["--- /dev/null\n+++ b/$bin/bin/greet\n@@ -0,0 +1,2 @@\n+#!/nix/store/eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee-bash-5.3/bin/sh\n+echo greet\n"]
                         )

    it "reads the scripts of an output in the order of their paths, whatever order its directory lists them in, so that the record of its changes is reproducible" $
      withSystemTempDir "late" $ \dir -> do
        let names = map (: []) ['a' .. 'z']
        ensureDir (dir </> [reldir|bin|])
        forM_ (reverse names) $ \name -> do
          file <- parseRelFile name
          let script = dir </> [reldir|bin|] </> file
          SB.writeFile (fromAbsFile script) "#!/nix/store/0123456789abcdefghijklmnopqrstuv-bash-5.3/bin/sh\n"
          setPermissions script (setOwnerExecutable True (setOwnerReadable True emptyPermissions))
        map (renderInstalledPath . installedFilePath) <$> readInstalledFiles "out" (dir </> [relfile|bin|])
          `shouldReturn` [Text.pack (concat ["$out/", name]) | name <- names]

    it "takes the name of a script as the UTF-8 it is" $
      withSystemTempDir "late" $ \dir -> do
        ensureDir (dir </> [reldir|bin|])
        let raw = SB.concat [TE.encodeUtf8 (Text.pack (fromAbsDir dir)), "bin/na\195\175ve"]
        handle <- PosixIO.openFd raw PosixIO.WriteOnly PosixIO.defaultFileFlags {PosixIO.creat = Just 0o755} >>= PosixIO.fdToHandle
        SB.hPut handle "#!/nix/store/0123456789abcdefghijklmnopqrstuv-bash-5.3/bin/sh\n"
        hClose handle
        map (renderInstalledPath . installedFilePath) <$> readInstalledFiles "bin" (dir </> [relfile|bin|])
          `shouldReturn` ["$bin/na\239ve"]

    it "reads past a file that is not a script, though its name is not valid UTF-8" $
      withSystemTempDir "late" $ \dir -> do
        ensureDir (dir </> [reldir|bin|])
        let raw = SB.concat [TE.encodeUtf8 (Text.pack (fromAbsDir dir)), "bin/a\255"]
        handle <- PosixIO.openFd raw PosixIO.WriteOnly PosixIO.defaultFileFlags {PosixIO.creat = Just 0o644} >>= PosixIO.fdToHandle
        SB.hPut handle "#!/nix/store/0123456789abcdefghijklmnopqrstuv-bash-5.3/bin/sh\n"
        hClose handle
        map (renderInstalledPath . installedFilePath) <$> readInstalledFiles "bin" (dir </> [relfile|bin|])
          `shouldReturn` []

    it "fails on the name of a script that is not valid UTF-8, rather than take it for another" $
      withSystemTempDir "late" $ \dir -> do
        ensureDir (dir </> [reldir|bin|])
        let raw = SB.concat [TE.encodeUtf8 (Text.pack (fromAbsDir dir)), "bin/a\255"]
        handle <- PosixIO.openFd raw PosixIO.WriteOnly PosixIO.defaultFileFlags {PosixIO.creat = Just 0o755} >>= PosixIO.fdToHandle
        SB.hPut handle "#!/nix/store/0123456789abcdefghijklmnopqrstuv-bash-5.3/bin/sh\n"
        hClose handle
        readInstalledFiles "bin" (dir </> [relfile|bin|]) `shouldThrow` anyIOException
