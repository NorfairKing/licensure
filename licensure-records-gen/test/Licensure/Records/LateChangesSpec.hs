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
    it "records nothing where no script names a path in the store" $ do
      plain <- SB.readFile "test_resources/late-changes/no-store-path/installed/out/bin/plain"
      binary <- SB.readFile "test_resources/late-changes/no-store-path/installed/out/bin/binary"
      listing <- SB.readFile "test_resources/late-changes/no-store-path/installed/out/bin/listing"
      lateChanges
        (StoreDir "/nix/store")
        [ InstalledFile
            { installedFilePath = InstalledPath "out" (Just "bin/plain"),
              installedFileContents = plain
            },
          InstalledFile
            { installedFilePath = InstalledPath "out" (Just "bin/binary"),
              installedFileContents = binary
            },
          InstalledFile
            { installedFilePath = InstalledPath "out" (Just "bin/listing"),
              installedFileContents = listing
            }
        ]
        `shouldReturn` ( Record
                           { recordPatches = Just [],
                             recordFiles = [],
                             recordEditedFiles = Just [],
                             recordSourceSubdir = Nothing
                           },
                         []
                       )

    it "records a script that names a path in the store, adding it as it is installed with the hashes of store paths replaced" $ stagedGolden $ \golden -> do
      greet <- SB.readFile "test_resources/late-changes/store-path/installed/out/bin/greet"
      plain <- SB.readFile "test_resources/late-changes/store-path/installed/bin/bin/plain"
      let goldens = ["test_resources/late-changes/store-path/diffs/out/bin/greet.diff"]
      (record, diffs) <-
        lateChanges
          (StoreDir "/nix/store")
          [ InstalledFile
              { installedFilePath = InstalledPath "out" (Just "bin/greet"),
                installedFileContents = greet
              },
            InstalledFile
              { installedFilePath = InstalledPath "bin" (Just "bin/plain"),
                installedFileContents = plain
              }
          ]
      (record, length diffs)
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
                     length goldens
                   )
      forM_ (zip goldens diffs) $ \(file, diff) -> golden (pureGoldenByteStringFile file diff)

    it "records a script that names a path in the store but holds a byte that makes git take it for binary as one it cannot show" $ do
      (record, diffs) <-
        lateChanges
          (StoreDir "/nix/store")
          [ InstalledFile
              { installedFilePath = InstalledPath "out" (Just "bin/run"),
                installedFileContents = "#!/nix/store/0123456789abcdfghijklmnpqrsvwxyz-bash/bin/sh\n\0\n"
              }
          ]
      record
        `shouldBe` Record
          { recordPatches = Just [],
            recordFiles =
              [ ChangedFile
                  { changedFilePath = "$out/bin/run",
                    changedFileContents = ContentsChangeIncomparable,
                    changedFileMode = ModeChangeNone
                  }
              ],
            recordEditedFiles = Just ["$out/bin/run"],
            recordSourceSubdir = Nothing
          }
      pure (pureGoldenByteStringFile "test_resources/late-changes/binary/diffs.diff" (SB.concat diffs))

    it "records a script that names a path in the store only past its interpreter line" $ stagedGolden $ \golden -> do
      run <- SB.readFile "test_resources/late-changes/store-path-past-interpreter/installed/out/bin/run"
      let goldens = ["test_resources/late-changes/store-path-past-interpreter/diffs/out/bin/run.diff"]
      (record, diffs) <-
        lateChanges
          (StoreDir "/nix/store")
          [ InstalledFile
              { installedFilePath = InstalledPath "out" (Just "bin/run"),
                installedFileContents = run
              }
          ]
      (record, length diffs)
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
                     length goldens
                   )
      forM_ (zip goldens diffs) $ \(file, diff) -> golden (pureGoldenByteStringFile file diff)

    it "records the scripts that name a path in the store of the build, in the order given, and no others" $ stagedGolden $ \golden -> do
      b <- SB.readFile "test_resources/late-changes/other-store/installed/out/bin/b"
      nix <- SB.readFile "test_resources/late-changes/other-store/installed/out/bin/nix"
      library <- SB.readFile "test_resources/late-changes/other-store/installed/out/lib/a.so"
      a <- SB.readFile "test_resources/late-changes/other-store/installed/lib/bin/a"
      let goldens = ["test_resources/late-changes/other-store/diffs/out/bin/b.diff", "test_resources/late-changes/other-store/diffs/lib/bin/a.diff"]
      (record, diffs) <-
        lateChanges
          (StoreDir "/gnu/store")
          [ InstalledFile
              { installedFilePath = InstalledPath "out" (Just "bin/b"),
                installedFileContents = b
              },
            InstalledFile
              { installedFilePath = InstalledPath "out" (Just "bin/nix"),
                installedFileContents = nix
              },
            InstalledFile
              { installedFilePath = InstalledPath "out" (Just "lib/a.so"),
                installedFileContents = library
              },
            InstalledFile
              { installedFilePath = InstalledPath "lib" (Just "bin/a"),
                installedFileContents = a
              }
          ]
      (record, length diffs)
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
                     length goldens
                   )
      forM_ (zip goldens diffs) $ \(file, diff) -> golden (pureGoldenByteStringFile file diff)

    it "says where a script does not end in a newline" $ stagedGolden $ \golden -> do
      run <- SB.readFile "test_resources/late-changes/unterminated/installed/out/bin/run"
      let goldens = ["test_resources/late-changes/unterminated/diffs/out/bin/run.diff"]
      (record, diffs) <-
        lateChanges
          (StoreDir "/nix/store")
          [ InstalledFile
              { installedFilePath = InstalledPath "out" (Just "bin/run"),
                installedFileContents = run
              }
          ]
      (record, length diffs)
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
                     length goldens
                   )
      forM_ (zip goldens diffs) $ \(file, diff) -> golden (pureGoldenByteStringFile file diff)

  describe "readInstalledFiles" $ do
    it "reads an output that is a single script as the output itself" $ stagedGolden $ \golden ->
      withSystemTempDir "late" $ \dir -> do
        let script = dir </> [relfile|out|]
        SB.readFile "test_resources/late-changes/single-script/installed/out" >>= SB.writeFile (fromAbsFile script)
        setPermissions script (setOwnerExecutable True (setOwnerReadable True emptyPermissions))
        let goldens = ["test_resources/late-changes/single-script/diffs/out.diff"]
        (record, diffs) <- readInstalledFiles "out" script >>= lateChanges (StoreDir "/nix/store")
        (record, length diffs)
          `shouldBe` ( Record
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
                       length goldens
                     )
        forM_ (zip goldens diffs) $ \(file, diff) -> golden (pureGoldenByteStringFile file diff)

    it "reads the executable files of an output that is a directory, but not a link or what is not executable" $ stagedGolden $ \golden ->
      withSystemTempDir "late" $ \dir -> do
        let output = dir </> [relfile|bin|]
        let executableScript = dir </> [relfile|bin/bin/greet|]
        let plainScript = dir </> [relfile|bin/share/greet.sh|]
        let link = dir </> [relfile|bin/bin/link|]
        ensureDir (parent executableScript)
        ensureDir (parent plainScript)
        SB.readFile "test_resources/late-changes/directory/installed/bin/bin/greet" >>= SB.writeFile (fromAbsFile executableScript)
        SB.readFile "test_resources/late-changes/directory/installed/bin/share/greet.sh" >>= SB.writeFile (fromAbsFile plainScript)
        setPermissions executableScript (setOwnerExecutable True (setOwnerReadable True emptyPermissions))
        createFileLink executableScript link
        let goldens = ["test_resources/late-changes/directory/diffs/bin/bin/greet.diff"]
        (record, diffs) <- readInstalledFiles "bin" output >>= lateChanges (StoreDir "/nix/store")
        (record, length diffs)
          `shouldBe` ( Record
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
                       length goldens
                     )
        forM_ (zip goldens diffs) $ \(file, diff) -> golden (pureGoldenByteStringFile file diff)

    it "reads the scripts of an output in the order of their paths, whatever order its directory lists them in, so that the record of its changes is reproducible" $
      withSystemTempDir "late" $ \dir -> do
        let names = map (: []) ['a' .. 'z']
        interpreterLine <- SB.readFile "test_resources/late-changes/interpreter-line"
        ensureDir (dir </> [reldir|bin|])
        forM_ (map (: []) ['z', 'y' .. 'a']) $ \name -> do
          file <- parseRelFile name
          let script = dir </> [reldir|bin|] </> file
          SB.writeFile (fromAbsFile script) interpreterLine
          setPermissions script (setOwnerExecutable True (setOwnerReadable True emptyPermissions))
        map (renderInstalledPath . installedFilePath) <$> readInstalledFiles "out" (dir </> [relfile|bin|])
          `shouldReturn` [Text.pack (concat ["$out/", name]) | name <- names]

    it "takes the name of a script as the UTF-8 it is" $
      withSystemTempDir "late" $ \dir -> do
        ensureDir (dir </> [reldir|bin|])
        let raw = SB.concat [TE.encodeUtf8 (Text.pack (fromAbsDir dir)), "bin/na\195\175ve"]
        handle <- PosixIO.openFd raw PosixIO.WriteOnly PosixIO.defaultFileFlags {PosixIO.creat = Just 0o755} >>= PosixIO.fdToHandle
        SB.readFile "test_resources/late-changes/interpreter-line" >>= SB.hPut handle
        hClose handle
        map (renderInstalledPath . installedFilePath) <$> readInstalledFiles "bin" (dir </> [relfile|bin|])
          `shouldReturn` ["$bin/na\239ve"]

    it "reads past a file that is not a script, though its name is not valid UTF-8" $
      withSystemTempDir "late" $ \dir -> do
        ensureDir (dir </> [reldir|bin|])
        let raw = SB.concat [TE.encodeUtf8 (Text.pack (fromAbsDir dir)), "bin/a\255"]
        handle <- PosixIO.openFd raw PosixIO.WriteOnly PosixIO.defaultFileFlags {PosixIO.creat = Just 0o644} >>= PosixIO.fdToHandle
        SB.readFile "test_resources/late-changes/interpreter-line" >>= SB.hPut handle
        hClose handle
        map (renderInstalledPath . installedFilePath) <$> readInstalledFiles "bin" (dir </> [relfile|bin|])
          `shouldReturn` []

    it "fails on the name of a script that is not valid UTF-8, rather than take it for another" $
      withSystemTempDir "late" $ \dir -> do
        ensureDir (dir </> [reldir|bin|])
        let raw = SB.concat [TE.encodeUtf8 (Text.pack (fromAbsDir dir)), "bin/a\255"]
        handle <- PosixIO.openFd raw PosixIO.WriteOnly PosixIO.defaultFileFlags {PosixIO.creat = Just 0o755} >>= PosixIO.fdToHandle
        SB.readFile "test_resources/late-changes/interpreter-line" >>= SB.hPut handle
        hClose handle
        readInstalledFiles "bin" (dir </> [relfile|bin|]) `shouldThrow` anyIOException
