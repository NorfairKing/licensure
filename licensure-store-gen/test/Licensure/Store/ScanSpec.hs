{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TypeApplications #-}

module Licensure.Store.ScanSpec (spec) where

import Autodocodec
import Control.Monad (forM_)
import qualified Data.Aeson.Encode.Pretty as JSON
import qualified Data.ByteString as SB
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TE
import qualified GHC.Foreign as Foreign
import GHC.IO.Encoding (getFileSystemEncoding)
import Licensure.Store.Elf
import Licensure.Store.Gen ()
import Licensure.Store.Scan
import Licensure.Store.StorePath
import Path (Abs, Dir, File, Path, Rel, absfile, fromAbsDir, fromAbsFile, parseAbsFile, reldir, relfile, (</>))
import Path.IO (copyDirRecur', createDirLink, createFileLink, ensureDir, getPermissions, setOwnerExecutable, setOwnerWritable, setPermissions)
import Test.Syd
import Test.Syd.Path
import Test.Syd.Validity

spec :: Spec
spec = do
  describe "StorePathScan" $ do
    genValidSpec @StorePathScan
    genValidSpec @ScannedFile
    genValidSpec @Kind

    it "reads back what it writes" $
      forAllValid $ \scan ->
        eitherDecodeJSONViaCodec (encodeJSONViaCodec scan) `shouldBe` Right (scan :: StorePathScan)

    -- [check:tag GoldenStorePathScan]
    -- Mutation is off for the code that refers to this, because this
    -- writes every kind of file, ELF object and failure to read one, and
    -- every value reads back as written.
    -- Keep it covering every case when that code changes, or turn mutation
    -- back on there.
    it "writes scans as the obligations command reads them" $
      pureGoldenLazyByteStringFile "test_resources/scan/scans.json" $
        JSON.encodePretty'
          JSON.defConfig
            { JSON.confIndent = JSON.Spaces 2,
              JSON.confCompare = compare,
              JSON.confTrailingNewline = True
            }
          ( toJSONViaCodec
              [ StorePathScan
                  { storePathScanStorePath = StorePath "/nix/store/h-app",
                    storePathScanFiles =
                      [ ScannedFile [absfile|/nix/store/h-app/bin/app|] [absfile|/nix/store/h-app/bin/app|] KindLoadableElf,
                        ScannedFile [absfile|/nix/store/h-app/lib/libapp.so|] [absfile|/nix/store/h-lib/lib/libapp.so.1|] KindLoadableElf,
                        ScannedFile [absfile|/nix/store/h-app/lib/broken.so|] [absfile|/nix/store/h-app/lib/broken.so|] KindLoadableElf,
                        ScannedFile [absfile|/nix/store/h-app/lib/odd.so|] [absfile|/nix/store/h-app/lib/odd.so|] KindLoadableElf,
                        ScannedFile [absfile|/nix/store/h-app/lib/app.o|] [absfile|/nix/store/h-app/lib/app.o|] KindOtherElf,
                        ScannedFile [absfile|/nix/store/h-app/lib/libapp.a|] [absfile|/nix/store/h-app/lib/libapp.a|] KindStaticArchive,
                        ScannedFile [absfile|/nix/store/h-app/share/app.jar|] [absfile|/nix/store/h-app/share/app.jar|] KindBytecode,
                        ScannedFile [absfile|/nix/store/h-app/bin/run|] [absfile|/nix/store/h-app/bin/run|] KindScript,
                        ScannedFile [absfile|/nix/store/h-app/share/doc|] [absfile|/nix/store/h-app/share/doc|] KindOther
                      ],
                    storePathScanObjects =
                      Map.fromList
                        [ ( [absfile|/nix/store/h-app/bin/app|],
                            Right
                              ElfObject
                                { elfObjectTarget = ElfTarget ElfClass64 (ElfMachine "Advanced Micro Devices X86-64"),
                                  elfObjectNeeded = ["libapp.so.1", "libc.so.6"],
                                  elfObjectRunpath = "$ORIGIN/../lib:/nix/store/h-glibc/lib",
                                  elfObjectRpath = "",
                                  elfObjectSoname = Nothing,
                                  elfObjectInterpreter = Just "/nix/store/h-glibc/lib/ld-linux-x86-64.so.2"
                                }
                          ),
                          ( [absfile|/nix/store/h-lib/lib/libapp.so.1|],
                            Right
                              ElfObject
                                { elfObjectTarget = ElfTarget ElfClass32 (ElfMachine "Intel 80386"),
                                  elfObjectNeeded = [],
                                  elfObjectRunpath = "",
                                  elfObjectRpath = "/old",
                                  elfObjectSoname = Just "libapp.so.1",
                                  elfObjectInterpreter = Nothing
                                }
                          ),
                          ( [absfile|/nix/store/h-app/lib/odd.so|],
                            Right
                              ElfObject
                                { elfObjectTarget = ElfTarget (ElfClassOther "none") (ElfMachine "None"),
                                  elfObjectNeeded = [],
                                  elfObjectRunpath = "",
                                  elfObjectRpath = "",
                                  elfObjectSoname = Nothing,
                                  elfObjectInterpreter = Nothing
                                }
                          ),
                          ([absfile|/nix/store/h-app/lib/broken.so|], Left (ElfReadErrorDynamicSection "readelf: Error: no dynamic section")),
                          ([absfile|/nix/store/h-app/lib/truncated.so|], Left (ElfReadErrorProgramHeaders "readelf: Error: truncated"))
                        ]
                  },
                StorePathScan
                  { storePathScanStorePath = StorePath "/nix/store/h-empty",
                    storePathScanFiles = [],
                    storePathScanObjects = Map.empty
                  }
              ]
          )

  describe "StaticArchiveScan" $ do
    genValidSpec @StaticArchiveScan
    genValidSpec @StaticArchive

    it "reads back what it writes" $
      forAllValid $ \scan ->
        eitherDecodeJSONViaCodec (encodeJSONViaCodec scan) `shouldBe` Right (scan :: StaticArchiveScan)

    -- [check:ref GoldenStorePathScan]
    it "writes whether a store path holds a static archive as the obligations command reads it" $
      pureGoldenLazyByteStringFile "test_resources/scan/static-archives.json" $
        JSON.encodePretty'
          JSON.defConfig
            { JSON.confIndent = JSON.Spaces 2,
              JSON.confCompare = compare,
              JSON.confTrailingNewline = True
            }
          (toJSONViaCodec [StaticArchiveScan (StorePath "/nix/store/h-app") StaticArchiveHeld, StaticArchiveScan (StorePath "/nix/store/h-empty") StaticArchiveNone])

  describe "scanStorePath" $
    tempDirSpec "licensure-scan" $
      it "takes every file of a store path with its kind, sorted, and what the dynamic loader reads of those it can load" $ \tmp -> do
        copyDirRecur' [reldir|test_resources/scan/scan-store-path|] tmp
        let archived = tmp </> [reldir|store/h-z|]
        let plain = tmp </> [reldir|store/h-plain|]
        let withProgram = tmp </> [reldir|store/h-program|]
        let program = withProgram </> [relfile|bin/program|]
        let pathOf :: Path Abs Dir -> StorePath
            pathOf = StorePath . Text.dropWhileEnd (== '/') . Text.pack . fromAbsDir
        scanned <- mapM (scanStorePath . pathOf) [archived, plain, withProgram]
        -- What readelf says of the program is readElfObject's to work out.
        programObject <- readElfObject program
        let file :: Path Abs Dir -> Path Rel File -> Kind -> ScannedFile
            file storePath rel = ScannedFile (storePath </> rel) (storePath </> rel)
        scanned
          `shouldBe` [ StorePathScan
                         { storePathScanStorePath = pathOf archived,
                           storePathScanFiles = [file archived [relfile|lib/libz.a|] KindStaticArchive, file archived [relfile|share/a|] KindOther, file archived [relfile|share/b|] KindOther],
                           storePathScanObjects = Map.empty
                         },
                       StorePathScan
                         { storePathScanStorePath = pathOf plain,
                           storePathScanFiles = [file plain [relfile|share/a|] KindOther],
                           storePathScanObjects = Map.empty
                         },
                       StorePathScan
                         { storePathScanStorePath = pathOf withProgram,
                           storePathScanFiles = [file withProgram [relfile|bin/program|] KindLoadableElf],
                           storePathScanObjects = Map.singleton program programObject
                         }
                     ]

  describe "scanStaticArchive" $
    tempDirSpec "licensure-scan" $
      it "takes whether a store path holds a static archive" $ \tmp -> do
        copyDirRecur' [reldir|test_resources/scan/scan-store-path|] tmp
        let pathOf :: Path Abs Dir -> StorePath
            pathOf = StorePath . Text.dropWhileEnd (== '/') . Text.pack . fromAbsDir
        let archived = pathOf (tmp </> [reldir|store/h-z|])
        let plain = pathOf (tmp </> [reldir|store/h-plain|])
        scanned <- mapM scanStaticArchive [archived, plain]
        scanned `shouldBe` [StaticArchiveScan archived StaticArchiveHeld, StaticArchiveScan plain StaticArchiveNone]

  describe "scanFiles" $
    tempDirSpec "licensure-scan" $ do
      it "takes the files of each store path with their kinds, as known or as read, but for links to nothing and links that loop, and reads what the dynamic loader reads only of programs and shared libraries it read" $ \tmp -> do
        copyDirRecur' [reldir|test_resources/scan/scan-files|] tmp
        let x = tmp </> [reldir|store/h-x|]
        let y = tmp </> [reldir|store/h-y|]
        let script = x </> [relfile|bin/script|]
        getPermissions script >>= setPermissions script . setOwnerExecutable True
        ensureDir (y </> [reldir|lib|])
        createFileLink (x </> [relfile|share/doc|]) (y </> [relfile|lib/doc|])
        createFileLink (y </> [relfile|nothing|]) (y </> [relfile|lib/gone|])
        createFileLink [relfile|self|] (y </> [relfile|lib/self|])
        let pathOf :: Path Abs Dir -> StorePath
            pathOf = StorePath . Text.dropWhileEnd (== '/') . Text.pack . fromAbsDir
        (files, objects) <- scanFiles (Map.fromList [(x </> [relfile|share/doc|], KindBytecode), (x </> [relfile|lib/libknown.so|], KindLoadableElf)]) [pathOf x, pathOf y]
        ([(storePath, sortOn scannedFilePath scanned) | (storePath, scanned) <- files], Map.keys objects)
          `shouldBe` ( [ ( pathOf x,
                           [ ScannedFile (x </> [relfile|bin/program|]) (x </> [relfile|bin/program|]) KindLoadableElf,
                             ScannedFile script script KindScript,
                             ScannedFile (x </> [relfile|lib/libknown.so|]) (x </> [relfile|lib/libknown.so|]) KindLoadableElf,
                             ScannedFile (x </> [relfile|share/doc|]) (x </> [relfile|share/doc|]) KindBytecode
                           ]
                         ),
                         (pathOf y, [ScannedFile (y </> [relfile|lib/doc|]) (x </> [relfile|share/doc|]) KindBytecode])
                       ],
                       [x </> [relfile|bin/program|]]
                     )

      it "fails, naming its bytes, on a link whose name is not valid UTF-8, which a scan cannot name, even to a file whose name is" $ \tmp -> do
        let x = tmp </> [reldir|store/h-x|]
        let y = tmp </> [reldir|store/h-y|]
        ensureDir (x </> [reldir|share|])
        ensureDir (y </> [reldir|lib|])
        SB.writeFile (fromAbsFile (x </> [relfile|share/doc|])) "doc"
        let raw = SB.concat [TE.encodeUtf8 (Text.pack (fromAbsDir y)), "lib/\xff"]
        encoding <- getFileSystemEncoding
        link <- SB.useAsCStringLen raw (Foreign.peekCStringLen encoding) >>= parseAbsFile
        createFileLink (x </> [relfile|share/doc|]) link
        scanFiles Map.empty [StorePath (Text.dropWhileEnd (== '/') (Text.pack (fromAbsDir y)))]
          `shouldThrow` (== userError (unwords ["licensure-store: the path", show raw, "is not valid UTF-8, which a scan cannot name."]))

      it "fails, naming its bytes, on a link to a file whose name is not valid UTF-8, which a scan cannot name, even when the link's name is" $ \tmp -> do
        let x = tmp </> [reldir|store/h-x|]
        let y = tmp </> [reldir|store/h-y|]
        ensureDir (x </> [reldir|share|])
        ensureDir (y </> [reldir|lib|])
        let raw = SB.concat [TE.encodeUtf8 (Text.pack (fromAbsDir x)), "share/\xff"]
        encoding <- getFileSystemEncoding
        notUtf8 <- SB.useAsCStringLen raw (Foreign.peekCStringLen encoding) >>= parseAbsFile
        SB.writeFile (fromAbsFile notUtf8) "not UTF-8"
        createFileLink notUtf8 (y </> [relfile|lib/doc|])
        scanFiles Map.empty [StorePath (Text.dropWhileEnd (== '/') (Text.pack (fromAbsDir y)))]
          `shouldThrow` (== userError (unwords ["licensure-store: the path", show raw, "is not valid UTF-8, which a scan cannot name."]))

  describe "kindOf" $ do
    it "tells a program or shared library, which the dynamic loader can load, from other ELF files, by the type in its header, whatever it is named" $
      map
        (\(file, executable, start) -> kindOf file executable start)
        [ ([absfile|/s/bin/app|], FileModeExecutable, "\DELELF\2\1\1\0\0\0\0\0\0\0\0\0\2\0"),
          ([absfile|/s/lib/libx.so|], FileModeNotExecutable, "\DELELF\2\1\1\0\0\0\0\0\0\0\0\0\3\0"),
          ([absfile|/s/lib/x.o|], FileModeNotExecutable, "\DELELF\2\1\1\0\0\0\0\0\0\0\0\0\1\0"),
          ([absfile|/s/lib/core|], FileModeNotExecutable, "\DELELF\2\1\1\0\0\0\0\0\0\0\0\0\4\0"),
          ([absfile|/s/lib/big-endian|], FileModeExecutable, "\DELELF\2\2\1\0\0\0\0\0\0\0\0\0\0\2"),
          ([absfile|/s/lib/short|], FileModeNotExecutable, "\DELELF\2\1"),
          ([absfile|/s/lib/elf.jar|], FileModeExecutable, "\DELELF\2\1\1\0\0\0\0\0\0\0\0\0\2\0")
        ]
        `shouldBe` [KindLoadableElf, KindLoadableElf, KindOtherElf, KindOtherElf, KindOtherElf, KindOtherElf, KindLoadableElf]

    it "tells bytecode by its name, whatever it starts with or whether it is executable" $
      map
        (\(file, executable, start) -> kindOf file executable start)
        [ ([absfile|/s/lib/x.pyc|], FileModeNotExecutable, "\r\r\r\n"),
          ([absfile|/s/lib/x.jar|], FileModeNotExecutable, "PK"),
          ([absfile|/s/lib/X.class|], FileModeNotExecutable, "\202\254"),
          ([absfile|/s/lib/x.pyo|], FileModeNotExecutable, "\r\r"),
          ([absfile|/s/lib/x.wasm|], FileModeNotExecutable, "\NULasm"),
          ([absfile|/s/lib/x.beam|], FileModeNotExecutable, "FOR1"),
          ([absfile|/s/lib/x.elc|], FileModeNotExecutable, ";ELC"),
          ([absfile|/s/bin/run.jar|], FileModeExecutable, "#!/bin/sh\n")
        ]
        `shouldBe` replicate 8 KindBytecode

    it "tells a script by the #! it starts with, only where it is executable" $
      map
        (\(file, executable, start) -> kindOf file executable start)
        [ ([absfile|/s/bin/script|], FileModeExecutable, "#!/bin/sh\n"),
          ([absfile|/s/share/script|], FileModeNotExecutable, "#!/bin/sh\n"),
          ([absfile|/s/bin/late|], FileModeExecutable, " #!/bin/sh\n"),
          ([absfile|/s/share/doc|], FileModeExecutable, "plain text"),
          ([absfile|/s/share/x.py|], FileModeNotExecutable, "import os\n")
        ]
        `shouldBe` [KindScript, KindOther, KindOther, KindOther, KindOther]

    it "tells a static archive by the magic it starts with, whatever it is named, and nothing else that starts like one" $
      map
        (\(file, executable, start) -> kindOf file executable start)
        [ ([absfile|/s/lib/libx.a|], FileModeNotExecutable, "!<arch>\n/               "),
          ([absfile|/s/lib/libx.rlib|], FileModeNotExecutable, "!<arch>\n"),
          ([absfile|/s/lib/thin.a|], FileModeNotExecutable, "!<thin>\n"),
          ([absfile|/s/share/doc|], FileModeNotExecutable, "!<arch> is how an archive starts")
        ]
        `shouldBe` [KindStaticArchive, KindStaticArchive, KindOther, KindOther]

  describe "readKind" $
    tempDirSpec "licensure-scan" $
      it "reads whether a file of the store, which cannot be written, is executable, and how it starts" $ \tmp -> do
        copyDirRecur' [reldir|test_resources/scan/read-kind|] tmp
        let script = tmp </> [relfile|script|]
        let notExecutable = tmp </> [relfile|not-executable|]
        let program = tmp </> [relfile|program|]
        getPermissions script >>= setPermissions script . setOwnerExecutable True
        forM_ [script, notExecutable, program] $ \file ->
          getPermissions file >>= setPermissions file . setOwnerWritable False
        kinds <- mapM readKind [script, notExecutable, program]
        kinds `shouldBe` [KindScript, KindOther, KindLoadableElf]

  describe "holdsStaticArchive" $
    tempDirSpec "licensure-scan" $ do
      it "finds a static archive, C's or Rust's, anywhere under a store path, and nothing where there is none" $ \tmp -> do
        copyDirRecur' [reldir|test_resources/scan/holds-static-archive|] tmp
        let archives = tmp </> [reldir|store/h-archives|]
        let rlibs = tmp </> [reldir|store/h-rlibs|]
        let shared = tmp </> [reldir|store/h-shared|]
        found <- mapM (holdsStaticArchive . StorePath . Text.dropWhileEnd (== '/') . Text.pack . fromAbsDir) [archives, rlibs, shared]
        found `shouldBe` [True, True, False]

      it "finds none in a store path that is a file, or that is not one" $ \tmp -> do
        copyDirRecur' [reldir|test_resources/scan/store-path-file|] tmp
        let file = tmp </> [relfile|store/h-libx.a|]
        found <- mapM holdsStaticArchive [StorePath (Text.pack (fromAbsFile file)), StorePath "store/h-relative"]
        found `shouldBe` [False, False]

      it "follows links within the store, but none out of it, nor back into where it already is" $ \tmp -> do
        copyDirRecur' [reldir|test_resources/scan/archive-links|] tmp
        let storePath = tmp </> [reldir|store/h-x|]
        ensureDir (storePath </> [reldir|lib|])
        let other = tmp </> [reldir|store/h-y|]
        let outside = tmp </> [reldir|etc|]
        createDirLink outside (storePath </> [reldir|lib/etc|])
        -- Two links back into it make a walk that follows them branch out
        -- without end.
        createDirLink storePath (storePath </> [reldir|lib/loop|])
        createDirLink storePath (storePath </> [reldir|lib/other-loop|])
        alone <- holdsStaticArchive (StorePath (Text.dropWhileEnd (== '/') (Text.pack (fromAbsDir storePath))))
        createDirLink other (storePath </> [reldir|lib/y|])
        linked <- holdsStaticArchive (StorePath (Text.dropWhileEnd (== '/') (Text.pack (fromAbsDir storePath))))
        (alone, linked) `shouldBe` (False, True)

  describe "elfObjectFrom" $ do
    it "takes a 32-bit file to be one" $ do
      headers <- TE.decodeUtf8Lenient <$> SB.readFile "test_resources/scan/readelf/32-bit-headers.txt"
      elfObjectFrom
        ""
        headers
        `shouldBe` ElfObject
          { elfObjectTarget =
              ElfTarget
                { elfTargetClass = ElfClass32,
                  elfTargetMachine = ElfMachine "Intel 80386"
                },
            elfObjectNeeded = [],
            elfObjectRunpath = "",
            elfObjectRpath = "",
            elfObjectSoname = Nothing,
            elfObjectInterpreter = Nothing
          }

    it "takes the class and machine readelf says first, where it says them of each file of an archive" $ do
      headers <- TE.decodeUtf8Lenient <$> SB.readFile "test_resources/scan/readelf/archive-headers.txt"
      elfObjectFrom
        ""
        headers
        `shouldBe` ElfObject
          { elfObjectTarget =
              ElfTarget
                { elfTargetClass = ElfClass64,
                  elfTargetMachine = ElfMachine "Advanced Micro Devices X86-64"
                },
            elfObjectNeeded = [],
            elfObjectRunpath = "",
            elfObjectRpath = "",
            elfObjectSoname = Nothing,
            elfObjectInterpreter = Nothing
          }

    it "reads what readelf says of the dynamic section and the program headers" $ do
      dynamic <- TE.decodeUtf8Lenient <$> SB.readFile "test_resources/scan/readelf/dynamic-section.txt"
      headers <- TE.decodeUtf8Lenient <$> SB.readFile "test_resources/scan/readelf/headers.txt"
      elfObjectFrom
        dynamic
        headers
        `shouldBe` ElfObject
          { elfObjectTarget =
              ElfTarget
                { elfTargetClass = ElfClass64,
                  elfTargetMachine = ElfMachine "Advanced Micro Devices X86-64"
                },
            elfObjectNeeded = ["libz.so.1", "libc.so.6"],
            elfObjectRunpath = "/nix/store/h-z/lib:$ORIGIN/../lib",
            elfObjectRpath = "/old",
            elfObjectSoname = Just "libapp.so.1",
            elfObjectInterpreter = Just "/nix/store/h-glibc/lib/ld-linux-x86-64.so.2"
          }

  describe "filesOfStorePath" $
    tempDirSpec "licensure-scan" $ do
      it "takes a store path that is a file, as reached and as the file it is" $ \tmp -> do
        copyDirRecur' [reldir|test_resources/scan/file-store-path|] tmp
        let target = tmp </> [relfile|store/h-x|]
        let link = tmp </> [relfile|store/h-link|]
        createFileLink target link
        files <- filesOfStorePath (StorePath (Text.pack (fromAbsFile link)))
        files `shouldBe` [(link, target)]

      it "follows links within the store, but none out of it, nor back into where it already is" $ \tmp -> do
        copyDirRecur' [reldir|test_resources/scan/file-links|] tmp
        let storePath = tmp </> [reldir|store/h-x|]
        let other = tmp </> [reldir|store/h-y|]
        let outside = tmp </> [reldir|etc|]
        createDirLink other (storePath </> [reldir|y|])
        createDirLink outside (storePath </> [reldir|etc|])
        createFileLink (outside </> [relfile|z|]) (storePath </> [relfile|z|])
        createDirLink storePath (storePath </> [reldir|bin/loop|])
        createDirLink storePath (storePath </> [reldir|bin/other-loop|])
        createFileLink (other </> [relfile|y|]) (outside </> [relfile|back|])
        files <- filesOfStorePath (StorePath (Text.dropWhileEnd (== '/') (Text.pack (fromAbsDir storePath))))
        files
          `shouldBe` [ (storePath </> [relfile|bin/x|], storePath </> [relfile|bin/x|]),
                       (storePath </> [relfile|y/y|], other </> [relfile|y|])
                     ]
