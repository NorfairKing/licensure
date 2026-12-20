{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Licensure.ScanSpec (spec) where

import Control.Monad (forM_)
import qualified Data.ByteString as SB
import qualified Data.Set as Set
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TE
import Licensure.Loader
import Licensure.Manifest (StorePath (..))
import Licensure.Scan
import Path (absfile, fromAbsDir, fromAbsFile, reldir, relfile, (</>))
import Path.IO (copyDirRecur, createDirLink, createFileLink, ensureDir, getPermissions, setOwnerExecutable, setOwnerWritable, setPermissions)
import Test.Syd
import Test.Syd.Path

spec :: Spec
spec = do
  describe "scanStore" $
    tempDirSpec "licensure-scan" $
      it "takes a store path that holds only a static archive or a Rust library to hold object code, because those hold ELF files, as the README says of what is shipped" $ \tmp -> do
        copyDirRecur [reldir|test_resources/scan/static-archives|] tmp
        let archive = tmp </> [reldir|store/h-archive|]
        let rlib = tmp </> [reldir|store/h-rlib|]
        let storePaths = map (StorePath . Text.dropWhileEnd (== '/') . Text.pack . fromAbsDir) [archive, rlib]
        scan <-
          scanStore
            ScanInputs
              { scanInputsClosure = storePaths,
                scanInputsTraced = Set.empty,
                scanInputsPackageOutputs = [],
                scanInputsSystemLibraries = Set.empty
              }
        closureScanObject scan `shouldBe` Set.fromList storePaths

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
        copyDirRecur [reldir|test_resources/scan/read-kind|] tmp
        let script = tmp </> [relfile|script|]
        let notExecutable = tmp </> [relfile|not-executable|]
        let program = tmp </> [relfile|program|]
        getPermissions script >>= setPermissions script . setOwnerExecutable True
        forM_ [script, notExecutable, program] $ \file ->
          getPermissions file >>= setPermissions file . setOwnerWritable False
        kinds <- mapM readKind [script, notExecutable, program]
        kinds `shouldBe` [KindScript, KindOther, KindLoadableElf]

  describe "isObjectCode" $
    it "takes ELF files, static archives and bytecode to be object code, and scripts and other files not to be" $
      map isObjectCode [KindLoadableElf, KindOtherElf, KindStaticArchive, KindBytecode, KindScript, KindOther]
        `shouldBe` [True, True, True, True, False, False]

  describe "holdsStaticArchive" $
    tempDirSpec "licensure-scan" $ do
      it "finds a static archive, C's or Rust's, anywhere under a store path, and nothing where there is none" $ \tmp -> do
        copyDirRecur [reldir|test_resources/scan/holds-static-archive|] tmp
        let archives = tmp </> [reldir|store/h-archives|]
        let rlibs = tmp </> [reldir|store/h-rlibs|]
        let shared = tmp </> [reldir|store/h-shared|]
        found <- mapM (holdsStaticArchive . StorePath . Text.dropWhileEnd (== '/') . Text.pack . fromAbsDir) [archives, rlibs, shared]
        found `shouldBe` [True, True, False]

      it "finds none in a store path that is a file, or that is not one" $ \tmp -> do
        copyDirRecur [reldir|test_resources/scan/store-path-file|] tmp
        let file = tmp </> [relfile|store/h-libx.a|]
        found <- mapM holdsStaticArchive [StorePath (Text.pack (fromAbsFile file)), StorePath "store/h-relative"]
        found `shouldBe` [False, False]

      it "follows links within the store, but none out of it, nor back into where it already is" $ \tmp -> do
        copyDirRecur [reldir|test_resources/scan/archive-links|] tmp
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

  describe "storePathOf" $ do
    it "takes the store path a file in the store is in" $
      map (storePathOf (Set.singleton "/nix/store/")) [[absfile|/nix/store/h-x/lib/libx.so|], [absfile|/nix/store/h-x|], [absfile|/usr/lib/libx.so|]]
        `shouldBe` [Just (StorePath "/nix/store/h-x"), Just (StorePath "/nix/store/h-x"), Nothing]

    it "takes the store path a file is in, in a store elsewhere than /nix/store" $
      map (storePathOf (Set.singleton "/home/u/store/")) [[absfile|/home/u/store/h-x/lib/libx.so|], [absfile|/nix/store/h-x/lib/libx.so|]]
        `shouldBe` [Just (StorePath "/home/u/store/h-x"), Nothing]

  describe "storeOf" $
    it "takes the directory of the store a store path is in" $
      map storeOf [StorePath "/nix/store/h-x", StorePath "/home/u/store/h-x"]
        `shouldBe` ["/nix/store/", "/home/u/store/"]

  describe "isSharedLibrary" $
    it "takes a file named as a shared library, versioned or not, for one" $
      map isSharedLibrary [[absfile|/s/lib/libx.so|], [absfile|/s/lib/libx.so.1.2|], [absfile|/s/lib/libx.a|], [absfile|/s/lib/libso.txt|]]
        `shouldBe` [True, True, False, False]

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
        copyDirRecur [reldir|test_resources/scan/file-store-path|] tmp
        let target = tmp </> [relfile|store/h-x|]
        let link = tmp </> [relfile|store/h-link|]
        createFileLink target link
        files <- filesOfStorePath (StorePath (Text.pack (fromAbsFile link)))
        files `shouldBe` [(link, target)]

      it "follows links within the store, but none out of it, nor back into where it already is" $ \tmp -> do
        copyDirRecur [reldir|test_resources/scan/file-links|] tmp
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
