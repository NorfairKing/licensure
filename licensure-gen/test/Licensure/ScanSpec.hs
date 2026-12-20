{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Licensure.ScanSpec (spec) where

import qualified Data.ByteString as SB
import qualified Data.Set as Set
import qualified Data.Text as Text
import Licensure.Loader
import Licensure.Manifest (StorePath (..))
import Licensure.Scan
import Path (absfile, fromAbsDir, fromAbsFile, reldir, relfile, (</>))
import Path.IO (createDirLink, createFileLink, ensureDir)
import Test.Syd
import Test.Syd.Path

spec :: Spec
spec = do
  describe "kindOf" $
    -- [check:tag GoldenKinds] Mutation is off for the code that refers to
    -- this, because this covers every case of it: each kind of ELF file, each
    -- bytecode extension, a script executable or not, and which of those wins
    -- where a file is more than one.
    -- Keep it covering every case when that code changes, or turn mutation
    -- back on there.
    it "tells a program or shared library from other ELF files, bytecode by its name, and an executable script by its #!" $
      pureGoldenStringFile "test_resources/kinds.txt" $
        unlines
          [ unwords
              [ fromAbsFile file,
                case executable of
                  FileModeExecutable -> "executable"
                  FileModeNotExecutable -> "not executable",
                show start,
                show (kindOf file executable start)
              ]
          | (file, executable, start) <-
              [ ([absfile|/s/bin/app|], FileModeExecutable, "\DELELF\2\1\1\0\0\0\0\0\0\0\0\0\2\0"),
                ([absfile|/s/lib/libx.so|], FileModeNotExecutable, "\DELELF\2\1\1\0\0\0\0\0\0\0\0\0\3\0"),
                ([absfile|/s/lib/x.o|], FileModeNotExecutable, "\DELELF\2\1\1\0\0\0\0\0\0\0\0\0\1\0"),
                ([absfile|/s/lib/short|], FileModeNotExecutable, "\DELELF\2\1"),
                ([absfile|/s/lib/elf.jar|], FileModeExecutable, "\DELELF\2\1\1\0\0\0\0\0\0\0\0\0\2\0"),
                ([absfile|/s/lib/x.pyc|], FileModeNotExecutable, "\r\r\r\n"),
                ([absfile|/s/lib/x.jar|], FileModeNotExecutable, "PK"),
                ([absfile|/s/lib/X.class|], FileModeNotExecutable, "\202\254"),
                ([absfile|/s/lib/x.pyo|], FileModeNotExecutable, "\r\r"),
                ([absfile|/s/lib/x.wasm|], FileModeNotExecutable, "\NULasm"),
                ([absfile|/s/lib/x.beam|], FileModeNotExecutable, "FOR1"),
                ([absfile|/s/lib/x.elc|], FileModeNotExecutable, ";ELC"),
                ([absfile|/s/bin/run.jar|], FileModeExecutable, "#!/bin/sh\n"),
                ([absfile|/s/bin/script|], FileModeExecutable, "#!/bin/sh\n"),
                ([absfile|/s/share/script|], FileModeNotExecutable, "#!/bin/sh\n"),
                ([absfile|/s/bin/late|], FileModeExecutable, " #!/bin/sh\n"),
                ([absfile|/s/share/doc|], FileModeExecutable, "plain text")
              ]
          ]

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
    it "takes a 32-bit file to be one" $
      elfObjectFrom
        ""
        ( Text.unlines
            [ "ELF Header:",
              "  Class:                             ELF32",
              "  Machine:                           Intel 80386"
            ]
        )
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

    it "takes the class and machine readelf says first, where it says them of each file of an archive" $
      elfObjectFrom
        ""
        ( Text.unlines
            [ "File: libx.a(a.o)",
              "ELF Header:",
              "  Class:                             ELF64",
              "  Machine:                           Advanced Micro Devices X86-64",
              "",
              "File: libx.a(b.o)",
              "ELF Header:",
              "  Class:                             ELF32",
              "  Machine:                           Intel 80386"
            ]
        )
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

    it "reads what readelf says of the dynamic section and the program headers" $
      elfObjectFrom
        ( Text.unlines
            [ "Dynamic section at offset 0x2d88 contains 28 entries:",
              "  Tag        Type                         Name/Value",
              " 0x0000000000000001 (NEEDED)             Shared library: [libz.so.1]",
              " 0x0000000000000001 (NEEDED)             Shared library: [libc.so.6]",
              " 0x0000000000000001 (NEEDED)             Shared library: unbracketed",
              " 0x000000000000000e (SONAME)             Library soname: [libapp.so.1]",
              " 0x000000000000000f (RPATH)              Library rpath: [/old]",
              " 0x000000000000001d (RUNPATH)            Library runpath: [/nix/store/h-z/lib:$ORIGIN/../lib]"
            ]
        )
        ( Text.unlines
            [ "ELF Header:",
              "  Magic:   7f 45 4c 46 02 01 01 00 00 00 00 00 00 00 00 00 ",
              "  Class:                             ELF64",
              "  Type:                              DYN (Position-Independent Executable file)",
              "  Machine:                           Advanced Micro Devices X86-64",
              "",
              "Program Headers:",
              "  INTERP         0x000318 0x0000000000000318 0x0000000000000318 0x00001c 0x00001c R   0x1",
              "      [Requesting program interpreter: /nix/store/h-glibc/lib/ld-linux-x86-64.so.2]"
            ]
        )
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
        let target = tmp </> [relfile|store/h-x|]
        ensureDir (tmp </> [reldir|store|])
        SB.writeFile (fromAbsFile target) "x"
        let link = tmp </> [relfile|store/h-link|]
        createFileLink target link
        files <- filesOfStorePath (StorePath (Text.pack (fromAbsFile link)))
        files `shouldBe` [(link, target)]

      it "follows links within the store, but none out of it" $ \tmp -> do
        let storePath = tmp </> [reldir|store/h-x|]
        ensureDir (storePath </> [reldir|bin|])
        SB.writeFile (fromAbsFile (storePath </> [relfile|bin/x|])) "x"
        let other = tmp </> [reldir|store/h-y|]
        ensureDir other
        SB.writeFile (fromAbsFile (other </> [relfile|y|])) "y"
        let outside = tmp </> [reldir|etc|]
        ensureDir outside
        SB.writeFile (fromAbsFile (outside </> [relfile|z|])) "z"
        createDirLink other (storePath </> [reldir|y|])
        createDirLink outside (storePath </> [reldir|etc|])
        createFileLink (outside </> [relfile|z|]) (storePath </> [relfile|z|])
        files <- filesOfStorePath (StorePath (Text.dropWhileEnd (== '/') (Text.pack (fromAbsDir storePath))))
        files
          `shouldBe` [ (storePath </> [relfile|bin/x|], storePath </> [relfile|bin/x|]),
                       (storePath </> [relfile|y/y|], other </> [relfile|y|])
                     ]
