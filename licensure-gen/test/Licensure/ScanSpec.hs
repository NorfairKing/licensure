{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Licensure.ScanSpec (spec) where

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
    it "tells a program or shared library from other ELF files, bytecode by its name, and an executable script by its #!" $
      [ kindOf [absfile|/s/bin/app|] True "\DELELF\2\1\1\0\0\0\0\0\0\0\0\0\2\0",
        kindOf [absfile|/s/lib/libx.so|] False "\DELELF\2\1\1\0\0\0\0\0\0\0\0\0\3\0",
        kindOf [absfile|/s/lib/x.o|] False "\DELELF\2\1\1\0\0\0\0\0\0\0\0\0\1\0",
        kindOf [absfile|/s/lib/x.pyc|] False "\r\r\r\n",
        kindOf [absfile|/s/lib/x.jar|] False "PK",
        kindOf [absfile|/s/lib/X.class|] False "\202\254",
        kindOf [absfile|/s/lib/x.pyo|] False "\r\r",
        kindOf [absfile|/s/lib/x.wasm|] False "\NULasm",
        kindOf [absfile|/s/lib/x.beam|] False "FOR1",
        kindOf [absfile|/s/lib/x.elc|] False ";ELC",
        kindOf [absfile|/s/bin/script|] True "#!/bin/sh\n",
        kindOf [absfile|/s/share/script|] False "#!/bin/sh\n",
        kindOf [absfile|/s/share/doc|] True "plain text"
      ]
        `shouldBe` [KindLoadableElf, KindLoadableElf, KindOtherElf, KindBytecode, KindBytecode, KindBytecode, KindBytecode, KindBytecode, KindBytecode, KindBytecode, KindScript, KindOther, KindOther]

  describe "storePathOf" $
    it "takes the store path a file in the store is in" $
      map storePathOf [[absfile|/nix/store/h-x/lib/libx.so|], [absfile|/nix/store/h-x|], [absfile|/usr/lib/libx.so|]]
        `shouldBe` [Just (StorePath "/nix/store/h-x"), Just (StorePath "/nix/store/h-x"), Nothing]

  describe "isSharedLibrary" $
    it "takes a file named as a shared library, versioned or not, for one" $
      map isSharedLibrary [[absfile|/s/lib/libx.so|], [absfile|/s/lib/libx.so.1.2|], [absfile|/s/lib/libx.a|], [absfile|/s/lib/libso.txt|]]
        `shouldBe` [True, True, False, False]

  describe "elfObjectFrom" $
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
            [ "  INTERP         0x000318 0x0000000000000318 0x0000000000000318 0x00001c 0x00001c R   0x1",
              "      [Requesting program interpreter: /nix/store/h-glibc/lib/ld-linux-x86-64.so.2]"
            ]
        )
        `shouldBe` ElfObject
          { elfObjectNeeded = ["libz.so.1", "libc.so.6"],
            elfObjectRunpath = "/nix/store/h-z/lib:$ORIGIN/../lib",
            elfObjectRpath = "/old",
            elfObjectSoname = Just "libapp.so.1",
            elfObjectInterpreter = Just "/nix/store/h-glibc/lib/ld-linux-x86-64.so.2"
          }

  describe "filesOfStorePath" $
    tempDirSpec "licensure-scan" $
      it "follows links within the store, but none out of it" $ \tmp -> do
        let storePath = tmp </> [reldir|store/h-x|]
        ensureDir (storePath </> [reldir|bin|])
        writeFile (fromAbsFile (storePath </> [relfile|bin/x|])) "x"
        let other = tmp </> [reldir|store/h-y|]
        ensureDir other
        writeFile (fromAbsFile (other </> [relfile|y|])) "y"
        let outside = tmp </> [reldir|etc|]
        ensureDir outside
        writeFile (fromAbsFile (outside </> [relfile|z|])) "z"
        createDirLink other (storePath </> [reldir|y|])
        createDirLink outside (storePath </> [reldir|etc|])
        createFileLink (outside </> [relfile|z|]) (storePath </> [relfile|z|])
        files <- filesOfStorePath (StorePath (Text.dropWhileEnd (== '/') (Text.pack (fromAbsDir storePath))))
        map snd files
          `shouldBe` [ storePath </> [relfile|bin/x|],
                       other </> [relfile|y|]
                     ]
