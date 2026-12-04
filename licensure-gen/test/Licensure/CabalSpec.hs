{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Licensure.CabalSpec (spec) where

import qualified Data.ByteString as SB
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TE
import Licensure.Cabal
import Path (reldir, relfile)
import Test.Syd

spec :: Spec
spec =
  describe "cabalForeign" $ do
    it "finds nothing in a library without foreign code" $
      cabalForeign
        ( TE.encodeUtf8 . Text.unlines $
            [ "cabal-version: 2.4",
              "name: a",
              "version: 1",
              "library",
              "  exposed-modules: A",
              "  build-depends: base"
            ]
        )
        `shouldBe` Just (CabalForeign [] [] [])

    it "finds the C, C++, assembly and Cmm sources, include directories and headers of its libraries, under every flag" $
      cabalForeign
        ( TE.encodeUtf8 . Text.unlines $
            [ "cabal-version: 3.0",
              "name: a",
              "version: 1",
              "flag fast",
              "  default: False",
              "library",
              "  exposed-modules: A",
              "  c-sources: cbits/a.c",
              "  cxx-sources: cbits/b.cc",
              "  asm-sources: cbits/c.S",
              "  cmm-sources: cbits/d.cmm",
              "  include-dirs: include",
              "  includes: a.h",
              "  install-includes: b.h",
              "  if flag(fast)",
              "    c-sources: cbits/fast.c",
              "library internal",
              "  c-sources: cbits/internal.c",
              "  include-dirs: internal"
            ]
        )
        `shouldBe` Just
          CabalForeign
            { cabalForeignSources = [[relfile|cbits/a.c|], [relfile|cbits/fast.c|], [relfile|cbits/b.cc|], [relfile|cbits/c.S|], [relfile|cbits/d.cmm|], [relfile|cbits/internal.c|]],
              cabalForeignIncludeDirs = [[reldir|include|], [reldir|internal|]],
              cabalForeignHeaders = [[relfile|a.h|], [relfile|b.h|]]
            }

    it "leaves out what only its executables, tests and benchmarks compile" $
      cabalForeign
        ( TE.encodeUtf8 . Text.unlines $
            [ "cabal-version: 2.4",
              "name: a",
              "version: 1",
              "library",
              "  exposed-modules: A",
              "executable a",
              "  main-is: Main.hs",
              "  c-sources: exe.c",
              "  include-dirs: exe",
              "test-suite t",
              "  type: exitcode-stdio-1.0",
              "  main-is: Spec.hs",
              "  c-sources: test.c",
              "benchmark b",
              "  type: exitcode-stdio-1.0",
              "  main-is: Bench.hs",
              "  c-sources: bench.c"
            ]
        )
        `shouldBe` Just (CabalForeign [] [] [])

    it "lists what more than one library compiles once" $
      cabalForeign
        ( TE.encodeUtf8 . Text.unlines $
            [ "cabal-version: 3.0",
              "name: a",
              "version: 1",
              "library",
              "  c-sources: cbits/shared.c",
              "  include-dirs: include",
              "  includes: a.h",
              "library internal",
              "  c-sources: cbits/shared.c",
              "  include-dirs: include",
              "  includes: a.h"
            ]
        )
        `shouldBe` Just (CabalForeign [[relfile|cbits/shared.c|]] [[reldir|include|]] [[relfile|a.h|]])

    it "cannot read what is not a cabal file" $
      cabalForeign (SB.pack [0xff, 0xfe]) `shouldBe` Nothing

    it "cannot tell what a library compiles that names a path outside its source" $
      cabalForeign
        ( TE.encodeUtf8 . Text.unlines $
            [ "cabal-version: 2.4",
              "name: a",
              "version: 1",
              "library",
              "  c-sources: ../elsewhere.c"
            ]
        )
        `shouldBe` Nothing
