{-# LANGUAGE OverloadedStrings #-}

module Licensure.CabalSpec (spec) where

import qualified Data.ByteString as SB
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TE
import Licensure.Cabal
import Test.Syd

spec :: Spec
spec =
  describe "compiledForeignSources" $ do
    it "finds nothing in a library without foreign sources" $
      compiledForeignSources
        ( TE.encodeUtf8 . Text.unlines $
            [ "cabal-version: 2.4",
              "name: a",
              "version: 1",
              "library",
              "  exposed-modules: A",
              "  build-depends: base"
            ]
        )
        `shouldBe` Just []

    it "finds the C, C++, assembly and Cmm sources of its libraries, under every flag" $
      compiledForeignSources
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
              "  if flag(fast)",
              "    c-sources: cbits/fast.c",
              "library internal",
              "  c-sources: cbits/internal.c"
            ]
        )
        `shouldBe` Just ["cbits/a.c", "cbits/fast.c", "cbits/b.cc", "cbits/c.S", "cbits/d.cmm", "cbits/internal.c"]

    it "leaves out what only its executables, tests and benchmarks compile" $
      compiledForeignSources
        ( TE.encodeUtf8 . Text.unlines $
            [ "cabal-version: 2.4",
              "name: a",
              "version: 1",
              "library",
              "  exposed-modules: A",
              "executable a",
              "  main-is: Main.hs",
              "  c-sources: exe.c",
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
        `shouldBe` Just []

    it "lists a source that more than one library compiles once" $
      compiledForeignSources
        ( TE.encodeUtf8 . Text.unlines $
            [ "cabal-version: 3.0",
              "name: a",
              "version: 1",
              "library",
              "  c-sources: cbits/shared.c",
              "library internal",
              "  c-sources: cbits/shared.c"
            ]
        )
        `shouldBe` Just ["cbits/shared.c"]

    it "cannot read what is not a cabal file" $
      compiledForeignSources (SB.pack [0xff, 0xfe]) `shouldBe` Nothing
