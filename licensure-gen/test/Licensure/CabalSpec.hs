{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Licensure.CabalSpec (spec) where

import qualified Data.ByteString as SB
import Licensure.Cabal
import Path (reldir, relfile)
import Test.Syd

spec :: Spec
spec = do
  describe "cabalForeign" $ do
    it "finds nothing in a library without foreign code" $ do
      contents <- SB.readFile "test_resources/cabal/no-foreign.cabal"
      cabalForeign ComponentsLibraries contents
        `shouldBe` Just (CabalForeign [] [] [])

    it "finds the C, C++, assembly and Cmm sources, include directories and headers of its libraries, under every flag" $ do
      contents <- SB.readFile "test_resources/cabal/every-flag.cabal"
      cabalForeign ComponentsLibraries contents
        `shouldBe` Just
          CabalForeign
            { cabalForeignSources = [[relfile|cbits/a.c|], [relfile|cbits/fast.c|], [relfile|cbits/b.cc|], [relfile|cbits/c.S|], [relfile|cbits/d.cmm|], [relfile|cbits/internal.c|]],
              cabalForeignIncludeDirs = [[reldir|include|], [reldir|internal|]],
              cabalForeignHeaders = [[relfile|a.h|], [relfile|b.h|]]
            }

    it "finds what its executables compile, where its programs are shipped, beside what its libraries do" $ do
      contents <- SB.readFile "test_resources/cabal/executables.cabal"
      cabalForeign ComponentsLibrariesAndExecutables contents
        `shouldBe` Just (CabalForeign [[relfile|cbits/lib.c|], [relfile|cbits/exe.c|]] [[reldir|exe|]] [[relfile|exe.h|]])

    it "finds what its foreign libraries compile, where its programs are shipped, beside what its libraries do" $ do
      contents <- SB.readFile "test_resources/cabal/foreign-libraries.cabal"
      cabalForeign ComponentsLibrariesAndExecutables contents
        `shouldBe` Just (CabalForeign [[relfile|cbits/lib.c|], [relfile|cbits/vendored.c|]] [[reldir|flib|]] [[relfile|flib.h|]])

    it "leaves out what only its executables and foreign libraries compile where only its libraries are used" $ do
      contents <- SB.readFile "test_resources/cabal/programs-only.cabal"
      cabalForeign ComponentsLibraries contents
        `shouldBe` Just (CabalForeign [] [] [])

    it "leaves out what only its tests and benchmarks compile, whichever components are used" $ do
      contents <- SB.readFile "test_resources/cabal/tests-and-benchmarks.cabal"
      cabalForeign ComponentsLibrariesAndExecutables contents
        `shouldBe` Just (CabalForeign [] [] [])

    it "lists what more than one library compiles once" $ do
      contents <- SB.readFile "test_resources/cabal/shared.cabal"
      cabalForeign ComponentsLibraries contents
        `shouldBe` Just (CabalForeign [[relfile|cbits/shared.c|]] [[reldir|include|]] [[relfile|a.h|]])

    it "cannot read what is not a cabal file" $ do
      contents <- SB.readFile "test_resources/cabal/not-utf8.cabal"
      cabalForeign ComponentsLibraries contents `shouldBe` Nothing

    it "cannot tell what a library compiles that names a path outside its source" $ do
      contents <- SB.readFile "test_resources/cabal/outside.cabal"
      cabalForeign ComponentsLibraries contents
        `shouldBe` Nothing

  describe "quotedIncludes" $
    it "takes the paths included in quotes, however spaced, but not those in angle brackets, empty or unterminated ones" $ do
      contents <- SB.readFile "test_resources/cabal/includes.c"
      quotedIncludes contents
        `shouldBe` ["a.h", "sub/b.def"]

  describe "resolveInclude" $ do
    it "resolves a path beside the including source" $
      resolveInclude [reldir|cbits|] "sub/a.def" `shouldBe` Just [relfile|cbits/sub/a.def|]
    it "resolves a path beside a source at the root" $
      resolveInclude [reldir|./|] "a.h" `shouldBe` Just [relfile|a.h|]
    it "resolves . and .. inside the source" $
      resolveInclude [reldir|cbits/sub|] "./../../include/./a.h" `shouldBe` Just [relfile|include/a.h|]
    it "resolves nothing outside the source" $
      resolveInclude [reldir|cbits|] "../../a.h" `shouldBe` Nothing
    it "resolves nothing that is not a file" $
      resolveInclude [reldir|cbits|] ".." `shouldBe` Nothing
    it "resolves nothing at an absolute path" $
      resolveInclude [reldir|cbits|] "/usr/a.h" `shouldBe` Nothing
