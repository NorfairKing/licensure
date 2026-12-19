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
spec = do
  describe "cabalForeign" $ do
    it "finds nothing in a library without foreign code" $
      cabalForeign
        ComponentsLibraries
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
        ComponentsLibraries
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

    it "finds what its executables compile, where its programs are shipped, beside what its libraries do" $
      cabalForeign
        ComponentsLibrariesAndExecutables
        ( TE.encodeUtf8 . Text.unlines $
            [ "cabal-version: 2.4",
              "name: a",
              "version: 1",
              "library",
              "  c-sources: cbits/lib.c",
              "executable a",
              "  main-is: Main.hs",
              "  c-sources: cbits/exe.c",
              "  include-dirs: exe",
              "  includes: exe.h"
            ]
        )
        `shouldBe` Just (CabalForeign [[relfile|cbits/lib.c|], [relfile|cbits/exe.c|]] [[reldir|exe|]] [[relfile|exe.h|]])

    it "finds what its foreign libraries compile, where its programs are shipped, beside what its libraries do" $
      cabalForeign
        ComponentsLibrariesAndExecutables
        ( TE.encodeUtf8 . Text.unlines $
            [ "cabal-version: 2.4",
              "name: a",
              "version: 1",
              "library",
              "  c-sources: cbits/lib.c",
              "foreign-library a",
              "  type: native-shared",
              "  other-modules: A",
              "  c-sources: cbits/vendored.c",
              "  include-dirs: flib",
              "  includes: flib.h"
            ]
        )
        `shouldBe` Just (CabalForeign [[relfile|cbits/lib.c|], [relfile|cbits/vendored.c|]] [[reldir|flib|]] [[relfile|flib.h|]])

    it "leaves out what only its executables and foreign libraries compile where only its libraries are used" $
      cabalForeign
        ComponentsLibraries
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
              "foreign-library f",
              "  type: native-shared",
              "  other-modules: F",
              "  c-sources: flib.c",
              "  include-dirs: flib"
            ]
        )
        `shouldBe` Just (CabalForeign [] [] [])

    it "leaves out what only its tests and benchmarks compile, whichever components are used" $
      cabalForeign
        ComponentsLibrariesAndExecutables
        ( TE.encodeUtf8 . Text.unlines $
            [ "cabal-version: 2.4",
              "name: a",
              "version: 1",
              "library",
              "  exposed-modules: A",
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
        ComponentsLibraries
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
      cabalForeign ComponentsLibraries (SB.pack [0xff, 0xfe]) `shouldBe` Nothing

    it "cannot tell what a library compiles that names a path outside its source" $
      cabalForeign
        ComponentsLibraries
        ( TE.encodeUtf8 . Text.unlines $
            [ "cabal-version: 2.4",
              "name: a",
              "version: 1",
              "library",
              "  c-sources: ../elsewhere.c"
            ]
        )
        `shouldBe` Nothing

  describe "quotedIncludes" $
    it "takes the paths included in quotes, however spaced, but not those in angle brackets, empty or unterminated ones" $
      quotedIncludes
        ( TE.encodeUtf8 . Text.unlines $
            [ "#include \"a.h\"",
              "  #  include   \"sub/b.def\" // why",
              "#include <stdio.h>",
              "#include \"\"",
              "#include \"unterminated.h",
              "#define include \"c.h\"",
              "int x; #include \"d.h\""
            ]
        )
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
