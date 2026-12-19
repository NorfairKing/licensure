{-# LANGUAGE OverloadedStrings #-}

module Licensure.DerivationSpec (spec) where

import Control.Monad ((>=>))
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import Licensure.Derivation
import Licensure.Manifest (StorePath (..))
import Test.Syd

spec :: Spec
spec = do
  describe "parseTerm" $ do
    it "reads strings, with their escapes undone, lists, tuples and applications" $
      parseTerm "Derive([(\"a\\\"b\\\\c\\nd\\te\\rf\",[])],[],())"
        `shouldBe` Just (TermApplication "Derive" [TermList [TermTuple [TermString "a\"b\\c\nd\te\rf", TermList []]], TermList [], TermTuple []])

    it "reads nothing of what is not one whole term" $
      map parseTerm ["", "\"open", "[\"a\" \"b\"]", "(\"a\"", "Derive", "\"a\" \"b\"", "?", "1()", "[\"a\")"]
        `shouldBe` [Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, Nothing]

    it "reads a term with space after it" $
      parseTerm "[]\n" `shouldBe` Just (TermList [])

  describe "derivationFrom" $ do
    it "reads the outputs, whether it is fixed-output, the inputs and the files of a derivation" $
      (parseTerm "Derive([(\"out\",\"/nix/store/h-greeting\",\"\",\"\")],[(\"/nix/store/h-bash.drv\",[\"out\"])],[\"/nix/store/h-builder.sh\"],\"x86_64-linux\",\"/bin/sh\",[\"-e\"],[(\"name\",\"greeting\")])" >>= derivationFrom)
        `shouldBe` Just
          Derivation
            { derivationOutputs = [StorePath "/nix/store/h-greeting"],
              derivationFixedness = FixednessFloating,
              derivationInputs = [StorePath "/nix/store/h-bash.drv"],
              derivationSources = [StorePath "/nix/store/h-builder.sh"],
              derivationUnpacking = UnpackingNone
            }

    it "takes one with a hash of its output for fixed-output" $
      (parseTerm "Derive([(\"out\",\"/nix/store/h-src.tar.gz\",\"sha256\",\"abc\")],[],[],\"builtin\",\"builtin:fetchurl\",[],[])" >>= derivationFrom)
        `shouldBe` Just
          Derivation
            { derivationOutputs = [StorePath "/nix/store/h-src.tar.gz"],
              derivationFixedness = FixednessFixed,
              derivationInputs = [],
              derivationSources = [],
              derivationUnpacking = UnpackingNone
            }

    it "reads no derivation of another term, nor of one with outputs, inputs, files, arguments or variables it does not know" $
      map
        (parseTerm >=> derivationFrom)
        [ "Other([],[],[],\"\",\"\",[],[])",
          "Derive([\"out\"],[],[],\"\",\"\",[],[])",
          "Derive([],[\"/nix/store/h.drv\"],[],\"\",\"\",[],[])",
          "Derive([],[],[(\"name\")],\"\",\"\",[],[])",
          "Derive([],[],[],\"\",\"\",[(\"-e\")],[])",
          "Derive([],[],[],\"\",\"\",[],[(\"name\")])"
        ]
        `shouldBe` [Nothing, Nothing, Nothing, Nothing, Nothing, Nothing]

    it "takes a derivation that a builder of its own builds, rather than stdenv's generic builder, to unpack no source of its own, though it has a src" $
      map
        (\arguments -> derivationUnpacking <$> (parseTerm (mconcat ["Derive([],[],[],\"\",\"\",[", arguments, "],[(\"src\",\"/nix/store/h-src\")])"]) >>= derivationFrom))
        [ "\"-e\",\"/nix/store/h-source-stdenv.sh\",\"/nix/store/h-default-builder.sh\"",
          "\"-e\",\"/nix/store/h-source-stdenv.sh\",\"/nix/store/h-substitute.sh\"",
          "\"-e\",\"/nix/store/h-default-builder.sh\",\"/nix/store/h-other.sh\"",
          ""
        ]
        `shouldBe` map Just [UnpackingSource, UnpackingNone, UnpackingNone, UnpackingNone]

    it "reads whether a derivation that stdenv's generic builder builds unpacks a source of its own from its variables, or from its structured attributes" $
      map
        (\variables -> derivationUnpacking <$> (parseTerm (mconcat ["Derive([],[],[],\"\",\"\",[\"-e\",\"/nix/store/h-default-builder.sh\"],[", variables, "])"]) >>= derivationFrom))
        [ "(\"src\",\"/nix/store/h-src\")",
          "(\"srcs\",\"/nix/store/h-a /nix/store/h-b\")",
          "(\"src\",\"/nix/store/h-src\"),(\"dontUnpack\",\"1\")",
          "(\"src\",\"/nix/store/h-src\"),(\"buildCommand\",\"cp $src $out\")",
          "(\"src\",\"\"),(\"srcs\",\"\")",
          "(\"name\",\"unit\")",
          "(\"__json\",\"{\\\"src\\\":\\\"/nix/store/h-src\\\",\\\"dontUnpack\\\":false,\\\"buildCommand\\\":null}\")",
          "(\"__json\",\"{\\\"srcs\\\":[\\\"/nix/store/h-src\\\"],\\\"dontUnpack\\\":true}\")",
          "(\"__json\",\"{\\\"srcs\\\":[\\\"/nix/store/h-src\\\"]}\")",
          "(\"__json\",\"{\\\"src\\\":\\\"\\\",\\\"srcs\\\":[]}\")",
          "(\"__json\",\"{\\\"src\\\":{\\\"outPath\\\":\\\"/nix/store/h-src\\\"}}\")",
          "(\"__json\",\"{\\\"src\\\":\\\"/nix/store/h-src\\\",\\\"dontUnpack\\\":1}\")",
          "(\"__json\",\"not json\"),(\"src\",\"/nix/store/h-src\")"
        ]
        `shouldBe` map
          Just
          [ UnpackingSource,
            UnpackingSource,
            UnpackingNone,
            UnpackingNone,
            UnpackingNone,
            UnpackingNone,
            UnpackingSource,
            UnpackingNone,
            UnpackingSource,
            UnpackingNone,
            UnpackingSource,
            UnpackingNone,
            UnpackingSource
          ]

  describe "generatedOutputs" $ do
    let derivation :: [Text] -> [Text] -> Derivation
        derivation outputs inputs =
          Derivation
            { derivationOutputs = map StorePath outputs,
              derivationFixedness = FixednessFloating,
              derivationInputs = map StorePath inputs,
              derivationSources = [],
              derivationUnpacking = UnpackingNone
            }
    let fetch = (derivation ["/nix/store/h-fetched"] []) {derivationFixedness = FixednessFixed}
    it "takes the system, and what it is made of that fetches nothing, through any number of those, with the files of its own each is made of, to be made of modules, but nothing through a package" $
      generatedOutputs
        ( Map.fromList
            [ (StorePath "system.drv", derivation ["/nix/store/h-system"] ["units.drv", "package.drv", "unread-input.drv"]),
              (StorePath "units.drv", (derivation ["/nix/store/h-units"] ["unit.drv", "system.drv"]) {derivationSources = [StorePath "/nix/store/h-units.sh"]}),
              (StorePath "unit.drv", derivation ["/nix/store/h-unit", "/nix/store/h-unit-doc"] []),
              (StorePath "package.drv", derivation ["/nix/store/h-package"] ["fetch.drv", "package-unit.drv"]),
              (StorePath "package-unit.drv", derivation ["/nix/store/h-package-unit"] []),
              (StorePath "unread-input.drv", derivation ["/nix/store/h-unread-input"] ["unread.drv"]),
              (StorePath "fetch.drv", fetch)
            ]
        )
        [StorePath "system.drv"]
        `shouldBe` map StorePath ["/nix/store/h-system", "/nix/store/h-units", "/nix/store/h-units.sh", "/nix/store/h-unit", "/nix/store/h-unit-doc"]

    it "takes what fetches something, itself, as what it is built with, or as what licensure cannot read, or unpacks a source of its own, to be made of nothing of modules" $
      map
        (\derivations -> generatedOutputs derivations [StorePath "system.drv"])
        [ Map.singleton (StorePath "system.drv") fetch,
          Map.fromList [(StorePath "system.drv", derivation ["/nix/store/h-system"] ["fetch.drv"]), (StorePath "fetch.drv", fetch)],
          Map.singleton (StorePath "system.drv") (derivation ["/nix/store/h-system"] ["unread.drv"]),
          Map.singleton (StorePath "system.drv") ((derivation ["/nix/store/h-system"] []) {derivationUnpacking = UnpackingSource})
        ]
        `shouldBe` [[], [], [], []]

    it "takes each derivation once, whichever roots name it, and every root after it" $
      generatedOutputs
        ( Map.fromList
            [ (StorePath "a.drv", derivation ["/nix/store/h-a"] []),
              (StorePath "b.drv", derivation ["/nix/store/h-b"] []),
              (StorePath "package.drv", derivation ["/nix/store/h-package"] ["fetch.drv"]),
              (StorePath "fetch.drv", fetch)
            ]
        )
        (map StorePath ["package.drv", "a.drv", "a.drv", "package.drv", "a.drv", "b.drv"])
        `shouldBe` map StorePath ["/nix/store/h-a", "/nix/store/h-b"]
