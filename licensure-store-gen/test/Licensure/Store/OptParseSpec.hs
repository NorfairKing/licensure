{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TypeApplications #-}

module Licensure.Store.OptParseSpec (spec) where

import Licensure.Store.OptParse
import Licensure.Store.SourcePath (SourcePath (..))
import Licensure.Store.StorePath (StorePath (..))
import Licensure.Store.Unpack (Extent (..))
import OptEnvConf.Test
import Path
import Test.Syd

spec :: Spec
spec = do
  describe "unpack" $ do
    it "unpacks the files at the top of a source alone by default" $
      parserArgsTest
        (settingsParser @Instructions)
        ["unpack", "--src", "/nix/store/h-a-1.tar.gz", "--out-dir", "/build/out"]
        ( InstructionsUnpack
            UnpackSettings
              { unpackSettingsSource = StorePath "/nix/store/h-a-1.tar.gz",
                unpackSettingsExtent = ExtentTop,
                unpackSettingsOutDir = [absdir|/build/out|]
              }
        )

    it "unpacks all of a source when asked to" $
      parserArgsTest
        (settingsParser @Instructions)
        ["unpack", "--src", "/nix/store/h-a-1.tar.gz", "--whole", "--out-dir", "/build/out"]
        ( InstructionsUnpack
            UnpackSettings
              { unpackSettingsSource = StorePath "/nix/store/h-a-1.tar.gz",
                unpackSettingsExtent = ExtentWhole,
                unpackSettingsOutDir = [absdir|/build/out|]
              }
        )

  describe "extract" $ do
    it "extracts no files, and links nothing beside them, by default" $
      parserArgsTest
        (settingsParser @Instructions)
        ["extract", "--src", "/nix/store/h-a-1.tar.gz", "--out-dir", "/build/out"]
        ( InstructionsExtract
            ExtractSettings
              { extractSettingsSource = StorePath "/nix/store/h-a-1.tar.gz",
                extractSettingsFiles = [],
                extractSettingsUnpackedDir = Nothing,
                extractSettingsOutDir = [absdir|/build/out|]
              }
        )

    it "extracts every file named, beside links to what was unpacked" $
      parserArgsTest
        (settingsParser @Instructions)
        ["extract", "--src", "/nix/store/h-a-1.tar.gz", "--file", "LICENSE", "--file", "doc/COPYING", "--unpacked-dir", "/nix/store/h-unpacked", "--out-dir", "/build/out"]
        ( InstructionsExtract
            ExtractSettings
              { extractSettingsSource = StorePath "/nix/store/h-a-1.tar.gz",
                extractSettingsFiles = [SourcePath "LICENSE", SourcePath "doc/COPYING"],
                extractSettingsUnpackedDir = Just [absdir|/nix/store/h-unpacked|],
                extractSettingsOutDir = [absdir|/build/out|]
              }
        )

  settingsLintSpec @Instructions
  -- [check:tag GoldenStoreDocumentation]
  -- Mutation is off for the code that refers to this, because this
  -- documents every option it parses.
  -- Keep it covering every case when that code changes, or turn mutation
  -- back on there.
  goldenSettingsReferenceDocumentationSpec @Instructions "test_resources/documentation.txt" "licensure-store"
