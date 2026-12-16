{-# LANGUAGE OverloadedStrings #-}

module Licensure.Records.PatchedSpec (spec) where

import qualified Data.Map.Strict as Map
import Licensure.Records
import Licensure.Records.Patched
import Test.Syd

spec :: Spec
spec =
  describe "patchedRecord" $ do
    it "lists every file that differs but the backup of one patched with fuzz, and cannot tell what hooks edited without the fingerprints around the patches" $
      patchedRecord
        ["fix.patch"]
        Fingerprinted
          { fingerprintedUnpacked = Map.fromList [("a", "1"), ("b", "1"), ("gone", "1")],
            fingerprintedPatched = Map.fromList [("a", "2"), ("b", "1"), ("c", "3"), ("a.orig", "1"), ("b.orig", "9")],
            fingerprintedAroundPatches = Nothing
          }
        `shouldBe` Record
          { recordPatches = Just ["fix.patch"],
            recordFiles = ["a", "b.orig", "c", "gone"],
            recordEditedFiles = Nothing
          }

    it "tells what hooks edited from what the patches changed, and the backup of one patched with fuzz by when it appeared" $
      patchedRecord
        ["fix.patch"]
        Fingerprinted
          { fingerprintedUnpacked = Map.fromList [("a", "1"), ("b", "1"), ("d", "1")],
            fingerprintedPatched = Map.fromList [("a", "2"), ("b", "5"), ("d", "7"), ("a.orig", "1"), ("d.orig", "1")],
            fingerprintedAroundPatches =
              Just
                ( Map.fromList [("a", "1"), ("b", "1"), ("d", "7"), ("d.orig", "1")],
                  Map.fromList [("a", "2"), ("b", "1"), ("d", "7"), ("a.orig", "1"), ("d.orig", "1")]
                )
          }
        `shouldBe` Record
          { recordPatches = Just ["fix.patch"],
            recordFiles = ["a", "b", "d", "d.orig"],
            recordEditedFiles = Just ["b", "d", "d.orig"]
          }
