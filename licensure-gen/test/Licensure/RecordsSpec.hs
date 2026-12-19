{-# LANGUAGE OverloadedStrings #-}

module Licensure.RecordsSpec (spec) where

import Autodocodec
import Licensure.Records
import Test.Syd

spec :: Spec
spec =
  describe "Record" $
    -- [check:ref ChangesRecordFormat] licensure's test reads this file back.
    it "writes a record as licensure reads it" $
      pureGoldenLazyByteStringFile "test_resources/changes/record.json" $
        encodeJSONViaCodec
          Record
            { recordPatches = Just ["fix.patch"],
              recordFiles = ["src/a.c", "src/b.c"],
              recordEditedFiles = Just ["src/b.c"],
              recordSourceSubdir = Just "sub"
            }
