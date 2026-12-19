{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module Licensure.ChangesSpec (spec) where

import Autodocodec
import qualified Data.ByteString.Lazy as LB
import Licensure.Changes
import Licensure.Gen ()
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  genValidSpec @ChangesRecord

  describe "ChangesRecord" $ do
    it "reads back any value it writes" $
      forAllValid $ \record ->
        eitherDecodeJSONViaCodec (encodeJSONViaCodec record) `shouldBe` Right (record :: ChangesRecord)

    -- [check:ref ChangesRecordFormat] licensure-records' golden test writes
    -- this file.
    it "reads a record as licensure-records writes it" $ do
      contents <- LB.readFile "test_resources/changes/record.json"
      eitherDecodeJSONViaCodec contents
        `shouldBe` Right
          ChangesRecord
            { changesRecordPatches = Just ["fix.patch"],
              changesRecordFiles = ["src/a.c", "src/b.c"],
              changesRecordEditedFiles = Just ["src/b.c"],
              changesRecordSourceSubdir = Just "sub"
            }
