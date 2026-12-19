{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module Licensure.RecordsSpec (spec) where

import Autodocodec (eitherDecodeJSONViaCodec, encodeJSONViaCodec)
import Licensure.Records
import Licensure.Records.Gen ()
import Path.IO (withSystemTempDir)
import Test.Syd
import Test.Syd.Validity (forAllValid, genValidSpec)

spec :: Spec
spec = do
  genValidSpec @Record

  describe "Record" $
    it "decodes what it encodes to" $
      forAllValid $ \record ->
        eitherDecodeJSONViaCodec (encodeJSONViaCodec record)
          `shouldBe` Right (record :: Record)

  describe "readRecord" $ do
    it "reads back a record as writeRecord writes it" $
      withSystemTempDir "record" $ \dir -> do
        let record =
              Record
                { recordPatches = Just ["fix.patch"],
                  recordFiles = ["src/a.c", "src/b.c"],
                  recordEditedFiles = Just ["src/b.c"],
                  recordSourceSubdir = Just "sub"
                }
        writeRecord dir record ["a diff", ""]
        readRecord dir `shouldReturn` (record, ["a diff", ""])

    it "reads back any record as writeRecord writes it" $
      forAllValid $ \record ->
        withSystemTempDir "record" $ \dir -> do
          let diffs = map (const "a diff") (recordFiles record)
          writeRecord dir record diffs
          readRecord dir `shouldReturn` (record, diffs)
