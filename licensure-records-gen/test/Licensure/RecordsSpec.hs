{-# LANGUAGE OverloadedStrings #-}

module Licensure.RecordsSpec (spec) where

import Licensure.Records
import Path.IO (withSystemTempDir)
import Test.Syd

spec :: Spec
spec =
  describe "readRecord" $
    it "reads back a record as writeRecord writes it" $
      withSystemTempDir "record" $ \dir -> do
        let record =
              Record
                { recordPatches = Just ["fix.patch"],
                  recordFiles = ["src/a.c", "src/b.c"],
                  recordEditedFiles = Just ["src/b.c"]
                }
        writeRecord dir record ["a diff", ""]
        readRecord dir `shouldReturn` (record, ["a diff", ""])
