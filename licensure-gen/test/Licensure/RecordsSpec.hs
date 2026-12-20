{-# LANGUAGE OverloadedStrings #-}

module Licensure.RecordsSpec (spec) where

import Autodocodec
import Licensure.Records
import Test.Syd

spec :: Spec
spec =
  describe "Record" $
    -- [check:ref ChangesRecordFormat]
    it "writes a record as licensure reads it" $
      pureGoldenLazyByteStringFile "test_resources/changes/record.json" $
        encodeJSONViaCodec
          Record
            { recordPatches = Just ["fix.patch"],
              recordFiles =
                [ ChangedFile
                    { changedFilePath = "src/a.c",
                      changedFileContents = ContentsChangeDiffed,
                      changedFileMode = ModeChangeNone
                    },
                  ChangedFile
                    { changedFilePath = "src/b.c",
                      changedFileContents = ContentsChangeNone,
                      changedFileMode = ModeChangeSwitched ExecutableForbidden ExecutableAllowed
                    },
                  ChangedFile
                    { changedFilePath = "src/c.bin",
                      changedFileContents = ContentsChangeIncomparable,
                      changedFileMode = ModeChangeCreated ExecutableAllowed
                    },
                  ChangedFile
                    { changedFilePath = "src/d.c",
                      changedFileContents = ContentsChangeDiffed,
                      changedFileMode = ModeChangeRemoved ExecutableForbidden
                    }
                ],
              recordEditedFiles = Just ["src/b.c"],
              recordSourceSubdir = Just "sub"
            }
