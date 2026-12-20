{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module Licensure.ChangesSpec (spec) where

import Autodocodec
import Licensure.Changes
import Licensure.Gen ()
import qualified Licensure.Records as Records
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  genValidSpec @ChangesRecord
  genValidSpec @ChangedFile
  genValidSpec @ContentsChange

  describe "ChangesRecord" $ do
    it "reads back any value it writes" $
      forAllValid $ \record ->
        eitherDecodeJSONViaCodec (encodeJSONViaCodec record) `shouldBe` Right (record :: ChangesRecord)

    -- [check:ref ChangesRecordFormat]
    it "reads a record as licensure-records writes it, of every way a file can change" $
      eitherDecodeJSONViaCodec
        ( encodeJSONViaCodec
            Records.Record
              { Records.recordPatches = Just ["fix.patch"],
                Records.recordFiles =
                  [ Records.ChangedFile
                      { Records.changedFilePath = "src/a.c",
                        Records.changedFileContents = Records.ContentsChangeDiffed,
                        Records.changedFileMode = Records.ModeChangeNone
                      },
                    Records.ChangedFile
                      { Records.changedFilePath = "src/b.c",
                        Records.changedFileContents = Records.ContentsChangeNone,
                        Records.changedFileMode = Records.ModeChangeSwitched Records.ExecutableForbidden Records.ExecutableAllowed
                      },
                    Records.ChangedFile
                      { Records.changedFilePath = "src/c.bin",
                        Records.changedFileContents = Records.ContentsChangeIncomparable,
                        Records.changedFileMode = Records.ModeChangeCreated Records.ExecutableAllowed
                      },
                    Records.ChangedFile
                      { Records.changedFilePath = "src/d.c",
                        Records.changedFileContents = Records.ContentsChangeDiffed,
                        Records.changedFileMode = Records.ModeChangeRemoved Records.ExecutableForbidden
                      }
                  ],
                Records.recordEditedFiles = Just ["src/b.c"],
                Records.recordSourceSubdir = Just "sub"
              }
        )
        `shouldBe` Right
          ChangesRecord
            { changesRecordPatches = Just ["fix.patch"],
              changesRecordFiles =
                [ ChangedFile
                    { changedFilePath = "src/a.c",
                      changedFileContents = ContentsChangeDiffed
                    },
                  ChangedFile
                    { changedFilePath = "src/b.c",
                      changedFileContents = ContentsChangeNone
                    },
                  ChangedFile
                    { changedFilePath = "src/c.bin",
                      changedFileContents = ContentsChangeIncomparable
                    },
                  ChangedFile
                    { changedFilePath = "src/d.c",
                      changedFileContents = ContentsChangeDiffed
                    }
                ],
              changesRecordEditedFiles = Just ["src/b.c"],
              changesRecordSourceSubdir = Just "sub"
            }

  describe "ChangedFile" $
    it "reads back any value it writes" $
      forAllValid $ \file ->
        eitherDecodeJSONViaCodec (encodeJSONViaCodec file) `shouldBe` Right (file :: ChangedFile)

  describe "ContentsChange" $
    it "reads back any value it writes" $
      forAllValid $ \change ->
        eitherDecodeJSONViaCodec (encodeJSONViaCodec change) `shouldBe` Right (change :: ContentsChange)
