{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TypeApplications #-}

module Licensure.RecordsSpec (spec) where

import Autodocodec (eitherDecodeJSONViaCodec, encodeJSONViaCodec)
import qualified Data.ByteString as SB
import Licensure.Records
import Licensure.Records.Gen ()
import Path
import Path.IO (withSystemTempDir)
import Test.Syd
import Test.Syd.Validity (forAllValid, genValidSpec, isValid)

spec :: Spec
spec = do
  genValidSpec @Record
  genValidSpec @ChangedFile
  genValidSpec @ContentsChange
  genValidSpec @ModeChange
  genValidSpec @Executable

  describe "Record" $ do
    it "decodes what it encodes to" $
      forAllValid $ \record ->
        eitherDecodeJSONViaCodec (encodeJSONViaCodec record)
          `shouldBe` Right (record :: Record)

    -- [check:ref ChangesRecordFormat]
    it "writes every field of a record, and every kind of change of a file" $
      pureGoldenLazyByteStringFile "test_resources/record.json" $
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

  describe "ChangedFile" $ do
    it "is valid where its contents changed, or where only its mode switched" $
      map
        isValid
        [ ChangedFile
            { changedFilePath = "a",
              changedFileContents = ContentsChangeNone,
              changedFileMode = ModeChangeSwitched ExecutableForbidden ExecutableAllowed
            },
          ChangedFile
            { changedFilePath = "a",
              changedFileContents = ContentsChangeNone,
              changedFileMode = ModeChangeNone
            },
          ChangedFile
            { changedFilePath = "a",
              changedFileContents = ContentsChangeNone,
              changedFileMode = ModeChangeCreated ExecutableForbidden
            },
          ChangedFile
            { changedFilePath = "a",
              changedFileContents = ContentsChangeDiffed,
              changedFileMode = ModeChangeNone
            },
          ChangedFile
            { changedFilePath = "a",
              changedFileContents = ContentsChangeIncomparable,
              changedFileMode = ModeChangeNone
            },
          ChangedFile
            { changedFilePath = "a",
              changedFileContents = ContentsChangeDiffed,
              changedFileMode = ModeChangeSwitched ExecutableAllowed ExecutableAllowed
            }
        ]
        `shouldBe` [True, False, False, True, True, False]

    it "decodes what it encodes to" $
      forAllValid $ \file ->
        eitherDecodeJSONViaCodec (encodeJSONViaCodec file)
          `shouldBe` Right (file :: ChangedFile)

  describe "ContentsChange" $
    it "decodes what it encodes to" $
      forAllValid $ \change ->
        eitherDecodeJSONViaCodec (encodeJSONViaCodec change)
          `shouldBe` Right (change :: ContentsChange)

  describe "ModeChange" $ do
    it "is valid but for a switch from a mode to the same mode" $
      map
        isValid
        [ ModeChangeNone,
          ModeChangeSwitched ExecutableForbidden ExecutableAllowed,
          ModeChangeSwitched ExecutableAllowed ExecutableForbidden,
          ModeChangeSwitched ExecutableAllowed ExecutableAllowed,
          ModeChangeSwitched ExecutableForbidden ExecutableForbidden,
          ModeChangeCreated ExecutableAllowed,
          ModeChangeRemoved ExecutableAllowed
        ]
        `shouldBe` [True, True, True, False, False, True, True]

    it "decodes what it encodes to" $
      forAllValid $ \change ->
        eitherDecodeJSONViaCodec (encodeJSONViaCodec change)
          `shouldBe` Right (change :: ModeChange)

  describe "Executable" $
    it "decodes what it encodes to" $
      forAllValid $ \executable ->
        eitherDecodeJSONViaCodec (encodeJSONViaCodec executable)
          `shouldBe` Right (executable :: Executable)

  describe "readRecord" $ do
    it "reads back a record as writeRecord writes it" $
      withSystemTempDir "record" $ \dir -> do
        let record =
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
                        }
                    ],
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

    it "fails on a record it cannot read, naming where it is" $
      withSystemTempDir "record" $ \dir -> do
        SB.writeFile (fromAbsFile (dir </> [relfile|changes.json|])) "{}"
        readRecord dir
          `shouldThrow` (== userError (unwords ["Could not read the record of changes in", fromAbsDir dir, "Error in $: key \"files\" not found"]))
