{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Licensure.Records.BootSpec (spec) where

import Control.Exception (throwIO)
import qualified Data.ByteString as SB
import qualified Data.Text.Encoding as TE
import Licensure.Records
import Licensure.Records.Boot
import Path
import Test.Syd

spec :: Spec
spec = do
  describe "fromCabalTemplate" $
    scenarioDirOfDirs [reldir|test_resources/boot/cabal-templates|] $ \scenario ->
      it "fills in the versions, the name suffix and the source root that GHC's build leaves to itself, and nothing else" $
        let dir = [reldir|test_resources/boot/cabal-templates|] </> scenario
         in goldenTextFile
              (fromRelFile (dir </> [relfile|filled|]))
              ( do
                  template <- SB.readFile (fromRelFile (dir </> [relfile|template|]))
                  case TE.decodeUtf8' template of
                    Left err -> throwIO err
                    Right text -> pure (fromCabalTemplate text)
              )

  describe "confUnitName" $ do
    it "takes the name of a unit from its name field" $ do
      conf <- SB.readFile "test_resources/boot/conf/named.conf"
      confUnitName <$> TE.decodeUtf8' conf `shouldBe` Right (Just "base")

    it "takes no name from a file without a name field, or with an empty one" $ do
      confs <- mapM SB.readFile ["test_resources/boot/conf/without-name.conf", "test_resources/boot/conf/empty-name.conf"]
      map (fmap confUnitName . TE.decodeUtf8') confs `shouldBe` [Right Nothing, Right Nothing]

  describe "bootRecord" $ do
    it "takes from every record of GHC's the files under the directory of the library, by their paths inside it and as they changed, without the names of the patches" $
      bootRecord
        "libraries/base"
        [ ( Record
              { recordPatches = Just ["fix.patch"],
                recordFiles =
                  [ ChangedFile
                      { changedFilePath = "libraries/base/A.hs",
                        changedFileContents = ContentsChangeDiffed,
                        changedFileMode = ModeChangeNone
                      },
                    ChangedFile
                      { changedFilePath = "libraries/based/B.hs",
                        changedFileContents = ContentsChangeDiffed,
                        changedFileMode = ModeChangeNone
                      },
                    ChangedFile
                      { changedFilePath = "rts/C.c",
                        changedFileContents = ContentsChangeDiffed,
                        changedFileMode = ModeChangeNone
                      }
                  ],
                recordEditedFiles = Just [],
                recordSourceSubdir = Nothing
              },
            ["a", "b", "c"]
          ),
          ( Record
              { recordPatches = Just [],
                recordFiles =
                  [ ChangedFile
                      { changedFilePath = "$out/bin/ghc",
                        changedFileContents = ContentsChangeDiffed,
                        changedFileMode = ModeChangeNone
                      },
                    ChangedFile
                      { changedFilePath = "libraries/base/D.hs",
                        changedFileContents = ContentsChangeIncomparable,
                        changedFileMode = ModeChangeSwitched ExecutableForbidden ExecutableAllowed
                      }
                  ],
                recordEditedFiles = Just ["$out/bin/ghc"],
                recordSourceSubdir = Nothing
              },
            ["out", "d"]
          )
        ]
        `shouldBe` ( Record
                       { recordPatches = Nothing,
                         recordFiles =
                           [ ChangedFile
                               { changedFilePath = "A.hs",
                                 changedFileContents = ContentsChangeDiffed,
                                 changedFileMode = ModeChangeNone
                               },
                             ChangedFile
                               { changedFilePath = "D.hs",
                                 changedFileContents = ContentsChangeIncomparable,
                                 changedFileMode = ModeChangeSwitched ExecutableForbidden ExecutableAllowed
                               }
                           ],
                         recordEditedFiles = Nothing,
                         recordSourceSubdir = Nothing
                       },
                     ["a", "d"]
                   )

    it "takes every file of GHC's source for a library at the top of it, but none of what GHC installs" $
      bootRecord
        "."
        [ ( Record
              { recordPatches = Just [],
                recordFiles =
                  [ ChangedFile
                      { changedFilePath = "rts/C.c",
                        changedFileContents = ContentsChangeDiffed,
                        changedFileMode = ModeChangeNone
                      }
                  ],
                recordEditedFiles = Nothing,
                recordSourceSubdir = Nothing
              },
            ["c"]
          ),
          ( Record
              { recordPatches = Just [],
                recordFiles =
                  [ ChangedFile
                      { changedFilePath = "$out/bin/ghc",
                        changedFileContents = ContentsChangeDiffed,
                        changedFileMode = ModeChangeNone
                      }
                  ],
                recordEditedFiles = Just ["$out/bin/ghc"],
                recordSourceSubdir = Nothing
              },
            ["out"]
          )
        ]
        `shouldBe` ( Record
                       { recordPatches = Nothing,
                         recordFiles =
                           [ ChangedFile
                               { changedFilePath = "rts/C.c",
                                 changedFileContents = ContentsChangeDiffed,
                                 changedFileMode = ModeChangeNone
                               }
                           ],
                         recordEditedFiles = Nothing,
                         recordSourceSubdir = Nothing
                       },
                     ["c"]
                   )

  describe "isLicenseFileName" $
    it "takes licen[cs]e* and copying* in any case for license files" $
      map isLicenseFileName ["LICENSE", "licence.txt", "COPYING.LIB", "Copying", "README", "LICENSES-AND-MORE", "my-license"]
        `shouldBe` [True, True, True, True, False, True, False]
