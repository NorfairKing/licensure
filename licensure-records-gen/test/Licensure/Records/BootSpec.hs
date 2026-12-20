{-# LANGUAGE OverloadedStrings #-}

module Licensure.Records.BootSpec (spec) where

import Licensure.Records
import Licensure.Records.Boot
import Test.Syd

spec :: Spec
spec = do
  describe "fromCabalTemplate" $ do
    it "fills in the versions, the name suffix and the source root that GHC's build leaves to itself" $
      fromCabalTemplate "name: ghc-boot@Suffix@\nversion: @ProjectVersionMunged@\nbuild-depends: base == @ProjectVersionForLib@\nhs-source-dirs: @SourceRoot@\nmail: me@ProjectVersion.org\n"
        `shouldBe` "name: ghc-boot\nversion: 0\nbuild-depends: base == 0\nhs-source-dirs: .\nmail: me@ProjectVersion.org\n"

    it "fills in a version after something that only starts like one" $
      fromCabalTemplate "mail: me@ProjectVersion.org\nversion: @ProjectVersionMunged@\n"
        `shouldBe` "mail: me@ProjectVersion.org\nversion: 0\n"

  describe "confUnitName" $ do
    it "takes the name of a unit from its name field" $
      confUnitName "id: base-4.21\nname: base\nversion: 4.21\n"
        `shouldBe` Just "base"

    it "takes no name from a file without a name field, or with an empty one" $
      map confUnitName ["id: base-4.21\nversion: 4.21\n", "name:  \nid: x\n"]
        `shouldBe` [Nothing, Nothing]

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
