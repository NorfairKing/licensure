{-# LANGUAGE OverloadedStrings #-}

module Licensure.Records.BootSpec (spec) where

import Licensure.Records
import Licensure.Records.Boot
import Test.Syd

spec :: Spec
spec =
  describe "bootRecord" $ do
    it "keeps of GHC's records the files under a boot library's directory, by their paths inside it, as cSources names them" $
      bootRecord
        "libraries/text"
        [ ( Record
              { recordPatches = Just ["ghc.patch"],
                recordFiles = ["libraries/text/simdutf/simdutf.cpp", "libraries/textual/a.c", "rts/x.c"],
                recordEditedFiles = Nothing
              },
            ["text diff", "textual diff", "rts diff"]
          )
        ]
        `shouldBe` ( Record
                       { recordPatches = Nothing,
                         recordFiles = ["simdutf/simdutf.cpp"],
                         recordEditedFiles = Nothing
                       },
                     ["text diff"]
                   )

    it "keeps every file of GHC's records for a library at the top of GHC's source" $
      bootRecord
        "."
        [ ( Record
              { recordPatches = Nothing,
                recordFiles = ["compiler/a.hs"],
                recordEditedFiles = Nothing
              },
            ["diff"]
          )
        ]
        `shouldBe` ( Record
                       { recordPatches = Nothing,
                         recordFiles = ["compiler/a.hs"],
                         recordEditedFiles = Nothing
                       },
                     ["diff"]
                   )
