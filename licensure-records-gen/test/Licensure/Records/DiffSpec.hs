{-# LANGUAGE OverloadedStrings #-}

module Licensure.Records.DiffSpec (spec) where

import Licensure.Records.Diff
import Test.Syd

spec :: Spec
spec = do
  describe "diffLines" $
    it "tells no lines from one empty line, and a final newline from none" $
      map diffLines ["", "\n", "\n\n", "a", "a\n", "a\nb", "a\nb\n"]
        `shouldBe` [ DiffLines
                       { diffLinesLines = [],
                         diffLinesFinalNewline = FinalNewline
                       },
                     DiffLines
                       { diffLinesLines = [""],
                         diffLinesFinalNewline = FinalNewline
                       },
                     DiffLines
                       { diffLinesLines = ["", ""],
                         diffLinesFinalNewline = FinalNewline
                       },
                     DiffLines
                       { diffLinesLines = ["a"],
                         diffLinesFinalNewline = NoFinalNewline
                       },
                     DiffLines
                       { diffLinesLines = ["a"],
                         diffLinesFinalNewline = FinalNewline
                       },
                     DiffLines
                       { diffLinesLines = ["a", "b"],
                         diffLinesFinalNewline = NoFinalNewline
                       },
                     DiffLines
                       { diffLinesLines = ["a", "b"],
                         diffLinesFinalNewline = FinalNewline
                       }
                   ]

  describe "wholeDiff" $
    it "takes away every line of one side and adds every line of the other, marking a missing final newline on either" $
      wholeDiff
        DiffSide
          { diffSideLabel = "a/f",
            diffSideLines =
              DiffLines
                { diffLinesLines = ["old"],
                  diffLinesFinalNewline = NoFinalNewline
                }
          }
        DiffSide
          { diffSideLabel = "b/f",
            diffSideLines =
              DiffLines
                { diffLinesLines = ["new", "more"],
                  diffLinesFinalNewline = NoFinalNewline
                }
          }
        `shouldBe` "--- a/f\n+++ b/f\n@@ -1 +1,2 @@\n-old\n\\ No newline at end of file\n+new\n+more\n\\ No newline at end of file\n"
