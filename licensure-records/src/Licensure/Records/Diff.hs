{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Unified diffs that licensure-records writes itself, for what diff cannot
-- compare or for what is no longer there to compare.
module Licensure.Records.Diff
  ( DiffLines (..),
    FinalNewline (..),
    diffLines,
    noLines,
    DiffSide (..),
    wholeDiff,
    diffHeader,
  )
where

import qualified Data.ByteString as SB
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TE

-- | What a diff shows of one side of it: its lines, without their newlines.
data DiffLines = DiffLines
  { diffLinesLines :: ![SB.ByteString],
    diffLinesFinalNewline :: !FinalNewline
  }
  deriving (Show, Eq)

-- | Whether the last line ends in a newline, which a unified diff marks where
-- it does not.
data FinalNewline
  = FinalNewlinePresent
  | FinalNewlineMissing
  deriving (Show, Eq)

-- | The lines of the contents of a file.
diffLines :: SB.ByteString -> DiffLines
diffLines contents = case SB.stripSuffix "\n" contents of
  Just body ->
    DiffLines
      { -- SB.split makes no lines of no bytes, where a newline alone is one
        -- empty line.
        diffLinesLines = if SB.null body then [""] else SB.split 10 body,
        diffLinesFinalNewline = FinalNewlinePresent
      }
  Nothing
    | SB.null contents -> noLines
    | otherwise ->
        DiffLines
          { diffLinesLines = SB.split 10 contents,
            diffLinesFinalNewline = FinalNewlineMissing
          }

-- | What a diff shows of an empty file, or of one that is not there.
noLines :: DiffLines
noLines =
  DiffLines
    { diffLinesLines = [],
      diffLinesFinalNewline = FinalNewlinePresent
    }

-- | One side of a diff: how its header names it and what it shows of it.
data DiffSide = DiffSide
  { -- | Such as a/ or b/ and the path, or /dev/null.
    diffSideLabel :: !Text,
    diffSideLines :: !DiffLines
  }

-- | A unified diff as one hunk that takes away every line of one side and
-- adds every line of the other.
wholeDiff :: DiffSide -> DiffSide -> SB.ByteString
wholeDiff before after =
  let range :: [SB.ByteString] -> String
      range = \case
        [] -> "0,0"
        [_] -> "1"
        several -> concat ["1,", show (length several)]
      hunkLines :: SB.ByteString -> DiffLines -> [SB.ByteString]
      hunkLines sign side =
        concat
          [ [SB.concat [sign, line, "\n"] | line <- diffLinesLines side],
            case diffLinesFinalNewline side of
              FinalNewlinePresent -> []
              FinalNewlineMissing -> ["\\ No newline at end of file\n"]
          ]
      beforeLines = diffSideLines before
      afterLines = diffSideLines after
      hunkHeader = TE.encodeUtf8 (Text.pack (concat ["@@ -", range (diffLinesLines beforeLines), " +", range (diffLinesLines afterLines), " @@\n"]))
   in SB.concat
        ( concat
            [ [diffHeader (diffSideLabel before) (diffSideLabel after), hunkHeader],
              hunkLines "-" beforeLines,
              hunkLines "+" afterLines
            ]
        )

-- | The lines that name the two sides of a unified diff.
diffHeader :: Text -> Text -> SB.ByteString
diffHeader from to =
  TE.encodeUtf8 (Text.pack (unlines [unwords ["---", Text.unpack from], unwords ["+++", Text.unpack to]]))
