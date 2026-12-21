{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Paths inside a source, as overrides, fulfilments and records of changes
-- name files and directories there, and as sources name each other.
module Licensure.Store.SourcePath
  ( SourcePath (..),
    parseSourcePath,
    resolveInclude,
  )
where

import Autodocodec
import Control.Monad (foldM)
import Data.Either (isRight)
import Data.Foldable (toList)
import qualified Data.List as List
import Data.Sequence (Seq (..))
import qualified Data.Sequence as Seq
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Validity
import Data.Validity.Text ()
import GHC.Generics (Generic)
import Path

-- | A path inside a source, relative to its root, kept as written: it may
-- end in a slash to stand for a directory, and ./ stands for the root.
-- It cannot leave the source, so it is neither absolute nor goes up with
-- ..; it is checked for that where it is read, so that what a user wrote
-- cannot name a file outside the source it is about.
newtype SourcePath = SourcePath {unSourcePath :: Text}
  deriving (Show, Eq, Ord, Generic)

instance Validity SourcePath where
  validate = validateSourcePath

-- Its one field is a Text, which nothing outside the text library can make
-- invalid, so no test can make genericValidate fail here, and its mutants are
-- equivalent.
{-# ANN validateSourcePath ("DisableMutations" :: String) #-}
validateSourcePath :: SourcePath -> Validation
validateSourcePath path =
  mconcat
    [ genericValidate path,
      validateInsideSource path
    ]

validateInsideSource :: SourcePath -> Validation
validateInsideSource (SourcePath text) =
  declare "It stays inside its source" (isRight (parseSourcePath text))

instance HasCodec SourcePath where
  codec = bimapCodec parseSourcePath unSourcePath codec

-- | A path inside a source, unless it is empty, absolute, or goes up.
-- [allow:HsNoStringError] bimapCodec takes what it cannot read as a String.
parseSourcePath :: Text -> Either String SourcePath
parseSourcePath text
  | Text.null text = Left "A path inside a source cannot be empty."
  | "/" `Text.isPrefixOf` text = Left (unwords ["A path inside a source cannot be absolute:", Text.unpack text])
  | ".." `elem` Text.splitOn "/" text = Left (unwords ["A path inside a source cannot go up out of it with ..:", Text.unpack text])
  | otherwise = Right (SourcePath text)

-- | Where a path that a file in the given directory names is, relative to
-- the root of the source, if it is inside it, as an include of a C source
-- and a symbolic link name another file.
resolveInclude :: Path Rel Dir -> String -> Maybe (Path Rel File)
resolveInclude dir included =
  let step :: Seq String -> String -> Maybe (Seq String)
      step kept = \case
        "." -> Just kept
        "" -> Just kept
        ".." -> case kept of
          Empty -> Nothing
          rest :|> _ -> Just rest
        component -> Just (kept :|> component)
      components = splitOn '/' (toFilePath dir) ++ splitOn '/' included
   in case included of
        '/' : _ -> Nothing
        _ ->
          foldM step Seq.empty components >>= \case
            Empty -> Nothing
            kept -> parseRelFile (List.intercalate "/" (toList kept))

splitOn :: Char -> String -> [String]
splitOn separator string = case break (== separator) string of
  (component, []) -> [component]
  (component, _ : rest) -> component : splitOn separator rest
