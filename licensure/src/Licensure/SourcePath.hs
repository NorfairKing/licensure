{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Paths inside a source, as overrides, fulfilments and records of changes
-- name files and directories there.
module Licensure.SourcePath
  ( SourcePath (..),
    parseSourcePath,
    ChangedFile (..),
    parseChangedFile,
    renderChangedFile,
  )
where

import Autodocodec
import Data.Either (fromRight, isRight)
import Data.String (IsString (..))
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Validity
import Data.Validity.Text ()
import GHC.Generics (Generic)

-- | A path inside a source, relative to its root, kept as written: it may
-- end in a slash to stand for a directory, and ./ stands for the root.
-- It cannot leave the source, so it is neither absolute nor goes up with
-- ..; it is checked for that where it is read, so that what a user wrote
-- cannot name a file outside the source it is about.
newtype SourcePath = SourcePath {unSourcePath :: Text}
  deriving (Show, Eq, Ord, Generic)

instance Validity SourcePath where
  validate path@(SourcePath text) =
    mconcat
      [ genericValidate path,
        declare "It stays inside its source" (isRight (parseSourcePath text))
      ]

instance HasCodec SourcePath where
  codec = bimapCodec parseSourcePath unSourcePath codec

-- | Tests and fixtures name paths by literals, which are not checked.
instance IsString SourcePath where
  fromString = SourcePath . Text.pack

-- | A path inside a source, unless it is empty, absolute, or goes up.
-- [allow:HsNoStringError] bimapCodec takes what it cannot read as a String.
parseSourcePath :: Text -> Either String SourcePath
parseSourcePath text
  | Text.null text = Left "A path inside a source cannot be empty."
  | "/" `Text.isPrefixOf` text = Left (unwords ["A path inside a source cannot be absolute:", Text.unpack text])
  | ".." `elem` Text.splitOn "/" text = Left (unwords ["A path inside a source cannot go up out of it with ..:", Text.unpack text])
  | otherwise = Right (SourcePath text)

-- | A file that a record of changes lists: one of the source, or one a
-- package installs, which is changed after its build.
data ChangedFile
  = ChangedFileInSource !SourcePath
  | -- | The name of the output that holds it, and its path inside that
    -- output, unless the output is the file.
    ChangedFileInstalled !Text !(Maybe SourcePath)
  deriving (Show, Eq, Generic)

-- | The name of an output holds no slash, which would end it.
instance Validity ChangedFile where
  validate file =
    mconcat
      [ genericValidate file,
        declare "The name of the output holds no slash" $ case file of
          ChangedFileInSource _ -> True
          ChangedFileInstalled output _ -> not (Text.isInfixOf "/" output)
      ]

-- [check:ref ChangesRecordFormat]
instance HasCodec ChangedFile where
  codec = bimapCodec parseChangedFile renderChangedFile codec

-- | Tests and fixtures name files by literals, which are not checked: one
-- that does not parse is taken to be a file of the source.
instance IsString ChangedFile where
  fromString string =
    let text = Text.pack string
     in fromRight (ChangedFileInSource (SourcePath text)) (parseChangedFile text)

-- | A file a record lists, as the record writes it: a file a package
-- installs as $ and the name of its output, followed by its path inside
-- that, and a file of the source by its path inside it.
-- [allow:HsNoStringError] bimapCodec takes what it cannot read as a String.
parseChangedFile :: Text -> Either String ChangedFile
parseChangedFile text = case Text.stripPrefix "$" text of
  Nothing -> ChangedFileInSource <$> parseSourcePath text
  Just installed -> case Text.breakOn "/" installed of
    (output, "") -> Right (ChangedFileInstalled output Nothing)
    (output, rest) -> ChangedFileInstalled output . Just <$> parseSourcePath (Text.drop 1 rest)

renderChangedFile :: ChangedFile -> Text
renderChangedFile = \case
  ChangedFileInSource path -> unSourcePath path
  ChangedFileInstalled output Nothing -> Text.concat ["$", output]
  ChangedFileInstalled output (Just path) -> Text.concat ["$", output, "/", unSourcePath path]
