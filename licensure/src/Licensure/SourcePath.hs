{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Paths inside a source, as overrides, fulfilments and records of changes
-- name files and directories there.
module Licensure.SourcePath
  ( SourcePath (..),
    parseSourcePath,
    ChangedPath (..),
    parseChangedPath,
    renderChangedPath,
  )
where

import Autodocodec
import Data.Either (isRight)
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
  -- [allow:HsValidateExtendsGeneric] Generic validation would only check the
  -- internal structure of its text, which the text library keeps consistent
  -- and no test could break, so what there is to check is that it parses.
  validate (SourcePath text) =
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

-- | A file that a record of changes lists: one of the source, or one a
-- package installs, which is changed after its build.
data ChangedPath
  = ChangedPathInSource !SourcePath
  | -- | The name of the output that holds it, and its path inside that
    -- output, unless the output is the file.
    ChangedPathInstalled !Text !(Maybe SourcePath)
  deriving (Show, Eq, Generic)

-- | The name of an output holds no slash, which would end it.
instance Validity ChangedPath where
  validate file =
    mconcat
      [ genericValidate file,
        declare "The name of the output holds no slash" $ case file of
          ChangedPathInSource _ -> True
          ChangedPathInstalled output _ -> not (Text.isInfixOf "/" output)
      ]

-- [check:ref ChangesRecordFormat]
instance HasCodec ChangedPath where
  codec = bimapCodec parseChangedPath renderChangedPath codec

-- | A file a record lists, as the record writes it: a file a package
-- installs as $ and the name of its output, followed by its path inside
-- that, and a file of the source by its path inside it.
-- [allow:HsNoStringError] bimapCodec takes what it cannot read as a String.
parseChangedPath :: Text -> Either String ChangedPath
parseChangedPath text = case Text.stripPrefix "$" text of
  Nothing -> ChangedPathInSource <$> parseSourcePath text
  Just installed -> case Text.breakOn "/" installed of
    (output, "") -> Right (ChangedPathInstalled output Nothing)
    (output, rest) -> ChangedPathInstalled output . Just <$> parseSourcePath (Text.drop 1 rest)

renderChangedPath :: ChangedPath -> Text
renderChangedPath = \case
  ChangedPathInSource path -> unSourcePath path
  ChangedPathInstalled output Nothing -> Text.concat ["$", output]
  ChangedPathInstalled output (Just path) -> Text.concat ["$", output, "/", unSourcePath path]
