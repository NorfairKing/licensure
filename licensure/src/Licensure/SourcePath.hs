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
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Validity
import Data.Validity.Text ()
import GHC.Generics (Generic)
import Licensure.Store.SourcePath (SourcePath (..), parseSourcePath)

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
