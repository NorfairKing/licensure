{-# LANGUAGE TypeApplications #-}
{-# OPTIONS_GHC -fno-warn-orphans #-}

-- | String literals for paths in tests, which parse each literal as licensure
-- reads such a path and stop the test loudly on one it would refuse.
-- They live here, beside the generators, rather than with the types, so that
-- licensure itself has no way to make a path it has not checked.
-- Those of paths inside a source are licensure-store's.
module Licensure.Literals () where

import Data.String (IsString (..))
import Data.Text (Text)
import qualified Data.Text as Text
import Licensure.SourcePath
import Licensure.Store.Literals ()

instance IsString ChangedPath where
  fromString = literal parseChangedPath

-- | A value from a literal in a test, which is a mistake in the test where
-- it does not parse.
-- [allow:HsNoStringError] It takes the parsers that licensure reads paths
-- with, which give what they refuse as a String, as bimapCodec takes it.
literal :: (Text -> Either String a) -> String -> a
literal parse string = case parse (Text.pack string) of
  Left err -> error (unwords ["A literal in a test does not parse:", show @String string, err])
  Right value -> value
