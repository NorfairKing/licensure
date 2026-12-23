{-# LANGUAGE TypeApplications #-}
{-# OPTIONS_GHC -fno-warn-orphans #-}

-- | String literals for paths inside a source in tests, which parse each
-- literal as licensure-store reads such a path and stop the test loudly on
-- one it would refuse.
-- They live here, beside the generators, rather than with the type, so that
-- licensure-store itself has no way to make a path it has not checked.
module Licensure.Store.Literals () where

import Data.String (IsString (..))
import Data.Text (Text)
import qualified Data.Text as Text
import Licensure.Store.SourcePath

instance IsString SourcePath where
  fromString = literal parseSourcePath

-- | A value from a literal in a test, which is a mistake in the test where
-- it does not parse.
-- [allow:HsNoStringError] It takes the parser that licensure-store reads
-- paths with, which gives what it refuses as a String, as bimapCodec takes
-- it.
literal :: (Text -> Either String a) -> String -> a
literal parse string = case parse (Text.pack string) of
  Left err -> error (unwords ["A literal in a test does not parse:", show @String string, err])
  Right value -> value
