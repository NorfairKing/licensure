{-# LANGUAGE OverloadedStrings #-}

-- | Where a build's source root is, by the value stdenv's sourceRoot has once
-- unpacking is done.
-- That value is a path relative to where unpacking ran, whose first
-- component is the directory unpacking created, unless unpacking left the
-- source where it ran.
-- A hook after unpacking can change it, such as cabal2nix's --subpath,
-- which appends a directory inside the source.
module Licensure.Records.SourceRoot
  ( sourceSubdir,
    sourceTop,
  )
where

import Data.Text (Text)
import qualified Data.Text as Text
import Path

-- | The directory inside its source that a build builds, where that is not
-- the root of the source, given the sourceRoot of unpacking alone and that of
-- the build.
-- Nothing where the build's sourceRoot is not a relative path.
sourceSubdir :: Text -> Text -> Maybe Text
sourceSubdir unpacked built = do
  inner <- innerComponents unpacked built
  if null inner then Nothing else Just (Text.intercalate "/" inner)

-- | The top of the source that a build's source root is in, given the
-- sourceRoot of unpacking alone, that of the build, and where the build's
-- source root is: the directory that unpacking created, or where it ran if it
-- left the source there, so that a build that edits files of its source
-- outside the directory it builds is seen to.
-- Where the build's sourceRoot is not a relative path, or goes up, it is the
-- source root itself, because it tells nothing of where that is in the
-- source.
sourceTop :: Text -> Text -> Path Abs Dir -> Path Abs Dir
sourceTop unpacked built root = case innerComponents unpacked built of
  Just inner | ".." `notElem` inner -> foldl' (\dir _ -> parent dir) root inner
  _ -> root

-- | The components of the build's sourceRoot below the directory unpacking
-- created, or all of them where unpacking left the source where it ran, or
-- Nothing where it is not a relative path.
innerComponents :: Text -> Text -> Maybe [Text]
innerComponents unpacked built = do
  builtComponents <- componentsOf built
  -- Unpacking leaves the source in a directory of its own unless it leaves it
  -- where it ran.
  pure (if componentsOf unpacked == Just [] then builtComponents else drop 1 builtComponents)

-- | The components of a relative path, or Nothing for an absolute one.
componentsOf :: Text -> Maybe [Text]
componentsOf path
  | "/" `Text.isPrefixOf` path = Nothing
  | otherwise = Just (filter (`notElem` ["", "."]) (Text.splitOn "/" path))
